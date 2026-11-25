--  Part of the Prunt Motion Controller
--
--  Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
--
--  Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
--  documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
--  rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
--  permit persons to whom the Software is furnished to do so, subject to the following conditions:
--
--  The above copyright notice and this permission notice (including the next paragraph) shall be included in all
--  copies or substantial portions of the Software.
--
--  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
--  THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
--  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
--  TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
--  SOFTWARE.
--------------------------------------------------

with Ada.Strings.Fixed;
with Prunt.Gcode_Arguments;
with Prunt.Worker_Release_Test_Support; use Prunt.Worker_Release_Test_Support;
with Trendy_Test; use Trendy_Test;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Internal_Status_Reporter.Registration.Test is

   pragma Extensions_Allowed (On);


   package Recording is new Prunt.Worker_Release_Test_Support.Flush_Recording;

   Device : constant Module := (My_Modules.Module with null record);
   Status : constant Status_Manager.Status_Data_Collection :=
     Status_Manager.Build_Collection (["Internal_Status_Reporter" => Device.Status_Schema]);
   --  Package-level so that it outlives a stopped updater, which holds an emitter for it until it has ended.

   type Command_Lines is array (Positive range <>) of Virtual_String;

   Last_Interactive_Log : Virtual_String;
   --  The last message logged through a Logging_Block_End.

   type Logging_Block_End is new Idle_Block_End with null record;
   --  An idle block end that keeps what it logs for an interactive command.

   overriding
   procedure Log_If_Interactive (This : Logging_Block_End; Message : Virtual_String);

   overriding
   procedure Log_If_Interactive (This : Logging_Block_End; Message : Virtual_String) is
      pragma Unreferenced (This);
   begin
      Last_Interactive_Log := Message;
   end Log_If_Interactive;

   procedure Test_Position_Auto_Report_Interval (T : in out Operation'Class);

   procedure Test_Position_Auto_Report_Interval (T : in out Operation'Class) is
      Pending : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Pending'Unchecked_Access);
      Ref     : My_Modules.Module_Instance_Shared_Pointers.Ref;

      procedure Dispatch (Line : Virtual_String);

      procedure Dispatch (Line : Virtual_String) is
         Args   : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
         Number : constant Gcode_Arguments.Argument_Integer := Args.Consume_Integer ('M');
      begin
         Gcode_Dispatch
           (Module'(My_Modules.Module with null record), Ref, Args, Planner, ('M', Number));
         Gcode_Arguments.Validate_All_Consumed (Args);
      end Dispatch;

      function Queues_Interval (Line : Virtual_String; Expected : Duration) return Boolean;

      function Queues_Interval (Line : Virtual_String; Expected : Duration) return Boolean is
      begin
         Pending.Clear;
         Dispatch (Line);
         return
           not Pending.Is_Empty
           and then Pending.Element in Position_Auto_Report_Event
           and then Position_Auto_Report_Event (Pending.Element).Interval = Expected;
      end Queues_Interval;
   begin
      T.Register;

      T.Assert (Queues_Interval ("M154 S1", 1.0), "M154 S1 must queue a one second report interval");
      T.Assert (Queues_Interval ("M154 S0", 0.0), "M154 S0 must queue a zero interval to stop reporting");
      T.Assert (Queues_Interval ("M154 S0.0", 0.0), "M154 S0.0 must queue a zero interval to stop reporting");
      T.Assert (Queues_Interval ("M154 S0.1", 0.1), "M154 S0.1 is the shortest accepted report interval");

      for Line of Command_Lines'["M154 S0.05", "M154 S-0.05", "M154 S-1"] loop
         Pending.Clear;
         begin
            Dispatch (Line);
            T.Fail ("nonzero intervals below 0.1 must be rejected");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;
         T.Assert (Pending.Is_Empty, "a rejected interval must not queue work");
      end loop;
   end Test_Position_Auto_Report_Interval;

   procedure Test_Long_Position_Auto_Report_Interval (T : in out Operation'Class);

   procedure Test_Long_Position_Auto_Report_Interval (T : in out Operation'Class) is
      Flushed : aliased Recording.Flushed_Events.Holder;
      Planner : constant Recording.Recording_Planner := (Flushed => Flushed'Unchecked_Access);
      Context : constant Logging_Block_End := (null record);

      function Create_Instance return My_Modules.Module_Instance_Parent'Class;

      function Create_Instance return My_Modules.Module_Instance_Parent'Class is
      begin
         return Instance : Module_Instance do
            Instance.Initialize (Status.Get_Emitter ("Internal_Status_Reporter"));
         end return;
      end Create_Instance;
   begin
      T.Register;

      declare
         Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;

         procedure Dispatch (Line : Virtual_String);
         --  Dispatch an M154 line to the instance, keeping the event it flushes.

         procedure Dispatch (Line : Virtual_String) is
            Args   : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
            Number : constant Gcode_Arguments.Argument_Integer := Args.Consume_Integer ('M');
         begin
            Flushed.Clear;
            Gcode_Dispatch
              (Module'(My_Modules.Module with null record), Instance_Ref, Args, Planner, ('M', Number));
            Gcode_Arguments.Validate_All_Consumed (Args);
         end Dispatch;

         procedure Check_Accepted (Line : Virtual_String; Low, High : Duration);
         --  Check that Line queues an interval in Low .. High and that the running updater takes it.

         procedure Check_Accepted (Line : Virtual_String; Low, High : Duration) is
         begin
            Dispatch (Line);
            T.Assert
              (not Flushed.Is_Empty
               and then Flushed.Element in Position_Auto_Report_Event
               and then Position_Auto_Report_Event (Flushed.Element).Interval in Low .. High,
               "M154 must queue the requested interval");
            --  The updater schedules from the clock, which is well past zero, so this raises if the deadline
            --  overflows Ada.Real_Time.Time.
            Flushed.Element.Process_After_Block (Context);
         end Check_Accepted;

         procedure Check_Rejected (Line : Virtual_String);
         --  Check that Line is rejected before anything is queued.

         procedure Check_Rejected (Line : Virtual_String) is
         begin
            begin
               Dispatch (Line);
               T.Fail ("M154 must reject an interval that Duration cannot hold");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;
            T.Assert (Flushed.Is_Empty, "a rejected M154 must not queue an interval change");
         end Check_Rejected;
      begin
         Instance_Ref.Set (Create_Instance'Access);
         Module_Instance (Instance_Ref.Get.Element.all).Start (Instance_Ref.Weak, Planner);

         Check_Accepted ("M154 S9223372036", 9_223_372_036.0, 9_223_372_036.0);
         T.Assert
           (Last_Interactive_Log
            = "Position auto-reporting every "
              & VSS.Strings.Conversions.To_Virtual_String
                  (Ada.Strings.Fixed.Trim (Longest_Auto_Report_Interval'Image, Ada.Strings.Both))
              & " seconds started; reports will appear in the log.",
            "M154 must confirm the capped interval that the updater uses");
         --  The largest Dimensionless below Duration'Last.
         Check_Accepted ("M154 S9223372036.854774", Duration'Last - 0.000_01, Duration'Last);
         --  Dimensionless (Duration'Last), which rounds up past Duration'Last.
         Check_Rejected ("M154 S9223372036.854776");
         --  Duration'Last itself, which parses to the same Dimensionless.
         Check_Rejected ("M154 S9223372036.854775807");
         Check_Rejected ("M154 S1000000000000");
         --  The updater must still be running after the long intervals.
         Check_Accepted ("M154 S0", 0.0, 0.0);
      end;
   end Test_Long_Position_Auto_Report_Interval;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Position_Auto_Report_Interval'Unrestricted_Access,
          Test_Long_Position_Auto_Report_Interval'Unrestricted_Access]);

end Prunt.Default_Modules.Internal_Status_Reporter.Registration.Test;
