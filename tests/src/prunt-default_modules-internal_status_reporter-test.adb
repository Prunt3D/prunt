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

with Ada.Containers.Indefinite_Holders;
with Prunt.Worker_Release_Test_Support;
with Trendy_Test; use Trendy_Test;

package body Prunt.Default_Modules.Internal_Status_Reporter.Test is

   pragma Extensions_Allowed (On);

   package Events is new Ada.Containers.Indefinite_Holders (Extra_Block_Resetting_Data'Class);

   type Recording_Planner is new Worker_Release_Test_Support.Unused_Planner with record
      Pending : access Events.Holder;
   end record;

   overriding
   procedure Flush
     (This        : Recording_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);

   overriding
   procedure Flush
     (This        : Recording_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True) is
   begin
      This.Pending.Replace_Element (Extra_Data);
   end Flush;

   type Command_Lines is array (Positive range <>) of Virtual_String;

   procedure Test_Position_Auto_Report_Interval (T : in out Operation'Class);

   procedure Test_Position_Auto_Report_Interval (T : in out Operation'Class) is
      Instance : Module_Instance;
      Pending  : aliased Events.Holder;
      Planner  : constant Recording_Planner :=
        (Worker_Release_Test_Support.Unused_Planner with Pending => Pending'Unchecked_Access);
      Ref      : My_Modules.Module_Instance_Shared_Pointers.Ref;

      procedure Dispatch (Line : Virtual_String);

      procedure Dispatch (Line : Virtual_String) is
         Args   : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
         Number : constant Gcode_Arguments.Argument_Integer := Args.Consume_Integer ('M');
      begin
         Instance.Gcode_Dispatch (Ref, Args, Planner, ('M', Number));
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

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'[1 => Test_Position_Auto_Report_Interval'Unrestricted_Access]);

end Prunt.Default_Modules.Internal_Status_Reporter.Test;
