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
with Ada.Strings.Fixed;
with Prunt.Gcode_Arguments;
with Prunt.Worker_Release_Test_Support;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Machine_Idle_Timeout.Registration.Test is

   pragma Extensions_Allowed (On);


   package Flushed_Events is new Ada.Containers.Indefinite_Holders (Extra_Block_Resetting_Data'Class);

   type Capturing_Planner is new Worker_Release_Test_Support.Unused_Planner with record
      Flushed : not null access Flushed_Events.Holder;
   end record;
   --  A planner that keeps the block-end event of the last flush.

   overriding
   procedure Flush
     (This        : Capturing_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);

   overriding
   procedure Flush
     (This        : Capturing_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True) is
   begin
      This.Flushed.Replace_Element (Extra_Data);
   end Flush;

   Last_Log : Virtual_String;
   --  The last message logged through a Mock_Context.

   type Mock_Context is new Block_End_Context with null record;

   overriding
   function Get_Last_Command_Index (This : Mock_Context) return Command_Index
   is (0);
   overriding
   procedure Wait_For_Idle (This : Mock_Context) is null;
   overriding
   procedure Catch_Up_Planner_State (This : Mock_Context) is null;
   overriding
   procedure Prepare_Config_For_Save (This : Mock_Context) is null;
   overriding
   procedure Log (This : Mock_Context; Message : Virtual_String);
   overriding
   procedure Log_If_Interactive (This : Mock_Context; Message : Virtual_String) is null;
   overriding
   function Cancellation_Is_Active (This : Mock_Context) return Boolean
   is (False);
   overriding
   function Extrusion_Is_Allowed (This : Mock_Context) return Boolean
   is (True);

   overriding
   procedure Log (This : Mock_Context; Message : Virtual_String) is
      pragma Unreferenced (This);
   begin
      Last_Log := Message;
   end Log;

   procedure Test_M85_Accepts_Configurable_Timeouts (T : in out Trendy_Test.Operation'Class);

   procedure Test_M85_Accepts_Configurable_Timeouts (T : in out Trendy_Test.Operation'Class) is
   begin
      --  Sequential, as an expiry here counts towards the reports Test_Activity_Restarts_Timeout checks.
      T.Register (Parallelize => False);

      declare
         Device    : constant Module := (My_Modules.Module with null record);
         File_Name : constant String := Next_Test_Filename;
         File      : constant Config.Config_File :=
           Config.Create (File_Name, ["Machine_Idle_Timeout" => Device.Config_Schema]);
         Data      : constant Config.Config_Data := File.Get_Data ("Machine_Idle_Timeout");

         function Create_Instance return My_Modules.Module_Instance_Parent'Class;

         function Create_Instance return My_Modules.Module_Instance_Parent'Class is
            No_Idle_Emitter : My_Modules.Module_Instance_Shared_Pointers.Ref;
         begin
            return Instance : Module_Instance do
               Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, No_Idle_Emitter);
            end return;
         end Create_Instance;

         function Create_Ref return My_Modules.Module_Instance_Shared_Pointers.Ref;

         function Create_Ref return My_Modules.Module_Instance_Shared_Pointers.Ref is
         begin
            return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
               Result.Set (Create_Instance'Access);
            end return;
         end Create_Ref;

         Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Create_Ref;
         Instance     : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
         Watchdog_Ref : Inactivity_Watchdog_Wrapper_Pointers.Ref;
         --  Assigned rather than renamed: GNAT never finalizes the reference a protected function returns into a
         --  renaming, which would keep the watchdog task alive after the test.
         Flushed      : aliased Flushed_Events.Holder;
         Planner      : constant Capturing_Planner := (Flushed => Flushed'Unchecked_Access);
         Context      : constant Mock_Context := (null record);

         procedure Dispatch (Line : Virtual_String);
         --  Dispatch an M85 line to the instance, keeping the event it flushes.

         procedure Dispatch (Line : Virtual_String) is
            Args   : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
            Number : constant Gcode_Arguments.Argument_Integer := Args.Consume_Integer ('M');
         begin
            Flushed.Clear;
            Gcode_Dispatch
              (Module'(My_Modules.Module with null record), Instance_Ref, Args, Planner, ('M', Number));
            Gcode_Arguments.Validate_All_Consumed (Args);
         end Dispatch;

         procedure Check_Accepted (Line : Virtual_String; Expected : Time);
         --  Check that Line sets the live and stored timeout to Expected once its block ends.

         procedure Check_Accepted (Line : Virtual_String; Expected : Time) is
         begin
            Dispatch (Line);
            T.Assert
              (not Flushed.Is_Empty and then Flushed.Element in Inactivity_Shutdown_Update,
               "M85 S must queue a timeout change");
            T.Assert
              (Inactivity_Shutdown_Update (Flushed.Element).Timeout = Expected,
               "M85 S must queue the requested timeout");

            Flushed.Element.Process_After_Block (Context);
            T.Assert (Instance.Get_Timeout = Expected, "the block end must apply the requested timeout");
            T.Assert
              (My_Config_Conversions.Config_Data_To_User_Config (Data).Machine_Idle_Timeout.Timeout = Expected,
               "the block end must store the requested timeout for M500");
         end Check_Accepted;

         procedure Check_Rejected (Line : Virtual_String);
         --  Check that Line is rejected before anything is queued.

         procedure Check_Rejected (Line : Virtual_String) is
            Before : constant Time := Instance.Get_Timeout;
         begin
            begin
               Dispatch (Line);
               T.Assert (False, "M85 must reject a timeout outside the configurable range");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;
            T.Assert (Flushed.Is_Empty, "a rejected M85 must not queue a timeout change");
            T.Assert (Instance.Get_Timeout = Before, "a rejected M85 must not change the timeout");
         end Check_Rejected;
      begin
         Watchdog_Ref := Instance.Get_Watchdog;
         Watchdog_Ref.Get.Watchdog.Start;

         --  The parser reports these as floats rather than integers.
         Check_Accepted ("M85 S3600", 3_600.0 * s);
         Check_Accepted ("M85 S30.5", 30.5 * s);

         --  Longer than Duration can hold. The idle watchdog must still arm without overflowing its deadline.
         Check_Accepted ("M85 S1000000000000", Max_Timeout);
         Watchdog_Ref.Get.Watchdog.Idle_Start;
         Watchdog_Ref.Get.Watchdog.Idle_End;

         Dispatch ("M85");
         T.Assert
           (not Flushed.Is_Empty and then Flushed.Element in Inactivity_Shutdown_Report_Event,
            "bare M85 must queue a report");
         Flushed.Element.Process_After_Block (Context);
         T.Assert
           (Last_Log
            = VSS.Strings.Conversions.To_Virtual_String
                ("Inactivity timeout "
                 & Ada.Strings.Fixed.Trim (Dimensionless'Image (Max_Timeout / s), Ada.Strings.Both)
                 & " s."),
            "M85 must report a timeout longer than Duration can hold");

         Check_Rejected ("M85 S1000000000001");
         Check_Rejected ("M85 S-1");

         --  Shorter than Duration'Small. It must still arm the watchdog rather than round to zero and disable it.
         Dispatch ("M85 S0.0000000001");
         T.Assert
           (not Flushed.Is_Empty and then Flushed.Element in Inactivity_Shutdown_Update,
            "M85 S must queue a timeout shorter than Duration'Small");
         Flushed.Element.Process_After_Block (Context);
         T.Assert (Instance.Get_Timeout > 0.0 * s, "the block end must apply a timeout shorter than Duration'Small");
         Reset_Report_Count;
         Watchdog_Ref.Get.Watchdog.Idle_Start;
         delay 0.2;
         T.Assert (Get_Report_Count = 1, "a timeout shorter than Duration'Small must expire once idle");
         Watchdog_Ref.Get.Watchdog.Idle_End;

         Check_Accepted ("M85 S0", 0.0 * s);
      end;
   end Test_M85_Accepts_Configurable_Timeouts;

   procedure Test_Activity_Restarts_Timeout (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Disabled_Did_Not_Expire : Boolean;
         Expired_Once            : Boolean;
         Motion_Prevented_Expiry : Boolean;
         Restarted_Interval_Held : Boolean;
         Stayed_Disarmed         : Boolean;
         Sustained_Idle_Expired  : Boolean;
         Transient_Activity_Held : Boolean;
         Transient_Idle_Expired  : Boolean;
         Watchdog                : Inactivity_Watchdog;
      begin
         Reset_Report_Count;
         Watchdog.Start;
         Watchdog.Idle_Start;

         Watchdog.Set_Timeout (0.10);
         Watchdog.Set_Timeout (0.0);
         delay 0.18;
         Disabled_Did_Not_Expire := Get_Report_Count = 0;

         Watchdog.Set_Timeout (0.10);
         delay 0.18;
         Expired_Once := Get_Report_Count = 1;
         delay 0.12;
         Stayed_Disarmed := Get_Report_Count = 1;

         Reset_Report_Count;
         Watchdog.Set_Timeout (0.25);

         delay 0.12;
         Watchdog.Idle_End;
         delay 0.25;
         Motion_Prevented_Expiry := Get_Report_Count = 0;

         Watchdog.Idle_Start;
         delay 0.12;
         Restarted_Interval_Held := Get_Report_Count = 0;
         delay 0.22;
         Sustained_Idle_Expired := Get_Report_Count = 1;

         Reset_Report_Count;
         Watchdog.Set_Timeout (0.25);
         delay 0.15;
         Watchdog.Idle_End;
         Watchdog.Idle_Start;
         delay 0.15;
         Transient_Activity_Held := Get_Report_Count = 0;
         delay 0.15;
         Transient_Idle_Expired := Get_Report_Count = 1;
         Watchdog.Stop;

         T.Assert (Disabled_Did_Not_Expire, "a zero timeout disables the watchdog");
         T.Assert (Expired_Once, "an armed watchdog reports sustained inactivity exactly once");
         T.Assert (Motion_Prevented_Expiry, "motion prevents the armed timeout from expiring");
         T.Assert (Restarted_Interval_Held, "becoming idle restarts the complete timeout interval");
         T.Assert (Stayed_Disarmed, "an expired watchdog disarms itself");
         T.Assert (Sustained_Idle_Expired, "the restarted timeout expires once after sustained inactivity");
         T.Assert
           (Transient_Activity_Held,
            "back-to-back idle-end and idle-start events restart the complete timeout interval");
         T.Assert (Transient_Idle_Expired, "the timeout expires after transient motion followed by sustained idle");
      end;
   end Test_Activity_Restarts_Timeout;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Activity_Restarts_Timeout'Unrestricted_Access,
          Test_M85_Accepts_Configurable_Timeouts'Unrestricted_Access]);

end Prunt.Default_Modules.Machine_Idle_Timeout.Registration.Test;
