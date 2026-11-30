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

with Ada.Exceptions;
with Ada.Strings.Fixed;
with Prunt.JSON;
with Prunt.Thermistors;
with Prunt.Motion_Planner;

package body Prunt.Default_Modules.Heaters.Registration.Test is

   No_Config_Data : Config.Config_Data;
   --  The tests never save settings.

   type Mock_Planner is new Planner_Interface with record
      Reject_Queue : Boolean := False;
      Queued_Ramp  : access Duration := null;
      --  Receives the ramp duration of each queued temperature wait unless null.
   end record;

   overriding
   function Get_Last_Position (This : Mock_Planner) return Position
   is (raise Program_Error);
   overriding
   function Next_Move_Starts_From_Stop (This : Mock_Planner) return Boolean
   is (raise Program_Error);
   overriding
   function Get_Last_Kinematic_Parameters (This : Mock_Planner) return Motion_Planner.Kinematic_Parameters
   is (raise Program_Error);
   overriding
   function Get_State_Anchor_Corner_ID (This : Mock_Planner) return Planner_Corner_ID
   is (raise Program_Error);
   overriding
   function Get_Last_Executed_Corner_ID (This : Mock_Planner) return Planner_Corner_ID
   is (raise Program_Error);
   overriding
   procedure Mark_Axis_Homed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   procedure Mark_Axis_Unhomed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   function Axis_Is_Homed (This : Mock_Planner; Axis : Axis_Name) return Boolean
   is (raise Program_Error);
   overriding
   function Cancellation_Is_Active (This : Mock_Planner) return Boolean
   is (False);
   overriding
   function Is_Estimate (This : Mock_Planner) return Boolean
   is (False);
   overriding
   procedure Add_Corner
     (This          : Mock_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is null;
   overriding
   procedure Add_Helix
     (This          : Mock_Planner;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is null;
   overriding
   procedure Add_Corner_Data (This : Mock_Planner; Corner_Data : Extra_Corner_Data'Class);
   overriding
   procedure Flush
     (This        : Mock_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);
   overriding
   procedure Resolve_Homing_Move (This : Mock_Planner; Stopped_Position : Position) is null;
   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Mock_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is null;
   overriding
   procedure Change_Move_Limits (This : Mock_Planner; Limits : Motion_Planner.Motion_Limits) is null;
   overriding
   function Get_Move_Limits (This : Mock_Planner) return Motion_Planner.Motion_Limits
   is (Motion_Planner.No_Motion_Limits);
   overriding
   procedure Flush_And_Reset_Position
     (This          : Mock_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False)
   is null;

   overriding
   procedure Add_Corner_Data (This : Mock_Planner; Corner_Data : Extra_Corner_Data'Class) is
   begin
      if This.Reject_Queue then
         raise Gcode_Temporarily_Rejected_Error;
      elsif Corner_Data not in Heater_Target_Command then
         raise Program_Error with "Expected a heater target command.";
      end if;
   end Add_Corner_Data;

   overriding
   procedure Flush
     (This        : Mock_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is
   begin
      if This.Reject_Queue then
         raise Gcode_Temporarily_Rejected_Error;
      elsif Extra_Data not in Heater_Temperature_Wait then
         raise Program_Error with "Expected a heater temperature wait.";
      elsif This.Queued_Ramp /= null then
         This.Queued_Ramp.all := Heater_Temperature_Wait (Extra_Data).Ramp_Duration;
      end if;
   end Flush;

   type Polling_Block_End is new Worker_Release_Test_Support.Idle_Block_End with record
      Polls     : not null access Natural;
      --  Counts the calls to Cancellation_Is_Active, which a heater wait makes once per period.
      On_Poll   : not null access procedure (Poll : Positive);
      --  Called by each call to Cancellation_Is_Active with its count.
      Last_Poll : Positive;
      --  Cancellation is reported from this call on, so that a wait which would never end still returns.
   end record;

   overriding
   function Cancellation_Is_Active (This : Polling_Block_End) return Boolean;

   function Cancellation_Is_Active (This : Polling_Block_End) return Boolean is
   begin
      This.Polls.all := @ + 1;
      This.On_Poll (This.Polls.all);
      return This.Polls.all >= This.Last_Poll;
   end Cancellation_Is_Active;

   type Mock_Pause_Context is new Pause_Context with null record;

   overriding
   function Get_Pause_Position (This : Mock_Pause_Context) return Position
   is (raise Program_Error);
   overriding
   function Get_Last_Command_Index (This : Mock_Pause_Context) return Command_Index
   is (raise Program_Error);
   overriding
   function Axis_Motors_Are_Enabled (This : Mock_Pause_Context; Axis : Axis_Name) return Boolean
   is (raise Program_Error);
   overriding
   function Extrusion_Is_Allowed (This : Mock_Pause_Context) return Boolean
   is (raise Program_Error);

   protected type Mock_Thermistors is new My_Modules.Module_Instance_Parent
   and Thermistors_Module.Module_Instance_Interface with
      procedure Set_Temperature (Value : Temperature);
      procedure Set_Failed (Value : Boolean);
      overriding
      function Thermistor_Is_Enabled_In_Config (Thermistor : Thermistor_Name) return Boolean;
      overriding
      function Get_Thermistor_Parameters (Thermistor : Thermistor_Name) return Prunt.Thermistors.Thermistor_Parameters;
      overriding
      function Get_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature;
   private
      Current : Temperature := 20.0 * celsius;
      Failed  : Boolean := False;
   end Mock_Thermistors;

   --  Avoid GNAT's crash when this test type inherits the null interface primitive.
   overriding
   procedure Finalize (This : in out Mock_Thermistors) is null;

   protected body Mock_Thermistors is
      procedure Set_Temperature (Value : Temperature) is
      begin
         Current := Value;
      end Set_Temperature;

      procedure Set_Failed (Value : Boolean) is
      begin
         Failed := Value;
      end Set_Failed;

      function Thermistor_Is_Enabled_In_Config (Thermistor : Thermistor_Name) return Boolean is
         pragma Unreferenced (Thermistor);
      begin
         return True;
      end Thermistor_Is_Enabled_In_Config;

      function Get_Thermistor_Parameters (Thermistor : Thermistor_Name) return Prunt.Thermistors.Thermistor_Parameters
      is
         pragma Unreferenced (Thermistor);
      begin
         return (Kind => Prunt.Thermistors.Disabled_Kind, Maximum_Temperature => 300.0 * celsius, others => <>);
      end Get_Thermistor_Parameters;

      function Get_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature is
         pragma Unreferenced (Thermistor);
      begin
         if not Requires_Fresh then
            raise Program_Error with "Extrusion checks must require a fresh reading.";
         elsif Failed then
            raise Constraint_Error with "Thermistor reading is stale.";
         end if;
         return Current;
      end Get_Temperature;
   end Mock_Thermistors;

   procedure Test_Cold_Extrusion (T : in out Trendy_Test.Operation'Class) is
      use type Ada.Real_Time.Time;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Settings   : User_Config;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      procedure Wait_For_Permission (Expected : Boolean);

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      procedure Wait_For_Permission (Expected : Boolean) is
         Timeout : constant Ada.Real_Time.Time := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (1.0);
      begin
         while Extrusion_Is_Allowed /= Expected and then Ada.Real_Time.Clock < Timeout loop
            delay 0.01;
         end loop;
         T.Assert (Extrusion_Is_Allowed = Expected, "background sampler publishes the expected permission");
      end Wait_For_Permission;
   begin
      T.Register;
      Sensor_Ref.Set (Create_Sensor'Access);
      declare
         Sensor : Mock_Thermistors renames Mock_Thermistors (Sensor_Ref.Get.Element.all);
      begin
         Sensor.Set_Failed (True);
         T.Assert (Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "disabled heaters do not read sensors");
         Settings.Heaters (Heater_Name'First) := (Kind => Enabled, others => <>);
         T.Assert (Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "disabled protection does not read sensors");

         Settings.Heaters (Heater_Name'First).Cold_Extrusion_Prevention :=
           (Kind => Enabled, Minimum_Temperature => 170.0 * celsius);
         declare
            Raised : Boolean := False;
            Safe   : Boolean;
         begin
            begin
               Safe := Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref);
            exception
               when E : Constraint_Error =>
                  Raised := Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (E), "stale") /= 0;
            end;
            T.Assert (Raised, "the background sample requires fresh temperature data");
         end;
         Sensor.Set_Failed (False);
         T.Assert (not Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "cold extrusion is denied");
         Sensor.Set_Temperature (169.9 * celsius);
         T.Assert (not Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "below the threshold is denied");
         Sensor.Set_Temperature (170.0 * celsius);
         T.Assert (Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "equality is allowed");
         Sensor.Set_Temperature (200.0 * celsius);
         T.Assert (Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "above the threshold is allowed");
         Sensor.Set_Temperature (160.0 * celsius);
         T.Assert (not Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "cooling revokes permission");
         Settings.Heaters (Heater_Name'First).Cold_Extrusion_Prevention.Minimum_Temperature := 150.0 * celsius;
         T.Assert (Extrusion_Temperature_Is_Safe (Settings, Sensor_Ref), "the configured minimum is used");

         Sensor.Set_Failed (True);
         Extrusion_Allowed_Until := Ada.Real_Time.Time_Last;
         T.Assert (Extrusion_Is_Allowed, "disabled cached guard does not read the sensor");
         Extrusion_Allowed_Until := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (10.0);
         T.Assert (Extrusion_Is_Allowed, "valid cached permission does not read the sensor");
         Extrusion_Allowed_Until := Ada.Real_Time.Clock - Ada.Real_Time.To_Time_Span (1.0);
         T.Assert (not Extrusion_Is_Allowed, "expired permission fails closed even if the sampler stalls");
         Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
         T.Assert (not Extrusion_Is_Allowed, "uninitialized sampling denies extrusion");
         Sensor.Set_Failed (False);

         declare
            Monitor : Extrusion_Temperature_Monitor_Pointers.Ref;

            function Make_Monitor return Extrusion_Temperature_Monitor_Wrapper;

            function Make_Monitor return Extrusion_Temperature_Monitor_Wrapper is
            begin
               return Result : Extrusion_Temperature_Monitor_Wrapper;
            end Make_Monitor;
         begin
            Monitor.Set (Make_Monitor'Access);
            Sensor.Set_Temperature (20.0 * celsius);
            Monitor.Get.Monitor.Start (Settings, Sensor_Ref);
            T.Assert (not Extrusion_Is_Allowed, "starting the sampler denies extrusion until a successful sample");
            --  Simulate a non-waiting heat command followed by other moves before extrusion is executed.
            Sensor.Set_Temperature (200.0 * celsius);
            Wait_For_Permission (True);
            Sensor.Set_Temperature (20.0 * celsius);
            Wait_For_Permission (False);
            Sensor.Set_Temperature (200.0 * celsius);
            Wait_For_Permission (True);
         end;
         T.Assert (not Extrusion_Is_Allowed, "stopping the sampler revokes permission");
         Extrusion_Allowed_Until := Ada.Real_Time.Time_Last;
      end;
   end Test_Cold_Extrusion;

   procedure Test_Cold_Extrusion_Setpoints (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings   : User_Config;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      H          : constant Heater_Name := Heater_Name'First;
      Planner    : Mock_Planner;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      procedure Queue_Target (Value : Temperature);
      procedure Execute_Target (Value : Temperature);
      procedure Queue_Wait (Value : Temperature);
      procedure Expect_Rejection;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors do
            Result.Set_Failed (True);
         end return;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      procedure Queue_Target (Value : Temperature) is
      begin
         Set_Hotend_Temperature (Heater_Ref, Planner, Value / celsius);
      end Queue_Target;

      procedure Execute_Target (Value : Temperature) is
      begin
         --  As the step generator does when it reaches the corner a target command was queued on.
         Process (Module_Instance (Heater_Ref.Get.Element.all).Build_Target_Command (H, Value), 0);
      end Execute_Target;

      procedure Queue_Wait (Value : Temperature) is
      begin
         Wait_For_Hotend_Temperature_Heat (Heater_Ref, Planner, Value / celsius);
      end Queue_Wait;

      procedure Expect_Rejection is
         Rejected : Boolean := False;
      begin
         begin
            Module_Instance (Heater_Ref.Get.Element.all).Validate_Extrusion_Setpoints;
         exception
            when E : Gcode_Bad_Inputs_Error =>
               Rejected :=
                 Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (E), "queued setpoint") /= 0
                 and then Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (E), H'Image) /= 0;
         end;
         T.Assert (Rejected, "low queued setpoints produce a user-facing rejection identifying the heater");
      end Expect_Rejection;
   begin
      T.Register;
      Sensor_Ref.Set (Create_Sensor'Access);
      Heater_Ref.Set (Create_Heater'Access);
      Module_Instance (Heater_Ref.Get.Element.all).Validate_Extrusion_Setpoints;
      Settings.Gcode_Defaults := (others => (Kind => Enabled, Heater => H));
      Settings.Heaters (H) := (Kind => Enabled, others => <>);
      Heater_Ref.Set (Create_Heater'Access);
      Module_Instance (Heater_Ref.Get.Element.all).Validate_Extrusion_Setpoints;

      Settings.Heaters (H).Cold_Extrusion_Prevention := (Kind => Enabled, Minimum_Temperature => 170.0 * celsius);
      Settings.Heaters (H).Pause_Action := (Kind => Set_Pause_Target, Target => 0.0 * celsius);
      Heater_Ref.Set (Create_Heater'Access);
      declare
         Instance : Module_Instance renames Module_Instance (Heater_Ref.Get.Element.all);
      begin
         Expect_Rejection;
         --  Exercise every command handler, including queue failure before its planned target is recorded.
         for Command in 1 .. 9 loop
            for Reject in Boolean loop
               Instance.Record_Planned_Target (H, 0.0 * celsius);
               Planner.Reject_Queue := Reject;
               declare
                  Rejected : Boolean := False;
               begin
                  begin
                     case Command is
                        when 1 =>
                           Set_Hotend_Temperature (Heater_Ref, Planner, 200.0);

                        when 2 =>
                           Set_Bed_Temperature (Heater_Ref, Planner, 200.0);

                        when 3 =>
                           Set_Chamber_Temperature (Heater_Ref, Planner, 200.0);

                        when 4 =>
                           Wait_For_Hotend_Temperature_Heat (Heater_Ref, Planner, 200.0);

                        when 5 =>
                           Wait_For_Hotend_Temperature_Heat_Or_Cool (Heater_Ref, Planner, 200.0);

                        when 6 =>
                           Wait_For_Bed_Temperature_Heat (Heater_Ref, Planner, 200.0);

                        when 7 =>
                           Wait_For_Bed_Temperature_Heat_Or_Cool (Heater_Ref, Planner, 200.0);

                        when 8 =>
                           Wait_For_Chamber_Temperature_Heat (Heater_Ref, Planner, 200.0);

                        when 9 =>
                           Wait_For_Chamber_Temperature_Heat_Or_Cool (Heater_Ref, Planner, 200.0);
                     end case;
                  exception
                     when Gcode_Temporarily_Rejected_Error =>
                        Rejected := True;
                  end;
                  T.Assert (Rejected = Reject, "handler propagates queue rejection");
                  if Reject then
                     Expect_Rejection;
                  else
                     Instance.Validate_Extrusion_Setpoints;
                  end if;
               end;
            end loop;
         end loop;
         Planner.Reject_Queue := False;
         Queue_Target (200.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         Execute_Target (0.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         --  An earlier command executing must not overwrite a newer queued M104 target.
         Queue_Target (150.0 * celsius);
         Execute_Target (200.0 * celsius);
         Expect_Rejection;
         Queue_Target (170.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         Queue_Wait (200.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         Queue_Wait (169.9 * celsius);
         Expect_Rejection;

         Instance.Handle_Cancel (0, 0, [others => 0.0 * mm]);
         Instance.Validate_Extrusion_Setpoints;
         --  Cancelling the queued low target restores the applied 200 C target.
         Execute_Target (0.0 * celsius);
         Queue_Target (200.0 * celsius);
         Instance.Handle_Cancel (0, 0, [others => 0.0 * mm]);
         Expect_Rejection;

         --  Cancelling pauses first, and the reset that follows abandons the pause cycle without a resume, so the
         --  pause target applied by the pause plan stays on the hardware and must be what later lines are checked
         --  against, not the target saved before the pause.
         Queue_Target (200.0 * celsius);
         Execute_Target (200.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         Instance.Handle_Pause (Planner, Mock_Pause_Context'(null record));
         Execute_Target (0.0 * celsius);
         Instance.Validate_Extrusion_Setpoints;
         Instance.Handle_Cancel (0, 0, [others => 0.0 * mm]);
         Expect_Rejection;
         declare
            Cleared : Boolean := False;
         begin
            begin
               declare
                  Unused : constant Heater_Target_Array := Instance.Get_Pause_Targets;
               begin
                  null;
               end;
            exception
               when Constraint_Error =>
                  Cleared := True;
            end;
            T.Assert (Cleared, "cancelling drops the targets saved by the abandoned pause");
         end;
      end;
   end Test_Cold_Extrusion_Setpoints;

   procedure Test_Bed_Wait_Ramp_Duration (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings   : User_Config;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Queued     : aliased Duration := 0.0;
      Planner    : constant Mock_Planner := (Reject_Queue => False, Queued_Ramp => Queued'Unchecked_Access);
      Smallest   : constant Dimensionless := Dimensionless (Duration'Small);
      Above_Last : constant Dimensionless := Dimensionless (Duration'Last);
      --  Duration'Last is not a Dimensionless machine number and rounds up to this.

      type Accepted_Ramp is record
         Ramp      : Dimensionless;
         Low, High : Duration;
      end record;

      Accepted : constant array (Positive range <>) of Accepted_Ramp :=
        [(0.0, 0.0, 0.0),
         (Smallest, Duration'Small, Duration'Small),
         (60.0, 60.0, 60.0),
         (Dimensionless'Pred (Above_Last), Duration'Last - 0.000_01, Duration'Last)];
      Rejected : constant array (Positive range <>) of Dimensionless :=
        [-1.0, 1.0E-10, Dimensionless'Pred (Smallest), Above_Last, 1.0E12];

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      procedure Queue (Heat_Or_Cool : Boolean; Ramp : Dimensionless);

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      procedure Queue (Heat_Or_Cool : Boolean; Ramp : Dimensionless) is
      begin
         if Heat_Or_Cool then
            Wait_For_Bed_Temperature_Heat_Or_Cool (Heater_Ref, Planner, 60.0, Ramp);
         else
            Wait_For_Bed_Temperature_Heat (Heater_Ref, Planner, 60.0, Ramp);
         end if;
      end Queue;
   begin
      T.Register;
      Settings.Gcode_Defaults := (others => (Kind => Enabled, Heater => Heater_Name'First));
      Settings.Heaters (Heater_Name'First) := (Kind => Enabled, others => <>);
      Sensor_Ref.Set (Create_Sensor'Access);
      Heater_Ref.Set (Create_Heater'Access);

      for Heat_Or_Cool in Boolean loop
         for Ramp of Accepted loop
            Queued := -1.0;
            Queue (Heat_Or_Cool, Ramp.Ramp);
            T.Assert
              (Queued in Ramp.Low .. Ramp.High,
               "M190 T" & Ramp.Ramp'Image & " queues a ramp of" & Queued'Image & ", expected" & Ramp.Low'Image);
         end loop;

         --  These used to be queued and then fail in the step generator, either converting to Duration or dividing by a
         --  ramp which converted to zero.
         for Ramp of Rejected loop
            Queued := -1.0;
            declare
               Raised : Boolean := False;
            begin
               begin
                  Queue (Heat_Or_Cool, Ramp);
               exception
                  when E : Gcode_Bad_Inputs_Error =>
                     Raised := Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (E), "T parameter") /= 0;
               end;
               T.Assert (Raised, "M190 T" & Ramp'Image & " is rejected as a bad T parameter");
               T.Assert (Queued = -1.0, "M190 T" & Ramp'Image & " is rejected before it is queued");
            end;
         end loop;
      end loop;
   end Test_Bed_Wait_Ramp_Duration;

   procedure Test_Estimation_State_And_Waits (T : in out Trendy_Test.Operation'Class) is
      Device       : constant Module := (My_Modules.Module with null record);
      Status       : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings     : User_Config;
      Sensor_Ref   : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Live_Ref     : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Estimate_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      H            : constant Heater_Name := Heater_Name'First;
      Planner      : Mock_Planner;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      function Rejects_Extrusion (Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) return Boolean;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors do
            Result.Set_Failed (True);
         end return;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      function Rejects_Extrusion (Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) return Boolean is
      begin
         Module_Instance (Ref.Get.Element.all).Validate_Extrusion_Setpoints;
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejects_Extrusion;
   begin
      T.Register;
      Settings.Gcode_Defaults := (others => (Kind => Enabled, Heater => H));
      Settings.Heaters (H) := (Kind => Enabled, others => <>);
      Settings.Heaters (H).Cold_Extrusion_Prevention := (Kind => Enabled, Minimum_Temperature => 170.0 * celsius);
      Sensor_Ref.Set (Create_Sensor'Access);
      Live_Ref.Set (Create_Heater'Access);
      Estimate_Ref.Set (Create_Heater'Access);

      --  The target is queued but never applied, so only the planned target allows extrusion.
      Set_Hotend_Temperature (Live_Ref, Planner, 200.0);
      T.Assert (not Rejects_Extrusion (Live_Ref), "The live instance allows extrusion at its planned target");
      T.Assert (Rejects_Extrusion (Estimate_Ref), "A new instance has no planned target");
      declare
         State : constant Estimation_State'Class :=
           Estimation_State_Handler'Class (Live_Ref.Get.Element.all).Capture_Estimation_State;
      begin
         Estimation_State_Handler'Class (Estimate_Ref.Get.Element.all).Restore_Estimation_State (State, Planner);
      end;
      T.Assert (not Rejects_Extrusion (Estimate_Ref), "A restored instance has the captured planned target");
      Module_Instance (Estimate_Ref.Get.Element.all).Handle_Cancel (0, 0, [others => 0.0 * mm]);
      T.Assert
        (not Rejects_Extrusion (Estimate_Ref),
         "A restored target counts as applied, as if everything planned had run");

      declare
         Instance : Module_Instance renames Module_Instance (Live_Ref.Get.Element.all);
         Ramped   : constant Block_End_Description :=
           Instance.Build_Temperature_Wait (H, 200.0 * celsius, True, 30.0, False).Describe_Block_End;
         Maybe    : constant Block_End_Description :=
           Instance.Build_Temperature_Wait (H, 200.0 * celsius, True, 30.0, True).Describe_Block_End;
      begin
         T.Assert
           (Ramped.Unknown_Duration and then Maybe.Unknown_Duration,
            "A heater wait depends on the temperature, so its duration is unknown");
         T.Assert (Ramped.Reason = "Waiting for heater " & (+H'Image), "The reason names the heater");
         T.Assert (Ramped.Known_Duration = 30.0 * s, "A ramp that always runs is the least the wait can take");
         T.Assert (Maybe.Known_Duration = 0.0 * s, "A ramp that only runs while heating may not run at all");
      end;
   end Test_Estimation_State_And_Waits;

   procedure Test_Heater_Release (T : in out Trendy_Test.Operation'Class) is
      Device      : constant Module := (My_Modules.Module with null record);
      Status      : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings    : User_Config;
      Sensor_Ref  : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Sensor_Weak : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Planner     : Mock_Planner;
      type Startup_State is
        (Unstarted, Started, Failed_Start, Failed_Release, Failed_Monitor, Failed_Reporter, Stalled_Reporter);
      subtype Started_State is Startup_State
      with Static_Predicate => Started_State in Started | Failed_Monitor | Failed_Reporter | Stalled_Reporter;
      --  Failed_Monitor and Failed_Reporter fail the first background read, so each worker ends before it can accept
      --  Stop and release has to disable the heaters without stopping it. Stalled_Reporter blocks the first current
      --  read, so release has to disable the heaters and then give up on the reporter.

      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Instance : Module_Instance do
            Instance.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;
   begin
      T.Register (Parallelize => False);
      Sensor_Ref.Set (Create_Sensor'Access);
      Sensor_Weak := Sensor_Ref.Weak;
      Settings.Heaters (Heater_Name'First) := (Kind => Enabled, others => <>);
      Settings.Heaters (Heater_Name'First).Cold_Extrusion_Prevention :=
        (Kind => Enabled, Minimum_Temperature => 170.0 * celsius);
      for State in Startup_State loop
         declare
            Release_Failed : Boolean := False;
         begin
            begin
               declare
                  Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
                  Retained_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
               begin
                  Instance_Ref.Set (Create_Heater'Access);
                  Fail_Heater_Start := State = Failed_Start;
                  Mock_Thermistors (Sensor_Ref.Get.Element.all).Set_Failed (State = Failed_Monitor);
                  Current_Reads.Reset
                    (Mode =>
                       (case State is
                          when Failed_Reporter  => Worker_Release_Test_Support.Fail,
                          when Stalled_Reporter => Worker_Release_Test_Support.Stall,
                          when others           => Worker_Release_Test_Support.Succeed));
                  if State /= Unstarted then
                     begin
                        Module_Instance (Instance_Ref.Get.Element.all).Start (Instance_Ref.Weak, Planner);
                        T.Assert (State /= Failed_Start, "startup failure must be exercised");
                     exception
                        when Hardware_Communication_Error =>
                           T.Assert (State = Failed_Start);
                     end;
                  end if;
                  Fail_Heater_Start := State = Failed_Release;
                  Heater_Disable_Count := 0;
                  Retained_Ref := Instance_Ref;
                  Instance_Ref := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
                  T.Assert (Heater_Disable_Count = 0, "cleanup must wait for the last shared reference");
               end;
            exception
               when Hardware_Communication_Error | Program_Error =>
                  Release_Failed := True;
            end;
            Fail_Heater_Start := False;
            Mock_Thermistors (Sensor_Ref.Get.Element.all).Set_Failed (False);
            --  Fail the read an abandoned reporter is stalled in, which ends it.
            Current_Reads.Reset (Mode => Worker_Release_Test_Support.Fail);
            T.Assert
              (Release_Failed = (State in Failed_Release | Stalled_Reporter),
               "release must propagate heater cleanup failures, tolerate workers that already failed, and give up on "
               & "stalled ones");
            T.Assert
              (Worker_Was_Abandoned or else State /= Stalled_Reporter,
               "giving up on a stalled reporter must stop the controller from starting another run");
         end;
         T.Assert
           (Heater_Disable_Count = (if State in Unstarted | Failed_Release then 0 else Heater_Name'Range_Length),
            "release disables heaters after full or partial startup and leaves unstarted hardware alone");
         if State in Started_State then
            T.Assert (not Extrusion_Is_Allowed, "release joins the temperature monitor");
         end if;
      end loop;
      Sensor_Ref := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
      Sensor_Ref.Set (Sensor_Weak);
      T.Assert (Sensor_Ref.Is_Null, "instance components must be finalized even when the release hook fails");
      Extrusion_Allowed_Until := Ada.Real_Time.Time_Last;
      Current_Reads.Reset (Mode => Worker_Release_Test_Support.Succeed);
   end Test_Heater_Release;

   procedure Test_Live_Target_Races_Queued_Target (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings   : User_Config;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      H          : constant Heater_Name := Heater_Name'First;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      procedure Set_Queued_Target;
      --  Set a queued 200 °C target, as the step generator does.

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      procedure Set_Queued_Target is
         Command : constant Heater_Target_Command :=
           Module_Instance (Heater_Ref.Get.Element.all).Build_Target_Command (H, 200.0 * celsius);
      begin
         Command.Process (0);
      end Set_Queued_Target;
   begin
      --  Sequential, as the hardware target and its hook are shared by every heater test.
      T.Register (Parallelize => False);
      Sensor_Ref.Set (Create_Sensor'Access);
      Settings.Heaters (H) := (Kind => Enabled, others => <>);
      Heater_Ref.Set (Create_Heater'Access);

      --  A live request turns the heater off while the step generator sets a queued 200 °C target, which reaches the
      --  hardware after the live target and is recorded after it.
      On_Hardware_Write := Set_Queued_Target'Unrestricted_Access;
      Set_Live_Heater_Target (Heater_Ref, H, 0.0 * celsius);

      T.Assert (On_Hardware_Write = null, "the queued target must be set while the live one is");
      T.Assert
        (Module_Instance (Heater_Ref.Get.Element.all).Recorded_Target (H).Target = 200.0 * celsius,
         "the queued target is recorded last, so it must be the current target");
      T.Assert (Hardware_Target = 200.0 * celsius, "the hardware must heat to the current target");
      T.Assert
        (Dimensionless'(Prunt.JSON.Read (Status.JSON_Data).Get ("Heaters").Get ("Target").Get (+H'Image).Get) = 200.0,
         "the status must show the current target");
   end Test_Live_Target_Races_Queued_Target;

   procedure Test_Running_Thermistor_Status (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings   : User_Config;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner    : Mock_Planner;
      H          : constant Heater_Name := Heater_Name'First;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      function Has_Published_Thermistor return Boolean;
      function Published_Thermistor return Virtual_String;
      procedure Start_Heaters;
      --  Start an instance with Settings and then release it, as a restart does. The status collection outlives it.

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      function Has_Published_Thermistor return Boolean is
         Root : constant Prunt.JSON.JSON_Value := Prunt.JSON.Read (Status.JSON_Data);
      begin
         return
           Root.Has_Field ("Heaters")
           and then Root.Get ("Heaters").Has_Field ("Thermistor")
           and then Root.Get ("Heaters").Get ("Thermistor").Has_Field (+H'Image);
      end Has_Published_Thermistor;

      function Published_Thermistor return Virtual_String
      is (Prunt.JSON.Read (Status.JSON_Data).Get ("Heaters").Get ("Thermistor").Get (+H'Image).Get);

      procedure Start_Heaters is
         Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      begin
         Heater_Ref.Set (Create_Heater'Access);
         Module_Instance (Heater_Ref.Get.Element.all).Start (Heater_Ref.Weak, Planner);
      end Start_Heaters;
   begin
      --  Sequential, as the heater hardware and its hooks are shared by every heater test.
      T.Register (Parallelize => False);
      Sensor_Ref.Set (Create_Sensor'Access);
      Settings.Heaters (H) := (Kind => Enabled, Thermistor => Thermistor_Name'Last, others => <>);

      Unstarted : declare
         Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      begin
         Heater_Ref.Set (Create_Heater'Access);
         T.Assert
           (not Has_Published_Thermistor,
            "the thermistor must only be published once the heaters start, as a configuration with errors elsewhere "
            & "is initialized but never runs");
      end Unstarted;

      Start_Heaters;
      T.Assert
        (Published_Thermistor = +Thermistor_Name'Last'Image,
         "the status must name the thermistor the running heater is controlled by");

      Settings.Heaters (H) := (Kind => Disabled);
      Start_Heaters;
      T.Assert
        (Published_Thermistor = "",
         "a heater disabled after a restart must clear the thermistor the earlier run published");
   end Test_Running_Thermistor_Status;

   procedure Test_Wait_Follows_Live_Target (T : in out Trendy_Test.Operation'Class) is
      Device       : constant Module := (My_Modules.Module with null record);
      Tracker      : constant Blocking_Tracker_Registration.Module := (My_Modules.Module with null record);
      Status       : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection
          (["Heaters" => Device.Status_Schema, "Blocking_Tracker" => Tracker.Status_Schema]);
      Settings     : User_Config;
      Sensor_Ref   : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Tracker_Ref  : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater_Ref   : My_Modules.Module_Instance_Shared_Pointers.Ref;
      H            : constant Heater_Name := Heater_Name'First;
      Polls        : aliased Natural := 0;
      Live_Poll    : Natural := 0;
      --  The poll on which a wait run by Run_Wait gets the live target Live_Request, or 0 for none.
      Live_Request : Temperature := 0.0 * celsius;

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Tracker return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      procedure On_Poll (Poll : Positive);
      procedure Run_Wait
        (Target               : Temperature;
         Wait_Only_If_Heating : Boolean;
         Ramp_Duration        : Duration;
         Last_Poll            : Positive;
         Ended                : out Boolean);
      --  Run a heater wait as the step generator does, reporting cancellation from poll Last_Poll on. Ended is whether
      --  the wait ended before that.
      procedure Expect_Target (Value : Temperature; Message : String);
      --  Check that Value is the current target, on the hardware, and in the status.

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      function Create_Tracker return My_Modules.Module_Instance_Parent'Class is
         Data : Config.Config_Data;
      begin
         return Tracker.Initialize (Data, null, Status.Get_Emitter ("Blocking_Tracker"), null);
      end Create_Tracker;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               Tracker_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      procedure On_Poll (Poll : Positive) is
      begin
         if Poll = Live_Poll then
            Set_Live_Heater_Target (Heater_Ref, H, Live_Request);
         end if;
      end On_Poll;

      procedure Run_Wait
        (Target               : Temperature;
         Wait_Only_If_Heating : Boolean;
         Ramp_Duration        : Duration;
         Last_Poll            : Positive;
         Ended                : out Boolean)
      is
         Instance : Module_Instance renames Module_Instance (Heater_Ref.Get.Element.all);
         --  The instance is not started, so it has no reference to itself to put in the wait.
         Wait     : constant Heater_Temperature_Wait :=
           (Instance.Build_Temperature_Wait
              (H, Target, Wait_Only_If_Heating, Ramp_Duration, Ramp_Only_If_Heating => False)
            with delta Module_Instance_Ref => Heater_Ref);
         Context  : constant Polling_Block_End :=
           (Worker_Release_Test_Support.Idle_Block_End
            with
              Polls     => Polls'Unchecked_Access,
              On_Poll   => On_Poll'Unrestricted_Access,
              Last_Poll => Last_Poll);
      begin
         Polls := 0;
         Wait.Process_After_Block (Context);
         Ended := Polls < Last_Poll;
      end Run_Wait;

      procedure Expect_Target (Value : Temperature; Message : String) is
      begin
         T.Assert
           (Module_Instance (Heater_Ref.Get.Element.all).Recorded_Target (H).Target = Value,
            Message & ": current target");
         T.Assert (Hardware_Target = Value, Message & ": hardware target");
         T.Assert
           (Dimensionless'(Prunt.JSON.Read (Status.JSON_Data).Get ("Heaters").Get ("Target").Get (+H'Image).Get)
            = Value / celsius,
            Message & ": status target");
      end Expect_Target;
   begin
      --  Sequential, as the hardware target is shared by every heater test.
      T.Register (Parallelize => False);
      Sensor_Ref.Set (Create_Sensor'Access);
      Tracker_Ref.Set (Create_Tracker'Access);
      Settings.Heaters (H) := (Kind => Enabled, others => <>);
      Heater_Ref.Set (Create_Heater'Access);

      declare
         Sensor : Mock_Thermistors renames Mock_Thermistors (Sensor_Ref.Get.Element.all);
         Ended  : Boolean;
      begin
         --  M109 S200 and M109 R200 with a heater that settles at 150 °C, which the user then sets as the target.
         Sensor.Set_Temperature (150.0 * celsius);
         Live_Request := 150.0 * celsius;
         Live_Poll := 1;
         for Wait_Only_If_Heating in Boolean loop
            Run_Wait (200.0 * celsius, Wait_Only_If_Heating, 0.0, Last_Poll => 20, Ended => Ended);
            T.Assert (Ended, "a wait must end once the heater reaches a live target set during it");
            Expect_Target (150.0 * celsius, "a wait keeps a live target set during it");
         end loop;

         --  M190 S100 T60 from 50 °C, where the user holds the bed at 50 °C as the ramp starts.
         Sensor.Set_Temperature (50.0 * celsius);
         Live_Request := 50.0 * celsius;
         Run_Wait (100.0 * celsius, True, 60.0, Last_Poll => 20, Ended => Ended);
         T.Assert (Ended, "a live target must end a ramp and be waited for");
         Expect_Target (50.0 * celsius, "a ramp must not overwrite a live target");

         --  A live target set before a wait, or before a queued target, is replaced by it.
         Sensor.Set_Temperature (150.0 * celsius);
         Live_Poll := 0;
         Set_Live_Heater_Target (Heater_Ref, H, 150.0 * celsius);
         Process (Module_Instance (Heater_Ref.Get.Element.all).Build_Target_Command (H, 180.0 * celsius), 0);
         Expect_Target (180.0 * celsius, "a queued target replaces an earlier live target");
         Set_Live_Heater_Target (Heater_Ref, H, 150.0 * celsius);
         Run_Wait (200.0 * celsius, True, 0.0, Last_Poll => 3, Ended => Ended);
         T.Assert (not Ended, "a wait must not end at a live target set before it");
         Expect_Target (200.0 * celsius, "a wait replaces an earlier live target");
      end;
   end Test_Wait_Follows_Live_Target;

   procedure Test_Extrusion_Flow (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Heaters" => Device.Status_Schema]);
      Settings   : User_Config;
      Sensor_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner    : Mock_Planner;
      H          : constant Heater_Name := Heater_Name'First;
      E          : Length := 0.0 * mm;
      Index      : Command_Index := 100;
      Lead       : constant Command_Index := 2_000;
      --  0.1 s at the tests' 50 us interpolation time.

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class;
      function Create_Heater return My_Modules.Module_Instance_Parent'Class;
      procedure Feed (Rate : Velocity; Commands : Natural);
      --  Queue Commands commands moving E at Rate.

      function Create_Sensor return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Mock_Thermistors;
      end Create_Sensor;

      function Create_Heater return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize
              (Settings,
               No_Config_Data,
               Status.Get_Emitter ("Heaters"),
               Sensor_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
               [others => False]);
         end return;
      end Create_Heater;

      procedure Feed (Rate : Velocity; Commands : Natural) is
      begin
         for I in 1 .. Commands loop
            Index := Index + 1;
            E := E + Rate * (0.000_05 * s);
            Observe_Queued_Position (E, Index);
         end loop;
      end Feed;
   begin
      --  Sequential, as the heater hardware and its hooks are shared by every heater test.
      T.Register (Parallelize => False);
      Sensor_Ref.Set (Create_Sensor'Access);
      Settings.Heaters (H) := (Kind => Enabled, others => <>);
      Settings.Heaters (H).Extrusion :=
        (Kind              => Enabled,
         Filament_Diameter => 1.75 * mm,
         Lead_Time         => 0.1 * s,
         Retraction_Credit => 2.0 * mm,
         Target_Boost      => 0.0 * celsius * s / (mm * mm * mm));
      Heater_Ref.Set (Create_Heater'Access);
      Module_Instance (Heater_Ref.Get.Element.all).Start (Heater_Ref.Weak, Planner);
      Program_Input_Count := 0;

      Observe_Block_End (E, Index);
      T.Assert (Program_Input_Count = 1 and then Last_Program_Input_Value = 0.0, "a stop sends no flow");

      Feed (5.0 * mm / s, 2_000);
      T.Assert
        (Program_Input_Count = 2 and then abs (Last_Program_Input_Value - 5.0) < 1.0E-6,
         "the flow is measured over a window:" & Last_Program_Input_Value'Image);
      T.Assert
        (Last_Program_Input_Applies_From = 101,
         "the lead never reaches back before the run:" & Last_Program_Input_Applies_From'Image);

      Feed (5.0 * mm / s, 4_000);
      T.Assert (Program_Input_Count = 2, "an unchanged flow is not sent again");

      Feed (-10.0 * mm / s, 2_000);
      T.Assert (Program_Input_Count = 3 and then Last_Program_Input_Value = 0.0, "a retraction is no flow");
      Feed (10.0 * mm / s, 2_000);
      T.Assert (Program_Input_Count = 3, "pushing the retracted filament back in is free");

      Feed (4.0 * mm / s, 2_000);
      T.Assert
        (Program_Input_Count = 4 and then abs (Last_Program_Input_Value - 4.0) < 1.0E-6,
         "fresh filament is flow again:" & Last_Program_Input_Value'Image);
      T.Assert (Last_Program_Input_Applies_From = Index - Lead, "the flow takes effect a lead early");

      E := E + 500.0 * mm;
      Index := Index + 1;
      Observe_Queued_Position (E, Index);
      Feed (4.0 * mm / s, 1_999);
      T.Assert (Program_Input_Count = 4, "a jump of the position is not flow");

      Observe_Block_End (E, Index);
      T.Assert
        (Program_Input_Count = 5
         and then Last_Program_Input_Value = 0.0
         and then Last_Program_Input_Applies_From = Index - Lead,
         "a stop ends the flow, a lead early");

      Settings.Heaters (H).Extrusion := (Kind => Disabled);
      Heater_Ref.Set (Create_Heater'Access);
      Module_Instance (Heater_Ref.Get.Element.all).Start (Heater_Ref.Weak, Planner);
      Feed (5.0 * mm / s, 4_000);
      T.Assert (Program_Input_Count = 5, "a heater without extrusion gets no flow");
   end Test_Extrusion_Flow;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Cold_Extrusion'Unrestricted_Access,
          Test_Cold_Extrusion_Setpoints'Unrestricted_Access,
          Test_Bed_Wait_Ramp_Duration'Unrestricted_Access,
          Test_Estimation_State_And_Waits'Unrestricted_Access,
          Test_Heater_Release'Unrestricted_Access,
          Test_Live_Target_Races_Queued_Target'Unrestricted_Access,
          Test_Running_Thermistor_Status'Unrestricted_Access,
          Test_Wait_Follows_Live_Target'Unrestricted_Access,
          Test_Extrusion_Flow'Unrestricted_Access]);

end Prunt.Default_Modules.Heaters.Registration.Test;
