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

pragma Extensions_Allowed (On);

with Ada.Tags;
with Prunt.Config;
with Prunt.Default_Modules.Blocking_Tracker;
with Prunt.Default_Modules.Thermistors;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Finalization;
private with Ada.Real_Time;
private with Prunt.Limited_Shared_Pointers;

generic
   Heater_Hardware : My_Controller_Generic_Types.Heater_Hardware_Parameters_Array_Type;
   with package Thermistors_Module is new Default_Modules.Thermistors (Thermistor_Hardware => <>);
   with package Blocking_Tracker_Module is new Default_Modules.Blocking_Tracker;
package Prunt.Default_Modules.Heaters is

   use My_Controller_Generic_Types;

   type Module is new My_Modules.Module with null record;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class;
   --  Return the configuration schema.

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map;
   --  Return the status schema.

   function Extrusion_Is_Allowed return Boolean;
   --  Lock-free real-time query of the temperature sampler's cached permission.

   type Module_Instance_Interface is synchronized interface;

   function Heater_Is_Enabled_In_Config (This : Module_Instance_Interface; Heater : Heater_Name) return Boolean
   is abstract;
   --  Return whether Heater is enabled.

   function Assigned_Thermistor (This : Module_Instance_Interface; Heater : Heater_Name) return Thermistor_Name
   is abstract;
   --  Raises `Constraint_Error` if the heater is not enabled.

   function Get_Heater_Parameters (This : Module_Instance_Interface; Heater : Heater_Name) return Heater_Parameters
   is abstract;
   --  Return Heater's control parameters.

   type Module_Instance (<>) is synchronized
     new My_Modules.Module_Instance
     and Module_Instance_Interface
     and Pause_Handler
     and Extrusion_Setpoint_Validator
     and Cancellation_Handler
     and Estimation_State_Handler with private;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class;
   --  Create a module instance.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Dispatch a G-code command.

   procedure Set_Live_Heater_Target
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Heater : Heater_Name; Target : Temperature);
   --  Set the target temperature of Heater on the hardware at once, without the G-code queue or the motion planner,
   --  for the web interface. The target is checked as M104 checks it, and Gcode_Bad_Inputs_Error is raised with the
   --  reason if it fails. G-code queued earlier that sets a target still takes effect when it runs, and if it runs at
   --  the same time the hardware and the status end up with whichever target is recorded last. During a pause the
   --  target also replaces the one that resuming would restore, so the user's choice outlasts the pause. Self_Ref must
   --  designate a Module_Instance of this package.

private

   Wait_Period : constant Duration := 0.1;

   type User_Config_Heater_PID is record
      --  Use PID control for this heater.

      Proportional_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Scale for the proportional term.

      Integral_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Scale for the integral term.

      Derivative_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Scale for the derivative term.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Bang_Bang is record
      --  Use bang-bang control for this heater. Bang-bang control turns on when the temperature drops below the
      --  setpoint minus half the hysteresis value, and turns off when the temperature rises above the setpoint plus
      --  half the hysteresis value.

      Hysteresis : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 0.0 * celsius;
      --  This is the temperature range around the setpoint within which the heater will not change its state. A larger
      --  hysteresis will result in less frequent switching, but larger temperature swings.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method_Kind is (PID, Bang_Bang) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method (Kind : User_Config_Heater_Control_Method_Kind := PID) is record
      --  Select how this heater is controlled.

      case Kind is
         when PID =>
            PID : User_Config_Heater_PID;

         when Bang_Bang =>
            Bang_Bang : User_Config_Heater_Bang_Bang;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Pause_Action_Kind is (Keep_Target, Set_Pause_Target)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Pause_Action (Kind : User_Config_Heater_Pause_Action_Kind := Keep_Target) is record
      --  Select what happens to this heater while the printer is paused.

      case Kind is
         when Keep_Target =>
            --  Leave the current heater target unchanged while paused.
            null;

         when Set_Pause_Target =>
            Target : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 0.0 * celsius;
            --  Heater target to use while paused.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   function Pause_Target_For_Heater (Action : User_Config_Heater_Pause_Action) return Temperature
   with Pre => Action.Kind in Set_Pause_Target;
   --  Return the pause target.

   type User_Config_Cold_Extrusion_Prevention_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cold_Extrusion_Prevention (Kind : User_Config_Cold_Extrusion_Prevention_Kind := Disabled) is record
      --  Require this heater to be hot before moving the extruder in either direction. Generally this should only be
      --  enabled for hotends.

      case Kind is
         when Disabled =>
            null;

         when Enabled =>
            Minimum_Temperature : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 170.0 * celsius;
            --  Extruder motion raises an error below this measured temperature, except that a pause park leaves the
            --  extruder where it is instead.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater (Kind : User_Config_Heater_Kind := Disabled) is record
      --  This section contains the configuration for a single heater.

      case Kind is
         when Disabled =>
            --  Disable this heater. The output remains off and the heater cannot be used.
            null;

         when Enabled =>
            Thermistor : Thermistor_Name := Thermistor_Name'First;
            --  Select the thermistor used to measure this heater's temperature.

            Safe_Below : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 70.0 * celsius;
            --  Temperature below which this heater is considered safe while switched off. The firmware raises an error
            --  if the heater is above this temperature and not cooling down for an extended period when it should be.

            Check_Gain_Time : Time range 0.0 * s .. 1.0E100 * s := 20.0 * s;
            --  Time window used when checking that the heater is gaining temperature.

            Check_Minimum_Gain : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 2.0 * celsius;
            --  Minimum temperature rise required within the gain time to reset the cumulative error counter.

            Check_Maximum_Cumulative_Error : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 120.0 * celsius;
            --  Maximum accumulated temperature error allowed before the heater is treated as failed.

            --  TODO: Above needs a better description.

            Check_Hysteresis : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 3.0 * celsius;
            --  Temperature range around the target where the heater is considered on target for fault checking.

            Control_Method : User_Config_Heater_Control_Method := (others => <>);
            --  Select the control method for this heater.

            Cold_Extrusion_Prevention : User_Config_Cold_Extrusion_Prevention := (others => <>);
            --  Configure the minimum measured temperature for extruder motion.

            Pause_Action : User_Config_Heater_Pause_Action := (others => <>);
            --  Select the target to use while paused. Targets changed for pause are restored during resume.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Array is array (Heater_Name) of User_Config_Heater
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config_Default_Heater_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Default_Heater (Kind : User_Config_Default_Heater_Kind := Disabled) is record
      --  Select the heater used for the related g-code commands.

      case Kind is
         when Disabled =>
            null;

         when Enabled =>
            Heater : Heater_Name := Heater_Name'First;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Gcode_Defaults is record
      Hotend : User_Config_Default_Heater := (others => <>);
      --  Heater used for hotend temperature g-code commands.

      Bed : User_Config_Default_Heater := (others => <>);
      --  Heater used for bed temperature g-code commands.

      Chamber : User_Config_Default_Heater := (others => <>);
      --  Heater used for chamber temperature g-code commands.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Heaters        : User_Config_Heater_Array := [others => <>] with
        Annotate => (Prunt_Config, Category, "heating", "Heating & sensors", 50);
      Gcode_Defaults : User_Config_Gcode_Defaults := (others => <>) with
        Annotate => (Prunt_Config, Category, "heating", "Heating & sensors", 50);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Build_Schema return Config.Config_Property_Maps.Map;
   --  Build the configuration schema.

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config;
   --  Convert validated configuration data.

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config);
   --  Store the configuration in Data.

   type Heater_Target_Status_Setters is array (Heater_Name) of Status_Manager.Lock_Free_Dimensionless_Setter;

   type Heater_Target_Command is new Extra_Corner_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater              : Heater_Name;
      Target_Status       : Status_Manager.Lock_Free_Dimensionless_Setter;
      Target              : Temperature;
   end record;

   overriding
   procedure Process (This : Heater_Target_Command; Last_Command_Index : Command_Index);
   --  Set the given heater to the given temperature and update the status value. This does not wait for the
   --  temperature to be reached.

   type Heater_Temperature_Wait is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Heater                          : Heater_Name;
      Target_Status                   : Status_Manager.Lock_Free_Dimensionless_Setter;
      Thermistors_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Assigned_Thermistor             : Thermistor_Name;
      Target                          : Temperature;
      Check_Hysteresis                : Temperature;
      Wait_Only_If_Heating            : Boolean;
      Ramp_Duration                   : Duration;
      --  Zero for no ramp. This is a Duration rather than a Time so that the G-code handler, which can reject the
      --  command, does the conversion instead of the step generator.
      Ramp_Only_If_Heating            : Boolean;
   end record;

   overriding
   procedure Process_After_Block (This : Heater_Temperature_Wait; Context : Block_End_Context'Class);
   --  Wait for the selected heater.

   overriding
   function Describe_Block_End (This : Heater_Temperature_Wait) return Block_End_Description;
   --  The wait depends on the heater's temperature, so its duration is unknown. A ramp that always runs sets the
   --  least it can take.

   type Heater_Target_Array is array (Heater_Name) of Temperature;

   type Target_Generation is mod 2**64;
   --  Counts the targets recorded for a heater as current.

   type Heater_Target_Generation_Array is array (Heater_Name) of Target_Generation;

   type Recorded_Heater_Target is record
      Target     : Temperature;
      Generation : Target_Generation;
   end record;
   --  A heater's current target and the count of current targets recorded for it so far.

   procedure Set_Hotend_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Hotend target temperature in Celsius.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M104");
   --  Set the hotend target temperature and continue without waiting for the hotend to reach the given temperature.
   --
   --  This command differs from Marlin in that the B, F, and I parameters are not available.

   procedure Wait_For_Hotend_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Hotend target temperature in Celsius.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M109");
   --  Set the hotend target temperature and wait for the hotend to go over the given temperature. This only waits
   --  for the hotend to heat up, it does not wait for the hotend to cool down.
   --
   --  This command differs from Marlin in that the B, F, and I parameters are not available.

   procedure Wait_For_Hotend_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      --  Hotend target temperature in Celsius.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M109");
   --  Set the hotend target temperature and wait for the hotend to reach the given temperature. This applies to
   --  heating or cooling.
   --
   --  This command differs from Marlin in that the B, F, and I parameters are not available.

   procedure Set_Bed_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Bed target temperature in Celsius.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M140");
   --  Set the bed target temperature and continue without waiting for the bed to reach the given temperature.
   --
   --  This command differs from Marlin in that the I parameter is not available.

   procedure Set_Chamber_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Chamber target temperature in Celsius.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M141");
   --  Set the chamber target temperature and continue without waiting for the chamber to reach the given
   --  temperature.

   procedure Wait_For_Bed_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Bed target temperature in Celsius.
      T        : Dimensionless := 0.0
      --  If present then spread out heating over this many seconds.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M190");
   --  Set the bed target temperature and wait for the bed to go over the given temperature. This only waits for the
   --  bed to heat up, it does not wait for the bed to cool down.
   --
   --  If the T parameter is present then heating will be performed as a linear interpolation over the given time
   --  starting from the current temperature. If the temperature is already over the target temperature then no
   --  interpolation will be performed.
   --
   --  This command differs from Marlin in that the I parameter is not available and the T parameter is available
   --  for heating as well as cooling.

   procedure Wait_For_Bed_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      --  Bed target temperature in Celsius.
      T        : Dimensionless := 0.0
      --  If present then spread out heating over this many seconds.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M190");
   --  Set the bed target temperature and wait for the bed to reach the given temperature. This applies to
   --  heating or cooling.
   --
   --  If the T parameter is present then heating or cooling will be performed as a linear interpolation over the
   --  given time starting from the current temperature.
   --
   --  This command differs from Marlin in that the I parameter is not available and the T parameter is available
   --  for heating as well as cooling.

   procedure Wait_For_Chamber_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Chamber target temperature in Celsius.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M191");
   --  Set the chamber target temperature and wait for the chamber to go over the given temperature. This only waits
   --  for the chamber to heat up, it does not wait for the chamber to cool down.

   procedure Wait_For_Chamber_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless
      --  Chamber target temperature in Celsius.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M191");
   --  Set the chamber target temperature and wait for the chamber to reach the given temperature. This applies to
   --  heating or cooling.

   type Dummy_Type is null record;

   function To_Heater_Parameters (Config : User_Config_Heater) return Heater_Parameters;
   --  Convert a heater configuration.

   function Ramp_Duration_Parameter (T : Dimensionless) return Duration;
   --  Convert the T parameter of M190 to a ramp duration, rejecting values which do not convert to zero or a positive
   --  Duration.

   Extrusion_Sample_Period       : constant Duration := 0.05;
   Extrusion_Permission_Lifetime : constant Duration := 0.5;
   Extrusion_Allowed_Until       : Ada.Real_Time.Time := Ada.Real_Time.Time_Last
   with Atomic;
   --  Time_Last disables the guard. Time_First denies extrusion.

   function Extrusion_Temperature_Is_Safe
     (Settings : User_Config; Thermistors_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) return Boolean;
   --  Sensor access for the background sampler only.

   task type Extrusion_Temperature_Monitor is
      entry Start (Settings : User_Config; Thermistors_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref);
      entry Stop;
   end Extrusion_Temperature_Monitor;

   type Extrusion_Temperature_Monitor_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Monitor : Extrusion_Temperature_Monitor;
   end record;

   overriding
   procedure Finalize (Object : in out Extrusion_Temperature_Monitor_Wrapper);

   package Extrusion_Temperature_Monitor_Pointers is new
     Prunt.Limited_Shared_Pointers (Extrusion_Temperature_Monitor_Wrapper);

   type Heater_Current_Status_Setters is array (Heater_Name) of Status_Manager.Lock_Free_Dimensionless_Setter;

   task type Current_Reporter is
      entry Start (Setters : Heater_Current_Status_Setters);
      entry Stop;
   end Current_Reporter;

   type Current_Reporter_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Reporter : Current_Reporter;
   end record;

   overriding
   procedure Finalize (Object : in out Current_Reporter_Wrapper);

   package Current_Reporter_Pointers is new Prunt.Limited_Shared_Pointers (Current_Reporter_Wrapper);

   type Heaters_Estimation_State is new Estimation_State with record
      Targets : Heater_Target_Array;
   end record;
   --  The planned targets, which extrusion is validated against.

   protected type Module_Instance is new My_Modules.Module_Instance
   and Module_Instance_Interface
   and Pause_Handler
   and Extrusion_Setpoint_Validator
   and Cancellation_Handler
   and Estimation_State_Handler with
      procedure Initialize
        (Config_In                           : User_Config;
         Status_Emitter_In                   : Status_Manager.Status_Emitter;
         Thermistors_Module_Instance_In      : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Blocking_Tracker_Module_Instance_In : My_Modules.Module_Instance_Shared_Pointers.Ref);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Finalize;

      overriding
      procedure Handle_Pause (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class);

      overriding
      procedure Handle_Resume (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class);

      function Build_Target_Command (Heater : Heater_Name; Target : Temperature) return Heater_Target_Command;

      procedure Record_Heater_Target (Heater : Heater_Name; Target : Temperature);
      --  Record a queued target that has been set on the hardware as the current target.

      procedure Record_Planned_Target (Heater : Heater_Name; Target : Temperature);
      --  Called by G-code handlers only after successfully queuing a target. Pause/resume commands leave the primary
      --  planned targets unchanged; execution updates Current_Targets separately.

      procedure Prepare_Live_Target
        (Heater        : Heater_Name;
         Target        : Temperature;
         Target_Status : out Status_Manager.Lock_Free_Dimensionless_Setter);
      --  Check Target as Validate_Target does and return the status setter for Heater, for Set_Live_Heater_Target.

      procedure Record_Live_Target (Heater : Heater_Name; Target : Temperature; Recorded : out Recorded_Heater_Target);
      --  Record a target that Set_Live_Heater_Target sets on the hardware as the current and planned target, and as
      --  the target that resuming restores when a pause has saved one. Recorded is the current target after this.

      function Recorded_Target (Heater : Heater_Name) return Recorded_Heater_Target;
      --  Return the current target of Heater.

      overriding
      procedure Validate_Extrusion_Setpoints;

      overriding
      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position);

      overriding
      function Capture_Estimation_State return Estimation_State'Class;

      overriding
      procedure Restore_Estimation_State (State : Estimation_State'Class; Planner : Planner_Interface'Class);

      procedure Save_Pause_Targets;

      function Get_Pause_Targets return Heater_Target_Array;

      procedure Clear_Pause_Targets;

      --  TODO: PID and autotune.

      overriding
      function Heater_Is_Enabled_In_Config (Heater : Heater_Name) return Boolean;

      overriding
      function Assigned_Thermistor (Heater : Heater_Name) return Thermistor_Name;

      overriding
      function Get_Heater_Parameters (Heater : Heater_Name) return Heater_Parameters;

      procedure Set_Blocking_Tracker (Value : Virtual_String);

      procedure Clear_Blocking_Tracker;

      function Get_Config return User_Config;

      function Build_Temperature_Wait
        (Heater               : Heater_Name;
         Target               : Temperature;
         Wait_Only_If_Heating : Boolean;
         Ramp_Duration        : Duration;
         Ramp_Only_If_Heating : Boolean) return Heater_Temperature_Wait;

      function Validate_Target (Heater : Heater_Name; Target : Temperature) return Dummy_Type;

      function Get_Default_Heater (Selection : User_Config_Default_Heater; Display_Name : String) return Heater_Name;
   private
      Started                              : Boolean := False;
      Monitor                              : Extrusion_Temperature_Monitor_Pointers.Ref;
      Current_Reporting                    : Current_Reporter_Pointers.Ref;
      Current_Status_Setters               : Heater_Current_Status_Setters;
      Config                               : User_Config;
      Self_Ref                             : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Thermistors_Module_Instance_Ref      : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Blocking_Tracker_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Target_Status_Setters                : Heater_Target_Status_Setters;
      Current_Targets                      : Heater_Target_Array := [others => 0.0 * celsius];
      Current_Target_Generations           : Heater_Target_Generation_Array := [others => 0];
      Planned_Targets                      : Heater_Target_Array := [others => 0.0 * celsius];
      Pause_Targets                        : Heater_Target_Array := [others => 0.0 * celsius];
      Pause_Targets_Valid                  : Boolean := False;
   end Module_Instance;

end Prunt.Default_Modules.Heaters;
