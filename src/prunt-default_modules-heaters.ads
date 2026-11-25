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
   --  the same time the hardware and the status end up with whichever target is recorded last. A heater wait that is
   --  running, such as M109, stops any ramp and waits for this target instead of its own, while a wait that starts
   --  later sets and waits for its own target as usual. During a pause the target also replaces the one that resuming
   --  would restore, so the user's choice outlasts the pause. Self_Ref must designate a Module_Instance of this
   --  package.

private

   Wait_Period : constant Duration := 0.1;

   type User_Config_Heater_PID is record
      --  Smooth, accurate temperature control using a PID (Proportional–Integral–Derivative) loop. Recommended for
      --  hotends and DC heated beds where rapid PWM switching is supported.

      --  TODO: Add an interactive PID response diagram showing how P, I, and D affect warm-up speed, overshoot,
      --  steady-state offset, and oscillation.

      Proportional_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Proportional gain (`Kp`). Drives heater power in proportion to how far the temperature is from the target.
      --  Higher values heat up faster and respond more quickly to changes, but too high a value causes overshoot and
      --  oscillation.

      Integral_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Integral gain (`Ki`). Accumulates small remaining temperature error over time so the heater settles right on
      --  the target instead of sitting slightly below it. Too high a value causes slow overshoot and ringing.

      Derivative_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Derivative gain (`Kd`). Slows the heater down as temperature approaches the target quickly, damping
      --  overshoot. Too high a value amplifies sensor noise.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Bang_Bang is record
      --  Simple on/off temperature control. The heater turns fully on when the temperature drops below
      --  `target - Hysteresis / 2` and turns fully off when it rises above `target + Hysteresis / 2`.
      --
      --  Useful for slow AC heated beds driven by mechanical relays or zero-crossing SSRs where fast PWM is not
      --  appropriate.

      --  TODO: Add a temperature-vs-time diagram illustrating the bang-bang deadband (target ± Hysteresis / 2) and
      --  heater on/off switching cycles.

      Hysteresis : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 0.0 * celsius;
      --  Total width of the temperature band around the target where the heater keeps its current on/off state.
      --  Larger values switch the relay less often (reducing wear), while smaller values hold a tighter temperature.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method_Kind is (PID, Bang_Bang) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method (Kind : User_Config_Heater_Control_Method_Kind := PID) is record
      --  Choose how Prunt regulates this heater's power: smooth **PID** control (recommended for most heaters) or
      --  simple on/off **Bang Bang** control.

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
      --  Choose what happens to this heater's target temperature while a print is paused. With a standby target,
      --  resuming sets the target back to the one from before the pause and waits until the heater has heated up to
      --  it. Setting a target on the status page during the pause replaces the one that resuming sets.

      case Kind is
         when Keep_Target =>
            --  Keep heating at the current target temperature while paused. Best for heated beds so the print does
            --  not detach.
            null;

         when Set_Pause_Target =>
            --  Switch to a lower standby temperature (or `0 °C` to turn off) while paused to prevent filament from
            --  oozing or cooking in the nozzle.
            Target : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 0.0 * celsius;
            --  Target temperature to hold while paused (`0 °C` turns the heater off).
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   function Pause_Target_For_Heater (Action : User_Config_Heater_Pause_Action) return Temperature
   with Pre => Action.Kind in Set_Pause_Target;
   --  Return the pause target.

   type User_Config_Cold_Extrusion_Prevention_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cold_Extrusion_Prevention (Kind : User_Config_Cold_Extrusion_Prevention_Kind := Disabled) is record
      --  Prevent the extruder from moving (forward or retracting) while this heater is too cold, protecting your
      --  extruder gears and hotend from trying to push solid filament.
      --
      --  Enable this only for hotend heaters, not heated beds or chambers.

      case Kind is
         when Disabled =>
            --  Allow extruder motion regardless of this heater's temperature.
            null;

         when Enabled =>
            Minimum_Temperature : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 170.0 * celsius;
            --  Lowest measured temperature at which the extruder is allowed to move (typically `170 °C` for PLA/PETG).
            --  Commands that try to move E below this temperature raise an error; during a pause park, E simply stays
            --  in place instead of faulting, and resuming from a park that moved E waits, still parked, until this
            --  temperature is reached.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater (Kind : User_Config_Heater_Kind := Disabled) is record
      --  Settings and thermal-runaway safety limits for a single heater output.

      case Kind is
         when Disabled =>
            --  Keep this heater off and unavailable for use.
            null;

         when Enabled =>
            Thermistor : Thermistor_Name := Thermistor_Name'First;
            --  Temperature sensor measuring this heater. Configure and enable the sensor under
            --  [Thermistors](config:Thermistors.Thermistors) first.

            Safe_Below : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 70.0 * celsius;
            --  Temperature below which the heater is considered cool and safe when switched off (`0 °C` target). If a
            --  switched-off heater stays above this temperature without cooling down, the firmware raises a fault to
            --  catch stuck-on MOSFETs or miswired heaters.

            Check_Gain_Time : Time range 0.0 * s .. 1.0E100 * s := 20.0 * s;
            --  Time window used by thermal-runaway protection while heating up. If the heater is below target, its
            --  temperature must climb by at least `Check Minimum Gain` within this many seconds to prove the heater
            --  is working properly.
            --
            --  Increase this for slow, high-mass heated beds (for example, `60 s` or more).

            Check_Minimum_Gain : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 2.0 * celsius;
            --  Minimum temperature rise required within `Check Gain Time` while heating up to reset the thermal
            --  fault check.

            Check_Maximum_Cumulative_Error : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 120.0 * celsius;
            --  Maximum allowed sum of temperature error accumulated over time when the heater is outside
            --  `Check Hysteresis` and not making progress toward the target.
            --
            --  Once the accumulated error exceeds this limit, the firmware treats the heater as failed (for example, a
            --  detached thermistor or dead heater cartridge) and triggers an emergency stop. Higher values allow more
            --  tolerance for slow heaters or big cooling-fan blasts, while lower values catch faults faster.

            --  TODO: Add a timeline diagram/animation illustrating thermal-runaway detection: temperature vs target,
            --  the Check_Hysteresis band, Check_Minimum_Gain within Check_Gain_Time resetting the error counter, and
            --  faulting when accumulated error reaches Check_Maximum_Cumulative_Error.

            Check_Hysteresis : Temperature range 0.0 * celsius .. 1.0E100 * celsius := 3.0 * celsius;
            --  How close to the target temperature (`target ± Check Hysteresis`) the heater must be to count as "at
            --  target". Used both by thermal fault checking and by wait commands (`M109 R`, `M190 R`, `M191 R`).

            Control_Method : User_Config_Heater_Control_Method := (others => <>);
            --  Temperature regulation algorithm for this heater (`PID` or `Bang Bang`).

            Cold_Extrusion_Prevention : User_Config_Cold_Extrusion_Prevention := (others => <>);
            --  Block extruder movement when this heater is below a safe melting temperature.

            Pause_Action : User_Config_Heater_Pause_Action := (others => <>);
            --  Whether to hold the current temperature or switch to a standby target while paused.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Array is array (Heater_Name) of User_Config_Heater
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config_Default_Heater_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Default_Heater (Kind : User_Config_Default_Heater_Kind := Disabled) is record
      --  Assign one of your enabled heaters to this role for G-code commands.

      case Kind is
         when Disabled =>
            --  No heater is assigned to this role. G-code commands targeting it will raise an error.
            null;

         when Enabled =>
            Heater : Heater_Name := Heater_Name'First;
            --  Enabled heater to control for this role.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Gcode_Defaults is record
      Hotend : User_Config_Default_Heater := (others => <>);
      --  Heater controlled by hotend commands ([M104](gcode:Heaters.Set_Hotend_Temperature) and
      --  [M109](gcode:Heaters.Wait_For_Hotend_Temperature_Heat)).

      Bed : User_Config_Default_Heater := (others => <>);
      --  Heater controlled by heated-bed commands ([M140](gcode:Heaters.Set_Bed_Temperature) and
      --  [M190](gcode:Heaters.Wait_For_Bed_Temperature_Heat)).

      Chamber : User_Config_Default_Heater := (others => <>);
      --  Heater controlled by heated-chamber commands ([M141](gcode:Heaters.Set_Chamber_Temperature) and
      --  [M191](gcode:Heaters.Wait_For_Chamber_Temperature_Heat)).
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

   type Atomic_Temperature is new Temperature with Atomic, Volatile;

   type Target_Generation is mod 2**64;
   --  Counts the targets recorded for a heater as current.

   type Atomic_Target_Generation is new Target_Generation with Atomic, Volatile;

   type Atomic_Heater_Target_Array is array (Heater_Name) of Atomic_Temperature;

   type Atomic_Heater_Generation_Array is array (Heater_Name) of Atomic_Target_Generation;

   type Atomic_Heater_Targets is record
      Values           : Atomic_Heater_Target_Array;
      Generations      : Atomic_Heater_Generation_Array;
      Live_Values      : Atomic_Heater_Target_Array;
      Live_Generations : Atomic_Heater_Generation_Array;
   end record;
   --  The target last applied to each heater's hardware, and the count of targets recorded for it. The step generator
   --  writes these while moving, so they are not part of the module's protected state. The record is there because a
   --  generic formal type can not be matched by an array with atomic components.
   --
   --  Live_Values and Live_Generations hold the target last set by Set_Live_Heater_Target and the count of such
   --  targets, which a running heater wait follows. Only Record_Live_Target writes them, so unlike Generations their
   --  count never misses a target.

   package Atomic_Heater_Target_Pointers is new Limited_Shared_Pointers (Atomic_Heater_Targets);

   type Heater_Target_Command is new Extra_Corner_Data with record
      Current_Targets : Atomic_Heater_Target_Pointers.Ref;
      Heater          : Heater_Name;
      Target_Status   : Status_Manager.Lock_Free_Dimensionless_Setter;
      Target          : Temperature;
   end record;

   overriding
   procedure Process (This : Heater_Target_Command; Last_Command_Index : Command_Index);
   --  Set the given heater to the given temperature, update the status value, and record the target as the heater's
   --  current target. This does not wait for the temperature to be reached. The step generator calls this while
   --  moving, so it must not make protected calls.

   type Heater_Temperature_Wait is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Current_Targets                 : Atomic_Heater_Target_Pointers.Ref;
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
   --  Set the target, ramping it if asked, and wait for the selected heater to reach it. A live target set during the
   --  wait ends any ramp and replaces the target that is set and waited for, while one set before the wait started is
   --  replaced by the wait's own target.

   overriding
   function Describe_Block_End (This : Heater_Temperature_Wait) return Block_End_Description;
   --  The wait depends on the heater's temperature, so its duration is unknown. A ramp that always runs sets the
   --  least it can take.

   type Heater_Target_Array is array (Heater_Name) of Temperature;

   type Recorded_Heater_Target is record
      Target     : Temperature;
      Generation : Target_Generation;
   end record;
   --  A heater's current target and the count of current targets recorded for it so far.

   procedure Set_Current_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name; Target : Temperature);
   --  Record Target as the current target of Heater and count it. Lock-free. It writes the target before the count,
   --  and the step generator and the module's protected operations both call it, so two calls at once can count one
   --  target.

   function Get_Current_Targets (Targets : Atomic_Heater_Target_Pointers.Ref) return Heater_Target_Array;
   --  Lock-free. Each element is read atomically, but the array as a whole is not a single snapshot.

   function Get_Recorded_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name) return Recorded_Heater_Target;
   --  Lock-free. Reads the count before the target, so the target is at least as new as the count.

   procedure Set_Live_Target (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name; Target : Temperature);
   --  Record Target as the latest live target of Heater and count it. Lock-free, and writes the target before the
   --  count. Only Record_Live_Target may call this, so that no two calls overlap.

   function Get_Live_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name) return Recorded_Heater_Target;
   --  Lock-free. Reads the count before the target, so the target is at least as new as the count.

   procedure Set_Hotend_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Target temperature in °C (for example, `M104 S210`, or `M104 S0` to turn off).
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M104");
   --  Set the hotend target temperature and keep running immediately without waiting for it to heat up or cool down.
   --
   --  Use `S0` to turn the hotend off. To pause until the temperature is reached, use `M109`.
   --
   --  Marlin differences: The `B`, `F`, and `I` parameters are not supported.

   procedure Wait_For_Hotend_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Target temperature in °C (for example, `M109 S210`).
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M109");
   --  Set the hotend target temperature and wait until it heats up to at least `S`.
   --
   --  If the hotend is already at or above `S`, this command does not wait for it to cool down. Use `M109 R` to wait
   --  for both heating and cooling. Setting the hotend's target on the status page while this command waits makes it
   --  wait for that target instead.
   --
   --  Marlin differences: The `B`, `F`, and `I` parameters are not supported.

   procedure Wait_For_Hotend_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      --  Target temperature in °C (for example, `M109 R180`).
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M109");
   --  Set the hotend target temperature and wait until it reaches `R` (within the heater's `Check Hysteresis` band),
   --  whether heating up or cooling down. Setting the hotend's target on the status page while this command waits
   --  makes it wait for that target instead.
   --
   --  Marlin differences: The `B`, `F`, and `I` parameters are not supported.

   procedure Set_Bed_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Target temperature in °C (for example, `M140 S60`, or `M140 S0` to turn off).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M140");
   --  Set the heated bed target temperature and keep running immediately without waiting for it to heat up or cool
   --  down.
   --
   --  Use `S0` to turn the bed off. To pause until the temperature is reached, use `M190`.
   --
   --  Marlin differences: The `I` parameter is not supported.

   procedure Set_Chamber_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Target temperature in °C (for example, `M141 S50`, or `M141 S0` to turn off).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M141");
   --  Set the chamber heater target temperature and keep running immediately without waiting for it to heat up or
   --  cool down.
   --
   --  Use `S0` to turn the chamber heater off. To pause until the temperature is reached, use `M191`.

   procedure Wait_For_Bed_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Target temperature in °C (for example, `M190 S60`).
      T        : Dimensionless := 0.0
      --  Optional ramp duration in seconds. Gradually raises the target from the current temperature to `S` over this
      --  time (for example, `M190 S100 T300` to warm up gently over 5 minutes).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M190");
   --  Set the heated bed target temperature and wait until it heats up to at least `S`.
   --
   --  If the bed is already at or above `S`, this command continues immediately without cooling or ramping. When `T`
   --  is given and the bed is below `S`, Prunt linearly ramps the target temperature from the current temperature up
   --  to `S` over `T` seconds. Setting the bed's target on the status page while this command ramps or waits ends the
   --  ramp and makes it wait for that target instead.
   --
   --  Marlin differences: The `I` parameter is not supported, and `T` works for heating as well as cooling.

   --  TODO: Add a temperature-vs-time diagram illustrating M190 linear temperature ramping with the T parameter vs
   --  step heating without T.

   procedure Wait_For_Bed_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      --  Target temperature in °C (for example, `M190 R60`).
      T        : Dimensionless := 0.0
      --  Optional ramp duration in seconds. Gradually moves the target from the current temperature to `R` over this
      --  time (for example, `M190 R40 T600` to cool down slowly over 10 minutes).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M190");
   --  Set the heated bed target temperature and wait until it reaches `R` (within the heater's `Check Hysteresis`
   --  band), whether heating up or cooling down.
   --
   --  When `T` is given, Prunt linearly ramps the target temperature from the current temperature to `R` over `T`
   --  seconds before waiting for the bed to settle at `R`. Setting the bed's target on the status page while this
   --  command ramps or waits ends the ramp and makes it wait for that target instead.
   --
   --  Marlin differences: The `I` parameter is not supported, and `T` works for both heating and cooling.

   procedure Wait_For_Chamber_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Target temperature in °C (for example, `M191 S50`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M191");
   --  Set the chamber heater target temperature and wait until it heats up to at least `S`.
   --
   --  If the chamber is already at or above `S`, this command does not wait for it to cool down. Use `M191 R` to wait
   --  for both heating and cooling. Setting the chamber heater's target on the status page while this command waits
   --  makes it wait for that target instead.

   procedure Wait_For_Chamber_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless
      --  Target temperature in °C (for example, `M191 R45`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M191");
   --  Set the chamber heater target temperature and wait until it reaches `R` (within the heater's `Check Hysteresis`
   --  band), whether heating up or cooling down. Setting the chamber heater's target on the status page while this
   --  command waits makes it wait for that target instead.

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

      procedure Record_Planned_Target (Heater : Heater_Name; Target : Temperature);
      --  Called by G-code handlers only after successfully queuing a target. Pause/resume commands leave the primary
      --  planned targets unchanged; execution updates Current_Targets separately.

      procedure Prepare_Live_Target
        (Heater        : Heater_Name;
         Target        : Temperature;
         Target_Status : out Status_Manager.Lock_Free_Dimensionless_Setter);
      --  Check Target as Validate_Target does and return the status setter for Heater, for Set_Live_Heater_Target.

      procedure Record_Live_Target (Heater : Heater_Name; Target : Temperature; Recorded : out Recorded_Heater_Target);
      --  Record a target that Set_Live_Heater_Target sets on the hardware as the current and planned target, as the
      --  live target that a running heater wait follows, and as the target that resuming restores when a pause has
      --  saved one. Recorded is the current target after this.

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
      Status_Emitter                       : Status_Manager.Status_Emitter;
      Target_Status_Setters                : Heater_Target_Status_Setters;
      Current_Targets                      : Atomic_Heater_Target_Pointers.Ref;
      --  Shared with the queued target commands, which update it when executed. Set by Initialize.
      Planned_Targets                      : Heater_Target_Array := [others => 0.0 * celsius];
      Pause_Targets                        : Heater_Target_Array := [others => 0.0 * celsius];
      Pause_Targets_Valid                  : Boolean := False;
   end Module_Instance;

end Prunt.Default_Modules.Heaters;
