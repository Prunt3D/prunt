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
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Fans;
with Prunt.Default_Modules.Thermistors;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Finalization;
private with Ada.Real_Time;
private with Prunt.Limited_Shared_Pointers;
private with Prunt.Thermal_Control;
private with Prunt.Thermal_Tuning;

generic
   Heater_Hardware : My_Controller_Generic_Types.Heater_Hardware_Parameters_Array_Type;
   with package Thermistors_Module is new Default_Modules.Thermistors (Thermistor_Hardware => <>);
   with package Blocking_Tracker_Module is new Default_Modules.Blocking_Tracker;
   with package Fans_Module is new Default_Modules.Fans (Fan_Hardware => <>);
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   Interpolation_Time : Time;
package Prunt.Default_Modules.Heaters is

   use My_Controller_Generic_Types;

   function Extrusion_Is_Allowed return Boolean;
   --  Lock-free real-time query of the temperature sampler's cached permission.

   procedure Observe_Queued_Position (E_Position : Length; Index : Command_Index);
   --  The step generator calls this for every command it queues, with the E position sent to the hardware. Heaters
   --  whose control models extrusion get the planned filament flow from it, a lead time early, see
   --  docs/thermal_control.md. Lock-free: it only uses atomics and Set_Program_Input.

   procedure Observe_Block_End (Next_E_Position : Length; Last_Index : Command_Index);
   --  The step generator calls this at the stop ending each block, before the next block's commands. The flow drops
   --  to 0 there, and the next block may start from a different E position, such as after a position reset.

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
     and Estimation_State_Handler with private
   with Annotate => (Prunt_Config, Module_Instance);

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

   package Control is new Prunt.Thermal_Control (My_Controller_Generic_Types.Thermal_Programs);
   package Tuning is new Prunt.Thermal_Tuning (Control);

   Wait_Period : constant Duration := 0.1;

   type User_Config_Heater_PID_Form is (Positional_PID, Velocity_PID) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_PID_Anti_Windup is (Clamp_Integral, Conditional_Integration)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_PID is record
      --  Smooth, accurate temperature control using a PID (Proportional–Integral–Derivative) loop. Recommended for
      --  DC heated beds and for hotends where you do not want to tune a model. Tune the gains with
      --  [M303](gcode:Heaters.Tune_PID).

      --  TODO: Add an interactive PID response diagram showing how P, I, and D affect warm-up speed, overshoot,
      --  steady-state offset, and oscillation.

      Proportional_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Proportional gain (`Kp`), in duty per °C. Drives heater power in proportion to how far the temperature is
      --  from the target. Higher values heat up faster and respond more quickly to changes, but too high a value
      --  causes overshoot and oscillation.

      Integral_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Integral gain (`Ki`), in duty per °C per second. Accumulates small remaining temperature error over time so
      --  the heater settles right on the target instead of sitting slightly below it. Too high a value causes slow
      --  overshoot and ringing.

      Derivative_Scale : Dimensionless range 0.0 .. 1.0E100 := 0.0;
      --  Derivative gain (`Kd`), in duty seconds per °C. Slows the heater down as temperature approaches the target
      --  quickly, damping overshoot. Too high a value amplifies sensor noise.

      Form : User_Config_Heater_PID_Form := Positional_PID;
      --  **Positional PID** works out the duty from the error, its integral and its derivative every cycle.
      --  **Velocity PID** adds the change of those terms to the duty applied in the last cycle, so the integral can
      --  not wind up while the heater is saturated.

      Anti_Windup : User_Config_Heater_PID_Anti_Windup := Clamp_Integral;
      --  How a positional PID keeps its integral from winding up. **Clamp Integral** keeps the integral term within 0
      --  to 100 % duty. **Conditional Integration** stops integrating while the duty is beyond 0 to 100 % and the
      --  error would push it further.

      Setpoint_Weight : Dimensionless range 0.0 .. 1.0 := 1.0;
      --  How much of a target change the proportional term sees at once. Below 1 the heater overshoots less after a
      --  target change without responding more slowly to disturbances: the proportional term sees this share of the
      --  change at first and the rest over the integral time (`Kp / Ki`), so the held temperature is the same. It has
      --  no effect without an integral gain. The derivative term always acts on the temperature alone.

      Derivative_Filter_Time : Time range 0.0 * s .. 1.0E100 * s := 0.0 * s;
      --  Time constant of a low-pass filter on the derivative term, which keeps sensor noise out of the heater power.
      --  `0 s` turns the filter off.

      Flow_Feed_Forward : Duty_Per_Flow range 0.0 * s / (mm * mm * mm) .. 1.0E100 * s / (mm * mm * mm) :=
        0.0 * s / (mm * mm * mm) with Annotate => (Prunt_Config, Unit, "s / (mm * mm * mm)", "per mm³/s");
      --  Duty added per unit of volumetric extrusion flow, as RepRapFirmware's `M309 S`. Only used when the heater's
      --  `Extrusion` setting is enabled.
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

   type User_Config_Heater_MPC_Fan_Kind is (No_Effect, Cools_Heater) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_MPC_Fan (Kind : User_Config_Heater_MPC_Fan_Kind := No_Effect) is record
      --  Whether this fan blows on the heater block, such as a part cooling fan blowing on a hotend, and how much heat
      --  it then takes away. [M306 T](gcode:Heaters.Tune_Model) measures these values.

      case Kind is
         when No_Effect =>
            --  The fan does not change how fast the heater loses heat. A fan that is always on, such as a hotend's
            --  heatsink fan, belongs here too, since its cooling is part of the ambient transfer coefficient.
            null;

         when Cools_Heater =>
            --  The fan cools the heater block more the faster it runs. Only fans with a dynamic duty cycle can be
            --  chosen, and at most four per heater.
            Transfer_At_25  : Thermal_Conductance range 0.0 * watt / celsius .. 1.0E100 * watt / celsius :=
              0.0 * watt / celsius with Annotate => (Prunt_Config, Unit, "watt / celsius", "W/K");
            --  Extra heat transfer from the block to the room with this fan at 25 % duty, on top of the transfer with
            --  every fan off.
            Transfer_At_50  : Thermal_Conductance range 0.0 * watt / celsius .. 1.0E100 * watt / celsius :=
              0.0 * watt / celsius with Annotate => (Prunt_Config, Unit, "watt / celsius", "W/K");
            --  As above, at 50 % duty.
            Transfer_At_75  : Thermal_Conductance range 0.0 * watt / celsius .. 1.0E100 * watt / celsius :=
              0.0 * watt / celsius with Annotate => (Prunt_Config, Unit, "watt / celsius", "W/K");
            --  As above, at 75 % duty.
            Transfer_At_100 : Thermal_Conductance range 0.0 * watt / celsius .. 1.0E100 * watt / celsius :=
              0.0 * watt / celsius with Annotate => (Prunt_Config, Unit, "watt / celsius", "W/K");
            --  As above, at 100 % duty. Between these points the transfer is interpolated linearly, from 0 at 0 %.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_MPC_Fan_Array is array (Fan_Name) of User_Config_Heater_MPC_Fan
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Ambient_Kind is (Fixed_Temperature, Thermistor)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Ambient (Kind : User_Config_Heater_Ambient_Kind := Fixed_Temperature) is record
      --  The temperature of the air around the heater, which heat is lost to. Unlike Marlin, Prunt does not adjust
      --  this to cover model errors: it learns those as a separate unexplained loss.

      case Kind is
         when Fixed_Temperature =>
            --  Assume the room stays at one temperature.
            Room_Temperature : Temperature range -100.0 * celsius .. 1.0E100 * celsius := 25.0 * celsius;
            --  The room temperature to assume.

         when Thermistor =>
            --  Read the air temperature from a thermistor, such as a chamber sensor. Configure and enable it under
            --  [Thermistors](config:Thermistors.Thermistors) first.
            Ambient_Thermistor : Thermistor_Name := Thermistor_Name'First;
            --  The thermistor that measures the air around the heater.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Supply_Compensation_Kind is (Disabled, Enabled)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Supply_Compensation (Kind : User_Config_Heater_Supply_Compensation_Kind := Disabled) is
   record
      --  Correct the heater power for the supply voltage, which the board measures. A heater's power goes with the
      --  square of its voltage, so a 5 % sag costs about 10 % of its power.

      case Kind is
         when Disabled =>
            --  Assume the heater always gets its nominal voltage.
            null;

         when Enabled =>
            Nominal_Voltage : Voltage range 1.0 * volt .. 1.0E100 * volt := 24.0 * volt;
            --  The voltage at which the heater delivers `Heater Power`.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_PTC_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_PTC (Kind : User_Config_Heater_PTC_Kind := Disabled) is record
      --  Model a heater whose power falls as it heats, such as a PTC ceramic heater.

      case Kind is
         when Disabled =>
            --  The heater's power does not depend on its temperature, as with a normal cartridge.
            null;

         when Enabled =>
            Coefficient           : Inverse_Temperature range 0.0 / celsius .. 1.0E100 / celsius := 0.0 / celsius with
              Annotate => (Prunt_Config, Unit, "1.0 / celsius", "/K");
            --  The power is `Heater Power / (1 + Coefficient × (temperature − Reference Temperature))`, as Marlin's
            --  `M306 L`.
            Reference_Temperature : Temperature range -100.0 * celsius .. 1.0E100 * celsius := 20.0 * celsius;
            --  The temperature at which the heater delivers `Heater Power`, as Marlin's `M306 Q`.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Model_Check_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Model_Check (Kind : User_Config_Heater_Model_Check_Kind := Enabled) is record
      --  Fault when the measured temperature departs from what the model predicts, which catches a thermistor that has
      --  fallen out of the block or a missing silicone sock much sooner than the thermal runaway checks above, which
      --  still apply.

      case Kind is
         when Disabled =>
            --  Rely on the thermal runaway checks alone.
            null;

         when Enabled =>
            Threshold  : Temperature range 0.1 * celsius .. 1.0E100 * celsius := 20.0 * celsius;
            --  How far the model may drift from the measured temperature over `Time Limit` before the firmware turns
            --  the heaters off. The model is pulled toward the measurements all the time and learns unexplained loss,
            --  so this counts how far it had to be pulled plus what the learnt loss explains: a heating rate that is
            --  wrong by `Threshold / Time Limit` (`2 °C/s` by default) trips it after about `Time Limit`, while a loss
            --  at `Maximum Unexplained Loss` alone counts as that loss over the block heat capacity
            --  (`10 W / 16.7 J/K`, `0.6 °C/s`). A hotend heating at full power with its thermistor out of the block is
            --  wrong by about the heater power over the block heat capacity (`40 W / 16.7 J/K`, `2.4 °C/s`). An
            --  untuned model on a powerful heater can be wrong by that much too, so tune with `M306 T` first.
            Time_Limit : Time range 0.1 * s .. 1.0E100 * s := 10.0 * s;
            --  The time over which the drift is counted. Use a longer time for a slow heater such as a bed.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   subtype Density is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", -3),
     Annotate => (Prunt_Config, Unit, "gram / (1000.0 * mm * mm * mm)", "g/cm³");

   type User_Config_Heater_MPC is record
      --  Model predictive control, after Marlin's MPC: Prunt models how heat flows from the heater into the heater
      --  block, from the block into the room, fans and filament, and from the block into the thermistor, and plans the
      --  power that brings the modelled block to its target. It compensates for fans and extrusion before the
      --  thermistor sees them. Recommended for hotends. Measure the model with [M306 T](gcode:Heaters.Tune_Model)
      --  after choosing the fans below.

      Heater_Power : Power range 0.001 * watt .. 1.0E100 * watt := 40.0 * watt;
      --  The heater's power at full duty, from its rating (for example `40 W`). Tuning does not measure this, and the
      --  other values scale with it.

      Block_Heat_Capacity : Heat_Capacity range 0.001 * joule / celsius .. 1.0E100 * joule / celsius :=
        16.7 * joule / celsius with Annotate => (Prunt_Config, Unit, "joule / celsius", "J/K");
      --  Energy to warm the heater block by 1 °C, as Marlin's `M306 C`. Measured by `M306 T`.

      Sensor_Responsiveness : Frequency range 0.0001 * hertz .. 1.0E100 * hertz := 0.22 * hertz with
        Annotate => (Prunt_Config, Unit, "hertz", "/s");
      --  How fast the thermistor follows the block: the share of the difference it closes per second, as Marlin's
      --  `M306 R`. Measured by `M306 T`.

      Ambient_Transfer : Thermal_Conductance range 0.0 * watt / celsius .. 1.0E100 * watt / celsius :=
        0.068 * watt / celsius with Annotate => (Prunt_Config, Unit, "watt / celsius", "W/K");
      --  Heat lost from the block to the room per °C above ambient with every fan off, as Marlin's `M306 A`. Measured
      --  by `M306 T`.

      Fans : User_Config_Heater_MPC_Fan_Array := [others => <>];
      --  Which fans blow on this heater, and how much heat each takes away.

      Ambient : User_Config_Heater_Ambient := (others => <>);
      --  Where the room temperature comes from.

      Filament_Density : Density range 0.0 * gram / (mm * mm * mm) .. 1.0E100 * gram / (mm * mm * mm) :=
        1.24 * gram / (1000.0 * mm * mm * mm) with
        Annotate => (Prunt_Config, Unit, "gram / (1000.0 * mm * mm * mm)", "g/cm³");
      --  Density of the filament, for the heat it takes as it melts (for example `1.24 g/cm³` for PLA, `1.27` for
      --  PETG, `1.04` for ABS). Only used when the heater's `Extrusion` setting is enabled.

      Filament_Specific_Heat :
        Specific_Heat_Capacity range 0.0 * joule / (gram * celsius) .. 1.0E100 * joule / (gram * celsius) :=
          1.8 * joule / (gram * celsius) with Annotate => (Prunt_Config, Unit, "joule / (gram * celsius)", "J/(g·K)");
      --  Specific heat of the filament (for example `1.8 J/(g·K)` for PLA, `1.2` for PETG, `2.0` for ABS and nylon).

      Response_Time : Time range 0.01 * s .. 1.0E100 * s := 2.0 * s;
      --  The time over which the controller plans to bring the block to its target, as Marlin's fixed 2 seconds.
      --  Longer is gentler.

      Smoothing_Rate : Frequency range 0.001 * hertz .. 1.0E100 * hertz := 0.83 * hertz with
        Annotate => (Prunt_Config, Unit, "hertz", "/s");
      --  How fast the model is pulled toward the measured temperature, as a share per second. Lower values make the
      --  power steadier with a noisy thermistor but follow real changes more slowly. Unlike Marlin's per-cycle
      --  smoothing factor, this does not depend on how often the board runs the control.

      Loss_Adaptation_Time : Time range 0.1 * s .. 1.0E100 * s := 20.0 * s;
      --  Time over which the controller learns heat loss that the model does not explain, such as a draught, while
      --  the heater is not saturated.

      Maximum_Unexplained_Loss : Dimensionless range 0.0 .. 1.0 := 0.25;
      --  The largest unexplained loss the controller may learn, as a share of `Heater Power` (`0.25` is 25 %).

      Power_Temperature_Variation : User_Config_Heater_PTC := (others => <>);
      --  Whether the heater's power changes with its temperature.

      Supply_Voltage_Compensation : User_Config_Heater_Supply_Compensation := (others => <>) with
        Annotate => (Prunt_Config, Present_When, "Heater_Hardware (Index_?).Reports_Supply_Voltage");
      --  Whether to correct the heater power for the measured supply voltage.

      Model_Check : User_Config_Heater_Model_Check := (others => <>);
      --  Whether to fault when the temperature departs from the model.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method_Kind is (PID, Bang_Bang, MPC) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Control_Method (Kind : User_Config_Heater_Control_Method_Kind := PID) is record
      --  Choose how Prunt regulates this heater's power: smooth **PID** control, simple on/off **Bang Bang** control,
      --  or **MPC**, which plans the power from a model of the heater. The board runs whichever you choose itself.

      case Kind is
         when PID =>
            PID : User_Config_Heater_PID;

         when Bang_Bang =>
            Bang_Bang : User_Config_Heater_Bang_Bang;

         when MPC =>
            MPC : User_Config_Heater_MPC;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Extrusion_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Heater_Extrusion (Kind : User_Config_Heater_Extrusion_Kind := Disabled) is record
      --  Tell this heater's control about the filament the extruder pushes through it, so that it can heat ahead of
      --  extrusion. Enable this only for hotends.

      case Kind is
         when Disabled =>
            --  The control does not know about extrusion and only reacts once the temperature drops.
            null;

         when Enabled =>
            Filament_Diameter : Length range 0.1 * mm .. 1.0E100 * mm := 1.75 * mm;
            --  Diameter of the filament.
            Lead_Time         : Time range 0.0 * s .. 10.0 * s := 0.0 * s;
            --  How long before the filament moves the control learns of it. Prunt knows the planned extrusion ahead,
            --  so a lead of about the heater's lag (for example `1 s`) lets the heater add power before a fast move
            --  starts instead of after the nozzle has cooled. The lead never reaches back past a stop, and the board
            --  only sees it as far ahead as its command buffer reaches.
            Retraction_Credit : Length range 0.0 * mm .. 1.0E100 * mm := 10.0 * mm;
            --  How much retracted filament can be pushed back in without costing heat, since it is still warm. Further
            --  feeding is fresh filament again. This caps how much a long retraction or an unload can credit back.
            Target_Boost      :
              Temperature_Per_Flow
                range 0.0 * celsius * s / (mm * mm * mm) .. 1.0E100 * celsius * s / (mm * mm * mm) :=
                0.0 * celsius * s / (mm * mm * mm) with
              Annotate => (Prunt_Config, Unit, "celsius * s / (mm * mm * mm)", "°C per mm³/s");
            --  Raise the controlled target with the volumetric flow, as RepRapFirmware's `M309 T`: at high flow the
            --  plastic leaves the nozzle cooler than the block, so a higher block temperature keeps the melt steady.
            --  `0` turns this off. The boost follows the flow with the same lead time.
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
            --  Temperature regulation algorithm for this heater (`PID`, `Bang Bang` or `MPC`).

            Extrusion : User_Config_Heater_Extrusion := (others => <>);
            --  Whether this heater's control knows about the planned extrusion through it.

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

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config, reporting heater settings that its thermistors, fans, hardware or
   --  defaults rule out, and register Config_Data so that M500 saves tuning results.

   type Status_Target is array (Heater_Name) of Dimensionless;

   type Status_Thermistor is array (Heater_Name) of Virtual_String;

   type Status_Current is array (Heater_Name) of Dimensionless;

   type Status_Duty is array (Heater_Name) of Dimensionless;

   type Module_Status is record
      Target     : Status_Target with Annotate => (Prunt_Config, Unit, "°C");
      --  Requested target temperature of heater ?
      Thermistor : Status_Thermistor;
      --  Thermistor that heater ? is controlled by in the running configuration, or empty if the heater is disabled. A
      --  saved change to the configuration only shows here once the server restarts with it.
      Current    : Status_Current with
        Annotate => (Prunt_Config, Unit, "A"),
        Annotate => (Prunt_Config, Present_When, "Heater_Hardware (Index).Get_Current /= null");
      --  Last measured load current of heater ?. Reported even when disabled; the hardware may average measurements
      --  over time.
      Duty       : Status_Duty with
        Annotate => (Prunt_Config, Unit, "×"),
        Annotate => (Prunt_Config, Present_When, "Heater_Hardware (Index).Get_Duty_Cycle /= null");
      --  The duty that the board's control applies to heater ? now, from 0 to 1.
   end record
   with Annotate => (Prunt_Config, Root_Status);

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

   procedure Tune_PID
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Target temperature in °C to tune at (for example, `M303 S210`).
      E        : Dimensionless := 0.0;
      --  Heater: `0` for the hotend, `-1` for the bed and `-2` for the chamber.
      C        : Gcode_Arguments.Argument_Integer := 5;
      --  Number of symmetric relay cycles to measure, at least 3.
      R        : Virtual_String := "Ziegler_Nichols"
      --  Tuning rule to apply, in quotes: `"Ziegler_Nichols"`, `"Some_Overshoot"`, `"No_Overshoot"`,
      --  `"Tyreus_Luyben"` or `"Cohen_Coon"`.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M303");
   --  Tune a PID heater with an adaptive relay test and apply the new gains at once.
   --
   --  The heater must be set to PID control. Once motion stops, the heater switches between two duties around the
   --  target, and Prunt moves the middle duty until the oscillation is symmetric (Taysom and Sorensen's adaptive
   --  relay), which removes the bias that heat loss gives a plain relay test. It then measures the ultimate gain and
   --  period over `C` symmetric cycles, prints the gains of every rule and applies those of `R`. The heater is off
   --  afterwards. Send [M500](gcode:Config_Saving.Save_Settings) to save the gains.
   --
   --  Marlin differences: The `U` and `D` parameters are not supported, the gains are always applied, and `R`
   --  chooses the tuning rule.

   procedure Tune_Model
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      T        : Gcode_No_Value;
      --  Flag with no value (`M306 T`) that starts tuning.
      S        : Dimensionless := 200.0;
      --  Temperature in °C to hold while measuring heat loss (for example, `M306 T S210`).
      E        : Dimensionless := 0.0
      --  Heater: `0` for the hotend, `-1` for the bed and `-2` for the chamber.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M306");
   --  Measure an MPC heater's model and apply it at once.
   --
   --  The heater must be set to MPC control, with the fans that blow on it chosen. Once motion stops, Prunt cools the
   --  heater toward ambient (with those fans on), heats it at full power, lets it coast, then holds `S` while it
   --  measures the heat loss with every fan off and with each fan at 25, 50, 75 and 100 %. It then fits the block heat
   --  capacity, sensor responsiveness, ambient transfer and fan curves to the whole run. The heater and those fans
   --  are off afterwards. Park the nozzle where it prints, near the bed, before tuning a hotend. This takes about 10
   --  minutes for a hotend. Send [M500](gcode:Config_Saving.Save_Settings) to save the model.
   --
   --  Marlin differences: Only `T` is supported. The hold temperature is `S`, not a fixed 200 °C, and the fit uses
   --  the whole run rather than three samples.

   type Dummy_Type is null record;

   type Fan_Inversion is array (Fan_Name) of Boolean;
   --  Whether each fan's hardware duty is 1 minus its speed.

   function Control_Program
     (Config : User_Config_Heater; Heater : Heater_Name; Inverted : Fan_Inversion) return Control.Thermal_Program
   with Pre => Config.Kind = Enabled;
   --  The program that runs Config's control method on the board. Raises Control.Program_Too_Large or
   --  Constraint_Error for settings it can not compile.

   function To_Heater_Parameters
     (Config : User_Config_Heater; Heater : Heater_Name; Inverted : Fan_Inversion) return Heater_Parameters;
   --  Convert a heater configuration.

   function Cooling_Fan_Count (Config : User_Config_Heater_MPC) return Natural;
   --  The number of fans that Config says cool the heater.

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

   type Heater_Reading_Setters is record
      Current : Heater_Current_Status_Setters;
      Duty    : Heater_Current_Status_Setters;
   end record;

   task type Current_Reporter is
      entry Start (Setters : Heater_Reading_Setters);
      entry Stop;
   end Current_Reporter;
   --  Reports each heater's measured current and applied duty, where the hardware gives them.

   type Current_Reporter_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Reporter : Current_Reporter;
   end record;

   overriding
   procedure Finalize (Object : in out Current_Reporter_Wrapper);

   package Current_Reporter_Pointers is new Prunt.Limited_Shared_Pointers (Current_Reporter_Wrapper);

   type Tuning_Kind is (PID_Tuning, Model_Tuning);

   type Cooling_Fan_List is array (Tuning.Fan_Index) of Fan_Name;

   type Heater_Tuning_Run is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Thermistors_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Fans_Module_Instance_Ref        : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Current_Targets                 : Atomic_Heater_Target_Pointers.Ref;
      Target_Status                   : Status_Manager.Lock_Free_Dimensionless_Setter;
      Heater                          : Heater_Name;
      Assigned_Thermistor             : Thermistor_Name;
      Safety                          : Heater_Parameters (Program_Kind);
      --  The heater's safety checks, with whatever program, for the tuning programs.
      Kind                            : Tuning_Kind;
      Target                          : Temperature;
      Maximum_Temperature             : Temperature;
      Cycles                          : Positive;
      Rule                            : Tuning.PID_Tuning_Rule;
      Fan_Count                       : Natural;
      Fans                            : Cooling_Fan_List;
      Ambient_From_Thermistor         : Boolean;
      Ambient_Thermistor              : Thermistor_Name;
      Ambient_Value                   : Temperature;
      Model_Base                      : Control.MPC_Settings;
   end record;

   overriding
   procedure Process_After_Block (This : Heater_Tuning_Run; Context : Block_End_Context'Class);
   --  Run the tuning, applying the result to the heater if it succeeds, and leave the heater off with its configured
   --  control. A tuning that fails or is cancelled logs why and changes nothing.

   overriding
   function Describe_Block_End (This : Heater_Tuning_Run) return Block_End_Description;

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
         Config_Data_In                      : Prunt.Config.Config_Data;
         Status_Emitter_In                   : Status_Manager.Status_Emitter;
         Thermistors_Module_Instance_In      : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Blocking_Tracker_Module_Instance_In : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Fans_Module_Instance_In             : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Inverted_In                         : Fan_Inversion);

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

      function Build_Tuning_Run
        (Heater : Heater_Name;
         Kind   : Tuning_Kind;
         Target : Temperature;
         Cycles : Positive;
         Rule   : Tuning.PID_Tuning_Rule) return Heater_Tuning_Run;
      --  Check that Heater can be tuned so, raising Gcode_Bad_Inputs_Error if not, and return the run.

      procedure Apply_Tuned_PID (Heater : Heater_Name; Gains : Tuning.PID_Gains);
      --  Make Gains the heater's PID gains, in its configuration for M500 and on the hardware.

      procedure Apply_Tuned_Model (Heater : Heater_Name; Model : Tuning.Fitted_Model);
      --  Make Model the heater's MPC model, in its configuration for M500 and on the hardware.

      procedure Restore_Control (Heater : Heater_Name);
      --  Load the heater's configured control program again, after tuning.

      function Heater_For_Index (E : Dimensionless) return Heater_Name;
      --  The heater that M303 and M306 select with E.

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
      Reading_Setters                      : Heater_Reading_Setters;
      Config                               : User_Config;
      Config_Data                          : Prunt.Config.Config_Data;
      Self_Ref                             : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Fans_Module_Instance_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Inverted                             : Fan_Inversion := [others => False];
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
