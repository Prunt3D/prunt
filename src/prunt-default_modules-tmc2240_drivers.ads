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

with Ada.Exceptions;
with Ada.Tags;
with Prunt.Config;
with Prunt.Default_Modules.Motor_Drivers;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types;      use Prunt.Module_Types;
with Prunt.Status_Manager;
with Prunt.TMC_Types;         use Prunt.TMC_Types;
with Prunt.TMC_Types.TMC2240; use Prunt.TMC_Types.TMC2240;

private with Ada.Finalization;
private with Prunt.Limited_Shared_Pointers;

generic
   Motor_Hardware : My_Controller_Generic_Types.Motor_Hardware_Parameters_Array_Type;
   with package Motor_Drivers_Module is new Default_Modules.Motor_Drivers;
   with procedure Report_Recoverable_Error (Occurrence : Ada.Exceptions.Exception_Occurrence);
   --  Report a driver communication failure that ends the run as a recoverable error, so that Prunt can be reloaded
   --  without a restart. The module then raises Hardware_Communication_Error, as a hardware callback does after
   --  reporting a failure.
package Prunt.Default_Modules.TMC2240_Drivers is

   type Homing_Detector_Kind is (No_Homing_Detector, StallGuard2_Homing_Detector, StallGuard4_Homing_Detector);

   type Homing_Driver_Parameters (Kind : Homing_Detector_Kind := No_Homing_Detector) is record
      Motor         : Motor_Name := Motor_Name'First;
      Enable_Filter : Boolean := False;
      case Kind is
         when No_Homing_Detector =>
            null;

         when StallGuard2_Homing_Detector =>
            SG2_Threshold : Integer range -64 .. 63;

         when StallGuard4_Homing_Detector =>
            SG4_Threshold : Natural range 0 .. 255;
      end case;
   end record;

   type Module_Instance_Interface is limited interface;

   procedure Configure_Homing (This : in out Module_Instance_Interface; Parameters : Homing_Driver_Parameters)
   is abstract;
   --  Save the motor's normal homing registers, unless they are already saved, and install the settings for the
   --  StallGuard detector that Parameters selects. Does nothing if Parameters has no detector. If the driver does not
   --  confirm a register access, report the failure as recoverable and raise Hardware_Communication_Error.

   procedure Restore_After_Homing (This : in out Module_Instance_Interface; Parameters : Homing_Driver_Parameters)
   is abstract;
   --  Write back the registers that Configure_Homing saved for the motor, if any. Does nothing if Parameters has no
   --  detector. Fails as Configure_Homing does if the driver does not confirm a register access.

   function StealthChop2_Is_Enabled_In_Config (This : Module_Instance_Interface; Motor : Motor_Name) return Boolean
   is abstract;
   --  Return whether Motor is a TMC2240 motor whose configuration enables StealthChop2. StallGuard4 only works in
   --  StealthChop2.

   function SpreadCycle_Is_Selected_In_Config (This : Module_Instance_Interface; Motor : Motor_Name) return Boolean
   is abstract;
   --  Return whether Motor is a TMC2240 motor whose configuration selects the SpreadCycle chopper in CHM. StallGuard2
   --  only works in SpreadCycle.

   function StallGuard_Capture_Is_Supported (Motor : Motor_Name) return Boolean
   is (Motor_Hardware (Motor).Kind = TMC2240_UART_Kind
       and then Motor_Hardware (Motor).TMC2240_Start_Capture /= null
       and then Motor_Hardware (Motor).TMC2240_Stop_Capture /= null);
   --  Return whether the board can capture Motor's StallGuard results.

   procedure Begin_StallGuard_Capture (This : in out Module_Instance_Interface; Parameters : Homing_Driver_Parameters)
   is abstract;
   --  Install the homing settings as Configure_Homing does and start capturing the motor's StallGuard result:
   --  SG4_RESULT for StallGuard4 and DRV_STATUS for StallGuard2. Call it from a block-end handler before the motion to
   --  capture, as Configure_Homing is called. Raises Constraint_Error if Parameters has no StallGuard detector, if
   --  StallGuard_Capture_Is_Supported is False for its motor, or if a capture is already running. Raises
   --  Hardware_Communication_Error, with no capture running, if the board did not confirm the start.

   procedure End_StallGuard_Capture
     (This : in out Module_Instance_Interface; Motor : Motor_Name; Result : out TMC2240_Capture)
   is abstract;
   --  Stop the capture that Begin_StallGuard_Capture started for Motor and return it. The homing settings stay
   --  installed until Restore_After_Homing. Raises Constraint_Error if no capture of Motor is running.

   function StallGuard_Capture_Steps_Per_Read
     (This : Module_Instance_Interface; Parameters : Homing_Driver_Parameters) return Positive
   is abstract;
   --  Return the steps that Parameters' motor moves between the reads of a capture that Begin_StallGuard_Capture
   --  starts with Parameters, which are the steps between the driver's updates of the result it reads. Returns 1 if
   --  that motor is not a TMC2240 motor.

   type Module_Instance (<>) is synchronized
     new My_Modules.Module_Instance
     and Module_Instance_Interface
     and Cancellation_Handler with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   type User_Config_SpreadCycle_Derived is record
      --  Automatically calculate optimal **SpreadCycle** chopper timings from your supply voltage and stepper motor's
      --  datasheet values.
      --
      --  **Recommended** whenever you know your motor's phase inductance and resistance. If you don't have a
      --  datasheet, switch to `Manual` and leave the default values.

      Input_Voltage : Voltage range 6.5 * volt .. 40.0 * volt := 24.0 * volt;
      --  Power supply voltage feeding the motor driver (typically `12 V` or `24 V`—not the motor's rated voltage).
      --
      --  At startup, Prunt measures the actual driver supply voltage and stops with an error if it differs from this
      --  setting by more than 10%.

      Phase_Inductance : Inductance range 0.000_000_1 * millihenry .. 1_000_000.0 * millihenry :=
        0.000_000_1 * millihenry;
      --  Inductance per coil from your stepper motor's datasheet, in millihenries (`mH`). Double-check the datasheet
      --  units before entering this value.

      Phase_Resistance : Resistance range 0.000_000_1 * ohm .. 1_000_000.0 * ohm := 0.000_000_1 * ohm;
      --  DC resistance per coil from your stepper motor's datasheet, in ohms (`Ω`).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_SpreadCycle_Manual is record
      --  Set **SpreadCycle** hysteresis parameters manually.
      --
      --  **For most users:** Use `Derived` mode if you have your motor's datasheet, or keep the defaults below if you
      --  don't. Manual tuning requires an oscilloscope and familiarity with the TMC2240 datasheet; poor values can
      --  cause noisy motion, lost steps, or overheating.

      --  TODO: Add a SpreadCycle coil-current waveform diagram showing HSTRT, HEND, TOFF, and TBL phases.

      HSTRT : User_Config_Integer range 1 .. 8 := 6;
      --  SpreadCycle hysteresis start value (`1` to `8`; default `6`). Enter the effective hysteresis value directly,
      --  not the raw register encoding. See the TMC2240 datasheet for tuning details.

      HEND : User_Config_Integer range -3 .. 12 := -1;
      --  SpreadCycle hysteresis end / offset value (`-3` to `12`; default `-1`). Enter the effective value directly,
      --  not the raw register encoding. See the TMC2240 datasheet for tuning details.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_SpreadCycle_Kind is (Derived, Manual);

   type User_Config_SpreadCycle (Kind : User_Config_SpreadCycle_Kind := Derived) is record
      --  Choose whether Prunt calculates SpreadCycle chopper timings automatically (**Derived**, recommended when
      --  motor coil inductance and resistance are known) or uses **Manual** values.

      case Kind is
         when Derived =>
            Derived : User_Config_SpreadCycle_Derived;

         when Manual =>
            Manual : User_Config_SpreadCycle_Manual;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Constant_Off_Time is record
      --  Configure the legacy **Constant Off-Time** chopper mode (advanced).
      --
      --  There is no automatic tuning for this mode. Use **SpreadCycle** unless you have a specific reason to prefer
      --  constant off-time chopping.

      DISFDCC : Boolean := False;
      --  Disable current-comparator termination of the fast-decay cycle (advanced). Leave disabled unless tuning with
      --  the TMC2240 datasheet.

      OFFSET : User_Config_Integer range -3 .. 12 := -1;
      --  Sine-wave current offset (`-3` to `12`; default `-1`). Enter the effective value directly, not the raw
      --  register encoding. See the TMC2240 datasheet for details.

      TFD : User_Config_Integer range 0 .. 15 := 5;
      --  Fast-decay time setting (`0` to `15`; default `5`), written to `FD3` and `HSTRT_TFD210` in `CHOPCONF`. See
      --  the TMC2240 datasheet for details.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_CHM_Kind is (SpreadCycle, Constant_Off_Time);

   type User_Config_CHM (Kind : User_Config_CHM_Kind := SpreadCycle) is record
      --  Choose the chopper mode that regulates coil current when **StealthChop2** is disabled or when motor speed
      --  exceeds `TPWMTHRS` (unless overridden at high speed by `VHIGHCHM` above `THIGH`).
      --
      --  **SpreadCycle** is recommended for almost all 3D printers: it delivers strong torque with smooth, low-noise
      --  operation. **Constant Off-Time** is an older mode that generally performs worse.

      case Kind is
         when SpreadCycle =>
            SpreadCycle : User_Config_SpreadCycle;

         when Constant_Off_Time =>
            Constant_Off_Time : User_Config_Constant_Off_Time;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_StealthChop2_Enabled is record
      --  Fine-tuning settings for **StealthChop2**. For almost all printers, only `TPWMTHRS` needs adjustment; leave
      --  the remaining settings at their defaults with auto-tuning enabled.

      TPWMTHRS : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 1.0E100 * mm / s;
      --  Speed threshold where the driver switches from quiet **StealthChop2** to the chopper mode chosen under `CHM`
      --  (usually **SpreadCycle**) for higher torque at speed.
      --
      --  The default (`1E100`) keeps StealthChop2 active at all speeds. Set to `0` if you want SpreadCycle during
      --  normal printing while keeping StealthChop2 enabled for StallGuard4 homing (during StallGuard4 homing, this
      --  threshold is ignored so StealthChop2 always stays active).

      --  TODO: Add a velocity-band diagram showing how motor speed crosses TPWMTHRS (StealthChop2 -> CHM) and THIGH
      --  (enabling VHIGHFS / VHIGHCHM), and noting how StallGuard2/4 homing temporarily overrides these bands.

      PWM_OFS : TMC_Types.Unsigned_8 := 29;
      --  Fixed starting amplitude for StealthChop2 PWM (`0–255`; default `29`). Leave at `29` with `PWM AUTOSCALE`
      --  enabled so the driver tunes this automatically.

      PWM_GRAD : TMC_Types.Unsigned_8 := 0;
      --  Velocity-dependent StealthChop2 PWM amplitude (`0–255`; default `0`). Leave at `0` with `PWM AUTOGRAD`
      --  enabled so the driver tunes this automatically.

      PWM_FREQ : TMC_Types.TMC2240.PWM_Freq_Type := Freq_683;
      --  StealthChop2 PWM carrier frequency, expressed in half TMC clock cycles (about `40 ns` each). The default
      --  `Freq 683` (~36 kHz, safely above human hearing) works well for most motors.

      PWM_AUTOSCALE : Boolean := True;
      --  Automatically tune `PWM OFS` to maintain the configured motor current. **Keep enabled:** disabling this
      --  prevents proper current limiting and can overheat or damage the motor or driver.

      PWM_AUTOGRAD : Boolean := True;
      --  Automatically tune `PWM GRAD` as speed changes. **Keep enabled:** disabling this prevents proper current
      --  limiting and can overheat or damage the motor or driver.

      FREEWHEEL : TMC_Types.TMC2240.Freewheel_Type := Normal;
      --  Coil behaviour at standstill when hold current (`IHOLD`) is zero (advanced). Leave at `Normal` for standard
      --  operation; see the TMC2240 datasheet for freewheeling and passive-braking modes.

      PWM_MEAS_SD_ENABLE : Boolean := False;
      --  Measure coil current during the low-side slow-decay phase in StealthChop2 (advanced). Leave disabled unless
      --  specifically required by your motor setup.

      PWM_DIS_REG_STST : Boolean := False;
      --  Disable active StealthChop2 current regulation at standstill and drop to a minimal duty cycle (advanced).
      --  Leave disabled for normal holding torque.

      PWM_REG : TMC_Types.Unsigned_4 := 4;
      --  How quickly automatic StealthChop2 PWM scaling adapts, in half-increments per half wave (`4` = 2 increments;
      --  default `4`). Leave at default unless tuning with the TMC2240 datasheet.

      PWM_LIM : TMC_Types.Unsigned_4 := 12;
      --  Amplitude limit for StealthChop2 auto-scaling right after switching back from SpreadCycle (upper 4 bits;
      --  default `12`). Helps avoid an audible jerk at the `TPWMTHRS` transition.

      MULTISTEP_FILT : Boolean := False;
      --  Undocumented step-rate filter for StealthChop2. Prunt generates ultra-low-jitter step pulses, so this is
      --  unnecessary and should be left disabled.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_StealthChop2_Kind is (Disabled, Enabled);

   type User_Config_StealthChop2 (Kind : User_Config_StealthChop2_Kind := Disabled) is record
      --  Enable **StealthChop2** for whisper-quiet stepper operation at low and moderate speeds.
      --
      --  StealthChop2 can produce slightly less peak torque than SpreadCycle at high speeds. You can combine both by
      --  enabling StealthChop2 and lowering `TPWMTHRS` so the driver switches to SpreadCycle above a chosen speed.
      --
      --  **Sensorless homing note:** StealthChop2 must be enabled here if you use **StallGuard4** homing on this
      --  motor (you can set `TPWMTHRS` to `0` if you still want SpreadCycle during normal moves).
      --
      --  StallGuard4 readings are only reliable once the driver has tuned StealthChop2 to the motor (`PWM AUTOSCALE`
      --  and `PWM AUTOGRAD`). After power-up the tuning starts again from `PWM OFS` and `PWM GRAD`, and it needs up to
      --  a few hundred full steps of StealthChop2 motion at a medium speed. If `TPWMTHRS` keeps normal moves out of
      --  StealthChop2, for example at `0`, the first homing approach after power-up is where this happens, and a short
      --  approach can reach the end before StallGuard4 is reliable. Start homing far enough from the end, or set `PWM
      --  OFS` and `PWM GRAD` to the values the driver tunes for this motor (`PWM_OFS_AUTO` and `PWM_GRAD_AUTO` in the
      --  TMC2240 datasheet) so that tuning starts close to them.

      case Kind is
         when Disabled =>
            --  Always use the chopper mode selected in `CHM` (typically SpreadCycle).
            null;

         when Enabled =>
            Parameters : User_Config_StealthChop2_Enabled;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_TMC2240 is record
      Run_Current : Current range 0.125 * amp .. 3.0 * amp := 0.125 * amp;
      --  Peak current (in amps) supplied to each motor coil. Check your stepper motor's datasheet and start slightly
      --  below its rated peak current to keep the motor cool.
      --
      --  Note that some datasheets list **RMS** current instead of peak current (`peak ≈ RMS × 1.414`). Prunt
      --  automatically chooses the best hardware current range and `GLOBALSCALER` value.

      IHOLD : Dimensionless range 0.03125 .. 1.0 := 1.0;
      --  Fraction of `Run Current` used to hold the motor still when idle (`1.0` = 100%, `0.5` = 50%). Lowering hold
      --  current reduces motor heat when stationary, though keeping `1.0` can improve position accuracy on heavy axes.
      --  Values are rounded down to a multiple of `1/32` automatically.

      IRUN : Dimensionless range 0.03125 .. 1.0 := 1.0;
      --  Fraction of `Run Current` used while the motor is moving (`1.0` = 100%). Usually left at `1.0` so `Run
      --  Current` directly reflects your running current. Values are rounded down to a multiple of `1/32`
      --  automatically.

      IRUN_During_Homing : Dimensionless range 0.03125 .. 1.0 := 1.0;
      --  Fraction of `Run Current` used temporarily while this motor's StallGuard output is acting as the homing
      --  detector (`1.0` = 100%, rounded down to a multiple of `1/32`).
      --
      --  Lowering this (for example, to `0.5–0.7`) softens endstop impact and often makes sensorless stall detection
      --  more reliable. Ignored for physical endstop homing.
      --
      --  Must not be higher than `IRUN`, even on a motor that never homes with StallGuard, so lower this together with
      --  `IRUN`.

      IHOLDDELAY : Time range 0.0 * ms .. 315.0 * ms := 315.0 * ms;
      --  Ramp-down duration from running current (`IRUN`) to holding current (`IHOLD`) once the motor has been idle
      --  for `TPOWERDOWN` after standstill detection. Smooth ramp-down avoids an audible clunk when current drops.
      --  Rounded to `21 ms` steps automatically.

      IRUNDELAY : Time range 0.0 * ms .. 0.615 * ms := 0.0 * ms;
      --  Ramp-up duration from holding current (`IHOLD`) back to running current (`IRUN`) when motion resumes.
      --  Rounded to `0.041 ms` steps automatically.

      TPOWERDOWN : Time range 0.0 * ms .. 5355.0 * ms := 5_355.0 * ms;
      --  Delay after the motor stops moving before the driver starts reducing current from `IRUN` to `IHOLD`.
      --
      --  Keep this at `42 ms` or higher when using StealthChop2 so automatic tuning has time to run at standstill.
      --  Rounded to `21 ms` steps automatically.

      --  TODO: Add an interactive current-vs-time timeline diagram illustrating FAST_STANDSTILL, TPOWERDOWN,
      --  IHOLDDELAY, IHOLD, IRUNDELAY, and IRUN as a motor stops and starts moving.

      THIGH : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 1.0E100 * mm / s;
      --  High-speed threshold above which StealthChop2 and CoolStep turn off and optional high-speed modes
      --  (`VHIGHFS`, `VHIGHCHM`) activate. The default (`1E100`) disables this threshold.
      --
      --  Ignored while this motor's StallGuard output is used for homing so stall detection remains active.

      SLOPE_CONTROL : TMC_Types.TMC2240.Slope_Control_Type := Slope_400V_Per_us;
      --  Output transistor switching speed (slew rate). Faster slopes reduce driver heat slightly, while slower
      --  slopes reduce electrical noise (EMI). `400 V/µs` is a good default for most boards.

      TOFF : TMC_Types.TMC2240.TOFF_Type := Off_120;
      --  Chopper slow-decay off-time in TMC clock cycles (~80 ns each; advanced). The default `Off 120` paired with
      --  `Blank 36` gives a maximum chopper frequency around 40 kHz and works well for most motors.

      TBL : TMC_Types.TMC2240.TBL_Type := Blank_36;
      --  Current-comparator blanking time in TMC clock cycles (~80 ns each; advanced). Filters switching spikes right
      --  after MOSFET turn-on. Leave at `Blank 36` unless tuning with the TMC2240 datasheet.

      VHIGHFS : Boolean := False;
      --  Switch from microstepping to full-step mode when speed exceeds `THIGH` (advanced). Usually left disabled.

      VHIGHCHM : Boolean := False;
      --  Switch to constant off-time chopper mode (with `TFD = 0` and doubled `TOFF`) when speed exceeds `THIGH`
      --  (advanced). Usually left disabled.

      TPFD : TMC_Types.Unsigned_4 := 4;
      --  Passive fast-decay duration after a coil polarity reversal, equal to `128 × TPFD` TMC clock cycles (~80 ns
      --  each; default `4`). Helps damp mid-band motor resonance. Leave at default unless tuning with the datasheet.

      MRES : TMC_Types.TMC2240.Microstep_Resolution_Type := MS_256;
      --  Microstepping resolution of the driver (from full steps up to `256` microsteps per full step).
      --
      --  Higher microstepping gives smoother, quieter motion, while lower microstepping may be needed if your board's
      --  step rate limits your top speed. `MS 256` is the recommended default on Prunt hardware.

      FAST_STANDSTILL : Boolean := False;
      --  Shorten the time the driver waits after the last step pulse before declaring the motor stationary: ~21 ms
      --  when enabled (`2^18` clocks) instead of ~84 ms when disabled (`2^20` clocks).

      CHM : User_Config_CHM := (others => <>);
      --  Chopper mode and tuning used when StealthChop2 is off or exceeded (`SpreadCycle` recommended).

      StealthChop2 : User_Config_StealthChop2 := (others => <>);
      --  Quiet low-speed motor drive mode (also required for StallGuard4 sensorless homing).
   end record
   with Annotate => (Prunt_Config, User_Config);

   --  TODO: We need to add support for `when others =>` in the configuration code generator so we don't need to edit
   --  the record below this every time we add a new motor type.

   type User_Config_Motor (Fixed_Kind : Motor_Hardware_Kind := Basic_Motor_Kind) is record
      case Fixed_Kind is
         when TMC2240_UART_Kind =>
            TMC2240_Parameters : User_Config_TMC2240;

         when Basic_Motor_Kind =>
            null;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Motor_Array is array (Motor_Name) of User_Config_Motor
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Motors : User_Config_Motor_Array := [others => <>] with
        Annotate => (Prunt_Config, Fixed_Kind, "Motor_Hardware (Index_?).Kind"),
        Annotate => (Prunt_Config, Category, "motors", "Motors & drivers", 40);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   type TMC2240_Registers is record
      GCONF         : TMC_Types.TMC2240.GCONF;
      DRV_CONF      : TMC_Types.TMC2240.DRV_CONF;
      GLOBAL_SCALER : TMC_Types.TMC2240.GLOBAL_SCALER;
      IHOLD_IRUN    : TMC_Types.TMC2240.IHOLD_IRUN;
      TPOWERDOWN    : TMC_Types.TMC2240.TPOWERDOWN;
      TPWMTHRS      : TMC_Types.TMC2240.TPWMTHRS;
      TCOOLTHRS     : TMC_Types.TMC2240.TCOOLTHRS;
      THIGH         : TMC_Types.TMC2240.THIGH;
      PWMCONF       : TMC_Types.TMC2240.PWMCONF;
      CHOPCONF      : TMC_Types.TMC2240.CHOPCONF;
   end record;

   function Generate_Default_Registers
     (Config              : User_Config_TMC2240;
      Motor_Enabled       : Boolean;
      Report_Config_Error : access procedure (Path : Prunt.Config.Config_Path; Message : Virtual_String);
      Motor               : Motor_Name;
      Distance_Per_Step   : Length) return TMC2240_Registers;
   --  Build and validate Motor's initial registers. Distance_Per_Step is the distance of one step input, which is one
   --  microstep at Config.MRES.

   type Motor_Registers_Map is array (Motor_Name) of TMC2240_Registers;

   type Motor_Flags is array (Motor_Name) of Boolean;

   procedure Check_Supply_Voltages (Config : User_Config; Motor_Enabled : Motor_Flags);
   --  Read the supply voltage of every enabled motor whose SpreadCycle settings are derived from Input_Voltage. Log
   --  each motor whose reading differs from its Input_Voltage by more than 10%, then raise
   --  Hardware_Config_Mismatch_Error if there were any. Call this before the derived registers are written.

   function Create
     (Parsed_Config       : User_Config;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config that drives the motors through the Motor Drivers module.

   type Status_Temperature is array (Motor_Name) of Dimensionless;

   type Status_StallGuard_Value is array (Motor_Name) of Long_Long_Integer;

   type Status_Supply_Voltage is array (Motor_Name) of Dimensionless;

   type Status_Overtemperature is array (Motor_Name) of Boolean;

   type Status_Overtemperature_Pre_Warning is array (Motor_Name) of Boolean;

   type Status_Stall_Detected is array (Motor_Name) of Boolean;

   type Status_Driver_Error is array (Motor_Name) of Boolean;

   type Status_Undervoltage_Charge_Pump is array (Motor_Name) of Boolean;

   type Status_VM_Undervoltage is array (Motor_Name) of Boolean;

   type Status_Short_To_VS_Phase_A is array (Motor_Name) of Boolean;

   type Status_Short_To_VS_Phase_B is array (Motor_Name) of Boolean;

   type Status_StealthChop_Active is array (Motor_Name) of Boolean;

   type Status_Full_Step_Active is array (Motor_Name) of Boolean;

   type Status_Short_To_GND_Phase_A is array (Motor_Name) of Boolean;

   type Status_Short_To_GND_Phase_B is array (Motor_Name) of Boolean;

   type Status_Open_Load_Phase_A is array (Motor_Name) of Boolean;

   type Status_Open_Load_Phase_B is array (Motor_Name) of Boolean;

   type Status_Motor_Standstill is array (Motor_Name) of Boolean;

   type Module_Status is record
      Temperature : Status_Temperature with
        Annotate => (Prunt_Config, Unit, "°C"),
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Driver temperature of motor ?

      StallGuard_Value : Status_StallGuard_Value with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  StallGuard result of motor ?

      Supply_Voltage : Status_Supply_Voltage with
        Annotate => (Prunt_Config, Unit, "V"),
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Supply voltage of motor ?

      Overtemperature : Status_Overtemperature with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Overtemperature flag of motor ?

      Overtemperature_Pre_Warning : Status_Overtemperature_Pre_Warning with
        Annotate => (Prunt_Config, Status_Name, "Overtemperature pre-warning"),
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Overtemperature pre-warning of motor ?

      Stall_Detected : Status_Stall_Detected with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Stall detected for motor ?

      Driver_Error : Status_Driver_Error with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Driver error flag of motor ?

      Undervoltage_Charge_Pump : Status_Undervoltage_Charge_Pump with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Undervoltage charge pump flag of motor ?

      VM_Undervoltage : Status_VM_Undervoltage with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  VM undervoltage flag of motor ?

      Short_To_VS_Phase_A : Status_Short_To_VS_Phase_A with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Short to VS (phase A) flag of motor ?

      Short_To_VS_Phase_B : Status_Short_To_VS_Phase_B with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Short to VS (phase B) flag of motor ?

      StealthChop_Active : Status_StealthChop_Active with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  StealthChop active flag of motor ?

      Full_Step_Active : Status_Full_Step_Active with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Full step active flag of motor ?

      Short_To_GND_Phase_A : Status_Short_To_GND_Phase_A with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Short to GND (phase A) flag of motor ?

      Short_To_GND_Phase_B : Status_Short_To_GND_Phase_B with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Short to GND (phase B) flag of motor ?

      Open_Load_Phase_A : Status_Open_Load_Phase_A with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Open load (phase A) flag of motor ?

      Open_Load_Phase_B : Status_Open_Load_Phase_B with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Open load (phase B) flag of motor ?

      Motor_Standstill : Status_Motor_Standstill with
        Annotate => (Prunt_Config, Present_When, "Motor_Hardware (Index).Kind = TMC2240_UART_Kind");
      --  Motor standstill flag of motor ?
   end record
   with Annotate => (Prunt_Config, Root_Status);

   function MRES_To_Dimensionless (MRES : TMC_Types.TMC2240.Microstep_Resolution_Type) return Dimensionless;
   --  Convert MRES to a microstep count.

   procedure Disable_Hardware (Motor : Motor_Name; Configured : TMC_Types.TMC2240.CHOPCONF);
   --  Write Configured, the CHOPCONF that the module configures for Motor, with TOFF cleared, and validate the write.
   --  Raises TMC_UART_Error if the driver does not confirm it. The UART manager calls this once it has stopped, when
   --  asked to with Stop_And_Disable. Nothing is read before the write, so a driver whose replies are lost still
   --  receives it.

   procedure Write_And_Validate (Message : TMC_Types.TMC2240.UART_Data_Message; Motor : Motor_Name)
   with Pre => Motor_Hardware (Motor).Kind = TMC2240_UART_Kind;
   --  Sets address and checksum.

   function Read
     (Address : TMC_Types.TMC2240.UART_Register_Address; Motor : Motor_Name)
      return TMC_Types.TMC2240.UART_Data_Message;
   --  Read and validate a motor register.

   function Has_Register
     (Reply : TMC_Types.TMC2240.UART_Data_Message; Register : TMC_Types.TMC2240.UART_Register_Address) return Boolean
   is (Reply.Content.Register'Valid and then Reply.Content.Register = Register);
   --  Return whether Reply is a frame for Register. A corrupt frame can hold an unassigned register address, which is
   --  not a valid discriminant of the typed frame, so check this before reading the register's data from Reply.

   function Wire_Image (Bytes : TMC_Types.TMC2240.UART_Data_Byte_Array) return String;
   --  Return Bytes in hexadecimal in the order they are sent, for logging a frame whose fields may not be valid.

   procedure Report_UART_Failure (Occurrence : Ada.Exceptions.Exception_Occurrence)
   with No_Return;
   --  Report Occurrence, a TMC_UART_Error, with Report_Recoverable_Error and raise Hardware_Communication_Error. Use
   --  this where a failed register access must end the run, which a TMC_UART_Error would otherwise make fatal.

   task type UART_Motor_Manager is
      entry Setup (Regs : TMC2240_Registers; Motor : Motor_Name; Status_Emitter : Status_Manager.Status_Emitter);
      --  Write Regs to Motor's driver, then clear the flags that its GSTAT latched before setup, such as the
      --  undervoltage flags that every driver sets as it powers up.
      entry Start_Polling;
      entry Enable;
      entry Disable;
      entry Stop;
      --  Stop without accessing the driver again.
      entry Stop_And_Disable (Motor : Motor_Name; Configured : TMC_Types.TMC2240.CHOPCONF);
      --  Stop, then disable Motor's driver with Disable_Hardware and wait for Finish. The disable happens after the
      --  rendezvous, so the caller can give up on it when it waits for a UART that another manager holds.
      entry Finish (Confirmed : out Boolean);
      --  Wait for the disable that Stop_And_Disable asked for and return whether the driver confirmed it. The manager
      --  then terminates.
   end UART_Motor_Manager;

   package UART_Motor_Manager_Pointers is new Limited_Shared_Pointers (UART_Motor_Manager);

   function Create_UART_Manager return UART_Motor_Manager;
   --  Return a new manager, which waits for Setup or for a stop.

   type TMC_Motor_Manager is new Ada.Finalization.Limited_Controlled with record
      --  GCC bugs mean we can not use a variant record here, but we can use a dynamic predicate to get approximately
      --  the same thing. Specifically, if we had a discriminant then we would have to initialize these in the
      --  `Module_Instance` declaration, which is broken by the unfixed part of this bug:
      --  https://gcc.gnu.org/bugzilla/show_bug.cgi?id=124282
      Kind     : Motor_Hardware_Kind := Basic_Motor_Kind;
      Motor    : Motor_Name := Motor_Name'First;
      Started  : Boolean := False;
      UART     : UART_Motor_Manager_Pointers.Ref := UART_Motor_Manager_Pointers.Null_Ref;
      CHOPCONF : TMC_Types.TMC2240.CHOPCONF;
      --  The CHOPCONF that the module configures for Motor, which Finalize writes with TOFF cleared. Set before
      --  Started.
   end record
   with
     Dynamic_Predicate =>
       (if TMC_Motor_Manager.Kind /= TMC2240_UART_Kind
        then UART_Motor_Manager_Pointers.Is_Null (TMC_Motor_Manager.UART));

   overriding
   procedure Finalize (Object : in out TMC_Motor_Manager);
   --  Stop the UART manager and, if the module was started, have it disable the driver. A new manager disables the
   --  driver if the old one has terminated. A manager that does not accept the stop within Worker_Stop_Timeout is
   --  abandoned without disabling the driver, and one that then does not finish the disable within
   --  Worker_Stop_Timeout, as when another manager holds a shared UART, is abandoned too. Either raises
   --  Hardware_Communication_Error, as does a disable that the driver does not confirm.

   type Motor_Manager_Map is array (Motor_Name) of TMC_Motor_Manager;

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      --  Planned: re-initialize driver registers.
      X       : Gcode_Optional_No_Value;
      --  Planned: include X-axis motors.
      Y       : Gcode_Optional_No_Value;
      --  Planned: include Y-axis motors.
      Z       : Gcode_Optional_No_Value;
      --  Planned: include Z-axis motors.
      E       : Gcode_Optional_No_Value;
      --  Planned: include E-axis motors.
      V       : Gcode_Optional_No_Value;
      --  Planned: include raw register dumps.
      S       : Gcode_Optional_Integer;
      --  Planned: enable (`S1`) or disable (`S0`) continuous debug output.
      P       : Gcode_Optional_Integer
      --  Planned: interval in milliseconds for continuous debug output.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M122");
   --  Not yet implemented. Currently prints a notice to the log without querying the drivers. Check live TMC2240
   --  status on the Status page instead.

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      --  Planned: re-initialize the selected driver.
      N       : Gcode_Arguments.Argument_Integer;
      --  Numeric motor index selector.
      V       : Gcode_Optional_No_Value;
      --  Planned: include raw register dumps.
      S       : Gcode_Optional_Integer;
      --  Planned: enable (`S1`) or disable (`S0`) continuous debug output.
      P       : Gcode_Optional_Integer
      --  Planned: interval in milliseconds for continuous debug output.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M122");
   --  Not yet implemented. Currently prints a notice to the log without querying the drivers. Check live TMC2240
   --  status on the Status page instead.

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      --  Planned: re-initialize the selected driver.
      N       : Virtual_String;
      --  Quoted motor name selector.
      V       : Gcode_Optional_No_Value;
      --  Planned: include raw register dumps.
      S       : Gcode_Optional_Integer;
      --  Planned: enable (`S1`) or disable (`S0`) continuous debug output.
      P       : Gcode_Optional_Integer
      --  Planned: interval in milliseconds for continuous debug output.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M122");
   --  Not yet implemented. Currently prints a notice to the log without querying the drivers. Check live TMC2240
   --  status on the Status page instead.

   procedure Set_TMC_Stepping_Mode
     (Planner : Planner_Interface'Class;
      S       : Gcode_Optional_Integer;
      --  Planned: `S1` for StealthChop2, `S0` for SpreadCycle.
      X       : Gcode_Optional_No_Value;
      --  Planned: apply to X-axis motors.
      Y       : Gcode_Optional_No_Value;
      --  Planned: apply to Y-axis motors.
      Z       : Gcode_Optional_No_Value;
      --  Planned: apply to Z-axis motors.
      E       : Gcode_Optional_No_Value;
      --  Planned: apply to E-axis motors.
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index for multi-motor axes.
      T       : Gcode_Optional_Integer
      --  Planned: extruder index.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M569");
   --  Not yet implemented (rejects the line with an error). Configure StealthChop2 and SpreadCycle under
   --  Configuration > Motors & drivers instead.

   procedure Set_TMC_Stepping_Mode
     (Planner : Planner_Interface'Class;
      S       : Gcode_Optional_Integer;
      --  Planned: `S1` for StealthChop2, `S0` for SpreadCycle.
      N       : Gcode_Arguments.Argument_Integer
      --  Numeric motor index selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M569");
   --  Not yet implemented (rejects the line with an error). Configure StealthChop2 and SpreadCycle under
   --  Configuration > Motors & drivers instead.

   procedure Set_TMC_Stepping_Mode
     (Planner : Planner_Interface'Class;
      S       : Gcode_Optional_Integer;
      --  Planned: `S1` for StealthChop2, `S0` for SpreadCycle.
      N       : Virtual_String
      --  Quoted motor name selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M569");
   --  Not yet implemented (rejects the line with an error). Configure StealthChop2 and SpreadCycle under
   --  Configuration > Motors & drivers instead.

   procedure Set_TMC_Current
     (Planner : Planner_Interface'Class;
      E       : Gcode_Optional_Integer;
      --  Planned: E-axis motor current.
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index for multi-motor axes.
      T       : Gcode_Optional_Integer;
      --  Planned: extruder index.
      X       : Gcode_Optional_Integer;
      --  Planned: X-axis motor current.
      Y       : Gcode_Optional_Integer;
      --  Planned: Y-axis motor current.
      Z       : Gcode_Optional_Integer
      --  Planned: Z-axis motor current.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M906");
   --  Not yet implemented (rejects the line with an error). Set motor currents under Configuration > Motors & drivers
   --  instead.

   procedure Report_TMC_OT_Prewarn (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M911");
   --  Not yet implemented. Currently prints a notice to the log without querying overtemperature prewarn flags. Check
   --  driver status on the Status page instead.

   procedure Clear_TMC_OT_Prewarn
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index for multi-motor axes.
      X       : Gcode_Optional_No_Value;
      --  Planned: clear X-axis motors.
      Y       : Gcode_Optional_No_Value;
      --  Planned: clear Y-axis motors.
      Z       : Gcode_Optional_No_Value;
      --  Planned: clear Z-axis motors.
      E       : Gcode_Optional_No_Value
      --  Planned: clear E-axis motors.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M912");
   --  Not yet implemented (rejects the line with an error).

   procedure Clear_TMC_OT_Prewarn
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index.
      N       : Gcode_Arguments.Argument_Integer
      --  Numeric motor index selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M912");
   --  Not yet implemented (rejects the line with an error).

   procedure Clear_TMC_OT_Prewarn
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index.
      N       : Virtual_String
      --  Quoted motor name selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M912");
   --  Not yet implemented (rejects the line with an error).

   procedure Set_Hybrid_Threshold
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index.
      T       : Gcode_Optional_Integer;
      --  Planned: extruder index.
      X       : Gcode_Optional_Integer;
      --  Planned: X-axis hybrid threshold speed.
      Y       : Gcode_Optional_Integer;
      --  Planned: Y-axis hybrid threshold speed.
      Z       : Gcode_Optional_Integer;
      --  Planned: Z-axis hybrid threshold speed.
      A       : Gcode_Optional_Integer;
      --  Planned: A-axis parameter (reserved for Marlin compatibility).
      B       : Gcode_Optional_Integer;
      --  Planned: B-axis parameter (reserved for Marlin compatibility).
      C       : Gcode_Optional_Integer;
      --  Planned: C-axis parameter (reserved for Marlin compatibility).
      U       : Gcode_Optional_Integer;
      --  Planned: U-axis parameter (reserved for Marlin compatibility).
      V       : Gcode_Optional_Integer;
      --  Planned: V-axis parameter (reserved for Marlin compatibility).
      W       : Gcode_Optional_Integer;
      --  Planned: W-axis parameter (reserved for Marlin compatibility).
      E       : Gcode_Optional_Integer
      --  Planned: E-axis hybrid threshold speed.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M913");
   --  Not yet implemented (rejects the line with an error). Set `TPWMTHRS` under Configuration > Motors & drivers
   --  instead.

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      --  Planned: off-time (`TOFF`).
      P       : Gcode_Optional_Float;
      --  Planned: hysteresis end (`HEND`).
      S       : Gcode_Optional_Integer;
      --  Planned: hysteresis start (`HSTRT`).
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index.
      T       : Gcode_Optional_Integer;
      --  Planned: extruder index.
      X       : Gcode_Optional_No_Value;
      --  Planned: apply to X-axis motors.
      Y       : Gcode_Optional_No_Value;
      --  Planned: apply to Y-axis motors.
      Z       : Gcode_Optional_No_Value;
      --  Planned: apply to Z-axis motors.
      A       : Gcode_Optional_No_Value;
      --  Planned: A-axis flag (reserved for Marlin compatibility).
      B       : Gcode_Optional_No_Value;
      --  Planned: B-axis flag (reserved for Marlin compatibility).
      C       : Gcode_Optional_No_Value;
      --  Planned: C-axis flag (reserved for Marlin compatibility).
      U       : Gcode_Optional_No_Value;
      --  Planned: U-axis flag (reserved for Marlin compatibility).
      V       : Gcode_Optional_No_Value;
      --  Planned: V-axis flag (reserved for Marlin compatibility).
      W       : Gcode_Optional_No_Value
      --  Planned: W-axis flag (reserved for Marlin compatibility).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M919");
   --  Not yet implemented (rejects the line with an error). Configure chopper timings under Configuration > Motors &
   --  drivers instead.

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      --  Planned: off-time (`TOFF`).
      P       : Gcode_Optional_Float;
      --  Planned: hysteresis end (`HEND`).
      S       : Gcode_Optional_Integer;
      --  Planned: hysteresis start (`HSTRT`).
      N       : Gcode_Arguments.Argument_Integer
      --  Numeric motor index selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M919");
   --  Not yet implemented (rejects the line with an error). Configure chopper timings under Configuration > Motors &
   --  drivers instead.

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      --  Planned: off-time (`TOFF`).
      P       : Gcode_Optional_Float;
      --  Planned: hysteresis end (`HEND`).
      S       : Gcode_Optional_Integer;
      --  Planned: hysteresis start (`HSTRT`).
      N       : Virtual_String
      --  Quoted motor name selector.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M919");
   --  Not yet implemented (rejects the line with an error). Configure chopper timings under Configuration > Motors &
   --  drivers instead.

   procedure Set_TMC_Homing_Current
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      --  Planned: stepper index.
      X       : Gcode_Optional_Integer;
      --  Planned: X-axis homing current.
      Y       : Gcode_Optional_Integer;
      --  Planned: Y-axis homing current.
      Z       : Gcode_Optional_Integer;
      --  Planned: Z-axis homing current.
      A       : Gcode_Optional_Integer;
      --  Planned: A-axis parameter (reserved for Marlin compatibility).
      B       : Gcode_Optional_Integer;
      --  Planned: B-axis parameter (reserved for Marlin compatibility).
      C       : Gcode_Optional_Integer;
      --  Planned: C-axis parameter (reserved for Marlin compatibility).
      U       : Gcode_Optional_Integer;
      --  Planned: U-axis parameter (reserved for Marlin compatibility).
      V       : Gcode_Optional_Integer;
      --  Planned: V-axis parameter (reserved for Marlin compatibility).
      W       : Gcode_Optional_Integer
      --  Planned: W-axis parameter (reserved for Marlin compatibility).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M920");
   --  Not yet implemented (rejects the line with an error). Set `IRUN During Homing` under Configuration > Motors &
   --  drivers instead.

   type Homing_Registers is record
      GCONF      : TMC_Types.TMC2240.GCONF;
      IHOLD_IRUN : TMC_Types.TMC2240.IHOLD_IRUN;
      TPWMTHRS   : TMC_Types.TMC2240.TPWMTHRS;
      TCOOLTHRS  : TMC_Types.TMC2240.TCOOLTHRS;
      THIGH      : TMC_Types.TMC2240.THIGH;
      COOLCONF   : TMC_Types.TMC2240.COOLCONF;
      SG4_THRS   : TMC_Types.TMC2240.SG4_THRS;
   end record;
   --  The registers that homing temporarily changes.

   function Registers_For_Homing
     (Normal : Homing_Registers; Parameters : Homing_Driver_Parameters; IRUN_During_Homing : Dimensionless)
      return Homing_Registers
   with Pre => Parameters.Kind /= No_Homing_Detector;
   --  Return Normal with the changes that route the StallGuard output selected by Parameters to DIAG0 and keep that
   --  detector active at every homing velocity: the chopper is forced into the mode the detector works in, and
   --  the velocity thresholds that would switch it out of that mode or disable stall detection are overridden. For
   --  StallGuard2 that mode is the SpreadCycle chopper of CHM, which Configure_Homing requires.

   procedure Write_Homing_Registers (Registers : Homing_Registers; Motor : Motor_Name)
   with Pre => Motor_Hardware (Motor).Kind = TMC2240_UART_Kind;
   --  Write and validate every register in Registers.

   type Saved_Homing_Register_State (Valid : Boolean := False) is record
      case Valid is
         when False =>
            null;

         when True =>
            Registers : Homing_Registers;
      end case;
   end record;
   --  Registers captured before temporary homing configuration is applied. Valid is False when no restoration is
   --  pending for the motor.

   type Saved_Homing_Register_Map is array (Motor_Name) of Saved_Homing_Register_State;

   function StallGuard_Capture_Query
     (Parameters : Homing_Driver_Parameters) return TMC_Types.TMC2240.UART_Query_Message
   with
     Pre => Parameters.Kind /= No_Homing_Detector and then Motor_Hardware (Parameters.Motor).Kind = TMC2240_UART_Kind;
   --  Return the read of the register that holds the StallGuard result of Parameters: SG4_RESULT for StallGuard4 and
   --  DRV_STATUS, which also has the stall flag, for StallGuard2.

   function Steps_Per_StallGuard_Result
     (Parameters : Homing_Driver_Parameters; MRES : TMC_Types.TMC2240.Microstep_Resolution_Type) return Positive
   is (Positive (MRES_To_Dimensionless (MRES))
       * (if Parameters.Kind = StallGuard2_Homing_Detector and then Parameters.Enable_Filter then 4 else 1));
   --  Return the steps at MRES between the driver's updates of the StallGuard result that Parameters selects, which
   --  are the steps between the reads of a capture. The driver updates SG4_RESULT once per full step, and SG_RESULT
   --  once per full step or, with the StallGuard2 filter (SFILT), once per four full steps. Reading more often only
   --  repeats readings.

   protected type Module_Instance is new My_Modules.Module_Instance
   and Module_Instance_Interface
   and Cancellation_Handler with
      procedure Initialize
        (Config_In                         : User_Config;
         Motor_Drivers_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Report_Config_Error               :
           access procedure (Path : Prunt.Config.Config_Path; Message : Virtual_String);
         Status_Emitter_In                 : Status_Manager.Status_Emitter)
      with
        Pre =>
          Motor_Drivers_Module_Instance_Ref.Get.Element.all in Motor_Drivers_Module.Module_Instance_Interface'Class;

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Configure_Homing (Parameters : Homing_Driver_Parameters);

      overriding
      procedure Restore_After_Homing (Parameters : Homing_Driver_Parameters);

      overriding
      function StealthChop2_Is_Enabled_In_Config (Motor : Motor_Name) return Boolean;

      overriding
      function SpreadCycle_Is_Selected_In_Config (Motor : Motor_Name) return Boolean;

      overriding
      procedure Begin_StallGuard_Capture (Parameters : Homing_Driver_Parameters);

      overriding
      procedure End_StallGuard_Capture (Motor : Motor_Name; Result : out TMC2240_Capture);

      overriding
      function StallGuard_Capture_Steps_Per_Read (Parameters : Homing_Driver_Parameters) return Positive;

      overriding
      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position);

      overriding
      procedure Finalize;
      --  Stop a running StallGuard capture, which holds the UART bus, so that the motor managers can then stop and
      --  disable the drivers.

   private
      procedure Restore_Motor_After_Homing (Motor : Motor_Name);

      procedure Stop_Captures;
      --  Stop any running StallGuard capture and discard its samples. TMC2240_Stop_Capture ends the capture, which
      --  then no longer holds the UART bus, even when it raises Hardware_Communication_Error, so that error is
      --  ignored: the board has already reported it.

      Config            : User_Config;
      Motor_Enabled     : Motor_Flags := [others => False];
      Motor_Drivers_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Registers         : Motor_Registers_Map;
      Managers          : Motor_Manager_Map;
      Self_Ref          : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Status_Emitter    : Status_Manager.Status_Emitter;
      Saved_Homing      : Saved_Homing_Register_Map := [others => (Valid => False)];
      Capturing         : Motor_Flags := [others => False];
      --  The motor whose StallGuard result is being captured, if any.
   end Module_Instance;

   type UART_Motor_Handler is new Motor_Drivers_Module.Motor_Handler with record
      Manager : UART_Motor_Manager_Pointers.Ref;
   end record;

   overriding
   procedure Enable_Motor (This : in out UART_Motor_Handler);
   --  Enable the driver.

   overriding
   procedure Disable_Motor (This : in out UART_Motor_Handler);
   --  Disable the driver.

end Prunt.Default_Modules.TMC2240_Drivers;
