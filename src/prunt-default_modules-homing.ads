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

private with Ada.Containers.Vectors;
with Ada.Tags;
with Prunt.Config;
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Input_Switches;
with Prunt.Default_Modules.Kinematics;
with Prunt.Default_Modules.TMC2240_Drivers;
with Prunt.Gcode_Arguments;
with Prunt.Limited_Shared_Pointers;
with Prunt.Module_Types; use Prunt.Module_Types;

generic
   with package Config_Saving_Module is new Default_Modules.Config_Saving (<>);
   with package Kinematics_Module is new Default_Modules.Kinematics (<>);
   with package Input_Switches_Module is new Default_Modules.Input_Switches (<>);
   with package TMC2240_Drivers_Module is new Default_Modules.TMC2240_Drivers (<>);
   Interpolation_Time : Time;
package Prunt.Default_Modules.Homing is

   use My_Controller_Generic_Types;

   type Homing_Event_Subscriber is limited interface;
   --  This is for modules that need to perform actions around axis homing. Examples include reducing motor current for
   --  sensorless homing, enabling/disabling motors, or raising an exception if homing cannot be performed in the
   --  current state.

   procedure On_Homing_Axis_Start (This : in out Homing_Event_Subscriber; Axis : Axis_Name) is abstract;
   --  Called just before the homing moves for the given axis begin. May raise an exception to abort homing. No
   --  guarantees are provided as to which task this will be called from.

   procedure On_Homing_Axis_Finish (This : in out Homing_Event_Subscriber; Axis : Axis_Name) is abstract;
   --  Called just after homing of the given axis is complete and the axis position has been set. Called from the task
   --  executing the homing command. No guarantees are provided as to which task this will be called from.

   type Module is new My_Modules.Module with null record;

   type Axis_Homing_Parameters_Kind is
     (No_Axis_Homing_Parameters_Kind, Use_Input_Switch_Kind, Use_StallGuard2_Kind, Use_StallGuard4_Kind);

   type Homing_StallGuard2_Parameters is record
      Motor         : Motor_Name;
      Threshold     : User_Config_Integer range -64 .. 63;
      Enable_Filter : Boolean;
   end record;

   type Homing_StallGuard4_Parameters is record
      Motor         : Motor_Name;
      Threshold     : User_Config_Integer range 0 .. 255;
      Enable_Filter : Boolean;
   end record;

   type Axis_Homing_Parameters (Kind : Axis_Homing_Parameters_Kind := No_Axis_Homing_Parameters_Kind) is record
      case Kind is
         when No_Axis_Homing_Parameters_Kind =>
            null;

         when Use_Input_Switch_Kind =>
            Switch : Input_Switch_Name;

         when Use_StallGuard2_Kind =>
            Use_StallGuard2 : Homing_StallGuard2_Parameters;

         when Use_StallGuard4_Kind =>
            Use_StallGuard4 : Homing_StallGuard4_Parameters;
      end case;
   end record;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class;
   --  Return the configuration schema.

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   type Module_Instance_Interface is synchronized interface;

   procedure Subscribe_To_Homing
     (This       : in out Module_Instance_Interface;
      Subscriber : not null access function return Homing_Event_Subscriber'Class)
   is abstract;
   --  Register a homing subscriber.

   function Get_Homing_Parameters
     (This : Module_Instance_Interface; Axis : Axis_Name; Motor : Motor_Name) return Axis_Homing_Parameters
   is abstract;
   --  Return homing-driver parameters for Motor while homing Axis.

   type StallGuard_Axis_Setup is record
      Uses_StallGuard           : Boolean := False;
      --  Whether the axis homes to a StallGuard2 or StallGuard4 detector. The other components mean nothing otherwise.
      Driver_Parameters         : TMC2240_Drivers_Module.Homing_Driver_Parameters;
      --  The detector's motor, kind, threshold and filter, as homing installs them.
      Towards_Negative_Infinity : Boolean := True;
      Fast_Approach_Velocity    : Velocity := 0.0 * mm / s;
      Slow_Approach_Velocity    : Velocity := 0.0 * mm / s;
      Maximum_Overtravel        : Length := 0.0 * mm;
      Fast_Maximum_Travel       : Length := 0.0 * mm;
      Settle_Time               : Time := 0.0 * s;
      --  The detector's Settle_Time, which homing passes give Flush_Loop_Move.
   end record;

   function StallGuard_Setup (This : Module_Instance_Interface; Axis : Axis_Name) return StallGuard_Axis_Setup
   is abstract;
   --  Return how Axis homes to a StallGuard detector, with the threshold of the moment. No axis does on linear delta,
   --  where G28 homes the towers together with their own detectors.

   function StallGuard_Threshold_Is_Overridden (This : Module_Instance_Interface; Axis : Axis_Name) return Boolean
   is abstract;
   --  Return whether a configuration override fixes the StallGuard threshold of Axis's homing detector, so that
   --  Set_StallGuard_Threshold cannot change it.

   procedure Set_StallGuard_Threshold (This : in out Module_Instance_Interface; Axis : Axis_Name; Threshold : Integer)
   is abstract;
   --  Make Threshold the StallGuard threshold of Axis's homing detector from the next homing move on. The change is
   --  kept until a restart unless M500 saves it. Only the threshold is written to the stored configuration, so a save
   --  keeps values patched in elsewhere. Raises Constraint_Error unless Axis homes to a StallGuard2 or StallGuard4
   --  detector and Threshold is in that detector's range, and when StallGuard_Threshold_Is_Overridden. On linear
   --  delta, where G28 homes the towers together with their own detectors, no axis has a threshold to set.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private;

   overriding
   procedure Finalize (This : in out Module_Instance) is null;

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

   procedure Home_Axes
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X, Y, Z  : Boolean);
   --  Home the selected axes, or every homing axis when none is selected, as G28 does with the same axes. Self_Ref
   --  must designate a Module_Instance of this package.

   procedure Home_Prerequisites
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Axis     : Axis_Name);
   --  Home and position the prerequisite axes of Axis as G28 does before it homes Axis, without homing or moving Axis
   --  itself, for modules that drive Axis into its end themselves. Linear delta homing has no prerequisites, so this
   --  does nothing there. Self_Ref must designate a Module_Instance of this package.

private

   function First_StallGuard_Motor return Motor_Name;

   function First_User_Visible_Input_Switch return Input_Switch_Name;

   type User_Config_Homing_Set_To_Value is record
      --  Mark this axis as homed immediately at `Position` without moving the motor. `G28` then moves the axis to
      --  `Move To After` at `Slow Approach Velocity`, unless that is `Position`. Useful for axes that have no endstop
      --  or are positioned manually before homing.

      Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Coordinate assigned to the axis's current physical location when `G28` runs.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Detector_Kind is
     (Disabled, Input_Switch, StallGuard2, StallGuard4)
     --  Select the detector used to stop the homing move.
   with
     Annotate =>
       (Prunt_Config,
        Present_When,
        "Input_Switch",
        "(for some S in Input_Switch_Name => Input_Switches_Module.Input_Switch_Hardware (S).Visible_To_User)"),
     Annotate =>
       (Prunt_Config,
        Present_When,
        "StallGuard2",
        "(for some M in Motor_Name => TMC2240_Drivers_Module.Motor_Hardware (M).Kind = TMC2240_UART_Kind)"),
     Annotate =>
       (Prunt_Config,
        Present_When,
        "StallGuard4",
        "(for some M in Motor_Name => TMC2240_Drivers_Module.Motor_Hardware (M).Kind = TMC2240_UART_Kind)"),
     Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_StallGuard2 is record
      --  Sensorless homing using TMC2240 **StallGuard2** (works in SpreadCycle mode). Prunt temporarily applies
      --  these settings before homing—disabling StealthChop2 and ignoring `THIGH`—and restores the driver's normal
      --  settings automatically once homing finishes, fails, or is cancelled.
      --
      --  On Cartesian and CoreXY machines, StallGuard homing uses a single pass at `Fast Approach Velocity` with no
      --  slow second pass, because stall detection is less reliable at low speeds and a second impact does not improve
      --  accuracy. Linear Delta homing still makes its second pass at `Slow Approach Velocity` with every detector, so
      --  a tower's threshold must detect the stall at both approach velocities.

      --  TODO: Add a visual sensitivity bar diagram contrasting StallGuard2 (-64 = most sensitive, 63 = least
      --  sensitive) vs StallGuard4 (0 = least sensitive, 255 = most sensitive).

      Motor : Motor_Name := First_StallGuard_Motor with
        Annotate =>
          (Prunt_Config,
           Options_Expr,
           "[for M in Motor_Name "
           & "when TMC2240_Drivers_Module.Motor_Hardware (M).Kind = TMC2240_UART_Kind => +(M'Image)]");
      --  TMC2240 motor whose stall output stops this homing move. Must be a motor that drives this axis (or delta
      --  tower).

      Threshold : User_Config_Integer range -64 .. 63 := -64;
      --  Stall detection sensitivity (`-64` to `63`). **Lower values are more sensitive; higher values are less
      --  sensitive** (the opposite direction from StallGuard4).
      --
      --  Start at a sensitive value (`-64`) or, on Cartesian and CoreXY machines, run the **StallGuard Calibration**
      --  setup wizard to tune this together with `IRUN During Homing` and `Fast Approach Velocity`.

      Enable_Filter : Boolean := False;
      --  Average StallGuard2 readings over 4 full steps. Can reduce false triggers from vibration, at the cost of
      --  slightly slower stall response.

      Settle_Time : Time range 0.0 * ms .. 1_000.0 * ms := 20.0 * ms;
      --  How long the axis runs at its approach speed, after accelerating, before Prunt starts watching the stall
      --  output. The StallGuard reading changes while the motor accelerates and takes a moment to settle, at least
      --  one full step, or four with `Enable Filter`, so watching it sooner can stop the move before the end.
      --
      --  This run is part of the move that `Maximum Overtravel` limits, so Prunt lowers the approach speed when the
      --  acceleration, this time and the deceleration do not fit in it. At `50 mm/s`, `20 ms` takes `1 mm`.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_StallGuard4 is record
      --  Sensorless homing using TMC2240 **StallGuard4** (works in StealthChop2 mode). Prunt temporarily applies
      --  these settings before homing—keeping the driver in StealthChop2 at all speeds by ignoring `TPWMTHRS` and
      --  `THIGH`—and restores normal settings automatically once homing finishes, fails, or is cancelled.
      --
      --  **Requirement:** `StealthChop2` must be enabled for the selected motor under
      --  [TMC2240 Drivers](config:TMC2240_Drivers.Motors).
      --
      --  On Cartesian and CoreXY machines, StallGuard homing uses a single pass at `Fast Approach Velocity` with no
      --  slow second pass, because stall detection is less reliable at low speeds and a second impact does not improve
      --  accuracy. Linear Delta homing still makes its second pass at `Slow Approach Velocity` with every detector, so
      --  a tower's threshold must detect the stall at both approach velocities.

      Motor : Motor_Name := First_StallGuard_Motor with
        Annotate =>
          (Prunt_Config,
           Options_Expr,
           "[for M in Motor_Name "
           & "when TMC2240_Drivers_Module.Motor_Hardware (M).Kind = TMC2240_UART_Kind => +(M'Image)]");
      --  TMC2240 motor whose stall output stops this homing move. Must be a motor that drives this axis (or delta
      --  tower).

      Threshold : User_Config_Integer range 0 .. 255 := 255;
      --  Stall detection sensitivity (`0` to `255`). **Higher values are more sensitive; lower values are less
      --  sensitive** (the opposite direction from StallGuard2).
      --
      --  Start at a sensitive value (`255`) or, on Cartesian and CoreXY machines, run the **StallGuard Calibration**
      --  setup wizard to tune this together with `IRUN During Homing` and `Fast Approach Velocity`.

      Enable_Filter : Boolean := False;
      --  Average StallGuard4 readings over 4 full steps. Can reduce false triggers from vibration, at the cost of
      --  slightly slower stall response.

      Settle_Time : Time range 0.0 * ms .. 1_000.0 * ms := 20.0 * ms;
      --  How long the axis runs at its approach speed, after accelerating, before Prunt starts watching the stall
      --  output. The StallGuard reading changes while the motor accelerates and takes a moment to settle, at least
      --  one full step, or four with `Enable Filter`, so watching it sooner can stop the move before the end.
      --
      --  This run is part of the move that `Maximum Overtravel` limits, so Prunt lowers the approach speed when the
      --  acceleration, this time and the deceleration do not fit in it. At `50 mm/s`, `20 ms` takes `1 mm`.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Detector (Kind : User_Config_Homing_Detector_Kind := Disabled) is record
      --  Choose what signals that the axis has reached its home position: a physical endstop switch or sensorless
      --  TMC2240 StallGuard detection.

      case Kind is
         when Disabled =>
            --  No detector selected yet. Choose an endstop switch or StallGuard option before running `G28`.
            null;

         when Input_Switch =>
            --  Stop when a physical endstop switch (configured under [Input Switches](config:Input_Switches.Switches))
            --  triggers.
            Switch : Input_Switch_Name := First_User_Visible_Input_Switch with
              Annotate =>
                (Prunt_Config,
                 Options_Expr,
                 "[for S in Input_Switch_Name "
                 & "when Input_Switches_Module.Input_Switch_Hardware (S).Visible_To_User => +(S'Image)]");
            --  Physical endstop input to monitor. Make sure the switch is enabled and its Normally Open / Normally
            --  Closed setting matches your wiring.

         when StallGuard2 =>
            --  Stop when the chosen TMC2240 driver detects a motor stall in SpreadCycle mode.
            StallGuard2_Parameters : User_Config_Homing_StallGuard2 := (others => <>);

         when StallGuard4 =>
            --  Stop when the chosen TMC2240 driver detects a motor stall in StealthChop2 mode.
            StallGuard4_Parameters : User_Config_Homing_StallGuard4 := (others => <>);
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Motion is record
      --  Speeds and safety distances used during a homing move.
      --
      --  **Physical endstop sequence:** If the switch is already pressed, back off first; approach at `Fast Approach
      --  Velocity` and decelerate smoothly within `Maximum Overtravel`; back off by `Backoff Distance` until the
      --  switch releases; then perform a second precision pass at `Slow Approach Velocity`.
      --
      --  **Sensorless (StallGuard) sequence:** On Cartesian and CoreXY machines, stops after the single fast pass (no
      --  backoff and slow second pass).
      --
      --  **Linear Delta sequence:** All three towers move upward together and each monitors its own detector. They
      --  always make both passes, with the backoff and release check between them, StallGuard detectors included.

      --  TODO: Add a step-by-step animation/diagram of the homing sequence showing Fast Approach, Maximum Overtravel
      --  deceleration tail, Backoff Distance, Slow Approach, Home Position, and Move To After (comparing Input Switch
      --  two-pass homing vs StallGuard single-pass homing).

      Fast_Approach_Velocity : Velocity range 0.000_001 * mm / s .. 1.0E100 * mm / s := 50.0 * mm / s;
      --  Speed for the initial search toward the endstop (capped by your normal kinematic limits). For sensorless
      --  homing on Cartesian and CoreXY machines this is the only approach speed; for linear-delta printers it is the
      --  shared upward Z speed of all three towers in their first pass.

      Slow_Approach_Velocity : Velocity range 0.000_001 * mm / s .. 1.0E100 * mm / s := 5.0 * mm / s;
      --  Speed for the second, high-precision endstop touch, as well as backoff and `Move To After` moves (capped by
      --  normal kinematic limits). For StallGuard homing on Cartesian and CoreXY machines (which skips the slow pass),
      --  this only sets the backoff and post-home speed. Linear-delta towers make their second pass at this speed with
      --  StallGuard detectors too.

      Maximum_Overtravel : Length range 0.000_001 * mm .. 1.0E100 * mm := 1.0 * mm;
      --  Maximum distance the axis is allowed to keep moving past the trigger point while decelerating to a stop.
      --
      --  Set this **no larger** than the extra travel your endstop switch and mechanics can safely absorb past the
      --  trigger point—for example, `1–2 mm` for a microswitch, or a small value for a rigid hard stop. Prunt
      --  automatically caps the approach speed if needed so it can always stop within this distance. A StallGuard
      --  detector's `Settle Time` is run within this distance too, before the stall output is watched.

      Backoff_Distance : Length range 0.000_001 * mm .. 1.0E100 * mm := 2.0 * mm;
      --  Distance moved away from the endstop to release it before the slow pass (and before the fast pass if the
      --  switch is already triggered when homing starts). If the detector is still triggered after backing off, homing
      --  fails safely. The slow pass then searches up to twice this distance for the detector. StallGuard homing on
      --  Cartesian and CoreXY machines only uses this before the fast pass if the stall signal is already active.

      Fast_Maximum_Travel : Length range 0.000_001 * mm .. 1.0E100 * mm := 400.0 * mm;
      --  Safety travel limit for the fast approach. Set slightly larger than your axis's full travel length; if the
      --  detector does not trigger within this distance, Prunt stops with a homing error instead of grinding forever.
      --  The limit is a distance, so it holds however far Prunt caps the approach speed to stop within
      --  `Maximum Overtravel`.

   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_To_Detector is record
      --  Move the axis toward an endstop switch or physical stop until the configured detector triggers.

      Detector : User_Config_Homing_Detector := (others => <>);
      --  Endstop switch or TMC2240 StallGuard detector that stops the homing move.

      Move_Towards_Negative_Infinity : Boolean := True;
      --  Direction the axis moves to find the endstop. Enable to home toward the **minimum** end (e.g., `0 mm`), or
      --  disable to home toward the **maximum** end (e.g., `300 mm`).

      Home_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Exact axis coordinate at the point where the detector triggers (for example, `0 mm` at a minimum endstop or
      --  `300 mm` at a maximum endstop). May lie outside the normal printable
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Method_Kind is (Disabled, Set_To_Value, Home_To_Detector)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Method (Kind : User_Config_Homing_Method_Kind := Disabled) is record
      --  Choose how this axis establishes its known position when [G28](gcode:Homing.Auto_Home) runs.

      case Kind is
         when Disabled =>
            --  Homing is not configured for this axis yet. Normal moves on this axis are blocked until you choose a
            --  homing method.
            null;

         when Set_To_Value =>
            --  Treat the axis's current location as a fixed coordinate. The axis only moves afterwards, to
            --  `Move To After`, when that differs from `Position`.
            Set_To_Value : User_Config_Homing_Set_To_Value;

         when Home_To_Detector =>
            --  Move toward an endstop switch or sensorless stall stop to find the axis's exact position.
            Home_To_Detector : User_Config_Homing_To_Detector;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Prereq_Must_Be_At_Position is record
      --  Require this other axis to be homed and parked at `Position` before homing the current axis.

      Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Coordinate to move the prerequisite axis to before homing begins. Must lie inside
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds). With a circular workspace, it is checked
      --  as `Move To After` is, with an unhomed X or Y taken to be at `0`.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Prereq_Kind is (No_Requirement, Must_Be_Homed, Must_Be_At_Position)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Prereq (Kind : User_Config_Homing_Prereq_Kind := No_Requirement) is record
      --  Require another axis to be homed—or moved to a specific safe coordinate—before this axis homes.
      --
      --  **Common uses:** Move Z to a safe height before homing X/Y so the nozzle clears bed clips, or move X and Y to
      --  the centre of the bed before homing Z with a bed probe.

      case Kind is
         when No_Requirement =>
            --  This axis can be in any state while the parent axis homes.
            null;

         when Must_Be_Homed =>
            --  Home this axis first if it is not already homed, without moving it to a specific position.
            null;

         when Must_Be_At_Position =>
            --  Home this axis if needed and move it to the specified coordinate before homing the parent axis.
            Must_Be_At_Position : User_Config_Homing_Prereq_Must_Be_At_Position;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Prereq_Array is array (Axis_Name) of User_Config_Homing_Prereq
   with
     Annotate => (Prunt_Config, Present_When, "Index_? /= Index_?? and then Index_? /= E_Axis"),
     Annotate => (Prunt_Config, User_Config);

   type User_Config_Axis_Homing is record
      --  Homing settings for a single axis.

      Homing_Method : User_Config_Homing_Method := (others => <>);
      --  Choose whether this axis homes to an endstop/StallGuard detector or sets a fixed coordinate at its current
      --  location.

      Motion : User_Config_Homing_Motion := (others => <>);
      --  Approach speeds, backoff, and safety limits used when `Homing Method` is set to `Home To Detector`. With
      --  `Set To Value`, only `Slow Approach Velocity` is used: it is the speed of the move to `Move To After`.

      Move_To_After : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Coordinate the axis moves to immediately after homing finishes (at `Slow Approach Velocity`). Must lie inside
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds) or homing fails—this is also how you pull
      --  back into the workspace when `Home Position` sits outside it.
      --
      --  With a circular workspace, this check treats an unhomed X or Y as being at `0`, because its real position is
      --  unknown, so the move can still leave the circle when that axis is away from the centre. Even a plain `G28`
      --  homes one of X and Y before the other. Keep the `Move To After` of X and Y near `0`, or leave the other axis
      --  near the centre before homing.

      Prerequisites : User_Config_Homing_Prereq_Array := [others => <>];
      --  Require other axes to be homed or moved to safe positions before this axis homes.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axis_Homing_Array is array (Axis_Name) of User_Config_Axis_Homing
   with
     Annotate => (Prunt_Config, Tabbed),
     Annotate => (Prunt_Config, Present_When, "Index_? /= E_Axis"),
     Annotate => (Prunt_Config, User_Config);

   type User_Config_Linear_Delta_Homing is record
      --  Grouped three-tower homing for **Linear Delta** printers. Running `G28` (even with `X`, `Y`, or `Z`) always
      --  homes all three towers upward together, resets coordinates, and moves to `Move To After`. The towers make a
      --  fast pass, back off by `Backoff Distance`, and make a second pass at `Slow Approach Velocity`, whatever their
      --  detectors, so a StallGuard tower touches its end twice.
      --
      --  **Warning:** When one tower reaches its endstop first, the other towers keep moving up until they hit theirs.
      --  Large `Endstop Hit Offset X/Y` values (or towers sharing one switch input, which adds individual slow passes)
      --  cause sideways effector movement during homing that can swing outside the workspace. Only use offsets that
      --  are mechanically safe across the entire homing travel.

      --  TODO: Add a top-down and side-view diagram of linear-delta homing showing Towers A/B/C, Home_Z,
      --  Endstop_Hit_Offset_X/Y, and the lateral effector swing when towers trigger at different heights.

      Endstop_Hit_Offset_X : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Nozzle X offset from the bed centre (`X = 0`) when all three tower carriages sit right at their endstop
      --  trigger points.

      Endstop_Hit_Offset_Y : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Nozzle Y offset from the bed centre (`Y = 0`) when all three tower carriages sit right at their endstop
      --  trigger points.

      Home_Z : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Nozzle Z height when all three tower carriages sit right at their endstop trigger points (the deceleration
      --  overtravel tail moves slightly above this point and is accounted for automatically).

      Tower_A : User_Config_Homing_Detector := (others => <>);
      --  Homing detector for tower A (front-left). Towers may share a switch input; motors sharing an input stop
      --  together and then perform individual slow passes.

      Tower_B : User_Config_Homing_Detector := (others => <>);
      --  Homing detector for tower B (front-right). Towers may share a switch input.

      Tower_C : User_Config_Homing_Detector := (others => <>);
      --  Homing detector for tower C (rear). Towers may share a switch input.

      Motion : User_Config_Homing_Motion := (others => <>);
      --  Shared approach speeds, backoff, and safety limits for all three towers. If any tower fails to trigger or
      --  release its detector, X, Y, and Z remain unhomed.

      Move_To_After : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Z height to move to after homing succeeds. Must lie within the configured Z limits in
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Homing_Configuration is record
      --  Configure how your printer finds its home position. The available options change automatically to match the
      --  layout chosen in [Kinematics](config:Kinematics.Kinematics.Kinematics_Kind), so configure kinematics first.

      Axes : User_Config_Axis_Homing_Array := [others => <>] with
        Annotate =>
          (Prunt_Config,
           Dynamic_Present_When,
           Kinematics_Module.Module_Instance'Tag,
           Kinematics_Module.Kinematics_Kind_Config_Path,
           "Cartesian",
           "Core_XY");
      --  Per-axis homing settings for X, Y, and Z (shown for Cartesian and CoreXY machines).

      Linear_Delta_Homing : User_Config_Linear_Delta_Homing := (others => <>) with
        Annotate => (Prunt_Config, Experimental),
        Annotate =>
          (Prunt_Config,
           Dynamic_Present_When,
           Kinematics_Module.Module_Instance'Tag,
           Kinematics_Module.Kinematics_Kind_Config_Path,
           "Linear_Delta");
      --  Grouped three-tower homing settings (shown for Linear Delta machines). Any `G28` command (`G28`, `G28 X`,
      --  `G28 Y`, or `G28 Z`) homes all three towers together.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Homing : User_Config_Homing_Configuration := (others => <>) with
        Annotate => (Prunt_Config, Category, "homing", "Homing", 30);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Build_Schema return Config.Config_Property_Maps.Map;
   --  Build the configuration schema.

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config;
   --  Convert validated configuration data.

   function Detector_Stop_State (This : Module_Instance; Detector : User_Config_Homing_Detector) return Boolean;
   --  Use physical-switch polarity for endstops and the hardware DIAG0 output mode for StallGuard.

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config);
   --  Store the configuration in Data.

   function Required_Loop_Count (Maximum_Travel : Length; Approach_Velocity : Velocity) return Dimensionless;
   --  Return the loop count that a pass of Maximum_Travel gets when it coasts at Approach_Velocity. As the planner may
   --  coast a pass slower than it asks for, but never faster, this is the fewest repetitions the pass can need.

   procedure Check_Loop_Count (Maximum_Travel : Length; Approach_Velocity : Velocity);
   --  Raise Constraint_Error when Required_Loop_Count is not a Loop_Move_Count. A pass that the planner slows needs
   --  more repetitions still, which the controller checks before the pass moves.

   type Pass_Setup is record
      Stop_Conditions : My_Modules.Loop_Move_Stop_Condition_Array := [others => <>];
      Maximum_Travel  : Length := 0.0 * mm;
      Settle_Time     : Time := 0.0 * s;
   end record;
   --  The stop conditions of a homing pass, how far it may travel before the hardware reports a failed home, and how
   --  long it runs at full speed before its detectors are watched.

   function Detector_Settle_Time (Detector : User_Config_Homing_Detector) return Time;
   --  Return the Settle_Time of a StallGuard detector, and zero for an input switch, which needs none.

   function Homing_Driver_Parameters_For
     (This : Module_Instance; Axis : Axis_Name; Motor : Motor_Name)
      return TMC2240_Drivers_Module.Homing_Driver_Parameters;
   --  Return the temporary TMC2240 homing configuration for Motor while Axis is being homed.

   procedure Configure_Homing_Driver (This : Module_Instance; Axis : Axis_Name);
   --  Apply the temporary TMC2240 settings required by every motor participating in homing Axis.

   procedure Restore_Homing_Driver (This : Module_Instance; Axis : Axis_Name);
   --  Restore every temporary TMC2240 setting applied while homing Axis.

   procedure Restore_All_Homing_Drivers (This : Module_Instance);
   --  Restore temporary TMC2240 homing settings for every homable axis.

   package Homing_Event_Subscriber_Shared_Pointers is new
     Prunt.Limited_Shared_Pointers (Homing_Event_Subscriber'Class);

   function Return_False (Left, Right : Homing_Event_Subscriber_Shared_Pointers.Ref with Unreferenced) return Boolean
   is (False);
   --  Return False.

   package Homing_Subscriber_Vectors is new
     Ada.Containers.Vectors (Positive, Homing_Event_Subscriber_Shared_Pointers.Ref, "=" => Return_False);

   type Axis_Start_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Axis                : Axis_Name;
   end record;

   overriding
   procedure Process_After_Block (This : Axis_Start_Event; Context : Block_End_Context'Class);
   --  Configure the axis homing drivers and notify subscribers that axis homing has started.

   overriding
   function Describe_Block_End (This : Axis_Start_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Axis_Loop_Move_Event is new Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Axis_Loop_Move_Event; Context : Block_End_Context'Class);
   --  Wait for an axis loop move to finish before processing the following block.

   overriding
   function Describe_Block_End (This : Axis_Loop_Move_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Axis_Finish_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Axis                : Axis_Name;
   end record;

   overriding
   procedure Process_After_Block (This : Axis_Finish_Event; Context : Block_End_Context'Class);
   --  Notify subscribers that axis homing has finished and restore the axis homing drivers.

   overriding
   function Describe_Block_End (This : Axis_Finish_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Delta_Setup_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
   end record;

   overriding
   procedure Process_After_Block (This : Delta_Setup_Event; Context : Block_End_Context'Class);
   --  Configure all delta homing drivers and notify subscribers that grouped homing has started.

   overriding
   function Describe_Block_End (This : Delta_Setup_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Delta_Loop_Move_Event is new Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Delta_Loop_Move_Event; Context : Block_End_Context'Class);
   --  Wait for a delta loop move to finish before processing the following block.

   overriding
   function Describe_Block_End (This : Delta_Loop_Move_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Check_Released_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Axis                : Axis_Name;
      Loop_Setup          : Pass_Setup;
   end record;

   overriding
   procedure Process_After_Block (This : Check_Released_Event; Context : Block_End_Context'Class);
   --  Fail homing if any detector associated with the axis remains active after backoff.

   overriding
   function Describe_Block_End (This : Check_Released_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Check_Motor_Released_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Loop_Setup          : Pass_Setup;
      Motor               : Motor_Name;
   end record;

   overriding
   procedure Process_After_Block (This : Check_Motor_Released_Event; Context : Block_End_Context'Class);
   --  Fail homing if the selected motor group's detector remains active after backoff.

   overriding
   function Describe_Block_End (This : Check_Motor_Released_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Delta_Clear_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
   end record;

   overriding
   procedure Process_After_Block (This : Delta_Clear_Event; Context : Block_End_Context'Class);
   --  Notify subscribers that grouped delta homing has finished and restore all homing drivers.

   overriding
   function Describe_Block_End (This : Delta_Clear_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Homing_Abort_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
   end record;

   overriding
   procedure Process_After_Block (This : Homing_Abort_Event; Context : Block_End_Context'Class);
   --  Restore all homing drivers once the motion queued by an abandoned homing sequence has stopped.

   overriding
   function Describe_Block_End (This : Homing_Abort_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", others => <>));

   type Homing_Estimate_Event is new Extra_Block_Resetting_Data with null record;
   --  Ends the block in which a print-time estimate takes an axis, or the delta towers, to their home position
   --  instead of planning detector passes, which it can not plan as it can not read the detectors.

   overriding
   function Describe_Block_End (This : Homing_Estimate_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Homing", Unknown_Duration => True, others => <>));

   function StallGuard_Threshold_Path
     (Config : User_Config; Linear_Delta : Boolean; Axis : Axis_Name) return Prunt.Config.Config_Path;
   --  Return the configuration path of the StallGuard threshold of Axis's homing detector. Raises Constraint_Error
   --  unless Axis homes to a StallGuard2 or StallGuard4 detector, which no axis does when Linear_Delta.

   function Uses_Slow_Approach (Detector : User_Config_Homing_Detector) return Boolean
   is (Detector.Kind not in StallGuard2 | StallGuard4);
   --  Return whether Home_To_Detector homing with Detector backs off after the fast pass and approaches again at the
   --  slow velocity.

   procedure Queue_Detector_Passes
     (Planner              : Planner_Interface'Class;
      Self_Ref             : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Axis                 : Axis_Name;
      Method               : User_Config_Homing_To_Detector;
      Motion               : User_Config_Homing_Motion;
      Fast_Setup           : Pass_Setup;
      Slow_Setup           : Pass_Setup;
      Any_Initially_Active : Boolean);
   --  Queue the detector passes of Home_To_Detector homing for Axis: the position reset that starts them, a backoff
   --  when Any_Initially_Active, the fast pass and, when Uses_Slow_Approach, the backoff, release check and slow pass.
   --  Only the slow pass uses Slow_Setup. The last pass carries Axis_Finish_Event. Planner must also implement
   --  My_Modules.Loop_Move_Planner_Interface.

   procedure Auto_Home
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_No_Value;
      --  Flag with no value (`G28 X`) to home the X axis.
      Y        : Gcode_Optional_No_Value;
      --  Flag with no value (`G28 Y`) to home the Y axis.
      Z        : Gcode_Optional_No_Value
      --  Flag with no value (`G28 Z`) to home the Z axis.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G28");
   --  Home the selected axes (or all axes when no flags are given, e.g. `G28`) using the detectors, speeds, and
   --  prerequisites configured under Homing.
   --
   --  On Cartesian and CoreXY machines you can home individual axes (for example, `G28 X Y`); any prerequisite axes
   --  are homed or positioned automatically first. On Linear Delta machines, any `G28` command homes all three towers
   --  together.
   --
   --  Marlin differences: The `A`, `B`, `C`, `U`, `V`, `W` axis flags are not supported, and the `L`, `O`, and `R`
   --  options are not yet implemented.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize
        (Config_In                              : User_Config;
         Config_Data_In                         : Prunt.Config.Config_Data;
         Input_Switches_Module_Instance_Ref_In  : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Kinematics_Module_Instance_Ref_In      : My_Modules.Module_Instance_Shared_Pointers.Ref;
         TMC2240_Drivers_Module_Instance_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Linear_Delta_In                        : Boolean);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Subscribe_To_Homing (Subscriber : not null access function return Homing_Event_Subscriber'Class);

      overriding
      function Get_Homing_Parameters (Axis : Axis_Name; Motor : Motor_Name) return Axis_Homing_Parameters;

      overriding
      function StallGuard_Setup (Axis : Axis_Name) return StallGuard_Axis_Setup;

      overriding
      function StallGuard_Threshold_Is_Overridden (Axis : Axis_Name) return Boolean;

      overriding
      procedure Set_StallGuard_Threshold (Axis : Axis_Name; Threshold : Integer);

      procedure Notify_Homing_Axis_Start (Axis : Axis_Name);

      procedure Notify_Homing_Axis_Finish (Axis : Axis_Name);

      function Get_Config return User_Config;
      --  Return the configuration. Only Set_StallGuard_Threshold changes it after startup. G28 takes one copy when it
      --  starts, but configures the StallGuard driver of each axis with the threshold of the moment that the axis
      --  starts homing on the hardware, so a new threshold applies from the next homing move on.

      function Switch_Is_Normally_Closed (Switch : Input_Switch_Name) return Boolean;
      function Switch_Is_Enabled (Switch : Input_Switch_Name) return Boolean;
      function Motor_Affects_Axis (Motor : Motor_Name; Axis : Axis_Name) return Boolean;
      function Get_Kinematics_Homing_Configuration return Kinematics_Module.Kinematics_Homing_Configuration;
      function Get_TMC2240_Drivers_Module_Instance_Ref return My_Modules.Module_Instance_Shared_Pointers.Ref;

   private

      Config                              : User_Config;
      Config_Data                         : Prunt.Config.Config_Data;
      Subscribers                         : Homing_Subscriber_Vectors.Vector;
      Input_Switches_Module_Instance_Ref  : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Kinematics_Module_Instance_Ref      : My_Modules.Module_Instance_Shared_Pointers.Ref;
      TMC2240_Drivers_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Linear_Delta                        : Boolean := False;
      --  Whether the kinematics are linear delta, so that G28 homes the towers instead of single axes.
   end Module_Instance;

end Prunt.Default_Modules.Homing;
