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
with Prunt.Default_Modules.Basic_Motor_Drivers;
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Motor_Drivers;
with Prunt.Default_Modules.TMC2240_Drivers;
with Prunt.Gcode_Arguments;
with Prunt.Kinematic_Transforms;
with Prunt.Live_Scale_Slews;
with Prunt.Motion_Planner;
with Prunt.Module_Types; use Prunt.Module_Types;

generic
   use My_Controller_Generic_Types;
   with package Transforms is new Prunt.Kinematic_Transforms (Motor_Name, Motor_Position);
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   with package Motor_Drivers_Module is new Default_Modules.Motor_Drivers;
   with package Basic_Motor_Drivers_Module is new
     Default_Modules.Basic_Motor_Drivers (Motor_Drivers_Module => Motor_Drivers_Module, others => <>);
   with package TMC2240_Drivers_Module is new
     Default_Modules.TMC2240_Drivers (Motor_Drivers_Module => Motor_Drivers_Module, others => <>);
   --  The modules that give Motor_Drivers_Module each motor's configuration, which this module reads while it
   --  initializes.
package Prunt.Default_Modules.Kinematics is

   type Delta_Tower_Motor_Array is array (Transforms.Delta_Tower_Name, Motor_Name) of Boolean;
   --  Membership map from each logical tower to all of its physical drive motors.

   type Motion_Planner_Configuration is record
      Parameters              : Motion_Planner.Kinematic_Parameters;
      Transform               : Transforms.Kinematic_Transform := Transforms.Default_Transform;
      Maximum_Live_Flow_Scale : Dimensionless := 1.0;
      --  The configured Maximum_Live_Flow_Scale, which the controller gives the extruder motors' step rate room for.
      Maximum_Pause_Overshoot : Dimensionless := Live_Scale_Slews.Default_Overshoot;
      --  The configured Maximum_Pause_Overshoot, which the step generator pauses and changes the live scales within.
   end record;

   type Kinematics_Homing_Kind is (Non_Delta_Kinematics, Linear_Delta_Kinematics);

   type Kinematics_Homing_Configuration (Kind : Kinematics_Homing_Kind := Non_Delta_Kinematics) is record
      case Kind is
         when Non_Delta_Kinematics =>
            null;

         when Linear_Delta_Kinematics =>
            Tower_Motors   : Delta_Tower_Motor_Array := [others => [others => False]];
            Planner_Config : Motion_Planner_Configuration := (others => <>);
      end case;
   end record;

   function Kinematics_Kind_Config_Path return Config.Config_Path;
   --  Return the typed path of the configured kinematics-kind selector for presentation dependencies.

   type Module_Instance_Interface is synchronized interface;

   function Get_Default_Motion_Planner_Configuration
     (This : Module_Instance_Interface) return Motion_Planner_Configuration
   is abstract;
   --  Return the current planner parameters and motor map.

   function Axis_Is_Motor_Separable (This : Module_Instance_Interface; Axis : Axis_Name) return Boolean is abstract;
   --  Return whether Axis maps independently.

   function Motor_Affects_Axis (This : Module_Instance_Interface; Motor : Motor_Name; Axis : Axis_Name) return Boolean
   is abstract;
   --  Return whether movement of Axis changes Motor's position.

   function Get_Homing_Configuration (This : Module_Instance_Interface) return Kinematics_Homing_Configuration
   is abstract;
   --  Return the kinematics information required to configure and execute homing.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   use Transforms;

   type User_Config_Cartesian_Axis_Name is (None, X_Axis, Y_Axis, Z_Axis, E_Axis)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Cartesian is array (Motor_Name) of User_Config_Cartesian_Axis_Name
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Core_XY_Axis_Name is (None, A_Axis, B_Axis, Z_Axis, E_Axis)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Core_XY is array (Motor_Name) of User_Config_Core_XY_Axis_Name
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Delta_Axis_Name is (None, Tower_A, Tower_B, Tower_C, E_Axis)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Delta_Motors is array (Motor_Name) of User_Config_Delta_Axis_Name
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Delta_Tower is record
      Arm_Length : Length range 0.000_001 * mm .. 1.0E100 * mm := 250.0 * mm;
      --  Centre-to-centre length of the diagonal pushrod connecting this tower's carriage to the effector.

      Angle : Standard.Prunt.Angle range -360.0 * deg .. 360.0 * deg := 0.0 * deg;
      --  Position of this tower around the build plate, measured counter-clockwise from the positive X axis (`0°` =
      --  right/+X, `90°` = rear/+Y, `210°` = front-left, `330°` = front-right).
   end record
   with Annotate => (Prunt_Config, User_Config);

   Default_Delta_Tower_A : constant User_Config_Kinematics_Delta_Tower := (Arm_Length => <>, Angle => 210.0 * deg);
   Default_Delta_Tower_B : constant User_Config_Kinematics_Delta_Tower := (Arm_Length => <>, Angle => 330.0 * deg);
   Default_Delta_Tower_C : constant User_Config_Kinematics_Delta_Tower := (Arm_Length => <>, Angle => 90.0 * deg);
   --  The default towers of a delta: front left, front right and rear, with the default arm length. These are named
   --  constants because the config generator carries a record component's own default into the schema only when it
   --  is a name. With an aggregate, the schema would show the type's defaults, which put every tower at `0°`.

   type User_Config_Kinematics_Delta is record
      --  Geometry and motor assignments for a three-tower linear delta printer.

      --  TODO: Add a labelled top-down and side-view diagram of a linear delta showing Delta_Radius, Arm_Length, and
      --  Tower_A (210°), Tower_B (330°), and Tower_C (90°) angles relative to +X/+Y.

      Motors : User_Config_Kinematics_Delta_Motors := [others => None];
      --  Assign each enabled motor to `Tower A`, `Tower B`, `Tower C`, or `E Axis` (extruder). Multiple motors can
      --  drive the same tower or extruder.

      Delta_Radius : Length range 0.0 * mm .. 1.0E100 * mm := 100.0 * mm;
      --  Horizontal distance from the centre of the build plate to the tower carriage hinge pivot, minus the
      --  effector's hinge offset (the radius of the circle on which the rods' top pivots lie relative to the nozzle).

      Tower_A : User_Config_Kinematics_Delta_Tower := Default_Delta_Tower_A;
      --  Rod length and angle for Tower A (default: front-left at `210°`).

      Tower_B : User_Config_Kinematics_Delta_Tower := Default_Delta_Tower_B;
      --  Rod length and angle for Tower B (default: front-right at `330°`).

      Tower_C : User_Config_Kinematics_Delta_Tower := Default_Delta_Tower_C;
      --  Rod length and angle for Tower C (default: rear at `90°`).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Kind is (Cartesian, Core_XY, Linear_Delta)
   with Annotate => (Prunt_Config, User_Config), Annotate => (Prunt_Config, Experimental, "Linear_Delta");

   type User_Config_Kinematics_Variant (Kind : User_Config_Kinematics_Kind := Cartesian) is record
      --  Choose your printer's mechanical layout and assign each enabled motor to the axis or tower it drives.

      case Kind is
         when Cartesian =>
            Cartesian : User_Config_Kinematics_Cartesian := [others => None];
            --  For printers where each motor moves one independent axis (such as bed-slingers and standard gantry
            --  printers), assign each enabled motor to `X`, `Y`, `Z`, or `E` (extruder). Leave unused motors on
            --  `None`.

         when Core_XY =>
            Core_XY : User_Config_Kinematics_Core_XY := [others => None];
            --  For CoreXY printers where two motors work together to move X and Y, assign them to `A Axis` and `B
            --  Axis` (`ΔA = ΔX + ΔY`, `ΔB = ΔX - ΔY`). Assign Z and extruder motors directly to `Z Axis` and `E Axis`,
            --  and leave unused motors on `None`.
            --
            --  **Fixing wrong directions:** Command a small `+X` and `+Y` jog and compare the actual motion:
            --
            --  Moves `-X` and `-Y`: reverse **both** A and B in [Motor Drivers](config:Motor_Drivers.Motors).
            --
            --  Moves `+X` and `-Y`: **swap** A and B assignments here.
            --
            --  Moves `-X` and `+Y`: **swap** A and B, and reverse **both** motors.
            --
            --  Moves `+Y` when commanded `+X` (X and Y swapped, same signs): reverse **B** only.
            --
            --  Moves `-Y` when commanded `+X` (X and Y swapped, opposite signs): reverse **A** only.

            --  TODO: Add an interactive CoreXY direction-troubleshooting widget and belt diagram where the user clicks
            --  the direction the toolhead actually moved during a +X/+Y test and gets the exact motor swap/reverse
            --  fix.

         when Linear_Delta =>
            Linear_Delta : User_Config_Kinematics_Delta := (others => <>);
            --  Three-tower linear delta printer. Configure rod lengths, delta radius, tower angles, and motor mapping.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Workspace_Kind is (Rectangular, Circular) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Workspace_Bounds (Kind : User_Config_Workspace_Kind := Rectangular) is record
      --  Soft travel limits defining the allowed X, Y, Z, and E coordinate range. Any move commanded outside these
      --  bounds is rejected before motion starts. The chosen shape (`Rectangular` or `Circular`) applies to X and Y.

      --  TODO: Add a diagram showing Rectangular (Lower_X/Y/Z to Upper_X/Y/Z) vs Circular (Radius centred at X=0, Y=0)
      --  workspace bounds.

      Lower_Z : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Minimum allowed Z coordinate (typically `0 mm` at the bed surface).

      Upper_Z : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Maximum allowed Z coordinate (your printable Z height).

      Lower_E : Length range -1.0E100 * mm .. 1.0E100 * mm := -1.0E100 * mm;
      --  Minimum allowed E coordinate. Keep the default (`-1E100`) to leave E unbounded—setting a finite E bound also
      --  disables automatic E coordinate rebasing during long prints.

      Upper_E : Length range -1.0E100 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Maximum allowed E coordinate. Keep the default (`1E100`) to leave E unbounded—setting a finite E bound also
      --  disables automatic E coordinate rebasing during long prints.

      case Kind is
         when Rectangular =>
            Lower_X : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Minimum allowed X coordinate (typically `0 mm`).

            Upper_X : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum allowed X coordinate (your X travel length).

            Lower_Y : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Minimum allowed Y coordinate (typically `0 mm`).

            Upper_Y : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum allowed Y coordinate (your Y travel length).

         when Circular =>
            Radius : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum horizontal distance allowed from the build-plate centre (`X = 0, Y = 0`).
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Deviation_Limits_Array is array (Axis_Name) of Length range 0.0 * mm .. 1.0E100 * mm
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Velocity_Limits_Array is
     array (Axis_Name) of Velocity range 1.0E-6 * mm / s .. 1.0E100 * mm / s
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Acceleration_Limits_Array is
     array (Axis_Name) of Acceleration range 1.0E-6 * mm / s**2 .. 1.0E100 * mm / s**2
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Jerk_Limits_Array is
     array (Axis_Name) of Jerk range 1.0E-6 * mm / s**3 .. 1.0E100 * mm / s**3
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Snap_Limits_Array is
     array (Axis_Name) of Snap range 1.0E-6 * mm / s**4 .. 1.0E100 * mm / s**4
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Axial_Crackle_Limits_Array is
     array (Axis_Name) of Crackle range 1.0E-6 * mm / s**5 .. 1.0E100 * mm / s**5
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Stereographic is record
      --  **Recommended (default).** Rounds corners with a smooth high-order curve that preserves continuity all the
      --  way through acceleration, jerk, snap, and crackle—keeping motion quiet and vibration-free while letting the
      --  toolhead carry speed smoothly through corners.

      --  TODO: Add an interactive corner-blending widget comparing Stereographic, Circular, Biarc, and Sharp_SCV paths
      --  and acceleration/jerk profiles as the user adjusts Axial_Deviation_Limits, Maximum_Corner_Miss_Distance,
      --  Shape_Bias, and Circularity.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  Maximum distance each axis may deviate from the sharp commanded corner while rounding it. Smaller values keep
      --  corners sharper at the cost of lower cornering speed; `0` forces exact stops on that axis.
      --
      --  The **E** entry limits extrusion deviation when `Extrusion Cornering` is set to `Smooth Deviation` (`0` makes
      --  all extrusion-rate changes instantaneous; unused in `Instantaneous Velocity Change` mode).

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum straight-line distance by which the rounded path may cut inside the exact corner point (commonly
      --  `0.05–0.1 mm` for crisp prints).

      Shape_Bias : Dimensionless range -1.0 .. 1.0 := 0.0;
      --  Shifts the rounding asymmetrically toward the incoming segment (negative values) or the outgoing segment
      --  (positive values). Leave at `0.0` for symmetric corners.

      Circularity : Dimensionless range 0.0 .. 1.0 := 0.0;
      --  Makes the blended corner closer to a circular arc (`1.0`) versus a sharper transition (`0.0`), without
      --  exceeding your deviation limits.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Circular is record
      --  Rounds line-to-line corners with an exact circular arc. Position and direction stay smooth, but acceleration
      --  jumps abruptly where the arc starts and ends (jerk, snap, and crackle limits are bypassed at those joins).
      --  Prefer **Stereographic** unless you specifically want circular fillets.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  Maximum per-axis deviation from the commanded corner. The **E** entry limits extrusion deviation in `Smooth
      --  Deviation` extrusion cornering and is unused in `Instantaneous Velocity Change` mode.

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum straight-line distance by which the circular arc may cut inside the exact corner point.

      Maximum_Radius : Length range 0.0 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Optional upper cap on the fillet arc's radius. Leave at `1E100` to let the deviation limits alone control
      --  fillet size.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Biarc is record
      --  Rounds line and arc/helix corners with two smoothly joined circular arcs where possible. Acceleration may
      --  jump at the endpoints and at the splice between the two arcs (jerk, snap, and crackle limits are bypassed at
      --  those points). Prefer **Stereographic** for the smoothest motion.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  Maximum per-axis deviation from the commanded corner. The **E** entry limits extrusion deviation in `Smooth
      --  Deviation` extrusion cornering and is unused in `Instantaneous Velocity Change` mode.

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum straight-line distance by which the biarc may cut inside the exact corner point.

      Shape_Bias : Dimensionless range -1.0 .. 1.0 := 0.0;
      --  Shifts the biarc toward the incoming segment (negative) or outgoing segment (positive). Leave at `0.0` for
      --  symmetric corners.

      Maximum_Trim : Length range 0.0 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Optional limit on how far back from the corner the biarc may start on each adjoining segment. Leave at
      --  `1E100` to let the deviation limits alone control trim length.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Sharp_SCV is record
      --  Keeps corners geometrically sharp without rounding and limits corner speed using Klipper-style **Square
      --  Corner Velocity** (matching Klipper's behaviour).
      --
      --  Because the direction changes instantaneously at the corner, acceleration, jerk, snap, and crackle limits are
      --  intentionally bypassed at the corner point. Junctions between pure-extruder moves and XYZ moves still come to
      --  a full stop.

      Square_Corner_Velocity : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 5.0 * mm / s;
      --  Maximum toolhead speed through an exact 90° corner (typically `5 mm/s`). Gentler angles can go faster; sharp
      --  180° reversals always come to a complete stop.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Kind is (Stereographic, Circular, Biarc, Sharp_SCV)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering (Kind : User_Config_Cornering_Kind := Stereographic) is record
      --  Choose how Prunt handles corners between consecutive moves: smooth corner rounding (**Stereographic**,
      --  recommended) or sharp corners with **Square Corner Velocity** (`Sharp SCV`).
      --
      --  Any corner that cannot be safely handled by the chosen method always comes to an exact stop instead of
      --  silently falling back to another method.

      case Kind is
         when Stereographic =>
            Stereographic_Params : User_Config_Cornering_Stereographic;

         when Circular =>
            Circular_Params : User_Config_Cornering_Circular;

         when Biarc =>
            Biarc_Params : User_Config_Cornering_Biarc;

         when Sharp_SCV =>
            Sharp_SCV_Params : User_Config_Cornering_Sharp_SCV;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Cornering_Kind is (Smooth_Deviation, Instantaneous_Velocity_Change)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Cornering (Kind : User_Config_Extrusion_Cornering_Kind := Smooth_Deviation) is record
      --  Choose how the extruder (E) adjusts its speed when consecutive moves have different extrusion rates (mm of
      --  filament per mm of XY travel—for example, switching from an outer wall to thicker infill or to a travel
      --  move). E always adjusts automatically for path shortening caused by XYZ corner rounding.

      --  TODO: Add a diagram comparing Smooth_Deviation (gradual E-rate ramp over Maximum_Transition_Distance) vs
      --  Instantaneous_Velocity_Change (step change capped by Maximum_Velocity_Change), showing how
      --  Minimum_Smoothed_Decrease_Ratio keeps travel-move transitions sharp so filament doesn't ooze into travel.

      Maximum_Velocity_Change : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 1.0 * mm / s;
      --  Maximum instant jump allowed in extruder speed at junctions where the extrusion rate changes abruptly (all
      --  changes in `Instantaneous Velocity Change` mode, and unsmoothed changes such as printing-to-travel in `Smooth
      --  Deviation` mode).
      --
      --  Prunt slows the corner until the instant E speed jump fits within this limit; `0` forces a full stop at every
      --  abrupt extrusion-rate change. Normal E acceleration/jerk/snap/crackle limits still apply everywhere between
      --  junctions.

      case Kind is
         when Smooth_Deviation =>
            --  Blend gradual extrusion-rate changes smoothly across the junction so all E acceleration, jerk, snap,
            --  and crackle limits are respected without slowing down XYZ corners unnecessarily.
            Maximum_Transition_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 2.0 * mm;
            --  Maximum distance along the path on each side of a junction over which Prunt may gradually blend an
            --  extrusion-rate change (also bounded by the **E** entry in `Axial Deviation Limits`).
            --
            --  Prunt uses only as much distance as needed to keep full corner speed. Any change that cannot be
            --  blended—including with `0` E deviation or `Sharp SCV` cornering—falls back to `Maximum Velocity
            --  Change`. Set to `0` to disable smoothing.

            Minimum_Smoothed_Decrease_Ratio : Dimensionless range -1.0 .. 1.0 := 0.1;
            --  Controls when a **drop** in extrusion rate is smoothed versus kept abrupt. Smoothing runs only when
            --  `new_rate / old_rate` is at least this value.
            --
            --  The default (`0.1`) keeps sharp drops—such as entering a travel move or retraction—instant so the
            --  extruder does not keep pushing filament into a travel move. Use `0` to smooth into travel moves (not
            --  retractions), `-1` to smooth all decreases, or `1` to smooth none.

            Minimum_Smoothed_Increase_Ratio : Dimensionless range -1.0 .. 1.0 := 0.1;
            --  Controls when a **rise** in extrusion rate is smoothed versus kept abrupt. Smoothing runs only when
            --  `old_rate / new_rate` is at least this value.
            --
            --  The default (`0.1`) keeps sharp rises—such as leaving a travel move or retraction—instant so the
            --  extruder does not start extruding early during a travel move. Use `0` to smooth out of travel moves
            --  (not retractions), `-1` to smooth all increases, or `1` to smooth none.

         when Instantaneous_Velocity_Change =>
            --  Apply every extrusion-rate change instantaneously at the junction, slowing the corner if needed to stay
            --  within `Maximum Velocity Change`. The cornering model's E deviation limit is ignored.
            null;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Normalization is record
      --  Smooths out tiny, meaningless extrusion-rate fluctuations between adjacent printing moves caused by G-code
      --  coordinate rounding. Merging those tiny differences lets consecutive segments share one constant extrusion
      --  ratio so the extruder doesn't unnecessarily speed up, slow down, or slow down corners.
      --
      --  The total filament extruded across each merged run is preserved exactly. Travel moves, retractions, E-only
      --  moves, and dwells always end a run. Set all three values to `0` to disable normalization.

      --  TODO: Add a diagram showing noisy per-segment E/XY ratios from rounded G-code coordinates being normalized
      --  into a flat constant ratio while preserving total extruded filament.

      Maximum_Relative_Adjustment : Dimensionless range 0.0 .. 1.0 := 0.005;
      --  Largest fractional change (`0.005` = 0.5%) allowed to any single move's extrusion so neighbouring moves can
      --  share one uniform extrusion ratio. Even at `0`, differences explained purely by `E Resolution` and `XYZ
      --  Resolution` rounding are still cleaned up.

      E_Resolution : Length range 0.0 * mm .. 1.0E100 * mm := 0.000_01 * mm;
      --  Rounding precision of `E` coordinates in your slicer's G-code (default `0.00001 mm` for 5 decimal places).
      --  Tells Prunt how much E difference could simply be slicer rounding.

      XYZ_Resolution : Length range 0.0 * mm .. 1.0E100 * mm := 0.001 * mm;
      --  Rounding precision of `X`, `Y`, `Z`, and arc-centre coordinates in your slicer's G-code (default `0.001 mm`
      --  for 3 decimal places). Tells Prunt how much move-length difference could simply be slicer rounding.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics is record
      --  Machine geometry, travel bounds, speed/acceleration limits, and cornering settings.

      Workspace_Bounds : User_Config_Workspace_Bounds := (others => <>);
      --  Allowed X, Y, Z, and E travel boundaries for your printer.

      Ignore_E_In_XYZE : Boolean := True;
      --  **Keep enabled for standard 3D printing.** When enabled (matching Marlin and Klipper), the G-code feedrate
      --  (`F`) applies only to X/Y/Z toolhead speed, and the extruder automatically keeps up within its own speed
      --  limit. A move without X/Y/Z travel, such as `G1 E10 F120`, uses `F` as the extruder speed instead, within the
      --  E speed limit.
      --
      --  When disabled, `F` is split across X, Y, Z, and E together—so a command like `G1 X1 E100 F100` would slow X
      --  down to ~1 mm/min instead of 100 mm/min. Per-axis velocity limits are always respected either way.
      --
      --  When disabled, the tangential acceleration, jerk, snap, and crackle limits are also measured along X, Y, Z,
      --  and E together. Where `Smooth Deviation` extrusion cornering blends between two different amounts of
      --  extrusion per millimetre, that combined speed changes even while X, Y, and Z keep a constant speed, so the
      --  blend is lengthened as far as its E deviation and distance limits allow, and the toolhead slows there as far
      --  as these limits still require.

      Maximum_Tangential_Velocity : Velocity range 0.000_001 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Global cap on combined toolhead speed along the path (regardless of direction).
      --
      --  **Tip:** Most users set this very high (such as `1E100` to effectively disable it) and control speeds using
      --  `Axial Velocity Limits` below instead.

      Maximum_Tangential_Acceleration : Acceleration range 0.000_001 * mm / s**2 .. 1.0E100 * mm / s**2 :=
        1.0E100 * mm / s**2;
      --  Global cap on how fast the toolhead can speed up or slow down **along** the path (does not limit turning
      --  around corners, which is controlled by `Axial Acceleration Limits`).
      --
      --  Set to `1E100` (default) to disable; values above `1E24` are treated as `1E24`. Cannot be set so low that
      --  reaching top speed would take more than 30 seconds.

      Maximum_Tangential_Jerk : Jerk range 0.000_001 * mm / s**3 .. 1.0E100 * mm / s**3 := 1.0E100 * mm / s**3;
      --  Global cap on how quickly tangential acceleration can change along the path (rate of change of acceleration).
      --
      --  Set to `1E100` (default) to disable; values above `1E24` are treated as `1E24`. Cannot be set so low that
      --  reaching top speed would take more than 1 minute.

      Maximum_Tangential_Snap : Snap range 0.000_001 * mm / s**4 .. 1.0E100 * mm / s**4 := 1.0E100 * mm / s**4;
      --  Global cap on how quickly tangential jerk can change along the path (rate of change of jerk).
      --
      --  Set to `1E100` (default) to disable; values above `1E24` are treated as `1E24`. Cannot be set so low that
      --  reaching top speed would take more than 2 minutes.

      Maximum_Tangential_Crackle : Crackle range 0.000_001 * mm / s**5 .. 1.0E100 * mm / s**5 := 1.0E100 * mm / s**5;
      --  Global cap on how quickly tangential snap can change along the path (rate of change of snap).
      --
      --  Set to `1E100` (default) to disable; values above `1E24` are treated as `1E24`. Cannot be set so low that
      --  reaching top speed would take more than 4 minutes.

      Axial_Velocity_Limits : User_Config_Axial_Velocity_Limits_Array := [others => 10.0 * mm / s];
      --  Maximum speed for each axis (X, Y, Z, and E). Can also be adjusted at runtime with
      --  [M203](gcode:Kinematics.Set_Max_Feedrate). A live flow above 100 % runs the extruder faster in proportion,
      --  see `Maximum Live Flow Scale`.

      Axial_Acceleration_Limits : User_Config_Axial_Acceleration_Limits_Array := [others => 100.0 * mm / s**2];
      --  Maximum acceleration for each axis (how quickly the axis can speed up or slow down).
      --
      --  Set to `1E100` to disable this limit and rely on higher-order limits below (values above `1E24` are treated
      --  as `1E24`). Cannot be set so low that an axis would need more than 30 seconds to reach its top speed.
      --
      --  Pausing, and the live feedrate and flow controls, change the speed of motion as it runs, and keep within
      --  `Maximum Pause Overshoot` of these limits while they do, so they take longer the longer an axis takes to
      --  reach its top speed. Limits for which a pause from full speed would take longer than `Maximum Pause Time`
      --  are rejected.

      --  TODO: Add an interactive motion-profile animation/widget showing how Acceleration, Jerk, Snap, and Crackle
      --  shape a velocity ramp (trapezoidal vs S-curve vs high-order smooth), plus a "Fill recommended Jerk / Snap /
      --  Crackle from Acceleration" helper button.

      Axial_Jerk_Limits : User_Config_Axial_Jerk_Limits_Array := [others => 100.0E2 * mm / s**3];
      --  Maximum **jerk** (rate of change of acceleration) for each axis. Lower values smooth out sudden kicks when
      --  accelerating, reducing frame ringing and noise; higher values allow snappier moves.
      --
      --  **Starting point:** `100 × acceleration` (for example, `5000E2` for `5000 mm/s²`). Set to `1E100` to disable
      --  (values above `1E24` are treated as `1E24`). Cannot be set so low that reaching top speed takes over 1
      --  minute. Note: this is true physical jerk in `mm/s³`, not Marlin's "jerk" speed parameter.

      Axial_Snap_Limits : User_Config_Axial_Snap_Limits_Array := [others => 100.0E5 * mm / s**4];
      --  Maximum **snap** (rate of change of jerk) for each axis, smoothing how quickly jerk ramps up and down.
      --
      --  **Starting point:** `100,000 × acceleration` (for example, `5000E5` for `5000 mm/s²`). Set to `1E100` to
      --  disable (values above `1E24` are treated as `1E24`). Cannot be set so low that reaching top speed takes over
      --  2 minutes.

      Axial_Crackle_Limits : User_Config_Axial_Crackle_Limits_Array := [others => 100.0E9 * mm / s**5];
      --  Maximum **crackle** (rate of change of snap) for each axis, providing ultra-smooth motion profiles.
      --
      --  **Starting point:** `1,000,000,000 × acceleration` (for example, `5000E9` for `5000 mm/s²`). Set to `1E100`
      --  to disable (values above `1E24` are treated as `1E24`). Cannot be set so low that reaching top speed takes
      --  over 4 minutes.

      Maximum_Live_Flow_Scale : Dimensionless range 1.0 .. 2.0 := 1.3;
      --  The highest flow scale that the web interface's live flow control can set, where 1.3 is 130 %. That control
      --  changes extrusion as the machine executes it, after the motion has been planned at the extruder's limits
      --  above, so a live flow above 100 % takes the extruder over them in proportion: at 130 % it may run at 1.3
      --  times its velocity limit, and likewise for its acceleration, jerk, snap and crackle. Only the step rate of
      --  the extruder's motors, which the hardware cannot exceed, is planned with room for this value, so a higher
      --  value allows more live flow and slows only the moves that that step rate is what slows. A value of 1 leaves
      --  no such room, and the live flow control can then only lower the flow. A change of the live flow is eased in
      --  as fast as keeps the extruder within `Maximum Pause Overshoot` of the limits above times this value, since
      --  the easing adds to its acceleration in proportion to its speed. The M221 flow scale is planned with the
      --  motion, so it stays within the extruder's limits without this.

      Maximum_Pause_Overshoot : Dimensionless range 0.001 .. 0.1 := 0.01;
      --  How far pausing may take the motion over the acceleration, jerk, snap and crackle limits above, as a
      --  fraction of them, where 0.01 is 1 %. Motion is planned to use those limits in full, and slowing it down adds
      --  to its acceleration in proportion to its speed, and likewise to its jerk, snap and crackle, so a pause needs
      --  some room over the limits. Prunt slows the motion as fast as keeps it within this room, and never above the
      --  velocity limits. Resuming, and the live feedrate and flow controls, change the speed and the flow within the
      --  same room.
      --
      --  More room makes pausing faster: from full speed it takes about 4.6 times as long as the slowest axis takes
      --  to reach its top speed at its acceleration limit with `0.001`, 3.4 times with `0.01` and 2.2 times with
      --  `0.1`. The extruder shares its room between pausing and the live flow control, as both can change its motion
      --  at once, so for it pausing takes about twice as long, and a change of the live flow over its whole range
      --  about 14, 9.4 and 4.7 times as long as the extruder takes to reach its top speed with those overshoots.

      Maximum_Pause_Time : Time range 1.0 * s .. 10.0 * s := 5.0 * s;
      --  The longest that pausing from full speed, and a change of the live flow over its whole range, may take
      --  within the limits above and `Maximum Pause Overshoot`. Limits for which either would take longer are
      --  rejected, with the limit that makes it slow named: to allow them, raise that limit, lower the limits below
      --  it, or raise `Maximum Pause Overshoot` or this time.

      Cornering : User_Config_Cornering := (others => <>);
      --  Choose how Prunt rounds or limits speed at path corners.

      Extrusion_Cornering : User_Config_Extrusion_Cornering := (others => <>);
      --  Choose how the extruder handles changes in extrusion rate between consecutive moves.

      Extrusion_Normalization : User_Config_Extrusion_Normalization := (others => <>);
      --  Clean up tiny G-code rounding jitter in extrusion rate between neighbouring moves so the extruder runs
      --  smoothly.

      Kinematics_Kind : User_Config_Kinematics_Variant := (others => <>);
      --  Choose your printer's mechanical layout (`Cartesian`, `Core XY`, or `Linear Delta`) and map motors to axes.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Kinematics : User_Config_Kinematics := (others => <>) with
        Annotate => (Prunt_Config, Category, "motion", "Motion & travel", 20);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config, register Config_Data for saving and map the motors to axes.

   function Planner_Workspace_Bounds (Config : User_Config_Workspace_Bounds) return Motion_Planner.Workspace_Bounds;
   --  Convert the configured workspace bounds to the representation used by the motion planner.

   function Hypot (X, Y : Length) return Length;

   procedure Workspace_Tower_Extents
     (Workspace      : User_Config_Workspace_Bounds;
      Tower_X        : Length;
      Tower_Y        : Length;
      Maximum_DX     : out Length;
      Maximum_DY     : out Length;
      Maximum_Radius : out Length);
   --  Return the maximum horizontal component distances and radial distance from a delta tower to any point in the
   --  configured workspace.

   function Delta_Towers_Coincide (First, Second : Delta_Tower_Parameters; Delta_Radius : Length) return Boolean;
   --  Return whether two towers of a delta with this radius stand in the same place, as they do when their angles
   --  are equal or a whole turn apart. The towers then no longer span the XY plane, and an XY move gives their
   --  carriages the same motion. The towers count as coinciding when they are closer than a millionth of the radius,
   --  so that the rounding of the positions of two equal angles is allowed for.

   function Build_Cornering_Parameters (Cornering : User_Config_Cornering) return Motion_Planner.Cornering_Parameters;

   function Build_Extrusion_Cornering_Parameters
     (Cornering : User_Config_Extrusion_Cornering) return Motion_Planner.Extrusion_Cornering_Parameters;

   --  Convert the selected user-config cornering branch to the corresponding planner parameters.

   ------------------------------------------------------------------------------------------------------------------
   --  Limits which the feedrate profile solvers can work with
   --
   --  Prunt.Motion_Planner.Trajectory.Solvers is verified for acceleration, jerk, snap and crackle limits up to
   --  2**80, about 1.2E24, and for requests in which the highest speed can be reached in reasonable time under each
   --  limit alone. A phase of a ramp which would have to last a day is cut short there, and the profile is then
   --  rejected. This module keeps far away from both. The settings accept limits up to 1.0E100, which is how a limit
   --  is disabled, but no limit above Derivative_Limit_Max is handed to the planner: Bounded_Limits lowers it to
   --  that, which leaves it just as disabled. And no limit is accepted which is slow, as defined below, for the
   --  speed it applies to.
   --
   --  With the top speed V and B = Reach_Time, a limit is slow if V is more than B times an acceleration limit,
   --  B**2 times a jerk limit, 2 * B**3 times a snap limit or 8 * B**4 times a crackle limit. The fastest ramp from
   --  rest to V which that limit alone allows then lasts longer than B, 2 * B, 4 * B or 8 * B: half a minute to four
   --  minutes. A higher limit or a lower speed is never slow, so a limit may still be set very high to disable it.
   --
   --  The speed which an axis's limits are compared with is the lower of its own velocity limit and the tangential
   --  one, since the planner divides both the axis's velocity limit and its derivative limits by the same component
   --  of the direction of travel. For E it is E's own velocity limit when Ignore_E_In_XYZE is set, because the
   --  tangential velocity is then measured in XYZ and does not bound the speed of E. The speed which the tangential
   --  limits are compared with is the lower of the tangential velocity limit and the fastest speed along any
   --  direction which the axial velocity limits allow together, which with Ignore_E_In_XYZE is the faster of XYZ
   --  together and E alone, as E-only moves measure their speed in E.
   ------------------------------------------------------------------------------------------------------------------

   Derivative_Limit_Max : constant := 1.0E24;
   --  The largest acceleration, jerk, snap or crackle limit which the planner is given, in mm/s**2 through mm/s**5.

   function Bounded_Limits (Params : Motion_Planner.Kinematic_Parameters) return Motion_Planner.Kinematic_Parameters;
   --  Params with each acceleration, jerk, snap and crackle limit above Derivative_Limit_Max lowered to it, and
   --  everything else, the limits which are not above it included, exactly as it is.
   --
   --  Every set of parameters which this module hands to the planner has been through this: those built from the
   --  configuration, in Build_Motion_Planner_Configuration, and those which M203 and M205 change, in
   --  Change_Planner_Parameters. Nothing else gives the planner limits: other callers pass on parameters which
   --  they took from it, and the caps of M204 only ever lower a limit. So no limit above Derivative_Limit_Max
   --  reaches a solver, whatever the settings say.

   Reach_Time : constant Time := 30.0 * s;

   type Limited_Derivative is (Acceleration_Limit, Jerk_Limit, Snap_Limit, Crackle_Limit);

   type Slow_Limit is record
      Derivative : Limited_Derivative := Acceleration_Limit;
      Tangential : Boolean := False;
      --  The tangential limit, and otherwise the limit of Axis.
      Axis       : Axis_Name := X_Axis;
      Limit      : Dimensionless := 0.0;
      --  The limit, in mm/s**2 through mm/s**5.
      Top_Speed  : Velocity := 0.0 * mm / s;
      --  The speed which it is too low for.
      Minimum    : Dimensionless := 0.0;
      --  The lowest limit which is not slow for Top_Speed.
   end record;

   procedure Find_Slow_Limits
     (Params : Motion_Planner.Kinematic_Parameters; Report : not null access procedure (Problem : Slow_Limit));
   --  Call Report for each acceleration, jerk, snap and crackle limit of Params which is slow.

   function Slow_Limit_Message (Problem : Slow_Limit) return String;
   --  What is wrong with the limit and what would put it right, for the user.

   type Live_Scale_Settings is record
      Maximum_Flow_Scale : Dimensionless := 1.0;
      Overshoot          : Dimensionless := Live_Scale_Slews.Default_Overshoot;
      Maximum_Time       : Time := 5.0 * s;
   end record;
   --  The configured Maximum_Live_Flow_Scale, Maximum_Pause_Overshoot and Maximum_Pause_Time, which the scales that
   --  the step generator pauses and applies the live controls with are checked against.

   function Live_Scale_Settings_Of (Kinematics : User_Config_Kinematics) return Live_Scale_Settings
   is ((Maximum_Flow_Scale => Kinematics.Maximum_Live_Flow_Scale,
        Overshoot          => Kinematics.Maximum_Pause_Overshoot,
        Maximum_Time       => Kinematics.Maximum_Pause_Time));

   function Slow_Slew_Message
     (Kind     : Live_Scale_Slews.Scale_Kind;
      Seconds  : Time;
      Cause    : Live_Scale_Slews.Slew_Cause;
      Settings : Live_Scale_Settings) return String;
   --  What is wrong with limits that make pausing from full speed, for Live_Scale_Slews.Speed_Scale, or a change of
   --  the live flow scale over its whole range, take Seconds, more than Settings.Maximum_Time, and what would put it
   --  right, for the user. Cause is the limit that makes it slow.

   procedure Find_Slow_Slews
     (Params   : Motion_Planner.Kinematic_Parameters;
      Settings : Live_Scale_Settings;
      Report   :
        not null access procedure
          (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause));
   --  Call Report for each scale that the step generator would move for longer than Settings.Maximum_Time over its
   --  whole range with the configured limits Params, room for live flow scales of up to Settings.Maximum_Flow_Scale
   --  and Settings.Overshoot, see Live_Scale_Slews.Full_Slew_Time.

   procedure Report_Slow_Limits
     (Params              : Motion_Planner.Kinematic_Parameters;
      Settings            : Live_Scale_Settings;
      Report_Config_Error : not null access procedure (Path : Config.Config_Path; Message : Virtual_String));
   --  Report each slow limit of Params at the setting which holds it. If none is slow, report each scale that
   --  Find_Slow_Slews finds at the setting of the limit that makes it slow.

   procedure Check_No_Slow_Limits
     (Params                         : Motion_Planner.Kinematic_Parameters;
      Caps                           : Motion_Planner.Motion_Limits;
      Configured_Tangential_Velocity : Velocity;
      Settings                       : Live_Scale_Settings);
   --  Raise Gcode_Bad_Inputs_Error if a limit of Params is slow, by itself for Configured_Tangential_Velocity or with
   --  Caps, or if Find_Slow_Slews finds a scale that would move too slowly for Params. The caps lower the planned
   --  limits of some moves, not the limits that the scales move within.
   --  Raise Gcode_Bad_Inputs_Error with the message of the first slow limit of Params, the parameters which the
   --  planner holds or is to hold, or of Params as Caps lower them. Params must pass by themselves as well as with the
   --  caps, because g-code cancellation removes the caps and a cap on a velocity can be what keeps a limit from being
   --  slow.
   --
   --  By themselves, Params are checked with Configured_Tangential_Velocity, the tangential velocity limit of the
   --  configuration, where the planner's is lower. The controller lowers the planner's on a linear delta to what the
   --  motors allow, and checking the configured one keeps M500 from saving limits which loading the configuration
   --  rejects. The caps are never saved, so with them Params are checked as they are, with the speed which the planner
   --  can actually reach. A cap which that speed keeps from being slow then does not stop M203 or M205 from setting
   --  limits which are not slow themselves.

   type Axial_Update_Set is array (Axis_Name) of Boolean;

   type Runtime_Kinematics_Updates is record
      Has_Axial_Velocity_Limit     : Axial_Update_Set := [others => False];
      Axial_Velocity_Limits        : Axial_Velocities := [others => 1.0E-6 * mm / s];
      Has_Axial_Acceleration_Limit : Axial_Update_Set := [others => False];
      Axial_Acceleration_Limits    : Axial_Accelerations := [others => 1.0E-6 * mm / s**2];
      Has_Axial_Jerk_Limit         : Axial_Update_Set := [others => False];
      Axial_Jerk_Limits            : Axial_Jerks := [others => 1.0E-6 * mm / s**3];
      Has_Axial_Snap_Limit         : Axial_Update_Set := [others => False];
      Axial_Snap_Limits            : Axial_Snaps := [others => 1.0E-6 * mm / s**4];
      Has_Axial_Crackle_Limit      : Axial_Update_Set := [others => False];
      Axial_Crackle_Limits         : Axial_Crackles := [others => 1.0E-6 * mm / s**5];
   end record;

   type Kinematics_Config_Update is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Updates             : Runtime_Kinematics_Updates;
   end record;

   overriding
   procedure Process_After_Block (This : Kinematics_Config_Update; Context : Block_End_Context'Class);
   --  Apply kinematic-limit changes.

   overriding
   function Describe_Block_End (This : Kinematics_Config_Update with Unreferenced) return Block_End_Description
   is ((Reason => "Changing kinematic limits", others => <>));

   procedure Change_Planner_Parameters
     (Planner                        : Planner_Interface'Class;
      Self_Ref                       : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Params                         : Motion_Planner.Kinematic_Parameters;
      Updates                        : Runtime_Kinematics_Updates;
      Configured_Tangential_Velocity : Velocity;
      Settings                       : Live_Scale_Settings);
   --  Give the planner Params with their limits bounded, as M203 or M205 leaves them, and have Updates applied to
   --  the configuration once the planner has changed over. Raises Gcode_Bad_Inputs_Error instead if a limit would
   --  then be slow, by itself for Configured_Tangential_Velocity or with the planner's caps, or a scale would move too
   --  slowly, as Check_No_Slow_Limits defines. Updates holds the values as they were given, which is what M500
   --  saves.

   function Build_Motion_Planner_Configuration
     (Config : User_Config; Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class)
      return Motion_Planner_Configuration;
   --  Build the motion-planner configuration.

   procedure Set_Max_Feedrate
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  New X-axis maximum speed in mm/s (optional, for example `M203 X300 Y300`).
      Y        : Gcode_Optional_Float;
      --  New Y-axis maximum speed in mm/s (optional).
      Z        : Gcode_Optional_Float;
      --  New Z-axis maximum speed in mm/s (optional).
      E        : Gcode_Optional_Float;
      --  New E-axis maximum speed in mm/s (optional).
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M203");
   --  Change the maximum speed limit (in mm/s) for one or more axes at runtime.
   --
   --  Only axes you include are modified. Waits for queued motion to stop before taking effect. Changes can be saved
   --  with `M500`, unless locked by a configuration override.
   --
   --  A speed is rejected if the axis's current acceleration, jerk, snap, or crackle limit is too low to reach it
   --  within 30 seconds, 1 minute, 2 minutes, or 4 minutes respectively.

   procedure Set_Dynamic_Kinematic_Limits
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String;
      --  Must be set to `"Prunt"` (for example, `M205 P"Prunt" A5000 J500000`) to avoid conflicts with Marlin G-code.
      A        : Gcode_Optional_Float;
      --  New axial acceleration limit in mm/s², applied to all axes (optional).
      J        : Gcode_Optional_Float;
      --  New axial jerk limit in mm/s³, applied to all axes (optional).
      S        : Gcode_Optional_Float;
      --  New axial snap limit in mm/s⁴, applied to all axes (optional).
      C        : Gcode_Optional_Float
      --  New axial crackle limit in mm/s⁵, applied to all axes (optional).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M205");
   --  Change the machine's global axial acceleration, jerk, snap, or crackle limits at runtime (stops motion first).
   --
   --  Values must be between `1E-6` and `1E100` (values above `1E24` are treated as `1E24`). A value is rejected if
   --  any axis would need more than 30 s (acceleration), 1 min (jerk), 2 min (snap), or 4 min (crackle) to reach its
   --  maximum speed. Changes can be saved with `M500`, unless locked by a configuration override.
   --
   --  To lower limits temporarily for specific print features (such as outer walls) without stopping, use `M204`
   --  instead.
   --
   --  Marlin differences: Completely different from Marlin's `M205`, so `P"Prunt"` is required.

   function Updated_Move_Limits
     (Current : Motion_Planner.Motion_Limits; A, J, S, C : Gcode_Optional_Float; X, Y, Z, E : Gcode_Optional_String)
      return Motion_Planner.Motion_Limits;
   --  The move caps that `M204` with these arguments leaves: Current with each given cap replaced, or removed where it
   --  is zero. Raises Gcode_Bad_Inputs_Error for any invalid argument, or if none is given.

   procedure Set_Move_Limits
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Virtual_String;
      --  Must be set to `"Prunt"` (for example, `M204 P"Prunt" A2000`) to avoid conflicts with Marlin G-code.
      A       : Gcode_Optional_Float;
      --  Tangential acceleration cap in mm/s² along the path. `0` removes the cap.
      J       : Gcode_Optional_Float;
      --  Tangential jerk cap in mm/s³ along the path. `0` removes the cap.
      S       : Gcode_Optional_Float;
      --  Tangential snap cap in mm/s⁴ along the path. `0` removes the cap.
      C       : Gcode_Optional_Float;
      --  Tangential crackle cap in mm/s⁵ along the path. `0` removes the cap.
      X       : Gcode_Optional_String;
      --  Single-quoted JSON object of X-axis caps (`Velocity`, `Acceleration`, `Jerk`, `Snap`, `Crackle`; `0` clears).
      Y       : Gcode_Optional_String;
      --  Single-quoted JSON object of Y-axis caps (`Velocity`, `Acceleration`, `Jerk`, `Snap`, `Crackle`; `0` clears).
      Z       : Gcode_Optional_String;
      --  Single-quoted JSON object of Z-axis caps (`Velocity`, `Acceleration`, `Jerk`, `Snap`, `Crackle`; `0` clears).
      E       : Gcode_Optional_String
      --  Single-quoted JSON object of E-axis caps (`Velocity`, `Acceleration`, `Jerk`, `Snap`, `Crackle`; `0` clears).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M204");
   --  Temporarily cap speed, acceleration, jerk, snap, or crackle for upcoming moves without stopping—ideal for
   --  slicer per-feature acceleration changes (such as slower outer walls and faster infill).
   --
   --  Caps can only lower limits below your configured/`M203`/`M205` limits. Omitted caps stay unchanged, setting any
   --  cap to `0` removes it, and all caps clear automatically if G-code is cancelled (not saved by `M500`).
   --
   --  Example (tangential cap): `M204 P"Prunt" A2000` (limits acceleration along the path without slowing corners).
   --
   --  Example (per-axis JSON caps): `M204 P"Prunt" X'{"Acceleration": 1500, "Velocity": 120}' Y'{"Acceleration":
   --  1500}'` (also slows corners that use those axes). Use single quotes around JSON payloads.
   --
   --  Each move obeys its own caps, including along its half of a rounded corner, and the speed at a corner obeys the
   --  lower caps of the two moves it joins, so switching caps mid-print never forces a pause. A cap is rejected if it
   --  is too low to reach top speed within 30 s (acceleration), 1 min (jerk), 2 min (snap), or 4 min (crackle).
   --
   --  Marlin differences: Uses Prunt's tangential and per-axis JSON cap syntax instead of Marlin's `P`/`R`/`T`/`S`
   --  parameters, so `P"Prunt"` is required.

   --  TODO: Add an M204 command builder widget in the G-Code Explorer so users can enter tangential or per-axis caps
   --  and copy a valid single-quoted JSON M204 line.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize
        (Config_In                            : User_Config;
         Config_Data_In                       : Config.Config_Data;
         Motor_Drivers_Module_Instance_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Ref);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      procedure Apply_Runtime_Config (Updates : Runtime_Kinematics_Updates);
      --  Apply the limits which Updates changes and record only those in the configuration, so that saving does not
      --  write the other live values over values patched into the stored configuration. Raises Constraint_Error if
      --  Updates changes an overridden limit.

      function Is_Overridden (Path : Prunt.Config.Config_Data_Paths.Vector) return Boolean;
      --  Return whether a configuration override fixes the value at Path.

      overriding
      function Get_Default_Motion_Planner_Configuration return Motion_Planner_Configuration;

      overriding
      function Axis_Is_Motor_Separable (Axis : Axis_Name) return Boolean;
      overriding
      function Motor_Affects_Axis (Motor : Motor_Name; Axis : Axis_Name) return Boolean;
      overriding
      function Get_Homing_Configuration return Kinematics_Homing_Configuration;

      function Get_Config return User_Config;
   private
      Config                            : User_Config;
      Config_Data                       : Prunt.Config.Config_Data;
      Motor_Drivers_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
   end Module_Instance;

end Prunt.Default_Modules.Kinematics;
