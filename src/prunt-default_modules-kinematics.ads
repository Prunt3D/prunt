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
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Motor_Drivers;
with Prunt.Gcode_Arguments;
with Prunt.Kinematic_Transforms;
with Prunt.Motion_Planner;
with Prunt.Module_Types; use Prunt.Module_Types;

generic
   use My_Controller_Generic_Types;
   with package Transforms is new Prunt.Kinematic_Transforms (Motor_Name, Motor_Position);
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   with package Motor_Drivers_Module is new Default_Modules.Motor_Drivers;
package Prunt.Default_Modules.Kinematics is

   type Delta_Tower_Motor_Array is array (Transforms.Delta_Tower_Name, Motor_Name) of Boolean;
   --  Membership map from each logical tower to all of its physical drive motors.

   type Motion_Planner_Configuration is record
      Parameters              : Motion_Planner.Kinematic_Parameters;
      Transform               : Transforms.Kinematic_Transform := Transforms.Default_Transform;
      Maximum_Live_Flow_Scale : Dimensionless := 1.0;
      --  The configured Maximum_Live_Flow_Scale. Parameters holds the configured E limits, without the headroom
      --  that the controller plans E with for it.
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

   type Module is new My_Modules.Module with null record;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class;
   --  Return the configuration schema.

   function Kinematics_Kind_Config_Path return Config.Config_Path;
   --  Return the typed path of the configured kinematics-kind selector for presentation dependencies.

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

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
      --  Length of the diagonal rod connecting this tower's carriage to the effector.

      Angle : Standard.Prunt.Angle range -360.0 * deg .. 360.0 * deg := 0.0 * deg;
      --  Counter-clockwise angle of this tower around the build-area centre. Zero degrees points along positive X.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Delta is record
      Motors : User_Config_Kinematics_Delta_Motors := [others => None];
      --  Assign each enabled motor to a tower or to the extruder axis. Multiple motors may drive the same tower or
      --  extruder axis.

      Delta_Radius : Length range 0.0 * mm .. 1.0E100 * mm := 100.0 * mm;
      --  Horizontal distance from the centre of the machine to each tower carriage axis.

      Tower_A : User_Config_Kinematics_Delta_Tower := (Arm_Length => 1.0 * mm, Angle => 210.0 * deg);
      --  Geometry for the front-left tower.

      Tower_B : User_Config_Kinematics_Delta_Tower := (Arm_Length => 1.0 * mm, Angle => 330.0 * deg);
      --  Geometry for the front-right tower.

      Tower_C : User_Config_Kinematics_Delta_Tower := (Arm_Length => 1.0 * mm, Angle => 90.0 * deg);
      --  Geometry for the rear tower.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics_Kind is (Cartesian, Core_XY, Linear_Delta)
   with Annotate => (Prunt_Config, User_Config), Annotate => (Prunt_Config, Experimental, "Linear_Delta");

   type User_Config_Kinematics_Variant (Kind : User_Config_Kinematics_Kind := Cartesian) is record
      --  This setting defines the kinematic system of your machine. The kinematics determine how the movement of
      --  individual motors is translated into the movement of the toolhead in the X, Y, and Z axes.

      case Kind is
         when Cartesian =>
            Cartesian : User_Config_Kinematics_Cartesian := [others => None];
            --  For a Cartesian machine, where a given motor only moves one axis, assign each motor to the axis it
            --  controls (X, Y, Z, or E for extruder). If a motor is not used, assign it to `None`.

         when Core_XY =>
            Core_XY : User_Config_Kinematics_Core_XY := [others => None];
            --  For a Core XY machine, where some motors move both the X and Y axis, assign the two motors that control
            --  the X and Y movement to the A and B axes. Assign the remaining motors to the axes they directly control
            --  (E for extruder and Z). If a motor is not used, assign it to `None`.
            --
            --  TODO: Put motion equations here and details on fixing direction.

         when Linear_Delta =>
            Linear_Delta : User_Config_Kinematics_Delta := (others => <>);
            --  A classic three-tower linear delta.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Workspace_Kind is (Rectangular, Circular) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Workspace_Bounds (Kind : User_Config_Workspace_Kind := Rectangular) is record
      --  Bounds of the commanded X/Y/Z/E coordinate space. The selected shape applies to X/Y only.

      Lower_Z : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Minimum allowed Z coordinate.

      Upper_Z : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Maximum allowed Z coordinate.

      Lower_E : Length range -1.0E100 * mm .. 1.0E100 * mm := -1.0E100 * mm;
      --  Minimum allowed E coordinate. The default of -1.0E100 effectively disables the lower extruder position limit.

      Upper_E : Length range -1.0E100 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Maximum allowed E coordinate. The default of 1.0E100 effectively disables the upper extruder position limit.

      case Kind is
         when Rectangular =>
            Lower_X : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Minimum allowed X coordinate.

            Upper_X : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum allowed X coordinate.

            Lower_Y : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Minimum allowed Y coordinate.

            Upper_Y : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum allowed Y coordinate.

         when Circular =>
            Radius : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Maximum radial distance from X=0, Y=0.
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
      --  Use an inverse-stereographic unit-tangent curve for supported line/helix combinations. This is the default
      --  and the only family that preserves the planner's higher-order endpoint continuity: position and its first
      --  four distance derivatives match the adjoining path at each endpoint.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  XYZ entries limit geometric deviation from the commanded path. The E entry limits extrusion error while E's
      --  density changes in Smooth_Deviation extrusion cornering; zero leaves every density change instant. The E
      --  entry is unused in Instantaneous_Velocity_Change mode.

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum distance by which the curve may miss the commanded corner point.

      Shape_Bias : Dimensionless range -1.0 .. 1.0 := 0.0;
      --  Bias the curve toward the incoming side when negative and toward the outgoing side when positive.

      Circularity : Dimensionless range 0.0 .. 1.0 := 0.0;
      --  Prefer a more circular-looking curve without increasing the allowed deviation.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Circular is record
      --  Use an exact circular fillet for supported line-to-line corners. Position and tangent are continuous and
      --  acceleration remains bounded, but acceleration may jump at the endpoints. Jerk, snap, and crackle limits do
      --  not apply to those endpoint jumps.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  XYZ entries limit geometric deviation. The E entry limits extrusion error while E's density changes in
      --  Smooth_Deviation extrusion cornering, and is unused in Instantaneous_Velocity_Change mode.

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum distance by which the arc may miss the commanded corner point.

      Maximum_Radius : Length range 0.0 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Maximum circular-fillet radius. The default of 1.0E100 leaves the radius effectively uncapped so the
      --  deviation limits determine its size.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Biarc is record
      --  Use two tangent circular arcs for line/helix corners where a certified biarc exists. Position and tangent are
      --  continuous. Acceleration may jump at the endpoints and at the internal arc splice, so jerk, snap, and crackle
      --  limits do not apply at those locations.

      Axial_Deviation_Limits : User_Config_Axial_Deviation_Limits_Array := [others => 0.1 * mm];
      --  XYZ entries limit geometric deviation. The E entry limits extrusion error while E's density changes in
      --  Smooth_Deviation extrusion cornering, and is unused in Instantaneous_Velocity_Change mode.

      Maximum_Corner_Miss_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Maximum distance by which the biarc may miss the commanded corner point.

      Shape_Bias : Dimensionless range -1.0 .. 1.0 := 0.0;
      --  Bias the biarc toward the incoming side when negative and toward the outgoing side when positive.

      Maximum_Trim : Length range 0.0 * mm .. 1.0E100 * mm := 1.0E100 * mm;
      --  Maximum distance that the biarc may trim from either adjoining path. The default of 1.0E100 leaves trimming
      --  effectively uncapped so the deviation limits determine the biarc size.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Sharp_SCV is record
      --  Keep corners between primitives with usable tangents geometrically sharp and use Klipper-style square-corner
      --  velocity to limit traversal speed according to the change in direction. Velocity direction is discontinuous;
      --  acceleration, jerk, snap, and crackle limits intentionally do not apply at that junction. Spatial tangents
      --  are compared in XYZ when Ignore_E_In_XYZE is enabled; mixed pure-E/spatial junctions become hard stops.

      Square_Corner_Velocity : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 5.0 * mm / s;
      --  Junction speed at a 90-degree corner. Shallower corners may be traversed faster and reversals still stop.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering_Kind is (Stereographic, Circular, Biarc, Sharp_SCV)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Cornering (Kind : User_Config_Cornering_Kind := Stereographic) is record
      --  Select the geometric and junction-limit model used at path corners. Unsupported or uncertifiable corners
      --  always become exact stops rather than silently changing to another cornering method.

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
      --  Choose how E changes speed when the commanded extrusion per unit path length changes at a junction that XYZ
      --  moves through. E position always accounts for the path shortening caused by XYZ corner blending.

      Maximum_Velocity_Change : Velocity range 0.0 * mm / s .. 1.0E100 * mm / s := 1.0 * mm / s;
      --  Maximum instantaneous change in E velocity at a segment junction where the extrusion ratio changes without
      --  being smoothed: every such junction in Instantaneous_Velocity_Change mode, and in Smooth_Deviation mode the
      --  ones its ratio minimums exclude or that cannot be smoothed. E position follows the path there, so the change
      --  is the extrusion ratio change times the junction speed and the junction is slowed until it fits. E
      --  acceleration, jerk, snap and crackle limits are waived only at the instantaneous change; all E limits still
      --  apply between junctions. Zero requires a stop at every such change in extrusion ratio.

      case Kind is
         when Smooth_Deviation =>
            Maximum_Transition_Distance : Length range 0.0 * mm .. 1.0E100 * mm := 2.0 * mm;
            --  E's extrusion ratio changes gradually along the path on both sides of the junction, so every E limit,
            --  including acceleration, jerk, snap and crackle, also holds through the junction. The change is spread
            --  over just enough of the path that E's limits do not slow the junction below the speed that the
            --  feedrate and XYZ cornering allow, but never further than this distance along the path on each side.
            --  The E entry of the cornering model's axial deviation limits also bounds the spread, and with it how
            --  far E departs from the commanded extrusion. A change that cannot be spread, including every change with
            --  zero E deviation or Sharp_SCV cornering, uses Maximum_Velocity_Change instead. Zero spreads no change.

            Minimum_Smoothed_Decrease_Ratio : Dimensionless range -1.0 .. 1.0 := 0.1;
            --  Where the extrusion ratio falls, the change is spread only if the new ratio divided by the old one is
            --  at least this; otherwise it is instant, within Maximum_Velocity_Change. The default makes changes into
            --  moves that extrude less than a tenth as much, do not extrude, or retract instant, so E does not keep
            --  extruding into a travel move. Zero spreads changes into travel moves but not into retracting moves, -1
            --  spreads every decrease, and 1 spreads none.

            Minimum_Smoothed_Increase_Ratio : Dimensionless range -1.0 .. 1.0 := 0.1;
            --  Where the extrusion ratio rises, the change is spread only if the old ratio divided by the new one is
            --  at least this; otherwise it is instant, within Maximum_Velocity_Change. The default makes changes out
            --  of moves that extrude less than a tenth as much, do not extrude, or retract instant, so E does not
            --  start extruding during a travel move. Zero spreads changes out of travel moves but not out of
            --  retracting moves, -1 spreads every increase, and 1 spreads none.

         when Instantaneous_Velocity_Change =>
            null;
            --  Every change in extrusion ratio is instant, within Maximum_Velocity_Change. The cornering model's E
            --  deviation entry is unused.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Normalization is record
      Maximum_Relative_Adjustment : Dimensionless range 0.0 .. 1.0 := 0.005;
      --  Neighbouring moves may share one extrusion ratio if that changes each move's extrusion by at most this
      --  fraction of it, so differences in extrusion ratio smaller than this are treated as negligible. Zero still
      --  removes the differences that rounding in the G-code can explain.

      E_Resolution : Length range 0.0 * mm .. 1.0E100 * mm := 0.000_01 * mm;
      --  The smallest step in the G-code's E values, such as 0.00001 mm for five decimal places. Rounding to it can
      --  change each move's extrusion by up to this much, so moves may share an extrusion ratio within that change.

      XYZ_Resolution : Length range 0.0 * mm .. 1.0E100 * mm := 0.001 * mm;
      --  The smallest step in the G-code's X, Y and Z values, including arc centres, such as 0.001 mm for three
      --  decimal places. Rounding to it changes each move's length, and with it how much the move extrudes at a given
      --  extrusion ratio, so moves may share an extrusion ratio within that change.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Kinematics is record
      --  This section contains settings related to the machine's movement, geometry, and motion planning.

      Workspace_Bounds : User_Config_Workspace_Bounds := (others => <>);
      --  Allowed commanded coordinate space.

      Ignore_E_In_XYZE : Boolean := True;
      --  This setting changes how the feedrate is applied when both the extruder (E) and other axes (X, Y, Z) are
      --  moving simultaneously. When enabled (which is the default and mimics the behaviour of most other 3D printer
      --  firmwares), the feedrate specified in the G-code command will only apply to the X, Y, and Z axes. The
      --  extruder will move as fast as necessary to keep up, within its velocity limits. This is generally the desired
      --  behaviour. If you disable this setting, the feedrate will be distributed among all moving axes, including the
      --  extruder.
      --
      --  For example, with the command 'G1 X1 E100 F100', if this setting is enabled, the X-axis will move at 100
      --  mm/min, and the E-axis will move proportionally. If disabled, the combined speed of the X and E axes will be
      --  100 mm/min, meaning the X axis will only move at approximately 1 mm/min.
      --
      --  Regardless of this setting, the individual feedrate limits for each axis will always be respected.

      Maximum_Tangential_Velocity : Velocity range 0.000_001 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  This is the maximum combined speed of all axes. It's a global limit on the toolhead's speed. In most cases,
      --  it's better to set this to a very high value (e.g., `1E100`) and use the per-axis velocity limits below to
      --  control the speed of your machine.

      Maximum_Tangential_Acceleration : Acceleration range 0.000_001 * mm / s**2 .. 1.0E100 * mm / s**2 :=
        1.0E100 * mm / s**2;
      --  This is the maximum rate at which the combined speed of all axes may change, measured along the path in the
      --  same way as the maximum tangential velocity. It limits how quickly the toolhead speeds up and slows down, but
      --  not how quickly it turns, which only the per-axis limits below control. The default of `1E100` disables it.
      --  Values above `1E24` are treated as `1E24`. A value so low that the toolhead would need more than 30 seconds
      --  to reach its top speed is rejected.

      Maximum_Tangential_Jerk : Jerk range 0.000_001 * mm / s**3 .. 1.0E100 * mm / s**3 := 1.0E100 * mm / s**3;
      --  This is the maximum rate of change of the tangential acceleration. The default of `1E100` disables it. Values
      --  above `1E24` are treated as `1E24`. A value so low that the toolhead would need more than a minute to reach
      --  its top speed is rejected.

      Maximum_Tangential_Snap : Snap range 0.000_001 * mm / s**4 .. 1.0E100 * mm / s**4 := 1.0E100 * mm / s**4;
      --  This is the maximum rate of change of the tangential jerk. The default of `1E100` disables it. Values above
      --  `1E24` are treated as `1E24`. A value so low that the toolhead would need more than two minutes to reach its
      --  top speed is rejected.

      Maximum_Tangential_Crackle : Crackle range 0.000_001 * mm / s**5 .. 1.0E100 * mm / s**5 := 1.0E100 * mm / s**5;
      --  This is the maximum rate of change of the tangential snap. The default of `1E100` disables it. Values above
      --  `1E24` are treated as `1E24`. A value so low that the toolhead would need more than four minutes to reach its
      --  top speed is rejected.

      Axial_Velocity_Limits : User_Config_Axial_Velocity_Limits_Array := [others => 10.0 * mm / s];
      --  This sets the maximum speed for each individual axis.

      Axial_Acceleration_Limits : User_Config_Axial_Acceleration_Limits_Array := [others => 100.0 * mm / s**2];
      --  This sets the maximum acceleration for each individual axis. These values can be set to a very high value to
      --  effectively disable this limit and rely solely on the higher order constraints below. Values above `1E24`
      --  are treated as `1E24`. A value so low that the axis would need more than 30 seconds to reach its maximum
      --  speed is rejected.

      Axial_Jerk_Limits : User_Config_Axial_Jerk_Limits_Array := [others => 100.0E2 * mm / s**3];
      --  This sets the maximum jerk for each individual axis. Jerk is the rate of change of acceleration. A good
      --  starting point for tuning is to set the jerk to 100 times the maximum acceleration. This can be achieved by
      --  placing the max acceleration values in these fields and appending E2 to them.
      --
      --  This can be set to a very high value to effectively disable the limit. Values above `1E24` are treated as
      --  `1E24`. A value so low that the axis would need more than a minute to reach its maximum speed is rejected.

      Axial_Snap_Limits : User_Config_Axial_Snap_Limits_Array := [others => 100.0E5 * mm / s**4];
      --  This sets the maximum snap for each individual axis. Snap is the rate of change of jerk. A good starting
      --  point for tuning is to set the snap to 100,000 times the maximum acceleration. This can be achieved by
      --  placing the max acceleration values in these fields and appending E5 to them.
      --
      --  This can be set to a very high value to effectively disable the limit. Values above `1E24` are treated as
      --  `1E24`. A value so low that the axis would need more than two minutes to reach its maximum speed is rejected.

      Axial_Crackle_Limits : User_Config_Axial_Crackle_Limits_Array := [others => 100.0E9 * mm / s**5];
      --  This sets the maximum crackle for each individual axis. Crackle is the rate of change of snap. A good
      --  starting point for tuning is to set the crackle to 1,000,000,000 times the maximum acceleration. This can be
      --  achieved by placing the max acceleration values in these fields and appending E9 to them.
      --
      --  This can be set to a very high value to effectively disable the limit. Values above `1E24` are treated as
      --  `1E24`. A value so low that the axis would need more than four minutes to reach its maximum speed is
      --  rejected.

      Maximum_Live_Flow_Scale : Dimensionless range 1.0 .. 2.0 := 1.3;
      --  The highest flow scale that the web interface's live flow control can set, where 1.3 is 130 %. That control
      --  changes extrusion as the machine executes it, after the motion has been planned, so the extruder is planned
      --  with room for it: its velocity, acceleration, jerk, snap and crackle limits above, and the step rate of its
      --  motors, are divided by this value while planning. A higher value allows more live flow, but slows the moves
      --  that the extruder's limits are what slows. A value of 1 plans the extruder at its full limits, and the live
      --  flow control can then only lower the flow. A change of the live flow is eased in over 3 seconds, as a pause
      --  eases motion to a stop, and like a pause that easing is not held to the limits above: it briefly adds to the
      --  extruder's acceleration in proportion to its speed. The M221 flow scale is planned with the motion, so it
      --  stays within the extruder's limits without this.

      Cornering : User_Config_Cornering := (others => <>);
      --  Select the corner-transition model and configure the parameters relevant to that model.

      Extrusion_Cornering : User_Config_Extrusion_Cornering := (others => <>);
      --  Select how E changes speed where the commanded extrusion per unit path length changes, independently of the
      --  XYZ corner-transition model.

      Extrusion_Normalization : User_Config_Extrusion_Normalization := (others => <>);
      --  Removes differences in extrusion ratio between neighbouring extruding moves that come from rounded G-code or
      --  are too small to matter, so that the moves share one ratio and E need not change speed between them. Each
      --  run of moves keeps its total extrusion. Travel, retraction, E-only moves and dwells always end a run. Setting
      --  every value to zero disables this. The extrusion cornering settings apply afterwards.

      Kinematics_Kind : User_Config_Kinematics_Variant := (others => <>);
      --  This selects the kinematic layout and allows motors to be assigned to the axes they control.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Kinematics : User_Config_Kinematics := (others => <>) with
        Annotate => (Prunt_Config, Category, "motion", "Motion & travel", 20);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Build_Schema return Config.Config_Property_Maps.Map;
   --  Build the configuration schema.

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config;
   --  Convert validated configuration data.

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config);
   --  Store the configuration in Data.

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

   procedure Report_Slow_Limits
     (Params              : Motion_Planner.Kinematic_Parameters;
      Report_Config_Error : not null access procedure (Path : Config.Config_Path; Message : Virtual_String));
   --  Report each slow limit of Params at the setting which holds it.

   procedure Check_No_Slow_Limits (Params : Motion_Planner.Kinematic_Parameters; Caps : Motion_Planner.Motion_Limits);
   --  Raise Gcode_Bad_Inputs_Error with the message of the first slow limit of Params, or of Params as Caps lower
   --  them. Params must pass by themselves as well as with the caps, because g-code cancellation removes the caps and
   --  a cap on a velocity can be what keeps a limit from being slow.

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
      Configured_Tangential_Velocity : Velocity);
   --  Give the planner Params with their limits bounded, as M203 or M205 leaves them, and have Updates applied to
   --  the configuration once the planner has changed over. Raises Gcode_Bad_Inputs_Error instead if a limit would
   --  then be slow. Updates holds the values as they were given, which is what M500 saves. The check uses the
   --  tangential velocity limit of the configuration where the planner's is lower, as the controller lowers it on a
   --  linear delta to what the motors allow, so that M500 never saves limits which loading the configuration rejects.

   function Build_Motion_Planner_Configuration
     (Config : User_Config; Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class)
      return Motion_Planner_Configuration;
   --  Build the motion-planner configuration.

   procedure Set_Max_Feedrate
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  If present, set the X axis maximum feedrate in mm/s.
      Y        : Gcode_Optional_Float;
      --  If present, set the Y axis maximum feedrate in mm/s.
      Z        : Gcode_Optional_Float;
      --  If present, set the Z axis maximum feedrate in mm/s.
      E        : Gcode_Optional_Float;
      --  If present, set the E axis maximum feedrate in mm/s.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M203");
   --  Set maximum axial feedrates. May be saved using `M500`. Feedrates fixed by a configuration override cannot be
   --  changed.
   --
   --  A feedrate is rejected if the axis could not reach it within 30 seconds under its acceleration limit, or within
   --  one, two or four minutes under its jerk, snap or crackle limit.
   --
   --  Only tool zero is supported by the `T` parameter.

   procedure Set_Dynamic_Kinematic_Limits
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String;
      --  Must be set to `"Prunt"` to prevent conflicts with Marlin g-code.
      A        : Gcode_Optional_Float;
      --  Acceleration limit in mm/s². Not modified if not specified.
      J        : Gcode_Optional_Float;
      --  Jerk limit in mm/s³. Not modified if not specified.
      S        : Gcode_Optional_Float;
      --  Snap limit in mm/s⁴. Not modified if not specified.
      C        : Gcode_Optional_Float
      --  Crackle limit in mm/s⁵. Not modified if not specified.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M205");
   --  Set dynamic kinematic limits. May be saved using `M500`. Limits fixed by a configuration override cannot be
   --  changed.
   --
   --  Each limit must be between 1.0E-6 and 1.0E100, and a limit above 1.0E24 is treated as 1.0E24. A limit is
   --  rejected if an axis could not reach its maximum feedrate within 30 seconds under an acceleration limit that
   --  low, or within one, two or four minutes under such a jerk, snap or crackle limit.
   --
   --  This command differs significantly from `M205` in Marlin, so `P"Prunt"` must always be present to prevent
   --  conflicts.

   function Updated_Move_Limits
     (Current : Motion_Planner.Motion_Limits; A, J, S, C : Gcode_Optional_Float; X, Y, Z, E : Gcode_Optional_String)
      return Motion_Planner.Motion_Limits;
   --  The move caps that `M204` with these arguments leaves: Current with each given cap replaced, or removed where it
   --  is zero. Raises Gcode_Bad_Inputs_Error for any invalid argument, or if none is given.

   procedure Set_Move_Limits
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Virtual_String;
      --  Must be set to `"Prunt"` to prevent conflicts with Marlin g-code.
      A       : Gcode_Optional_Float;
      --  Tangential acceleration cap in mm/s². Zero removes the cap.
      J       : Gcode_Optional_Float;
      --  Tangential jerk cap in mm/s³. Zero removes the cap.
      S       : Gcode_Optional_Float;
      --  Tangential snap cap in mm/s⁴. Zero removes the cap.
      C       : Gcode_Optional_Float;
      --  Tangential crackle cap in mm/s⁵. Zero removes the cap.
      X       : Gcode_Optional_String;
      --  JSON object of caps for the X axis.
      Y       : Gcode_Optional_String;
      --  JSON object of caps for the Y axis.
      Z       : Gcode_Optional_String;
      --  JSON object of caps for the Z axis.
      E       : Gcode_Optional_String
      --  JSON object of caps for the E axis.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M204");
   --  Cap the kinematic limits of the moves that follow, without stopping. Caps only ever lower the limits set by the
   --  configuration, `M203` or `M205`, which still apply where they are lower. A cap that is not specified keeps its
   --  current value, and a cap of zero removes it. Caps are not saved by `M500` and are removed when g-code is
   --  cancelled.
   --
   --  `A`, `J`, `S` and `C` cap the tangential acceleration, jerk, snap and crackle: how quickly the speed along the
   --  path changes, measured like the maximum tangential velocity. They do not slow corners.
   --
   --  Each axis parameter must be a JSON object inside a G-code string, with any of the fields `Velocity`,
   --  `Acceleration`, `Jerk`, `Snap` and `Crackle` in mm/s through mm/s⁵. Use single quotes around the whole JSON
   --  payload so normal JSON double quotes can be used inside it, for example `X'{"Acceleration": 1500}'`. Axial caps
   --  also slow the corners that use that axis.
   --
   --  Each move keeps to its own caps. A rounded corner keeps to the lower caps of the two moves it joins, so changing
   --  caps between moves never stops the machine.
   --
   --  A cap is rejected if it lowers a limit so far that the axis, or the toolhead for a tangential cap, could not
   --  reach its top speed within 30 seconds under the acceleration limit, or within one, two or four minutes under
   --  the jerk, snap or crackle limit.
   --
   --  This command differs significantly from `M204` in Marlin, so `P"Prunt"` must always be present to prevent
   --  conflicts.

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
