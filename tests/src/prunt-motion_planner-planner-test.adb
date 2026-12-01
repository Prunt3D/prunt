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

with Ada.Assertions;
with Ada.Exceptions;
with Ada.Numerics.Generic_Elementary_Functions;
with Ada.Strings.Unbounded;
with Prunt.Motion_Planner.Planner.Corner_Blender;
with Prunt.Motion_Planner.Planner.Early_Kinematic_Limiter;
with Prunt.Motion_Planner.Planner.Preprocessor;
with Prunt.Motion_Planner.Planner.Kinematic_Limiter;
with Prunt.Motion_Planner.Planner.Extrusion_Density_Normalizer;
with Prunt.Motion_Planner.Planner.Feedrate_Profile_Generator;
with Prunt.Motion_Planner.Trajectory.Profiles; use Prunt.Motion_Planner.Trajectory.Profiles;
with Prunt.Motion_Planner.Trajectory.Solvers; use Prunt.Motion_Planner.Trajectory.Solvers;
with Trendy_Test; use Trendy_Test;

package body Prunt.Motion_Planner.Planner.Test is

   pragma Extensions_Allowed (On);

   function Rectangular_Bounds (Lower, Upper : Position) return Workspace_Bounds;

   function Rectangular_Bounds (Lower, Upper : Position) return Workspace_Bounds
   is (Kind    => Rectangular_Workspace,
       Lower_Z => Lower (Z_Axis),
       Upper_Z => Upper (Z_Axis),
       Lower_E => Lower (E_Axis),
       Upper_E => Upper (E_Axis),
       Lower_X => Lower (X_Axis),
       Upper_X => Upper (X_Axis),
       Lower_Y => Lower (Y_Axis),
       Upper_Y => Upper (Y_Axis));

   function Velocity_Jump (Maximum : Velocity) return Extrusion_Cornering_Parameters
   is (Kind => Instantaneous_Velocity_Change, Velocity_Change_Max => Maximum);
   --  Instantaneous_Velocity_Change with the given allowance, as most fixtures were written for.

   Smooth_Every_Change : constant Extrusion_Cornering_Parameters :=
     (Kind                        => Smooth_Deviation,
      Velocity_Change_Max         => 1.0 * mm / s,
      Transition_Distance_Max     => 1.0E100 * mm,
      Smoothed_Decrease_Ratio_Min => -1.0,
      Smoothed_Increase_Ratio_Min => -1.0);
   --  Smooth_Deviation that smooths stops, starts and inexact reversals too, wherever the E deviation allows.

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);
   package Tested_Corner_Blender is new Corner_Blender;
   package Tested_Density_Normalizer is new Extrusion_Density_Normalizer;
   package Tested_Early_Kinematic_Limiter is new Early_Kinematic_Limiter;
   package Tested_Kinematic_Limiter is new Kinematic_Limiter;
   package Tested_Profile_Generator is new Feedrate_Profile_Generator;
   package Tested_Preprocessor is new Preprocessor;
   package Boundary_Preprocessor is new Preprocessor;
   package Reset_Preprocessor is new Preprocessor;
   package Natural_End_Preprocessor is new Preprocessor;
   package Limits_Preprocessor is new Preprocessor;

   Identity_Tolerance_Factor : constant Dimensionless := 32_768.0;

   type Raw_Axis_Array is array (Positive range <>) of Axis_Name;
   type Sample_Fraction_Array is array (Positive range <>) of Dimensionless;

   Axial_Axes       : constant Raw_Axis_Array := [Z_Axis, E_Axis];
   Sample_Fractions : constant Sample_Fraction_Array := [0.0, 0.13, 0.41, 0.72, 1.0];

   function Bounds_Are_Zero (Bounds : Unit_Speed_Axial_Derivative_Bounds) return Boolean;
   function Point_Distance (Left, Right : Position) return Length;
   function Raw_Derivative_0 (Jet : Endpoint_Tangent_Jet) return Position_Scale;
   function Raw_Derivative_1 (Jet : Endpoint_Tangent_Jet) return Position_Scale;
   function Raw_Derivative_2 (Jet : Endpoint_Tangent_Jet) return Position_Scale;
   function Raw_Derivative_3 (Jet : Endpoint_Tangent_Jet) return Position_Scale;
   procedure Reset_Early_Limiter_Block (Block : out Execution_Block);

   procedure Assert_Roundoff_Residual
     (Residual, Magnitude : Dimensionless; Name : String; T : in out Trendy_Test.Operation'Class);
   procedure Check_Helix_Direction (Clockwise : Boolean; T : in out Trendy_Test.Operation'Class);
   procedure Check_Unit_Tangent_Identities
     (Jet : Endpoint_Tangent_Jet; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Normalize_And_Blend
     (Block     : aliased in out Execution_Block;
      Motor_Map : Prunt.Motion_Planner.Planner.Motor_Position_Map;
      Workspace : not null access Planning_Workspace) is
   begin
      Tested_Density_Normalizer.Run (Block, Workspace);
      Tested_Corner_Blender.Run (Block, Motor_Map, Workspace);
   end Normalize_And_Blend;

   function Bounds_Are_Zero (Bounds : Unit_Speed_Axial_Derivative_Bounds) return Boolean is
   begin
      for Axis in Axis_Name loop
         if Bounds.Velocity (Axis) /= 0.0
           or else Bounds.Acceleration (Axis) /= 0.0 / mm
           or else Bounds.Jerk (Axis) /= 0.0 / mm**2
           or else Bounds.Snap (Axis) /= 0.0 / mm**3
           or else Bounds.Crackle (Axis) /= 0.0 / mm**4
         then
            return False;
         end if;
      end loop;
      return True;
   end Bounds_Are_Zero;

   function Point_Distance (Left, Right : Position) return Length is
      Distance_Squared : Dimensionless := 0.0;
   begin
      for Axis in Axis_Name loop
         Distance_Squared := Distance_Squared + ((Left (Axis) - Right (Axis)) / mm)**2;
      end loop;

      return Dimensionless_Math.Sqrt (Distance_Squared) * mm;
   end Point_Distance;

   function Raw_Derivative_0 (Jet : Endpoint_Tangent_Jet) return Position_Scale is
   begin
      return Jet.Tangent;
   end Raw_Derivative_0;

   function Raw_Derivative_1 (Jet : Endpoint_Tangent_Jet) return Position_Scale is
   begin
      return [for Axis in Axis_Name => Jet.Tangent_Derivative_1 (Axis) * mm];
   end Raw_Derivative_1;

   function Raw_Derivative_2 (Jet : Endpoint_Tangent_Jet) return Position_Scale is
   begin
      return [for Axis in Axis_Name => Jet.Tangent_Derivative_2 (Axis) * mm**2];
   end Raw_Derivative_2;

   function Raw_Derivative_3 (Jet : Endpoint_Tangent_Jet) return Position_Scale is
   begin
      return [for Axis in Axis_Name => Jet.Tangent_Derivative_3 (Axis) * mm**3];
   end Raw_Derivative_3;

   No_Normalization : constant Extrusion_Normalization_Parameters :=
     (Relative_Adjustment_Max => 0.0, E_Resolution => 0.0 * mm, XYZ_Resolution => 0.0 * mm);

   function Fixed_Normalization (Allowance : Length) return Extrusion_Normalization_Parameters
   is ((Relative_Adjustment_Max => 0.0, E_Resolution => Allowance, XYZ_Resolution => 0.0 * mm));
   --  Let every segment's E displacement change by Allowance, whatever the run's density.

   procedure Reset_Early_Limiter_Block (Block : out Execution_Block) is
   begin
      Block.Extrusion_Reference_Positions := [others => 0.0 * mm];
      Block.Extrusion_Densities := [others => 0.0];
      Block.Extrusion_Transitions := [others => <>];
      Block.Kind := Motion_Block_Kind;
      Block.Flush_Resetting_Data := Flush_Resetting_Data_Type_Default;
      Block.Next_Block_Pos := [others => 0.0 * mm];
      Block.Params := (others => <>);
      --  Fixtures exercise literal commanded densities by default; rounding has dedicated tests below.
      Block.Params.Extrusion_Normalization := No_Normalization;
      Block.Params.Bounds := Rectangular_Bounds ([others => -1.0E100 * mm], [others => 1.0E100 * mm]);
      Block.Corners_Extra_Data_End_Indices := [others => Corner_Extra_Data_Vectors.Extended_Index'First];
      Block.Corners := [others => [others => 0.0 * mm]];
      Block.Primitives := [others => Make_Line_Primitive];
      Block.Original_Segment_Feedrates := [others => 0.0 * mm / s];
      Block.Segment_Limits := [others => No_Motion_Limits];
      Block.First_Corner_ID := 0;
      Block.Associated_Overflow_Block := False;
      Block.Is_Homing_Move := False;
      Block.Limited_Segment_Feedrates := [others => 0.0 * mm / s];
      Block.Corner_Dwell_Times := [others => 0.0 * s];
      for I in Block.Corner_Transitions'Range loop
         Block.Corner_Transitions (I) := To_Evaluator (Stop_At (Block.Corners (I)));
      end loop;
      Block.Corner_Velocity_Limits := [others => 0.0 * mm / s];
      Block.Feedrate_Profiles :=
        [others => (Accel => [others => 0.0 * s], Coast => 0.0 * s, Decel => [others => 0.0 * s])];
      Block.Primitive_Start_Distances := [others => 0.0 * mm];
      Block.Primitive_Distances := [others => 0.0 * mm];
      Block.Profile_Windows := [others => <>];
      Block.Profile_Ends := [others => <>];
      Block.Profile_Crackles := [others => 0.0 * mm / s**5];
      Block.Profile_Decel_Crackles := [others => 0.0 * mm / s**5];
      Block.Timing_Run_Back := [others => 0];
      Block.Timing_Run_Ahead := [others => 0];
      Block.Timing_Distance_Offsets := [others => 0.0 * mm];
      Block.Timing_Time_Offsets := [others => 0.0 * s];
      Block.Timing_Segment_Times := [others => 0.0 * s];
   end Reset_Early_Limiter_Block;

   procedure Assert_Roundoff_Residual
     (Residual, Magnitude : Dimensionless; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      Tolerance : constant Dimensionless :=
        Identity_Tolerance_Factor * Dimensionless'Model_Epsilon * Dimensionless'Max (1.0, Magnitude);
   begin
      T.Assert (abs Residual <= Tolerance, Name & ": residual" & Residual'Image & ", tolerance" & Tolerance'Image);
   end Assert_Roundoff_Residual;

   procedure Check_Helix_Direction (Clockwise : Boolean; T : in out Trendy_Test.Operation'Class) is
      Block          : aliased Execution_Block (2);
      Center         : constant Position :=
        [X_Axis => 3.0 * mm, Y_Axis => -4.0 * mm, Z_Axis => 2.0 * mm, E_Axis => -1.0 * mm];
      Radius         : constant Length := 12.0 * mm;
      Start_Phase    : constant Dimensionless := (if Clockwise then 2.4 else -2.4);
      Phase_Delta    : constant Dimensionless := (if Clockwise then -5.1 else 5.1);
      End_Phase      : constant Dimensionless := Start_Phase + Phase_Delta;
      Start_Point    : constant Position :=
        [X_Axis => Center (X_Axis) + Dimensionless_Math.Cos (Start_Phase) * Radius,
         Y_Axis => Center (Y_Axis) + Dimensionless_Math.Sin (Start_Phase) * Radius,
         Z_Axis => Center (Z_Axis),
         E_Axis => Center (E_Axis)];
      End_Point      : constant Position :=
        [X_Axis => Center (X_Axis) + Dimensionless_Math.Cos (End_Phase) * Radius,
         Y_Axis => Center (Y_Axis) + Dimensionless_Math.Sin (End_Phase) * Radius,
         Z_Axis => Center (Z_Axis) + 15.0 * mm,
         E_Axis => Center (E_Axis) - 7.0 * mm];
      Primitive      : constant Path_Primitive := Make_Helix_Primitive (Start_Point, End_Point, Center, Clockwise);
      Direction_Name : constant String := (if Clockwise then "clockwise" else "counterclockwise");
   begin
      Block.Corners (1) := Start_Point;
      Block.Corners (2) := End_Point;
      Block.Primitives (2) := Primitive;

      T.Assert (Primitive.Kind = Helix_Primitive_Kind, Direction_Name & " test primitive should be a helix");
      if Primitive.Kind /= Helix_Primitive_Kind then
         return;
      end if;

      for Sample_Index in Sample_Fractions'Range loop
         declare
            Fraction    : constant Dimensionless := Sample_Fractions (Sample_Index);
            Distance    : constant Length := Fraction * Primitive_Length (Block'Access, 2);
            Jet         : constant Endpoint_Tangent_Jet :=
              Primitive_Derivative_Jets_At_Distance (Block'Access, 2, Distance);
            Sample_Name : constant String := Direction_Name & " sample" & Sample_Index'Image;
         begin
            T.Assert (abs Jet.Tangent (Z_Axis) > 0.0, Sample_Name & " should have a nonzero axial Z tangent");
            T.Assert (Jet.Tangent (E_Axis) = 0.0, Sample_Name & " spatial geometry must exclude E");

            Check_Unit_Tangent_Identities (Jet, Sample_Name, T);

            for Axis of Axial_Axes loop
               T.Assert
                 (Jet.Tangent_Derivative_1 (Axis) = 0.0 / mm,
                  Sample_Name & " axial T' should be zero on " & Axis'Image);
               T.Assert
                 (Jet.Tangent_Derivative_2 (Axis) = 0.0 / mm**2,
                  Sample_Name & " axial T'' should be zero on " & Axis'Image);
               T.Assert
                 (Jet.Tangent_Derivative_3 (Axis) = 0.0 / mm**3,
                  Sample_Name & " axial T''' should be zero on " & Axis'Image);
            end loop;
         end;
      end loop;
   end Check_Helix_Direction;

   procedure Check_Unit_Tangent_Identities
     (Jet : Endpoint_Tangent_Jet; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      D0 : constant Position_Scale := Raw_Derivative_0 (Jet);
      D1 : constant Position_Scale := Raw_Derivative_1 (Jet);
      D2 : constant Position_Scale := Raw_Derivative_2 (Jet);
      D3 : constant Position_Scale := Raw_Derivative_3 (Jet);

      D0_D0 : constant Dimensionless := Dot (D0, D0);
      D0_D1 : constant Dimensionless := Dot (D0, D1);
      D0_D2 : constant Dimensionless := Dot (D0, D2);
      D0_D3 : constant Dimensionless := Dot (D0, D3);
      D1_D1 : constant Dimensionless := Dot (D1, D1);
      D1_D2 : constant Dimensionless := Dot (D1, D2);
   begin
      Assert_Roundoff_Residual (D0_D0 - 1.0, abs D0_D0 + 1.0, Name & " dot(T,T) = 1", T);
      Assert_Roundoff_Residual (D0_D1, abs D0_D1, Name & " dot(T,T') = 0", T);
      Assert_Roundoff_Residual (D0_D2 + D1_D1, abs D0_D2 + abs D1_D1, Name & " dot(T,T'') = -dot(T',T')", T);
      Assert_Roundoff_Residual
        (D0_D3 + 3.0 * D1_D2, abs D0_D3 + 3.0 * abs D1_D2, Name & " dot(T,T''') = -3 dot(T',T'')", T);
   end Check_Unit_Tangent_Identities;

   procedure Test_Early_Limiter_Helix_Ignore_E (T : in out Trendy_Test.Operation'Class) is
      Block                  : aliased Execution_Block (2);
      Motor_Map              : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Radius                 : constant Length := 10.0 * mm;
      Start_Pos              : constant Position :=
        [X_Axis => Radius, Y_Axis => 0.0 * mm, Z_Axis => 0.0 * mm, E_Axis => 0.0 * mm];
      End_Pos                : constant Position :=
        [X_Axis => 0.0 * mm, Y_Axis => Radius, Z_Axis => 0.0 * mm, E_Axis => 10.0 * mm];
      Center                 : constant Position := [others => 0.0 * mm];
      Commanded_XYZ_Feedrate : constant Velocity := 100.0 * mm / s;
      XYZ_Path_Length        : constant Length := Radius * Dimensionless (Ada.Numerics.Pi / 2.0);
      type Workspace_Access is access Planning_Workspace;
      Workspace              : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 1.0E6 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 1.0E6 * mm / s];
      Block.Corners := [1 => Start_Pos, 2 => End_Pos];
      Block.Primitives (2) := Make_Helix_Primitive (Start_Pos, End_Pos, Center, Clockwise => False);
      Block.Original_Segment_Feedrates (2) := Commanded_XYZ_Feedrate;
      Block.Primitive_Start_Distances (2) := 0.0 * mm;
      Block.Primitive_Distances (2) := Primitive_Length (Block'Access, 2);

      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);

      declare
         Expected : constant Velocity := Commanded_XYZ_Feedrate * Primitive_Length (Block'Access, 2) / XYZ_Path_Length;
      begin
         T.Assert
           (abs (Block.Limited_Segment_Feedrates (2) - Expected) <= 1.0E-9 * mm / s,
            "Ignoring E should preserve the programmed XYZ speed on an extruding helix");
         T.Assert
           (abs (Block.Original_Segment_Feedrates (2) - Expected) <= 1.0E-9 * mm / s,
            "The programmed velocity reference uses the same full-path scalar coordinates");
      end;
   end Test_Early_Limiter_Helix_Ignore_E;

   procedure Test_Early_Limiter_Uses_Executed_Distance (T : in out Trendy_Test.Operation'Class) is
      Block             : aliased Execution_Block (2);
      Motor_Map         : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Retained_Distance : constant Length := 0.5 * mm;
      Expected_Limit    : constant Velocity := Retained_Distance / Interpolation_Time;
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 10_000.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 1.0E6 * mm / s];
      Block.Corners := [1 => [others => 0.0 * mm], 2 => [X_Axis => 100.0 * mm, others => 0.0 * mm]];
      Block.Primitives (2) := Make_Line_Primitive;
      Block.Original_Segment_Feedrates (2) := 10_000.0 * mm / s;
      Block.Primitive_Start_Distances (2) := 10.0 * mm;
      Block.Primitive_Distances (2) := Retained_Distance;

      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);

      T.Assert
        (Block.Limited_Segment_Feedrates (2) = Expected_Limit,
         "Minimum segment time should use the post-blend executable distance");
   end Test_Early_Limiter_Uses_Executed_Distance;

   procedure Test_Tiny_Components_Do_Not_Limit (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Feedrate  : constant Velocity := 100.0 * mm / s;

      procedure Check (Axis : Axis_Name; Ignore_E : Boolean);

      procedure Check (Axis : Axis_Name; Ignore_E : Boolean) is
         Block     : aliased Execution_Block (2);
         Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
         Name      : constant String := Axis'Image & (if Ignore_E then " ignoring E" else " in XYZE");
      begin
         Reset_Early_Limiter_Block (Block);
         Block.Params.Ignore_E_In_XYZE := Ignore_E;
         Block.Params.Tangential_Velocity_Max := 1000.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [E_Axis => 50.0 * mm / s, others => 500.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 1.0E4 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 1.0E6 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 1.0E8 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 1.0E10 * mm / s**5];
         Block.Original_Segment_Feedrates := [others => Feedrate];
         Block.Corners (2) (X_Axis) := 100.0 * mm;
         Block.Corners (2) (Axis) := 1.0E-305 * mm;
         --  The only motor follows the tiny component, so its per-command delta ceiling divides by it too.
         Motor_Map (Axis, Motor_Name'First) := 1.0 / mm;

         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         T.Assert
           (Block.Limited_Segment_Feedrates (2) = Feedrate,
            Name & ": a 1E-307 direction or density should not limit the feedrate");

         Plan_Kinematics (Block, Motor_Map, Workspace);
         T.Assert
           (Segment_Time (Block'Access, 2) >= 1.0 * s and then Segment_Time (Block'Access, 2) < 2.0 * s,
            Name & ": the move should be planned at about its programmed feedrate");
      exception
         when E : Constraint_Error =>
            T.Fail (Name & ": " & Ada.Exceptions.Exception_Information (E));
      end Check;
   begin
      T.Register;

      --  G1 X100 Y0.<304 zeros>1 and G1 X100 E0.<304 zeros>1 from the origin give a 1E-307 Y direction component or
      --  E density. The axial ceilings 0.999 * 500 / 1E-307 and 0.999 * 50 / 1E-307, and the motor's per-command
      --  delta ceiling, would exceed Dimensioned_Float'Last.
      Check (Y_Axis, Ignore_E => True);
      Check (E_Axis, Ignore_E => True);
      Check (E_Axis, Ignore_E => False);
   end Test_Tiny_Components_Do_Not_Limit;

   procedure Test_Helix_Primitive_Tangent_Jet_Identities (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Check_Helix_Direction (Clockwise => False, T => T);
      Check_Helix_Direction (Clockwise => True, T => T);
   end Test_Helix_Primitive_Tangent_Jet_Identities;

   procedure Test_Tiny_Helix_And_Scaled_Derivatives (T : in out Trendy_Test.Operation'Class) is
      Tiny_Radius    : constant Length := 1.0E6 * mm;
      Tiny_Angle     : constant Dimensionless := 5.0E-13;
      Center         : constant Position := [others => 0.0 * mm];
      Tiny_Start     : constant Position := [X_Axis => Tiny_Radius, others => 0.0 * mm];
      Tiny_End       : constant Position :=
        [X_Axis => Dimensionless_Math.Cos (Tiny_Angle) * Tiny_Radius,
         Y_Axis => Dimensionless_Math.Sin (Tiny_Angle) * Tiny_Radius,
         others => 0.0 * mm];
      Tiny_Primitive : constant Path_Primitive :=
        Make_Helix_Primitive (Tiny_Start, Tiny_End, Center, Clockwise => False);

      Small_Radius : constant Length := 1.0E-70 * mm;
      Small_Block  : aliased Execution_Block (2);
      Bounds       : Unit_Speed_Axial_Derivative_Bounds;

      Extreme_Radii : constant array (Positive range <>) of Length := [1.0E-200 * mm, 1.0E200 * mm];
   begin
      T.Register;

      T.Assert (Tiny_Primitive.Kind = Helix_Primitive_Kind, "A tiny nonzero sweep remains a helix");
      if Tiny_Primitive.Kind = Helix_Primitive_Kind then
         declare
            Derived : constant Derived_Path_Primitive := Derive_Path_Primitive (Tiny_Primitive, Tiny_Start, Tiny_End);
         begin
            T.Assert
              (Derived.Length > 0.0 * mm and then Derived.Length < 1.0E-5 * mm,
               "A tiny sweep must not be promoted to a complete revolution");
         end;
      end if;

      declare
         Full_Circle : constant Derived_Path_Primitive :=
           Derive_Path_Primitive
             ((Kind => Helix_Primitive_Kind, Center => Center, Clockwise => False), Tiny_Start, Tiny_Start);
      begin
         T.Assert
           (Full_Circle.Kind = Helix_Primitive_Kind and then Full_Circle.Length > 6.0 * Tiny_Radius,
            "Exactly coincident XY endpoints retain full-circle semantics");
      end;

      --  Squaring these radii underflows or overflows, so the planner must not fall back to the chord or fail.
      for Extreme_Radius of Extreme_Radii loop
         declare
            Quarter_Start : constant Position := [X_Axis => Extreme_Radius, others => 0.0 * mm];
            Quarter_End   : constant Position := [Y_Axis => Extreme_Radius, others => 0.0 * mm];
            Derived       : constant Derived_Path_Primitive :=
              Derive_Path_Primitive
                ((Kind => Helix_Primitive_Kind, Center => Center, Clockwise => False), Quarter_Start, Quarter_End);
         begin
            T.Assert
              (Derived.Kind = Helix_Primitive_Kind
               and then abs (Derived.Length - 0.5 * Ada.Numerics.Pi * Extreme_Radius) <= 1.0E-15 * Extreme_Radius,
               "A quarter circle of radius" & Extreme_Radius'Image & " remains a helix of its own length");
         end;
      end loop;

      Small_Block.Corners (1) := [X_Axis => Small_Radius, others => 0.0 * mm];
      Small_Block.Corners (2) := [Y_Axis => Small_Radius, others => 0.0 * mm];
      Small_Block.Primitives (2) :=
        Make_Helix_Primitive (Small_Block.Corners (1), Small_Block.Corners (2), Center, Clockwise => False);
      Bounds := Primitive_Derivative_Bounds (Small_Block'Access, 2, 0.0 * mm, Small_Radius);
      T.Assert
        (Bounds.Crackle (X_Axis) > 1.0E279 / mm**4,
         "Representable tiny-radius derivative bounds must not underflow their denominator first");
   end Test_Tiny_Helix_And_Scaled_Derivatives;

   procedure Test_Small_Sweep_Helix_Axial_Precision (T : in out Trendy_Test.Operation'Class) is
      Block     : aliased Execution_Block (2);
      Center    : constant Position := [others => 0.0 * mm];
      Fractions : constant Sample_Fraction_Array := [-0.25, 0.0, 0.13, 0.5, 0.72, 1.0, 1.25];
      Tolerance : constant Length := 32.0 * Dimensionless'Model_Epsilon * 10.0 * mm;
   begin
      T.Register;

      for Clockwise in Boolean loop
         for Descending in Boolean loop
            declare
               Sign : constant Dimensionless := (if Clockwise then -1.0 else 1.0);
            begin
               Block.Corners (1) :=
                 [X_Axis | Y_Axis => 1.0 * mm,
                  Z_Axis          => (if Descending then 10.0 * mm else 0.0 * mm),
                  E_Axis          => 3.0 * mm];
               Block.Corners (2) :=
                 [X_Axis => (1.0 - Sign * 1.0E-12) * mm,
                  Y_Axis => (1.0 + Sign * 1.0E-12) * mm,
                  Z_Axis => (if Descending then 0.0 * mm else 10.0 * mm),
                  E_Axis => 9.0 * mm];
               Block.Primitives (2) := Make_Helix_Primitive (Block.Corners (1), Block.Corners (2), Center, Clockwise);
            end;

            declare
               Primitive : constant Derived_Path_Primitive := Spatial_Primitive (Block'Access, 2);
            begin
               T.Assert
                 (Primitive.Kind = Helix_Primitive_Kind and then abs Primitive.Theta_Delta < 2.0E-12,
                  "Small-sweep axial precision fixture must remain a tiny helix");
               for Fraction of Fractions loop
                  declare
                     Point      : constant Position :=
                       Primitive_Point_At_Distance (Block'Access, 2, Fraction * Primitive.Length);
                     Clamped    : constant Dimensionless := Dimensionless'Max (0.0, Dimensionless'Min (Fraction, 1.0));
                     Expected_Z : constant Length := (if Descending then 1.0 - Clamped else Clamped) * 10.0 * mm;
                  begin
                     T.Assert
                       (abs (Point (Z_Axis) - Expected_Z) <= Tolerance,
                        "Small-sweep helix Z must follow distance fraction"
                        & Fraction'Image
                        & ": expected"
                        & Expected_Z'Image
                        & ", got"
                        & Point (Z_Axis)'Image);
                     T.Assert
                       (Point (E_Axis) = Block.Corners (1) (E_Axis), "Spatial helix evaluation must preserve E");
                  end;
               end loop;
            end;
         end loop;
      end loop;
   end Test_Small_Sweep_Helix_Axial_Precision;

   procedure Test_Analytical_Shaper_Motor_Bound (T : in out Trendy_Test.Operation'Class) is
      Params             : Kinematic_Parameters := (others => <>);
      Motor_Map          : Motor_Position_Map := [others => [others => 0.0 / mm]];
      ZV_Parameters      : constant Input_Shapers.Shaper_Parameters :=
        (Kind                         => Input_Shapers.Zero_Vibration,
         Zero_Vibration_Frequency     => 50.0 * hertz,
         Zero_Vibration_Damping_Ratio => 0.1,
         Zero_Vibration_Deriviatives  => 0);
      Raw_Ceiling        : Velocity;
      Mismatched_Ceiling : Velocity;
      Matched_Ceiling    : Velocity;
      Block              : aliased Execution_Block (2);
   begin
      T.Register;

      Motor_Map (X_Axis, Motor_Name'First) := 1.0 / mm;
      Motor_Map (Y_Axis, Motor_Name'First) := 1.0 / mm;
      Params.Axial_Shapers := [others => (Kind => Input_Shapers.No_Shaper)];
      Raw_Ceiling := Motor_Delta_Ceiling_For_Projection (Params, Motor_Map, 1.0E6 * mm / s);

      Params.Axial_Shapers (Y_Axis) := ZV_Parameters;
      Mismatched_Ceiling := Motor_Delta_Ceiling_For_Projection (Params, Motor_Map, 1.0E6 * mm / s);
      T.Assert
        (Mismatched_Ceiling > 0.0 * mm / s and then Mismatched_Ceiling < 0.8 * Raw_Ceiling,
         "Different CoreXY axis impulses use their conservative combined motor-space gain");

      Block.Params := Params;
      Block.Corners (1) := [others => 0.0 * mm];
      Block.Corners (2) := [X_Axis => 1.0 * mm, Y_Axis => -1.0 * mm, others => 0.0 * mm];
      Block.Primitives (2) := Make_Line_Primitive;
      T.Assert
        (Primitive_Motor_Delta_Ceiling
           (Block'Access, Motor_Map, 2, 0.0 * mm, Primitive_Length (Block'Access, 2), 1.0E6 * mm / s)
         <= Mismatched_Ceiling,
         "Independent shaping bounds a primitive whose raw coupled-motor projection cancels");

      Params.Axial_Shapers (X_Axis) := ZV_Parameters;
      Matched_Ceiling := Motor_Delta_Ceiling_For_Projection (Params, Motor_Map, 1.0E6 * mm / s);
      T.Assert
        (Matched_Ceiling = Raw_Ceiling, "Identical coupled-axis shapers retain the existing motor projection ceiling");

      Motor_Map := [others => [others => 0.0 / mm]];
      Motor_Map (X_Axis, Motor_Name'First) := 1.0E200 / mm;
      Params.Axial_Shapers := [others => (Kind => Input_Shapers.No_Shaper)];
      T.Assert
        (Motor_Delta_Ceiling_For_Projection (Params, Motor_Map, 1.0 * mm / s) > 0.0 * mm / s,
         "A representable projection coefficient must not overflow while computing its norm");
   end Test_Analytical_Shaper_Motor_Bound;

   procedure Test_Projection_Cancellation_And_Reachability (T : in out Trendy_Test.Operation'Class) is
      Phase  : constant Dimensionless := -Dimensionless (Ada.Numerics.Pi) / 2.0 + 1.0E-9;
      Bound  : constant Curvature :=
        Maximum_Absolute_Offset_Sine (Phase, Phase, 1.0E6 / mm, 1.0E6 / mm, Phase_Shift => 0.0);
      Limits : constant Scalar_Derivative_Limits :=
        (Acceleration_Max => 1.0 * mm / s**2,
         Jerk_Max         => 1.0E6 * mm / s**3,
         Snap_Max         => 1.0E12 * mm / s**4,
         Crackle_Max      => 1.0E18 * mm / s**5);
   begin
      T.Register;

      T.Assert
        (Bound >= 4.0E-13 / mm,
         "Offset-sine bounds include error scaled to operands before catastrophic cancellation");
      T.Assert
        (Reachable_Velocity (0.0 * mm / s, 299_792_458_000.0 * mm / s, 1.0 * mm, Limits, 0.0) > 0.0 * mm / s,
         "Reachability search finds a positive feasible speed across a very large absolute range");
   end Test_Projection_Cancellation_And_Reachability;

   procedure Test_Certified_Full_Profile_Domain (T : in out Trendy_Test.Operation'Class) is
      Limits  : constant Scalar_Derivative_Limits :=
        (Acceleration_Max => 1_000.0 * mm / s**2,
         Jerk_Max         => 1.0E5 * mm / s**3,
         Snap_Max         => 1.0E7 * mm / s**4,
         Crackle_Max      => 1.0E9 * mm / s**5);
      No_Jerk : constant Scalar_Derivative_Limits := (Limits with delta Jerk_Max => 0.0 * mm / s**3);

      function Raises (Start_Vel, Max_Vel, End_Vel : Velocity; Distance : Length; Bounds : Scalar_Derivative_Limits)
      return Boolean;
      --  Whether Certified_Full_Profile refuses the request.

      function Raises (Start_Vel, Max_Vel, End_Vel : Velocity; Distance : Length; Bounds : Scalar_Derivative_Limits)
      return Boolean is
      begin
         declare
            Unused : constant Window_Profile_Result :=
              Certified_Full_Profile (Start_Vel, Max_Vel, End_Vel, Distance, Bounds);
         begin
            return False;
         end;
      exception
         when Constraint_Error =>
            return True;
      end Raises;

      function Is_Solver_Result
        (Result : Window_Profile_Result; Max_Vel : Velocity; Cm : Crackle := Limits.Crackle_Max) return Boolean;
      --  Whether Result is the solver's own reachable result for a 50 mm move from rest to rest at Max_Vel under
      --  Limits with a crackle limit of Cm, and says that it was solved for Cm.

      function Is_Solver_Result
        (Result : Window_Profile_Result; Max_Vel : Velocity; Cm : Crackle := Limits.Crackle_Max) return Boolean
      is
         Full : constant Full_Profile_Result :=
           Try_Optimal_Full_Profile
             (0.0 * mm / s,
              Max_Vel,
              0.0 * mm / s,
              50.0 * mm,
              Limits.Acceleration_Max,
              Limits.Jerk_Max,
              Limits.Snap_Max,
              Cm);
      begin
         return
           Full.Reachable
           and then Result.Valid
           and then Result.Profile = Full.Profile
           and then Result.Max_Crackle = Cm
           and then Result.Decel_Crackle = Cm;
      end Is_Solver_Result;

      Coast : constant Window_Profile_Result :=
        Certified_Full_Profile (10.0 * mm / s, 100.0 * mm / s, 10.0 * mm / s, 10.0 * mm, No_Jerk);
      Empty : constant Window_Profile_Result :=
        Certified_Full_Profile (0.0 * mm / s, 10.0 * mm / s, 0.0 * mm / s, 0.0 * mm, (others => <>));
   begin
      T.Register;

      T.Assert
        (Is_Solver_Result
           (Certified_Full_Profile (0.0 * mm / s, 100.0 * mm / s, 0.0 * mm / s, 50.0 * mm, Limits), 100.0 * mm / s),
         "A request within the proved domain gets the solver's own result");
      T.Assert
        (Is_Solver_Result
           (Certified_Full_Profile (0.0 * mm / s, 1.0E30 * mm / s, 0.0 * mm / s, 50.0 * mm, Limits), Speed_Max),
         "A top speed above 2**80 mm/s is lowered to exactly 2**80 mm/s rather than refused");
      T.Assert
        (Is_Solver_Result
           (Certified_Full_Profile
              (0.0 * mm / s,
               100.0 * mm / s,
               0.0 * mm / s,
               50.0 * mm,
               (Limits with delta Crackle_Max => 1.0E100 * mm / s**5)),
            100.0 * mm / s,
            Crackle_Limit_Max),
         "A crackle limit above 2**80, such as a disabled one, is lowered to exactly 2**80, which the result reports "
         & "so that its ramps are evaluated with the crackle they were solved for");
      T.Assert
        (Empty.Valid
         and then Times_Are_Zero (Empty.Profile.Accel)
         and then Times_Are_Zero (Empty.Profile.Decel)
         and then Empty.Profile.Coast = 0.0 * s,
         "An empty request under the default, disabled limits is the empty profile");

      T.Assert
        (Raises
           (0.0 * mm / s,
            100.0 * mm / s,
            0.0 * mm / s,
            50.0 * mm,
            (Limits with delta Acceleration_Max => 1.0E-30 * mm / s**2)),
         "A positive limit below the proved domain is refused");
      T.Assert
        (Raises (1.0E-30 * mm / s, 100.0 * mm / s, 0.0 * mm / s, 50.0 * mm, Limits),
         "A positive start speed too small to divide by is refused");
      T.Assert
        (Raises (0.0 * mm / s, 100.0 * mm / s, 0.0 * mm / s, 1.0E30 * mm, Limits),
         "A distance above the proved domain is refused");

      T.Assert
        (Coast.Valid
         and then Times_Are_Zero (Coast.Profile.Accel)
         and then Times_Are_Zero (Coast.Profile.Decel)
         and then Coast.Profile.Coast = 1.0 * s,
         "A zero limit still allows the constant-speed profile, whose ramps take no time");
      T.Assert
        (Raises (0.0 * mm / s, 100.0 * mm / s, 10.0 * mm / s, 10.0 * mm, No_Jerk),
         "A zero limit allows no change of speed");
   end Test_Certified_Full_Profile_Domain;

   procedure Test_Corner_Family_Dispatch_And_Fail_Closed (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation : constant Axial_Deviation_Limits := [others => 100.0 * mm];

      procedure Assert_Dispatched
        (Expected : Corner_Transition_Kind; Name : String; T : in out Trendy_Test.Operation'Class);

      procedure Assert_Dispatched
        (Expected : Corner_Transition_Kind; Name : String; T : in out Trendy_Test.Operation'Class) is
      begin
         Normalize_And_Blend (Block.all, Motor_Map, Workspace);
         T.Assert
           (Transition_Kind (Block.Corner_Transitions (2)) = Expected,
            Name & " dispatch produced " & Transition_Kind (Block.Corner_Transitions (2))'Image);
         if Expected in Stereographic_Transition | Circular_Transition | Biarc_Transition then
            T.Assert
              (Arc_Length (Block.Corner_Transitions (2)) > 0.0 * mm,
               Name & " dispatch retained a positive transition");
         end if;
      end Assert_Dispatched;
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block.all);
      Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
      Block.Corners (1) := [X_Axis => -20.0 * mm, others => 0.0 * mm];
      Block.Corners (2) := [others => 0.0 * mm];
      Block.Corners (3) := [Y_Axis => 20.0 * mm, others => 0.0 * mm];
      Block.Primitives := [others => Make_Line_Primitive];
      Motor_Map (X_Axis, Motor_Name'First) := 1.0 / mm;

      Block.Params.Cornering := (others => <>);
      Assert_Dispatched (Stereographic_Transition, "Default stereographic", T);

      Block.Params.Bounds :=
        Rectangular_Bounds
          ([X_Axis | Y_Axis | Z_Axis => 0.0 * mm, E_Axis => -1.0E100 * mm],
           [X_Axis | Y_Axis | Z_Axis => 300.0 * mm, E_Axis => 1.0E100 * mm]);
      Block.Corners :=
        [1 => [X_Axis => 1.0 * mm, Y_Axis => 1.0 * mm, others => 0.0 * mm],
         2 => [X_Axis => 0.0 * mm, Y_Axis => 1.0 * mm, others => 0.0 * mm],
         3 => [X_Axis => 1.0 * mm, Y_Axis => 2.0 * mm, others => 0.0 * mm]];
      Assert_Dispatched (Stereographic_Transition, "Default stereographic tangent to lower bounds", T);

      Block.Corners :=
        [1 => [X_Axis => 122.119 * mm, Y_Axis => 117.893 * mm, Z_Axis => 0.25 * mm, E_Axis => 0.01198 * mm],
         2 => [X_Axis => 122.428 * mm, Y_Axis => 117.608 * mm, Z_Axis => 0.25 * mm, E_Axis => 0.02974 * mm],
         3 => [X_Axis => 122.615 * mm, Y_Axis => 117.549 * mm, Z_Axis => 0.25 * mm, E_Axis => 0.03802 * mm]];
      Assert_Dispatched (Stereographic_Transition, "Default stereographic printed corner", T);

      Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
      Block.Corners (1) := [X_Axis => -20.0 * mm, others => 0.0 * mm];
      Block.Corners (2) := [others => 0.0 * mm];
      Block.Corners (3) := [Y_Axis => 20.0 * mm, others => 0.0 * mm];

      Block.Params.Cornering :=
        (Kind                 => Stereographic,
         Stereographic_Params =>
           (Axial_Deviation_Maxes    => Deviation,
            Corner_Miss_Distance_Max => 100.0 * mm,
            Shape_Bias               => 0.0,
            Circularity              => 0.0));
      Assert_Dispatched (Stereographic_Transition, "Stereographic", T);

      Block.Params.Cornering :=
        (Kind            => Circular,
         Circular_Params =>
           (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => 100.0 * mm, Radius_Max => 5.0 * mm));
      Assert_Dispatched (Circular_Transition, "Circular", T);

      Block.Params.Cornering :=
        (Kind         => Biarc,
         Biarc_Params =>
           (Axial_Deviation_Maxes    => Deviation,
            Corner_Miss_Distance_Max => 100.0 * mm,
            Shape_Bias               => 0.0,
            Trim_Max                 => 5.0 * mm));
      Assert_Dispatched (Biarc_Transition, "Biarc", T);

      Block.Params.Cornering := (Kind => Sharp_SCV, Sharp_SCV_Params => (Square_Corner_Velocity => 5.0 * mm / s));
      Assert_Dispatched (Sharp_SCV_Transition, "Sharp SCV", T);
      T.Assert
        (Arc_Length (Block.Corner_Transitions (2)) = 0.0 * mm
         and then Policy (Block.Corner_Transitions (2)) = Square_Corner_Velocity
         and then abs (Junction_Velocity_Limit (Block.Corner_Transitions (2)) - 5.0 * mm / s) <= 1.0E-12 * mm / s,
         "Sharp SCV dispatch stores a zero-length junction policy with its angular cap");
      for I in Block.Primitives'Range loop
         T.Assert
           (Block.Primitive_Start_Distances (I) = 0.0 * mm
            and then Block.Primitive_Distances (I) = Primitive_Length (Block.all'Access, I),
            "Sharp SCV does not geometrically trim segment " & I'Image);
      end loop;

      Block.Params.Cornering :=
        (Kind            => Circular,
         Circular_Params =>
           (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => 100.0 * mm, Radius_Max => 5.0 * mm));
      Block.Primitives (2) :=
        Make_Helix_Primitive
          (Block.Corners (1), Block.Corners (2), [X_Axis => -10.0 * mm, others => 0.0 * mm], Clockwise => True);
      Assert_Dispatched (Hard_Stop_Transition, "Unsupported circular helix", T);
      T.Assert
        (Policy (Block.Corner_Transitions (2)) = Hard_Stop
         and then Arc_Length (Block.Corner_Transitions (2)) = 0.0 * mm,
         "Unsupported geometry fails closed instead of falling back to another family");
      T.Assert
        (Bounds_Are_Zero (Workspace.Corner_Derivative_Bounds (2)),
         "Fail-closed replacement clears stale workspace derivative bounds");

      Block.Primitives (2) := Make_Line_Primitive;
      Block.Params.Cornering :=
        (Kind         => Biarc,
         Biarc_Params =>
           (Axial_Deviation_Maxes    => Deviation,
            Corner_Miss_Distance_Max => 100.0 * mm,
            Shape_Bias               => 0.0,
            Trim_Max                 => 5.0 * mm));
      Assert_Dispatched (Biarc_Transition, "Post-failure biarc", T);
      T.Assert
        (not Bounds_Are_Zero (Workspace.Corner_Derivative_Bounds (2)),
         "A successful later family does not retain stale hard-stop workspace state");
   end Test_Corner_Family_Dispatch_And_Fail_Closed;

   procedure Test_Biarc_Helix_Line_Dispatch (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Radius    : Length := 20.0 * mm;
      type Radii is array (Positive range <>) of Length;
      Deviation : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 100.0 * mm];

      procedure Configure;
      procedure Assert_Dispatched (Name : String; Helix_Segment : Finishing_Corners_Index);

      procedure Configure is
      begin
         Reset_Early_Limiter_Block (Block.all);
         Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
         Block.Params.Cornering :=
           (Kind         => Biarc,
            Biarc_Params =>
              (Axial_Deviation_Maxes    => Deviation,
               Corner_Miss_Distance_Max => 100.0 * mm,
               Shape_Bias               => 0.0,
               Trim_Max                 => 0.15 * Radius));
      end Configure;

      procedure Assert_Dispatched (Name : String; Helix_Segment : Finishing_Corners_Index) is
         Helix_Length : constant Length := Primitive_Length (Block.all'Access, Helix_Segment);
      begin
         T.Assert
           (Block.Primitives (Helix_Segment).Kind = Helix_Primitive_Kind and then Helix_Length > 0.0 * mm,
            Name & " retains a usable helix primitive");
         Normalize_And_Blend (Block.all, Motor_Map, Workspace);
         T.Assert
           (Transition_Kind (Block.Corner_Transitions (2)) = Biarc_Transition,
            Name & " dispatches a certifiable helix/line junction to Biarc");

         if Transition_Kind (Block.Corner_Transitions (2)) = Biarc_Transition then
            declare
               Transition_Length : constant Length := Arc_Length (Block.Corner_Transitions (2));
               Expected_Start    : constant Position :=
                 Primitive_Point_At_Distance
                   (Block.all'Access, 2, Block.Primitive_Start_Distances (2) + Block.Primitive_Distances (2));
               Expected_Finish   : constant Position :=
                 Primitive_Point_At_Distance (Block.all'Access, 3, Block.Primitive_Start_Distances (3));
               Incoming_Tangent  : constant Position_Scale :=
                 Primitive_Direction_At_Distance
                   (Block.all'Access, 2, Block.Primitive_Start_Distances (2) + Block.Primitive_Distances (2));
               Outgoing_Tangent  : constant Position_Scale :=
                 Primitive_Direction_At_Distance (Block.all'Access, 3, Block.Primitive_Start_Distances (3));
               Step              : constant Length := Transition_Length * 1.0E-7;
               Start_Point       : constant Position := Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm);
               After_Start       : constant Position := Point_At_Distance (Block.Corner_Transitions (2), Step);
               Before_Finish     : constant Position :=
                 Point_At_Distance (Block.Corner_Transitions (2), Transition_Length - Step);
               Finish_Point      : constant Position :=
                 Point_At_Distance (Block.Corner_Transitions (2), Transition_Length);
            begin
               T.Assert (Transition_Length > 0.0 * mm, Name & " retains a positive Biarc transition");
               T.Assert
                 (Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm), Expected_Start)
                  <= 1.0E-8 * mm,
                  Name & " Biarc starts on the trimmed incoming primitive");
               T.Assert
                 (Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), Transition_Length), Expected_Finish)
                  <= 1.0E-8 * mm,
                  Name & " Biarc finishes on the trimmed outgoing primitive");
               for Axis in Axis_Name loop
                  T.Assert
                    (abs ((After_Start (Axis) - Start_Point (Axis)) / Step - Incoming_Tangent (Axis)) < 1.0E-5,
                     Name & " Biarc matches the tangent at the trimmed incoming endpoint");
                  T.Assert
                    (abs ((Finish_Point (Axis) - Before_Finish (Axis)) / Step - Outgoing_Tangent (Axis)) < 1.0E-5,
                     Name & " Biarc matches the tangent at the trimmed outgoing endpoint");
               end loop;
            end;
         end if;
      end Assert_Dispatched;
   begin
      T.Register;

      for R of Radii'[0.5 * mm, 2.0 * mm, 20.0 * mm] loop
         Radius := R;
         Configure;
         Block.Corners (1) := [X_Axis => -Radius, Y_Axis => Radius, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [Y_Axis => Radius, others => 0.0 * mm];
         Block.Primitives (2) :=
           Make_Helix_Primitive
             (Block.Corners (1), Block.Corners (2), [Y_Axis => Radius, others => 0.0 * mm], Clockwise => False);
         Block.Primitives (3) := Make_Line_Primitive;
         Assert_Dispatched ("Incoming helix", 2);

         Configure;
         Block.Corners (1) := [X_Axis => -Radius, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [X_Axis => Radius, Y_Axis => Radius, others => 0.0 * mm];
         Block.Primitives (2) := Make_Line_Primitive;
         Block.Primitives (3) :=
           Make_Helix_Primitive
             (Block.Corners (2), Block.Corners (3), [X_Axis => Radius, others => 0.0 * mm], Clockwise => True);
         Assert_Dispatched ("Outgoing helix", 3);
      end loop;
   end Test_Biarc_Helix_Line_Dispatch;

   procedure Test_Biarc_Shape_Bias_Under_Trim_Cap (T : in out Trendy_Test.Operation'Class) is
      --  When Trim_Max is the binding limit, the cap applies to the longer side and the shorter side keeps the ratio
      --  asked for by Shape_Bias, rather than both sides being capped to the same trim.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Biases is array (Positive range <>) of Dimensionless;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 100.0 * mm];
      Trim_Max  : constant Length := 0.5 * mm;
      Bias_Mult : constant Dimensionless := 1.75;
   begin
      T.Register;

      for Bias of Biases'[-1.0, 0.0, 1.0] loop
         Reset_Early_Limiter_Block (Block.all);
         Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
         Block.Params.Cornering :=
           (Kind         => Biarc,
            Biarc_Params =>
              (Axial_Deviation_Maxes    => Deviation,
               Corner_Miss_Distance_Max => 100.0 * mm,
               Shape_Bias               => Bias,
               Trim_Max                 => Trim_Max));
         Block.Corners (1) := [X_Axis => -10.0 * mm, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [Y_Axis => 10.0 * mm, others => 0.0 * mm];
         for I in Block.Primitives'Range loop
            Block.Primitives (I) := Make_Line_Primitive;
            Block.Corner_Dwell_Times (I) := 0.0 * s;
         end loop;

         Normalize_And_Blend (Block.all, Motor_Map, Workspace);

         declare
            Name          : constant String := "Shape_Bias" & Bias'Image;
            Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
            Curve_Start   : constant Position := Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm);
            Curve_Finish  : constant Position := Point_At_Distance (Block.Corner_Transitions (2), Curve_Length);
            Incoming_Trim : constant Length := Point_Distance (Block.Corners (2), Curve_Start);
            Outgoing_Trim : constant Length := Point_Distance (Curve_Finish, Block.Corners (2));
            Long_Trim     : constant Length := Length'Max (Incoming_Trim, Outgoing_Trim);
            Short_Trim    : constant Length := Length'Min (Incoming_Trim, Outgoing_Trim);
         begin
            T.Assert
              (Transition_Kind (Block.Corner_Transitions (2)) = Biarc_Transition and then Curve_Length > 0.0 * mm,
               Name & " retains a Biarc transition");
            T.Assert (Long_Trim <= Trim_Max + 1.0E-9 * mm, Name & " keeps both trims within Trim_Max");
            T.Assert
              (Long_Trim >= Trim_Max - 1.0E-9 * mm, Name & " uses the whole Trim_Max on the longer side");

            if Bias < 0.0 then
               T.Assert (Incoming_Trim > Outgoing_Trim + 0.1 * mm, Name & " retains a longer incoming trim");
            elsif Bias > 0.0 then
               T.Assert (Outgoing_Trim > Incoming_Trim + 0.1 * mm, Name & " retains a longer outgoing trim");
            end if;

            if Short_Trim > 0.0 * mm then
               T.Assert
                 (abs (Long_Trim / Short_Trim - (if Bias = 0.0 then 1.0 else Bias_Mult)) <= 1.0E-6,
                  Name & " keeps the trim ratio asked for by the bias");
            else
               T.Assert (False, Name & " retains a nonzero shorter trim");
            end if;
         end;
      end loop;
   end Test_Biarc_Shape_Bias_Under_Trim_Cap;

   procedure Test_Uncapped_Fillets_Size_From_Limits (T : in out Trendy_Test.Operation'Class) is
      --  With the default uncapped Radius_Max and Trim_Max, the deviation and miss limits size circular and biarc
      --  corners. A first attempt at the whole adjacent primitive leaves the repairs too few to shrink a corner
      --  between long lines to a feasible trim, which would make it a stop.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Corner_Family is (Circular_Fillet, Unbiased_Biarc, Biased_Biarc);
      type Turns is array (Positive range <>) of Positive;

      Block       : constant Block_Access := new Execution_Block (3);
      Workspace   : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Line_Length : constant Length := 900.0 * mm;

      procedure Run_Case (Family : Corner_Family; Turn_Degrees : Positive; Deviation, Miss : Length);

      procedure Run_Case (Family : Corner_Family; Turn_Degrees : Positive; Deviation, Miss : Length) is
         Turn   : constant Angle := Dimensionless (Turn_Degrees) * Ada.Numerics.Pi / 180.0;
         Name   : constant String := Family'Image & " at" & Turn_Degrees'Image & " degrees";
         Limits : constant Axial_Deviation_Limits := [others => Deviation];
      begin
         Reset_Early_Limiter_Block (Block.all);
         case Family is
            when Circular_Fillet =>
               Block.Params.Cornering :=
                 (Kind            => Circular,
                  Circular_Params =>
                    (Axial_Deviation_Maxes => Limits, Corner_Miss_Distance_Max => Miss, others => <>));

            when Unbiased_Biarc | Biased_Biarc =>
               Block.Params.Cornering :=
                 (Kind         => Biarc,
                  Biarc_Params =>
                    (Axial_Deviation_Maxes    => Limits,
                     Corner_Miss_Distance_Max => Miss,
                     Shape_Bias               => (if Family = Biased_Biarc then 1.0 else 0.0),
                     others                   => <>));
         end case;
         Block.Corners (1) := [X_Axis => -Line_Length, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) :=
           [X_Axis => Line_Length * Dimensionless_Math.Cos (Turn),
            Y_Axis => Line_Length * Dimensionless_Math.Sin (Turn),
            others => 0.0 * mm];
         for I in Block.Primitives'Range loop
            Block.Primitives (I) := Make_Line_Primitive;
            Block.Corner_Dwell_Times (I) := 0.0 * s;
         end loop;

         Normalize_And_Blend (Block.all, Motor_Map, Workspace);

         declare
            Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
            Incoming_Trim : constant Length :=
              Point_Distance (Block.Corners (2), Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm));
            Outgoing_Trim : constant Length :=
              Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), Curve_Length), Block.Corners (2));
            Nearest       : Length := Length'Last;
            Farthest      : Length := 0.0 * mm;
         begin
            T.Assert
              (Transition_Kind (Block.Corner_Transitions (2))
               = (if Family = Circular_Fillet then Circular_Transition else Biarc_Transition)
               and then Curve_Length > 0.0 * mm,
               Name & " retains a blend, not " & Transition_Kind (Block.Corner_Transitions (2))'Image);
            if Curve_Length > 0.0 * mm then
               for I in 0 .. 1024 loop
                  declare
                     Point : constant Position :=
                       Point_At_Distance (Block.Corner_Transitions (2), Curve_Length * Dimensionless (I) / 1024.0);
                     X     : constant Length := Point (X_Axis);
                     Y     : constant Length := Point (Y_Axis);
                  begin
                     Nearest := Length'Min (Nearest, Point_Distance (Point, Block.Corners (2)));
                     Farthest :=
                       Length'Max
                         (Farthest,
                          Length'Min
                            (abs Y, abs (X * Dimensionless_Math.Sin (Turn) - Y * Dimensionless_Math.Cos (Turn))));
                  end;
               end loop;
               T.Assert (Nearest <= Miss + 1.0E-9 * mm, Name & " misses the corner by" & Nearest'Image);
               T.Assert (Farthest <= Deviation + 1.0E-9 * mm, Name & " deviates from the lines by" & Farthest'Image);
               T.Assert
                 (Nearest >= 0.75 * Miss or else Farthest >= 0.75 * Deviation,
                  Name & " is sized by its limits, not shrunk far below them: miss" & Nearest'Image & ", deviation"
                  & Farthest'Image);
               if Family = Biased_Biarc and then Incoming_Trim > 0.0 * mm then
                  T.Assert
                    (abs (Outgoing_Trim / Incoming_Trim - 1.75) <= 1.0E-6,
                     Name & " keeps the trim ratio asked for by the bias");
               end if;
            end if;
         end;
      end Run_Case;
   begin
      T.Register;

      for Family in Corner_Family loop
         for Turn of Turns'[30, 90, 150] loop
            --  The default limits, where the miss distance binds. From about 135 degrees, no biarc with trims 1.75:1
            --  passes Create_Biarc's progress check, whatever its size, so the biased corner is a stop there.
            if Family /= Biased_Biarc or else Turn <= 90 then
               Run_Case (Family, Turn, Deviation => 0.1 * mm, Miss => 0.1 * mm);
            end if;
         end loop;
         --  Axis-aligned lines, whose axial deviation is the Euclidean distance from them, with a binding deviation.
         Run_Case (Family, 90, Deviation => 0.02 * mm, Miss => 0.1 * mm);
      end loop;
   end Test_Uncapped_Fillets_Size_From_Limits;

   procedure Test_Fillets_Size_From_The_Axial_Corridor (T : in out Trendy_Test.Operation'Class) is
      --  A diagonal 90 degree turn with a tight X limit and a loose Y limit. The axial check accepts a point of the
      --  blend within the limits of any point of a line, so X can be met exactly further along the line while Y
      --  takes the offset. Sized from each point's foot on the line instead, the first trim was about 0.0004 mm and
      --  the corner was passed at about 0.5 mm/s.
      type Workspace_Access is access Planning_Workspace;
      type Corner_Family is (Circular_Fillet, Biarc_Fillet);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Limits    : constant Axial_Deviation_Limits := [X_Axis => 0.0021 * mm, others => 0.1 * mm];
   begin
      T.Register;

      for Family in Corner_Family loop
         declare
            Block : aliased Execution_Block (3);
            Name  : constant String := Family'Image;
         begin
            Reset_Early_Limiter_Block (Block);
            Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
            Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
            Block.Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
            Block.Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
            Block.Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
            Block.Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
            Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
            case Family is
               when Circular_Fillet =>
                  Block.Params.Cornering :=
                    (Kind            => Circular,
                     Circular_Params =>
                       (Axial_Deviation_Maxes => Limits, Corner_Miss_Distance_Max => 0.1 * mm, others => <>));

               when Biarc_Fillet =>
                  Block.Params.Cornering :=
                    (Kind         => Biarc,
                     Biarc_Params =>
                       (Axial_Deviation_Maxes => Limits, Corner_Miss_Distance_Max => 0.1 * mm, others => <>));
            end case;
            Block.Corners :=
              [[X_Axis => -10.0 * mm, Y_Axis => -10.0 * mm, others => 0.0 * mm],
               [others => 0.0 * mm],
               [X_Axis => -10.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm]];
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
            Plan_Kinematics (Block, Motor_Map, Workspace);
            T.Assert
              (Block.Primitive_Start_Distances (3) >= 0.05 * mm,
               Name & " corner keeps a trim sized from the corridor; trim"
               & Block.Primitive_Start_Distances (3)'Image);
            T.Assert
              (Block.Corner_Velocity_Limits (2) >= 10.0 * mm / s,
               Name & " corner is passed at speed; speed" & Block.Corner_Velocity_Limits (2)'Image);
         end;
      end loop;
   end Test_Fillets_Size_From_The_Axial_Corridor;

   procedure Test_Fillets_Size_From_Either_Line (T : in out Trendy_Test.Operation'Class) is
      --  A right angle from +X to +Y with a tight limit on one axis and loose limits on the others. The axial check
      --  accepts a point of the blend within the limits of either trimmed line, and the loose limit across one of
      --  them covers the whole blend while the tight one is met along it. Sized from the tighter of the two lines'
      --  normal offsets instead, the first trim was about 0.00033 mm, and a repair never grows a corner which passes.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Corner_Family is (Circular_Fillet, Unbiased_Biarc, Biased_Biarc);
      type Caps is array (Positive range <>) of Length;

      Block       : constant Block_Access := new Execution_Block (3);
      Workspace   : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Tight       : constant Length := 0.0021 * mm;
      Loose       : constant Length := 0.1 * mm;
      Uncapped    : constant Length := 1.0E100 * mm;
      Line_Length : constant Length := 10.0 * mm;

      procedure Run_Case (Family : Corner_Family; Tight_Axis : Axis_Name; Cap : Length);

      procedure Run_Case (Family : Corner_Family; Tight_Axis : Axis_Name; Cap : Length) is
         Name   : constant String :=
           Family'Image & " with a tight " & Tight_Axis'Image & (if Cap < Uncapped then " and a cap" else "");
         Limits : Axial_Deviation_Limits := [others => Loose];
      begin
         Limits (Tight_Axis) := Tight;
         Reset_Early_Limiter_Block (Block.all);
         case Family is
            when Circular_Fillet =>
               Block.Params.Cornering :=
                 (Kind            => Circular,
                  Circular_Params =>
                    (Axial_Deviation_Maxes => Limits, Corner_Miss_Distance_Max => Loose, Radius_Max => Cap));

            when Unbiased_Biarc | Biased_Biarc =>
               Block.Params.Cornering :=
                 (Kind         => Biarc,
                  Biarc_Params =>
                    (Axial_Deviation_Maxes    => Limits,
                     Corner_Miss_Distance_Max => Loose,
                     Shape_Bias               => (if Family = Biased_Biarc then 1.0 else 0.0),
                     Trim_Max                 => Cap));
         end case;
         Block.Corners (1) := [X_Axis => -Line_Length, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [Y_Axis => Line_Length, others => 0.0 * mm];
         for I in Block.Primitives'Range loop
            Block.Primitives (I) := Make_Line_Primitive;
            Block.Corner_Dwell_Times (I) := 0.0 * s;
         end loop;

         Normalize_And_Blend (Block.all, Motor_Map, Workspace);

         declare
            Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
            Incoming_Trim : constant Length := Line_Length - Block.Primitive_Distances (2);
            Outgoing_Trim : constant Length := Block.Primitive_Start_Distances (3);
            Long_Trim     : constant Length := Length'Max (Incoming_Trim, Outgoing_Trim);
            Outside       : Natural := 0;
         begin
            T.Assert
              (Transition_Kind (Block.Corner_Transitions (2))
               = (if Family = Circular_Fillet then Circular_Transition else Biarc_Transition)
               and then Curve_Length > 0.0 * mm,
               Name & " retains a blend, not " & Transition_Kind (Block.Corner_Transitions (2))'Image);
            --  The cap binds wherever it is set: the whole 0.05 mm fillet lies within the loose limit of one line.
            --  Uncapped, the loose limit itself binds once the blend reaches it across that line.
            T.Assert
              (Long_Trim >= (if Cap < Uncapped then 0.999 * Cap else 0.075 * mm),
               Name & " is sized from the line whose limits it can meet; trims" & Incoming_Trim'Image
               & Outgoing_Trim'Image);
            for I in 0 .. 1024 loop
               declare
                  Point       : constant Position :=
                    Point_At_Distance (Block.Corner_Transitions (2), Curve_Length * Dimensionless (I) / 1024.0);
                  X           : constant Length := Point (X_Axis);
                  Y           : constant Length := Point (Y_Axis);
                  Slack       : constant Length := 1.0E-9 * mm;
                  On_Incoming : constant Boolean :=
                    X in -Incoming_Trim - Limits (X_Axis) - Slack .. Limits (X_Axis) + Slack
                    and then abs Y <= Limits (Y_Axis) + Slack;
                  On_Outgoing : constant Boolean :=
                    abs X <= Limits (X_Axis) + Slack
                    and then Y in -Limits (Y_Axis) - Slack .. Outgoing_Trim + Limits (Y_Axis) + Slack;
               begin
                  if not (On_Incoming or else On_Outgoing) then
                     Outside := Outside + 1;
                  end if;
               end;
            end loop;
            T.Assert (Outside = 0, Name & " has" & Outside'Image & " points outside the limits of both lines");
         end;
      end Run_Case;
   begin
      T.Register;

      for Family in Corner_Family loop
         for Tight_Axis in X_Axis .. Y_Axis loop
            --  With the longer trim on the outgoing line, the biarc runs past that line along X by about a tenth of
            --  its shorter trim before it turns onto it, so a tight X limit binds it on both lines.
            if Family /= Biased_Biarc or else Tight_Axis = Y_Axis then
               for Cap of Caps'[0.05 * mm, Uncapped] loop
                  Run_Case (Family, Tight_Axis, Cap);
               end loop;
            end if;
         end loop;
      end loop;
   end Test_Fillets_Size_From_Either_Line;

   procedure Test_Fillet_Miss_Reserve_Is_The_Arc_Error (T : in out Trendy_Test.Operation'Class) is
      --  The motorless evaluator error budget is 0.001 mm, but the miss check adds an arc's own error, which is far
      --  smaller. Reserving the whole budget from a miss limit just above it sized a 90 degree corner to about
      --  2.3E-12 mm, so raising the miss limit past the budget made the corner a stop, and at 0.0015 mm a biarc capped
      --  at a 0.002 mm trim, which misses the corner by about 0.000828 mm, was retained at 0.00117 mm.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Corner_Family is (Circular_Fillet, Uncapped_Biarc, Capped_Biarc);
      type Misses is array (Positive range <>) of Length;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 100.0 * mm];
      Trim_Cap  : constant Length := 0.002 * mm;
   begin
      T.Register;

      for Family in Corner_Family loop
         for Miss of Misses'[0.001 * mm, 0.001_000_000_001 * mm, 0.0015 * mm] loop
            Reset_Early_Limiter_Block (Block.all);
            Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
            case Family is
               when Circular_Fillet =>
                  Block.Params.Cornering :=
                    (Kind            => Circular,
                     Circular_Params =>
                       (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => Miss, others => <>));

               when Uncapped_Biarc | Capped_Biarc =>
                  Block.Params.Cornering :=
                    (Kind         => Biarc,
                     Biarc_Params =>
                       (Axial_Deviation_Maxes    => Deviation,
                        Corner_Miss_Distance_Max => Miss,
                        Trim_Max                 => (if Family = Capped_Biarc then Trim_Cap else 1.0E100 * mm),
                        others                   => <>));
            end case;
            Block.Corners (1) := [X_Axis => -10.0 * mm, others => 0.0 * mm];
            Block.Corners (2) := [others => 0.0 * mm];
            Block.Corners (3) := [Y_Axis => 10.0 * mm, others => 0.0 * mm];
            for I in Block.Primitives'Range loop
               Block.Primitives (I) := Make_Line_Primitive;
               Block.Corner_Dwell_Times (I) := 0.0 * s;
            end loop;

            Normalize_And_Blend (Block.all, Motor_Map, Workspace);

            declare
               Name          : constant String := Family'Image & " with miss limit" & Miss'Image;
               Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
               Incoming_Trim : constant Length :=
                 Point_Distance (Block.Corners (2), Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm));
               Outgoing_Trim : constant Length :=
                 Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), Curve_Length), Block.Corners (2));
               Nearest       : Length := Length'Last;
            begin
               T.Assert
                 (Transition_Kind (Block.Corner_Transitions (2))
                  = (if Family = Circular_Fillet then Circular_Transition else Biarc_Transition)
                  and then Curve_Length > 0.0 * mm,
                  Name & " retains a blend, not " & Transition_Kind (Block.Corner_Transitions (2))'Image);
               if Curve_Length > 0.0 * mm then
                  for I in 0 .. 1024 loop
                     declare
                        Point : constant Position :=
                          Point_At_Distance (Block.Corner_Transitions (2), Curve_Length * Dimensionless (I) / 1024.0);
                     begin
                        Nearest := Length'Min (Nearest, Point_Distance (Point, Block.Corners (2)));
                     end;
                  end loop;
                  T.Assert (Nearest <= Miss, Name & " misses the corner by" & Nearest'Image);
                  if Family = Capped_Biarc then
                     T.Assert
                       (abs (Incoming_Trim - Trim_Cap) <= 1.0E-9 * mm
                        and then abs (Outgoing_Trim - Trim_Cap) <= 1.0E-9 * mm,
                        Name & " uses the whole trim cap; trims" & Incoming_Trim'Image & Outgoing_Trim'Image);
                  else
                     T.Assert
                       (Nearest >= 0.9 * Miss,
                        Name & " is sized by its miss limit, not shrunk far below it: miss" & Nearest'Image);
                  end if;
               end if;
            end;
         end loop;
      end loop;
   end Test_Fillet_Miss_Reserve_Is_The_Arc_Error;

   procedure Test_Raising_The_Miss_Limit_Keeps_A_Helix_Blend (T : in out Trendy_Test.Operation'Class) is
      --  A stereographic blend between a helix and a line is sized by a model of its miss, from which the evaluator
      --  error is reserved. Construction keeps that error within the 0.001 mm motorless budget but normally
      --  certifies far less. Reserving the whole budget from a miss limit just above it sized the corner to about
      --  7E-12 mm, so raising the miss limit past the budget made the corner a stop.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Misses is array (Positive range <>) of Length;

      Block       : constant Block_Access := new Execution_Block (3);
      Workspace   : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation   : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 100.0 * mm];
      Radius      : constant Length := 20.0 * mm;
      Last_Length : Length := 0.0 * mm;
   begin
      T.Register;

      for Miss of Misses'[0.0005 * mm, 0.001 * mm, 0.001_000_000_001 * mm, 0.0015 * mm, 0.003 * mm, 0.02 * mm] loop
         Reset_Early_Limiter_Block (Block.all);
         Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
         Block.Params.Cornering :=
           (Kind                 => Stereographic,
            Stereographic_Params =>
              (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => Miss, others => <>));
         Block.Corners (1) := [X_Axis => -Radius, Y_Axis => Radius, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [Y_Axis => Radius, others => 0.0 * mm];
         Block.Primitives (2) :=
           Make_Helix_Primitive
             (Block.Corners (1), Block.Corners (2), [Y_Axis => Radius, others => 0.0 * mm], Clockwise => False);
         Block.Primitives (3) := Make_Line_Primitive;
         for I in Block.Primitives'Range loop
            Block.Corner_Dwell_Times (I) := 0.0 * s;
         end loop;

         Normalize_And_Blend (Block.all, Motor_Map, Workspace);

         declare
            Name         : constant String := "Miss limit" & Miss'Image;
            Curve_Length : constant Length := Arc_Length (Block.Corner_Transitions (2));
            Nearest      : Length := Length'Last;
         begin
            T.Assert
              (Transition_Kind (Block.Corner_Transitions (2)) = Stereographic_Transition,
               Name & " retains a blend, not " & Transition_Kind (Block.Corner_Transitions (2))'Image);
            for I in 0 .. 1024 loop
               declare
                  Point : constant Position :=
                    Point_At_Distance (Block.Corner_Transitions (2), Curve_Length * Dimensionless (I) / 1024.0);
               begin
                  Nearest := Length'Min (Nearest, Point_Distance (Point, Block.Corners (2)));
               end;
            end loop;
            T.Assert (Nearest <= Miss, Name & " misses the corner by" & Nearest'Image);
            T.Assert
              (Nearest >= 0.75 * Miss,
               Name & " is sized by its miss limit, not shrunk far below it: miss" & Nearest'Image);
            T.Assert
              (Curve_Length >= Last_Length,
               Name & " keeps a blend no shorter than a smaller limit did:" & Curve_Length'Image & " after"
               & Last_Length'Image);
            Last_Length := Curve_Length;
         end;
      end loop;
   end Test_Raising_The_Miss_Limit_Keeps_A_Helix_Blend;

   procedure Test_Fillet_Radius_Cap_Is_Kept (T : in out Trendy_Test.Operation'Class) is
      --  A binding Radius_Max sized the first attempt at exactly Radius_Max · tan (θ/2), rounded up. Placing the
      --  trimmed start on a 10 mm line rounds, so the fillet Create_Circular built through those points had a radius
      --  just above the cap and failed, and the repair kept 0.55 times the capped trim: 0.0011 mm instead of
      --  0.002 mm at a 90 degree corner.
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;
      type Values is array (Positive range <>) of Dimensionless;
      type Lengths is array (Positive range <>) of Length;

      Block       : constant Block_Access := new Execution_Block (3);
      Workspace   : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation   : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 100.0 * mm];
      Line_Length : constant Length := 10.0 * mm;
      Pi          : constant Dimensionless := Ada.Numerics.Pi;
   begin
      T.Register;

      for Turn of Values'[Pi / 6.0, Pi / 2.0, 5.0 * Pi / 6.0] loop
         --  The second placement puts every coordinate of the corner off the grid of the first.
         for Placement in 1 .. 2 loop
            for Radius_Max of Lengths'[0.002 * mm, 0.002 * mm + 1.0E-12 * mm, 0.01 * mm] loop
               declare
                  Heading : constant Dimensionless := (if Placement = 1 then 0.0 else 0.7);
                  Corner  : constant Position :=
                    (if Placement = 1
                     then [others => 0.0 * mm]
                     else [X_Axis => 37.3 * mm, Y_Axis => -61.7 * mm, Z_Axis => 4.1 * mm, E_Axis => 0.0 * mm]);
                  Cap     : constant Length := Radius_Max * Dimensionless_Math.Tan (Turn / 2.0);
                  Name    : constant String :=
                    "Turn" & Turn'Image & " at placement" & Placement'Image & " with Radius_Max" & Radius_Max'Image;
               begin
                  Reset_Early_Limiter_Block (Block.all);
                  Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
                  Block.Params.Cornering :=
                    (Kind            => Circular,
                     Circular_Params =>
                       (Axial_Deviation_Maxes    => Deviation,
                        Corner_Miss_Distance_Max => 0.1 * mm,
                        Radius_Max               => Radius_Max));
                  Block.Corners (1) :=
                    [Corner with delta
                       X_Axis => Corner (X_Axis) - Line_Length * Dimensionless_Math.Cos (Heading),
                       Y_Axis => Corner (Y_Axis) - Line_Length * Dimensionless_Math.Sin (Heading)];
                  Block.Corners (2) := Corner;
                  Block.Corners (3) :=
                    [Corner with delta
                       X_Axis => Corner (X_Axis) + Line_Length * Dimensionless_Math.Cos (Heading + Turn),
                       Y_Axis => Corner (Y_Axis) + Line_Length * Dimensionless_Math.Sin (Heading + Turn)];
                  for I in Block.Primitives'Range loop
                     Block.Primitives (I) := Make_Line_Primitive;
                     Block.Corner_Dwell_Times (I) := 0.0 * s;
                  end loop;

                  Normalize_And_Blend (Block.all, Motor_Map, Workspace);

                  T.Assert
                    (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition,
                     Name & " retains a fillet, not " & Transition_Kind (Block.Corner_Transitions (2))'Image);
                  if Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition then
                     declare
                        Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
                        Incoming_Trim : constant Length :=
                          Point_Distance (Corner, Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm));
                        Outgoing_Trim : constant Length :=
                          Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), Curve_Length), Corner);
                     begin
                        --  Create_Circular refuses a radius above Radius_Max, so a retained fillet is within the cap.
                        --  A repair would have shrunk it by at least 5%.
                        T.Assert
                          (abs (Incoming_Trim - Cap) <= 1.0E-9 * mm and then abs (Outgoing_Trim - Cap) <= 1.0E-9 * mm,
                           Name
                           & " keeps the capped trim"
                           & Cap'Image
                           & " on its first attempt; trims"
                           & Incoming_Trim'Image
                           & Outgoing_Trim'Image);
                     end;
                  end if;
               end;
            end loop;
         end loop;
      end loop;
   end Test_Fillet_Radius_Cap_Is_Kept;

   procedure Test_Profile_Window_Transition_Bounds (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block        : constant Block_Access := new Execution_Block (4);
      Workspace    : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Start_Result : constant Construction_Result :=
        Create_Circular
          ([X_Axis => -1.0 * mm, others => 0.0 * mm],
           [others => 0.0 * mm],
           [Y_Axis => 1.0 * mm, others => 0.0 * mm],
           Maximum_Radius => 2.0 * mm);
      End_Result   : constant Construction_Result :=
        Create_Circular
          ([Y_Axis => 9.0 * mm, others => 0.0 * mm],
           [Y_Axis => 10.0 * mm, others => 0.0 * mm],
           [X_Axis => 1.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm],
           Maximum_Radius => 2.0 * mm);

      function With_Stationary_Extrusion
        (Bounds : Unit_Speed_Axial_Derivative_Bounds) return Unit_Speed_Axial_Derivative_Bounds;

      function With_Stationary_Extrusion
        (Bounds : Unit_Speed_Axial_Derivative_Bounds) return Unit_Speed_Axial_Derivative_Bounds is
      begin
         --  The fixture commands no extrusion. E therefore has exact zero bounds from its reference,
         --  independently of any outward rounding in the raw corner geometry's E components.
         return Result : Unit_Speed_Axial_Derivative_Bounds := Bounds do
            Result.Velocity (E_Axis) := 0.0;
            Result.Acceleration (E_Axis) := 0.0 / mm;
            Result.Jerk (E_Axis) := 0.0 / mm**2;
            Result.Snap (E_Axis) := 0.0 / mm**3;
            Result.Crackle (E_Axis) := 0.0 / mm**4;
         end return;
      end With_Stationary_Extrusion;

      procedure Merge
        (Target : in out Unit_Speed_Axial_Derivative_Bounds; Source : Unit_Speed_Axial_Derivative_Bounds);

      procedure Merge (Target : in out Unit_Speed_Axial_Derivative_Bounds; Source : Unit_Speed_Axial_Derivative_Bounds)
      is
      begin
         for Axis in Axis_Name loop
            Target.Velocity (Axis) := Dimensionless'Max (Target.Velocity (Axis), Source.Velocity (Axis));
            Target.Acceleration (Axis) := Curvature'Max (Target.Acceleration (Axis), Source.Acceleration (Axis));
            Target.Jerk (Axis) := Curvature_To_2'Max (Target.Jerk (Axis), Source.Jerk (Axis));
            Target.Snap (Axis) := Curvature_To_3'Max (Target.Snap (Axis), Source.Snap (Axis));
            Target.Crackle (Axis) := Curvature_To_4'Max (Target.Crackle (Axis), Source.Crackle (Axis));
         end loop;
      end Merge;
   begin
      T.Register;
      T.Assert
        (Start_Result.Status = Construction_Success and then End_Result.Status = Construction_Success,
         "Profile-window fixtures construct both circular transitions");
      if Start_Result.Status /= Construction_Success or else End_Result.Status /= Construction_Success then
         return;
      end if;

      Reset_Early_Limiter_Block (Block.all);
      Block.Corners :=
        [1 => [X_Axis => -10.0 * mm, others => 0.0 * mm],
         2 => [others => 0.0 * mm],
         3 => [Y_Axis => 10.0 * mm, others => 0.0 * mm],
         4 => [X_Axis => 10.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm]];
      Block.Primitives := [others => Make_Line_Primitive];
      Block.Corner_Transitions (2) := To_Evaluator (Start_Result.Transition);
      Block.Corner_Transitions (3) := To_Evaluator (End_Result.Transition);
      Block.Primitive_Start_Distances (3) := 1.0 * mm;
      Block.Primitive_Distances (3) := 8.0 * mm;

      declare
         Start_Transition : constant Corner_Transition_Evaluator := Block.Corner_Transitions (2);
         End_Transition   : constant Corner_Transition_Evaluator := Block.Corner_Transitions (3);
         Start_Length     : constant Length := Segment_Start_Transition_Distance (Block.all'Access, 3);
         End_Length       : constant Length := Segment_End_Transition_Distance (Block.all'Access, 3);
         Middle           : constant Length := Segment_Straight_Distance (Block.all'Access, 3);
         End_Start        : constant Length := Start_Length + Middle;
         Start_Window     : constant Profile_Window :=
           (Start_Distance => 0.10 * Start_Length, Distance => 0.25 * Start_Length);
         End_Window       : constant Profile_Window :=
           (Start_Distance => End_Start + 0.10 * End_Length, Distance => 0.25 * End_Length);
         End_Range_Start  : constant Length := End_Window.Start_Distance - End_Start;
         End_Range_Finish : constant Length := End_Window.Start_Distance + End_Window.Distance - End_Start;
         Start_Expected   : constant Unit_Speed_Axial_Derivative_Bounds :=
           Derivative_Bounds
             (Start_Transition,
              Split_Distance (Start_Transition) + Start_Window.Start_Distance,
              Split_Distance (Start_Transition) + Start_Window.Start_Distance + Start_Window.Distance);
         End_Expected     : constant Unit_Speed_Axial_Derivative_Bounds :=
           Derivative_Bounds (End_Transition, End_Range_Start, End_Range_Finish);
         Start_Actual     : constant Unit_Speed_Axial_Derivative_Bounds :=
           Window_Axial_Derivative_Bounds (Block.all'Access, 3, Start_Window);
         End_Actual       : constant Unit_Speed_Axial_Derivative_Bounds :=
           Window_Axial_Derivative_Bounds (Block.all'Access, 3, End_Window);
      begin
         T.Assert
           (Start_Actual = With_Stationary_Extrusion (Start_Expected),
            "A start-transition-only profile window uses that exact ranged derivative bound");
         T.Assert
           (End_Actual = With_Stationary_Extrusion (End_Expected),
            "An end-transition-only profile window uses that exact ranged derivative bound");
         T.Assert
           (Start_Expected.Velocity (X_Axis) < Derivative_Bounds (Start_Transition).Velocity (X_Axis),
            "The start-transition window does not widen its X-velocity bound to the whole curve");
         T.Assert
           (End_Expected.Velocity (X_Axis) < Derivative_Bounds (End_Transition).Velocity (X_Axis),
            "The end-transition window does not widen its X-velocity bound to the whole curve");

         declare
            Spanning_Window : constant Profile_Window :=
              (Start_Distance => 0.75 * Start_Length, Distance => 0.25 * Start_Length + Middle + 0.25 * End_Length);
            Expected        : Unit_Speed_Axial_Derivative_Bounds := (others => <>);
            Actual          : constant Unit_Speed_Axial_Derivative_Bounds :=
              Window_Axial_Derivative_Bounds (Block.all'Access, 3, Spanning_Window);
         begin
            Merge
              (Expected,
               Derivative_Bounds
                 (Start_Transition,
                  Split_Distance (Start_Transition) + 0.75 * Start_Length,
                  Arc_Length (Start_Transition)));
            Merge
              (Expected,
               Primitive_Derivative_Bounds (Block.all'Access, 3, Block.Primitive_Start_Distances (3), Middle));
            Merge
              (Expected,
               Derivative_Bounds
                 (End_Transition, 0.0 * mm, Spanning_Window.Start_Distance + Spanning_Window.Distance - End_Start));
            T.Assert
              (Actual = With_Stationary_Extrusion (Expected),
               "A spanning profile window merges only its two transition portions and retained primitive range");
         end;
      end;
   end Test_Profile_Window_Transition_Bounds;

   procedure Test_Generated_Transition_Motor_Projection (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation : constant Axial_Deviation_Limits := [others => 100.0 * mm];
      Max_Vel   : constant Velocity := 1.0E6 * mm / s;
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block.all);
      Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
      Block.Params.Cornering :=
        (Kind            => Circular,
         Circular_Params =>
           (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => 100.0 * mm, Radius_Max => 5.0 * mm));
      Block.Corners :=
        [1 => [X_Axis => -20.0 * mm, others => 0.0 * mm],
         2 => [others => 0.0 * mm],
         3 => [Y_Axis => 20.0 * mm, others => 0.0 * mm]];
      Block.Primitives := [others => Make_Line_Primitive];
      Motor_Map (X_Axis, Motor_Name'First) := 1.0 / mm;

      Normalize_And_Blend (Block.all, Motor_Map, Workspace);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition,
         "Motor-projection fixture retains its generated circular transition");

      if Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition then
         declare
            Start_Length              : constant Length := Segment_Start_Transition_Distance (Block.all'Access, 3);
            Middle                    : constant Length := Segment_Straight_Distance (Block.all'Access, 3);
            Transition_Window         : constant Profile_Window :=
              (Start_Distance => 0.0 * mm, Distance => 0.5 * Start_Length);
            Primitive_Window          : constant Profile_Window :=
              (Start_Distance => Start_Length, Distance => Middle);
            Expected_Transition_Limit : constant Velocity :=
              Motor_Delta_Ceiling_For_Projection (Block.Params, Motor_Map, Max_Vel);
            Transition_Limit          : constant Velocity :=
              Motor_Delta_Ceiling_For_Window (Block.all'Access, Motor_Map, 3, Transition_Window, Max_Vel);
            Primitive_Limit           : constant Velocity :=
              Motor_Delta_Ceiling_For_Window (Block.all'Access, Motor_Map, 3, Primitive_Window, Max_Vel);
            Spanning_Limit            : constant Velocity :=
              Motor_Delta_Ceiling_For_Window
                (Block.all'Access,
                 Motor_Map,
                 3,
                 (Start_Distance => 0.0 * mm, Distance => Start_Length + Middle),
                 Max_Vel);
         begin
            T.Assert (Start_Length > 0.0 * mm and then Middle > 0.0 * mm, "Generated path has both tested portions");
            T.Assert
              (Transition_Limit = Expected_Transition_Limit and then Transition_Limit < Max_Vel,
               "The generated transition projects its changing tangent into the X motor ceiling");
            T.Assert
              (Primitive_Limit = Max_Vel,
               "The retained outgoing Y primitive does not spuriously project into the X-only motor");
            T.Assert
              (Spanning_Limit = Transition_Limit,
               "A window spanning the generated transition and primitive retains the transition motor ceiling");
         end;
      end if;
   end Test_Generated_Transition_Motor_Projection;

   procedure Test_Corner_Transition_Travel_Bounds (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block                                     : constant Block_Access := new Execution_Block (3);
      Workspace                                 : constant Workspace_Access :=
        new Planning_Workspace (Corners_Index'Last);
      Motor_Map                                 : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Deviation                                 : constant Axial_Deviation_Limits := [others => 100.0 * mm];
      Full_Incoming_Trim, Bounded_Incoming_Trim : Length;
      Full_Outgoing_Trim, Bounded_Outgoing_Trim : Length;

      function Incoming_Trim return Length;
      function Outgoing_Trim return Length;
      procedure Run_Case (Lower_X, Upper_Y : Length);

      function Incoming_Trim return Length is
      begin
         return Point_Distance (Block.Corners (2), Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm));
      end Incoming_Trim;

      function Outgoing_Trim return Length is
         Transition_Length : constant Length := Arc_Length (Block.Corner_Transitions (2));
      begin
         return
           Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), Transition_Length), Block.Corners (2));
      end Outgoing_Trim;

      procedure Run_Case (Lower_X, Upper_Y : Length) is
      begin
         Reset_Early_Limiter_Block (Block.all);
         Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
         Block.Params.Bounds.Lower_X := Lower_X;
         Block.Params.Bounds.Upper_Y := Upper_Y;
         Block.Params.Cornering :=
           (Kind            => Circular,
            Circular_Params =>
              (Axial_Deviation_Maxes => Deviation, Corner_Miss_Distance_Max => 100.0 * mm, Radius_Max => 10.0 * mm));
         --  Long enough that the 10 mm trim which Radius_Max asks for keeps to the trim's share of each line.
         Block.Corners (1) := [X_Axis => -50.0 * mm, others => 0.0 * mm];
         Block.Corners (2) := [others => 0.0 * mm];
         Block.Corners (3) := [Y_Axis => 50.0 * mm, others => 0.0 * mm];
         Block.Primitives := [others => Make_Line_Primitive];
         Normalize_And_Blend (Block.all, Motor_Map, Workspace);
      end Run_Case;
   begin
      T.Register;

      Run_Case (Lower_X => -100.0 * mm, Upper_Y => 100.0 * mm);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition,
         "Wide travel bounds retain a circular transition");
      Full_Incoming_Trim := Incoming_Trim;
      Full_Outgoing_Trim := Outgoing_Trim;
      T.Assert
        (Full_Incoming_Trim > 9.0 * mm and then Full_Outgoing_Trim > 9.0 * mm,
         "Wide travel bounds retain the full requested transition");

      Run_Case (Lower_X => -5.0 * mm, Upper_Y => 100.0 * mm);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition,
         "A finite incoming bound violation is repaired instead of immediately hard-stopping");
      Bounded_Incoming_Trim := Incoming_Trim;
      T.Assert
        (Bounded_Incoming_Trim > 0.0 * mm and then Bounded_Incoming_Trim < Full_Incoming_Trim - 0.5 * mm,
         "The incoming travel bound shrinks the generated transition");

      Run_Case (Lower_X => -100.0 * mm, Upper_Y => 5.0 * mm);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition,
         "A finite outgoing bound violation is repaired instead of immediately hard-stopping");
      Bounded_Outgoing_Trim := Outgoing_Trim;
      T.Assert
        (Bounded_Outgoing_Trim > 0.0 * mm and then Bounded_Outgoing_Trim < Full_Outgoing_Trim - 0.5 * mm,
         "The outgoing travel bound shrinks the generated transition");

      Run_Case (Lower_X => 0.0 * mm, Upper_Y => 100.0 * mm);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Hard_Stop_Transition
         and then Policy (Block.Corner_Transitions (2)) = Hard_Stop,
         "An unrepairable enabled-side envelope fails closed");
      T.Assert
        (Bounds_Are_Zero (Workspace.Corner_Derivative_Bounds (2)),
         "Fail-closed travel-bound rejection clears transition workspace state");

      Run_Case (Lower_X => -100.0 * mm, Upper_Y => 100.0 * mm);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (2)) = Circular_Transition
         and then Incoming_Trim > 9.0 * mm
         and then Outgoing_Trim > 9.0 * mm,
         "A later valid run replaces the stale hard stop with the requested family");
   end Test_Corner_Transition_Travel_Bounds;

   procedure Test_Helix_Travel_Bounds_Are_Transactional (T : in out Trendy_Test.Operation'Class) is
      Params       : Kinematic_Parameters := (others => <>);
      Block        : aliased Execution_Block;
      Extra_Data   : Corner_Extra_Data_Vectors.Vector;
      Reset_Called : Boolean;
      Finish       : constant Position := [X_Axis => 1.0 * mm, Y_Axis => 1.0 * mm, others => 0.0 * mm];
      Center       : constant Position := [X_Axis => 1.0 * mm, others => 0.0 * mm];
      Rejected     : Boolean := False;
   begin
      T.Register;

      Params.Bounds := Rectangular_Bounds ([others => -10.0 * mm], [others => 10.0 * mm]);
      Params.Bounds.Upper_X := 1.5 * mm;
      Params.Bounds.Lower_Y := -0.5 * mm;
      Tested_Preprocessor.Setup (Params);

      begin
         Tested_Preprocessor.Enqueue
           ((Kind        => Helix_Move_Kind,
             Dwell_After => 0.0 * s,
             Pos         => Finish,
             Center      => Center,
             Clockwise   => False,
             Feedrate    => 1.0 * mm / s,
             Move_Limits => No_Motion_Limits));
      exception
         when Out_Of_Bounds_Error =>
            Rejected := True;
      end;
      T.Assert (Rejected, "A major helix with legal endpoints but illegal interior extrema is rejected");

      Tested_Preprocessor.Enqueue
        ((Kind        => Helix_Move_Kind,
          Dwell_After => 0.0 * s,
          Pos         => Finish,
          Center      => Center,
          Clockwise   => True,
          Feedrate    => 1.0 * mm / s,
          Move_Limits => No_Motion_Limits));
      Tested_Preprocessor.Enqueue ((Kind => Flush_Kind, Flush_Resetting_Data => Flush_Resetting_Data_Type_Default));
      Tested_Preprocessor.Run (Block'Access, Extra_Data, Initial_Position, Reset_Called);

      T.Assert (not Reset_Called, "Accepted helix produces a normal motion block");
      T.Assert
        (Block.N_Corners = 2 and then Block.Corners (1) = Initial_Position and then Block.Corners (2) = Finish,
         "Rejected helix neither enqueues a corner nor advances the queued start position");
   end Test_Helix_Travel_Bounds_Are_Transactional;

   procedure Test_Line_Primitive_Tangent_Jet_Identities (T : in out Trendy_Test.Operation'Class) is
      Block : aliased Execution_Block (2);
   begin
      T.Register;

      Block.Corners (1) := [X_Axis => -2.0 * mm, Y_Axis => 5.0 * mm, Z_Axis => 1.0 * mm, E_Axis => -3.0 * mm];
      Block.Corners (2) := [X_Axis => 7.0 * mm, Y_Axis => -4.0 * mm, Z_Axis => 6.0 * mm, E_Axis => 2.0 * mm];
      Block.Primitives (2) := Make_Line_Primitive;

      for Sample_Index in Sample_Fractions'Range loop
         declare
            Jet         : constant Endpoint_Tangent_Jet :=
              Primitive_Derivative_Jets_At_Distance
                (Block'Access, 2, Sample_Fractions (Sample_Index) * Primitive_Length (Block'Access, 2));
            Sample_Name : constant String := "line sample" & Sample_Index'Image;
         begin
            Check_Unit_Tangent_Identities (Jet, Sample_Name, T);

            for Axis in Axis_Name loop
               T.Assert (Jet.Tangent_Derivative_1 (Axis) = 0.0 / mm, Sample_Name & " T' should be zero");
               T.Assert (Jet.Tangent_Derivative_2 (Axis) = 0.0 / mm**2, Sample_Name & " T'' should be zero");
               T.Assert (Jet.Tangent_Derivative_3 (Axis) = 0.0 / mm**3, Sample_Name & " T''' should be zero");
            end loop;
         end;
      end loop;
   end Test_Line_Primitive_Tangent_Jet_Identities;

   procedure Test_Per_Axis_Deviation_Corridor (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
      Limits    : constant Axial_Deviation_Limits :=
        [X_Axis => 0.12 * mm, Y_Axis => 0.50 * mm, Z_Axis => 0.0 * mm, E_Axis => 0.0 * mm];
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block.all);
      Block.Params.Cornering :=
        (Kind                 => Stereographic,
         Stereographic_Params =>
           (Axial_Deviation_Maxes    => Limits,
            Corner_Miss_Distance_Max => 100.0 * mm,
            Shape_Bias               => 1.0,
            Circularity              => 0.0));
      Motor_Map (X_Axis, Motor_Name'First) := 1.0 / mm;
      Block.Corners (1) := [X_Axis => -20.0 * mm, others => 0.0 * mm];
      Block.Corners (2) := [others => 0.0 * mm];
      Block.Corners (3) := [Y_Axis => 20.0 * mm, others => 0.0 * mm];
      for I in Block.Primitives'Range loop
         Block.Primitives (I) := Make_Line_Primitive;
         Block.Corner_Dwell_Times (I) := 0.0 * s;
      end loop;

      Normalize_And_Blend (Block.all, Motor_Map, Workspace);

      declare
         Curve_Length  : constant Length := Arc_Length (Block.Corner_Transitions (2));
         Curve_Start   : constant Position := Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm);
         Curve_Finish  : constant Position := Point_At_Distance (Block.Corner_Transitions (2), Curve_Length);
         Incoming_Trim : constant Length := Point_Distance (Block.Corners (2), Curve_Start);
         Outgoing_Trim : constant Length := Point_Distance (Curve_Finish, Block.Corners (2));
      begin
         T.Assert (Curve_Length > 0.0 * mm, "Per-axis corridor should retain a nonzero blend");
         T.Assert (Outgoing_Trim > Incoming_Trim, "Positive shape bias should retain a longer outgoing trim");
         T.Assert (Outgoing_Trim <= 20.0 * Incoming_Trim, "Allocated trim ratio obeys the 20:1 cap");

         if Curve_Length > 0.0 * mm then
            for I in 0 .. 128 loop
               declare
                  Point                : constant Position :=
                    Point_At_Distance (Block.Corner_Transitions (2), Curve_Length * Dimensionless (I) / 128.0);
                  In_Incoming_Corridor : constant Boolean := Point (Y_Axis) <= Limits (Y_Axis) + 2.0E-3 * mm;
                  In_Outgoing_Corridor : constant Boolean := -Point (X_Axis) <= Limits (X_Axis) + 2.0E-3 * mm;
               begin
                  T.Assert
                    (Point (X_Axis) <= 2.0E-3 * mm and then Point (Y_Axis) >= -2.0E-3 * mm,
                     "Default no-bulge blend stays inside the line-corner quadrant");
                  T.Assert
                    (In_Incoming_Corridor or else In_Outgoing_Corridor,
                     "Every sample lies in the union of the per-axis line corridors");
                  T.Assert
                    (Point (Z_Axis) = 0.0 * mm and then Point (E_Axis) = 0.0 * mm,
                     "Zero limits on structurally unused axes remain exact");
               end;
            end loop;
         end if;
      end;

      Block.Corner_Dwell_Times (2) := 1.0 * s;
      Normalize_And_Blend (Block.all, Motor_Map, Workspace);
      declare
         Curve_Length : constant Length := Arc_Length (Block.Corner_Transitions (2));
         Curve_Start  : constant Position := Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm);
         Curve_Finish : constant Position := Point_At_Distance (Block.Corner_Transitions (2), Curve_Length);
      begin
         T.Assert (Curve_Length = 0.0 * mm, "Dwell should replace the blend with a hard anchor");
         T.Assert
           (Curve_Start = Block.Corners (2) and then Curve_Finish = Block.Corners (2),
            "Hard-anchor evaluator endpoints should equal the original corner");
      end;

      Block.Corner_Dwell_Times (2) := 0.0 * s;
      Normalize_And_Blend (Block.all, Motor_Map, Workspace);
      T.Assert
        (Arc_Length (Block.Corner_Transitions (2)) > 0.0 * mm,
         "A later blend should not reuse stale hard-anchor workspace state");
   end Test_Per_Axis_Deviation_Corridor;

   procedure Test_Corner_Trims_Keep_To_Their_Share (T : in out Trendy_Test.Operation'Class) is
      --  A shallow corner between lines asks for a long trim. On a short line shared with a sharper corner it took
      --  most of the line and left the sharper corner a small, slow blend: a 45 degree corner 1.7 mm after a 25
      --  degree one was passed at about 39 mm/s instead of 62 mm/s. No trim takes more than 49% of its segment, so
      --  that corner now blends about as it does after a straight line.
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Shared    : constant Length := 1.7 * mm;

      function Sharp_Corner_Speed (Shallow_Degrees : Dimensionless) return Velocity;
      --  The speed at a 45 degree corner Shared after a corner of Shallow_Degrees, between long lines.

      function Sharp_Corner_Speed (Shallow_Degrees : Dimensionless) return Velocity is
         Block   : aliased Execution_Block (4);
         Shallow : constant Angle := Shallow_Degrees * Ada.Numerics.Pi / 180.0;
         Sharp   : constant Angle := Shallow + 45.0 * Ada.Numerics.Pi / 180.0;
      begin
         Reset_Early_Limiter_Block (Block);
         Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
         Block.Params.Cornering :=
           (Kind                 => Stereographic,
            Stereographic_Params =>
              (Axial_Deviation_Maxes    => [others => 1.0 * mm],
               Corner_Miss_Distance_Max => 0.1 * mm,
               Shape_Bias               => 0.0,
               Circularity              => 0.0));
         Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
         Block.Corners :=
           [[X_Axis => -50.0 * mm, others => 0.0 * mm],
            [others => 0.0 * mm],
            [X_Axis => Shared * Dimensionless_Math.Cos (Shallow),
             Y_Axis => Shared * Dimensionless_Math.Sin (Shallow),
             others => 0.0 * mm],
            [X_Axis => Shared * Dimensionless_Math.Cos (Shallow) + 50.0 * mm * Dimensionless_Math.Cos (Sharp),
             Y_Axis => Shared * Dimensionless_Math.Sin (Shallow) + 50.0 * mm * Dimensionless_Math.Sin (Sharp),
             others => 0.0 * mm]];
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         for I in Block.Primitives'Range loop
            declare
               Segment  : constant Length := Primitive_Length (Block'Access, I);
               End_Trim : constant Length :=
                 Segment - Block.Primitive_Start_Distances (I) - Block.Primitive_Distances (I);
            begin
               T.Assert
                 (Block.Primitive_Start_Distances (I) <= 0.49 * Segment * (1.0 + 1.0E-9)
                  and then End_Trim <= 0.49 * Segment * (1.0 + 1.0E-9),
                  "Each trim keeps to 49% of segment" & I'Image);
            end;
         end loop;
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Kinematics (Block, Motor_Map, Workspace);
         return Block.Corner_Velocity_Limits (3);
      end Sharp_Corner_Speed;
   begin
      T.Register;

      declare
         Alone     : constant Velocity := Sharp_Corner_Speed (0.0);
         Contested : constant Velocity := Sharp_Corner_Speed (25.0);
      begin
         T.Assert (Alone > 30.0 * mm / s, "The 45 degree corner blends after a straight line; speed" & Alone'Image);
         T.Assert
           (Contested >= 0.97 * Alone,
            "A shallow corner before it leaves the 45 degree corner its own share of the line; speed"
            & Contested'Image
            & " against"
            & Alone'Image);
      end;
   end Test_Corner_Trims_Keep_To_Their_Share;

   procedure Test_Retained_Blends_Respect_Limits (T : in out Trendy_Test.Operation'Class) is
      --  The blender proves its limits from a few samples of each curve and certified derivative bounds. Check what
      --  it retains against a dense sampling which assumes neither: every dense point of a retained blend has to
      --  lie within the limits of the path which the blend replaces.
      type Workspace_Access is access Planning_Workspace;

      Dense_Samples   : constant := 256;
      Section_Samples : constant := 96;
      Cases           : constant := 360;

      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (3);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      State     : Long_Long_Integer := 20_261_111;
      Blended   : Natural := 0;
      Curved    : Natural := 0;

      type Section_Points is array (0 .. Section_Samples) of Position;

      function Random return Dimensionless;
      --  A deterministic value in [0, 1).

      function Random return Dimensionless is
      begin
         State := (State * 1_103_515_245 + 12_345) mod 2_147_483_648;
         return Dimensionless (State) / 2_147_483_648.0;
      end Random;

      function Between (Low, High : Dimensionless) return Dimensionless
      is (Low + (High - Low) * Random);

      function Planar (X, Y, Z : Length) return Position
      is ([X_Axis => X, Y_Axis => Y, Z_Axis => Z, E_Axis => 0.0 * mm]);

      procedure Place_Primitive
        (Finishing_Corner             : Finishing_Corners_Index;
         Corner_X, Corner_Y, Corner_Z : Length;
         Heading                      : Angle;
         Leaving                      : Boolean;
         Is_Arc                       : Boolean;
         Rise                         : Length);
      --  Set the far corner and the primitive of one side of the middle corner, which the primitive meets with
      --  the given heading.

      procedure Place_Primitive
        (Finishing_Corner             : Finishing_Corners_Index;
         Corner_X, Corner_Y, Corner_Z : Length;
         Heading                      : Angle;
         Leaving                      : Boolean;
         Is_Arc                       : Boolean;
         Rise                         : Length)
      is
         Far       : constant Corners_Index := (if Leaving then Finishing_Corner else Finishing_Corner - 1);
         Direction : constant Dimensionless := (if Leaving then 1.0 else -1.0);
      begin
         if Is_Arc then
            declare
               Radius   : constant Length := Between (0.8, 30.0) * mm;
               Side     : constant Dimensionless := (if Random < 0.5 then 1.0 else -1.0);
               Sweep    : constant Angle := Between (0.2, 1.4);
               Centre_X : constant Length := Corner_X - Side * Radius * Dimensionless_Math.Sin (Heading);
               Centre_Y : constant Length := Corner_Y + Side * Radius * Dimensionless_Math.Cos (Heading);
               Turn     : constant Angle := Direction * Side * Sweep;
               Offset_X : constant Length := Corner_X - Centre_X;
               Offset_Y : constant Length := Corner_Y - Centre_Y;
            begin
               Block.Corners (Far) :=
                 Planar
                   (Centre_X + Offset_X * Dimensionless_Math.Cos (Turn) - Offset_Y * Dimensionless_Math.Sin (Turn),
                    Centre_Y + Offset_X * Dimensionless_Math.Sin (Turn) + Offset_Y * Dimensionless_Math.Cos (Turn),
                    Corner_Z + Direction * Rise);
               Block.Primitives (Finishing_Corner) :=
                 Make_Helix_Primitive
                   (Block.Corners (Finishing_Corner - 1),
                    Block.Corners (Finishing_Corner),
                    Planar (Centre_X, Centre_Y, 0.0 * mm),
                    Clockwise => Side < 0.0);
            end;
         else
            declare
               Run : constant Length := Direction * Between (0.3, 15.0) * mm;
            begin
               Block.Corners (Far) :=
                 Planar
                   (Corner_X + Run * Dimensionless_Math.Cos (Heading),
                    Corner_Y + Run * Dimensionless_Math.Sin (Heading),
                    Corner_Z + Direction * Rise);
               Block.Primitives (Finishing_Corner) := Make_Line_Primitive;
            end;
         end if;
      end Place_Primitive;

      function Sample_Section (Finishing_Corner : Finishing_Corners_Index; First, Last : Length) return Section_Points
      is ([for Index in Section_Points'Range =>
             Primitive_Point_At_Distance
               (Block'Access,
                Finishing_Corner,
                First + (Last - First) * (Dimensionless (Index) / Dimensionless (Section_Samples)))]);

      function Nearest
        (Point : Position; Section : Section_Points; Finishing_Corner : Finishing_Corners_Index; First, Last : Length)
         return Length;
      --  The distance from Point to the part of a primitive which Section samples: the nearest sample, refined
      --  between its neighbours, where the distance has a single minimum.

      function Nearest
        (Point : Position; Section : Section_Points; Finishing_Corner : Finishing_Corners_Index; First, Last : Length)
         return Length
      is
         Spacing : constant Length := (Last - First) / Dimensionless (Section_Samples);
         Best    : Natural := 0;
         Result  : Length := Length'Last;
         Low     : Length;
         High    : Length;
      begin
         for Index in Section'Range loop
            if Point_Distance (Point, Section (Index)) < Result then
               Result := Point_Distance (Point, Section (Index));
               Best := Index;
            end if;
         end loop;
         Low := First + Spacing * Dimensionless (Natural'Max (Best, 1) - 1);
         High := First + Spacing * Dimensionless (Natural'Min (Best + 1, Section_Samples));
         for Iteration in 1 .. 40 loop
            declare
               Left        : constant Length := Low + (High - Low) / 3.0;
               Right       : constant Length := High - (High - Low) / 3.0;
               Left_Value  : constant Length :=
                 Point_Distance (Point, Primitive_Point_At_Distance (Block'Access, Finishing_Corner, Left));
               Right_Value : constant Length :=
                 Point_Distance (Point, Primitive_Point_At_Distance (Block'Access, Finishing_Corner, Right));
            begin
               Result := Length'Min (Result, Length'Min (Left_Value, Right_Value));
               if Left_Value <= Right_Value then
                  High := Right;
               else
                  Low := Left;
               end if;
            end;
         end loop;
         return Result;
      end Nearest;

      function Within_Line (Point, First, Last : Position; Limits : Axial_Deviation_Limits) return Boolean;
      --  Whether some point of the segment is within Limits of Point on every axis, less a rounding allowance.

      function Within_Line (Point, First, Last : Position; Limits : Axial_Deviation_Limits) return Boolean is
         Slack   : constant Length := 1.0E-9 * mm;
         Q_Lower : Dimensionless := 0.0;
         Q_Upper : Dimensionless := 1.0;
      begin
         for Axis in Axis_Name when Axis /= E_Axis loop
            declare
               Offset : constant Length := Point (Axis) - First (Axis);
               Run    : constant Length := Last (Axis) - First (Axis);
               Budget : constant Length := Limits (Axis) + Slack;
            begin
               if Run = 0.0 * mm then
                  if abs Offset > Budget then
                     return False;
                  end if;
               else
                  Q_Lower :=
                    Dimensionless'Max (Q_Lower, Dimensionless'Min ((Offset - Budget) / Run, (Offset + Budget) / Run));
                  Q_Upper :=
                    Dimensionless'Min (Q_Upper, Dimensionless'Max ((Offset - Budget) / Run, (Offset + Budget) / Run));
               end if;
            end;
         end loop;
         return Q_Lower <= Q_Upper + 1.0E-12;
      end Within_Line;
   begin
      T.Register;

      for Case_Number in 1 .. Cases loop
         declare
            Incoming_Arc : constant Boolean := Case_Number mod 3 = 0;
            Outgoing_Arc : constant Boolean := Case_Number mod 4 >= 2 and then Case_Number mod 3 /= 1;
            Rising       : constant Boolean := Case_Number mod 5 = 0;
            Uniform      : constant Length := Between (0.01, 0.2) * mm;
            Limits       : constant Axial_Deviation_Limits :=
              (if Incoming_Arc or else Outgoing_Arc or else Case_Number mod 2 = 0
               then [E_Axis => 0.0 * mm, others => Uniform]
               else
                 [X_Axis => Between (0.01, 0.2) * mm,
                  Y_Axis => Between (0.01, 0.2) * mm,
                  Z_Axis => Between (0.01, 0.2) * mm,
                  E_Axis => 0.0 * mm]);
            Miss         : constant Length := Between (0.01, 0.3) * mm;
            Corner_X     : constant Length := Between (-40.0, 40.0) * mm;
            Corner_Y     : constant Length := Between (-40.0, 40.0) * mm;
            Corner_Z     : constant Length := Between (0.0, 10.0) * mm;
            Heading      : constant Angle := Between (0.0, 2.0 * Ada.Numerics.Pi);
            Turn         : constant Angle := (if Random < 0.5 then 1.0 else -1.0) * Between (0.04, 2.9);
            Name         : constant String := "Case" & Case_Number'Image;
         begin
            Reset_Early_Limiter_Block (Block);
            Block.Params.Bounds := Rectangular_Bounds ([others => -1.0E3 * mm], [others => 1.0E3 * mm]);
            Block.Params.Cornering :=
              (Kind                 => Stereographic,
               Stereographic_Params =>
                 (Axial_Deviation_Maxes    => Limits,
                  Corner_Miss_Distance_Max => Miss,
                  Shape_Bias               => Dimensionless (Case_Number mod 7 - 3) / 3.0,
                  Circularity              => Dimensionless (Case_Number mod 3) / 2.0));
            Block.Corners (2) := Planar (Corner_X, Corner_Y, Corner_Z);
            Place_Primitive
              (2,
               Corner_X,
               Corner_Y,
               Corner_Z,
               Heading,
               False,
               Incoming_Arc,
               (if Rising then Between (0.05, 3.0) * mm else 0.0 * mm));
            Place_Primitive
              (3,
               Corner_X,
               Corner_Y,
               Corner_Z,
               Heading + Turn,
               True,
               Outgoing_Arc,
               (if Rising then Between (0.05, 3.0) * mm else 0.0 * mm));

            Normalize_And_Blend (Block, Motor_Map, Workspace);

            if Transition_Kind (Block.Corner_Transitions (2)) = Stereographic_Transition then
               declare
                  Curve_Length   : constant Length := Arc_Length (Block.Corner_Transitions (2));
                  Incoming_Start : constant Length :=
                    Block.Primitive_Start_Distances (2) + Block.Primitive_Distances (2);
                  Incoming_End   : constant Length := Primitive_Length (Block'Access, 2);
                  Outgoing_End   : constant Length := Block.Primitive_Start_Distances (3);
                  Line_Line      : constant Boolean :=
                    Block.Primitives (2).Kind = Line_Primitive_Kind
                    and then Block.Primitives (3).Kind = Line_Primitive_Kind;
                  Incoming       : constant Section_Points := Sample_Section (2, Incoming_Start, Incoming_End);
                  Outgoing       : constant Section_Points := Sample_Section (3, 0.0 * mm, Outgoing_End);
                  Slack          : constant Length := 1.0E-7 * mm;
                  Tightest       : constant Length :=
                    Length'Min (Limits (X_Axis), Length'Min (Limits (Y_Axis), Limits (Z_Axis)));
                  Worst          : Length := 0.0 * mm;
                  Closest        : Length := Length'Last;
                  All_Within     : Boolean := True;
               begin
                  Blended := Blended + 1;
                  if not Line_Line then
                     Curved := Curved + 1;
                  end if;
                  T.Assert
                    (Point_Distance (Point_At_Distance (Block.Corner_Transitions (2), 0.0 * mm), Incoming (0))
                     < 1.0E-9 * mm
                     and then
                       Point_Distance
                         (Point_At_Distance (Block.Corner_Transitions (2), Curve_Length), Outgoing (Section_Samples))
                       < 1.0E-9 * mm,
                     Name & " joins both trimmed primitives");
                  for Index in 0 .. Dense_Samples loop
                     declare
                        Point : constant Position :=
                          Point_At_Distance
                            (Block.Corner_Transitions (2),
                             Curve_Length * (Dimensionless (Index) / Dimensionless (Dense_Samples)));
                     begin
                        Closest := Length'Min (Closest, Point_Distance (Point, Block.Corners (2)));
                        if Line_Line then
                           All_Within :=
                             All_Within
                             and then
                               (Within_Line (Point, Incoming (0), Block.Corners (2), Limits)
                                or else Within_Line (Point, Block.Corners (2), Outgoing (Section_Samples), Limits));
                        else
                           Worst :=
                             Length'Max
                               (Worst,
                                Length'Min
                                  (Nearest (Point, Incoming, 2, Incoming_Start, Incoming_End),
                                   Nearest (Point, Outgoing, 3, 0.0 * mm, Outgoing_End)));
                        end if;
                     end;
                  end loop;
                  T.Assert (All_Within, Name & " stays within the axial limits of its two lines");
                  T.Assert
                    (Worst <= Tightest + Slack,
                     Name & " stays within" & Tightest'Image & " of its primitives:" & Worst'Image);
                  T.Assert (Closest <= Miss + 1.0E-9 * mm, Name & " passes within the miss distance of its corner");
               end;
            end if;
         end;
      end loop;

      T.Assert (Blended > Cases / 2, "Most corners retain a blend:" & Blended'Image);
      T.Assert (Curved > Cases / 6, "Many corners with a helix retain a blend:" & Curved'Image);
   end Test_Retained_Blends_Respect_Limits;

   procedure Test_Accepted_Corner_Survives_Growth (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace     : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block         : aliased Execution_Block (13);
      Motor_Map     : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
      --  A short stretch of the deterministic helix benchmark. Corners 7 and 8 share a short arc, and corner 8 can
      --  not be constructed at its first allocation. While the arc was shared in proportion to the trims asked for,
      --  repairing corner 8 enlarged corner 7's allocation beyond what construction could certify. Each trim now
      --  keeps to its own share of the arc, so the repair leaves corner 7 as it was accepted.
      Block.Corners :=
        [[X_Axis => 90.75109123994166 * mm,
          Y_Axis => 152.76632871437857 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 91.3671047694392 * mm,
          Y_Axis => 157.5930408028284 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 101.74914437878007 * mm,
          Y_Axis => 172.00017262942018 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 97.8947332559961 * mm,
          Y_Axis => 181.7611802328107 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 111.9625078380535 * mm,
          Y_Axis => 176.982169894851 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 127.4843828823143 * mm,
          Y_Axis => 191.76429872531133 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 144.70002777715357 * mm,
          Y_Axis => 204.87686067242726 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 144.8698666480126 * mm,
          Y_Axis => 205.150937138466 * mm,
          Z_Axis => 26.10000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 143.73812867363398 * mm,
          Y_Axis => 227.9615582103588 * mm,
          Z_Axis => 26.40000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 148.07730009964277 * mm,
          Y_Axis => 220.88220999213166 * mm,
          Z_Axis => 26.40000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 148.60406010270003 * mm,
          Y_Axis => 215.7571832793062 * mm,
          Z_Axis => 26.40000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 148.4387867560857 * mm,
          Y_Axis => 215.18331522659088 * mm,
          Z_Axis => 26.40000000000004 * mm,
          E_Axis => 0.0 * mm],
         [X_Axis => 147.68902113753043 * mm,
          Y_Axis => 214.03513126984723 * mm,
          Z_Axis => 26.40000000000004 * mm,
          E_Axis => 0.0 * mm]];
      Block.Primitives (3) :=
        Make_Helix_Primitive
          (Block.Corners (2),
           Block.Corners (3),
           [X_Axis => 110.81125660269159 * mm, Y_Axis => 154.5255421448418 * mm, others => 0.0 * mm],
           True);
      Block.Primitives (4) :=
        Make_Helix_Primitive
          (Block.Corners (3),
           Block.Corners (4),
           [X_Axis => 67.04767279700714 * mm, Y_Axis => 163.93882650917112 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (5) :=
        Make_Helix_Primitive
          (Block.Corners (4),
           Block.Corners (5),
           [X_Axis => 115.61740712696698 * mm, Y_Axis => 210.83581293521786 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (6) :=
        Make_Helix_Primitive
          (Block.Corners (5),
           Block.Corners (6),
           [X_Axis => 132.96472852558364 * mm, Y_Axis => 170.4693139021159 * mm, others => 0.0 * mm],
           True);
      Block.Primitives (7) :=
        Make_Helix_Primitive
          (Block.Corners (6),
           Block.Corners (7),
           [X_Axis => 121.65112090706731 * mm, Y_Axis => 217.28045819703766 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (8) :=
        Make_Helix_Primitive
          (Block.Corners (7),
           Block.Corners (8),
           [X_Axis => 145.9577830834799 * mm, Y_Axis => 204.28711954020216 * mm, others => 0.0 * mm],
           True);
      Block.Primitives (9) :=
        Make_Helix_Primitive
          (Block.Corners (8),
           Block.Corners (9),
           [X_Axis => 131.8283293585569 * mm, Y_Axis => 215.93727340234295 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (10) :=
        Make_Helix_Primitive
          (Block.Corners (9),
           Block.Corners (10),
           [X_Axis => 152.88075092103156 * mm, Y_Axis => 228.69589350858746 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (11) :=
        Make_Helix_Primitive
          (Block.Corners (10),
           Block.Corners (11),
           [X_Axis => 182.30542148428455 * mm, Y_Axis => 221.81065742037876 * mm, others => 0.0 * mm],
           False);
      Block.Primitives (12) :=
        Make_Helix_Primitive
          (Block.Corners (11),
           Block.Corners (12),
           [X_Axis => 147.59919079024516 * mm, Y_Axis => 215.73585120431645 * mm, others => 0.0 * mm],
           True);
      Block.Primitives (13) :=
        Make_Helix_Primitive
          (Block.Corners (12),
           Block.Corners (13),
           [X_Axis => 147.22911393802448 * mm, Y_Axis => 215.154342210754 * mm, others => 0.0 * mm],
           True);
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      T.Assert
        (Transition_Kind (Block.Corner_Transitions (7)) = Stereographic_Transition,
         "An accepted corner survives its neighbour's repairs");
      T.Assert
        (Block.Primitive_Start_Distances (8) <= 0.49 * Primitive_Length (Block'Access, 8) * (1.0 + 1.0E-9),
         "Corner 7's outgoing trim keeps to its share of the arc");
      T.Assert
        (Primitive_Length (Block'Access, 7) - Block.Primitive_Start_Distances (7) - Block.Primitive_Distances (7)
         <= 0.49 * Primitive_Length (Block'Access, 7) * (1.0 + 1.0E-9),
         "Corner 7's incoming trim keeps to its share of its segment");
      for I in Block.Primitives'Range loop
         T.Assert (Block.Primitive_Distances (I) >= 0.0 * mm, "Saved trims fit the shared primitive");
         declare
            Incoming_End   : constant Position :=
              Point_At_Distance (Block.Corner_Transitions (I - 1), Arc_Length (Block.Corner_Transitions (I - 1)));
            Outgoing_Start : constant Position := Point_At_Distance (Block.Corner_Transitions (I), 0.0 * mm);
         begin
            T.Assert
              (Point_Distance
                 (Incoming_End, Primitive_Point_At_Distance (Block'Access, I, Block.Primitive_Start_Distances (I)))
               < 1.0E-8 * mm,
               "Saved outgoing trim matches the retained evaluator");
            T.Assert
              (Point_Distance
                 (Outgoing_Start,
                  Primitive_Point_At_Distance
                    (Block'Access, I, Block.Primitive_Start_Distances (I) + Block.Primitive_Distances (I)))
               < 1.0E-8 * mm,
               "Saved incoming trim matches the retained evaluator");
         end;
      end loop;
   end Test_Accepted_Corner_Survives_Growth;

   procedure Test_Stereographic_Curved_Corners (T : in out Trendy_Test.Operation'Class) is
      type Block_Access is access Execution_Block;
      type Workspace_Access is access Planning_Workspace;

      Block     : constant Block_Access := new Execution_Block (3);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Radius    : constant Length := 20.0 * mm;

      procedure Assert_Blends (Name : String; Zero_Z_Limit : Boolean := False; Deviation : Length := 0.1 * mm);

      procedure Assert_Blends (Name : String; Zero_Z_Limit : Boolean := False; Deviation : Length := 0.1 * mm) is
      begin
         Block.Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);
         Block.Params.Cornering :=
           (Kind                 => Stereographic,
            Stereographic_Params =>
              (Axial_Deviation_Maxes    =>
                 [E_Axis => 0.0 * mm, Z_Axis => (if Zero_Z_Limit then 0.0 * mm else Deviation), others => Deviation],
               Corner_Miss_Distance_Max => Deviation,
               Shape_Bias               => 0.0,
               Circularity              => 0.0));
         Normalize_And_Blend (Block.all, Motor_Map, Workspace);
         T.Assert
           (Transition_Kind (Block.Corner_Transitions (2)) = Stereographic_Transition,
            Name & " blends instead of stopping: " & Transition_Kind (Block.Corner_Transitions (2))'Image);
      end Assert_Blends;
   begin
      T.Register;

      --  Matching tangents with a curvature jump: the first width estimate must come from the jump, not from the
      --  whole adjacent segment.
      Reset_Early_Limiter_Block (Block.all);
      Block.Corners (1) := [X_Axis => -Radius, others => 0.0 * mm];
      Block.Corners (3) := [X_Axis => Radius, Y_Axis => Radius, others => 0.0 * mm];
      Block.Primitives (3) :=
        Make_Helix_Primitive
          (Block.Corners (2), Block.Corners (3), [Y_Axis => Radius, others => 0.0 * mm], Clockwise => False);
      Assert_Blends ("A line running into a tangent arc");
      Assert_Blends ("A line into a flat arc with zero Z deviation", Zero_Z_Limit => True);
      for Sample in 0 .. 64 loop
         T.Assert
           (Point_At_Parameter (Block.Corner_Transitions (2), Dimensionless (Sample) / 64.0) (Z_Axis) = 0.0 * mm,
            "The zero-limit axis remains exactly constant along the blend");
      end loop;

      --  A rising helix turning onto a rising line: the endpoint tangents and the chord are not coplanar.
      Reset_Early_Limiter_Block (Block.all);
      Block.Corners (1) := [X_Axis => -Radius, Y_Axis => Radius, others => 0.0 * mm];
      Block.Corners (2) := [Z_Axis => 1.0 * mm, others => 0.0 * mm];
      Block.Corners (3) := [Y_Axis => Radius, Z_Axis => 2.0 * mm, others => 0.0 * mm];
      Block.Primitives (2) :=
        Make_Helix_Primitive
          (Block.Corners (1), Block.Corners (2), [Y_Axis => Radius, others => 0.0 * mm], Clockwise => False);
      Assert_Blends ("A rising helix onto a rising line");
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes (Z_Axis) := 0.0 * mm;
      Normalize_And_Blend (Block.all, Motor_Map, Workspace);
      T.Assert
        (Policy (Block.Corner_Transitions (2)) = Hard_Stop,
         "A zero deviation limit still stops a corner with actual Z motion");

      --  An arc curving left into a right turn: its curvature turns the blend out of the endpoint cone, so no-bulge
      --  is impossible and When_Unavoidable has to allow the bulge.
      Reset_Early_Limiter_Block (Block.all);
      Block.Corners (1) := [X_Axis => -Radius, Y_Axis => Radius, others => 0.0 * mm];
      Block.Corners (3) := [X_Axis => Radius, Y_Axis => -Radius, others => 0.0 * mm];
      Block.Primitives (2) :=
        Make_Helix_Primitive
          (Block.Corners (1), Block.Corners (2), [Y_Axis => Radius, others => 0.0 * mm], Clockwise => False);
      Assert_Blends ("An arc curving away from the turn");
      Assert_Blends ("A flat arc into a line with zero Z deviation", Zero_Z_Limit => True);

      --  A left arc joining a right arc of about a quarter of its radius tangentially. The trim ratio which the chord
      --  implies follows the arcs' turning angles, not the equal trims, and its warp's closure is longer than the
      --  path at every width, so this corner used to fail its repairs and stop.
      declare
         Left_Radius  : constant Length := 20.0 * mm;
         Right_Radius : constant Length := 4.5 * mm;
      begin
         Reset_Early_Limiter_Block (Block.all);
         Block.Corners (1) :=
           [X_Axis => -Left_Radius * Dimensionless_Math.Sin (0.5),
            Y_Axis => Left_Radius * (1.0 - Dimensionless_Math.Cos (0.5)),
            others => 0.0 * mm];
         Block.Corners (3) :=
           [X_Axis => Right_Radius * Dimensionless_Math.Sin (1.0),
            Y_Axis => -Right_Radius * (1.0 - Dimensionless_Math.Cos (1.0)),
            others => 0.0 * mm];
         Block.Primitives (2) :=
           Make_Helix_Primitive
             (Block.Corners (1),
              Block.Corners (2),
              [Y_Axis => Left_Radius, others => 0.0 * mm],
              Clockwise => False);
         Block.Primitives (3) :=
           Make_Helix_Primitive
             (Block.Corners (2),
              Block.Corners (3),
              [Y_Axis => -Right_Radius, others => 0.0 * mm],
              Clockwise => True);
         T.Assert
           (Block.Primitives (2).Kind = Helix_Primitive_Kind and then Block.Primitives (3).Kind = Helix_Primitive_Kind,
            "The S-bend is made of two arcs");
         Assert_Blends ("A tangent S-bend between arcs of different radii");
      end;

      --  A sharp turn from a clockwise arc onto a line, from the helix planner benchmark, moved so that the corner is
      --  at the origin. Its blend fails the deviation limit by a few percent at width after width, and the excess
      --  hardly falls as the width does. At the third width the selected warp no longer closes and a fallback warp
      --  blends with the same excess, so the shrink which the excess predicts is again mild. The corner used to stop
      --  after its last repair instead of blending at a narrower width.
      Reset_Early_Limiter_Block (Block.all);
      Block.Corners (1) :=
        [X_Axis => 0.792_149_776_933_769_1 * mm, Y_Axis => -3.442_279_258_891_759 * mm, others => 0.0 * mm];
      Block.Corners (3) :=
        [X_Axis => 0.377_438_901_093_427_15 * mm, Y_Axis => 5.528_551_272_695_282 * mm, others => 0.0 * mm];
      Block.Primitives (2) :=
        Make_Helix_Primitive
          (Block.Corners (1),
           Block.Corners (2),
           [X_Axis => 4.680_138_967_298_234 * mm, Y_Axis => -0.735_275_279_349_906_4 * mm, others => 0.0 * mm],
           Clockwise => True);
      T.Assert (Block.Primitives (2).Kind = Helix_Primitive_Kind, "The corner is entered along an arc");
      Assert_Blends ("A sharp arc-line corner whose fallback blend misses its limit", Deviation => 0.02 * mm);
   end Test_Stereographic_Curved_Corners;

   procedure Test_Homing_Unavoidable_Tail_Includes_Complete_Tail (T : in out Trendy_Test.Operation'Class) is
      Block : aliased Execution_Block (2);
   begin
      T.Register;

      Reset_Early_Limiter_Block (Block);
      Block.Is_Homing_Move := True;
      Block.Feedrate_Profiles (2) := (Accel => [others => 0.0 * s], Coast => 100.0 * ms, Decel => [others => 0.0 * s]);
      Block.Corner_Dwell_Times (2) := 10.0 * ms;

      T.Assert
        (Homing_Unavoidable_Tail_Time (Block'Access) = 15.0 * ms,
         "The unavoidable homing tail includes the required coast and dwell but excludes earlier excess coast");
   end Test_Homing_Unavoidable_Tail_Includes_Complete_Tail;

   procedure Test_Homing_Boundary_Uses_Resolved_Position (T : in out Trendy_Test.Operation'Class) is
      Params            : Kinematic_Parameters := (others => <>);
      Homing_Block      : aliased Execution_Block;
      Following_Block   : aliased Execution_Block;
      Extra_Data        : Corner_Extra_Data_Vectors.Vector;
      Reset_Called      : Boolean;
      Observed_Offset   : Position_Offset;
      Resolved_Position : Position;
      Detector_Hit      : constant Position := [others => 0.0 * mm];
      Tail_Offset       : constant Position_Offset := [X_Axis => 1.0 * mm, others => 0.0 * mm];
      Stopped_Position  : constant Position := Detector_Hit + Tail_Offset;
      Approach_End      : constant Position := [X_Axis => 100.0 * mm, others => 0.0 * mm];
      Following_End     : constant Position := [Y_Axis => 1.0 * mm, others => 0.0 * mm];
      Following_Centre  : constant Position := [others => 0.0 * mm];
   begin
      T.Register;

      Params.Bounds :=
        (Kind    => Circular_Workspace,
         Lower_Z => -10.0 * mm,
         Upper_Z => 10.0 * mm,
         Lower_E => -10.0 * mm,
         Upper_E => 10.0 * mm,
         Radius  => 2.0 * mm);
      Boundary_Preprocessor.Setup (Params);
      Boundary_Preprocessor.Enqueue
        ((Kind        => Move_Kind,
          Dwell_After => 0.0 * s,
          Pos         => Approach_End,
          Feedrate    => 1.0 * mm / s,
          Move_Limits => No_Motion_Limits),
         Ignore_Bounds => True);
      Boundary_Preprocessor.Enqueue
        ((Kind                 => Homing_Flush_Kind,
          Flush_Resetting_Data => Flush_Resetting_Data_Type_Default,
          Settle_Time          => 0.0 * s));
      Boundary_Preprocessor.Run (Homing_Block'Access, Extra_Data, Initial_Position, Reset_Called);

      T.Assert (not Reset_Called and then Homing_Block.Is_Homing_Move, "The boundary produces a homing block");
      Boundary_Preprocessor.Publish_Homing_Tail_Offset (Tail_Offset);
      Boundary_Preprocessor.Wait_For_Homing_Tail_Offset (Observed_Offset, Reset_Called);
      T.Assert
        (not Reset_Called and then Observed_Offset = Tail_Offset,
         "The homing module receives the planner's retained-tail displacement");

      Boundary_Preprocessor.Resolve_Homing_Position (Stopped_Position);
      Boundary_Preprocessor.Wait_For_Resolved_Homing_Position (Resolved_Position, Reset_Called);
      T.Assert
        (not Reset_Called and then Resolved_Position = Stopped_Position,
         "The planner receives the stopped position resolved by the homing module");

      Boundary_Preprocessor.Enqueue
        ((Kind        => Helix_Move_Kind,
          Dwell_After => 0.0 * s,
          Pos         => Following_End,
          Center      => Following_Centre,
          Clockwise   => False,
          Feedrate    => 1.0 * mm / s,
          Move_Limits => No_Motion_Limits));
      Boundary_Preprocessor.Enqueue ((Kind => Flush_Kind, Flush_Resetting_Data => Flush_Resetting_Data_Type_Default));
      Boundary_Preprocessor.Run (Following_Block'Access, Extra_Data, Stopped_Position, Reset_Called);
      T.Assert
        (not Reset_Called
         and then Following_Block.Corners (1) = Stopped_Position
         and then Following_Block.Corners (2) = Following_End,
         "Following preprocessing and helix validation use the resolved stopped position");
   end Test_Homing_Boundary_Uses_Resolved_Position;

   procedure Test_Extrusion_Density_Rounding (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
   begin
      T.Register;
      for Direction in -1 .. 1 when Direction /= 0 loop
         Reset_Early_Limiter_Block (Block);
         Block.Params.Extrusion_Normalization := Fixed_Normalization (0.000_1 * mm);
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 1.0 * mm, E_Axis => 0.050_03 * mm, others => 0.0 * mm],
            [X_Axis => 3.0 * mm, E_Axis => 0.149_98 * mm, others => 0.0 * mm],
            [X_Axis => 4.0 * mm, E_Axis => 0.2 * mm, others => 0.0 * mm]];
         for P of Block.Corners loop
            P (E_Axis) := P (E_Axis) * Dimensionless (Direction);
         end loop;
         declare
            Original : constant Block_Plain_Corners := Block.Corners;
         begin
            Tested_Density_Normalizer.Run (Block, Workspace);
            T.Assert (Block.Corners = Original, "Normalization leaves the original command coordinates intact");
            for I in Block.Primitives'Range loop
               T.Assert
                 (Block.Extrusion_Densities (I) = Dimensionless (Direction) * 0.05,
                  "Every segment in the run stores exactly the same total-preserving density");
               T.Assert
                 (abs (Block.Extrusion_Densities (I)
                       * Primitive_Length (Block'Access, I)
                       - (Original (I) (E_Axis) - Original (I - 1) (E_Axis)))
                  <= Block.Params.Extrusion_Normalization.E_Resolution,
                  "The actual extrusion adjustment of every segment obeys the local allowance");
            end loop;
            T.Assert
              (Workspace.Unblended_Extrusion_Positions (4) = Original (4) (E_Axis),
               "The entire run preserves its exact commanded endpoint");
            T.Assert
              (abs (Workspace.Unblended_Extrusion_Positions (2) - Dimensionless (Direction) * 0.05 * mm)
               < 1.0E-15 * mm,
               "The interior E reference uses the normalized density");
            Block.Params.Extrusion_Normalization := Fixed_Normalization (0.000_01 * mm);
            Tested_Density_Normalizer.Run (Block, Workspace);
            for I in Block.Primitives'Range loop
               T.Assert
                 (Block.Extrusion_Densities (I)
                  = (Original (I) (E_Axis) - Original (I - 1) (E_Axis)) / Primitive_Length (Block'Access, I),
                  "A tighter allowance retains distinct densities when no pair can be normalized");
            end loop;
            Block.Params.Extrusion_Normalization := No_Normalization;
            Tested_Density_Normalizer.Run (Block, Workspace);
            T.Assert
              (Workspace.Unblended_Extrusion_Positions (1 .. 4)
               = Block_Segment_Lengths'[for P of Original => P (E_Axis)],
               "Zero rounding allowance restores the literal unblended reference");
         end;
      end loop;
      declare
         Empty : aliased Execution_Block (1);
      begin
         Reset_Early_Limiter_Block (Empty);
         Tested_Density_Normalizer.Run (Empty, Workspace);
         T.Assert
           (Workspace.Unblended_Extrusion_Positions (1) = 0.0 * mm, "A block with no segments has no density run");
      end;
   end Test_Extrusion_Density_Rounding;

   procedure Test_Extrusion_Density_Rounding_Boundaries (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
   begin
      T.Register;
      for Scenario in 1 .. 6 loop
         Reset_Early_Limiter_Block (Block);
         Block.Params.Extrusion_Normalization := Fixed_Normalization (0.000_1 * mm);
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 1.0 * mm, E_Axis => 0.050_03 * mm, others => 0.0 * mm],
            [X_Axis => 3.0 * mm, E_Axis => 0.149_98 * mm, others => 0.0 * mm],
            [X_Axis => 4.0 * mm, E_Axis => 0.2 * mm, others => 0.0 * mm]];
         case Scenario is
            when 1      =>
               Block.Corners (3) (E_Axis) := Block.Corners (2) (E_Axis);

            when 2      =>
               Block.Corners (3) (E_Axis) := -0.05 * mm;

            when 3      =>
               Block.Corners (3) (X_Axis) := Block.Corners (2) (X_Axis);

            when 4      =>
               Block.Corner_Dwell_Times (2) := 0.001 * s;

            when 5      =>
               Block.Corners (3) (E_Axis) := 0.07 * mm;

            when 6      =>
               Block.Corners (3) (X_Axis) := 1.001 * mm;

            when others =>
               raise Program_Error;
         end case;
         Tested_Density_Normalizer.Run (Block, Workspace);
         T.Assert
           (Block.Extrusion_Densities (2) = 0.050_03,
            "Travel, reversal, E-only, dwell, compensation and E-dominated boundaries end the preceding run");
         if Scenario /= 4 then
            for I in Block.Primitives'Range loop
               T.Assert
                 (Block.Extrusion_Densities (I)
                  = (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)) / Primitive_Length (Block'Access, I),
                  "A distinct segment retains its original extrusion density");
            end loop;
         end if;
      end loop;
   end Test_Extrusion_Density_Rounding_Boundaries;

   procedure Test_Extrusion_Density_Rounding_Bounds (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Extrusion_Normalization := Fixed_Normalization (0.000_1 * mm);
      Block.Params.Bounds.Lower_E := 0.0 * mm;
      Block.Params.Bounds.Upper_E := 0.1 * mm;
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 1.0 * mm, E_Axis => 0.050_03 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 1.0 * mm, E_Axis => 0.1 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 1.0 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      T.Assert
        ((for all C of Block.Corner_Transitions => Policy (C) = Hard_Stop),
         "A shortened print followed by retraction to the lower bound recovers to the unshortened path");
      T.Assert
        (Block.Extrusion_Densities (2) = 0.05 and then Block.Extrusion_Densities (3) = 0.05,
         "Position-bound recovery retains the exact normalized densities");
      T.Assert
        (Block.Extrusion_Reference_Positions (2) = 0.05 * mm
         and then Block.Extrusion_Reference_Positions (3) = 0.1 * mm
         and then Block.Extrusion_Reference_Positions (4) = 0.0 * mm,
         "The recovery reference remains normalized and exactly respects the E bounds and retraction total");
   end Test_Extrusion_Density_Rounding_Bounds;

   procedure Test_Extrusion_Density_Rounding_Intersection (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Extrusion_Normalization := Fixed_Normalization (0.001 * mm);
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 1.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
         [X_Axis => 2.0 * mm, E_Axis => 2.0015 * mm, others => 0.0 * mm],
         [X_Axis => 3.0 * mm, E_Axis => 3.0045 * mm, others => 0.0 * mm]];
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert
        (Block.Extrusion_Densities (2) = Block.Extrusion_Densities (3)
         and then Block.Extrusion_Densities (3) /= Block.Extrusion_Densities (4),
         "A chain of pairwise-small changes cannot exceed an earlier segment's allowance");
      for I in Block.Primitives'Range loop
         T.Assert
           (abs (Block.Extrusion_Densities (I)
                 * Primitive_Length (Block'Access, I)
                 - (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)))
            <= 0.001 * mm,
            "The intersection enforces the allowance for every segment of the completed run");
      end loop;
      T.Assert
        (Workspace.Unblended_Extrusion_Positions (3) = Block.Corners (3) (E_Axis),
         "Closing a run preserves its extrusion total before starting the next run");
   end Test_Extrusion_Density_Rounding_Intersection;

   procedure Test_Extrusion_Density_Normalization_Allowances (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);

      procedure Prepare (Nudge_E : Length);
      --  Two 10 mm moves at 0.05 mm of E per mm, joined by a 0.001 mm move that extrudes Nudge_E.

      function Shared return Boolean
      is (Block.Extrusion_Densities (2) = Block.Extrusion_Densities (3)
          and then Block.Extrusion_Densities (3) = Block.Extrusion_Densities (4));

      procedure Prepare (Nudge_E : Length) is
      begin
         Reset_Early_Limiter_Block (Block);
         Block.Params.Extrusion_Normalization := (others => <>);
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, E_Axis => 0.5 * mm, others => 0.0 * mm],
            [X_Axis => 10.001 * mm, E_Axis => 0.5 * mm + Nudge_E, others => 0.0 * mm],
            [X_Axis => 20.001 * mm, E_Axis => 1.0 * mm + Nudge_E, others => 0.0 * mm]];
      end Prepare;
   begin
      T.Register;

      Prepare (0.000_08 * mm);
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert
        ((for all I in Block.Primitives'Range => Workspace.Unblended_Length_Spreads (I) = 1.0),
         "A move along one axis can change length by one XYZ resolution");
      T.Assert
        (Shared, "Rounding the short move's ends to the XYZ resolution explains its extrusion at the run's density");
      Block.Params.Extrusion_Normalization.XYZ_Resolution := 0.0 * mm;
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert (not Shared, "The E resolution alone does not explain the short move's extrusion");

      --  An E-dominated move, such as a nudge that primes, is a boundary: its length's rounding is judged at the run's
      --  density, not at its own.
      Prepare (0.1 * mm);
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert
        (Block.Extrusion_Densities (3)
         = (Block.Corners (3) (E_Axis) - Block.Corners (2) (E_Axis)) / Primitive_Length (Block'Access, 3),
         "A short move that extrudes far more than its length explains keeps its own density");

      --  Long moves whose densities differ by a few tenths of a percent, beyond what rounding explains.
      Reset_Early_Limiter_Block (Block);
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 10.0 * mm, E_Axis => 0.5 * mm, others => 0.0 * mm],
         [X_Axis => 20.0 * mm, E_Axis => 1.002 * mm, others => 0.0 * mm],
         [X_Axis => 30.0 * mm, E_Axis => 1.501 * mm, others => 0.0 * mm]];
      Block.Params.Extrusion_Normalization := (others => <>);
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert (Shared, "Differences below the relative allowance are treated as negligible");
      for I in Block.Primitives'Range loop
         T.Assert
           (abs (Block.Extrusion_Densities (I)
                 * Primitive_Length (Block'Access, I)
                 - (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)))
            <= 0.005 * abs (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)),
            "No move's extrusion changes by more than the relative allowance");
      end loop;
      Block.Params.Extrusion_Normalization.Relative_Adjustment_Max := 0.001;
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert (not Shared, "A smaller relative allowance keeps the real differences");
      Block.Params.Extrusion_Normalization := No_Normalization;
      Tested_Density_Normalizer.Run (Block, Workspace);
      T.Assert
        ((for all I in Block.Primitives'Range =>
            Block.Extrusion_Densities (I)
            = (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)) / Primitive_Length (Block'Access, I)),
         "All-zero parameters disable normalization");
   end Test_Extrusion_Density_Normalization_Allowances;

   procedure Test_Extrusion_Density_Rounding_Execution (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := False;
      Block.Params.Extrusion_Normalization := Fixed_Normalization (0.000_1 * mm);
      Block.Params.Extrusion_Cornering := Velocity_Jump (0.0 * mm / s);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
      Block.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 1.0 * mm, E_Axis => 0.050_03 * mm, others => 0.0 * mm],
         [X_Axis => 1.0 * mm, Y_Axis => 2.0 * mm, E_Axis => 0.149_98 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 2.0 * mm, E_Axis => 0.2 * mm, others => 0.0 * mm]];
      Tested_Density_Normalizer.Run (Block, Workspace);
      declare
         Densities : constant Block_Extrusion_Densities := Block.Extrusion_Densities;
         Reference : constant Block_Segment_Lengths := Workspace.Unblended_Extrusion_Positions (1 .. 4);
      begin
         Tested_Corner_Blender.Run (Block, Motor_Map, Workspace);
         for I in Corners_Index range 2 .. 3 loop
            T.Assert
              (Policy (Block.Corner_Transitions (I)) /= Hard_Stop,
               "Exactly shared normalized densities permit blending with zero E velocity-change allowance");
         end loop;
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         for I in Block.Primitives'Range loop
            T.Assert
              (Block.Original_Segment_Feedrates (I) = Block.Original_Segment_Feedrates (2),
               "XYZE feedrate conversion uses the shared density rather than each original E ratio");
         end loop;
         Plan_Kinematics (Block, Motor_Map, Workspace);
         T.Assert
           (Segment_Pos_At_Time (Block'Access, Block.N_Corners, Segment_Time (Block'Access, Block.N_Corners))
            = [Block.Corners (Block.N_Corners) with delta
                 E_Axis => Block.Extrusion_Reference_Positions (Block.N_Corners)],
            "The stopped endpoint is exact and retains the path-length extrusion correction");
         T.Assert
           (Block.Extrusion_Densities = Densities, "Every planning stage retains the exact stored density values");
         --  Exhaust the current timing to exercise the real geometry-recovery path. It must not normalize
         --  again or put the original E coordinates back into the normalized reference.
         Block.Limited_Segment_Feedrates := [others => 0.0 * mm / s];
         Plan_Kinematics (Block, Motor_Map, Workspace);
         T.Assert
           (Block.Extrusion_Densities = Densities,
            "Geometry recovery preserves all density bits rather than redividing commanded E and length");
         T.Assert
           (Block.Extrusion_Reference_Positions = Reference,
            "The stopped fallback retains normalized unshortened E positions");
         T.Assert
           (abs (Segment_Pos_At_Time (Block'Access, 2, Segment_Time (Block'Access, 2)) (E_Axis) - 0.05 * mm)
            < 1.0E-12 * mm,
            "Execution uses the normalized E amount, not the original 0.05003 mm");
         for I in Corners_Index range 2 .. 3 loop
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I))
                    - Segment_Pos_At_Time (Block'Access, I + 1, 0.0 * s))
               < 1.0E-12 * mm,
               "Normalized extrusion remains position-continuous at segment joins");
         end loop;
      end;
   end Test_Extrusion_Density_Rounding_Execution;

   procedure Test_Extrusion_Zero_Allowance_Geometry (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Limits    : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 0.1 * mm];
   begin
      T.Register;
      for Family in Cornering_Kind loop
         Reset_Early_Limiter_Block (Block);
         case Family is
            when Stereographic =>
               Block.Params.Cornering :=
                 (Kind => Stereographic, Stereographic_Params => (Axial_Deviation_Maxes => Limits, others => <>));

            when Circular      =>
               Block.Params.Cornering :=
                 (Kind => Circular, Circular_Params => (Axial_Deviation_Maxes => Limits, others => <>));

            when Biarc         =>
               Block.Params.Cornering :=
                 (Kind => Biarc, Biarc_Params => (Axial_Deviation_Maxes => Limits, others => <>));

            when Sharp_SCV     =>
               Block.Params.Cornering := (Kind => Sharp_SCV, others => <>);
         end case;
         Block.Params.Extrusion_Cornering := Velocity_Jump (0.0 * mm / s);
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
            [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 3.0 * mm, others => 0.0 * mm],
            [X_Axis => 20.0 * mm, Y_Axis => 10.0 * mm, E_Axis => 5.0 * mm, others => 0.0 * mm]];
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         T.Assert
           (Policy (Block.Corner_Transitions (2)) = Hard_Stop,
            "A density change with zero E allowance is an unblended hard stop for every corner family");
         T.Assert
           (Segment_End_Transition_Distance (Block'Access, 2) = 0.0 * mm
            and then Segment_Start_Transition_Distance (Block'Access, 3) = 0.0 * mm,
            "Neither segment retains a curve around the mandatory E stop");
         T.Assert
           (Policy (Block.Corner_Transitions (3)) /= Hard_Stop,
            "An adjacent corner with unchanged density retains its normal corner policy");
         T.Assert
           (Block.Extrusion_Reference_Positions (2) = 1.0 * mm,
            "The untrimmed segment preserves its full commanded extrusion");
         if Family /= Sharp_SCV then
            T.Assert
              (Arc_Length (Block.Corner_Transitions (3)) > 0.0 * mm,
               "An unchanged-density corner still blends with zero E allowance");
            Block.Params.Extrusion_Cornering := Velocity_Jump (1.0 * mm / s);
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            T.Assert
              (Arc_Length (Block.Corner_Transitions (2)) > 0.0 * mm,
               "A positive velocity-jump allowance permits blending despite a zero E deviation entry");
         end if;
      end loop;
   end Test_Extrusion_Zero_Allowance_Geometry;

   procedure Test_Extrusion_Instantaneous_Velocity_Change (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
      Maximum   : constant Velocity := 0.5 * mm / s;
   begin
      T.Register;
      for Scenario in 1 .. 7 loop
         Reset_Early_Limiter_Block (Block);
         Block.Params.Extrusion_Cornering := Velocity_Jump (Maximum);
         Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
         Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
            [X_Axis => 20.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
            [X_Axis => 30.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm]];
         case Scenario is
            when 2      =>
               Block.Corners (3) (E_Axis) := 1.0 * mm;
               Block.Corners (4) (E_Axis) := 3.0 * mm;

            when 3      =>
               Block.Corners (3) := [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm];

            when 4      =>
               Block.Corners (3) := [X_Axis => 10.01 * mm, E_Axis => 7.0 * mm, others => 0.0 * mm];

            when 5      =>
               Block.Params.Axial_Velocity_Maxes (E_Axis) := 0.1 * mm / s;

            when 6      =>
               Motor_Map (E_Axis, Motor_Name'First) := 10000.0 / mm;

            when 7      =>
               Block.Params.Axial_Acceleration_Maxes (E_Axis) := 0.1 * mm / s**2;
               Block.Params.Axial_Jerk_Maxes (E_Axis) := 1.0 * mm / s**3;
               Block.Params.Axial_Snap_Maxes (E_Axis) := 10.0 * mm / s**4;
               Block.Params.Axial_Crackle_Maxes (E_Axis) := 100.0 * mm / s**5;

            when others =>
               null;
         end case;
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Kinematics (Block, Motor_Map, Workspace);
         for Junction in Corners_Index range 2 .. 3 loop
            declare
               Speed  : constant Velocity := Block.Corner_Velocity_Limits (Junction);
               Jump   : constant Velocity :=
                 abs (Block.Extrusion_Densities (Junction + 1) - Block.Extrusion_Densities (Junction)) * Speed;
               At_End : constant Time := Segment_Time (Block'Access, Junction);
               Step   : constant Time := Interpolation_Time / 2.0;
               Before : constant Position := Segment_Pos_At_Time (Block'Access, Junction, At_End - Step);
               After  : constant Position := Segment_Pos_At_Time (Block'Access, Junction + 1, Step);
            begin
               T.Assert
                 (Jump <= Maximum, "The actual E jump obeys its limit for stops, reversals and density changes");
               T.Assert
                 (abs (Segment_Pos_At_Time (Block'Access, Junction, At_End)
                       - Segment_Pos_At_Time (Block'Access, Junction + 1, 0.0 * s))
                  < 1.0E-9 * mm,
                  "E velocity may jump but executed XYZ/E positions remain continuous");
               T.Assert
                 (abs ((After (E_Axis) - Before (E_Axis)) * Motor_Map (E_Axis, Motor_Name'First))
                  <= Maximum_Deltas_Per_Command (Motor_Name'First),
                  "Motor limits hold across an E velocity jump");
               if Scenario in 1 .. 2 then
                  T.Assert (Jump > 0.499 * mm / s, "The instantaneous E limit is reached rather than forcing a stop");
               end if;
            end;
         end loop;
         for I in Block.Primitives'Range loop
            if Scenario /= 3 then
               for Fraction of Sample_Fraction_Array'[0.0, 0.1, 0.5, 0.9, 1.0] loop
                  declare
                     P : constant Position :=
                       Segment_Pos_At_Time (Block'Access, I, Fraction * Segment_Time (Block'Access, I));
                  begin
                     T.Assert
                       (abs (P (E_Axis) - Block.Extrusion_Reference_Positions (I - 1)
                             - Block.Extrusion_Densities (I) * (P (X_Axis) - Block.Corners (I - 1) (X_Axis)))
                        < 1.0E-9 * mm,
                        "Executed E follows XYZ at the commanded density without smoothing error");
                  end;
               end loop;
            end if;
         end loop;
         if Scenario = 3 then
            T.Assert
              (Block.Corner_Velocity_Limits (2) = 0.0 * mm / s
               and then Block.Corner_Velocity_Limits (3) = 0.0 * mm / s,
               "Mixed spatial/E-only junctions retain the required XYZ stops");
            T.Assert (Block.Extrusion_Densities (3) = -1.0, "E-only retraction retains its signed scalar density");
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, 3, Segment_Time (Block'Access, 3)) (E_Axis)
                    - Segment_Pos_At_Time (Block'Access, 3, 0.0 * s) (E_Axis)
                    + 1.0 * mm)
               < 1.0E-10 * mm,
               "The E-only retraction executes its full displacement");
         elsif Scenario in 1 .. 2 then
            Block.Params.Extrusion_Cornering := Velocity_Jump (Maximum / 2.0);
            T.Assert
              (Extrusion_Junction_Ceiling (Block'Access, 2, Block.Corner_Velocity_Limits (2))
               < Block.Corner_Velocity_Limits (2),
               "The junction ceiling lowers a junction whose velocity jump exceeds the configured allowance");
         end if;
         Motor_Map := [others => [others => 0.0 / mm]];
      end loop;
   end Test_Extrusion_Instantaneous_Velocity_Change;

   procedure Prepare_Smooth_Extrusion (Block : out Execution_Block; Deviation : Length);
   --  Smooth_Deviation with E limits tight enough for its transitions to bind, and XYZ limits that do not.

   procedure Prepare_Smooth_Extrusion (Block : out Execution_Block; Deviation : Length) is
   begin
      Reset_Early_Limiter_Block (Block);
      Block.Params.Extrusion_Cornering := (Kind => Smooth_Deviation, others => <>);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
      Block.Params.Axial_Velocity_Maxes (E_Axis) := 10.0 * mm / s;
      Block.Params.Axial_Acceleration_Maxes (E_Axis) := 100.0 * mm / s**2;
      Block.Params.Axial_Jerk_Maxes (E_Axis) := 1_000.0 * mm / s**3;
      Block.Params.Axial_Snap_Maxes (E_Axis) := 10_000.0 * mm / s**4;
      Block.Params.Axial_Crackle_Maxes (E_Axis) := 100_000.0 * mm / s**5;
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [E_Axis => Deviation, others => 0.1 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.1 * mm;
      Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
   end Prepare_Smooth_Extrusion;

   procedure Check_Executed_Extrusion
     (T : in out Trendy_Test.Operation'Class; Block : aliased Execution_Block; Name : String);
   --  Differentiate the executed E position numerically, through every segment boundary inside Block, and check its
   --  velocity, acceleration, jerk and snap against the configured E limits. E is C4 in time when it never steps.

   procedure Check_Executed_Extrusion
     (T : in out Trendy_Test.Operation'Class; Block : aliased Execution_Block; Name : String)
   is
      Step          : constant Time := 1.0E-4 * s;
      Executed_Time : Time := 0.0 * s;

      function E_At (At_Time : Time) return Length;

      function E_At (At_Time : Time) return Length is
         Remaining : Time := At_Time;
      begin
         for I in Block.Primitives'Range loop
            if Remaining <= Segment_Time (Block'Access, I) or else I = Block.N_Corners then
               return
                 Segment_Pos_At_Time
                   (Block'Access, I, Time'Max (0.0 * s, Time'Min (Remaining, Segment_Time (Block'Access, I))))
                   (E_Axis);
            end if;
            Remaining := Remaining - Segment_Time (Block'Access, I);
         end loop;
         return Block.Corners (Block.N_Corners) (E_Axis);
      end E_At;

      Limits  : constant array (1 .. 4) of Dimensionless :=
        [Block.Params.Axial_Velocity_Maxes (E_Axis) / (mm / s),
         Block.Params.Axial_Acceleration_Maxes (E_Axis) / (mm / s**2),
         Block.Params.Axial_Jerk_Maxes (E_Axis) / (mm / s**3),
         Block.Params.Axial_Snap_Maxes (E_Axis) / (mm / s**4)];
      Peaks   : array (1 .. 4) of Dimensionless := [others => 0.0];
      --  The configured limit and the executed peak of each time derivative of E, element Order in mm/s**Order.
      At_Time : Time;
   begin
      for I in Block.Primitives'Range loop
         Executed_Time := Executed_Time + Segment_Time (Block'Access, I);
      end loop;
      At_Time := 2.0 * Step;
      while At_Time <= Executed_Time - 2.0 * Step loop
         declare
            M2 : constant Length := E_At (At_Time - 2.0 * Step);
            M1 : constant Length := E_At (At_Time - Step);
            C0 : constant Length := E_At (At_Time);
            P1 : constant Length := E_At (At_Time + Step);
            P2 : constant Length := E_At (At_Time + 2.0 * Step);
         begin
            Peaks (1) := Dimensionless'Max (Peaks (1), abs (P1 - M1) / (2.0 * Step) / (mm / s));
            Peaks (2) := Dimensionless'Max (Peaks (2), abs (P1 - 2.0 * C0 + M1) / Step**2 / (mm / s**2));
            Peaks (3) :=
              Dimensionless'Max (Peaks (3), abs (P2 - 2.0 * P1 + 2.0 * M1 - M2) / (2.0 * Step**3) / (mm / s**3));
            Peaks (4) :=
              Dimensionless'Max (Peaks (4), abs (P2 - 4.0 * P1 + 6.0 * C0 - 4.0 * M1 + M2) / Step**4 / (mm / s**4));
         end;
         At_Time := At_Time + Step / 3.0;
      end loop;
      for Order in Peaks'Range loop
         --  Central differences smear a crackle jump over a few steps, worth well under 2% of the snap limit here.
         T.Assert
           (Peaks (Order) <= Limits (Order) * 1.02,
            Name
            & ": executed E derivative"
            & Order'Image
            & " peaks at"
            & Peaks (Order)'Image
            & ", limit"
            & Limits (Order)'Image);
      end loop;
   end Check_Executed_Extrusion;

   procedure Test_Extrusion_Smooth_Deviation (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      type Scenario_Kind is (Straight, Turns, Tight, Continuous, Zero);
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Block     : aliased Execution_Block (5);
   begin
      T.Register;
      for Scenario in Scenario_Kind loop
         declare
            Name      : constant String := Scenario'Image;
            Deviation : constant Length :=
              (case Scenario is
                 when Tight  => 0.001 * mm,
                 when Zero   => 0.0 * mm,
                 when others => 0.1 * mm);
            Peak      : Length := 0.0 * mm;
         begin
            Prepare_Smooth_Extrusion (Block, Deviation);
            Block.Params.Continuous_Timing := Scenario = Continuous;
            if Scenario = Zero then
               --  Nothing can be smoothed, and unsmoothed changes may not step E's velocity.
               Block.Params.Extrusion_Cornering.Velocity_Change_Max := 0.0 * mm / s;
            end if;
            --  Densities 0.1, 0.05, 0.08 and 0.08: changes at corners 2 and 3 only.
            Block.Corners :=
              (if Scenario = Turns
               then
                 [[others => 0.0 * mm],
                  [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
                  [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 1.5 * mm, others => 0.0 * mm],
                  [X_Axis => 20.0 * mm, Y_Axis => 10.0 * mm, E_Axis => 2.3 * mm, others => 0.0 * mm],
                  [X_Axis | Y_Axis => 20.0 * mm, E_Axis => 3.1 * mm, others => 0.0 * mm]]
               else
                 [[others => 0.0 * mm],
                  [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
                  [X_Axis => 20.0 * mm, E_Axis => 1.5 * mm, others => 0.0 * mm],
                  [X_Axis => 30.0 * mm, E_Axis => 2.3 * mm, others => 0.0 * mm],
                  [X_Axis => 40.0 * mm, E_Axis => 3.1 * mm, others => 0.0 * mm]]);
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
            Plan_Kinematics (Block, Motor_Map, Workspace);

            if Scenario = Zero then
               T.Assert
                 (Policy (Block.Corner_Transitions (2)) = Hard_Stop
                  and then Policy (Block.Corner_Transitions (3)) = Hard_Stop
                  and then Block.Corner_Velocity_Limits (2) = 0.0 * mm / s
                  and then Block.Extrusion_Transitions (2).Half_Width = 0.0 * mm,
                  "Zero E deviation and velocity change stop at every density change");
               T.Assert
                 (Policy (Block.Corner_Transitions (4)) /= Hard_Stop,
                  "Zero E deviation keeps an unchanged-density corner moving");
            else
               for Corner in Corners_Index range 2 .. 3 loop
                  declare
                     Transition : constant Extrusion_Transition := Block.Extrusion_Transitions (Corner);
                     Change     : constant Dimensionless :=
                       Block.Extrusion_Densities (Corner + 1) - Block.Extrusion_Densities (Corner);
                  begin
                     if Policy (Block.Corner_Transitions (Corner)) = Hard_Stop then
                        --  The local search may prefer stopping at a sharp corner; a stop needs no transition.
                        T.Assert
                          (Scenario = Turns and then Transition.Half_Width = 0.0 * mm,
                           Name & ": only a selected local stop drops its E transition");
                     else
                        T.Assert
                          (Transition.Half_Width > 0.0 * mm and then Transition.Density_Change = Change,
                           Name & ": a moving density change gets a transition");
                        T.Assert
                          (Block.Corner_Velocity_Limits (Corner) > 0.0 * mm / s,
                           Name & ": E's limits hold while XYZ keeps moving through the density change");
                        T.Assert
                          (abs Change * Transition.Half_Width * 35.0 / 256.0 <= Deviation * (1.0 + 1.0E-12),
                           Name & ": the analytical deviation fits the allowance");
                        if Scenario = Tight then
                           T.Assert
                             (abs Change * Transition.Half_Width * 35.0 / 256.0 >= Deviation * (1.0 - 1.0E-12),
                              Name & ": a tight allowance sets the transition's width");
                        end if;
                     end if;
                  end;
               end loop;
               T.Assert
                 (Block.Extrusion_Transitions (4).Half_Width = 0.0 * mm,
                  Name & ": an unchanged density needs no transition");
               if Scenario = Continuous then
                  T.Assert
                    (Timing_Run_First (Block'Access, 2) = 2 and then Timing_Run_Last (Block'Access, 2) = 5,
                     Name & ": smoothed density changes do not split a passthrough timing run");
               end if;
            end if;

            for I in Block.Primitives'Range loop
               declare
                  Total : constant Length := Segment_Total_Distance (Block'Access, I);
               begin
                  for K in 0 .. 400 loop
                     declare
                        D : constant Length := Total * Dimensionless (K) / 400.0;
                     begin
                        Peak :=
                          Length'Max
                            (Peak,
                             abs (Extrusion_At_Distance (Block'Access, I, D)
                                  - Extrusion_Reference_At_Distance (Block'Access, I, D)));
                     end;
                  end loop;
                  if I < Block.N_Corners then
                     T.Assert
                       (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I))
                             - Segment_Pos_At_Time (Block'Access, I + 1, 0.0 * s))
                        < 1.0E-9 * mm,
                        Name & ": executed XYZ and E are continuous at every corner");
                  end if;
               end;
            end loop;
            T.Assert
              (Peak <= Deviation * (1.0 + 1.0E-9) + 1.0E-12 * mm,
               Name & ": sampled E stays within its deviation of the reference");
            if Scenario = Tight then
               T.Assert (Peak >= 0.999 * Deviation, Name & ": the peak deviation is at the corner");
            end if;
            T.Assert
              (Segment_Pos_At_Time (Block'Access, Block.N_Corners, Segment_Time (Block'Access, Block.N_Corners))
                 (E_Axis)
               = Block.Extrusion_Reference_Positions (Block.N_Corners),
               Name & ": transitions preserve the total extrusion");
            Check_Executed_Extrusion (T, Block, Name);
         end;
      end loop;
   end Test_Extrusion_Smooth_Deviation;

   procedure Test_Extrusion_Smooth_Bounds (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Block     : aliased Execution_Block (4);
      I         : constant Finishing_Corners_Index := 3;
   begin
      T.Register;
      Prepare_Smooth_Extrusion (Block, 0.1 * mm);
      Block.Params.Extrusion_Cornering.Transition_Distance_Max := 1.0E100 * mm;
      --  Tight E limits would widen both transitions without bound, so the short outer segments limit them to 5 mm,
      --  leaving the middle of the long segment untouched.
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
         [X_Axis => 40.0 * mm, E_Axis => 2.5 * mm, others => 0.0 * mm],
         [X_Axis => 50.0 * mm, E_Axis => 3.3 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      declare
         Total  : constant Length := Segment_Total_Distance (Block'Access, I);
         Whole  : constant Unit_Speed_Axial_Derivative_Bounds :=
           Extrusion_Bounds (Block'Access, I, (Start_Distance => 0.0 * mm, Distance => Total));
         Middle : constant Unit_Speed_Axial_Derivative_Bounds :=
           Extrusion_Bounds
             (Block'Access,
              I,
              (Start_Distance => Block.Extrusion_Transitions (I - 1).Half_Width,
               Distance       =>
                 Total - Block.Extrusion_Transitions (I - 1).Half_Width - Block.Extrusion_Transitions (I).Half_Width));
         Limits : constant array (1 .. 4) of Dimensionless :=
           [Whole.Velocity (E_Axis),
            Whole.Acceleration (E_Axis) * mm,
            Whole.Jerk (E_Axis) * mm**2,
            Whole.Snap (E_Axis) * mm**3];
         Peaks  : array (1 .. 4) of Dimensionless := [others => 0.0];
         --  The analytical bound and the executed peak of each distance derivative of E, element Order in
         --  mm**(1 - Order).
         H      : constant Length := 1.0E-2 * mm;

         function E (D : Length) return Length
         is (Extrusion_At_Distance (Block'Access, I, D));
      begin
         T.Assert
           (Block.Extrusion_Transitions (I - 1).Half_Width > 0.0 * mm
            and then Block.Extrusion_Transitions (I).Half_Width > 0.0 * mm,
            "The fixture has a transition at both ends of the segment");
         T.Assert
           (Middle.Velocity (E_Axis) = abs Block.Extrusion_Densities (I)
            and then Middle.Acceleration (E_Axis) = 0.0 / mm
            and then Middle.Crackle (E_Axis) = 0.0 / mm**4,
            "Between its transitions a segment has only its own density");
         for K in 3 .. 997 loop
            declare
               D  : constant Length := Total * Dimensionless (K) / 1000.0;
               M2 : constant Length := E (D - 2.0 * H);
               M1 : constant Length := E (D - H);
               C0 : constant Length := E (D);
               P1 : constant Length := E (D + H);
               P2 : constant Length := E (D + 2.0 * H);
            begin
               Peaks (1) := Dimensionless'Max (Peaks (1), abs (P1 - M1) / (2.0 * H));
               Peaks (2) := Dimensionless'Max (Peaks (2), abs (P1 - 2.0 * C0 + M1) / H**2 * mm);
               Peaks (3) :=
                 Dimensionless'Max (Peaks (3), abs (P2 - 2.0 * P1 + 2.0 * M1 - M2) / (2.0 * H**3) * mm**2);
               Peaks (4) :=
                 Dimensionless'Max (Peaks (4), abs (P2 - 4.0 * P1 + 6.0 * C0 - 4.0 * M1 + M2) / H**4 * mm**3);
            end;
         end loop;
         for Order in Peaks'Range loop
            T.Assert
              (Peaks (Order) <= Limits (Order) * 1.001,
               "The executed E curve stays within its analytical distance derivative bound" & Order'Image);
            T.Assert
              (Peaks (Order) >= Limits (Order) * 0.98,
               "The analytical distance derivative bound" & Order'Image & " is tight");
         end loop;
      end;
   end Test_Extrusion_Smooth_Bounds;

   procedure Test_Extrusion_Smooth_Seam (T : in out Trendy_Test.Operation'Class) is
      Left, Right : aliased Execution_Block (6);
      Work        : aliased Planning_Workspace (Corners_Index'Last);
      Map         : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Blended     : Boolean;
      Kept        : Extrusion_Transition;

      procedure Prepare (Block : aliased out Execution_Block; Following : Boolean);

      procedure Prepare (Block : aliased out Execution_Block; Following : Boolean) is
         E : Length := (if Following then 0.55 * mm else 0.0 * mm);
      begin
         Prepare_Smooth_Extrusion (Block, 0.5 * mm);
         Block.Blendable_End := True;
         for I in Block.Corners'Range loop
            if I > 1 then
               --  Left ends with a density change at its corner 5; Right extrudes twice as densely as Left's start.
               E := E + (if Following then 0.2 elsif I = Block.N_Corners then 0.15 else 0.1) * mm;
            end if;
            Block.Corners (I) :=
              [X_Axis => (Dimensionless (I - 1) + (if Following then 5.0 else 0.0)) * mm,
               E_Axis => E,
               others => 0.0 * mm];
         end loop;
         Normalize_And_Blend (Block, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Map);
         Plan_Fixed_Geometry (Block, Map, Work'Access);
      end Prepare;
   begin
      T.Register;
      Prepare (Left, False);
      Prepare (Right, True);
      Kept := Left.Extrusion_Transitions (5);
      T.Assert
        (Kept.Half_Width > 0.0 * mm and then Left.Extrusion_Transitions (6).Half_Width = 0.0 * mm,
         "Before blending, the block keeps a transition near its stopped end");
      Blend_Blocks (Left, Right, Map, Blended);
      T.Assert (Blended, "A straight seam with a density change is blended");
      T.Assert
        (Left.Extrusion_Transitions (6) = Right.Extrusion_Transitions (1)
         and then Left.Extrusion_Transitions (6).Half_Width > 0.0 * mm
         and then
           Left.Extrusion_Transitions (6).Density_Change
           = Right.Extrusion_Densities (2) - Left.Extrusion_Densities (6),
         "Both blocks hold the same seam transition");
      T.Assert (Left.Extrusion_Transitions (5) = Kept, "The seam keeps its neighbour's transition");
      T.Assert
        (Left.Extrusion_Transitions (5).Half_Width + Left.Extrusion_Transitions (6).Half_Width
         <= Segment_Total_Distance (Left'Access, 6),
         "The seam transition fits beside the kept one");
      T.Assert (Left.Corner_Velocity_Limits (6) > 0.0 * mm / s, "The seam keeps moving through its density change");
      T.Assert
        (abs (Segment_Pos_At_Time (Left'Access, 6, Segment_Time (Left'Access, 6))
              - Segment_Pos_At_Time (Right'Access, 2, 0.0 * s))
         < 1.0E-9 * mm,
         "Both sides evaluate the same smoothed E at the seam");
      T.Assert
        (abs (Segment_Pos_At_Time (Left'Access, 6, Segment_Time (Left'Access, 6)) (E_Axis)
              - Left.Extrusion_Reference_Positions (6))
         <= 0.5 * mm,
         "The seam's E stays within its deviation");
      Check_Executed_Extrusion (T, Left, "Left of seam");
      Check_Executed_Extrusion (T, Right, "Right of seam");
   end Test_Extrusion_Smooth_Seam;

   procedure Test_Extrusion_Smooth_Ratios (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Block     : aliased Execution_Block (4);

      procedure Plan
        (Cornering : Extrusion_Cornering_Parameters; Deviation : Length; First, Middle, Last : Dimensionless);
      --  Three collinear 10 mm moves at the given densities, planned on their fixed geometry. The densities are
      --  dyadic, so their ratios are exact.

      procedure Plan
        (Cornering : Extrusion_Cornering_Parameters; Deviation : Length; First, Middle, Last : Dimensionless) is
      begin
         Prepare_Smooth_Extrusion (Block, Deviation);
         Block.Params.Extrusion_Cornering := Cornering;
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, E_Axis => 10.0 * First * mm, others => 0.0 * mm],
            [X_Axis => 20.0 * mm, E_Axis => 10.0 * (First + Middle) * mm, others => 0.0 * mm],
            [X_Axis => 30.0 * mm, E_Axis => 10.0 * (First + Middle + Last) * mm, others => 0.0 * mm]];
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      end Plan;

      function Smoothed (Corner : Corners_Index) return Boolean
      is (Block.Extrusion_Transitions (Corner).Half_Width > 0.0 * mm);

      procedure Check_Jump (Corner : Corners_Index; Name : String);
      --  Corner is not smoothed, keeps moving, and steps E's velocity within Velocity_Change_Max.

      procedure Check_Jump (Corner : Corners_Index; Name : String) is
      begin
         T.Assert (not Smoothed (Corner), Name & ": the change is not smoothed");
         T.Assert
           (Block.Corner_Velocity_Limits (Corner) > 0.0 * mm / s
            and then
              abs (Block.Extrusion_Densities (Corner + 1) - Block.Extrusion_Densities (Corner))
              * Block.Corner_Velocity_Limits (Corner)
              <= Block.Params.Extrusion_Cornering.Velocity_Change_Max,
            Name & ": XYZ keeps moving and E's velocity steps within Velocity_Change_Max");
      end Check_Jump;

      procedure Check_Stationary_Travel (From, To : Length; Name : String);
      --  E does not move over the middle segment's travel between From and To.

      procedure Check_Stationary_Travel (From, To : Length; Name : String) is
      begin
         for K in 0 .. 100 loop
            T.Assert
              (Extrusion_At_Distance (Block'Access, 3, From + (To - From) * Dimensionless (K) / 100.0)
               = Block.Extrusion_Reference_Positions (2),
               Name & ": E stays still during the travel move");
         end loop;
      end Check_Stationary_Travel;

      Cornering : Extrusion_Cornering_Parameters;
   begin
      T.Register;

      --  An extrusion stop and restart around a travel move: by default E steps instead of oozing into the travel.
      Plan ((others => <>), 0.1 * mm, 0.125, 0.0, 0.125);
      Check_Jump (2, "Default stop");
      Check_Jump (3, "Default start");
      Check_Stationary_Travel (0.0 * mm, Segment_Total_Distance (Block'Access, 3), "Default");

      --  Smoothing them anyway reaches only Transition_Distance_Max into the travel.
      Cornering := Smooth_Every_Change;
      Cornering.Transition_Distance_Max := 0.5 * mm;
      Plan (Cornering, 0.1 * mm, 0.125, 0.0, 0.125);
      T.Assert
        (Block.Extrusion_Transitions (2).Half_Width = 0.5 * mm
         and then Block.Extrusion_Transitions (3).Half_Width = 0.5 * mm,
         "Tight E limits widen a smoothed stop and start only to Transition_Distance_Max");
      Check_Stationary_Travel
        (0.5 * mm, Segment_Total_Distance (Block'Access, 3) - 0.5 * mm, "Smoothed beyond Transition_Distance_Max");
      Check_Executed_Extrusion (T, Block, "Capped stop and start");

      --  A decrease and an increase with exact ratios of one half.
      Cornering := (Kind => Smooth_Deviation, others => <>);
      Plan (Cornering, 0.1 * mm, 0.125, 0.0625, 0.125);
      T.Assert (Smoothed (2) and then Smoothed (3), "The default ratios smooth a partial density change");
      Cornering.Smoothed_Decrease_Ratio_Min := 0.501;
      Cornering.Smoothed_Increase_Ratio_Min := 0.5;
      Plan (Cornering, 0.1 * mm, 0.125, 0.0625, 0.125);
      Check_Jump (2, "Decrease below its ratio minimum");
      T.Assert (Smoothed (3), "An increase at its ratio minimum is smoothed");
      Cornering.Smoothed_Decrease_Ratio_Min := 0.5;
      Cornering.Smoothed_Increase_Ratio_Min := 0.501;
      Plan (Cornering, 0.1 * mm, 0.125, 0.0625, 0.125);
      T.Assert (Smoothed (2), "A decrease at its ratio minimum is smoothed");
      Check_Jump (3, "Increase below its ratio minimum");

      --  A reversal while XYZ moves has a negative ratio.
      Cornering := (Kind => Smooth_Deviation, others => <>);
      Plan (Cornering, 0.1 * mm, 0.125, -0.0625, -0.0625);
      Check_Jump (2, "Default reversal");
      Cornering.Smoothed_Decrease_Ratio_Min := -0.5;
      Plan (Cornering, 0.1 * mm, 0.125, -0.0625, -0.0625);
      T.Assert (Smoothed (2), "A negative ratio minimum smooths a partial reversal");
      Check_Executed_Extrusion (T, Block, "Smoothed reversal");

      --  Without an E deviation nothing is smoothed, but changes still step within Velocity_Change_Max.
      Plan ((others => <>), 0.0 * mm, 0.125, 0.0625, 0.125);
      Check_Jump (2, "Zero E deviation decrease");
      Check_Jump (3, "Zero E deviation increase");
   end Test_Extrusion_Smooth_Ratios;

   procedure Test_Extrusion_Smooth_Width (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Block     : aliased Execution_Block (4);

      procedure Prepare (Distance_Max : Length; Scale : Dimensionless := 1.0; Continuous : Boolean := False);
      --  Three collinear moves whose middle one extrudes half as densely, with E derivative limits loose enough for
      --  narrow transitions and multiplied by Scale, planned with Continuous_Timing set to Continuous.

      procedure Prepare (Distance_Max : Length; Scale : Dimensionless := 1.0; Continuous : Boolean := False) is
      begin
         Prepare_Smooth_Extrusion (Block, 0.1 * mm);
         Block.Params.Continuous_Timing := Continuous;
         Block.Params.Extrusion_Cornering.Transition_Distance_Max := Distance_Max;
         Block.Params.Axial_Acceleration_Maxes (E_Axis) := Scale * 10_000.0 * mm / s**2;
         Block.Params.Axial_Jerk_Maxes (E_Axis) := Scale * 1.0E6 * mm / s**3;
         Block.Params.Axial_Snap_Maxes (E_Axis) := Scale * 1.0E8 * mm / s**4;
         Block.Params.Axial_Crackle_Maxes (E_Axis) := Scale * 1.0E10 * mm / s**5;
         Block.Original_Segment_Feedrates := [others => 50.0 * mm / s];
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, E_Axis => 1.25 * mm, others => 0.0 * mm],
            [X_Axis => 20.0 * mm, E_Axis => 1.875 * mm, others => 0.0 * mm],
            [X_Axis => 30.0 * mm, E_Axis => 3.125 * mm, others => 0.0 * mm]];
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      end Prepare;

      function Speed return Velocity
      is (Velocity'Min (Block.Limited_Segment_Feedrates (2), Block.Limited_Segment_Feedrates (3)));
      --  The ceiling that the feedrates and the straight junction give corner 2.

      function E_Ceiling (Limit : Velocity := Speed) return Velocity;
      --  Limit, lowered by corner 2's transition at a constant speed through it.

      function E_Ceiling (Limit : Velocity := Speed) return Velocity is
         Half  : constant Length := Block.Extrusion_Transitions (2).Half_Width;
         Total : constant Length := Segment_Total_Distance (Block'Access, 2);
      begin
         return
           Velocity'Min
             (Constant_Speed_Axial_Ceiling
                (Block.Params,
                 Extrusion_Bounds (Block'Access, 2, (Start_Distance => Total - Half, Distance => Half)),
                 Limit),
              Constant_Speed_Axial_Ceiling
                (Block.Params,
                 Extrusion_Bounds (Block'Access, 3, (Start_Distance => 0.0 * mm, Distance => Half)),
                 Limit));
      end E_Ceiling;

      Narrowest : Extrusion_Transition;
   begin
      T.Register;
      Prepare (2.0 * mm);
      Narrowest := Block.Extrusion_Transitions (2);
      T.Assert
        (Narrowest.Half_Width > 0.0 * mm
         and then Narrowest.Half_Width < 2.0 * mm
         and then abs Narrowest.Density_Change * Narrowest.Half_Width * 35.0 / 256.0 < 0.05 * mm,
         "Loose E limits give a transition well inside its distance cap and deviation; half-width"
         & Narrowest.Half_Width'Image);
      T.Assert (E_Ceiling = Speed, "The transition does not lower the corner's ceiling");
      Block.Extrusion_Transitions (2).Half_Width := 0.99 * Narrowest.Half_Width;
      T.Assert (E_Ceiling < Speed, "Any narrower transition would lower the corner's ceiling");
      Block.Extrusion_Transitions (2) := Narrowest;

      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s, "The corner keeps moving");
      Check_Executed_Extrusion (T, Block, "Narrowest transitions");

      --  A timing run may join across a straight corner, and its ramps can only finish inside the transition where E
      --  has room below its limits, so continuous timing sizes the transition for a higher speed.
      Prepare (2.0 * mm, Continuous => True);
      T.Assert
        (Block.Extrusion_Transitions (2).Half_Width > Narrowest.Half_Width
         and then E_Ceiling (Speed / Joined_Transition_Speed_Margin) = Speed / Joined_Transition_Speed_Margin,
         "Continuous timing leaves a joinable transition room below E's limits");
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert
        (Timing_Run_First (Block'Access, 3) = 2 and then Timing_Run_Last (Block'Access, 2) = 4,
         "The smoothed corners join one timing run");
      Check_Executed_Extrusion (T, Block, "Joinable transitions");

      Prepare (0.1 * mm);
      T.Assert
        (Block.Extrusion_Transitions (2).Half_Width = 0.1 * mm and then E_Ceiling < Speed,
         "A capped transition slows the corner rather than reaching further");
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s and then Block.Corner_Velocity_Limits (2) <= E_Ceiling,
         "The capped corner moves within its transition's ceiling");
      Check_Executed_Extrusion (T, Block, "Capped transitions");

      --  Effectively unlimited E limits would need no width at all; the floor keeps the profile cuts well formed.
      Prepare (2.0 * mm, 1.0E90);
      T.Assert
        (Block.Extrusion_Transitions (2).Half_Width = 0.001 * mm and then E_Ceiling = Speed,
         "Unlimited E limits give the narrowest allowed transition, which leaves the ceiling alone");
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s, "The narrowest transition keeps the corner moving");
      T.Assert
        (abs (Segment_Pos_At_Time (Block'Access, 2, Segment_Time (Block'Access, 2))
              - Segment_Pos_At_Time (Block'Access, 3, 0.0 * s))
         < 1.0E-9 * mm,
         "The narrowest transition executes continuously");
   end Test_Extrusion_Smooth_Width;

   procedure Test_Extrusion_Tangential_Limit (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := False;
      Block.Params.Tangential_Velocity_Max := 10.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 1000.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [E_Axis => 5.0 * mm / s**2, others => 1.0E6 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [E_Axis => 50.0 * mm / s**3, others => 1.0E7 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [E_Axis => 500.0 * mm / s**4, others => 1.0E8 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [E_Axis => 5000.0 * mm / s**5, others => 1.0E9 * mm / s**5];
      Block.Params.Extrusion_Cornering := Velocity_Jump (5.0 * mm / s);
      Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
      Block.Corners :=
        [1 => [others => 0.0 * mm],
         2 => [X_Axis => 20.0 * mm, others => 0.0 * mm],
         3 => [X_Axis => 40.0 * mm, E_Axis => 20.0 * mm, others => 0.0 * mm],
         4 => [X_Axis => 60.0 * mm, E_Axis => 20.0 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Plan_Kinematics (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s, "The XYZE tangential limit retains a moving density change");
      for I in Block.Primitives'Range loop
         declare
            Segment_Duration : constant Time := Segment_Time (Block'Access, I);
            DT               : constant Time := Segment_Duration / 1000.0;
         begin
            for K in 0 .. 999 loop
               declare
                  First : constant Position :=
                    Segment_Pos_At_Time (Block'Access, I, Segment_Duration * (Dimensionless (K) / 1000.0));
                  Last  : constant Position :=
                    Segment_Pos_At_Time (Block'Access, I, Segment_Duration * (Dimensionless (K + 1) / 1000.0));
               begin
                  T.Assert
                    (Point_Distance (First, Last) / DT <= 10.00001 * mm / s,
                     "Combined XYZE speed respects the tangential limit across density changes");
               end;
            end loop;
         end;
      end loop;
   end Test_Extrusion_Tangential_Limit;

   procedure Test_Extrusion_Feedrate_Retry (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (2);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      for Ignore_E in Boolean loop
         Reset_Early_Limiter_Block (Block);
         Block.Params.Ignore_E_In_XYZE := Ignore_E;
         Block.Params.Tangential_Velocity_Max := 10.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 1000.0 * mm / s];
         Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
         Block.Corners := [1 => [others => 0.0 * mm], 2 => [X_Axis | E_Axis => 20.0 * mm, others => 0.0 * mm]];
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         declare
            Original      : constant Velocity := Block.Original_Segment_Feedrates (2);
            Initial_Limit : constant Velocity := Block.Limited_Segment_Feedrates (2);
         begin
            Tested_Corner_Blender.Run (Block, Motor_Map, Workspace, Force_Stops => True);
            Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map, Normalize_Feedrates => False);
            T.Assert
              (Block.Original_Segment_Feedrates (2) = Original,
               "Geometry retries do not normalize the commanded feedrate twice");
            T.Assert
              (Block.Limited_Segment_Feedrates (2) = Initial_Limit,
               "Geometry retries retain the tangential velocity cap in the same scalar coordinates");
            T.Assert
              (Initial_Limit <= (if Ignore_E then 10.0 else 10.0 / Dimensionless_Math.Sqrt (2.0)) * mm / s,
               "The tangential cap uses the configured XYZ or XYZE metric");
         end;
      end loop;
   end Test_Extrusion_Feedrate_Retry;

   procedure Test_Extrusion_Corner_Repair (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (3);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Limits    : constant Axial_Deviation_Limits := [E_Axis => 0.0 * mm, others => 0.1 * mm];
   begin
      T.Register;
      for Family in Cornering_Kind loop
         if Family /= Sharp_SCV then
            Reset_Early_Limiter_Block (Block);
            case Family is
               when Stereographic =>
                  Block.Params.Cornering :=
                    (Kind                 => Stereographic,
                     Stereographic_Params =>
                       (Axial_Deviation_Maxes => Limits, Corner_Miss_Distance_Max => 100.0 * mm, others => <>));

               when Circular      =>
                  Block.Params.Cornering :=
                    (Kind            => Circular,
                     Circular_Params =>
                       (Axial_Deviation_Maxes    => Limits,
                        Corner_Miss_Distance_Max => 100.0 * mm,
                        Radius_Max               => 5.0 * mm));

               when Biarc         =>
                  Block.Params.Cornering :=
                    (Kind         => Biarc,
                     Biarc_Params =>
                       (Axial_Deviation_Maxes    => Limits,
                        Corner_Miss_Distance_Max => 100.0 * mm,
                        Trim_Max                 => 5.0 * mm,
                        others                   => <>));

               when Sharp_SCV     =>
                  null;
            end case;
            Block.Corners :=
              [1 => [X_Axis => -20.0 * mm, E_Axis => 10.0 * mm, others => 0.0 * mm],
               2 => [E_Axis => 12.0 * mm, others => 0.0 * mm],
               3 => [Y_Axis => 20.0 * mm, E_Axis => 14.0 * mm, others => 0.0 * mm]];
            --  Zero is outside the real E bounds, but spatial blending temporarily sets E coordinates to zero.
            Block.Params.Bounds.Lower_E := 10.0 * mm;
            Block.Params.Bounds.Upper_E := 14.0 * mm;
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            T.Assert
              (Policy (Block.Corner_Transitions (2)) = Derivative_Bounded,
               Family'Image & " repairs an oversized blend without a false E-axis overflow");
            for K in 0 .. 128 loop
               declare
                  P : constant Position :=
                    Point_At_Distance
                      (Block.Corner_Transitions (2),
                       Arc_Length (Block.Corner_Transitions (2)) * (Dimensionless (K) / 128.0));
               begin
                  T.Assert
                    (Length'Min (abs P (X_Axis), abs P (Y_Axis)) <= 0.1 * mm,
                     Family'Image & " repaired blend obeys the spatial deviation corridor");
               end;
            end loop;
            T.Assert
              (Block.Params.Bounds.Lower_E = 10.0 * mm and then Block.Corners (2) (E_Axis) = 12.0 * mm,
               "Blending preserves the commanded E coordinates and bounds");
         end if;
      end loop;
   end Test_Extrusion_Corner_Repair;

   procedure Test_Extrusion_Geometry_And_Compensation (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace       : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Baseline, Block : aliased Execution_Block (4);
      Motor_Map       : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      for Family in Cornering_Kind loop
         for Incoming in Boolean loop
            Reset_Early_Limiter_Block (Baseline);
            case Family is
               when Stereographic =>
                  Baseline.Params.Cornering := (Kind => Stereographic, others => <>);

               when Circular      =>
                  Baseline.Params.Cornering := (Kind => Circular, others => <>);

               when Biarc         =>
                  Baseline.Params.Cornering := (Kind => Biarc, others => <>);

               when Sharp_SCV     =>
                  Baseline.Params.Cornering := (Kind => Sharp_SCV, others => <>);
            end case;
            Baseline.Corners :=
              (if Incoming
               then
                 [1 => [others => 0.0 * mm],
                  2 => [X_Axis => 9.8 * mm, others => 0.0 * mm],
                  3 => [X_Axis => 10.0 * mm, others => 0.0 * mm],
                  4 => [X_Axis | Y_Axis => 10.0 * mm, others => 0.0 * mm]]
               else
                 [1 => [others => 0.0 * mm],
                  2 => [X_Axis => 10.0 * mm, others => 0.0 * mm],
                  3 => [X_Axis => 10.0 * mm, Y_Axis => 0.2 * mm, others => 0.0 * mm],
                  4 => [X_Axis | Y_Axis => 10.0 * mm, others => 0.0 * mm]]);
            Block := Baseline;
            for I in Block.Primitives'Range loop
               Block.Corners (I) (E_Axis) :=
                 Block.Corners (I - 1) (E_Axis) + (if I = 3 then 0.02 else 0.1) * Primitive_Length (Block'Access, I);
            end loop;
            Normalize_And_Blend (Baseline, Motor_Map, Workspace);
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            declare
               Expected : Length := 0.0 * mm;
               Full     : Length := 0.0 * mm;
               Actual   : Length := 0.0 * mm;
            begin
               for I in Block.Primitives'Range loop
                  declare
                     D       : constant Length := Segment_Total_Distance (Block'Access, I);
                     Density : constant Dimensionless := (if I = 3 then 0.02 else 0.1);
                  begin
                     Expected := Expected + Density * D;
                     Full := Full + Primitive_Length (Block'Access, I);
                     Actual := Actual + D;
                     T.Assert (D = Segment_Total_Distance (Baseline'Access, I), "E cannot change XYZ trim allocation");
                     for K in 0 .. 100 loop
                        declare
                           S   : constant Length := D * (Dimensionless (K) / 100.0);
                           P   : constant Position := Point_At_Segment_Distance (Block'Access, I, S);
                           Q   : constant Position := Point_At_Segment_Distance (Baseline'Access, I, S);
                           Ref : constant Length := Block.Extrusion_Reference_Positions (I - 1) + Density * S;
                        begin
                           T.Assert
                             ([P with delta E_Axis => 0.0 * mm] = [Q with delta E_Axis => 0.0 * mm],
                              "All spatial samples agree regardless of extrusion density");
                           T.Assert
                             (abs (P (E_Axis) - Ref) <= Extrusion_Deviation (Block.Params) + 1.0E-12 * mm,
                              "E stays within its deviation of the shortened-path reference at the commanded density");
                        end;
                     end loop;
                  end;
               end loop;
               T.Assert
                 (abs (Extrusion_Reference_At_Distance (Block'Access, 4, Segment_Total_Distance (Block'Access, 4))
                       - Expected)
                  < 1.0E-12 * mm,
                  "Shortening preserves integrated extrusion including the compensation section");
               if Family /= Sharp_SCV then
                  T.Assert (Actual < Full, "The compensated corner still blends and shortens XYZ");
                  T.Assert (Expected < Block.Corners (4) (E_Axis), "Shortening the path reduces extrusion");
               end if;
               T.Assert
                 (abs (Block.Extrusion_Densities (3) - 0.02) < 1.0E-12,
                  "The short reduced-density section remains in the extrusion plan");
            end;
         end loop;
      end loop;
   end Test_Extrusion_Geometry_And_Compensation;

   procedure Test_Extrusion_Stops_And_Dominated_Moves (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : Motor_Position_Map := [others => [others => 0.0 / mm]];
      Smooth    : Boolean := False;
      type Numbers is array (Positive range <>) of Dimensionless;
      --  Time derivatives of E or their limits, element Order in mm/s**Order.

      procedure Check_Segment (I : Finishing_Corners_Index);
      procedure Check_Segment (I : Finishing_Corners_Index) is
         Window           : constant Profile_Window := Selected_Profile_Window (Block'Access, I);
         Profile          : constant Feedrate_Profile := Block.Feedrate_Profiles (I);
         C                : constant Crackle := Block.Profile_Crackles (I);
         Ends             : constant Profile_End_Pair := Block.Profile_Ends (I);
         Start_Vel        : constant Velocity := Central_Profile_Start_Velocity (Block'Access, I);
         Prefix           : constant Time := Segment_Prefix_Time (Block'Access, I);
         Segment_Duration : constant Time := Segment_Time (Block'Access, I);
         Limits           : constant Numbers := [5.0, 50.0, 500.0, 5_000.0, 50_000.0];
      begin
         T.Assert
           (Segment_Duration > 0.0 * s and then Segment_Duration < 1.0E6 * s,
            "Every mixed/E-only segment has a finite duration");
         for K in 0 .. 500 loop
            declare
               --  Crackle and E velocity are discontinuous at a join. Evaluate on the segment's interior side.
               Epsilon            : constant Time := Time'Min (1.0E-9 * s, Segment_Duration / 10000.0);
               At_Time            : constant Time :=
                 (if K = 0
                  then Epsilon
                  elsif K = 500
                  then Segment_Duration - Epsilon
                  else Segment_Duration * (Dimensionless (K) / 500.0));
               Local              : constant Time :=
                 Time'Max (0.0 * s, Time'Min (Total_Time (Profile), At_Time - Prefix));
               D                  : Length;
               V                  : Velocity;
               A                  : Acceleration := 0.0 * mm / s**2;
               J                  : Jerk := 0.0 * mm / s**3;
               Sn                 : Snap := 0.0 * mm / s**4;
               Cr                 : Crackle := 0.0 * mm / s**5;
               Density            : constant Dimensionless := Block.Extrusion_Densities (I);
               E                  : Numbers (1 .. 5);

               procedure Sample (Part : Feedrate_Profile; U : Time; Cm : Crackle; V0 : Velocity; Offset : Length);
               procedure Sample (Part : Feedrate_Profile; U : Time; Cm : Crackle; V0 : Velocity; Offset : Length) is
               begin
                  D := Offset + Distance_At_Time (Part, U, Cm, V0);
                  V := Velocity_At_Time (Part, U, Cm, V0);
                  A := Acceleration_At_Time (Part, U, Cm);
                  J := Jerk_At_Time (Part, U, Cm);
                  Sn := Snap_At_Time (Part, U, Cm);
                  Cr := Crackle_At_Time (Part, U, Cm);
               end Sample;
            begin
               if At_Time < Prefix and then Ends.Enabled then
                  Sample
                    (Ends.Prefix.Profile,
                     At_Time,
                     Ends.Prefix.Max_Crackle,
                     Block.Corner_Velocity_Limits (I - 1),
                     0.0 * mm);
               elsif At_Time < Prefix then
                  D := At_Time * Start_Vel;
                  V := Start_Vel;
               elsif At_Time > Prefix + Total_Time (Profile) and then Ends.Enabled then
                  Sample
                    (Ends.Suffix.Profile,
                     Time'Min (At_Time - Prefix - Total_Time (Profile), Total_Time (Ends.Suffix.Profile)),
                     Ends.Suffix.Max_Crackle,
                     Ends.Suffix.Boundary_Velocity,
                     Window.Start_Distance + Window.Distance);
               elsif At_Time > Prefix + Total_Time (Profile) then
                  V := Block.Corner_Velocity_Limits (I);
                  D :=
                    Window.Start_Distance + Window.Distance
                    + (At_Time - Prefix - Total_Time (Profile)) * Block.Corner_Velocity_Limits (I);
               else
                  Sample (Profile, Local, C, Start_Vel, Window.Start_Distance);
               end if;
               E :=
                 [Density * V / (mm / s),
                  Density * A / (mm / s**2),
                  Density * J / (mm / s**3),
                  Density * Sn / (mm / s**4),
                  Density * Cr / (mm / s**5)];
               T.Assert
                 (abs (Segment_Pos_At_Time (Block'Access, I, At_Time) (E_Axis)
                       - (Block.Extrusion_Reference_Positions (I - 1) + Block.Extrusion_Densities (I) * D))
                  <= Extrusion_Deviation (Block.Params) + 1.0E-10 * mm,
                  "Executed E stays within its deviation of the shortened-path reference");
               --  Without smoothing E is the density times the path profile, so its derivatives follow analytically.
               --  Smoothed E is differentiated numerically by Check_Executed_Extrusion instead.
               for Order in E'Range loop
                  T.Assert
                    (Smooth or else abs E (Order) <= Limits (Order) * 1.00001,
                     "E time derivative"
                     & Order'Image
                     & " obeys its limit; value"
                     & E (Order)'Image
                     & ", segment"
                     & I'Image
                     & ", sample"
                     & K'Image);
               end loop;
               if At_Time + Interpolation_Time <= Segment_Duration then
                  declare
                     P0 : constant Position := Segment_Pos_At_Time (Block'Access, I, At_Time);
                     P1 : constant Position := Segment_Pos_At_Time (Block'Access, I, At_Time + Interpolation_Time);
                  begin
                     T.Assert
                       (abs ((P1 (E_Axis) - P0 (E_Axis)) * Motor_Map (E_Axis, Motor_Name'First)
                             + (P1 (X_Axis) - P0 (X_Axis)) * Motor_Map (X_Axis, Motor_Name'First))
                        <= Maximum_Deltas_Per_Command (Motor_Name'First),
                        "Extrusion obeys the motor command delta limit even when E dominates XYZ");
                  end;
               end if;
               if K < 500 then
                  declare
                     DT : constant Time := Time'Min (1.0E-5 * s, Segment_Duration / 10000.0);
                     P0 : constant Position := Segment_Pos_At_Time (Block'Access, I, At_Time);
                     P1 : constant Position := Segment_Pos_At_Time (Block'Access, I, At_Time + DT);
                  begin
                     T.Assert
                       (Smooth or else abs ((P1 (E_Axis) - P0 (E_Axis)) / DT / (mm / s) - E (1)) < 0.001,
                        "Executed E velocity agrees with the independently differentiated profile");
                  end;
               end if;
            end;
         end loop;
      end Check_Segment;
   begin
      T.Register;
      for Smoothed in Boolean loop
         for Scenario in 1 .. 10 loop
            --  Sharp_SCV allows no E deviation, so its density changes step E's velocity even when smoothing, and E
            --  follows the path profile analytically.
            Smooth := Smoothed and then Scenario /= 8;
            Reset_Early_Limiter_Block (Block);
            --  Check_Segment rebuilds each segment's motion from its own profile, which only a single-segment timing
            --  run has.
            Block.Params.Continuous_Timing := False;
            Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
            Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
            Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
            Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
            Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
            Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
            Block.Params.Axial_Velocity_Maxes (E_Axis) := 5.0 * mm / s;
            Block.Params.Axial_Acceleration_Maxes (E_Axis) := 50.0 * mm / s**2;
            Block.Params.Axial_Jerk_Maxes (E_Axis) := 500.0 * mm / s**3;
            Block.Params.Axial_Snap_Maxes (E_Axis) := 5000.0 * mm / s**4;
            Block.Params.Axial_Crackle_Maxes (E_Axis) := 50000.0 * mm / s**5;
            Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
            Block.Corners :=
              [1 => [others => 0.0 * mm],
               2 => [X_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
               3 => [X_Axis => 20.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
               4 => [X_Axis => 30.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm]];
            if not Smoothed then
               Block.Params.Extrusion_Cornering := Velocity_Jump ((if Scenario = 2 then 0.0 else 1.0) * mm / s);
            else
               Block.Params.Extrusion_Cornering := Smooth_Every_Change;
               if Scenario = 2 then
                  --  Nothing can be smoothed, and unsmoothed changes may not step E's velocity.
                  Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes (E_Axis) := 0.0 * mm;
                  Block.Params.Extrusion_Cornering.Velocity_Change_Max := 0.0 * mm / s;
               end if;
            end if;
            if Scenario in 3 .. 4 then
               Block.Corners (3) := [X_Axis => 10.0 * mm, E_Axis => -1.0 * mm, others => 0.0 * mm];
               Block.Corners (4) := [X_Axis => 10.1 * mm, E_Axis => 9.0 * mm, others => 0.0 * mm];
               if Scenario = 4 then
                  Block.Primitives (4) :=
                    Make_Helix_Primitive
                      (Block.Corners (3),
                       Block.Corners (4),
                       [X_Axis => 10.05 * mm, others => 0.0 * mm],
                       Clockwise => False);
               end if;
            elsif Scenario = 9 then
               Block.Corners :=
                 [1 => [others => 0.0 * mm],
                  2 => [X_Axis => 9.5 * mm, E_Axis => 0.95 * mm, others => 0.0 * mm],
                  3 => [X_Axis => 10.0 * mm, E_Axis => 0.96 * mm, others => 0.0 * mm],
                  4 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 1.96 * mm, others => 0.0 * mm]];
            elsif Scenario = 10 then
               Block.Corners :=
                 [1 => [others => 0.0 * mm],
                  2 => [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
                  3 => [X_Axis => 10.0 * mm, Y_Axis => 0.5 * mm, E_Axis => 1.01 * mm, others => 0.0 * mm],
                  4 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 1.96 * mm, others => 0.0 * mm]];
            elsif Scenario >= 5 then
               Block.Corners (3) := [X_Axis | Y_Axis => 10.0 * mm, others => 0.0 * mm];
               Block.Corners (4) := [X_Axis => 20.0 * mm, Y_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm];
               case Scenario is
                  when 5      =>
                     Block.Params.Cornering := (Kind => Stereographic, others => <>);

                  when 6      =>
                     Block.Params.Cornering := (Kind => Circular, others => <>);

                  when 7      =>
                     Block.Params.Cornering := (Kind => Biarc, others => <>);

                  when others =>
                     Block.Params.Cornering := (Kind => Sharp_SCV, others => <>);
               end case;
            end if;
            if Scenario <= 2 then
               Block.Params.Bounds.Lower_E := 0.0 * mm;
            end if;
            Motor_Map (E_Axis, Motor_Name'First) := 1000.0 / mm;
            Motor_Map (X_Axis, Motor_Name'First) := (if Scenario in 1 | 3 then 100.0 else 0.0) / mm;
            Normalize_And_Blend (Block, Motor_Map, Workspace);
            Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
            Plan_Kinematics (Block, Motor_Map, Workspace);
            for I in Block.Primitives'Range loop
               Check_Segment (I);
               if I < Block.N_Corners then
                  T.Assert
                    (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I))
                          - Segment_Pos_At_Time (Block'Access, I + 1, 0.0 * s))
                     < 1.0E-9 * mm,
                     "XYZ and E stay continuous across every segment boundary");
               end if;
            end loop;
            if Smooth then
               Check_Executed_Extrusion (T, Block, "Smoothed scenario" & Scenario'Image);
            elsif Smoothed then
               for Corner in Block.Corners'First + 1 .. Block.Corners'Last - 1 loop
                  T.Assert
                    (Block.Extrusion_Transitions (Corner).Half_Width = 0.0 * mm
                     and then
                       abs (Block.Extrusion_Densities (Corner + 1) - Block.Extrusion_Densities (Corner))
                       * Block.Corner_Velocity_Limits (Corner)
                       <= Block.Params.Extrusion_Cornering.Velocity_Change_Max,
                     "Sharp_SCV steps E's velocity within Velocity_Change_Max instead of smoothing");
               end loop;
            end if;
            if Scenario = 1 then
               T.Assert
                 (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s
                  and then Block.Corner_Velocity_Limits (3) > 0.0 * mm / s,
                  "XYZ keeps moving through extrusion stops and restarts");
               T.Assert
                 (Extrusion_Reference_At_Distance (Block'Access, 3, 4.0 * mm)
                  = Extrusion_Reference_At_Distance (Block'Access, 3, 6.0 * mm),
                  "The travel section contains a complete E stop");
            elsif Scenario = 2 then
               T.Assert
                 (Block.Corner_Velocity_Limits (2) = 0.0 * mm / s
                  and then Block.Corner_Velocity_Limits (3) = 0.0 * mm / s,
                  "A zero E allowance forces safe stops at density discontinuities");
            elsif Scenario in 3 .. 4 then
               T.Assert
                 (abs (Block.Extrusion_Reference_Positions (3) - Block.Extrusion_Reference_Positions (2) + 3.0 * mm)
                  < 1.0E-12 * mm,
                  "E-only retraction retains its complete commanded displacement");
               T.Assert
                 (abs (Block.Extrusion_Reference_Positions (4) - Block.Extrusion_Reference_Positions (3) - 10.0 * mm)
                  < 1.0E-12 * mm,
                  "An E-dominated move retains its extrusion after a retraction");
            end if;
         end loop;
      end loop;
   end Test_Extrusion_Stops_And_Dominated_Moves;

   procedure Test_Extrusion_Transition_Locality (T : in out Trendy_Test.Operation'Class) is
      type Locality_Mode is (Jumps, Default_Smooth, Smooth_All);
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      for Mode in Locality_Mode loop
         for Scenario in 1 .. 4 loop
            declare
               Block    : aliased Execution_Block (4);
               Job_Time : Time := 0.0 * s;
               Smoothed : constant Boolean := Mode = Smooth_All;
               --  Travel moves are smoothed only in Smooth_All; the default ratios step E's velocity into them.
            begin
               Reset_Early_Limiter_Block (Block);
               case Mode is
                  when Jumps          =>
                     Block.Params.Extrusion_Cornering := Velocity_Jump (1.0 * mm / s);

                  when Default_Smooth =>
                     null;

                  when Smooth_All     =>
                     Block.Params.Extrusion_Cornering := Smooth_Every_Change;
               end case;
               Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
               Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
               Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
               Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
               Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
               Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
               Block.Params.Axial_Velocity_Maxes (E_Axis) := 5.0 * mm / s;
               Block.Params.Axial_Acceleration_Maxes (E_Axis) := 50.0 * mm / s**2;
               Block.Params.Axial_Jerk_Maxes (E_Axis) := 500.0 * mm / s**3;
               Block.Params.Axial_Snap_Maxes (E_Axis) := 5000.0 * mm / s**4;
               Block.Params.Axial_Crackle_Maxes (E_Axis) := 50000.0 * mm / s**5;
               Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 1.0 * mm];
               Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 1.0 * mm;
               Block.Original_Segment_Feedrates := [others => 30.0 * mm / s];
               if Scenario = 1 then
                  Block.Corners :=
                    [1 => [others => 0.0 * mm],
                     2 => [X_Axis => 9.5 * mm, E_Axis => 0.95 * mm, others => 0.0 * mm],
                     3 => [X_Axis => 10.0 * mm, E_Axis => 0.96 * mm, others => 0.0 * mm],
                     4 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 1.96 * mm, others => 0.0 * mm]];
               elsif Scenario = 2 then
                  Block.Corners :=
                    [1 => [others => 0.0 * mm],
                     2 => [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
                     3 => [X_Axis => 10.0 * mm, Y_Axis => 0.5 * mm, E_Axis => 1.01 * mm, others => 0.0 * mm],
                     4 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 1.96 * mm, others => 0.0 * mm]];
               elsif Scenario = 3 then
                  Block.Corners :=
                    [1 => [others => 0.0 * mm],
                     2 => [X_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
                     3 => [X_Axis => 20.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
                     4 => [X_Axis => 30.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm]];
               else
                  Block.Corners :=
                    [1 => [others => 0.0 * mm],
                     2 => [X_Axis => 0.0 * mm, E_Axis => -0.4 * mm, others => 0.0 * mm],
                     3 => [X_Axis => 0.2 * mm, E_Axis => 0.6 * mm, others => 0.0 * mm],
                     4 => [X_Axis => 2.2 * mm, E_Axis => 0.8 * mm, others => 0.0 * mm]];
               end if;
               Normalize_And_Blend (Block, Motor_Map, Workspace);
               Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
               --  Exercise density changes on the retained geometry before allowing the duration optimizer to choose
               --  stops.
               Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
               for I in Block.Primitives'Range loop
                  Job_Time := Job_Time + Segment_Time (Block'Access, I);
               end loop;
               T.Assert
                 (Job_Time < 10.0 * s,
                  "Local E changes must not cause tens of seconds of crawling; scenario"
                  & Scenario'Image
                  & ", duration"
                  & Job_Time'Image);
               if Scenario <= 2 then
                  T.Assert
                    (Block.Corner_Velocity_Limits (2) > 0.0 * mm / s
                     and then Block.Corner_Velocity_Limits (3) > 0.0 * mm / s,
                     "Slicer compensation does not introduce XYZ stops");
               end if;
               if Scenario = 3 then
                  --  E velocity jumps leave the travel entirely to XYZ. Smoothed E keeps flowing into the travel,
                  --  which then shares E's limits until E settles.
                  T.Assert
                    (Smoothed or else Block.Profile_Crackles (3) > 0.99 * Block.Params.Axial_Crackle_Maxes (X_Axis),
                     "Travel retains the XYZ crackle budget next to the E velocity jumps");
                  T.Assert
                    ((Segment_Pos_At_Time (Block'Access, 3, Segment_Time (Block'Access, 3) / 2.0 + 1.0E-5 * s) (X_Axis)
                      - Segment_Pos_At_Time (Block'Access, 3, Segment_Time (Block'Access, 3) / 2.0) (X_Axis))
                     / (1.0E-5 * s)
                     > 10.0 * mm / s,
                     "The travel section accelerates between the E changes");
                  T.Assert
                    (Smoothed
                     or else
                       abs (Segment_Pos_At_Time (Block'Access, 3, Segment_Time (Block'Access, 3) / 2.0) (E_Axis)
                            - 2.0 * mm)
                       < 1.0E-10 * mm,
                     "E remains stopped during the travel section");
               end if;
               Plan_Kinematics (Block, Motor_Map, Workspace);
               declare
                  Selected_Time : Time := 0.0 * s;
               begin
                  for I in Block.Primitives'Range loop
                     Selected_Time := @ + Segment_Time (Block'Access, I);
                  end loop;
                  T.Assert
                    (Selected_Time <= Job_Time,
                     "Duration selection may introduce stops only when the complete trajectory is faster");
               end;
               if Smoothed then
                  Check_Executed_Extrusion (T, Block, "Smoothed locality scenario" & Scenario'Image);
               end if;
               if Mode = Default_Smooth and then Scenario = 3 then
                  T.Assert
                    (Block.Extrusion_Transitions (2).Half_Width = 0.0 * mm
                     and then Block.Extrusion_Transitions (3).Half_Width = 0.0 * mm,
                     "The default ratios do not smooth into or out of a travel move");
               end if;
            end;
         end loop;
      end loop;
   end Test_Extrusion_Transition_Locality;

   procedure Test_Fixed_Geometry_Region_Boundary (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (5);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Job_Time  : Time := 0.0 * s;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 200.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 3000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 1.0E5 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 5.0E6 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 5.0E8 * mm / s**5];
      Block.Params.Cornering := (Kind => Sharp_SCV, Sharp_SCV_Params => (Square_Corner_Velocity => 0.0 * mm / s));
      Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 40.0 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 40.0 * mm, others => 0.0 * mm],
         [Y_Axis => 40.0 * mm, others => 0.0 * mm],
         [others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      T.Assert
        ((for all V of Block.Limited_Segment_Feedrates => abs (V - 199.8 * mm / s) < 1.0E-9 * mm / s),
         "The square starts with the expected axial feedrate limit");
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert
        ((for all V of Block.Limited_Segment_Feedrates => abs (V - 199.8 * mm / s) < 1.0E-9 * mm / s),
         "Boundary roundoff must not halve the square's feedrates; first segment"
         & Block.Limited_Segment_Feedrates (2)'Image);
      for I in Block.Primitives'Range loop
         T.Assert (Workspace.Planning_Attempts (I) = 0, "The boundary profile needs no recovery attempts");
         Job_Time := Job_Time + Segment_Time (Block'Access, I);
         declare
            End_Time   : constant Time := Segment_Time (Block'Access, I);
            Before_End : constant Time := Time'Adjacent (End_Time, 0.0 * s);
         begin
            --  At End_Time the executor substitutes the requested endpoint. Inspect the previous representable
            --  time too, otherwise that substitution could conceal an erroneous profile and a position jump.
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, I, Before_End) - Block.Corners (I)) < 1.0E-10 * mm,
               "The executed square approaches each endpoint without a position jump");
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, I, End_Time) - Block.Corners (I)) < 1.0E-10 * mm,
               "The executed square reaches each requested endpoint");
         end;
      end loop;
      T.Assert (Job_Time < 1.4 * s, "The stopped 40 mm square retains its expected duration");
   end Test_Fixed_Geometry_Region_Boundary;

   procedure Test_Extrusion_Position_Bounds (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
      Block.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Block.Params.Bounds.Lower_E := 0.0 * mm;
      Block.Params.Bounds.Upper_E := 2.0 * mm;
      Block.Corners :=
        [1 => [others => 0.0 * mm],
         2 => [X_Axis => 10.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
         3 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
         4 => [X_Axis | Y_Axis => 10.0 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      T.Assert
        ((for all Transition of Block.Corner_Transitions => Policy (Transition) = Hard_Stop),
         "Infeasible shortened extrusion falls back to the original path with stops");
      for I in Block.Corners'Range loop
         T.Assert
           (Block.Extrusion_Reference_Positions (I) = Block.Corners (I) (E_Axis),
            "Unblending preserves the original in-bounds extrusion coordinates");
      end loop;
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Plan_Kinematics (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corners (3) (E_Axis) = 2.0 * mm and then Block.Params.Bounds.Upper_E = 2.0 * mm,
         "The geometry pass restores commanded coordinates and bounds even when extrusion is infeasible");
      Block.Params.Bounds.Lower_E := -1.0 * mm;
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      for I in Block.Primitives'Range loop
         for K in 0 .. 100 loop
            declare
               P : constant Position :=
                 Point_At_Segment_Distance
                   (Block'Access, I, Segment_Total_Distance (Block'Access, I) * (Dimensionless (K) / 100.0));
            begin
               T.Assert
                 (P (E_Axis) in Block.Params.Bounds.Lower_E .. Block.Params.Bounds.Upper_E,
                  "The feasible corrected extrusion stays within E position bounds");
            end;
         end loop;
      end loop;
   end Test_Extrusion_Position_Bounds;

   procedure Test_Extrusion_Seam_Bound_Roundoff (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (3);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Unblended : Block_Segment_Lengths (1 .. 3);
   begin
      T.Register;
      --  Blend_Blocks gives the blender a seam whose references it integrates without the normalizer's clamp. Here
      --  printing meets a retraction to the lower bound at a stopped density change, and the integrated reference
      --  ends an ulp below the bound that the commanded corner meets exactly.
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
      Block.Params.Extrusion_Cornering := (Kind => Instantaneous_Velocity_Change, Velocity_Change_Max => 0.0 * mm / s);
      Block.Params.Bounds.Lower_E := -2.31 * mm;
      Block.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Block.Corners :=
        [[X_Axis => -42.877 * mm, E_Axis => -1.66889 * mm, others => 0.0 * mm],
         [E_Axis => 0.03324 * mm, others => 0.0 * mm],
         [Y_Axis => 13.502 * mm, E_Axis => -2.31 * mm, others => 0.0 * mm]];
      Workspace.Unblended_Extrusion_Positions (1) := Block.Corners (1) (E_Axis);
      for I in Block.Primitives'Range loop
         Workspace.Unblended_Segment_Lengths (I) := Primitive_Length (Block'Access, I);
         Block.Extrusion_Densities (I) :=
           (Block.Corners (I) (E_Axis) - Block.Corners (I - 1) (E_Axis)) / Workspace.Unblended_Segment_Lengths (I);
         Workspace.Unblended_Extrusion_Positions (I) :=
           Workspace.Unblended_Extrusion_Positions (I - 1)
           + Block.Extrusion_Densities (I) * Workspace.Unblended_Segment_Lengths (I);
      end loop;
      Unblended := Workspace.Unblended_Extrusion_Positions (1 .. 3);
      T.Assert
        (Unblended (3) < Block.Params.Bounds.Lower_E and then Block.Corners (3) (E_Axis) = Block.Params.Bounds.Lower_E,
         "The fixture's integrated reference rounds below the bound its commanded corner meets");
      Tested_Corner_Blender.Run (Block, Motor_Map, Workspace);
      T.Assert
        ((for all Transition of Block.Corner_Transitions => Policy (Transition) = Hard_Stop),
         "A roundoff bound violation falls back to the original path with stops");
      T.Assert
        ((for all I in Block.Corners'Range => Block.Extrusion_Reference_Positions (I) = Unblended (I)),
         "The stopped fallback keeps the unshortened references instead of retrying with them");
   end Test_Extrusion_Seam_Bound_Roundoff;

   procedure Test_Extrusion_Workspace_Reuse (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace  : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Motor_Map  : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Printing   : aliased Execution_Block (4);
      Retraction : aliased Execution_Block (2);
      Durations  : array (Finishing_Corners_Index range 2 .. 4) of Time;
      Positions  : array (Finishing_Corners_Index range 2 .. 4, Natural range 0 .. 32) of Position;

      procedure Plan (Block : aliased in out Execution_Block);
      procedure Assert_Printing_Unchanged;

      procedure Plan (Block : aliased in out Execution_Block) is
      begin
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Kinematics (Block, Motor_Map, Workspace);
      end Plan;

      procedure Assert_Printing_Unchanged is
      begin
         for I in Durations'Range loop
            T.Assert
              (Segment_Time (Printing'Access, I) = Durations (I),
               "Queued block timing is independent of the reused planning workspace");
            for J in Positions'Range (2) loop
               T.Assert
                 (Segment_Pos_At_Time (Printing'Access, I, Durations (I) * Dimensionless (J) / 32.0)
                  = Positions (I, J),
                  "Queued XYZ and E trajectories are independent of the reused planning workspace");
            end loop;
         end loop;
      end Assert_Printing_Unchanged;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Printing);
      Printing.Params.Ignore_E_In_XYZE := True;
      Printing.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Printing.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Printing.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
      Printing.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
      Printing.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
      Printing.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
      Printing.Params.Axial_Velocity_Maxes (E_Axis) := 5.0 * mm / s;
      Printing.Params.Axial_Acceleration_Maxes (E_Axis) := 50.0 * mm / s**2;
      Printing.Params.Axial_Jerk_Maxes (E_Axis) := 500.0 * mm / s**3;
      Printing.Params.Axial_Snap_Maxes (E_Axis) := 5000.0 * mm / s**4;
      Printing.Params.Axial_Crackle_Maxes (E_Axis) := 50000.0 * mm / s**5;
      Printing.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 1.0 * mm];
      Printing.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 1.0 * mm;
      Printing.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Printing.Corners :=
        [1 => [others => 0.0 * mm],
         2 => [X_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
         3 => [X_Axis => 20.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
         4 => [X_Axis => 30.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm]];
      Plan (Printing);
      T.Assert
        (Printing.Corner_Velocity_Limits (2) > 0.0 * mm / s,
         "Workspace-reuse fixture keeps moving through a density change");
      for I in Durations'Range loop
         Durations (I) := Segment_Time (Printing'Access, I);
         for J in Positions'Range (2) loop
            Positions (I, J) := Segment_Pos_At_Time (Printing'Access, I, Durations (I) * Dimensionless (J) / 32.0);
         end loop;
      end loop;

      --  Replan without rerunning geometry construction. The limiter must discard stale planning state while
      --  retaining the densities and corrected reference built by Corner_Blender.
      declare
         Reference : constant Block_Segment_Lengths := Printing.Extrusion_Reference_Positions;
         Densities : constant Block_Extrusion_Densities := Printing.Extrusion_Densities;
      begin
         Workspace.Static_Corner_Limits := [others => 0.0 * mm / s];
         Workspace.Window_Evaluations := [others => [others => <>]];
         Workspace.Planning_Attempts := [others => Natural'Last];
         Plan_Kinematics (Printing, Motor_Map, Workspace);
         T.Assert
           (Printing.Extrusion_Reference_Positions = Reference and then Printing.Extrusion_Densities = Densities,
            "Replanning preserves the extrusion reference and densities");
         Assert_Printing_Unchanged;
      end;

      Reset_Early_Limiter_Block (Retraction);
      Retraction.Params := Printing.Params;
      Retraction.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Retraction.Corners := [1 => [others => 0.0 * mm], 2 => [E_Axis => -2.0 * mm, others => 0.0 * mm]];
      Plan (Retraction);
      T.Assert
        (Segment_Pos_At_Time (Retraction'Access, 2, Segment_Time (Retraction'Access, 2)) = Retraction.Corners (2),
         "A smaller E-only block replaces the previous block's planning state");
      Assert_Printing_Unchanged;

      Workspace.Corner_Derivative_Bounds := [others => <>];
      Workspace.Original_Extrusion_Positions := [others => Length'Last];
      Workspace.Static_Corner_Limits := [others => 0.0 * mm / s];
      Workspace.Window_Evaluations := [others => [others => <>]];
      Workspace.Planning_Attempts := [others => Natural'Last];
      Assert_Printing_Unchanged;
      Plan (Printing);
      Assert_Printing_Unchanged;
   end Test_Extrusion_Workspace_Reuse;

   procedure Test_Profile_Local_Curve_Limits (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Curves    : Block_Corner_Transitions (Block.Corners'Range);
      I         : constant Finishing_Corners_Index := 3;

      procedure Check_Curve_Profile (Part : Profile_End; Window : Profile_Window; Start : Velocity);

      procedure Check_Curve_Profile (Part : Profile_End; Window : Profile_Window; Start : Velocity) is
         Bounds    : constant Unit_Speed_Axial_Derivative_Bounds :=
           Window_Axial_Derivative_Bounds (Block'Access, I, Window);
         V         : constant Velocity := Fast_Velocity_At_Max_Time (Part.Profile.Accel, Part.Max_Crackle, Start);
         A         : Acceleration := 0.0 * mm / s**2;
         J         : Jerk := 0.0 * mm / s**3;
         Peak_Snap : Snap := 0.0 * mm / s**4;
         C         : Crackle := 0.0 * mm / s**5;
         type Ramps is array (1 .. 2) of Feedrate_Profile_Times;
      begin
         --  Evaluate the generator at the known extrema, independently of the planner's peak formulas.
         for Ramp of Ramps'[Part.Profile.Accel, Part.Profile.Decel] loop
            A := Acceleration'Max (A, Acceleration_At_Time (Ramp, Total_Time (Ramp) / 2.0, Part.Max_Crackle));
            J := Jerk'Max (J, Jerk_At_Time (Ramp, 2.0 * Ramp (1) + Ramp (2), Part.Max_Crackle));
            Peak_Snap := Snap'Max (Peak_Snap, Snap_At_Time (Ramp, Ramp (1), Part.Max_Crackle));
            C := Crackle'Max (C, Crackle_At_Time (Ramp, Ramp (1) / 2.0, Part.Max_Crackle));
         end loop;
         for Axis in X_Axis .. Z_Axis loop
            --  The geometric interval bounds and scalar extrema enclose the entire curve profile.
            T.Assert
              (Bounds.Velocity (Axis) * V <= Block.Params.Axial_Velocity_Maxes (Axis),
               "Curve profile respects the axial velocity limit");
            T.Assert
              (Bounds.Acceleration (Axis) * V**2 + Bounds.Velocity (Axis) * A
               <= Block.Params.Axial_Acceleration_Maxes (Axis),
               "Curve profile respects the axial acceleration limit");
            T.Assert
              (Bounds.Jerk (Axis) * V**3 + 3.0 * Bounds.Acceleration (Axis) * V * A + Bounds.Velocity (Axis) * J
               <= Block.Params.Axial_Jerk_Maxes (Axis),
               "Curve profile respects the axial jerk limit");
            T.Assert
              (Bounds.Snap (Axis) * V**4 + 6.0 * Bounds.Jerk (Axis) * V**2 * A
               + 3.0 * Bounds.Acceleration (Axis) * A**2
               + 4.0 * Bounds.Acceleration (Axis) * V * J
               + Bounds.Velocity (Axis) * Peak_Snap
               <= Block.Params.Axial_Snap_Maxes (Axis),
               "Curve profile respects the axial snap limit");
            T.Assert
              (Bounds.Crackle (Axis) * V**5 + 10.0 * Bounds.Snap (Axis) * V**3 * A
               + 15.0 * Bounds.Jerk (Axis) * V * A**2
               + 10.0 * Bounds.Jerk (Axis) * V**2 * J
               + 10.0 * Bounds.Acceleration (Axis) * A * J
               + 5.0 * Bounds.Acceleration (Axis) * V * Peak_Snap
               + Bounds.Velocity (Axis) * C
               <= Block.Params.Axial_Crackle_Maxes (Axis),
               "Curve profile respects the axial crackle limit");
         end loop;
      end Check_Curve_Profile;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
      Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
      --  Benchy travel segment 11749 and its neighbours. With zero E deviation, the speed ceiling of a 0.0002 mm
      --  curved end must not cap the entire 34 mm segment.
      Block.Corners :=
        [[117.5 * mm, 103.215 * mm, 9.0 * mm, 0.0 * mm],
         [118.367 * mm, 102.597 * mm, 9.0 * mm, 0.04497 * mm],
         [103.45 * mm, 133.676 * mm, 9.0 * mm, 0.04497 * mm],
         [103.545 * mm, 133.465 * mm, 9.0 * mm, 0.05473 * mm]];
      --  Construct the curves with E velocity jumps, so no E transitions are planned around the stops made below.
      Block.Params.Extrusion_Cornering := Velocity_Jump (1.0 * mm / s);
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Curves := Block.Corner_Transitions;
      --  Tighten E after constructing the curves to exercise timing of a retained curve with a mandatory stop. The
      --  normal pipeline constructs a sharp corner when the allowance is zero from the outset.
      Block.Params.Extrusion_Cornering := Velocity_Jump (0.0 * mm / s);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      --  This fixture checks profiles on retained curves; duration-based geometry selection is tested separately.
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert (Block.Profile_Ends (I).Enabled, "A long primitive gets profiles separate from its tight curved ends");
      T.Assert (Block.Corner_Transitions = Curves, "Local profile limits preserve the blended XYZ geometry");
      T.Assert
        (Block.Corner_Velocity_Limits (I - 1) = 0.0 * mm / s and then Block.Corner_Velocity_Limits (I) = 0.0 * mm / s,
         "Zero E velocity-change allowance still stops at density changes");
      T.Assert
        (Segment_Time (Block'Access, I) < 0.3 * s,
         "Local profiles and actual derivative budgets avoid throttling the travel move");
      T.Assert
        (Fast_Velocity_At_Max_Time
           (Block.Feedrate_Profiles (I).Accel,
            Block.Profile_Crackles (I),
            Central_Profile_Start_Velocity (Block'Access, I))
         > 10.0 * mm / s,
         "The retained primitive accelerates above the curved end's speed ceiling");
      declare
         Ends             : constant Profile_End_Pair := Block.Profile_Ends (I);
         Prefix_Time      : constant Time := Segment_Prefix_Time (Block'Access, I);
         Central_End_Time : constant Time := Prefix_Time + Total_Time (Block.Feedrate_Profiles (I));
         Epsilon          : constant Time := 1.0E-8 * s;
         type Join_Times is array (1 .. 2) of Time;
      begin
         Check_Curve_Profile (Ends.Prefix, (0.0 * mm, Block.Profile_Windows (I).Start_Distance), 0.0 * mm / s);
         Check_Curve_Profile
           (Ends.Suffix,
            (Block.Profile_Windows (I).Start_Distance + Block.Profile_Windows (I).Distance,
             Segment_End_Transition_Distance (Block'Access, I)),
            Ends.Suffix.Boundary_Velocity);
         for Join of Join_Times'[Prefix_Time, Central_End_Time] loop
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, I, Join + Epsilon)
                    - Segment_Pos_At_Time (Block'Access, I, Join - Epsilon))
               < 1.0E-5 * mm,
               "Generated profile joins are continuous in executed position");
            T.Assert
              (abs (Segment_Vel_Ratio_At_Time (Block'Access, I, Join + Epsilon)
                    - Segment_Vel_Ratio_At_Time (Block'Access, I, Join - Epsilon))
               < 1.0E-8,
               "Generated profile joins are continuous in executed velocity");
         end loop;
         T.Assert
           (abs (Velocity_At_Time (Ends.Prefix.Profile, Prefix_Time, Ends.Prefix.Max_Crackle, 0.0 * mm / s)
                 - Ends.Prefix.Boundary_Velocity)
            < 1.0E-8 * mm / s,
            "Prefix reaches the central profile's start velocity");
         T.Assert
           (abs (Velocity_At_Time
                   (Block.Feedrate_Profiles (I),
                    Total_Time (Block.Feedrate_Profiles (I)),
                    Block.Profile_Crackles (I),
                    Ends.Prefix.Boundary_Velocity)
                 - Ends.Suffix.Boundary_Velocity)
            < 1.0E-8 * mm / s,
            "Central profile reaches the suffix's start velocity");
      end;
      --  A positive allowance lets the curved ends move through their E velocity jumps.
      Block.Params.Extrusion_Cornering := Velocity_Jump (1.0 * mm / s);
      Plan_Fixed_Geometry (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corner_Velocity_Limits (I - 1) > 0.0 * mm / s and then Block.Corner_Velocity_Limits (I) > 0.0 * mm / s,
         "The local-profile fixture moves through both density changes");
      T.Assert (Segment_Time (Block'Access, I) < 0.3 * s, "Moving density changes do not throttle the travel move");
   end Test_Profile_Local_Curve_Limits;

   procedure Test_Profile_Recovery (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (3);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Result    : Profile_Planning_Result;
      Rejected  : Boolean := False;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1000000.0 * mm / s**5];
      Block.Original_Segment_Feedrates := [others => 30.0 * mm / s];
      Block.Params.Ignore_E_In_XYZE := False;
      Block.Corners :=
        [1 => [others => 0.0 * mm],
         2 => [X_Axis => 10.0 * mm, E_Axis => 2.0 * mm, others => 0.0 * mm],
         3 => [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 3.0 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      declare
         Normalized_Feedrates : constant Block_Segment_Feedrates := Block.Original_Segment_Feedrates;
      begin
         --  Model an exhausted conservative bound for the blended path. Profile selection must report the
         --  failed segment; recovery must rebuild a certifiable original path rather than accept stale profiles.
         Block.Limited_Segment_Feedrates := [others => 0.0 * mm / s];
         Tested_Kinematic_Limiter.Run (Block, Motor_Map, Workspace);
         Tested_Profile_Generator.Run (Block, Motor_Map, Workspace.Window_Evaluations, Result);
         T.Assert (not Result.Valid, "Profile exhaustion is reported for retry");
         Plan_Kinematics (Block, Motor_Map, Workspace);
         T.Assert
           (Block.Original_Segment_Feedrates = Normalized_Feedrates,
            "Geometry recovery does not normalize programmed feedrates twice");
         T.Assert
           ((for all Transition of Block.Corner_Transitions => Policy (Transition) = Hard_Stop),
            "Exhausted blended profiles recover to the original path with stops");
         T.Assert
           ((for all Speed of Block.Corner_Velocity_Limits => Speed = 0.0 * mm / s),
            "The conservative fallback stops at every boundary");
         for I in Block.Primitives'Range loop
            T.Assert (Segment_Time (Block'Access, I) > 0.0 * s, "Recovery generates a traversable profile");
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I)) - Block.Corners (I))
               < 1.0E-10 * mm,
               "Recovery reaches the commanded endpoint");
         end loop;
      end;

      --  A stationary start cannot produce positive E motion with zero permitted E acceleration. Recovery
      --  must terminate with an error rather than silently waive the limit or return a partial block.
      Block.Params.Axial_Acceleration_Maxes (E_Axis) := 0.0 * mm / s**2;
      begin
         Plan_Kinematics (Block, Motor_Map, Workspace);
      exception
         when Constraint_Error =>
            Rejected := True;
      end;
      T.Assert (Rejected, "Impossible limits remain an error after bounded recovery");
      T.Assert
        (Block.Params.Axial_Acceleration_Maxes (E_Axis) = 0.0 * mm / s**2,
         "Recovery never weakens the configured E limits");
   end Test_Profile_Recovery;

   procedure Test_Profile_Numeric_Recovery (T : in out Trendy_Test.Operation'Class) is
      Params : constant Kinematic_Parameters := (others => <>);
      Eval   : Profile_Window_Evaluation := (others => <>);
      Result : Window_Profile_Result;
   begin
      T.Register;
      Eval.Valid := True;
      Eval.Window.Distance := 1.0E100 * mm;
      Eval.Max_Vel := 1.0E-300 * mm / s;
      Eval.Limits := (1.0 * mm / s**2, 1.0 * mm / s**3, 1.0 * mm / s**4, 1.0 * mm / s**5);
      Result := Profile_At_Peak (Params, Eval, Eval.Max_Vel, Eval.Max_Vel, Eval.Max_Vel);
      T.Assert (not Result.Valid, "An overflowing coast time is rejected within the recovery handler");
      Eval.Window.Distance := 10.0 * mm;
      Eval.Max_Vel := 2.0 * mm / s;
      Eval.Limits := (0.0 * mm / s**2, 0.0 * mm / s**3, 0.0 * mm / s**4, 0.0 * mm / s**5);
      Result := Profile_At_Peak (Params, Eval, Eval.Max_Vel, Eval.Max_Vel, Eval.Max_Vel);
      T.Assert
        (Result.Valid and then Result.Profile.Coast = 5.0 * s,
         "Zero derivative limits still permit a constant-speed coast");
      T.Assert
        (Endpoint_Delta_V_Distance (0.0 * mm / s, Eval.Max_Vel, Eval.Limits) = Length'Last,
         "An impossible endpoint ramp returns the conservative bound without escaping recovery");
   end Test_Profile_Numeric_Recovery;

   procedure Assert_Window_Profile
     (Params             : Kinematic_Parameters;
      Bounds             : Unit_Speed_Axial_Derivative_Bounds;
      Profile            : Feedrate_Profile;
      C                  : Crackle;
      Start_Vel, End_Vel : Velocity;
      Distance           : Length;
      T                  : in out Trendy_Test.Operation'Class)
   is
      V  : constant Velocity := Fast_Velocity_At_Max_Time (Profile.Accel, C, Start_Vel);
      A  : Acceleration := 0.0 * mm / s**2;
      J  : Jerk := 0.0 * mm / s**3;
      Sn : Snap := 0.0 * mm / s**4;
      Cr : Crackle := 0.0 * mm / s**5;
      type Ramps is array (1 .. 2) of Feedrate_Profile_Times;
   begin
      --  Evaluate the independent scalar derivative functions at their extrema, then enclose the full path
      --  with the chain rule. These checks cover every instant, including between interpolation samples.
      for Ramp of Ramps'[Profile.Accel, Profile.Decel] loop
         A := Acceleration'Max (A, Acceleration_At_Time (Ramp, Total_Time (Ramp) / 2.0, C));
         J := Jerk'Max (J, Jerk_At_Time (Ramp, 2.0 * Ramp (1) + Ramp (2), C));
         Sn := Snap'Max (Sn, Snap_At_Time (Ramp, Ramp (1), C));
         Cr := Crackle'Max (Cr, Crackle_At_Time (Ramp, Ramp (1) / 2.0, C));
      end loop;
      for Axis in Axis_Name loop
         T.Assert (Bounds.Velocity (Axis) * V <= Params.Axial_Velocity_Maxes (Axis), "Axial velocity is certified");
         T.Assert
           (Bounds.Acceleration (Axis) * V**2 + Bounds.Velocity (Axis) * A <= Params.Axial_Acceleration_Maxes (Axis),
            "Axial acceleration is certified");
         T.Assert
           (Bounds.Jerk (Axis) * V**3 + 3.0 * Bounds.Acceleration (Axis) * V * A + Bounds.Velocity (Axis) * J
            <= Params.Axial_Jerk_Maxes (Axis),
            "Axial jerk is certified");
         T.Assert
           (Bounds.Snap (Axis) * V**4 + 6.0 * Bounds.Jerk (Axis) * V**2 * A + 3.0 * Bounds.Acceleration (Axis) * A**2
            + 4.0 * Bounds.Acceleration (Axis) * V * J
            + Bounds.Velocity (Axis) * Sn
            <= Params.Axial_Snap_Maxes (Axis),
            "Axial snap is certified");
         T.Assert
           (Bounds.Crackle (Axis) * V**5 + 10.0 * Bounds.Snap (Axis) * V**3 * A + 15.0 * Bounds.Jerk (Axis) * V * A**2
            + 10.0 * Bounds.Jerk (Axis) * V**2 * J
            + 10.0 * Bounds.Acceleration (Axis) * A * J
            + 5.0 * Bounds.Acceleration (Axis) * V * Sn
            + Bounds.Velocity (Axis) * Cr
            <= Params.Axial_Crackle_Maxes (Axis),
            "Axial crackle is certified");
      end loop;
      T.Assert
        (abs (Distance_At_Time (Profile, Total_Time (Profile), C, Start_Vel) - Distance) < 1.0E-8 * mm,
         "The stretched profile closes its distance");
      T.Assert
        (abs (Velocity_At_Time (Profile, Total_Time (Profile), C, Start_Vel) - End_Vel) < 1.0E-8 * mm / s,
         "The stretched profile preserves its endpoint velocity");
   end Assert_Window_Profile;

   procedure Test_Small_Arc_Headroom (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (2);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      type Radii is array (1 .. 4) of Length;
      Fast_Time : Time := 0.0 * s;
      Eval      : Profile_Window_Evaluation;
      Result    : Window_Profile_Result;
   begin
      T.Register;
      for Radius of Radii'[0.25 * mm, 0.5 * mm, 1.0 * mm, 2.0 * mm] loop
         for Clockwise in Boolean loop
            for Low_Feedrate in Boolean loop
               Reset_Early_Limiter_Block (Block);
               Block.Params.Ignore_E_In_XYZE := True;
               Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
               Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
               Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
               Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
               Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
               Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
               Block.Corners :=
                 [[X_Axis => Radius, others => 0.0 * mm],
                  [Y_Axis => (if Clockwise then -Radius else Radius), others => 0.0 * mm]];
               Block.Primitives (2) :=
                 Make_Helix_Primitive (Block.Corners (1), Block.Corners (2), [others => 0.0 * mm], Clockwise);
               Block.Original_Segment_Feedrates := [others => (if Low_Feedrate then 30.0 else 250.0) * mm / s];
               Normalize_And_Blend (Block, Motor_Map, Workspace);
               Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
               Plan_Kinematics (Block, Motor_Map, Workspace);
               T.Assert (not Block.Profile_Ends (2).Enabled, "A standalone arc gets the general profile solver");
               T.Assert (Segment_Time (Block'Access, 2) < 0.15 * s, "Small arcs retain useful ramp headroom");
               if Low_Feedrate then
                  T.Assert
                    (Fast_Time <= 1.01 * Segment_Time (Block'Access, 2),
                     "Increasing the speed request cannot cause the former small-arc slowdown");
               else
                  Fast_Time := Segment_Time (Block'Access, 2);
               end if;
               Assert_Window_Profile
                 (Block.Params,
                  Window_Axial_Derivative_Bounds (Block'Access, 2, Block.Profile_Windows (2)),
                  Block.Feedrate_Profiles (2),
                  Block.Profile_Crackles (2),
                  0.0 * mm / s,
                  0.0 * mm / s,
                  Segment_Total_Distance (Block'Access, 2),
                  T);
               T.Assert
                 (abs (Segment_Pos_At_Time (Block'Access, 2, Segment_Time (Block'Access, 2)) - Block.Corners (2))
                  < 1.0E-8 * mm,
                  "Small arcs reach their commanded endpoint");
            end loop;
         end loop;
      end loop;
      --  Coasting at the curvature ceiling must remain possible; there is no unconditional speed haircut.
      Eval :=
        Evaluate_Profile_Window
          (Block'Access, Motor_Map, 2, (0.0 * mm, Segment_Total_Distance (Block'Access, 2)), 250.0 * mm / s);
      Result := Generate_Window_Profile (Block.Params, Eval, Eval.Max_Vel, Eval.Max_Vel);
      T.Assert (Result.Valid, "Constant speed at the full certified ceiling remains feasible");
      T.Assert
        (abs (Total_Time (Result.Profile) - Eval.Window.Distance / Eval.Max_Vel) < 1.0E-10 * s,
         "A coasting arc keeps its full speed");
      Assert_Window_Profile
        (Block.Params,
         Eval.Bounds,
         Result.Profile,
         Result.Max_Crackle,
         Eval.Max_Vel,
         Eval.Max_Vel,
         Eval.Window.Distance,
         T);
   end Test_Small_Arc_Headroom;

   procedure Test_Small_Arc_Lookahead (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace       : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block           : aliased Execution_Block (3);
      Motor_Map       : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Planning_Result : Profile_Planning_Result;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
      Block.Corners :=
        [[X_Axis => 1.0 * mm, others => 0.0 * mm],
         [Y_Axis => 1.0 * mm, others => 0.0 * mm],
         [X_Axis => -1.0 * mm, others => 0.0 * mm]];
      Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
      for I in Block.Primitives'Range loop
         Block.Primitives (I) :=
           Make_Helix_Primitive (Block.Corners (I - 1), Block.Corners (I), [others => 0.0 * mm], False);
      end loop;
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Tested_Kinematic_Limiter.Run (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corner_Velocity_Limits (2) > 30.0 * mm / s,
         "Forward and reverse lookahead use the headroom at the reachable speed");
      declare
         Junction : constant Velocity := Block.Corner_Velocity_Limits (2);
      begin
         Tested_Profile_Generator.Run (Block, Motor_Map, Workspace.Window_Evaluations, Planning_Result);
         T.Assert (Planning_Result.Valid, "Generation can realize the speeds certified by lookahead without retry");
         T.Assert (Block.Corner_Velocity_Limits (2) = Junction, "Profile generation preserves the lookahead junction");
         for I in Block.Primitives'Range loop
            T.Assert (not Block.Profile_Ends (I).Enabled, "Tangent-continuous arcs need no corner blend");
            Assert_Window_Profile
              (Block.Params,
               Window_Axial_Derivative_Bounds (Block'Access, I, Block.Profile_Windows (I)),
               Block.Feedrate_Profiles (I),
               Block.Profile_Crackles (I),
               Block.Corner_Velocity_Limits (I - 1),
               Block.Corner_Velocity_Limits (I),
               Segment_Total_Distance (Block'Access, I),
               T);
         end loop;
      end;
   end Test_Small_Arc_Lookahead;

   procedure Test_Small_Arc_Junction_Continuity (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (3);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      type Junction_Case is (Line_To_Arc, Arc_To_Line, Different_Radii, Reversing_Curvature, Same_Circle);
      type Families is array (Positive range <>) of Cornering_Kind;
      Center    : constant Position := [Y_Axis => 0.5 * mm, others => 0.0 * mm];
   begin
      T.Register;
      for Family of Families'[Stereographic, Biarc, Sharp_SCV] loop
         for Allow_Deviation in Boolean loop
            for Junction in Junction_Case loop
               Reset_Early_Limiter_Block (Block);
               Block.Params.Ignore_E_In_XYZE := True;
               case Family is
                  when Stereographic =>
                     Block.Params.Cornering := (Kind => Stereographic, others => <>);

                  when Biarc         =>
                     Block.Params.Cornering := (Kind => Biarc, others => <>);

                  when Sharp_SCV     =>
                     Block.Params.Cornering := (Kind => Sharp_SCV, others => <>);

                  when others        =>
                     raise Program_Error;
               end case;
               if Family = Stereographic then
                  Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes :=
                    [others => (if Allow_Deviation then 0.02 else 0.0) * mm];
               end if;
               Block.Original_Segment_Feedrates := [others => 50.0 * mm / s];
               Block.Corners :=
                 [[X_Axis => -0.5 * mm, Y_Axis => 0.5 * mm, others => 0.0 * mm],
                  [others => 0.0 * mm],
                  [X_Axis | Y_Axis => 0.5 * mm, others => 0.0 * mm]];
               Block.Primitives (2) := Make_Helix_Primitive (Block.Corners (1), Block.Corners (2), Center, False);
               Block.Primitives (3) := Make_Helix_Primitive (Block.Corners (2), Block.Corners (3), Center, False);
               case Junction is
                  when Line_To_Arc         =>
                     Block.Corners (1) := [X_Axis => -1.0 * mm, others => 0.0 * mm];
                     Block.Primitives (2) := Make_Line_Primitive;

                  when Arc_To_Line         =>
                     Block.Corners (3) := [X_Axis => 1.0 * mm, others => 0.0 * mm];
                     Block.Primitives (3) := Make_Line_Primitive;

                  when Different_Radii     =>
                     Block.Corners (3) := [X_Axis | Y_Axis => 1.0 * mm, others => 0.0 * mm];
                     Block.Primitives (3) :=
                       Make_Helix_Primitive
                         (Block.Corners (2), Block.Corners (3), [Y_Axis => 1.0 * mm, others => 0.0 * mm], False);

                  when Reversing_Curvature =>
                     Block.Corners (3) (Y_Axis) := -0.5 * mm;
                     Block.Primitives (3) :=
                       Make_Helix_Primitive
                         (Block.Corners (2), Block.Corners (3), [Y_Axis => -0.5 * mm, others => 0.0 * mm], True);

                  when Same_Circle         =>
                     null;
               end case;
               Normalize_And_Blend (Block, Motor_Map, Workspace);
               if Family /= Stereographic or else Junction = Same_Circle then
                  T.Assert
                    (Policy (Block.Corner_Transitions (2)) = Passthrough,
                     "Compatible jets and families permitting curvature jumps retain passthroughs");
               elsif Allow_Deviation then
                  T.Assert
                    (Policy (Block.Corner_Transitions (2)) /= Passthrough,
                     "Matching tangents cannot bypass a curvature discontinuity in the bounded-crackle family");
               else
                  T.Assert
                    (Policy (Block.Corner_Transitions (2)) = Hard_Stop,
                     "A curvature discontinuity requires a stop when no geometric deviation is permitted");
               end if;
            end loop;
         end loop;
      end loop;
   end Test_Small_Arc_Junction_Continuity;

   procedure Test_Curved_Window_Consistency (T : in out Trendy_Test.Operation'Class) is
      Params        : Kinematic_Parameters := (others => <>);
      Eval          : Profile_Window_Evaluation;
      Solution      : Window_Profile_Result;
      type Values is array (Positive range <>) of Dimensionless;
      Start, Finish : Velocity;
   begin
      T.Register;
      Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
      for Radius of Values'[0.01, 0.25, 1.0, 2.0, 100.0] loop
         Eval := (Valid => True, Curved => True, others => <>);
         Eval.Bounds :=
           (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
            Acceleration => [X_Axis | Y_Axis => 1.0 / (Radius * mm), others => 0.0 / mm],
            Jerk         => [X_Axis | Y_Axis => 1.0 / (Radius * mm)**2, others => 0.0 / mm**2],
            Snap         => [X_Axis | Y_Axis => 1.0 / (Radius * mm)**3, others => 0.0 / mm**3],
            Crackle      => [X_Axis | Y_Axis => 1.0 / (Radius * mm)**4, others => 0.0 / mm**4]);
         Eval.Limits :=
           Mixed_Derivative_Limits (Params, (Velocity => Eval.Bounds.Velocity, others => <>), 250.0 * mm / s).Limits;
         Eval.Max_Vel := Constant_Speed_Axial_Ceiling (Params, Eval.Bounds, 250.0 * mm / s);
         for Span of Values'[0.000001, 0.001, 0.1, 1.0, 3.0] loop
            Eval.Window.Distance := Span * Radius * mm;
            for Fraction of Values'[0.0, 0.1, 0.9, 0.999] loop
               Start := Fraction * Eval.Max_Vel;
               Finish := Reachable_Window_Velocity (Params, Eval, Start);
               for Reverse_Direction in Boolean loop
                  Solution :=
                    Generate_Window_Profile
                      (Params,
                       Eval,
                       (if Reverse_Direction then Finish else Start),
                       (if Reverse_Direction then Start else Finish));
                  T.Assert (Solution.Valid, "Lookahead must be realizable in either direction");
                  Assert_Window_Profile
                    (Params,
                     Eval.Bounds,
                     Solution.Profile,
                     Solution.Max_Crackle,
                     (if Reverse_Direction then Finish else Start),
                     (if Reverse_Direction then Start else Finish),
                     Eval.Window.Distance,
                     T);
               end loop;
            end loop;
         end loop;
      end loop;
   end Test_Curved_Window_Consistency;

   procedure Test_Small_Arc_Chain (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace     : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block         : aliased Execution_Block (4);
      Motor_Map     : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Result        : Profile_Planning_Result;
      type Seed_Type is mod 2**32;
      Seed          : Seed_Type := 1234567;
      function Random return Dimensionless is
      begin
         Seed := 1664525 * Seed + 1013904223;
         return Dimensionless (Seed) / Dimensionless (Seed_Type'Last);
      end Random;
      Phase         : Dimensionless;
      Radius, Scale : Dimensionless;
   begin
      T.Register;
      for Trial in 1 .. 1000 loop
         Reset_Early_Limiter_Block (Block);
         Radius := 0.25 + 1.75 * Random;
         Scale := (if Trial mod 2 = 0 then 0.0001 else 1.0);
         Block.Params.Ignore_E_In_XYZE := True;
         Block.Params.Tangential_Velocity_Max := 250.0 * Scale * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 250.0 * Scale * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * Scale**2 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * Scale**3 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * Scale**4 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * Scale**5 * mm / s**5];
         Phase := 0.0;
         for I in Block.Corners'Range loop
            Block.Corners (I) :=
              [X_Axis => Radius * Dimensionless_Math.Cos (Phase) * mm,
               Y_Axis => Radius * Dimensionless_Math.Sin (Phase) * mm,
               others => 0.0 * mm];
            Phase := Phase + 0.001 + 1.0 * Random**3;
            if I > Block.Corners'First then
               Block.Primitives (I) :=
                 Make_Helix_Primitive (Block.Corners (I - 1), Block.Corners (I), [others => 0.0 * mm], False);
               Block.Original_Segment_Feedrates (I) := (1.0 + 249.0 * Random) * Scale * mm / s;
            end if;
         end loop;
         Normalize_And_Blend (Block, Motor_Map, Workspace);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Tested_Kinematic_Limiter.Run (Block, Motor_Map, Workspace);
         Tested_Profile_Generator.Run (Block, Motor_Map, Workspace.Window_Evaluations, Result);
         T.Assert (Result.Valid, "Chain generation realizes lookahead" & Trial'Image);
      end loop;
   end Test_Small_Arc_Chain;

   procedure Test_Split_Profile_Endpoint_Continuity (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace              : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block                  : aliased Execution_Block (4);
      Motor_Map              : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Start_Speed, End_Speed : Velocity;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 500.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 500.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes :=
        [X_Axis => 2250.0 * mm / s**2, Y_Axis => 150.0 * mm / s**2, others => 5000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes :=
        [X_Axis => 36000.0 * mm / s**3, Y_Axis => 1800.0 * mm / s**3, others => 500000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes :=
        [X_Axis => 1200000.0 * mm / s**4, Y_Axis => 10000000.0 * mm / s**4, others => 500000000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes :=
        [X_Axis => 18000000000.0 * mm / s**5,
         Y_Axis => 35000000000000.0 * mm / s**5,
         others => 500000000000.0 * mm / s**5];
      Block.Params.Cornering := (Kind => Biarc, others => <>);
      Block.Params.Cornering.Biarc_Params.Axial_Deviation_Maxes := [others => 0.1 * mm];
      Block.Params.Cornering.Biarc_Params.Corner_Miss_Distance_Max := 0.1 * mm;
      Block.Original_Segment_Feedrates := [300.0 * mm / s, 250.0 * mm / s, 20.0 * mm / s];
      Block.Corners :=
        [[X_Axis => -10.0 * mm, others => 0.0 * mm],
         [others => 0.0 * mm],
         [X_Axis => 0.75 * mm, others => 0.0 * mm],
         [X_Axis => -4.5 * mm, Y_Axis => 8.5 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Plan_Kinematics (Block, Motor_Map, Workspace);
      for I in Block.Primitives'Range loop
         Start_Speed := Block.Original_Segment_Feedrates (I) * Segment_Vel_Ratio_At_Time (Block'Access, I, 0.0 * s);
         T.Assert
           (abs (Start_Speed - Block.Corner_Velocity_Limits (I - 1)) < 1.0E-7 * mm / s,
            "An absent prefix cannot change the lookahead junction speed"
            & I'Image
            & Start_Speed'Image
            & Block.Corner_Velocity_Limits (I - 1)'Image);
         End_Speed :=
           Block.Original_Segment_Feedrates (I)
           * Segment_Vel_Ratio_At_Time (Block'Access, I, Segment_Time (Block'Access, I));
         T.Assert
           (abs (End_Speed - Block.Corner_Velocity_Limits (I)) < 1.0E-7 * mm / s,
            "An absent suffix cannot change the lookahead junction speed");
      end loop;
   end Test_Split_Profile_Endpoint_Continuity;

   procedure Test_Split_Profile_Time_Roundoff (T : in out Trendy_Test.Operation'Class) is
      Block     : aliased Execution_Block (4);
      Workspace : aliased Planning_Workspace (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Duration  : Time;
      type Sample_Times is array (Positive range <>) of Time;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Original_Segment_Feedrates := [others => 1.0 * mm / s];
      Block.Corner_Velocity_Limits := [others => 1.0 * mm / s];
      Block.Corners :=
        [[X_Axis => -1.0 * mm, others => 0.0 * mm],
         [others => 0.0 * mm],
         [X_Axis => 0.6 * mm, others => 0.0 * mm],
         [X_Axis => 1.6 * mm, others => 0.0 * mm]];
      Block.Primitive_Distances := [1.0 * mm, 0.6 * mm, 1.0 * mm];
      Block.Profile_Windows (3) := (0.1 * mm, 0.2 * mm);
      Block.Feedrate_Profiles (3) := (Coast => 0.2 * s, others => [others => 0.0 * s]);
      Block.Profile_Ends (3) :=
        (Enabled => True,
         Prefix  =>
           ((Coast => 0.1 * s, others => [others => 0.0 * s]), 0.0 * mm / s**5, 0.0 * mm / s**5, 1.0 * mm / s),
         Suffix  =>
           ((Coast => 0.3 * s, others => [others => 0.0 * s]), 0.0 * mm / s**5, 0.0 * mm / s**5, 1.0 * mm / s));
      Duration := Segment_Time (Block'Access, 3);
      --  The segment is valid throughout; subtracting separately rounded prefix/central times must not
      --  send a local query past the suffix's endpoint (0.1 + 0.2 + 0.3 does not round back to 0.3).
      for Boundary of Sample_Times'[0.1 * s, 0.1 * s + 0.2 * s, Duration] loop
         for Elapsed of
           Sample_Times'
             [Time'Adjacent (Boundary, 0.0 * s), Boundary, Time'Min (Duration, Time'Adjacent (Boundary, Time'Last))]
         loop
            T.Assert
              (abs (Segment_Vel_Ratio_At_Time (Block'Access, 3, Elapsed) - 1.0) < 1.0E-12,
               "Valid split-profile boundary queries preserve velocity");
            T.Assert
              (abs (Segment_Pos_At_Time (Block'Access, 3, Elapsed) (X_Axis) - Elapsed * mm / s) < 1.0E-12 * mm,
               "Valid split-profile boundary queries preserve position");
         end loop;
      end loop;
   end Test_Split_Profile_Time_Roundoff;

   procedure Test_Stopped_Duration_Selection (T : in out Trendy_Test.Operation'Class) is
      Workspace                                 : aliased Planning_Workspace (3);
      Reference_Workspace                       : aliased Planning_Workspace (3);
      Block                                     : aliased Execution_Block (3);
      Stopped                                   : aliased Execution_Block (3);
      Motor_Map                                 : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      type Deviations is array (1 .. 2) of Length;
      Blended_Time, Stopped_Time, Selected_Time : Time;
   begin
      T.Register;
      for Deviation of Deviations'[0.02 * mm, 1.0 * mm] loop
         for Mode in 0 .. 5 loop
            Reset_Early_Limiter_Block (Block);
            Block.Params.Ignore_E_In_XYZE := Mode = 0;
            Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
            Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
            Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
            Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
            Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
            Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
            Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => Deviation];
            Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := Deviation;
            Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
            Block.Corners :=
              [[others => 0.0 * mm],
               [X_Axis => 10.0 * mm, others => 0.0 * mm],
               [X_Axis | Y_Axis => 10.0 * mm, others => 0.0 * mm]];
            if Mode in 1 .. 4 then
               Block.Corners (2) (E_Axis) := (if Mode = 3 then -0.4 else 0.4) * mm;
               Block.Corners (3) (E_Axis) :=
                 (case Mode is
                    when 2      => 1.2,
                    when 3      => -0.8,
                    when others => 0.8)
                 * mm;
               if Mode = 4 then
                  Block.Params.Extrusion_Normalization := Fixed_Normalization (0.0001 * mm);
                  Block.Params.Bounds.Upper_E := 0.8 * mm;
                  Block.Corners (2) (E_Axis) := @ + 0.00001 * mm;
               end if;
            elsif Mode = 5 then
               --  A line into a quarter-circle with a tangent discontinuity; stopped comparison must retain
               --  the commanded helix, including its original centre and untrimmed distance.
               Block.Corners (3) := [X_Axis => 0.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm];
               Block.Primitives (3) :=
                 Make_Helix_Primitive (Block.Corners (2), Block.Corners (3), [others => 0.0 * mm], Clockwise => False);
            end if;
            Stopped := Block;
            Normalize_And_Blend (Block, Motor_Map, Workspace'Access);
            Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
            Plan_Fixed_Geometry (Block, Motor_Map, Workspace'Access);
            Blended_Time := Segment_Time (Block'Access, 2) + Segment_Time (Block'Access, 3);
            Tested_Density_Normalizer.Run (Stopped, Reference_Workspace'Access);
            Tested_Corner_Blender.Run (Stopped, Motor_Map, Reference_Workspace'Access, Force_Stops => True);
            Tested_Early_Kinematic_Limiter.Run (Stopped, Motor_Map);
            Plan_Fixed_Geometry (Stopped, Motor_Map, Reference_Workspace'Access);
            Stopped_Time := Segment_Time (Stopped'Access, 2) + Segment_Time (Stopped'Access, 3);
            declare
               Curves     : constant Block_Corner_Transitions := Block.Corner_Transitions;
               References : constant Block_Segment_Lengths := Block.Extrusion_Reference_Positions;
               Densities  : constant Block_Extrusion_Densities := Block.Extrusion_Densities;
               Feedrates  : constant Block_Segment_Feedrates := Block.Original_Segment_Feedrates;
            begin
               Plan_Kinematics (Block, Motor_Map, Workspace'Access);
               Selected_Time := Segment_Time (Block'Access, 2) + Segment_Time (Block'Access, 3);
               T.Assert
                 (abs (Selected_Time - Time'Min (Blended_Time, Stopped_Time)) < 1.0E-10 * s,
                  "Selection matches the faster independently planned complete trajectory");
               T.Assert
                 (Block.Extrusion_Densities = Densities and then Block.Original_Segment_Feedrates = Feedrates,
                  "Comparing paths preserves normalized densities and normalizes feedrates only once");
               if Workspace.Local_Stops_Selected > 0 then
                  T.Assert (Workspace.Local_Comparison_Corners = 1, "The local pair is certified before committing");
                  T.Assert
                    ((for all C of Block.Corner_Transitions => Policy (C) = Hard_Stop),
                     "A winning stopped candidate restores the original corners");
                  T.Assert
                    (Block.Extrusion_Reference_Positions = Stopped.Extrusion_Reference_Positions
                     and then Block.Primitive_Distances = Stopped.Primitive_Distances
                     and then Block.Primitive_Start_Distances = Stopped.Primitive_Start_Distances,
                     "Stopped selection restores the untrimmed spatial path and its extrusion reference");
               else
                  T.Assert
                    (Block.Corner_Transitions = Curves and then Block.Extrusion_Reference_Positions = References,
                     "Rejected alternatives preserve the selected geometry and extrusion reference");
               end if;
               if Mode = 0 then
                  T.Assert
                    ((Workspace.Local_Stops_Selected > 0) = (Deviation = 0.02 * mm),
                     "Tight corners select stops while profitable wide blends are retained");
                  if Workspace.Local_Stops_Selected > 0 then
                     Plan_Kinematics (Block, Motor_Map, Workspace'Access);
                     T.Assert
                       (Workspace.Local_Comparison_Corners = 0,
                        "Already stopped geometry bypasses candidate planning");
                  end if;
               end if;
            end;
         end loop;
      end loop;
      --  The profitable passthrough case must also bypass stopped comparison.
      Block.Corners (3) := [X_Axis => 20.0 * mm, others => 0.0 * mm];
      Block.Primitives := [others => Make_Line_Primitive];
      Normalize_And_Blend (Block, Motor_Map, Workspace'Access);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Plan_Kinematics (Block, Motor_Map, Workspace'Access);
      T.Assert
        (Workspace.Local_Comparison_Corners = 0 and then Block.Corner_Velocity_Limits (2) > 0.0 * mm / s,
         "Passthrough-only paths bypass comparison and retain their through speed");
   end Test_Stopped_Duration_Selection;

   procedure Test_Local_Corner_Selection (T : in out Trendy_Test.Operation'Class) is
      Workspace, Reference_Workspace, Unbounded_Workspace : aliased Planning_Workspace (7);
      Block, Stopped, Unbounded                           : aliased Execution_Block (7);
      Motor_Map                                           : constant Motor_Position_Map :=
        [others => [others => 0.0 / mm]];
      Blended_Time, Stopped_Time, Selected_Time           : Time;
   begin
      T.Register;
      for Mode in 0 .. 4 loop
         Reset_Early_Limiter_Block (Block);
         Block.Params.Ignore_E_In_XYZE := Mode = 0;
         Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
         Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
         Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
         Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, others => 0.0 * mm],
            [X_Axis => 20.0 * mm, Y_Axis => 0.2 * mm, others => 0.0 * mm],
            [X_Axis => 30.0 * mm, Y_Axis => 0.6 * mm, others => 0.0 * mm],
            [X_Axis => 30.0 * mm, Y_Axis => 10.6 * mm, others => 0.0 * mm],
            [X_Axis => 40.0 * mm, Y_Axis => 10.8 * mm, others => 0.0 * mm],
            [X_Axis => 50.0 * mm, Y_Axis => 10.8 * mm, others => 0.0 * mm]];
         if Mode /= 0 then
            for I in Block.Primitives'Range loop
               Block.Corners (I) (E_Axis) :=
                 Block.Corners (I - 1) (E_Axis)
                 + Primitive_Length (Block'Access, I)
                   * (if Mode = 3 then -0.04 elsif Mode = 2 and then I mod 2 = 0 then 0.02 else 0.04);
            end loop;
         end if;
         if Mode = 4 then
            --  Beneficial gentle printing blends precede tight retraction corners and an exact return to E=0.
            --  Untrimming a retraction can move the untouched tail below its lower bound.
            Block.Params.Bounds.Lower_E := 0.0 * mm;
            for I in Corners_Index range 5 .. 7 loop
               Block.Corners (I) (E_Axis) := Block.Corners (4) (E_Axis) * Dimensionless (7 - I) / 3.0;
            end loop;
         end if;
         Stopped := Block;
         Normalize_And_Blend (Block, Motor_Map, Workspace'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Fixed_Geometry (Block, Motor_Map, Workspace'Access);
         Tested_Density_Normalizer.Run (Stopped, Reference_Workspace'Access);
         Tested_Corner_Blender.Run (Stopped, Motor_Map, Reference_Workspace'Access, Force_Stops => True);
         Tested_Early_Kinematic_Limiter.Run (Stopped, Motor_Map);
         Plan_Fixed_Geometry (Stopped, Motor_Map, Reference_Workspace'Access);
         Blended_Time := 0.0 * s;
         Stopped_Time := 0.0 * s;
         for I in Block.Primitives'Range loop
            Blended_Time := @ + Segment_Time (Block'Access, I);
            Stopped_Time := @ + Segment_Time (Stopped'Access, I);
         end loop;
         T.Assert
           (Mode = 4 or else Stopped_Time > Blended_Time,
            "Mixed fixture defeats whole-block selection: all stops are slower, mode" & Mode'Image);
         declare
            Transitions       : constant Block_Corner_Transitions := Block.Corner_Transitions;
            Speeds            : constant Block_Corner_Velocity_Limits := Block.Corner_Velocity_Limits;
            Densities         : constant Block_Extrusion_Densities := Block.Extrusion_Densities;
            Feedrates         : constant Block_Segment_Feedrates := Block.Original_Segment_Feedrates;
            Retained, Removed : Natural := 0;
         begin
            if Mode = 4 then
               Unbounded := Block;
               Unbounded_Workspace := Workspace;
               Unbounded.Params.Bounds.Lower_E := -1000.0 * mm;
               Plan_Kinematics (Unbounded, Motor_Map, Unbounded_Workspace'Access);
            end if;
            Plan_Kinematics (Block, Motor_Map, Workspace'Access);
            if Mode = 4 then
               T.Assert
                 (Workspace.Local_Comparison_Corners > 0
                  and then Workspace.Local_Stops_Selected < Unbounded_Workspace.Local_Stops_Selected,
                  "The downstream E bound rejects otherwise profitable local removals");
            end if;
            Selected_Time := 0.0 * s;
            for I in Block.Primitives'Range loop
               Selected_Time := @ + Segment_Time (Block'Access, I);
               if Mode = 4 then
                  for Sample in 0 .. 16 loop
                     T.Assert
                       (Segment_Pos_At_Time
                          (Block'Access, I, Segment_Time (Block'Access, I) * Dimensionless (Sample) / 16.0) (E_Axis)
                        >= -1.0E-12 * mm,
                        "Local E shifts respect the later retraction bound");
                  end loop;
               end if;
               if I < Block.N_Corners then
                  T.Assert
                    (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I))
                          - Segment_Pos_At_Time (Block'Access, I + 1, 0.0 * s))
                     < 1.0E-8 * mm,
                     "Local geometry and E references join continuously, mode" & Mode'Image);
               end if;
            end loop;
            for I in 2 .. Block.N_Corners - 1 loop
               if Transition_Kind (Block.Corner_Transitions (I)) = Stereographic_Transition then
                  Retained := @ + 1;
                  T.Assert
                    (Block.Corner_Transitions (I) = Transitions (I)
                     and then Block.Corner_Velocity_Limits (I) = Speeds (I),
                     "Retained neighboring blends keep their exact geometry and junction speed");
               elsif Transition_Kind (Transitions (I)) = Stereographic_Transition then
                  Removed := @ + 1;
                  T.Assert
                    (Policy (Block.Corner_Transitions (I)) = Hard_Stop
                     and then Block.Corner_Velocity_Limits (I) = 0.0 * mm / s,
                     "Removed blends stop at the commanded corner");
               end if;
            end loop;
            T.Assert
              ((Mode = 4 or else (Removed > 0 and then Retained > 0))
               and then Removed = Workspace.Local_Stops_Selected,
               "A single mixed block keeps useful blends and removes costly blends, mode" & Mode'Image);
            T.Assert
              (Selected_Time <= Blended_Time and then (Mode = 4 or else Selected_Time < Blended_Time - 1.0E-4 * s),
               "Local selection improves a block that whole-block comparison would leave unchanged, mode"
               & Mode'Image);
            T.Assert
              (Block.Extrusion_Densities = Densities and then Block.Original_Segment_Feedrates = Feedrates,
               "Local trials preserve authoritative densities and normalized feedrates");
         end;
      end loop;
   end Test_Local_Corner_Selection;

   procedure Test_Local_Pair_Stop_Selection (T : in out Trendy_Test.Operation'Class) is
      Workspace                   : aliased Planning_Workspace (4);
      Block                       : aliased Execution_Block (4);
      Motor_Map                   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Blended_Time, Selected_Time : Time;
   begin
      T.Register;
      for Mode in 0 .. 1 loop
         --  Two right-angle infill turns joined by a short connector. The connector is too short to reach either
         --  blend's speed from rest, so neither corner can stop alone; stopping at both is faster.
         Reset_Early_Limiter_Block (Block);
         Block.Params.Ignore_E_In_XYZE := Mode = 0;
         Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 5000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 500000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 500000000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 500000000000.0 * mm / s**5];
         Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.1 * mm];
         Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.1 * mm;
         Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, others => 0.0 * mm],
            [X_Axis => 10.0 * mm, Y_Axis => 0.45 * mm, others => 0.0 * mm],
            [X_Axis => 0.0 * mm, Y_Axis => 0.45 * mm, others => 0.0 * mm]];
         if Mode = 1 then
            for I in Block.Primitives'Range loop
               Block.Corners (I) (E_Axis) :=
                 Block.Corners (I - 1) (E_Axis) + Primitive_Length (Block'Access, I) * 0.04;
            end loop;
         end if;
         Normalize_And_Blend (Block, Motor_Map, Workspace'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
         Plan_Fixed_Geometry (Block, Motor_Map, Workspace'Access);
         T.Assert
           ((for all I in Corners_Index range 2 .. 3 =>
               Transition_Kind (Block.Corner_Transitions (I)) = Stereographic_Transition),
            "Both turns start as blends, mode" & Mode'Image);
         Blended_Time := 0.0 * s;
         for I in Block.Primitives'Range loop
            Blended_Time := @ + Segment_Time (Block'Access, I);
         end loop;
         Plan_Kinematics (Block, Motor_Map, Workspace'Access);
         Selected_Time := 0.0 * s;
         for I in Block.Primitives'Range loop
            Selected_Time := @ + Segment_Time (Block'Access, I);
            if I < Block.N_Corners then
               T.Assert
                 (abs (Segment_Pos_At_Time (Block'Access, I, Segment_Time (Block'Access, I))
                       - Segment_Pos_At_Time (Block'Access, I + 1, 0.0 * s))
                  < 1.0E-8 * mm,
                  "Pair geometry and E references join continuously, mode" & Mode'Image);
            end if;
         end loop;
         T.Assert
           ((for all I in Corners_Index range 2 .. 3 =>
               Policy (Block.Corner_Transitions (I)) = Hard_Stop
               and then Block.Corner_Velocity_Limits (I) = 0.0 * mm / s)
            and then Workspace.Local_Stops_Selected = 2,
            "Both turns of the pair stop, mode" & Mode'Image);
         T.Assert (Selected_Time < Blended_Time, "The pair is faster than both blends, mode" & Mode'Image);
         T.Assert
           (Segment_Pos_At_Time (Block'Access, Block.N_Corners, Segment_Time (Block'Access, Block.N_Corners)) (E_Axis)
            - Block.Corners (Block.N_Corners) (E_Axis)
            in -1.0E-9 * mm .. 1.0E-9 * mm,
            "Stopping at both turns restores the commanded final E, mode" & Mode'Image);
      end loop;
   end Test_Local_Pair_Stop_Selection;

   procedure Test_Preprocessor_Run_After_Reset (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         Block        : aliased Execution_Block;
         Extra_Data   : Corner_Extra_Data_Vectors.Vector;
         Reset_Called : Boolean;
      begin
         Reset_Preprocessor.Setup ((others => <>));
         Reset_Preprocessor.Reset;
         --  Reproduce reset winning the protected lock after the planner has already acquired its slot.
         Reset_Preprocessor.Run (Block'Access, Extra_Data, Initial_Position, Reset_Called);
         T.Assert (Reset_Called, "A late Run observes reset rather than killing the planner");

         Reset_Preprocessor.Setup ((others => <>));
         Reset_Preprocessor.Enqueue ((Kind => Flush_Kind, Flush_Resetting_Data => Flush_Resetting_Data_Type_Default));
         Reset_Preprocessor.Run (Block'Access, Extra_Data, Initial_Position, Reset_Called);
         T.Assert (not Reset_Called and then Block.N_Corners = 1, "Preprocessing works after the next setup");
         Reset_Preprocessor.Reset;
      end;
   end Test_Preprocessor_Run_After_Reset;

   procedure Test_Preprocessor_Natural_Block_Ends (T : in out Trendy_Test.Operation'Class) is
      type Command_Array is array (Positive range <>) of Command;

      Window_Start : constant Corners_Index := Corners_Index (Max_Corners - Max_Corners / 10);
      --  Corner count from which the preprocessor ends a block at the next natural boundary.
      Window       : constant Positive := Positive (Corners_Index (Max_Corners) - Window_Start);
      --  Moves that take a block from Window_Start corners to Max_Corners.
      Lead_In      : constant Natural := Natural (Window_Start) - 1;
      --  Moves that bring the first block to Window_Start corners.
      Arc_Center   : constant Position :=
        [X_Axis => Dimensionless (Lead_In) * mm, Y_Axis => 1.0 * mm, others => 0.0 * mm];
      --  The centre of unit-radius arcs that start where the lead-in ends.
      Params       : Kinematic_Parameters := (others => <>);
      Flush        : constant Command :=
        (Kind => Flush_Kind, Flush_Resetting_Data => Flush_Resetting_Data_Type_Default);
      Extra_Item   : constant Command := (Kind => Corner_Extra_Data_Kind);

      Extra_Window_Start : constant Positive :=
        Positive (Max_Corners_Extra_Data_Count - Max_Corners_Extra_Data_Count / 10);
      --  Extra data items from which the preprocessor ends a block at the next natural boundary.
      Large_Extra_Size   : constant Positive :=
        Positive (Max_Corners_Extra_Data_Storage) - Positive (Max_Corners_Extra_Data_Storage) / 20;
      --  One item of this size, plus its bounds, uses the last tenth of extra-data storage without exhausting it.

      function Move (X, E : Dimensionless; Dwell_After : Time := 0.0 * s) return Command
      is (Kind        => Move_Kind,
          Dwell_After => Dwell_After,
          Pos         => [X_Axis => X * mm, E_Axis => E * mm, others => 0.0 * mm],
          Feedrate    => 1.0 * mm / s,
          Move_Limits => No_Motion_Limits);

      function Arc (X, Y, E : Dimensionless) return Command
      is (Kind        => Helix_Move_Kind,
          Dwell_After => 0.0 * s,
          Pos         => [X_Axis => X * mm, Y_Axis => Y * mm, E_Axis => E * mm, others => 0.0 * mm],
          Feedrate    => 1.0 * mm / s,
          Move_Limits => No_Motion_Limits,
          Center      => Arc_Center,
          Clockwise   => False);

      function Run_Moves
        (From, To : Positive; E_Step : Dimensionless := 0.1; Final_Dwell : Time := 0.0 * s) return Command_Array
      is ([for I in From .. To =>
             Move (Dimensionless (I), E_Step * Dimensionless (I), (if I = To then Final_Dwell else 0.0 * s))]);
      --  Unit moves along X from X = From to X = To, each changing E by E_Step.

      function With_Extra (Moves : Command_Array) return Command_Array
      is ([for I in 1 .. 2 * Moves'Length => (if I mod 2 = 1 then Moves (Moves'First + (I - 1) / 2) else Extra_Item)]);
      --  Moves, each followed by one extra data item for its corner.

      function Is_Move (Comm : Command) return Boolean
      is (Comm.Kind in Move_Kind | Helix_Move_Kind);

      function Primitive_Kind (Comm : Command) return Path_Primitive_Kind
      is (if Comm.Kind = Helix_Move_Kind then Helix_Primitive_Kind else Line_Primitive_Kind);

      function Move_Commands (Commands : Command_Array) return Command_Array is
         Result : Command_Array (1 .. Commands'Length);
         Count  : Natural := 0;
      begin
         for Comm of Commands loop
            if Is_Move (Comm) then
               Count := @ + 1;
               Result (Count) := Comm;
            end if;
         end loop;
         return Result (1 .. Count);
      end Move_Commands;

      function Extra_Before (Commands : Command_Array; Move_Number : Positive) return Natural is
         Moves, Extra : Natural := 0;
      begin
         --  Count the extra data items that precede the Move_Number-th move, or all of them if there is no such move.
         for Comm of Commands loop
            if Is_Move (Comm) then
               Moves := @ + 1;
               exit when Moves = Move_Number;
            elsif Comm.Kind = Corner_Extra_Data_Kind then
               Extra := @ + 1;
            end if;
         end loop;
         return Extra;
      end Extra_Before;

      procedure Check
        (Commands : Command_Array; Expected_Corners : Corners_Index; Name : String; Extra_Size : Positive := 1)
      is
         Moves                     : constant Command_Array := Move_Commands (Commands);
         First, Second             : aliased Execution_Block;
         First_Extra, Second_Extra : Corner_Extra_Data_Vectors.Vector;
         First_Reset, Second_Reset : Boolean := True;
         Rejection                 : Ada.Strings.Unbounded.Unbounded_String;
      begin
         Natural_End_Preprocessor.Setup (Params);
         declare
            --  The fixture's input queue is shorter than a block, so feed it while the preprocessor consumes. The
            --  second flush turns a block that wrongly takes the first one into a failure rather than a hang.
            task Producer;
            task body Producer is
               Extra : aliased constant Corner_Extra_Data_Type := Extra_Data_Of_Size (Extra_Size);
            begin
               for Comm of Command_Array'(Commands & Flush & Flush) loop
                  if Comm.Kind = Corner_Extra_Data_Kind then
                     Natural_End_Preprocessor.Enqueue (Comm, Extra => Extra'Access);
                  else
                     Natural_End_Preprocessor.Enqueue (Comm);
                  end if;
               end loop;
            exception
               when Error : others =>
                  --  Release the consumer, so a rejected command fails the test rather than hanging it.
                  Rejection :=
                    Ada.Strings.Unbounded.To_Unbounded_String (Ada.Exceptions.Exception_Information (Error));
                  Natural_End_Preprocessor.Reset;
            end Producer;
         begin
            Natural_End_Preprocessor.Run (First'Access, First_Extra, Initial_Position, First_Reset);
            Natural_End_Preprocessor.Run (Second'Access, Second_Extra, First.Next_Block_Pos, Second_Reset);
         exception
            when others =>
               --  Release a producer waiting on the full queue before this block waits for it.
               Natural_End_Preprocessor.Reset;
               raise;
         end;
         Natural_End_Preprocessor.Reset;

         T.Assert
           (Ada.Strings.Unbounded.Length (Rejection) = 0,
            Name & ": every command is accepted, but " & Ada.Strings.Unbounded.To_String (Rejection));
         T.Assert (not First_Reset and then not Second_Reset, Name & ": both blocks are assembled");
         T.Assert
           (First.N_Corners = Expected_Corners,
            Name & ": the first block has" & Expected_Corners'Image & " corners, not" & First.N_Corners'Image);
         T.Assert
           (First.Blendable_End and then not First.Associated_Overflow_Block,
            Name & ": the boundary remains blendable without an overflow block");
         if Second.N_Corners >= 2 and then Second.N_Corners = Corners_Index (Moves'Length) - First.N_Corners + 2 then
            T.Assert
              (Second.Corners (1) = First.Corners (First.N_Corners)
               and then Second.Corners (2) = Moves (Positive (First.N_Corners)).Pos,
               Name & ": the next block starts at the boundary with the deferred move");
            T.Assert
              ((for all I in 2 .. First.N_Corners =>
                  First.Primitives (I).Kind = Primitive_Kind (Moves (Positive (I) - 1)))
               and then
                 (for all I in 2 .. Second.N_Corners =>
                    Second.Primitives (I).Kind = Primitive_Kind (Moves (Positive (First.N_Corners + I) - 2))),
               Name & ": every move keeps its primitive kind on both sides of the boundary");
         else
            T.Fail (Name & ": the next block holds every remaining move");
         end if;
         T.Assert
           (Second.First_Corner_ID = First.First_Corner_ID + Planner_Corner_ID (First.N_Corners - 1),
            Name & ": the boundary corner keeps one ID and the deferred move is not consumed");
         T.Assert
           (Natural (First_Extra.Last_Index) = Extra_Before (Commands, Positive (First.N_Corners))
            and then
              Natural (First_Extra.Last_Index) + Natural (Second_Extra.Last_Index)
              = Extra_Before (Commands, Moves'Length + 1),
            Name & ": the boundary corner keeps its extra data and the next block holds the rest");
      end Check;

      Early_Boundaries : Command_Array := Run_Moves (1, Lead_In + Window + 1);
   begin
      T.Register;

      Params.Bounds := Rectangular_Bounds ([others => -100.0 * mm], [others => 100.0 * mm]);

      Check
        (Run_Moves (1, Lead_In)
         & Move (Dimensionless (Lead_In + 1), 0.1 * Dimensionless (Lead_In))
         & Move (Dimensionless (Lead_In + 2), 0.1 * Dimensionless (Lead_In + 1)),
         Window_Start,
         "Travel");
      Check
        (Run_Moves (1, Lead_In + Window - 1)
         & Move (Dimensionless (Lead_In + Window), 0.1 * Dimensionless (Lead_In + Window - 1)),
         Corners_Index (Max_Corners) - 1,
         "Travel at the end of the window");
      Check
        (Run_Moves (1, Lead_In) & Move (Dimensionless (Lead_In + 1), 0.1 * Dimensionless (Lead_In) - 0.05),
         Window_Start,
         "E reversal");
      Check
        (Run_Moves (1, Lead_In) & Move (Dimensionless (Lead_In), 0.1 * Dimensionless (Lead_In + 1)),
         Window_Start,
         "Same-direction E-only move");
      Check
        (Run_Moves (1, Lead_In, Final_Dwell => 0.1 * s)
         & Move (Dimensionless (Lead_In + 1), 0.1 * Dimensionless (Lead_In + 1)),
         Window_Start,
         "Dwell");
      Check (Run_Moves (1, Lead_In + Window + 1), Corners_Index (Max_Corners), "Continuing extrusion");
      Check
        (Run_Moves (1, Lead_In + Window - 1, E_Step => -0.1) & Move (Dimensionless (Lead_In + Window), 0.0),
         Corners_Index (Max_Corners) - 1,
         "Retraction run ended by a reversal");
      Check
        (Run_Moves (1, Lead_In)
         & Arc (Dimensionless (Lead_In + 1), 1.0, 0.1 * Dimensionless (Lead_In + 1))
         & Arc (Dimensionless (Lead_In), 2.0, 0.1 * Dimensionless (Lead_In + 1)),
         Window_Start + 1,
         "Helical extrusion then helical travel");

      --  Extra data opens the same window long before the block reaches Max_Corners. The segment accepted before the
      --  window opens is still judged, whether it extrudes or travels.
      Check
        (With_Extra (Run_Moves (1, Extra_Window_Start))
         & Run_Moves (Extra_Window_Start + 1, Extra_Window_Start + 1)
         & Move (Dimensionless (Extra_Window_Start + 2), 0.1 * Dimensionless (Extra_Window_Start + 1)),
         Corners_Index (Extra_Window_Start + 2),
         "Extra data count");
      Check
        (With_Extra (Run_Moves (1, Extra_Window_Start - 1))
         & Move (Dimensionless (Extra_Window_Start), 0.1 * Dimensionless (Extra_Window_Start - 1))
         & Extra_Item
         & Run_Moves (Extra_Window_Start + 1, Extra_Window_Start + 1),
         Corners_Index (Extra_Window_Start + 1),
         "Travel before the extra data count window");
      Check
        (Run_Moves (1, 3) & Extra_Item & Run_Moves (4, 5) & Move (6.0, 0.5) & Run_Moves (7, 7),
         6,
         "Extra data storage",
         Extra_Size => Large_Extra_Size);

      --  Boundaries before the window do not end the block.
      Early_Boundaries (3) := Move (3.0, 0.2);
      Early_Boundaries (5) := Move (5.0, 0.5, 0.1 * s);
      Early_Boundaries (7) := Move (7.0, 0.55);
      Early_Boundaries (9) := Move (8.0, 0.9);
      Check (Early_Boundaries, Corners_Index (Max_Corners), "Early boundaries");
   end Test_Preprocessor_Natural_Block_Ends;

   procedure Test_Profile_Extrusion_Limits (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (4);
      Motor_Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Result    : Profile_Planning_Result;
      I         : constant Finishing_Corners_Index := 3;
   begin
      T.Register;
      Reset_Early_Limiter_Block (Block);
      Block.Params.Ignore_E_In_XYZE := True;
      Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [E_Axis => 5.0 * mm / s**2, others => 5000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [E_Axis => 500.0 * mm / s**3, others => 500000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [E_Axis => 500000.0 * mm / s**4, others => 500000000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [E_Axis => 500000000.0 * mm / s**5, others => 500000000000.0 * mm / s**5];
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
      Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
      --  Three 0.2 mm legs, with densities 0.2, 0.04 and 0.2, and E limits far below the XYZ limits. E follows each
      --  density exactly, so the window's derivative bounds alone must keep the curved profile within the E limits.
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 0.2 * mm, E_Axis => 0.2 * 0.2 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 0.2 * mm, E_Axis => (0.2 + 0.04) * 0.2 * mm, others => 0.0 * mm],
         [Y_Axis => 0.2 * mm, E_Axis => (2.0 * 0.2 + 0.04) * 0.2 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Motor_Map, Workspace);
      Tested_Early_Kinematic_Limiter.Run (Block, Motor_Map);
      Tested_Kinematic_Limiter.Run (Block, Motor_Map, Workspace);
      T.Assert
        (Block.Corner_Velocity_Limits (I - 1) > 0.0 * mm / s and then Block.Corner_Velocity_Limits (I) > 0.0 * mm / s,
         "Both ends of the curved window move through E velocity jumps");
      declare
         Curves    : constant Block_Corner_Transitions := Block.Corner_Transitions;
         Speeds    : constant Block_Corner_Velocity_Limits := Block.Corner_Velocity_Limits;
         Feedrates : constant Block_Segment_Feedrates := Block.Limited_Segment_Feedrates;
      begin
         Tested_Profile_Generator.Select_Feedrate_Profile_Window
           (Block'Access, Motor_Map, I, Evaluate_Run_Windows (Block'Access, Motor_Map, I), Result, Limit_Scale => 1.0);
         T.Assert (Result.Valid, "The curved window has a certified profile");
         T.Assert
           (Block.Corner_Transitions = Curves
            and then Block.Corner_Velocity_Limits = Speeds
            and then Block.Limited_Segment_Feedrates = Feedrates,
            "Profile selection preserves geometry, endpoint velocities and feedrates");
         Assert_Window_Profile
           (Block.Params,
            Window_Axial_Derivative_Bounds (Block'Access, I, Block.Profile_Windows (I)),
            Block.Feedrate_Profiles (I),
            Block.Profile_Crackles (I),
            Central_Profile_Start_Velocity (Block'Access, I),
            (if Block.Profile_Ends (I).Enabled
             then Block.Profile_Ends (I).Suffix.Boundary_Velocity
             else Block.Corner_Velocity_Limits (I)),
            Block.Profile_Windows (I).Distance,
            T);
      end;
   end Test_Profile_Extrusion_Limits;

   procedure Check_Window_Handoff
     (Block           : aliased in out Execution_Block;
      Map             : Motor_Position_Map;
      Work            : not null access Planning_Workspace;
      Scale           : Dimensionless;
      Name            : String;
      T               : in out Trendy_Test.Operation'Class;
      Slow_Down       : Boolean := False;
      Fixed_Ends      : Boolean := False;
      Forced_Junction : Corners_Index'Base := 0);
   --  Run a limiter pass, then check that it leaves each run's Evaluate_Run_Windows in Work and that Block's profiles
   --  generate from them. Slow_Down halves every corner speed between the pass and the generation, which the
   --  evaluations must not depend on.

   procedure Check_Window_Handoff
     (Block           : aliased in out Execution_Block;
      Map             : Motor_Position_Map;
      Work            : not null access Planning_Workspace;
      Scale           : Dimensionless;
      Name            : String;
      T               : in out Trendy_Test.Operation'Class;
      Slow_Down       : Boolean := False;
      Fixed_Ends      : Boolean := False;
      Forced_Junction : Corners_Index'Base := 0)
   is
      Result : Profile_Planning_Result;
   begin
      Tested_Kinematic_Limiter.Run (Block, Map, Work, Fixed_Ends, Forced_Junction);
      if Slow_Down then
         for I in Block.Corner_Velocity_Limits'Range loop
            Block.Corner_Velocity_Limits (I) := @ * 0.5;
         end loop;
      end if;
      T.Assert
        ((for all I in Block.Feedrate_Profiles'Range =>
            Timing_Run_First (Block'Access, I) /= I
            or else Work.Window_Evaluations (I) = Evaluate_Run_Windows (Block'Access, Map, I)),
         Name & ": the limiter leaves every run's window evaluations for the block it planned");
      Tested_Profile_Generator.Run (Block, Map, Work.Window_Evaluations, Result, Scale);
      T.Assert (Result.Valid, Name & ": profiles generated from the limiter's window evaluations are certified");
   end Check_Window_Handoff;

   procedure Test_Profile_Window_Handoff (T : in out Trendy_Test.Operation'Class) is
      Work   : aliased Planning_Workspace (Corners_Index'Last);
      Block  : aliased Execution_Block (4);
      Map    : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Result : Profile_Planning_Result;

      Assertions_Enabled : Boolean := False;

      function Enable_Assertions return Boolean;
      --  Only evaluated when assertions are enabled, as they are for the instance under test in this unit.

      function Enable_Assertions return Boolean is
      begin
         Assertions_Enabled := True;
         return True;
      end Enable_Assertions;
   begin
      T.Register;
      pragma Assert (Enable_Assertions);
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
      Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 10.0 * mm, E_Axis => 0.4 * mm, others => 0.0 * mm],
         [X_Axis | Y_Axis => 10.0 * mm, E_Axis => 0.8 * mm, others => 0.0 * mm],
         [Y_Axis => 10.0 * mm, E_Axis => 1.2 * mm, others => 0.0 * mm]];
      Normalize_And_Blend (Block, Map, Work'Access);
      Tested_Early_Kinematic_Limiter.Run (Block, Map);
      Check_Window_Handoff (Block, Map, Work'Access, 1.0, "Ordinary profiles", T);
      Check_Window_Handoff (Block, Map, Work'Access, 0.5, "Recovery profiles", T, Slow_Down => True);

      --  The generator takes the evaluations as given, so evaluations of other geometry or feedrates must be rejected
      --  wherever assertions are enabled.
      if Assertions_Enabled then
         declare
            Poisoned : Natural := 0;
         begin
            Tested_Kinematic_Limiter.Run (Block, Map, Work'Access);
            for I in Block.Feedrate_Profiles'Range loop
               for Eval of Work.Window_Evaluations (I) loop
                  if Eval.Valid then
                     Eval.Max_Vel := @ + 1.0 * mm / s;
                     Poisoned := @ + 1;
                  end if;
               end loop;
            end loop;
            T.Assert (Poisoned > 0, "The limiter leaves valid window evaluations");
            Tested_Profile_Generator.Run (Block, Map, Work.Window_Evaluations, Result);
            T.Assert (False, "Stale window evaluations are rejected");
         exception
            when Error : Ada.Assertions.Assertion_Error =>
               T.Assert
                 (Ada.Exceptions.Exception_Message (Error) = "Window evaluations do not match the current block",
                  "Only the window evaluation check rejects stale evaluations");
         end;
      end if;
   end Test_Profile_Window_Handoff;

   procedure Test_Inter_Block_Blending (T : in out Trendy_Test.Operation'Class) is
      Left, Right       : aliased Execution_Block (6);
      Work              : aliased Planning_Workspace (Corners_Index'Last);
      Map               : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Blended           : Boolean;
      Old_Left_Profile  : Feedrate_Profile;
      Before            : Time;
      Following_Density : Dimensionless := 0.1;
      Jumps             : Boolean := False;

      procedure Prepare (Block : aliased out Execution_Block; Following : Boolean; Turn : Boolean);
      procedure Prepare (Block : aliased out Execution_Block; Following : Boolean; Turn : Boolean) is
      begin
         Reset_Early_Limiter_Block (Block);
         if Jumps then
            Block.Params.Extrusion_Cornering := Velocity_Jump (1.0 * mm / s);
         end if;
         Block.Blendable_Start := True;
         Block.Blendable_End := True;
         Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         Block.Params.Cornering :=
           (Kind            => Circular,
            Circular_Params =>
              (Axial_Deviation_Maxes => [others => 0.5 * mm], Corner_Miss_Distance_Max => 0.5 * mm, others => <>));
         Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
         for I in Block.Corners'Range loop
            Block.Corners (I) :=
              [X_Axis =>
                 (if Following and then Turn
                  then Dimensionless (Block.N_Corners - 1)
                  else Dimensionless (I - 1) + (if Following then Dimensionless (Block.N_Corners - 1) else 0.0))
                 * mm,
               Y_Axis => (if Following and then Turn then Dimensionless (I - 1) else 0.0) * mm,
               E_Axis =>
                 (if Following
                  then Dimensionless (Block.N_Corners - 1) * 0.1 * mm + Dimensionless (I - 1) * Following_Density * mm
                  else Dimensionless (I - 1) * 0.1 * mm),
               others => 0.0 * mm];
         end loop;
         Normalize_And_Blend (Block, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Map);
         Plan_Fixed_Geometry (Block, Map, Work'Access);
      end Prepare;
   begin
      T.Register;
      for Turn in Boolean loop
         Prepare (Left, False, Turn);
         Prepare (Right, True, Turn);
         Before := 0.0 * s;
         for I in Left.Primitives'Range loop
            Before := @ + Segment_Time (Left'Access, I) + Segment_Time (Right'Access, I);
         end loop;
         --  A run's profile is stored at its first segment.
         Old_Left_Profile := Left.Feedrate_Profiles (Timing_Run_First (Left'Access, 4));
         Blend_Blocks (Left, Right, Map, Blended);
         T.Assert (Blended, "A prepared straight or rounded seam should remove the block stop");
         T.Assert (Left.Corner_Velocity_Limits (6) > 0.0 * mm / s, "The seam has nonzero speed");
         T.Assert (Left.Corner_Velocity_Limits (6) = Right.Corner_Velocity_Limits (1), "Seam speed is continuous");
         T.Assert
           (abs (Segment_Pos_At_Time (Left'Access, 6, Segment_Time (Left'Access, 6))
                 - Segment_Pos_At_Time (Right'Access, 2, 0.0 * s))
            < 1.0E-8 * mm,
            "XYZ and shortened extrusion are continuous across the seam");
         if not Turn then
            T.Assert
              (Left.Feedrate_Profiles (Timing_Run_First (Left'Access, 4)) /= Old_Left_Profile,
               "Removing the slowdown changes profiles more than one segment away");
         end if;
         for I in Left.Primitives'Range loop
            Before := @ - Segment_Time (Left'Access, I) - Segment_Time (Right'Access, I);
         end loop;
         T.Assert (Before > 0.0 * s, "The local replacement is faster than the two stopped plans");
      end loop;
      Following_Density := 0.2;
      for Smoothed in Boolean loop
         Jumps := not Smoothed;
         Prepare (Left, False, False);
         Prepare (Right, True, False);
         Blend_Blocks (Left, Right, Map, Blended);
         T.Assert
           (Blended and then Left.Corner_Velocity_Limits (6) > 0.0 * mm / s,
            "A density change keeps moving across the block boundary");
         if Smoothed then
            T.Assert
              (Left.Extrusion_Transitions (6).Half_Width > 0.0 * mm
               and then Left.Extrusion_Transitions (6) = Right.Extrusion_Transitions (1),
               "Both blocks smooth the seam's density change with the same transition");
         else
            T.Assert
              (abs (Right.Extrusion_Densities (2) - Left.Extrusion_Densities (6)) * Left.Corner_Velocity_Limits (6)
               <= Left.Params.Extrusion_Cornering.Velocity_Change_Max,
               "The seam's E velocity jump obeys its allowance");
         end if;
         T.Assert
           (abs (Segment_Pos_At_Time (Left'Access, 6, Segment_Time (Left'Access, 6))
                 - Segment_Pos_At_Time (Right'Access, 2, 0.0 * s))
            < 1.0E-8 * mm,
            "Both sides evaluate the same boundary extrusion position");
      end loop;
      Jumps := False;
      Following_Density := 0.1;
      declare
         Long_Left, Long_Right : aliased Execution_Block (Corners_Index'Last);
         Prefix, Suffix        : Feedrate_Profile;
      begin
         Prepare (Long_Left, False, False);
         Prepare (Long_Right, True, False);
         Prefix := Long_Left.Feedrate_Profiles (2);
         Suffix := Long_Right.Feedrate_Profiles (Timing_Run_First (Long_Right'Access, Corners_Index'Last));
         Blend_Blocks (Long_Left, Long_Right, Map, Blended);
         T.Assert (Blended, "The bounded window also blends blocks larger than that window");
         T.Assert
           (Long_Left.Feedrate_Profiles (2) = Prefix
            and then Long_Right.Feedrate_Profiles (Timing_Run_First (Long_Right'Access, Corners_Index'Last)) = Suffix,
            "Profiles outside the bounded window are retained exactly");
      end;
      declare
         E_Left, E_Right : aliased Execution_Block (2);
      begin
         Reset_Early_Limiter_Block (E_Left);
         Reset_Early_Limiter_Block (E_Right);
         E_Left.Params := Left.Params;
         E_Right.Params := Left.Params;
         E_Left.Blendable_End := True;
         E_Left.Corners (2) (E_Axis) := 1.0 * mm;
         E_Right.Corners (1) (E_Axis) := 1.0 * mm;
         E_Right.Corners (2) (E_Axis) := 2.0 * mm;
         E_Left.Original_Segment_Feedrates := [others => 10.0 * mm / s];
         E_Right.Original_Segment_Feedrates := [others => 10.0 * mm / s];
         Normalize_And_Blend (E_Left, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (E_Left, Map);
         Plan_Fixed_Geometry (E_Left, Map, Work'Access);
         Normalize_And_Blend (E_Right, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (E_Right, Map);
         Plan_Fixed_Geometry (E_Right, Map, Work'Access);
         Blend_Blocks (E_Left, E_Right, Map, Blended);
         T.Assert
           (Blended and then E_Left.Corner_Velocity_Limits (2) > 0.0 * mm / s,
            "Same-direction extrusion-only blocks have a continuous scalar profile");
      end;
      declare
         --  The rounded seam shortens both sides, translating the following references down. The following block
         --  then retracts to its commanded lower limit entirely inside the replacement window, with no suffix.
         --  Bypassed commands a retraction past the bound, which waives E bounds for that block, as in its own plan.
         type Retract_Case is (Unbounded, Bounded, Bypassed);
         Retract_Right : aliased Execution_Block (3);
         Old_End_E     : Length;
      begin
         for Mode in Retract_Case loop
            Prepare (Left, False, False);
            if Mode /= Unbounded then
               Left.Params.Bounds.Lower_E := -1.0E-6 * mm;
            end if;
            Reset_Early_Limiter_Block (Retract_Right);
            Retract_Right.Params := Left.Params;
            Retract_Right.Original_Segment_Feedrates := [others => 100.0 * mm / s];
            Retract_Right.Corners :=
              [Left.Corners (Left.N_Corners),
               [X_Axis => 5.0 * mm, Y_Axis => 5.0 * mm, E_Axis => 1.0 * mm, others => 0.0 * mm],
               [X_Axis => 5.0 * mm,
                Y_Axis => 10.0 * mm,
                E_Axis => (if Mode = Bypassed then -1.0 * mm else 0.0 * mm),
                others => 0.0 * mm]];
            Normalize_And_Blend (Retract_Right, Map, Work'Access);
            Tested_Early_Kinematic_Limiter.Run (Retract_Right, Map);
            Plan_Fixed_Geometry (Retract_Right, Map, Work'Access);
            Old_End_E := Retract_Right.Extrusion_Reference_Positions (3);
            Blend_Blocks (Left, Retract_Right, Map, Blended);
            case Mode is
               when Unbounded =>
                  T.Assert
                    (Blended and then Retract_Right.Extrusion_Reference_Positions (3) < -1.0E-6 * mm,
                     "Without the bound the same seam translates the retraction below it");

               when Bounded   =>
                  T.Assert
                    (not Blended and then Retract_Right.Extrusion_Reference_Positions (3) = Old_End_E,
                     "A window translation below the E bound retains the stopped plans");

               when Bypassed  =>
                  T.Assert
                    (Blended and then Retract_Right.Extrusion_Reference_Positions (3) < Old_End_E,
                     "A block whose own commands leave the E bounds is not held to them by a seam either");
            end case;
         end loop;
      end;
      for Barrier in 1 .. 4 loop
         Prepare (Left, False, False);
         Prepare (Right, True, False);
         T.Assert (Blendable_Boundary (Left, Right), "The prepared pair is structurally blendable");
         case Barrier is
            when 1 =>
               Left.Blendable_End := False;

            when 2 =>
               Left.Associated_Overflow_Block := True;

            when 3 =>
               Left.Corner_Dwell_Times (6) := 1.0 * s;

            when 4 =>
               Right.Is_Homing_Move := True;
         end case;
         T.Assert
           (not Blendable_Boundary (Left, Right),
            "End data, overflow, dwell and homing boundaries are rejected before any window is copied");
      end loop;
   end Test_Inter_Block_Blending;

   procedure Test_Blend_Seam_Retained_Primitives (T : in out Trendy_Test.Operation'Class) is
      Work         : aliased Planning_Workspace (Corners_Index'Last);
      Map          : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Blended      : Boolean;
      Helix_Blends : Natural := 0;
      Short_Blends : Natural := 0;

      procedure Configure (Block : out Execution_Block; Helical : Boolean := False);
      --  Helical seams use Biarc, whose short C1 transitions keep a blended helix/line seam faster than a stop.
      procedure Configure (Block : out Execution_Block; Helical : Boolean := False) is
      begin
         Reset_Early_Limiter_Block (Block);
         Block.Blendable_End := True;
         Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
         if Helical then
            Block.Params.Cornering :=
              (Kind         => Biarc,
               Biarc_Params =>
                 (Axial_Deviation_Maxes    => [others => 0.5 * mm],
                  Corner_Miss_Distance_Max => 0.5 * mm,
                  Trim_Max                 => 0.5 * mm,
                  others                   => <>));
         else
            Block.Params.Cornering :=
              (Kind                 => Stereographic,
               Stereographic_Params =>
                 (Axial_Deviation_Maxes => [others => 0.5 * mm], Corner_Miss_Distance_Max => 0.5 * mm, others => <>));
         end if;
         Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
      end Configure;

      procedure Plan (Block : aliased in out Execution_Block);
      procedure Plan (Block : aliased in out Execution_Block) is
      begin
         Normalize_And_Blend (Block, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Map);
         Plan_Fixed_Geometry (Block, Map, Work'Access);
      end Plan;

      function Seam_Meets_Primitives (Left, Right : aliased Execution_Block) return Boolean;
      --  Whether the seam transition starts and ends on the retained primitives that the blended blocks execute.
      function Seam_Meets_Primitives (Left, Right : aliased Execution_Block) return Boolean is
         Seam        : constant Corner_Transition_Evaluator := Left.Corner_Transitions (Left.N_Corners);
         Left_End    : constant Position :=
           Primitive_Point_At_Distance
             (Left'Access,
              Left.N_Corners,
              Left.Primitive_Start_Distances (Left.N_Corners) + Left.Primitive_Distances (Left.N_Corners));
         Right_Start : constant Position :=
           Primitive_Point_At_Distance (Right'Access, 2, Right.Primitive_Start_Distances (2));
      begin
         return
           Point_Distance (Point_At_Distance (Seam, 0.0 * mm), Left_End) <= 1.0E-6 * mm
           and then Point_Distance (Point_At_Distance (Seam, Arc_Length (Seam)), Right_Start) <= 1.0E-6 * mm;
      end Seam_Meets_Primitives;
   begin
      T.Register;

      --  A spiral lift: a full helical turn starting at a stop, followed by travel along its tangent. The turn's start
      --  is not on an axis, so reconstructing it from its phase would not be exact.
      for Step in 0 .. 11 loop
         declare
            Theta       : constant Angle := 2.0 * Ada.Numerics.Pi * (Dimensionless (Step) + 0.37) / 12.0;
            Start       : constant Position :=
              [X_Axis => 5.0 * mm * Dimensionless_Math.Cos (Theta),
               Y_Axis => 5.0 * mm * Dimensionless_Math.Sin (Theta),
               others => 0.0 * mm];
            Finish      : constant Position := [Start with delta Z_Axis => 2.0 * mm];
            Travel      : constant Position :=
              [Finish with delta
                 X_Axis => Finish (X_Axis) - 10.0 * mm * Dimensionless_Math.Sin (Theta),
                 Y_Axis => Finish (Y_Axis) + 10.0 * mm * Dimensionless_Math.Cos (Theta)];
            Left, Right : aliased Execution_Block (2);
         begin
            Configure (Left, Helical => True);
            Left.Corners := [Start, Finish];
            Left.Primitives (2) := Make_Helix_Primitive (Start, Finish, [others => 0.0 * mm], Clockwise => False);
            Plan (Left);
            declare
               --  The seam rebuilds the retained turn from its start point, which must stay exactly on its end.
               Retained_Start : constant Position := Primitive_Point_At_Distance (Left'Access, 2, 0.0 * mm);
               Retained       : constant Derived_Path_Primitive :=
                 Derive_Path_Primitive (Left.Primitives (2), Retained_Start, [Finish with delta E_Axis => 0.0 * mm]);
            begin
               T.Assert (Retained_Start = Start, "A helix starts exactly at its start corner");
               T.Assert
                 (Retained.Kind = Helix_Primitive_Kind and then Retained.Length = Primitive_Length (Left'Access, 2),
                  "A full helical turn rebuilt from its retained start is still a full turn");
            end;
            Configure (Right, Helical => True);
            Right.Corners := [Finish, Travel];
            Plan (Right);
            Blend_Blocks (Left, Right, Map, Blended);
            if Blended then
               Helix_Blends := @ + 1;
               T.Assert
                 (Seam_Meets_Primitives (Left, Right),
                  "A seam after a full helical turn is built on the executed turn, not on a reconstructed chord");
            end if;
         end;
      end loop;
      T.Assert (Helix_Blends > 0, "Seams after full helical turns are blended");

      --  A sharp corner consumes the start of the short final segment, and a gentle seam wants more than the rest.
      --  The diagonal direction makes the reconstructed retained length differ from the stored one in its last bits.
      for Step in 1 .. 24 loop
         declare
            Short  : constant Length := 0.25 * mm * Dimensionless (Step);
            Corner : constant Position := [X_Axis => 10.0 * mm, others => 0.0 * mm];
            Finish : constant Position :=
              [Corner with delta X_Axis => Corner (X_Axis) - 0.866_025_403_784 * Short, Y_Axis => 0.5 * Short];
            Travel : constant Position :=
              [Finish with delta
                 X_Axis => Finish (X_Axis) - 9.396_926_207_86 * mm,
                 Y_Axis => Finish (Y_Axis) + 3.420_201_433_26 * mm];
            Left   : aliased Execution_Block (3);
            Right  : aliased Execution_Block (2);
         begin
            Configure (Left);
            Left.Corners := [[others => 0.0 * mm], Corner, Finish];
            Plan (Left);
            Configure (Right);
            Right.Corners := [Finish, Travel];
            Plan (Right);
            Blend_Blocks (Left, Right, Map, Blended);
            if Blended then
               Short_Blends := @ + 1;
               T.Assert
                 ((for all Distance of Left.Primitive_Distances => Distance >= 0.0 * mm)
                  and then (for all Distance of Right.Primitive_Distances => Distance >= 0.0 * mm),
                  "A seam that consumes a whole retained primitive leaves no negative primitive distance");
               T.Assert (Seam_Meets_Primitives (Left, Right), "A seam after a short segment meets its primitives");
            end if;
         end;
      end loop;
      T.Assert (Short_Blends > 0, "Seams after short segments are blended");
   end Test_Blend_Seam_Retained_Primitives;

   procedure Prepare_Continuous_Line
     (Block       : aliased out Execution_Block;
      Work        : not null access Planning_Workspace;
      Continuous  : Boolean;
      Slow_From   : Corners_Index'Base := Corners_Index'Base'Last;
      Origin      : Position := [others => 0.0 * mm];
      Capped_From : Corners_Index'Base := Corners_Index'Base'Last;
      Caps        : Motion_Limits := No_Motion_Limits;
      Blendable   : Boolean := False);
   --  Plan a 15 mm extruding line along X from Origin, split evenly across Block's segments. Segments from Slow_From
   --  on have half the feedrate, and segments from Capped_From on carry Caps. The slow derivative limits make each
   --  short segment's own ramp much slower than one long ramp. Blendable plans the block as one whose start and end
   --  may be blended with its neighbours.

   procedure Prepare_Continuous_Line
     (Block       : aliased out Execution_Block;
      Work        : not null access Planning_Workspace;
      Continuous  : Boolean;
      Slow_From   : Corners_Index'Base := Corners_Index'Base'Last;
      Origin      : Position := [others => 0.0 * mm];
      Capped_From : Corners_Index'Base := Corners_Index'Base'Last;
      Caps        : Motion_Limits := No_Motion_Limits;
      Blendable   : Boolean := False)
   is
      Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      Reset_Early_Limiter_Block (Block);
      Block.Blendable_Start := Blendable;
      Block.Blendable_End := Blendable;
      Block.Segment_Limits :=
        [for I in Block.Segment_Limits'Range => (if I >= Capped_From then Caps else No_Motion_Limits)];
      Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 10_000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 100_000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 1_000_000.0 * mm / s**5];
      Block.Params.Continuous_Timing := Continuous;
      Block.Original_Segment_Feedrates :=
        [for I in Block.Original_Segment_Feedrates'Range => (if I >= Slow_From then 50.0 else 100.0) * mm / s];
      for I in Block.Corners'Range loop
         Block.Corners (I) :=
           [Origin with delta
              X_Axis => Origin (X_Axis) + 15.0 * mm * Dimensionless (I - 1) / Dimensionless (Block.N_Corners - 1),
              E_Axis => Origin (E_Axis) + 0.75 * mm * Dimensionless (I - 1) / Dimensionless (Block.N_Corners - 1)];
      end loop;
      Normalize_And_Blend (Block, Map, Work);
      Tested_Early_Kinematic_Limiter.Run (Block, Map);
      Plan_Kinematics (Block, Map, Work);
   end Prepare_Continuous_Line;

   function Planned_Time (Block : aliased Execution_Block) return Time;

   function Planned_Time (Block : aliased Execution_Block) return Time is
      Total : Time := 0.0 * s;
   begin
      for I in Block.Primitives'Range loop
         Total := Total + Segment_Time (Block'Access, I);
      end loop;
      return Total;
   end Planned_Time;

   procedure Test_Continuous_Passthrough_Timing (T : in out Trendy_Test.Operation'Class) is
      Work                      : aliased Planning_Workspace (Corners_Index'Last);
      One                       : aliased Execution_Block (2);
      Split, Continuous, Halved : aliased Execution_Block (Corners_Index'Last);
      Last                      : constant Corners_Index := Corners_Index'Last;
   begin
      T.Register;
      Prepare_Continuous_Line (One, Work'Access, Continuous => False);
      Prepare_Continuous_Line (Split, Work'Access, Continuous => False);
      Prepare_Continuous_Line (Continuous, Work'Access, Continuous => True);

      T.Assert
        ((for all I in Split.Primitives'Range =>
            Split.Timing_Run_Back (I) = 0 and then Split.Timing_Run_Ahead (I) = 0),
         "Without the switch every segment is its own timing run");
      T.Assert
        ((for all I in Continuous.Primitives'Range =>
            Timing_Run_First (Continuous'Access, I) = 2 and then Timing_Run_Last (Continuous'Access, I) = Last),
         "With the switch the collinear segments form one timing run");

      T.Assert
        (Planned_Time (Continuous) < 0.75 * Planned_Time (Split), "One run is much faster than per-segment ramps");
      T.Assert
        (abs (Planned_Time (Continuous) - Planned_Time (One)) <= 1.0E-9 * Planned_Time (One),
         "One run takes as long as one move of the same length");
      T.Assert
        (abs (Planned_Time (Continuous) - Timing_Motion_Time (Continuous'Access, 2)) <= 1.0E-12 * s,
         "Segment durations add up to the run's motion time");

      for I in Continuous.Primitives'First .. Continuous.Primitives'Last - 1 loop
         declare
            End_Time  : constant Time := Segment_Time (Continuous'Access, I);
            End_Pos   : constant Position := Segment_Pos_At_Time (Continuous'Access, I, End_Time);
            Start_Pos : constant Position := Segment_Pos_At_Time (Continuous'Access, I + 1, 0.0 * s);
         begin
            T.Assert (End_Time > 0.0 * s, "Every segment of a run has a positive duration");
            T.Assert
              (abs (End_Pos - Start_Pos) < 1.0E-9 * mm and then abs (End_Pos - Continuous.Corners (I)) < 1.0E-9 * mm,
               "Adjacent segments meet at their shared corner, including E");
            T.Assert
              (abs (Segment_Vel_Ratio_At_Time (Continuous'Access, I, End_Time)
                    - Segment_Vel_Ratio_At_Time (Continuous'Access, I + 1, 0.0 * s))
               < 1.0E-9,
               "Speed is continuous across interior corners");
            T.Assert
              (Continuous.Corner_Velocity_Limits (I) > 0.0 * mm / s, "Interior corners are passed while moving");
         end;
      end loop;

      declare
         --  Corner 3 is 2 mm in, while the run is still speeding up. A junction would have zero acceleration there.
         At_Corner : constant Time := Continuous.Timing_Time_Offsets (4);
         Step      : constant Time := 0.000_1 * s;
         Before    : constant Velocity := Timing_Velocity_At_Time (Continuous'Access, 2, At_Corner - Step);
         After     : constant Velocity := Timing_Velocity_At_Time (Continuous'Access, 2, At_Corner + Step);
      begin
         T.Assert ((After - Before) / (2.0 * Step) > 10.0 * mm / s**2, "The run keeps accelerating through a corner");
      end;

      declare
         --  Step through the block as Block_Executor does, carrying the remainder into each following segment.
         Current  : Time := 0.0 * s;
         Previous : Length := 0.0 * mm;
         Monotone : Boolean := True;
         Final    : Position := [others => 0.0 * mm];
      begin
         for I in Continuous.Primitives'Range loop
            while Current <= Segment_Time (Continuous'Access, I) loop
               Final := Segment_Pos_At_Time (Continuous'Access, I, Current);
               Monotone := Monotone and then Final (X_Axis) >= Previous - 1.0E-12 * mm;
               Previous := Final (X_Axis);
               Current := Current + 0.001 * s;
            end loop;
            Current := Current - Segment_Time (Continuous'Access, I);
         end loop;
         Final := Segment_Pos_At_Time (Continuous'Access, Last, Segment_Time (Continuous'Access, Last));
         T.Assert (Monotone, "Sampled positions never move backwards across segment boundaries");
         T.Assert
           (Final = [Continuous.Corners (Last) with delta E_Axis => Continuous.Extrusion_Reference_Positions (Last)],
            "The run stops exactly at its commanded end");
      end;

      Prepare_Continuous_Line (Halved, Work'Access, Continuous => True, Slow_From => 9);
      T.Assert
        (Timing_Run_Last (Halved'Access, 2) = 8
         and then Timing_Run_First (Halved'Access, Last) = 9
         and then Is_Timing_Junction (Halved, 8)
         and then not Is_Timing_Junction (Halved, 7),
         "A feedrate change ends a run and stays a junction");
   end Test_Continuous_Passthrough_Timing;

   procedure Test_Continuous_Profile_Window_Handoff (T : in out Trendy_Test.Operation'Class) is
      Work  : aliased Planning_Workspace (Corners_Index'Last);
      Block : aliased Execution_Block (12);
      Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      --  The slower second half is its own run, so the block has two cellular runs with different ceilings.
      Prepare_Continuous_Line (Block, Work'Access, Continuous => True, Slow_From => 7);
      Check_Window_Handoff (Block, Map, Work'Access, 1.0, "Continuous runs", T);
      T.Assert
        (Timing_Run_Last (Block'Access, 2) = 6 and then Timing_Run_Last (Block'Access, 7) = Block.N_Corners,
         "The limiter pass forms two multi-segment runs");
      T.Assert
        ((for some Eval of Work.Window_Evaluations (2) => Eval.Valid and then Eval.Cellular),
         "The limiter hands over cellular window evaluations");

      --  Inline blending replans a patch with fixed ends and a junction forced at its seam.
      Check_Window_Handoff
        (Block, Map, Work'Access, 1.0, "Forced junction", T, Fixed_Ends => True, Forced_Junction => 4);
      T.Assert
        (Timing_Run_Last (Block'Access, 2) = 4 and then Timing_Run_Last (Block'Access, 5) = 6,
         "The forced junction splits the first run");
   end Test_Continuous_Profile_Window_Handoff;

   procedure Test_Prepared_Timing_Evaluation (T : in out Trendy_Test.Operation'Class) is
      type Times is array (Positive range <>) of Time;

      Work      : aliased Planning_Workspace (Corners_Index'Last);
      Block     : aliased Execution_Block (12);
      Exercised : Boolean := False;
   begin
      T.Register;
      Prepare_Continuous_Line (Block, Work'Access, Continuous => True, Slow_From => 7);
      for Run_First in Block.Primitives'Range loop
         if Timing_Run_First (Block'Access, Run_First) = Run_First then
            declare
               Timing    : constant Timing_Evaluation :=
                 Prepare_Timing_Evaluation (Block'Access, Run_First, With_Ramp_End => True);
               Accel_End : constant Time := Timing.Prefix_Time + Timing.Ramp_End.Accel_Time;
               Coast_End : constant Time := Accel_End + Block.Feedrate_Profiles (Run_First).Coast;
               Exact     : Boolean := True;
               Ramps     : aliased constant Central_Ramps :=
                 Central_Ramps_Of (Block'Access, Run_First, Timing.Ramp_End);
               Bisected  : Boolean := True;
               --  Whether the run's distance as Assign_Timing_Members bisects it, from prepared ramps, is the
               --  distance as execution evaluates it. A member would otherwise start before its own offset.

               procedure Compare (Run_Time : Time);

               procedure Compare (Run_Time : Time) is
               begin
                  Exact :=
                    Exact
                    and then
                      Timing_Distance_At_Time (Block'Access, Run_First, Run_Time, Timing)
                      = Timing_Distance_At_Time (Block'Access, Run_First, Run_Time)
                    and then
                      Timing_Velocity_At_Time (Block'Access, Run_First, Run_Time, Timing)
                      = Timing_Velocity_At_Time (Block'Access, Run_First, Run_Time);
                  Bisected :=
                    Bisected
                    and then
                      Timing_Distance_At_Time (Block'Access, Run_First, Run_Time, Timing, Ramps'Access)
                      = Timing_Distance_At_Time
                          (Block'Access, Run_First, Run_Time, Assigned_Timing_Evaluation (Block'Access, Run_First));
               end Compare;
            begin
               T.Assert
                 (Timing.Motion_Time = Timing_Motion_Time (Block'Access, Run_First),
                  "Prepared and unprepared motion times agree for run" & Run_First'Image);
               T.Assert
                 (Assigned_Timing_Evaluation (Block'Access, Run_First)
                  = Prepare_Timing_Evaluation (Block'Access, Run_First),
                  "Timing from assigned members agrees exactly with a scan of run" & Run_First'Image);
               Exercised := Exercised or else Timing.Ramp_End.Accel_Time < Timing.Profile_Time;
               for K in 0 .. 1_000 loop
                  Compare (Timing.Motion_Time * (Dimensionless (K) / 1_000.0));
               end loop;
               for Boundary of Times'[Accel_End, Coast_End, Timing.Prefix_Time + Timing.Profile_Time] loop
                  Compare (Time'Adjacent (Boundary, -Time'Last));
                  Compare (Boundary);
                  Compare (Time'Adjacent (Boundary, Time'Last));
               end loop;
               --  Member boundaries are where Assign_Timing_Members' bisections ended.
               for I in Run_First .. Timing_Run_Last (Block'Access, Run_First) loop
                  if Block.Timing_Time_Offsets (I) > 0.0 * s then
                     Compare (Time'Adjacent (Block.Timing_Time_Offsets (I), -Time'Last));
                  end if;
                  Compare (Block.Timing_Time_Offsets (I));
                  Compare (Time'Adjacent (Block.Timing_Time_Offsets (I), Time'Last));
               end loop;
               T.Assert (Exact, "Prepared timing evaluates run" & Run_First'Image & " exactly as unprepared timing");
               T.Assert (Bisected, "Prepared ramps evaluate run" & Run_First'Image & " exactly as execution does");
            end;
         end if;
      end loop;
      T.Assert (Exercised, "Some run continues beyond its acceleration ramp");
   end Test_Prepared_Timing_Evaluation;

   procedure Test_Continuous_Timing_Blend_Seams (T : in out Trendy_Test.Operation'Class) is
      Work                  : aliased Planning_Workspace (Corners_Index'Last);
      Map                   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Left, Right           : aliased Execution_Block (6);
      Long_Left, Long_Right : aliased Execution_Block (Corners_Index'Last);
      Short_Left            : aliased Execution_Block (Blend_Radius + 1);
      Short_Right           : aliased Execution_Block (Blend_Radius + 6);
      Blended               : Boolean;
      Before                : Time;
   begin
      T.Register;
      Prepare_Continuous_Line (Left, Work'Access, Continuous => True);
      Left.Blendable_End := True;
      Prepare_Continuous_Line (Right, Work'Access, Continuous => True, Origin => Left.Corners (Left.N_Corners));
      T.Assert (Blendable_Boundary (Left, Right), "Window ends at run boundaries allow blending");
      Before := Planned_Time (Left) + Planned_Time (Right);

      Blend_Blocks (Left, Right, Map, Blended);
      T.Assert (Blended and then Left.Corner_Velocity_Limits (6) > 0.0 * mm / s, "A straight seam keeps moving");
      T.Assert (Planned_Time (Left) + Planned_Time (Right) < Before, "The blended seam is faster");
      T.Assert
        ((for all I in Left.Primitives'Range =>
            Timing_Run_First (Left'Access, I) = 2 and then Timing_Run_Last (Left'Access, I) = 6)
         and then
           (for all I in Right.Primitives'Range =>
              Timing_Run_First (Right'Access, I) = 2 and then Timing_Run_Last (Right'Access, I) = 6),
         "The seam stays a junction, so each block keeps its own runs");
      T.Assert
        (abs (Segment_Pos_At_Time (Left'Access, 6, Segment_Time (Left'Access, 6))
              - Segment_Pos_At_Time (Right'Access, 2, 0.0 * s))
         < 1.0E-8 * mm,
         "Position is continuous across the blended seam");

      --  A long line is one run, except at the corners where its blendable ends' windows stop.
      Prepare_Continuous_Line (Long_Left, Work'Access, Continuous => True, Blendable => True);
      Prepare_Continuous_Line
        (Long_Right,
         Work'Access,
         Continuous => True,
         Origin     => Long_Left.Corners (Long_Left.N_Corners),
         Blendable  => True);
      T.Assert
        (Timing_Run_Last (Long_Left'Access, 2) = Blend_Radius + 1
         and then Timing_Run_First (Long_Left'Access, Long_Left.N_Corners) = Long_Left.N_Corners - Blend_Radius + 1
         and then Blendable_Boundary (Long_Left, Long_Right),
         "Runs end at the splice corners, so a long passthrough line can still be blended");
      Before := Planned_Time (Long_Left) + Planned_Time (Long_Right);
      Blend_Blocks (Long_Left, Long_Right, Map, Blended);
      T.Assert
        (Blended and then Long_Left.Corner_Velocity_Limits (Long_Left.N_Corners) > 0.0 * mm / s,
         "A long straight seam keeps moving");
      T.Assert (Planned_Time (Long_Left) + Planned_Time (Long_Right) < Before, "The long blended seam is faster");
      T.Assert
        (abs (Segment_Pos_At_Time
                (Long_Left'Access, Long_Left.N_Corners, Segment_Time (Long_Left'Access, Long_Left.N_Corners))
              - Segment_Pos_At_Time (Long_Right'Access, 2, 0.0 * s))
         < 1.0E-8 * mm,
         "Position is continuous across the long blended seam");

      --  Short_Right is short enough that the corner kept for its own end lies inside the seam's window.
      Prepare_Continuous_Line (Short_Left, Work'Access, Continuous => True, Blendable => True);
      Prepare_Continuous_Line
        (Short_Right,
         Work'Access,
         Continuous => True,
         Origin     => Short_Left.Corners (Short_Left.N_Corners),
         Blendable  => True);
      Blend_Blocks (Short_Left, Short_Right, Map, Blended);
      T.Assert
        (Blended and then Is_Timing_Junction (Short_Right, Short_Right.N_Corners - Blend_Radius),
         "The blend keeps the corner for the following block's own end a junction");
   end Test_Continuous_Timing_Blend_Seams;

   procedure Prepare_Gentle_Corners
     (Block : aliased out Execution_Block; Work : not null access Planning_Workspace; Continuous : Boolean);
   --  Plan an extruding path under the Benchy limits: a right angle at corner 4 and gentle stereographic corners
   --  elsewhere. Corners 2 and 5 follow short moves from a stop, so they are passed while still speeding up.

   procedure Prepare_Gentle_Corners
     (Block : aliased out Execution_Block; Work : not null access Planning_Workspace; Continuous : Boolean)
   is
      Map : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      Reset_Early_Limiter_Block (Block);
      Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Block.Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
      Block.Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
      Block.Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
      Block.Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
      Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
      Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
      Block.Params.Continuous_Timing := Continuous;
      Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
      Block.Corners :=
        [[others => 0.0 * mm],
         [X_Axis => 3.0 * mm, others => 0.0 * mm],
         [X_Axis => 13.0 * mm, Y_Axis => 0.2 * mm, others => 0.0 * mm],
         [X_Axis => 23.0 * mm, Y_Axis => 0.6 * mm, others => 0.0 * mm],
         [X_Axis => 23.0 * mm, Y_Axis => 3.6 * mm, others => 0.0 * mm],
         [X_Axis => 22.9 * mm, Y_Axis => 13.6 * mm, others => 0.0 * mm],
         [X_Axis => 22.5 * mm, Y_Axis => 23.6 * mm, others => 0.0 * mm]];
      for I in Block.Primitives'Range loop
         Block.Corners (I) (E_Axis) := Block.Corners (I - 1) (E_Axis) + 0.04 * Primitive_Length (Block'Access, I);
      end loop;
      Normalize_And_Blend (Block, Map, Work);
      Tested_Early_Kinematic_Limiter.Run (Block, Map);
      Plan_Kinematics (Block, Map, Work);
   end Prepare_Gentle_Corners;

   procedure Test_Run_Distance_Never_Decreases (T : in out Trendy_Test.Operation'Class) is
      --  The prefix, the central profile and the suffix of a run are evaluated separately, and each ends within
      --  rounding of where the next begins. The run's distance, as execution evaluates it, must not decrease where
      --  one hands over to the next or where the run ends: Assign_Timing_Members bisects it for the member
      --  boundaries. It is evaluated at the machine numbers around each join and at times across the run.
      --
      --  Rounding makes a piece overshoot only now and then, so each run is also evaluated with its window and its
      --  whole distance shortened by a part in 1.0E9. Each of its pieces then ends well beyond where the next
      --  begins.

      Steps : constant := 40;
      --  How many machine numbers on each side of a join are evaluated.

      Shortened : constant Dimensionless := 1.0 - 1.0E-9;

      Work    : aliased Planning_Workspace (Corners_Index'Last);
      Corners : aliased Execution_Block (7);
      Line    : aliased Execution_Block (12);

      Runs, With_Prefix, With_Suffix                          : Natural := 0;
      At_Prefix_End, At_Central_End, At_Run_End, Between_Them : Natural := 0;
      --  How many times the distance decreased around each join and across the runs.

      procedure Check_Run
        (Block : aliased Execution_Block; Run_First : Finishing_Corners_Index; Timing : Timing_Evaluation);

      procedure Check_Run
        (Block : aliased Execution_Block; Run_First : Finishing_Corners_Index; Timing : Timing_Evaluation)
      is
         function Distance (Run_Time : Time) return Length
         is (Timing_Distance_At_Time (Block'Access, Run_First, Run_Time, Timing));

         procedure Walk_Around (Centre : Time; Decreases : in out Natural);

         procedure Walk_Around (Centre : Time; Decreases : in out Natural) is
            At_Time  : Time := Centre;
            Previous : Length;
         begin
            for I in 1 .. Steps loop
               exit when At_Time <= 0.0 * s;
               At_Time := Time'Pred (At_Time);
            end loop;
            Previous := Distance (At_Time);
            for I in 1 .. 2 * Steps loop
               At_Time := Time'Succ (At_Time);
               if Distance (At_Time) < Previous then
                  Decreases := @ + 1;
               end if;
               Previous := Distance (At_Time);
            end loop;
         end Walk_Around;

         Previous : Length := Distance (0.0 * s);
      begin
         if Timing.Prefix_Time > 0.0 * s then
            Walk_Around (Timing.Prefix_Time, At_Prefix_End);
         end if;
         if Timing.Suffix_Time > 0.0 * s then
            Walk_Around (Timing.Prefix_Time + Timing.Profile_Time, At_Central_End);
         end if;
         Walk_Around (Timing.Motion_Time, At_Run_End);
         for K in 1 .. 1_000 loop
            declare
               Here : constant Length := Distance (Timing.Motion_Time * (Dimensionless (K) / 1_000.0));
            begin
               if Here < Previous then
                  Between_Them := @ + 1;
               end if;
               Previous := Here;
            end;
         end loop;
         T.Assert
           (Distance (0.0 * s) = 0.0 * mm and then Distance (Timing.Motion_Time) = Timing.Total_Distance,
            "Run" & Run_First'Image & " starts at zero and ends at its whole distance");
      end Check_Run;

      procedure Check (Block : aliased in out Execution_Block);

      procedure Check (Block : aliased in out Execution_Block) is
      begin
         for Run_First in Block.Primitives'Range loop
            if Timing_Run_First (Block'Access, Run_First) = Run_First then
               declare
                  Timing : constant Timing_Evaluation := Assigned_Timing_Evaluation (Block'Access, Run_First);
                  Window : constant Profile_Window := Block.Profile_Windows (Run_First);
               begin
                  Runs := @ + 1;
                  if Timing.Prefix_Time > 0.0 * s then
                     With_Prefix := @ + 1;
                  end if;
                  if Timing.Suffix_Time > 0.0 * s then
                     With_Suffix := @ + 1;
                  end if;
                  Check_Run (Block, Run_First, Timing);
                  Block.Profile_Windows (Run_First) :=
                    (Start_Distance => Shortened * Window.Start_Distance, Distance => Shortened * Window.Distance);
                  Check_Run
                    (Block,
                     Run_First,
                     (Has_Ramp_End   => False,
                      Prefix_Time    => Timing.Prefix_Time,
                      Profile_Time   => Timing.Profile_Time,
                      Suffix_Time    => Timing.Suffix_Time,
                      Motion_Time    => Timing.Motion_Time,
                      Total_Distance => Shortened * Timing.Total_Distance));
                  Block.Profile_Windows (Run_First) := Window;
               end;
            end if;
         end loop;
      end Check;
   begin
      T.Register;
      for Continuous in Boolean loop
         Prepare_Gentle_Corners (Corners, Work'Access, Continuous);
         Check (Corners);
         for Slow_From in Corners_Index range 3 .. 11 loop
            if Slow_From mod 2 = 1 then
               Prepare_Continuous_Line (Line, Work'Access, Continuous, Slow_From => Slow_From);
               Check (Line);
            end if;
         end loop;
      end loop;
      T.Assert
        (At_Prefix_End = 0 and then At_Central_End = 0 and then At_Run_End = 0 and then Between_Them = 0,
         "The run distance decreases where the prefix, the central profile and the run end, and between:"
         & At_Prefix_End'Image
         & At_Central_End'Image
         & At_Run_End'Image
         & Between_Them'Image);
      T.Assert
        (Runs >= 50 and then With_Prefix >= 2 and then With_Suffix >= 2,
         "The fixtures have runs, some with a prefix and some with a suffix:"
         & Runs'Image
         & With_Prefix'Image
         & With_Suffix'Image);
   end Test_Run_Distance_Never_Decreases;

   procedure Check_Sampled_Axial_Limits
     (Block : aliased Execution_Block; Name : String; T : in out Trendy_Test.Operation'Class);
   --  Sample the block as the executor does and bound each axis's velocity, acceleration, jerk and snap by central
   --  differences. This checks the certified plan without using any planner bound. The tolerances cover the
   --  differences' truncation error at crackle steps.

   procedure Check_Sampled_Axial_Limits
     (Block : aliased Execution_Block; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      Step    : constant Time := 0.000_05 * s;
      Count   : constant Positive := Positive (Planned_Time (Block) / Step) + 1;
      type Samples is array (1 .. Count) of Position;
      Points  : Samples;
      Current : Time := 0.0 * s;
      Segment : Finishing_Corners_Index := Block.Primitives'First;
   begin
      for K in Points'Range loop
         while Current > Segment_Time (Block'Access, Segment) and then Segment < Block.N_Corners loop
            Current := Current - Segment_Time (Block'Access, Segment);
            Segment := Segment + 1;
         end loop;
         Points (K) :=
           Segment_Pos_At_Time (Block'Access, Segment, Time'Min (Current, Segment_Time (Block'Access, Segment)));
         Current := Current + Step;
      end loop;
      for Axis in Axis_Name loop
         declare
            V_Max : Velocity := 0.0 * mm / s;
            A_Max : Acceleration := 0.0 * mm / s**2;
            J_Max : Jerk := 0.0 * mm / s**3;
            S_Max : Snap := 0.0 * mm / s**4;
         begin
            for K in Points'First + 2 .. Points'Last - 2 loop
               declare
                  M2 : constant Length := Points (K - 2) (Axis);
                  M1 : constant Length := Points (K - 1) (Axis);
                  P0 : constant Length := Points (K) (Axis);
                  P1 : constant Length := Points (K + 1) (Axis);
                  P2 : constant Length := Points (K + 2) (Axis);
               begin
                  V_Max := Velocity'Max (V_Max, abs (P1 - M1) / (2.0 * Step));
                  A_Max := Acceleration'Max (A_Max, abs (P1 - 2.0 * P0 + M1) / Step**2);
                  J_Max := Jerk'Max (J_Max, abs (P2 - 2.0 * P1 + 2.0 * M1 - M2) / (2.0 * Step**3));
                  S_Max := Snap'Max (S_Max, abs (P2 - 4.0 * P1 + 6.0 * P0 - 4.0 * M1 + M2) / Step**4);
               end;
            end loop;
            T.Assert
              (V_Max <= 1.001 * Block.Params.Axial_Velocity_Maxes (Axis)
               and then A_Max <= 1.01 * Block.Params.Axial_Acceleration_Maxes (Axis)
               and then J_Max <= 1.05 * Block.Params.Axial_Jerk_Maxes (Axis)
               and then S_Max <= 1.2 * Block.Params.Axial_Snap_Maxes (Axis),
               Name & ": sampled " & Axis'Image & " derivatives stay within their limits");
         end;
      end loop;
   end Check_Sampled_Axial_Limits;

   procedure Test_Continuous_Curved_Merges (T : in out Trendy_Test.Operation'Class) is
      Work    : aliased Planning_Workspace (7);
      Off, On : aliased Execution_Block (7);
      Merged  : Natural := 0;
   begin
      T.Register;
      Prepare_Gentle_Corners (Off, Work'Access, Continuous => False);
      Prepare_Gentle_Corners (On, Work'Access, Continuous => True);

      T.Assert
        ((for all I in Off.Primitives'Range => Off.Timing_Run_Back (I) = 0 and then Off.Timing_Run_Ahead (I) = 0),
         "Without the switch no corner is merged");
      for I in On.Corners'First + 1 .. On.Corners'Last - 1 loop
         if not Is_Timing_Junction (On, I) then
            Merged := Merged + 1;
            T.Assert
              (Transition_Kind (On.Corner_Transitions (I)) = Stereographic_Transition,
               "Merged corners are curved stereographic blends");
         end if;
      end loop;
      T.Assert (Merged > 0, "At least one gentle curved corner is merged");
      T.Assert (Is_Timing_Junction (On, 4), "The binding right angle stays a junction");
      T.Assert (Planned_Time (On) < Planned_Time (Off), "Merging is kept only where it is faster");

      for I in On.Corners'First + 1 .. On.Corners'Last - 1 loop
         if not Is_Timing_Junction (On, I) then
            declare
               End_Time : constant Time := Segment_Time (On'Access, I);
            begin
               T.Assert
                 (abs (Segment_Pos_At_Time (On'Access, I, End_Time) - Segment_Pos_At_Time (On'Access, I + 1, 0.0 * s))
                  < 1.0E-9 * mm,
                  "Position is continuous across a merged curved corner");
               T.Assert
                 (abs (Segment_Vel_Ratio_At_Time (On'Access, I, End_Time)
                       - Segment_Vel_Ratio_At_Time (On'Access, I + 1, 0.0 * s))
                  < 1.0E-9,
                  "Speed is continuous across a merged curved corner");
            end;
         end if;
      end loop;

      Check_Sampled_Axial_Limits (Off, "Per-segment plan", T);
      Check_Sampled_Axial_Limits (On, "Merged plan", T);
   end Test_Continuous_Curved_Merges;

   procedure Test_Cellular_Certificate (T : in out Trendy_Test.Operation'Class) is
      Params  : Kinematic_Parameters;
      Radius  : constant Length := 5.0 * mm;
      Curved  : constant Unit_Speed_Axial_Derivative_Bounds :=
        (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
         Acceleration => [X_Axis | Y_Axis => 1.0 / Radius, others => 0.0 / mm],
         Jerk         => [X_Axis | Y_Axis => 1.0 / Radius**2, others => 0.0 / mm**2],
         Snap         => [X_Axis | Y_Axis => 1.0 / Radius**3, others => 0.0 / mm**3],
         Crackle      => [X_Axis | Y_Axis => 1.0 / Radius**4, others => 0.0 / mm**4]);
      Ceiling : Velocity;
      Eval    : Profile_Window_Evaluation;
   begin
      T.Register;
      Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
      Ceiling := Constant_Speed_Axial_Ceiling (Params, Curved, 250.0 * mm / s);
      Eval :=
        (Valid         => True,
         Window        => (Start_Distance => 0.0 * mm, Distance => 30.0 * mm),
         Limits        =>
           Mixed_Derivative_Limits (Params, (Velocity => Curved.Velocity, others => <>), 250.0 * mm / s).Limits,
         Max_Vel       => Ceiling,
         Start_Max_Vel => Ceiling,
         End_Max_Vel   => Ceiling,
         Bounds        => Curved,
         Curved        => True,
         Cellular      => True,
         XYZE_Curved   => False);

      declare
         --  A ramp across one constant-curvature cell: tangential acceleration must make room for curvature.
         Cells  : constant Path_Cells :=
           [(Start       => 0.0 * mm,
             Stop        => 30.0 * mm,
             Bounds      => Curved,
             Ceiling     => Ceiling,
             Curved      => True,
             XYZE_Curved => False)];
         Caches : Path_Cell_Caches (Cells'Range);
         Result : constant Window_Profile_Result :=
           Cellular_Profile_At_Peak (Params, Cells, Caches, Eval, 0.0 * mm / s, 0.0 * mm / s, 0.8 * Ceiling);
      begin
         T.Assert (Result.Valid, "A ramp across a curved cell converges to a certified stretch");
         T.Assert
           (Result.Max_Crackle < Eval.Limits.Crackle_Max and then Result.Decel_Crackle < Eval.Limits.Crackle_Max,
            "Both ramps are stretched below the tangent-only envelope");
         for Is_Accel in Boolean loop
            declare
               Ramp  : constant Feedrate_Profile_Times :=
                 (if Is_Accel then Result.Profile.Accel else Result.Profile.Decel);
               C     : constant Crackle := (if Is_Accel then Result.Max_Crackle else Result.Decel_Crackle);
               Peaks : constant Scalar_Derivative_Limits :=
                 (Acceleration_Max => C * Ramp (1) * (Ramp (1) + Ramp (2)) * (2.0 * Ramp (1) + Ramp (2) + Ramp (3)),
                  Jerk_Max         => C * Ramp (1) * (Ramp (1) + Ramp (2)),
                  Snap_Max         => C * Ramp (1),
                  Crackle_Max      => C);
            begin
               T.Assert
                 (Mixed_Derivative_Time_Scale (Params, Curved, 0.8 * Ceiling, Peaks) >= 0.999,
                  "Each stretched ramp passes the curved cell's certificate directly");
            end;
         end loop;
      end;

      declare
         --  The same window without curvature needs no stretch.
         Cells  : constant Path_Cells :=
           [(Start       => 0.0 * mm,
             Stop        => 30.0 * mm,
             Bounds      => (Velocity => Curved.Velocity, others => <>),
             Ceiling     => 250.0 * mm / s,
             Curved      => False,
             XYZE_Curved => False)];
         Caches : Path_Cell_Caches (Cells'Range);
         Result : constant Window_Profile_Result :=
           Cellular_Profile_At_Peak (Params, Cells, Caches, Eval, 0.0 * mm / s, 0.0 * mm / s, 0.8 * Ceiling);
      begin
         T.Assert
           (Result.Valid
            and then Result.Max_Crackle = Eval.Limits.Crackle_Max
            and then Result.Decel_Crackle = Eval.Limits.Crackle_Max,
            "Straight cells keep the tangent-only ramps");
      end;

      declare
         --  A straight window between two tight corners, entered and left at the corners' ceiling, which is all their
         --  curvature allows. The corners only touch the window's ends, where the ramps begin and end.
         Corner_Radius  : constant Length := 0.05 * mm;
         Tight          : constant Unit_Speed_Axial_Derivative_Bounds :=
           (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
            Acceleration => [X_Axis | Y_Axis => 1.0 / Corner_Radius, others => 0.0 / mm],
            Jerk         => [X_Axis | Y_Axis => 1.0 / Corner_Radius**2, others => 0.0 / mm**2],
            Snap         => [X_Axis | Y_Axis => 1.0 / Corner_Radius**3, others => 0.0 / mm**3],
            Crackle      => [X_Axis | Y_Axis => 1.0 / Corner_Radius**4, others => 0.0 / mm**4]);
         Corner_Ceiling : constant Velocity := Constant_Speed_Axial_Ceiling (Params, Tight, 250.0 * mm / s);
         Straight       : constant Unit_Speed_Axial_Derivative_Bounds := (Velocity => Curved.Velocity, others => <>);
         Cells          : constant Path_Cells :=
           [(Start       => 0.0 * mm,
             Stop        => 0.05 * mm,
             Bounds      => Tight,
             Ceiling     => Corner_Ceiling,
             Curved      => True,
             XYZE_Curved => False),
            (Start       => 0.05 * mm,
             Stop        => 30.05 * mm,
             Bounds      => Straight,
             Ceiling     => Ceiling,
             Curved      => False,
             XYZE_Curved => False),
            (Start       => 30.05 * mm,
             Stop        => 30.1 * mm,
             Bounds      => Tight,
             Ceiling     => Corner_Ceiling,
             Curved      => True,
             XYZE_Curved => False)];
         Caches         : Path_Cell_Caches (Cells'Range);
         Inner          : constant Profile_Window_Evaluation :=
           (Eval with delta Window => (Start_Distance => 0.05 * mm, Distance => 30.0 * mm));
         Result         : constant Window_Profile_Result :=
           Cellular_Profile_At_Peak (Params, Cells, Caches, Inner, Corner_Ceiling, Corner_Ceiling, 0.8 * Ceiling);
      begin
         T.Assert
           (Result.Valid
            and then Result.Max_Crackle = Inner.Limits.Crackle_Max
            and then Result.Decel_Crackle = Inner.Limits.Crackle_Max,
            "Cells that only touch a ramp's ends leave it unstretched");
      end;

      declare
         type Fractions is array (Positive range <>) of Dimensionless;
         type Times is array (Positive range <>) of Time;
         Ramp_Up   : constant Feedrate_Profile_Times :=
           Optimal_Profile_For_Delta_V
             (50.0 * mm / s, 5_000.0 * mm / s**2, 500_000.0 * mm / s**3, 5.0E8 * mm / s**4, 5.0E11 * mm / s**5);
         Ramp_Down : constant Feedrate_Profile_Times :=
           Optimal_Profile_For_Delta_V
             (30.0 * mm / s, 2_000.0 * mm / s**2, 200_000.0 * mm / s**3, 2.0E8 * mm / s**4, 2.0E11 * mm / s**5);
         Profile   : constant Feedrate_Profile := (Accel => Ramp_Up, Coast => 0.01 * s, Decel => Ramp_Down);
         Up        : constant Crackle := 5.0E11 * mm / s**5;
         Down      : constant Crackle := 2.0E11 * mm / s**5;
         Start     : constant Velocity := 10.0 * mm / s;
         Peak      : constant Velocity := Fast_Velocity_At_Max_Time (Ramp_Up, Up, Start);
         Total     : constant Time := Total_Time (Profile);
         Accel_End : constant Time := Total_Time (Ramp_Up);
         Epsilon   : constant Time := 1.0E-9 * s;
      begin
         for Fraction of Fractions'[0.0, 0.1, 0.3, 0.5, 0.7, 0.9, 1.0] loop
            T.Assert
              (Profile_Distance_At_Time (Profile, Fraction * Total, Up, Up, Start)
               = Distance_At_Time (Profile, Fraction * Total, Up, Start)
               and then
                 Profile_Velocity_At_Time (Profile, Fraction * Total, Up, Up, Start)
                 = Velocity_At_Time (Profile, Fraction * Total, Up, Start),
               "Equal ramp crackles evaluate exactly as one crackle");
         end loop;
         T.Assert
           (abs (Profile_Distance_At_Time (Profile, Total, Up, Down, Start)
                 - (Fast_Distance_At_Max_Time (Ramp_Up, Up, Start)
                    + Peak * Profile.Coast
                    + Fast_Distance_At_Max_Time (Ramp_Down, -Down, Peak)))
            < 1.0E-12 * mm
            and then
              abs (Profile_Velocity_At_Time (Profile, Total, Up, Down, Start)
                   - Fast_Velocity_At_Max_Time (Ramp_Down, -Down, Peak))
              < 1.0E-9 * mm / s,
            "Separate ramp crackles drive each ramp to its own end");
         for Join of Times'[Accel_End, Accel_End + Profile.Coast] loop
            T.Assert
              (abs (Profile_Velocity_At_Time (Profile, Join + Epsilon, Up, Down, Start)
                    - Profile_Velocity_At_Time (Profile, Join - Epsilon, Up, Down, Start))
               < 1.0E-6 * mm / s,
               "Speed is continuous where the coast meets each ramp");
         end loop;
      end;
   end Test_Cellular_Certificate;

   procedure Test_Cellular_Full_Cell_Stretch (T : in out Trendy_Test.Operation'Class) is
      Params : Kinematic_Parameters;
      type Curvatures is array (1 .. 3) of Curvature;
      type Offsets is array (Positive range <>) of Length;
      type Peaks is array (Positive range <>) of Velocity;
      Curve : constant Curvatures := [0.04 / mm, 0.008 / mm, 320.0 / mm];

      procedure Check (Reverse_Path : Boolean; Offset : Length; Peak : Velocity);

      procedure Check (Reverse_Path : Boolean; Offset : Length; Peak : Velocity) is
         Distance  : constant Length := 164.0 * mm;
         Start_Vel : constant Velocity := (if Reverse_Path then 1.55 * mm / s else 0.0 * mm / s);
         End_Vel   : constant Velocity := (if Reverse_Path then 0.0 * mm / s else 1.55 * mm / s);
         Tight     : constant Positive := (if Reverse_Path then 1 else 3);
         Cells     : Path_Cells (Curve'Range);
         Caches    : Path_Cell_Caches (Cells'Range);
         Eval      : Profile_Window_Evaluation;
      begin
         for I in Cells'Range loop
            declare
               K      : constant Curvature := Curve (if Reverse_Path then 4 - I else I);
               Bounds : constant Unit_Speed_Axial_Derivative_Bounds :=
                 (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
                  Acceleration => [X_Axis | Y_Axis => K, others => 0.0 / mm],
                  Jerk         => [X_Axis | Y_Axis => K**2, others => 0.0 / mm**2],
                  Snap         => [X_Axis | Y_Axis => K**3, others => 0.0 / mm**3],
                  Crackle      => [X_Axis | Y_Axis => K**4, others => 0.0 / mm**4]);
            begin
               Cells (I) :=
                 (Start       => Offset + Dimensionless (I - 1) / 3.0 * Distance,
                  Stop        => Offset + Dimensionless (I) / 3.0 * Distance,
                  Bounds      => Bounds,
                  Ceiling     => Constant_Speed_Axial_Ceiling (Params, Bounds, 250.0 * mm / s),
                  Curved      => True,
                  XYZE_Curved => False);
            end;
         end loop;
         Eval :=
           (Valid         => True,
            Window        => (Start_Distance => Offset, Distance => Distance),
            Limits        =>
              Mixed_Derivative_Limits
                (Params, (Velocity => Cells (1).Bounds.Velocity, others => <>), 250.0 * mm / s)
                .Limits,
            Max_Vel       => Cells (Tight).Ceiling,
            Start_Max_Vel => Cells (1).Ceiling,
            End_Max_Vel   => Cells (3).Ceiling,
            Bounds        => Cells (Tight).Bounds,
            Curved        => True,
            Cellular      => True,
            XYZE_Curved   => False);
         declare
            Result : constant Window_Profile_Result :=
              Cellular_Profile_At_Peak (Params, Cells, Caches, Eval, Start_Vel, End_Vel, Peak);
            Total  : constant Time := Total_Time (Result.Profile);
         begin
            T.Assert (Result.Valid, "A short ramp stretches across the full cell within the attempt budget");
            if not Result.Valid then
               return;
            end if;
            T.Assert
              (abs (Profile_Distance_At_Time
                      (Result.Profile, Total, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel)
                    - Distance)
               < 1.0E-8 * mm
               and then
                 abs (Profile_Velocity_At_Time
                        (Result.Profile, Total, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel)
                      - End_Vel)
                 < 1.0E-8 * mm / s,
               "Stretching preserves distance and endpoint speed in both directions");
            for I in 0 .. 500 loop
               declare
                  At_Time : constant Time := Total * Dimensionless (I) / 500.0;
                  X       : constant Length :=
                    Offset
                    + Profile_Distance_At_Time
                        (Result.Profile, At_Time, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel);
                  V       : constant Velocity :=
                    Profile_Velocity_At_Time
                      (Result.Profile, At_Time, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel);
               begin
                  for Cell of Cells loop
                     if X >= Cell.Start and then X <= Cell.Stop then
                        T.Assert (V <= Cell.Ceiling * (1.0 + 1.0E-9), "The stretched ramp respects each cell ceiling");
                     end if;
                  end loop;
               end;
            end loop;
            --  The speed samples above are far apart beside the ramp at the loose end, which lasts milliseconds, and
            --  check no derivative. Check every axial derivative, through the chain rule from the speed and the ramp's
            --  derivatives, at each stage boundary and densely inside both ramps, in every cell holding the point.
            --  A ramp's ends are left out: a cell which only touches a ramp there holds none of its motion.
            for Decelerating in Boolean loop
               declare
                  Times        : constant Feedrate_Profile_Times :=
                    (if Decelerating then Result.Profile.Decel else Result.Profile.Accel);
                  Signed       : constant Crackle :=
                    (if Decelerating then -Result.Decel_Crackle else Result.Max_Crackle);
                  Ramp_Start   : constant Time :=
                    (if Decelerating then Total_Time (Result.Profile.Accel) + Result.Profile.Coast else 0.0 * s);
                  Ramp_Time    : constant Time := Total_Time (Times);
                  Durations    : constant array (1 .. 15) of Time :=
                    [Times (1),
                     Times (2),
                     Times (1),
                     Times (3),
                     Times (1),
                     Times (2),
                     Times (1),
                     Times (4),
                     Times (1),
                     Times (2),
                     Times (1),
                     Times (3),
                     Times (1),
                     Times (2),
                     Times (1)];
                  Stage_End    : Time := 0.0 * s;
                  Samples      : constant := 400;

                  procedure Check_At (Local : Time);

                  procedure Check_At (Local : Time) is
                     X  : constant Length :=
                       Offset
                       + Profile_Distance_At_Time
                           (Result.Profile, Ramp_Start + Local, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel);
                     V  : constant Velocity :=
                       Profile_Velocity_At_Time
                         (Result.Profile, Ramp_Start + Local, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel);
                     A  : constant Acceleration := abs Acceleration_At_Time (Times, Local, Signed);
                     J  : constant Jerk := abs Jerk_At_Time (Times, Local, Signed);
                     Sn : constant Snap := abs Snap_At_Time (Times, Local, Signed);
                     Cr : constant Crackle := abs Crackle_At_Time (Times, Local, Signed);
                     Slack : constant Dimensionless := 1.0 + 1.0E-6;
                  begin
                     for Cell of Cells loop
                        if X >= Cell.Start and then X <= Cell.Stop then
                           for Axis in Axis_Name loop
                              declare
                                 B : Unit_Speed_Axial_Derivative_Bounds renames Cell.Bounds;
                              begin
                                 T.Assert
                                   (B.Acceleration (Axis) * V**2 + B.Velocity (Axis) * A
                                    <= Params.Axial_Acceleration_Maxes (Axis) * Slack,
                                    "The stretched ramp's axial acceleration is certified in each cell");
                                 T.Assert
                                   (B.Jerk (Axis) * V**3 + 3.0 * B.Acceleration (Axis) * V * A + B.Velocity (Axis) * J
                                    <= Params.Axial_Jerk_Maxes (Axis) * Slack,
                                    "The stretched ramp's axial jerk is certified in each cell");
                                 T.Assert
                                   (B.Snap (Axis) * V**4 + 6.0 * B.Jerk (Axis) * V**2 * A
                                    + 3.0 * B.Acceleration (Axis) * A**2
                                    + 4.0 * B.Acceleration (Axis) * V * J
                                    + B.Velocity (Axis) * Sn
                                    <= Params.Axial_Snap_Maxes (Axis) * Slack,
                                    "The stretched ramp's axial snap is certified in each cell");
                                 T.Assert
                                   (B.Crackle (Axis) * V**5 + 10.0 * B.Snap (Axis) * V**3 * A
                                    + 15.0 * B.Jerk (Axis) * V * A**2
                                    + 10.0 * B.Jerk (Axis) * V**2 * J
                                    + 10.0 * B.Acceleration (Axis) * A * J
                                    + 5.0 * B.Acceleration (Axis) * V * Sn
                                    + B.Velocity (Axis) * Cr
                                    <= Params.Axial_Crackle_Maxes (Axis) * Slack,
                                    "The stretched ramp's axial crackle is certified in each cell");
                              end;
                           end loop;
                        end if;
                     end loop;
                  end Check_At;
               begin
                  for Stage_Duration of Durations loop
                     Stage_End := Stage_End + Stage_Duration;
                     if Stage_End > 0.0 * s and then Stage_End < Ramp_Time then
                        Check_At (Stage_End);
                     end if;
                  end loop;
                  for I in 1 .. Samples - 1 loop
                     Check_At (Ramp_Time * Dimensionless (I) / Dimensionless (Samples));
                  end loop;
               end;
            end loop;
         end;
         declare
            Inner : constant Profile_Window_Evaluation :=
              (Eval with delta
                 Window =>
                   (Start_Distance => Cells (Tight).Start, Distance => Cells (Tight).Stop - Cells (Tight).Start));
         begin
            T.Assert
              (not Cellular_Profile_At_Peak
                 (Params, Cells, Caches, Inner, 1.55 * mm / s, 1.55 * mm / s, Peak)
                 .Valid,
               "A peak above the ceiling throughout the window remains infeasible");
         end;
      end Check;
   begin
      T.Register;
      Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
      --  These peaks used to exhaust all 16 attempts while the short initial ramp remained inside the long cell.
      --  Reverse the path to exercise acceleration too, and translate it to check the boundary's coordinate system.
      for Reverse_Path in Boolean loop
         for Offset of Offsets'[0.0 * mm, 1_000.0 * mm] loop
            for Peak of Peaks'[1.695 * mm / s, 1.7 * mm / s, 1.738214 * mm / s, 1.79 * mm / s] loop
               Check (Reverse_Path, Offset, Peak);
            end loop;
         end loop;
      end loop;
   end Test_Cellular_Full_Cell_Stretch;

   procedure Test_Cellular_Profile_Search (T : in out Trendy_Test.Operation'Class) is
      type Cell_Curvatures is array (1 .. 3) of Curvature;

      Params : Kinematic_Parameters;

      function Bounds_For (K : Curvature) return Unit_Speed_Axial_Derivative_Bounds
      is (Velocity     => [X_Axis | Y_Axis => 1.0, others => 0.0],
          Acceleration => [X_Axis | Y_Axis => K, others => 0.0 / mm],
          Jerk         => [X_Axis | Y_Axis => K**2, others => 0.0 / mm**2],
          Snap         => [X_Axis | Y_Axis => K**3, others => 0.0 / mm**3],
          Crackle      => [X_Axis | Y_Axis => K**4, others => 0.0 / mm**4]);

      procedure Check
        (Distance           : Length;
         Curvatures         : Cell_Curvatures;
         Start_Vel, End_Vel : Velocity;
         Maximum_Time       : Time);

      procedure Check
        (Distance           : Length;
         Curvatures         : Cell_Curvatures;
         Start_Vel, End_Vel : Velocity;
         Maximum_Time       : Time)
      is
         Cells : Path_Cells (Curvatures'Range);
         Eval  : Profile_Window_Evaluation;
      begin
         for I in Cells'Range loop
            declare
               Bounds : constant Unit_Speed_Axial_Derivative_Bounds := Bounds_For (Curvatures (I));
            begin
               Cells (I) :=
                 (Start       => Dimensionless (I - 1) / 3.0 * Distance,
                  Stop        => Dimensionless (I) / 3.0 * Distance,
                  Bounds      => Bounds,
                  Ceiling     => Constant_Speed_Axial_Ceiling (Params, Bounds, 250.0 * mm / s),
                  Curved      => True,
                  XYZE_Curved => False);
            end;
         end loop;
         Eval :=
           (Valid         => True,
            Window        => (Start_Distance => 0.0 * mm, Distance => Distance),
            Limits        =>
              Mixed_Derivative_Limits
                (Params, (Velocity => Cells (1).Bounds.Velocity, others => <>), 250.0 * mm / s)
                .Limits,
            Max_Vel       => Velocity'Min (Cells (1).Ceiling, Cells (3).Ceiling),
            Start_Max_Vel => Cells (1).Ceiling,
            End_Max_Vel   => Cells (3).Ceiling,
            Bounds        =>
              Bounds_For (Curvature'Max (Curvatures (1), Curvature'Max (Curvatures (2), Curvatures (3)))),
            Curved        => True,
            Cellular      => True,
            XYZE_Curved   => False);
         declare
            Result : constant Window_Profile_Result :=
              Generate_Cellular_Profile (Params, Cells, Eval, Start_Vel, End_Vel);
            Total  : constant Time := Total_Time (Result.Profile);
         begin
            T.Assert (Result.Valid, "Different cell curvatures admit a certified profile");
            if not Result.Valid then
               return;
            end if;
            T.Assert (Total <= Maximum_Time, "Cellular search retains faster intermediate peaks");
            T.Assert
              (abs (Profile_Distance_At_Time
                      (Result.Profile, Total, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel)
                    - Distance)
               < 1.0E-8 * mm
               and then
                 abs (Profile_Velocity_At_Time
                        (Result.Profile, Total, Result.Max_Crackle, Result.Decel_Crackle, Start_Vel)
                      - End_Vel)
                 < 1.0E-8 * mm / s,
               "The faster profile still closes distance and endpoint velocity");
         end;
      end Check;
   begin
      T.Register;
      Params.Tangential_Velocity_Max := 250.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];

      --  A near-maximum peak can be a local minimum while a much lower peak is faster. The near-top shortcut
      --  chose 9.5664 s and 0.0394482 s here, despite certified profiles taking 6.3310 s and 0.0381419 s. Certifying
      --  each cell against only the ramp stages that overlap it shortened the second to 0.0368316 s.
      Check (24.6 * mm, [0.0074 / mm, 1.27 / mm, 86.5 / mm], 0.0 * mm / s, 0.0 * mm / s, 6.34 * s);
      Check (0.7 * mm, [0.003 / mm, 0.75 / mm, 0.017 / mm], 12.7 * mm / s, 0.0 * mm / s, 0.0369 * s);
      --  Changing only the feasibility search to a residual model also skipped a faster intermediate candidate:
      --  96.7853 s rather than 90.2063 s, even with the full lower-peak search enabled.
      Check (164.0 * mm, [0.04 / mm, 0.008 / mm, 320.0 / mm], 0.0 * mm / s, 1.55 * mm / s, 90.3 * s);
      --  A coarse scan refined only around its fastest sample took 16.2686 ms, 42.4818 ms and 17.3469 ms here rather
      --  than 15.7886 ms, 40.9274 ms and 16.5507 ms. The first bracket excluded a faster bisection candidate; the
      --  second held two minima and kept the slower one. Certifying each cell against only the ramp stages that
      --  overlap it moved the search to 15.8720 ms, 39.4024 ms and 16.6945 ms. Dense sampling of the peak then finds
      --  15.7882 ms, 39.4018 ms and 16.5494 ms, so the first and last are narrow minima the search does not sample.
      Check (0.0147 * mm, [0.0193 / mm, 77.3 / mm, 0.00177 / mm], 0.0 * mm / s, 0.0 * mm / s, 0.01588 * s);
      Check (0.311 * mm, [4.43 / mm, 6.39 / mm, 0.924 / mm], 0.0 * mm / s, 0.0 * mm / s, 0.03945 * s);
      Check (0.0184 * mm, [0.657 / mm, 65.4 / mm, 0.688 / mm], 0.0 * mm / s, 0.0 * mm / s, 0.01671 * s);
   end Test_Cellular_Profile_Search;

   procedure Test_Cellular_Bisection_Bound (T : in out Trendy_Test.Operation'Class) is
      Limit : Velocity := 0.0 * mm / s;
      Calls : Natural := 0;

      function Feasible (Speed : Velocity) return Boolean;

      function Feasible (Speed : Velocity) return Boolean is
      begin
         Calls := Calls + 1;
         return Speed <= Limit;
      end Feasible;

      function Highest is new Highest_Feasible_Speed (Feasible);

      Found : Velocity;
   begin
      T.Register;
      --  From rest, the relative stop never applies while nothing is feasible. Halving alone would only stop at the
      --  bottom of the denormals, more than a thousand certificates below 250 mm/s.
      Found := Highest (0.0 * mm / s, 250.0 * mm / s);
      T.Assert
        (Found = 0.0 * mm / s and then Calls <= Cellular_Search_Bisections,
         "An infeasible search from rest stops after the bisection limit");

      Limit := 1.7 * mm / s;
      Calls := 0;
      Found := Highest (0.0 * mm / s, 250.0 * mm / s);
      T.Assert
        (Found <= Limit and then Found >= (1.0 - Cellular_Search_Tolerance) * Limit and then Calls <= 30,
         "A feasible search from rest still stops on the relative tolerance");
   end Test_Cellular_Bisection_Bound;

   procedure Test_Cellular_Endpoint_Ceilings (T : in out Trendy_Test.Operation'Class) is
      Work  : aliased Planning_Workspace (6);
      Block : aliased Execution_Block (6);
      Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];

      procedure Prepare (Continuous : Boolean);
      --  A 10 degree corner at corner 2, a collinear passthrough at corner 3 and a 3 degree corner at corner 4, under
      --  the Benchy limits. Segments 3 and 4 form one timing run whose start crosses the sharper corner's transition
      --  and whose end crosses the gentler one's, so its end ceilings differ.

      procedure Prepare (Continuous : Boolean) is
      begin
         Reset_Early_Limiter_Block (Block);
         Block.Params.Tangential_Velocity_Max := 250.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 250.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 5_000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 500_000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 500_000_000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 500_000_000_000.0 * mm / s**5];
         Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.02 * mm];
         Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.02 * mm;
         Block.Params.Continuous_Timing := Continuous;
         Block.Original_Segment_Feedrates := [others => 250.0 * mm / s];
         --  Corners 2, 3 and 4 are exactly collinear in binary: doubling 0.35 is exact.
         Block.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, others => 0.0 * mm],
            [X_Axis => 12.0 * mm, Y_Axis => 0.35 * mm, others => 0.0 * mm],
            [X_Axis => 14.0 * mm, Y_Axis => 0.7 * mm, others => 0.0 * mm],
            [X_Axis => 24.0 * mm, Y_Axis => 3.0 * mm, others => 0.0 * mm],
            [X_Axis => 34.0 * mm, Y_Axis => 5.85 * mm, others => 0.0 * mm]];
         for I in Block.Primitives'Range loop
            Block.Corners (I) (E_Axis) := Block.Corners (I - 1) (E_Axis) + 0.04 * Primitive_Length (Block'Access, I);
         end loop;
         Normalize_And_Blend (Block, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Map);
      end Prepare;
   begin
      T.Register;
      Prepare (Continuous => True);
      Work.Timing_Join_Vetoes (Block.Corners'Range) := [others => False];
      Tested_Kinematic_Limiter.Run (Block, Map, Work'Access);
      T.Assert
        (Timing_Run_First (Block'Access, 3) = 3 and then Timing_Run_Last (Block'Access, 3) = 4,
         "Segments 3 and 4 form one timing run");

      declare
         Feedrate : constant Velocity := Timing_Feedrate (Block'Access, 3);
         Cells    : constant Path_Cells := Timing_Run_Cells (Block'Access, Map, 3, Feedrate);
         Eval     : constant Profile_Window_Evaluation :=
           Evaluate_Timing_Window
             (Block'Access,
              Map,
              3,
              (Start_Distance => 0.0 * mm, Distance => Timing_Total_Distance (Block'Access, 3)),
              Feedrate);
         Fixed    : constant Velocity := 0.5 * Eval.Start_Max_Vel;
         Reached  : constant Velocity := Reachable_Cellular_Velocity (Block.Params, Cells, Eval, Fixed, True);
         Back     : constant Velocity :=
           Reachable_Cellular_Velocity (Block.Params, Cells, Eval, Eval.End_Max_Vel, False);
         Caches   : Path_Cell_Caches (Cells'Range);
         Windows  : constant Profile_Window_Candidates := Segment_Profile_Window_Candidates (Block'Access, 3);
         Run_End  : constant Length := Timing_Total_Distance (Block'Access, 3);
         Inner    : constant Length := Run_End - Timing_End_Transition_Distance (Block'Access, 3);
      begin
         T.Assert
           ((for some C of Cells => C.Start = Inner and then C.Stop = Run_End),
            "The run's end transition is cut exactly where its windows leave it out");
         T.Assert
           ((for all C of Cells =>
               (if Cell_Overlaps (C, Windows (4).Start_Distance, Windows (4).Start_Distance + Windows (4).Distance)
                then C.Stop <= Inner)),
            "A window that leaves out the end transition overlaps none of it");
         T.Assert (Eval.Valid and then Eval.Cellular, "The whole-run window is cellular");
         T.Assert
           (Eval.Start_Max_Vel = Cells (Cells'First).Ceiling and then Eval.End_Max_Vel = Cells (Cells'Last).Ceiling,
            "Each endpoint ceiling comes from the cell at that end");
         T.Assert
           (Eval.Start_Max_Vel < Eval.End_Max_Vel and then Eval.Max_Vel = Eval.Start_Max_Vel,
            "The sharp corner's ceiling caps only the start, and Max_Vel is the lower ceiling");
         T.Assert
           (Reached > Eval.Start_Max_Vel and then Reached <= Eval.End_Max_Vel,
            "The reached end may exceed the start's ceiling but not its own");
         T.Assert
           (Cellular_Profile_At_Peak (Block.Params, Cells, Caches, Eval, Fixed, Reached, Reached).Valid,
            "The reached end speed is certified");
         T.Assert (Back <= Eval.Start_Max_Vel, "Reaching back from a fast end never exceeds the start's ceiling");
      end;

      declare
         --  Lengthening segment 3 moves where segment 4 starts in run distance, so segment 4's cuts measured from
         --  either end round differently in each variant. Emptying segment 4's primitive puts its transitions' cuts,
         --  one measured from each end, at the same point, and so do E transitions that meet inside it. Without a
         --  density change those transitions add no bounds.
         type Shape is (Plain, Empty_Primitive, Meeting_Transitions);
         Base_Primitives  : constant array (3 .. 4) of Length :=
           [Block.Primitive_Distances (3), Block.Primitive_Distances (4)];
         Base_Transitions : constant Block_Extrusion_Transitions (3 .. 4) := Block.Extrusion_Transitions (3 .. 4);
         Feedrate         : constant Velocity := Timing_Feedrate (Block'Access, 3);
         Gapless          : Boolean := True;
         Clear            : Boolean := True;
         Straight         : Boolean := True;
      begin
         for Variant in 0 .. 63 loop
            for Kind in Shape loop
               Block.Primitive_Distances (3) := Base_Primitives (3) + Dimensionless (Variant) * 1.0E-6 * mm;
               Block.Primitive_Distances (4) := (if Kind = Empty_Primitive then 0.0 * mm else Base_Primitives (4));
               Block.Extrusion_Transitions (3 .. 4) := Base_Transitions;
               if Kind = Meeting_Transitions then
                  Block.Extrusion_Transitions (4) := (Half_Width => 0.5 * mm, Density_Change => 0.0);
                  Block.Extrusion_Transitions (3) :=
                    (Half_Width => Segment_Total_Distance (Block'Access, 4) - 0.5 * mm, Density_Change => 0.0);
               end if;
               declare
                  Cells   : constant Path_Cells := Timing_Run_Cells (Block'Access, Map, 3, Feedrate);
                  Windows : constant Profile_Window_Candidates := Segment_Profile_Window_Candidates (Block'Access, 3);
                  Run_End : constant Length := Timing_Total_Distance (Block'Access, 3);
                  Inner   : constant Length := Run_End - Timing_End_Transition_Distance (Block'Access, 3);
                  Reach   : Length := 0.0 * mm;
               begin
                  for C of Cells loop
                     Gapless := Gapless and then C.Start <= Reach;
                     Reach := Length'Max (Reach, C.Stop);
                  end loop;
                  Gapless := Gapless and then Reach = Run_End;
                  Clear :=
                    Clear
                    and then
                      (for all C of Cells =>
                         (if Cell_Overlaps
                               (C, Windows (4).Start_Distance, Windows (4).Start_Distance + Windows (4).Distance)
                          then C.Stop <= Inner));
                  Straight :=
                    Straight and then not Evaluate_Timing_Window (Block'Access, Map, 3, Windows (4), Feedrate).Curved;
               end;
            end loop;
         end loop;
         T.Assert (Gapless, "The run's cells leave no gap where cuts measured from opposite ends meet");
         T.Assert (Clear, "No variant's window that leaves out the end transition overlaps it");
         T.Assert (Straight, "A window that leaves out both curves merges none of their bounds");
      end;

      declare
         --  An end E transition that reaches back to the curved start leaves the split profile no middle. Measured
         --  back from the run's end, the middle's end may land an ulp before the start curve's end.
         Run_End   : constant Length := Timing_Total_Distance (Block'Access, 3);
         Curve     : constant Length := Timing_Start_Transition_Distance (Block'Access, 3);
         Roundoffs : Natural := 0;
         Covering  : Boolean := True;
      begin
         Block.Extrusion_Transitions (4).Half_Width := Run_End;
         for Variant in 1 .. 64 loop
            Block.Extrusion_Transitions (2).Half_Width := Curve + Dimensionless (Variant) * 0.013 * mm;
            declare
               Start_Curve : constant Length := Timing_Start_Curve_Distance (Block'Access, 3);
               End_Curve   : constant Length := Timing_End_Curve_Distance (Block'Access, 3);
               Split       : constant Split_Profile_Windows := Timing_Split_Windows (Block'Access, 3);
            begin
               if Window_Between (Start_Curve, Run_End - End_Curve).Distance < 0.0 * mm then
                  Roundoffs := Roundoffs + 1;
               end if;
               Covering :=
                 Covering
                 and then (for all W of Split => W.Distance >= 0.0 * mm)
                 and then Split (2).Start_Distance = Start_Curve
                 and then Split (3).Start_Distance = Split (2).Start_Distance + Split (2).Distance;
            end;
         end loop;
         T.Assert (Roundoffs > 0, "Some variants put the end curve's start an ulp before the start curve's end");
         T.Assert (Covering, "Curves that meet leave the split an empty middle rather than a negative one");
      end;

      --  The limiter and generator must agree on every window, so the block plans without splitting the run.
      Prepare (Continuous => True);
      Plan_Kinematics (Block, Map, Work'Access);
      T.Assert
        ((for all C in Block.Corners'Range => not Work.Timing_Join_Vetoes (C)), "No timing run had to be split");
      T.Assert (not Is_Timing_Junction (Block, 3), "The passthrough stays inside its run");
      Check_Sampled_Axial_Limits (Block, "Asymmetric run", T);
   end Test_Cellular_Endpoint_Ceilings;

   procedure Test_Timing_Join_Vetoes (T : in out Trendy_Test.Operation'Class) is
      Work  : aliased Planning_Workspace (Corners_Index'Last);
      Block : aliased Execution_Block (Corners_Index'Last);
      Map   : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
   begin
      T.Register;
      Prepare_Continuous_Line (Block, Work'Access, Continuous => True);
      T.Assert (not Is_Timing_Junction (Block, 5), "The collinear line is one run");
      Work.Timing_Join_Vetoes (Block.Corners'Range) := [5 => True, others => False];
      Tested_Kinematic_Limiter.Run (Block, Map, Work'Access);
      T.Assert
        (Is_Timing_Junction (Block, 5)
         and then not Is_Timing_Junction (Block, 4)
         and then not Is_Timing_Junction (Block, 6),
         "A vetoed corner is a junction and only it splits the run");
   end Test_Timing_Join_Vetoes;

   function Peak_Path_Acceleration
     (Block : aliased Execution_Block; Segment : Finishing_Corners_Index; Include_E : Boolean) return Acceleration;
   --  The largest acceleration of a straight segment along its XYZ or XYZE path, by second differences of its
   --  positions. The step is short enough that the truncation error stays far below the limits these fixtures use.

   function Peak_Path_Acceleration
     (Block : aliased Execution_Block; Segment : Finishing_Corners_Index; Include_E : Boolean) return Acceleration
   is
      Step   : constant Time := 0.000_1 * s;
      Total  : constant Time := Segment_Time (Block'Access, Segment);
      Peak   : Acceleration := 0.0 * mm / s**2;
      Sample : Time := Step;
   begin
      while Sample + Step <= Total loop
         declare
            Before : constant Position := Segment_Pos_At_Time (Block'Access, Segment, Sample - Step);
            Middle : constant Position := Segment_Pos_At_Time (Block'Access, Segment, Sample);
            After  : constant Position := Segment_Pos_At_Time (Block'Access, Segment, Sample + Step);
            Sum    : Area := 0.0 * mm**2;
         begin
            for Axis in Before'Range loop
               if Include_E or else Axis /= E_Axis then
                  Sum := Sum + (After (Axis) - 2.0 * Middle (Axis) + Before (Axis))**2;
               end if;
            end loop;
            Peak := Acceleration'Max (Peak, Sum**0.5 / Step**2);
         end;
         Sample := Sample + Step;
      end loop;
      return Peak;
   end Peak_Path_Acceleration;

   procedure Test_Tangential_Limits (T : in out Trendy_Test.Operation'Class) is
      Work : aliased Planning_Workspace (Corners_Index'Last);
      Map  : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Line : aliased Execution_Block (2);

      function Within (Value, Low, High : Acceleration) return Boolean
      is (Value >= Low and then Value <= High);

      procedure Plan_Line (Finish : Position; Tangential : Acceleration; Ignore_E : Boolean := True);
      --  Plan one move from the origin to Finish with fast axial limits and the given tangential acceleration.

      procedure Plan_Line (Finish : Position; Tangential : Acceleration; Ignore_E : Boolean := True) is
      begin
         Reset_Early_Limiter_Block (Line);
         Line.Params.Ignore_E_In_XYZE := Ignore_E;
         Line.Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Line.Params.Tangential_Acceleration_Max := Tangential;
         Line.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Line.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Line.Params.Axial_Jerk_Maxes := [others => 100_000.0 * mm / s**3];
         Line.Params.Axial_Snap_Maxes := [others => 10_000_000.0 * mm / s**4];
         Line.Params.Axial_Crackle_Maxes := [others => 1_000_000_000.0 * mm / s**5];
         Line.Original_Segment_Feedrates := [others => 100.0 * mm / s];
         Line.Corners := [[others => 0.0 * mm], Finish];
         Normalize_And_Blend (Line, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Line, Map);
         Plan_Kinematics (Line, Map, Work'Access);
      end Plan_Line;
   begin
      T.Register;

      Plan_Line ([X_Axis => 20.0 * mm, others => 0.0 * mm], 1.0E100 * mm / s**2);
      T.Assert
        (Peak_Path_Acceleration (Line, 2, False) > 900.0 * mm / s**2,
         "Without a tangential limit a straight move reaches its axial acceleration");
      Plan_Line ([X_Axis => 20.0 * mm, others => 0.0 * mm], 100.0 * mm / s**2);
      T.Assert
        (Within (Peak_Path_Acceleration (Line, 2, False), 90.0 * mm / s**2, 100.1 * mm / s**2),
         "A tangential limit below the axial ones binds a straight move");

      --  Along a diagonal each axis reaches its own limit at about 1414 mm/s² of path acceleration.
      Plan_Line ([X_Axis => 20.0 * mm, Y_Axis => 20.0 * mm, others => 0.0 * mm], 1.0E100 * mm / s**2);
      T.Assert
        (Peak_Path_Acceleration (Line, 2, False) > 1_300.0 * mm / s**2,
         "Axial limits alone let a diagonal accelerate faster along its path than along any axis");
      Plan_Line ([X_Axis => 20.0 * mm, Y_Axis => 20.0 * mm, others => 0.0 * mm], 1_000.0 * mm / s**2);
      T.Assert
        (Within (Peak_Path_Acceleration (Line, 2, False), 900.0 * mm / s**2, 1_001.0 * mm / s**2),
         "A tangential limit bounds the acceleration along the path, not along each axis");

      --  With E moving one unit per unit of X, XYZE distance is Sqrt (2) times the XYZ distance.
      Plan_Line ([X_Axis => 20.0 * mm, E_Axis => 20.0 * mm, others => 0.0 * mm], 100.0 * mm / s**2);
      T.Assert
        (Within (Peak_Path_Acceleration (Line, 2, False), 90.0 * mm / s**2, 100.1 * mm / s**2),
         "With Ignore_E_In_XYZE the tangential limit measures the XYZ path");
      Plan_Line ([X_Axis => 20.0 * mm, E_Axis => 20.0 * mm, others => 0.0 * mm], 100.0 * mm / s**2, Ignore_E => False);
      T.Assert
        (Within (Peak_Path_Acceleration (Line, 2, True), 90.0 * mm / s**2, 100.1 * mm / s**2),
         "Without Ignore_E_In_XYZE the tangential limit measures the XYZE path");

      Plan_Line ([E_Axis => 20.0 * mm, others => 0.0 * mm], 100.0 * mm / s**2, Ignore_E => False);
      T.Assert
        (Within (Peak_Path_Acceleration (Line, 2, True), 90.0 * mm / s**2, 100.1 * mm / s**2),
         "An E-only move's tangential limit applies to its E distance");

      declare
         --  A tangential limit does not bound centripetal acceleration, so a rounded corner keeps its speed.
         Corner   : aliased Execution_Block (3);
         Ceilings : array (Boolean) of Velocity;
      begin
         for Capped in Boolean loop
            Reset_Early_Limiter_Block (Corner);
            Corner.Params := Line.Params;
            Corner.Params.Ignore_E_In_XYZE := True;
            Corner.Params.Tangential_Acceleration_Max :=
              (if Capped then 100.0 * mm / s**2 else 1.0E100 * mm / s**2);
            Corner.Original_Segment_Feedrates := [others => 100.0 * mm / s];
            Corner.Corners :=
              [[others => 0.0 * mm],
               [X_Axis => 10.0 * mm, others => 0.0 * mm],
               [X_Axis => 10.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm]];
            Normalize_And_Blend (Corner, Map, Work'Access);
            Tested_Early_Kinematic_Limiter.Run (Corner, Map);
            Ceilings (Capped) :=
              Corner_Policy_Ceiling
                (Corner'Access, Map, 2, Derivative_Bounds (Corner.Corner_Transitions (2)), 100.0 * mm / s);
         end loop;
         T.Assert
           (Ceilings (True) = Ceilings (False) and then Ceilings (True) > 0.0 * mm / s,
            "A tangential limit leaves a rounded corner's constant-speed ceiling unchanged");
      end;
   end Test_Tangential_Limits;

   procedure Check_Executed_XYZE_Speed
     (T : in out Trendy_Test.Operation'Class; Block : aliased Execution_Block; Name : String);
   --  Differentiate the executed XYZE speed numerically, through every segment boundary inside Block, and check its
   --  first three time derivatives against the tangential acceleration, jerk and snap limits. Unlike the magnitude of
   --  the acceleration vector, the rate of change of speed leaves out the centripetal part that the bend of the XYZE
   --  path at a density change adds, which only the axial limits bound.

   procedure Check_Executed_XYZE_Speed
     (T : in out Trendy_Test.Operation'Class; Block : aliased Execution_Block; Name : String)
   is
      Step          : constant Time := 1.0E-4 * s;
      Executed_Time : Time := 0.0 * s;

      type Position_Window is array (-3 .. 3) of Position;
      --  Executed positions one Step apart, enough for the five speeds about the middle one.

      function Position_At (At_Time : Time) return Position;
      function Speed_At (Points : Position_Window; Index : Integer) return Velocity;
      --  The central difference speed at Points (Index).

      function Position_At (At_Time : Time) return Position is
         Remaining : Time := At_Time;
      begin
         for I in Block.Primitives'Range loop
            if Remaining <= Segment_Time (Block'Access, I) or else I = Block.N_Corners then
               return
                 Segment_Pos_At_Time
                   (Block'Access, I, Time'Max (0.0 * s, Time'Min (Remaining, Segment_Time (Block'Access, I))));
            end if;
            Remaining := Remaining - Segment_Time (Block'Access, I);
         end loop;
         return Block.Corners (Block.N_Corners);
      end Position_At;

      function Speed_At (Points : Position_Window; Index : Integer) return Velocity is
         Sum : Area := 0.0 * mm**2;
      begin
         for Axis in Axis_Name loop
            Sum := Sum + (Points (Index + 1) (Axis) - Points (Index - 1) (Axis))**2;
         end loop;
         return Sum**0.5 / (2.0 * Step);
      end Speed_At;

      Limits : constant array (1 .. 3) of Dimensionless :=
        [Block.Params.Tangential_Acceleration_Max / (mm / s**2),
         Block.Params.Tangential_Jerk_Max / (mm / s**3),
         Block.Params.Tangential_Snap_Max / (mm / s**4)];
      Peaks  : array (1 .. 3) of Dimensionless := [others => 0.0];
      --  The configured limit and the executed peak of each time derivative of the XYZE speed, element Order in
      --  mm/s**(Order + 1).
   begin
      for I in Block.Primitives'Range loop
         Executed_Time := Executed_Time + Segment_Time (Block'Access, I);
      end loop;
      for Phase in 0 .. 2 loop
         --  Three grids, a third of a step apart, slide a window of positions along the motion.
         declare
            Origin : constant Time := Dimensionless (Phase) / 3.0 * Step;
            Points : Position_Window;
            Last   : Natural := 6;
            --  The grid index of Points (3).
         begin
            for J in Points'Range loop
               Points (J) := Position_At (Origin + Dimensionless (J + 3) * Step);
            end loop;
            loop
               declare
                  M2 : constant Velocity := Speed_At (Points, -2);
                  M1 : constant Velocity := Speed_At (Points, -1);
                  C0 : constant Velocity := Speed_At (Points, 0);
                  P1 : constant Velocity := Speed_At (Points, 1);
                  P2 : constant Velocity := Speed_At (Points, 2);
               begin
                  Peaks (1) := Dimensionless'Max (Peaks (1), abs (P1 - M1) / (2.0 * Step) / (mm / s**2));
                  Peaks (2) := Dimensionless'Max (Peaks (2), abs (P1 - 2.0 * C0 + M1) / Step**2 / (mm / s**3));
                  Peaks (3) :=
                    Dimensionless'Max (Peaks (3), abs (P2 - 2.0 * P1 + 2.0 * M1 - M2) / (2.0 * Step**3) / (mm / s**4));
               end;
               exit when Origin + Dimensionless (Last + 1) * Step > Executed_Time;
               Points (-3 .. 2) := Points (-2 .. 3);
               Last := Last + 1;
               Points (3) := Position_At (Origin + Dimensionless (Last) * Step);
            end loop;
         end;
      end loop;
      for Order in Peaks'Range loop
         --  As for E, central differences smear a crackle jump over a few steps.
         T.Assert
           (Peaks (Order) <= Limits (Order) * 1.02,
            Name
            & ": executed XYZE speed derivative"
            & Order'Image
            & " peaks at"
            & Peaks (Order)'Image
            & ", limit"
            & Limits (Order)'Image);
      end loop;
   end Check_Executed_XYZE_Speed;

   procedure Test_Tangential_Density_Transition (T : in out Trendy_Test.Operation'Class) is
      type Workspace_Access is access Planning_Workspace;
      Workspace : constant Workspace_Access := new Planning_Workspace (Corners_Index'Last);
      Map       : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Block     : aliased Execution_Block (3);
      Speed     : constant Velocity := 50.0 * mm / s;
   begin
      T.Register;
      for Continuous in Boolean loop
         for Capped in Boolean loop
            declare
               Name : constant String :=
                 (if Continuous then "Continuous" else "Per segment") & (if Capped then ", capped" else ", uncapped");
            begin
               Reset_Early_Limiter_Block (Block);
               Block.Params.Ignore_E_In_XYZE := False;
               Block.Params.Continuous_Timing := Continuous;
               Block.Params.Extrusion_Cornering := (Kind => Smooth_Deviation, others => <>);
               Block.Params.Cornering.Stereographic_Params.Axial_Deviation_Maxes := [others => 0.1 * mm];
               Block.Params.Cornering.Stereographic_Params.Corner_Miss_Distance_Max := 0.1 * mm;
               Block.Params.Tangential_Velocity_Max := 1_000.0 * mm / s;
               if Capped then
                  Block.Params.Tangential_Acceleration_Max := 100.0 * mm / s**2;
                  Block.Params.Tangential_Jerk_Max := 5_000.0 * mm / s**3;
                  Block.Params.Tangential_Snap_Max := 500_000.0 * mm / s**4;
                  Block.Params.Tangential_Crackle_Max := 50_000_000.0 * mm / s**5;
               end if;
               --  Loose axial limits leave the narrowest transitions that E allows. X's velocity limit gives both
               --  moves the same XYZ speed whatever their density, so the path coasts through the density change.
               Block.Params.Axial_Velocity_Maxes := [X_Axis => Speed, others => 1_000.0 * mm / s];
               Block.Params.Axial_Acceleration_Maxes := [others => 100_000.0 * mm / s**2];
               Block.Params.Axial_Jerk_Maxes := [others => 10_000_000.0 * mm / s**3];
               Block.Params.Axial_Snap_Maxes := [others => 1_000_000_000.0 * mm / s**4];
               Block.Params.Axial_Crackle_Maxes := [others => 100_000_000_000.0 * mm / s**5];
               Block.Original_Segment_Feedrates := [others => 1_000.0 * mm / s];
               --  Densities 0.5 and 1: at a constant XYZ speed the XYZE speed rises by about a quarter.
               Block.Corners :=
                 [[others => 0.0 * mm],
                  [X_Axis => 100.0 * mm, E_Axis => 50.0 * mm, others => 0.0 * mm],
                  [X_Axis => 200.0 * mm, E_Axis => 150.0 * mm, others => 0.0 * mm]];
               Normalize_And_Blend (Block, Map, Workspace);
               Tested_Early_Kinematic_Limiter.Run (Block, Map);
               Plan_Kinematics (Block, Map, Workspace);

               T.Assert
                 (Block.Extrusion_Transitions (2).Half_Width > 0.0 * mm
                  and then Block.Corner_Velocity_Limits (2) > 0.0 * mm / s,
                  Name & ": the path keeps moving through a smoothed density change");
               T.Assert
                 (Is_Cellular_Run (Block'Access, 2) = Continuous,
                  Name & ": continuous timing plans both moves as one cellular run");
               if Capped then
                  --  Coasting at 50 mm/s through the narrowest transition E allows would change the XYZE speed at
                  --  about 1500 mm/s**2. The transition widens as far as E's deviation allows, and the coast through
                  --  it slows to about 19 mm/s.
                  T.Assert
                    (0.5 * Block.Extrusion_Transitions (2).Half_Width * 35.0 / 256.0 >= 0.1 * mm * (1.0 - 1.0E-12),
                     Name & ": the tangential limits widen the transition up to E's deviation allowance");
                  T.Assert
                    (Block.Corner_Velocity_Limits (2) < 0.5 * Speed,
                     Name & ": the tangential limits slow the coast through the density change");
               else
                  T.Assert
                    (Block.Corner_Velocity_Limits (2) >= 0.99 * Speed,
                     Name & ": without tangential limits the density change keeps the feedrate");
               end if;
               Check_Executed_XYZE_Speed (T, Block, Name);
            end;
         end loop;
      end loop;
   end Test_Tangential_Density_Transition;

   procedure Test_Per_Move_Limits (T : in out Trendy_Test.Operation'Class) is
      Work    : aliased Planning_Workspace (Corners_Index'Last);
      Map     : constant Motor_Position_Map := [others => [others => 0.0 / mm]];
      Cap     : constant Acceleration := 100.0 * mm / s**2;
      Capped  : constant Motion_Limits := (Tangential_Acceleration_Max => Cap, others => <>);
      Axial   : constant Motion_Limits := (Axial_Acceleration_Maxes => [others => Cap], others => <>);
      --  Along X a tangential cap and an X cap limit the same acceleration, but only an axial cap slows a corner.
      Blended : Boolean;

      procedure Set_Limits (Block : in out Execution_Block);
      --  Block limits fast enough that acceleration alone binds the fixtures' ramps.

      procedure Set_Limits (Block : in out Execution_Block) is
      begin
         Block.Params.Tangential_Velocity_Max := 100.0 * mm / s;
         Block.Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
         Block.Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
         Block.Params.Axial_Jerk_Maxes := [others => 100_000.0 * mm / s**3];
         Block.Params.Axial_Snap_Maxes := [others => 10_000_000.0 * mm / s**4];
         Block.Params.Axial_Crackle_Maxes := [others => 1_000_000_000.0 * mm / s**5];
         Block.Original_Segment_Feedrates := [others => 100.0 * mm / s];
      end Set_Limits;

      procedure Prepare_Line
        (Block : aliased out Execution_Block; Capped_From : Corners_Index'Base; Origin, Spacing : Length);
      --  Plan an extruding line along X from Origin with corners Spacing apart. Segments from Capped_From on carry
      --  Capped.

      procedure Prepare_Line
        (Block : aliased out Execution_Block; Capped_From : Corners_Index'Base; Origin, Spacing : Length) is
      begin
         Reset_Early_Limiter_Block (Block);
         Set_Limits (Block);
         Block.Blendable_End := True;
         Block.Segment_Limits :=
           [for I in Block.Segment_Limits'Range => (if I >= Capped_From then Capped else No_Motion_Limits)];
         for I in Block.Corners'Range loop
            Block.Corners (I) :=
              [X_Axis => Origin + Spacing * Dimensionless (I - 1),
               E_Axis => 0.05 * (Origin + Spacing * Dimensionless (I - 1)),
               others => 0.0 * mm];
         end loop;
         Normalize_And_Blend (Block, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Block, Map);
         Plan_Kinematics (Block, Map, Work'Access);
      end Prepare_Line;
   begin
      T.Register;

      T.Assert (Motion_Limits_Are_Valid (No_Motion_Limits), "No caps are valid caps");
      T.Assert
        (not Motion_Limits_Are_Valid ((Axial_Jerk_Maxes => [others => 0.0 * mm / s**3], others => <>))
         and then not Motion_Limits_Are_Valid ((Tangential_Velocity_Max => -1.0 * mm / s, others => <>)),
         "Zero and negative caps are rejected");

      declare
         --  The last of three 10 mm segments carries the cap, so it alone has to stop at a low acceleration.
         Line : aliased Execution_Block (4);
      begin
         Prepare_Line (Line, Capped_From => 4, Origin => 0.0 * mm, Spacing => 10.0 * mm);
         T.Assert
           (Line.Corner_Velocity_Limits (2) > 0.0 * mm / s and then Line.Corner_Velocity_Limits (3) > 0.0 * mm / s,
            "A change of limits between moves does not stop");
         T.Assert
           (Line.Corner_Velocity_Limits (3) <= (2.0 * Cap * 10.0 * mm)**0.5,
            "The move before the capped one leaves no more speed than the cap can stop in its length");
         T.Assert (Peak_Path_Acceleration (Line, 4, False) <= 1.001 * Cap, "The capped move keeps to its own cap");
         T.Assert
           (Peak_Path_Acceleration (Line, 2, False) > 3.0 * Cap
            and then Peak_Path_Acceleration (Line, 3, False) > 3.0 * Cap,
            "The uncapped moves keep the block's acceleration");
      end;

      declare
         --  A rounded corner belongs to both moves, so its speed follows the lower limits of the two.
         Corner  : aliased Execution_Block (3);
         Ceiling : array (Boolean, Boolean) of Velocity;
      begin
         Reset_Early_Limiter_Block (Corner);
         Set_Limits (Corner);
         Corner.Corners :=
           [[others => 0.0 * mm],
            [X_Axis => 10.0 * mm, others => 0.0 * mm],
            [X_Axis => 10.0 * mm, Y_Axis => 10.0 * mm, others => 0.0 * mm]];
         Normalize_And_Blend (Corner, Map, Work'Access);
         Tested_Early_Kinematic_Limiter.Run (Corner, Map);
         T.Assert
           (Policy (Corner.Corner_Transitions (2)) = Derivative_Bounded, "The fixture corner is a rounded transition");
         for Incoming_Capped in Boolean loop
            for Outgoing_Capped in Boolean loop
               Corner.Segment_Limits :=
                 [(if Incoming_Capped then Axial else No_Motion_Limits),
                  (if Outgoing_Capped then Axial else No_Motion_Limits)];
               Ceiling (Incoming_Capped, Outgoing_Capped) :=
                 Corner_Policy_Ceiling
                   (Corner'Access, Map, 2, Derivative_Bounds (Corner.Corner_Transitions (2)), 100.0 * mm / s);
            end loop;
         end loop;
         T.Assert
           (Ceiling (True, False) = Ceiling (True, True) and then Ceiling (False, True) = Ceiling (True, True),
            "A cap on either move limits the corner as a cap on both does");
         T.Assert (Ceiling (True, True) < Ceiling (False, False), "An axial cap lowers the rounded corner's speed");
         Corner.Segment_Limits := [others => Capped];
         T.Assert
           (Corner_Policy_Ceiling
              (Corner'Access, Map, 2, Derivative_Bounds (Corner.Corner_Transitions (2)), 100.0 * mm / s)
            = Ceiling (False, False),
            "A tangential cap leaves the rounded corner's speed alone");
      end;

      declare
         --  Continuous timing joins the collinear segments into runs, but never across a change of limits.
         Line     : aliased Execution_Block (5);
         Uncapped : aliased Execution_Block (5);
      begin
         Prepare_Continuous_Line (Uncapped, Work'Access, Continuous => True);
         T.Assert (Timing_Run_Last (Uncapped'Access, 2) = 5, "Without caps the collinear segments form one run");
         Prepare_Continuous_Line (Line, Work'Access, Continuous => True, Capped_From => 4, Caps => Capped);
         T.Assert
           (Timing_Run_Last (Line'Access, 2) = 3 and then Timing_Run_First (Line'Access, 5) = 4,
            "Runs split exactly where the limits change");
         T.Assert (Line.Corner_Velocity_Limits (3) > 0.0 * mm / s, "The split is passed while moving");
      end;

      declare
         --  Blocks that differ only in their moves' caps still blend, and each side keeps its own limits.
         Left, Right : aliased Execution_Block (6);
      begin
         Prepare_Line (Left, Capped_From => Corners_Index'Base'Last, Origin => 0.0 * mm, Spacing => 1.0 * mm);
         Prepare_Line (Right, Capped_From => 2, Origin => 5.0 * mm, Spacing => 1.0 * mm);
         T.Assert (Blendable_Boundary (Left, Right), "Caps do not make a block boundary a stop");
         Blend_Blocks (Left, Right, Map, Blended);
         T.Assert (Blended and then Left.Corner_Velocity_Limits (6) > 0.0 * mm / s, "The seam keeps moving");
         T.Assert
           ((for all I in Right.Segment_Limits'Range => Right.Segment_Limits (I) = Capped)
            and then (for all I in Left.Segment_Limits'Range => Left.Segment_Limits (I) = No_Motion_Limits),
            "Blending keeps each block's limits");
         for I in Right.Primitives'Range loop
            T.Assert
              (Peak_Path_Acceleration (Right, I, False) <= 1.001 * Cap, "The replanned capped moves keep to the cap");
         end loop;
      end;
   end Test_Per_Move_Limits;

   procedure Test_Preprocessor_Move_Limits (T : in out Trendy_Test.Operation'Class) is
      Block        : aliased Execution_Block;
      Extra_Data   : Corner_Extra_Data_Vectors.Vector;
      Reset_Called : Boolean;
      Params       : Kinematic_Parameters := (others => <>);
      Flush        : constant Command :=
        (Kind => Flush_Kind, Flush_Resetting_Data => Flush_Resetting_Data_Type_Default);
      Last_X       : Dimensionless := 0.0;

      function Accelerations_Are (Limits : Motion_Limits; Value : Acceleration) return Boolean
      is (for all Axis in Limits.Axial_Acceleration_Maxes'Range => Limits.Axial_Acceleration_Maxes (Axis) = Value);

      procedure Plan_Move;
      --  Preprocess one move, which Block then holds as its only segment.

      procedure Plan_Move is
         Start : constant Position := [X_Axis => Last_X * mm, others => 0.0 * mm];
      begin
         Last_X := Last_X + 1.0;
         Limits_Preprocessor.Enqueue
           ((Kind        => Move_Kind,
             Dwell_After => 0.0 * s,
             Pos         => [X_Axis => Last_X * mm, others => 0.0 * mm],
             Feedrate    => 10.0 * mm / s,
             Move_Limits => No_Motion_Limits));
         Limits_Preprocessor.Enqueue (Flush);
         Limits_Preprocessor.Run (Block'Access, Extra_Data, Start, Reset_Called);
         T.Assert (not Reset_Called and then Block.N_Corners = 2, "The move is planned on its own");
      end Plan_Move;
   begin
      T.Register;
      Params.Bounds := Rectangular_Bounds ([others => -1.0E100 * mm], [others => 1.0E100 * mm]);
      Params.Tangential_Velocity_Max := 100.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 100.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1_000.0 * mm / s**2];
      Params.Axial_Jerk_Maxes := [others => 100_000.0 * mm / s**3];
      Params.Axial_Snap_Maxes := [others => 10_000_000.0 * mm / s**4];
      Params.Axial_Crackle_Maxes := [others => 1_000_000_000.0 * mm / s**5];
      Limits_Preprocessor.Setup (Params);

      Plan_Move;
      T.Assert (Block.Segment_Limits (2) = Parameter_Limits (Params), "A move without caps has the block's limits");

      Limits_Preprocessor.Change_Move_Limits
        ((Tangential_Acceleration_Max => 5.0 * mm / s**2,
          Axial_Acceleration_Maxes    => [others => 5.0 * mm / s**2],
          others                      => <>));
      T.Assert
        (Limits_Preprocessor.Get_Move_Limits.Tangential_Acceleration_Max = 5.0 * mm / s**2,
         "The queue reports the caps that the next move will carry");
      Plan_Move;
      T.Assert
        (Accelerations_Are (Block.Segment_Limits (2), 5.0 * mm / s**2)
         and then Block.Segment_Limits (2).Axial_Velocity_Maxes = Params.Axial_Velocity_Maxes,
         "A capped move has the capped acceleration and the block's other limits");
      T.Assert
        (Block.Segment_Limits (2).Axial_Jerk_Maxes (X_Axis) = 5.0 * mm / s**2 / Interpolation_Time
         and then Block.Segment_Limits (2).Tangential_Acceleration_Max = 5.0 * mm / s**2
         and then Block.Segment_Limits (2).Tangential_Jerk_Max = 5.0 * mm / s**2 / Interpolation_Time,
         "Capped limits are limited like any parameters, so jerk follows the lower acceleration");
      T.Assert (Block.Params = Params, "Caps leave the block's parameters unchanged");

      Limits_Preprocessor.Enqueue
        ((Kind                 => Flush_And_Change_Parameters_Kind,
          Flush_Resetting_Data => Flush_Resetting_Data_Type_Default,
          New_Params           => (Params with delta Axial_Acceleration_Maxes => [others => 3.0 * mm / s**2])));
      Limits_Preprocessor.Run (Block'Access, Extra_Data, [X_Axis => Last_X * mm, others => 0.0 * mm], Reset_Called);
      Plan_Move;
      T.Assert
        (Accelerations_Are (Block.Segment_Limits (2), 3.0 * mm / s**2),
         "Caps survive a parameter change, and parameters below them still apply");

      Limits_Preprocessor.Change_Move_Limits (No_Motion_Limits);
      Limits_Preprocessor.Enqueue
        ((Kind                 => Flush_And_Change_Parameters_Kind,
          Flush_Resetting_Data => Flush_Resetting_Data_Type_Default,
          New_Params           => Params));
      Limits_Preprocessor.Run (Block'Access, Extra_Data, [X_Axis => Last_X * mm, others => 0.0 * mm], Reset_Called);
      Plan_Move;
      T.Assert (Block.Segment_Limits (2) = Parameter_Limits (Params), "No_Motion_Limits removes every cap");

      Limits_Preprocessor.Change_Move_Limits ((Axial_Acceleration_Maxes => [others => 5.0 * mm / s**2], others => <>));
      Limits_Preprocessor.Reset;
      Limits_Preprocessor.Setup (Params);
      Last_X := 0.0;
      Plan_Move;
      T.Assert
        (Block.Segment_Limits (2) = Parameter_Limits (Params)
         and then Limits_Preprocessor.Get_Move_Limits = No_Motion_Limits,
         "Reset removes every cap");
      Limits_Preprocessor.Reset;
   end Test_Preprocessor_Move_Limits;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Tangential_Limits'Unrestricted_Access,
         Test_Tangential_Density_Transition'Unrestricted_Access,
         Test_Per_Move_Limits'Unrestricted_Access,
         Test_Preprocessor_Move_Limits'Unrestricted_Access,
         Test_Continuous_Passthrough_Timing'Unrestricted_Access,
         Test_Continuous_Profile_Window_Handoff'Unrestricted_Access,
         Test_Prepared_Timing_Evaluation'Unrestricted_Access,
         Test_Continuous_Timing_Blend_Seams'Unrestricted_Access,
         Test_Run_Distance_Never_Decreases'Unrestricted_Access,
         Test_Continuous_Curved_Merges'Unrestricted_Access,
         Test_Cellular_Certificate'Unrestricted_Access,
         Test_Cellular_Full_Cell_Stretch'Unrestricted_Access,
         Test_Cellular_Profile_Search'Unrestricted_Access,
         Test_Cellular_Bisection_Bound'Unrestricted_Access,
         Test_Timing_Join_Vetoes'Unrestricted_Access,
         Test_Cellular_Endpoint_Ceilings'Unrestricted_Access,
         Test_Inter_Block_Blending'Unrestricted_Access,
         Test_Blend_Seam_Retained_Primitives'Unrestricted_Access,
         Test_Preprocessor_Run_After_Reset'Unrestricted_Access,
         Test_Preprocessor_Natural_Block_Ends'Unrestricted_Access,
         Test_Profile_Extrusion_Limits'Unrestricted_Access,
         Test_Profile_Window_Handoff'Unrestricted_Access,
         Test_Local_Pair_Stop_Selection'Unrestricted_Access,
         Test_Local_Corner_Selection'Unrestricted_Access,
         Test_Stopped_Duration_Selection'Unrestricted_Access,
         Test_Split_Profile_Endpoint_Continuity'Unrestricted_Access,
         Test_Split_Profile_Time_Roundoff'Unrestricted_Access,
         Test_Small_Arc_Chain'Unrestricted_Access,
         Test_Curved_Window_Consistency'Unrestricted_Access,
         Test_Small_Arc_Junction_Continuity'Unrestricted_Access,
         Test_Small_Arc_Headroom'Unrestricted_Access,
         Test_Small_Arc_Lookahead'Unrestricted_Access,
         Test_Extrusion_Density_Rounding'Unrestricted_Access,
         Test_Extrusion_Density_Rounding_Boundaries'Unrestricted_Access,
         Test_Extrusion_Density_Rounding_Bounds'Unrestricted_Access,
         Test_Extrusion_Density_Rounding_Intersection'Unrestricted_Access,
         Test_Extrusion_Density_Normalization_Allowances'Unrestricted_Access,
         Test_Extrusion_Density_Rounding_Execution'Unrestricted_Access,
         Test_Extrusion_Zero_Allowance_Geometry'Unrestricted_Access,
         Test_Extrusion_Instantaneous_Velocity_Change'Unrestricted_Access,
         Test_Extrusion_Smooth_Deviation'Unrestricted_Access,
         Test_Extrusion_Smooth_Bounds'Unrestricted_Access,
         Test_Extrusion_Smooth_Seam'Unrestricted_Access,
         Test_Extrusion_Smooth_Ratios'Unrestricted_Access,
         Test_Extrusion_Smooth_Width'Unrestricted_Access,
         Test_Profile_Local_Curve_Limits'Unrestricted_Access,
         Test_Profile_Recovery'Unrestricted_Access,
         Test_Fixed_Geometry_Region_Boundary'Unrestricted_Access,
         Test_Profile_Numeric_Recovery'Unrestricted_Access,
         Test_Extrusion_Workspace_Reuse'Unrestricted_Access,
         Test_Extrusion_Transition_Locality'Unrestricted_Access,
         Test_Extrusion_Position_Bounds'Unrestricted_Access,
         Test_Extrusion_Seam_Bound_Roundoff'Unrestricted_Access,
         Test_Extrusion_Tangential_Limit'Unrestricted_Access,
         Test_Extrusion_Feedrate_Retry'Unrestricted_Access,
         Test_Extrusion_Corner_Repair'Unrestricted_Access,
         Test_Extrusion_Geometry_And_Compensation'Unrestricted_Access,
         Test_Extrusion_Stops_And_Dominated_Moves'Unrestricted_Access,
         Test_Early_Limiter_Helix_Ignore_E'Unrestricted_Access,
         Test_Early_Limiter_Uses_Executed_Distance'Unrestricted_Access,
         Test_Tiny_Components_Do_Not_Limit'Unrestricted_Access,
         Test_Helix_Primitive_Tangent_Jet_Identities'Unrestricted_Access,
         Test_Tiny_Helix_And_Scaled_Derivatives'Unrestricted_Access,
         Test_Small_Sweep_Helix_Axial_Precision'Unrestricted_Access,
         Test_Analytical_Shaper_Motor_Bound'Unrestricted_Access,
         Test_Projection_Cancellation_And_Reachability'Unrestricted_Access,
         Test_Certified_Full_Profile_Domain'Unrestricted_Access,
         Test_Corner_Family_Dispatch_And_Fail_Closed'Unrestricted_Access,
         Test_Biarc_Helix_Line_Dispatch'Unrestricted_Access,
         Test_Biarc_Shape_Bias_Under_Trim_Cap'Unrestricted_Access,
         Test_Uncapped_Fillets_Size_From_Limits'Unrestricted_Access,
         Test_Fillets_Size_From_The_Axial_Corridor'Unrestricted_Access,
         Test_Fillets_Size_From_Either_Line'Unrestricted_Access,
         Test_Fillet_Miss_Reserve_Is_The_Arc_Error'Unrestricted_Access,
         Test_Fillet_Radius_Cap_Is_Kept'Unrestricted_Access,
         Test_Raising_The_Miss_Limit_Keeps_A_Helix_Blend'Unrestricted_Access,
         Test_Profile_Window_Transition_Bounds'Unrestricted_Access,
         Test_Generated_Transition_Motor_Projection'Unrestricted_Access,
         Test_Corner_Transition_Travel_Bounds'Unrestricted_Access,
         Test_Helix_Travel_Bounds_Are_Transactional'Unrestricted_Access,
         Test_Line_Primitive_Tangent_Jet_Identities'Unrestricted_Access,
         Test_Per_Axis_Deviation_Corridor'Unrestricted_Access,
         Test_Corner_Trims_Keep_To_Their_Share'Unrestricted_Access,
         Test_Stereographic_Curved_Corners'Unrestricted_Access,
         Test_Retained_Blends_Respect_Limits'Unrestricted_Access,
         Test_Accepted_Corner_Survives_Growth'Unrestricted_Access,
         Test_Homing_Boundary_Uses_Resolved_Position'Unrestricted_Access,
         Test_Homing_Unavoidable_Tail_Includes_Complete_Tail'Unrestricted_Access];
   end All_Tests;

end Prunt.Motion_Planner.Planner.Test;
