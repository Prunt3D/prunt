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

with Ada.Numerics;
with Prunt.Motion_Planner.Stereographic_Kernel.Square_Roots;
use Prunt.Motion_Planner.Stereographic_Kernel.Square_Roots;
with Prunt.Motion_Planner.Stereographic_Curves.Geometry;
with Trendy_Test;
use Trendy_Test;

package body Prunt.Motion_Planner.Stereographic_Curves.Test is

   pragma Extensions_Allowed (On);

   Geometry_Samples            : constant Positive := 2_000;
   Derivative_Samples          : constant Positive := 4_096;
   Point_Tolerance             : constant Length := 5.0E-6 * mm;
   Derivative_Tightness        : constant Dimensionless := 1.05;
   Normalized_Derivative_Floor : constant Dimensionless := 1.0E-10;

   Origin : constant Position := [others => 0.0 * mm];
   X_Unit : constant Position_Scale := [X_Axis => 1.0, others => 0.0];
   Y_Unit : constant Position_Scale := [Y_Axis => 1.0, others => 0.0];

   function Make_Point (X, Y, Z, E : Length) return Position;

   function Make_Request
     (Start, Finish                 : Position;
      Start_Tangent, Finish_Tangent : Position_Scale;
      Maximum_Position_Error        : Length;
      Maximum_Arc_Length            : Length;
      Bulge                         : Bulge_Policy := Never) return Blend_Request;

   function Quarter_Turn_Request (Scale : Dimensionless := 1.0) return Blend_Request;

   function Circular_Quarter_Turn_Request (Scale : Dimensionless := 1.0) return Blend_Request;

   function Point_Distance_To_Segment (Point, Segment_Start, Segment_Finish : Position) return Length;

   function Sample_Maximum_Deviation (Curve : Stereographic_Curve; Start, Corner, Finish : Position) return Length;

   function Sample_Minimum_Distance (Curve : Stereographic_Curve; Point : Position) return Length;

   function Bounds_Are_Zero (Bounds : Unit_Speed_Axial_Derivative_Bounds) return Boolean;

   function Cached_Tangent (Cache : Rational_Antiderivative; U : Dimensionless) return Position_Scale;

   function Cached_Tangent_Derivative
     (Cache : Rational_Antiderivative; U : Dimensionless; Order : Majorant_Order) return Dimensionless_Axis_Vector;

   function Executed_Tangent_Derivative
     (Evaluator : Stereographic_Curve_Evaluator; U : Dimensionless; Order : Majorant_Order)
      return Dimensionless_Axis_Vector;

   function Normalized_Derivative_Bound
     (Bounds : Unit_Speed_Axial_Derivative_Bounds; Length_Value : Length; Axis : Axis_Name; Order : Majorant_Order)
      return Dimensionless;

   function Vector_Distance (Left, Right : Position_Scale) return Dimensionless;

   procedure Assert_Length_Close
     (Actual, Expected, Tolerance : Length; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Assert_Point_Close
     (Actual, Expected : Position; Tolerance : Length; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Assert_Result_Kind
     (Request : Blend_Request; Expected : Blend_Result_Kind; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Assert_Bounds_Nonnegative
     (Bounds : Unit_Speed_Axial_Derivative_Bounds; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Assert_Executed_Derivative_Bounds
     (Curve                        : Stereographic_Curve;
      Bounds                       : Unit_Speed_Axial_Derivative_Bounds;
      Start_Distance, End_Distance : Length;
      Name                         : String;
      T                            : in out Trendy_Test.Operation'Class);

   --  Reconstruct the Bernstein certificate, which construction normally skips, and require its derivative bounds to
   --  succeed directly. Both those and the public pole-based bounds are compared with dense samples of the executed
   --  curve, so neither path can hide a failure of the other.
   function Certified_From_Samples (Curve : Stereographic_Curve) return Boolean;
   --  Whether construction certified Curve's tangent from samples alone. It then keeps a Bernstein certificate
   --  exactly when the whole-curve pole bounds needed the Bernstein fallback.

   procedure Assert_Bernstein_Derivative_Bounds
     (Curve          : Stereographic_Curve;
      Start_U, End_U : Dimensionless;
      Name           : String;
      T              : in out Trendy_Test.Operation'Class);

   procedure Assert_Certificate_Covers_Dense_Samples
     (Curve : Stereographic_Curve; Name : String; T : in out Trendy_Test.Operation'Class);

   procedure Assert_Geometry_Intervals_Cover_Dense_Samples
     (Curve                        : Stereographic_Curve;
      Start, Corner, Finish, Point : Position;
      Deviation                    : Geometry.Distance_Interval;
      Point_Distance               : Geometry.Distance_Interval;
      Name                         : String;
      T                            : in out Trendy_Test.Operation'Class);

   function Make_Point (X, Y, Z, E : Length) return Position is
   begin
      return [X_Axis => X, Y_Axis => Y, Z_Axis => Z, E_Axis => E];
   end Make_Point;

   function Make_Request
     (Start, Finish                 : Position;
      Start_Tangent, Finish_Tangent : Position_Scale;
      Maximum_Position_Error        : Length;
      Maximum_Arc_Length            : Length;
      Bulge                         : Bulge_Policy := Never) return Blend_Request
   is
      Result : Blend_Request;
   begin
      Result.Start.Point := Start;
      Result.Start.Jet.Tangent := Start_Tangent;
      Result.Finish.Point := Finish;
      Result.Finish.Jet.Tangent := Finish_Tangent;
      Result.Maximum_Position_Error := Maximum_Position_Error;
      Result.Maximum_Arc_Length := Maximum_Arc_Length;
      Result.Bulge := Bulge;
      return Result;
   end Make_Request;

   function Quarter_Turn_Request (Scale : Dimensionless := 1.0) return Blend_Request is
   begin
      return
        Make_Request
          (Start                  => Origin,
           Finish                 => Make_Point (10.0 * mm * Scale, 10.0 * mm * Scale, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm * Scale,
           Maximum_Arc_Length     => 40.0 * mm * Scale);
   end Quarter_Turn_Request;

   function Circular_Quarter_Turn_Request (Scale : Dimensionless := 1.0) return Blend_Request is
      Radius    : constant Length := 10.0 * mm * Scale;
      Turn_Rate : constant Curvature := 1.0 / Radius;
      Result    : Blend_Request := Quarter_Turn_Request (Scale);
   begin
      --  These are the endpoint derivatives of a counter-clockwise circle.
      --  In particular they exercise every derivative order in the request
      --  without relying on any private chart representation.
      Result.Start.Jet.Tangent_Derivative_1 := [Y_Axis => Turn_Rate, others => 0.0 / mm];
      Result.Start.Jet.Tangent_Derivative_2 := [X_Axis => -(Turn_Rate**2), others => 0.0 / mm**2];
      Result.Start.Jet.Tangent_Derivative_3 := [Y_Axis => -(Turn_Rate**3), others => 0.0 / mm**3];

      Result.Finish.Jet.Tangent_Derivative_1 := [X_Axis => -Turn_Rate, others => 0.0 / mm];
      Result.Finish.Jet.Tangent_Derivative_2 := [Y_Axis => -(Turn_Rate**2), others => 0.0 / mm**2];
      Result.Finish.Jet.Tangent_Derivative_3 := [X_Axis => Turn_Rate**3, others => 0.0 / mm**3];
      return Result;
   end Circular_Quarter_Turn_Request;

   function Point_Distance_To_Segment (Point, Segment_Start, Segment_Finish : Position) return Length is
      Segment        : constant Position_Offset := Segment_Finish - Segment_Start;
      Length_Squared : constant Area := Dot (Segment, Segment);
   begin
      if Length_Squared = 0.0 * mm**2 then
         return abs (Point - Segment_Start);
      end if;

      declare
         Fraction : constant Dimensionless :=
           Dimensionless'Max (0.0, Dimensionless'Min (1.0, Dot (Point - Segment_Start, Segment) / Length_Squared));
      begin
         return abs (Point - (Segment_Start + Segment * Fraction));
      end;
   end Point_Distance_To_Segment;

   function Sample_Maximum_Deviation (Curve : Stereographic_Curve; Start, Corner, Finish : Position) return Length is
      Result : Length := 0.0 * mm;
   begin
      for Sample in 0 .. Geometry_Samples loop
         declare
            Parameter   : constant Curve_Parameter :=
              Curve_Parameter (Dimensionless (Sample) / Dimensionless (Geometry_Samples));
            Curve_Point : constant Position := Point_At_Parameter (Curve, Parameter);
         begin
            Result :=
              Length'Max
                (Result,
                 Length'Min
                   (Point_Distance_To_Segment (Curve_Point, Start, Corner),
                    Point_Distance_To_Segment (Curve_Point, Corner, Finish)));
         end;
      end loop;
      return Result;
   end Sample_Maximum_Deviation;

   function Sample_Minimum_Distance (Curve : Stereographic_Curve; Point : Position) return Length is
      Result : Length := Length'Last;
   begin
      for Sample in 0 .. Geometry_Samples loop
         Result :=
           Length'Min
             (Result,
              abs (Point_At_Parameter
                     (Curve, Curve_Parameter (Dimensionless (Sample) / Dimensionless (Geometry_Samples)))
                   - Point));
      end loop;
      return Result;
   end Sample_Minimum_Distance;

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

   function Cached_Tangent (Cache : Rational_Antiderivative; U : Dimensionless) return Position_Scale is
      Result : Position_Scale := [for Axis in Axis_Name => Cache.Constant_Tangent (Axis)];
   begin
      for Index in 1 .. Cache.Real_Pole_Count loop
         for Axis in Axis_Name loop
            Result (Axis) :=
              Result (Axis)
              + Cache.Pole_Slots (Index).Residue_Component (Axis) / (U - Cache.Pole_Slots (Index).Pole_Component);
         end loop;
      end loop;

      for Pair in 1 .. Cache.Pair_Count loop
         declare
            Real_Slot      : Rational_Pole_Slot renames
              Cache.Pole_Slots (Complex_Pair_Real_Slot (Cache, Rational_Pair_Index (Pair)));
            Imaginary_Slot : Rational_Pole_Slot renames
              Cache.Pole_Slots (Complex_Pair_Imaginary_Slot (Cache, Rational_Pair_Index (Pair)));
            Offset         : constant Dimensionless := U - Real_Slot.Pole_Component;
            Denominator    : constant Dimensionless := Offset * Offset + Imaginary_Slot.Pole_Component**2;
         begin
            for Axis in Axis_Name loop
               Result (Axis) :=
                 Result (Axis)
                 + 2.0
                   * (Real_Slot.Residue_Component (Axis) * Offset
                      - Imaginary_Slot.Residue_Component (Axis) * Imaginary_Slot.Pole_Component)
                   / Denominator;
            end loop;
         end;
      end loop;
      return Result;
   end Cached_Tangent;

   --  Differentiate the retained partial-fraction tangent analytically. This
   --  is intentionally independent of the production bound implementation:
   --
   --    d^k/dU^k (r / (U - p)) =
   --      (-1)^k k! r / (U - p)^(k + 1).
   --
   --  A conjugate pair is evaluated as twice the real part of the
   --  corresponding complex expression.
   function Cached_Tangent_Derivative
     (Cache : Rational_Antiderivative; U : Dimensionless; Order : Majorant_Order) return Dimensionless_Axis_Vector
   is
      type Complex_Scalar is record
         Real_Part      : Dimensionless;
         Imaginary_Part : Dimensionless;
      end record;

      function Multiply (Left, Right : Complex_Scalar) return Complex_Scalar
      is (Real_Part      => Left.Real_Part * Right.Real_Part - Left.Imaginary_Part * Right.Imaginary_Part,
          Imaginary_Part => Left.Real_Part * Right.Imaginary_Part + Left.Imaginary_Part * Right.Real_Part);

      Signed_Factor : constant Dimensionless := (if Order mod 2 = 0 then Factorial (Order) else -Factorial (Order));
      Result        : Dimensionless_Axis_Vector := (if Order = 0 then Cache.Constant_Tangent else [others => 0.0]);
   begin
      for Index in 1 .. Cache.Real_Pole_Count loop
         declare
            Slot        : Rational_Pole_Slot renames Cache.Pole_Slots (Index);
            Denominator : constant Dimensionless := (U - Slot.Pole_Component)**(Natural (Order) + 1);
         begin
            for Axis in Axis_Name loop
               Result (Axis) := Result (Axis) + Signed_Factor * Slot.Residue_Component (Axis) / Denominator;
            end loop;
         end;
      end loop;

      for Pair in 1 .. Cache.Pair_Count loop
         declare
            Real_Slot        : Rational_Pole_Slot renames
              Cache.Pole_Slots (Complex_Pair_Real_Slot (Cache, Rational_Pair_Index (Pair)));
            Imaginary_Slot   : Rational_Pole_Slot renames
              Cache.Pole_Slots (Complex_Pair_Imaginary_Slot (Cache, Rational_Pair_Index (Pair)));
            Offset           : constant Dimensionless := U - Real_Slot.Pole_Component;
            Imaginary_Pole   : constant Dimensionless := Imaginary_Slot.Pole_Component;
            Denominator      : constant Dimensionless := Offset * Offset + Imaginary_Pole * Imaginary_Pole;
            Reciprocal       : constant Complex_Scalar :=
              (Real_Part => Offset / Denominator, Imaginary_Part => Imaginary_Pole / Denominator);
            Reciprocal_Power : Complex_Scalar := (1.0, 0.0);
         begin
            for Exponent in 1 .. Natural (Order) + 1 loop
               Reciprocal_Power := Multiply (Reciprocal_Power, Reciprocal);
            end loop;
            for Axis in Axis_Name loop
               Result (Axis) :=
                 Result (Axis)
                 + 2.0
                   * Signed_Factor
                   * (Real_Slot.Residue_Component (Axis) * Reciprocal_Power.Real_Part
                      - Imaginary_Slot.Residue_Component (Axis) * Reciprocal_Power.Imaginary_Part);
            end loop;
         end;
      end loop;
      return Result;
   end Cached_Tangent_Derivative;

   --  The public evaluator adds R H(U), where H is the degree-eleven
   --  endpoint smootherstep and R is Finish_Point - Uncorrected_Finish_Point. Its k-th normalized tangent derivative
   --  therefore adds (R / L) H^(k + 1)(U). This dense-sample diagnostic rounds R once; production certificates use
   --  the outward correction interval instead.
   function Executed_Tangent_Derivative
     (Evaluator : Stereographic_Curve_Evaluator; U : Dimensionless; Order : Majorant_Order)
      return Dimensionless_Axis_Vector
   is
      type Smootherstep_Coefficient_Array is array (Natural range 0 .. 11) of Dimensionless;
      Smootherstep_Coefficients : constant Smootherstep_Coefficient_Array :=
        [0 .. 5 => 0.0, 6 => 462.0, 7 => -1_980.0, 8 => 3_465.0, 9 => -3_080.0, 10 => 1_386.0, 11 => -252.0];
      Derivative_Order          : constant Positive := Natural (Order) + 1;
      Smootherstep_Derivative   : Dimensionless := 0.0;
      Length_Raw                : constant Dimensionless := Dimensionless (Evaluator.Length_Value / mm);
      Result                    : Dimensionless_Axis_Vector :=
        Cached_Tangent_Derivative (Evaluator.Antiderivative_Cache, U, Order);
   begin
      --  Horner evaluation of the differentiated power polynomial. At both
      --  endpoints the integer coefficients cancel exactly for orders 1..5.
      for Degree in reverse Derivative_Order .. 11 loop
         Smootherstep_Derivative :=
           Smootherstep_Derivative * U
           + Smootherstep_Coefficients (Degree) * Factorial (Degree) / Factorial (Degree - Derivative_Order);
      end loop;

      for Axis in Axis_Name loop
         Result (Axis) :=
           Result (Axis)
           + Dimensionless ((Evaluator.Finish_Point (Axis) - Evaluator.Uncorrected_Finish_Point (Axis)) / mm)
             / Length_Raw
             * Smootherstep_Derivative;
      end loop;
      return Result;
   end Executed_Tangent_Derivative;

   function Normalized_Derivative_Bound
     (Bounds : Unit_Speed_Axial_Derivative_Bounds; Length_Value : Length; Axis : Axis_Name; Order : Majorant_Order)
      return Dimensionless is
   begin
      case Order is
         when 0 =>
            return Bounds.Velocity (Axis);

         when 1 =>
            return Dimensionless (Bounds.Acceleration (Axis) * Length_Value);

         when 2 =>
            return Dimensionless ((Bounds.Jerk (Axis) * Length_Value) * Length_Value);

         when 3 =>
            return Dimensionless (((Bounds.Snap (Axis) * Length_Value) * Length_Value) * Length_Value);

         when 4 =>
            return
              Dimensionless ((((Bounds.Crackle (Axis) * Length_Value) * Length_Value) * Length_Value) * Length_Value);
      end case;
   end Normalized_Derivative_Bound;

   function Vector_Distance (Left, Right : Position_Scale) return Dimensionless is
      Sum : Dimensionless := 0.0;
   begin
      for Axis in Axis_Name loop
         Sum := Sum + (Left (Axis) - Right (Axis))**2;
      end loop;
      return Dimensionless_Math.Sqrt (Sum);
   end Vector_Distance;

   procedure Assert_Length_Close
     (Actual, Expected, Tolerance : Length; Name : String; T : in out Trendy_Test.Operation'Class) is
   begin
      T.Assert
        (abs (Actual - Expected) <= Tolerance,
         Name & ": actual " & Actual'Image & ", expected " & Expected'Image & ", tolerance " & Tolerance'Image);
   end Assert_Length_Close;

   procedure Assert_Point_Close
     (Actual, Expected : Position; Tolerance : Length; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      Error : constant Length := abs (Actual - Expected);
   begin
      T.Assert (Error <= Tolerance, Name & ": point error " & Error'Image & ", tolerance " & Tolerance'Image);
   end Assert_Point_Close;

   procedure Assert_Result_Kind
     (Request : Blend_Request; Expected : Blend_Result_Kind; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      Result : constant Blend_Result := Create_Blend (Request);
   begin
      T.Assert (Result.Kind = Expected, Name & ": got " & Result.Kind'Image & ", expected " & Expected'Image);
   end Assert_Result_Kind;

   procedure Assert_Bounds_Nonnegative
     (Bounds : Unit_Speed_Axial_Derivative_Bounds; Name : String; T : in out Trendy_Test.Operation'Class) is
   begin
      for Axis in Axis_Name loop
         T.Assert
           (Bounds.Velocity (Axis) >= 0.0
            and then Bounds.Acceleration (Axis) >= 0.0 / mm
            and then Bounds.Jerk (Axis) >= 0.0 / mm**2
            and then Bounds.Snap (Axis) >= 0.0 / mm**3
            and then Bounds.Crackle (Axis) >= 0.0 / mm**4,
            Name & " derivative bounds are nonnegative");
      end loop;
   end Assert_Bounds_Nonnegative;

   procedure Assert_Executed_Derivative_Bounds
     (Curve                        : Stereographic_Curve;
      Bounds                       : Unit_Speed_Axial_Derivative_Bounds;
      Start_Distance, End_Distance : Length;
      Name                         : String;
      T                            : in out Trendy_Test.Operation'Class)
   is
      Evaluator   : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
      Total       : constant Length := Arc_Length (Curve);
      Start_U     : constant Dimensionless := Dimensionless (Start_Distance / Total);
      End_U       : constant Dimensionless := Dimensionless (End_Distance / Total);
      Last_Sample : constant Natural := (if Start_Distance = End_Distance then 0 else Derivative_Samples);
      Observed    : Axis_Majorants := [others => [others => 0.0]];
   begin
      for Sample in 0 .. Last_Sample loop
         declare
            Fraction : constant Dimensionless := Dimensionless (Sample) / Dimensionless (Derivative_Samples);
            U        : constant Dimensionless := Start_U + (End_U - Start_U) * Fraction;
         begin
            for Order in Majorant_Order loop
               declare
                  Derivative : constant Dimensionless_Axis_Vector := Executed_Tangent_Derivative (Evaluator, U, Order);
               begin
                  for Axis in Axis_Name loop
                     Observed (Axis) (Order) := Dimensionless'Max (Observed (Axis) (Order), abs Derivative (Axis));
                  end loop;
               end;
            end loop;
         end;
      end loop;

      for Axis in Axis_Name loop
         for Order in Majorant_Order loop
            declare
               Actual             : constant Dimensionless := Observed (Axis) (Order);
               Bound              : constant Dimensionless := Normalized_Derivative_Bound (Bounds, Total, Axis, Order);
               Coverage_Allowance : constant Dimensionless := 512.0 * Dimensionless'Model_Epsilon * (1.0 + Actual);
               Tight_Upper        : constant Dimensionless :=
                 Derivative_Tightness * Actual + Normalized_Derivative_Floor;
               Context            : constant String :=
                 Name & ", " & Axis'Image & ", tangent derivative order" & Order'Image;
            begin
               T.Assert
                 (Bound + Coverage_Allowance >= Actual,
                  Context & " sample is covered: observed " & Actual'Image & ", bound " & Bound'Image);
               T.Assert
                 (Bound <= Tight_Upper,
                  Context
                  & " bound is close to the executed curve: observed "
                  & Actual'Image
                  & ", bound "
                  & Bound'Image
                  & ", permitted "
                  & Tight_Upper'Image);
            end;
         end loop;
      end loop;
   end Assert_Executed_Derivative_Bounds;

   function Certified_From_Samples (Curve : Stereographic_Curve) return Boolean is
      Sharp : Boolean;
      Whole : constant Axis_Majorants := Pole_Taylor_Tangent_Range_Majorants (Curve, 0.0, 1.0, Sharp);
      pragma Unreferenced (Whole);
   begin
      return Curve.Retained_Tangent_Certificate.Valid = not Sharp;
   end Certified_From_Samples;

   procedure Assert_Bernstein_Derivative_Bounds
     (Curve          : Stereographic_Curve;
      Start_U, End_U : Dimensionless;
      Name           : String;
      T              : in out Trendy_Test.Operation'Class)
   is
      Certified   : Stereographic_Curve := Curve;
      Retained    : constant Boolean := Retain_Bernstein_Tangent_Certificate (Certified);
      Success     : Boolean;
      Majorants   : constant Axis_Majorants := Bernstein_Tangent_Range_Majorants (Certified, Start_U, End_U, Success);
      Bounds      : constant Unit_Speed_Axial_Derivative_Bounds := Bounds_On_Parameter_Range (Curve, Start_U, End_U);
      Total       : constant Length := Arc_Length (Curve);
      Certificate : Retained_Tangent_Bernstein_Certificate renames Certified.Retained_Tangent_Certificate;
      Bernstein   : Unit_Speed_Axial_Derivative_Bounds;
   begin
      T.Assert
        (Certified_From_Samples (Curve), Name & " was certified from samples, without the Bernstein reconstruction");
      T.Assert
        (Retained
         and then Certificate.Valid
         and then Certificate.Minimum_Denominator > 0.0
         and then Is_Finite (Certificate.Minimum_Denominator),
         Name & " reconstructs a valid positive-denominator Bernstein certificate");
      if not Retained then
         return;
      end if;
      for Index in 0 .. Certificate.Degree loop
         T.Assert (Certificate.Denominator (Index).Valid, Name & " has valid denominator controls");
         for Axis in Axis_Name loop
            T.Assert (Certificate.Axis_Numerators (Axis) (Index).Valid, Name & " has valid numerator controls");
         end loop;
      end loop;
      T.Assert (Success, Name & " uses the Bernstein derivative certificate without fallback");
      if not Success then
         return;
      end if;
      for Axis in Axis_Name loop
         for Order in Majorant_Order loop
            T.Assert
              (Majorants (Axis) (Order) >= 0.0
               and then Majorants (Axis) (Order) < Dimensionless'Last
               and then Is_Finite (Majorants (Axis) (Order)),
               Name & " returns finite nonnegative Bernstein majorants");
         end loop;
         --  Majorants are factorial-scaled derivatives in normalized distance.
         Bernstein.Velocity (Axis) := Majorants (Axis) (0);
         Bernstein.Acceleration (Axis) := Majorants (Axis) (1) / Total;
         Bernstein.Jerk (Axis) := 2.0 * Majorants (Axis) (2) / Total**2;
         Bernstein.Snap (Axis) := 6.0 * Majorants (Axis) (3) / Total**3;
         Bernstein.Crackle (Axis) := 24.0 * Majorants (Axis) (4) / Total**4;
      end loop;
      Assert_Executed_Derivative_Bounds (Curve, Bernstein, Start_U * Total, End_U * Total, Name & " (Bernstein)", T);
      Assert_Executed_Derivative_Bounds (Curve, Bounds, Start_U * Total, End_U * Total, Name & " (pole)", T);
   end Assert_Bernstein_Derivative_Bounds;

   procedure Assert_Certificate_Covers_Dense_Samples
     (Curve : Stereographic_Curve; Name : String; T : in out Trendy_Test.Operation'Class)
   is
      Certificate         : constant Length := Position_Error_Bound (Curve);
      Reference_Allowance : constant Length := 1.0E-9 * mm;
   begin
      T.Assert
        (Certificate >= 0.0 * mm and then Certificate < Length'Last, Name & " has a finite nonnegative certificate");

      for Sample in 0 .. 256 loop
         declare
            Parameter       : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 256.0);
            Executed        : constant Position := Point_At_Parameter (Curve, Parameter);
            Ideal_Reference : constant Position := Ideal_Point_At_Parameter (Curve, Parameter);
         begin
            T.Assert
              (abs (Executed - Ideal_Reference) <= Certificate + Reference_Allowance,
               Name & " dense sample " & Sample'Image & " lies inside the global certificate");
         end;
      end loop;
   end Assert_Certificate_Covers_Dense_Samples;

   procedure Assert_Geometry_Intervals_Cover_Dense_Samples
     (Curve                        : Stereographic_Curve;
      Start, Corner, Finish, Point : Position;
      Deviation                    : Geometry.Distance_Interval;
      Point_Distance               : Geometry.Distance_Interval;
      Name                         : String;
      T                            : in out Trendy_Test.Operation'Class)
   is
      Sampled_Deviation       : constant Length := Sample_Maximum_Deviation (Curve, Start, Corner, Finish);
      Sampled_Distance        : constant Length := Sample_Minimum_Distance (Curve, Point);
      Sample_Gap              : constant Length := Arc_Length (Curve) / Dimensionless (Geometry_Samples);
      Approximation_Allowance : constant Length := Sample_Gap + 2.0 * Position_Error_Bound (Curve) + Point_Tolerance;
   begin
      T.Assert
        (Deviation.Lower >= 0.0 * mm and then Deviation.Lower <= Deviation.Upper,
         Name & " deviation interval is ordered and nonnegative");
      T.Assert
        (Point_Distance.Lower >= 0.0 * mm and then Point_Distance.Lower <= Point_Distance.Upper,
         Name & " point-distance interval is ordered and nonnegative");

      T.Assert
        (Deviation.Upper = Length'Last or else Sampled_Deviation <= Deviation.Upper + Point_Tolerance,
         Name & " deviation upper bound contains every dense sample");
      T.Assert
        (Deviation.Lower <= Sampled_Deviation + Approximation_Allowance,
         Name & " deviation lower bound is compatible with dense samples");
      T.Assert
        (Point_Distance.Lower <= Sampled_Distance + Point_Tolerance,
         Name & " point-distance lower bound contains the sampled minimum");
      T.Assert
        (Point_Distance.Upper = Length'Last or else Sampled_Distance <= Point_Distance.Upper + Approximation_Allowance,
         Name & " point-distance upper bound is compatible with dense samples");
   end Assert_Geometry_Intervals_Cover_Dense_Samples;

   procedure Test_Bernstein_Cancellation (T : in out Trendy_Test.Operation'Class) is
      type Exponent_Array is array (Positive range <>) of Integer;
      Exponents : constant Exponent_Array := [-540, -500, -64, 0, 64, 450];
      use type Interfaces.Integer_128;
      use type Interfaces.Unsigned_128;
   begin
      T.Register;
      --  Alternating exact controls represent (1-2U)**42. Multiplication by constant controls elevates it to
      --  degree 84. Sum the signed binomial products exactly in 128-bit integers before the final division;
      --  this oracle retains cancellation which a floating-point reference convolution could lose.
      for Exponent of Exponents loop
         declare
            Scale   : constant Dimensionless := Dimensionless'Scaling (1.0, Exponent);
            Left    : constant Interval_Polynomial :=
              [for I in 0 .. 42 => Interval_Exact (if I mod 2 = 0 then Scale else -Scale)];
            Right   : constant Interval_Polynomial (0 .. 42) := [others => Interval_Exact (Scale)];
            Product : constant Interval_Polynomial := Multiply_Bernstein (Left, Right);
         begin
            for K in Product'Range loop
               declare
                  Numerator : Interfaces.Integer_128 := 0;
                  Divisor   : constant Long_Long_Float := Long_Long_Float (Exact_Binomial (84, K));
               begin
                  for I in Natural'Max (0, K - 42) .. Natural'Min (42, K) loop
                     declare
                        Term : constant Interfaces.Integer_128 :=
                          Interfaces.Integer_128 (Exact_Binomial (42, I) * Exact_Binomial (42, K - I));
                     begin
                        Numerator := Numerator + (if I mod 2 = 0 then Term else -Term);
                     end;
                  end loop;
                  declare
                     Expected : constant Long_Long_Float :=
                       (Long_Long_Float (Numerator) / Divisor) * Long_Long_Float (Scale) * Long_Long_Float (Scale);
                  begin
                     T.Assert
                       (Product (K).Valid
                        and then Long_Long_Float (Product (K).Lower) <= Expected
                        and then Long_Long_Float (Product (K).Upper) >= Expected,
                        "High-degree cancellation is enclosed" & Exponent'Image & K'Image);
                  end;
               end;
            end loop;
         end;
      end loop;
   end Test_Bernstein_Cancellation;

   procedure Test_Bernstein_Product_Enclosures (T : in out Trendy_Test.Operation'Class) is
      Cases : constant Interval_Polynomial :=
        [(Lower => -5.0, Upper => -2.0, Valid => True),
         (Lower => -4.0, Upper => 0.0, Valid => True),
         (Lower => -3.0, Upper => 7.0, Valid => True),
         (Lower => 0.0, Upper => 4.0, Valid => True),
         (Lower => 2.0, Upper => 11.0, Valid => True),
         Interval_Exact (-1.0),
         Interval_Exact (0.0),
         Interval_Exact (1.0)];

      function Choose (N, K : Natural) return Natural;

      function Choose (N, K : Natural) return Natural is
         Result : Natural := 1;
      begin
         for I in 1 .. K loop
            Result := Result * (N + 1 - I) / I;
         end loop;
         return Result;
      end Choose;
   begin
      T.Register;
      --  Use direct Bernstein weights and all four corner products as an independent oracle. Integer endpoints,
      --  weights and sums are exact at these degrees; only the final division needs extended-precision rounding.
      --  Rotate every interval through every position to exercise all sign pairs, unit factors and sparse controls.
      for Left_Degree in 1 .. 5 loop
         for Right_Degree in 1 .. 5 loop
            for Left_Shift in Cases'Range loop
               for Right_Shift in Cases'Range loop
                  declare
                     Left    : constant Interval_Polynomial :=
                       [for I in 0 .. Left_Degree => Cases ((I + Left_Shift) mod Cases'Length)];
                     Right   : constant Interval_Polynomial :=
                       [for J in 0 .. Right_Degree => Cases ((J + Right_Shift) mod Cases'Length)];
                     Product : constant Interval_Polynomial := Multiply_Bernstein (Left, Right);
                  begin
                     for K in Product'Range loop
                        declare
                           Lower, Upper : Long_Long_Float := 0.0;
                           Divisor      : constant Long_Long_Float := Long_Long_Float (Choose (Product'Last, K));
                        begin
                           for I in Left'Range loop
                              if K >= I and then K - I <= Right_Degree then
                                 declare
                                    J      : constant Natural := K - I;
                                    Weight : constant Long_Long_Float :=
                                      Long_Long_Float (Choose (Left_Degree, I) * Choose (Right_Degree, J));
                                    P1     : constant Long_Long_Float :=
                                      Long_Long_Float (Left (I).Lower) * Long_Long_Float (Right (J).Lower);
                                    P2     : constant Long_Long_Float :=
                                      Long_Long_Float (Left (I).Lower) * Long_Long_Float (Right (J).Upper);
                                    P3     : constant Long_Long_Float :=
                                      Long_Long_Float (Left (I).Upper) * Long_Long_Float (Right (J).Lower);
                                    P4     : constant Long_Long_Float :=
                                      Long_Long_Float (Left (I).Upper) * Long_Long_Float (Right (J).Upper);
                                 begin
                                    Lower :=
                                      Lower
                                      + Weight
                                        * Long_Long_Float'Min
                                            (Long_Long_Float'Min (P1, P2), Long_Long_Float'Min (P3, P4));
                                    Upper :=
                                      Upper
                                      + Weight
                                        * Long_Long_Float'Max
                                            (Long_Long_Float'Max (P1, P2), Long_Long_Float'Max (P3, P4));
                                 end;
                              end if;
                           end loop;
                           T.Assert
                             (Product (K).Valid
                              and then Long_Long_Float (Product (K).Lower) <= Lower / Divisor
                              and then Long_Long_Float (Product (K).Upper) >= Upper / Divisor,
                              "Bernstein control encloses the direct four-corner oracle"
                              & Left_Degree'Image
                              & Right_Degree'Image
                              & Left_Shift'Image
                              & Right_Shift'Image
                              & K'Image);
                        end;
                     end loop;
                  end;
               end loop;
            end loop;
         end loop;
      end loop;
   end Test_Bernstein_Product_Enclosures;

   procedure Test_Bernstein_Products (T : in out Trendy_Test.Operation'Class) is
      use type Interfaces.Unsigned_128;
      Zero : constant Interval := Interval_Exact (0.0);

      procedure Assert_Contains (Value : Interval; Expected : Long_Long_Float; Name : String);

      procedure Assert_Contains (Value : Interval; Expected : Long_Long_Float; Name : String) is
      begin
         T.Assert
           (Value.Valid
            and then Long_Long_Float (Value.Lower) <= Expected
            and then Long_Long_Float (Value.Upper) >= Expected,
            Name);
      end Assert_Contains;
   begin
      T.Register;

      --  Check the packed symmetric table against an independent multiplicative recurrence, including row ends
      --  and the reflected half of each row. The largest intermediate here remains well within 128 bits.
      for N in 0 .. Maximum_Derivative_Bernstein_Degree loop
         declare
            Expected : Interfaces.Unsigned_128 := 1;
         begin
            for K in 0 .. N loop
               T.Assert (Exact_Binomial (N, K) = Expected, "Exact binomial table" & N'Image & K'Image);
               if K < N then
                  Expected := Expected * Interfaces.Unsigned_128 (N - K) / Interfaces.Unsigned_128 (K + 1);
               end if;
            end loop;
            T.Assert (Exact_Binomial (N, N + 1) = 0, "Binomial lookup past a row returns zero");
         end;
      end loop;
      T.Assert
        (Exact_Binomial (Maximum_Derivative_Bernstein_Degree + 1, 0) = 0,
         "Binomial lookup past the table returns zero");

      declare
         Product : constant Interval_Polynomial :=
           Multiply_Bernstein
             ([Interval_Exact (-1.0), Interval_Exact (2.0)],
              [Interval_Exact (3.0), Interval_Exact (-4.0), Interval_Exact (5.0)]);
      begin
         Assert_Contains (Product (0), -3.0, "Mixed-sign product at its start");
         Assert_Contains (Product (1), 14.0 / 3.0, "Mixed-sign product with a non-dyadic coefficient");
         Assert_Contains (Product (2), -7.0, "Mixed-sign product with cancellation");
         Assert_Contains (Product (3), 10.0, "Mixed-sign product at its finish");
      end;

      declare
         Product : constant Interval_Polynomial :=
           Multiply_Bernstein
             ([(Lower => -2.0, Upper => -1.0, Valid => True),
               (Lower => 0.0, Upper => 3.0, Valid => True),
               (Lower => -1.0, Upper => 1.0, Valid => True)],
              [(Lower => -3.0, Upper => 2.0, Valid => True), (Lower => 4.0, Upper => 5.0, Valid => True)]);
      begin
         Assert_Contains (Product (0), -4.0, "Interval product start lower endpoint");
         Assert_Contains (Product (0), 6.0, "Interval product start upper endpoint");
         Assert_Contains (Product (1), -28.0 / 3.0, "Interval product first interior lower endpoint");
         Assert_Contains (Product (1), 8.0 / 3.0, "Interval product first interior upper endpoint");
         Assert_Contains (Product (2), -1.0, "Interval product second interior lower endpoint");
         Assert_Contains (Product (2), 11.0, "Interval product second interior upper endpoint");
         Assert_Contains (Product (3), -5.0, "Interval product finish lower endpoint");
         Assert_Contains (Product (3), 5.0, "Interval product finish upper endpoint");
      end;

      declare
         Ones              : constant Interval_Polynomial (0 .. 42) := [others => Interval_Exact (1.0)];
         Linear            : constant Interval_Polynomial (0 .. 42) :=
           [for I in 0 .. 42 => Interval_Exact (Dimensionless (I) - 21.0)];
         Constant_Product  : constant Interval_Polynomial := Multiply_Bernstein (Ones, Ones);
         Quadratic_Product : constant Interval_Polynomial := Multiply_Bernstein (Linear, Linear);
      begin
         for K in 0 .. 84 loop
            Assert_Contains (Constant_Product (K), 1.0, "Degree-eighty-four constant product" & K'Image);
            --  Linear represents 42*U - 21 exactly. Its square, elevated to degree 84, has these rational controls.
            Assert_Contains
              (Quadratic_Product (K),
               Long_Long_Float (21 * K * (K - 1) - 1_743 * K + 36_603) / 83.0,
               "Degree-eighty-four quadratic product" & K'Image);
         end loop;
      end;

      --  Cover every cached scale row, including input degrees whose binomial coefficients exceed exact floating
      --  integer precision. Constant interval controls give a direct oracle at every output control because the
      --  positive Bernstein product weights sum to one.
      for Left_Degree in 1 .. 83 loop
         for Sign_Case in 1 .. 3 loop
            declare
               Left_Value     : constant Interval :=
                 (case Sign_Case is
                    when 1 => (Lower => -5.0, Upper => -2.0, Valid => True),
                    when 2 => (Lower => -3.0, Upper => 7.0, Valid => True),
                    when 3 => (Lower => 2.0, Upper => 11.0, Valid => True));
               Right_Value    : constant Interval :=
                 (if Sign_Case = 2
                  then (Lower => -4.0, Upper => 2.0, Valid => True)
                  else (Lower => 3.0, Upper => 7.0, Valid => True));
               Expected_Lower : constant Long_Long_Float :=
                 (case Sign_Case is
                    when 1 => -35.0,
                    when 2 => -28.0,
                    when 3 => 6.0);
               Expected_Upper : constant Long_Long_Float :=
                 (case Sign_Case is
                    when 1 => -6.0,
                    when 2 => 14.0,
                    when 3 => 77.0);
               Product        : constant Interval_Polynomial :=
                 Multiply_Bernstein
                   (Interval_Polynomial'(0 .. Left_Degree => Left_Value),
                    Interval_Polynomial'(0 .. 84 - Left_Degree => Right_Value));
            begin
               for K in Product'Range loop
                  Assert_Contains (Product (K), Expected_Lower, "All-degree product lower endpoint");
                  Assert_Contains (Product (K), Expected_Upper, "All-degree product upper endpoint");
               end loop;
            end;
         end loop;
      end loop;

      --  The result is representable even when input scaling or the scaled convolution overflows. The proved interval
      --  product of Stereographic_Kernel.Intervals refuses an operand above 2**511 instead of multiplying it, and
      --  every route to these products needs one, so they may be invalid, but must never be wrong.
      for Case_Index in 1 .. 2 loop
         declare
            Left_Value  : constant Dimensionless := (if Case_Index = 1 then 1.0E300 else 1.0E160);
            Right_Value : constant Dimensionless := (if Case_Index = 1 then 1.0E-300 else 1.0E140);
            Product     : constant Interval_Polynomial :=
              Multiply_Bernstein
                (Interval_Polynomial'(0 .. 42 => Interval_Exact (Left_Value)),
                 Interval_Polynomial'(0 .. 42 => Interval_Exact (Right_Value)));
            Expected    : constant Long_Long_Float := Long_Long_Float (Left_Value) * Long_Long_Float (Right_Value);
         begin
            for K in Product'Range loop
               if Product (K).Valid then
                  Assert_Contains (Product (K), Expected, "Overflow fallback product" & Case_Index'Image & K'Image);
               end if;
            end loop;
         end;
      end loop;

      declare
         Tiny               : constant Dimensionless := Dimensionless'Model_Small / 8.0;
         Tiny_Squared       : constant Long_Long_Float := Long_Long_Float (Tiny) * Long_Long_Float (Tiny);
         Tiny_Product       : constant Interval_Polynomial :=
           Multiply_Bernstein
             (Interval_Polynomial'(0 .. 2 => (Lower => -Tiny, Upper => Tiny, Valid => True)),
              Interval_Polynomial'(0 .. 2 => Interval_Exact (Tiny)));
         Large              : constant Dimensionless := 1.0E140;
         Large_Squared      : constant Long_Long_Float := Long_Long_Float (Large) * Long_Long_Float (Large);
         Cancelling_Product : constant Interval_Polynomial :=
           Multiply_Bernstein
             ([Interval_Exact (Large), Interval_Exact (-Large)], [Interval_Exact (Large), Interval_Exact (Large)]);
      begin
         for Value of Tiny_Product loop
            Assert_Contains (Value, -Tiny_Squared, "Subnormal product lower endpoint");
            Assert_Contains (Value, Tiny_Squared, "Subnormal product upper endpoint");
         end loop;
         Assert_Contains (Cancelling_Product (0), Large_Squared, "Large finite product at its start");
         Assert_Contains (Cancelling_Product (1), 0.0, "Large finite products cancel conservatively");
         Assert_Contains (Cancelling_Product (2), -Large_Squared, "Large finite product at its finish");
      end;

      --  Sweep the floating-point exponent range, including subnormals and the transition from absolute to relative
      --  roundoff padding. The exact product controls are -V/2, -V/2 and 3V/2, evaluated in extended precision so even
      --  a half-minimum-subnormal result remains visible to the oracle. Up to 2**500, the limit of the convolution's
      --  scaled controls, every product must be valid. Beyond it the product may fail closed, but a valid one must
      --  still contain the exact value, up to the upper end of the model.
      for Exponent in Dimensionless'Model_Emin - Dimensionless'Machine_Mantissa .. Dimensionless'Machine_Emax - 6 loop
         declare
            Value   : constant Dimensionless := Dimensionless'Scaling (1.0, Exponent);
            Product : constant Interval_Polynomial :=
              Multiply_Bernstein
                ([Interval_Exact (-Value), Interval_Exact (Value)], [Interval_Exact (0.5), Interval_Exact (1.5)]);
            Half    : constant Long_Long_Float := Long_Long_Float (Value) / 2.0;
         begin
            T.Assert
              (Down (Value) < Value
               and then Up (Value) > Value
               and then Down (-Value) < -Value
               and then Up (-Value) > -Value,
               "Rounding moves both signs outward" & Exponent'Image);
            if Exponent <= 500 or else Product (0).Valid then
               Assert_Contains (Product (0), -Half, "Exponent sweep start" & Exponent'Image);
            end if;
            if Exponent <= 500 or else Product (1).Valid then
               Assert_Contains (Product (1), -Half, "Exponent sweep cancellation" & Exponent'Image);
            end if;
            if Exponent <= 500 or else Product (2).Valid then
               Assert_Contains (Product (2), 3.0 * Half, "Exponent sweep finish" & Exponent'Image);
            end if;
         end;
      end loop;

      declare
         Unsafe_Product : constant Interval_Polynomial :=
           Multiply_Bernstein
             (Interval_Polynomial'(0 .. 1 => Interval_Exact (1.0E200)),
              Interval_Polynomial'(0 .. 1 => Interval_Exact (1.0E200)));
         Unsafe_Scale   : constant Interval_Polynomial :=
           Multiply_Bernstein
             (Interval_Polynomial'(0 => Interval_Exact (1.0E200)),
              Interval_Polynomial'(0 .. 1 => Interval_Exact (1.0E200)));
      begin
         T.Assert
           ((for all Value of Unsafe_Product => not Value.Valid),
            "Overflow in the unscaled fallback cannot become a finite bound after weighting");
         T.Assert
           ((for all Value of Unsafe_Scale => not Value.Valid), "Degree-zero scaling rejects overflowing products");
      end;

      declare
         Valid_Product   : constant Interval_Polynomial :=
           Multiply_Bernstein (Interval_Polynomial'(0 .. 8 => Zero), [Interval_Exact (3.0), Interval_Exact (-2.0)]);
         Invalid_Product : constant Interval_Polynomial :=
           Multiply_Bernstein
             (Interval_Polynomial'(0 .. 8 => Zero),
              [Interval_Exact (3.0), (Lower => -Dimensionless'Last, Upper => Dimensionless'Last, Valid => False)]);
      begin
         T.Assert ((for all Value of Valid_Product => Value = Zero), "Zero products remain exact");
         T.Assert
           ((for some Value of Invalid_Product => not Value.Valid), "Zero does not hide an invalid product operand");
         T.Assert
           (Multiply_Bernstein (Interval_Polynomial'(0 => Interval_Exact (1.0)), Valid_Product) = Valid_Product,
            "A degree-zero unit factor preserves controls exactly");
         T.Assert
           (Multiply_Bernstein (Valid_Product, Interval_Polynomial'(0 => Interval_Exact (1.0))) = Valid_Product,
            "A degree-zero unit factor preserves controls exactly on the right");
      end;
   end Test_Bernstein_Products;

   --  Exercise every pairing of negative, nonpositive, sign-spanning, nonnegative, and positive intervals. The
   --  production multiplier selects extremal products by sign, so this compares each optimized branch with the full
   --  four-corner definition.
   procedure Test_Interval_Multiplication_Sign_Cases (T : in out Trendy_Test.Operation'Class) is
      type Interval_Case_Array is array (Positive range <>) of Interval;

      Cases : constant Interval_Case_Array :=
        [(Lower => -5.0, Upper => -2.0, Valid => True),
         (Lower => -4.0, Upper => 0.0, Valid => True),
         (Lower => -3.0, Upper => 7.0, Valid => True),
         (Lower => 0.0, Upper => 4.0, Valid => True),
         (Lower => 2.0, Upper => 11.0, Valid => True)];

      --  Deliberately simple reference implementation against which the sign-specialized production code is checked.
      function Four_Product_Reference (Left, Right : Interval) return Interval is
         P1 : constant Dimensionless := Left.Lower * Right.Lower;
         P2 : constant Dimensionless := Left.Lower * Right.Upper;
         P3 : constant Dimensionless := Left.Upper * Right.Lower;
         P4 : constant Dimensionless := Left.Upper * Right.Upper;
      begin
         return
           Checked_Interval
             (Down (Dimensionless'Min (Dimensionless'Min (P1, P2), Dimensionless'Min (P3, P4))),
              Up (Dimensionless'Max (Dimensionless'Max (P1, P2), Dimensionless'Max (P3, P4))));
      end Four_Product_Reference;

      Invalid : constant Interval := (Lower => -Dimensionless'Last, Upper => Dimensionless'Last, Valid => False);
      Zero    : constant Interval := Interval_Exact (0.0);
   begin
      T.Register;

      for Left_Index in Cases'Range loop
         for Right_Index in Cases'Range loop
            T.Assert
              (Interval_Multiply (Cases (Left_Index), Cases (Right_Index))
               = Four_Product_Reference (Cases (Left_Index), Cases (Right_Index)),
               "Interval product sign case"
               & Left_Index'Image
               & ","
               & Right_Index'Image
               & " matches the four-product reference");
         end loop;
      end loop;

      T.Assert (Interval_Multiply (Zero, Cases (3)) = Zero, "Zero remains an exact product on the left");
      T.Assert (Interval_Multiply (Cases (3), Zero) = Zero, "Zero remains an exact product on the right");
      T.Assert
        (Interval_Multiply (Interval_Exact (1.0), Cases (3)) = Cases (3), "Positive one remains an exact multiplier");
      T.Assert
        (Interval_Multiply (Interval_Exact (-1.0), Cases (3)) = Interval_Negate (Cases (3)),
         "Negative one retains exact endpoint reversal");
      T.Assert
        (Interval_Multiply (Cases (3), Interval_Exact (1.0)) = Cases (3),
         "Positive one remains an exact right multiplier");
      T.Assert
        (Interval_Multiply (Cases (3), Interval_Exact (-1.0)) = Interval_Negate (Cases (3)),
         "Negative one retains exact right endpoint reversal");
      T.Assert
        (not Interval_Multiply (Invalid, Cases (3)).Valid and then not Interval_Multiply (Cases (3), Invalid).Valid,
         "An invalid operand still invalidates the product");
      T.Assert
        (not Interval_Multiply (Invalid, Zero).Valid and then not Interval_Multiply (Zero, Invalid).Valid,
         "Invalidity takes precedence over the exact-zero shortcut");

      declare
         Root : constant Dimensionless := Certified_Upper_Square_Root (Dimensionless'Model_Small);
      begin
         T.Assert
           (Root < Dimensionless'Last and then Root >= Up (Dimensionless'Model_Small / Root),
            "The certified square root remains usable at Model_Small");
      end;
   end Test_Interval_Multiplication_Sign_Cases;

   procedure Test_Complex_Pole_Primitive_Cancellation (T : in out Trendy_Test.Operation'Class) is
      A                    : constant Dimensionless := 0.5;
      B                    : constant Dimensionless := 0.3 * A * Dimensionless_Math.Sqrt (Dimensionless'Model_Epsilon);
      U                    : constant Dimensionless := A;
      Expected             : constant Dimensionless := 2.0 * Dimensionless_Math.Log (B / A);
      Tolerance            : constant Dimensionless :=
        512.0 * Dimensionless'Model_Epsilon * Dimensionless'Max (1.0, abs Expected);
      Cache                : Rational_Antiderivative;
      Huge_Pole_Cache      : Rational_Antiderivative;
      Unsafe_Residue_Cache : Rational_Antiderivative;
      Base_Square          : Dimensionless := A * A + B * B;
      Unstable_Change      : Dimensionless;
      Displacement         : Dimensionless_Axis_Vector;
      Huge_B               : constant Dimensionless := 2.0 * Dimensionless_Math.Sqrt (Dimensionless'Last);
      pragma Volatile (Base_Square);
      pragma Volatile (Unstable_Change);
   begin
      T.Register;

      --  Choose B from the active floating-point model so B^2 is lost when added to A^2. The relative change then
      --  forms an increment of exactly -1, so a primitive which took its log1p would call Log(0), on both binary64 and
      --  extended hosts.
      Unstable_Change := (U * U - 2.0 * A * U) / Base_Square;
      T.Assert (Unstable_Change = -1.0, "Complex-pole regression recreates the cancelled log1p argument");

      Cache.Pair_Count := 1;
      Cache.Pole_Slots (1).Pole_Component := A;
      Cache.Pole_Slots (1).Residue_Component (X_Axis) := 1.0;
      Cache.Pole_Slots (2).Pole_Component := B;
      T.Assert
        (Rational_Antiderivative_Is_Well_Formed (Cache),
         "Cancellation-prone complex pole is structurally valid and safe to evaluate");

      Displacement := Evaluate_Rational_Displacement (Cache, U);
      T.Assert (Is_Finite (Displacement (X_Axis)), "Complex-pole primitive remains finite at its closest point");
      T.Assert
        (abs (Displacement (X_Axis) - Expected) <= Tolerance,
         "Complex-pole primitive matches the analytical logarithm");
      T.Assert
        ((for all Axis in Axis_Name => (if Axis = X_Axis then True else Displacement (Axis) = 0.0)),
         "Zero complex residues leave every other axis unchanged");

      --  The evaluator's cache is tested against magnitude limits when a curve is constructed, so that no evaluation
      --  can overflow. A pole or a residue beyond them, or a pole on the unit interval, is not well formed.
      Huge_Pole_Cache.Pair_Count := 1;
      Huge_Pole_Cache.Pole_Slots (1).Pole_Component := 0.0;
      Huge_Pole_Cache.Pole_Slots (2).Pole_Component := Huge_B;
      Huge_Pole_Cache.Pole_Slots (2).Residue_Component (X_Axis) := 1.0;
      T.Assert
        (not Rational_Antiderivative_Is_Well_Formed (Huge_Pole_Cache),
         "A complex pole beyond the magnitude limit is rejected during construction");
      Huge_Pole_Cache.Pole_Slots (2).Pole_Component := 2.0**100;
      T.Assert
        (Rational_Antiderivative_Is_Well_Formed (Huge_Pole_Cache)
         and then
           (for all Axis in Axis_Name => Is_Finite (Evaluate_Rational_Displacement (Huge_Pole_Cache, 1.0) (Axis))),
         "A complex pole at the magnitude limit remains safely evaluable");
      Huge_Pole_Cache.Pole_Slots (1).Pole_Component := 0.5;
      Huge_Pole_Cache.Pole_Slots (2).Pole_Component := 2.0**(-101);
      T.Assert
        (not Rational_Antiderivative_Is_Well_Formed (Huge_Pole_Cache),
         "A complex pole closer to the unit interval than the clearance is rejected during construction");

      Unsafe_Residue_Cache.Pair_Count := 1;
      Unsafe_Residue_Cache.Pole_Slots (1).Pole_Component := 0.5;
      Unsafe_Residue_Cache.Pole_Slots (1).Residue_Component (X_Axis) := Dimensionless'Last;
      Unsafe_Residue_Cache.Pole_Slots (2).Pole_Component := 0.25;
      T.Assert
        (not Rational_Antiderivative_Is_Well_Formed (Unsafe_Residue_Cache),
         "A finite residue whose primitive product could overflow is rejected during construction");
   end Test_Complex_Pole_Primitive_Cancellation;

   procedure Test_Default_And_Zero_State (T : in out Trendy_Test.Operation'Class) is
      Default_Curve : Stereographic_Curve;
      Point         : constant Position := Make_Point (4.0 * mm, -3.0 * mm, 2.0 * mm, 1.0 * mm);
      Curve         : constant Stereographic_Curve := Zero_Blend (Point);
      Evaluator     : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
      Coefficients  : constant Projection_Coefficients :=
        [X_Axis => 2.0 / mm, Y_Axis => -1.0 / mm, Z_Axis => 3.0 / mm, E_Axis => 4.0 / mm];
   begin
      T.Register;

      T.Assert (Arc_Length (Default_Curve) = 0.0 * mm, "Default curve length is zero");
      T.Assert (Bounds_Are_Zero (Derivative_Bounds (Default_Curve)), "Default curve bounds are zero");
      T.Assert
        (Bounds_Are_Zero (Derivative_Bounds (Default_Curve, 0.0 * mm, 0.0 * mm)),
         "Default point-range bounds are zero");
      T.Assert
        (Projected_Tangent_Bound (Default_Curve, Coefficients) = 0.0 / mm, "Default projected tangent bound is zero");
      Assert_Point_Close
        (Point_At_Parameter (Default_Curve, 0.37), Origin, 0.0 * mm, "Default curve is located at the origin", T);
      T.Assert (Arc_Length (Curve) = 0.0 * mm, "Explicit zero curve length is zero");
      T.Assert (Arc_Length (Evaluator) = 0.0 * mm, "Explicit zero evaluator length is zero");
      T.Assert (Bounds_Are_Zero (Derivative_Bounds (Curve)), "Explicit zero curve bounds are zero");

      for Axis in Axis_Name loop
         T.Assert (Axis_Is_Structurally_Constant (Curve, Axis), "Every zero-curve axis is structurally constant");
      end loop;

      for Sample in 0 .. 8 loop
         declare
            Parameter : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 8.0);
         begin
            Assert_Point_Close
              (Point_At_Parameter (Curve, Parameter), Point, 0.0 * mm, "Zero curve parameter evaluation", T);
            Assert_Point_Close
              (Point_At_Parameter (Evaluator, Parameter), Point, 0.0 * mm, "Zero evaluator parameter evaluation", T);
         end;
      end loop;

      Assert_Point_Close
        (Point_At_Distance (Evaluator, 0.0 * mm), Point, 0.0 * mm, "Zero evaluator distance evaluation", T);
   end Test_Default_And_Zero_State;

   procedure Test_Request_Validation (T : in out Trendy_Test.Operation'Class) is
      Valid           : constant Blend_Request :=
        Make_Request
          (Start                  => Origin,
           Finish                 => Make_Point (10.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => X_Unit,
           Maximum_Position_Error => 1.0E-6 * mm,
           Maximum_Arc_Length     => 20.0 * mm);
      Request         : Blend_Request;
      Default_Request : Blend_Request;
   begin
      T.Register;

      T.Assert
        (Satisfies_Unit_Tangent_Identities
           (Valid.Start.Jet.Tangent,
            Valid.Start.Jet.Tangent_Derivative_1,
            Valid.Start.Jet.Tangent_Derivative_2,
            Valid.Start.Jet.Tangent_Derivative_3),
         "A flat unit tangent satisfies the public jet predicate");
      T.Assert
        (not Satisfies_Unit_Tangent_Identities
               ([others => 0.0],
                Valid.Start.Jet.Tangent_Derivative_1,
                Valid.Start.Jet.Tangent_Derivative_2,
                Valid.Start.Jet.Tangent_Derivative_3),
         "A zero tangent fails the public jet predicate");
      T.Assert
        (not Satisfies_Unit_Tangent_Identities
               ([X_Axis => 2.0, others => 0.0],
                Valid.Start.Jet.Tangent_Derivative_1,
                Valid.Start.Jet.Tangent_Derivative_2,
                Valid.Start.Jet.Tangent_Derivative_3),
         "A non-unit tangent fails the public jet predicate");
      T.Assert
        (not Satisfies_Unit_Tangent_Identities
               (X_Unit,
                [X_Axis => 1.0E-3 / mm, others => 0.0 / mm],
                Valid.Start.Jet.Tangent_Derivative_2,
                Valid.Start.Jet.Tangent_Derivative_3),
         "A longitudinal first derivative fails the jet predicate");

      Request := Valid;
      Request.Start.Jet.Tangent_Derivative_1 := [X_Axis => 1.0 / mm, others => 0.0 / mm];
      Assert_Result_Kind
        (Request,
         Blend_Invalid_Start_Jets,
         "An invalid raw start jet is reported instead of raising a predicate assertion",
         T);

      Request := Valid;
      Request.Finish.Jet.Tangent_Derivative_1 := [X_Axis => 1.0 / mm, others => 0.0 / mm];
      Assert_Result_Kind
        (Request,
         Blend_Invalid_Finish_Jets,
         "An invalid raw finish jet is reported instead of raising a predicate assertion",
         T);

      declare
         Invalid_Jet : constant Endpoint_Tangent_Jet :=
           (Tangent => X_Unit, Tangent_Derivative_1 => [X_Axis => 1.0 / mm, others => 0.0 / mm], others => <>);
         Canonical   : Scaled_Tangent_Jet;
         Short_Chord : constant Length := 1_024.0 * Dimensionless'Model_Epsilon * mm;
      begin
         T.Assert
           (not Canonicalize_And_Validate_Jet (Invalid_Jet, Short_Chord, Canonical)
            and then Canonical = Scaled_Tangent_Jet'[others => [others => 0.0]],
            "Physical jet validity is not hidden by a short chord's scaled tolerance floor");
      end;

      Request := Valid;
      Request.Start.Point (X_Axis) := Length'Last;
      Assert_Result_Kind (Request, Blend_Invalid_Start_Point, "Unsafe start point", T);

      Request := Valid;
      Request.Finish.Point (X_Axis) := Length'Last;
      Assert_Result_Kind (Request, Blend_Invalid_Finish_Point, "Unsafe finish point", T);

      Request := Valid;
      Request.Finish.Point := Request.Start.Point;
      Assert_Result_Kind (Request, Blend_Endpoints_Too_Close, "Coincident endpoints", T);

      Request := Valid;
      Request.Maximum_Position_Error := 0.0 * mm;
      Assert_Result_Kind (Request, Blend_Invalid_Position_Error, "Zero position-error budget", T);

      Request := Valid;
      Request.Maximum_Position_Error := -1.0 * mm;
      Assert_Result_Kind (Request, Blend_Invalid_Position_Error, "Negative position-error budget", T);

      Request := Valid;
      Request.Maximum_Arc_Length := 9.0 * mm;
      Assert_Result_Kind (Request, Blend_Invalid_Arc_Length_Limit, "Arc limit shorter than the chord", T);

      Assert_Result_Kind
        (Default_Request, Blend_Endpoints_Too_Close, "Default request follows validation precedence", T);
   end Test_Request_Validation;

   procedure Test_Straight_Line (T : in out Trendy_Test.Operation'Class) is
      Start   : constant Position := Make_Point (2.0 * mm, -3.0 * mm, 4.0 * mm, 5.0 * mm);
      Finish  : constant Position := Make_Point (14.0 * mm, -3.0 * mm, 4.0 * mm, 5.0 * mm);
      Request : constant Blend_Request :=
        Make_Request
          (Start                  => Start,
           Finish                 => Finish,
           Start_Tangent          => X_Unit,
           Finish_Tangent         => X_Unit,
           Maximum_Position_Error => 1.0E-9 * mm,
           Maximum_Arc_Length     => 20.0 * mm);
      Result  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;
      T.Assert (Result.Kind = Blend_Success, "Straight construction succeeds: " & Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve     : constant Stereographic_Curve := Result.Curve;
         Evaluator : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
         Bounds    : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve);
      begin
         Assert_Length_Close (Arc_Length (Curve), 12.0 * mm, 1.0E-12 * mm, "Straight arc length", T);
         T.Assert (Arc_Length (Evaluator) = Arc_Length (Curve), "Straight evaluator retains the exact length");
         T.Assert
           (Evaluator.Antiderivative_Cache.Real_Pole_Count = 0 and then Evaluator.Antiderivative_Cache.Pair_Count = 0,
            "Straight motion uses the general degree-zero rational form");
         T.Assert
           (Evaluator.Antiderivative_Cache.Constant_Tangent = Dimensionless_Axis_Vector'[X_Axis => 1.0, others => 0.0],
            "Straight rational cache stores the constant unit tangent");
         T.Assert
           (Position_Error_Bound (Curve) > 0.0 * mm
            and then Position_Error_Bound (Curve) <= Request.Maximum_Position_Error,
            "Straight evaluator includes public arithmetic roundoff in its certificate");

         declare
            Poisoned_Evaluator : Stereographic_Curve_Evaluator := Evaluator;
            Interior           : Position;
         begin
            --  Finish_Point participates through the endpoint-flat correction, rather than through a finish-only
            --  snap. Deliberately changing a constant-axis finish therefore produces a continuous interior change.
            Poisoned_Evaluator.Finish_Point (Y_Axis) := 7.0 * mm;
            Interior := Evaluate_Rational_Point (Poisoned_Evaluator, 0.5);
            T.Assert
              (Interior (Y_Axis) > Start (Y_Axis) and then Interior (Y_Axis) < 7.0 * mm,
               "Endpoint-anchor correction acts continuously in the straight interior");
         end;

         for Sample in 0 .. 24 loop
            declare
               Parameter   : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 24.0);
               Expected    : constant Position := Start + X_Unit * (12.0 * mm * Parameter);
               Curve_Point : constant Position := Point_At_Parameter (Curve, Parameter);
            begin
               Assert_Point_Close (Curve_Point, Expected, 1.0E-12 * mm, "Straight parameter evaluation", T);
               T.Assert
                 (Point_At_Parameter (Evaluator, Parameter) = Curve_Point,
                  "Straight retained evaluator is bit-identical");
               T.Assert
                 (Point_At_Distance (Curve, Arc_Length (Curve) * Parameter) = Curve_Point,
                  "Straight distance and parameter forms agree");
               T.Assert
                 ((for all Axis in Y_Axis .. E_Axis => Curve_Point (Axis) = Start (Axis)),
                  "Straight constant axes remain bit-exact in the barycentric interior");
            end;
         end loop;

         T.Assert
           (not Axis_Is_Structurally_Constant (Curve, X_Axis), "Straight travel axis is not structurally constant");
         for Axis in Y_Axis .. E_Axis loop
            T.Assert
              (Axis_Is_Structurally_Constant (Curve, Axis), "Straight transverse axis is structurally constant");
         end loop;

         T.Assert (abs (Bounds.Velocity (X_Axis) - 1.0) <= 1.0E-12, "Straight travel velocity bound is one");
         for Axis in Y_Axis .. E_Axis loop
            T.Assert (Bounds.Velocity (Axis) = 0.0, "Straight transverse velocity bound is zero");
         end loop;
         for Axis in Axis_Name loop
            T.Assert (Bounds.Acceleration (Axis) = 0.0 / mm, "Straight acceleration bound is zero");
            T.Assert (Bounds.Jerk (Axis) = 0.0 / mm**2, "Straight jerk bound is zero");
            T.Assert (Bounds.Snap (Axis) = 0.0 / mm**3, "Straight snap bound is zero");
            T.Assert (Bounds.Crackle (Axis) = 0.0 / mm**4, "Straight crackle bound is zero");
         end loop;
      end;

      declare
         Large_Start   : constant Position := Make_Point (1.0E9 * mm, -1.0E9 * mm, 4.0 * mm, 5.0 * mm);
         Large_Finish  : constant Position := Make_Point (1.0E9 * mm + 12.0 * mm, -1.0E9 * mm, 4.0 * mm, 5.0 * mm);
         Large_Request : constant Blend_Request :=
           Make_Request
             (Start                  => Large_Start,
              Finish                 => Large_Finish,
              Start_Tangent          => X_Unit,
              Finish_Tangent         => X_Unit,
              Maximum_Position_Error => 1.0E-2 * mm,
              Maximum_Arc_Length     => 20.0 * mm);
         Large_Result  : constant Blend_Result := Create_Blend (Large_Request);
      begin
         T.Assert
           (Large_Result.Kind = Blend_Success,
            "Large-coordinate straight construction succeeds: " & Large_Result.Kind'Image);
         if Large_Result.Kind = Blend_Success then
            T.Assert
              (Position_Error_Bound (Large_Result.Curve) > Position_Error_Bound (Result.Curve),
               "Coordinate translation increases the certified public roundoff");
            T.Assert
              (Position_Error_Bound (Large_Result.Curve) <= Large_Request.Maximum_Position_Error,
               "Large-coordinate roundoff remains inside the requested budget");
            Assert_Certificate_Covers_Dense_Samples (Large_Result.Curve, "Translated straight curve", T);
         end if;
      end;
   end Test_Straight_Line;

   procedure Test_Quarter_Turn_And_Evaluator (T : in out Trendy_Test.Operation'Class) is
      Request : constant Blend_Request := Quarter_Turn_Request;
      First   : constant Blend_Result := Create_Blend (Request);
      Second  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;
      T.Assert (First.Kind = Blend_Success, "Quarter turn constructs: " & First.Kind'Image);
      T.Assert (Second.Kind = First.Kind, "Repeated quarter turn returns the same result kind");
      if First.Kind /= Blend_Success or else Second.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve     : constant Stereographic_Curve := First.Curve;
         Evaluator : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
         Total     : constant Length := Arc_Length (Curve);
         Chord     : constant Length := abs (Request.Finish.Point - Request.Start.Point);
      begin
         T.Assert (Total > Chord, "Quarter-turn length exceeds its chord");
         T.Assert (Total <= Request.Maximum_Arc_Length, "Quarter-turn length respects its limit");
         T.Assert (Arc_Length (Evaluator) = Total, "Retained evaluator preserves arc length");
         T.Assert
           (Rational_Antiderivative_Is_Well_Formed (Evaluator.Antiderivative_Cache),
            "Curved evaluator contains a well-formed rational antiderivative");
         T.Assert
           (Evaluator.Antiderivative_Cache.Real_Pole_Count + 2 * Evaluator.Antiderivative_Cache.Pair_Count
            in 1 .. Maximum_Rational_Degree,
            "Rational antiderivative fits its fixed degree capacity");
         T.Assert
           (Stereographic_Curve_Evaluator'Size < Stereographic_Curve'Size,
            "Retained evaluator is smaller than the construction curve");
         T.Assert
           (Position_Error_Bound (Curve) > 0.0 * mm
            and then Position_Error_Bound (Curve) <= Request.Maximum_Position_Error,
            "Rational evaluator carries an error bound inside the requested budget");
         Assert_Certificate_Covers_Dense_Samples (Curve, "Quarter turn", T);

         for Index in 1 .. Evaluator.Antiderivative_Cache.Real_Pole_Count loop
            T.Assert
              (Evaluator.Antiderivative_Cache.Pole_Slots (Index).Pole_Component not in 0.0 .. 1.0,
               "Every real pole is outside the evaluation interval");
         end loop;
         for Pair in 1 .. Evaluator.Antiderivative_Cache.Pair_Count loop
            T.Assert
              (Evaluator.Antiderivative_Cache.Pole_Slots
                 (Complex_Pair_Imaginary_Slot (Evaluator.Antiderivative_Cache, Rational_Pair_Index (Pair)))
                 .Pole_Component
               > 0.0,
               "Every conjugate pair stores a positive imaginary pole");
         end loop;

         Assert_Point_Close
           (Point_At_Parameter (Curve, 0.0), Request.Start.Point, 0.0 * mm, "Exact parameter start", T);
         Assert_Point_Close
           (Point_At_Parameter (Curve, 1.0), Request.Finish.Point, 0.0 * mm, "Exact parameter finish", T);
         Assert_Point_Close
           (Point_At_Distance (Curve, 0.0 * mm), Request.Start.Point, 0.0 * mm, "Exact distance start", T);
         Assert_Point_Close
           (Point_At_Distance (Evaluator, Total), Request.Finish.Point, 0.0 * mm, "Exact evaluator finish", T);
         declare
            Raw_Displacement : constant Dimensionless_Axis_Vector :=
              Evaluate_Rational_Displacement (Evaluator.Antiderivative_Cache, 1.0);
            Raw_Finish       : constant Position :=
              [for Axis in Axis_Name =>
                 Evaluator.Start_Point (Axis) + Evaluator.Length_Value * Raw_Displacement (Axis)];
         begin
            T.Assert
              (Raw_Finish /= Request.Finish.Point,
               "Quarter-turn raw partial fractions retain a nonzero endpoint residual");
            T.Assert
              (Evaluate_Rational_Point (Evaluator, 1.0) = Request.Finish.Point,
               "Endpoint correction makes the continuous evaluator finish exact");
            T.Assert
              (Evaluator.Uncorrected_Finish_Point /= Evaluator.Finish_Point,
               "Quarter-turn evaluator stores the uncorrected endpoint anchor");
         end;

         for Sample in 0 .. 128 loop
            declare
               Parameter             : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 128.0);
               Distance              : constant Length := Total * Parameter;
               Curve_Point           : constant Position := Point_At_Parameter (Curve, Parameter);
               Ideal_Point           : constant Position := Ideal_Point_At_Parameter (Curve, Parameter);
               Ideal_Tangent         : constant Position_Scale :=
                 Tangent_At (Curve.Frame, Curve.Coefficients, Curve.Warp_Factor, Dimensionless (Parameter));
               Reconstructed_Tangent : constant Position_Scale :=
                 Cached_Tangent (Evaluator.Antiderivative_Cache, Dimensionless (Parameter));
               Retained_Tangent      : constant Position_Scale :=
                 Position_Scale (Executed_Tangent_Derivative (Evaluator, Dimensionless (Parameter), 0));
            begin
               T.Assert
                 (Point_At_Parameter (Evaluator, Parameter) = Curve_Point,
                  "Retained evaluator preserves parameter points");
               T.Assert
                 (Point_At_Distance (Curve, Distance) = Point_At_Distance (Evaluator, Distance),
                  "Curve and retained evaluator preserve distance points");
               Assert_Point_Close
                 (Point_At_Distance (Curve, Distance),
                  Curve_Point,
                  Point_Tolerance,
                  "Distance and parameter evaluation agree",
                  T);
               T.Assert
                 (Point_At_Parameter (Second.Curve, Parameter) = Curve_Point,
                  "Repeated construction gives deterministic points");
               T.Assert
                 (Vector_Distance (Reconstructed_Tangent, Ideal_Tangent) <= 1.0E-7,
                  "Partial fractions reconstruct the ideal tangent");
               T.Assert
                 (Vector_Distance (Retained_Tangent, Ideal_Tangent)
                  <= Retained_Tangent_Error_Bound (Curve) + 128.0 * Dimensionless'Model_Epsilon,
                  "Public retained-tangent certificate covers the executed mathematical tangent");
               T.Assert
                 (abs (Curve_Point - Ideal_Point) <= Position_Error_Bound (Curve) + 1.0E-10 * mm,
                  "Ideal-to-realtime error is inside the global certificate");
            end;
         end loop;

         Assert_Point_Close
           (Point_At_Distance (Evaluator, Length'Adjacent (0.0 * mm, Total)),
            Request.Start.Point,
            Request.Maximum_Position_Error + 1.0E-9 * mm,
            "First interior value is continuous with the start",
            T);
         declare
            Delta_U           : constant Dimensionless := 2.0**(-44);
            Interior_Distance : constant Length := Total * (1.0 - Delta_U);
            Interior_Point    : constant Position := Point_At_Distance (Evaluator, Interior_Distance);
            Last_Bounds       : constant Unit_Speed_Axial_Derivative_Bounds :=
              Derivative_Bounds (Curve, Interior_Distance, Total);
         begin
            for Axis in Axis_Name loop
               declare
                  Rounding_Allowance   : constant Length :=
                    128.0 * Dimensionless'Model_Epsilon * (abs Request.Finish.Point (Axis) + Total + 1.0 * mm);
                  Derivative_Allowance : constant Length := 1.05 * Last_Bounds.Velocity (Axis) * Total * Delta_U;
               begin
                  T.Assert
                    (abs (Request.Finish.Point (Axis) - Interior_Point (Axis))
                     <= Derivative_Allowance + Rounding_Allowance,
                     "Corrected evaluator is continuous at the finish on " & Axis'Image);
               end;
            end loop;
         end;

         T.Assert (Axis_Is_Structurally_Constant (Curve, Z_Axis), "Unused Z axis remains structurally constant");
         T.Assert (Axis_Is_Structurally_Constant (Curve, E_Axis), "Unused E axis remains structurally constant");
         declare
            Interior : constant Position := Point_At_Parameter (Evaluator, 0.37);
         begin
            T.Assert
              (Interior (Z_Axis) = Request.Start.Point (Z_Axis)
               and then Interior (E_Axis) = Request.Start.Point (E_Axis),
               "Zero-correction axes remain bit-exact in the barycentric interior");
         end;
      end;
   end Test_Quarter_Turn_And_Evaluator;

   procedure Test_Rounded_Quarter_Turn_Endpoint (T : in out Trendy_Test.Operation'Class) is
      Finish_X_Residue       : constant Length := 6.123_234E-16 * mm;
      Finish_Tangent_Residue : constant Dimensionless := 6.123_234E-17;

      procedure Check (Finish_Tangent : Position_Scale; Name : String);

      procedure Check (Finish_Tangent : Position_Scale; Name : String) is
         Request : constant Blend_Request :=
           Make_Request
             (Start                  => Make_Point (-10.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
              Finish                 => Make_Point (Finish_X_Residue, 10.0 * mm, 0.0 * mm, 0.0 * mm),
              Start_Tangent          => X_Unit,
              Finish_Tangent         => Finish_Tangent,
              Maximum_Position_Error => 1.0E-8 * mm,
              Maximum_Arc_Length     => 20.0 * mm);
         Result  : constant Blend_Result := Create_Blend (Request);
      begin
         T.Assert
           (Result.Kind = Blend_Success,
            Name & " constructs despite the rounded finish coordinate: " & Result.Kind'Image);
         if Result.Kind /= Blend_Success then
            return;
         end if;

         declare
            Evaluator : constant Stereographic_Curve_Evaluator := To_Evaluator (Result.Curve);
            Total     : constant Length := Arc_Length (Result.Curve);
         begin
            T.Assert
              (Position_Error_Bound (Result.Curve) <= Request.Maximum_Position_Error,
               Name & " remains inside the requested representation-error budget");
            T.Assert
              (Evaluate_Rational_Point (Evaluator, 1.0) = Request.Finish.Point,
               Name & " continuous rational formula reaches the exact finish");
            T.Assert
              (Point_At_Parameter (Result.Curve, 1.0) = Request.Finish.Point,
               Name & " parameter evaluation reaches the exact finish");
            T.Assert
              (Point_At_Distance (Evaluator, Total) = Request.Finish.Point,
               Name & " distance evaluation reaches the exact finish");
         end;
      end Check;
   begin
      T.Register;
      Check (Y_Unit, "Position residue only");
      Check ([X_Axis => Finish_Tangent_Residue, Y_Axis => 1.0, others => 0.0], "Position and tangent residues");
   end Test_Rounded_Quarter_Turn_Endpoint;

   --  Verify that endpoint-plane residuals attributable to rounding adjacent large stored coordinates are
   --  canonicalized away, while a resolvable physical displacement normal to that plane is still rejected.
   procedure Test_Planar_Roundoff_Canonicalization (T : in out Trendy_Test.Operation'Class) is
      --  Subtracting adjacent large accumulated E coordinates across very short planar trims leaves a large normalized
      --  normal residue even though its physical magnitude is below one stored-coordinate ULP.
      Trim                       : constant Length := 5.0E-5 * mm;
      Accumulated_E              : constant Length := 1_000.0 * mm;
      Adjacent_E                 : constant Length := Length'Adjacent (Accumulated_E, Length'Last);
      Normal_Residue             : constant Length := Adjacent_E - Accumulated_E;
      Request                    : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-Trim, 0.0 * mm, 0.0 * mm, Accumulated_E),
           Finish                 => Make_Point (0.0 * mm, Trim, 0.0 * mm, Adjacent_E),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-8 * mm,
           Maximum_Arc_Length     => 2.0 * Trim);
      Chord                      : constant Position_Offset := Request.Finish.Point - Request.Start.Point;
      Chord_Length               : constant Length := abs Chord;
      Chord_Direction            : constant Position_Scale := Chord / Chord_Length;
      Normal_Fraction            : constant Dimensionless := Dimensionless (abs Normal_Residue / abs Chord);
      Warp                       : constant Warp_Selection :=
        Select_Distance_Warp
          (Request,
           Chord_Direction,
           Request.Start.Jet.Tangent,
           Request.Finish.Jet.Tangent,
           Dimensionless (Request.Maximum_Arc_Length / Chord_Length));
      Result                     : constant Blend_Result := Create_Blend (Request);
      Excessive_Residual_Request : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-Trim, 0.0 * mm, 0.0 * mm, Accumulated_E),
           Finish                 => Make_Point (0.0 * mm, Trim, 0.0 * mm, Accumulated_E + 1.0E-5 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 4.0 * Trim);
      Excessive_Chord            : constant Position_Offset :=
        Excessive_Residual_Request.Finish.Point - Excessive_Residual_Request.Start.Point;
      Excessive_Chord_Length     : constant Length := abs Excessive_Chord;
      Excessive_Warp             : constant Warp_Selection :=
        Select_Distance_Warp
          (Excessive_Residual_Request,
           Excessive_Chord / Excessive_Chord_Length,
           Excessive_Residual_Request.Start.Jet.Tangent,
           Excessive_Residual_Request.Finish.Jet.Tangent,
           Dimensionless (Excessive_Residual_Request.Maximum_Arc_Length / Excessive_Chord_Length));
      Excessive_Residual_Result  : constant Blend_Result := Create_Blend (Excessive_Residual_Request);
   begin
      T.Register;
      T.Assert
        (Normal_Fraction > 2.0E-12 and then Normal_Fraction < 1.0E-8,
         "Roundoff-planar fixture exceeds every fixed normalized plane tolerance used previously: "
         & Normal_Fraction'Image);
      T.Assert
        (Warp.Status = Warp_Was_Selected and then Warp.Seed.Valid,
         "Flat seed selection tolerates structural endpoint-plane cancellation");
      T.Assert
        (Excessive_Warp.Status = Warp_Was_Selected and then not Excessive_Warp.Seed.Valid,
         "Resolvable nonplanarity does not receive an exact zero-bubble closure seed");
      T.Assert (Result.Kind = Blend_Success, "Roundoff-planar flat request constructs: " & Result.Kind'Image);
      --  No-bulge restricts only the in-plane turn, so the request constructs. Its normal chart mode must survive:
      --  removing it would absorb a genuine E offset as stored-coordinate cancellation.
      T.Assert
        (Excessive_Residual_Result.Kind = Blend_Success
         and then
           not (for all C in 2 .. 3 =>
                  (for all K in Chart_Coefficient_Index => Excessive_Residual_Result.Curve.Coefficients (K, C) = 0.0)),
         "Resolvable nonplanarity is kept as a normal chart mode: " & Excessive_Residual_Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve     : constant Stereographic_Curve := Result.Curve;
         Evaluator : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
         Total     : constant Length := Arc_Length (Curve);
         Bounds    : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve, 0.0 * mm, Total);
      begin
         T.Assert
           ((for all C in 2 .. 3 => (for all K in Chart_Coefficient_Index => Curve.Coefficients (K, C) = 0.0)),
            "Roundoff-sized normal chart components are canonicalized exactly");
         T.Assert
           (Position_Error_Bound (Curve) <= Request.Maximum_Position_Error,
            "Endpoint correction remains inside the requested representation-error budget");
         T.Assert
           (Point_At_Parameter (Curve, 0.0) = Request.Start.Point
            and then Point_At_Parameter (Curve, 1.0) = Request.Finish.Point,
            "Canonicalized curve preserves exact public endpoints");
         Assert_Certificate_Covers_Dense_Samples (Curve, "Roundoff-planar canonicalization", T);
         Assert_Bounds_Nonnegative (Bounds, "Roundoff-planar canonicalization", T);
         T.Assert
           (Evaluator.Uncorrected_Finish_Point (E_Axis) = Accumulated_E
            and then Evaluate_Rational_Point (Evaluator, 1.0) = Request.Finish.Point,
            "The continuous endpoint correction carries the adjacent E coordinate");
         T.Assert
           (not Axis_Is_Structurally_Constant (Curve, E_Axis) and then Bounds.Velocity (E_Axis) > 0.0,
            "The adjacent E correction is retained in the executed derivative bounds");
         declare
            Certified : Stereographic_Curve := Curve;
         begin
            T.Assert
              (Retain_Bernstein_Tangent_Certificate (Certified)
               and then
                 (for all Index in 0 .. Certified.Retained_Tangent_Certificate.Degree =>
                    Certified.Retained_Tangent_Certificate.Axis_Numerators (E_Axis) (Index).Lower = 0.0
                    and then Certified.Retained_Tangent_Certificate.Axis_Numerators (E_Axis) (Index).Upper = 0.0),
               "The retained rational E tangent is zero before endpoint correction");
         end;
         Assert_Bernstein_Derivative_Bounds (Curve, 0.20, 0.80, "Endpoint-correction-only Bernstein range", T);
         T.Assert
           (Axis_Is_Structurally_Constant (Curve, Z_Axis)
            and then Bounds.Velocity (Z_Axis) = 0.0
            and then Bounds.Acceleration (Z_Axis) = 0.0 / mm
            and then Bounds.Jerk (Z_Axis) = 0.0 / mm**2
            and then Bounds.Snap (Z_Axis) = 0.0 / mm**3
            and then Bounds.Crackle (Z_Axis) = 0.0 / mm**4,
            "The untouched Z axis retains exact-zero executed derivative bounds");
      end;
   end Test_Planar_Roundoff_Canonicalization;

   procedure Test_Non_Chord_Flat_Tangents (T : in out Trendy_Test.Operation'Class) is
      Request : constant Blend_Request :=
        Make_Request
          (Start                  => Origin,
           Finish                 => Make_Point (10.0 * mm, 1.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => X_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 20.0 * mm,
           Bulge                  => Always);
      Result  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;
      T.Assert
        (Result.Kind = Blend_Success, "Equal flat non-chord tangents use generic closure: " & Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      Assert_Point_Close
        (Point_At_Parameter (Result.Curve, 0.0), Request.Start.Point, 0.0 * mm, "Non-chord flat start", T);
      Assert_Point_Close
        (Point_At_Parameter (Result.Curve, 1.0), Request.Finish.Point, 0.0 * mm, "Non-chord flat finish", T);
      T.Assert
        (Arc_Length (Result.Curve) > abs (Request.Finish.Point - Request.Start.Point),
         "Non-chord flat curve is not replaced by a straight shortcut");
      T.Assert
        (not Axis_Is_Structurally_Constant (Result.Curve, Y_Axis), "Generic closure changes the transverse axis");
   end Test_Non_Chord_Flat_Tangents;

   procedure Test_Bulge_Policies (T : in out Trendy_Test.Operation'Class) is
      Radius    : constant Length := 10.0 * mm;
      Turn_Rate : constant Curvature := 1.0 / Radius;
      Away      : Blend_Request := Quarter_Turn_Request;
      Spatial   : Blend_Request := Quarter_Turn_Request;
      Line_Line : Blend_Request := Quarter_Turn_Request;

      function Ideal_Tangent (Curve : Stereographic_Curve; U : Dimensionless) return Position_Scale
      is (Tangent_At (Curve.Frame, Curve.Coefficients, Dimensionless (Curve.Warp_Factor), U));

      function Stays_In_Quarter_Cone (Curve : Stereographic_Curve) return Boolean;
      --  The endpoint tangents are X and Y, so the in-plane cone is X ≥ 0, Y ≥ 0. Normal travel is unrestricted.

      function Stays_In_Quarter_Cone (Curve : Stereographic_Curve) return Boolean is
      begin
         for Sample in 0 .. 256 loop
            declare
               Tangent : constant Position_Scale := Ideal_Tangent (Curve, Dimensionless (Sample) / 256.0);
            begin
               if Tangent (X_Axis) < -1.0E-12 or else Tangent (Y_Axis) < -1.0E-12 then
                  return False;
               end if;
            end;
         end loop;
         return True;
      end Stays_In_Quarter_Cone;
   begin
      T.Register;

      --  The quarter turn is to the left, but an incoming clockwise arc first turns the tangent to the right, out of
      --  the endpoint cone. No curve can stay inside it.
      Away.Start.Jet.Tangent_Derivative_1 := [Y_Axis => -Turn_Rate, others => 0.0 / mm];
      Away.Start.Jet.Tangent_Derivative_2 := [X_Axis => -(Turn_Rate**2), others => 0.0 / mm**2];
      Away.Start.Jet.Tangent_Derivative_3 := [Y_Axis => Turn_Rate**3, others => 0.0 / mm**3];
      Assert_Result_Kind (Away, Blend_Closure_Failed, "Never rejects curvature leaving the endpoint cone", T);
      Away.Bulge := When_Unavoidable;
      declare
         Result : constant Blend_Result := Create_Blend (Away);
      begin
         T.Assert
           (Result.Kind = Blend_Success,
            "When_Unavoidable blends curvature leaving the endpoint cone: " & Result.Kind'Image);
         if Result.Kind = Blend_Success then
            declare
               Chord       : constant Position_Offset := Away.Finish.Point - Away.Start.Point;
               Direction   : constant Position_Scale := Chord / abs Chord;
               Progresses  : Boolean := True;
               Leaves_Cone : Boolean := False;
            begin
               for Sample in 0 .. 256 loop
                  declare
                     Tangent : constant Position_Scale := Ideal_Tangent (Result.Curve, Dimensionless (Sample) / 256.0);
                  begin
                     Progresses := Progresses and then Dot (Tangent, Direction) >= 0.0;
                     Leaves_Cone := Leaves_Cone or else Tangent (Y_Axis) < 0.0;
                  end;
               end loop;
               T.Assert (Leaves_Cone, "The incoming curvature turns the blend outside the endpoint cone");
               T.Assert (Progresses, "The bulging blend keeps non-negative progress along the chord");
            end;
         end if;
      end;

      --  Zero endpoint curvature always admits the cone, so When_Unavoidable keeps the Never curve exactly.
      Line_Line.Bulge := When_Unavoidable;
      declare
         Never_Result       : constant Blend_Result := Create_Blend (Quarter_Turn_Request);
         Unavoidable_Result : constant Blend_Result := Create_Blend (Line_Line);
      begin
         T.Assert
           (Never_Result.Kind = Blend_Success and then Unavoidable_Result.Kind = Blend_Success,
            "Both policies blend a line-line quarter turn");
         if Never_Result.Kind = Blend_Success and then Unavoidable_Result.Kind = Blend_Success then
            T.Assert
              (Never_Result.Curve.Coefficients = Unavoidable_Result.Curve.Coefficients
               and then Arc_Length (Never_Result.Curve) = Arc_Length (Unavoidable_Result.Curve),
               "When_Unavoidable keeps the no-bulge line-line curve");
            T.Assert
              (Stays_In_Quarter_Cone (Unavoidable_Result.Curve), "The line-line curve stays inside the endpoint cone");
         end if;
      end;

      --  Rising out of the endpoint-tangent plane is not a bulge: Never certifies only the in-plane turn.
      Spatial.Finish.Point (Z_Axis) := 2.0 * mm;
      declare
         Result : constant Blend_Result := Create_Blend (Spatial);
      begin
         T.Assert
           (Result.Kind = Blend_Success, "Never blends endpoints outside the tangent plane: " & Result.Kind'Image);
         if Result.Kind = Blend_Success then
            T.Assert
              (Stays_In_Quarter_Cone (Result.Curve),
               "The out-of-plane curve keeps its in-plane tangent inside the endpoint cone");
            Assert_Point_Close
              (Point_At_Parameter (Result.Curve, 1.0), Spatial.Finish.Point, 0.0 * mm, "Out-of-plane finish", T);
         end if;
      end;
   end Test_Bulge_Policies;

   procedure Test_Flat_End_Normal_Noise (T : in out Trendy_Test.Operation'Class) is
      --  Corners between a line and a Z-pitched helix which it joins tangentially, blended without bulging as the
      --  corner blender does. At the line's end the chart's first four controls share one value in every component,
      --  which in the normal components is only the roundoff of the frame construction, while the helix's end is
      --  curved, so the two ends are not both flat. Clearing that roundoff from the endpoint control alone left a
      --  first-order normal root beside the fourth-order in-plane one, and the no-bulge certificate then rejected
      --  some of these corners depending on the frame.
      Radius     : constant Length := 85.0 * mm;
      Pitch      : constant Length := 0.241 * mm;
      Sweep      : constant Dimensionless := 0.2162;
      Trim       : constant Length := 1.727 * mm;
      Speed      : constant Length := Dimensionless_Math.Sqrt (Dimensionless ((Radius**2 + Pitch**2) / mm**2)) * mm;
      Arc_Length : constant Length := 1.5 * (Trim + Speed * Sweep);

      function Helix_Point (Angle : Dimensionless) return Position
      is (Make_Point
            (Radius * Dimensionless_Math.Cos (Angle),
             Radius * Dimensionless_Math.Sin (Angle),
             Pitch * Angle,
             0.0 * mm));

      function Helix_Tangent (Angle : Dimensionless) return Position_Scale
      is ([X_Axis => Dimensionless (-Radius * Dimensionless_Math.Sin (Angle) / Speed),
           Y_Axis => Dimensionless (Radius * Dimensionless_Math.Cos (Angle) / Speed),
           Z_Axis => Dimensionless (Pitch / Speed),
           E_Axis => 0.0]);

      procedure Set_Helix_Derivatives (Jet : in out Endpoint_Tangent_Jet; Angle : Dimensionless) is
         Cos_Angle : constant Dimensionless := Dimensionless_Math.Cos (Angle);
         Sin_Angle : constant Dimensionless := Dimensionless_Math.Sin (Angle);
      begin
         --  The derivatives in arc length of the helix's unit tangent.
         Jet.Tangent_Derivative_1 :=
           [X_Axis => -Radius * Cos_Angle / Speed**2, Y_Axis => -Radius * Sin_Angle / Speed**2, others => 0.0 / mm];
         Jet.Tangent_Derivative_2 :=
           [X_Axis => Radius * Sin_Angle / Speed**3, Y_Axis => -Radius * Cos_Angle / Speed**3, others => 0.0 / mm**2];
         Jet.Tangent_Derivative_3 :=
           [X_Axis => Radius * Cos_Angle / Speed**4, Y_Axis => Radius * Sin_Angle / Speed**4, others => 0.0 / mm**3];
      end Set_Helix_Derivatives;
   begin
      T.Register;
      for Step in 0 .. 23 loop
         for Line_First in Boolean loop
            declare
               --  The angle of the join of the line and the helix.
               Join    : constant Dimensionless := 4.522 + 0.25 * Dimensionless (Step);
               Request : Blend_Request;
               Name    : constant String := "Join" & Join'Image & ", line first " & Line_First'Image;
            begin
               if Line_First then
                  Request :=
                    Make_Request
                      (Start                  => Helix_Point (Join) - Helix_Tangent (Join) * Trim,
                       Finish                 => Helix_Point (Join + Sweep),
                       Start_Tangent          => Helix_Tangent (Join),
                       Finish_Tangent         => Helix_Tangent (Join + Sweep),
                       Maximum_Position_Error => 1.0E-4 * mm,
                       Maximum_Arc_Length     => Arc_Length,
                       Bulge                  => When_Unavoidable);
                  Set_Helix_Derivatives (Request.Finish.Jet, Join + Sweep);
               else
                  Request :=
                    Make_Request
                      (Start                  => Helix_Point (Join - Sweep),
                       Finish                 => Helix_Point (Join) + Helix_Tangent (Join) * Trim,
                       Start_Tangent          => Helix_Tangent (Join - Sweep),
                       Finish_Tangent         => Helix_Tangent (Join),
                       Maximum_Position_Error => 1.0E-4 * mm,
                       Maximum_Arc_Length     => Arc_Length,
                       Bulge                  => When_Unavoidable);
                  Set_Helix_Derivatives (Request.Start.Jet, Join - Sweep);
               end if;

               declare
                  Result : constant Blend_Result := Create_Blend (Request);
               begin
                  T.Assert (Result.Kind = Blend_Success, Name & " blends: " & Result.Kind'Image);
                  if Result.Kind = Blend_Success then
                     Assert_Point_Close
                       (Point_At_Parameter (Result.Curve, 0.0), Request.Start.Point, 0.0 * mm, Name & " start", T);
                     Assert_Point_Close
                       (Point_At_Parameter (Result.Curve, 1.0), Request.Finish.Point, 0.0 * mm, Name & " finish", T);
                     --  The line's end keeps the root order of its normal components.
                     T.Assert
                       ((for all C in 2 .. 3 =>
                           (for all K in 1 .. 3 =>
                              (if Line_First
                               then Result.Curve.Coefficients (K, C) = Result.Curve.Coefficients (0, C)
                               else
                                 Result.Curve.Coefficients (Fixed_Chart_Degree - K, C)
                                 = Result.Curve.Coefficients (Fixed_Chart_Degree, C)))),
                        Name & " keeps the flat end's normal controls equal");
                  end if;
               end;
            end;
         end loop;
      end loop;
   end Test_Flat_End_Normal_Noise;

   procedure Test_Nonzero_Jets_And_Bounds (T : in out Trendy_Test.Operation'Class) is
      Request : constant Blend_Request := Circular_Quarter_Turn_Request;
      Result  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;

      T.Assert
        (Satisfies_Unit_Tangent_Identities
           (Request.Start.Jet.Tangent,
            Request.Start.Jet.Tangent_Derivative_1,
            Request.Start.Jet.Tangent_Derivative_2,
            Request.Start.Jet.Tangent_Derivative_3),
         "Circular start jet satisfies the unit-tangent identities");
      T.Assert
        (Satisfies_Unit_Tangent_Identities
           (Request.Finish.Jet.Tangent,
            Request.Finish.Jet.Tangent_Derivative_1,
            Request.Finish.Jet.Tangent_Derivative_2,
            Request.Finish.Jet.Tangent_Derivative_3),
         "Circular finish jet satisfies the unit-tangent identities");

      T.Assert (Result.Kind = Blend_Success, "Nonzero endpoint jets construct: " & Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve     : constant Stereographic_Curve := Result.Curve;
         Total     : constant Length := Arc_Length (Curve);
         Whole     : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve);
         At_Start  : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve, 0.0 * mm, 0.0 * mm);
         At_Finish : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve, Total, Total);

         function Expected_Normalized_Derivative
           (Jet : Endpoint_Tangent_Jet; Axis : Axis_Name; Order : Natural) return Dimensionless;

         function Expected_Normalized_Derivative
           (Jet : Endpoint_Tangent_Jet; Axis : Axis_Name; Order : Natural) return Dimensionless is
         begin
            case Order is
               when 0      =>
                  return Jet.Tangent (Axis);

               when 1      =>
                  return Dimensionless (Jet.Tangent_Derivative_1 (Axis) * Total);

               when 2      =>
                  return Dimensionless ((Jet.Tangent_Derivative_2 (Axis) * Total) * Total);

               when 3      =>
                  return Dimensionless (((Jet.Tangent_Derivative_3 (Axis) * Total) * Total) * Total);

               when others =>
                  raise Program_Error;
            end case;
         end Expected_Normalized_Derivative;
      begin
         T.Assert
           (Total > 15.0 * mm and then Total < 17.0 * mm,
            "Circular endpoint data produces a quarter-circle-sized length");
         Assert_Bounds_Nonnegative (Whole, "Whole curve", T);
         Assert_Bounds_Nonnegative (At_Start, "Start point", T);
         Assert_Bounds_Nonnegative (At_Finish, "Finish point", T);
         Assert_Executed_Derivative_Bounds (Curve, Whole, 0.0 * mm, Total, "Whole circular curve", T);
         Assert_Executed_Derivative_Bounds (Curve, At_Start, 0.0 * mm, 0.0 * mm, "Circular start point", T);
         Assert_Executed_Derivative_Bounds (Curve, At_Finish, Total, Total, "Circular finish point", T);

         for Order in 0 .. 3 loop
            declare
               Start_Actual    : constant Dimensionless_Axis_Vector :=
                 Executed_Tangent_Derivative (Curve.Evaluator_Data, 0.0, Majorant_Order (Order));
               Finish_Actual   : constant Dimensionless_Axis_Vector :=
                 Executed_Tangent_Derivative (Curve.Evaluator_Data, 1.0, Majorant_Order (Order));
               Start_Expected  : constant Position_Scale :=
                 [for Axis in Axis_Name => Expected_Normalized_Derivative (Request.Start.Jet, Axis, Order)];
               Finish_Expected : constant Position_Scale :=
                 [for Axis in Axis_Name => Expected_Normalized_Derivative (Request.Finish.Jet, Axis, Order)];
               Certified_Error : constant Dimensionless :=
                 Retained_Endpoint_Jet_Error_Bound (Curve, Endpoint_Tangent_Derivative_Order (Order));
            begin
               T.Assert
                 (Vector_Distance (Position_Scale (Start_Actual), Start_Expected) <= Certified_Error,
                  "Retained start jet order" & Natural'Image (Order) & " is covered by its certificate");
               T.Assert
                 (Vector_Distance (Position_Scale (Finish_Actual), Finish_Expected) <= Certified_Error,
                  "Retained finish jet order" & Natural'Image (Order) & " is covered by its certificate");
            end;
         end loop;

         for Axis in Axis_Name loop
            T.Assert
              (At_Start.Velocity (Axis) + 1.0E-10 >= abs Request.Start.Jet.Tangent (Axis),
               "Start velocity bound contains requested tangent");
            T.Assert
              (At_Start.Acceleration (Axis) + 1.0E-10 / mm >= abs Request.Start.Jet.Tangent_Derivative_1 (Axis),
               "Start acceleration bound contains requested first derivative");
            T.Assert
              (At_Start.Jerk (Axis) + 1.0E-10 / mm**2 >= abs Request.Start.Jet.Tangent_Derivative_2 (Axis),
               "Start jerk bound contains requested second derivative");
            T.Assert
              (At_Start.Snap (Axis) + 1.0E-10 / mm**3 >= abs Request.Start.Jet.Tangent_Derivative_3 (Axis),
               "Start snap bound contains requested third derivative");

            T.Assert
              (At_Finish.Velocity (Axis) + 1.0E-10 >= abs Request.Finish.Jet.Tangent (Axis),
               "Finish velocity bound contains requested tangent");
            T.Assert
              (At_Finish.Acceleration (Axis) + 1.0E-10 / mm >= abs Request.Finish.Jet.Tangent_Derivative_1 (Axis),
               "Finish acceleration bound contains requested first derivative");
            T.Assert
              (At_Finish.Jerk (Axis) + 1.0E-10 / mm**2 >= abs Request.Finish.Jet.Tangent_Derivative_2 (Axis),
               "Finish jerk bound contains requested second derivative");
            T.Assert
              (At_Finish.Snap (Axis) + 1.0E-10 / mm**3 >= abs Request.Finish.Jet.Tangent_Derivative_3 (Axis),
               "Finish snap bound contains requested third derivative");
         end loop;

         for Axis in Z_Axis .. E_Axis loop
            T.Assert (Axis_Is_Structurally_Constant (Curve, Axis), "Circular unused axis is structurally constant");
            T.Assert
              (Whole.Velocity (Axis) = 0.0
               and then Whole.Acceleration (Axis) = 0.0 / mm
               and then Whole.Jerk (Axis) = 0.0 / mm**2
               and then Whole.Snap (Axis) = 0.0 / mm**3
               and then Whole.Crackle (Axis) = 0.0 / mm**4,
               "Circular unused axis has exact zero bounds");
         end loop;
         Assert_Certificate_Covers_Dense_Samples (Curve, "Nonzero-jet quarter turn", T);
      end;
   end Test_Nonzero_Jets_And_Bounds;

   procedure Test_Saturated_Physical_Bounds (T : in out Trendy_Test.Operation'Class) is
      Result : constant Blend_Result := Create_Blend (Circular_Quarter_Turn_Request);
   begin
      T.Register;
      T.Assert (Result.Kind = Blend_Success, "Saturated-bound test curve constructs: " & Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve                                : Stereographic_Curve := Result.Curve;
         Length_Raw                           : constant Dimensionless := Dimensionless (Arc_Length (Curve) / mm);
         Half_Last                            : constant Dimensionless := Dimensionless'Last / 2.0;
         Expected                             : Dimensionless := Half_Last;
         Sentinel_Bounds, Large_Finite_Bounds : Unit_Speed_Axial_Derivative_Bounds;
      begin
         T.Assert (Length_Raw > 1.0, "Saturated-bound test uses a physical length above one");
         T.Assert (Curve.Has_Whole_Curve_Majorants, "Saturated-bound test curve stores whole-curve majorants");

         Curve.Whole_Curve_Majorants (X_Axis) (4) := Dimensionless'Last;
         Sentinel_Bounds := Bounds_On_Parameter_Range (Curve, 0.0, 1.0);
         T.Assert
           (Sentinel_Bounds.Crackle (X_Axis) = Curvature_To_4'Last,
            "An unbounded stored crackle majorant remains an unbounded physical sentinel");

         Curve.Whole_Curve_Majorants (X_Axis) (4) := Half_Last;
         Large_Finite_Bounds := Bounds_On_Parameter_Range (Curve, 0.0, 1.0);

         --  Compute 4! M / L^4 in the same overflow-safe sequence a mathematical caller can use when L > 1.
         --  Multiplying before dividing would saturate 24*M first and then divide that sentinel into a finite
         --  underbound.
         for Factor in 1 .. 4 loop
            Expected := Expected / Length_Raw;
            Expected := Expected * Dimensionless (Factor);
         end loop;
         declare
            Actual : constant Dimensionless := Dimensionless (Large_Finite_Bounds.Crackle (X_Axis) / (1.0 / mm**4));
         begin
            T.Assert
              (Large_Finite_Bounds.Crackle (X_Axis) < Curvature_To_4'Last,
               "A large finite crackle majorant remains finite after physical scaling");
            T.Assert
              (Actual >= Expected,
               "Large finite crackle scaling covers staged 24*M/L^4: actual "
               & Actual'Image
               & ", expected "
               & Expected'Image);
         end;
      end;
   end Test_Saturated_Physical_Bounds;

   procedure Test_Ranged_And_Projected_Bounds (T : in out Trendy_Test.Operation'Class) is
      Request : constant Blend_Request := Circular_Quarter_Turn_Request;
      Result  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;
      T.Assert (Result.Kind = Blend_Success, "Bounds construction succeeds: " & Result.Kind'Image);
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Curve         : constant Stereographic_Curve := Result.Curve;
         Total         : constant Length := Arc_Length (Curve);
         Whole         : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve);
         Full_Range    : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve, 0.0 * mm, Total);
         First_Half    : constant Unit_Speed_Axial_Derivative_Bounds :=
           Derivative_Bounds (Curve, 0.0 * mm, 0.5 * Total);
         Middle        : constant Unit_Speed_Axial_Derivative_Bounds :=
           Derivative_Bounds (Curve, 0.25 * Total, 0.75 * Total);
         XY            : constant Projection_Coefficients :=
           [X_Axis => 1.0 / mm, Y_Axis => 1.0 / mm, others => 0.0 / mm];
         Negative_X    : constant Projection_Coefficients := [X_Axis => -1.0 / mm, others => 0.0 / mm];
         Constant_Axes : constant Projection_Coefficients :=
           [Z_Axis => 2.0 / mm, E_Axis => -3.0 / mm, others => 0.0 / mm];
         Whole_XY      : constant Curvature := Projected_Tangent_Bound (Curve, XY);
         Start_XY      : constant Curvature := Projected_Tangent_Bound (Curve, 0.0 * mm, 0.0 * mm, XY);
         Middle_XY     : constant Curvature := Projected_Tangent_Bound (Curve, 0.25 * Total, 0.75 * Total, XY);
      begin
         T.Assert (Full_Range = Whole, "Full ranged bounds equal whole-curve bounds");
         Assert_Bounds_Nonnegative (First_Half, "First half", T);
         Assert_Bounds_Nonnegative (Middle, "Middle range", T);
         Assert_Executed_Derivative_Bounds (Curve, First_Half, 0.0 * mm, 0.5 * Total, "Circular first half", T);
         Assert_Executed_Derivative_Bounds (Curve, Middle, 0.25 * Total, 0.75 * Total, "Circular middle range", T);

         for Axis in Axis_Name loop
            T.Assert
              (First_Half.Velocity (Axis) <= Whole.Velocity (Axis) + 1.0E-10,
               "First-half velocity bound is no wider than whole");
            T.Assert
              (Middle.Velocity (Axis) <= Whole.Velocity (Axis) + 1.0E-10,
               "Middle velocity bound is no wider than whole");
            T.Assert
              (First_Half.Acceleration (Axis) <= Whole.Acceleration (Axis) * 1.000_000_001 + 1.0E-10 / mm,
               "First-half acceleration bound is no wider than whole");
            T.Assert
              (Middle.Jerk (Axis) <= Whole.Jerk (Axis) * 1.000_000_001 + 1.0E-10 / mm**2,
               "Middle jerk bound is no wider than whole");
            T.Assert
              (First_Half.Snap (Axis) <= Whole.Snap (Axis) * 1.000_000_001 + 1.0E-10 / mm**3,
               "First-half snap bound is no wider than whole");
            T.Assert
              (Middle.Crackle (Axis) <= Whole.Crackle (Axis) * 1.000_000_001 + 1.0E-10 / mm**4,
               "Middle crackle bound is no wider than whole");
         end loop;

         T.Assert (Whole_XY >= 1.0 / mm, "XY projected bound contains both endpoint tangents");
         T.Assert (Whole_XY <= 2.0 / mm, "XY projected bound remains useful");
         T.Assert
           (Start_XY >= 1.0 / mm, "Singleton start XY projection contains the endpoint tangent: " & Start_XY'Image);
         T.Assert (Start_XY <= 1.05 / mm, "Singleton start XY projection uses the requested range: " & Start_XY'Image);
         T.Assert (Middle_XY <= Whole_XY + 1.0E-10 / mm, "Ranged projection is no wider than whole");
         T.Assert
           (Projected_Tangent_Bound (Curve, Negative_X) >= 1.0 / mm,
            "Negative coefficient projection is bounded by magnitude");
         T.Assert
           (Projected_Tangent_Bound (Curve, Constant_Axes) = 0.0 / mm,
            "Projection on structurally constant axes is exactly zero");
         T.Assert
           (Projected_Tangent_Bound (Curve, [others => 0.0 / mm]) = 0.0 / mm,
            "Zero projection coefficients give an exact zero bound");
         T.Assert
           (Projected_Tangent_Bound (Curve, 0.5 * Total, 0.5 * Total, XY) > 0.0 / mm,
            "An equal-distance range denotes a point, not an empty interval");
         declare
            Fallback_Curve : Stereographic_Curve := Curve;
         begin
            --  Without the stored whole-curve majorants this range query must recompute them from the poles.
            Fallback_Curve.Has_Whole_Curve_Majorants := False;
            declare
               Start_U         : constant Dimensionless := 0.19;
               End_U           : constant Dimensionless := 0.73;
               Fallback_Bounds : constant Unit_Speed_Axial_Derivative_Bounds :=
                 Bounds_On_Parameter_Range (Fallback_Curve, Start_U, End_U);
            begin
               Assert_Executed_Derivative_Bounds
                 (Fallback_Curve, Fallback_Bounds, Start_U * Total, End_U * Total, "Recomputed pole/Taylor range", T);
            end;
         end;
      end;
   end Test_Ranged_And_Projected_Bounds;

   procedure Test_Supported_Asymmetric_Corners (T : in out Trendy_Test.Operation'Class) is
      Long_In_Request  : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-20.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Finish                 => Make_Point (0.0 * mm, 1.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 21.0 * mm);
      Long_Out_Request : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-1.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Finish                 => Make_Point (0.0 * mm, 20.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 21.0 * mm);

      function Mirror (Point : Position) return Position
      is ([X_Axis => -Point (Y_Axis), Y_Axis => -Point (X_Axis), Z_Axis => Point (Z_Axis), E_Axis => Point (E_Axis)]);

      procedure Assert_Corner_Like (Curve : Stereographic_Curve; Request : Blend_Request; Name : String) is
         Evaluator          : constant Stereographic_Curve_Evaluator := To_Evaluator (Curve);
         Total              : constant Length := Arc_Length (Curve);
         Previous           : Position := Request.Start.Point;
         Geometry_Tolerance : constant Length := Request.Maximum_Position_Error + 1.0E-6 * mm;
      begin
         Assert_Point_Close
           (Point_At_Distance (Curve, 0.0 * mm), Request.Start.Point, 0.0 * mm, Name & " exact start", T);
         Assert_Point_Close
           (Point_At_Distance (Evaluator, Total), Request.Finish.Point, 0.0 * mm, Name & " exact finish", T);

         for Sample in 0 .. 128 loop
            declare
               Parameter : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 128.0);
               Point     : constant Position := Point_At_Parameter (Curve, Parameter);
            begin
               T.Assert (Point = Point_At_Parameter (Evaluator, Parameter), Name & " retained evaluator is identical");
               T.Assert
                 (Point (X_Axis) >= Request.Start.Point (X_Axis) - Geometry_Tolerance
                  and then Point (X_Axis) <= Request.Finish.Point (X_Axis) + Geometry_Tolerance
                  and then Point (Y_Axis) >= Request.Start.Point (Y_Axis) - Geometry_Tolerance
                  and then Point (Y_Axis) <= Request.Finish.Point (Y_Axis) + Geometry_Tolerance,
                  Name & " stays inside the replaced corner rectangle");
               T.Assert
                 (Point (X_Axis) >= Previous (X_Axis) - Geometry_Tolerance
                  and then Point (Y_Axis) >= Previous (Y_Axis) - Geometry_Tolerance,
                  Name & " makes nonnegative axial progress");
               Previous := Point;
            end;
         end loop;

         T.Assert
           (Axis_Is_Structurally_Constant (Curve, Z_Axis) and then Axis_Is_Structurally_Constant (Curve, E_Axis),
            Name & " preserves unused axes");
      end Assert_Corner_Like;

      procedure Assert_Failed_Warp_Seed_Is_Not_Retried
        (Request : Blend_Request; Successful_Curve : Stereographic_Curve)
      is
         Chord                                  : constant Position_Offset :=
           Request.Finish.Point - Request.Start.Point;
         Chord_Length                           : constant Length := abs Chord;
         Chord_Direction                        : constant Position_Scale := Chord / Chord_Length;
         Start_Jet, Finish_Jet                  : Scaled_Tangent_Jet;
         Candidate_Vector                       : Position_Scale;
         Candidate_Norm                         : Dimensionless;
         Frame                                  : Frame_Vector_Array;
         Start_Chart, Finish_Chart              : Chart_Jet_Array;
         Norm_OK, Frame_OK, Start_OK, Finish_OK : Boolean;
      begin
         Start_OK := Canonicalize_And_Validate_Jet (Request.Start.Jet, Chord_Length, Start_Jet);
         Finish_OK := Canonicalize_And_Validate_Jet (Request.Finish.Jet, Chord_Length, Finish_Jet);
         T.Assert (Start_OK and then Finish_OK, "No-retry test canonicalizes the endpoint jets");
         if not Start_OK or else not Finish_OK then
            return;
         end if;

         Candidate_Vector := Start_Jet (0) + Finish_Jet (0);
         Candidate_Norm := Safe_Norm (Candidate_Vector, Norm_OK);
         T.Assert (Norm_OK and then Candidate_Norm > 0.0, "No-retry test forms the first frame direction");
         if not Norm_OK or else Candidate_Norm <= 0.0 then
            return;
         end if;

         Frame_OK :=
           Complete_Frame (Candidate_Vector / Candidate_Norm, Start_Jet (0), Finish_Jet (0), Chord_Direction, Frame);
         if Frame_OK then
            Start_OK := Chart_From_Canonical_Jet (Frame, Start_Jet, Start_Chart);
            Finish_OK := Chart_From_Canonical_Jet (Frame, Finish_Jet, Finish_Chart);
         end if;
         T.Assert (Frame_OK and then Start_OK and then Finish_OK, "No-retry test constructs the first chart frame");
         if not Frame_OK or else not Start_OK or else not Finish_OK then
            return;
         end if;

         declare
            Unseeded      : constant Candidate_Result :=
              Build_Candidate
                (Request,
                 Chord_Length,
                 Chord_Direction,
                 Frame,
                 Start_Chart,
                 Finish_Chart,
                 Successful_Curve.Warp_Factor,
                 (others => <>));
            Bad_Seed      : constant Closure_Seed :=
              (Valid => True, Lambda => Request.Maximum_Arc_Length / Chord_Length, C0 => [others => 1.0E30]);
            From_Bad_Seed : constant Candidate_Result :=
              Build_Candidate
                (Request,
                 Chord_Length,
                 Chord_Direction,
                 Frame,
                 Start_Chart,
                 Finish_Chart,
                 Successful_Curve.Warp_Factor,
                 Bad_Seed);
         begin
            T.Assert
              (Unseeded.Status = Candidate_Success, "The first asymmetric frame has an ordinary closure solution");
            T.Assert
              (From_Bad_Seed.Status /= Candidate_Success,
               "A failed Mobius proposal is not retried from an unseeded start");
         end;
      end Assert_Failed_Warp_Seed_Is_Not_Retried;

      procedure Assert_Extreme_Corner
        (Angle_Degrees : Dimensionless; Outgoing_Over_Incoming : Dimensionless; Name : String)
      is
         Turn           : constant Dimensionless := Angle_Degrees * Dimensionless (Ada.Numerics.Pi) / 180.0;
         Finish_Tangent : constant Position_Scale :=
           [X_Axis => Dimensionless_Math.Cos (Turn), Y_Axis => Dimensionless_Math.Sin (Turn), others => 0.0];
         Request        : constant Blend_Request :=
           Make_Request
             (Start                  => Make_Point (-1.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
              Finish                 =>
                Make_Point
                  (Outgoing_Over_Incoming * Dimensionless_Math.Cos (Turn) * mm,
                   Outgoing_Over_Incoming * Dimensionless_Math.Sin (Turn) * mm,
                   0.0 * mm,
                   0.0 * mm),
              Start_Tangent          => X_Unit,
              Finish_Tangent         => Finish_Tangent,
              Maximum_Position_Error => 1.0E-3 * mm,
              Maximum_Arc_Length     => (1.0 + Outgoing_Over_Incoming) * mm);
         Result         : constant Blend_Result := Create_Blend (Request);
      begin
         T.Assert (Result.Kind = Blend_Success, Name & " construction: " & Result.Kind'Image);
         if Result.Kind /= Blend_Success then
            return;
         end if;

         declare
            Endpoint_Dot     : constant Dimensionless := Dot (X_Unit, Finish_Tangent);
            Dual_Denominator : constant Dimensionless := 1.0 - Endpoint_Dot * Endpoint_Dot;
            Start_Dual       : constant Position_Scale := (X_Unit - Finish_Tangent * Endpoint_Dot) / Dual_Denominator;
            Finish_Dual      : constant Position_Scale := (Finish_Tangent - X_Unit * Endpoint_Dot) / Dual_Denominator;
         begin
            for Sample in 0 .. 256 loop
               declare
                  Parameter : constant Dimensionless := Dimensionless (Sample) / 256.0;
                  Tangent   : constant Position_Scale :=
                    Tangent_At (Result.Curve.Frame, Result.Curve.Coefficients, Result.Curve.Warp_Factor, Parameter);
               begin
                  T.Assert (Dot (Tangent, Start_Dual) >= -1.0E-10, Name & " stays inside the incoming tangent cone");
                  T.Assert (Dot (Tangent, Finish_Dual) >= -1.0E-10, Name & " stays inside the outgoing tangent cone");
               end;
            end loop;
         end;
         Assert_Certificate_Covers_Dense_Samples (Result.Curve, Name, T);
      end Assert_Extreme_Corner;

      Long_In  : constant Blend_Result := Create_Blend (Long_In_Request);
      Long_Out : constant Blend_Result := Create_Blend (Long_Out_Request);
   begin
      T.Register;
      T.Assert (Long_In.Kind = Blend_Success, "Supported 20:1 corner constructs: " & Long_In.Kind'Image);
      T.Assert (Long_Out.Kind = Blend_Success, "Supported 1:20 corner constructs: " & Long_Out.Kind'Image);
      if Long_In.Kind /= Blend_Success or else Long_Out.Kind /= Blend_Success then
         return;
      end if;

      T.Assert (Long_In.Curve.Warp_Factor < 0.1, "20:1 construction retains a strongly asymmetric Mobius warp");
      T.Assert (Long_Out.Curve.Warp_Factor > 10.0, "1:20 construction retains the reciprocal Mobius warp");
      T.Assert
        (abs (Long_In.Curve.Warp_Factor * Long_Out.Curve.Warp_Factor - 1.0) <= 1.0E-8,
         "Mirrored asymmetric warps are reciprocal");
      Assert_Failed_Warp_Seed_Is_Not_Retried (Long_In_Request, Long_In.Curve);

      Assert_Length_Close
        (Arc_Length (Long_In.Curve), Arc_Length (Long_Out.Curve), 1.0E-9 * mm, "Mirrored asymmetric arc lengths", T);
      Assert_Corner_Like (Long_In.Curve, Long_In_Request, "20:1 corner");
      Assert_Corner_Like (Long_Out.Curve, Long_Out_Request, "1:20 corner");
      Assert_Certificate_Covers_Dense_Samples (Long_In.Curve, "20:1 corner", T);
      Assert_Certificate_Covers_Dense_Samples (Long_Out.Curve, "1:20 corner", T);
      Assert_Bernstein_Derivative_Bounds (Long_In.Curve, 0.70, 0.98, "20:1 warped-edge Bernstein range", T);
      Assert_Bernstein_Derivative_Bounds (Long_Out.Curve, 0.02, 0.30, "1:20 warped-edge Bernstein range", T);

      for Sample in 0 .. 128 loop
         declare
            Parameter      : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 128.0);
            Long_In_Point  : constant Position :=
              Point_At_Parameter (Long_In.Curve, Curve_Parameter (1.0 - Parameter));
            Long_Out_Point : constant Position := Point_At_Parameter (Long_Out.Curve, Parameter);
         begin
            Assert_Point_Close
              (Long_Out_Point, Mirror (Long_In_Point), 2.1E-3 * mm, "20:1 and 1:20 geometry mirrors", T);
         end;
      end loop;

      Assert_Extreme_Corner (120.0, 20.0, "120 degree 20:1 corner");
      Assert_Extreme_Corner (165.0, 1.0, "165 degree symmetric corner");
      Assert_Extreme_Corner (175.0, 20.0, "175 degree 20:1 corner");
      Assert_Extreme_Corner (175.0, 0.05, "175 degree 1:20 corner");
   end Test_Supported_Asymmetric_Corners;

   function Line_Corner_Request
     (Angle_Degrees, Outgoing_Over_Incoming, Heading_Degrees : Dimensionless) return Blend_Request;
   --  A planar line corner turning by Angle_Degrees whose incoming leg points along Heading_Degrees from +X.
   --  The incoming trim is one millimetre.

   function Line_Corner_Request
     (Angle_Degrees, Outgoing_Over_Incoming, Heading_Degrees : Dimensionless) return Blend_Request
   is
      Radians        : constant Dimensionless := Dimensionless (Ada.Numerics.Pi) / 180.0;
      Heading        : constant Dimensionless := Heading_Degrees * Radians;
      Turn           : constant Dimensionless := (Heading_Degrees + Angle_Degrees) * Radians;
      Start_Tangent  : constant Position_Scale :=
        [X_Axis => Dimensionless_Math.Cos (Heading), Y_Axis => Dimensionless_Math.Sin (Heading), others => 0.0];
      Finish_Tangent : constant Position_Scale :=
        [X_Axis => Dimensionless_Math.Cos (Turn), Y_Axis => Dimensionless_Math.Sin (Turn), others => 0.0];
   begin
      return
        Make_Request
          (Start                  =>
             Make_Point (-Start_Tangent (X_Axis) * mm, -Start_Tangent (Y_Axis) * mm, 0.0 * mm, 0.0 * mm),
           Finish                 =>
             Make_Point
               (Outgoing_Over_Incoming * Finish_Tangent (X_Axis) * mm,
                Outgoing_Over_Incoming * Finish_Tangent (Y_Axis) * mm,
                0.0 * mm,
                0.0 * mm),
           Start_Tangent          => Start_Tangent,
           Finish_Tangent         => Finish_Tangent,
           Maximum_Position_Error => 1.0E-4 * mm,
           Maximum_Arc_Length     => (1.0 + Outgoing_Over_Incoming) * mm);
   end Line_Corner_Request;

   procedure Test_Sampled_Tangent_Certificate (T : in out Trendy_Test.Operation'Class) is
      function Start_Denominator (Curve : Stereographic_Curve) return Dimensionless;

      function Observed_Tangent_Error
        (Curve : Stereographic_Curve; Cache : Rational_Antiderivative) return Dimensionless;
      --  The largest sampled Euclidean distance between the ideal tangent and Cache's rational tangent.

      procedure Assert_Sound (Curve : Stereographic_Curve; Cache : Rational_Antiderivative; Name : String);
      --  Whenever the sampled proof certifies Cache, its bound must cover every observed difference.

      procedure Assert_Curve (Request : Blend_Request; Name : String);

      function Start_Denominator (Curve : Stereographic_Curve) return Dimensionless is
         Result : Dimensionless := 1.0;
      begin
         for Component in Chart_Component_Index loop
            Result := Result + Curve.Coefficients (0, Component)**2;
         end loop;
         return Result;
      end Start_Denominator;

      function Observed_Tangent_Error
        (Curve : Stereographic_Curve; Cache : Rational_Antiderivative) return Dimensionless
      is
         Result : Dimensionless := 0.0;
      begin
         for Sample in 0 .. 4_096 loop
            declare
               U : constant Dimensionless := Dimensionless (Sample) / 4_096.0;
            begin
               Result :=
                 Dimensionless'Max
                   (Result,
                    Vector_Distance
                      (Tangent_At (Curve.Frame, Curve.Coefficients, Curve.Warp_Factor, U), Cached_Tangent (Cache, U)));
            end;
         end loop;
         return Result;
      end Observed_Tangent_Error;

      procedure Assert_Sound (Curve : Stereographic_Curve; Cache : Rational_Antiderivative; Name : String) is
         Evidence    : Stereographic_Kernel.Certified_Evaluator.Certificate;
         Certificate : constant Tangent_Certificate_Result :=
           Sampled_Realtime_Tangent_Error (Curve, Cache, Start_Denominator (Curve), Evidence);
         Observed    : constant Dimensionless := Observed_Tangent_Error (Curve, Cache);
      begin
         if Certificate.Status = Tangent_Was_Certified then
            T.Assert
              (Certificate.Error_Bound + 1.0E-13 >= Observed,
               Name
               & " sampled bound covers the observed tangent error: bound "
               & Certificate.Error_Bound'Image
               & ", observed "
               & Observed'Image);
            T.Assert
              (Certificate.Error_Bound <= 64.0 * Observed + 1.0E-9,
               Name
               & " sampled bound is not needlessly loose: bound "
               & Certificate.Error_Bound'Image
               & ", observed "
               & Observed'Image);
         end if;
      end Assert_Sound;

      procedure Assert_Curve (Request : Blend_Request; Name : String) is
         Result : constant Blend_Result := Create_Blend (Request);
      begin
         T.Assert (Result.Kind = Blend_Success, Name & " constructs: " & Result.Kind'Image);
         if Result.Kind /= Blend_Success then
            return;
         end if;
         declare
            Curve       : Stereographic_Curve renames Result.Curve;
            Cache       : Rational_Antiderivative renames Curve.Evaluator_Data.Antiderivative_Cache;
            Evidence    : Stereographic_Kernel.Certified_Evaluator.Certificate;
            Certificate : constant Tangent_Certificate_Result :=
              Sampled_Realtime_Tangent_Error (Curve, Cache, Start_Denominator (Curve), Evidence);
            Reference   : Stereographic_Curve := Curve;
         begin
            T.Assert (Certified_From_Samples (Curve), Name & " construction used the sampled certificate alone");
            T.Assert (Certificate.Status = Tangent_Was_Certified, Name & " is certified from samples");
            if Certificate.Status /= Tangent_Was_Certified then
               return;
            end if;
            T.Assert
              (Certificate.Error_Bound <= 1.0E-9,
               Name & " sampled tangent error is near roundoff: " & Certificate.Error_Bound'Image);
            T.Assert
              (Curve.Certified_Tangent_Error > 0.0 and then Curve.Certified_Tangent_Error <= 1.0E-9,
               Name & " stores a sampled tangent error bound: " & Curve.Certified_Tangent_Error'Image);
            T.Assert
              (Retain_Bernstein_Tangent_Certificate (Reference),
               Name & " is also certified by the Bernstein reconstruction");
            Assert_Sound (Curve, Cache, Name);

            if Cache.Pair_Count > 0 then
               --  Corrupt the cache in each way a wrong evaluator could differ from the ideal tangent. The proof
               --  must either fail or report a bound which still covers the now much larger difference.
               declare
                  Real_Slot      : constant Rational_Degree_Slot := Complex_Pair_Real_Slot (Cache, 1);
                  Imaginary_Slot : constant Rational_Degree_Slot := Complex_Pair_Imaginary_Slot (Cache, 1);
                  Wrong_Residue  : Rational_Antiderivative := Cache;
                  Wrong_Pole     : Rational_Antiderivative := Cache;
                  Wrong_Height   : Rational_Antiderivative := Cache;
                  Wrong_Constant : Rational_Antiderivative := Cache;
               begin
                  Wrong_Residue.Pole_Slots (Real_Slot).Residue_Component (X_Axis) :=
                    @ + 1.0E-6 * (1.0 + abs Cache.Pole_Slots (Real_Slot).Residue_Component (X_Axis));
                  Wrong_Pole.Pole_Slots (Real_Slot).Pole_Component := @ + 1.0E-7;
                  Wrong_Height.Pole_Slots (Imaginary_Slot).Pole_Component := @ * (1.0 + 1.0E-6);
                  Wrong_Constant.Constant_Tangent (Y_Axis) := @ + 1.0E-5;
                  Assert_Sound (Curve, Wrong_Residue, Name & " with a wrong residue");
                  Assert_Sound (Curve, Wrong_Pole, Name & " with a displaced pole");
                  Assert_Sound (Curve, Wrong_Height, Name & " with a rescaled pole");
                  Assert_Sound (Curve, Wrong_Constant, Name & " with a wrong constant tangent");
                  T.Assert
                    (Observed_Tangent_Error (Curve, Wrong_Constant) >= 0.9E-5,
                     Name & " corrupted cache really differs from the ideal tangent");
               end;
            end if;
         end;
      end Assert_Curve;

      Largest_Lebesgue : Dimensionless := 0.0;
   begin
      T.Register;

      --  The proof multiplies nodal maxima by an upper bound on the nodes' Lebesgue constant. Check that bound
      --  against the Lebesgue function of the nodes which are actually used.
      for Sample in 0 .. 4_000 loop
         declare
            X     : constant Dimensionless := Dimensionless (Sample) / 4_000.0;
            Total : Dimensionless := 0.0;
         begin
            for I in Tangent_Sample_Index loop
               declare
                  Cardinal : Dimensionless := 1.0;
               begin
                  for J in Tangent_Sample_Index loop
                     if J /= I then
                        Cardinal :=
                          Cardinal
                          * (X - Tangent_Sample_Node (J))
                          / (Tangent_Sample_Node (I) - Tangent_Sample_Node (J));
                     end if;
                  end loop;
                  Total := Total + abs Cardinal;
               end;
            end loop;
            Largest_Lebesgue := Dimensionless'Max (Largest_Lebesgue, Total);
         end;
      end loop;
      T.Assert
        (Largest_Lebesgue > 3.18 and then Largest_Lebesgue < 3.20,
         "Sample nodes have the Chebyshev Lebesgue constant: " & Largest_Lebesgue'Image);
      T.Assert
        (Largest_Lebesgue * 1.05 <= Tangent_Sample_Lebesgue_Bound,
         "The Lebesgue bound used by the proof has margin over the sampled maximum");
      for I in Tangent_Sample_Index loop
         T.Assert
           (Tangent_Sample_Node (I) > 0.0
            and then Tangent_Sample_Node (I) < 1.0
            and then (I = Tangent_Sample_Index'First or else Tangent_Sample_Node (I) > Tangent_Sample_Node (I - 1)),
            "Sample nodes are distinct interior points");
      end loop;

      Assert_Curve (Quarter_Turn_Request, "Quarter turn");
      Assert_Curve (Circular_Quarter_Turn_Request, "Circular quarter turn");
      Assert_Curve (Line_Corner_Request (2.0, 1.0, 0.0), "Shallow corner");
      Assert_Curve (Line_Corner_Request (150.0, 1.0, 20.0), "Sharp corner");
      Assert_Curve (Line_Corner_Request (75.0, 3.0, -35.0), "Asymmetric corner");
      Assert_Curve (Line_Corner_Request (120.0, 20.0, 0.0), "Strongly warped corner");
      Assert_Curve (Line_Corner_Request (120.0, 0.05, 0.0), "Reciprocally warped corner");
   end Test_Sampled_Tangent_Certificate;

   procedure Test_Pole_Derivative_Bounds (T : in out Trendy_Test.Operation'Class) is
      procedure Assert_Corner (Angle_Degrees, Ratio, Heading_Degrees : Dimensionless; Edge_Ranges : Boolean := True);
      --  Edge_Ranges is False for a strongly warped corner. Its long leg is straight to within roundoff over a
      --  range at its end, where no method can resolve derivatives which are zero to a relative tolerance.

      procedure Assert_Corner (Angle_Degrees, Ratio, Heading_Degrees : Dimensionless; Edge_Ranges : Boolean := True) is
         Name   : constant String := "Corner" & Angle_Degrees'Image & Ratio'Image & Heading_Degrees'Image;
         Result : constant Blend_Result := Create_Blend (Line_Corner_Request (Angle_Degrees, Ratio, Heading_Degrees));
      begin
         T.Assert (Result.Kind = Blend_Success, Name & " constructs: " & Result.Kind'Image);
         if Result.Kind /= Blend_Success then
            return;
         end if;
         declare
            Curve : Stereographic_Curve renames Result.Curve;
            Total : constant Length := Arc_Length (Curve);
            Sharp : Boolean;
            Whole : constant Axis_Majorants := Pole_Taylor_Tangent_Range_Majorants (Curve, 0.0, 1.0, Sharp);
         begin
            T.Assert (Curve.Has_Whole_Curve_Majorants, Name & " stores whole-curve majorants");
            T.Assert (Sharp, Name & " whole-curve pole bounds need no Bernstein refinement");
            for Axis in Axis_Name loop
               for Order in Majorant_Order loop
                  T.Assert
                    (Whole (Axis) (Order) = Curve.Whole_Curve_Majorants (Axis) (Order),
                     Name & " stores exactly the pole-based majorants");
               end loop;
               T.Assert
                 (Whole (Axis) (0) <= 1.0 + 1.0E-9,
                  Name & " tangent component bound does not exceed a unit tangent: " & Whole (Axis) (0)'Image);
            end loop;
            Assert_Executed_Derivative_Bounds (Curve, Derivative_Bounds (Curve), 0.0 * mm, Total, Name, T);
            Assert_Executed_Derivative_Bounds
              (Curve, Bounds_On_Parameter_Range (Curve, 0.31, 0.62), 0.31 * Total, 0.62 * Total, Name & " middle", T);
            Assert_Executed_Derivative_Bounds
              (Curve,
               Bounds_On_Parameter_Range (Curve, 0.4375, 0.4375),
               0.4375 * Total,
               0.4375 * Total,
               Name & " point",
               T);
            if Edge_Ranges then
               Assert_Executed_Derivative_Bounds
                 (Curve, Bounds_On_Parameter_Range (Curve, 0.0, 0.07), 0.0 * mm, 0.07 * Total, Name & " start", T);
               Assert_Executed_Derivative_Bounds
                 (Curve, Bounds_On_Parameter_Range (Curve, 0.9, 1.0), 0.9 * Total, Total, Name & " finish", T);
            end if;
         end;
      end Assert_Corner;
   begin
      T.Register;

      --  Shallow corners make the along-track component nearly constant: its derivatives are far smaller than the
      --  sum of absolute partial-fraction terms, which is the hardest case for a pole-based remainder. Sharp and
      --  strongly warped corners instead move poles close to the curve.
      for Heading of Dimensionless_Axis_Vector'[0.0, 17.0, 45.0, -80.0] loop
         Assert_Corner (0.5, 1.0, Heading);
         Assert_Corner (3.0, 1.0, Heading);
         Assert_Corner (30.0, 1.5, Heading);
         Assert_Corner (90.0, 1.0, Heading);
         Assert_Corner (90.0, 0.4, Heading);
         Assert_Corner (150.0, 1.0, Heading);
         Assert_Corner (172.0, 2.0, Heading);
      end loop;
      Assert_Corner (120.0, 20.0, 0.0, Edge_Ranges => False);
      Assert_Corner (120.0, 0.05, 0.0, Edge_Ranges => False);
      Assert_Corner (5.0, 8.0, 0.0, Edge_Ranges => False);
   end Test_Pole_Derivative_Bounds;

   procedure Test_Conjugate_Root_Iteration (T : in out Trendy_Test.Operation'Class) is
      type Pair is record
         Real_Part, Imaginary_Part : Dimensionless;
      end record;
      type Pair_Array is array (Positive range <>) of Pair;

      function From_Pairs (Pairs : Pair_Array; Scale : Dimensionless := 1.0) return Root_Polynomial;
      --  Scale times the product of (z - π)(z - π̄) over Pairs.

      procedure Assert_Recovers (Pairs : Pair_Array; Name : String);

      function From_Pairs (Pairs : Pair_Array; Scale : Dimensionless := 1.0) return Root_Polynomial is
         Result : Root_Polynomial := [0 => Scale, others => 0.0];
         Degree : Natural := 0;
      begin
         for P of Pairs loop
            declare
               Linear        : constant Dimensionless := -2.0 * P.Real_Part;
               Constant_Term : constant Dimensionless := P.Real_Part**2 + P.Imaginary_Part**2;
               Previous      : constant Root_Polynomial := Result;
            begin
               Result := [others => 0.0];
               for Index in 0 .. Degree loop
                  Result (Index) := Result (Index) + Constant_Term * Previous (Index);
                  Result (Index + 1) := Result (Index + 1) + Linear * Previous (Index);
                  Result (Index + 2) := Result (Index + 2) + Previous (Index);
               end loop;
               Degree := Degree + 2;
            end;
         end loop;
         return Result;
      end From_Pairs;

      procedure Assert_Recovers (Pairs : Pair_Array; Name : String) is
         Real_Parts, Imaginary_Parts : Conjugate_Root_Parts;
         Found                       : constant Boolean :=
           Iterate_Conjugate_Roots (From_Pairs (Pairs, 0.75), 2 * Pairs'Length, Real_Parts, Imaginary_Parts);
         Used                        : array (Pairs'Range) of Boolean := [others => False];
      begin
         T.Assert (Found, Name & " settles");
         if not Found then
            return;
         end if;
         for K in 1 .. Pairs'Length loop
            declare
               Best          : Natural := 0;
               Best_Distance : Dimensionless := Dimensionless'Last;
            begin
               T.Assert (Imaginary_Parts (K) > 0.0, Name & " returns upper half-plane roots");
               for J in Pairs'Range loop
                  declare
                     Distance : constant Dimensionless :=
                       abs (Real_Parts (K) - Pairs (J).Real_Part)
                       + abs (Imaginary_Parts (K) - Pairs (J).Imaginary_Part);
                  begin
                     if not Used (J) and then Distance < Best_Distance then
                        Best := J;
                        Best_Distance := Distance;
                     end if;
                  end;
               end loop;
               T.Assert
                 (Best /= 0 and then Best_Distance <= 1.0E-10,
                  Name & " finds each root once:" & K'Image & Best_Distance'Image);
               if Best /= 0 then
                  Used (Best) := True;
               end if;
            end;
         end loop;
      end Assert_Recovers;

      Real_Parts, Imaginary_Parts : Conjugate_Root_Parts;
   begin
      T.Register;

      Assert_Recovers ([(0.3, 0.7)], "One pair");
      Assert_Recovers ([(0.3, 0.7), (-1.2, 0.4), (2.5, 1.1), (0.9, 2.0)], "Four pairs");
      Assert_Recovers
        ([(0.5, 0.02), (0.5, 0.05), (-0.3, 0.6), (1.4, 0.3), (0.1, 3.0), (-2.0, 1.5), (3.0, 0.8), (0.7, 1.2)],
         "Eight pairs, two near the axis");

      --  A realistic denominator 1 + Y·Y of a degree-eight chart, with every pole a root of it.
      declare
         Y      : constant array (1 .. 3, 0 .. 8) of Dimensionless :=
           [[0.1, -0.4, 0.9, 0.2, -1.3, 0.6, 0.05, -0.2, 0.3],
            [-0.7, 0.3, 0.1, 0.8, 0.2, -0.5, 0.9, 0.4, -0.1],
            [0.2, 0.2, -0.6, 0.0, 0.5, 0.3, -0.8, 0.1, 0.6]];
         Square : Root_Polynomial := [0 => 1.0, others => 0.0];
      begin
         for C in 1 .. 3 loop
            for Left in 0 .. 8 loop
               for Right in 0 .. 8 loop
                  Square (Left + Right) := Square (Left + Right) + Y (C, Left) * Y (C, Right);
               end loop;
            end loop;
         end loop;
         T.Assert
           (Iterate_Conjugate_Roots (Square, 16, Real_Parts, Imaginary_Parts),
            "A chart denominator settles by iteration");
         for K in Conjugate_Root_Index loop
            declare
               Z_Re : constant Dimensionless := Real_Parts (K);
               Z_Im : constant Dimensionless := Imaginary_Parts (K);
               P_Re : Dimensionless := Square (16);
               P_Im : Dimensionless := 0.0;
               Size : Dimensionless := abs Square (16);
               Next : Dimensionless;
            begin
               for Index in reverse 0 .. 15 loop
                  Next := P_Re * Z_Re - P_Im * Z_Im + Square (Index);
                  P_Im := P_Re * Z_Im + P_Im * Z_Re;
                  P_Re := Next;
                  Size := Size * Dimensionless_Math.Sqrt (Z_Re**2 + Z_Im**2) + abs Square (Index);
               end loop;
               T.Assert
                 (abs P_Re + abs P_Im <= 1.0E-12 * Size,
                  "Each iterated chart root is a root:" & K'Image);
            end;
         end loop;
      end;

      T.Assert
        (not Iterate_Conjugate_Roots ([0 => -6.0, 1 => 11.0, 2 => -6.0, 3 => 1.0, others => 0.0], 3, Real_Parts,
                                      Imaginary_Parts),
         "An odd degree is left to the eigenvalue solve");
      T.Assert
        (not Iterate_Conjugate_Roots
               ([0 => 24.0, 1 => -50.0, 2 => 35.0, 3 => -10.0, 4 => 1.0, others => 0.0], 4, Real_Parts,
                Imaginary_Parts),
         "Real roots are left to the eigenvalue solve");
      T.Assert
        (not Iterate_Conjugate_Roots (From_Pairs ([(0.3, 1.0E-12)]), 2, Real_Parts, Imaginary_Parts),
         "A pair on the real axis is left to the eigenvalue solve");
      T.Assert
        (not Iterate_Conjugate_Roots (From_Pairs ([(0.3, 0.7)], 1.0E101), 2, Real_Parts, Imaginary_Parts),
         "Coefficients beyond the overflow limit are left to the eigenvalue solve");
      T.Assert
        (not Iterate_Conjugate_Roots ([0 => 1.0, 1 => 2.0, others => 0.0], 2, Real_Parts, Imaginary_Parts),
         "A vanishing leading coefficient is left to the eigenvalue solve");
   end Test_Conjugate_Root_Iteration;

   procedure Test_Pair_Primitive_Fast_Paths (T : in out Trendy_Test.Operation'Class) is
      --  Compare both pair primitives with their defining formulas, evaluated directly: the logarithm of the ratio
      --  of the squared distances, and the difference of the arguments of U - p and of -p.
      Tolerance : constant Dimensionless := 256.0 * Dimensionless'Model_Epsilon;
      Checked   : Natural := 0;
   begin
      T.Register;

      for A of Dimensionless_Axis_Vector'[-3.0, -0.2, 0.5, 1.7] loop
         for B of Dimensionless_Axis_Vector'[1.0E-3, 0.3, 2.0, 50.0] loop
            for U of Dimensionless_Axis_Vector'[0.01, 0.37, 0.5, 1.0] loop
               declare
                  Fast_Log     : constant Dimensionless := Stable_Complex_Log_Ratio (A, B, U);
                  Direct_Log   : constant Dimensionless :=
                    Dimensionless_Math.Log (((U - A) * (U - A) + B * B) / (A * A + B * B));
                  Fast_Angle   : constant Dimensionless := Stable_Complex_Angle_Delta (A, B, U);
                  Direct_Angle : constant Dimensionless :=
                    Dimensionless_Math.Arctan (-B, U - A) - Dimensionless_Math.Arctan (-B, -A);
                  Change       : constant Dimensionless := U * (U - 2.0 * A) / (A * A + B * B);
               begin
                  --  Beside one the direct ratio of the sums of squares is the less accurate of the two, so only
                  --  compare the logarithms where the ratio is away from one.
                  if abs Change > 0.2 then
                     Checked := Checked + 1;
                     T.Assert
                       (abs (Fast_Log - Direct_Log) <= Tolerance * abs Direct_Log,
                        "Log ratio:" & A'Image & B'Image & U'Image & Fast_Log'Image & Direct_Log'Image);
                  end if;
                  --  The angle swept from -p to U - p is the direct difference up to a whole turn, and its magnitude
                  --  is below half a turn because the pole is above the real axis.
                  T.Assert
                    (abs (Fast_Angle - Direct_Angle) <= 16.0 * Tolerance
                     or else abs (abs (Fast_Angle - Direct_Angle) - 2.0 * Ada.Numerics.Pi) <= 16.0 * Tolerance,
                     "Angle:" & A'Image & B'Image & U'Image & Fast_Angle'Image & Direct_Angle'Image);
               end;
            end loop;
         end loop;
      end loop;
      T.Assert (Checked >= 24, "The log ratio comparison covers many inputs:" & Checked'Image);
   end Test_Pair_Primitive_Fast_Paths;

   procedure Test_Geometry_Zero_And_Degenerate_References (T : in out Trendy_Test.Operation'Class) is
      Curve_Point                   : constant Position := Make_Point (2.0 * mm, 2.0 * mm, 0.0 * mm, 0.0 * mm);
      Curve                         : constant Stereographic_Curve := Zero_Blend (Curve_Point);
      Query_Point                   : constant Position := Make_Point (5.0 * mm, 6.0 * mm, 12.0 * mm, 0.0 * mm);
      Line_Start                    : constant Position := Origin;
      Line_Corner                   : constant Position := Make_Point (1.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm);
      Line_Finish                   : constant Position := Make_Point (1.0 * mm, 1.0 * mm, 0.0 * mm, 0.0 * mm);
      Default_Interval              : Geometry.Distance_Interval;
      Point_Distance                : constant Geometry.Distance_Interval :=
        Geometry.Minimum_Distance_To_Point (Curve, Query_Point, 1.0E-6 * mm);
      Line_Deviation                : constant Geometry.Distance_Interval :=
        Geometry.Maximum_Deviation_From_Line_Corner (Curve, Line_Start, Line_Corner, Line_Finish, 1.0E-6 * mm);
      Degenerate_Deviation          : constant Geometry.Distance_Interval :=
        Geometry.Maximum_Deviation_From_Line_Corner (Curve, Origin, Origin, Origin, 1.0E-6 * mm);
      Coincident_Distance           : constant Geometry.Distance_Interval :=
        Geometry.Minimum_Distance_To_Point (Curve, Curve_Point, 1.0E-6 * mm);
      Expected_Point_Distance       : constant Length := 13.0 * mm;
      Expected_Line_Deviation       : constant Length := Dimensionless_Math.Sqrt (2.0) * mm;
      Expected_Degenerate_Deviation : constant Length := Dimensionless_Math.Sqrt (8.0) * mm;
   begin
      T.Register;

      T.Assert
        (Default_Interval.Lower = 0.0 * mm and then Default_Interval.Upper = Length'Last,
         "The default geometry interval cannot accidentally certify a limit");

      T.Assert
        (Point_Distance.Lower <= Expected_Point_Distance and then Point_Distance.Upper >= Expected_Point_Distance,
         "Zero-curve point distance encloses the exact four-axis norm");
      T.Assert
        (Line_Deviation.Lower <= Expected_Line_Deviation and then Line_Deviation.Upper >= Expected_Line_Deviation,
         "Line-corner distance uses finite segments rather than infinite lines");
      T.Assert
        (Degenerate_Deviation.Lower <= Expected_Degenerate_Deviation
         and then Degenerate_Deviation.Upper >= Expected_Degenerate_Deviation,
         "Degenerate line-corner segments reduce to a point");
      T.Assert
        (Coincident_Distance.Lower = 0.0 * mm and then Coincident_Distance.Upper <= Point_Tolerance,
         "A zero curve tightly encloses zero distance to its stored point: "
         & Coincident_Distance.Lower'Image
         & " .. "
         & Coincident_Distance.Upper'Image);
   end Test_Geometry_Zero_And_Degenerate_References;

   procedure Test_Geometry_Straight_And_Quarter_Turn (T : in out Trendy_Test.Operation'Class) is
      Straight_Start  : constant Position := Origin;
      Straight_Corner : constant Position := Make_Point (5.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm);
      Straight_Finish : constant Position := Make_Point (10.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm);
      Off_Line        : constant Position := Make_Point (5.0 * mm, 2.0 * mm, 0.0 * mm, 0.0 * mm);
      Straight_Result : constant Blend_Result :=
        Create_Blend
          (Make_Request
             (Start                  => Straight_Start,
              Finish                 => Straight_Finish,
              Start_Tangent          => X_Unit,
              Finish_Tangent         => X_Unit,
              Maximum_Position_Error => 1.0E-7 * mm,
              Maximum_Arc_Length     => 20.0 * mm));
      Turn_Request    : constant Blend_Request := Quarter_Turn_Request;
      Turn_Result     : constant Blend_Result := Create_Blend (Turn_Request);
   begin
      T.Register;
      T.Assert (Straight_Result.Kind = Blend_Success, "Straight geometry construction succeeds");
      T.Assert (Turn_Result.Kind = Blend_Success, "Quarter-turn geometry construction succeeds");
      if Straight_Result.Kind /= Blend_Success or else Turn_Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Straight_Deviation : constant Geometry.Distance_Interval :=
           Geometry.Maximum_Deviation_From_Line_Corner
             (Straight_Result.Curve, Straight_Start, Straight_Corner, Straight_Finish, 1.0E-6 * mm);
         Straight_Distance  : constant Geometry.Distance_Interval :=
           Geometry.Minimum_Distance_To_Point (Straight_Result.Curve, Off_Line, 1.0E-6 * mm);
         Turn_Corner        : constant Position := Make_Point (10.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm);
         Tight_Deviation    : constant Geometry.Distance_Interval :=
           Geometry.Maximum_Deviation_From_Line_Corner
             (Turn_Result.Curve, Turn_Request.Start.Point, Turn_Corner, Turn_Request.Finish.Point, 1.0E-4 * mm);
         Tight_Distance     : constant Geometry.Distance_Interval :=
           Geometry.Minimum_Distance_To_Point (Turn_Result.Curve, Turn_Corner, 1.0E-4 * mm);
         Coarse_Deviation   : constant Geometry.Distance_Interval :=
           Geometry.Maximum_Deviation_From_Line_Corner
             (Turn_Result.Curve, Turn_Request.Start.Point, Turn_Corner, Turn_Request.Finish.Point, 0.25 * mm);
         Coarse_Distance    : constant Geometry.Distance_Interval :=
           Geometry.Minimum_Distance_To_Point (Turn_Result.Curve, Turn_Corner, 0.25 * mm);
      begin
         T.Assert
           (Straight_Deviation.Lower >= 0.0 * mm and then Straight_Deviation.Lower <= Straight_Deviation.Upper,
            "Straight deviation interval is valid");
         T.Assert
           (Straight_Deviation.Upper <= 1.0E-6 * mm,
            "A general-representation straight curve stays on its line: " & Straight_Deviation.Upper'Image);
         T.Assert
           (Straight_Distance.Lower <= 2.0 * mm and then Straight_Distance.Upper >= 2.0 * mm,
            "Straight point-distance interval contains the exact distance");

         Assert_Geometry_Intervals_Cover_Dense_Samples
           (Turn_Result.Curve,
            Turn_Request.Start.Point,
            Turn_Corner,
            Turn_Request.Finish.Point,
            Turn_Corner,
            Tight_Deviation,
            Tight_Distance,
            "Tight quarter-turn geometry",
            T);
         Assert_Geometry_Intervals_Cover_Dense_Samples
           (Turn_Result.Curve,
            Turn_Request.Start.Point,
            Turn_Corner,
            Turn_Request.Finish.Point,
            Turn_Corner,
            Coarse_Deviation,
            Coarse_Distance,
            "Coarse quarter-turn geometry",
            T);

         T.Assert
           (Tight_Deviation.Upper - Tight_Deviation.Lower <= 1.0E-3 * mm,
            "The curvature-capsule deviation interval is useful");
         T.Assert
           (Tight_Distance.Upper - Tight_Distance.Lower <= 1.0E-3 * mm,
            "The curvature-capsule point-distance interval is useful");
      end;
   end Test_Geometry_Straight_And_Quarter_Turn;

   procedure Test_Geometry_Asymmetric_Mobius_Warps (T : in out Trendy_Test.Operation'Class) is
      Long_In_Request  : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-20.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Finish                 => Make_Point (0.0 * mm, 1.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 21.0 * mm);
      Long_Out_Request : constant Blend_Request :=
        Make_Request
          (Start                  => Make_Point (-1.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Finish                 => Make_Point (0.0 * mm, 20.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 21.0 * mm);
      Long_In          : constant Blend_Result := Create_Blend (Long_In_Request);
      Long_Out         : constant Blend_Result := Create_Blend (Long_Out_Request);

      procedure Assert_Asymmetric_Geometry (Request : Blend_Request; Curve : Stereographic_Curve; Name : String);

      procedure Assert_Asymmetric_Geometry (Request : Blend_Request; Curve : Stereographic_Curve; Name : String) is
         Deviation      : constant Geometry.Distance_Interval :=
           Geometry.Maximum_Deviation_From_Line_Corner
             (Curve, Request.Start.Point, Origin, Request.Finish.Point, 1.0E-4 * mm);
         Point_Distance : constant Geometry.Distance_Interval :=
           Geometry.Minimum_Distance_To_Point (Curve, Origin, 1.0E-4 * mm);
      begin
         T.Assert (Deviation.Upper < Length'Last, Name & " has a finite deviation upper bound");
         T.Assert (Point_Distance.Upper < Length'Last, Name & " has a finite corner-distance upper bound");
         Assert_Geometry_Intervals_Cover_Dense_Samples
           (Curve, Request.Start.Point, Origin, Request.Finish.Point, Origin, Deviation, Point_Distance, Name, T);
      end Assert_Asymmetric_Geometry;
   begin
      T.Register;
      T.Assert (Long_In.Kind = Blend_Success, "20:1 geometry curve constructs: " & Long_In.Kind'Image);
      T.Assert (Long_Out.Kind = Blend_Success, "1:20 geometry curve constructs: " & Long_Out.Kind'Image);
      if Long_In.Kind /= Blend_Success or else Long_Out.Kind /= Blend_Success then
         return;
      end if;

      T.Assert (Long_In.Curve.Warp_Factor < 0.1, "20:1 geometry test uses a strongly asymmetric Mobius warp");
      T.Assert (Long_Out.Curve.Warp_Factor > 10.0, "1:20 geometry test uses the reciprocal Mobius warp");
      Assert_Asymmetric_Geometry (Long_In_Request, Long_In.Curve, "20:1 Mobius geometry");
      Assert_Asymmetric_Geometry (Long_Out_Request, Long_Out.Curve, "1:20 Mobius geometry");
   end Test_Geometry_Asymmetric_Mobius_Warps;

   procedure Test_Geometry_Widens_For_Position_Certificate (T : in out Trendy_Test.Operation'Class) is
      Request : constant Blend_Request := Quarter_Turn_Request;
      Result  : constant Blend_Result := Create_Blend (Request);
   begin
      T.Register;
      T.Assert (Result.Kind = Blend_Success, "Certificate-widening geometry curve constructs");
      if Result.Kind /= Blend_Success then
         return;
      end if;

      declare
         Corner                     : constant Position := Make_Point (10.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm);
         Synthetic_Error            : constant Length := 0.25E-3 * mm;
         Minimum_Certificate_Effect : constant Length := 1.9 * Synthetic_Error;
         Ideal_Certificate_Curve    : Stereographic_Curve := Result.Curve;
         Executed_Certificate_Curve : Stereographic_Curve := Result.Curve;
      begin
         --  The geometry stays fixed while only the public ideal-to-executed
         --  certificate changes.  The unattained side of each capsule
         --  consumes one error radius at its evaluator endpoints and another
         --  when the ideal capsule is widened to every executed point.  The
         --  opposite side is an attained evaluator sample and must not move.
         Ideal_Certificate_Curve.Certified_Position_Error := 0.0 * mm;
         Executed_Certificate_Curve.Certified_Position_Error := Synthetic_Error;

         declare
            Ideal_Deviation    : constant Geometry.Distance_Interval :=
              Geometry.Maximum_Deviation_From_Line_Corner
                (Ideal_Certificate_Curve, Request.Start.Point, Corner, Request.Finish.Point, 1.0E-6 * mm);
            Executed_Deviation : constant Geometry.Distance_Interval :=
              Geometry.Maximum_Deviation_From_Line_Corner
                (Executed_Certificate_Curve, Request.Start.Point, Corner, Request.Finish.Point, 1.0E-6 * mm);
            Ideal_Distance     : constant Geometry.Distance_Interval :=
              Geometry.Minimum_Distance_To_Point (Ideal_Certificate_Curve, Corner, 1.0E-6 * mm);
            Executed_Distance  : constant Geometry.Distance_Interval :=
              Geometry.Minimum_Distance_To_Point (Executed_Certificate_Curve, Corner, 1.0E-6 * mm);
         begin
            T.Assert
              (Executed_Deviation.Lower = Ideal_Deviation.Lower, "Deviation keeps its attained evaluator lower bound");
            T.Assert
              (Executed_Distance.Upper = Ideal_Distance.Upper,
               "Point distance keeps its attained evaluator upper bound");
            T.Assert
              (Executed_Deviation.Upper >= Ideal_Deviation.Upper + Minimum_Certificate_Effect,
               "Deviation upper bound includes both position-error radii");
            T.Assert
              (Executed_Distance.Lower <= Ideal_Distance.Lower - Minimum_Certificate_Effect,
               "Point-distance lower bound includes both position-error radii");
         end;
      end;
   end Test_Geometry_Widens_For_Position_Certificate;

   procedure Test_Geometry_Scale_And_Range (T : in out Trendy_Test.Operation'Class) is
      Small_Scale        : constant Dimensionless := 0.01;
      Large_Scale        : constant Dimensionless := 100.0;
      Small_Request      : constant Blend_Request := Quarter_Turn_Request (Small_Scale);
      Large_Request      : constant Blend_Request := Quarter_Turn_Request (Large_Scale);
      Small              : constant Blend_Result := Create_Blend (Small_Request);
      Large              : constant Blend_Result := Create_Blend (Large_Request);
      Extreme_Point      : constant Position := [X_Axis => Length'Last, Y_Axis => Length'Last, others => 0.0 * mm];
      Saturated_Distance : constant Geometry.Distance_Interval :=
        Geometry.Minimum_Distance_To_Point (Zero_Blend (Origin), Extreme_Point, 1.0 * mm);

      procedure Assert_Scaled_Geometry
        (Request : Blend_Request; Curve : Stereographic_Curve; Scale : Dimensionless; Name : String);

      procedure Assert_Scaled_Geometry
        (Request : Blend_Request; Curve : Stereographic_Curve; Scale : Dimensionless; Name : String)
      is
         Corner         : constant Position := Make_Point (10.0 * mm * Scale, 0.0 * mm, 0.0 * mm, 0.0 * mm);
         Width          : constant Length := 0.25 * mm * Scale;
         Deviation      : constant Geometry.Distance_Interval :=
           Geometry.Maximum_Deviation_From_Line_Corner
             (Curve, Request.Start.Point, Corner, Request.Finish.Point, Width);
         Point_Distance : constant Geometry.Distance_Interval :=
           Geometry.Minimum_Distance_To_Point (Curve, Corner, Width);
      begin
         T.Assert (Deviation.Upper < Length'Last, Name & " produces a finite deviation certificate");
         T.Assert (Point_Distance.Upper < Length'Last, Name & " produces a finite point-distance certificate");
         Assert_Geometry_Intervals_Cover_Dense_Samples
           (Curve, Request.Start.Point, Corner, Request.Finish.Point, Corner, Deviation, Point_Distance, Name, T);
      end Assert_Scaled_Geometry;
   begin
      T.Register;
      T.Assert (Small.Kind = Blend_Success, "Small-scale geometry curve constructs: " & Small.Kind'Image);
      T.Assert (Large.Kind = Blend_Success, "Large-scale geometry curve constructs: " & Large.Kind'Image);
      if Small.Kind = Blend_Success then
         Assert_Scaled_Geometry (Small_Request, Small.Curve, Small_Scale, "Small-scale geometry");
      end if;
      if Large.Kind = Blend_Success then
         Assert_Scaled_Geometry (Large_Request, Large.Curve, Large_Scale, "Large-scale geometry");
      end if;

      T.Assert
        (Saturated_Distance.Lower = 0.0 * mm and then Saturated_Distance.Upper = Length'Last,
         "Out-of-range distance arithmetic safely returns the unbounded interval");
      T.Assert
        (Geometry.Round_Curvature_Up (Curvature'Adjacent (Curvature'Last, 0.0 / mm)) = Curvature'Last,
         "Curvature inflation saturates at the largest finite value");
      T.Assert
        (Geometry.Round_Curvature_Up (1.0 / mm) > 1.0 / mm
         and then Geometry.Round_Curvature_Up (1.0 / mm) < Curvature'Last,
         "Ordinary curvature bounds still round upward");
   end Test_Geometry_Scale_And_Range;

   procedure Test_Uniform_Scaling (T : in out Trendy_Test.Operation'Class) is
      Small_Scale : constant Dimensionless := 0.01;
      Large_Scale : constant Dimensionless := 100.0;
      Base        : constant Blend_Result := Create_Blend (Circular_Quarter_Turn_Request);
      Small       : constant Blend_Result := Create_Blend (Circular_Quarter_Turn_Request (Small_Scale));
      Large       : constant Blend_Result := Create_Blend (Circular_Quarter_Turn_Request (Large_Scale));
   begin
      T.Register;
      T.Assert (Base.Kind = Blend_Success, "Base-scale circular construction succeeds");
      T.Assert (Small.Kind = Blend_Success, "Small-scale circular construction succeeds: " & Small.Kind'Image);
      T.Assert (Large.Kind = Blend_Success, "Large-scale circular construction succeeds: " & Large.Kind'Image);
      if Base.Kind /= Blend_Success or else Small.Kind /= Blend_Success or else Large.Kind /= Blend_Success then
         return;
      end if;

      Assert_Length_Close
        (Arc_Length (Small.Curve) / Small_Scale,
         Arc_Length (Base.Curve),
         2.0E-5 * mm,
         "Small-scale normalized arc length",
         T);
      Assert_Length_Close
        (Arc_Length (Large.Curve) / Large_Scale,
         Arc_Length (Base.Curve),
         2.0E-5 * mm,
         "Large-scale normalized arc length",
         T);

      declare
         Base_Bounds : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Base.Curve);
         Base_Length : constant Length := Arc_Length (Base.Curve);

         procedure Assert_Scaled_Derivatives (Curve : Stereographic_Curve; Name : String);

         procedure Assert_Scaled_Derivatives (Curve : Stereographic_Curve; Name : String) is
            Bounds       : constant Unit_Speed_Axial_Derivative_Bounds := Derivative_Bounds (Curve);
            Curve_Length : constant Length := Arc_Length (Curve);
         begin
            Assert_Executed_Derivative_Bounds (Curve, Bounds, 0.0 * mm, Curve_Length, Name, T);
            for Axis in Axis_Name loop
               for Order in Majorant_Order loop
                  declare
                     Base_Normalized   : constant Dimensionless :=
                       Normalized_Derivative_Bound (Base_Bounds, Base_Length, Axis, Order);
                     Scaled_Normalized : constant Dimensionless :=
                       Normalized_Derivative_Bound (Bounds, Curve_Length, Axis, Order);
                     Allowance         : constant Dimensionless :=
                       0.05 * Dimensionless'Max (Base_Normalized, Normalized_Derivative_Floor);
                  begin
                     T.Assert
                       (abs (Scaled_Normalized - Base_Normalized) <= Allowance,
                        Name
                        & " preserves normalized "
                        & Axis'Image
                        & " derivative order"
                        & Order'Image
                        & ": base "
                        & Base_Normalized'Image
                        & ", scaled "
                        & Scaled_Normalized'Image);
                  end;
               end loop;
            end loop;
         end Assert_Scaled_Derivatives;
      begin
         Assert_Scaled_Derivatives (Base.Curve, "Base-scale circular bounds");
         Assert_Scaled_Derivatives (Small.Curve, "Small-scale circular bounds");
         Assert_Scaled_Derivatives (Large.Curve, "Large-scale circular bounds");
      end;

      for Sample in 0 .. 40 loop
         declare
            Parameter  : constant Curve_Parameter := Curve_Parameter (Dimensionless (Sample) / 40.0);
            Base_Point : constant Position := Point_At_Parameter (Base.Curve, Parameter);
         begin
            Assert_Point_Close
              (Point_At_Parameter (Small.Curve, Parameter) / Small_Scale,
               Base_Point,
               2.1E-3 * mm,
               "Small-scale normalized point",
               T);
            Assert_Point_Close
              (Point_At_Parameter (Large.Curve, Parameter) / Large_Scale,
               Base_Point,
               2.1E-3 * mm,
               "Large-scale normalized point",
               T);
         end;
      end loop;

   end Test_Uniform_Scaling;

   procedure Test_Curved_Corner_Warp_Fallback (T : in out Trendy_Test.Operation'Class) is
      --  Planar corners with a curved endpoint, trimmed as the corner blender trims them and limited to the length
      --  of the path they replace. The trim ratio which the chord's coordinates on the endpoint tangents imply
      --  follows the arcs' turning angles rather than the trims, so the selected warp is strongly skewed, or the
      --  implied ratio is beyond Maximum_Trim_Asymmetry. The selected warp's closure is then longer than the path
      --  while that of another warp is shorter, and to first order in the angles the two lengths scale together,
      --  so that shrinking the trims would not help.

      type Fallback_Stage is (Selected_Warp, Skewed_Warp, Rejected_Ratio, Shortest_Warp);
      --  Selected_Warp: the selected warp blends, and no fallback is needed. Skewed_Warp: no frame closes with the
      --  selected warp, and the identity warp blends. Rejected_Ratio: the implied ratio is beyond
      --  Maximum_Trim_Asymmetry, so preparation takes the identity warp. Shortest_Warp: neither the selected warp nor
      --  the identity closes, and the warp of the shortest closure blends.

      type Corner_Case is record
         Incoming_Curvature, Outgoing_Curvature : Curvature;
         Incoming_Trim, Outgoing_Trim           : Length;
         Stage                                  : Fallback_Stage;
      end record;

      --  For tangent arcs of signed curvatures k and -r·k, trimmed equally, the implied ratio is (3 - r)/(1 - 3·r)
      --  to first order.
      Cases : constant array (Positive range <>) of Corner_Case :=
        [(0.0508 / mm, -0.2262 / mm, 0.6101 * mm, 0.6101 * mm, Skewed_Warp),
         --  An S-bend which the helix planner benchmark stopped at. The implied ratio is about 1/8.5, which gives
         --  a warp of about 0.095.
         (0.0508 / mm, -0.2262 / mm, 0.061 * mm, 0.061 * mm, Skewed_Warp),
         --  The same at a tenth of the trims.
         (0.2 / mm, -0.05 / mm, 0.5 * mm, 0.5 * mm, Skewed_Warp),
         --  An S-bend which turns less after the join. The implied ratio is about 11.
         (0.2 / mm, -0.06 / mm, 0.5 * mm, 0.5 * mm, Rejected_Ratio),
         --  The implied ratio is about 27.
         (0.05 / mm, -0.16 / mm, 0.5 * mm, 0.5 * mm, Rejected_Ratio),
         --  The implied ratio is about 1/43.
         (0.0 / mm, 0.025 / mm, 0.5 * mm, 8.0 * mm, Shortest_Warp),
         --  A line into an arc which is trimmed 16 times as far.
         (0.0 / mm, 0.025 / mm, 0.5 * mm, 0.5 * mm, Selected_Warp)];
      --  The same corner trimmed equally, which the selected warp blends: a control for the fallback's report.

      function Arc_Point (K : Curvature; Distance : Length) return Position;
      --  The point at signed Distance from the join, at the origin with tangent X, of an arc of signed curvature K.

      function Arc_Jet (K : Curvature; Distance : Length) return Endpoint_Tangent_Jet;
      --  That arc's unit tangent and its derivatives in arc length there.

      function Arc_Point (K : Curvature; Distance : Length) return Position is
      begin
         if K = 0.0 / mm then
            return Make_Point (Distance, 0.0 * mm, 0.0 * mm, 0.0 * mm);
         end if;
         declare
            Angle : constant Dimensionless := Dimensionless (K * Distance);
         begin
            return
              Make_Point
                (Dimensionless_Math.Sin (Angle) / K, (1.0 - Dimensionless_Math.Cos (Angle)) / K, 0.0 * mm, 0.0 * mm);
         end;
      end Arc_Point;

      function Arc_Jet (K : Curvature; Distance : Length) return Endpoint_Tangent_Jet is
         Angle  : constant Dimensionless := Dimensionless (K * Distance);
         Cosine : constant Dimensionless := Dimensionless_Math.Cos (Angle);
         Sine   : constant Dimensionless := Dimensionless_Math.Sin (Angle);
      begin
         return
           (Tangent              => [X_Axis => Cosine, Y_Axis => Sine, others => 0.0],
            Tangent_Derivative_1 => [X_Axis => -K * Sine, Y_Axis => K * Cosine, others => 0.0 / mm],
            Tangent_Derivative_2 => [X_Axis => -(K**2) * Cosine, Y_Axis => -(K**2) * Sine, others => 0.0 / mm**2],
            Tangent_Derivative_3 => [X_Axis => K**3 * Sine, Y_Axis => -(K**3) * Cosine, others => 0.0 / mm**3]);
      end Arc_Jet;
   begin
      T.Register;
      for Index in Cases'Range loop
         declare
            C               : Corner_Case renames Cases (Index);
            Name            : constant String := "Curved corner" & Index'Image;
            Request         : Blend_Request :=
              Make_Request
                (Start                  => Arc_Point (C.Incoming_Curvature, -C.Incoming_Trim),
                 Finish                 => Arc_Point (C.Outgoing_Curvature, C.Outgoing_Trim),
                 Start_Tangent          => X_Unit,
                 Finish_Tangent         => X_Unit,
                 Maximum_Position_Error => 1.0E-3 * mm,
                 Maximum_Arc_Length     => C.Incoming_Trim + C.Outgoing_Trim,
                 Bulge                  => When_Unavoidable);
            Chord_Length    : Length;
            Chord_Direction : Position_Scale;
         begin
            Request.Start.Jet := Arc_Jet (C.Incoming_Curvature, -C.Incoming_Trim);
            Request.Finish.Jet := Arc_Jet (C.Outgoing_Curvature, C.Outgoing_Trim);
            Chord_Length := abs (Request.Finish.Point - Request.Start.Point);
            Chord_Direction := (Request.Finish.Point - Request.Start.Point) / Chord_Length;
            declare
               Preparation : constant Blend_Preparation := Prepare_Blend (Request);
               Selection   : constant Warp_Selection :=
                 Select_Distance_Warp
                   (Request,
                    Chord_Direction,
                    Request.Start.Jet.Tangent,
                    Request.Finish.Jet.Tangent,
                    Dimensionless (Request.Maximum_Arc_Length / Chord_Length));
               Result      : constant Blend_Result := Create_Blend (Request);
            begin
               T.Assert (Preparation.Status = Blend_Success, Name & " prepares: " & Preparation.Status'Image);
               if Preparation.Status = Blend_Success then
                  T.Assert
                    (Preparation.Fallback_Selection = (C.Stage = Rejected_Ratio),
                     Name & " prepares a fallback only where no warp can be selected");
                  case C.Stage is
                     when Selected_Warp               =>
                        T.Assert
                          (Construct_With_Warp
                             (Request, Preparation, Preparation.Selection.Factor, Seeded => True, Fallback => False)
                             .Kind
                           = Blend_Success,
                           Name & " closes with the selected warp" & Preparation.Selection.Factor'Image);

                     when Skewed_Warp | Shortest_Warp =>
                        --  Preparation selects from the canonical tangents, which can differ in their last bits.
                        T.Assert
                          (Selection.Status = Warp_Was_Selected
                           and then abs (Preparation.Selection.Factor / Selection.Factor - 1.0) < 1.0E-6,
                           Name & " prepares the selected warp");
                        T.Assert
                          (Construct_With_Warp
                             (Request, Preparation, Preparation.Selection.Factor, Seeded => True, Fallback => False)
                             .Kind
                           = Blend_Closure_Failed,
                           Name & " does not close with the selected warp" & Preparation.Selection.Factor'Image);
                        if C.Stage = Shortest_Warp then
                           T.Assert
                             (Construct_With_Warp (Request, Preparation, 1.0, Seeded => False, Fallback => True).Kind
                              = Blend_Closure_Failed,
                              Name & " does not blend with the identity warp");
                        end if;

                     when Rejected_Ratio              =>
                        T.Assert
                          (Selection.Status = Warp_Trim_Asymmetry_Is_Unsupported,
                           Name & " implies a ratio beyond 20:1: " & Selection.Status'Image);
                        T.Assert (Preparation.Selection.Factor = 1.0, Name & " prepares the identity warp");
                  end case;
               end if;

               T.Assert (Result.Kind = Blend_Success, Name & " blends: " & Result.Kind'Image);
               if Result.Kind = Blend_Success then
                  T.Assert
                    (Arc_Length (Result.Curve) <= Request.Maximum_Arc_Length,
                     Name & " is no longer than the path it replaces");
                  Assert_Point_Close
                    (Point_At_Parameter (Result.Curve, 0.0), Request.Start.Point, 0.0 * mm, Name & " start", T);
                  Assert_Point_Close
                    (Point_At_Parameter (Result.Curve, 1.0), Request.Finish.Point, 0.0 * mm, Name & " finish", T);
                  T.Assert
                    (Uses_Fallback_Warp (Result.Curve) = (C.Stage /= Selected_Warp),
                     Name & " reports whether it was built with a fallback warp");
                  case C.Stage is
                     when Selected_Warp                =>
                        T.Assert
                          (Result.Curve.Warp_Factor = Preparation.Selection.Factor,
                           Name & " blends with the selected warp, not" & Result.Curve.Warp_Factor'Image);

                     when Skewed_Warp | Rejected_Ratio =>
                        T.Assert
                          (Result.Curve.Warp_Factor = 1.0,
                           Name & " blends with the identity warp, not" & Result.Curve.Warp_Factor'Image);

                     when Shortest_Warp                =>
                        T.Assert
                          (Result.Curve.Warp_Factor /= 1.0
                           and then Result.Curve.Warp_Factor /= Preparation.Selection.Factor,
                           Name & " blends with the warp of the shortest closure, not"
                           & Result.Curve.Warp_Factor'Image);
                  end case;
               end if;
            end;
         end;
      end loop;
   end Test_Curved_Corner_Warp_Fallback;

   procedure Test_Construction_Failure_Kinds (T : in out Trendy_Test.Operation'Class) is
      Request : Blend_Request := Quarter_Turn_Request;
   begin
      T.Register;

      Request.Maximum_Arc_Length := 15.0 * mm;
      Assert_Result_Kind (Request, Blend_Closure_Failed, "Quarter turn cannot close inside a valid short limit", T);

      Request := Quarter_Turn_Request;
      Request.Maximum_Position_Error := 1.0E-8 * mm;
      Assert_Result_Kind (Request, Blend_Success, "Tight but attainable realtime error budget succeeds", T);

      Request := Quarter_Turn_Request;
      Request.Maximum_Position_Error := 1.0E-12 * mm;
      Assert_Result_Kind (Request, Blend_Representation_Failed, "Unattainable realtime error budget is classified", T);

      Request :=
        Make_Request
          (Start                  => Make_Point (-21.0 * mm, 0.0 * mm, 0.0 * mm, 0.0 * mm),
           Finish                 => Make_Point (0.0 * mm, 1.0 * mm, 0.0 * mm, 0.0 * mm),
           Start_Tangent          => X_Unit,
           Finish_Tangent         => Y_Unit,
           Maximum_Position_Error => 1.0E-3 * mm,
           Maximum_Arc_Length     => 22.0 * mm);
      Assert_Result_Kind
        (Request, Blend_Closure_Failed, "Trim asymmetry above the advertised 20:1 limit is rejected", T);
   end Test_Construction_Failure_Kinds;

   procedure Test_Numeric_Check_Recovery (T : in out Trendy_Test.Operation'Class) is
      Huge        : Dimensionless := Dimensionless'Last
      with Volatile;
      Norm_OK     : Boolean;
      Norm        : Dimensionless;
      Length_Norm : Length;
   begin
      T.Register;
      Norm := Safe_Norm (Position_Scale'[others => Huge], Norm_OK);
      T.Assert (not Norm_OK and then Norm = 0.0, "An overflowing norm reaches floating-point recovery");
      Length_Norm := Safe_Norm (Position_Offset'[others => Huge * mm], Norm_OK);
      T.Assert (not Norm_OK and then Length_Norm = 0.0 * mm, "An overflowing dimensioned norm reaches recovery");
      Norm := Safe_Norm (Position_Scale'[X_Axis => 3.0, Y_Axis => 4.0, others => 0.0], Norm_OK);
      T.Assert (Norm_OK and then Norm = 5.0, "A finite norm remains usable");
      begin
         Norm := Dot (Position_Scale'[others => Huge], Position_Scale'[others => 2.0]);
         T.Fail ("Shared vector arithmetic must preserve the blender's overflow recovery");
      exception
         when Constraint_Error =>
            null;
      end;
   end Test_Numeric_Check_Recovery;

   procedure Test_Chart_Lambda_Terms (T : in out Trendy_Test.Operation'Class) is
      --  The closure solve evaluates the chart as a cubic in λ. Compare it, and its λ-derivative, with Build_Chart's
      --  chart and analytic derivative at the same λ and C₀, in the power basis with the V⁸ residue of the Hermite
      --  part removed as Build_Chart_Lambda_Terms removes it.
      Envelope_Power : constant array (Natural range 4 .. Fixed_Chart_Degree) of Dimensionless :=
        [1.0, -4.0, 6.0, -4.0, 1.0];

      Curved_Start  : constant Chart_Jet_Array :=
        [[0.2, -0.1, 0.05], [0.3, 0.1, -0.2], [-0.4, 0.25, 0.1], [0.5, -0.3, 0.2]];
      Curved_Finish : constant Chart_Jet_Array :=
        [[-0.15, 0.2, -0.05], [0.1, -0.35, 0.15], [0.2, 0.3, -0.45], [-0.6, 0.1, 0.25]];
      Flat_Start    : constant Chart_Jet_Array := [[0.3, -0.2, 0.0], others => [others => 0.0]];
      Flat_Finish   : constant Chart_Jet_Array := [[-0.3, 0.2, 0.0], others => [others => 0.0]];

      procedure Check
        (Start_Jets, Finish_Jets : Chart_Jet_Array; Warp_Factor, Lambda : Dimensionless; C0 : Raw_Vector_3);

      procedure Check
        (Start_Jets, Finish_Jets : Chart_Jet_Array; Warp_Factor, Lambda : Dimensionless; C0 : Raw_Vector_3)
      is
         Name                                   : constant String :=
           "Warp" & Warp_Factor'Image & ", lambda" & Lambda'Image;
         Terms                                  : constant Chart_Lambda_Terms :=
           Build_Chart_Lambda_Terms (Start_Jets, Finish_Jets, Warp_Factor);
         Chart, D_Chart                         : Bernstein_Chart;
         Expected, D_Expected, Actual, D_Actual : Power_Chart;
      begin
         Build_Chart (Start_Jets, Finish_Jets, Lambda, C0, Warp_Factor, Chart, D_Chart);
         Expected := Power_Basis (Chart);
         D_Expected := Power_Basis (D_Chart);
         for C in Chart_Component_Index loop
            declare
               Correction   : constant Dimensionless := 256.0 * C0 (C) - Expected (Fixed_Chart_Degree, C);
               D_Correction : constant Dimensionless := -D_Expected (Fixed_Chart_Degree, C);
            begin
               for Degree in Envelope_Power'Range loop
                  Expected (Degree, C) := Expected (Degree, C) + Correction * Envelope_Power (Degree);
                  D_Expected (Degree, C) := D_Expected (Degree, C) + D_Correction * Envelope_Power (Degree);
               end loop;
            end;
         end loop;
         Chart_At_Lambda (Terms, Lambda, C0, Actual, D_Actual);
         for C in Chart_Component_Index loop
            declare
               Scale   : Dimensionless := 1.0;
               D_Scale : Dimensionless := 1.0;
               Worst   : Dimensionless := 0.0;
               D_Worst : Dimensionless := 0.0;
            begin
               for Degree in Chart_Coefficient_Index loop
                  Scale := Dimensionless'Max (Scale, abs Expected (Degree, C));
                  D_Scale := Dimensionless'Max (D_Scale, abs D_Expected (Degree, C));
                  Worst := Dimensionless'Max (Worst, abs (Actual (Degree, C) - Expected (Degree, C)));
                  D_Worst := Dimensionless'Max (D_Worst, abs (D_Actual (Degree, C) - D_Expected (Degree, C)));
               end loop;
               T.Assert (Worst <= 1.0E-12 * Scale, Name & " chart component" & C'Image & " differs by" & Worst'Image);
               T.Assert
                 (D_Worst <= 1.0E-12 * D_Scale,
                  Name & " lambda derivative component" & C'Image & " differs by" & D_Worst'Image);
            end;
         end loop;
      end Check;
      type Scalars is array (Positive range <>) of Dimensionless;
      Warps   : constant Scalars := [1.0, 0.6, 1.7];
      Lambdas : constant Scalars := [1.0, 1.37, 3.5];
   begin
      T.Register;
      for Warp_Factor of Warps loop
         for Lambda of Lambdas loop
            Check (Curved_Start, Curved_Finish, Warp_Factor, Lambda, [0.03, -0.02, 0.01]);
            Check (Curved_Start, Curved_Finish, Warp_Factor, Lambda, [others => 0.0]);
            Check (Flat_Start, Flat_Finish, Warp_Factor, Lambda, [0.03, -0.02, 0.01]);
         end loop;
      end loop;
   end Test_Chart_Lambda_Terms;

   procedure Test_Closure_On_Length_Cap (T : in out Trendy_Test.Operation'Class) is
      --  A closed curve which would be longer than Maximum_Lambda allows pins λ on its cap. The solve then has to
      --  fail as ordinary nonconvergence, while a cap which the closed curve fits under, even with λ starting on the
      --  cap, has to be reached.
      procedure Check (Request : Blend_Request; Name : String);

      procedure Check (Request : Blend_Request; Name : String) is
         Preparation  : constant Blend_Preparation := Prepare_Blend (Request);
         Frame        : Frame_Vector_Array;
         Start_Chart  : Chart_Jet_Array;
         Finish_Chart : Chart_Jet_Array;
      begin
         T.Assert (Preparation.Status = Blend_Success, Name & " prepares: " & Preparation.Status'Image);
         if Preparation.Status /= Blend_Success
           or else not Frame_Candidate (Preparation, 1, Frame, Start_Chart, Finish_Chart)
         then
            T.Fail (Name & " has a first frame");
            return;
         end if;
         declare
            Warp    : constant Dimensionless := Preparation.Selection.Factor;
            Terms   : constant Chart_Lambda_Terms := Build_Chart_Lambda_Terms (Start_Chart, Finish_Chart, Warp);
            Free    : constant Closure_Solution :=
              Solve_Closure_From_Terms
                (Terms, Frame, Preparation.Chord_Direction, 4.0, 1.0E-11, Warp, (others => <>), Panel_Count => 2);
            Closed  : constant Dimensionless := Free.Lambda;
         begin
            T.Assert (Free.Success and then Closed > 1.0, Name & " closes under a generous cap");
            if not Free.Success then
               return;
            end if;
            declare
               Short        : constant Dimensionless := 1.0 + 0.95 * (Closed - 1.0);
               Long         : constant Dimensionless := 1.0 + 1.02 * (Closed - 1.0);
               Too_Short    : constant Closure_Solution :=
                 Solve_Closure_From_Terms
                   (Terms, Frame, Preparation.Chord_Direction, Short, 1.0E-11, Warp, (others => <>), Panel_Count => 2);
               Pinned_Short : constant Closure_Solution :=
                 Solve_Closure_From_Terms
                   (Terms,
                    Frame,
                    Preparation.Chord_Direction,
                    Short,
                    1.0E-11,
                    Warp,
                    (Success => True, Numerically_Unsafe => False, Lambda => Short, C0 => Free.C0),
                    Panel_Count => 2);
               Pinned_Long  : constant Closure_Solution :=
                 Solve_Closure_From_Terms
                   (Terms,
                    Frame,
                    Preparation.Chord_Direction,
                    Long,
                    1.0E-11,
                    Warp,
                    (Success => True, Numerically_Unsafe => False, Lambda => Long, C0 => Free.C0),
                    Panel_Count => 2);
            begin
               T.Assert
                 (not Too_Short.Success and then not Too_Short.Numerically_Unsafe,
                  Name & " fails as nonconvergence under a short cap");
               T.Assert
                 (not Pinned_Short.Success and then not Pinned_Short.Numerically_Unsafe,
                  Name & " fails as nonconvergence when it starts on a short cap");
               T.Assert
                 (Pinned_Long.Success and then abs (Pinned_Long.Lambda - Closed) <= 1.0E-9 * Closed,
                  Name & " leaves a cap above its length:" & Pinned_Long.Lambda'Image & " for" & Closed'Image);
            end;
         end;
      end Check;
   begin
      T.Register;
      Check (Line_Corner_Request (90.0, 1.0, 20.0), "Flat line corner");
      Check (Line_Corner_Request (40.0, 1.6, -35.0), "Asymmetric line corner");
      Check (Circular_Quarter_Turn_Request, "Circular quarter turn");
   end Test_Closure_On_Length_Cap;

   procedure Test_Flat_Line_Blend_Miss_Ratio (T : in out Trendy_Test.Operation'Class) is
      --  The blender sizes first trims from this model, so it should describe the blend that Create_Blend builds.
      type Scalars is array (Positive range <>) of Dimensionless;
      Angles  : constant Scalars := [10.0, 30.0, 60.0, 90.0, 120.0, 150.0, 170.0];
      Radians : constant Dimensionless := Dimensionless (Ada.Numerics.Pi) / 180.0;
      Last    : Dimensionless := 0.0;
   begin
      T.Register;
      T.Assert (Flat_Line_Blend_Miss_Ratio (1.0) = 0.0, "A straight path is not missed");
      T.Assert (abs (Flat_Line_Blend_Miss_Ratio (0.0) - 1.0) <= 1.0E-12, "A reversal misses by its whole trim");
      for Angle of Angles loop
         declare
            Name   : constant String := "Turn of" & Angle'Image & " degrees";
            Ratio  : constant Dimensionless :=
              Flat_Line_Blend_Miss_Ratio (Dimensionless_Math.Cos (0.5 * Angle * Radians));
            Result : constant Blend_Result := Create_Blend (Line_Corner_Request (Angle, 1.0, 25.0));
         begin
            T.Assert (Ratio > Last, Name & " misses by more than a gentler turn");
            Last := Ratio;
            T.Assert (Result.Kind = Blend_Success, Name & " constructs: " & Result.Kind'Image);
            if Result.Kind = Blend_Success then
               declare
                  Measured : constant Length := Sample_Minimum_Distance (Result.Curve, Origin);
               begin
                  --  The trim is one millimetre, and the request allows 1.0E-4 mm of representation error.
                  T.Assert
                    (abs (Measured - Ratio * mm) <= 1.0E-4 * mm,
                     Name & " misses by" & Measured'Image & ", predicted" & Ratio'Image);
               end;
            end if;
         end;
      end loop;
   end Test_Flat_Line_Blend_Miss_Ratio;

   procedure Test_Strict_Bernstein_Nonnegative (T : in out Trendy_Test.Operation'Class) is
      type Controls is array (Natural range <>) of Dimensionless;
      function Exact (Values : Controls) return Interval_Polynomial
      is ([for I in Values'Range => Interval_Exact (Values (I))]);
   begin
      T.Register;
      T.Assert (Strict_Bernstein_Nonnegative (Exact ([1.0, 0.0, 2.0]), 0), "Nonnegative controls need no bisection");
      --  1 - 3U + 3U², whose minimum 1/4 at U = 1/2 only bisection exposes.
      T.Assert (Strict_Bernstein_Nonnegative (Exact ([1.0, -0.5, 1.0]), 8), "Bisection certifies a positive dip");
      T.Assert (not Strict_Bernstein_Nonnegative (Exact ([1.0, -0.5, 1.0]), 0), "Without bisection it is unproved");
      --  1 - 8U + 8U², which is -1 at U = 1/2.
      T.Assert (not Strict_Bernstein_Nonnegative (Exact ([1.0, -3.0, 1.0]), 8), "A negative dip is not certified");
      T.Assert (not Strict_Bernstein_Nonnegative (Exact ([-0.1, 1.0, 1.0]), 8), "A negative start is not certified");
      T.Assert
        (not Strict_Bernstein_Nonnegative (Exact ([1.0, 1.0, -1.0E-300]), 8), "A negative end is not certified");
      T.Assert (Strict_Bernstein_Nonnegative (Exact ([0.0, 0.0, 0.0]), 0), "Zero is nonnegative");
      T.Assert (Strict_Bernstein_Nonnegative (Exact ([3.0]), 0), "A positive constant is nonnegative");
      T.Assert
        (not Strict_Bernstein_Nonnegative ([Interval_Exact (1.0), (Lower => 0.0, Upper => 1.0, Valid => False)], 8),
         "An invalid control proves nothing");
      T.Assert
        (not Strict_Bernstein_Nonnegative ([Interval_Exact (1.0), (Lower => 1.0, Upper => 0.0, Valid => True)], 8),
         "An inverted enclosure proves nothing");
      T.Assert
        (not Strict_Bernstein_Nonnegative ([Interval_Exact (1.0), Interval_Exact (Dimensionless'Last)], 8),
         "A control beyond the safe magnitude proves nothing");
   end Test_Strict_Bernstein_Nonnegative;

   procedure Test_Elementary_Bounds (T : in out Trendy_Test.Operation'Class) is
      --  Stereographic_Kernel.Elementary states a few facts about the mathematical library without proof, on which the
      --  proofs of the construction code rest. Check each of them where it is tightest and over a sweep.
      package Elementary renames Prunt.Motion_Planner.Stereographic_Kernel.Elementary;
      Bound    : Dimensionless := Elementary.Root_Bound_Min;
      Argument : Dimensionless := Dimensionless'Succ (0.0);
   begin
      T.Register;

      --  The square root of a rounded square is the number which was squared, so the root of anything at most
      --  that square is at most the number, and the root of anything at least that square is at least it.
      while Bound <= Elementary.Root_Bound_Max loop
         declare
            Square : constant Dimensionless := Bound * Bound;
         begin
            T.Assert
              (Dimensionless_Math.Sqrt (Square) = Bound
               and then Dimensionless_Math.Sqrt (Dimensionless'Pred (Square)) <= Bound
               and then Dimensionless_Math.Sqrt (Dimensionless'Succ (Square)) >= Bound,
               "The square root inverts a rounded square at" & Bound'Image);
         end;
         Bound := Bound * 1.732_050_807_568_877_2;
      end loop;

      --  The logarithm of every positive number, from the smallest to the largest. Opaque_Math calls the same library
      --  function as Dimensionless_Math.
      while Argument < Dimensionless'Last / 3.0 loop
         T.Assert
           (abs Elementary.Opaque_Math.Log (Argument) <= Elementary.Log_Magnitude_Max
            and then Elementary.Opaque_Math.Log (Argument) = Dimensionless_Math.Log (Argument),
            "The logarithm is within its limit at" & Argument'Image);
         Argument := Argument * 2.718_281_828_459_045;
      end loop;
      T.Assert
        (abs Elementary.Opaque_Math.Log (Dimensionless'Last) <= Elementary.Log_Magnitude_Max
         and then abs Elementary.Opaque_Math.Log (Dimensionless'Succ (0.0)) <= Elementary.Log_Magnitude_Max,
         "The logarithm is within its limit at both ends of the positive numbers");

      --  The two-argument arctangent, around the whole circle and at its branch cut.
      for Step in 0 .. 720 loop
         declare
            Angle : constant Dimensionless := Dimensionless (Step) * Ada.Numerics.Pi / 360.0;
            Y     : constant Dimensionless := Elementary.Opaque_Math.Sin (Angle);
            X     : constant Dimensionless := Elementary.Opaque_Math.Cos (Angle);
         begin
            if X /= 0.0 or else Y /= 0.0 then
               T.Assert
                 (abs Elementary.Opaque_Math.Arctan (Y, X) <= Elementary.Arctan_Magnitude_Max,
                  "The arctangent is within its limit at step" & Step'Image);
            end if;
         end;
      end loop;
      T.Assert
        (abs Elementary.Opaque_Math.Arctan (0.0, -1.0) <= Elementary.Arctan_Magnitude_Max
         and then abs Elementary.Opaque_Math.Arctan (-Dimensionless'Succ (0.0), -1.0)
                  <= Elementary.Arctan_Magnitude_Max
         and then abs Elementary.Opaque_Math.Arctan (Dimensionless'Last, -Dimensionless'Last)
                  <= Elementary.Arctan_Magnitude_Max,
         "The arctangent is within its limit on the negative real axis");

      --  The sine and the cosine are within [-1, 1], around the circle in small steps and at every power of two up
      --  to the largest, where the argument reduction is hardest.
      for Step in -2_000 .. 2_000 loop
         declare
            Angle : constant Dimensionless := Dimensionless (Step) * Ada.Numerics.Pi / 1_000.0;
         begin
            T.Assert
              (abs Elementary.Opaque_Math.Sin (Angle) <= 1.0 and then abs Elementary.Opaque_Math.Cos (Angle) <= 1.0,
               "The sine and the cosine are within [-1, 1] at" & Angle'Image);
         end;
      end loop;
      --  The special values which Opaque_Math's postconditions state.
      T.Assert
        (Elementary.Opaque_Math.Sin (0.0) = 0.0
         and then Elementary.Opaque_Math.Cos (0.0) = 1.0
         and then Elementary.Opaque_Math.Exp (0.0) = 1.0
         and then Elementary.Opaque_Math.Log (1.0) = 0.0
         and then Elementary.Opaque_Math.Arctan (0.0, Dimensionless'Succ (0.0)) = 0.0
         and then Elementary.Opaque_Math.Arctan (0.0, Dimensionless'Last) = 0.0
         and then Elementary.Opaque_Math."**" (Dimensionless'Last, 0.0) = 1.0
         and then Elementary.Opaque_Math."**" (Dimensionless'Succ (0.0), 1.0) = Dimensionless'Succ (0.0)
         and then Elementary.Opaque_Math."**" (1.0, Dimensionless'Last) = 1.0
         and then Elementary.Opaque_Math."**" (0.0, Dimensionless'Succ (0.0)) = 0.0
         and then Elementary.Opaque_Math."**" (Dimensionless'Last, -Dimensionless'Last) >= 0.0,
         "Opaque_Math gives the special values which its postconditions state");

      declare
         Angle : Dimensionless := Dimensionless'Succ (0.0);
      begin
         loop
            T.Assert
              (abs Elementary.Opaque_Math.Sin (Angle) <= 1.0
               and then abs Elementary.Opaque_Math.Cos (Angle) <= 1.0
               and then abs Elementary.Opaque_Math.Sin (-Angle) <= 1.0
               and then abs Elementary.Opaque_Math.Cos (-Angle) <= 1.0,
               "The sine and the cosine are within [-1, 1] at" & Angle'Image);
            exit when Angle > Dimensionless'Last / 2.0;
            Angle := Angle * 2.0;
         end loop;
      end;

      --  The exponential over both stated ranges.
      for Step in -640 .. 640 loop
         declare
            X     : constant Dimensionless := Dimensionless (Step) / 10.0;
            Value : constant Dimensionless := Elementary.Bounded_Exp (X);
         begin
            T.Assert
              (Value = Dimensionless_Math.Exp (X)
               and then Value = Elementary.Opaque_Math.Exp (X)
               and then Value >= Elementary.Exp_Result_Min
               and then Value <= Elementary.Exp_Result_Max,
               "The exponential is within its limits at" & X'Image);
            if abs X <= Elementary.Warp_Log_Max then
               T.Assert
                 (Elementary.Warp_Exp (X) = Value
                  and then Value >= Elementary.Warp_Factor_Min
                  and then Value <= Elementary.Warp_Factor_Max,
                  "The exponential of a warp logarithm is within the warp limits at" & X'Image);
            end if;
         end;
      end loop;
   end Test_Elementary_Bounds;

   procedure Test_Far_Pole_Compilation (T : in out Trendy_Test.Operation'Class) is
      --  A closure coefficient C₀ near zero gives the tangent's denominator a pair of roots near the ratio of the
      --  chart's two leading power coefficients, which is 20·Δ/(256·C₀) for flat endpoint jets whose chart values
      --  differ by Δ. Corners with a helix in the planner's benchmarks have such roots beyond 2³⁵. The denominator's
      --  derivative and the residues' numerators grow there with the thirteenth and fourteenth powers of the root,
      --  and the partial fractions must form the residues from them for every root at which polynomials are
      --  evaluated: a limit on those operands once made corners of a real print numerically unsafe. Where the pair
      --  would lie beyond 2³⁸ the closure mode is noise, and the evaluator is compiled without it, so that no
      --  coefficient however small can put a root out of range.
      Request      : constant Blend_Request := Quarter_Turn_Request;
      Plain        : constant Blend_Result := Create_Blend (Request);
      Chord        : constant Position_Offset := Request.Finish.Point - Request.Start.Point;
      Chord_Length : constant Length := abs Chord;
      Direction    : constant Position_Scale := Chord / Chord_Length;
      Exponents    : constant array (Positive range <>) of Natural :=
        [12, 20, 28, 34, 36, 37, 38, 39, 40, 45, 60, 100, 300, 1000];
      Boundary     : constant Natural := 38;
      --  The exponent at which the closure mode is at the ratio below which it is left out of the compiled chart.
      --  There the rounding of the chart's coefficients decides.

      Start_Jet, Finish_Jet                  : Scaled_Tangent_Jet;
      Candidate_Vector                       : Position_Scale;
      Candidate_Norm                         : Dimensionless;
      Frame                                  : Frame_Vector_Array;
      Start_Chart, Finish_Chart              : Chart_Jet_Array;
      Norm_OK, Frame_OK, Start_OK, Finish_OK : Boolean;
   begin
      T.Register;
      T.Assert (Plain.Kind = Blend_Success, "The quarter turn constructs: " & Plain.Kind'Image);
      Start_OK := Canonicalize_And_Validate_Jet (Request.Start.Jet, Chord_Length, Start_Jet);
      Finish_OK := Canonicalize_And_Validate_Jet (Request.Finish.Jet, Chord_Length, Finish_Jet);
      T.Assert (Start_OK and then Finish_OK, "The endpoint jets are canonical");
      if Plain.Kind /= Blend_Success or else not Start_OK or else not Finish_OK then
         return;
      end if;
      Candidate_Vector := Start_Jet (0) + Finish_Jet (0);
      Candidate_Norm := Safe_Norm (Candidate_Vector, Norm_OK);
      T.Assert (Norm_OK and then Candidate_Norm > 0.0, "The bisector is a frame direction");
      if not Norm_OK or else Candidate_Norm <= 0.0 then
         return;
      end if;
      Frame_OK := Complete_Frame (Candidate_Vector / Candidate_Norm, Start_Jet (0), Finish_Jet (0), Direction, Frame);
      if Frame_OK then
         Start_OK := Chart_From_Canonical_Jet (Frame, Start_Jet, Start_Chart);
         Finish_OK := Chart_From_Canonical_Jet (Frame, Finish_Jet, Finish_Chart);
      end if;
      T.Assert (Frame_OK and then Start_OK and then Finish_OK, "The bisector frame has a chart");
      if not Frame_OK or else not Start_OK or else not Finish_OK then
         return;
      end if;

      for Exponent of Exponents loop
         declare
            Chart_Step  : constant Dimensionless := abs (Finish_Chart (0) (1) - Start_Chart (0) (1));
            Far_Root    : constant Dimensionless := 2.0**Exponent;
            Coefficient : constant Dimensionless := 20.0 * Chart_Step / (256.0 * Far_Root);
            Name        : constant String := "A pole pair near 2 **" & Exponent'Image;
            --  The seed is taken as the closure's solution, so the chart keeps this coefficient. Its effect on the
            --  curve is far below the position budget.
            Built       : constant Candidate_Result :=
              Build_Candidate
                (Request,
                 Chord_Length,
                 Direction,
                 Frame,
                 Start_Chart,
                 Finish_Chart,
                 Plain.Curve.Warp_Factor,
                 (Valid  => True,
                  Lambda => Arc_Length (Plain.Curve) / Chord_Length,
                  C0     => [1 => Coefficient, others => 0.0]));
         begin
            T.Assert (Built.Status = Candidate_Success, Name & " compiles: " & Built.Status'Image);
            if Built.Status = Candidate_Success then
               declare
                  Cache   : Rational_Antiderivative renames Built.Curve.Evaluator_Data.Antiderivative_Cache;
                  Largest : Dimensionless := 0.0;
               begin
                  for Slot in 1 .. Cache.Real_Pole_Count + 2 * Cache.Pair_Count loop
                     Largest := Dimensionless'Max (Largest, abs Cache.Pole_Slots (Slot).Pole_Component);
                  end loop;
                  if Exponent < Boundary then
                     T.Assert
                       (Cache.Real_Pole_Count + 2 * Cache.Pair_Count = 16,
                        Name & " is among sixteen poles:" & Cache.Real_Pole_Count'Image & Cache.Pair_Count'Image);
                     T.Assert
                       (Largest >= 0.5 * Far_Root and then Largest <= 2.0 * Far_Root,
                        Name & " is where the leading coefficients put it:" & Largest'Image);
                  elsif Exponent > Boundary then
                     T.Assert
                       (Cache.Real_Pole_Count + 2 * Cache.Pair_Count = 14 and then Largest <= 4.0,
                        Name & " is left out of the fourteen poles:" & Cache.Pair_Count'Image & Largest'Image);
                  end if;
                  --  The seed is not the closure's solution for this coefficient, and the endpoint correction
                  --  which takes up the difference is part of this bound.
                  T.Assert
                    (Retained_Tangent_Error_Bound (Built.Curve) <= 4.0 * Coefficient + 1.0E-9,
                     Name & " leaves a small tangent error:" & Retained_Tangent_Error_Bound (Built.Curve)'Image);
                  Assert_Point_Close
                    (Point_At_Parameter (Built.Curve, 0.0),
                     Request.Start.Point,
                     0.0 * mm,
                     Name & " starts exactly",
                     T);
                  Assert_Point_Close
                    (Point_At_Parameter (Built.Curve, 1.0), Request.Finish.Point, 0.0 * mm, Name & " ends exactly", T);
                  Assert_Certificate_Covers_Dense_Samples (Built.Curve, Name, T);
               end;
            end if;
         end;
      end loop;
   end Test_Far_Pole_Compilation;

   procedure Test_Line_Corners_Always_Blend (T : in out Trendy_Test.Operation'Class) is
      --  Nothing proves that Create_Blend succeeds: its root finding and its certificates are numerical, and a
      --  failure of either is a status, not an error. This is the tested counterpart for the corners which a print
      --  is made of: two lines meeting at an angle, trimmed by lengths whose ratio is inside the supported 20:1, in
      --  any plane of the four axes, requested as the planner requests them. Every one must blend, with the selected
      --  warp, into a curve which keeps to the cone of its endpoint tangents. The ratios stop at 16:1 because at the
      --  limit itself the rounding of the request's coordinates decides which side of it a corner is on.
      use type Stereographic_Kernel.Certified_Geometry.Certificate_Kind;

      type Value_List is array (Positive range <>) of Dimensionless;
      Angles   : constant Value_List :=
        [0.5, 1.0, 2.0, 5.0, 10.0, 20.0, 30.0, 45.0, 60.0, 75.0, 90.0, 105.0, 120.0, 135.0, 150.0, 165.0, 175.0];
      Ratios   : constant Value_List := [0.0625, 0.2, 0.5, 1.0, 2.0, 5.0, 16.0];
      Headings : constant Value_List := [0.0, 17.0, 135.0, -80.0];
      Trims    : constant Value_List := [0.01, 1.0, 100.0];
      --  The incoming trim in millimetres.

      type Plane is record
         First, Second : Position_Scale;
      end record;
      Planes : constant array (Positive range <>) of Plane :=
        [(First => X_Unit, Second => Y_Unit),
         (First  => [X_Axis => 0.5, Y_Axis => 0.5, Z_Axis => 0.5, E_Axis => 0.5],
          Second => [X_Axis => 0.5, Y_Axis => -0.5, Z_Axis => 0.5, E_Axis => -0.5]),
         (First => [X_Axis => 0.6, Y_Axis => 0.0, Z_Axis => 0.0, E_Axis => 0.8], Second => Y_Unit)];
      --  Orthonormal pairs: the plane of the bed, one across all four axes, and one with extrusion along a leg.

      Corner  : constant Position := Make_Point (120.0 * mm, 87.5 * mm, 3.2 * mm, 41.0 * mm);
      Radians : constant Dimensionless := Dimensionless (Ada.Numerics.Pi) / 180.0;
      Count   : Natural := 0;
      Failed  : Natural := 0;
   begin
      T.Register;
      for P of Planes loop
         for Angle of Angles loop
            for Ratio of Ratios loop
               for Heading of Headings loop
                  for Trim of Trims loop
                     declare
                        Start_Tangent  : constant Position_Scale :=
                          P.First * Dimensionless_Math.Cos (Heading * Radians)
                          + P.Second * Dimensionless_Math.Sin (Heading * Radians);
                        Finish_Tangent : constant Position_Scale :=
                          P.First * Dimensionless_Math.Cos ((Heading + Angle) * Radians)
                          + P.Second * Dimensionless_Math.Sin ((Heading + Angle) * Radians);
                        Trim_In        : constant Length := Trim * mm;
                        Trim_Out       : constant Length := Ratio * Trim * mm;
                        Request        : constant Blend_Request :=
                          Make_Request
                            (Start                  => Corner - Start_Tangent * Trim_In,
                             Finish                 => Corner + Finish_Tangent * Trim_Out,
                             Start_Tangent          => Start_Tangent,
                             Finish_Tangent         => Finish_Tangent,
                             Maximum_Position_Error => 1.0E-3 * mm,
                             Maximum_Arc_Length     => Trim_In + Trim_Out,
                             Bulge                  => When_Unavoidable);
                        Result         : constant Blend_Result := Create_Blend (Request);
                        Name           : constant String :=
                          "Line corner of"
                          & Angle'Image
                          & " degrees, trims"
                          & Trim'Image
                          & " mm and"
                          & Ratio'Image
                          & " times it, heading"
                          & Heading'Image;
                     begin
                        Count := Count + 1;
                        if Result.Kind /= Blend_Success then
                           Failed := Failed + 1;
                           if Failed <= 20 then
                              T.Assert (False, Name & " blends: " & Result.Kind'Image);
                           end if;
                        elsif Uses_Fallback_Warp (Result.Curve)
                          or else
                            Stereographic_Kernel.Certified_Geometry.Kind (Geometry_Certificate (Result.Curve))
                            /= Stereographic_Kernel.Certified_Geometry.In_Cone
                        then
                           Failed := Failed + 1;
                           if Failed <= 20 then
                              T.Assert (False, Name & " stays in its cone with the selected warp");
                           end if;
                        end if;
                     end;
                  end loop;
               end loop;
            end loop;
         end loop;
      end loop;
      T.Assert (Failed = 0, "Every line corner blends:" & Failed'Image & " of" & Count'Image & " did not");
   end Test_Line_Corners_Always_Blend;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Chart_Lambda_Terms'Access,
         Test_Elementary_Bounds'Access,
         Test_Closure_On_Length_Cap'Access,
         Test_Flat_Line_Blend_Miss_Ratio'Access,
         Test_Strict_Bernstein_Nonnegative'Access,
         Test_Numeric_Check_Recovery'Access,
         Test_Bernstein_Cancellation'Access,
         Test_Bernstein_Product_Enclosures'Access,
         Test_Bernstein_Products'Access,
         Test_Interval_Multiplication_Sign_Cases'Access,
         Test_Complex_Pole_Primitive_Cancellation'Access,
         Test_Default_And_Zero_State'Access,
         Test_Request_Validation'Access,
         Test_Construction_Failure_Kinds'Access,
         Test_Curved_Corner_Warp_Fallback'Access,
         Test_Straight_Line'Access,
         Test_Quarter_Turn_And_Evaluator'Access,
         Test_Rounded_Quarter_Turn_Endpoint'Access,
         Test_Planar_Roundoff_Canonicalization'Access,
         Test_Non_Chord_Flat_Tangents'Access,
         Test_Bulge_Policies'Access,
         Test_Flat_End_Normal_Noise'Access,
         Test_Nonzero_Jets_And_Bounds'Access,
         Test_Saturated_Physical_Bounds'Access,
         Test_Ranged_And_Projected_Bounds'Access,
         Test_Supported_Asymmetric_Corners'Access,
         Test_Sampled_Tangent_Certificate'Access,
         Test_Pole_Derivative_Bounds'Access,
         Test_Conjugate_Root_Iteration'Access,
         Test_Far_Pole_Compilation'Access,
         Test_Line_Corners_Always_Blend'Access,
         Test_Pair_Primitive_Fast_Paths'Access,
         Test_Geometry_Zero_And_Degenerate_References'Access,
         Test_Geometry_Straight_And_Quarter_Turn'Access,
         Test_Geometry_Asymmetric_Mobius_Warps'Access,
         Test_Geometry_Widens_For_Position_Certificate'Access,
         Test_Geometry_Scale_And_Range'Access,
         Test_Uniform_Scaling'Access];
   end All_Tests;

end Prunt.Motion_Planner.Stereographic_Curves.Test;
