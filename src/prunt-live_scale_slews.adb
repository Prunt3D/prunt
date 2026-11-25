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

with Ada.Numerics.Generic_Elementary_Functions;

package body Prunt.Live_Scale_Slews is

   pragma Extensions_Allowed (On);

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   --  Why the timing keeps to the limits.
   --
   --  With the cursor at C, the curve's L-th derivative with respect to C is at most Kappa (L) times the room Rho at
   --  C: 1 + Overshoot - Sigma**2 for the speed scale and F * (1 + Overshoot) - Phi for the flow scale. The cursor's
   --  rate is at most R, and within a transition its I-th derivative is at most Q (I) = R * S_Max (I) / D**I, where D
   --  is the transition time, since no change of rate exceeds R. Faa di Bruno's formula then bounds the I-th time
   --  derivative of the scale by Rho * A (I), with A (I) a polynomial in the Kappas, R and the Qs, see Rate_Bounds.
   --
   --  For the speed scale, the executed K-th derivative of a coordinate is Sigma**K times the planned one, at most
   --  Sigma**K times its bound P (K), plus terms that each multiply a lower planned derivative, at most its bound, by
   --  a product of the scale's derivatives, each at most Rho times the matching A. It is to stay within 1 + Overshoot
   --  times P (K), which leaves 1 + Overshoot - Sigma**K of it, at least Rho for K >= 2, for the terms. Dividing every
   --  term by Rho, and bounding each Rho left over by 1 + Overshoot and each power of Sigma by 1.0, the sum of the
   --  terms over P (K), the load, must be at most 1.0, which no longer depends on where the cursor is: see Speed_Load.
   --
   --  For the flow scale, the executed E motion's K-th derivative is a sum over I of Binomial (K - 1, I) times Phi's
   --  I-th derivative times the K - I-th derivative of the E motion that the speed scale executes, whose lower
   --  derivatives the speed scale keeps within 1 + Overshoot times their bounds: see Flow_Load, whose load is the sum
   --  of the terms for I >= 1, over Rho, over P (K). With Phi = U * F and Sigma**2 = V, U and V in 0 .. 1, the
   --  executed K-th derivative is then at most F * P (K), E's limit, times
   --  U * V + U * (1 + Overshoot - V) * Speed + (1 + Overshoot - U) * Flow, with Speed and Flow the two loads. This is
   --  linear in each of U and V, so it is largest at a corner, and with Speed + Flow <= 1.0 it is at most
   --  1 + Overshoot at all four. The speed scale's timing therefore keeps E's load within E_Speed_Share and the flow
   --  scale's within the rest. E's loads stay the same when its bounds are all scaled by one factor, so E planned at
   --  1 / F of its limits, leaving room for F, would be given the same timing.
   --
   --  Each sum falls as R falls and as D grows, so Timing tries a range of ratios of D to 1 / R, finds the highest R
   --  for each, and keeps the one that pauses from full speed soonest.

   type Kappa_Array is array (1 .. 4) of Dimensionless;

   function Curve_Of (Kind : Scale_Kind; Maximum_Flow_Scale, Overshoot : Dimensionless) return Scale_Curve;
   --  Return the curve of the Kind of scale for the overshoot and the highest flow scale.

   function Curve_Of (Kind : Scale_Kind; Maximum_Flow_Scale, Overshoot : Dimensionless) return Scale_Curve is
      Room : constant Dimensionless := 1.0 + Overshoot;
   begin
      case Kind is
         when Speed_Scale =>
            declare
               Height : constant Dimensionless := Dimensionless_Math.Sqrt (Room);
            begin
               --  Sigma**2 is at most 1 + Overshoot, and Sigma is 1.0 at Cursor 0.0.
               return
                 (Kind      => Speed_Scale,
                  Overshoot => Overshoot,
                  Top       => 1.0,
                  Height    => Height,
                  Steepness => Dimensionless_Math.Arctanh (1.0 / Height));
            end;

         when Flow_Scale  =>
            --  Phi is F at Cursor 0.0 and 0.0 at 1.0.
            return
              (Kind      => Flow_Scale,
               Overshoot => Overshoot,
               Top       => Maximum_Flow_Scale,
               Height    => 1.0,
               Steepness => Dimensionless_Math.Log (Room / Overshoot));
      end case;
   end Curve_Of;

   function Curve_Kappas (Curve : Scale_Curve) return Kappa_Array;
   --  Return the Kappas of Curve. For the speed scale, the L-th derivative of A * Tanh (B * (1 - C)) is
   --  A * B**L * Poly (L) (U) * (1 - U**2) in size, with U = Tanh (B * (1 - C)) in 0 .. 1 / A and Poly (L) = 1,
   --  -2 * U, 6 * U**2 - 2 and 16 * U - 24 * U**3, and the room is A**2 * (1 - U**2), so Kappa (L) is B**L / A times
   --  the largest size of Poly (L) there. For the flow scale, the derivatives of Phi are -Lambda**L times its room
   --  exactly.

   function Curve_Kappas (Curve : Scale_Curve) return Kappa_Array is
   begin
      case Curve.Kind is
         when Speed_Scale =>
            declare
               U_Top   : constant Dimensionless := 1.0 / Curve.Height;
               U_Peak  : constant Dimensionless := Dimensionless_Math.Sqrt (2.0 / 9.0);
               --  Where 16 * U - 24 * U**3 peaks.
               Largest : constant Kappa_Array :=
                 [1.0,
                  2.0 * U_Top,
                  Dimensionless'Max (2.0, 6.0 * U_Top**2 - 2.0),
                  Dimensionless'Max
                    ((if U_Peak <= U_Top then 16.0 * U_Peak - 24.0 * U_Peak**3 else 0.0),
                     abs (16.0 * U_Top - 24.0 * U_Top**3))];
            begin
               return [for L in Kappa_Array'Range => Curve.Steepness**L / Curve.Height * Largest (L)];
            end;

         when Flow_Scale  =>
            return [for L in Kappa_Array'Range => Curve.Steepness**L];
      end case;
   end Curve_Kappas;

   Transition_Derivative_Max : constant array (1 .. 3) of Dimensionless :=
     [15.0 / 8.0, 10.0 / Dimensionless_Math.Sqrt (3.0), 60.0];
   --  The largest sizes of the first three derivatives of Transition_Step.

   function Transition_Step (X : Dimensionless) return Dimensionless
   is (X**3 * (10.0 + X * (-15.0 + 6.0 * X)));
   --  How much of a change of rate is done at X through the transition: a smooth step from 0.0 to 1.0 whose first
   --  two derivatives are zero at both ends, so the cursor's rate and its first two derivatives are continuous.

   function Transition_Distance (X : Dimensionless) return Dimensionless
   is (X**4 * (2.5 + X * (-3.0 + X)));
   --  The integral of Transition_Step from 0.0 to X, which is 0.5 at 1.0.

   Timing_Margin : constant := 1.001;
   --  Each timing is made this much slower than the bounds need, for the scales being sampled once per command.

   Transition_Ratios : constant array (1 .. 14) of Dimensionless :=
     [0.01, 0.02, 0.03, 0.05, 0.07, 0.1, 0.15, 0.2, 0.3, 0.5, 0.7, 1.0, 1.5, 2.0];
   --  The ratios of the transition time to 1 / Top_Rate that Timing tries.

   Shortest_Curve_Time : constant := 1.0E-6;
   --  In seconds: no top rate takes the cursor along its whole curve in less than this.

   type Rate_Bound_Array is array (1 .. 4) of Dimensionless;

   function Rate_Bounds (K : Kappa_Array; Curve_Time, Transition_Time : Dimensionless) return Rate_Bound_Array;
   --  Return A (1 .. 4), for times in seconds, for a curve with Kappas K, a top rate of 1 / Curve_Time and a
   --  transition time of Transition_Time.

   function Rate_Bounds (K : Kappa_Array; Curve_Time, Transition_Time : Dimensionless) return Rate_Bound_Array is
      R  : constant Dimensionless := 1.0 / Curve_Time;
      Q1 : constant Dimensionless := R * Transition_Derivative_Max (1) / Transition_Time;
      Q2 : constant Dimensionless := R * Transition_Derivative_Max (2) / Transition_Time**2;
      Q3 : constant Dimensionless := R * Transition_Derivative_Max (3) / Transition_Time**3;
   begin
      --  Faa di Bruno's formula for the derivatives of Curve (C (t)), with the derivatives of C at most R, Q1, Q2 and
      --  Q3 in size.
      return
        [K (1) * R,
         K (2) * R**2 + K (1) * Q1,
         K (3) * R**3 + 3.0 * K (2) * R * Q1 + K (1) * Q2,
         K (4) * R**4 + 6.0 * K (3) * R**2 * Q1 + K (2) * (4.0 * R * Q2 + 3.0 * Q1**2) + K (1) * Q3];
   end Rate_Bounds;

   type Order_Filter is range 0 .. 5;
   --  An executed derivative, from 2 for acceleration to 5 for crackle, whose terms alone a load is for, or 0 for
   --  every one.

   function Speed_Load
     (Bounds : Derivative_Bounds; A : Rate_Bound_Array; Room : Dimensionless; Only : Order_Filter := 0)
      return Dimensionless;
   --  Return the largest, over the executed derivatives from acceleration up, of the sum of the terms that the speed
   --  scale adds to it over the room, over its planned bound, for a coordinate with these planned bounds and a room of
   --  at most Room, 1 + Overshoot. At most 1.0 keeps to the limits and the overshoot.

   function Speed_Load
     (Bounds : Derivative_Bounds; A : Rate_Bound_Array; Room : Dimensionless; Only : Order_Filter := 0)
      return Dimensionless
   is
      P      : Derivative_Bounds renames Bounds;
      E      : Dimensionless renames Room;
      Totals : constant array (Derivative_Order range 2 .. 5) of Dimensionless :=
        [2 => P (1) * A (1),
         3 => P (2) * 3.0 * A (1) + P (1) * A (2),
         4 => P (3) * 6.0 * A (1) + P (2) * (4.0 * A (2) + 3.0 * E * A (1)**2) + P (1) * A (3),
         5 =>
           P (4) * 10.0 * A (1) + P (3) * (10.0 * A (2) + 15.0 * E * A (1)**2)
           + P (2) * (5.0 * A (3) + 10.0 * E * A (1) * A (2))
           + P (1) * A (4)];
      --  The partial Bell polynomials of Faa di Bruno's formula for P (Tau (t)) with Tau' = Sigma, without their
      --  Sigma**K term, each power of Sigma bounded by 1.0 and each derivative of Sigma by Rho * A, divided by Rho.
      Worst  : Dimensionless := 0.0;
   begin
      for K in Totals'Range loop
         if P (K) > 0.0 and then (Only = 0 or else Order_Filter (K) = Only) then
            Worst := Dimensionless'Max (Worst, Totals (K) / P (K));
         end if;
      end loop;
      return Worst;
   end Speed_Load;

   function Flow_Load
     (Bounds : Derivative_Bounds; A : Rate_Bound_Array; Room : Dimensionless; Only : Order_Filter := 0)
      return Dimensionless;
   --  Return the same for the flow scale and E, with Bounds the planned bounds of E, whose executed derivatives from
   --  acceleration up the speed scale keeps within Room times them.

   function Flow_Load
     (Bounds : Derivative_Bounds; A : Rate_Bound_Array; Room : Dimensionless; Only : Order_Filter := 0)
      return Dimensionless
   is
      P      : Derivative_Bounds renames Bounds;
      Y      : constant Derivative_Bounds :=
        [for Order in Derivative_Order => (if Order = Derivative_Order'First then P (Order) else Room * P (Order))];
      --  Bounds on the E motion that the speed scale executes.
      Totals : constant array (Derivative_Order range 2 .. 5) of Dimensionless :=
        [2 => A (1) * Y (1),
         3 => 2.0 * A (1) * Y (2) + A (2) * Y (1),
         4 => 3.0 * A (1) * Y (3) + 3.0 * A (2) * Y (2) + A (3) * Y (1),
         5 => 4.0 * A (1) * Y (4) + 6.0 * A (2) * Y (3) + 4.0 * A (3) * Y (2) + A (4) * Y (1)];
      --  Leibniz's rule: Binomial (K - 1, I) times Phi's I-th derivative times the executed E motion's K - I-th.
      Worst  : Dimensionless := 0.0;
   begin
      for K in Totals'Range loop
         if P (K) > 0.0 and then (Only = 0 or else Order_Filter (K) = Only) then
            Worst := Dimensionless'Max (Worst, Totals (K) / P (K));
         end if;
      end loop;
      return Worst;
   end Flow_Load;

   function Load
     (Limits          : Slew_Limits;
      Kind            : Scale_Kind;
      K               : Kappa_Array;
      Curve_Time      : Dimensionless;
      Transition_Time : Dimensionless;
      Only            : Order_Filter) return Dimensionless;
   --  Return the largest load over every coordinate that the Kind of scale, whose curve has Kappas K, moves, each
   --  over the share of the room that the scale has of it.

   function Load
     (Limits          : Slew_Limits;
      Kind            : Scale_Kind;
      K               : Kappa_Array;
      Curve_Time      : Dimensionless;
      Transition_Time : Dimensionless;
      Only            : Order_Filter) return Dimensionless
   is
      A     : constant Rate_Bound_Array := Rate_Bounds (K, Curve_Time, Transition_Time);
      Room  : constant Dimensionless := 1.0 + Limits.Overshoot;
      Worst : Dimensionless := 0.0;
   begin
      case Kind is
         when Speed_Scale =>
            for Axis in Axis_Name loop
               if Limits.Axial (Axis) (1) > 0.0 then
                  Worst :=
                    Dimensionless'Max
                      (Worst,
                       Speed_Load (Limits.Axial (Axis), A, Room, Only)
                       / (if Axis = E_Axis then E_Speed_Share else 1.0));
               end if;
            end loop;
            if Limits.Tangential (1) > 0.0 then
               Worst := Dimensionless'Max (Worst, Speed_Load (Limits.Tangential, A, Room, Only));
            end if;

         when Flow_Scale  =>
            if Limits.Axial (E_Axis) (1) > 0.0 then
               Worst := Flow_Load (Limits.Axial (E_Axis), A, Room, Only) / (1.0 - E_Speed_Share);
            end if;
      end case;
      return Worst;
   end Load;

   function Tightened (Bounds : Derivative_Bounds) return Derivative_Bounds;
   --  Return Bounds with each bound lowered to what the bounds on either side of it imply, if that is lower.

   function Tightened (Bounds : Derivative_Bounds) return Derivative_Bounds is
      Result : Derivative_Bounds := Bounds;
   begin
      --  Landau's inequality: a function on the whole line whose size is at most A and whose second derivative's is at
      --  most C has a first derivative no larger than Sqrt (2 * A * C). A planned run is at rest before and after, so
      --  each of its derivatives is such a function. This gives a disabled limit, which the planner caps at 1.0E24,
      --  the bound that the limits next to it imply.
      for Sweep in 1 .. 8 loop
         for Order in Derivative_Order range 2 .. Derivative_Order'Last - 1 loop
            Result (Order) :=
              Dimensionless'Min
                (Result (Order), Dimensionless_Math.Sqrt (2.0 * Result (Order - 1) * Result (Order + 1)));
         end loop;
      end loop;
      return Result;
   end Tightened;

   function Planned_Slew_Limits
     (Params : Motion_Planner.Kinematic_Parameters; Maximum_Flow_Scale, Overshoot : Dimensionless) return Slew_Limits
   is
      Result        : Slew_Limits;
      Fastest_Axis  : Dimensionless := 0.0;
      Squares       : Dimensionless := 0.0;
      Path_Velocity : Dimensionless := Params.Tangential_Velocity_Max / (mm / s);
   begin
      for Axis in Axis_Name loop
         Result.Axial (Axis) :=
           Tightened
             ([Params.Axial_Velocity_Maxes (Axis) / (mm / s),
               Params.Axial_Acceleration_Maxes (Axis) / (mm / s**2),
               Params.Axial_Jerk_Maxes (Axis) / (mm / s**3),
               Params.Axial_Snap_Maxes (Axis) / (mm / s**4),
               Params.Axial_Crackle_Maxes (Axis) / (mm / s**5)]);
         Fastest_Axis := Dimensionless'Max (Fastest_Axis, Result.Axial (Axis) (1));
      end loop;

      --  Every axis at its velocity limit at once bounds the speed along the path, however the planner measures it.
      if Fastest_Axis > 0.0 then
         for Axis in Axis_Name loop
            Squares := @ + (Result.Axial (Axis) (1) / Fastest_Axis)**2;
         end loop;
         Path_Velocity := Dimensionless'Min (Path_Velocity, Fastest_Axis * Dimensionless_Math.Sqrt (Squares));
      end if;

      Result.Tangential :=
        Tightened
          ([Path_Velocity,
            Params.Tangential_Acceleration_Max / (mm / s**2),
            Params.Tangential_Jerk_Max / (mm / s**3),
            Params.Tangential_Snap_Max / (mm / s**4),
            Params.Tangential_Crackle_Max / (mm / s**5)]);
      Result.Maximum_Flow_Scale := Maximum_Flow_Scale;
      Result.Overshoot := Overshoot;
      return Result;
   end Planned_Slew_Limits;

   function Timing_For (Limits : Slew_Limits; Kind : Scale_Kind; Only : Order_Filter) return Slew_Timing;
   --  Return the timing as Timing does, for the terms of the Only executed derivative, or of every one for 0.

   function Timing (Limits : Slew_Limits; Kind : Scale_Kind) return Slew_Timing
   is (Timing_For (Limits, Kind, 0));

   function Timing_For (Limits : Slew_Limits; Kind : Scale_Kind; Only : Order_Filter) return Slew_Timing is
      Curve           : constant Scale_Curve := Curve_Of (Kind, Limits.Maximum_Flow_Scale, Limits.Overshoot);
      K               : constant Kappa_Array := Curve_Kappas (Curve);
      Best_Total      : Dimensionless := Dimensionless'Last;
      Best_Curve      : Dimensionless := Shortest_Curve_Time;
      Best_Transition : Dimensionless := Transition_Ratios (Transition_Ratios'First) * Shortest_Curve_Time;
   begin
      for Ratio of Transition_Ratios loop
         declare
            function Fits (Curve_Time : Dimensionless) return Boolean
            is (Load (Limits, Kind, K, Curve_Time, Ratio * Curve_Time, Only) <= 1.0);

            Low  : Dimensionless := Shortest_Curve_Time;
            High : Dimensionless := 1.0;
         begin
            if Fits (Low) then
               High := Low;
            else
               --  The load falls as the curve time grows: find Fits (High) with not Fits (Low), then close in on the
               --  edge. The curve time stays within Shortest_Curve_Time .. 2**100 s, where the load cannot overflow.
               for Doubling in 1 .. 100 loop
                  exit when Fits (High);
                  Low := High;
                  High := 2.0 * High;
               end loop;
               for Step in 1 .. 40 loop
                  declare
                     Middle : constant Dimensionless := Dimensionless_Math.Sqrt (Low * High);
                  begin
                     if Fits (Middle) then
                        High := Middle;
                     else
                        Low := Middle;
                     end if;
                  end;
               end loop;
            end if;

            if High * (1.0 + Ratio) < Best_Total then
               Best_Total := High * (1.0 + Ratio);
               Best_Curve := High;
               Best_Transition := Ratio * High;
            end if;
         end;
      end loop;

      return
        (Curve      => Curve,
         Top_Rate   => 1.0 / (Timing_Margin * Best_Curve * s),
         Transition => Timing_Margin * Best_Transition * s);
   end Timing_For;

   function Full_Slew_Time (Timing : Slew_Timing) return Time
   is (1.0 / Timing.Top_Rate + Timing.Transition);

   function Transition_Time (Timing : Slew_Timing) return Time
   is (Timing.Transition);

   function Slowest_Limit (Limits : Slew_Limits; Kind : Scale_Kind) return Slew_Cause is
      Result  : Slew_Cause := (Coordinate => (Kind => Axis_Coordinate, Axis => E_Axis), Order => Acceleration_Order);
      Longest : Time := -1.0 * s;

      procedure Try (Alone : Slew_Limits; Coordinate : Slew_Coordinate);
      --  Keep Coordinate, with the limit of it that needs the longest time, if that is longer than any so far.

      procedure Try (Alone : Slew_Limits; Coordinate : Slew_Coordinate) is
      begin
         for Order in Limit_Order loop
            declare
               Needed : constant Time :=
                 Full_Slew_Time (Timing_For (Alone, Kind, Order_Filter (Limit_Order'Pos (Order) + 2)));
            begin
               if Needed > Longest then
                  Longest := Needed;
                  Result := (Coordinate => Coordinate, Order => Order);
               end if;
            end;
         end loop;
      end Try;
   begin
      for Axis in Axis_Name loop
         if Kind = Speed_Scale or else Axis = E_Axis then
            declare
               Alone : Slew_Limits :=
                 (Maximum_Flow_Scale => Limits.Maximum_Flow_Scale, Overshoot => Limits.Overshoot, others => <>);
            begin
               Alone.Axial (Axis) := Limits.Axial (Axis);
               Try (Alone, (Kind => Axis_Coordinate, Axis => Axis));
            end;
         end if;
      end loop;

      if Kind = Speed_Scale then
         Try
           ((Tangential         => Limits.Tangential,
             Maximum_Flow_Scale => Limits.Maximum_Flow_Scale,
             Overshoot          => Limits.Overshoot,
             others             => <>),
            (Kind => Path_Coordinate));
      end if;
      return Result;
   end Slowest_Limit;

   function Curve_Value (Curve : Scale_Curve; Position : Dimensionless) return Dimensionless;
   --  Return the scale at Position along Curve: exactly Curve.Top at 0.0 and 0.0 at 1.0.

   function Curve_Value (Curve : Scale_Curve; Position : Dimensionless) return Dimensionless is
   begin
      if Position <= 0.0 then
         return Curve.Top;
      elsif Position >= 1.0 then
         return 0.0;
      end if;

      case Curve.Kind is
         when Speed_Scale =>
            return Curve.Height * Dimensionless_Math.Tanh (Curve.Steepness * (1.0 - Position));

         when Flow_Scale  =>
            return
              Dimensionless'Max
                (0.0,
                 Curve.Top * (1.0 + Curve.Overshoot)
                 - Curve.Top * Curve.Overshoot * Dimensionless_Math.Exp (Curve.Steepness * Position));
      end case;
   end Curve_Value;

   function Curve_Position (Curve : Scale_Curve; Value : Dimensionless) return Dimensionless;
   --  Return the position along Curve of a scale of Value, from 0.0 at Curve.Top or above to 1.0 at 0.0.

   function Curve_Position (Curve : Scale_Curve; Value : Dimensionless) return Dimensionless is
   begin
      if Value >= Curve.Top then
         return 0.0;
      elsif Value <= 0.0 then
         return 1.0;
      end if;

      case Curve.Kind is
         when Speed_Scale =>
            return 1.0 - Dimensionless_Math.Arctanh (Value / Curve.Height) / Curve.Steepness;

         when Flow_Scale  =>
            return
              Dimensionless'Min
                (1.0,
                 Dimensionless'Max
                   (0.0,
                    Dimensionless_Math.Log
                      ((Curve.Top * (1.0 + Curve.Overshoot) - Value) / (Curve.Top * Curve.Overshoot))
                    / Curve.Steepness));
      end case;
   end Curve_Position;

   function At_Rest (Timing : Slew_Timing; Value : Dimensionless) return Scale_Cursor is
      Wanted   : constant Dimensionless := Dimensionless'Min (Value, Timing.Curve.Top);
      Position : constant Dimensionless := Curve_Position (Timing.Curve, Wanted);
   begin
      return
        (Timing          => Timing,
         Segments        => [others => <>],
         Segment_Count   => 0,
         Commands        => 0,
         Position        => Position,
         Rate            => 0.0 * hertz,
         In_Transition   => False,
         Target_Position => Position,
         Target_Value    => Wanted,
         Current_Value   => Wanted);
   end At_Rest;

   procedure Follow_Plan (Cursor : in out Scale_Cursor; Now : Time);
   --  Set the cursor's position and rate, and whether it is in a transition, at Now into its plan. Once Now has
   --  passed the plan's end, the plan ends with the cursor at rest at its end.

   procedure Follow_Plan (Cursor : in out Scale_Cursor; Now : Time) is
   begin
      for I in 1 .. Cursor.Segment_Count loop
         declare
            Segment : Rate_Segment renames Cursor.Segments (I);
            Into    : constant Time := Now - Segment.Start;
         begin
            if Into < Segment.Length then
               Cursor.In_Transition := Segment.From_Rate /= Segment.To_Rate;
               if Cursor.In_Transition then
                  declare
                     X      : constant Dimensionless := Into / Segment.Length;
                     Change : constant Frequency := Segment.To_Rate - Segment.From_Rate;
                  begin
                     Cursor.Rate := Segment.From_Rate + Change * Transition_Step (X);
                     Cursor.Position :=
                       Segment.From_Position + Segment.From_Rate * Into
                       + Change * Segment.Length * Transition_Distance (X);
                  end;
               else
                  Cursor.Rate := Segment.From_Rate;
                  Cursor.Position := Segment.From_Position + Segment.From_Rate * Into;
               end if;
               Cursor.Position := Dimensionless'Max (0.0, Dimensionless'Min (1.0, Cursor.Position));
               return;
            end if;
         end;
      end loop;

      Cursor.Segment_Count := 0;
      Cursor.Commands := 0;
      Cursor.Position := Cursor.Target_Position;
      Cursor.Rate := 0.0 * hertz;
      Cursor.In_Transition := False;
   end Follow_Plan;

   procedure Plan (Cursor : in out Scale_Cursor; Target_Position : Dimensionless);
   --  Replace the cursor's plan with one that takes it from where it is, at rest or moving at a constant rate, to rest
   --  at Target_Position, starting now.

   procedure Plan (Cursor : in out Scale_Cursor; Target_Position : Dimensionless) is
      Top      : constant Frequency := Cursor.Timing.Top_Rate;
      D        : constant Time := Cursor.Timing.Transition;
      Count    : Natural range 0 .. 4 := 0;
      Start    : Time := 0.0 * s;
      Position : Dimensionless := Cursor.Position;
      Rate     : Frequency := Cursor.Rate;

      procedure Add (Length : Time; To_Rate : Frequency);
      --  Append a segment of Length from the current rate to To_Rate, a transition, or a cruise if they are equal.

      procedure Add (Length : Time; To_Rate : Frequency) is
      begin
         if Length <= 0.0 * s then
            return;
         end if;
         Count := Count + 1;
         Cursor.Segments (Count) :=
           (Start => Start, Length => Length, From_Rate => Rate, To_Rate => To_Rate, From_Position => Position);
         Position := Position + (Rate + To_Rate) * Length / 2.0;
         Start := Start + Length;
         Rate := To_Rate;
      end Add;

      function Signed (Size : Frequency; Toward : Dimensionless) return Frequency
      is (if Toward < 0.0 then -Size else Size);
   begin
      if Rate /= 0.0 * hertz then
         declare
            Distance : constant Dimensionless := Target_Position - Position;
            Speed    : constant Frequency := abs Rate;
            Stopping : constant Dimensionless := Speed * D / 2.0;
            --  How far the cursor goes while it slows to a stop.
         begin
            if (Distance > 0.0) = (Rate > 0.0 * hertz) and then abs Distance >= Stopping then
               --  Keep moving towards the target, faster if there is room for that, and stop at it.
               if Speed < Top and then abs Distance >= (Speed + Top) * D / 2.0 + Top * D / 2.0 then
                  Add (D, Signed (Top, Distance));
                  Add ((abs Distance - (Speed + Top) * D / 2.0 - Top * D / 2.0) / Top, Rate);
               elsif Speed < Top and then abs Distance >= 1.5 * Speed * D then
                  Add (D, Signed (abs Distance / D - Speed / 2.0, Distance));
               else
                  Add ((abs Distance - Stopping) / Speed, Rate);
               end if;
               Add (D, 0.0 * hertz);
               Cursor.Segment_Count := Count;
               Cursor.Target_Position := Target_Position;
               Cursor.Commands := 0;
               return;
            end if;

            --  Moving away from the target, or too close to it to stop there: come to a stop first.
            Add (D, 0.0 * hertz);
         end;
      end if;

      declare
         Distance : constant Dimensionless := Target_Position - Position;
      begin
         if Distance /= 0.0 then
            declare
               Peak : constant Frequency := Frequency'Min (Top, abs Distance / D);
            begin
               Add (D, Signed (Peak, Distance));
               Add ((abs Distance - Peak * D) / Peak, Rate);
               Add (D, 0.0 * hertz);
            end;
         end if;
      end;

      Cursor.Segment_Count := Count;
      Cursor.Target_Position := Target_Position;
      Cursor.Commands := 0;
   end Plan;

   procedure Advance (Cursor : in out Scale_Cursor; Target : Dimensionless; Step : Time) is
      Wanted : constant Dimensionless := Dimensionless'Min (Target, Cursor.Timing.Curve.Top);
   begin
      --  A new target is planned for from where the cursor was for the previous command, so that it moves towards it
      --  from this command on.
      if Wanted /= Cursor.Target_Value and then not Cursor.In_Transition then
         Cursor.Target_Value := Wanted;
         Plan (Cursor, Curve_Position (Cursor.Timing.Curve, Wanted));
      end if;

      if Cursor.Segment_Count > 0 then
         Cursor.Commands := Cursor.Commands + 1;
         Follow_Plan (Cursor, Dimensionless (Cursor.Commands) * Step);
      end if;

      Cursor.Current_Value :=
        (if Cursor.Segment_Count = 0
         then Cursor.Target_Value
         else Curve_Value (Cursor.Timing.Curve, Cursor.Position));
   end Advance;

   function Value (Cursor : Scale_Cursor) return Dimensionless
   is (Cursor.Current_Value);

   function Is_At_Rest (Cursor : Scale_Cursor) return Boolean
   is (Cursor.Segment_Count = 0);

end Prunt.Live_Scale_Slews;
