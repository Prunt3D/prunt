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

pragma Style_Checks ("-s");
--  Lemmas are declared by their bodies, where they are proved: a separate declaration would only repeat them.
pragma Warnings ("F");
--  A lemma can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile. The
--  ghost code among them computes with exact rationals and would be far too slow to run.

with Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Rounding;
with Prunt.Motion_Planner.Trajectory.Rounding.Relative; use Prunt.Motion_Planner.Trajectory.Rounding.Relative;

package body Prunt.Motion_Planner.Trajectory.Solvers.Completeness
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  How the proofs go
   --
   --  As in Certificates.Validity, a lemma about floating-point values calls the rounding lemma of each operation
   --  and then lemmas over reals only, whose parameters are the reals which the values denote. Every step over
   --  reals is linear, or one product of two unknowns. The absolute parts of the bounds, which come from products
   --  that underflow, are named numbers far below anything which a regular request can notice: its distance is at
   --  least 2**-80 mm and its peak at least 2**-200 mm/s.
   --
   --  Write Vs, Pr and Ve for the starting speed, the peak which the ramps were solved for and the end speed, GA
   --  and G for the changes of speed of the exact acceleration and deceleration ramps, and TA and TB for their
   --  durations. The solves put GA within Change_Slack of Pr - Vs and G within it of Pr - Ve. Profile_Is_Valid
   --  computes the peak again from the acceleration ramp, and the final speed and the distance of the
   --  deceleration ramp from that peak, which is within Near_Slack of Pr: so the final speed is within twice
   --  that of Ve, and the distance of the deceleration ramp moves by Near_Slack of Pr * TB, which is at most
   --  about twice that distance. The coast was computed with the distance of the deceleration ramp from Pr.
   ------------------------------------------------------------------------------------------------------------------

   One_Unit : constant := 2.0**(-52);
   --  Accuracy.N_1: the relative bound of one rounded operation.

   Regular_Time   : constant := 2.0**16;
   Regular_Time_2 : constant := 2.0**32;
   Regular_Time_3 : constant := 2.0**48;
   Regular_Time_4 : constant := 2.0**64;
   --  The time within which each limit alone reaches the highest speed of a regular request, and its powers.

   Limit_Floor : constant := 2.0**(-80);
   Limit_Top   : constant := 2.0**80;
   --  The reals which the bounds of the proved domain of the solvers denote.

   Change_Slack   : constant := 2.0**(-32) + 2.0**(-50);
   Change_Residue : constant := 2.0**(-699);
   --  How far the change of speed of a solved ramp is from the exact difference of the two speeds: the tolerance
   --  of the solve and the rounding of the difference which it was solved for.

   Reached_Slack : constant := 2.0**(-33);
   --  How far, relatively, a peak which reaches its limit can be below it.

   Span_Slack  : constant := 2.0**(-30);
   Span_Factor : constant := (1.0 - Reached_Slack) * (1.0 + Span_Slack);
   Span_Top    : constant := Regular_Time + Span_Slack * Regular_Time;
   --  How far a span of a ramp for a regular request can be above Regular_Time, and the span which that gives.

   Day : constant := 86_400.0;

   Peak_Floor : constant := 2.0**(-200);
   --  The real which Peak_Min denotes.

   Near_Slack : constant := 2.0**(-32) + 2.0**(-42);
   --  How far, relatively, the peak which Profile_Is_Valid computes is from the peak which the ramps were solved
   --  for.

   Speed_Slack : constant := 2.0**(-31) + 2.0**(-40);
   --  How far the final speed which it computes is from the end speed, as a fraction of the peak.

   Tolerance_Below : constant := 1.0E-9 * (1.0 - 2.0**(-53));
   --  The floating-point tolerance of the check, the literal 1.0E-9, denotes no less than this.

   Passing_Slack : constant := 1.0E-9 * (1.0 - 2.0**(-50));
   --  Two reals which are no further apart than this fraction of the scale, less Three_Eta, pass a comparison of
   --  the check.

   Three_Eta : constant := 3.0 * 2.0**(-1075);

   Duration_Top : constant := 2.0**21;
   --  No ramp for a regular request lasts longer, in seconds.

   Half_Less : constant := 0.5 - 2.0**(-30);
   --  The distance of a deceleration ramp is at least this fraction of its peak times its duration.

   Reach_Residue : constant := 2.0**(-598);
   Shift_Slack   : constant := Near_Slack + 2.0**(-42);
   Shift_Residue : constant := 2.0**(-597);
   --  How far the distance of the deceleration ramp from the computed peak is from its distance from the peak
   --  solved for, as a fraction of that peak times the duration of the ramp.

   Remainder_Slack : constant := 2.0**(-51);
   --  The rounding of the two differences which leave the remainder, as a fraction of the distance.

   Coast_Term_Slack : constant := Near_Slack + 2.0**(-45);
   --  How far the product of the computed peak and the coast is from what the ramps leave of the distance.

   Distance_Floor : constant := 2.0**(-80);
   Distance_Top   : constant := 2.0**80;

   Reach_Slack : constant := 2.0**(-31);

   Peak_Bound      : constant Dimensioned_Float := 2#1.0#E500;
   Near_Peak_Max   : constant Dimensioned_Float := 2#1.0#E81;
   Check_Value_Max : constant Dimensioned_Float := 2#1.0#E1000;
   --  Magnitudes of the floating-point values of the check, without dimensions.

   Near_Peak_Top : constant Velocity := Velocity (2#1.0#E81);
   --  Near_Peak_Max as a speed.

   ------------------------------------------------------------------------------------------------------------------
   --  Floating-point values and the reals which they denote
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Negation (F : Dimensioned_Float) with Post => R (-F) = 0.0 - R (F) is
   begin
      null;
   end Lemma_Negation;

   procedure Lemma_Limit_Range (F : Dimensioned_Float)
   with Pre => F >= 2#1.0#E-80 and then F <= 2#1.0#E80, Post => R (F) >= Limit_Floor and then R (F) <= Limit_Top
   is
      Lo : constant Dimensioned_Float := 2#1.0#E-80;
      Hi : constant Dimensioned_Float := 2#1.0#E80;
   begin
      Rounding.Lemma_Order (Lo, F);
      Rounding.Lemma_Order (F, Hi);
      pragma Assert (R (Lo) = Limit_Floor);
      pragma Assert (R (Hi) = Limit_Top);
   end Lemma_Limit_Range;
   --  A limit, or a distance, of the proved domain.

   procedure Lemma_Speed_Range (F : Dimensioned_Float)
   with Pre => F >= 0.0 and then F <= 2#1.0#E80, Post => R (F) >= 0.0 and then R (F) <= Limit_Top
   is
      Hi : constant Dimensioned_Float := 2#1.0#E80;
   begin
      Rounding.Lemma_Nonnegative (F);
      Rounding.Lemma_Order (F, Hi);
      pragma Assert (R (Hi) = Limit_Top);
   end Lemma_Speed_Range;

   procedure Lemma_Short_Time (F : Dimensioned_Float)
   with Pre => F >= 0.0 and then F <= 2#1.0#E17, Post => R (F) >= 0.0 and then R (F) <= 2.0 * Regular_Time
   is
      Hi : constant Dimensioned_Float := 2#1.0#E17;
   begin
      Rounding.Lemma_Nonnegative (F);
      Rounding.Lemma_Order (F, Hi);
      pragma Assert (R (Hi) = 2.0 * Regular_Time);
   end Lemma_Short_Time;
   --  A phase time of a short ramp.

   procedure Lemma_Tolerance_Below with Post => R (1.0E-9) >= Tolerance_Below is
   begin
      null;
   end Lemma_Tolerance_Below;
   --  The tolerance of the check as a floating-point number is 1.0E-9 rounded to nearest.

   ------------------------------------------------------------------------------------------------------------------
   --  The snap peak of a prepared solver
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Snap_Is_Reached (Solver : Delta_V_Solver; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle) is
   begin
      if Solver.Region in Region_1 | Region_2 then
         Rounding.Lemma_Same (Solver.Cm, Cm);
         Rounding.Lemma_Same (Solver.T1, Solver.Snap_Over_Crackle);
         pragma Assert (About (R (Cm) * R (Solver.Snap_Over_Crackle), R (Sm), One_Unit));
         Lemma_About_Weaken (R (Cm) * R (Solver.Snap_Over_Crackle), R (Sm), One_Unit, Region_Tolerance);
         pragma Assert (Snap_Peak (Solver.Cm, Solver.T1) = R (Cm) * R (Solver.Snap_Over_Crackle));
      end if;
   end Lemma_Snap_Is_Reached;

   procedure Lemma_Snap_Reached_Set (Before, After : Delta_V_Solver; Sm : Snap) is
   begin
      Rounding.Lemma_Same (After.Cm, Before.Cm);
      Rounding.Lemma_Same (After.T1, Before.T1);
      pragma Assert (Snap_Peak (After.Cm, After.T1) = Snap_Peak (Before.Cm, Before.T1));
   end Lemma_Snap_Reached_Set;

   ------------------------------------------------------------------------------------------------------------------
   --  The change of speed which a ramp was solved for
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Change_Is_Near (From, To : Velocity)
   with
     Pre  => From >= No_Speed and then From <= To and then To <= Speed_Max,
     Post =>
       R (From) >= 0.0
       and then R (From) <= R (To)
       and then R (To) <= Limit_Top
       and then R (abs (From - To)) >= 0.0
       and then abs (R (abs (From - To)) - (R (To) - R (From))) <= Epsilon * (R (To) - R (From)) + Eta
   is
   begin
      Float_Lemmas.Lemma_Rounding_Error_Sub (From, To);
      Rounding.Lemma_Magnitude (From - To);
      Rounding.Lemma_Order (From, To);
      Lemma_Speed_Range (From);
      Lemma_Speed_Range (To);
   end Lemma_Change_Is_Near;
   --  The difference of two speeds as it is rounded.

   procedure Lemma_Real_Change (V, Lo, Hi, G : Real)
   with
     Pre  =>
       Lo >= 0.0
       and then Lo <= Hi
       and then V >= 0.0
       and then abs (V - (Hi - Lo)) <= Epsilon * (Hi - Lo) + Eta
       and then G <= V + Solved_Tolerance * V + Gain_Residue
       and then G >= V - Solved_Tolerance * V - Gain_Residue,
     Post => abs (G - (Hi - Lo)) <= Change_Slack * (Hi - Lo) + Change_Residue
   is
   begin
      null;
   end Lemma_Real_Change;
   --  A gain which is the rounded difference to Solved_Tolerance is the exact difference to Change_Slack.

   procedure Lemma_Real_Change_Above (V, Lo, Hi, G, M : Real)
   with
     Pre  =>
       Lo >= 0.0
       and then Lo <= Hi
       and then Hi <= M
       and then V >= 0.0
       and then abs (V - (Hi - Lo)) <= Epsilon * (Hi - Lo) + Eta
       and then G <= V + Solved_Tolerance * V + Gain_Residue,
     Post => G <= M + Change_Slack * M + Change_Residue
   is
   begin
      null;
   end Lemma_Real_Change_Above;
   --  A gain which is at most the rounded difference of two speeds up to M is little more than M.

   ------------------------------------------------------------------------------------------------------------------
   --  The spans of a ramp for a regular request
   --
   --  X is a power of a span, Y the same power of Regular_Time, L the limit which the ramp reaches, times the
   --  constant of the span, and Coef the peak of the ramp which reaches that limit, times the same constant.
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Scaled_Product (L, Y : Real)
   with Post => (L - Reached_Slack * L) * (Y + Span_Slack * Y) = Span_Factor * (L * Y)
   is
   begin
      null;
   end Lemma_Scaled_Product;

   procedure Lemma_Real_Span_Bound (X, Y, L, Coef, G, M : Real)
   with
     Pre  =>
       X >= 0.0
       and then Y >= 1.0
       and then L >= Limit_Floor
       and then Coef >= L - Reached_Slack * L
       and then Coef * X <= G
       and then M >= 0.0
       and then G <= M + Change_Slack * M + Change_Residue
       and then M <= L * Y,
     Post => At_Most (X, Y, Span_Slack)
   is
      LY  : constant Real := L * Y;
      Low : constant Real := L - Reached_Slack * L;
   begin
      Lemma_Product_Monotone (Limit_Floor, L, 1.0, Y);
      pragma Assert (LY >= Limit_Floor);
      pragma Assert (G <= LY + Change_Slack * LY + Change_Residue);
      Lemma_Scale_Monotone (Low, Coef, X);
      pragma Assert (Low * X <= LY + Change_Slack * LY + Change_Residue);
      Lemma_Scaled_Product (L, Y);
      pragma Assert (LY + Change_Slack * LY + Change_Residue <= Span_Factor * LY);
      pragma Assert (X * Low <= (Y + Span_Slack * Y) * Low);
      pragma Assert (Low > 0.0);
      Lemma_Product_Cancel (X, Y + Span_Slack * Y, Low);
   end Lemma_Real_Span_Bound;
   --  A ramp whose peak is at least the limit, less Reached_Slack, gains at least the limit times the power of
   --  its span; it gains little more than a speed which the limit reaches within Regular_Time; so its span is
   --  little more than that.

   procedure Lemma_Fourth_Power (C, T : Real)
   with Post => ((C * T) * T) * (2.0 * T) * (4.0 * T) = (8.0 * C) * ((T * T) * (T * T))
   is
   begin
      null;
   end Lemma_Fourth_Power;

   procedure Lemma_Real_Crackle_Span (C, T1, T2, T3, T4, G : Real)
   with
     Pre  =>
       C >= 0.0
       and then T1 >= 0.0
       and then T2 >= 0.0
       and then T3 >= 0.0
       and then T4 >= 0.0
       and then G = C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (4.0 * T1 + 2.0 * T2 + T3 + T4),
     Post => (8.0 * C) * ((T1 * T1) * (T1 * T1)) <= G and then G >= 0.0
   is
      P1 : constant Real := C * T1;
      P2 : constant Real := P1 * (T1 + T2);
      P3 : constant Real := P2 * (2.0 * T1 + T2 + T3);
      Q2 : constant Real := P1 * T1;
      Q3 : constant Real := Q2 * (2.0 * T1);
   begin
      Lemma_Product_Monotone (0.0, C, 0.0, T1);
      pragma Assert (P1 >= 0.0);
      Lemma_Product_Monotone (0.0, P1, 0.0, T1);
      Lemma_Product_Monotone (P1, P1, T1, T1 + T2);
      pragma Assert (Q2 >= 0.0 and then Q2 <= P2);
      Lemma_Product_Monotone (0.0, Q2, 0.0, 2.0 * T1);
      Lemma_Product_Monotone (Q2, P2, 2.0 * T1, 2.0 * T1 + T2 + T3);
      pragma Assert (Q3 >= 0.0 and then Q3 <= P3);
      Lemma_Product_Monotone (0.0, Q3, 0.0, 4.0 * T1);
      Lemma_Product_Monotone (Q3, P3, 4.0 * T1, 4.0 * T1 + 2.0 * T2 + T3 + T4);
      pragma Assert (G = P3 * (4.0 * T1 + 2.0 * T2 + T3 + T4));
      pragma Assert (Q3 * (4.0 * T1) <= G);
      Lemma_Fourth_Power (C, T1);
   end Lemma_Real_Crackle_Span;
   --  Each span is at least as long as the first phase lets it be: once, twice and four times the first phase time.

   procedure Lemma_Cube (P, B : Real) with Post => ((P * B) * B) * (2.0 * B) = (2.0 * P) * (B * B * B) is
   begin
      null;
   end Lemma_Cube;

   procedure Lemma_Real_Snap_Span (C, T1, T2, T3, T4, G : Real)
   with
     Pre  =>
       C >= 0.0
       and then T1 >= 0.0
       and then T2 >= 0.0
       and then T3 >= 0.0
       and then T4 >= 0.0
       and then G = C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (4.0 * T1 + 2.0 * T2 + T3 + T4),
     Post => (2.0 * (C * T1)) * ((T1 + T2) * (T1 + T2) * (T1 + T2)) <= G
   is
      P1 : constant Real := C * T1;
      B  : constant Real := T1 + T2;
      P2 : constant Real := P1 * B;
      P3 : constant Real := P2 * (2.0 * T1 + T2 + T3);
      Q3 : constant Real := P2 * B;
   begin
      Lemma_Product_Monotone (0.0, C, 0.0, T1);
      pragma Assert (P1 >= 0.0);
      Lemma_Product_Monotone (0.0, P1, 0.0, B);
      pragma Assert (P2 >= 0.0);
      Lemma_Product_Monotone (0.0, P2, 0.0, B);
      Lemma_Product_Monotone (P2, P2, B, 2.0 * T1 + T2 + T3);
      pragma Assert (Q3 >= 0.0 and then Q3 <= P3);
      Lemma_Product_Monotone (0.0, Q3, 0.0, 2.0 * B);
      Lemma_Product_Monotone (Q3, P3, 2.0 * B, 4.0 * T1 + 2.0 * T2 + T3 + T4);
      pragma Assert (G = P3 * (4.0 * T1 + 2.0 * T2 + T3 + T4));
      pragma Assert (Q3 * (2.0 * B) <= G);
      Lemma_Cube (P1, B);
   end Lemma_Real_Snap_Span;
   --  The third span is at least the second, and the fourth at least twice the second.

   procedure Lemma_Real_Jerk_Span (C, T1, T2, T3, T4, G : Real)
   with
     Pre  =>
       C >= 0.0
       and then T1 >= 0.0
       and then T2 >= 0.0
       and then T3 >= 0.0
       and then T4 >= 0.0
       and then G = C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (4.0 * T1 + 2.0 * T2 + T3 + T4),
     Post =>
       (C * T1 * (T1 + T2)) * ((2.0 * T1 + T2 + T3) * (2.0 * T1 + T2 + T3)) <= G and then C * T1 * (T1 + T2) >= 0.0
   is
      P1 : constant Real := C * T1;
      P2 : constant Real := P1 * (T1 + T2);
      Cs : constant Real := 2.0 * T1 + T2 + T3;
      P3 : constant Real := P2 * Cs;
   begin
      Lemma_Product_Monotone (0.0, C, 0.0, T1);
      pragma Assert (P1 >= 0.0);
      Lemma_Product_Monotone (0.0, P1, 0.0, T1 + T2);
      pragma Assert (P2 >= 0.0);
      Lemma_Product_Monotone (0.0, P2, 0.0, Cs);
      pragma Assert (P3 >= 0.0);
      Lemma_Product_Monotone (P3, P3, Cs, 4.0 * T1 + 2.0 * T2 + T3 + T4);
      pragma Assert (G = P3 * (4.0 * T1 + 2.0 * T2 + T3 + T4));
      pragma Assert (P3 * Cs = P2 * (Cs * Cs));
   end Lemma_Real_Jerk_Span;
   --  The fourth span is at least the third.

   function Peaks_Are_Reached
     (Times : Feedrate_Profile_Times; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle) return Boolean
   is ((if Times (2) /= No_Time then Snap_Peak (Cm, Times (1)) >= R (Sm) - Reached_Slack * R (Sm))
       and then (if Times (3) /= No_Time then Jerk_Peak (Cm, Times (1), Times (2)) >= R (Jm) - Reached_Slack * R (Jm))
       and then
         (if Times (4) /= No_Time
          then Acceleration_Peak (Cm, Times (1), Times (2), Times (3)) >= R (Am) - Reached_Slack * R (Am)));
   --  A ramp with a second, third or fourth phase reaches the snap, jerk or acceleration limit.

   procedure Lemma_Peaks_Are_Reached
     (Solver : Delta_V_Solver; Times : Feedrate_Profile_Times; Am : Acceleration; Jm : Jerk; Sm : Snap; Cm : Crackle)
   with
     Pre  =>
       Limits_In_Domain (Am, Jm, Sm, Cm)
       and then Accuracy.Holds_Limits (Solver, Am, Jm, Cm)
       and then Solver_Is_Consistent (Solver)
       and then Snap_Is_Reached (Solver, Sm)
       and then Solve_Is_Structured (Solver, Times (1), Times (2), Times (3), Times (4)),
     Post => Peaks_Are_Reached (Times, Am, Jm, Sm, Cm)
   is
      Zero : constant Time := No_Time;
   begin
      Rounding.Lemma_Same (Solver.Cm, Cm);
      Rounding.Lemma_Same (Solver.Jm, Jm);
      Rounding.Lemma_Same (Solver.Am, Am);
      Lemma_Limit_Range (Am);
      Lemma_Limit_Range (Jm);
      Lemma_Limit_Range (Sm);
      pragma Assert (R (Zero) = 0.0);
      if Times (2) /= No_Time then
         Rounding.Lemma_Same (Times (1), Solver.T1);
         pragma Assert (Snap_Peak (Cm, Times (1)) = Snap_Peak (Solver.Cm, Solver.T1));
         pragma Assert (About (Snap_Peak (Cm, Times (1)), R (Sm), Region_Tolerance));
         pragma Assert (Snap_Peak (Cm, Times (1)) >= R (Sm) - Reached_Slack * R (Sm));
      end if;
      if Times (3) /= No_Time then
         Rounding.Lemma_Same (Times (1), Solver.T1);
         if Solver.Region = Region_1 then
            Rounding.Lemma_Same (Times (2), Solver.T2);
         else
            Rounding.Lemma_Same (Times (2), Zero);
         end if;
         pragma Assert (R (Times (2)) = R (Solver.T2));
         pragma Assert (Jerk_Peak (Cm, Times (1), Times (2)) = Jerk_Peak (Solver.Cm, Solver.T1, Solver.T2));
         pragma Assert (About (Jerk_Peak (Cm, Times (1), Times (2)), R (Jm), Region_Tolerance));
         pragma Assert (Jerk_Peak (Cm, Times (1), Times (2)) >= R (Jm) - Reached_Slack * R (Jm));
      end if;
      if Times (4) /= No_Time then
         Rounding.Lemma_Same (Times (1), Solver.T1);
         case Solver.Region is
            when Region_1            =>
               Rounding.Lemma_Same (Times (2), Solver.T2);
               Rounding.Lemma_Same (Times (3), Solver.T3);

            when Region_2            =>
               Rounding.Lemma_Same (Times (2), Solver.T2);
               Rounding.Lemma_Same (Times (3), Zero);

            when Region_3 | Region_5 =>
               Rounding.Lemma_Same (Times (2), Zero);
               Rounding.Lemma_Same (Times (3), Zero);

            when Region_4            =>
               Rounding.Lemma_Same (Times (2), Zero);
               Rounding.Lemma_Same (Times (3), Solver.T3);
         end case;
         pragma Assert (R (Times (2)) = R (Solver.T2));
         pragma Assert (R (Times (3)) = R (Solver.T3));
         pragma
           Assert
             (Acceleration_Peak (Cm, Times (1), Times (2), Times (3))
              = Acceleration_Peak (Solver.Cm, Solver.T1, Solver.T2, Solver.T3));
         pragma Assert (About (Acceleration_Peak (Cm, Times (1), Times (2), Times (3)), R (Am), Peak_Tolerance));
         pragma Assert (Acceleration_Peak (Cm, Times (1), Times (2), Times (3)) >= R (Am) - Reached_Slack * R (Am));
      end if;
   end Lemma_Peaks_Are_Reached;
   --  The phase times before a second, third or fourth phase are those of the saturated ramp, whose peaks are
   --  the limits which its region reaches.

   procedure Lemma_Real_Spans (C, T1, T2, T3, T4, G, M, A, J, S : Real; Has_2, Has_3, Has_4 : Boolean)
   with
     Pre  =>
       C >= Limit_Floor
       and then A >= Limit_Floor
       and then J >= Limit_Floor
       and then S >= Limit_Floor
       and then T1 >= 0.0
       and then T2 >= 0.0
       and then T3 >= 0.0
       and then T4 >= 0.0
       and then (if not Has_2 then T2 = 0.0)
       and then (if not Has_3 then T3 = 0.0)
       and then (if not Has_4 then T4 = 0.0)
       and then G = C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (4.0 * T1 + 2.0 * T2 + T3 + T4)
       and then M >= 0.0
       and then G <= M + Change_Slack * M + Change_Residue
       and then M <= A * Regular_Acceleration_Time
       and then M <= J * Regular_Jerk_Time
       and then M <= S * Regular_Snap_Time
       and then M <= C * Regular_Crackle_Time
       and then (if Has_2 then C * T1 >= S - Reached_Slack * S)
       and then (if Has_3 then C * T1 * (T1 + T2) >= J - Reached_Slack * J)
       and then (if Has_4 then C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) >= A - Reached_Slack * A),
     Post => T1 <= Span_Top and then T2 <= Span_Top and then T3 <= Span_Top and then T4 <= Span_Top
   is
      B  : constant Real := T1 + T2;
      Cs : constant Real := 2.0 * T1 + T2 + T3;
      D  : constant Real := 4.0 * T1 + 2.0 * T2 + T3 + T4;
   begin
      Lemma_Real_Crackle_Span (C, T1, T2, T3, T4, G);
      pragma Assert ((Regular_Time * Regular_Time) * (Regular_Time * Regular_Time) = Regular_Time_4);
      pragma Assert ((8.0 * C) * Regular_Time_4 = C * Regular_Crackle_Time);
      Lemma_Product_Monotone (0.0, T1, 0.0, T1);
      Lemma_Product_Monotone (0.0, T1 * T1, 0.0, T1 * T1);
      Lemma_Real_Span_Bound ((T1 * T1) * (T1 * T1), Regular_Time_4, 8.0 * C, 8.0 * C, G, M);
      Lemma_At_Most_Fourth_Root (T1, Regular_Time, Span_Slack);
      pragma Assert (T1 <= Span_Top);
      if Has_2 then
         Lemma_Real_Snap_Span (C, T1, T2, T3, T4, G);
         pragma Assert (Regular_Time * Regular_Time * Regular_Time = Regular_Time_3);
         pragma Assert ((2.0 * S) * Regular_Time_3 = S * Regular_Snap_Time);
         Lemma_Product_Monotone (0.0, B, 0.0, B);
         Lemma_Product_Monotone (0.0, B * B, 0.0, B);
         Lemma_Real_Span_Bound (B * B * B, Regular_Time_3, 2.0 * S, 2.0 * (C * T1), G, M);
         Lemma_At_Most_Cube_Root (B, Regular_Time, Span_Slack);
         pragma Assert (T2 <= Span_Top);
      end if;
      pragma Assert (T2 <= Span_Top);
      if Has_3 then
         Lemma_Real_Jerk_Span (C, T1, T2, T3, T4, G);
         pragma Assert (Regular_Time * Regular_Time = Regular_Time_2);
         Lemma_Product_Monotone (0.0, Cs, 0.0, Cs);
         Lemma_Real_Span_Bound (Cs * Cs, Regular_Time_2, J, C * T1 * B, G, M);
         Lemma_At_Most_Root (Cs, Regular_Time, Span_Slack);
         pragma Assert (T3 <= Span_Top);
      end if;
      pragma Assert (T3 <= Span_Top);
      if Has_4 then
         pragma Assert (G = (C * T1 * B * Cs) * D);
         Lemma_Real_Span_Bound (D, Regular_Time, A, C * T1 * B * Cs, G, M);
         pragma Assert (T4 <= Span_Top);
      end if;
   end Lemma_Real_Spans;
   --  Every phase time of a ramp for a regular request is little more than Regular_Time at most.

   procedure Lemma_Not_Capped (T : Time) with Pre => T >= No_Time and then R (T) <= Span_Top, Post => not Is_Capped (T)
   is
   begin
      if To_Bits (T) < Last_Pattern then
         declare
            Next : constant Dimensioned_Float := To_Real (To_Bits (T) + 1);
         begin
            Rounding.Lemma_Order (T, 2#1.0#E511);
            Lemma_Next_Is_Close (T);
            pragma Assert (R (Next) <= R (T) + Next_Slack * R (T) + Next_Residue);
            pragma Assert (R (Next) < Day);
            pragma Assert (R (Search_Time_Cap) = Day);
            Lemma_Order (Next_Time (T), Next);
            Rounding.Lemma_Same (Next_Time (T), Next);
            Rounding.Lemma_Order (Search_Time_Cap, Next_Time (T));
            pragma Assert (Next_Time (T) /= Search_Time_Cap);
         end;
      end if;
   end Lemma_Not_Capped;
   --  A second phase time of little more than Regular_Time is far below the cap of the bisection.

   procedure Lemma_Regular_Ramp
     (Solver            : Delta_V_Solver;
      Times             : Feedrate_Profile_Times;
      From, To, Max_Vel : Velocity;
      Am                : Acceleration;
      Jm                : Jerk;
      Sm                : Snap;
      Cm                : Crackle)
   with
     Pre  =>
       Solver_In_Domain (Solver)
       and then Times_In_Range (Times)
       and then Limits_In_Domain (Am, Jm, Sm, Cm)
       and then From >= No_Speed
       and then From <= To
       and then To <= Max_Vel
       and then Max_Vel <= Speed_Max
       and then Solve_Is_Sound (Solver, abs (From - To), Times (1), Times (2), Times (3), Times (4))
       and then Solve_Is_Structured (Solver, Times (1), Times (2), Times (3), Times (4))
       and then Accuracy.Holds_Limits (Solver, Am, Jm, Cm)
       and then Solver_Is_Consistent (Solver)
       and then Snap_Is_Reached (Solver, Sm)
       and then Speed_Is_Regular (Max_Vel, Am, Jm, Sm, Cm),
     Post => Ramp_Is_Short (Times) and then Gain_Is_Exact (Cm, Times, abs (From - To))
   is
      C  : constant Real := R (Cm);
      T1 : constant Real := R (Times (1));
      T2 : constant Real := R (Times (2));
      T3 : constant Real := R (Times (3));
      T4 : constant Real := R (Times (4));
      G  : constant Real := Exact_Gain (C, T1, T2, T3, T4);
      V  : constant Real := R (abs (From - To));
      M  : constant Real := R (Max_Vel);

      Zero : constant Time := No_Time;
      Top  : constant Time := Regular_Phase_Time_Max;
   begin
      Lemma_Peaks_Are_Reached (Solver, Times, Am, Jm, Sm, Cm);
      Rounding.Lemma_Same (Solver.Cm, Cm);
      Lemma_Limit_Range (Am);
      Lemma_Limit_Range (Jm);
      Lemma_Limit_Range (Sm);
      Lemma_Limit_Range (Cm);
      Rounding.Lemma_Nonnegative (Times (1));
      Rounding.Lemma_Nonnegative (Times (2));
      Rounding.Lemma_Nonnegative (Times (3));
      Rounding.Lemma_Nonnegative (Times (4));
      Lemma_Change_Is_Near (From, To);
      Rounding.Lemma_Order (To, Max_Vel);
      Lemma_Speed_Range (Max_Vel);
      pragma Assert (G <= V + Solved_Tolerance * V + Gain_Residue);
      Lemma_Real_Change_Above (V, R (From), R (To), G, M);
      pragma Assert (R (Zero) = 0.0);
      if Times (2) = No_Time then
         Rounding.Lemma_Same (Times (2), Zero);
      end if;
      if Times (3) = No_Time then
         Rounding.Lemma_Same (Times (3), Zero);
      end if;
      if Times (4) = No_Time then
         Rounding.Lemma_Same (Times (4), Zero);
      end if;
      Lemma_Real_Spans
        (C,
         T1,
         T2,
         T3,
         T4,
         G,
         M,
         R (Am),
         R (Jm),
         R (Sm),
         Times (2) /= No_Time,
         Times (3) /= No_Time,
         Times (4) /= No_Time);
      pragma Assert (R (Top) = 2.0 * Regular_Time);
      Rounding.Lemma_Order (Times (1), Top);
      Rounding.Lemma_Order (Times (2), Top);
      Rounding.Lemma_Order (Times (3), Top);
      Rounding.Lemma_Order (Times (4), Top);
      pragma Assert (Ramp_Is_Short (Times));
      Lemma_Not_Capped (Times (2));
      pragma Assert (G >= V - Solved_Tolerance * V - Gain_Residue);
      pragma Assert (Gain_Is_Exact (Cm, Times, abs (From - To)));
   end Lemma_Regular_Ramp;

   procedure Lemma_Solved_Ramp
     (Solver            : Delta_V_Solver;
      Times             : Feedrate_Profile_Times;
      From, To, Max_Vel : Velocity;
      Am                : Acceleration;
      Jm                : Jerk;
      Sm                : Snap;
      Cm                : Crackle;
      Regular           : Boolean) is
   begin
      if Regular then
         Lemma_Regular_Ramp (Solver, Times, From, To, Max_Vel, Am, Jm, Sm, Cm);
      end if;
   end Lemma_Solved_Ramp;

   ------------------------------------------------------------------------------------------------------------------
   --  The two ramps of a profile
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Same_Gain (Cm : Crackle; Times, Other : Feedrate_Profile_Times; Change, Other_Change : Velocity)
   with
     Pre  => Gain_Is_Exact (Cm, Times, Change) and then Other = Times and then Other_Change = Change,
     Post => Gain_Is_Exact (Cm, Other, Other_Change)
   is
   begin
      Rounding.Lemma_Same (Other (1), Times (1));
      Rounding.Lemma_Same (Other (2), Times (2));
      Rounding.Lemma_Same (Other (3), Times (3));
      Rounding.Lemma_Same (Other (4), Times (4));
      Rounding.Lemma_Same (Other_Change, Change);
   end Lemma_Same_Gain;
   --  Equal phase times and equal changes of speed denote the same reals.

   procedure Lemma_Ramps_Are_Sound
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Cm                             : Crackle;
      Regular                        : Boolean) is
   begin
      if Regular and then Start_Vel = End_Vel then
         pragma Assert (abs (End_Vel - Peak) = abs (Start_Vel - Peak));
         Lemma_Same_Gain (Cm, Accel, Decel, abs (Start_Vel - Peak), abs (End_Vel - Peak));
      end if;
   end Lemma_Ramps_Are_Sound;

   ------------------------------------------------------------------------------------------------------------------
   --  The ends of the exact ramps
   --
   --  The postconditions of the end formulas of Profiles, with the change of speed and the duration of the exact
   --  ramp as the polynomials in its phase times which Profiles.Exact_Gain and Exact_Duration are. A ramp which
   --  slows down has the negated crackle.
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Negated_Product (X, Y : Real) with Post => (0.0 - X) * Y = 0.0 - X * Y is
   begin
      null;
   end Lemma_Negated_Product;

   procedure Lemma_Negated_Gain (C, T1, T2, T3, T4 : Real)
   with Post => Exact_Gain (0.0 - C, T1, T2, T3, T4) = 0.0 - Exact_Gain (C, T1, T2, T3, T4)
   is
      P1 : constant Real := C * T1;
      P2 : constant Real := P1 * (T1 + T2);
      P3 : constant Real := P2 * (2.0 * T1 + T2 + T3);
   begin
      Lemma_Negated_Product (C, T1);
      Lemma_Negated_Product (P1, T1 + T2);
      pragma Assert ((0.0 - C) * T1 * (T1 + T2) = 0.0 - P2);
      Lemma_Negated_Product (P2, 2.0 * T1 + T2 + T3);
      pragma Assert ((0.0 - C) * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) = 0.0 - P3);
      Lemma_Negated_Product (P3, 4.0 * T1 + 2.0 * T2 + T3 + T4);
   end Lemma_Negated_Gain;
   --  A ramp of the opposite crackle changes speed by the opposite amount.

   procedure Lemma_Half_Negated (V, G, T : Real) with Post => (V + (0.0 - G) / 2.0) * T = V * T - G * T / 2.0 is
   begin
      null;
   end Lemma_Half_Negated;

   procedure Lemma_Half_Added (V, G, T : Real) with Post => (V + G / 2.0) * T = V * T + G * T / 2.0 is
   begin
      null;
   end Lemma_Half_Added;

   procedure Lemma_Short_Is_Bounded (Times : Feedrate_Profile_Times; Cm : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Times_In_Range (Times)
       and then Ramp_Is_Short (Times)
       and then abs Cm <= Crackle_Limit_Max
       and then abs Start_Vel <= Rounding_Velocity_Max,
     Post =>
       Rounding_Is_Bounded (Times, Cm, Start_Vel)
       and then Rounding_Is_Bounded (Times, -Cm, Start_Vel)
       and then Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) >= 0.0
       and then Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) <= Duration_Top
   is
   begin
      Lemma_Short_Time (Times (1));
      Lemma_Short_Time (Times (2));
      Lemma_Short_Time (Times (3));
      Lemma_Short_Time (Times (4));
   end Lemma_Short_Is_Bounded;
   --  A short ramp is one whose end formulas are bounded, and it lasts at most Duration_Top.

   procedure Lemma_Accel_End (Times : Feedrate_Profile_Times; Cm : Crackle; Start_Vel : Velocity)
   with
     Pre  => Rounding_Is_Bounded (Times, Cm, Start_Vel) and then Cm >= 0.0 * mm / s**5 and then Start_Vel >= No_Speed,
     Post =>
       Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) >= 0.0
       and then
         abs (R (Fast_Velocity_At_Max_Time (Times, Cm, Start_Vel))
              - (R (Start_Vel) + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))))
         <= Ramp_End_Slack
            * (R (Start_Vel) + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))))
            + Ramp_End_Velocity_Residue
       and then
         abs (R (Fast_Distance_At_Max_Time (Times, Cm, Start_Vel))
              - (R (Start_Vel) + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) / 2.0)
                * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))))
         <= Ramp_End_Slack
            * ((R (Start_Vel) + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) / 2.0)
               * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))))
            + Ramp_End_Distance_Residue
   is
      Exact : constant Profile_Model.Ramp := To_Ramp (Times, Cm, Start_Vel);
      C     : constant Real := R (Cm);
      Vs    : constant Real := R (Start_Vel);
      T1    : constant Real := R (Times (1));
      T2    : constant Real := R (Times (2));
      T3    : constant Real := R (Times (3));
      T4    : constant Real := R (Times (4));
      G     : constant Real := Exact_Gain (C, T1, T2, T3, T4);
      D     : constant Real := Exact_Duration (T1, T2, T3, T4);
   begin
      Rounding.Lemma_Nonnegative (Cm);
      Rounding.Lemma_Nonnegative (Start_Vel);
      Rounding.Lemma_Nonnegative (Times (1));
      Rounding.Lemma_Nonnegative (Times (2));
      Rounding.Lemma_Nonnegative (Times (3));
      Rounding.Lemma_Nonnegative (Times (4));
      Lemma_Real_Crackle_Span (C, T1, T2, T3, T4, G);
      Lemma_Exact_Ramp_End (Times, Cm, Start_Vel);
      pragma Assert (Exact.Vs = Vs);
      pragma Assert (Profile_Model.Velocity_Gain (Exact) = G);
      pragma Assert (Profile_Model.Total_Time (Exact) = D);
      pragma Assert (Velocity_Magnitude (Exact) = Vs + G);
      pragma Assert (Profile_Model.Travel (Exact) = (Vs + G / 2.0) * D);
      pragma Assert (Travel_Magnitude (Exact) = (Vs + G / 2.0) * D);
   end Lemma_Accel_End;
   --  The end of a ramp which speeds up from a speed which is not negative.

   procedure Lemma_Decel_End (Times : Feedrate_Profile_Times; Cm : Crackle; Start_Vel : Velocity)
   with
     Pre  => Rounding_Is_Bounded (Times, -Cm, Start_Vel) and then Cm >= 0.0 * mm / s**5 and then Start_Vel >= No_Speed,
     Post =>
       Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))) >= 0.0
       and then
         abs (R (Fast_Velocity_At_Max_Time (Times, -Cm, Start_Vel))
              - (R (Start_Vel) - Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))))
         <= Ramp_End_Slack
            * (R (Start_Vel) + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4))))
            + Ramp_End_Velocity_Residue
       and then
         abs (R (Fast_Distance_At_Max_Time (Times, -Cm, Start_Vel))
              - (R (Start_Vel) * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
                 - Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
                   * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
                   / 2.0))
         <= Ramp_End_Slack
            * (R (Start_Vel) * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
               + Exact_Gain (R (Cm), R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
                 * Exact_Duration (R (Times (1)), R (Times (2)), R (Times (3)), R (Times (4)))
                 / 2.0)
            + Ramp_End_Distance_Residue
   is
      Exact : constant Profile_Model.Ramp := To_Ramp (Times, -Cm, Start_Vel);
      C     : constant Real := R (Cm);
      V     : constant Real := R (Start_Vel);
      T1    : constant Real := R (Times (1));
      T2    : constant Real := R (Times (2));
      T3    : constant Real := R (Times (3));
      T4    : constant Real := R (Times (4));
      G     : constant Real := Exact_Gain (C, T1, T2, T3, T4);
      D     : constant Real := Exact_Duration (T1, T2, T3, T4);
   begin
      Rounding.Lemma_Nonnegative (Cm);
      Rounding.Lemma_Nonnegative (Start_Vel);
      Rounding.Lemma_Nonnegative (Times (1));
      Rounding.Lemma_Nonnegative (Times (2));
      Rounding.Lemma_Nonnegative (Times (3));
      Rounding.Lemma_Nonnegative (Times (4));
      Lemma_Real_Crackle_Span (C, T1, T2, T3, T4, G);
      Lemma_Negation (Cm);
      Lemma_Negated_Gain (C, T1, T2, T3, T4);
      Lemma_Exact_Ramp_End (Times, -Cm, Start_Vel);
      pragma Assert (Exact.Vs = V);
      pragma Assert (Profile_Model.Velocity_Gain (Exact) = 0.0 - G);
      pragma Assert (Profile_Model.Total_Time (Exact) = D);
      pragma Assert (Velocity_Magnitude (Exact) = V + G);
      Lemma_Half_Negated (V, G, D);
      pragma Assert (Profile_Model.Travel (Exact) = V * D - G * D / 2.0);
      Lemma_Half_Added (V, G, D);
      pragma Assert (Travel_Magnitude (Exact) = V * D + G * D / 2.0);
   end Lemma_Decel_End;
   --  The end of a ramp which slows down from a speed which is not negative: G is the speed which it loses.

   ------------------------------------------------------------------------------------------------------------------
   --  A comparison of the check
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Real_Passes (Gap, Diff, Rhs, Prod, Sc : Real)
   with
     Pre  =>
       abs (Diff - Gap) <= Epsilon * abs Gap + Eta
       and then abs (Rhs - Prod) <= Epsilon * abs Prod + Eta
       and then Sc >= 0.0
       and then Prod >= Tolerance_Below * Sc
       and then abs Gap + Three_Eta <= Passing_Slack * Sc,
     Post => abs Diff <= Rhs
   is
   begin
      pragma Assert (abs Diff <= abs Gap + Epsilon * abs Gap + Eta);
      pragma Assert (Rhs >= Prod - Epsilon * Prod - Eta);
   end Lemma_Real_Passes;
   --  Gap is the exact difference of the two values compared and Diff its rounding; Prod is the exact product of
   --  the floating-point tolerance and the scale Sc, and Rhs its rounding.

   procedure Lemma_Check_Passes (Value, Target, Scale : Dimensioned_Float)
   with
     Pre  =>
       abs Value <= Check_Value_Max
       and then abs Target <= Check_Value_Max
       and then Scale >= 0.0
       and then Scale <= Peak_Bound
       and then abs (R (Value) - R (Target)) + Three_Eta <= Passing_Slack * R (Scale),
     Post => abs (Value - Target) <= 1.0E-9 * Scale
   is
   begin
      Float_Lemmas.Lemma_Rounding_Error_Sub (Value, Target);
      Rounding.Lemma_Magnitude (Value - Target);
      Float_Lemmas.Lemma_Rounding_Error_Mul (1.0E-9, Scale);
      Lemma_Tolerance_Below;
      Rounding.Lemma_Nonnegative (Scale);
      Lemma_Scale_Monotone (Tolerance_Below, R (1.0E-9), R (Scale));
      Lemma_Real_Passes
        (Gap  => R (Value) - R (Target),
         Diff => R (Value - Target),
         Rhs  => R (1.0E-9 * Scale),
         Prod => R (1.0E-9) * R (Scale),
         Sc   => R (Scale));
      Rounding.Lemma_Order (abs (Value - Target), 1.0E-9 * Scale);
   end Lemma_Check_Passes;
   --  Two values whose reals are close enough pass a comparison of Profile_Is_Valid, which is made in floating
   --  point.

   ------------------------------------------------------------------------------------------------------------------
   --  Speed
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Real_Peak (Vs, Pr, GA, P : Real)
   with
     Pre  =>
       Vs >= 0.0
       and then Vs <= Pr
       and then Pr >= Peak_Floor
       and then Pr <= Limit_Top
       and then GA >= 0.0
       and then abs (GA - (Pr - Vs)) <= Change_Slack * (Pr - Vs) + Change_Residue
       and then abs (P - (Vs + GA)) <= Ramp_End_Slack * (Vs + GA) + Ramp_End_Velocity_Residue,
     Post => abs (P - Pr) <= Near_Slack * Pr and then P > 0.0
   is
   begin
      pragma Assert (Vs + GA <= Pr + Change_Slack * Pr + Change_Residue);
      pragma Assert (abs (P - Pr) <= abs (P - (Vs + GA)) + abs (GA - (Pr - Vs)));
   end Lemma_Real_Peak;
   --  The peak which Profile_Is_Valid computes from the acceleration ramp is near the one which the ramp was
   --  solved for.

   procedure Lemma_Real_Finish (Ve, Pr, G, P, F : Real)
   with
     Pre  =>
       Ve >= 0.0
       and then Ve <= Pr
       and then Pr >= Peak_Floor
       and then Pr <= Limit_Top
       and then G >= 0.0
       and then abs (G - (Pr - Ve)) <= Change_Slack * (Pr - Ve) + Change_Residue
       and then P >= 0.0
       and then abs (P - Pr) <= Near_Slack * Pr
       and then abs (F - (P - G)) <= Ramp_End_Slack * (P + G) + Ramp_End_Velocity_Residue,
     Post => abs (F - Ve) <= Speed_Slack * Pr
   is
   begin
      pragma Assert (G <= Pr + Change_Slack * Pr + Change_Residue);
      pragma Assert (P <= Pr + Near_Slack * Pr);
      pragma Assert (abs (F - Ve) <= abs (F - (P - G)) + abs (P - Pr) + abs (G - (Pr - Ve)));
   end Lemma_Real_Finish;
   --  The final speed which it computes from that peak is near the end speed.

   procedure Lemma_Real_Speed_Margin (Pr, P, Sc, Gap : Real)
   with
     Pre  =>
       Pr >= Peak_Floor
       and then abs (P - Pr) <= Near_Slack * Pr
       and then Sc >= P
       and then Gap >= 0.0
       and then Gap <= Speed_Slack * Pr,
     Post => Gap + Three_Eta <= Passing_Slack * Sc
   is
   begin
      pragma Assert (P >= Pr - Near_Slack * Pr);
      pragma Assert (Passing_Slack * Sc >= Passing_Slack * P);
   end Lemma_Real_Speed_Margin;
   --  Speed_Slack is less than half of the tolerance of the check.

   function Peak_Is_Near (Peak_F, Peak : Velocity) return Boolean
   is (Peak_F >= No_Speed
       and then Peak_F <= Near_Peak_Top
       and then abs (R (Peak_F) - R (Peak)) <= Near_Slack * R (Peak));
   --  The computed peak Peak_F is near Peak.

   procedure Lemma_Largest (F1, F2, F3 : Dimensioned_Float)
   with
     Pre  =>
       F1 >= 0.0
       and then F1 <= Near_Peak_Max
       and then F2 >= 0.0
       and then F2 <= Near_Peak_Max
       and then F3 >= 0.0
       and then F3 <= Near_Peak_Max,
     Post =>
       Dimensioned_Float'Max (F1, Dimensioned_Float'Max (F2, F3)) >= 0.0
       and then Dimensioned_Float'Max (F1, Dimensioned_Float'Max (F2, F3)) <= Peak_Bound
       and then R (Dimensioned_Float'Max (F1, Dimensioned_Float'Max (F2, F3))) >= R (F2)
   is
   begin
      Rounding.Lemma_Order (F2, Dimensioned_Float'Max (F1, Dimensioned_Float'Max (F2, F3)));
   end Lemma_Largest;

   procedure Lemma_Speed_Part
     (Accel, Decel : Feedrate_Profile_Times; Start_Vel, Peak, End_Vel : Velocity; Cm : Crackle)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then Speeds_Are_Ordered (Start_Vel, Peak, End_Vel, Cm)
       and then Peak >= Peak_Min
       and then Ramp_Is_Short (Accel)
       and then Ramp_Is_Short (Decel)
       and then Gain_Is_Exact (Cm, Accel, abs (Start_Vel - Peak))
       and then Gain_Is_Exact (Cm, Decel, abs (End_Vel - Peak)),
     Post =>
       Peak_Is_Near (Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel), Peak)
       and then
         abs (Fast_Velocity_At_Max_Time (Decel, -Cm, Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel)) - End_Vel)
         <= 1.0E-9 * Velocity'Max (Start_Vel, Velocity'Max (Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel), End_Vel))
   is
      Peak_F   : constant Velocity := Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel);
      Finish_F : constant Velocity := Fast_Velocity_At_Max_Time (Decel, -Cm, Peak_F);
      Scale_F  : constant Velocity := Velocity'Max (Start_Vel, Velocity'Max (Peak_F, End_Vel));
      Floor    : constant Dimensioned_Float := 2#1.0#E-200;
      Top      : constant Dimensioned_Float := Near_Peak_Max;
      C        : constant Real := R (Cm);
      Vs       : constant Real := R (Start_Vel);
      Ve       : constant Real := R (End_Vel);
      Pr       : constant Real := R (Peak);
      P        : constant Real := R (Peak_F);
      GA       : constant Real := Exact_Gain (C, R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4)));
      G        : constant Real := Exact_Gain (C, R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)));
   begin
      Rounding.Lemma_Order (Floor, Peak);
      pragma Assert (R (Floor) = Peak_Floor);
      pragma Assert (R (Top) = 2.0 * Limit_Top);
      Lemma_Short_Is_Bounded (Accel, Cm, Start_Vel);
      Lemma_Accel_End (Accel, Cm, Start_Vel);
      Lemma_Change_Is_Near (Start_Vel, Peak);
      Lemma_Real_Change (R (abs (Start_Vel - Peak)), Vs, Pr, GA);
      Lemma_Real_Peak (Vs, Pr, GA, P);
      Rounding.Lemma_Order (0.0, Peak_F);
      Rounding.Lemma_Order (Peak_F, Top);
      pragma Assert (Peak_Is_Near (Peak_F, Peak));
      Lemma_Short_Is_Bounded (Decel, Cm, Peak_F);
      Lemma_Decel_End (Decel, Cm, Peak_F);
      Lemma_Change_Is_Near (End_Vel, Peak);
      Lemma_Real_Change (R (abs (End_Vel - Peak)), Ve, Pr, G);
      Lemma_Real_Finish (Ve, Pr, G, P, R (Finish_F));
      Lemma_Largest (Start_Vel, Peak_F, End_Vel);
      Lemma_Real_Speed_Margin (Pr, P, R (Scale_F), abs (R (Finish_F) - Ve));
      Lemma_Check_Passes (Finish_F, End_Vel, Scale_F);
   end Lemma_Speed_Part;
   --  The comparison of the final speed passes.

   ------------------------------------------------------------------------------------------------------------------
   --  Distance
   --
   --  D, A and B are the reals of the distance asked for and of the distances of the two ramps as
   --  Try_Optimal_Full_Profile computed them, the second from the peak Pr which it was solved for. TB is the
   --  duration of the exact deceleration ramp and G the speed which it loses; W = Pr * TB and U = G * TB.
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Real_Decel_Reach (Pr, G, TB, W, U, B : Real)
   with
     Pre  =>
       Pr >= 0.0
       and then Pr <= Limit_Top
       and then TB >= 0.0
       and then TB <= Duration_Top
       and then G >= 0.0
       and then G <= Pr + Change_Slack * Pr + Change_Residue
       and then W = Pr * TB
       and then U = G * TB
       and then abs (B - (W - U / 2.0)) <= Ramp_End_Slack * (W + U / 2.0) + Ramp_End_Distance_Residue,
     Post =>
       W >= 0.0
       and then U >= 0.0
       and then U <= W + Change_Slack * W + Reach_Residue
       and then W * Half_Less <= B + Reach_Residue
       and then B <= W + Ramp_End_Slack * W + Ramp_End_Distance_Residue
   is
      Top : constant Real := Pr + Change_Slack * Pr + Change_Residue;
   begin
      Lemma_Product_Monotone (0.0, Pr, 0.0, TB);
      Lemma_Product_Monotone (0.0, G, 0.0, TB);
      Lemma_Scale_Monotone (G, Top, TB);
      pragma Assert (Top * TB = W + Change_Slack * W + Change_Residue * TB);
      pragma Assert (Change_Residue * TB <= Change_Residue * Duration_Top);
      pragma Assert (U <= W + Change_Slack * W + Reach_Residue);
   end Lemma_Real_Decel_Reach;
   --  A deceleration ramp loses little more than the speed which it starts at, so it covers nearly half of that
   --  speed times its duration at least, and no more than all of it.

   procedure Lemma_Real_Decel_Shift (Pr, P, TB, W, U, V2, B, B2 : Real)
   with
     Pre  =>
       Pr >= 0.0
       and then P >= 0.0
       and then abs (P - Pr) <= Near_Slack * Pr
       and then TB >= 0.0
       and then W = Pr * TB
       and then V2 = P * TB
       and then W >= 0.0
       and then U >= 0.0
       and then U <= W + Change_Slack * W + Reach_Residue
       and then abs (B - (W - U / 2.0)) <= Ramp_End_Slack * (W + U / 2.0) + Ramp_End_Distance_Residue
       and then abs (B2 - (V2 - U / 2.0)) <= Ramp_End_Slack * (V2 + U / 2.0) + Ramp_End_Distance_Residue,
     Post => abs (B2 - B) <= Shift_Slack * W + Shift_Residue
   is
   begin
      pragma Assert (V2 - W = (P - Pr) * TB);
      Lemma_Scale_Monotone (P - Pr, Near_Slack * Pr, TB);
      Lemma_Scale_Monotone (Pr - P, Near_Slack * Pr, TB);
      pragma Assert ((Near_Slack * Pr) * TB = Near_Slack * W);
      pragma Assert (abs (V2 - W) <= Near_Slack * W);
      pragma Assert (abs (B2 - B) <= abs (B2 - (V2 - U / 2.0)) + abs (V2 - W) + abs (B - (W - U / 2.0)));
   end Lemma_Real_Decel_Shift;
   --  The distance of the deceleration ramp from the computed peak P, against that from Pr.

   procedure Lemma_Real_Sum_Fits (D, A, B, Sum : Real)
   with
     Pre  => D >= 0.0 and then abs (Sum - (A + B)) <= Epsilon * abs (A + B) + Eta and then Sum <= D,
     Post => A + B <= D + Fit_Slack * D + Fit_Residue
   is
   begin
      null;
   end Lemma_Real_Sum_Fits;
   --  Two distances whose rounded sum is at most D.

   function Fit_Is_Bounded (D, A, B, W : Real) return Boolean
   is (D >= Distance_Floor
       and then D <= Distance_Top
       and then W >= 0.0
       and then A >= 0.0 - Ramp_End_Distance_Residue
       and then B >= 0.0 - Reach_Residue
       and then A + B <= D + Fit_Slack * D + Fit_Residue
       and then B <= D + Fit_Slack * D + Fit_Residue + Ramp_End_Distance_Residue
       and then A <= D + Fit_Slack * D + Fit_Residue + Reach_Residue
       and then W * Half_Less <= D + Fit_Slack * D + Fit_Residue + Ramp_End_Distance_Residue + Reach_Residue);
   --  What two ramps which fit in the distance D are bounded by: neither is longer than it, to rounding, and
   --  neither is negative beyond what a product which underflows allows.

   procedure Lemma_Real_Fit (D, A, B, W : Real)
   with
     Pre  =>
       D >= Distance_Floor
       and then D <= Distance_Top
       and then A >= 0.0 - Ramp_End_Distance_Residue
       and then A + B <= D + Fit_Slack * D + Fit_Residue
       and then W >= 0.0
       and then W * Half_Less <= B + Reach_Residue,
     Post => Fit_Is_Bounded (D, A, B, W)
   is
   begin
      pragma Assert (W * Half_Less >= 0.0);
   end Lemma_Real_Fit;

   procedure Lemma_Real_Remainder (D, A, B, W, R1, X : Real)
   with
     Pre  =>
       Fit_Is_Bounded (D, A, B, W)
       and then abs (R1 - (D - A)) <= Epsilon * abs (D - A) + Eta
       and then abs (X - (R1 - B)) <= Epsilon * abs (R1 - B) + Eta,
     Post => abs (X - (D - A - B)) <= Remainder_Slack * D and then X <= 2.0 * D
   is
   begin
      pragma Assert (abs (D - A) <= D + D);
      pragma Assert (abs (R1 - (D - A)) <= Epsilon * (D + D) + Eta);
      pragma Assert (abs (R1 - B) <= D + D + D);
   end Lemma_Real_Remainder;
   --  What the two rounded differences leave of the distance.

   procedure Lemma_Real_Quotient (N, Dv, Q, Cq, K : Real)
   with
     Pre  =>
       Dv > 0.0
       and then N >= 0.0
       and then Q * Dv = N
       and then abs (Cq - Q) <= Epsilon * abs Q + Eta
       and then K = Dv * Cq,
     Post => abs (K - N) <= Epsilon * N + Eta * Dv
   is
   begin
      pragma Assert (K - N = Dv * (Cq - Q));
      pragma Assert (Q >= 0.0);
      Lemma_Scale_Monotone (Cq - Q, Epsilon * Q + Eta, Dv);
      Lemma_Scale_Monotone (Q - Cq, Epsilon * Q + Eta, Dv);
      pragma Assert ((Epsilon * Q + Eta) * Dv = Epsilon * N + Eta * Dv);
   end Lemma_Real_Quotient;
   --  A rounded quotient, times its divisor.

   procedure Lemma_Real_Coast (D, A, B, W, X, Rm, K, Pr : Real)
   with
     Pre  =>
       Fit_Is_Bounded (D, A, B, W)
       and then abs (X - (D - A - B)) <= Remainder_Slack * D
       and then (if X >= 0.0 then Rm = X else Rm = 0.0)
       and then Pr >= Peak_Floor
       and then Pr <= Limit_Top
       and then abs (K - Rm) <= Epsilon * Rm + Eta * Pr
       and then D <= Pr * Regular_Coast_Time,
     Post => abs (K - (D - A - B)) <= Coast_Slack * D + Coast_Residue and then K <= (Pr + Pr) * Regular_Coast_Time
   is
   begin
      pragma Assert (abs (Rm - (D - A - B)) <= Fit_Slack * D + Fit_Residue);
      pragma Assert (Rm <= D + D);
      pragma Assert (Eta * Pr <= Eta * Limit_Top);
      pragma Assert (K <= D + D);
   end Lemma_Real_Coast;
   --  The coast time, times the peak: it is what the ramps leave of the distance, and no more than the distance.

   procedure Lemma_Real_Coast_Time (K, Pr, Cc : Real)
   with
     Pre  => Pr > 0.0 and then K = Pr * Cc and then K <= (Pr + Pr) * Regular_Coast_Time,
     Post => Cc <= 2.0 * Regular_Coast_Time
   is
   begin
      pragma Assert ((Pr + Pr) * Regular_Coast_Time = (2.0 * Regular_Coast_Time) * Pr);
      pragma Assert (Cc * Pr <= (2.0 * Regular_Coast_Time) * Pr);
      Lemma_Product_Cancel (Cc, 2.0 * Regular_Coast_Time, Pr);
   end Lemma_Real_Coast_Time;

   procedure Lemma_Real_Coast_Term (D, A, B, W, Pr, P, Cc, K, Q, Mm : Real)
   with
     Pre  =>
       Fit_Is_Bounded (D, A, B, W)
       and then Cc >= 0.0
       and then Pr >= 0.0
       and then P >= 0.0
       and then abs (P - Pr) <= Near_Slack * Pr
       and then K = Pr * Cc
       and then Q = P * Cc
       and then abs (K - (D - A - B)) <= Coast_Slack * D + Coast_Residue
       and then abs (Mm - Q) <= Epsilon * abs Q + Eta,
     Post => abs (Mm - (D - A - B)) <= Coast_Term_Slack * D
   is
   begin
      Lemma_Product_Monotone (0.0, Pr, 0.0, Cc);
      Lemma_Product_Monotone (0.0, P, 0.0, Cc);
      pragma Assert (Q - K = (P - Pr) * Cc);
      Lemma_Scale_Monotone (P - Pr, Near_Slack * Pr, Cc);
      Lemma_Scale_Monotone (Pr - P, Near_Slack * Pr, Cc);
      pragma Assert ((Near_Slack * Pr) * Cc = Near_Slack * K);
      pragma Assert (abs (Q - K) <= Near_Slack * K);
      pragma Assert (K <= D + D);
      pragma Assert (abs (Mm - (D - A - B)) <= abs (Mm - Q) + abs (Q - K) + abs (K - (D - A - B)));
      pragma Assert (K <= D + Coast_Slack * D + 3.0 * Coast_Residue);
      pragma Assert (abs (Mm - Q) <= Epsilon * (K + Near_Slack * K) + Eta);
   end Lemma_Real_Coast_Term;
   --  The product of the computed peak and the coast time, as it is rounded.

   procedure Lemma_Real_Travel (D, A, B, B2, W, Mm, S1, T : Real)
   with
     Pre  =>
       Fit_Is_Bounded (D, A, B, W)
       and then abs (B2 - B) <= Shift_Slack * W + Shift_Residue
       and then abs (Mm - (D - A - B)) <= Coast_Term_Slack * D
       and then abs (S1 - (A + Mm)) <= Epsilon * abs (A + Mm) + Eta
       and then abs (T - (S1 + B2)) <= Epsilon * abs (S1 + B2) + Eta,
     Post => abs (T - D) + Three_Eta <= Passing_Slack * D and then T > 0.0
   is
   begin
      pragma Assert (W <= 2.0001 * D);
      pragma Assert (abs (B2 - B) <= 2.0002 * Shift_Slack * D);
      pragma Assert (abs (A + Mm) <= D + D);
      pragma Assert (abs (S1) <= D + D + D);
      pragma Assert (abs (B2) <= D + D);
      pragma Assert (abs (S1 + B2) <= 5.0 * D);
      pragma Assert (abs (T - D) <= abs (T - (S1 + B2)) + abs (S1 - (A + Mm)) + abs (Mm - (D - A - B)) + abs (B2 - B));
   end Lemma_Real_Travel;
   --  The travel which Profile_Is_Valid computes, against the distance: about three times Near_Slack of it at
   --  most, where the check allows more than four.

   ------------------------------------------------------------------------------------------------------------------
   --  The two ramps and the distance
   ------------------------------------------------------------------------------------------------------------------

   function Decel_Reach (Decel : Feedrate_Profile_Times; Peak : Velocity) return Real
   is (R (Peak) * Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4))));
   --  The peak times the duration of the exact deceleration ramp: W.

   function Decel_Loss (Decel : Feedrate_Profile_Times; Cm : Crackle) return Real
   is (Exact_Gain (R (Cm), R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)))
       * Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4))));
   --  The speed which that ramp loses times its duration: U.

   function Decel_Is_Bounded
     (Decel : Feedrate_Profile_Times; Decel_Distance : Length; Peak : Velocity; Cm : Crackle) return Boolean
   is (Decel_Reach (Decel, Peak) >= 0.0
       and then Decel_Loss (Decel, Cm) >= 0.0
       and then
         Decel_Loss (Decel, Cm) <= Decel_Reach (Decel, Peak) + Change_Slack * Decel_Reach (Decel, Peak) + Reach_Residue
       and then Decel_Reach (Decel, Peak) * Half_Less <= R (Decel_Distance) + Reach_Residue
       and then
         R (Decel_Distance)
         <= Decel_Reach (Decel, Peak) + Ramp_End_Slack * Decel_Reach (Decel, Peak) + Ramp_End_Distance_Residue
       and then
         abs (R (Decel_Distance) - (Decel_Reach (Decel, Peak) - Decel_Loss (Decel, Cm) / 2.0))
         <= Ramp_End_Slack * (Decel_Reach (Decel, Peak) + Decel_Loss (Decel, Cm) / 2.0) + Ramp_End_Distance_Residue);
   --  What Lemma_Real_Decel_Reach says of the distance of the deceleration ramp from Peak.

   procedure Lemma_Decel_Is_Bounded
     (Decel : Feedrate_Profile_Times; Decel_Distance : Length; Peak, End_Vel : Velocity; Cm : Crackle)
   with
     Pre  =>
       Times_In_Range (Decel)
       and then Ramp_Is_Short (Decel)
       and then End_Vel >= No_Speed
       and then End_Vel <= Peak
       and then Peak <= Speed_Max
       and then Cm >= Crackle_Limit_Min
       and then Cm <= Crackle_Limit_Max
       and then Gain_Is_Exact (Cm, Decel, abs (End_Vel - Peak))
       and then Decel_Distance = Fast_Distance_At_Max_Time (Decel, -Cm, Peak),
     Post =>
       Decel_Is_Bounded (Decel, Decel_Distance, Peak, Cm)
       and then R (Peak) >= 0.0
       and then R (Peak) <= Limit_Top
       and then Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4))) >= 0.0
       and then Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4))) <= Duration_Top
   is
      Pr : constant Real := R (Peak);
      G  : constant Real := Exact_Gain (R (Cm), R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)));
      TB : constant Real := Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)));
   begin
      Lemma_Short_Is_Bounded (Decel, Cm, Peak);
      Lemma_Decel_End (Decel, Cm, Peak);
      Lemma_Change_Is_Near (End_Vel, Peak);
      Lemma_Real_Change (R (abs (End_Vel - Peak)), R (End_Vel), Pr, G);
      Rounding.Lemma_Same (Decel_Distance, Fast_Distance_At_Max_Time (Decel, -Cm, Peak));
      Lemma_Real_Decel_Reach (Pr, G, TB, Pr * TB, G * TB, R (Decel_Distance));
   end Lemma_Decel_Is_Bounded;

   function Accel_Is_Bounded (Accel : Feedrate_Profile_Times; Accel_Distance : Length; Peak : Velocity) return Boolean
   is (R (Accel_Distance) >= 0.0 - Ramp_End_Distance_Residue
       and then
         R (Accel_Distance)
         <= R (Peak) * Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4)))
            + Reach_Slack * (R (Peak) * Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4))))
            + Reach_Residue);
   --  The distance of the acceleration ramp is not negative and no more than its peak for as long as it lasts.

   procedure Lemma_Real_Accel_Travel (Vs, Pr, GA, TA, A : Real)
   with
     Pre  =>
       Vs >= 0.0
       and then Vs <= Pr
       and then Pr <= Limit_Top
       and then GA >= 0.0
       and then abs (GA - (Pr - Vs)) <= Change_Slack * (Pr - Vs) + Change_Residue
       and then TA >= 0.0
       and then TA <= Duration_Top
       and then abs (A - (Vs + GA / 2.0) * TA) <= Ramp_End_Slack * ((Vs + GA / 2.0) * TA) + Ramp_End_Distance_Residue,
     Post => A >= 0.0 - Ramp_End_Distance_Residue and then A <= Pr * TA + Reach_Slack * (Pr * TA) + Reach_Residue
   is
      XA  : constant Real := (Vs + GA / 2.0) * TA;
      Top : constant Real := Pr + Change_Slack * Pr + Change_Residue;
      Y   : constant Real := Pr * TA;
   begin
      Lemma_Product_Monotone (0.0, Vs + GA / 2.0, 0.0, TA);
      Lemma_Product_Monotone (0.0, Pr, 0.0, TA);
      Lemma_Scale_Monotone (Vs + GA / 2.0, Top, TA);
      pragma Assert (Top * TA = Y + Change_Slack * Y + Change_Residue * TA);
      pragma Assert (Change_Residue * TA <= Change_Residue * Duration_Top);
      pragma Assert (XA <= Y + Change_Slack * Y + Change_Residue * Duration_Top);
   end Lemma_Real_Accel_Travel;

   procedure Lemma_Accel_Is_Bounded
     (Accel : Feedrate_Profile_Times; Accel_Distance : Length; Start_Vel, Peak : Velocity; Cm : Crackle)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Ramp_Is_Short (Accel)
       and then Start_Vel >= No_Speed
       and then Start_Vel <= Peak
       and then Peak <= Speed_Max
       and then Cm >= Crackle_Limit_Min
       and then Cm <= Crackle_Limit_Max
       and then Gain_Is_Exact (Cm, Accel, abs (Start_Vel - Peak))
       and then Accel_Distance = Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel),
     Post =>
       Accel_Is_Bounded (Accel, Accel_Distance, Peak)
       and then Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4))) >= 0.0
       and then Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4))) <= Duration_Top
   is
      GA : constant Real := Exact_Gain (R (Cm), R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4)));
      TA : constant Real := Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4)));
   begin
      Lemma_Short_Is_Bounded (Accel, Cm, Start_Vel);
      Lemma_Accel_End (Accel, Cm, Start_Vel);
      Lemma_Change_Is_Near (Start_Vel, Peak);
      Lemma_Real_Change (R (abs (Start_Vel - Peak)), R (Start_Vel), R (Peak), GA);
      Rounding.Lemma_Same (Accel_Distance, Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel));
      Lemma_Real_Accel_Travel (R (Start_Vel), R (Peak), GA, TA, R (Accel_Distance));
   end Lemma_Accel_Is_Bounded;

   procedure Lemma_Distance_Range (Distance : Length)
   with
     Pre  => Distance >= Distance_Min and then Distance <= Distance_Max,
     Post => R (Distance) >= Distance_Floor and then R (Distance) <= Distance_Top
   is
   begin
      Lemma_Limit_Range (Distance);
   end Lemma_Distance_Range;

   procedure Lemma_Peak_Range (Peak : Velocity)
   with
     Pre  => Peak >= Peak_Min and then Peak <= Speed_Max,
     Post => R (Peak) >= Peak_Floor and then R (Peak) <= Limit_Top
   is
      Floor : constant Dimensioned_Float := 2#1.0#E-200;
   begin
      Rounding.Lemma_Order (Floor, Peak);
      pragma Assert (R (Floor) = Peak_Floor);
      Lemma_Speed_Range (Peak);
   end Lemma_Peak_Range;

   procedure Lemma_Fit
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm),
     Post =>
       Fit_Is_Bounded (R (Distance), R (Accel_Distance), R (Decel_Distance), Decel_Reach (Decel, Peak))
       and then Decel_Is_Bounded (Decel, Decel_Distance, Peak, Cm)
       and then R (Peak) >= Peak_Floor
       and then R (Peak) <= Limit_Top
       and then R (Distance) <= R (Peak) * Regular_Coast_Time
   is
   begin
      Lemma_Distance_Range (Distance);
      Lemma_Peak_Range (Peak);
      Lemma_Accel_Is_Bounded (Accel, Accel_Distance, Start_Vel, Peak, Cm);
      Lemma_Decel_Is_Bounded (Decel, Decel_Distance, Peak, End_Vel, Cm);
      Float_Lemmas.Lemma_Rounding_Error_Add (Accel_Distance, Decel_Distance);
      Rounding.Lemma_Order (Accel_Distance + Decel_Distance, Distance);
      Lemma_Real_Sum_Fits (R (Distance), R (Accel_Distance), R (Decel_Distance), R (Accel_Distance + Decel_Distance));
      Lemma_Real_Fit (R (Distance), R (Accel_Distance), R (Decel_Distance), Decel_Reach (Decel, Peak));
   end Lemma_Fit;
   --  What two sound ramps which fit in the distance are bounded by.

   ------------------------------------------------------------------------------------------------------------------
   --  The coast
   ------------------------------------------------------------------------------------------------------------------

   function Remainder_Is_Left (Remainder, Distance, Accel_Distance, Decel_Distance : Length) return Boolean
   is (abs (R (Remainder) - (R (Distance) - R (Accel_Distance) - R (Decel_Distance))) <= Remainder_Slack * R (Distance)
       and then R (Remainder) <= 2.0 * R (Distance));
   --  Remainder is what the ramps leave of the distance, to the rounding of two differences.

   procedure Lemma_Remainder
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then abs Distance <= Distance_Max
       and then Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm),
     Post =>
       Remainder_Is_Left (Distance - Accel_Distance - Decel_Distance, Distance, Accel_Distance, Decel_Distance)
       and then Distance - Accel_Distance - Decel_Distance <= Checked.Quotient_Distance_Max
   is
      Top : constant Length := Checked.Quotient_Distance_Max;
   begin
      Lemma_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Distance, Accel_Distance);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Distance - Accel_Distance, Decel_Distance);
      Lemma_Real_Remainder
        (R (Distance),
         R (Accel_Distance),
         R (Decel_Distance),
         Decel_Reach (Decel, Peak),
         R (Distance - Accel_Distance),
         R (Distance - Accel_Distance - Decel_Distance));
      pragma Assert (R (Top) = 2.0 * Distance_Top);
      Rounding.Lemma_Order (Distance - Accel_Distance - Decel_Distance, Top);
   end Lemma_Remainder;

   procedure Lemma_Remainder_Is_Bounded
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean) is
   begin
      if Regular then
         Lemma_Remainder (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      end if;
   end Lemma_Remainder_Is_Bounded;

   procedure Lemma_Coast_Divided
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Remainder                      : Length;
      Coast                          : Time;
      Regular                        : Boolean)
   is
      Left : constant Length := Distance - Accel_Distance - Decel_Distance;
      Zero : constant Length := 0.0 * mm;
      Top  : constant Time := Regular_Coast_Time_Max;
      D    : constant Real := R (Distance);
      A    : constant Real := R (Accel_Distance);
      B    : constant Real := R (Decel_Distance);
      Pr   : constant Real := R (Peak);
      Rm   : constant Real := R (Remainder);
      Cc   : constant Real := R (Coast);
      K    : constant Real := Pr * Cc;
   begin
      if not Regular then
         return;
      end if;
      Lemma_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      Lemma_Remainder (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      pragma Assert (R (Zero) = 0.0);
      Rounding.Lemma_Order (Zero, Left);
      if Left >= Zero then
         Rounding.Lemma_Same (Remainder, Left);
      else
         Rounding.Lemma_Same (Remainder, Zero);
      end if;
      pragma Assert (if R (Left) >= 0.0 then Rm = R (Left) else Rm = 0.0);
      Rounding.Lemma_Nonnegative (Remainder);
      Float_Lemmas.Lemma_Rounding_Error_Div (Remainder, Peak);
      Rounding.Lemma_Same (Coast, Remainder / Peak);
      Lemma_Real_Quotient (Rm, Pr, Rm / Pr, Cc, K);
      Lemma_Real_Coast (D, A, B, Decel_Reach (Decel, Peak), R (Left), Rm, K, Pr);
      Lemma_Real_Coast_Time (K, Pr, Cc);
      pragma Assert (R (Top) = 2.0 * Regular_Coast_Time);
      Rounding.Lemma_Order (Coast, Top);
      pragma Assert (Coast >= No_Time);
      pragma Assert (Coast_Is_Sound (Coast, Distance, Accel_Distance, Decel_Distance, Peak));
   end Lemma_Coast_Divided;

   procedure Lemma_Real_No_Coast (D, A, B, W, Sum : Real)
   with
     Pre  => Fit_Is_Bounded (D, A, B, W) and then abs (Sum - (A + B)) <= Epsilon * abs (A + B) + Eta and then Sum = D,
     Post => abs (0.0 - (D - A - B)) <= Coast_Slack * D + Coast_Residue
   is
   begin
      pragma Assert (abs (A + B) <= D + D + D);
   end Lemma_Real_No_Coast;

   procedure Lemma_Coast_None
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Coast                          : Time;
      Regular                        : Boolean)
   is
      Zero : constant Time := No_Time;
   begin
      if not Regular then
         return;
      end if;
      Lemma_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      Float_Lemmas.Lemma_Rounding_Error_Add (Accel_Distance, Decel_Distance);
      Rounding.Lemma_Same (Accel_Distance + Decel_Distance, Distance);
      Lemma_Real_No_Coast
        (R (Distance),
         R (Accel_Distance),
         R (Decel_Distance),
         Decel_Reach (Decel, Peak),
         R (Accel_Distance + Decel_Distance));
      pragma Assert (R (Zero) = 0.0);
      Rounding.Lemma_Same (Coast, Zero);
      pragma Assert (R (Peak) * R (Coast) = 0.0);
   end Lemma_Coast_None;

   ------------------------------------------------------------------------------------------------------------------
   --  The profile is valid
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Travel_Ranges (Accel_Distance, Peak, Coast, Decel_Distance : Dimensioned_Float)
   with
     Pre  =>
       abs Accel_Distance <= 2#1.0#E970
       and then Peak >= 0.0
       and then Peak <= Near_Peak_Max
       and then Coast >= 0.0
       and then Coast <= 2#1.0#E97
       and then abs Decel_Distance <= 2#1.0#E970,
     Post =>
       Peak * Coast >= 0.0
       and then Peak * Coast <= 2#1.0#E178
       and then abs (Accel_Distance + Peak * Coast) <= 2#1.0#E971
       and then abs (Accel_Distance + Peak * Coast + Decel_Distance) <= 2#1.0#E972
   is
   begin
      pragma Assert (Peak * Coast >= 0.0 and then Peak * Coast <= 2#1.0#E178);
      pragma Assert (abs (Accel_Distance + Peak * Coast) <= 2#1.0#E971);
   end Lemma_Travel_Ranges;
   --  Magnitudes of the terms of the travel, as floating-point values.

   procedure Lemma_Distance_Part
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Coast                          : Time)
   with
     Pre  =>
       Times_In_Range (Accel)
       and then Times_In_Range (Decel)
       and then abs Accel_Distance <= Ramp_Distance_Max
       and then abs Decel_Distance <= Ramp_Distance_Max
       and then Ramps_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm)
       and then Coast_Is_Sound (Coast, Distance, Accel_Distance, Decel_Distance, Peak)
       and then Peak_Is_Near (Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel), Peak),
     Post =>
       Checked.Bounded_Travel
         (Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel),
          Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel),
          Coast,
          Fast_Distance_At_Max_Time (Decel, -Cm, Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel)))
       > No_Distance
       and then
         abs (Checked.Bounded_Travel
                (Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel),
                 Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel),
                 Coast,
                 Fast_Distance_At_Max_Time (Decel, -Cm, Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel)))
              - Distance)
         <= 1.0E-9 * Distance
   is
      Peak_F : constant Velocity := Fast_Velocity_At_Max_Time (Accel, Cm, Start_Vel);
      AD_F   : constant Length := Fast_Distance_At_Max_Time (Accel, Cm, Start_Vel);
      DD_F   : constant Length := Fast_Distance_At_Max_Time (Decel, -Cm, Peak_F);
      Moved  : constant Length := Peak_F * Coast;
      Travel : constant Length := Checked.Bounded_Travel (AD_F, Peak_F, Coast, DD_F);
      Zero   : constant Length := No_Distance;
      D      : constant Real := R (Distance);
      A      : constant Real := R (Accel_Distance);
      B      : constant Real := R (Decel_Distance);
      B2     : constant Real := R (DD_F);
      Pr     : constant Real := R (Peak);
      P      : constant Real := R (Peak_F);
      Cc     : constant Real := R (Coast);
      TB     : constant Real := Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)));
      W      : constant Real := Decel_Reach (Decel, Peak);
      U      : constant Real := Decel_Loss (Decel, Cm);
   begin
      Lemma_Fit (Accel, Decel, Accel_Distance, Decel_Distance, Start_Vel, Peak, End_Vel, Distance, Cm);
      Rounding.Lemma_Nonnegative (Peak_F);
      Rounding.Lemma_Nonnegative (Coast);
      Rounding.Lemma_Same (Accel_Distance, AD_F);
      Lemma_Short_Is_Bounded (Decel, Cm, Peak_F);
      Lemma_Decel_End (Decel, Cm, Peak_F);
      Lemma_Real_Decel_Shift (Pr, P, TB, W, U, P * TB, B, B2);
      Lemma_Travel_Ranges (AD_F, Peak_F, Coast, DD_F);
      Float_Lemmas.Lemma_Rounding_Error_Mul (Peak_F, Coast);
      Lemma_Real_Coast_Term (D, A, B, W, Pr, P, Cc, Pr * Cc, P * Cc, R (Moved));
      Float_Lemmas.Lemma_Rounding_Error_Add (AD_F, Moved);
      Float_Lemmas.Lemma_Rounding_Error_Add (AD_F + Moved, DD_F);
      Lemma_Real_Travel (D, A, B, B2, W, R (Moved), R (AD_F + Moved), R (Travel));
      Lemma_Check_Passes (Travel, Distance, Distance);
      pragma Assert (R (Zero) = 0.0);
      Rounding.Lemma_Order (Travel, Zero);
   end Lemma_Distance_Part;
   --  The comparison of the travel passes, and the travel is positive.

   procedure Lemma_No_Travel (Accel_Distance, Peak, Coast, Decel_Distance : Dimensioned_Float)
   with
     Post =>
       (if Accel_Distance = 0.0 and then Coast = 0.0 and then Decel_Distance = 0.0
        then Accel_Distance + Peak * Coast + Decel_Distance = 0.0)
   is
   begin
      pragma Assert (if Coast = 0.0 then Peak * Coast = 0.0);
   end Lemma_No_Travel;
   --  A profile in which nothing lasts covers nothing.

   procedure Lemma_Positive_Sum (X, Y, Z : Dimensioned_Float)
   with
     Pre  =>
       X >= 0.0
       and then X <= 2#1.0#E170
       and then Y >= 0.0
       and then Y <= 2#1.0#E170
       and then Z >= 0.0
       and then Z <= 2#1.0#E170
       and then (X > 0.0 or else Y > 0.0 or else Z > 0.0),
     Post => X + Y + Z > 0.0
   is
   begin
      pragma Assert (X + Y >= X and then X + Y >= Y);
      pragma Assert (X + Y + Z >= X + Y and then X + Y + Z >= Z);
   end Lemma_Positive_Sum;
   --  A sum of times which are not negative, one of which is positive.

   procedure Lemma_Takes_Time (Profile : Feedrate_Profile; Start_Vel : Velocity; Cm : Crackle)
   with
     Pre  =>
       Times_In_Range (Profile.Accel)
       and then Times_In_Range (Profile.Decel)
       and then Profile.Coast >= No_Time
       and then Profile.Coast <= Phase_Time_Max
       and then abs Cm <= Crackle_Limit_Max
       and then abs Start_Vel <= Speed_Max
       and then
         Checked.Bounded_Travel
           (Fast_Distance_At_Max_Time (Profile.Accel, Cm, Start_Vel),
            Fast_Velocity_At_Max_Time (Profile.Accel, Cm, Start_Vel),
            Profile.Coast,
            Fast_Distance_At_Max_Time (Profile.Decel, -Cm, Fast_Velocity_At_Max_Time (Profile.Accel, Cm, Start_Vel)))
         > No_Distance,
     Post => Total_Time (Profile) > No_Time
   is
      Peak_F : constant Velocity := Fast_Velocity_At_Max_Time (Profile.Accel, Cm, Start_Vel);
      AD_F   : constant Length := Fast_Distance_At_Max_Time (Profile.Accel, Cm, Start_Vel);
      DD_F   : constant Length := Fast_Distance_At_Max_Time (Profile.Decel, -Cm, Peak_F);
   begin
      Lemma_No_Travel (AD_F, Peak_F, Profile.Coast, DD_F);
      pragma
        Assert
          (not Times_Are_Zero (Profile.Accel)
           or else Profile.Coast > No_Time
           or else not Times_Are_Zero (Profile.Decel));
      Lemma_Positive_Sum (Total_Time (Profile.Accel), Profile.Coast, Total_Time (Profile.Decel));
   end Lemma_Takes_Time;
   --  A profile which travels has a phase or a coast which lasts.

   procedure Lemma_Profile_Is_Valid
     (Profile                        : Feedrate_Profile;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean)
   is
      Peak_F : constant Velocity := Fast_Velocity_At_Max_Time (Profile.Accel, Cm, Start_Vel);
      AD_F   : constant Length := Fast_Distance_At_Max_Time (Profile.Accel, Cm, Start_Vel);
      DD_F   : constant Length := Fast_Distance_At_Max_Time (Profile.Decel, -Cm, Peak_F);
   begin
      if not Regular then
         return;
      end if;
      Lemma_Speed_Part (Profile.Accel, Profile.Decel, Start_Vel, Peak, End_Vel, Cm);
      Lemma_Distance_Part
        (Profile.Accel,
         Profile.Decel,
         Accel_Distance,
         Decel_Distance,
         Start_Vel,
         Peak,
         End_Vel,
         Distance,
         Cm,
         Profile.Coast);
      Lemma_Takes_Time (Profile, Start_Vel, Cm);
      pragma Assert (Passes_Validity_Checks (Profile, Distance, Start_Vel, End_Vel, Cm, Peak_F, AD_F, DD_F));
      pragma Assert (Meets_Validity_Checks (Profile, Distance, Start_Vel, End_Vel, Cm, Peak_F, AD_F, DD_F));
      pragma Assert (Profile_Is_Short (Profile));
   end Lemma_Profile_Is_Valid;

   ------------------------------------------------------------------------------------------------------------------
   --  The peak which the search finds
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Real_Reach (D, A, B, Sum, Y, W, Pr, TA, TB : Real)
   with
     Pre  =>
       D >= Distance_Floor
       and then abs (Sum - (A + B)) <= Epsilon * abs (A + B) + Eta
       and then Sum > D
       and then Pr >= 0.0
       and then TA >= 0.0
       and then TA <= Duration_Top
       and then TB >= 0.0
       and then TB <= Duration_Top
       and then Y = Pr * TA
       and then W = Pr * TB
       and then A <= Y + Reach_Slack * Y + Reach_Residue
       and then B <= W + Ramp_End_Slack * W + Ramp_End_Distance_Residue,
     Post => D <= Reach_Time * Pr
   is
   begin
      Lemma_Scale_Monotone (TA, Duration_Top, Pr);
      Lemma_Scale_Monotone (TB, Duration_Top, Pr);
      pragma Assert (Y <= Duration_Top * Pr and then W <= Duration_Top * Pr);
      Lemma_Product_Monotone (0.0, Pr, 0.0, TA);
      Lemma_Product_Monotone (0.0, Pr, 0.0, TB);
      pragma Assert (A + B > 0.0);
      pragma Assert (A + B + Epsilon * (A + B) + Eta > D);
   end Lemma_Real_Reach;
   --  Two ramps whose rounded sum is more than D last long enough at their peak to cover it.

   procedure Lemma_Ramps_Reach
     (Accel, Decel                   : Feedrate_Profile_Times;
      Accel_Distance, Decel_Distance : Length;
      Start_Vel, Peak, End_Vel       : Velocity;
      Distance                       : Length;
      Cm                             : Crackle;
      Regular                        : Boolean)
   is
      TA : constant Real := Exact_Duration (R (Accel (1)), R (Accel (2)), R (Accel (3)), R (Accel (4)));
      TB : constant Real := Exact_Duration (R (Decel (1)), R (Decel (2)), R (Decel (3)), R (Decel (4)));
      Pr : constant Real := R (Peak);
   begin
      if not Regular or else not (Accel_Distance + Decel_Distance > Distance) then
         return;
      end if;
      Lemma_Distance_Range (Distance);
      Lemma_Accel_Is_Bounded (Accel, Accel_Distance, Start_Vel, Peak, Cm);
      Lemma_Decel_Is_Bounded (Decel, Decel_Distance, Peak, End_Vel, Cm);
      Float_Lemmas.Lemma_Rounding_Error_Add (Accel_Distance, Decel_Distance);
      Rounding.Lemma_Order (Accel_Distance + Decel_Distance, Distance);
      Lemma_Real_Reach
        (R (Distance),
         R (Accel_Distance),
         R (Decel_Distance),
         R (Accel_Distance + Decel_Distance),
         Pr * TA,
         Pr * TB,
         Pr,
         TA,
         TB);
   end Lemma_Ramps_Reach;

   Search_Tolerance : constant := 2.0**(-40);
   --  The real which the tolerance of the search for the peak denotes.

   function Close_Above (High, Low : Dimensionless) return Boolean is
      Tolerance : constant Dimensionless := 2.0**(-40);
   begin
      Float_Lemmas.Lemma_Rounding_Error_Sub (High, Low);
      Float_Lemmas.Lemma_Rounding_Error_Mul (Tolerance, Low);
      Rounding.Lemma_Nonnegative (Low);
      Rounding.Lemma_Order (Low, High);
      Rounding.Lemma_Order (High - Low, Tolerance * Low);
      pragma Assert (R (Tolerance) = Search_Tolerance);
      return Searches.Is_Close (High, Low, Tolerance);
   end Close_Above;

   procedure Lemma_Peak_Is_Reached (Low : Dimensionless; Distance : Length) is
      Next  : constant Dimensionless := To_Real (To_Bits (Low) + 1);
      Floor : constant Dimensionless := 2#1.0#E-200;
      Top   : constant Real := R (Low) + Close_Slack * R (Low) + Close_Residue;
   begin
      Lemma_Distance_Range (Distance);
      Rounding.Lemma_Nonnegative (Low);
      Lemma_Next_Is_Close (Low);
      pragma Assert (R (Next) <= Top);
      pragma
        Assert
          (for some Pattern in Bits range To_Bits (Low) + 1 .. Last_Pattern =>
             Reaches (Distance, To_Real (Pattern)) and then R (To_Real (Pattern)) <= Top);
      pragma Assert (R (Distance) <= Reach_Time * Top);
      pragma Assert (R (Floor) = Peak_Floor);
      Rounding.Lemma_Order (Floor, Low);
   end Lemma_Peak_Is_Reached;

   procedure Lemma_Found_Peak
     (Found : Dimensionless; Peak, Max_Vel : Velocity; Distance : Length; Searched : Boolean; Regular : Boolean) is
   begin
      if not Regular then
         return;
      end if;
      Rounding.Lemma_Same (Peak, Found);
      Rounding.Lemma_Nonnegative (Found);
      if Searched then
         Lemma_Peak_Is_Reached (Found, Distance);
         pragma Assert (R (Distance) <= Found_Reach_Time * R (Peak));
      else
         Rounding.Lemma_Same (Found, Max_Vel);
      end if;
   end Lemma_Found_Peak;

   procedure Lemma_Sum_Is_Below (A, B, D : Dimensioned_Float)
   with
     Pre  => abs D <= 2#1.0#E80 and then abs A <= 2#1.0#E970 and then abs B <= 2#1.0#E970 and then A + B < D,
     Post => R (A) + R (B) < R (D)
   is
   begin
      pragma Assert (D * 1.0 = D);
   end Lemma_Sum_Is_Below;
   --  A sum which rounds to less than a machine number is less than it.

   procedure Lemma_Difference_Is_Above (D, A, B : Dimensioned_Float)
   with
     Pre  =>
       abs D <= 2#1.0#E80 and then abs A <= 2#1.0#E970 and then abs B <= 2#1.0#E970 and then R (D) - R (A) > R (B),
     Post => D - A >= B
   is
   begin
      pragma Assert (B * 1.0 = B);
   end Lemma_Difference_Is_Above;
   --  A difference which is more than a machine number rounds to no less than it.

   procedure Lemma_Left_Over (D, A, B : Dimensioned_Float) is
   begin
      Lemma_Sum_Is_Below (A, B, D);
      Lemma_Difference_Is_Above (D, A, B);
      pragma Assert (D - A >= B);
   end Lemma_Left_Over;

   procedure Lemma_Same_Real (X, Y : Dimensioned_Float) is
   begin
      Rounding.Lemma_Same (X, Y);
   end Lemma_Same_Real;

end Prunt.Motion_Planner.Trajectory.Solvers.Completeness;
