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
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

with Prunt.Motion_Planner.Trajectory.Evaluation.Scale;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Reflection;
with Prunt.Motion_Planner.Trajectory.Rounding;

package body Prunt.Motion_Planner.Trajectory.Profiles.Distance_Bounds
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  The parts of the bound
   ------------------------------------------------------------------------------------------------------------------

   L_Slack : constant := 2.0**(-40);
   L_Rest  : constant := 2.0**(-149);
   --  Evaluated_Distance_Slack and Evaluated_Distance_Residue: the rounding of the evaluation.

   B_Slack : constant := 2.0**(-46);
   B_Rest  : constant := 2.0**(-1060);
   --  Stage_Rounding.Boundary_Unit_Slack and Boundary_Unit_Residue: how far the rounded duration is from the exact
   --  one.

   T_Slack : constant := 2.0**(-44);
   T_Rest  : constant := 2.0**(-1050);
   --  Stage_Rounding.Time_Slack and Time_Residue: how far the selected time is from the exact one.

   V_Slack : constant := 2.0**(-44);
   V_Rest  : constant := 2.0**(-700);
   --  Ramp_End_Slack and Ramp_End_Velocity_Residue: how far the final speed as evaluated is from the exact one.

   R_Slack : constant := 2.0**(-39);
   R_Rest  : constant := 2.0**(-1000);
   --  Rest_Speed_Slack and Rest_Speed_Residue: how far below zero a final speed can be which is taken for rest.

   D_Cap : constant := 2.0**84;
   S_Cap : constant := 2.0**400;
   G_Cap : constant := 2.0**416;
   --  No duration, starting speed or bound of the change of speed of a ramp of Evaluation_Is_Bounded is larger.

   P_168 : constant := 2.0**168;
   P_252 : constant := 2.0**252;
   P_336 : constant := 2.0**336;
   P_80  : constant := 2.0**80;

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Scaled (A, X, Y : Real) with Pre => A >= 0.0 and then X <= Y, Post => A * X <= A * Y is
   begin
      null;
   end Lemma_Scaled;

   procedure Lemma_Product (A, B, X, Y : Real)
   with Pre => A >= 0.0 and then A <= B and then X >= 0.0 and then X <= Y, Post => A * X >= 0.0 and then A * X <= B * Y
   is
   begin
      pragma Assert (A * X <= B * X);
      pragma Assert (B * X <= B * Y);
   end Lemma_Product;

   procedure Lemma_Abs_Product (A, B : Real) with Post => abs (A * B) = abs A * abs B is
   begin
      null;
   end Lemma_Abs_Product;

   procedure Lemma_Forward_Sum (P1, P2, P3, X, Y, A, Gm : Real)
   with
     Pre  =>
       X >= 0.0
       and then Y >= 0.0
       and then A >= 0.0
       and then A <= S_Cap
       and then Gm >= 0.0
       and then Gm <= G_Cap
       and then P1 <= L_Slack * (X + B_Slack * X + B_Rest * A + 3.0 * Y) + L_Rest
       and then P2 <= B_Slack * X + B_Rest * A
       and then P3 <= T_Slack * Y + T_Rest * Gm,
     Post => P1 + P2 + P3 <= Distance_Slack * (X + Y) + Distance_Residue
   is
   begin
      null;
   end Lemma_Forward_Sum;

   procedure Lemma_Forward_Core (F, E, Vs, Tf, Tau, G, Er, N, D, Gm, Sign : Real)
   with
     Pre  =>
       (Sign = 1.0 or else Sign = 0.0 - 1.0)
       and then D >= 0.0
       and then abs Vs <= S_Cap
       and then Gm >= 0.0
       and then Gm <= G_Cap
       and then Tau >= 0.0
       and then Tau <= Tf
       and then Tf - Tau <= B_Slack * D + B_Rest
       and then Tf <= D + (B_Slack * D + B_Rest)
       and then N >= 0.0
       and then N <= 3.0 * (Gm * D)
       and then abs (F - (Vs * Tf + Sign * G)) <= L_Slack * (abs Vs * Tf + N) + L_Rest
       and then E = Vs * Tau + Sign * Er
       and then abs (G - Er) <= Gm * (T_Slack * D + T_Rest),
     Post => abs (F - E) <= Distance_Slack * ((abs Vs + Gm) * D) + Distance_Residue
   is
      A  : constant Real := abs Vs;
      X  : constant Real := A * D;
      Y  : constant Real := Gm * D;
      BT : constant Real := B_Slack * D + B_Rest;
      E1 : constant Real := F - (Vs * Tf + Sign * G);
      E2 : constant Real := Vs * (Tf - Tau);
      E3 : constant Real := Sign * (G - Er);
   begin
      pragma Assert (F - E = E1 + E2 + E3);
      Lemma_Abs_Product (Vs, Tf - Tau);
      Lemma_Scaled (A, Tf - Tau, BT);
      pragma Assert (abs E2 <= A * BT);
      pragma Assert (A * BT = B_Slack * X + B_Rest * A);
      Lemma_Abs_Product (Sign, G - Er);
      pragma Assert (abs E3 = abs (G - Er));
      pragma Assert (Gm * (T_Slack * D + T_Rest) = T_Slack * Y + T_Rest * Gm);
      Lemma_Scaled (A, Tf, D + BT);
      pragma Assert (A * (D + BT) = X + B_Slack * X + B_Rest * A);
      pragma Assert (A * Tf + N <= X + B_Slack * X + B_Rest * A + 3.0 * Y);
      Lemma_Scaled (L_Slack, A * Tf + N, X + B_Slack * X + B_Rest * A + 3.0 * Y);
      pragma Assert (abs E1 <= L_Slack * (X + B_Slack * X + B_Rest * A + 3.0 * Y) + L_Rest);
      Lemma_Product (A, A, D, D);
      Lemma_Product (Gm, Gm, D, D);
      pragma Assert ((A + Gm) * D = X + Y);
      Lemma_Forward_Sum (abs E1, abs E2, abs E3, X, Y, A, Gm);
      pragma Assert (abs (F - E) <= abs E1 + abs E2 + abs E3);
   end Lemma_Forward_Core;
   --  A ramp which is evaluated forwards: the rounding of the evaluation, the time past the end of the exact
   --  ramp at the starting speed, and what the error of the selected time costs the distance from rest.

   procedure Lemma_Backward_Sum (PL, P2, P3, P4, X, Y, A, Gm, D : Real)
   with
     Pre  =>
       X >= 0.0
       and then Y >= 0.0
       and then A >= 0.0
       and then A <= S_Cap
       and then Gm >= 0.0
       and then Gm <= G_Cap
       and then D >= 0.0
       and then D <= D_Cap
       and then PL <= L_Slack * (X + Y / 2.0 + X + T_Slack * X + T_Rest * A + 3.0 * Y) + L_Rest
       and then P2 <= T_Slack * X + T_Rest * A
       and then P3 <= R_Slack * X + V_Slack * (X + Y) + (R_Rest + V_Rest) * D
       and then P4 <= 2.0 * T_Slack * Y + 2.0 * T_Rest * Gm,
     Post => PL + P2 + 2.0 * P3 + P4 <= Distance_Slack * (X + Y) + Distance_Residue
   is
   begin
      null;
   end Lemma_Backward_Sum;

   function Not_Below_Zero (X : Real) return Real renames Evaluation.Stages.Not_Below_Zero;
   --  What Distance_At_Time does to the distance of a ramp which it evaluates backwards.

   procedure Lemma_Kept_Above (X, E, Low : Real)
   with Pre => Low >= 0.0 and then E >= 0.0 - Low, Post => abs (Not_Below_Zero (X) - E) <= abs (X - E) + Low
   is
   begin
      null;
   end Lemma_Kept_Above;
   --  Keeping a value from falling below zero moves it no further from one which is itself not far below zero.

   procedure Lemma_Backward_Core (F, E, Vs, V, Vf, Fv, Tau, Rt, G, Eq, N, D, Gm, Gain, W : Real)
   with
     Pre  =>
       D >= 0.0
       and then D <= D_Cap
       and then abs Vs <= S_Cap
       and then Gain >= 0.0
       and then Gain <= Gm
       and then Gm <= G_Cap
       and then Tau >= 0.0
       and then Tau <= D
       and then V >= 0.0
       and then V >= Fv
       and then (V = 0.0 or else V = Fv)
       and then V <= abs Vs
       and then Fv >= 0.0 - R_Slack * abs Vs - R_Rest
       and then abs (Fv - Vf) <= V_Slack * (abs Vs + Gain) + V_Rest
       and then Rt >= 0.0
       and then abs (Rt - (D - Tau)) <= T_Slack * D + T_Rest
       and then abs (Eq - G) <= Gain * (2.0 * (T_Slack * D + T_Rest))
       and then Eq >= 0.0
       and then Eq <= Gain * D / 2.0
       and then E = Vf * Tau + Gain * D / 2.0 - Eq
       and then W = (V + Gain / 2.0) * D
       and then N >= 0.0
       and then N <= 3.0 * (Gm * D)
       and then abs (F - Not_Below_Zero (W - (V * Rt + G))) <= L_Slack * (W + V * Rt + N) + L_Rest,
     Post => abs (F - E) <= Distance_Slack * ((abs Vs + Gm) * D) + Distance_Residue
   is
      A   : constant Real := abs Vs;
      X   : constant Real := A * D;
      Y   : constant Real := Gm * D;
      TE  : constant Real := T_Slack * D + T_Rest;
      Low : constant Real := (R_Slack * A + R_Rest) + (V_Slack * (A + Gain) + V_Rest);
      Z   : constant Real := W - (V * Rt + G);
      E1  : constant Real := V * (D - Rt - Tau);
      E2  : constant Real := (V - Vf) * Tau;
      E3  : constant Real := Eq - G;
      P3  : constant Real := R_Slack * X + V_Slack * (X + Y) + (R_Rest + V_Rest) * D;
   begin
      Lemma_Product (A, A, D, D);
      Lemma_Product (Gain, Gm, D, D);
      pragma Assert (Gain * D <= Y);
      pragma Assert (X >= 0.0 and then Y >= 0.0);
      pragma Assert (P3 >= 0.0);

      --  The value before it is kept above zero, against the exact distance.
      pragma Assert (Z - E = E1 + E2 + E3);
      Lemma_Abs_Product (V, D - Rt - Tau);
      Lemma_Product (abs V, A, abs (D - Rt - Tau), TE);
      pragma Assert (A * TE = T_Slack * X + T_Rest * A);
      pragma Assert (abs E1 <= T_Slack * X + T_Rest * A);
      pragma Assert (abs (V - Vf) <= Low);
      Lemma_Abs_Product (V - Vf, Tau);
      Lemma_Product (abs (V - Vf), Low, Tau, D);
      pragma Assert (Low * D = R_Slack * X + R_Rest * D + V_Slack * (X + Gain * D) + V_Rest * D);
      pragma Assert (Low * D <= P3);
      pragma Assert (abs E2 <= P3);
      Lemma_Scaled (2.0 * TE, Gain, Gm);
      pragma Assert (Gm * (2.0 * TE) = 2.0 * T_Slack * Y + 2.0 * T_Rest * Gm);
      pragma Assert (abs E3 <= 2.0 * T_Slack * Y + 2.0 * T_Rest * Gm);

      --  The exact distance is not far below zero.
      pragma Assert (E >= Vf * Tau);
      pragma Assert (Vf >= 0.0 - Low);
      if Vf >= 0.0 then
         Lemma_Product (0.0, Vf, 0.0, Tau);
         pragma Assert (E >= 0.0);
      else
         Lemma_Product (0.0 - Vf, Low, Tau, D);
         pragma Assert (Vf * Tau >= 0.0 - Low * D);
      end if;
      pragma Assert (E >= 0.0 - P3);
      Lemma_Kept_Above (Z, E, P3);

      --  The rounding of the evaluation.
      Lemma_Product (V, A, D, D);
      pragma Assert (W = V * D + Gain * D / 2.0);
      pragma Assert (W <= X + Y / 2.0);
      pragma Assert (Rt <= D + TE);
      Lemma_Product (V, A, Rt, D + TE);
      pragma Assert (A * (D + TE) = X + T_Slack * X + T_Rest * A);
      pragma Assert (W + V * Rt + N <= X + Y / 2.0 + X + T_Slack * X + T_Rest * A + 3.0 * Y);
      Lemma_Scaled (L_Slack, W + V * Rt + N, X + Y / 2.0 + X + T_Slack * X + T_Rest * A + 3.0 * Y);
      pragma Assert ((A + Gm) * D = X + Y);
      Lemma_Backward_Sum (abs (F - Not_Below_Zero (Z)), abs E1, P3, abs E3, X, Y, A, Gm, D);
      pragma Assert (abs (Z - E) <= abs E1 + abs E2 + abs E3);
      pragma Assert (abs (F - E) <= abs (F - Not_Below_Zero (Z)) + abs (Not_Below_Zero (Z) - E));
   end Lemma_Backward_Core;
   --  A ramp which is evaluated backwards: the rounding of the evaluation, the error of the time which is left
   --  and of the selected time, the error of the final speed twice (in the travel from it, and in how far below
   --  zero the exact distance can be), and what a final speed below zero taken for rest changes.

   Eps : constant := 2.0**(-53);
   Eta : constant := 2.0**(-1075);
   --  Reals.Epsilon and Reals.Eta: the bound of one rounded operation.

   procedure Lemma_Time_Left (Rt, Total, Tf, Tau, D : Real)
   with
     Pre  =>
       D >= 0.0
       and then Tf >= 0.0
       and then Tf <= Total
       and then abs (Total - D) <= B_Slack * D + B_Rest
       and then Tau = (if Tf <= D then Tf else D)
       and then abs (Rt - (Total - Tf)) <= Eps * (Total - Tf) + Eta,
     Post =>
       abs (Rt - (D - Tau)) <= T_Slack * D + T_Rest
       and then abs ((if Rt <= D then Rt else D) - (D - Tau)) <= T_Slack * D + T_Rest
   is
   begin
      pragma Assert (Total - Tf <= D + (B_Slack * D + B_Rest));
      pragma Assert (abs (Rt - (D - Tau)) <= T_Slack * D + T_Rest);
   end Lemma_Time_Left;
   --  The rounded duration less the time is the time which is left of the exact ramp, to the error of a time,
   --  and so is the time which that stands for.

   ------------------------------------------------------------------------------------------------------------------
   --  The ramps and the time
   ------------------------------------------------------------------------------------------------------------------

   function Dur (Profile : Feedrate_Profile_Times) return Real
   is (Evaluation_Bounds.Exact_Duration (Profile));

   function Gain_Bound (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle) return Real
   is (abs R (Max_Crackle) * (Dur (Profile) * Dur (Profile) * Dur (Profile) * Dur (Profile)));
   --  What no change of speed of the ramp exceeds.

   function Rest_Gain (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle) return Real
   is (Velocity_Gain (Rising_Ramp (Profile, Max_Crackle)));
   --  The change of speed of the ramp from rest.

   function Can_Bound
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real) return Boolean
   is (Evaluation_Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Evaluation_Bounds.Is_Instant (Profile, T, Max_Crackle, Start_Vel, Stage, DT));
   --  The precondition of Lemma_Distance_Error.

   function Is_Bound
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real) return Boolean
   is (abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
            - State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Dist)
       <= Distance_Slack * Distance_Size (Profile, Max_Crackle, Start_Vel) + Distance_Residue)
   with Pre => Can_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
   --  Its postcondition.

   function Ramps_Are_Known
     (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (Is_Ramp (To_Ramp (Profile, Max_Crackle, Start_Vel))
       and then Is_Ramp (Rising_Ramp (Profile, Max_Crackle))
       and then Rising_Ramp (Profile, Max_Crackle).C = abs R (Max_Crackle)
       and then Rising_Ramp (Profile, Max_Crackle).Vs = 0.0
       and then Total_Time (Rising_Ramp (Profile, Max_Crackle)) = Dur (Profile)
       and then Total_Time (To_Ramp (Profile, Max_Crackle, Start_Vel)) = Dur (Profile)
       and then Dur (Profile) >= 0.0
       and then Dur (Profile) <= D_Cap
       and then abs R (Start_Vel) <= S_Cap
       and then Rest_Gain (Profile, Max_Crackle) >= 0.0
       and then Rest_Gain (Profile, Max_Crackle) <= Gain_Bound (Profile, Max_Crackle)
       and then Gain_Bound (Profile, Max_Crackle) <= G_Cap
       and then Travel (Rising_Ramp (Profile, Max_Crackle)) = Rest_Gain (Profile, Max_Crackle) * Dur (Profile) / 2.0
       and then Distance_Size (Profile, Max_Crackle, Start_Vel) >= 0.0
       and then
         (abs R (Start_Vel) + Gain_Bound (Profile, Max_Crackle)) * Dur (Profile)
         = Distance_Size (Profile, Max_Crackle, Start_Vel));
   --  The exact ramp and the ramp from rest with its phase times are ramps of the same duration, the change of
   --  speed of the latter is not negative, and the limits of Evaluation_Is_Bounded bound what the proofs below
   --  take the residue of the bound from.

   procedure Lemma_Ramps (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  => Evaluation_Is_Bounded (Profile, Max_Crackle, Start_Vel),
     Post =>
       Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Rounding_Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then Stage_Rounding.Times_OK (Profile (1), Profile (2), Profile (3), Profile (4))
       and then Stage_Rounding.Exact_Duration (Profile (1), Profile (2), Profile (3), Profile (4)) = Dur (Profile)
   is
      Rr : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      D  : constant Real := Dur (Profile);
      AC : constant Real := abs R (Max_Crackle);
   begin
      Rounding.Lemma_Nonnegative (Profile (1));
      Rounding.Lemma_Nonnegative (Profile (2));
      Rounding.Lemma_Nonnegative (Profile (3));
      Rounding.Lemma_Nonnegative (Profile (4));
      Rounding.Lemma_Magnitude (Max_Crackle);
      Evaluation.Stages.Lemma_Rest_Ramp (Profile (1), Profile (2), Profile (3), Profile (4), abs Max_Crackle);
      Evaluation.Stages.Lemma_Small_Speed (Start_Vel, Start_Vel);
      Continuity.Lemma_Peaks (Rr);
      Evaluation.Stages.Lemma_Rising_Travel (Rr);
      pragma Assert (Rr.C = AC);
      pragma Assert (Total_Time (Rr) = D);
      pragma Assert (D >= 0.0);
      pragma Assert (D <= 15.0 * P_80);
      pragma Assert (D <= D_Cap);
      Lemma_Product (D, D_Cap, D, D_Cap);
      pragma Assert (D * D <= P_168);
      Lemma_Product (D * D, P_168, D, D_Cap);
      pragma Assert (D * D * D <= P_252);
      Lemma_Product (D * D * D, P_252, D, D_Cap);
      pragma Assert (D * D * D * D <= P_336);
      Lemma_Product (AC, P_80, D * D * D * D, P_336);
      pragma Assert (Gain_Bound (Profile, Max_Crackle) <= G_Cap);
      pragma Assert (Rest_Gain (Profile, Max_Crackle) <= Gain_Bound (Profile, Max_Crackle));
      pragma Assert (Travel (Rr) = Rest_Gain (Profile, Max_Crackle) * D / 2.0);
      Lemma_Product (0.0, abs R (Start_Vel) + Gain_Bound (Profile, Max_Crackle), 0.0, D);
   end Lemma_Ramps;

   function Time_Is_Known (Profile : Feedrate_Profile_Times; T : Time) return Boolean
   is (R (T) >= 0.0
       and then Evaluation_Bounds.Exact_Time (Profile, T) >= 0.0
       and then Evaluation_Bounds.Exact_Time (Profile, T) <= R (T)
       and then Evaluation_Bounds.Exact_Time (Profile, T) <= Dur (Profile)
       and then R (T) - Evaluation_Bounds.Exact_Time (Profile, T) <= B_Slack * Dur (Profile) + B_Rest
       and then R (T) <= Dur (Profile) + (B_Slack * Dur (Profile) + B_Rest)
       and then R (T) <= R (Total_Time (Profile))
       and then abs (R (Total_Time (Profile)) - Dur (Profile)) <= B_Slack * Dur (Profile) + B_Rest
       and then
         Stage_Rounding.Time_Error (Profile (1), Profile (2), Profile (3), Profile (4))
         = T_Slack * Dur (Profile) + T_Rest)
   with Pre => Times_In_Range (Profile);
   --  The time is not negative and at most the rounded duration, which is the exact one to the error of a
   --  boundary, so the time which it denotes is at most that error earlier.

   procedure Lemma_Times (Profile : Feedrate_Profile_Times; T : Time)
   with
     Pre  =>
       Times_In_Range (Profile)
       and then Stage_Rounding.Times_OK (Profile (1), Profile (2), Profile (3), Profile (4))
       and then Dur (Profile) >= 0.0
       and then T >= No_Time
       and then T <= Total_Time (Profile),
     Post => Time_Is_Known (Profile, T)
   is
      Total : constant Time := Total_Time (Profile);
   begin
      Rounding.Lemma_Nonnegative (T);
      Rounding.Lemma_Order (T, Total);
      Stage_Rounding.Lemma_Boundary_Meaning (Total, Profile (1), Profile (2), Profile (3), Profile (4), 16);
      pragma
        Assert
          (Boundary_Time (Stage_Rounding.Times_Model (Profile (1), Profile (2), Profile (3), Profile (4)), 16)
           = Dur (Profile));
   end Lemma_Times;

   procedure Lemma_Exact
     (Profile     : Feedrate_Profile_Times;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Sign        : Real;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then
         ((Sign = 1.0 and then R (Max_Crackle) >= 0.0) or else (Sign = 0.0 - 1.0 and then R (Max_Crackle) <= 0.0)),
     Post =>
       Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage)
       = Stage_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage)
       and then
         Boundary_Time (Rising_Ramp (Profile, Max_Crackle), Stage)
         = Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage)
       and then Velocity_Gain (To_Ramp (Profile, Max_Crackle, Start_Vel)) = Sign * Rest_Gain (Profile, Max_Crackle)
       and then
         State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Dist
         = R (Start_Vel) * (Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage) + DT)
           + Sign * State_In (Rising_Ramp (Profile, Max_Crackle), Stage, DT).Dist
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
      Rr : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
   begin
      if Sign = 1.0 then
         pragma Assert (Ex.C = Rr.C);
      else
         pragma Assert (Ex.C = 0.0 - Rr.C);
      end if;
      pragma Assert (Ex.C = Sign * Rr.C);
      pragma Assert (Reflection.Is_From_Rest (Ex, Rr, Sign));
      Reflection.Lemma_From_Rest (Ex, Rr, Sign, Stage, DT);
   end Lemma_Exact;
   --  The exact ramp is the ramp from rest, or its opposite if the crackle is negative, with travel at the
   --  starting speed added.

   procedure Lemma_Scale (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile),
     Post =>
       Stage_Scale (Profile, T, Max_Crackle, Start_Vel) >= 0.0
       and then
         Stage_Scale (Profile, T, Max_Crackle, Start_Vel) <= 3.0 * (Gain_Bound (Profile, Max_Crackle) * Dur (Profile))
   is
      Rr : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
   begin
      Evaluation.Scale.Lemma_Stage_Magnitude (Rr, Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel));
      pragma Assert (Evaluation.Scale.Distance_Scale (Rr) = Gain_Bound (Profile, Max_Crackle) * Dur (Profile));
   end Lemma_Scale;
   --  The magnitude of the terms of the selected stage is a small multiple of the crackle times the fifth power
   --  of the duration.

   ------------------------------------------------------------------------------------------------------------------
   --  A ramp which is evaluated forwards
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Local_Forward
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity; Sign : Real)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Distance_Is_Local (Profile, T, Max_Crackle, Start_Vel)
       and then R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel)) = R (Start_Vel)
       and then
         ((Sign = 1.0 and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Sped_Up)
          or else (Sign = 0.0 - 1.0 and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Turned_Back)),
     Post =>
       In_Stage
         (Rising_Ramp (Profile, Max_Crackle),
          Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
          R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       and then
         abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
              - (R (Start_Vel) * R (T) + Sign * Stage_Distance (Profile, T, Max_Crackle, Start_Vel)))
         <= L_Slack * (abs R (Start_Vel) * R (T) + Stage_Scale (Profile, T, Max_Crackle, Start_Vel)) + L_Rest
   is
      G : constant Real := Stage_Distance (Profile, T, Max_Crackle, Start_Vel);
   begin
      if Sign = 1.0 then
         pragma Assert (Sign * G = G);
      else
         pragma Assert (Sign * G = 0.0 - G);
      end if;
   end Lemma_Local_Forward;
   --  What Distance_Is_Local says of a ramp which is evaluated forwards.

   procedure Lemma_Gap_Forward
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then Time_Is_Known (Profile, T)
       and then Stage_Rounding.Exact_Duration (Profile (1), Profile (2), Profile (3), Profile (4)) = Dur (Profile)
       and then Selection_Is_Close (Profile, T, Max_Crackle, Start_Vel)
       and then R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel)) = R (T)
       and then
         In_Stage
           (Rising_Ramp (Profile, Max_Crackle),
            Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
            R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       and then In_Stage (Rising_Ramp (Profile, Max_Crackle), Stage, DT)
       and then
         Boundary_Time (Rising_Ramp (Profile, Max_Crackle), Stage) + DT = Evaluation_Bounds.Exact_Time (Profile, T),
     Post =>
       abs (Stage_Distance (Profile, T, Max_Crackle, Start_Vel)
            - State_In (Rising_Ramp (Profile, Max_Crackle), Stage, DT).Dist)
       <= Gain_Bound (Profile, Max_Crackle) * (T_Slack * Dur (Profile) + T_Rest)
   is
      Rr  : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      Ks  : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      Xo  : constant Real := R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel));
      D   : constant Real := Dur (Profile);
      Tau : constant Real := Evaluation_Bounds.Exact_Time (Profile, T);
   begin
      Continuity.Lemma_Lipschitz (Rr, Ks, Xo, Stage, DT);
      pragma Assert (Continuity.Speed_Bound (Rr) = Velocity_Gain (Rr));
      pragma Assert (Continuity.Time_Of (Rr, Stage, DT) = Tau);
      pragma
        Assert
          (Stage_Rounding.Exact_Time
             (Profile (1),
              Profile (2),
              Profile (3),
              Profile (4),
              Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel))
           = Tau);
      pragma Assert (abs (Continuity.Time_Of (Rr, Ks, Xo) - Tau) <= T_Slack * D + T_Rest);
      Lemma_Product
        (Velocity_Gain (Rr),
         Gain_Bound (Profile, Max_Crackle),
         abs (Tau - Continuity.Time_Of (Rr, Ks, Xo)),
         T_Slack * D + T_Rest);
      pragma
        Assert
          (abs (State_In (Rr, Stage, DT).Dist - State_In (Rr, Ks, Xo).Dist)
           <= Velocity_Gain (Rr) * abs (Tau - Continuity.Time_Of (Rr, Ks, Xo)));
      pragma
        Assert
          (abs (State_In (Rr, Stage, DT).Dist - State_In (Rr, Ks, Xo).Dist)
           <= Gain_Bound (Profile, Max_Crackle) * (T_Slack * D + T_Rest));
      pragma Assert (Stage_Distance (Profile, T, Max_Crackle, Start_Vel) = State_In (Rr, Ks, Xo).Dist);
   end Lemma_Gap_Forward;
   --  The distance from rest at the selected instant is the one at the exact instant, to the highest speed of
   --  the ramp from rest times the error of the selected time.

   procedure Lemma_Forward
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) /= Slowed_Down,
     Post => Is_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
   is
      Ex   : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
      Rr   : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      D    : constant Real := Dur (Profile);
      Gm   : constant Real := Gain_Bound (Profile, Max_Crackle);
      Vs   : constant Real := R (Start_Vel);
      F    : constant Real := R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel));
      E    : constant Real := State_In (Ex, Stage, DT).Dist;
      G    : constant Real := Stage_Distance (Profile, T, Max_Crackle, Start_Vel);
      Er   : constant Real := State_In (Rr, Stage, DT).Dist;
      N    : constant Real := Stage_Scale (Profile, T, Max_Crackle, Start_Vel);
      Tf   : constant Real := R (T);
      Tau  : constant Real := Evaluation_Bounds.Exact_Time (Profile, T);
      Sign : constant Real := (if Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Sped_Up then 1.0 else 0.0 - 1.0);
   begin
      Lemma_Ramps (Profile, Max_Crackle, Start_Vel);
      Lemma_Distance_Is_Local (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Distance_Selection (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Times (Profile, T);
      Lemma_Scale (Profile, T, Max_Crackle, Start_Vel);
      Rounding.Lemma_Order (Max_Crackle, 0.0 * mm / s**5);
      Rounding.Lemma_Order (0.0 * mm / s**5, Max_Crackle);
      pragma Assert (R (0.0 * mm / s**5) = 0.0);
      pragma Assert (if Sign = 1.0 then R (Max_Crackle) >= 0.0 else R (Max_Crackle) <= 0.0);
      Lemma_Exact (Profile, Max_Crackle, Start_Vel, Sign, Stage, DT);
      Lemma_Local_Forward (Profile, T, Max_Crackle, Start_Vel, Sign);
      pragma Assert (In_Stage (Rr, Stage, DT));
      pragma Assert (Boundary_Time (Rr, Stage) + DT = Tau);
      pragma Assert (R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel)) = Tf);
      Lemma_Gap_Forward (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
      pragma Assert (E = Vs * Tau + Sign * Er);
      Lemma_Forward_Core (F, E, Vs, Tf, Tau, G, Er, N, D, Gm, Sign);
   end Lemma_Forward;

   ------------------------------------------------------------------------------------------------------------------
   --  A ramp which is evaluated backwards
   ------------------------------------------------------------------------------------------------------------------

   function Speed_Is_Known
     (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (R (Max_Crackle) <= 0.0
       and then R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel)) >= 0.0
       and then
         R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel))
         >= R (Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel))
       and then
         (R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel)) = 0.0
          or else
            R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel))
            = R (Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel)))
       and then R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel)) <= abs R (Start_Vel)
       and then
         R (Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel)) >= 0.0 - R_Slack * abs R (Start_Vel) - R_Rest
       and then
         abs (R (Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel))
              - (R (Start_Vel) - Rest_Gain (Profile, Max_Crackle)))
         <= V_Slack * (abs R (Start_Vel) + Rest_Gain (Profile, Max_Crackle)) + V_Rest
       and then
         Whole_Distance (Profile, Max_Crackle, Start_Vel)
         = (R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel)) + Rest_Gain (Profile, Max_Crackle) / 2.0)
           * Dur (Profile))
   with Pre => Ramp_In_Range (Profile, Max_Crackle, Start_Vel);
   --  The speed which a ramp is evaluated backwards from is its final speed as evaluated, or zero if that is
   --  negative; that final speed is the exact one to its rounding and not far below zero; and the travel of the
   --  whole ramp is the travel from that speed.

   procedure Lemma_Speed (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Evaluation_Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Rounding_Is_Bounded (Profile, Max_Crackle, Start_Vel)
       and then Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Shape_Is_Known (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Slowed_Down,
     Post => Speed_Is_Known (Profile, Max_Crackle, Start_Vel)
   is
      Ex    : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
      Rr    : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      Final : constant Velocity := Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel);
      Speed : constant Velocity := Evaluated_Speed (Profile, Max_Crackle, Start_Vel);
      Up    : constant Ramp := To_Ramp (Profile, abs Max_Crackle, Speed);
   begin
      Rounding.Lemma_Order (Max_Crackle, 0.0 * mm / s**5);
      pragma Assert (R (0.0 * mm / s**5) = 0.0);
      pragma Assert (R (Max_Crackle) <= 0.0);
      Lemma_Exact (Profile, Max_Crackle, Start_Vel, 0.0 - 1.0, 1, 0.0);
      Rounding.Lemma_Same (Speed, Velocity'Max (0.0 * mm / s, Final));
      if Final >= 0.0 * mm / s then
         Rounding.Lemma_Nonnegative (Final);
         Rounding.Lemma_Same (Velocity'Max (0.0 * mm / s, Final), Final);
      else
         Rounding.Lemma_Order (Final, 0.0 * mm / s);
         Rounding.Lemma_Same (Velocity'Max (0.0 * mm / s, Final), 0.0 * mm / s);
         pragma Assert (R (0.0 * mm / s) = 0.0);
      end if;
      pragma Assert (Velocity_Gain (Ex) = 0.0 - Velocity_Gain (Rr));
      pragma Assert (Velocity_Magnitude (Ex) = abs R (Start_Vel) + Velocity_Gain (Rr));
      pragma
        Assert
          (abs (R (Final) - (R (Start_Vel) - Velocity_Gain (Rr)))
           <= V_Slack * (abs R (Start_Vel) + Velocity_Gain (Rr)) + V_Rest);
      pragma Assert (Velocity_Gain (Up) = Velocity_Gain (Rr));
      pragma Assert (Total_Time (Up) = Dur (Profile));
      pragma Assert (Travel (Up) = (R (Speed) + Velocity_Gain (Rr) / 2.0) * Dur (Profile));
   end Lemma_Speed;

   procedure Lemma_Float_Left (Total, T : Dimensioned_Float)
   with Pre => T >= 0.0 and then T <= Total and then Total <= 2#1.0#E170, Post => Total - T >= 0.0
   is
   begin
      null;
   end Lemma_Float_Left;

   function Left_Is_Known
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity) return Boolean
   is (R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel)) >= 0.0
       and then
         abs (R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel))
              - (Dur (Profile) - Evaluation_Bounds.Exact_Time (Profile, T)))
         <= T_Slack * Dur (Profile) + T_Rest
       and then
         abs (Stage_Rounding.Exact_Time
                (Profile (1),
                 Profile (2),
                 Profile (3),
                 Profile (4),
                 Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel))
              - (Dur (Profile) - Evaluation_Bounds.Exact_Time (Profile, T)))
         <= T_Slack * Dur (Profile) + T_Rest)
   with
     Pre => Ramp_In_Range (Profile, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Profile);
   --  The time at which the ramp from rest is evaluated, and the time which that stands for, are the time which
   --  is left of the exact ramp, to the error of a time.

   procedure Lemma_Left (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then Stage_Rounding.Times_OK (Profile (1), Profile (2), Profile (3), Profile (4))
       and then Stage_Rounding.Exact_Duration (Profile (1), Profile (2), Profile (3), Profile (4)) = Dur (Profile)
       and then Dur (Profile) >= 0.0
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Time_Is_Known (Profile, T)
       and then Shape_Is_Known (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Slowed_Down,
     Post => Left_Is_Known (Profile, T, Max_Crackle, Start_Vel)
   is
      Total : constant Time := Total_Time (Profile);
      Left  : constant Time := Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel);
      D     : constant Real := Dur (Profile);
   begin
      Lemma_Float_Left (Total, T);
      pragma Assert (Left = Time'Max (0.0 * s, Total - T));
      pragma Assert (Left = Total - T);
      Rounding.Lemma_Same (Left, Total - T);
      Rounding.Lemma_Nonnegative (Total - T);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Total, T);
      pragma Assert (R (Total) - R (T) >= 0.0);
      Lemma_Time_Left (R (Left), R (Total), R (T), Evaluation_Bounds.Exact_Time (Profile, T), D);
      pragma
        Assert
          (Stage_Rounding.Exact_Time (Profile (1), Profile (2), Profile (3), Profile (4), Left)
           = (if R (Left) <= D then R (Left) else D));
   end Lemma_Left;

   function Is_Mirrored
     (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity; Stage : Stage_Index; DT : Real)
      return Boolean
   is (In_Stage
         (Rising_Ramp (Profile, Max_Crackle),
          Reflection.Mirror (Stage),
          Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
       and then
         Continuity.Time_Of
           (Rising_Ramp (Profile, Max_Crackle),
            Reflection.Mirror (Stage),
            Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
         = Dur (Profile) - (Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage) + DT)
       and then
         State_In
           (Rising_Ramp (Profile, Max_Crackle),
            Reflection.Mirror (Stage),
            Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
           .Dist
         >= 0.0
       and then
         State_In
           (Rising_Ramp (Profile, Max_Crackle),
            Reflection.Mirror (Stage),
            Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
           .Dist
         <= Rest_Gain (Profile, Max_Crackle) * Dur (Profile) / 2.0
       and then
         State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Dist
         = (R (Start_Vel) - Rest_Gain (Profile, Max_Crackle))
           * (Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage) + DT)
           + Rest_Gain (Profile, Max_Crackle) * Dur (Profile) / 2.0
           - State_In
               (Rising_Ramp (Profile, Max_Crackle),
                Reflection.Mirror (Stage),
                Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
               .Dist);
   --  The instant of the ramp from rest which is as long before its end as the instant of the exact ramp is
   --  after its start: it is an instant of that ramp, at the time which is left; the distance there is between
   --  zero and the travel; and the distance of the exact ramp, which slows down, is the travel at its final
   --  speed for the time, and half the change of speed for the duration, less that distance.

   procedure Lemma_Mirrored
     (Profile : Feedrate_Profile_Times; Max_Crackle : Crackle; Start_Vel : Velocity; Stage : Stage_Index; DT : Real)
   with
     Pre  =>
       Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then R (Max_Crackle) <= 0.0
       and then In_Stage (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT),
     Post => Is_Mirrored (Profile, Max_Crackle, Start_Vel, Stage, DT)
   is
      Rr   : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      Len  : constant Real := Stage_Time (Rr, Stage);
      M    : constant Stage_Index := Reflection.Mirror (Stage);
      Gain : constant Real := Velocity_Gain (Rr);
   begin
      Lemma_Exact (Profile, Max_Crackle, Start_Vel, 0.0 - 1.0, Stage, DT);
      Reflection.Lemma_Reflected (Rr, Stage, DT);
      pragma Assert (In_Stage (Rr, M, Len - DT));
      Motion.Lemma_Distance_Range (Rr, M, Len - DT);
      pragma Assert (Reflection.Speed_Sum (Rr) = Gain);
      pragma Assert (Travel (Rr) = Gain * Dur (Profile) / 2.0);
   end Lemma_Mirrored;

   procedure Lemma_Local_Backward
     (Profile : Feedrate_Profile_Times; T : Time; Max_Crackle : Crackle; Start_Vel : Velocity)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then T > No_Time
       and then T <= Total_Time (Profile)
       and then Distance_Is_Local (Profile, T, Max_Crackle, Start_Vel)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Slowed_Down,
     Post =>
       In_Stage
         (Rising_Ramp (Profile, Max_Crackle),
          Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
          R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       and then
         abs (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel))
              - Not_Below_Zero
                  (Whole_Distance (Profile, Max_Crackle, Start_Vel)
                   - (R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel))
                      * R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel))
                      + Stage_Distance (Profile, T, Max_Crackle, Start_Vel))))
         <= L_Slack
            * (Whole_Distance (Profile, Max_Crackle, Start_Vel)
               + R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel))
                 * R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel))
               + Stage_Scale (Profile, T, Max_Crackle, Start_Vel))
            + L_Rest
   is
   begin
      null;
   end Lemma_Local_Backward;
   --  What Distance_Is_Local says of a ramp which is evaluated backwards, after its start.

   function Gap_Is_Known
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real) return Boolean
   is (abs (State_In
              (Rising_Ramp (Profile, Max_Crackle),
               Reflection.Mirror (Stage),
               Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
              .Dist
            - Stage_Distance (Profile, T, Max_Crackle, Start_Vel))
       <= Rest_Gain (Profile, Max_Crackle) * (2.0 * (T_Slack * Dur (Profile) + T_Rest))
       and then
         State_In
           (Rising_Ramp (Profile, Max_Crackle),
            Reflection.Mirror (Stage),
            Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
           .Dist
         >= 0.0
       and then
         State_In
           (Rising_Ramp (Profile, Max_Crackle),
            Reflection.Mirror (Stage),
            Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
           .Dist
         <= Rest_Gain (Profile, Max_Crackle) * Dur (Profile) / 2.0
       and then
         State_In (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage, DT).Dist
         = (R (Start_Vel) - Rest_Gain (Profile, Max_Crackle)) * Evaluation_Bounds.Exact_Time (Profile, T)
           + Rest_Gain (Profile, Max_Crackle) * Dur (Profile) / 2.0
           - State_In
               (Rising_Ramp (Profile, Max_Crackle),
                Reflection.Mirror (Stage),
                Stage_Time (Rising_Ramp (Profile, Max_Crackle), Stage) - DT)
               .Dist)
   with
     Pre => Ramp_In_Range (Profile, Max_Crackle, Start_Vel) and then T >= No_Time and then T <= Total_Time (Profile);
   --  The distance from rest at the selected instant is the one at the mirrored instant, to the highest speed of
   --  the ramp from rest times the errors of the two times; and what Is_Mirrored says, for the exact time.

   procedure Lemma_Gap_Backward
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Ramp_In_Range (Profile, Max_Crackle, Start_Vel)
       and then T >= No_Time
       and then T <= Total_Time (Profile)
       and then Ramps_Are_Known (Profile, Max_Crackle, Start_Vel)
       and then Time_Is_Known (Profile, T)
       and then Selection_Is_Close (Profile, T, Max_Crackle, Start_Vel)
       and then Left_Is_Known (Profile, T, Max_Crackle, Start_Vel)
       and then
         In_Stage
           (Rising_Ramp (Profile, Max_Crackle),
            Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel),
            R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel)))
       and then Is_Mirrored (Profile, Max_Crackle, Start_Vel, Stage, DT)
       and then
         Boundary_Time (To_Ramp (Profile, Max_Crackle, Start_Vel), Stage) + DT
         = Evaluation_Bounds.Exact_Time (Profile, T),
     Post => Gap_Is_Known (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
   is
      Rr   : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      Ks   : constant Stage_Index := Evaluated_Stage (Profile, T, Max_Crackle, Start_Vel);
      Xo   : constant Real := R (Evaluated_Offset (Profile, T, Max_Crackle, Start_Vel));
      D    : constant Real := Dur (Profile);
      Gain : constant Real := Rest_Gain (Profile, Max_Crackle);
      Tau  : constant Real := Evaluation_Bounds.Exact_Time (Profile, T);
      M    : constant Stage_Index := Reflection.Mirror (Stage);
      Len  : constant Real := Stage_Time (Rr, Stage);
      TE   : constant Real := T_Slack * D + T_Rest;
      Sel  : constant Real :=
        Stage_Rounding.Exact_Time
          (Profile (1),
           Profile (2),
           Profile (3),
           Profile (4),
           Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel));
   begin
      Continuity.Lemma_Lipschitz (Rr, Ks, Xo, M, Len - DT);
      pragma Assert (Continuity.Speed_Bound (Rr) = Gain);
      pragma Assert (Continuity.Time_Of (Rr, M, Len - DT) = D - Tau);
      pragma Assert (abs (Continuity.Time_Of (Rr, Ks, Xo) - Sel) <= TE);
      pragma Assert (abs (Sel - (D - Tau)) <= TE);
      pragma Assert (abs ((D - Tau) - Continuity.Time_Of (Rr, Ks, Xo)) <= 2.0 * TE);
      Lemma_Scaled (Gain, abs ((D - Tau) - Continuity.Time_Of (Rr, Ks, Xo)), 2.0 * TE);
   end Lemma_Gap_Backward;

   procedure Lemma_Backward_Moving
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Slowed_Down
       and then T > No_Time,
     Post => Is_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
   is
      Ex   : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
      Rr   : constant Ramp := Rising_Ramp (Profile, Max_Crackle);
      D    : constant Real := Dur (Profile);
      Gm   : constant Real := Gain_Bound (Profile, Max_Crackle);
      Gain : constant Real := Rest_Gain (Profile, Max_Crackle);
      Vs   : constant Real := R (Start_Vel);
      V    : constant Real := R (Evaluated_Speed (Profile, Max_Crackle, Start_Vel));
      Fv   : constant Real := R (Fast_Velocity_At_Max_Time (Profile, Max_Crackle, Start_Vel));
      Rt   : constant Real := R (Evaluated_Rising_Time (Profile, T, Max_Crackle, Start_Vel));
      F    : constant Real := R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel));
      E    : constant Real := State_In (Ex, Stage, DT).Dist;
      G    : constant Real := Stage_Distance (Profile, T, Max_Crackle, Start_Vel);
      N    : constant Real := Stage_Scale (Profile, T, Max_Crackle, Start_Vel);
      Tau  : constant Real := Evaluation_Bounds.Exact_Time (Profile, T);
      Eq   : constant Real := State_In (Rr, Reflection.Mirror (Stage), Stage_Time (Rr, Stage) - DT).Dist;
      W    : constant Real := Whole_Distance (Profile, Max_Crackle, Start_Vel);
   begin
      Lemma_Ramps (Profile, Max_Crackle, Start_Vel);
      Lemma_Distance_Is_Local (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Distance_Selection (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Times (Profile, T);
      Lemma_Scale (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Speed (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Left (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Mirrored (Profile, Max_Crackle, Start_Vel, Stage, DT);
      Lemma_Local_Backward (Profile, T, Max_Crackle, Start_Vel);
      Lemma_Gap_Backward (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
      pragma Assert (abs (Eq - G) <= Gain * (2.0 * (T_Slack * D + T_Rest)));
      pragma Assert (E = (Vs - Gain) * Tau + Gain * D / 2.0 - Eq);
      pragma Assert (W = (V + Gain / 2.0) * D);
      Lemma_Backward_Core (F, E, Vs, V, Vs - Gain, Fv, Tau, Rt, G, Eq, N, D, Gm, Gain, W);
   end Lemma_Backward_Moving;

   procedure Lemma_Backward_Still
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real)
   with
     Pre  =>
       Can_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
       and then Evaluated_Kind (Profile, Max_Crackle, Start_Vel) = Slowed_Down
       and then T <= No_Time,
     Post => Is_Bound (Profile, T, Max_Crackle, Start_Vel, Stage, DT)
   is
      Ex : constant Ramp := To_Ramp (Profile, Max_Crackle, Start_Vel);
   begin
      Lemma_Ramps (Profile, Max_Crackle, Start_Vel);
      Lemma_Distance_Is_Local (Profile, T, Max_Crackle, Start_Vel);
      Rounding.Lemma_Order (T, No_Time);
      Rounding.Lemma_Nonnegative (T);
      pragma Assert (R (No_Time) = 0.0);
      pragma Assert (R (T) = 0.0);
      pragma Assert (Evaluation_Bounds.Exact_Time (Profile, T) = 0.0);
      pragma Assert (In_Stage (Ex, 1, 0.0));
      Continuity.Lemma_Lipschitz (Ex, 1, 0.0, Stage, DT);
      pragma Assert (Continuity.Time_Of (Ex, 1, 0.0) = 0.0);
      pragma Assert (Continuity.Time_Of (Ex, Stage, DT) = 0.0);
      pragma Assert (State_In (Ex, 1, 0.0).Dist = 0.0);
      pragma Assert (State_In (Ex, Stage, DT).Dist = 0.0);
      pragma Assert (R (Distance_At_Time (Profile, T, Max_Crackle, Start_Vel)) = 0.0);
   end Lemma_Backward_Still;
   --  At the start, a ramp which is evaluated backwards has gone nowhere, and neither has the exact ramp.

   procedure Lemma_Distance_Error
     (Profile     : Feedrate_Profile_Times;
      T           : Time;
      Max_Crackle : Crackle;
      Start_Vel   : Velocity;
      Stage       : Stage_Index;
      DT          : Real) is
   begin
      pragma Assert (Ramp_In_Range (Profile, Max_Crackle, Start_Vel));
      if Evaluated_Kind (Profile, Max_Crackle, Start_Vel) /= Slowed_Down then
         Lemma_Forward (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
      elsif T > No_Time then
         Lemma_Backward_Moving (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
      else
         Lemma_Backward_Still (Profile, T, Max_Crackle, Start_Vel, Stage, DT);
      end if;
   end Lemma_Distance_Error;

end Prunt.Motion_Planner.Trajectory.Profiles.Distance_Bounds;
