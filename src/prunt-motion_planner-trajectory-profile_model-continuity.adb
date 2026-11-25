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

with Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;

package body Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Bound_Product (A, B, X, Y : Real)
   with Pre => abs A <= X and then abs B <= Y, Post => abs (A * B) <= X * Y
   is
   begin
      pragma Assert (abs (A * B) = abs A * abs B);
      pragma Assert (abs A * abs B <= X * abs B);
      pragma Assert (X * abs B <= X * Y);
   end Lemma_Bound_Product;

   procedure Lemma_Scaled (A, L, D : Real) with Pre => abs A <= L and then D >= 0.0, Post => abs (D * A) <= L * D is
   begin
      Lemma_Bound_Product (A, D, L, D);
   end Lemma_Scaled;

   function Simpson (A, B, C : Real) return Real
   is (A + 4.0 * B + C);

   function Boole (A, B, C, D, E : Real) return Real
   is (7.0 * A + 32.0 * B + 12.0 * C + 32.0 * D + 7.0 * E);
   --  The weighted sums of Simpson's rule and of Boole's rule.

   procedure Lemma_Simpson_Bound (A, B, C, L, D : Real)
   with
     Pre  => abs A <= L and then abs B <= L and then abs C <= L and then D >= 0.0,
     Post => abs (D * Simpson (A, B, C) / 6.0) <= L * D
   is
      Sum : constant Real := Simpson (A, B, C);
   begin
      pragma Assert (abs Sum <= 6.0 * L);
      Lemma_Scaled (Sum, 6.0 * L, D);
   end Lemma_Simpson_Bound;

   procedure Lemma_Boole_Bound (A, B, C, D, E, L, T : Real)
   with
     Pre  =>
       abs A <= L and then abs B <= L and then abs C <= L and then abs D <= L and then abs E <= L and then T >= 0.0,
     Post => abs (T * Boole (A, B, C, D, E) / 90.0) <= L * T
   is
      Sum : constant Real := Boole (A, B, C, D, E);
   begin
      pragma Assert (abs Sum <= 90.0 * L);
      Lemma_Scaled (Sum, 90.0 * L, T);
   end Lemma_Boole_Bound;

   procedure Lemma_Triangle (Q1, Qm, Q2, L, Ta, Tb : Real)
   with Pre => abs (Qm - Q1) <= L * Ta and then abs (Q2 - Qm) <= L * Tb, Post => abs (Q2 - Q1) <= L * (Ta + Tb)
   is
   begin
      null;
   end Lemma_Triangle;

   procedure Lemma_Powers (D, W : Real)
   with
     Pre  => D >= 0.0 and then D <= W,
     Post => D * D <= W * W and then D * D * D <= W * W * W and then D * D * D * D <= W * W * W * W
   is
   begin
      Lemma_Bound_Product (D, D, W, W);
      Lemma_Bound_Product (D * D, D, W * W, W);
      Lemma_Bound_Product (D * D * D, D, W * W * W, W);
   end Lemma_Powers;

   procedure Lemma_Lift (X, AC, P, Q : Real)
   with Pre => abs X <= AC * P and then AC >= 0.0 and then P <= Q, Post => abs X <= AC * Q
   is
   begin
      pragma Assert (AC * P <= AC * Q);
   end Lemma_Lift;

   ------------------------------------------------------------------------------------------------------------------
   --  The change of each quantity over a time of constant crackle
   --
   --  Snap is linear in the time, so it changes by the crackle times the time. Jerk is quadratic, and changes by
   --  the time times the snap at the middle. Acceleration is cubic and velocity quartic: Simpson's rule gives
   --  their changes exactly from the jerk and the acceleration at the ends and the middle. Distance is quintic, and
   --  Boole's rule gives its change from five velocities.
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Snap_Change (From : State; Crackle, X, Y : Real)
   with Post => Advance (From, Crackle, Y).Snap - Advance (From, Crackle, X).Snap = (Y - X) * Crackle
   is
   begin
      null;
   end Lemma_Snap_Change;

   procedure Lemma_Jerk_Change (From : State; Crackle, X, Y : Real)
   with
     Post =>
       Advance (From, Crackle, Y).Jerk - Advance (From, Crackle, X).Jerk
       = (Y - X) * Advance (From, Crackle, (X + Y) / 2.0).Snap
   is
   begin
      null;
   end Lemma_Jerk_Change;

   procedure Lemma_Accel_Change (From : State; Crackle, X, Y : Real)
   with
     Post =>
       Advance (From, Crackle, Y).Accel - Advance (From, Crackle, X).Accel
       = (Y - X)
         * (Advance (From, Crackle, X).Jerk
            + 4.0 * Advance (From, Crackle, (X + Y) / 2.0).Jerk
            + Advance (From, Crackle, Y).Jerk)
         / 6.0
   is
   begin
      null;
   end Lemma_Accel_Change;

   procedure Lemma_Velocity_Change (From : State; Crackle, X, Y : Real)
   with
     Post =>
       Advance (From, Crackle, Y).Vel - Advance (From, Crackle, X).Vel
       = (Y - X)
         * (Advance (From, Crackle, X).Accel
            + 4.0 * Advance (From, Crackle, (X + Y) / 2.0).Accel
            + Advance (From, Crackle, Y).Accel)
         / 6.0
   is
   begin
      null;
   end Lemma_Velocity_Change;

   procedure Lemma_Distance_Change (From : State; Crackle, X, Y : Real)
   with
     Post =>
       Advance (From, Crackle, Y).Dist - Advance (From, Crackle, X).Dist
       = (Y - X)
         * (7.0 * Advance (From, Crackle, X).Vel + 32.0 * Advance (From, Crackle, (3.0 * X + Y) / 4.0).Vel
            + 12.0 * Advance (From, Crackle, (X + Y) / 2.0).Vel
            + 32.0 * Advance (From, Crackle, (X + 3.0 * Y) / 4.0).Vel
            + 7.0 * Advance (From, Crackle, Y).Vel)
         / 90.0
   is
   begin
      null;
   end Lemma_Distance_Change;

   procedure Lemma_Changes (R : Ramp; Stage : Stage_Index; DT_1, DT_2 : Real)
   with
     Post =>
       State_In (R, Stage, DT_2).Snap - State_In (R, Stage, DT_1).Snap = (DT_2 - DT_1) * Stage_Crackle (R, Stage)
       and then
         State_In (R, Stage, DT_2).Jerk - State_In (R, Stage, DT_1).Jerk
         = (DT_2 - DT_1) * State_In (R, Stage, (DT_1 + DT_2) / 2.0).Snap
       and then
         State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel
         = (DT_2 - DT_1)
           * Simpson
               (State_In (R, Stage, DT_1).Jerk,
                State_In (R, Stage, (DT_1 + DT_2) / 2.0).Jerk,
                State_In (R, Stage, DT_2).Jerk)
           / 6.0
       and then
         State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel
         = (DT_2 - DT_1)
           * Simpson
               (State_In (R, Stage, DT_1).Accel,
                State_In (R, Stage, (DT_1 + DT_2) / 2.0).Accel,
                State_In (R, Stage, DT_2).Accel)
           / 6.0
       and then
         State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist
         = (DT_2 - DT_1)
           * Boole
               (State_In (R, Stage, DT_1).Vel,
                State_In (R, Stage, (3.0 * DT_1 + DT_2) / 4.0).Vel,
                State_In (R, Stage, (DT_1 + DT_2) / 2.0).Vel,
                State_In (R, Stage, (DT_1 + 3.0 * DT_2) / 4.0).Vel,
                State_In (R, Stage, DT_2).Vel)
           / 90.0
   is
      From    : constant State := Start_State (R, Stage);
      Crackle : constant Real := Stage_Crackle (R, Stage);
   begin
      Lemma_Snap_Change (From, Crackle, DT_1, DT_2);
      Lemma_Jerk_Change (From, Crackle, DT_1, DT_2);
      Lemma_Accel_Change (From, Crackle, DT_1, DT_2);
      Lemma_Velocity_Change (From, Crackle, DT_1, DT_2);
      Lemma_Distance_Change (From, Crackle, DT_1, DT_2);
   end Lemma_Changes;
   --  The same of the states of a stage, at any two times, within the stage or not.

   ------------------------------------------------------------------------------------------------------------------
   --  Boundaries and stages
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Next_Boundary (R : Ramp; Stage : Stage_Index) is
   begin
      null;
   end Lemma_Next_Boundary;

   procedure Lemma_Boundaries (R : Ramp; Stage : Stage_Index)
   with
     Pre  => Is_Ramp (R),
     Post =>
       Boundary_Time (R, Stage) >= 0.0
       and then Boundary_Time (R, Stage + 1) <= Total_Time (R)
       and then Stage_Time (R, Stage) >= 0.0
   is
   begin
      null;
   end Lemma_Boundaries;

   procedure Lemma_Boundary_Range (R : Ramp; Boundary : Boundary_Index) is
   begin
      null;
   end Lemma_Boundary_Range;

   procedure Lemma_Time_In_Ramp (R : Ramp; Stage : Stage_Index; DT : Real) is
   begin
      Lemma_Next_Boundary (R, Stage);
      Lemma_Boundaries (R, Stage);
   end Lemma_Time_In_Ramp;

   procedure Lemma_Stage_Of (R : Ramp; T : Real) is
      Stage : constant Stage_Index := Stage_Of (R, T);
   begin
      Lemma_Next_Boundary (R, Stage);
      pragma Assert (if Stage >= 2 then T >= Boundary_Time (R, Stage));
      pragma Assert (if Stage <= 14 then T < Boundary_Time (R, Stage + 1));
      pragma Assert (Boundary_Time (R, 16) = Total_Time (R));
   end Lemma_Stage_Of;

   procedure Lemma_Join (R : Ramp; Stage : Stage_Index)
   with
     Pre  => Stage >= 2,
     Post =>
       State_In (R, Stage, 0.0).Snap = State_In (R, Stage - 1, Stage_Time (R, Stage - 1)).Snap
       and then State_In (R, Stage, 0.0).Jerk = State_In (R, Stage - 1, Stage_Time (R, Stage - 1)).Jerk
       and then State_In (R, Stage, 0.0).Accel = State_In (R, Stage - 1, Stage_Time (R, Stage - 1)).Accel
       and then State_In (R, Stage, 0.0).Vel = State_In (R, Stage - 1, Stage_Time (R, Stage - 1)).Vel
       and then State_In (R, Stage, 0.0).Dist = State_In (R, Stage - 1, Stage_Time (R, Stage - 1)).Dist
       and then Time_Of (R, Stage, 0.0) = Time_Of (R, Stage - 1, Stage_Time (R, Stage - 1))
   is
   begin
      Lemma_Next_Boundary (R, Stage - 1);
   end Lemma_Join;
   --  A stage starts in the state, and at the time, in which the stage before it ends.

   ------------------------------------------------------------------------------------------------------------------
   --  Between two instants
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Within_Stage (R : Ramp; Stage : Stage_Index; DT_1, DT_2 : Real)
   with
     Pre  => Is_Ramp (R) and then In_Stage (R, Stage, DT_1) and then In_Stage (R, Stage, DT_2) and then DT_1 <= DT_2,
     Post =>
       abs (State_In (R, Stage, DT_2).Snap - State_In (R, Stage, DT_1).Snap) <= abs R.C * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Jerk - State_In (R, Stage, DT_1).Jerk) <= abs Peak_Snap (R) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel) <= abs Peak_Jerk (R) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel) <= abs Peak_Accel (R) * (DT_2 - DT_1)
       and then
         abs (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist) <= Speed_Bound (R) * (DT_2 - DT_1)
   is
      Quarter        : constant Real := (3.0 * DT_1 + DT_2) / 4.0;
      Middle         : constant Real := (DT_1 + DT_2) / 2.0;
      Three_Quarters : constant Real := (DT_1 + 3.0 * DT_2) / 4.0;
      Span           : constant Real := DT_2 - DT_1;
      Jerks          : constant Real :=
        Simpson (State_In (R, Stage, DT_1).Jerk, State_In (R, Stage, Middle).Jerk, State_In (R, Stage, DT_2).Jerk);
      Accels         : constant Real :=
        Simpson (State_In (R, Stage, DT_1).Accel, State_In (R, Stage, Middle).Accel, State_In (R, Stage, DT_2).Accel);
      Speeds         : constant Real :=
        Boole
          (State_In (R, Stage, DT_1).Vel,
           State_In (R, Stage, Quarter).Vel,
           State_In (R, Stage, Middle).Vel,
           State_In (R, Stage, Three_Quarters).Vel,
           State_In (R, Stage, DT_2).Vel);
   begin
      Lemma_Limits (R, Stage, DT_1);
      Lemma_Limits (R, Stage, Middle);
      Lemma_Limits (R, Stage, DT_2);
      Lemma_Velocity_Range (R, Stage, DT_1);
      Lemma_Velocity_Range (R, Stage, Quarter);
      Lemma_Velocity_Range (R, Stage, Middle);
      Lemma_Velocity_Range (R, Stage, Three_Quarters);
      Lemma_Velocity_Range (R, Stage, DT_2);
      Lemma_Changes (R, Stage, DT_1, DT_2);

      pragma Assert (abs Stage_Crackle (R, Stage) <= abs R.C);
      Lemma_Scaled (Stage_Crackle (R, Stage), abs R.C, Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Snap - State_In (R, Stage, DT_1).Snap) <= abs R.C * Span);

      Lemma_Scaled (State_In (R, Stage, Middle).Snap, abs Peak_Snap (R), Span);
      pragma
        Assert (abs (State_In (R, Stage, DT_2).Jerk - State_In (R, Stage, DT_1).Jerk) <= abs Peak_Snap (R) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel = Span * Jerks / 6.0);
      Lemma_Simpson_Bound
        (State_In (R, Stage, DT_1).Jerk,
         State_In (R, Stage, Middle).Jerk,
         State_In (R, Stage, DT_2).Jerk,
         abs Peak_Jerk (R),
         Span);
      pragma
        Assert (abs (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel) <= abs Peak_Jerk (R) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel = Span * Accels / 6.0);
      Lemma_Simpson_Bound
        (State_In (R, Stage, DT_1).Accel,
         State_In (R, Stage, Middle).Accel,
         State_In (R, Stage, DT_2).Accel,
         abs Peak_Accel (R),
         Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel) <= abs Peak_Accel (R) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist = Span * Speeds / 90.0);
      pragma Assert (abs State_In (R, Stage, DT_1).Vel <= Speed_Bound (R));
      pragma Assert (abs State_In (R, Stage, Quarter).Vel <= Speed_Bound (R));
      pragma Assert (abs State_In (R, Stage, Middle).Vel <= Speed_Bound (R));
      pragma Assert (abs State_In (R, Stage, Three_Quarters).Vel <= Speed_Bound (R));
      pragma Assert (abs State_In (R, Stage, DT_2).Vel <= Speed_Bound (R));
      Lemma_Boole_Bound
        (State_In (R, Stage, DT_1).Vel,
         State_In (R, Stage, Quarter).Vel,
         State_In (R, Stage, Middle).Vel,
         State_In (R, Stage, Three_Quarters).Vel,
         State_In (R, Stage, DT_2).Vel,
         Speed_Bound (R),
         Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist) <= Speed_Bound (R) * Span);
   end Lemma_Within_Stage;

   procedure Lemma_Ordered (R : Ramp; From : Stage_Index; From_DT : Real; To : Stage_Index; To_DT : Real)
   with
     Pre                =>
       Is_Ramp (R)
       and then In_Stage (R, From, From_DT)
       and then In_Stage (R, To, To_DT)
       and then (From < To or else (From = To and then From_DT <= To_DT)),
     Post               =>
       Time_Of (R, To, To_DT) >= Time_Of (R, From, From_DT)
       and then
         abs (State_In (R, To, To_DT).Snap - State_In (R, From, From_DT).Snap)
         <= abs R.C * (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT))
       and then
         abs (State_In (R, To, To_DT).Jerk - State_In (R, From, From_DT).Jerk)
         <= abs Peak_Snap (R) * (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT))
       and then
         abs (State_In (R, To, To_DT).Accel - State_In (R, From, From_DT).Accel)
         <= abs Peak_Jerk (R) * (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT))
       and then
         abs (State_In (R, To, To_DT).Vel - State_In (R, From, From_DT).Vel)
         <= abs Peak_Accel (R) * (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT))
       and then
         abs (State_In (R, To, To_DT).Dist - State_In (R, From, From_DT).Dist)
         <= Speed_Bound (R) * (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT)),
     Subprogram_Variant => (Decreases => To)
   is
   begin
      if From = To then
         Lemma_Within_Stage (R, From, From_DT, To_DT);
      else
         declare
            Before : constant Stage_Index := To - 1;
            Length : constant Real := Stage_Time (R, Before);
            Ta     : constant Real := Time_Of (R, Before, Length) - Time_Of (R, From, From_DT);
         begin
            Lemma_Boundaries (R, Before);
            Lemma_Ordered (R, From, From_DT, Before, Length);
            Lemma_Within_Stage (R, To, 0.0, To_DT);
            Lemma_Join (R, To);
            pragma Assert (Time_Of (R, To, To_DT) - Time_Of (R, From, From_DT) = Ta + To_DT);
            Lemma_Triangle
              (State_In (R, From, From_DT).Snap,
               State_In (R, Before, Length).Snap,
               State_In (R, To, To_DT).Snap,
               abs R.C,
               Ta,
               To_DT);
            Lemma_Triangle
              (State_In (R, From, From_DT).Jerk,
               State_In (R, Before, Length).Jerk,
               State_In (R, To, To_DT).Jerk,
               abs Peak_Snap (R),
               Ta,
               To_DT);
            Lemma_Triangle
              (State_In (R, From, From_DT).Accel,
               State_In (R, Before, Length).Accel,
               State_In (R, To, To_DT).Accel,
               abs Peak_Jerk (R),
               Ta,
               To_DT);
            Lemma_Triangle
              (State_In (R, From, From_DT).Vel,
               State_In (R, Before, Length).Vel,
               State_In (R, To, To_DT).Vel,
               abs Peak_Accel (R),
               Ta,
               To_DT);
            Lemma_Triangle
              (State_In (R, From, From_DT).Dist,
               State_In (R, Before, Length).Dist,
               State_In (R, To, To_DT).Dist,
               Speed_Bound (R),
               Ta,
               To_DT);
         end;
      end if;
   end Lemma_Ordered;
   --  From an instant to a later one: stage by stage back from the later of the two.

   procedure Lemma_Lipschitz (R : Ramp; Stage_1 : Stage_Index; DT_1 : Real; Stage_2 : Stage_Index; DT_2 : Real) is
   begin
      if Stage_1 < Stage_2 or else (Stage_1 = Stage_2 and then DT_1 <= DT_2) then
         Lemma_Ordered (R, Stage_1, DT_1, Stage_2, DT_2);
      else
         Lemma_Ordered (R, Stage_2, DT_2, Stage_1, DT_1);
      end if;
   end Lemma_Lipschitz;

   procedure Lemma_State_At (R : Ramp; Stage : Stage_Index; DT : Real) is
      T : constant Real := Time_Of (R, Stage, DT);
   begin
      Lemma_Time_In_Ramp (R, Stage, DT);
      Lemma_Stage_Of (R, T);
      Lemma_Lipschitz (R, Stage, DT, Stage_Of (R, T), Offset_Of (R, T));
   end Lemma_State_At;

   ------------------------------------------------------------------------------------------------------------------
   --  Coarse bounds
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Peaks (R : Ramp) is
      D  : constant Real := Total_Time (R);
      AC : constant Real := abs R.C;
   begin
      Lemma_Bound_Product (R.C, R.T1, AC, D);
      Lemma_Bound_Product (R.C * R.T1, R.T1 + R.T2, AC * D, D);
      Lemma_Bound_Product (R.C * R.T1 * (R.T1 + R.T2), 2.0 * R.T1 + R.T2 + R.T3, AC * D * D, D);
      Lemma_Bound_Product
        (R.C * R.T1 * (R.T1 + R.T2) * (2.0 * R.T1 + R.T2 + R.T3),
         4.0 * R.T1 + 2.0 * R.T2 + R.T3 + R.T4,
         AC * D * D * D,
         D);
      pragma Assert (AC * D * D = AC * (D * D));
      pragma Assert (AC * D * D * D = AC * (D * D * D));
      pragma Assert (AC * D * D * D * D = AC * (D * D * D * D));
   end Lemma_Peaks;

   procedure Lemma_Coarse_Real (S0, J0, A0, V0, Cr, AC, Y, W : Real)
   with
     Pre  =>
       abs S0 <= AC * W
       and then abs J0 <= AC * (W * W)
       and then abs A0 <= AC * (W * W * W)
       and then abs V0 <= AC * (W * W * W * W)
       and then abs Cr <= AC
       and then Y >= 0.0
       and then Y <= W,
     Post =>
       abs (S0 + Cr * Y) <= 2.0 * (AC * W)
       and then abs (J0 + S0 * Y + Cr * Y * Y / 2.0) <= 3.0 * (AC * (W * W))
       and then abs (A0 + J0 * Y + S0 * Y * Y / 2.0 + Cr * Y * Y * Y / 6.0) <= 3.0 * (AC * (W * W * W))
       and then
         abs (V0 + A0 * Y + J0 * Y * Y / 2.0 + S0 * Y * Y * Y / 6.0 + Cr * Y * Y * Y * Y / 24.0)
         <= 3.0 * (AC * (W * W * W * W))
   is
      B1 : constant Real := AC * W;
      B2 : constant Real := AC * (W * W);
      B3 : constant Real := AC * (W * W * W);
      B4 : constant Real := AC * (W * W * W * W);
   begin
      pragma Assert (B1 * W = B2);
      pragma Assert (B2 * W = B3);
      pragma Assert (B3 * W = B4);
      Lemma_Bound_Product (Cr, Y, AC, W);
      Lemma_Bound_Product (Cr * Y, Y, B1, W);
      Lemma_Bound_Product (Cr * Y * Y, Y, B2, W);
      Lemma_Bound_Product (Cr * Y * Y * Y, Y, B3, W);
      Lemma_Bound_Product (S0, Y, B1, W);
      Lemma_Bound_Product (S0 * Y, Y, B2, W);
      Lemma_Bound_Product (S0 * Y * Y, Y, B3, W);
      Lemma_Bound_Product (J0, Y, B2, W);
      Lemma_Bound_Product (J0 * Y, Y, B3, W);
      Lemma_Bound_Product (A0, Y, B3, W);
      pragma Assert (abs (Cr * Y) <= B1);
      pragma Assert (abs (Cr * Y * Y) <= B2 and then abs (S0 * Y) <= B2);
      pragma Assert (abs (Cr * Y * Y * Y) <= B3 and then abs (S0 * Y * Y) <= B3 and then abs (J0 * Y) <= B3);
      pragma
        Assert
          (abs (Cr * Y * Y * Y * Y) <= B4
           and then abs (S0 * Y * Y * Y) <= B4
           and then abs (J0 * Y * Y) <= B4
           and then abs (A0 * Y) <= B4);
   end Lemma_Coarse_Real;

   procedure Lemma_Coarse (R : Ramp; Stage : Stage_Index; DT, W : Real) is
      D    : constant Real := Total_Time (R);
      AC   : constant Real := abs R.C;
      From : constant State := Start_State (R, Stage);
   begin
      Lemma_Boundaries (R, Stage);
      Lemma_Limits (R, Stage, 0.0);
      Lemma_Velocity_Range (R, Stage, 0.0);
      Lemma_Peaks (R);
      Lemma_Powers (D, W);
      pragma Assert (State_In (R, Stage, 0.0).Snap = From.Snap);
      pragma Assert (State_In (R, Stage, 0.0).Jerk = From.Jerk);
      pragma Assert (State_In (R, Stage, 0.0).Accel = From.Accel);
      pragma Assert (State_In (R, Stage, 0.0).Vel = From.Vel);
      Lemma_Lift (From.Snap, AC, D, W);
      Lemma_Lift (From.Jerk, AC, D * D, W * W);
      Lemma_Lift (From.Accel, AC, D * D * D, W * W * W);
      pragma Assert (abs (From.Vel - R.Vs) <= abs Velocity_Gain (R));
      Lemma_Lift (From.Vel - R.Vs, AC, D * D * D * D, W * W * W * W);
      pragma Assert (abs Stage_Crackle (R, Stage) <= AC);
      Lemma_Coarse_Real (From.Snap, From.Jerk, From.Accel, From.Vel - R.Vs, Stage_Crackle (R, Stage), AC, DT, W);
   end Lemma_Coarse;

   procedure Lemma_Extension (R : Ramp; Stage : Stage_Index; DT_1, DT_2, W : Real) is
      Quarter        : constant Real := (3.0 * DT_1 + DT_2) / 4.0;
      Middle         : constant Real := (DT_1 + DT_2) / 2.0;
      Three_Quarters : constant Real := (DT_1 + 3.0 * DT_2) / 4.0;
      Span           : constant Real := DT_2 - DT_1;
      AC             : constant Real := abs R.C;
      Speed          : constant Real := abs R.Vs + 3.0 * (AC * (W * W * W * W));
      Jerks          : constant Real :=
        Simpson (State_In (R, Stage, DT_1).Jerk, State_In (R, Stage, Middle).Jerk, State_In (R, Stage, DT_2).Jerk);
      Accels         : constant Real :=
        Simpson (State_In (R, Stage, DT_1).Accel, State_In (R, Stage, Middle).Accel, State_In (R, Stage, DT_2).Accel);
      Speeds         : constant Real :=
        Boole
          (State_In (R, Stage, DT_1).Vel,
           State_In (R, Stage, Quarter).Vel,
           State_In (R, Stage, Middle).Vel,
           State_In (R, Stage, Three_Quarters).Vel,
           State_In (R, Stage, DT_2).Vel);
   begin
      Lemma_Coarse (R, Stage, DT_1, W);
      Lemma_Coarse (R, Stage, Quarter, W);
      Lemma_Coarse (R, Stage, Middle, W);
      Lemma_Coarse (R, Stage, Three_Quarters, W);
      Lemma_Coarse (R, Stage, DT_2, W);
      Lemma_Changes (R, Stage, DT_1, DT_2);

      pragma Assert (abs Stage_Crackle (R, Stage) <= AC);
      Lemma_Scaled (Stage_Crackle (R, Stage), AC, Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Snap - State_In (R, Stage, DT_1).Snap) <= AC * Span);

      Lemma_Scaled (State_In (R, Stage, Middle).Snap, 2.0 * (AC * W), Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Jerk - State_In (R, Stage, DT_1).Jerk) <= 2.0 * (AC * W) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel = Span * Jerks / 6.0);
      Lemma_Simpson_Bound
        (State_In (R, Stage, DT_1).Jerk,
         State_In (R, Stage, Middle).Jerk,
         State_In (R, Stage, DT_2).Jerk,
         3.0 * (AC * (W * W)),
         Span);
      pragma
        Assert
          (abs (State_In (R, Stage, DT_2).Accel - State_In (R, Stage, DT_1).Accel) <= 3.0 * (AC * (W * W)) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel = Span * Accels / 6.0);
      Lemma_Simpson_Bound
        (State_In (R, Stage, DT_1).Accel,
         State_In (R, Stage, Middle).Accel,
         State_In (R, Stage, DT_2).Accel,
         3.0 * (AC * (W * W * W)),
         Span);
      pragma
        Assert
          (abs (State_In (R, Stage, DT_2).Vel - State_In (R, Stage, DT_1).Vel) <= 3.0 * (AC * (W * W * W)) * Span);

      pragma Assert (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist = Span * Speeds / 90.0);
      pragma Assert (abs State_In (R, Stage, DT_1).Vel <= Speed);
      pragma Assert (abs State_In (R, Stage, Quarter).Vel <= Speed);
      pragma Assert (abs State_In (R, Stage, Middle).Vel <= Speed);
      pragma Assert (abs State_In (R, Stage, Three_Quarters).Vel <= Speed);
      pragma Assert (abs State_In (R, Stage, DT_2).Vel <= Speed);
      Lemma_Boole_Bound
        (State_In (R, Stage, DT_1).Vel,
         State_In (R, Stage, Quarter).Vel,
         State_In (R, Stage, Middle).Vel,
         State_In (R, Stage, Three_Quarters).Vel,
         State_In (R, Stage, DT_2).Vel,
         Speed,
         Span);
      pragma Assert (abs (State_In (R, Stage, DT_2).Dist - State_In (R, Stage, DT_1).Dist) <= Speed * Span);
   end Lemma_Extension;

end Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
