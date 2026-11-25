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

with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;

package body Prunt.Motion_Planner.Trajectory.Evaluation.Scale
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  A time of constant crackle does not decrease with what it starts from, with the crackle or with the time
   ------------------------------------------------------------------------------------------------------------------

   function Is_Within (X, Y : State) return Boolean
   is (X.Snap >= 0.0
       and then X.Snap <= Y.Snap
       and then X.Jerk >= 0.0
       and then X.Jerk <= Y.Jerk
       and then X.Accel >= 0.0
       and then X.Accel <= Y.Accel
       and then X.Vel >= 0.0
       and then X.Vel <= Y.Vel
       and then X.Dist >= 0.0
       and then X.Dist <= Y.Dist);
   --  No quantity of X is negative or larger than that of Y.

   function Same (A, B : State) return Boolean
   is (A.Snap = B.Snap
       and then A.Jerk = B.Jerk
       and then A.Accel = B.Accel
       and then A.Vel = B.Vel
       and then A.Dist = B.Dist);

   procedure Lemma_Term (A, B, X, Y : Real)
   with Pre => A >= 0.0 and then A <= B and then X >= 0.0 and then X <= Y, Post => A * X >= 0.0 and then A * X <= B * Y
   is
   begin
      pragma Assert (A * X <= B * X);
      pragma Assert (B * X <= B * Y);
   end Lemma_Term;
   --  A product of two numbers which are not negative grows with both.

   procedure Lemma_Mono_Snap (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Advance (X, C1, L1).Snap >= 0.0 and then Advance (X, C1, L1).Snap <= Advance (Y, C2, L2).Snap
   is
   begin
      Lemma_Term (C1, C2, L1, L2);
   end Lemma_Mono_Snap;

   procedure Lemma_Mono_Jerk (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Advance (X, C1, L1).Jerk >= 0.0 and then Advance (X, C1, L1).Jerk <= Advance (Y, C2, L2).Jerk
   is
   begin
      Lemma_Term (X.Snap, Y.Snap, L1, L2);
      Lemma_Term (C1, C2, L1, L2);
      Lemma_Term (C1 * L1, C2 * L2, L1, L2);
   end Lemma_Mono_Jerk;

   procedure Lemma_Mono_Accel (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Advance (X, C1, L1).Accel >= 0.0 and then Advance (X, C1, L1).Accel <= Advance (Y, C2, L2).Accel
   is
   begin
      Lemma_Term (X.Jerk, Y.Jerk, L1, L2);
      Lemma_Term (X.Snap, Y.Snap, L1, L2);
      Lemma_Term (X.Snap * L1, Y.Snap * L2, L1, L2);
      Lemma_Term (C1, C2, L1, L2);
      Lemma_Term (C1 * L1, C2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1, C2 * L2 * L2, L1, L2);
   end Lemma_Mono_Accel;

   procedure Lemma_Mono_Vel (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Advance (X, C1, L1).Vel >= 0.0 and then Advance (X, C1, L1).Vel <= Advance (Y, C2, L2).Vel
   is
   begin
      Lemma_Term (X.Accel, Y.Accel, L1, L2);
      Lemma_Term (X.Jerk, Y.Jerk, L1, L2);
      Lemma_Term (X.Jerk * L1, Y.Jerk * L2, L1, L2);
      Lemma_Term (X.Snap, Y.Snap, L1, L2);
      Lemma_Term (X.Snap * L1, Y.Snap * L2, L1, L2);
      Lemma_Term (X.Snap * L1 * L1, Y.Snap * L2 * L2, L1, L2);
      Lemma_Term (C1, C2, L1, L2);
      Lemma_Term (C1 * L1, C2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1, C2 * L2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1 * L1, C2 * L2 * L2 * L2, L1, L2);
   end Lemma_Mono_Vel;

   procedure Lemma_Mono_Dist (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Advance (X, C1, L1).Dist >= 0.0 and then Advance (X, C1, L1).Dist <= Advance (Y, C2, L2).Dist
   is
   begin
      Lemma_Term (X.Vel, Y.Vel, L1, L2);
      Lemma_Term (X.Accel, Y.Accel, L1, L2);
      Lemma_Term (X.Accel * L1, Y.Accel * L2, L1, L2);
      Lemma_Term (X.Jerk, Y.Jerk, L1, L2);
      Lemma_Term (X.Jerk * L1, Y.Jerk * L2, L1, L2);
      Lemma_Term (X.Jerk * L1 * L1, Y.Jerk * L2 * L2, L1, L2);
      Lemma_Term (X.Snap, Y.Snap, L1, L2);
      Lemma_Term (X.Snap * L1, Y.Snap * L2, L1, L2);
      Lemma_Term (X.Snap * L1 * L1, Y.Snap * L2 * L2, L1, L2);
      Lemma_Term (X.Snap * L1 * L1 * L1, Y.Snap * L2 * L2 * L2, L1, L2);
      Lemma_Term (C1, C2, L1, L2);
      Lemma_Term (C1 * L1, C2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1, C2 * L2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1 * L1, C2 * L2 * L2 * L2, L1, L2);
      Lemma_Term (C1 * L1 * L1 * L1 * L1, C2 * L2 * L2 * L2 * L2, L1, L2);
   end Lemma_Mono_Dist;

   procedure Lemma_Mono (X, Y : State; C1, C2, L1, L2 : Real)
   with
     Pre  => Is_Within (X, Y) and then C1 >= 0.0 and then C1 <= C2 and then L1 >= 0.0 and then L1 <= L2,
     Post => Is_Within (Advance (X, C1, L1), Advance (Y, C2, L2))
   is
   begin
      Lemma_Mono_Snap (X, Y, C1, C2, L1, L2);
      Lemma_Mono_Jerk (X, Y, C1, C2, L1, L2);
      Lemma_Mono_Accel (X, Y, C1, C2, L1, L2);
      Lemma_Mono_Vel (X, Y, C1, C2, L1, L2);
      Lemma_Mono_Dist (X, Y, C1, C2, L1, L2);
   end Lemma_Mono;

   procedure Lemma_Group (X : State; Crackle, A, B : Real)
   with Post => Same (Advance (Advance (X, Crackle, A), Crackle, B), Advance (X, Crackle, A + B))
   is
   begin
      null;
   end Lemma_Group;
   --  Two times of the same crackle, one after the other, are their sum.

   procedure Lemma_Within_Same (X, Y1, Y2 : State)
   with Pre => Is_Within (X, Y1) and then Same (Y1, Y2), Post => Is_Within (X, Y2)
   is
   begin
      null;
   end Lemma_Within_Same;

   ------------------------------------------------------------------------------------------------------------------
   --  The closed forms
   ------------------------------------------------------------------------------------------------------------------

   function Closed_Bound (R : Ramp) return State
   is ((Snap  => 0.0,
        Jerk  => R.C * (Total_Time (R) * Total_Time (R)),
        Accel => R.C * (Total_Time (R) * Total_Time (R) * Total_Time (R)),
        Vel   => R.C * (Total_Time (R) * Total_Time (R) * Total_Time (R) * Total_Time (R)),
        Dist  => Distance_Scale (R) / 2.0));
   --  What no closed form of a ramp which speeds up from rest exceeds: the bounds of its peaks and of its change
   --  of speed, and half of that change times the duration.

   function Is_Rising (R : Ramp) return Boolean
   is (Is_Ramp (R) and then R.C >= 0.0 and then R.Vs = 0.0);

   procedure Lemma_Rising (R : Ramp)
   with
     Pre  => Is_Rising (R),
     Post =>
       Total_Time (R) >= 0.0
       and then Peak_Jerk (R) >= 0.0
       and then Peak_Jerk (R) <= Closed_Bound (R).Jerk
       and then Peak_Accel (R) >= 0.0
       and then Peak_Accel (R) <= Closed_Bound (R).Accel
       and then Velocity_Gain (R) >= 0.0
       and then Velocity_Gain (R) <= Closed_Bound (R).Vel
       and then Travel (R) >= 0.0
       and then Travel (R) <= Closed_Bound (R).Dist
       and then Closed_Bound (R).Dist >= 0.0
       and then Magnitudes (R) = R
   is
      D : constant Real := Total_Time (R);
   begin
      Continuity.Lemma_Peaks (R);
      Lemma_Term (R.C, R.C, R.T1, R.T1);
      Lemma_Term (R.C * R.T1, R.C * R.T1, R.T1 + R.T2, R.T1 + R.T2);
      Lemma_Term
        (R.C * R.T1 * (R.T1 + R.T2), R.C * R.T1 * (R.T1 + R.T2), 2.0 * R.T1 + R.T2 + R.T3, 2.0 * R.T1 + R.T2 + R.T3);
      Lemma_Term
        (R.C * R.T1 * (R.T1 + R.T2) * (2.0 * R.T1 + R.T2 + R.T3),
         R.C * R.T1 * (R.T1 + R.T2) * (2.0 * R.T1 + R.T2 + R.T3),
         4.0 * R.T1 + 2.0 * R.T2 + R.T3 + R.T4,
         4.0 * R.T1 + 2.0 * R.T2 + R.T3 + R.T4);
      pragma Assert (Velocity_Gain (R) >= 0.0);
      pragma Assert (abs R.C = R.C);
      pragma Assert (Velocity_Gain (R) <= R.C * (D * D * D * D));
      Lemma_Term (Velocity_Gain (R), R.C * (D * D * D * D), D, D);
      pragma Assert (Travel (R) = Velocity_Gain (R) * D / 2.0);
      pragma Assert (Travel (R) <= Distance_Scale (R) / 2.0);
   end Lemma_Rising;
   --  The peaks, the change of speed and the travel of such a ramp are not negative and within the bounds.

   procedure Lemma_Closed_4 (R : Ramp)
   with Pre => Is_Rising (R), Post => Is_Within (Checkpoint_Magnitude (R, 4), Closed_Bound (R))
   is
   begin
      Lemma_Rising (R);
      Lemma_Start_Derivatives (R, 4);
      Lemma_Accelerating_Limits (R, 4, 0.0);
      Lemma_Checkpoint_4 (R);
      Lemma_Velocity_Range (R, 4, 0.0);
      Lemma_Distance_Range (R, 4, 0.0);
      pragma Assert (State_In (R, 4, 0.0).Jerk = Start_State (R, 4).Jerk);
      pragma Assert (State_In (R, 4, 0.0).Accel = Start_State (R, 4).Accel);
      pragma Assert (State_In (R, 4, 0.0).Vel = Start_State (R, 4).Vel);
      pragma Assert (State_In (R, 4, 0.0).Dist = Start_State (R, 4).Dist);
      pragma Assert (Checkpoint_Magnitude (R, 4).Jerk = First_Half_Jerk (R, 4));
      pragma Assert (Checkpoint_Magnitude (R, 4).Accel = First_Half_Accel (R, 4));
      pragma Assert (Checkpoint_Magnitude (R, 4).Vel = Checkpoint_4_Vel (R));
      pragma Assert (Checkpoint_Magnitude (R, 4).Dist = Checkpoint_4_Dist (R));
   end Lemma_Closed_4;

   procedure Lemma_Closed_8 (R : Ramp)
   with Pre => Is_Rising (R), Post => Is_Within (Checkpoint_Magnitude (R, 8), Closed_Bound (R))
   is
   begin
      Lemma_Rising (R);
      Lemma_Start_Derivatives (R, 8);
      Lemma_Accelerating_Limits (R, 8, 0.0);
      Lemma_Checkpoint_8 (R);
      Lemma_Velocity_Range (R, 8, 0.0);
      Lemma_Distance_Range (R, 8, 0.0);
      pragma Assert (State_In (R, 8, 0.0).Accel = Start_State (R, 8).Accel);
      pragma Assert (State_In (R, 8, 0.0).Vel = Start_State (R, 8).Vel);
      pragma Assert (State_In (R, 8, 0.0).Dist = Start_State (R, 8).Dist);
      pragma Assert (Checkpoint_Magnitude (R, 8).Jerk = 0.0);
      pragma Assert (Checkpoint_Magnitude (R, 8).Accel = First_Half_Accel (R, 8));
      pragma Assert (Checkpoint_Magnitude (R, 8).Vel = Checkpoint_8_Vel (R));
      pragma Assert (Checkpoint_Magnitude (R, 8).Dist = Checkpoint_8_Dist (R));
   end Lemma_Closed_8;

   procedure Lemma_Closed_12 (R : Ramp)
   with Pre => Is_Rising (R), Post => Is_Within (Checkpoint_Magnitude (R, 12), Closed_Bound (R))
   is
      Span : constant Real := 2.0 * R.T1 + R.T2 + R.T3;
   begin
      Lemma_Rising (R);
      Lemma_Checkpoint_12 (R);
      Lemma_Velocity_Range (R, 12, 0.0);
      Lemma_Distance_Range (R, 12, 0.0);
      pragma Assert (State_In (R, 12, 0.0).Vel = Start_State (R, 12).Vel);
      pragma Assert (State_In (R, 12, 0.0).Dist = Start_State (R, 12).Dist);
      pragma Assert (Checkpoint_Magnitude (R, 12).Jerk = Peak_Jerk (R));
      Lemma_Term (Peak_Jerk (R), Peak_Jerk (R), (2.0 * R.T1 + R.T2 + 2.0 * R.T3) / 2.0, Span);
      pragma Assert (Checkpoint_12_Accel (R) = Peak_Jerk (R) * ((2.0 * R.T1 + R.T2 + 2.0 * R.T3) / 2.0));
      pragma Assert (Peak_Accel (R) = Peak_Jerk (R) * Span);
      pragma Assert (Checkpoint_Magnitude (R, 12).Accel = Checkpoint_12_Accel (R));
      pragma Assert (Checkpoint_Magnitude (R, 12).Vel = Checkpoint_12_Vel (R));
      pragma Assert (Checkpoint_Magnitude (R, 12).Dist = Checkpoint_12_Dist (R));
   end Lemma_Closed_12;

   procedure Lemma_Closed (R : Ramp; Boundary : Boundary_Index)
   with
     Pre  => Is_Rising (R) and then Is_Checkpoint (Boundary),
     Post => Is_Within (Checkpoint_Magnitude (R, Boundary), Closed_Bound (R))
   is
   begin
      Lemma_Rising (R);
      case Boundary is
         when 4      =>
            Lemma_Closed_4 (R);

         when 8      =>
            Lemma_Closed_8 (R);

         when 12     =>
            Lemma_Closed_12 (R);

         when others =>
            pragma Assert (Checkpoint_Magnitude (R, Boundary) = Zero);
      end case;
   end Lemma_Closed;
   --  The magnitudes of the terms of a closed form are the closed form itself, which is a state of the ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  The stages after a closed form
   ------------------------------------------------------------------------------------------------------------------

   function Since_Base (R : Ramp; Stage : Stage_Index) return Real
   is (Boundary_Time (R, Stage) - Boundary_Time (R, Base (Stage)));
   --  The time from the closed form which the start of a stage is reached from to that start.

   procedure Lemma_Since_Base (R : Ramp; Stage : Stage_Index)
   with
     Pre  => Is_Ramp (R),
     Post =>
       Since_Base (R, Stage) >= 0.0
       and then Stage_Time (R, Stage) >= 0.0
       and then Since_Base (R, Stage) + Stage_Time (R, Stage) <= Total_Time (R)
       and then
         (if not Is_Checkpoint (Stage)
          then Since_Base (R, Stage) = Since_Base (R, Stage - 1) + Stage_Time (R, Stage - 1))
       and then (if Is_Checkpoint (Stage) then Since_Base (R, Stage) = 0.0)
   is
   begin
      case Stage is
         when 1 | 2 | 3 | 4 | 5      =>
            null;

         when 6 | 7 | 8 | 9 | 10     =>
            null;

         when 11 | 12 | 13 | 14 | 15 =>
            null;
      end case;
   end Lemma_Since_Base;

   procedure Lemma_Start_Magnitude (R : Ramp; Stage : Stage_Index)
   with
     Pre                => Is_Rising (R),
     Post               =>
       Is_Within (Magnitude_Start (R, Stage), Advance (Closed_Bound (R), R.C, Since_Base (R, Stage))),
     Subprogram_Variant => (Decreases => Stage)
   is
   begin
      Lemma_Rising (R);
      Lemma_Since_Base (R, Stage);
      if Is_Checkpoint (Stage) then
         Lemma_Closed (R, Stage);
         pragma Assert (Same (Advance (Closed_Bound (R), R.C, 0.0), Closed_Bound (R)));
         Lemma_Within_Same (Magnitude_Start (R, Stage), Closed_Bound (R), Advance (Closed_Bound (R), R.C, 0.0));
      else
         Lemma_Start_Magnitude (R, Stage - 1);
         Lemma_Since_Base (R, Stage - 1);
         pragma Assert (abs Stage_Crackle (R, Stage - 1) >= 0.0);
         pragma Assert (abs Stage_Crackle (R, Stage - 1) <= R.C);
         Lemma_Mono
           (Magnitude_Start (R, Stage - 1),
            Advance (Closed_Bound (R), R.C, Since_Base (R, Stage - 1)),
            abs Stage_Crackle (R, Stage - 1),
            R.C,
            Stage_Time (R, Stage - 1),
            Stage_Time (R, Stage - 1));
         Lemma_Group (Closed_Bound (R), R.C, Since_Base (R, Stage - 1), Stage_Time (R, Stage - 1));
         pragma
           Assert
             (Same
                (Advance (Closed_Bound (R), R.C, Since_Base (R, Stage - 1) + Stage_Time (R, Stage - 1)),
                 Advance (Closed_Bound (R), R.C, Since_Base (R, Stage))));
         Lemma_Within_Same
           (Advance (Magnitude_Start (R, Stage - 1), abs Stage_Crackle (R, Stage - 1), Stage_Time (R, Stage - 1)),
            Advance (Advance (Closed_Bound (R), R.C, Since_Base (R, Stage - 1)), R.C, Stage_Time (R, Stage - 1)),
            Advance (Closed_Bound (R), R.C, Since_Base (R, Stage)));
      end if;
   end Lemma_Start_Magnitude;
   --  The magnitudes at the start of a stage are within the bounds of the closed forms, taken through the time
   --  since the closed form at the full crackle.

   procedure Lemma_Whole (R : Ramp)
   with Pre => Is_Rising (R), Post => Advance (Closed_Bound (R), R.C, Total_Time (R)).Dist <= 3.0 * Distance_Scale (R)
   is
      D : constant Real := Total_Time (R);
      U : constant Real := Distance_Scale (R);
   begin
      Lemma_Rising (R);
      pragma Assert (Closed_Bound (R).Vel * D = U);
      pragma Assert (Closed_Bound (R).Accel * D * D = U);
      pragma Assert (Closed_Bound (R).Jerk * D * D * D = U);
      pragma Assert (R.C * D * D * D * D * D = U);
      pragma Assert (Advance (Closed_Bound (R), R.C, D).Dist = U / 2.0 + U + U / 2.0 + U / 6.0 + 0.0 + U / 120.0);
   end Lemma_Whole;
   --  Through the whole duration they come to less than three times the scale.

   procedure Lemma_Stage_Magnitude (R : Ramp; Stage : Stage_Index) is
      Start : constant State := Magnitude_Start (R, Stage);
      Bound : constant State := Advance (Closed_Bound (R), R.C, Since_Base (R, Stage));
   begin
      Lemma_Rising (R);
      Lemma_Since_Base (R, Stage);
      Lemma_Start_Magnitude (R, Stage);
      pragma Assert (abs Stage_Crackle (R, Stage) >= 0.0);
      pragma Assert (abs Stage_Crackle (R, Stage) <= R.C);
      Lemma_Mono (Start, Bound, abs Stage_Crackle (R, Stage), R.C, Stage_Time (R, Stage), Stage_Time (R, Stage));
      Lemma_Group (Closed_Bound (R), R.C, Since_Base (R, Stage), Stage_Time (R, Stage));
      Lemma_Mono
        (Closed_Bound (R), Closed_Bound (R), R.C, R.C, Since_Base (R, Stage) + Stage_Time (R, Stage), Total_Time (R));
      Lemma_Whole (R);
   end Lemma_Stage_Magnitude;

end Prunt.Motion_Planner.Trajectory.Evaluation.Scale;
