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
--  Lemmas which only this body uses are declared by their bodies.
pragma Warnings ("F");
--  A lemma can take a parameter only for its contract, which is not compiled.

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

package body Prunt.Motion_Planner.Trajectory.Evaluation.Stages
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Nonnegative_Product (A, B : Real) with Pre => A >= 0.0 and then B >= 0.0, Post => A * B >= 0.0 is
   begin
      null;
   end Lemma_Nonnegative_Product;

   procedure Lemma_Rising_Gain (Exact : Ramp) with Pre => Is_Rising (Exact), Post => Velocity_Gain (Exact) >= 0.0 is
      Snap_Peak : constant Real := Exact.C * Exact.T1;
      Jerk_Peak : constant Real := Snap_Peak * (Exact.T1 + Exact.T2);
      Acc_Peak  : constant Real := Jerk_Peak * (2.0 * Exact.T1 + Exact.T2 + Exact.T3);
   begin
      Lemma_Nonnegative_Product (Exact.C, Exact.T1);
      Lemma_Nonnegative_Product (Snap_Peak, Exact.T1 + Exact.T2);
      Lemma_Nonnegative_Product (Jerk_Peak, 2.0 * Exact.T1 + Exact.T2 + Exact.T3);
      Lemma_Nonnegative_Product (Acc_Peak, 4.0 * Exact.T1 + 2.0 * Exact.T2 + Exact.T3 + Exact.T4);
   end Lemma_Rising_Gain;
   --  A ramp which speeds up from rest gains speed.

   ------------------------------------------------------------------------------------------------------------------
   --  The closed forms
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_C4_Jerk_Value (F, Cm, T1, T2 : Dimensioned_Float) is
   begin
      Lemma_C4_Jerk (Cm, T1, T2);
      if abs Cm <= Crackle_Max
        and then Is_Phase_Time (T1)
        and then Is_Phase_Time (T2)
        and then In_Range (Cm * T1)
        and then In_Range (T1 + T2)
        and then F = Cm * T1 * (T1 + T2)
      then
         pragma Assert (Cm * T1 = Times (Cm, T1));
         pragma Assert (T1 + T2 = Plus (T1, T2));
         Lemma_Same (F, Times (Times (Cm, T1), Plus (T1, T2)));
      end if;
   end Lemma_C4_Jerk_Value;

   procedure Lemma_C12_Jerk_Value (F, Cm, T1, T2 : Dimensioned_Float) is
   begin
      Lemma_C12_Jerk (Cm, T1, T2);
      if abs Cm <= Crackle_Max
        and then Is_Phase_Time (T1)
        and then Is_Phase_Time (T2)
        and then In_Range (Cm * T1)
        and then In_Range (T1 + T2)
        and then F = -Cm * T1 * (T1 + T2)
      then
         pragma Assert (Cm * T1 = Times (Cm, T1));
         pragma Assert (T1 + T2 = Plus (T1, T2));
         Lemma_Same (F, -Times (Times (Cm, T1), Plus (T1, T2)));
      end if;
   end Lemma_C12_Jerk_Value;

   procedure Lemma_C8_Accel_Value (F, Cm, T1, T2, T3 : Dimensioned_Float) is
   begin
      Lemma_C8_Accel_L (Cm, T1, T2);
      if abs Cm <= Crackle_Max
        and then Is_Phase_Time (T1)
        and then Is_Phase_Time (T2)
        and then Is_Phase_Time (T3)
        and then In_Range (Cm * T1)
        and then In_Range (T1 + T2)
        and then In_Range (Cm * T1 * (T1 + T2))
        and then In_Range (2.0 * T1)
        and then In_Range (2.0 * T1 + T2)
        and then In_Range (2.0 * T1 + T2 + T3)
        and then F = Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3)
      then
         declare
            P : constant Dimensioned_Float := Times (Times (Cm, T1), Plus (T1, T2));
         begin
            pragma Assert (P = Cm * T1 * (T1 + T2));
            Lemma_C8_Accel (P, Cm, T1, T2, T3);
            pragma Assert (2.0 * T1 = Times (2.0, T1));
            pragma Assert (2.0 * T1 + T2 + T3 = Plus (Plus (Times (2.0, T1), T2), T3));
            Lemma_Same (F, Times (P, Plus (Plus (Times (2.0, T1), T2), T3)));
         end;
      end if;
   end Lemma_C8_Accel_Value;

   procedure Lemma_C12_Vel_Value (F, P, Cm, T1, T2, T3, T4 : Dimensioned_Float) is
      procedure Prove
      with
        Pre  =>
          abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then C12_Vel_Part_Is_Close (5, P, T1, T2, T3, T4)
          and then In_Range (P)
          and then In_Range (Cm * T1)
          and then In_Range (T1 + T2)
          and then In_Range (Cm * T1 * (T1 + T2))
          and then F = Cm * T1 * (T1 + T2) * P / 12.0,
        Post => C12_Vel_Is_Close (F, Cm, T1, T2, T3, T4)
      is
      begin
         Lemma_C12_Vel (P, Cm, T1, T2, T3, T4);
         pragma Assert (Cm * T1 = Times (Cm, T1));
         pragma Assert (T1 + T2 = Plus (T1, T2));
         pragma Assert (Cm * T1 * (T1 + T2) = Times (Times (Cm, T1), Plus (T1, T2)));
         Lemma_Same (F, Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0));
      end Prove;
   begin
      if abs Cm <= Crackle_Max
        and then Is_Phase_Time (T1)
        and then Is_Phase_Time (T2)
        and then Is_Phase_Time (T3)
        and then Is_Phase_Time (T4)
        and then C12_Vel_Part_Is_Close (5, P, T1, T2, T3, T4)
        and then In_Range (P)
        and then In_Range (Cm * T1)
        and then In_Range (T1 + T2)
        and then In_Range (Cm * T1 * (T1 + T2))
        and then F = Cm * T1 * (T1 + T2) * P / 12.0
      then
         Prove;
      end if;
   end Lemma_C12_Vel_Value;

   procedure Lemma_C4_State (Jr, Acc, Vel, Cm, T1, T2 : Dimensioned_Float) is
   begin
      null;
   end Lemma_C4_State;

   procedure Lemma_C8_State (Acc, Vel, Cm, T1, T2, T3 : Dimensioned_Float) is
   begin
      null;
   end Lemma_C8_State;

   procedure Lemma_C12_State (Jr, Acc, Vel, Cm, T1, T2, T3, T4 : Dimensioned_Float) is
   begin
      null;
   end Lemma_C12_State;

   procedure Lemma_Rest_Ramp (T1, T2, T3, T4, Cm : Dimensioned_Float) is
   begin
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_Crackle (Cm);
      Lemma_Nonnegative (Cm);
   end Lemma_Rest_Ramp;

   procedure Lemma_Start_Is_State (Sn, Jr, Acc, Vel, Dist : Dimensioned_Float; Exact : Ramp) is
   begin
      Lemma_Zero_Is_Tracked;
      Lemma_Same (Sn, 0.0);
      Lemma_Same (Jr, 0.0);
      Lemma_Same (Acc, 0.0);
      Lemma_Same (Vel, 0.0);
      Lemma_Same (Dist, 0.0);
      pragma Assert (Start_State (Exact, 1) = Zero);
      pragma Assert (Magnitude_Start (Exact, 1) = Zero);
   end Lemma_Start_Is_State;

   procedure Lemma_Checkpoint_4_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float) is
      Exact : constant Ramp := Rest_Ramp (T1, T2, T3, T4, Cm);
   begin
      Lemma_Rest_Ramp (T1, T2, T3, T4, Cm);
      pragma
        Assert
          (Close (X_C4_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C4_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C4_Jerk));
      pragma
        Assert
          (Close
             (X_C4_Accel (R (Cm), R (T1), R (T2)), Acc, M_C4_Accel (abs R (Cm), R (T1), R (T2)), Steps_7, A_C4_Accel));
      pragma
        Assert
          (Close (X_C4_Vel (R (Cm), R (T1), R (T2)), Vel, M_C4_Vel (abs R (Cm), R (T1), R (T2)), Steps_9, A_C4_Vel));
      pragma
        Assert
          (Close (X_C4_Dist (R (Cm), R (T1), R (T2)), D, M_C4_Dist (abs R (Cm), R (T1), R (T2)), Steps_12, A_C4_Dist));
      pragma
        Assert
          (Close
             (X_C4_Dist (R (Cm), R (T1), R (T2)), Dist, M_C4_Dist (abs R (Cm), R (T1), R (T2)), Steps_12, A_C4_Dist));
      Lemma_Checkpoint_4 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm, Exact);
      Lemma_Same (Sn, 0.0);
      Lemma_Checkpoint_Is_Start (Exact, 4);
   end Lemma_Checkpoint_4_Is_State;

   procedure Lemma_Checkpoint_8_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float) is
      Exact : constant Ramp := Rest_Ramp (T1, T2, T3, T4, Cm);
   begin
      Lemma_Rest_Ramp (T1, T2, T3, T4, Cm);
      pragma
        Assert
          (Close
             (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
              Acc,
              M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_7,
              A_C8_Accel));
      pragma
        Assert
          (Close
             (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
              Vel,
              M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_12,
              A_C8_Vel));
      pragma
        Assert
          (Close
             (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
              D,
              M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_16,
              A_C8_Dist));
      pragma
        Assert
          (Close
             (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
              Dist,
              M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_16,
              A_C8_Dist));
      Lemma_Checkpoint_8 (Acc, Vel, Dist, T1, T2, T3, T4, Cm, Exact);
      Lemma_Same (Sn, 0.0);
      Lemma_Same (Jr, 0.0);
      Lemma_Checkpoint_Is_Start (Exact, 8);
   end Lemma_Checkpoint_8_Is_State;

   procedure Lemma_Checkpoint_12_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float) is
      Exact : constant Ramp := Rest_Ramp (T1, T2, T3, T4, Cm);
   begin
      Lemma_Rest_Ramp (T1, T2, T3, T4, Cm);
      pragma
        Assert
          (Close
             (X_C12_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C12_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C12_Jerk));
      pragma
        Assert
          (Close
             (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
              Acc,
              M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_8,
              A_C12_Accel));
      pragma
        Assert
          (Close
             (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Vel,
              M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Steps_15,
              A_C12_Vel));
      pragma
        Assert
          (Close
             (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
              D,
              M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Steps_26,
              A_C12_Dist));
      pragma
        Assert
          (Close
             (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Dist,
              M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Steps_26,
              A_C12_Dist));
      Lemma_Checkpoint_12 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm, Exact);
      Lemma_Same (Sn, 0.0);
      Lemma_Checkpoint_Is_Start (Exact, 12);
   end Lemma_Checkpoint_12_Is_State;

   ------------------------------------------------------------------------------------------------------------------
   --  A state taken through a complete stage
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Stage_Distance (Exact : Ramp; Stage : Stage_Index; C, D : Real)
   with
     Pre  => Is_Rising (Exact) and then C = Stage_Crackle (Exact, Stage) and then D = Stage_Time (Exact, Stage),
     Post =>
       Start_State (Exact, Stage + 1).Dist
       = Start_State (Exact, Stage).Dist
         + Local_Dist
             (Start_State (Exact, Stage).Vel,
              Start_State (Exact, Stage).Accel,
              Start_State (Exact, Stage).Jerk,
              Start_State (Exact, Stage).Snap,
              C,
              D)
       and then
         Local_Dist
           (Start_State (Exact, Stage).Vel,
            Start_State (Exact, Stage).Accel,
            Start_State (Exact, Stage).Jerk,
            Start_State (Exact, Stage).Snap,
            C,
            D)
         >= 0.0
       and then Start_State (Exact, Stage + 1).Dist >= Start_State (Exact, Stage).Dist
   is
   begin
      Lemma_Advance_Is_Nested (Start_State (Exact, Stage), C, D);
      Lemma_Rising_Gain (Exact);
      Lemma_Start_Distance_Monotone (Exact, Stage, Stage + 1);
      pragma Assert (Start_State (Exact, Stage + 1) = Advance (Start_State (Exact, Stage), C, D));
   end Lemma_Stage_Distance;
   --  What a complete stage of a ramp which speeds up from rest adds to the distance is not negative.

   procedure Lemma_Stage_Of (T1, T2, T3, T4, Cm, DT, Cr : Dimensioned_Float; Stage : Stage_Index) is
   begin
      Lemma_Rest_Ramp (T1, T2, T3, T4, Cm);
      Lemma_Negate (R (Cm), Cm, abs R (Cm), Crackle_Limit, 0.0, 0.0);
      Lemma_Same
        (DT,
         (case Stage is
            when 2 | 6 | 10 | 14 => T2,
            when 4 | 12          => T3,
            when 8               => T4,
            when others          => T1));
      Lemma_Same
        (Cr,
         (case Stage is
            when 1 | 7 | 11 | 13 => Cm,
            when 3 | 5 | 9 | 15  => -Cm,
            when others          => 0.0));
   end Lemma_Stage_Of;

   procedure Lemma_Not_Negative (X : Real; F : Dimensioned_Float; M, U, A : Real)
   with
     Pre  => In_Range (F) and then Close (X, F, M, U, A) and then X >= 0.0,
     Post => Close (X, Not_Negative (F), M, U, A)
   is
   begin
      if F >= 0.0 then
         Lemma_Same (Not_Negative (F), F);
      else
         Lemma_Order (F, 0.0);
         Lemma_Same (Not_Negative (F), 0.0);
      end if;
   end Lemma_Not_Negative;
   --  A value which is not negative is no further from zero than from what rounding put below it.

   procedure Lemma_Advance_Forms (Sn, Jr, Acc, Vel, DT, Cr : Dimensioned_Float) is
      procedure Prove
      with
        Pre  => Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr),
        Post =>
          Sn + DT * Cr = Plus (Sn, Times (DT, Cr))
          and then Jr + DT * (Sn + DT * Cr / 2.0) = Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))))
          and then
            Acc + DT * (Jr + DT * (Sn / 2.0 + DT * Cr / 6.0))
            = Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))))
          and then
            Vel + DT * (Acc + DT * (Jr / 2.0 + DT * (Sn / 6.0 + DT * Cr / 24.0)))
            = Plus (Vel, Local_Vel_Nest (Acc, Jr, Sn, DT, Cr))
      is
         pragma Assert (Jerk_Chain (Sn, DT, Cr));
         pragma Assert (Accel_Chain (Jr, Sn, DT, Cr));
         pragma Assert (Vel_Chain (Acc, Jr, Sn, DT, Cr));
         pragma Assert (Snap_Chain (DT, Cr));
         pragma Assert (In_Range (Sn) and then In_Range (Jr) and then In_Range (Acc) and then In_Range (Vel));

         --  Each operation is named, so that it is shown once not to overflow and to be the operation of Evaluation.
         DC : constant Dimensioned_Float := DT * Cr;
         pragma Assert (DC = Times (DT, Cr));
         pragma Assert (In_Range (DC));
         J1 : constant Dimensioned_Float := Sn + DC / 2.0;
         pragma Assert (J1 = Plus (Sn, Over (Times (DT, Cr), 2.0)));
         pragma Assert (In_Range (J1));
         J2 : constant Dimensioned_Float := DT * J1;
         pragma Assert (J2 = Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))));
         pragma Assert (In_Range (J2));
         A1 : constant Dimensioned_Float := Sn / 2.0 + DC / 6.0;
         pragma Assert (A1 = Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)));
         pragma Assert (In_Range (A1));
         A2 : constant Dimensioned_Float := DT * A1;
         pragma Assert (A2 = Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))));
         pragma Assert (In_Range (A2));
         A3 : constant Dimensioned_Float := Jr + A2;
         pragma Assert (A3 = Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))));
         pragma Assert (In_Range (A3));
         A4 : constant Dimensioned_Float := DT * A3;
         pragma Assert (A4 = Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))));
         pragma Assert (In_Range (A4));
         V1 : constant Dimensioned_Float := Sn / 6.0 + DC / 24.0;
         pragma Assert (V1 = Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)));
         pragma Assert (In_Range (V1));
         V2 : constant Dimensioned_Float := DT * V1;
         pragma Assert (V2 = Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))));
         pragma Assert (In_Range (V2));
         V3 : constant Dimensioned_Float := Jr / 2.0 + V2;
         pragma Assert (V3 = Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))));
         pragma Assert (In_Range (V3));
         V4 : constant Dimensioned_Float := DT * V3;
         pragma
           Assert
             (V4 = Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))));
         pragma Assert (In_Range (V4));
         V5 : constant Dimensioned_Float := Acc + V4;
         pragma
           Assert
             (V5
              = Plus
                  (Acc,
                   Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))))));
         pragma Assert (In_Range (V5));
         V6 : constant Dimensioned_Float := DT * V5;
         pragma Assert (V6 = Local_Vel_Nest (Acc, Jr, Sn, DT, Cr));
         pragma Assert (In_Range (V6));
      begin
         pragma Assert (Sn + DC = Plus (Sn, Times (DT, Cr)));
         pragma Assert (Jr + J2 = Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))));
         pragma
           Assert
             (Acc + A4
              = Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))));
         pragma Assert (Vel + V6 = Plus (Vel, Local_Vel_Nest (Acc, Jr, Sn, DT, Cr)));
      end Prove;
   begin
      if Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr) then
         Prove;
      end if;
   end Lemma_Advance_Forms;

   procedure Lemma_Distance_Forms (Vel, Acc, Jr, Sn, Dist, DT, Cr : Dimensioned_Float) is
      procedure Prove
      with
        Pre  => Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr) and then In_Range (Dist),
        Post =>
          Dist
          + Dimensioned_Float'Max
              (0.0, DT * (Vel + DT * (Acc / 2.0 + DT * (Jr / 6.0 + DT * (Sn / 24.0 + DT * Cr / 120.0)))))
          = Plus (Dist, Not_Negative (Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr)))
      is
         pragma Assert (Snap_Chain (DT, Cr));
         pragma Assert (In_Range (Sn) and then In_Range (Jr) and then In_Range (Acc) and then In_Range (Vel));

         DC   : constant Dimensioned_Float := DT * Cr;
         pragma Assert (DC = Times (DT, Cr));
         pragma Assert (In_Range (DC));
         D1   : constant Dimensioned_Float := Sn / 24.0 + DC / 120.0;
         pragma Assert (D1 = Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)));
         pragma Assert (In_Range (D1));
         D2   : constant Dimensioned_Float := DT * D1;
         pragma Assert (D2 = Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))));
         pragma Assert (In_Range (D2));
         D3   : constant Dimensioned_Float := Jr / 6.0 + D2;
         pragma Assert (D3 = Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))));
         pragma Assert (In_Range (D3));
         D4   : constant Dimensioned_Float := DT * D3;
         pragma
           Assert
             (D4
              = Times (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))));
         pragma Assert (In_Range (D4));
         D5   : constant Dimensioned_Float := Acc / 2.0 + D4;
         pragma
           Assert
             (D5
              = Plus
                  (Over (Acc, 2.0),
                   Times
                     (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))));
         pragma Assert (In_Range (D5));
         D6   : constant Dimensioned_Float := DT * D5;
         pragma
           Assert
             (D6
              = Times
                  (DT,
                   Plus
                     (Over (Acc, 2.0),
                      Times
                        (DT,
                         Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))));
         pragma Assert (In_Range (D6));
         D7   : constant Dimensioned_Float := Vel + D6;
         pragma
           Assert
             (D7
              = Plus
                  (Vel,
                   Times
                     (DT,
                      Plus
                        (Over (Acc, 2.0),
                         Times
                           (DT,
                            Plus
                              (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))))));
         pragma Assert (In_Range (D7));
         D8   : constant Dimensioned_Float := DT * D7;
         pragma Assert (D8 = Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr));
         pragma Assert (In_Range (D8));
         Kept : constant Dimensioned_Float := Dimensioned_Float'Max (0.0, D8);
         pragma Assert (Kept = Not_Negative (Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr)));
         pragma Assert (In_Range (Kept));
      begin
         pragma Assert (Dist + Kept = Plus (Dist, Not_Negative (Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr))));
      end Prove;
   begin
      if Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr) and then In_Range (Dist) then
         Prove;
      end if;
   end Lemma_Distance_Forms;

   procedure Lemma_Tracked_Same
     (Sn, Jr, Acc, Vel, Dist, Sn_2, Jr_2, Acc_2, Vel_2, Dist_2 : Dimensioned_Float;
      X, M, X_2, M_2                                           : State;
      U, W, U_2, W_2                                           : Real)
   with
     Pre  =>
       Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
       and then R (Sn_2) = R (Sn)
       and then R (Jr_2) = R (Jr)
       and then R (Acc_2) = R (Acc)
       and then R (Vel_2) = R (Vel)
       and then R (Dist_2) = R (Dist)
       and then X = X_2
       and then M = M_2
       and then U = U_2
       and then W = W_2,
     Post => Tracked (Sn_2, Jr_2, Acc_2, Vel_2, Dist_2, X_2, M_2, U_2, W_2)
   is
   begin
      pragma Assert (Close (X_2.Snap, Sn_2, M_2.Snap, U_2, W_2 * Residue_Snap));
      pragma Assert (Close (X_2.Jerk, Jr_2, M_2.Jerk, U_2, W_2 * Residue_Jerk));
      pragma Assert (Close (X_2.Accel, Acc_2, M_2.Accel, U_2, W_2 * Residue_Accel));
      pragma Assert (Close (X_2.Vel, Vel_2, M_2.Vel, U_2, W_2 * Residue_Vel));
      pragma Assert (Close (X_2.Dist, Dist_2, M_2.Dist, U_2, W_2 * Residue_Dist));
   end Lemma_Tracked_Same;
   --  A tracked state is tracked whichever floating-point values denote its reals.

   procedure Lemma_Next_State
     (Sn_2, Jr_2, Acc_2, Vel_2, Dist_2, Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float;
      Exact                                                            : Ramp;
      Stage                                                            : Stage_Index;
      N                                                                : Stage_Count)
   is
      X : constant State := Start_State (Exact, Stage);
      M : constant State := Magnitude_Start (Exact, Stage);
      U : constant Real := State_Slack (N);
      W : constant Real := State_Weight (N);
   begin
      pragma Assert (At_Start (X, M, Exact, Stage));
      pragma Assert (Is_Stage (Exact, Stage, Cr, DT));
      Lemma_Next_Start (X, M, Exact, Stage, Cr, DT);
      pragma Assert (At_Start (Advance (X, R (Cr), R (DT)), Advance (M, abs R (Cr), R (DT)), Exact, Stage + 1));
      pragma Assert (Advance (X, R (Cr), R (DT)) = Start_State (Exact, Stage + 1));
      pragma Assert (Advance (M, abs R (Cr), R (DT)) = Magnitude_Start (Exact, Stage + 1));
      pragma Assert (Advanced_Slack (U) = State_Slack (N + 1));
      pragma Assert (Advanced_Weight (W) = State_Weight (N + 1));
      pragma Assert (Stage_OK (DT, Cr));
      pragma Assert (Offset_OK (DT, Cr));
      pragma Assert (Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W));
      Lemma_Local_Vel_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
      pragma Assert (Vel_Chain (Acc, Jr, Sn, DT, Cr));
      Lemma_Local_Dist_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
      pragma Assert (Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr));
      Lemma_Stage_Distance (Exact, Stage, R (Cr), R (DT));
      declare
         LV   : constant Dimensioned_Float := Local_Vel_Nest (Acc, Jr, Sn, DT, Cr);
         LD   : constant Dimensioned_Float := Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr);
         Kept : constant Dimensioned_Float := Not_Negative (LD);
      begin
         pragma Assert (Local_Vel_Is_Close (LV, DT, Cr, X, M, U, W));
         pragma Assert (Local_Dist_Is_Close (LD, DT, Cr, X, M, U, W));
         Lemma_Not_Negative
           (Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, R (Cr), R (DT)),
            LD,
            Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs R (Cr), R (DT)),
            U + Slack_Local_Dist,
            W * Residue_Local_Dist);
         pragma Assert (Local_Dist_Is_Close (Kept, DT, Cr, X, M, U, W));
         pragma Assert (Can_Advance (U, W));
         pragma Assert (Advance_Is_Tracked (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, Kept, X, M, U, W));
         Lemma_Advance (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, Kept, X, M, U, W);
         pragma Assert (In_Range (Vel) and then In_Range (Dist));
         pragma Assert (Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr));
         Lemma_Same (Sn_2, Plus (Sn, Times (DT, Cr)));
         Lemma_Same (Jr_2, Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))));
         Lemma_Same
           (Acc_2, Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))));
         Lemma_Same (Vel_2, Plus (Vel, LV));
         Lemma_Same (Dist_2, Plus (Dist, Kept));
         Lemma_Tracked_Same
           (Plus (Sn, Times (DT, Cr)),
            Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))),
            Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))),
            Plus (Vel, LV),
            Plus (Dist, Kept),
            Sn_2,
            Jr_2,
            Acc_2,
            Vel_2,
            Dist_2,
            Advance (X, R (Cr), R (DT)),
            Advance (M, abs R (Cr), R (DT)),
            Start_State (Exact, Stage + 1),
            Magnitude_Start (Exact, Stage + 1),
            Advanced_Slack (U),
            Advanced_Weight (W),
            State_Slack (N + 1),
            State_Weight (N + 1));
      end;
   end Lemma_Next_State;

   procedure Lemma_End_Distance
     (F, Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index; N : Stage_Count)
   is
      X  : constant State := Start_State (Exact, Stage);
      M  : constant State := Magnitude_Start (Exact, Stage);
      U  : constant Real := State_Slack (N);
      W  : constant Real := State_Weight (N);
      XL : constant Real := Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, R (Cr), R (DT));
      ML : constant Real := Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs R (Cr), R (DT));
   begin
      Lemma_Stage_Distance (Exact, Stage, R (Cr), R (DT));
      Lemma_Advance_Is_Nested (M, abs R (Cr), R (DT));
      pragma Assert (X.Dist + XL = Start_State (Exact, Stage + 1).Dist);
      pragma Assert (R (Cr) = Stage_Crackle (Exact, Stage) and then R (DT) = Stage_Time (Exact, Stage));
      pragma Assert (Advance (M, abs R (Cr), R (DT)).Dist = M.Dist + ML);
      pragma Assert (Distance_Magnitude (Exact, Stage, R (DT)) = Advance (M, abs R (Cr), R (DT)).Dist);
      pragma Assert (Stage_Magnitude (Exact, Stage) = Distance_Magnitude (Exact, Stage, R (DT)));
      pragma Assert (M.Dist + ML = Stage_Magnitude (Exact, Stage));
      pragma Assert (Stage_OK (DT, Cr));
      pragma Assert (Offset_OK (DT, Cr));
      pragma Assert (Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W));
      Lemma_Local_Dist_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
      pragma Assert (Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr));
      pragma Assert (M.Dist <= Cap_Dist);
      Lemma_In_Range (X.Dist, Dist, M.Dist, Cap_Dist, U, W * Residue_Dist);
      declare
         LD   : constant Dimensioned_Float := Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr);
         Kept : constant Dimensioned_Float := Not_Negative (LD);
      begin
         pragma Assert (Local_Dist_Is_Close (LD, DT, Cr, X, M, U, W));
         Lemma_Not_Negative (XL, LD, ML, U + Slack_Local_Dist, W * Residue_Local_Dist);
         Lemma_Sum
           (X1 => X.Dist,
            X2 => XL,
            F1 => Dist,
            F2 => Kept,
            M1 => M.Dist,
            M2 => ML,
            B1 => Cap_Dist,
            B2 => Bound_Local_Dist,
            U1 => U,
            U2 => U + Slack_Local_Dist,
            A1 => W * Residue_Dist,
            A2 => W * Residue_Local_Dist,
            U  => End_Slack,
            A  => End_Residue);
         Lemma_Same (F, Plus (Dist, Kept));
         pragma Assert (ML <= Bound_Local_Dist);
         pragma Assert (M.Dist + ML <= End_Magnitude_Max);
      end;
   end Lemma_End_Distance;

   ------------------------------------------------------------------------------------------------------------------
   --  A stage of the table
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Coefficients
     (C_1, C_2, C_3, C_4, C_5, Sn, Jr, Acc, Vel, Dist, Cr : Dimensioned_Float;
      Exact                                               : Ramp;
      Stage                                               : Stage_Index;
      N                                                   : Stage_Count)
   is
      X : constant State := Start_State (Exact, Stage);
      M : constant State := Magnitude_Start (Exact, Stage);
      U : constant Real := State_Slack (N);
      W : constant Real := State_Weight (N);
   begin
      Lemma_Weaken (X.Vel, Vel, M.Vel, U, W * Residue_Vel, Table_Slack, Residue_Vel_Term);
      Lemma_Same (C_1, Vel);
      Lemma_Over_2 (X.Accel, Acc, M.Accel, Cap_Accel, U, W * Residue_Accel, Table_Slack, Residue_Accel_Term);
      Lemma_Same (C_2, Acc / 2.0);
      Lemma_Over_6 (X.Jerk, Jr, M.Jerk, Cap_Jerk, U, W * Residue_Jerk, Table_Slack, Residue_Jerk_Term);
      Lemma_Same (C_3, Jr / 6.0);
      Lemma_Over_24 (X.Snap, Sn, M.Snap, Cap_Snap, U, W * Residue_Snap, Table_Slack, Residue_Snap_Term);
      Lemma_Same (C_4, Sn / 24.0);
      Lemma_Exact (Cr, abs R (Cr));
      Lemma_Over_120 (R (Cr), Cr, abs R (Cr), Crackle_Limit, 0.0, 0.0, Table_Slack, Residue_Crackle_Term);
      Lemma_Same (C_5, Cr / 120.0);
      Lemma_Weaken (X.Dist, Dist, M.Dist, U, W * Residue_Dist, Slack_Limit, Weight_Limit * Residue_Dist);
   end Lemma_Coefficients;

   procedure Lemma_Start_Distance (Exact : Ramp; Stage : Boundary_Index)
   with Pre => Is_Rising (Exact), Post => Start_State (Exact, Stage).Dist >= 0.0
   is
   begin
      Lemma_Rising_Gain (Exact);
      Lemma_Start_Distance_Monotone (Exact, 1, Stage);
   end Lemma_Start_Distance;
   --  A ramp which speeds up from rest is never behind where it started.

   procedure Lemma_Closed_Form_Magnitude (Exact : Ramp; Boundary : Boundary_Index)
   with
     Pre  => Is_Rising (Exact) and then Boundary in 4 | 8 | 12,
     Post => Magnitude_Start (Exact, Boundary).Dist = Start_State (Exact, Boundary).Dist
   is
   begin
      Lemma_Checkpoint_Is_Start (Exact, Boundary);
      pragma Assert (Magnitudes (Exact) = Exact);
   end Lemma_Closed_Form_Magnitude;
   --  The distance of a closed form has no cancellation: with a crackle which is not negative, the magnitude of
   --  its terms is the distance itself.

   procedure Lemma_Group_Limit (D : Dimensioned_Float; Exact : Ramp; Boundary : Boundary_Index; Stage : Stage_Index) is
      XB : constant Real := Start_State (Exact, Boundary).Dist;
   begin
      Lemma_Rising_Gain (Exact);
      Lemma_Closed_Form_Magnitude (Exact, Boundary);
      Lemma_Start_Distance (Exact, Boundary);
      pragma Assert (R (D) <= (1.0 + Slack_Checkpoint) * XB + Residue_Dist);
      pragma Assert (R (D) >= (1.0 - Slack_Checkpoint) * XB - Residue_Dist);
      if Boundary <= Stage then
         Lemma_Start_Distance_Monotone (Exact, Boundary, Stage);
         pragma Assert ((1.0 + Limit_Slack) * XB <= (1.0 + Limit_Slack) * Start_State (Exact, Stage).Dist);
      end if;
      if Stage + 1 <= Boundary then
         Lemma_Start_Distance_Monotone (Exact, Stage + 1, Boundary);
         Lemma_Start_Distance (Exact, Stage + 1);
         pragma Assert ((1.0 - Limit_Slack) * XB >= (1.0 - Limit_Slack) * Start_State (Exact, Stage + 1).Dist);
      end if;
   end Lemma_Group_Limit;

   procedure Lemma_Group_Lo_Zero (Lo : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) is
   begin
      Lemma_Same (Lo, 0.0);
      Lemma_Start_Distance (Exact, Stage);
   end Lemma_Group_Lo_Zero;

   procedure Lemma_Group_Later (F, D_1, D_2 : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) is
   begin
      Lemma_Order (D_1, F);
      if D_1 >= D_2 then
         Lemma_Same (F, D_1);
      else
         Lemma_Same (F, D_2);
      end if;
   end Lemma_Group_Later;

   procedure Lemma_Group_Hi_Last (Hi : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) is
      Large : constant Dimensioned_Float := 2#1.0#E509;
   begin
      pragma Assert (R (Large) = Magnitude_Max);
      pragma Assert (End_Magnitude_Max <= Magnitude_Max);
      Lemma_Order (Large, Hi);
   end Lemma_Group_Hi_Last;

   procedure Lemma_Stage_Limits
     (Lo, Hi, Group_Lo, Group_Hi, Dist, End_Dist : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   is
      X_Lo : constant Real := Start_State (Exact, Stage).Dist;
      X_Hi : constant Real := Start_State (Exact, Stage + 1).Dist;
      M_Lo : constant Real := Magnitude_Start (Exact, Stage).Dist;
      M_Hi : constant Real := Stage_Magnitude (Exact, Stage);
   begin
      Lemma_Start_Distance (Exact, Stage);
      --  A value kept between two limits is not above the larger of the value and the lower limit, and not below
      --  the smaller of the value and the upper limit.
      pragma Assert (Lo <= Dist or else Lo <= Group_Lo);
      pragma Assert (Hi >= End_Dist or else Hi >= Group_Hi);
      Lemma_Order (Lo, Dist);
      Lemma_Order (Lo, Group_Lo);
      Lemma_Order (End_Dist, Hi);
      Lemma_Order (Group_Hi, Hi);
      pragma Assert (X_Lo <= M_Lo);
      pragma Assert (X_Hi <= M_Hi);
      pragma Assert (R (Dist) <= X_Lo + Limit_Slack * M_Lo + Limit_Residue);
      pragma Assert ((1.0 + Limit_Slack) * X_Lo + Limit_Residue <= X_Lo + Limit_Slack * M_Lo + Limit_Residue);
      pragma Assert (R (End_Dist) >= X_Hi - Limit_Slack * M_Hi - Limit_Residue);
      pragma Assert ((1.0 - Limit_Slack) * X_Hi - Limit_Residue >= X_Hi - Limit_Slack * M_Hi - Limit_Residue);
   end Lemma_Stage_Limits;

   ------------------------------------------------------------------------------------------------------------------
   --  The distance at a time into a stage
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Product_Order (A, B, C, D : Real)
   with Pre => A >= 0.0 and then A <= B and then C >= 0.0 and then C <= D, Post => A * C <= B * D
   is
   begin
      pragma Assert (A * C <= B * C);
      pragma Assert (B * C <= B * D);
   end Lemma_Product_Order;

   procedure Lemma_Abs_Scaled (E, X : Real) with Pre => X >= 0.0, Post => abs (E * X) = abs E * X is
   begin
      null;
   end Lemma_Abs_Scaled;

   procedure Lemma_Horner_Step (E_Up, X, DC, T, N_Up, P_Up, MC, RC : Real)
   with
     Pre  => X >= 0.0 and then abs E_Up <= T * N_Up + P_Up and then abs DC <= T * MC + RC,
     Post => abs (E_Up * X + DC) <= T * (N_Up * X + MC) + (P_Up * X + RC)
   is
   begin
      Lemma_Abs_Scaled (E_Up, X);
      Lemma_Product_Order (abs E_Up, T * N_Up + P_Up, X, X);
      pragma Assert ((T * N_Up + P_Up) * X = T * (N_Up * X) + P_Up * X);
   end Lemma_Horner_Step;
   --  One level of the Horner scheme, for two sets of coefficients which are close.

   procedure Lemma_Horner_Close
     (C_1, C_2, C_3, C_4, C_5, D_1, D_2, D_3, D_4, D_5, M_1, M_2, M_3, M_4, M_5, R_1, R_2, R_3, R_4, R_5, X, T : Real)
   with
     Pre  =>
       X >= 0.0
       and then abs (C_1 - D_1) <= T * M_1 + R_1
       and then abs (C_2 - D_2) <= T * M_2 + R_2
       and then abs (C_3 - D_3) <= T * M_3 + R_3
       and then abs (C_4 - D_4) <= T * M_4 + R_4
       and then abs (C_5 - D_5) <= T * M_5 + R_5,
     Post =>
       abs (Polynomial (C_1, C_2, C_3, C_4, C_5, X) - Polynomial (D_1, D_2, D_3, D_4, D_5, X))
       <= T * Polynomial (M_1, M_2, M_3, M_4, M_5, X) + Polynomial (R_1, R_2, R_3, R_4, R_5, X)
   is
      E_5 : constant Real := C_5 - D_5;
      E_4 : constant Real := E_5 * X + (C_4 - D_4);
      E_3 : constant Real := E_4 * X + (C_3 - D_3);
      E_2 : constant Real := E_3 * X + (C_2 - D_2);
      E_1 : constant Real := E_2 * X + (C_1 - D_1);
      N_5 : constant Real := M_5;
      N_4 : constant Real := N_5 * X + M_4;
      N_3 : constant Real := N_4 * X + M_3;
      N_2 : constant Real := N_3 * X + M_2;
      N_1 : constant Real := N_2 * X + M_1;
      P_5 : constant Real := R_5;
      P_4 : constant Real := P_5 * X + R_4;
      P_3 : constant Real := P_4 * X + R_3;
      P_2 : constant Real := P_3 * X + R_2;
      P_1 : constant Real := P_2 * X + R_1;
   begin
      Lemma_Horner_Step (E_5, X, C_4 - D_4, T, N_5, P_5, M_4, R_4);
      Lemma_Horner_Step (E_4, X, C_3 - D_3, T, N_4, P_4, M_3, R_3);
      Lemma_Horner_Step (E_3, X, C_2 - D_2, T, N_3, P_3, M_2, R_2);
      Lemma_Horner_Step (E_2, X, C_1 - D_1, T, N_2, P_2, M_1, R_1);
      Lemma_Horner_Step (E_1, X, 0.0, T, N_1, P_1, 0.0, 0.0);
      pragma Assert (E_4 = (C_5 * X + C_4) - (D_5 * X + D_4));
      pragma Assert (E_3 = ((C_5 * X + C_4) * X + C_3) - ((D_5 * X + D_4) * X + D_3));
      pragma Assert (E_2 = (((C_5 * X + C_4) * X + C_3) * X + C_2) - (((D_5 * X + D_4) * X + D_3) * X + D_2));
      pragma
        Assert
          (E_1
           = ((((C_5 * X + C_4) * X + C_3) * X + C_2) * X + C_1)
             - ((((D_5 * X + D_4) * X + D_3) * X + D_2) * X + D_1));
      pragma Assert (E_1 * X = Polynomial (C_1, C_2, C_3, C_4, C_5, X) - Polynomial (D_1, D_2, D_3, D_4, D_5, X));
      pragma Assert (N_1 * X = Polynomial (M_1, M_2, M_3, M_4, M_5, X));
      pragma Assert (P_1 * X = Polynomial (R_1, R_2, R_3, R_4, R_5, X));
   end Lemma_Horner_Close;
   --  Two polynomials whose coefficients are close are close.

   procedure Lemma_Horner_Monotone (M_1, M_2, M_3, M_4, M_5, X, Y : Real)
   with
     Pre  =>
       X >= 0.0
       and then X <= Y
       and then M_1 >= 0.0
       and then M_2 >= 0.0
       and then M_3 >= 0.0
       and then M_4 >= 0.0
       and then M_5 >= 0.0,
     Post =>
       Polynomial (M_1, M_2, M_3, M_4, M_5, X) <= Polynomial (M_1, M_2, M_3, M_4, M_5, Y)
       and then Polynomial (M_1, M_2, M_3, M_4, M_5, X) >= 0.0
   is
      NX_4 : constant Real := M_5 * X + M_4;
      NY_4 : constant Real := M_5 * Y + M_4;
      NX_3 : constant Real := NX_4 * X + M_3;
      NY_3 : constant Real := NY_4 * Y + M_3;
      NX_2 : constant Real := NX_3 * X + M_2;
      NY_2 : constant Real := NY_3 * Y + M_2;
      NX_1 : constant Real := NX_2 * X + M_1;
      NY_1 : constant Real := NY_2 * Y + M_1;
   begin
      Lemma_Product_Order (M_5, M_5, X, Y);
      Lemma_Product_Order (0.0, M_5, 0.0, X);
      Lemma_Product_Order (NX_4, NY_4, X, Y);
      Lemma_Product_Order (0.0, NX_4, 0.0, X);
      Lemma_Product_Order (NX_3, NY_3, X, Y);
      Lemma_Product_Order (0.0, NX_3, 0.0, X);
      Lemma_Product_Order (NX_2, NY_2, X, Y);
      Lemma_Product_Order (0.0, NX_2, 0.0, X);
      Lemma_Product_Order (NX_1, NY_1, X, Y);
      Lemma_Product_Order (0.0, NX_1, 0.0, X);
      pragma Assert (NX_1 * X = Polynomial (M_1, M_2, M_3, M_4, M_5, X));
      pragma Assert (NY_1 * Y = Polynomial (M_1, M_2, M_3, M_4, M_5, Y));
   end Lemma_Horner_Monotone;
   --  A polynomial whose coefficients are not negative does not decrease.

   procedure Lemma_Local_Polynomial (V, A, J, S, C, X : Real)
   with Post => Polynomial (V, A / 2.0, J / 6.0, S / 24.0, C / 120.0, X) = Local_Dist (V, A, J, S, C, X)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Dist);
   begin
      null;
   end Lemma_Local_Polynomial;
   --  The polynomial of a stage is what the stage adds to the distance.

   Polynomial_Residue : constant := 2.0**(-637);
   --  What the absolute parts of the bounds of the coefficients come to in the polynomial, for a time into a stage.

   procedure Lemma_Polynomial_Residue (X : Real)
   with
     Pre  => X >= 0.0 and then X <= Time_Limit,
     Post =>
       Polynomial (Residue_Vel_Term, Residue_Accel_Term, Residue_Jerk_Term, Residue_Snap_Term, Residue_Crackle_Term, X)
       <= Polynomial_Residue
       and then
         Polynomial
           (Residue_Vel_Term, Residue_Accel_Term, Residue_Jerk_Term, Residue_Snap_Term, Residue_Crackle_Term, X)
         >= 0.0
   is
   begin
      Lemma_Horner_Monotone
        (Residue_Vel_Term,
         Residue_Accel_Term,
         Residue_Jerk_Term,
         Residue_Snap_Term,
         Residue_Crackle_Term,
         X,
         Time_Limit);
   end Lemma_Polynomial_Residue;

   procedure Lemma_Coefficients_Are_Small
     (C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   with
     Pre  =>
       Coefficients_Are_Close (C_1, C_2, C_3, C_4, C_5, Exact, Stage) and then Magnitudes_Are_Bounded (Exact, Stage),
     Post => Coefficients_Are_Small (C_1, C_2, C_3, C_4, C_5)
   is
      M : constant State := Magnitude_Start (Exact, Stage);
   begin
      pragma Assert (abs R (C_1) <= M.Vel + Table_Slack * M.Vel + Residue_Vel_Term);
      pragma Assert (abs R (C_2) <= M.Accel / 2.0 + Table_Slack * (M.Accel / 2.0) + Residue_Accel_Term);
      pragma Assert (abs R (C_3) <= M.Jerk / 6.0 + Table_Slack * (M.Jerk / 6.0) + Residue_Jerk_Term);
      pragma Assert (abs R (C_4) <= M.Snap / 24.0 + Table_Slack * (M.Snap / 24.0) + Residue_Snap_Term);
      pragma
        Assert
          (abs R (C_5)
           <= abs Stage_Crackle (Exact, Stage) / 120.0
              + Table_Slack * (abs Stage_Crackle (Exact, Stage) / 120.0)
              + Residue_Crackle_Term);
   end Lemma_Coefficients_Are_Small;
   --  The coefficients of a stage of the table are within the limits of the compensated scheme.

   procedure Lemma_Local_Gain
     (Local, X, C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index; XL, ML, MT : Real)
   with
     Pre  =>
       Coefficients_Are_Close (C_1, C_2, C_3, C_4, C_5, Exact, Stage)
       and then Magnitudes_Are_Bounded (Exact, Stage)
       and then X >= 0.0
       and then R (X) <= Stage_Time (Exact, Stage)
       and then Stage_Time (Exact, Stage) <= Time_Limit
       and then Is_Accurate (Local, C_1, C_2, C_3, C_4, C_5, X)
       and then
         XL
         = Local_Dist
             (Start_State (Exact, Stage).Vel,
              Start_State (Exact, Stage).Accel,
              Start_State (Exact, Stage).Jerk,
              Start_State (Exact, Stage).Snap,
              Stage_Crackle (Exact, Stage),
              R (X))
       and then
         ML
         = Local_Dist
             (Magnitude_Start (Exact, Stage).Vel,
              Magnitude_Start (Exact, Stage).Accel,
              Magnitude_Start (Exact, Stage).Jerk,
              Magnitude_Start (Exact, Stage).Snap,
              abs Stage_Crackle (Exact, Stage),
              R (X))
       and then
         MT
         = Local_Dist
             (Magnitude_Start (Exact, Stage).Vel,
              Magnitude_Start (Exact, Stage).Accel,
              Magnitude_Start (Exact, Stage).Jerk,
              Magnitude_Start (Exact, Stage).Snap,
              abs Stage_Crackle (Exact, Stage),
              Stage_Time (Exact, Stage)),
     Post =>
       abs (R (Local) - XL) <= (Table_Slack + 1.001 * Compensated_Slack) * ML + 2.0 * Compensated_Residue
       and then abs XL <= ML
       and then ML <= MT
       and then ML >= 0.0
   is
      S  : constant State := Start_State (Exact, Stage);
      M  : constant State := Magnitude_Start (Exact, Stage);
      CR : constant Real := Stage_Crackle (Exact, Stage);
      T  : constant Real := R (X);
      PR : constant Real :=
        Polynomial
          (Residue_Vel_Term, Residue_Accel_Term, Residue_Jerk_Term, Residue_Snap_Term, Residue_Crackle_Term, T);
      PM : constant Real := Polynomial (M.Vel, M.Accel / 2.0, M.Jerk / 6.0, M.Snap / 24.0, abs CR / 120.0, T);
      PC : constant Real := Polynomial (R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), T);
      PA : constant Real := Polynomial (abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), T);
   begin
      Lemma_Nonnegative (X);
      Lemma_Coefficients_Are_Small (C_1, C_2, C_3, C_4, C_5, Exact, Stage);
      pragma Assert (Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X));
      pragma Assert (abs (R (Local) - PC) <= Compensated_Slack * PA + Compensated_Residue);
      Lemma_Polynomial_Residue (T);
      Lemma_Local_Polynomial (S.Vel, S.Accel, S.Jerk, S.Snap, CR, T);
      Lemma_Local_Polynomial (M.Vel, M.Accel, M.Jerk, M.Snap, abs CR, T);
      Lemma_Local_Polynomial (M.Vel, M.Accel, M.Jerk, M.Snap, abs CR, Stage_Time (Exact, Stage));
      pragma Assert (PM = ML);

      --  The polynomial with the coefficients of the table against that of the exact ramp.
      Lemma_Horner_Close
        (R (C_1),
         R (C_2),
         R (C_3),
         R (C_4),
         R (C_5),
         S.Vel,
         S.Accel / 2.0,
         S.Jerk / 6.0,
         S.Snap / 24.0,
         CR / 120.0,
         M.Vel,
         M.Accel / 2.0,
         M.Jerk / 6.0,
         M.Snap / 24.0,
         abs CR / 120.0,
         Residue_Vel_Term,
         Residue_Accel_Term,
         Residue_Jerk_Term,
         Residue_Snap_Term,
         Residue_Crackle_Term,
         T,
         Table_Slack);
      pragma Assert (abs (PC - XL) <= Table_Slack * ML + PR);

      --  The magnitude of its terms against that of the exact ramp.
      Lemma_Horner_Close
        (abs R (C_1),
         abs R (C_2),
         abs R (C_3),
         abs R (C_4),
         abs R (C_5),
         0.0,
         0.0,
         0.0,
         0.0,
         0.0,
         M.Vel,
         M.Accel / 2.0,
         M.Jerk / 6.0,
         M.Snap / 24.0,
         abs CR / 120.0,
         Residue_Vel_Term,
         Residue_Accel_Term,
         Residue_Jerk_Term,
         Residue_Snap_Term,
         Residue_Crackle_Term,
         T,
         1.0 + Table_Slack);
      pragma Assert (Polynomial (0.0, 0.0, 0.0, 0.0, 0.0, T) = 0.0);
      pragma Assert (PA <= (1.0 + Table_Slack) * ML + PR);

      --  The polynomial of the exact ramp against the magnitude of its terms.
      Lemma_Horner_Close
        (S.Vel,
         S.Accel / 2.0,
         S.Jerk / 6.0,
         S.Snap / 24.0,
         CR / 120.0,
         0.0,
         0.0,
         0.0,
         0.0,
         0.0,
         M.Vel,
         M.Accel / 2.0,
         M.Jerk / 6.0,
         M.Snap / 24.0,
         abs CR / 120.0,
         0.0,
         0.0,
         0.0,
         0.0,
         0.0,
         T,
         1.0);
      pragma Assert (abs XL <= ML);
      Lemma_Horner_Monotone
        (M.Vel, M.Accel / 2.0, M.Jerk / 6.0, M.Snap / 24.0, abs CR / 120.0, T, Stage_Time (Exact, Stage));
   end Lemma_Local_Gain;
   --  The compensated polynomial of a stage of the table is what the stage of the exact ramp adds to the
   --  distance.

   procedure Lemma_Stage_Gain
     (Gain, Sum, Local, X, C_1, C_2, C_3, C_4, C_5, Dist, Lo, Hi, Len : Dimensioned_Float;
      Exact                                                           : Ramp;
      Stage                                                           : Stage_Index)
   is
      S  : constant State := Start_State (Exact, Stage);
      M  : constant State := Magnitude_Start (Exact, Stage);
      CR : constant Real := Stage_Crackle (Exact, Stage);
      T  : constant Real := R (X);
      XL : constant Real := Local_Dist (S.Vel, S.Accel, S.Jerk, S.Snap, CR, T);
      ML : constant Real := Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs CR, T);
      MT : constant Real := Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs CR, Stage_Time (Exact, Stage));
      G  : constant Real := State_In (Exact, Stage, T).Dist;
      N  : constant Real := Stage_Magnitude (Exact, Stage);
      E  : constant Real := (Table_Slack + 1.001 * Compensated_Slack + 4.0 * Epsilon) * N + 4.0 * Compensated_Residue;
   begin
      Lemma_Nonnegative (X);
      Lemma_Order (X, Len);
      pragma Assert (In_Stage (Exact, Stage, T));
      Lemma_Local_Gain (Local, X, C_1, C_2, C_3, C_4, C_5, Exact, Stage, XL, ML, MT);
      Lemma_Advance_Is_Nested (S, CR, T);
      Lemma_Advance_Is_Nested (M, abs CR, Stage_Time (Exact, Stage));
      pragma Assert (G = S.Dist + XL);
      pragma Assert (N = M.Dist + MT);

      --  The sum.
      pragma Assert (Is_Wide (Dist) and then Is_Wide (Local));
      Lemma_Rounds_Sum (Dist, Local);
      Lemma_Same (Sum, Dist + Local);
      pragma Assert (abs (R (Dist) - S.Dist) <= Slack_Limit * M.Dist + Weight_Limit * Residue_Dist);
      pragma Assert (abs S.Dist <= M.Dist);
      pragma Assert (abs (R (Dist) + R (Local)) <= 1.01 * (M.Dist + ML) + 3.0 * Compensated_Residue);
      pragma Assert (abs (R (Sum) - G) <= E);

      --  The distance of the exact ramp is between its values at the two ends of the stage.
      Lemma_Rising_Gain (Exact);
      Lemma_Distance_Monotone (Exact, Stage, 0.0, T);
      Lemma_Distance_Monotone (Exact, Stage, T, Stage_Time (Exact, Stage));
      pragma Assert (State_In (Exact, Stage, 0.0) = S);
      pragma Assert (State_In (Exact, Stage, Stage_Time (Exact, Stage)) = Start_State (Exact, Stage + 1));
      pragma Assert (S.Dist <= G and then G <= Start_State (Exact, Stage + 1).Dist);
      pragma Assert (M.Dist <= N);
      Lemma_Start_Distance (Exact, Stage);
      pragma Assert (G >= 0.0 and then G <= N);

      --  The limits.
      Lemma_Order (Sum, Lo);
      Lemma_Order (Lo, Sum);
      Lemma_Order (Sum, Hi);
      Lemma_Order (Hi, Sum);
      Lemma_Order (Lo, Hi);
      Lemma_Order (Hi, Lo);
      if Sum >= Lo then
         if Sum <= Hi then
            Lemma_Same (Gain, Sum);
         else
            Lemma_Same (Gain, Hi);
         end if;
      elsif Lo <= Hi then
         Lemma_Same (Gain, Lo);
      else
         Lemma_Same (Gain, Hi);
      end if;
      pragma Assert (R (Lo) <= G + Limit_Slack * N + Limit_Residue);
      pragma Assert (R (Hi) >= G - Limit_Slack * N - Limit_Residue);
      pragma Assert (abs (R (Gain) - G) <= Gain_Slack * N + Gain_Residue);
   end Lemma_Stage_Gain;

   ------------------------------------------------------------------------------------------------------------------
   --  The distance of a ramp at a time
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Travel (V, T : Dimensioned_Float)
   with
     Pre  => T >= 0.0 and then In_Range (V) and then In_Range (T),
     Post => Rounds (R (V * T), R (V) * R (T)) and then abs (R (V) * R (T)) = abs R (V) * R (T) and then R (T) >= 0.0
   is
   begin
      Lemma_Nonnegative (T);
      Lemma_Rounds_Product (V, T);
      Lemma_Abs_Scaled (R (V), R (T));
   end Lemma_Travel;
   --  Travel at a speed for a time, as rounded.

   procedure Lemma_Forward_Distance (F, V, T, Gain : Dimensioned_Float; G, N : Real; Up : Boolean) is
      VT : constant Real := R (V) * R (T);
   begin
      Lemma_Travel (V, T);
      if Up then
         Lemma_Rounds_Sum (V * T, Gain);
         Lemma_Same (F, V * T + Gain);
         pragma Assert (abs (R (V * T) + R (Gain)) <= 1.01 * (abs VT + N) + 2.0 * Gain_Residue);
         pragma
           Assert
             (abs (R (F) - (VT + G))
              <= 3.0 * Epsilon * abs VT + (Gain_Slack + 2.0 * Epsilon) * N + 2.0 * Gain_Residue);
      else
         Lemma_Rounds_Difference (V * T, Gain);
         Lemma_Same (F, V * T - Gain);
         pragma Assert (abs (R (V * T) - R (Gain)) <= 1.01 * (abs VT + N) + 2.0 * Gain_Residue);
         pragma
           Assert
             (abs (R (F) - (VT - G))
              <= 3.0 * Epsilon * abs VT + (Gain_Slack + 2.0 * Epsilon) * N + 2.0 * Gain_Residue);
      end if;
   end Lemma_Forward_Distance;

   procedure Lemma_Backward_Distance (F, Whole, V, T, Gain : Dimensioned_Float; W, G, N : Real) is
      VT : constant Real := R (V) * R (T);
      S  : constant Dimensioned_Float := V * T + Gain;
      D  : constant Dimensioned_Float := Whole - S;
      XD : constant Real := W - (VT + G);
   begin
      Lemma_Nonnegative (V);
      Lemma_Travel (V, T);
      Lemma_Rounds_Sum (V * T, Gain);
      Lemma_Rounds_Difference (Whole, S);
      pragma Assert (VT >= 0.0);
      pragma Assert (abs (R (V * T) + R (Gain)) <= 1.01 * (VT + N) + 2.0 * Gain_Residue);
      pragma
        Assert (abs (R (S) - (VT + G)) <= 3.0 * Epsilon * VT + (Gain_Slack + 2.0 * Epsilon) * N + 2.0 * Gain_Residue);
      pragma Assert (abs (R (Whole) - R (S)) <= 1.01 * (W + VT + N) + 4.0 * Gain_Residue);
      pragma
        Assert
          (abs (R (D) - XD)
           <= (Whole_Slack + 2.0 * Epsilon) * W + 5.0 * Epsilon * VT + (Gain_Slack + 4.0 * Epsilon) * N
              + 3.0 * Gain_Residue);
      Lemma_Same (F, Dimensioned_Float'Max (0.0, D));
      if D >= 0.0 then
         Lemma_Nonnegative (D);
         Lemma_Same (Dimensioned_Float'Max (0.0, D), D);
      else
         Lemma_Order (D, 0.0);
         Lemma_Same (Dimensioned_Float'Max (0.0, D), 0.0);
      end if;
      pragma Assert (abs (R (F) - Not_Below_Zero (XD)) <= abs (R (D) - XD));
   end Lemma_Backward_Distance;

   ------------------------------------------------------------------------------------------------------------------
   --  The limits of the inputs
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Small_Speed (V, Start : Dimensioned_Float) is
   begin
      Lemma_Bounded (V, Speed_Max);
      pragma Assert (R (Speed_Max) = Speed_Limit);
   end Lemma_Small_Speed;

   procedure Lemma_Rising_Travel (Exact : Ramp) is
      Snap_Peak : constant Real := Exact.C * Exact.T1;
      Jerk_Peak : constant Real := Snap_Peak * (Exact.T1 + Exact.T2);
      Acc_Peak  : constant Real := Jerk_Peak * (2.0 * Exact.T1 + Exact.T2 + Exact.T3);
   begin
      Lemma_Nonnegative_Product (Exact.C, Exact.T1);
      Lemma_Nonnegative_Product (Snap_Peak, Exact.T1 + Exact.T2);
      Lemma_Nonnegative_Product (Jerk_Peak, 2.0 * Exact.T1 + Exact.T2 + Exact.T3);
      Lemma_Nonnegative_Product (Acc_Peak, 4.0 * Exact.T1 + 2.0 * Exact.T2 + Exact.T3 + Exact.T4);
      Lemma_Nonnegative_Product (Exact.Vs + Velocity_Gain (Exact) / 2.0, Total_Time (Exact));
   end Lemma_Rising_Travel;

end Prunt.Motion_Planner.Trajectory.Evaluation.Stages;
