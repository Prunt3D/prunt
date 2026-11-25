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

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

--  What the table of a prepared ramp is in exact arithmetic, for specification and proof only.
--
--  Trajectory.Profiles forms the state of a ramp from rest at the start of each of its fifteen stages: from
--  nothing, or from one of the three closed forms, through at most three complete stages. This unit says of those
--  floating-point values, as bare numbers, that they are the state of the exact ramp to within rounding, and
--  Profiles shows it of the values which its functions return. The predicates on the values of a closed form are
--  the conclusions of the lemmas of Evaluation.Checkpoints.

with Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints;
use Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints;
with Prunt.Motion_Planner.Trajectory.Evaluation.Compensated;
use Prunt.Motion_Planner.Trajectory.Evaluation.Compensated;

package Prunt.Motion_Planner.Trajectory.Evaluation.Stages
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   ------------------------------------------------------------------------------------------------------------------
   --  The closed forms
   --
   --  Each predicate says that F is one value of a closed form, as rounded, for a crackle and phase times within
   --  the limits of Evaluation. Outside those limits it says nothing.
   ------------------------------------------------------------------------------------------------------------------

   function C4_Jerk_Is_Close (F, Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Close (X_C4_Jerk (R (Cm), R (T1), R (T2)), F, M_C4_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C4_Jerk)
         and then M_C4_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C4_Jerk);

   function C4_Accel_Is_Close (F, Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Close (X_C4_Accel (R (Cm), R (T1), R (T2)), F, M_C4_Accel (abs R (Cm), R (T1), R (T2)), Steps_7, A_C4_Accel)
         and then M_C4_Accel (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel);

   function C4_Vel_Is_Close (F, Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Close (X_C4_Vel (R (Cm), R (T1), R (T2)), F, M_C4_Vel (abs R (Cm), R (T1), R (T2)), Steps_9, A_C4_Vel)
         and then M_C4_Vel (abs R (Cm), R (T1), R (T2)) <= B_C4_Vel);

   function C4_Dist_Is_Close (F, Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Close (X_C4_Dist (R (Cm), R (T1), R (T2)), F, M_C4_Dist (abs R (Cm), R (T1), R (T2)), Steps_12, A_C4_Dist)
         and then M_C4_Dist (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist);

   function C8_Accel_Is_Close (F, Cm, T1, T2, T3 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
       then
         Close
           (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
            F,
            M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
            Steps_7,
            A_C8_Accel)
         and then M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Accel);

   function C8_Vel_Is_Close (F, Cm, T1, T2, T3 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
       then
         Close
           (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
            F,
            M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
            Steps_12,
            A_C8_Vel)
         and then M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel);

   function C8_Dist_Is_Close (F, Cm, T1, T2, T3 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
       then
         Close
           (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
            F,
            M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
            Steps_16,
            A_C8_Dist)
         and then M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Dist);

   function C12_Jerk_Is_Close (F, Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Close (X_C12_Jerk (R (Cm), R (T1), R (T2)), F, M_C12_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C12_Jerk)
         and then M_C12_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C12_Jerk);

   function C12_Accel_Is_Close (F, Cm, T1, T2, T3 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
       then
         Close
           (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
            F,
            M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
            Steps_8,
            A_C12_Accel)
         and then M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C12_Accel);

   function C12_Vel_Is_Close (F, Cm, T1, T2, T3, T4 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max
         and then Is_Phase_Time (T1)
         and then Is_Phase_Time (T2)
         and then Is_Phase_Time (T3)
         and then Is_Phase_Time (T4)
       then
         Close
           (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
            F,
            M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
            Steps_15,
            A_C12_Vel)
         and then M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel);

   function C12_Dist_Is_Close (F, Cm, T1, T2, T3, T4 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max
         and then Is_Phase_Time (T1)
         and then Is_Phase_Time (T2)
         and then Is_Phase_Time (T3)
         and then Is_Phase_Time (T4)
       then
         Close
           (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
            F,
            M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
            Steps_26,
            A_C12_Dist)
         and then M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist);

   function Near (X, F, M, U, A : Real) return Boolean
   is (abs (F - X) <= U * M + A and then abs X <= M);
   --  Rounding.Close, of the real F which a floating-point value denotes.

   function C4_State_Is_Close (Jr, Acc, Vel : Real; Cm, T1, T2 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
       then
         Near (X_C4_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C4_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C4_Jerk)
         and then M_C4_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C4_Jerk
         and then
           Near
             (X_C4_Accel (R (Cm), R (T1), R (T2)), Acc, M_C4_Accel (abs R (Cm), R (T1), R (T2)), Steps_7, A_C4_Accel)
         and then M_C4_Accel (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel
         and then
           Near (X_C4_Vel (R (Cm), R (T1), R (T2)), Vel, M_C4_Vel (abs R (Cm), R (T1), R (T2)), Steps_9, A_C4_Vel)
         and then M_C4_Vel (abs R (Cm), R (T1), R (T2)) <= B_C4_Vel);

   function C8_State_Is_Close (Acc, Vel : Real; Cm, T1, T2, T3 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
       then
         Near
           (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
            Acc,
            M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
            Steps_7,
            A_C8_Accel)
         and then M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Accel
         and then
           Near
             (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
              Vel,
              M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_12,
              A_C8_Vel)
         and then M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel);

   function C12_State_Is_Close (Jr, Acc, Vel : Real; Cm, T1, T2, T3, T4 : Dimensioned_Float) return Boolean
   is (if abs Cm <= Crackle_Max
         and then Is_Phase_Time (T1)
         and then Is_Phase_Time (T2)
         and then Is_Phase_Time (T3)
         and then Is_Phase_Time (T4)
       then
         Near (X_C12_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C12_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C12_Jerk)
         and then M_C12_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C12_Jerk
         and then
           Near
             (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
              Acc,
              M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
              Steps_8,
              A_C12_Accel)
         and then M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C12_Accel
         and then
           Near
             (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Vel,
              M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
              Steps_15,
              A_C12_Vel)
         and then M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel);
   --  The same of the derivatives of a closed form together, stated of the reals which they denote: a copy of a
   --  floating-point value denotes the same real, so that what is known of a value is known of its copy.

   procedure Lemma_C4_State (Jr, Acc, Vel, Cm, T1, T2 : Dimensioned_Float)
   with
     Pre  =>
       C4_Jerk_Is_Close (Jr, Cm, T1, T2)
       and then C4_Accel_Is_Close (Acc, Cm, T1, T2)
       and then C4_Vel_Is_Close (Vel, Cm, T1, T2),
     Post => C4_State_Is_Close (R (Jr), R (Acc), R (Vel), Cm, T1, T2);

   procedure Lemma_C8_State (Acc, Vel, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Pre  => C8_Accel_Is_Close (Acc, Cm, T1, T2, T3) and then C8_Vel_Is_Close (Vel, Cm, T1, T2, T3),
     Post => C8_State_Is_Close (R (Acc), R (Vel), Cm, T1, T2, T3);

   procedure Lemma_C12_State (Jr, Acc, Vel, Cm, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Pre  =>
       C12_Jerk_Is_Close (Jr, Cm, T1, T2)
       and then C12_Accel_Is_Close (Acc, Cm, T1, T2, T3)
       and then C12_Vel_Is_Close (Vel, Cm, T1, T2, T3, T4),
     Post => C12_State_Is_Close (R (Jr), R (Acc), R (Vel), Cm, T1, T2, T3, T4);

   subtype C12_Part is Positive range 1 .. 19;

   function C12_Part_Is_Close (K : C12_Part; F, T1, T2, T3, T4 : Dimensioned_Float) return Boolean
   is (if Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3) and then Is_Phase_Time (T4)
       then
         (case K is
            when 1  =>
              Close (X_C12_Dist_L_R_1 (R (T1)), F, M_C12_Dist_L_R_1 (R (T1)), Steps_3, A_C12_Dist_L_R_1)
              and then M_C12_Dist_L_R_1 (R (T1)) <= B_C12_Dist_L_R_1,
            when 2  =>
              Close
                (X_C12_Dist_L_R_2 (R (T1), R (T2)), F, M_C12_Dist_L_R_2 (R (T1), R (T2)), Steps_4, A_C12_Dist_L_R_2)
              and then M_C12_Dist_L_R_2 (R (T1), R (T2)) <= B_C12_Dist_L_R_2,
            when 3  =>
              Close
                (X_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                 F,
                 M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                 Steps_5,
                 A_C12_Dist_L_R_3)
              and then M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C12_Dist_L_R_3,
            when 4  =>
              Close
                (X_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_6,
                 A_C12_Dist_L_R_4)
              and then M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_4,
            when 5  =>
              Close
                (X_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_7,
                 A_C12_Dist_L_R_5)
              and then M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_5,
            when 6  =>
              Close
                (X_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_8,
                 A_C12_Dist_L_R_6)
              and then M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_6,
            when 7  =>
              Close
                (X_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_9,
                 A_C12_Dist_L_R_7)
              and then M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_7,
            when 8  =>
              Close
                (X_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_10,
                 A_C12_Dist_L_R_8)
              and then M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_8,
            when 9  =>
              Close
                (X_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_11,
                 A_C12_Dist_L_R_9)
              and then M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_9,
            when 10 =>
              Close
                (X_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_12,
                 A_C12_Dist_L_R_10)
              and then M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_10,
            when 11 =>
              Close
                (X_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_13,
                 A_C12_Dist_L_R_11)
              and then M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_11,
            when 12 =>
              Close
                (X_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_14,
                 A_C12_Dist_L_R_12)
              and then M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_12,
            when 13 =>
              Close
                (X_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_15,
                 A_C12_Dist_L_R_13)
              and then M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_13,
            when 14 =>
              Close
                (X_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_16,
                 A_C12_Dist_L_R_14)
              and then M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_14,
            when 15 =>
              Close
                (X_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_17,
                 A_C12_Dist_L_R_15)
              and then M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_15,
            when 16 =>
              Close
                (X_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_18,
                 A_C12_Dist_L_R_16)
              and then M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_16,
            when 17 =>
              Close
                (X_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_19,
                 A_C12_Dist_L_R_17)
              and then M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_17,
            when 18 =>
              Close
                (X_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_20,
                 A_C12_Dist_L_R_18)
              and then M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_18,
            when 19 =>
              Close
                (X_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_21,
                 A_C12_Dist_L_R_19)
              and then M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_19));
   --  F is the sum of the first K terms of the sum of the distance at the start of stage 12, as rounded.

   subtype C12_Vel_Part is Positive range 1 .. 5;

   function C12_Vel_Part_Is_Close (K : C12_Vel_Part; F, T1, T2, T3, T4 : Dimensioned_Float) return Boolean
   is (if Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3) and then Is_Phase_Time (T4)
       then
         (case K is
            when 1 =>
              Close (X_C12_Vel_L_R_1 (R (T1), R (T2)), F, M_C12_Vel_L_R_1 (R (T1), R (T2)), Steps_3, A_C12_Vel_L_R_1)
              and then M_C12_Vel_L_R_1 (R (T1), R (T2)) <= B_C12_Vel_L_R_1,
            when 2 =>
              Close
                (X_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_5,
                 A_C12_Vel_L_R_2)
              and then M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_2,
            when 3 =>
              Close
                (X_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_7,
                 A_C12_Vel_L_R_3)
              and then M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_3,
            when 4 =>
              Close
                (X_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_9,
                 A_C12_Vel_L_R_4)
              and then M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_4,
            when 5 =>
              Close
                (X_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                 F,
                 M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                 Steps_10,
                 A_C12_Vel_L_R_5)
              and then M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_5));
   --  F is the sum of the terms which the first K lemmas of the sum of the velocity at the start of stage 12
   --  cover, as rounded.

   procedure Lemma_C4_Jerk_Value (F, Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then In_Range (Cm * T1)
          and then In_Range (T1 + T2)
          and then F = Cm * T1 * (T1 + T2)
        then C4_Jerk_Is_Close (F, Cm, T1, T2));

   procedure Lemma_C12_Jerk_Value (F, Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then In_Range (Cm * T1)
          and then In_Range (T1 + T2)
          and then F = -Cm * T1 * (T1 + T2)
        then C12_Jerk_Is_Close (F, Cm, T1, T2));

   procedure Lemma_C8_Accel_Value (F, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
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
        then C8_Accel_Is_Close (F, Cm, T1, T2, T3));

   procedure Lemma_C12_Vel_Value (F, P, Cm, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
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
        then C12_Vel_Is_Close (F, Cm, T1, T2, T3, T4));
   --  The values of the closed forms whose lemmas in Evaluation.Checkpoints end on an expression of several
   --  operations, stated of a value F which is that expression as Profiles writes it.

   function Is_Rest (F : Dimensioned_Float) return Boolean
   is (F = 0.0);
   --  A value which a closed form has as zero, of either sign.

   function Is_Small (T1, T2, T3, T4, Cm : Dimensioned_Float) return Boolean
   is (Is_Phase_Time (T1)
       and then Is_Phase_Time (T2)
       and then Is_Phase_Time (T3)
       and then Is_Phase_Time (T4)
       and then Cm >= 0.0
       and then Cm <= Crackle_Max);
   --  Phase times and a crackle which is not negative, within the limits of Evaluation.

   function Rest_Ramp (T1, T2, T3, T4, Cm : Dimensioned_Float) return Ramp
   is ((T1 => R (T1), T2 => R (T2), T3 => R (T3), T4 => R (T4), C => R (Cm), Vs => 0.0));
   --  The exact ramp from rest which the phase times and the crackle denote.

   function Is_Rising (Exact : Ramp) return Boolean
   is (Is_Ramp (Exact) and then Exact.C >= 0.0 and then Exact.Vs = 0.0);
   --  A ramp which speeds up from rest.

   procedure Lemma_Rest_Ramp (T1, T2, T3, T4, Cm : Dimensioned_Float)
   with
     Pre  => Is_Small (T1, T2, T3, T4, Cm),
     Post =>
       Is_Rising (Rest_Ramp (T1, T2, T3, T4, Cm))
       and then Is_Ramp_Of (Rest_Ramp (T1, T2, T3, T4, Cm), T1, T2, T3, T4, Cm)
       and then Rest_Ramp (T1, T2, T3, T4, Cm).T1 <= Time_Limit
       and then Rest_Ramp (T1, T2, T3, T4, Cm).T2 <= Time_Limit
       and then Rest_Ramp (T1, T2, T3, T4, Cm).T3 <= Time_Limit
       and then Rest_Ramp (T1, T2, T3, T4, Cm).T4 <= Time_Limit
       and then Rest_Ramp (T1, T2, T3, T4, Cm).C <= Crackle_Limit;

   ------------------------------------------------------------------------------------------------------------------
   --  The state at the start of a stage
   --
   --  Is_State says that five values are the state of the exact ramp at a boundary, as rounded after so many
   --  complete stages from a closed form or from the start of the ramp.
   ------------------------------------------------------------------------------------------------------------------

   subtype Stage_Count is Natural range 0 .. 3;

   function State_Slack (N : Stage_Count) return Real
   is (case N is
         when 0 => Slack_Checkpoint,
         when 1 => Slack_Checkpoint + Slack_Advance,
         when 2 => Slack_Checkpoint + 2.0 * Slack_Advance,
         when 3 => Slack_Checkpoint + 3.0 * Slack_Advance);

   function State_Weight (N : Stage_Count) return Real
   is (case N is
         when 0 => 1.0,
         when 1 => 4.0,
         when 2 => 16.0,
         when 3 => 64.0);
   --  The relative part and the weight of a state after N stages.

   function Is_State
     (Sn, Jr, Acc, Vel, Dist : Dimensioned_Float; Exact : Ramp; Boundary : Boundary_Index; N : Stage_Count)
      return Boolean
   is (Tracked
         (Sn,
          Jr,
          Acc,
          Vel,
          Dist,
          Start_State (Exact, Boundary),
          Magnitude_Start (Exact, Boundary),
          State_Slack (N),
          State_Weight (N)));

   procedure Lemma_Start_Is_State (Sn, Jr, Acc, Vel, Dist : Dimensioned_Float; Exact : Ramp)
   with
     Pre  =>
       Exact.Vs = 0.0
       and then Is_Rest (Sn)
       and then Is_Rest (Jr)
       and then Is_Rest (Acc)
       and then Is_Rest (Vel)
       and then Is_Rest (Dist),
     Post => Is_State (Sn, Jr, Acc, Vel, Dist, Exact, 1, 0);
   --  A ramp from rest starts from nothing.

   procedure Lemma_Checkpoint_4_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float)
   with
     Pre  =>
       Is_Small (T1, T2, T3, T4, Cm)
       and then Is_Rest (Sn)
       and then C4_State_Is_Close (R (Jr), R (Acc), R (Vel), Cm, T1, T2)
       and then R (Dist) = R (D)
       and then C4_Dist_Is_Close (D, Cm, T1, T2),
     Post => Is_State (Sn, Jr, Acc, Vel, Dist, Rest_Ramp (T1, T2, T3, T4, Cm), 4, 0);

   procedure Lemma_Checkpoint_8_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float)
   with
     Pre  =>
       Is_Small (T1, T2, T3, T4, Cm)
       and then Is_Rest (Sn)
       and then Is_Rest (Jr)
       and then C8_State_Is_Close (R (Acc), R (Vel), Cm, T1, T2, T3)
       and then R (Dist) = R (D)
       and then C8_Dist_Is_Close (D, Cm, T1, T2, T3),
     Post => Is_State (Sn, Jr, Acc, Vel, Dist, Rest_Ramp (T1, T2, T3, T4, Cm), 8, 0);

   procedure Lemma_Checkpoint_12_Is_State (Sn, Jr, Acc, Vel, Dist, D, T1, T2, T3, T4, Cm : Dimensioned_Float)
   with
     Pre  =>
       Is_Small (T1, T2, T3, T4, Cm)
       and then Is_Rest (Sn)
       and then C12_State_Is_Close (R (Jr), R (Acc), R (Vel), Cm, T1, T2, T3, T4)
       and then R (Dist) = R (D)
       and then C12_Dist_Is_Close (D, Cm, T1, T2, T3, T4),
     Post => Is_State (Sn, Jr, Acc, Vel, Dist, Rest_Ramp (T1, T2, T3, T4, Cm), 12, 0);
   --  The values of a closed form, each as its predicate says, are the state of the exact ramp from rest at the
   --  start of that stage. Dist is a copy of the distance D of the closed form.

   ------------------------------------------------------------------------------------------------------------------
   --  A state taken through a complete stage
   --
   --  Evaluation bounds the floating-point expressions of Advance and Stage_End_Distance in Trajectory.Profiles as
   --  it writes them with its operations Times, Plus and Over, which can only be written where no operation
   --  overflows. The two predicates say that values are those expressions, where the chains of Evaluation say that
   --  they can be written. The two lemmas say that the expressions as Profiles writes them have the same values,
   --  so that Profiles shows a predicate of what it returns by calling the lemma beside the expression.
   ------------------------------------------------------------------------------------------------------------------

   function Local_Vel_Nest (Acc, Jr, Sn, DT, Cr : Dimensioned_Float) return Dimensioned_Float
   is (Times
         (DT,
          Plus
            (Acc, Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))))))
   with Pre => Vel_Chain (Acc, Jr, Sn, DT, Cr), Post => In_Range (Local_Vel_Nest'Result);

   function Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr : Dimensioned_Float) return Dimensioned_Float
   is (Times
         (DT,
          Plus
            (Vel,
             Times
               (DT,
                Plus
                  (Over (Acc, 2.0),
                   Times
                     (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))))))
   with Pre => Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr), Post => In_Range (Local_Dist_Nest'Result);
   --  What a stage adds to the velocity and to the distance.

   function Not_Negative (F : Dimensioned_Float) return Dimensioned_Float
   is (Dimensioned_Float'Max (0.0, F))
   with Pre => In_Range (F), Post => In_Range (Not_Negative'Result);
   --  What a stage adds to the distance, kept from being negative.

   function Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr : Dimensioned_Float) return Boolean
   is (Jerk_Chain (Sn, DT, Cr)
       and then Accel_Chain (Jr, Sn, DT, Cr)
       and then Vel_Chain (Acc, Jr, Sn, DT, Cr)
       and then In_Range (Vel));
   --  The sums which Advance forms can be written.

   function Is_Advanced (Sn_2, Jr_2, Acc_2, Vel_2, Sn, Jr, Acc, Vel, DT, Cr : Dimensioned_Float) return Boolean
   is (if Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr)
       then
         Sn_2 = Plus (Sn, Times (DT, Cr))
         and then Jr_2 = Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))))
         and then
           Acc_2 = Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))))
         and then Vel_2 = Plus (Vel, Local_Vel_Nest (Acc, Jr, Sn, DT, Cr)));
   --  The four derivatives after a stage, as Advance forms them.

   procedure Lemma_Advance_Forms (Sn, Jr, Acc, Vel, DT, Cr : Dimensioned_Float)
   with
     Post =>
       (if Advance_Chains (Sn, Jr, Acc, Vel, DT, Cr)
        then
          Sn + DT * Cr = Plus (Sn, Times (DT, Cr))
          and then Jr + DT * (Sn + DT * Cr / 2.0) = Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))))
          and then
            Acc + DT * (Jr + DT * (Sn / 2.0 + DT * Cr / 6.0))
            = Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))))
          and then
            Vel + DT * (Acc + DT * (Jr / 2.0 + DT * (Sn / 6.0 + DT * Cr / 24.0)))
            = Plus (Vel, Local_Vel_Nest (Acc, Jr, Sn, DT, Cr)));
   --  The sums of Advance as Profiles writes them.

   function Is_End_Distance (F, Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float) return Boolean
   is (if Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr) and then In_Range (Dist)
       then F = Plus (Dist, Not_Negative (Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr))));
   --  The distance at the end of a stage, as Stage_End_Distance forms it.

   procedure Lemma_Distance_Forms (Vel, Acc, Jr, Sn, Dist, DT, Cr : Dimensioned_Float)
   with
     Post =>
       (if Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr) and then In_Range (Dist)
        then
          Dist
          + Dimensioned_Float'Max
              (0.0, DT * (Vel + DT * (Acc / 2.0 + DT * (Jr / 6.0 + DT * (Sn / 24.0 + DT * Cr / 120.0)))))
          = Plus (Dist, Not_Negative (Local_Dist_Nest (Vel, Acc, Jr, Sn, DT, Cr))));
   --  The sum of Stage_End_Distance as Profiles writes it.

   function Is_Stage_Of (Exact : Ramp; Stage : Stage_Index; DT, Cr : Dimensioned_Float) return Boolean
   is (Stage_OK (DT, Cr) and then R (Cr) = Stage_Crackle (Exact, Stage) and then R (DT) = Stage_Time (Exact, Stage));
   --  DT and Cr are the duration and the crackle of a stage of the exact ramp.

   function Is_Stage_Input (Stage : Stage_Index; T1, T2, T3, T4, Cm, DT, Cr : Dimensioned_Float) return Boolean
   is (DT
       = (case Stage is
            when 2 | 6 | 10 | 14 => T2,
            when 4 | 12          => T3,
            when 8               => T4,
            when others          => T1)
       and then
         Cr
         = (case Stage is
              when 1 | 7 | 11 | 13 => Cm,
              when 3 | 5 | 9 | 15  => -Cm,
              when others          => 0.0));
   --  DT and Cr are the duration and the crackle of a stage, as Profiles takes them from the phase times and
   --  the crackle of a ramp.

   procedure Lemma_Stage_Of (T1, T2, T3, T4, Cm, DT, Cr : Dimensioned_Float; Stage : Stage_Index)
   with
     Pre  => Is_Small (T1, T2, T3, T4, Cm) and then Is_Stage_Input (Stage, T1, T2, T3, T4, Cm, DT, Cr),
     Post => Is_Stage_Of (Rest_Ramp (T1, T2, T3, T4, Cm), Stage, DT, Cr);

   procedure Lemma_Next_State
     (Sn_2, Jr_2, Acc_2, Vel_2, Dist_2, Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float;
      Exact                                                            : Ramp;
      Stage                                                            : Stage_Index;
      N                                                                : Stage_Count)
   with
     Pre  =>
       N <= 2
       and then not Is_Checkpoint (Stage + 1)
       and then Is_Rising (Exact)
       and then Is_Stage_Of (Exact, Stage, DT, Cr)
       and then Is_State (Sn, Jr, Acc, Vel, Dist, Exact, Stage, N)
       and then Is_Advanced (Sn_2, Jr_2, Acc_2, Vel_2, Sn, Jr, Acc, Vel, DT, Cr)
       and then Is_End_Distance (Dist_2, Sn, Jr, Acc, Vel, Dist, DT, Cr),
     Post => Is_State (Sn_2, Jr_2, Acc_2, Vel_2, Dist_2, Exact, Stage + 1, N + 1);
   --  The state at the start of a stage, taken through that stage as Advance does, is the state at the start of
   --  the next.

   End_Slack : constant := Slack_Limit + Slack_Local_Dist + Step;
   --  The largest relative part of the bound of the distance at the end of a stage.

   End_Residue : constant := 2.0**(-620);
   --  The absolute part of that bound.

   function Stage_Magnitude (Exact : Ramp; Stage : Stage_Index) return Real
   is (Distance_Magnitude (Exact, Stage, Stage_Time (Exact, Stage)));
   --  The magnitude of the terms of the distance at the end of a stage.

   End_Magnitude_Max : constant := Weight_Limit * Bound_Dist + Bound_Local_Dist;
   --  No such magnitude is larger.

   function Closed_Residue return Real
   is (Residue_Dist);
   --  The absolute part of the bound of the distance of a closed form.

   procedure Lemma_End_Distance
     (F, Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index; N : Stage_Count)
   with
     Pre  =>
       Is_Rising (Exact)
       and then Is_Stage_Of (Exact, Stage, DT, Cr)
       and then Is_State (Sn, Jr, Acc, Vel, Dist, Exact, Stage, N)
       and then Is_End_Distance (F, Sn, Jr, Acc, Vel, Dist, DT, Cr),
     Post =>
       Close (Start_State (Exact, Stage + 1).Dist, F, Stage_Magnitude (Exact, Stage), End_Slack, End_Residue)
       and then Start_State (Exact, Stage + 1).Dist >= Start_State (Exact, Stage).Dist
       and then Stage_Magnitude (Exact, Stage) >= Magnitude_Start (Exact, Stage).Dist
       and then Stage_Magnitude (Exact, Stage) <= End_Magnitude_Max;
   --  The distance at the end of a stage, formed from the state at its start, is the distance of the exact ramp
   --  at the start of the next stage.

   ------------------------------------------------------------------------------------------------------------------
   --  A stage of the table
   --
   --  Make_Stage in Profiles keeps, for a stage, the state at its start as the coefficients of the distance within
   --  the stage, and two limits which the distance is kept between: the distance at its start and at its end,
   --  each kept within the range of the group of stages which share a closed form. Stage_Is_Exact says what those
   --  values are for the exact ramp. A limit is only bounded on the side on which it is used.
   ------------------------------------------------------------------------------------------------------------------

   Table_Slack : constant := Slack_Limit + Step;
   --  The largest relative part of the bound of a coefficient.

   Residue_Vel_Term     : constant := 2.0**(-719);
   Residue_Accel_Term   : constant := 2.0**(-807);
   Residue_Jerk_Term    : constant := 2.0**(-895);
   Residue_Snap_Term    : constant := 2.0**(-983);
   Residue_Crackle_Term : constant := 2.0**(-1074);
   --  The absolute parts of the bounds of the coefficients.

   function Is_Filled (C_1, C_2, C_3, C_4, C_5, Vel, Acc, Jr, Sn, Cr : Dimensioned_Float) return Boolean
   is (C_1 = Vel and then C_2 = Acc / 2.0 and then C_3 = Jr / 6.0 and then C_4 = Sn / 24.0 and then C_5 = Cr / 120.0);
   --  The coefficients of a stage, as Make_Stage forms them from the state at its start and its crackle.

   function Coefficients_Are_Close
     (C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (Close (Start_State (Exact, Stage).Vel, C_1, Magnitude_Start (Exact, Stage).Vel, Table_Slack, Residue_Vel_Term)
       and then
         Close
           (Start_State (Exact, Stage).Accel / 2.0,
            C_2,
            Magnitude_Start (Exact, Stage).Accel / 2.0,
            Table_Slack,
            Residue_Accel_Term)
       and then
         Close
           (Start_State (Exact, Stage).Jerk / 6.0,
            C_3,
            Magnitude_Start (Exact, Stage).Jerk / 6.0,
            Table_Slack,
            Residue_Jerk_Term)
       and then
         Close
           (Start_State (Exact, Stage).Snap / 24.0,
            C_4,
            Magnitude_Start (Exact, Stage).Snap / 24.0,
            Table_Slack,
            Residue_Snap_Term)
       and then
         Close
           (Stage_Crackle (Exact, Stage) / 120.0,
            C_5,
            abs Stage_Crackle (Exact, Stage) / 120.0,
            Table_Slack,
            Residue_Crackle_Term));
   --  The coefficients are those of the distance of the exact ramp within the stage.

   Cap_Snap  : constant := Weight_Limit * Bound_Snap;
   Cap_Jerk  : constant := Weight_Limit * Bound_Jerk;
   Cap_Accel : constant := Weight_Limit * Bound_Accel;
   Cap_Vel   : constant := Weight_Limit * Bound_Vel;
   Cap_Dist  : constant := Weight_Limit * Bound_Dist;
   --  What the magnitudes of the terms of a state do not exceed.

   function Magnitudes_Are_Bounded (Exact : Ramp; Stage : Stage_Index) return Boolean
   is (Magnitude_Start (Exact, Stage).Snap <= Cap_Snap
       and then Magnitude_Start (Exact, Stage).Jerk <= Cap_Jerk
       and then Magnitude_Start (Exact, Stage).Accel <= Cap_Accel
       and then Magnitude_Start (Exact, Stage).Vel <= Cap_Vel
       and then Magnitude_Start (Exact, Stage).Dist <= Cap_Dist
       and then abs Stage_Crackle (Exact, Stage) <= Crackle_Limit);

   procedure Lemma_Coefficients
     (C_1, C_2, C_3, C_4, C_5, Sn, Jr, Acc, Vel, Dist, Cr : Dimensioned_Float;
      Exact                                               : Ramp;
      Stage                                               : Stage_Index;
      N                                                   : Stage_Count)
   with
     Pre  =>
       Is_State (Sn, Jr, Acc, Vel, Dist, Exact, Stage, N)
       and then Is_Filled (C_1, C_2, C_3, C_4, C_5, Vel, Acc, Jr, Sn, Cr)
       and then abs R (Cr) <= Crackle_Limit
       and then R (Cr) = Stage_Crackle (Exact, Stage),
     Post =>
       Coefficients_Are_Close (C_1, C_2, C_3, C_4, C_5, Exact, Stage)
       and then Magnitudes_Are_Bounded (Exact, Stage)
       and then
         Close
           (Start_State (Exact, Stage).Dist,
            Dist,
            Magnitude_Start (Exact, Stage).Dist,
            Slack_Limit,
            Weight_Limit * Residue_Dist);

   Limit_Slack : constant := End_Slack;
   --  How far, relatively, a limit of a stage can be on the wrong side of the distance which it stands for.

   Limit_Residue : constant := End_Residue;

   function Lo_Is_Sound (Lo : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (R (Lo) <= Start_State (Exact, Stage).Dist + Limit_Slack * Magnitude_Start (Exact, Stage).Dist + Limit_Residue);
   --  The lower limit of a stage is not above the distance at the start of the stage, to within rounding.

   function Hi_Is_Sound (Hi : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (R (Hi) >= Start_State (Exact, Stage + 1).Dist - Limit_Slack * Stage_Magnitude (Exact, Stage) - Limit_Residue);
   --  The upper limit of a stage is not below the distance at the end of the stage, to within rounding.

   function Group_Lo_Is_Sound (Lo : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (R (Lo) <= (1.0 + Limit_Slack) * Start_State (Exact, Stage).Dist + Limit_Residue);

   function Group_Hi_Is_Sound (Hi : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (R (Hi) >= (1.0 - Limit_Slack) * Start_State (Exact, Stage + 1).Dist - Limit_Residue);
   --  The same of the limits of the group of a stage, relative to the distance itself: a closed form has no
   --  cancellation.

   function Is_Clamped (F, X, Lo, Hi : Dimensioned_Float) return Boolean
   is (F = Dimensioned_Float'Min (Dimensioned_Float'Max (X, Lo), Hi));
   --  F is X kept between Lo and Hi, as Profiles keeps a distance between two limits.

   procedure Lemma_Group_Limit (D : Dimensioned_Float; Exact : Ramp; Boundary : Boundary_Index; Stage : Stage_Index)
   with
     Pre  =>
       Is_Rising (Exact)
       and then Boundary in 4 | 8 | 12
       and then
         Close
           (Start_State (Exact, Boundary).Dist,
            D,
            Magnitude_Start (Exact, Boundary).Dist,
            Slack_Checkpoint,
            Residue_Dist),
     Post =>
       (if Boundary <= Stage then Group_Lo_Is_Sound (D, Exact, Stage))
       and then (if Stage + 1 <= Boundary then Group_Hi_Is_Sound (D, Exact, Stage));
   --  The distance of a closed form is a lower limit for every stage after it and an upper limit for every stage
   --  before it.

   procedure Lemma_Group_Lo_Zero (Lo : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   with Pre => Is_Rising (Exact) and then Lo = 0.0, Post => Group_Lo_Is_Sound (Lo, Exact, Stage);
   --  So is zero a lower limit.

   procedure Lemma_Group_Later (F, D_1, D_2 : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   with
     Pre  => F = Dimensioned_Float'Max (D_1, D_2),
     Post =>
       (if Group_Lo_Is_Sound (D_1, Exact, Stage) and then Group_Lo_Is_Sound (D_2, Exact, Stage)
        then Group_Lo_Is_Sound (F, Exact, Stage))
       and then (if Group_Hi_Is_Sound (D_1, Exact, Stage) then Group_Hi_Is_Sound (F, Exact, Stage));
   --  The later of two closed forms is a lower limit where both are, and an upper limit where the first is.

   procedure Lemma_Group_Hi_Last (Hi : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   with
     Pre  => Hi = Dimensioned_Float'Last and then Start_State (Exact, Stage + 1).Dist <= End_Magnitude_Max,
     Post => Group_Hi_Is_Sound (Hi, Exact, Stage);
   --  The largest machine number is an upper limit.

   procedure Lemma_Stage_Limits
     (Lo, Hi, Group_Lo, Group_Hi, Dist, End_Dist : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index)
   with
     Pre  =>
       Is_Rising (Exact)
       and then Is_Clamped (Lo, Dist, Group_Lo, Group_Hi)
       and then Is_Clamped (Hi, End_Dist, Group_Lo, Group_Hi)
       and then
         Close
           (Start_State (Exact, Stage).Dist,
            Dist,
            Magnitude_Start (Exact, Stage).Dist,
            Slack_Limit,
            Weight_Limit * Residue_Dist)
       and then
         Close (Start_State (Exact, Stage + 1).Dist, End_Dist, Stage_Magnitude (Exact, Stage), End_Slack, End_Residue)
       and then Group_Lo_Is_Sound (Group_Lo, Exact, Stage)
       and then Group_Hi_Is_Sound (Group_Hi, Exact, Stage),
     Post => Lo_Is_Sound (Lo, Exact, Stage) and then Hi_Is_Sound (Hi, Exact, Stage);
   --  The limits of a stage, kept within sound limits of its group, are sound.

   function Stage_Is_Exact
     (C_1, C_2, C_3, C_4, C_5, Dist, Lo, Hi, Len : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (Coefficients_Are_Close (C_1, C_2, C_3, C_4, C_5, Exact, Stage)
       and then
         Close
           (Start_State (Exact, Stage).Dist,
            Dist,
            Magnitude_Start (Exact, Stage).Dist,
            Slack_Limit,
            Weight_Limit * Residue_Dist)
       and then Magnitudes_Are_Bounded (Exact, Stage)
       and then Start_State (Exact, Stage + 1).Dist <= Stage_Magnitude (Exact, Stage)
       and then Stage_Magnitude (Exact, Stage) <= End_Magnitude_Max
       and then Lo_Is_Sound (Lo, Exact, Stage)
       and then Hi_Is_Sound (Hi, Exact, Stage)
       and then Len >= 0.0
       and then R (Len) = Stage_Time (Exact, Stage)
       and then R (Len) <= Time_Limit);
   --  The values of a stage of the table are those of the stage of the exact ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  The distance at a time into a stage
   --
   --  Stage_Gain in Profiles adds the compensated polynomial of the stage at the time into it to the distance at
   --  the start of the stage, and keeps the sum between the limits of the stage.
   ------------------------------------------------------------------------------------------------------------------

   Gain_Slack : constant := 2.0**(-41);
   --  How far, relative to the magnitude of the terms of the distance at the end of the stage, the distance at a
   --  time into a stage is from that of the exact ramp: the coefficients of the table, the compensated polynomial
   --  and one sum.

   Gain_Residue : constant := 2.0**(-150);
   --  How far it is beyond that.

   function Gain_Is_Close (F, X : Dimensioned_Float; Exact : Ramp; Stage : Stage_Index) return Boolean
   is (X >= 0.0
       and then In_Stage (Exact, Stage, R (X))
       and then
         abs (R (F) - State_In (Exact, Stage, R (X)).Dist)
         <= Gain_Slack * Stage_Magnitude (Exact, Stage) + Gain_Residue
       and then State_In (Exact, Stage, R (X)).Dist >= 0.0
       and then State_In (Exact, Stage, R (X)).Dist <= Stage_Magnitude (Exact, Stage)
       and then Stage_Magnitude (Exact, Stage) <= End_Magnitude_Max);
   --  F is the distance of the exact ramp at the time X into a stage, as rounded.

   function Is_Stage_Sum (Sum, Dist, Local : Dimensioned_Float) return Boolean
   is (Is_Wide (Dist) and then Is_Wide (Local) and then Sum = Dist + Local);
   --  The sum which Stage_Gain forms. Its terms are within Wide_Bound in the whole proved domain of Profiles.

   procedure Lemma_Stage_Gain
     (Gain, Sum, Local, X, C_1, C_2, C_3, C_4, C_5, Dist, Lo, Hi, Len : Dimensioned_Float;
      Exact                                                           : Ramp;
      Stage                                                           : Stage_Index)
   with
     Pre  =>
       Is_Rising (Exact)
       and then Stage_Is_Exact (C_1, C_2, C_3, C_4, C_5, Dist, Lo, Hi, Len, Exact, Stage)
       and then X >= 0.0
       and then X <= Len
       and then Is_Accurate (Local, C_1, C_2, C_3, C_4, C_5, X)
       and then Is_Stage_Sum (Sum, Dist, Local)
       and then Is_Clamped (Gain, Sum, Lo, Hi),
     Post => Gain_Is_Close (Gain, X, Exact, Stage);
   --  The distance which Stage_Gain returns, from a stage of the table which is the stage of the exact ramp.

   ------------------------------------------------------------------------------------------------------------------
   --  The distance of a ramp at a time
   --
   --  Ramp_Distance in Profiles forms the distance from the distance G of the ramp which speeds up from rest, as
   --  Stage_Gain returns it. For a ramp which speeds up it adds travel at the starting speed; for one which
   --  turns back it takes G from that travel; and for one which slows down it takes travel at the final speed and
   --  G, both for the time which is left, from the distance of the whole ramp, and keeps the result from being
   --  negative.
   ------------------------------------------------------------------------------------------------------------------

   Ramp_Slack : constant := 2.0**(-40);
   --  How far, relative to the magnitude of its terms, the distance of a ramp at a time is from the same sum
   --  of exact terms.

   Ramp_Residue : constant := 2.0**(-149);
   --  How far it is beyond that.

   function Gain_Is_Near (Gain : Dimensioned_Float; G, N : Real) return Boolean
   is (abs (R (Gain) - G) <= Gain_Slack * N + Gain_Residue and then abs G <= N and then N <= End_Magnitude_Max);
   --  Gain is the distance G of the ramp from rest, as Gain_Is_Close bounds it with the magnitude N.

   function Is_Forward (F, V, T, Gain : Dimensioned_Float; Up : Boolean) return Boolean
   is (In_Range (V)
       and then In_Range (T)
       and then Is_Wide (V * T)
       and then Is_Wide (Gain)
       and then F = (if Up then V * T + Gain else V * T - Gain));
   --  The distance of a ramp which speeds up, or of one which turns back, as Ramp_Distance forms it.

   procedure Lemma_Forward_Distance (F, V, T, Gain : Dimensioned_Float; G, N : Real; Up : Boolean)
   with
     Pre  => T >= 0.0 and then Gain_Is_Near (Gain, G, N) and then Is_Forward (F, V, T, Gain, Up),
     Post =>
       abs (R (F) - (R (V) * R (T) + (if Up then G else 0.0 - G)))
       <= Ramp_Slack * (abs R (V) * R (T) + N) + Ramp_Residue;

   function Not_Below_Zero (X : Real) return Real
   is (if X >= 0.0 then X else 0.0);

   function Is_Backward (F, Whole, V, T, Gain : Dimensioned_Float) return Boolean
   is (In_Range (V)
       and then In_Range (T)
       and then Is_Wide (V * T)
       and then Is_Wide (Gain)
       and then Is_Wide (V * T + Gain)
       and then Is_Wide (Whole)
       and then F = Dimensioned_Float'Max (0.0, Whole - (V * T + Gain)));
   --  The distance of a ramp which slows down, as Ramp_Distance forms it from the distance of the whole ramp,
   --  the final speed and the time which is left.

   Whole_Slack : constant := 2.0**(-44);
   --  How far, relatively, the distance of a whole ramp is from that of the exact ramp, as
   --  Fast_Distance_At_Max_Time bounds it.

   Whole_Residue : constant := 2.0**(-600);

   function Whole_Is_Close (Whole : Dimensioned_Float; W : Real) return Boolean
   is (W >= 0.0 and then abs (R (Whole) - W) <= Whole_Slack * W + Whole_Residue);
   --  Whole is the travel W of the exact ramp which speeds up from the final speed.

   procedure Lemma_Backward_Distance (F, Whole, V, T, Gain : Dimensioned_Float; W, G, N : Real)
   with
     Pre  =>
       V >= 0.0
       and then T >= 0.0
       and then Gain_Is_Near (Gain, G, N)
       and then Whole_Is_Close (Whole, W)
       and then Is_Backward (F, Whole, V, T, Gain),
     Post =>
       abs (R (F) - Not_Below_Zero (W - (R (V) * R (T) + G))) <= Ramp_Slack * (W + R (V) * R (T) + N) + Ramp_Residue;

   ------------------------------------------------------------------------------------------------------------------
   --  The limits of the inputs
   ------------------------------------------------------------------------------------------------------------------

   function Is_Small_Speed (V : Dimensioned_Float) return Boolean
   is (abs V <= Speed_Max);
   --  A starting or a final speed within the limit of Evaluation.

   procedure Lemma_Small_Speed (V, Start : Dimensioned_Float)
   with
     Pre  => Is_Small_Speed (Start) and then abs V <= abs Start,
     Post => Is_Small_Speed (V) and then abs R (V) <= Speed_Limit and then In_Range (V);
   --  A speed no larger than a starting speed within the limit.

   procedure Lemma_Rising_Travel (Exact : Ramp)
   with
     Pre  => Is_Ramp (Exact) and then Exact.C >= 0.0 and then Exact.Vs >= 0.0,
     Post =>
       Travel (Exact) >= 0.0
       and then Velocity_Gain (Exact) >= 0.0
       and then (abs Exact.Vs + abs Velocity_Gain (Exact) / 2.0) * Total_Time (Exact) = Travel (Exact);
   --  The travel of a ramp which speeds up from a speed which is not negative has no cancellation.

end Prunt.Motion_Planner.Trajectory.Evaluation.Stages;
