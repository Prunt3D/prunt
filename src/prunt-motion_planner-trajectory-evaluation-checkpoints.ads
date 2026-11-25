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

--  The rounding of the closed forms of Distance_At_Time: the state of a ramp at the start of stages 4, 8 and 12.
--
--  Each closed form is a product of the crackle and of sums of products of phase times, and is cut here into parts
--  of a few operations. The parts and their lemmas were written mechanically from the closed forms. For each part
--  there is a function X for its exact value, a function M for the magnitude of its terms, both of the reals which
--  the crackle and the phase times denote, and a lemma which bounds the floating-point expression of the part by
--  them, given the bounds of the parts which it is made of. The comment after each lemma is the expression of the
--  code which it has reached. The closed forms of Trajectory.Profiles call the lemmas of their expression in turn,
--  each with the expressions of the code for the parts before it. The lemma of a checkpoint then says that the
--  values are a tracked state.

package Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   function Is_Ramp_Of (Exact : Ramp; T1, T2, T3, T4, Cm : Dimensioned_Float) return Boolean
   is (Exact.T1 = R (T1)
       and then Exact.T2 = R (T2)
       and then Exact.T3 = R (T3)
       and then Exact.T4 = R (T4)
       and then Exact.C = R (Cm)
       and then Exact.Vs = 0.0);
   --  Exact is the ramp from rest which the phase times and the crackle denote.

   function Checkpoint_Is_Tracked
     (Sn, Jr, Acc, Vel, Dist : Dimensioned_Float; Exact : Ramp; Boundary : Boundary_Index) return Boolean
   is (Tracked
         (Sn,
          Jr,
          Acc,
          Vel,
          Dist,
          Checkpoint (Exact, Boundary),
          Checkpoint_Magnitude (Exact, Boundary),
          Slack_Checkpoint,
          1.0))
   with Pre => Is_Checkpoint (Boundary);
   --  The values are the closed forms of Exact at a checkpoint, to within the rounding of a checkpoint.

   function X_C4_Jerk (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Jerk);

   function M_C4_Jerk (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Jerk);

   B_C4_Jerk : constant := 1.0 * 2.0**241;
   A_C4_Jerk : constant := 2.0**(-913);

   procedure Lemma_C4_Jerk (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then M_C4_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C4_Jerk
          and then
            Close
              (X_C4_Jerk (R (Cm), R (T1), R (T2)),
               Times (Times (Cm, T1), Plus (T1, T2)),
               M_C4_Jerk (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C4_Jerk));
   --  Cm * T1 * (T1 + T2)

   function X_C4_Accel_L (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2) * (2.0 * A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Accel_L);

   function M_C4_Accel_L (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2) * (2.0 * A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Accel_L);

   B_C4_Accel_L : constant := 3.0 * 2.0**321;
   A_C4_Accel_L : constant := 2.0**(-830);

   procedure Lemma_C4_Accel_L (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (Times (2.0, T1))
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)))
          and then M_C4_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel_L
          and then
            Close
              (X_C4_Accel_L (R (Cm), R (T1), R (T2)),
               Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
               M_C4_Accel_L (abs R (Cm), R (T1), R (T2)),
               Steps_6,
               A_C4_Accel_L));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2)

   function X_C4_Accel (C, A1, A2 : Real) return Real
   is (X_C4_Accel_L (C, A1, A2) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Accel);

   function M_C4_Accel (MC, A1, A2 : Real) return Real
   is (M_C4_Accel_L (MC, A1, A2) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Accel);

   B_C4_Accel : constant := 3.0 * 2.0**320;
   A_C4_Accel : constant := 2.0**(-829);

   procedure Lemma_C4_Accel (P, Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then
            Close
              (X_C4_Accel_L (R (Cm), R (T1), R (T2)),
               P,
               M_C4_Accel_L (abs R (Cm), R (T1), R (T2)),
               Steps_6,
               A_C4_Accel_L)
          and then M_C4_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel_L
        then
          In_Range (P)
          and then In_Range (Over (P, 2.0))
          and then M_C4_Accel (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel
          and then
            Close
              (X_C4_Accel (R (Cm), R (T1), R (T2)),
               Over (P, 2.0),
               M_C4_Accel (abs R (Cm), R (T1), R (T2)),
               Steps_7,
               A_C4_Accel));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2) / 2.0

   function X_C4_Vel_L_R_1 (A1, A2 : Real) return Real
   is (7.0 * (A1 * A1) + 7.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Vel_L_R_1);

   function M_C4_Vel_L_R_1 (A1, A2 : Real) return Real
   is (7.0 * (A1 * A1) + 7.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Vel_L_R_1);

   B_C4_Vel_L_R_1 : constant := 7.0 * 2.0**161;
   A_C4_Vel_L_R_1 : constant := 2.0**(-992);

   procedure Lemma_C4_Vel_L_R_1 (T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (7.0, Times (T1, T1)))
          and then In_Range (Times (7.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (7.0, T1), T2))
          and then In_Range (Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2)))
          and then M_C4_Vel_L_R_1 (R (T1), R (T2)) <= B_C4_Vel_L_R_1
          and then
            Close
              (X_C4_Vel_L_R_1 (R (T1), R (T2)),
               Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2)),
               M_C4_Vel_L_R_1 (R (T1), R (T2)),
               Steps_3,
               A_C4_Vel_L_R_1));
   --  7.0 * T1**2 + 7.0 * T1 * T2

   function X_C4_Vel_L_R_2 (A1, A2 : Real) return Real
   is (X_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Vel_L_R_2);

   function M_C4_Vel_L_R_2 (A1, A2 : Real) return Real
   is (M_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Vel_L_R_2);

   B_C4_Vel_L_R_2 : constant := 1.0 * 2.0**164;
   A_C4_Vel_L_R_2 : constant := 2.0**(-990);

   procedure Lemma_C4_Vel_L_R_2 (P, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Close (X_C4_Vel_L_R_1 (R (T1), R (T2)), P, M_C4_Vel_L_R_1 (R (T1), R (T2)), Steps_3, A_C4_Vel_L_R_1)
          and then M_C4_Vel_L_R_1 (R (T1), R (T2)) <= B_C4_Vel_L_R_1
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (2.0, Times (T2, T2)))
          and then In_Range (Plus (P, Times (2.0, Times (T2, T2))))
          and then M_C4_Vel_L_R_2 (R (T1), R (T2)) <= B_C4_Vel_L_R_2
          and then
            Close
              (X_C4_Vel_L_R_2 (R (T1), R (T2)),
               Plus (P, Times (2.0, Times (T2, T2))),
               M_C4_Vel_L_R_2 (R (T1), R (T2)),
               Steps_4,
               A_C4_Vel_L_R_2));
   --  7.0 * T1**2 + 7.0 * T1 * T2 + 2.0 * T2**2

   function X_C4_Vel (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2) * X_C4_Vel_L_R_2 (A1, A2) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Vel);

   function M_C4_Vel (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Vel);

   B_C4_Vel : constant := 1.0 * 2.0**403 / 3.0;
   A_C4_Vel : constant := 2.0**(-747);

   procedure Lemma_C4_Vel (P, Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Close (X_C4_Vel_L_R_2 (R (T1), R (T2)), P, M_C4_Vel_L_R_2 (R (T1), R (T2)), Steps_4, A_C4_Vel_L_R_2)
          and then M_C4_Vel_L_R_2 (R (T1), R (T2)) <= B_C4_Vel_L_R_2
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (P)
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
          and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0))
          and then M_C4_Vel (abs R (Cm), R (T1), R (T2)) <= B_C4_Vel
          and then
            Close
              (X_C4_Vel (R (Cm), R (T1), R (T2)),
               Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
               M_C4_Vel (abs R (Cm), R (T1), R (T2)),
               Steps_9,
               A_C4_Vel));
   --  Cm * T1 * (T1 + T2) * (7.0 * T1**2 + 7.0 * T1 * T2 + 2.0 * T2**2) / 12.0

   function X_C4_Dist_L_R_1 (A1, A2 : Real) return Real
   is (3.0 * (A1 * A1) + 3.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Dist_L_R_1);

   function M_C4_Dist_L_R_1 (A1, A2 : Real) return Real
   is (3.0 * (A1 * A1) + 3.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Dist_L_R_1);

   B_C4_Dist_L_R_1 : constant := 3.0 * 2.0**161;
   A_C4_Dist_L_R_1 : constant := 2.0**(-992);

   procedure Lemma_C4_Dist_L_R_1 (T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (3.0, Times (T1, T1)))
          and then In_Range (Times (3.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (3.0, T1), T2))
          and then In_Range (Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2)))
          and then M_C4_Dist_L_R_1 (R (T1), R (T2)) <= B_C4_Dist_L_R_1
          and then
            Close
              (X_C4_Dist_L_R_1 (R (T1), R (T2)),
               Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2)),
               M_C4_Dist_L_R_1 (R (T1), R (T2)),
               Steps_3,
               A_C4_Dist_L_R_1));
   --  3.0 * T1**2 + 3.0 * T1 * T2

   function X_C4_Dist_L_R_2 (A1, A2 : Real) return Real
   is (X_C4_Dist_L_R_1 (A1, A2) + A2 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Dist_L_R_2);

   function M_C4_Dist_L_R_2 (A1, A2 : Real) return Real
   is (M_C4_Dist_L_R_1 (A1, A2) + A2 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Dist_L_R_2);

   B_C4_Dist_L_R_2 : constant := 7.0 * 2.0**160;
   A_C4_Dist_L_R_2 : constant := 2.0**(-990);

   procedure Lemma_C4_Dist_L_R_2 (P, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then
            Close (X_C4_Dist_L_R_1 (R (T1), R (T2)), P, M_C4_Dist_L_R_1 (R (T1), R (T2)), Steps_3, A_C4_Dist_L_R_1)
          and then M_C4_Dist_L_R_1 (R (T1), R (T2)) <= B_C4_Dist_L_R_1
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Plus (P, Times (T2, T2)))
          and then M_C4_Dist_L_R_2 (R (T1), R (T2)) <= B_C4_Dist_L_R_2
          and then
            Close
              (X_C4_Dist_L_R_2 (R (T1), R (T2)),
               Plus (P, Times (T2, T2)),
               M_C4_Dist_L_R_2 (R (T1), R (T2)),
               Steps_4,
               A_C4_Dist_L_R_2));
   --  3.0 * T1**2 + 3.0 * T1 * T2 + T2**2

   function X_C4_Dist_L_L (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2) * (2.0 * A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Dist_L_L);

   function M_C4_Dist_L_L (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2) * (2.0 * A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Dist_L_L);

   B_C4_Dist_L_L : constant := 3.0 * 2.0**321;
   A_C4_Dist_L_L : constant := 2.0**(-830);

   procedure Lemma_C4_Dist_L_L (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (Times (2.0, T1))
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)))
          and then M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist_L_L
          and then
            Close
              (X_C4_Dist_L_L (R (Cm), R (T1), R (T2)),
               Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
               M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_6,
               A_C4_Dist_L_L));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2)

   function X_C4_Dist (C, A1, A2 : Real) return Real
   is (X_C4_Dist_L_L (C, A1, A2) * X_C4_Dist_L_R_2 (A1, A2) / 24.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C4_Dist);

   function M_C4_Dist (MC, A1, A2 : Real) return Real
   is (M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2) / 24.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C4_Dist);

   B_C4_Dist : constant := 7.0 * 2.0**478;
   A_C4_Dist : constant := 2.0**(-665);

   procedure Lemma_C4_Dist (P, Q, Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then
            Close
              (X_C4_Dist_L_L (R (Cm), R (T1), R (T2)),
               P,
               M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_6,
               A_C4_Dist_L_L)
          and then M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist_L_L
          and then
            Close (X_C4_Dist_L_R_2 (R (T1), R (T2)), Q, M_C4_Dist_L_R_2 (R (T1), R (T2)), Steps_4, A_C4_Dist_L_R_2)
          and then M_C4_Dist_L_R_2 (R (T1), R (T2)) <= B_C4_Dist_L_R_2
        then
          In_Range (P)
          and then In_Range (Q)
          and then In_Range (Times (P, Q))
          and then In_Range (Over (Times (P, Q), 24.0))
          and then M_C4_Dist (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist
          and then
            Close
              (X_C4_Dist (R (Cm), R (T1), R (T2)),
               Over (Times (P, Q), 24.0),
               M_C4_Dist (abs R (Cm), R (T1), R (T2)),
               Steps_12,
               A_C4_Dist));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2) * (3.0 * T1**2 + 3.0 * T1 * T2 + T2**2) / 24.0

   function X_C8_Accel_L (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Accel_L);

   function M_C8_Accel_L (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Accel_L);

   B_C8_Accel_L : constant := 1.0 * 2.0**241;
   A_C8_Accel_L : constant := 2.0**(-913);

   procedure Lemma_C8_Accel_L (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then M_C8_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Accel_L
          and then
            Close
              (X_C8_Accel_L (R (Cm), R (T1), R (T2)),
               Times (Times (Cm, T1), Plus (T1, T2)),
               M_C8_Accel_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Accel_L));
   --  Cm * T1 * (T1 + T2)

   function X_C8_Accel (C, A1, A2, A3 : Real) return Real
   is (X_C8_Accel_L (C, A1, A2) * (2.0 * A1 + A2 + A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Accel);

   function M_C8_Accel (MC, A1, A2, A3 : Real) return Real
   is (M_C8_Accel_L (MC, A1, A2) * (2.0 * A1 + A2 + A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Accel);

   B_C8_Accel : constant := 1.0 * 2.0**323;
   A_C8_Accel : constant := 2.0**(-829);

   procedure Lemma_C8_Accel (P, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C8_Accel_L (R (Cm), R (T1), R (T2)),
               P,
               M_C8_Accel_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Accel_L)
          and then M_C8_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Accel_L
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (2.0, T1))
          and then In_Range (T2)
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (T3)
          and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
          and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
          and then M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Accel
          and then
            Close
              (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
               Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
               M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Accel));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3)

   function X_C8_Vel_L_L_L (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Vel_L_L_L);

   function M_C8_Vel_L_L_L (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Vel_L_L_L);

   B_C8_Vel_L_L_L : constant := 1.0 * 2.0**241;
   A_C8_Vel_L_L_L : constant := 2.0**(-913);

   procedure Lemma_C8_Vel_L_L_L (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Vel_L_L_L
          and then
            Close
              (X_C8_Vel_L_L_L (R (Cm), R (T1), R (T2)),
               Times (Times (Cm, T1), Plus (T1, T2)),
               M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Vel_L_L_L));
   --  Cm * T1 * (T1 + T2)

   function X_C8_Vel_L_L (C, A1, A2, A3 : Real) return Real
   is (X_C8_Vel_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Vel_L_L);

   function M_C8_Vel_L_L (MC, A1, A2, A3 : Real) return Real
   is (M_C8_Vel_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Vel_L_L);

   B_C8_Vel_L_L : constant := 1.0 * 2.0**323;
   A_C8_Vel_L_L : constant := 2.0**(-829);

   procedure Lemma_C8_Vel_L_L (P, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C8_Vel_L_L_L (R (Cm), R (T1), R (T2)),
               P,
               M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Vel_L_L_L)
          and then M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Vel_L_L_L
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (2.0, T1))
          and then In_Range (T2)
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (T3)
          and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
          and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
          and then M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel_L_L
          and then
            Close
              (X_C8_Vel_L_L (R (Cm), R (T1), R (T2), R (T3)),
               Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
               M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Vel_L_L));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3)

   function X_C8_Vel (C, A1, A2, A3 : Real) return Real
   is (X_C8_Vel_L_L (C, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Vel);

   function M_C8_Vel (MC, A1, A2, A3 : Real) return Real
   is (M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Vel);

   B_C8_Vel : constant := 7.0 * 2.0**402;
   A_C8_Vel : constant := 2.0**(-744);

   procedure Lemma_C8_Vel (P, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C8_Vel_L_L (R (Cm), R (T1), R (T2), R (T3)),
               P,
               M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Vel_L_L)
          and then M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel_L_L
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (4.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (2.0, T2))
          and then In_Range (Plus (Times (4.0, T1), Times (2.0, T2)))
          and then In_Range (T3)
          and then In_Range (Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3))
          and then In_Range (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)))
          and then In_Range (Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0))
          and then M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel
          and then
            Close
              (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
               Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0),
               M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_12,
               A_C8_Vel));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (4.0 * T1 + 2.0 * T2 + T3) / 2.0

   function X_C8_Dist_L_L_L (C, A1, A2 : Real) return Real
   is (C * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Dist_L_L_L);

   function M_C8_Dist_L_L_L (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Dist_L_L_L);

   B_C8_Dist_L_L_L : constant := 1.0 * 2.0**241;
   A_C8_Dist_L_L_L : constant := 2.0**(-913);

   procedure Lemma_C8_Dist_L_L_L (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Dist_L_L_L
          and then
            Close
              (X_C8_Dist_L_L_L (R (Cm), R (T1), R (T2)),
               Times (Times (Cm, T1), Plus (T1, T2)),
               M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Dist_L_L_L));
   --  Cm * T1 * (T1 + T2)

   function X_C8_Dist_L_R_1 (A1, A2 : Real) return Real
   is (27.0 * (A1 * A1) + 27.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Dist_L_R_1);

   function M_C8_Dist_L_R_1 (A1, A2 : Real) return Real
   is (27.0 * (A1 * A1) + 27.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Dist_L_R_1);

   B_C8_Dist_L_R_1 : constant := 27.0 * 2.0**161;
   A_C8_Dist_L_R_1 : constant := 2.0**(-992);

   procedure Lemma_C8_Dist_L_R_1 (T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (27.0, Times (T1, T1)))
          and then In_Range (Times (27.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (27.0, T1), T2))
          and then In_Range (Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2)))
          and then M_C8_Dist_L_R_1 (R (T1), R (T2)) <= B_C8_Dist_L_R_1
          and then
            Close
              (X_C8_Dist_L_R_1 (R (T1), R (T2)),
               Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2)),
               M_C8_Dist_L_R_1 (R (T1), R (T2)),
               Steps_3,
               A_C8_Dist_L_R_1));
   --  27.0 * T1**2 + 27.0 * T1 * T2

   function X_C8_Dist_L_R_2 (A1, A2, A3 : Real) return Real
   is (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Dist_L_R_2);

   function M_C8_Dist_L_R_2 (A1, A2, A3 : Real) return Real
   is (M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Dist_L_R_2);

   B_C8_Dist_L_R_2 : constant := 75.0 * 2.0**160;
   A_C8_Dist_L_R_2 : constant := 2.0**(-989);

   procedure Lemma_C8_Dist_L_R_2 (P, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close (X_C8_Dist_L_R_1 (R (T1), R (T2)), P, M_C8_Dist_L_R_1 (R (T1), R (T2)), Steps_3, A_C8_Dist_L_R_1)
          and then M_C8_Dist_L_R_1 (R (T1), R (T2)) <= B_C8_Dist_L_R_1
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (14.0, T1))
          and then In_Range (T3)
          and then In_Range (Times (Times (14.0, T1), T3))
          and then In_Range (Plus (P, Times (Times (14.0, T1), T3)))
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (7.0, Times (T2, T2)))
          and then In_Range (Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))))
          and then M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_2
          and then
            Close
              (X_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
               Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))),
               M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
               Steps_5,
               A_C8_Dist_L_R_2));
   --  27.0 * T1**2 + 27.0 * T1 * T2 + 14.0 * T1 * T3 + 7.0 * T2**2

   function X_C8_Dist_L_R_3 (A1, A2, A3 : Real) return Real
   is (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Dist_L_R_3);

   function M_C8_Dist_L_R_3 (A1, A2, A3 : Real) return Real
   is (M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Dist_L_R_3);

   B_C8_Dist_L_R_3 : constant := 21.0 * 2.0**162;
   A_C8_Dist_L_R_3 : constant := 2.0**(-986);

   procedure Lemma_C8_Dist_L_R_3 (P, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
               P,
               M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
               Steps_5,
               A_C8_Dist_L_R_2)
          and then M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_2
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (7.0, T2))
          and then In_Range (T3)
          and then In_Range (Times (Times (7.0, T2), T3))
          and then In_Range (Plus (P, Times (Times (7.0, T2), T3)))
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (2.0, Times (T3, T3)))
          and then In_Range (Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))))
          and then M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_3
          and then
            Close
              (X_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))),
               M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Dist_L_R_3));
   --  27.0 * T1**2 + 27.0 * T1 * T2 + 14.0 * T1 * T3 + 7.0 * T2**2 + 7.0 * T2 * T3 + 2.0 * T3**2

   function X_C8_Dist (C, A1, A2, A3 : Real) return Real
   is (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3) * X_C8_Dist_L_R_3 (A1, A2, A3) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C8_Dist);

   function M_C8_Dist (MC, A1, A2, A3 : Real) return Real
   is (M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C8_Dist);

   B_C8_Dist : constant := 7.0 * 2.0**483;
   A_C8_Dist : constant := 2.0**(-660);

   procedure Lemma_C8_Dist (P, Q, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C8_Dist_L_L_L (R (Cm), R (T1), R (T2)),
               P,
               M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C8_Dist_L_L_L)
          and then M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Dist_L_L_L
          and then
            Close
              (X_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Q,
               M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Dist_L_R_3)
          and then M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_3
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (2.0, T1))
          and then In_Range (T2)
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (T3)
          and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
          and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
          and then In_Range (Q)
          and then In_Range (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q))
          and then In_Range (Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0))
          and then M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Dist
          and then
            Close
              (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
               Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0),
               M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_16,
               A_C8_Dist));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) * (27.0 * T1**2 + 27.0 * T1 * T2 + 14.0 * T1 * T3 + 7.0 * T2**2 +
   --    7.0 * T2 * T3 + 2.0 * T3**2) / 12.0

   function X_C12_Jerk (C, A1, A2 : Real) return Real
   is (0.0 - C * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Jerk);

   function M_C12_Jerk (MC, A1, A2 : Real) return Real
   is (MC * A1 * (A1 + A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Jerk);

   B_C12_Jerk : constant := 1.0 * 2.0**241;
   A_C12_Jerk : constant := 2.0**(-913);

   procedure Lemma_C12_Jerk (Cm, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (-Times (Times (Cm, T1), Plus (T1, T2)))
          and then M_C12_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C12_Jerk
          and then
            Close
              (X_C12_Jerk (R (Cm), R (T1), R (T2)),
               -Times (Times (Cm, T1), Plus (T1, T2)),
               M_C12_Jerk (abs R (Cm), R (T1), R (T2)),
               Steps_3,
               A_C12_Jerk));
   --  -Cm * T1 * (T1 + T2)

   function X_C12_Accel_L_R (A1, A2, A3 : Real) return Real
   is (2.0 * A1 + A2 + 2.0 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Accel_L_R);

   function M_C12_Accel_L_R (A1, A2, A3 : Real) return Real
   is (2.0 * A1 + A2 + 2.0 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Accel_L_R);

   B_C12_Accel_L_R : constant := 5.0 * 2.0**80;
   A_C12_Accel_L_R : constant := 2.0**(-1071);

   procedure Lemma_C12_Accel_L_R (T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)
        then
          In_Range (T1)
          and then In_Range (Times (2.0, T1))
          and then In_Range (T2)
          and then In_Range (Plus (Times (2.0, T1), T2))
          and then In_Range (T3)
          and then In_Range (Times (2.0, T3))
          and then In_Range (Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3)))
          and then M_C12_Accel_L_R (R (T1), R (T2), R (T3)) <= B_C12_Accel_L_R
          and then
            Close
              (X_C12_Accel_L_R (R (T1), R (T2), R (T3)),
               Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3)),
               M_C12_Accel_L_R (R (T1), R (T2), R (T3)),
               Steps_3,
               A_C12_Accel_L_R));
   --  2.0 * T1 + T2 + 2.0 * T3

   function X_C12_Accel (C, A1, A2, A3 : Real) return Real
   is (C * A1 * (A1 + A2) * X_C12_Accel_L_R (A1, A2, A3) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Accel);

   function M_C12_Accel (MC, A1, A2, A3 : Real) return Real
   is (MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3) / 2.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Accel);

   B_C12_Accel : constant := 5.0 * 2.0**320;
   A_C12_Accel : constant := 2.0**(-828);

   procedure Lemma_C12_Accel (P, Cm, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close
              (X_C12_Accel_L_R (R (T1), R (T2), R (T3)),
               P,
               M_C12_Accel_L_R (R (T1), R (T2), R (T3)),
               Steps_3,
               A_C12_Accel_L_R)
          and then M_C12_Accel_L_R (R (T1), R (T2), R (T3)) <= B_C12_Accel_L_R
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (P)
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
          and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0))
          and then M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C12_Accel
          and then
            Close
              (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
               Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0),
               M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_8,
               A_C12_Accel));
   --  Cm * T1 * (T1 + T2) * (2.0 * T1 + T2 + 2.0 * T3) / 2.0

   function X_C12_Vel_L_R_1 (A1, A2 : Real) return Real
   is (89.0 * (A1 * A1) + 89.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel_L_R_1);

   function M_C12_Vel_L_R_1 (A1, A2 : Real) return Real
   is (89.0 * (A1 * A1) + 89.0 * A1 * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel_L_R_1);

   B_C12_Vel_L_R_1 : constant := 89.0 * 2.0**161;
   A_C12_Vel_L_R_1 : constant := 2.0**(-992);

   procedure Lemma_C12_Vel_L_R_1 (T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1) and then Is_Phase_Time (T2)
        then
          In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (89.0, Times (T1, T1)))
          and then In_Range (Times (89.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (89.0, T1), T2))
          and then In_Range (Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2)))
          and then M_C12_Vel_L_R_1 (R (T1), R (T2)) <= B_C12_Vel_L_R_1
          and then
            Close
              (X_C12_Vel_L_R_1 (R (T1), R (T2)),
               Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2)),
               M_C12_Vel_L_R_1 (R (T1), R (T2)),
               Steps_3,
               A_C12_Vel_L_R_1));
   --  89.0 * T1**2 + 89.0 * T1 * T2

   function X_C12_Vel_L_R_2 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel_L_R_2);

   function M_C12_Vel_L_R_2 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel_L_R_2);

   B_C12_Vel_L_R_2 : constant := 131.0 * 2.0**161;
   A_C12_Vel_L_R_2 : constant := 2.0**(-989);

   procedure Lemma_C12_Vel_L_R_2 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close (X_C12_Vel_L_R_1 (R (T1), R (T2)), P, M_C12_Vel_L_R_1 (R (T1), R (T2)), Steps_3, A_C12_Vel_L_R_1)
          and then M_C12_Vel_L_R_1 (R (T1), R (T2)) <= B_C12_Vel_L_R_1
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (60.0, T1))
          and then In_Range (T3)
          and then In_Range (Times (Times (60.0, T1), T3))
          and then In_Range (Plus (P, Times (Times (60.0, T1), T3)))
          and then In_Range (Times (24.0, T1))
          and then In_Range (T4)
          and then In_Range (Times (Times (24.0, T1), T4))
          and then In_Range (Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)))
          and then M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_2
          and then
            Close
              (X_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
               Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)),
               M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
               Steps_5,
               A_C12_Vel_L_R_2));
   --  89.0 * T1**2 + 89.0 * T1 * T2 + 60.0 * T1 * T3 + 24.0 * T1 * T4

   function X_C12_Vel_L_R_3 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel_L_R_3);

   function M_C12_Vel_L_R_3 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel_L_R_3);

   B_C12_Vel_L_R_3 : constant := 157.0 * 2.0**161;
   A_C12_Vel_L_R_3 : constant := 2.0**(-986);

   procedure Lemma_C12_Vel_L_R_3 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
               Steps_5,
               A_C12_Vel_L_R_2)
          and then M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_2
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (22.0, Times (T2, T2)))
          and then In_Range (Plus (P, Times (22.0, Times (T2, T2))))
          and then In_Range (Times (30.0, T2))
          and then In_Range (T3)
          and then In_Range (Times (Times (30.0, T2), T3))
          and then In_Range (Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)))
          and then M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_3
          and then
            Close
              (X_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
               Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)),
               M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
               Steps_7,
               A_C12_Vel_L_R_3));
   --  89.0 * T1**2 + 89.0 * T1 * T2 + 60.0 * T1 * T3 + 24.0 * T1 * T4 + 22.0 * T2**2 + 30.0 * T2 * T3

   function X_C12_Vel_L_R_4 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel_L_R_4);

   function M_C12_Vel_L_R_4 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel_L_R_4);

   B_C12_Vel_L_R_4 : constant := 83.0 * 2.0**162;
   A_C12_Vel_L_R_4 : constant := 2.0**(-983);

   procedure Lemma_C12_Vel_L_R_4 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
               Steps_7,
               A_C12_Vel_L_R_3)
          and then M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_3
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (12.0, T2))
          and then In_Range (T4)
          and then In_Range (Times (Times (12.0, T2), T4))
          and then In_Range (Plus (P, Times (Times (12.0, T2), T4)))
          and then In_Range (T3)
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (6.0, Times (T3, T3)))
          and then In_Range (Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))))
          and then M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_4
          and then
            Close
              (X_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))),
               M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Steps_9,
               A_C12_Vel_L_R_4));
   --  89.0 * T1**2 + 89.0 * T1 * T2 + 60.0 * T1 * T3 + 24.0 * T1 * T4 + 22.0 * T2**2 + 30.0 * T2 * T3 + 12.0 * T2 *
   --    T4 + 6.0 * T3**2

   function X_C12_Vel_L_R_5 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel_L_R_5);

   function M_C12_Vel_L_R_5 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel_L_R_5);

   B_C12_Vel_L_R_5 : constant := 43.0 * 2.0**163;
   A_C12_Vel_L_R_5 : constant := 2.0**(-981);

   procedure Lemma_C12_Vel_L_R_5 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Steps_9,
               A_C12_Vel_L_R_4)
          and then M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_4
        then
          In_Range (P)
          and then In_Range (T3)
          and then In_Range (Times (12.0, T3))
          and then In_Range (T4)
          and then In_Range (Times (Times (12.0, T3), T4))
          and then In_Range (Plus (P, Times (Times (12.0, T3), T4)))
          and then M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_5
          and then
            Close
              (X_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (12.0, T3), T4)),
               M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Steps_10,
               A_C12_Vel_L_R_5));
   --  89.0 * T1**2 + 89.0 * T1 * T2 + 60.0 * T1 * T3 + 24.0 * T1 * T4 + 22.0 * T2**2 + 30.0 * T2 * T3 + 12.0 * T2 *
   --    T4 + 6.0 * T3**2 + 12.0 * T3 * T4

   function X_C12_Vel (C, A1, A2, A3, A4 : Real) return Real
   is (C * A1 * (A1 + A2) * X_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Vel);

   function M_C12_Vel (MC, A1, A2, A3, A4 : Real) return Real
   is (MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Vel);

   B_C12_Vel : constant := 43.0 * 2.0**402 / 3.0;
   A_C12_Vel : constant := 2.0**(-738);

   procedure Lemma_C12_Vel (P, Cm, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Steps_10,
               A_C12_Vel_L_R_5)
          and then M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_5
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (P)
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
          and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0))
          and then M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel
          and then
            Close
              (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
               M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Steps_15,
               A_C12_Vel));
   --  Cm * T1 * (T1 + T2) * (89.0 * T1**2 + 89.0 * T1 * T2 + 60.0 * T1 * T3 + 24.0 * T1 * T4 + 22.0 * T2**2 + 30.0 *
   --    T2 * T3 + 12.0 * T2 * T4 + 6.0 * T3**2 + 12.0 * T3 * T4) / 12.0

   function X_C12_Dist_L_R_1 (A1 : Real) return Real
   is (390.0 * (A1 * A1 * A1));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_1);

   function M_C12_Dist_L_R_1 (A1 : Real) return Real
   is (390.0 * (A1 * A1 * A1));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_1);

   B_C12_Dist_L_R_1 : constant := 195.0 * 2.0**241;
   A_C12_Dist_L_R_1 : constant := 2.0**(-984);

   procedure Lemma_C12_Dist_L_R_1 (T1 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
        then
          In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (Times (T1, T1), T1))
          and then In_Range (Times (390.0, Times (Times (T1, T1), T1)))
          and then M_C12_Dist_L_R_1 (R (T1)) <= B_C12_Dist_L_R_1
          and then
            Close
              (X_C12_Dist_L_R_1 (R (T1)),
               Times (390.0, Times (Times (T1, T1), T1)),
               M_C12_Dist_L_R_1 (R (T1)),
               Steps_3,
               A_C12_Dist_L_R_1));
   --  390.0 * T1**3

   function X_C12_Dist_L_R_2 (A1, A2 : Real) return Real
   is (X_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_2);

   function M_C12_Dist_L_R_2 (A1, A2 : Real) return Real
   is (M_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_2);

   B_C12_Dist_L_R_2 : constant := 975.0 * 2.0**240;
   A_C12_Dist_L_R_2 : constant := 2.0**(-981);

   procedure Lemma_C12_Dist_L_R_2 (P, T1, T2 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Close (X_C12_Dist_L_R_1 (R (T1)), P, M_C12_Dist_L_R_1 (R (T1)), Steps_3, A_C12_Dist_L_R_1)
          and then M_C12_Dist_L_R_1 (R (T1)) <= B_C12_Dist_L_R_1
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (585.0, Times (T1, T1)))
          and then In_Range (T2)
          and then In_Range (Times (Times (585.0, Times (T1, T1)), T2))
          and then In_Range (Plus (P, Times (Times (585.0, Times (T1, T1)), T2)))
          and then M_C12_Dist_L_R_2 (R (T1), R (T2)) <= B_C12_Dist_L_R_2
          and then
            Close
              (X_C12_Dist_L_R_2 (R (T1), R (T2)),
               Plus (P, Times (Times (585.0, Times (T1, T1)), T2)),
               M_C12_Dist_L_R_2 (R (T1), R (T2)),
               Steps_4,
               A_C12_Dist_L_R_2));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2

   function X_C12_Dist_L_R_3 (A1, A2, A3 : Real) return Real
   is (X_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_3);

   function M_C12_Dist_L_R_3 (A1, A2, A3 : Real) return Real
   is (M_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_3);

   B_C12_Dist_L_R_3 : constant := 1277.0 * 2.0**240;
   A_C12_Dist_L_R_3 : constant := 2.0**(-979);

   procedure Lemma_C12_Dist_L_R_3 (P, T1, T2, T3 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then
            Close (X_C12_Dist_L_R_2 (R (T1), R (T2)), P, M_C12_Dist_L_R_2 (R (T1), R (T2)), Steps_4, A_C12_Dist_L_R_2)
          and then M_C12_Dist_L_R_2 (R (T1), R (T2)) <= B_C12_Dist_L_R_2
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (302.0, Times (T1, T1)))
          and then In_Range (T3)
          and then In_Range (Times (Times (302.0, Times (T1, T1)), T3))
          and then In_Range (Plus (P, Times (Times (302.0, Times (T1, T1)), T3)))
          and then M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C12_Dist_L_R_3
          and then
            Close
              (X_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Plus (P, Times (Times (302.0, Times (T1, T1)), T3)),
               M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Steps_5,
               A_C12_Dist_L_R_3));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3

   function X_C12_Dist_L_R_4 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_4);

   function M_C12_Dist_L_R_4 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_4);

   B_C12_Dist_L_R_4 : constant := 1469.0 * 2.0**240;
   A_C12_Dist_L_R_4 : constant := 2.0**(-977);

   procedure Lemma_C12_Dist_L_R_4 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               P,
               M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
               Steps_5,
               A_C12_Dist_L_R_3)
          and then M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C12_Dist_L_R_3
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (T1, T1))
          and then In_Range (Times (192.0, Times (T1, T1)))
          and then In_Range (T4)
          and then In_Range (Times (Times (192.0, Times (T1, T1)), T4))
          and then In_Range (Plus (P, Times (Times (192.0, Times (T1, T1)), T4)))
          and then M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_4
          and then
            Close
              (X_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (192.0, Times (T1, T1)), T4)),
               M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Steps_6,
               A_C12_Dist_L_R_4));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4

   function X_C12_Dist_L_R_5 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_5);

   function M_C12_Dist_L_R_5 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_5);

   B_C12_Dist_L_R_5 : constant := 881.0 * 2.0**241;
   A_C12_Dist_L_R_5 : constant := 2.0**(-912);

   procedure Lemma_C12_Dist_L_R_5 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
               Steps_6,
               A_C12_Dist_L_R_4)
          and then M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_4
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (293.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (Times (293.0, T1), Times (T2, T2)))
          and then In_Range (Plus (P, Times (Times (293.0, T1), Times (T2, T2))))
          and then M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_5
          and then
            Close
              (X_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (293.0, T1), Times (T2, T2))),
               M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Steps_7,
               A_C12_Dist_L_R_5));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2

   function X_C12_Dist_L_R_6 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_6);

   function M_C12_Dist_L_R_6 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_6);

   B_C12_Dist_L_R_6 : constant := 129.0 * 2.0**244;
   A_C12_Dist_L_R_6 : constant := 2.0**(-910);

   procedure Lemma_C12_Dist_L_R_6 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
               Steps_7,
               A_C12_Dist_L_R_5)
          and then M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_5
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (302.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (302.0, T1), T2))
          and then In_Range (T3)
          and then In_Range (Times (Times (Times (302.0, T1), T2), T3))
          and then In_Range (Plus (P, Times (Times (Times (302.0, T1), T2), T3)))
          and then M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_6
          and then
            Close
              (X_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (Times (302.0, T1), T2), T3)),
               M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
               Steps_8,
               A_C12_Dist_L_R_6));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3

   function X_C12_Dist_L_R_7 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_7);

   function M_C12_Dist_L_R_7 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_7);

   B_C12_Dist_L_R_7 : constant := 141.0 * 2.0**244;
   A_C12_Dist_L_R_7 : constant := 2.0**(-908);

   procedure Lemma_C12_Dist_L_R_7 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
               Steps_8,
               A_C12_Dist_L_R_6)
          and then M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_6
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (192.0, T1))
          and then In_Range (T2)
          and then In_Range (Times (Times (192.0, T1), T2))
          and then In_Range (T4)
          and then In_Range (Times (Times (Times (192.0, T1), T2), T4))
          and then In_Range (Plus (P, Times (Times (Times (192.0, T1), T2), T4)))
          and then M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_7
          and then
            Close
              (X_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (Times (192.0, T1), T2), T4)),
               M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
               Steps_9,
               A_C12_Dist_L_R_7));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4

   function X_C12_Dist_L_R_8 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_8);

   function M_C12_Dist_L_R_8 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_8);

   B_C12_Dist_L_R_8 : constant := 579.0 * 2.0**242;
   A_C12_Dist_L_R_8 : constant := 2.0**(-906);

   procedure Lemma_C12_Dist_L_R_8 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
               Steps_9,
               A_C12_Dist_L_R_7)
          and then M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_7
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (60.0, T1))
          and then In_Range (T3)
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (Times (60.0, T1), Times (T3, T3)))
          and then In_Range (Plus (P, Times (Times (60.0, T1), Times (T3, T3))))
          and then M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_8
          and then
            Close
              (X_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (60.0, T1), Times (T3, T3))),
               M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
               Steps_10,
               A_C12_Dist_L_R_8));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2

   function X_C12_Dist_L_R_9 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_9);

   function M_C12_Dist_L_R_9 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_9);

   B_C12_Dist_L_R_9 : constant := 609.0 * 2.0**242;
   A_C12_Dist_L_R_9 : constant := 2.0**(-904);

   procedure Lemma_C12_Dist_L_R_9 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
               Steps_10,
               A_C12_Dist_L_R_8)
          and then M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_8
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (120.0, T1))
          and then In_Range (T3)
          and then In_Range (Times (Times (120.0, T1), T3))
          and then In_Range (T4)
          and then In_Range (Times (Times (Times (120.0, T1), T3), T4))
          and then In_Range (Plus (P, Times (Times (Times (120.0, T1), T3), T4)))
          and then M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_9
          and then
            Close
              (X_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (Times (120.0, T1), T3), T4)),
               M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
               Steps_11,
               A_C12_Dist_L_R_9));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4

   function X_C12_Dist_L_R_10 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_10);

   function M_C12_Dist_L_R_10 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_10);

   B_C12_Dist_L_R_10 : constant := 615.0 * 2.0**242;
   A_C12_Dist_L_R_10 : constant := 2.0**(-902);

   procedure Lemma_C12_Dist_L_R_10 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
               Steps_11,
               A_C12_Dist_L_R_9)
          and then M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_9
        then
          In_Range (P)
          and then In_Range (T1)
          and then In_Range (Times (24.0, T1))
          and then In_Range (T4)
          and then In_Range (Times (T4, T4))
          and then In_Range (Times (Times (24.0, T1), Times (T4, T4)))
          and then In_Range (Plus (P, Times (Times (24.0, T1), Times (T4, T4))))
          and then M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_10
          and then
            Close
              (X_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (24.0, T1), Times (T4, T4))),
               M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
               Steps_12,
               A_C12_Dist_L_R_10));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2

   function X_C12_Dist_L_R_11 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_11);

   function M_C12_Dist_L_R_11 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_11);

   B_C12_Dist_L_R_11 : constant := 2509.0 * 2.0**240;
   A_C12_Dist_L_R_11 : constant := 2.0**(-900);

   procedure Lemma_C12_Dist_L_R_11 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
               Steps_12,
               A_C12_Dist_L_R_10)
          and then M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_10
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (Times (T2, T2), T2))
          and then In_Range (Times (49.0, Times (Times (T2, T2), T2)))
          and then In_Range (Plus (P, Times (49.0, Times (Times (T2, T2), T2))))
          and then M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_11
          and then
            Close
              (X_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (49.0, Times (Times (T2, T2), T2))),
               M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
               Steps_13,
               A_C12_Dist_L_R_11));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 * T2**3

   function X_C12_Dist_L_R_12 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_12);

   function M_C12_Dist_L_R_12 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_12);

   B_C12_Dist_L_R_12 : constant := 2585.0 * 2.0**240;
   A_C12_Dist_L_R_12 : constant := 2.0**(-898);

   procedure Lemma_C12_Dist_L_R_12 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
               Steps_13,
               A_C12_Dist_L_R_11)
          and then M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_11
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (76.0, Times (T2, T2)))
          and then In_Range (T3)
          and then In_Range (Times (Times (76.0, Times (T2, T2)), T3))
          and then In_Range (Plus (P, Times (Times (76.0, Times (T2, T2)), T3)))
          and then M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_12
          and then
            Close
              (X_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (76.0, Times (T2, T2)), T3)),
               M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
               Steps_14,
               A_C12_Dist_L_R_12));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3

   function X_C12_Dist_L_R_13 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_13);

   function M_C12_Dist_L_R_13 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_13);

   B_C12_Dist_L_R_13 : constant := 2633.0 * 2.0**240;
   A_C12_Dist_L_R_13 : constant := 2.0**(-896);

   procedure Lemma_C12_Dist_L_R_13 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
               Steps_14,
               A_C12_Dist_L_R_12)
          and then M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_12
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (T2, T2))
          and then In_Range (Times (48.0, Times (T2, T2)))
          and then In_Range (T4)
          and then In_Range (Times (Times (48.0, Times (T2, T2)), T4))
          and then In_Range (Plus (P, Times (Times (48.0, Times (T2, T2)), T4)))
          and then M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_13
          and then
            Close
              (X_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (48.0, Times (T2, T2)), T4)),
               M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
               Steps_15,
               A_C12_Dist_L_R_13));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4

   function X_C12_Dist_L_R_14 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_14);

   function M_C12_Dist_L_R_14 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_14);

   B_C12_Dist_L_R_14 : constant := 2663.0 * 2.0**240;
   A_C12_Dist_L_R_14 : constant := 2.0**(-894);

   procedure Lemma_C12_Dist_L_R_14 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
               Steps_15,
               A_C12_Dist_L_R_13)
          and then M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_13
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (30.0, T2))
          and then In_Range (T3)
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (Times (30.0, T2), Times (T3, T3)))
          and then In_Range (Plus (P, Times (Times (30.0, T2), Times (T3, T3))))
          and then M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_14
          and then
            Close
              (X_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (30.0, T2), Times (T3, T3))),
               M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
               Steps_16,
               A_C12_Dist_L_R_14));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2

   function X_C12_Dist_L_R_15 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_15);

   function M_C12_Dist_L_R_15 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_15);

   B_C12_Dist_L_R_15 : constant := 2723.0 * 2.0**240;
   A_C12_Dist_L_R_15 : constant := 2.0**(-892);

   procedure Lemma_C12_Dist_L_R_15 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
               Steps_16,
               A_C12_Dist_L_R_14)
          and then M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_14
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (60.0, T2))
          and then In_Range (T3)
          and then In_Range (Times (Times (60.0, T2), T3))
          and then In_Range (T4)
          and then In_Range (Times (Times (Times (60.0, T2), T3), T4))
          and then In_Range (Plus (P, Times (Times (Times (60.0, T2), T3), T4)))
          and then M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_15
          and then
            Close
              (X_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (Times (60.0, T2), T3), T4)),
               M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
               Steps_17,
               A_C12_Dist_L_R_15));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4

   function X_C12_Dist_L_R_16 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_16);

   function M_C12_Dist_L_R_16 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_16);

   B_C12_Dist_L_R_16 : constant := 2735.0 * 2.0**240;
   A_C12_Dist_L_R_16 : constant := 2.0**(-890);

   procedure Lemma_C12_Dist_L_R_16 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
               Steps_17,
               A_C12_Dist_L_R_15)
          and then M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_15
        then
          In_Range (P)
          and then In_Range (T2)
          and then In_Range (Times (12.0, T2))
          and then In_Range (T4)
          and then In_Range (Times (T4, T4))
          and then In_Range (Times (Times (12.0, T2), Times (T4, T4)))
          and then In_Range (Plus (P, Times (Times (12.0, T2), Times (T4, T4))))
          and then M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_16
          and then
            Close
              (X_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (12.0, T2), Times (T4, T4))),
               M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
               Steps_18,
               A_C12_Dist_L_R_16));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4 + 12.0 * T2 * T4**2

   function X_C12_Dist_L_R_17 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_17);

   function M_C12_Dist_L_R_17 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_17);

   B_C12_Dist_L_R_17 : constant := 2739.0 * 2.0**240;
   A_C12_Dist_L_R_17 : constant := 2.0**(-888);

   procedure Lemma_C12_Dist_L_R_17 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
               Steps_18,
               A_C12_Dist_L_R_16)
          and then M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_16
        then
          In_Range (P)
          and then In_Range (T3)
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (Times (T3, T3), T3))
          and then In_Range (Times (4.0, Times (Times (T3, T3), T3)))
          and then In_Range (Plus (P, Times (4.0, Times (Times (T3, T3), T3))))
          and then M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_17
          and then
            Close
              (X_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (4.0, Times (Times (T3, T3), T3))),
               M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
               Steps_19,
               A_C12_Dist_L_R_17));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4 + 12.0 * T2 * T4**2 +
   --    4.0 * T3**3

   function X_C12_Dist_L_R_18 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_18);

   function M_C12_Dist_L_R_18 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_18);

   B_C12_Dist_L_R_18 : constant := 2751.0 * 2.0**240;
   A_C12_Dist_L_R_18 : constant := 2.0**(-886);

   procedure Lemma_C12_Dist_L_R_18 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
               Steps_19,
               A_C12_Dist_L_R_17)
          and then M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_17
        then
          In_Range (P)
          and then In_Range (T3)
          and then In_Range (Times (T3, T3))
          and then In_Range (Times (12.0, Times (T3, T3)))
          and then In_Range (T4)
          and then In_Range (Times (Times (12.0, Times (T3, T3)), T4))
          and then In_Range (Plus (P, Times (Times (12.0, Times (T3, T3)), T4)))
          and then M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_18
          and then
            Close
              (X_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (12.0, Times (T3, T3)), T4)),
               M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
               Steps_20,
               A_C12_Dist_L_R_18));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4 + 12.0 * T2 * T4**2 +
   --    4.0 * T3**3 + 12.0 * T3**2 * T4

   function X_C12_Dist_L_R_19 (A1, A2, A3, A4 : Real) return Real
   is (X_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist_L_R_19);

   function M_C12_Dist_L_R_19 (A1, A2, A3, A4 : Real) return Real
   is (M_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist_L_R_19);

   B_C12_Dist_L_R_19 : constant := 2763.0 * 2.0**240;
   A_C12_Dist_L_R_19 : constant := 2.0**(-884);

   procedure Lemma_C12_Dist_L_R_19 (P, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
               Steps_20,
               A_C12_Dist_L_R_18)
          and then M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_18
        then
          In_Range (P)
          and then In_Range (T3)
          and then In_Range (Times (12.0, T3))
          and then In_Range (T4)
          and then In_Range (Times (T4, T4))
          and then In_Range (Times (Times (12.0, T3), Times (T4, T4)))
          and then In_Range (Plus (P, Times (Times (12.0, T3), Times (T4, T4))))
          and then M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_19
          and then
            Close
              (X_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
               Plus (P, Times (Times (12.0, T3), Times (T4, T4))),
               M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
               Steps_21,
               A_C12_Dist_L_R_19));
   --  390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 * T1 * T2**2 + 302.0 * T1
   --    * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 * T1 * T4**2 + 49.0 *
   --    T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4 + 12.0 * T2 * T4**2 +
   --    4.0 * T3**3 + 12.0 * T3**2 * T4 + 12.0 * T3 * T4**2

   function X_C12_Dist (C, A1, A2, A3, A4 : Real) return Real
   is (C * A1 * (A1 + A2) * X_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", X_C12_Dist);

   function M_C12_Dist (MC, A1, A2, A3, A4 : Real) return Real
   is (MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", M_C12_Dist);

   B_C12_Dist : constant := 921.0 * 2.0**478;
   A_C12_Dist : constant := 2.0**(-641);

   procedure Lemma_C12_Dist (P, Cm, T1, T2, T3, T4 : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
          and then Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then
            Close
              (X_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
               P,
               M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
               Steps_21,
               A_C12_Dist_L_R_19)
          and then M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_19
        then
          In_Range (Cm)
          and then In_Range (T1)
          and then In_Range (Times (Cm, T1))
          and then In_Range (T2)
          and then In_Range (Plus (T1, T2))
          and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
          and then In_Range (P)
          and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
          and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0))
          and then M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist
          and then
            Close
              (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0),
               M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Steps_26,
               A_C12_Dist));
   --  Cm * T1 * (T1 + T2) * (390.0 * T1**3 + 585.0 * T1**2 * T2 + 302.0 * T1**2 * T3 + 192.0 * T1**2 * T4 + 293.0 *
   --    T1 * T2**2 + 302.0 * T1 * T2 * T3 + 192.0 * T1 * T2 * T4 + 60.0 * T1 * T3**2 + 120.0 * T1 * T3 * T4 + 24.0 *
   --    T1 * T4**2 + 49.0 * T2**3 + 76.0 * T2**2 * T3 + 48.0 * T2**2 * T4 + 30.0 * T2 * T3**2 + 60.0 * T2 * T3 * T4 +
   --    12.0 * T2 * T4**2 + 4.0 * T3**3 + 12.0 * T3**2 * T4 + 12.0 * T3 * T4**2) / 24.0

   procedure Lemma_Checkpoint_4 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then abs Cm <= Crackle_Max
          and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
          and then
            Close (X_C4_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C4_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C4_Jerk)
          and then M_C4_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C4_Jerk
          and then
            Close
              (X_C4_Accel (R (Cm), R (T1), R (T2)), Acc, M_C4_Accel (abs R (Cm), R (T1), R (T2)), Steps_7, A_C4_Accel)
          and then M_C4_Accel (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel
          and then
            Close (X_C4_Vel (R (Cm), R (T1), R (T2)), Vel, M_C4_Vel (abs R (Cm), R (T1), R (T2)), Steps_9, A_C4_Vel)
          and then M_C4_Vel (abs R (Cm), R (T1), R (T2)) <= B_C4_Vel
          and then
            Close
              (X_C4_Dist (R (Cm), R (T1), R (T2)), Dist, M_C4_Dist (abs R (Cm), R (T1), R (T2)), Steps_12, A_C4_Dist)
          and then M_C4_Dist (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist
        then Checkpoint_Is_Tracked (0.0, Jr, Acc, Vel, Dist, Exact, 4));
   --  The values of Checkpoint_4 in Distance_At_Time, each bounded by the lemma of its expression,
   --  are a tracked state of weight one: the state of the exact ramp at the start of that stage.

   procedure Lemma_Checkpoint_8 (Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then abs Cm <= Crackle_Max
          and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
          and then
            Close
              (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
               Acc,
               M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_7,
               A_C8_Accel)
          and then M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Accel
          and then
            Close
              (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
               Vel,
               M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_12,
               A_C8_Vel)
          and then M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel
          and then
            Close
              (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
               Dist,
               M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_16,
               A_C8_Dist)
          and then M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Dist
        then Checkpoint_Is_Tracked (0.0, 0.0, Acc, Vel, Dist, Exact, 8));
   --  The values of Checkpoint_8 in Distance_At_Time, each bounded by the lemma of its expression,
   --  are a tracked state of weight one: the state of the exact ramp at the start of that stage.

   procedure Lemma_Checkpoint_12 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp)
   with
     Post =>
       (if Is_Phase_Time (T1)
          and then Is_Phase_Time (T2)
          and then Is_Phase_Time (T3)
          and then Is_Phase_Time (T4)
          and then abs Cm <= Crackle_Max
          and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
          and then
            Close
              (X_C12_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C12_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C12_Jerk)
          and then M_C12_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C12_Jerk
          and then
            Close
              (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
               Acc,
               M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
               Steps_8,
               A_C12_Accel)
          and then M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C12_Accel
          and then
            Close
              (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Vel,
               M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Steps_15,
               A_C12_Vel)
          and then M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel
          and then
            Close
              (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Dist,
               M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
               Steps_26,
               A_C12_Dist)
          and then M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist
        then Checkpoint_Is_Tracked (0.0, Jr, Acc, Vel, Dist, Exact, 12));
   --  The values of Checkpoint_12 in Distance_At_Time, each bounded by the lemma of its expression,
   --  are a tracked state of weight one: the state of the exact ramp at the start of that stage.

end Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints;
