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
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile. The
--  ghost code among them computes with exact rationals and would be far too slow to run.

--  How far Distance_At_Time is from the exact ramp, for specification and proof only.
--
--  Distance_At_Time of a ramp finds the stage of its time, forms the state at the start of that stage, and adds
--  the motion within the stage. The state is zero, or one of three closed forms (the checkpoints at the start of
--  stages 4, 8 and 12), taken through at most three complete stages by the same sums which Profile_Model.Advance
--  defines. This unit follows the rounding of those operations with the lemmas of Trajectory.Rounding.
--
--  Tracked says that five floating-point values are a state of the exact ramp to within a relative part U and an
--  absolute part which a weight W scales. The relative part is of the magnitude of the terms which each value is
--  a sum of, and those magnitudes are themselves a state: the one which the same operations give when every term
--  is replaced by its magnitude. Advancing through a stage adds eleven steps to the relative part and multiplies
--  the weight by four. A state starts with a weight of one and is advanced at most three times.
--
--  The lemmas state the floating-point expressions with the operations Times, Plus and Over below, which are the
--  operations of Trajectory.Profiles where their operands are within Rounding.Root. Evaluation.Stages restates the
--  bounds of the expressions as Profiles writes them.

with Prunt.Motion_Planner.Trajectory.Profile_Model;             use Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Derivatives;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;
use Prunt.Motion_Planner.Trajectory.Profile_Model.Motion;
with Prunt.Motion_Planner.Reals;                                use Prunt.Motion_Planner.Reals;
with Prunt.Motion_Planner.Trajectory.Rounding;                  use Prunt.Motion_Planner.Trajectory.Rounding;

package Prunt.Motion_Planner.Trajectory.Evaluation
  with SPARK_Mode => On, Ghost, Always_Terminates
is
   use type Prunt.Motion_Planner.Reals.Real;

   ------------------------------------------------------------------------------------------------------------------
   --  The limits within which the rounding of an evaluation is bounded
   ------------------------------------------------------------------------------------------------------------------

   Time_Limit : constant := 2.0**80;
   --  The largest phase time, in seconds.

   Offset_Limit : constant := 2.0**84;
   --  No time within a ramp of such phase times is larger: a ramp lasts fifteen phase times at most.

   Crackle_Limit : constant := 2.0**80;
   --  The largest crackle magnitude.

   Speed_Limit : constant := 2.0**400;
   --  The largest starting speed.

   Phase_Max   : constant Dimensioned_Float := 2#1.0#E80;
   Offset_Max  : constant Dimensioned_Float := 2#1.0#E84;
   Crackle_Max : constant Dimensioned_Float := 2#1.0#E80;
   Speed_Max   : constant Dimensioned_Float := 2#1.0#E400;
   --  The same limits as floating-point values, without a dimension, as the lemmas below take their arguments.

   function Is_Phase_Time (T : Dimensioned_Float) return Boolean
   is (T >= 0.0 and then T <= Phase_Max);

   function Is_Offset (T : Dimensioned_Float) return Boolean
   is (T >= 0.0 and then T <= Offset_Max);

   function Inputs_Bounded (T1, T2, T3, T4, Cm, Vs : Dimensioned_Float) return Boolean
   is (Is_Phase_Time (T1)
       and then Is_Phase_Time (T2)
       and then Is_Phase_Time (T3)
       and then Is_Phase_Time (T4)
       and then abs Cm <= Crackle_Max
       and then abs Vs <= Speed_Max);
   --  The phase times, the crackle and the starting speed of a ramp are within the limits.

   ------------------------------------------------------------------------------------------------------------------
   --  More rounded operations, and the inputs of an evaluation
   --
   --  These add to the lemmas of Trajectory.Rounding what the expressions of Distance_At_Time need: a division by
   --  one of its constants, a negation, and a bound restated with larger parts.
   ------------------------------------------------------------------------------------------------------------------

   Steps_1  : constant := 1.0 * Step;
   Steps_2  : constant := 2.0 * Step;
   Steps_3  : constant := 3.0 * Step;
   Steps_4  : constant := 4.0 * Step;
   Steps_5  : constant := 5.0 * Step;
   Steps_6  : constant := 6.0 * Step;
   Steps_7  : constant := 7.0 * Step;
   Steps_8  : constant := 8.0 * Step;
   Steps_9  : constant := 9.0 * Step;
   Steps_10 : constant := 10.0 * Step;
   Steps_11 : constant := 11.0 * Step;
   Steps_12 : constant := 12.0 * Step;
   Steps_13 : constant := 13.0 * Step;
   Steps_14 : constant := 14.0 * Step;
   Steps_15 : constant := 15.0 * Step;
   Steps_16 : constant := 16.0 * Step;
   Steps_17 : constant := 17.0 * Step;
   Steps_18 : constant := 18.0 * Step;
   Steps_19 : constant := 19.0 * Step;
   Steps_20 : constant := 20.0 * Step;
   Steps_21 : constant := 21.0 * Step;
   Steps_22 : constant := 22.0 * Step;
   Steps_23 : constant := 23.0 * Step;
   Steps_24 : constant := 24.0 * Step;
   Steps_25 : constant := 25.0 * Step;
   Steps_26 : constant := 26.0 * Step;
   Steps_27 : constant := 27.0 * Step;
   Steps_28 : constant := 28.0 * Step;
   Steps_29 : constant := 29.0 * Step;
   Steps_30 : constant := 30.0 * Step;
   Steps_31 : constant := 31.0 * Step;
   Steps_32 : constant := 32.0 * Step;
   --  The relative part of a bound after so many rounded operations.

   procedure Lemma_Over_2 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A) and then UQ >= U + Step and then AQ >= A + Eta,
     Post =>
       Close (X / 2.0, F / 2.0, M / 2.0, UQ, AQ)
       and then M / 2.0 <= B / 2.0
       and then (if Within_Limits (M / 2.0, B / 2.0, UQ, AQ) then In_Range (F / 2.0));

   procedure Lemma_Over_6 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A) and then UQ >= U + Step and then AQ >= A + Eta,
     Post =>
       Close (X / 6.0, F / 6.0, M / 6.0, UQ, AQ)
       and then M / 6.0 <= B / 6.0
       and then (if Within_Limits (M / 6.0, B / 6.0, UQ, AQ) then In_Range (F / 6.0));

   procedure Lemma_Over_12 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A) and then UQ >= U + Step and then AQ >= A + Eta,
     Post =>
       Close (X / 12.0, F / 12.0, M / 12.0, UQ, AQ)
       and then M / 12.0 <= B / 12.0
       and then (if Within_Limits (M / 12.0, B / 12.0, UQ, AQ) then In_Range (F / 12.0));

   procedure Lemma_Over_24 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A) and then UQ >= U + Step and then AQ >= A + Eta,
     Post =>
       Close (X / 24.0, F / 24.0, M / 24.0, UQ, AQ)
       and then M / 24.0 <= B / 24.0
       and then (if Within_Limits (M / 24.0, B / 24.0, UQ, AQ) then In_Range (F / 24.0));

   procedure Lemma_Over_120 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A) and then UQ >= U + Step and then AQ >= A + Eta,
     Post =>
       Close (X / 120.0, F / 120.0, M / 120.0, UQ, AQ)
       and then M / 120.0 <= B / 120.0
       and then (if Within_Limits (M / 120.0, B / 120.0, UQ, AQ) then In_Range (F / 120.0));
   --  A value of either sign over a constant, taken as rounded.

   procedure Lemma_Negate (X : Real; F : Dimensioned_Float; M, B, U, A : Real)
   with
     Pre  => Close (X, F, M, U, A) and then Within_Limits (M, B, U, A),
     Post => In_Range (-F) and then Close (0.0 - X, -F, M, U, A);
   --  The opposite of a value, which is exact.

   procedure Lemma_Weaken (X : Real; F : Dimensioned_Float; M, U, A, UW, AW : Real)
   with Pre => Close (X, F, M, U, A) and then U <= UW and then A <= AW, Post => Close (X, F, M, UW, AW);
   --  A bound with larger relative and absolute parts.

   procedure Lemma_Phase_Time (T : Dimensioned_Float)
   with
     Post =>
       (if Is_Phase_Time (T)
        then
          In_Range (T) and then R (T) >= 0.0 and then R (T) <= Time_Limit and then Close (R (T), T, R (T), 0.0, 0.0));
   --  A phase time is exact, and is its own magnitude.

   procedure Lemma_Crackle (Cm : Dimensioned_Float)
   with
     Post =>
       (if abs Cm <= Crackle_Max
        then In_Range (Cm) and then abs R (Cm) <= Crackle_Limit and then Close (R (Cm), Cm, abs R (Cm), 0.0, 0.0));
   --  So is the crackle, which may have either sign.

   ------------------------------------------------------------------------------------------------------------------
   --  The motion within a stage, as the evaluation nests it
   --
   --  Each function is a term of Profile_Model.Advance: what a time D of constant crackle C adds to a quantity
   --  whose derivatives were Vel, Acc, Jerk and Snap at its start.
   ------------------------------------------------------------------------------------------------------------------

   --  A proof which only passes these terms on has no use for their expressions, which are not linear, so they
   --  are hidden from the provers. The proofs which need them say so.

   function Local_Snap (C, D : Real) return Real
   is (D * C);
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Local_Snap);

   function Local_Jerk (Snap, C, D : Real) return Real
   is (D * (Snap + D * C / 2.0));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Local_Jerk);

   function Local_Accel (Jerk, Snap, C, D : Real) return Real
   is (D * (Jerk + D * (Snap / 2.0 + D * C / 6.0)));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Local_Accel);

   function Local_Vel (Acc, Jerk, Snap, C, D : Real) return Real
   is (D * (Acc + D * (Jerk / 2.0 + D * (Snap / 6.0 + D * C / 24.0))));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Local_Vel);

   function Local_Dist (Vel, Acc, Jerk, Snap, C, D : Real) return Real
   is (D * (Vel + D * (Acc / 2.0 + D * (Jerk / 6.0 + D * (Snap / 24.0 + D * C / 120.0)))));
   pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Local_Dist);

   procedure Lemma_Advance_Is_Nested (From : State; C, D : Real)
   with
     Post =>
       Advance (From, C, D).Snap = From.Snap + Local_Snap (C, D)
       and then Advance (From, C, D).Jerk = From.Jerk + Local_Jerk (From.Snap, C, D)
       and then Advance (From, C, D).Accel = From.Accel + Local_Accel (From.Jerk, From.Snap, C, D)
       and then Advance (From, C, D).Vel = From.Vel + Local_Vel (From.Accel, From.Jerk, From.Snap, C, D)
       and then Advance (From, C, D).Dist = From.Dist + Local_Dist (From.Vel, From.Accel, From.Jerk, From.Snap, C, D);
   --  The nested forms are the polynomials of Profile_Model.Advance.

   ------------------------------------------------------------------------------------------------------------------
   --  Floating-point values which are a state of the exact ramp, to within rounding
   ------------------------------------------------------------------------------------------------------------------

   Slack_Limit : constant := 100.0 * Step;
   --  The largest relative part of a tracked state.

   Weight_Limit : constant := 64.0;
   --  The largest weight of a tracked state: one, times four for each of three stages.

   Bound_Snap  : constant := 2.0**160;
   Bound_Jerk  : constant := 2.0**241;
   Bound_Accel : constant := 2.0**323;
   Bound_Vel   : constant := 2.0**406;
   Bound_Dist  : constant := 2.0**488;
   --  What the magnitudes of the terms of a state of weight one do not exceed: the largest crackle and one, two,
   --  eight, 64 and 256 times a power of the largest phase time. A checkpoint is within them, and a state
   --  advanced through a stage is within four times what it was within.

   Residue_Snap  : constant := 2.0**(-990);
   Residue_Jerk  : constant := 2.0**(-902);
   Residue_Accel : constant := 2.0**(-814);
   Residue_Vel   : constant := 2.0**(-726);
   Residue_Dist  : constant := 2.0**(-638);
   --  The absolute parts of the bounds of a state of weight one: where a product was too small to be normal,
   --  carried through the largest magnitudes of the factors which it was then multiplied by.

   function Tracked (Sn, Jr, Acc, Vel, Dist : Dimensioned_Float; X, M : State; U, W : Real) return Boolean
   is (U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (X.Snap, Sn, M.Snap, U, W * Residue_Snap)
       and then M.Snap <= W * Bound_Snap
       and then Close (X.Jerk, Jr, M.Jerk, U, W * Residue_Jerk)
       and then M.Jerk <= W * Bound_Jerk
       and then Close (X.Accel, Acc, M.Accel, U, W * Residue_Accel)
       and then M.Accel <= W * Bound_Accel
       and then Close (X.Vel, Vel, M.Vel, U, W * Residue_Vel)
       and then M.Vel <= W * Bound_Vel
       and then Close (X.Dist, Dist, M.Dist, U, W * Residue_Dist)
       and then M.Dist <= W * Bound_Dist);
   --  The floating-point values are the state X of an exact ramp, each to within U times the magnitude in M of
   --  the terms which it is a sum of, plus W times its residue.

   Zero : constant State := (Snap => 0.0, Jerk => 0.0, Accel => 0.0, Vel => 0.0, Dist => 0.0);

   procedure Lemma_Zero_Is_Tracked
   with Post => Tracked (0.0, 0.0, 0.0, 0.0, 0.0, Zero, Zero, 0.0, 1.0);
   --  A ramp starts from the zero state, which the evaluation has exactly.

   ------------------------------------------------------------------------------------------------------------------
   --  The motion within a stage, rounded
   --
   --  DT is the time into the stage and Cr its crackle, both exact. The other values are those of a tracked state.
   ------------------------------------------------------------------------------------------------------------------

   Slack_Local_Snap  : constant := 1.0 * Step;
   Slack_Local_Jerk  : constant := 4.0 * Step;
   Slack_Local_Accel : constant := 6.0 * Step;
   Slack_Local_Vel   : constant := 8.0 * Step;
   Slack_Local_Dist  : constant := 10.0 * Step;
   --  What the nested evaluation of each local term adds to the relative part of the bound of the state.

   Residue_Local_Snap  : constant := 2.0**(-1074);
   Residue_Local_Jerk  : constant := 2.0**(-903);
   Residue_Local_Accel : constant := 2.0**(-815);
   Residue_Local_Vel   : constant := 2.0**(-727);
   Residue_Local_Dist  : constant := 2.0**(-639);
   --  The absolute parts of the bounds of the local terms of a state of weight one.

   Bound_Local_Dist : constant := 2.0**499;
   --  No local distance term of a tracked state has a larger magnitude.

   function Stage_Inputs_OK (DT, Cr : Dimensioned_Float; Limit : Real) return Boolean
   is (DT >= 0.0 and then R (DT) <= Limit and then abs R (Cr) <= Crackle_Limit);

   --  The floating-point expressions of the lemmas are written with the three functions below, each one
   --  operation of operands which are within Rounding.Root. A check on an operation then asks only for bounds of
   --  its operands, which a lemma has stated, and is not a question about the arithmetic of a long expression.
   --  Each function is its operation, so the expressions are those of Trajectory.Profiles.

   function Plus (X, Y : Dimensioned_Float) return Dimensioned_Float
   is (X + Y)
   with Pre => In_Range (X) and then In_Range (Y);

   function Times (X, Y : Dimensioned_Float) return Dimensioned_Float
   is (X * Y)
   with Pre => In_Range (X) and then In_Range (Y);

   function Over (X, K : Dimensioned_Float) return Dimensioned_Float
   is (X / K)
   with Pre => In_Range (X) and then K >= 1.0, Post => In_Range (Over'Result);

   --  The functions below say that no operation of the expression of a local term overflows: each operand of
   --  each product and sum is within Rounding.Root. A lemma which states a bound of such an expression states
   --  this first, so that the expression may be written.

   function Snap_Chain (DT, Cr : Dimensioned_Float) return Boolean
   is (In_Range (DT) and then In_Range (Cr) and then In_Range (Times (DT, Cr)));

   function Jerk_Chain (Sn, DT, Cr : Dimensioned_Float) return Boolean
   is (Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Plus (Sn, Over (Times (DT, Cr), 2.0)))
       and then In_Range (Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))));

   function Accel_Chain (Jr, Sn, DT, Cr : Dimensioned_Float) return Boolean
   is (Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Jr)
       and then In_Range (Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))
       and then In_Range (Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))
       and then In_Range (Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))
       and then In_Range (Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))));

   function Vel_Chain (Acc, Jr, Sn, DT, Cr : Dimensioned_Float) return Boolean
   is (Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Jr)
       and then In_Range (Acc)
       and then In_Range (Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))
       and then In_Range (Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))
       and then In_Range (Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))))
       and then
         In_Range (Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))))
       and then
         In_Range
           (Plus
              (Acc, Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))))))
       and then
         In_Range
           (Times
              (DT,
               Plus
                 (Acc,
                  Times
                    (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))))))));

   function Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr : Dimensioned_Float) return Boolean
   is (Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Jr)
       and then In_Range (Acc)
       and then In_Range (Vel)
       and then In_Range (Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))
       and then In_Range (Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))
       and then In_Range (Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))
       and then
         In_Range (Times (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))
       and then
         In_Range
           (Plus
              (Over (Acc, 2.0),
               Times (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))))
       and then
         In_Range
           (Times
              (DT,
               Plus
                 (Over (Acc, 2.0),
                  Times
                    (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))))
       and then
         In_Range
           (Plus
              (Vel,
               Times
                 (DT,
                  Plus
                    (Over (Acc, 2.0),
                     Times
                       (DT,
                        Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))))))
       and then
         In_Range
           (Times
              (DT,
               Plus
                 (Vel,
                  Times
                    (DT,
                     Plus
                       (Over (Acc, 2.0),
                        Times
                          (DT,
                           Plus
                             (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))))))));

   procedure Lemma_Local_Snap (DT, Cr : Dimensioned_Float)
   with
     Pre  => Stage_Inputs_OK (DT, Cr, Offset_Limit),
     Post =>
       Snap_Chain (DT, Cr)
       and then
         Close
           (Local_Snap (R (Cr), R (DT)),
            Times (DT, Cr),
            Local_Snap (abs R (Cr), R (DT)),
            Slack_Local_Snap,
            Residue_Local_Snap);

   procedure Lemma_Local_Jerk (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real)
   with
     Pre  =>
       Stage_Inputs_OK (DT, Cr, Offset_Limit)
       and then U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (XS, Sn, MS, U, W * Residue_Snap)
       and then MS <= W * Bound_Snap,
     Post =>
       Jerk_Chain (Sn, DT, Cr)
       and then
         Close
           (Local_Jerk (XS, R (Cr), R (DT)),
            Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))),
            Local_Jerk (MS, abs R (Cr), R (DT)),
            U + Slack_Local_Jerk,
            W * Residue_Local_Jerk);

   procedure Lemma_Local_Accel (Jr, Sn, DT, Cr : Dimensioned_Float; XJ, XS, MJ, MS, U, W : Real)
   with
     Pre  =>
       Stage_Inputs_OK (DT, Cr, Offset_Limit)
       and then U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (XJ, Jr, MJ, U, W * Residue_Jerk)
       and then MJ <= W * Bound_Jerk
       and then Close (XS, Sn, MS, U, W * Residue_Snap)
       and then MS <= W * Bound_Snap,
     Post =>
       Accel_Chain (Jr, Sn, DT, Cr)
       and then
         Close
           (Local_Accel (XJ, XS, R (Cr), R (DT)),
            Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))),
            Local_Accel (MJ, MS, abs R (Cr), R (DT)),
            U + Slack_Local_Accel,
            W * Residue_Local_Accel);

   procedure Lemma_Local_Vel (Acc, Jr, Sn, DT, Cr : Dimensioned_Float; XA, XJ, XS, MA, MJ, MS, U, W : Real)
   with
     Pre  =>
       Stage_Inputs_OK (DT, Cr, Offset_Limit)
       and then U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (XA, Acc, MA, U, W * Residue_Accel)
       and then MA <= W * Bound_Accel
       and then Close (XJ, Jr, MJ, U, W * Residue_Jerk)
       and then MJ <= W * Bound_Jerk
       and then Close (XS, Sn, MS, U, W * Residue_Snap)
       and then MS <= W * Bound_Snap,
     Post =>
       Vel_Chain (Acc, Jr, Sn, DT, Cr)
       and then
         Close
           (Local_Vel (XA, XJ, XS, R (Cr), R (DT)),
            Times
              (DT,
               Plus
                 (Acc,
                  Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))))),
            Local_Vel (MA, MJ, MS, abs R (Cr), R (DT)),
            U + Slack_Local_Vel,
            W * Residue_Local_Vel);

   procedure Lemma_Local_Dist
     (Vel, Acc, Jr, Sn, DT, Cr : Dimensioned_Float; XV, XA, XJ, XS, MV, MA, MJ, MS, U, W : Real)
   with
     Pre  =>
       Stage_Inputs_OK (DT, Cr, Offset_Limit)
       and then U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (XV, Vel, MV, U, W * Residue_Vel)
       and then MV <= W * Bound_Vel
       and then Close (XA, Acc, MA, U, W * Residue_Accel)
       and then MA <= W * Bound_Accel
       and then Close (XJ, Jr, MJ, U, W * Residue_Jerk)
       and then MJ <= W * Bound_Jerk
       and then Close (XS, Sn, MS, U, W * Residue_Snap)
       and then MS <= W * Bound_Snap,
     Post =>
       Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr)
       and then
         Close
           (Local_Dist (XV, XA, XJ, XS, R (Cr), R (DT)),
            Times
              (DT,
               Plus
                 (Vel,
                  Times
                    (DT,
                     Plus
                       (Over (Acc, 2.0),
                        Times
                          (DT,
                           Plus
                             (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))))),
            Local_Dist (MV, MA, MJ, MS, abs R (Cr), R (DT)),
            U + Slack_Local_Dist,
            W * Residue_Local_Dist)
       and then Local_Dist (MV, MA, MJ, MS, abs R (Cr), R (DT)) <= Bound_Local_Dist;

   function Stage_OK (DT, Cr : Dimensioned_Float) return Boolean
   is (Stage_Inputs_OK (DT, Cr, Time_Limit));
   --  DT and Cr are the duration and the crackle of a complete stage.

   function Is_Crackle (Cr : Dimensioned_Float) return Boolean
   is (abs R (Cr) <= Crackle_Limit);

   function Offset_OK (DT, Cr : Dimensioned_Float) return Boolean
   is (Stage_Inputs_OK (DT, Cr, Offset_Limit));
   --  DT and Cr are a time into a stage and its crackle.

   function Phase_OK (T, Cm : Dimensioned_Float) return Boolean
   is (Stage_OK (T, Cm) and then Stage_OK (T, -Cm) and then Stage_OK (T, 0.0));
   --  T is a phase time and Cm the crackle of a ramp: a stage has that time and that crackle, its opposite or
   --  none.

   procedure Lemma_Inputs (T1, T2, T3, T4, Cm, Vs : Dimensioned_Float)
   with
     Post =>
       (if Inputs_Bounded (T1, T2, T3, T4, Cm, Vs)
        then
          Phase_OK (T1, Cm)
          and then Phase_OK (T2, Cm)
          and then Phase_OK (T3, Cm)
          and then Phase_OK (T4, Cm)
          and then abs R (Vs) <= Speed_Limit);
   --  The limits on floating-point values are the limits on the reals which they denote.

   procedure Lemma_Offset (T, DT, Cr : Dimensioned_Float)
   with
     Post =>
       (if DT >= 0.0 and then DT <= T and then Is_Offset (T) and then Is_Crackle (Cr)
        then R (T) <= Offset_Limit and then Offset_OK (DT, Cr));
   --  A time into a stage is at most the time into the ramp.

   function Local_Vel_Is_Close (LV, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real) return Boolean
   is (Close
         (Local_Vel (X.Accel, X.Jerk, X.Snap, R (Cr), R (DT)),
          LV,
          Local_Vel (M.Accel, M.Jerk, M.Snap, abs R (Cr), R (DT)),
          U + Slack_Local_Vel,
          W * Residue_Local_Vel));
   --  LV is the local velocity term of the state X, as rounded from a state which is tracked with U and W.

   function Local_Dist_Is_Close (LD, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real) return Boolean
   is (Close
         (Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, R (Cr), R (DT)),
          LD,
          Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs R (Cr), R (DT)),
          U + Slack_Local_Dist,
          W * Residue_Local_Dist)
       and then Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, abs R (Cr), R (DT)) <= Bound_Local_Dist);
   --  LD is the local distance term of the state X, likewise.

   procedure Lemma_Local_Vel_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Post =>
       (if Offset_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
        then
          Vel_Chain (Acc, Jr, Sn, DT, Cr)
          and then
            Local_Vel_Is_Close
              (Times
                 (DT,
                  Plus
                    (Acc,
                     Times
                       (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0))))))),
               DT,
               Cr,
               X,
               M,
               U,
               W));
   --  The expression of Local_Velocity in Distance_At_Time.

   procedure Lemma_Local_Dist_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Post =>
       (if Offset_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
        then
          Dist_Chain (Vel, Acc, Jr, Sn, DT, Cr)
          and then
            Local_Dist_Is_Close
              (Times
                 (DT,
                  Plus
                    (Vel,
                     Times
                       (DT,
                        Plus
                          (Over (Acc, 2.0),
                           Times
                             (DT,
                              Plus
                                (Over (Jr, 6.0),
                                 Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0))))))))),
               DT,
               Cr,
               X,
               M,
               U,
               W));
   --  The expression of Local_Distance in Distance_At_Time.

   ------------------------------------------------------------------------------------------------------------------
   --  A state advanced through a complete stage
   ------------------------------------------------------------------------------------------------------------------

   Slack_Advance : constant := 11.0 * Step;
   --  What a stage adds to the relative part of the bound of a state.

   Weight_Advance : constant := 4.0;
   --  What a stage multiplies the weight of a state by.

   function Can_Advance (U, W : Real) return Boolean
   is (U + Slack_Advance <= Slack_Limit and then Weight_Advance * W <= Weight_Limit);

   function Advanced_Slack (U : Real) return Real
   is (U + Slack_Advance);

   function Advanced_Weight (W : Real) return Real
   is (Weight_Advance * W);
   --  The relative part and the weight of a state after one more stage.

   function Advance_Is_Tracked
     (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, LD : Dimensioned_Float; X, M : State; U, W : Real) return Boolean
   is (Stage_OK (DT, Cr)
       and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
       and then Can_Advance (U, W)
       and then Local_Vel_Is_Close (LV, DT, Cr, X, M, U, W)
       and then Local_Dist_Is_Close (LD, DT, Cr, X, M, U, W));
   --  A tracked state, a stage which it can be advanced through, and its local velocity and distance over it.

   procedure Lemma_Advance (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, LD : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Post =>
       (if Advance_Is_Tracked (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, LD, X, M, U, W)
        then
          Jerk_Chain (Sn, DT, Cr)
          and then Accel_Chain (Jr, Sn, DT, Cr)
          and then In_Range (Acc)
          and then In_Range (Vel)
          and then In_Range (LV)
          and then In_Range (Dist)
          and then In_Range (LD)
          and then
            Tracked
              (Plus (Sn, Times (DT, Cr)),
               Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))),
               Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))),
               Plus (Vel, LV),
               Plus (Dist, LD),
               Advance (X, R (Cr), R (DT)),
               Advance (M, abs R (Cr), R (DT)),
               Advanced_Slack (U),
               Advanced_Weight (W)));
   --  The sums of a tracked state and its local terms over a complete stage, as Advance in Distance_At_Time
   --  writes them, are the state at the end of the stage, tracked with a larger relative part and weight. LV and
   --  LD are the local velocity and distance, which the code has from functions.

   ------------------------------------------------------------------------------------------------------------------
   --  The states which the evaluation starts from, and the magnitudes of their terms
   ------------------------------------------------------------------------------------------------------------------

   function Is_Checkpoint (Boundary : Boundary_Index) return Boolean
   is (Boundary in 1 | 4 | 8 | 12);
   --  The boundaries at which Distance_At_Time has the state in closed form.

   function Base (Stage : Stage_Index) return Boundary_Index
   is (if Stage <= 3 then 1 elsif Stage <= 7 then 4 elsif Stage <= 11 then 8 else 12);
   --  The checkpoint which the state at the start of a stage is advanced from.

   function Checkpoint_12_Accel (R : Ramp) return Real
   is (R.C * R.T1 * (R.T1 + R.T2) * (2.0 * R.T1 + R.T2 + 2.0 * R.T3) / 2.0);
   --  The acceleration at the start of stage 12, as Distance_At_Time writes it.

   function Checkpoint (R : Ramp; Boundary : Boundary_Index) return State
   is (case Boundary is
         when 4      =>
           (Snap  => 0.0,
            Jerk  => First_Half_Jerk (R, 4),
            Accel => First_Half_Accel (R, 4),
            Vel   => Checkpoint_4_Vel (R),
            Dist  => Checkpoint_4_Dist (R)),
         when 8      =>
           (Snap  => 0.0,
            Jerk  => 0.0,
            Accel => First_Half_Accel (R, 8),
            Vel   => Checkpoint_8_Vel (R),
            Dist  => Checkpoint_8_Dist (R)),
         when 12     =>
           (Snap  => 0.0,
            Jerk  => 0.0 - First_Half_Jerk (R, 4),
            Accel => Checkpoint_12_Accel (R),
            Vel   => Checkpoint_12_Vel (R),
            Dist  => Checkpoint_12_Dist (R)),
         when others => Zero)
   with Pre => Is_Checkpoint (Boundary);
   --  The closed forms of Distance_At_Time, which leave out the starting velocity.

   procedure Lemma_Checkpoint_Is_Start (R : Ramp; Boundary : Boundary_Index)
   with
     Pre  => Is_Checkpoint (Boundary) and then R.Vs = 0.0,
     Post => Start_State (R, Boundary) = Checkpoint (R, Boundary);
   --  For a ramp from rest they are the state of the exact ramp.

   function Magnitudes (R : Ramp) return Ramp
   is ((T1 => R.T1, T2 => R.T2, T3 => R.T3, T4 => R.T4, C => abs R.C, Vs => 0.0));
   --  The ramp with the magnitude of the crackle of R, from rest.

   function Checkpoint_Magnitude (R : Ramp; Boundary : Boundary_Index) return State
   is (if Boundary = 12
       then
         (Snap  => 0.0,
          Jerk  => First_Half_Jerk (Magnitudes (R), 4),
          Accel => Checkpoint_12_Accel (Magnitudes (R)),
          Vel   => Checkpoint_12_Vel (Magnitudes (R)),
          Dist  => Checkpoint_12_Dist (Magnitudes (R)))
       else Checkpoint (Magnitudes (R), Boundary))
   with Pre => Is_Checkpoint (Boundary);
   --  The magnitudes of the terms of a checkpoint. Every closed form is a product of the crackle and sums of
   --  products of phase times, so its terms have the magnitude of the closed form of the ramp with the magnitude
   --  of the crackle.

   function Magnitude_Start (R : Ramp; Boundary : Boundary_Index) return State
   is (if Is_Checkpoint (Boundary)
       then Checkpoint_Magnitude (R, Boundary)
       else
         Advance
           (Magnitude_Start (R, Boundary - 1), abs Stage_Crackle (R, Boundary - 1), Stage_Time (R, Boundary - 1)))
   with Subprogram_Variant => (Decreases => Boundary);
   --  The magnitudes of the terms of the state which Distance_At_Time forms at the start of a stage: those of the
   --  checkpoint which it starts from, advanced through the stages after it with the magnitude of their crackle.

   function At_Start (X, M : State; R : Ramp; Boundary : Boundary_Index) return Boolean
   is (X = Start_State (R, Boundary) and then M = Magnitude_Start (R, Boundary));
   --  X is the state of the exact ramp at a boundary, and M the magnitudes of the terms which Distance_At_Time
   --  sums it from.

   function Is_Stage (Exact : Ramp; Boundary : Boundary_Index; Cr, DT : Dimensioned_Float) return Boolean
   is (Boundary <= 15
       and then not Is_Checkpoint (Boundary + 1)
       and then R (Cr) = Stage_Crackle (Exact, Boundary)
       and then R (DT) = Stage_Time (Exact, Boundary));
   --  Cr and DT are the crackle and the duration of the stage which starts at a boundary, and Distance_At_Time
   --  does not have the state at the end of that stage in closed form.

   procedure Lemma_Next_Start (X, M : State; Exact : Ramp; Boundary : Boundary_Index; Cr, DT : Dimensioned_Float)
   with
     Post =>
       (if At_Start (X, M, Exact, Boundary) and then Is_Stage (Exact, Boundary, Cr, DT)
        then At_Start (Advance (X, R (Cr), R (DT)), Advance (M, abs R (Cr), R (DT)), Exact, Boundary + 1));
   --  Advancing through a stage takes the state at its start, and the magnitudes of its terms, to those at the
   --  start of the next stage.

   procedure Lemma_Zero_Is_Start (Exact : Ramp)
   with Post => (if Exact.Vs = 0.0 then At_Start (Zero, Zero, Exact, 1));
   --  A ramp from rest starts from the zero state.

   function Distance_Magnitude (R : Ramp; Stage : Stage_Index; DT : Real) return Real
   is (Advance (Magnitude_Start (R, Stage), abs Stage_Crackle (R, Stage), DT).Dist);
   --  The magnitude of the terms of the distance of a ramp from rest at the time DT into a stage, as
   --  Distance_At_Time evaluates it.

   Slack_Checkpoint : constant := 50.0 * Step;
   --  The largest relative part of the bound of a checkpoint.

   function Checkpoint_Slack return Real
   is (Slack_Checkpoint);

   function Is_Checkpoint_State (X, M : State; U, W : Real; Exact : Ramp; Boundary : Boundary_Index) return Boolean
   is (X = Checkpoint (Exact, Boundary)
       and then M = Checkpoint_Magnitude (Exact, Boundary)
       and then U = Slack_Checkpoint
       and then W = 1.0
       and then At_Start (X, M, Exact, Boundary))
   with Pre => Is_Checkpoint (Boundary);
   --  X and M are a checkpoint and the magnitudes of its terms, and U and W the relative part and the weight
   --  with which Distance_At_Time has it.

   function Level (U, W : Real; Stages : Natural) return Boolean
   is (case Stages is
         when 0      => U <= Slack_Checkpoint and then W <= 1.0,
         when 1      => U <= Slack_Checkpoint + Slack_Advance and then W <= 4.0,
         when 2      => U <= Slack_Checkpoint + 2.0 * Slack_Advance and then W <= 16.0,
         when others => U <= Slack_Checkpoint + 3.0 * Slack_Advance and then W <= 64.0);
   --  The relative part and the weight of a checkpoint which has been advanced through so many stages.

   procedure Lemma_Level_Kept (U, W : Real; Stages : Natural)
   with Post => (if Stages <= 2 and then Level (U, W, Stages) then Level (U, W, Stages + 1));
   --  A state which was not advanced is as one which was.

   procedure Lemma_Level (U, W : Real; Stages : Natural)
   with
     Post =>
       (if Level (U, W, Stages) and then Stages <= 2
        then Can_Advance (U, W) and then Level (Advanced_Slack (U), Advanced_Weight (W), Stages + 1));
   --  A checkpoint advanced through fewer than three stages can be advanced through one more.

   ------------------------------------------------------------------------------------------------------------------
   --  The distance at a time
   ------------------------------------------------------------------------------------------------------------------

   Slack_Travel : constant := 11.0 * Step;
   --  What the last two sums and the local distance add to the relative part of the bound of the state.

   Residue_Travel : constant := 2.0**(-628);
   --  The absolute part of the bound of a distance.

   Distance_Slack : constant := 2.0**(-42);
   --  How far, relative to the magnitude of its terms, a distance is from the exact distance: more than the
   --  relative part of a checkpoint which has been advanced through three stages, and of the travel after that.

   Distance_Residue : constant := 2.0**(-620);
   --  How far it is beyond that, in millimetres.

   procedure Lemma_Travel (Vs, T, Dist, LD : Dimensioned_Float; XD, XL, MD, ML, U, W : Real)
   with
     Pre  =>
       abs R (Vs) <= Speed_Limit
       and then T >= 0.0
       and then R (T) <= Offset_Limit
       and then U >= 0.0
       and then U <= Slack_Limit
       and then W >= 1.0
       and then W <= Weight_Limit
       and then Close (XD, Dist, MD, U, W * Residue_Dist)
       and then MD <= W * Bound_Dist
       and then Close (XL, LD, ML, U + Slack_Local_Dist, W * Residue_Local_Dist)
       and then ML <= Bound_Local_Dist,
     Post =>
       In_Range (Vs)
       and then In_Range (T)
       and then In_Range (Times (Vs, T))
       and then In_Range (Dist)
       and then In_Range (Plus (Times (Vs, T), Dist))
       and then In_Range (LD)
       and then
         Close
           (R (Vs) * R (T) + XD + XL,
            Plus (Plus (Times (Vs, T), Dist), LD),
            abs R (Vs) * R (T) + MD + ML,
            U + Slack_Travel,
            Residue_Travel);
   --  Travel at the starting speed, the distance of the state at the start of the stage, and the local distance.

   function Distance_Is_Tracked
     (Vs, T, Sn, Jr, Acc, Vel, Dist, LD, DT, Cr : Dimensioned_Float;
      Exact                                     : Ramp;
      Stage                                     : Stage_Index;
      X, M                                      : State;
      U, W                                      : Real) return Boolean
   is (abs R (Vs) <= Speed_Limit
       and then T >= 0.0
       and then R (T) <= Offset_Limit
       and then Offset_OK (DT, Cr)
       and then R (Cr) = Stage_Crackle (Exact, Stage)
       and then At_Start (X, M, Exact, Stage)
       and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
       and then Level (U, W, 3)
       and then Local_Dist_Is_Close (LD, DT, Cr, X, M, U, W));
   --  What Distance_At_Time has when it forms its result: the tracked state at the start of the stage of the
   --  time, and the local distance from it.

   procedure Lemma_Distance
     (Vs, T, Sn, Jr, Acc, Vel, Dist, LD, DT, Cr : Dimensioned_Float;
      Exact                                     : Ramp;
      Stage                                     : Stage_Index;
      X, M                                      : State;
      U, W                                      : Real)
   with
     Post =>
       (if Distance_Is_Tracked (Vs, T, Sn, Jr, Acc, Vel, Dist, LD, DT, Cr, Exact, Stage, X, M, U, W)
        then
          In_Range (Vs)
          and then In_Range (T)
          and then In_Range (Times (Vs, T))
          and then In_Range (Dist)
          and then In_Range (Plus (Times (Vs, T), Dist))
          and then In_Range (LD)
          and then
            abs (R (Plus (Plus (Times (Vs, T), Dist), LD)) - (R (Vs) * R (T) + State_In (Exact, Stage, R (DT)).Dist))
            <= Distance_Slack * (abs R (Vs) * R (T) + Distance_Magnitude (Exact, Stage, R (DT))) + Distance_Residue);
   --  What Distance_At_Time returns: travel at the starting speed for the time T, and the distance of the exact
   --  ramp from rest at the time DT into the stage, to within Distance_Slack times the magnitude of the terms,
   --  plus Distance_Residue.

end Prunt.Motion_Planner.Trajectory.Evaluation;
