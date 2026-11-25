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

--  How far the stage polynomials of Snap_At_Time, Jerk_At_Time, Acceleration_At_Time and Velocity_At_Time of
--  Prunt.Motion_Planner.Trajectory.Profiles are from the exact ramp, for specification and proof only.
--
--  Each of those functions finds the stage of its time by comparing the time with sums of phase times, and
--  evaluates the stage with a nested function: the value at the end of the stage before, which is a recursive call,
--  plus a polynomial in the time into the stage. This unit follows the rounding of all of that.
--
--  A node is a floating-point value with the exact value which it stands for, the magnitude of the terms of that
--  value, a relative and an absolute part of its error as Trajectory.Rounding tracks them, and a bound of the
--  magnitude: a number times a scale. The scales are powers of a time P which is at least every time of the
--  ramp, and those powers times the magnitude of the crackle, so the bound of a product is the product of the
--  bounds of its factors and the bound of a sum of terms of one scale is the sum of their numbers. A step
--  function takes the nodes of the operands of one operation to the node of its result. The children of this
--  unit hold one lemma for each stage polynomial, which is the polynomial written as a chain of such steps.
--
--  Tracked says what a nested function returns: its result is within a number of units of error of the exact
--  quantity at the time into the stage which it was given, one unit for each stage up to its own. Selected says
--  what the comparison of the time found, and Certified what the function itself returns: a value within a stated
--  part of the scale from the exact ramp at its time. The predicates are opaque outside this unit, which keeps
--  them out of the proofs of the functions.

with Prunt.Motion_Planner.Reals;                    use Prunt.Motion_Planner.Reals;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Continuity;
with Prunt.Motion_Planner.Trajectory.Profile_Model.Formulas;
with Prunt.Motion_Planner.Trajectory.Profile_Model; use Prunt.Motion_Planner.Trajectory.Profile_Model;
with Prunt.Motion_Planner.Trajectory.Rounding;      use Prunt.Motion_Planner.Trajectory.Rounding;

package Prunt.Motion_Planner.Trajectory.Stage_Rounding
  with SPARK_Mode => On, Ghost, Always_Terminates
is
   use type Prunt.Motion_Planner.Reals.Real;

   subtype Raw is Dimensioned_Float;
   --  A value of any dimension.

   ------------------------------------------------------------------------------------------------------------------
   --  The ramps for which the rounding is bounded
   ------------------------------------------------------------------------------------------------------------------

   Time_Limit    : constant Raw := 2#1.0#E100;
   Crackle_Limit : constant Raw := 2#1.0#E80;
   Speed_Limit   : constant Raw := 2#1.0#E500;
   --  The largest phase time, crackle magnitude and starting speed: those of Profiles.Rounding_Is_Bounded.

   function Times_OK (T1, T2, T3, T4 : Raw) return Boolean
   is (T1 >= 0.0
       and then T1 <= Time_Limit
       and then T2 >= 0.0
       and then T2 <= Time_Limit
       and then T3 >= 0.0
       and then T3 <= Time_Limit
       and then T4 >= 0.0
       and then T4 <= Time_Limit);

   function Inputs_OK (T1, T2, T3, T4, Cm : Raw) return Boolean
   is (Times_OK (T1, T2, T3, T4) and then abs Cm <= Crackle_Limit);

   function Speed_OK (Vs : Raw) return Boolean
   is (abs Vs <= Speed_Limit);

   function Model (T1, T2, T3, T4, Cm, Vs : Raw) return Ramp
   is ((T1 => R (T1), T2 => R (T2), T3 => R (T3), T4 => R (T4), C => R (Cm), Vs => R (Vs)));
   --  The exact ramp which floating-point phase times, crackle and starting speed denote.

   function Exact_Duration (T1, T2, T3, T4 : Raw) return Real
   is (8.0 * R (T1) + 4.0 * R (T2) + 2.0 * R (T3) + R (T4));
   --  The duration of that ramp.

   Padding     : constant := 2.0**(-40);
   Pad_Residue : constant := 2.0**(-1000);

   function Padded (T1, T2, T3, T4 : Raw) return Real
   is (Exact_Duration (T1, T2, T3, T4) + Padding * Exact_Duration (T1, T2, T3, T4) + Pad_Residue);
   --  A time a little longer than the ramp. The time into a stage at which a polynomial is evaluated is a rounded
   --  difference of rounded sums, and can be later than the end of the stage by a few units in the last place of
   --  the duration. It is never later than this.

   function Offset_OK (T1, T2, T3, T4, DT : Raw) return Boolean
   is (DT >= 0.0 and then R (DT) <= Padded (T1, T2, T3, T4));
   --  DT is a time into a stage at which the rounding of the polynomials is bounded.

   ------------------------------------------------------------------------------------------------------------------
   --  Nodes and steps
   ------------------------------------------------------------------------------------------------------------------

   function Node (X : Real; F : Raw; M, U, A, N, S, C : Real) return Boolean;
   --  F is within U * M + A of X, whose magnitude is at most M; M is at most N times the scale S; and S is at
   --  most C. N and C are numbers, and what the lemmas of Trajectory.Rounding call the bound of M is N * C. The
   --  chains of steps only pass nodes on, so what a node says is kept to the body of this unit.

   Cube_Limit : constant Raw := 2#1.0#E300;

   function Cubable (F : Raw) return Boolean
   is (abs F <= Cube_Limit);
   --  The cube of F exists.

   function Mul (F1, F2 : Raw) return Raw
   is (F1 * F2)
   with Pre => In_Range (F1) and then In_Range (F2);

   function Add (F1, F2 : Raw) return Raw
   is (F1 + F2)
   with Pre => In_Range (F1) and then In_Range (F2);

   function Sub (F1, F2 : Raw) return Raw
   is (F1 - F2)
   with Pre => In_Range (F1) and then In_Range (F2);

   function Sqr (F : Raw) return Raw
   is (F**2)
   with Pre => In_Range (F);

   function Cub (F : Raw) return Raw
   is (F**3)
   with Pre => Cubable (F);

   function Scl (K, F : Raw) return Raw
   is (K * F)
   with Pre => abs K <= 1024.0 and then In_Range (F);

   function Quo (F, K : Raw) return Raw
   is (F / K)
   with Pre => In_Range (F) and then K >= 1.0;
   --  The operations of the polynomials, for operands within range. A chain evaluates each of its operations
   --  with one of these before it forms the value of the node. The check of the operation is then made once, here,
   --  on two unknowns with a bound each, and the chain is left to find the bounds of the operands and to see that
   --  the value is the one which the function returned.

   function Step_Product
     (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, S1, C1, M2, U2, A2, N2, S2, C2, U, A, N, S, C : Real) return Boolean
   with
     Pre  =>
       Node (X1, F1, M1, U1, A1, N1, S1, C1)
       and then Node (X2, F2, M2, U2, A2, N2, S2, C2)
       and then U >= U1 + U2 + Step
       and then U <= Slack_Max
       and then A >= 2.0 * (A1 * (N2 * C2) + A2 * (N1 * C1) + A1 * A2) + Eta
       and then A <= Residue_Max
       and then N >= N1 * N2
       and then S = S1 * S2
       and then C >= C1 * C2
       and then N * C <= Magnitude_Max,
     Post => Step_Product'Result and then Node (X1 * X2, F1 * F2, M1 * M2, U, A, N, S, C) and then In_Range (F1 * F2);
   --  A rounded product. The scale of a product is the product of the scales.

   function Step_Sum (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, M2, U2, A2, N2, S, C, U, A, N : Real) return Boolean
   with
     Pre  =>
       Node (X1, F1, M1, U1, A1, N1, S, C)
       and then Node (X2, F2, M2, U2, A2, N2, S, C)
       and then U >= U1 + Step
       and then U >= U2 + Step
       and then U <= Slack_Max
       and then A >= 2.0 * (A1 + A2) + Eta
       and then A <= Residue_Max
       and then N >= N1 + N2
       and then N * C <= Magnitude_Max,
     Post => Step_Sum'Result and then Node (X1 + X2, F1 + F2, M1 + M2, U, A, N, S, C) and then In_Range (F1 + F2);
   --  A rounded sum of two values of one scale.

   function Step_Difference
     (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, M2, U2, A2, N2, S, C, U, A, N : Real) return Boolean
   with
     Pre  =>
       Node (X1, F1, M1, U1, A1, N1, S, C)
       and then Node (X2, F2, M2, U2, A2, N2, S, C)
       and then U >= U1 + Step
       and then U >= U2 + Step
       and then U <= Slack_Max
       and then A >= 2.0 * (A1 + A2) + Eta
       and then A <= Residue_Max
       and then N >= N1 + N2
       and then N * C <= Magnitude_Max,
     Post =>
       Step_Difference'Result and then Node (X1 - X2, F1 - F2, M1 + M2, U, A, N, S, C) and then In_Range (F1 - F2);
   --  A rounded difference of two values of one scale.

   function Step_Negation (X : Real; F : Raw; M, U, A, N, S, C : Real) return Boolean
   with
     Pre  => Node (X, F, M, U, A, N, S, C),
     Post => Step_Negation'Result and then Node (0.0 - X, -F, M, U, A, N, S, C) and then In_Range (-F);
   --  A negation, which is exact.

   Factor_Max : constant := 1024.0;
   --  The largest constant which a step multiplies or divides by.

   function Step_Scale (K : Real; KF : Raw; X : Real; F : Raw; M, U, A, N, S, C, UK, AK, NK : Real) return Boolean
   with
     Pre  =>
       R (KF) = K
       and then K >= 1.0
       and then K <= Factor_Max
       and then Node (X, F, M, U, A, N, S, C)
       and then UK >= U + Step
       and then UK <= Slack_Max
       and then AK >= 2.0 * (A * K) + Eta
       and then AK <= Residue_Max
       and then NK >= K * N
       and then NK * C <= Magnitude_Max,
     Post => Step_Scale'Result and then Node (K * X, KF * F, K * M, UK, AK, NK, S, C) and then In_Range (KF * F);
   --  A rounded multiple: KF is a floating-point constant and K the number which it denotes.

   function Step_Quotient (K : Real; KF : Raw; X : Real; F : Raw; M, U, A, N, S, C, UQ, AQ, NQ : Real) return Boolean
   with
     Pre  =>
       R (KF) = K
       and then K >= 1.0
       and then K <= Factor_Max
       and then Node (X, F, M, U, A, N, S, C)
       and then UQ >= U + Step
       and then UQ <= Slack_Max
       and then AQ >= 2.0 * A + Eta
       and then AQ <= Residue_Max
       and then NQ >= 0.0
       and then NQ * K >= N
       and then NQ <= N,
     Post => Step_Quotient'Result and then Node (X / K, F / KF, M / K, UQ, AQ, NQ, S, C) and then In_Range (F / KF);
   --  A rounded quotient by a constant.

   function Step_Square (X : Real; F : Raw; M, U, A, N, S, C, U2, A2, N2, S2, C2 : Real) return Boolean
   with
     Pre  =>
       Node (X, F, M, U, A, N, S, C)
       and then U2 >= U + U + Step
       and then U2 <= Slack_Max
       and then A2 >= 2.0 * (A * (N * C) + A * (N * C) + A * A) + Eta
       and then A2 <= Residue_Max
       and then N2 >= N * N
       and then S2 = S * S
       and then C2 >= C * C
       and then N2 * C2 <= Magnitude_Max,
     Post => Step_Square'Result and then Node (X * X, F**2, M * M, U2, A2, N2, S2, C2) and then In_Range (F**2);
   --  A rounded square, which is a product.

   function Step_Cube (X : Real; F : Raw; M, U, A, N, S, C, U2, A2, N2, C2, U3, A3, N3, S3, C3 : Real) return Boolean
   with
     Pre  =>
       Node (X, F, M, U, A, N, S, C)
       and then U2 >= U + U + Step
       and then U2 <= Slack_Max
       and then A2 >= 2.0 * (A * (N * C) + A * (N * C) + A * A) + Eta
       and then A2 <= Residue_Max
       and then N2 >= N * N
       and then C2 >= C * C
       and then N2 * C2 <= Magnitude_Max
       and then U3 >= U2 + U + Step
       and then U3 <= Slack_Max
       and then A3 >= 2.0 * (A2 * (N * C) + A * (N2 * C2) + A2 * A) + Eta
       and then A3 <= Residue_Max
       and then N3 >= N2 * N
       and then S3 = S * S * S
       and then C3 >= C2 * C
       and then N3 * C3 <= Magnitude_Max,
     Post => Step_Cube'Result and then Node (X * X * X, F**3, M * M * M, U3, A3, N3, S3, C3) and then In_Range (F**3);
   --  A rounded cube, which is two products. U2, A2, N2 and C2 are those of the square on the way.

   Time_Cap    : constant := 2.0**104;
   Crackle_Cap : constant := 2.0**80;
   Speed_Cap   : constant := 2.0**500;
   --  No padded duration, crackle magnitude or starting speed of a bounded ramp is larger.

   function Step_Inputs (T1, T2, T3, T4, Cm, DT : Raw) return Boolean
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT),
     Post =>
       Step_Inputs'Result
       and then Node (R (Cm), Cm, abs R (Cm), 0.0, 0.0, 1.0, abs R (Cm), Crackle_Cap)
       and then Node (R (T1), T1, R (T1), 0.0, 0.0, 1.0, Padded (T1, T2, T3, T4), Time_Cap)
       and then Node (R (T2), T2, R (T2), 0.0, 0.0, 1.0, Padded (T1, T2, T3, T4), Time_Cap)
       and then Node (R (T3), T3, R (T3), 0.0, 0.0, 1.0, Padded (T1, T2, T3, T4), Time_Cap)
       and then Node (R (T4), T4, R (T4), 0.0, 0.0, 1.0, Padded (T1, T2, T3, T4), Time_Cap)
       and then Node (R (DT), DT, R (DT), 0.0, 0.0, 1.0, Padded (T1, T2, T3, T4), Time_Cap)
       and then In_Range (Cm)
       and then In_Range (T1)
       and then In_Range (T2)
       and then In_Range (T3)
       and then In_Range (T4)
       and then In_Range (DT)
       and then Cubable (T1)
       and then Cubable (T2)
       and then Cubable (T3)
       and then Cubable (T4)
       and then Cubable (DT);
   --  The crackle, the phase times and the time into the stage are exact. The scale of the crackle is its own
   --  magnitude and the scale of a time is the padded duration.

   procedure Lemma_Constants
   with
     Post =>
       R (2.0) = 2.0
       and then R (3.0) = 3.0
       and then R (4.0) = 4.0
       and then R (5.0) = 5.0
       and then R (6.0) = 6.0
       and then R (7.0) = 7.0
       and then R (8.0) = 8.0
       and then R (11.0) = 11.0
       and then R (12.0) = 12.0
       and then R (15.0) = 15.0
       and then R (18.0) = 18.0
       and then R (22.0) = 22.0
       and then R (24.0) = 24.0
       and then R (30.0) = 30.0
       and then R (36.0) = 36.0;
   --  The constants of the polynomials denote themselves.

   function Step_Constants return Boolean
   with
     Post =>
       Step_Constants'Result
       and then R (2.0) = 2.0
       and then R (3.0) = 3.0
       and then R (4.0) = 4.0
       and then R (5.0) = 5.0
       and then R (6.0) = 6.0
       and then R (7.0) = 7.0
       and then R (8.0) = 8.0
       and then R (11.0) = 11.0
       and then R (12.0) = 12.0
       and then R (15.0) = 15.0
       and then R (18.0) = 18.0
       and then R (22.0) = 22.0
       and then R (24.0) = 24.0
       and then R (30.0) = 30.0
       and then R (36.0) = 36.0;
   --  Lemma_Constants, for a declarative part.

   procedure Lemma_Phase_Offsets (T1, T2, T3, T4 : Raw)
   with
     Pre  => Times_OK (T1, T2, T3, T4),
     Post =>
       Offset_OK (T1, T2, T3, T4, T1)
       and then Offset_OK (T1, T2, T3, T4, T2)
       and then Offset_OK (T1, T2, T3, T4, T3)
       and then Offset_OK (T1, T2, T3, T4, T4)
       and then Offset_OK (T1, T2, T3, T4, 0.0);
   --  A whole stage is a time into it at which the rounding is bounded: what a nested function passes on.

   ------------------------------------------------------------------------------------------------------------------
   --  The stage which a time is found in
   --
   --  The functions compare a time with the sums of phase times at which the stages start, as they are rounded,
   --  and take the time into the stage as the rounded difference of the time and such a sum. Boundary_Tracked
   --  says how far a rounded sum is from the exact boundary, and Selected what follows for the time into the stage
   --  found: it is not negative, it is at most the stage's length and a small part of the duration more, and the
   --  boundary of the stage plus that time is that close to the time itself, or to the end of the ramp for a time
   --  which the rounding of the duration puts after it.
   ------------------------------------------------------------------------------------------------------------------

   function Times_Model (T1, T2, T3, T4 : Raw) return Ramp
   is (Model (T1, T2, T3, T4, 0.0, 0.0));
   --  The exact ramp of the phase times alone, for its boundaries.

   function Exact_Time (T1, T2, T3, T4, T : Raw) return Real
   is (if R (T) <= Exact_Duration (T1, T2, T3, T4) then R (T) else Exact_Duration (T1, T2, T3, T4));
   --  The time which T denotes, or the duration of the ramp if that is less: a time may be as late as the rounded
   --  duration, which can be later than the exact one.

   Boundary_Unit_Slack   : constant := 8.0 * Step;
   Boundary_Unit_Residue : constant := 2.0**(-1060);
   --  How far, as a part of the duration and beyond that in seconds, a rounded boundary is from the exact one.

   Time_Slack   : constant := 2.0**(-44);
   Time_Residue : constant := 2.0**(-1050);
   --  The same of the time into the stage found.

   function Time_Error (T1, T2, T3, T4 : Raw) return Real
   is (Time_Slack * Exact_Duration (T1, T2, T3, T4) + Time_Residue);

   function Boundary_Tracked (F, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index) return Boolean;
   --  F is within Boundary_Unit_Slack of the duration, and Boundary_Unit_Residue, of the exact boundary.

   function Selected (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index) return Boolean;
   --  DT is a time into Stage which stands for the time T, as described above.

   procedure Lemma_Boundary (T1, T2, T3, T4, F : Raw; X, M, U, A, N : Real; Boundary : Boundary_Index)
   with
     Pre  =>
       Times_OK (T1, T2, T3, T4)
       and then Node (X, F, M, U, A, N, Padded (T1, T2, T3, T4), Time_Cap)
       and then X = Boundary_Time (Times_Model (T1, T2, T3, T4), Boundary)
       and then M = X
       and then U <= Boundary_Unit_Slack
       and then A <= Boundary_Unit_Residue,
     Post => Boundary_Tracked (F, T1, T2, T3, T4, Boundary) and then In_Range (F);
   --  A sum of multiples of phase times, as a chain of steps leaves it, is tracked.

   procedure Lemma_Boundary_Same (F1, F2, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index)
   with
     Pre  => F1 = F2 and then Boundary_Tracked (F1, T1, T2, T3, T4, Boundary),
     Post => Boundary_Tracked (F2, T1, T2, T3, T4, Boundary);

   procedure Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Times_OK (T1, T2, T3, T4)
       and then T >= 0.0
       and then Lower <= T
       and then T <= Upper
       and then Boundary_Tracked (Lower, T1, T2, T3, T4, Stage)
       and then Boundary_Tracked (Upper, T1, T2, T3, T4, Stage + 1),
     Post => In_Range (T) and then In_Range (Lower) and then Selected (T1, T2, T3, T4, T, T - Lower, Stage);
   --  A time between the rounded boundaries of a stage, less the lower of them.

   procedure Lemma_Selected_First (T1, T2, T3, T4, T, Upper : Raw)
   with
     Pre  =>
       Times_OK (T1, T2, T3, T4)
       and then T >= 0.0
       and then T <= Upper
       and then Boundary_Tracked (Upper, T1, T2, T3, T4, 2),
     Post => Selected (T1, T2, T3, T4, T, T, 1);
   --  A time in the first stage is the time into it.

   procedure Lemma_Selected_Offset (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index)
   with
     Pre  => Times_OK (T1, T2, T3, T4) and then Selected (T1, T2, T3, T4, T, DT, Stage),
     Post => Offset_OK (T1, T2, T3, T4, DT);
   --  The time into the stage found is one at which the rounding is bounded.

   procedure Lemma_Boundary_Meaning (F, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index)
   with
     Pre  => Boundary_Tracked (F, T1, T2, T3, T4, Boundary),
     Post =>
       abs (R (F) - Boundary_Time (Times_Model (T1, T2, T3, T4), Boundary))
       <= Boundary_Unit_Slack * Exact_Duration (T1, T2, T3, T4) + Boundary_Unit_Residue;
   --  What Boundary_Tracked says, for a unit which does not see its expression: one which is given a rounded
   --  boundary by a postcondition and has to reason about the time which it stands for.

   procedure Lemma_Selected_Meaning (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index)
   with
     Pre  => Selected (T1, T2, T3, T4, T, DT, Stage),
     Post =>
       DT >= 0.0
       and then T >= 0.0
       and then R (DT) <= Stage_Time (Times_Model (T1, T2, T3, T4), Stage) + Time_Error (T1, T2, T3, T4)
       and then
         abs (Boundary_Time (Times_Model (T1, T2, T3, T4), Stage) + R (DT) - Exact_Time (T1, T2, T3, T4, T))
         <= Time_Error (T1, T2, T3, T4);
   --  What Selected says, likewise.

   procedure Lemma_Selected_Same (T1, T2, T3, T4, T, DT_1, DT_2 : Raw; Stage : Stage_Index)
   with
     Pre  => DT_1 = DT_2 and then Selected (T1, T2, T3, T4, T, DT_1, Stage),
     Post => Selected (T1, T2, T3, T4, T, DT_2, Stage);
   --  An equal time into the stage stands for the same time.

   procedure Lemma_Selected_Capped (T1, T2, T3, T4, T, DT, Upper, Len, X : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Times_OK (T1, T2, T3, T4)
       and then Selected (T1, T2, T3, T4, T, DT, Stage)
       and then T <= Upper
       and then Boundary_Tracked (Upper, T1, T2, T3, T4, Stage + 1)
       and then Len >= 0.0
       and then R (Len) = Stage_Time (Times_Model (T1, T2, T3, T4), Stage)
       and then (X = DT or else X = Len)
       and then X <= DT
       and then X <= Len,
     Post =>
       X >= 0.0
       and then R (X) <= Stage_Time (Times_Model (T1, T2, T3, T4), Stage)
       and then
         abs (Boundary_Time (Times_Model (T1, T2, T3, T4), Stage) + R (X) - Exact_Time (T1, T2, T3, T4, T))
         <= Time_Error (T1, T2, T3, T4);
   --  Distance_At_Time takes the time into the stage found as the smaller of the rounded difference DT and the
   --  length of the stage. That time X is within the stage and still stands for the time T: where the length is
   --  the smaller, T is at the end of the stage to within the error of the boundary Upper which it is before.

   ------------------------------------------------------------------------------------------------------------------
   --  Snap
   ------------------------------------------------------------------------------------------------------------------

   function Snap_Scale (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm) * Padded (T1, T2, T3, T4));
   --  The scale of the stage polynomials of snap: the magnitude of the crackle times a power of the padded
   --  duration.

   function Snap_Size (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm) * Exact_Duration (T1, T2, T3, T4));
   --  The same with the duration itself, which is what the error of snap is stated relative to.

   Snap_Cap : constant := 2.0**184;
   --  No scale of snap of a bounded ramp is larger.

   Snap_Unit_Magnitude : constant := 1.0;
   Snap_Unit_Slack     : constant := 2.0 * Step;
   Snap_Unit_Residue   : constant := 2.0**(-1000);
   --  The largest number, relative part and absolute part of the node of a stage polynomial of snap.

   Snap_Unit_Error : constant := 2.0**(-46);
   Snap_Unit_Rest  : constant := 2.0**(-998);
   --  What each stage adds to the error of snap: this part of the scale, and this much beyond it.

   Snap_Slack   : constant := 2.0**(-40);
   Snap_Residue : constant := 2.0**(-900);
   --  How far snap as evaluated is from the exact ramp: this part of its size, and this much beyond it.

   function Snap_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean;
   --  F is the snap of the exact ramp at the time DT into Stage, to within one unit of error for each stage up to
   --  Stage.

   function Snap_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean;
   --  F is the snap of the exact ramp at the time T, to within Snap_Slack of its size and Snap_Residue.

   procedure Lemma_Snap_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post => In_Range (0.0) and then In_Range (Incr) and then Snap_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);
   --  The first stage: its polynomial alone.

   procedure Lemma_Snap_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Snap_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Snap_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  A later stage: the value at the end of the stage before, which took the time Len, plus its polynomial.

   procedure Lemma_Snap_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Snap_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Snap_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The same where the code subtracts its polynomial.

   function Step_Snap_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post =>
       Step_Snap_First'Result
       and then In_Range (0.0)
       and then In_Range (Incr)
       and then Snap_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);

   function Step_Snap_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Snap_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Snap_Add'Result
       and then In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Snap_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);

   function Step_Snap_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Snap_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Snap_Scale (T1, T2, T3, T4, Cm), Snap_Cap)
       and then Ui <= Snap_Unit_Slack
       and then Ai <= Snap_Unit_Residue
       and then Ni <= Snap_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Snap_Subtract'Result
       and then In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Snap_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The three lemmas above as functions, for the declarative part of a chain: the value which a stage returns
   --  can then be formed, as the values of the nodes are, once it is known to exist.

   procedure Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Snap_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Formulas.Snap_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)) = 0.0,
     Post => Snap_Tracked (Prev, T1, T2, T3, T4, Cm, DT, Stage);
   --  A stage through which snap does not change.

   procedure Lemma_Snap_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm)
        then
          Selected (T1, T2, T3, T4, T, DT, Stage)
          and then (if Offset_OK (T1, T2, T3, T4, DT) then Snap_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage))),
     Post => (if Inputs_OK (T1, T2, T3, T4, Cm) then Snap_Certified (F, T1, T2, T3, T4, Cm, T));
   --  What a nested function returns for the time into the stage found is the snap at the time.

   procedure Lemma_Snap_Certified (F, T1, T2, T3, T4, Cm, T : Raw)
   with
     Pre  => Snap_Certified (F, T1, T2, T3, T4, Cm, T),
     Post =>
       abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Snap)
       <= Snap_Slack * Snap_Size (T1, T2, T3, T4, Cm) + Snap_Residue;
   --  What Snap_Certified says.

   ------------------------------------------------------------------------------------------------------------------
   --  Jerk
   ------------------------------------------------------------------------------------------------------------------

   function Jerk_Scale (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm) * (Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4)));
   --  The scale of the stage polynomials of jerk: the magnitude of the crackle times a power of the padded
   --  duration.

   function Jerk_Size (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm) * (Exact_Duration (T1, T2, T3, T4) * Exact_Duration (T1, T2, T3, T4)));
   --  The same with the duration itself, which is what the error of jerk is stated relative to.

   Jerk_Cap : constant := 2.0**288;
   --  No scale of jerk of a bounded ramp is larger.

   Jerk_Unit_Magnitude : constant := 2.0;
   Jerk_Unit_Slack     : constant := 8.0 * Step;
   Jerk_Unit_Residue   : constant := 2.0**(-880);
   --  The largest number, relative part and absolute part of the node of a stage polynomial of jerk.

   Jerk_Unit_Error : constant := 2.0**(-44);
   Jerk_Unit_Rest  : constant := 2.0**(-878);
   --  What each stage adds to the error of jerk: this part of the scale, and this much beyond it.

   Jerk_Slack   : constant := 2.0**(-39);
   Jerk_Residue : constant := 2.0**(-840);
   --  How far jerk as evaluated is from the exact ramp: this part of its size, and this much beyond it.

   function Jerk_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean;
   --  F is the jerk of the exact ramp at the time DT into Stage, to within one unit of error for each stage up to
   --  Stage.

   function Jerk_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean;
   --  F is the jerk of the exact ramp at the time T, to within Jerk_Slack of its size and Jerk_Residue.

   procedure Lemma_Jerk_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post => In_Range (0.0) and then In_Range (Incr) and then Jerk_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);
   --  The first stage: its polynomial alone.

   procedure Lemma_Jerk_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Jerk_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  A later stage: the value at the end of the stage before, which took the time Len, plus its polynomial.

   procedure Lemma_Jerk_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Jerk_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The same where the code subtracts its polynomial.

   function Step_Jerk_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post =>
       Step_Jerk_First'Result
       and then In_Range (0.0)
       and then In_Range (Incr)
       and then Jerk_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);

   function Step_Jerk_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Jerk_Add'Result
       and then In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Jerk_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);

   function Step_Jerk_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Jerk_Scale (T1, T2, T3, T4, Cm), Jerk_Cap)
       and then Ui <= Jerk_Unit_Slack
       and then Ai <= Jerk_Unit_Residue
       and then Ni <= Jerk_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Jerk_Subtract'Result
       and then In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Jerk_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The three lemmas above as functions, for the declarative part of a chain: the value which a stage returns
   --  can then be formed, as the values of the nodes are, once it is known to exist.

   procedure Lemma_Jerk_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Formulas.Jerk_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)) = 0.0,
     Post => Jerk_Tracked (Prev, T1, T2, T3, T4, Cm, DT, Stage);
   --  A stage through which jerk does not change.

   procedure Lemma_Jerk_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm)
        then
          Selected (T1, T2, T3, T4, T, DT, Stage)
          and then (if Offset_OK (T1, T2, T3, T4, DT) then Jerk_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage))),
     Post => (if Inputs_OK (T1, T2, T3, T4, Cm) then Jerk_Certified (F, T1, T2, T3, T4, Cm, T));
   --  What a nested function returns for the time into the stage found is the jerk at the time.

   procedure Lemma_Jerk_Certified (F, T1, T2, T3, T4, Cm, T : Raw)
   with
     Pre  => Jerk_Certified (F, T1, T2, T3, T4, Cm, T),
     Post =>
       abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Jerk)
       <= Jerk_Slack * Jerk_Size (T1, T2, T3, T4, Cm) + Jerk_Residue;
   --  What Jerk_Certified says.

   ------------------------------------------------------------------------------------------------------------------
   --  Acceleration
   ------------------------------------------------------------------------------------------------------------------

   function Acceleration_Scale (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm) * (Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4)));
   --  The scale of the stage polynomials of acceleration: the magnitude of the crackle times a power of the padded
   --  duration.

   function Acceleration_Size (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm)
       * (Exact_Duration (T1, T2, T3, T4) * Exact_Duration (T1, T2, T3, T4) * Exact_Duration (T1, T2, T3, T4)));
   --  The same with the duration itself, which is what the error of acceleration is stated relative to.

   Acceleration_Cap : constant := 2.0**392;
   --  No scale of acceleration of a bounded ramp is larger.

   Acceleration_Unit_Magnitude : constant := 4.0;
   Acceleration_Unit_Slack     : constant := 8.0 * Step;
   Acceleration_Unit_Residue   : constant := 2.0**(-770);
   --  The largest number, relative part and absolute part of the node of a stage polynomial of acceleration.

   Acceleration_Unit_Error : constant := 2.0**(-43);
   Acceleration_Unit_Rest  : constant := 2.0**(-768);
   --  What each stage adds to the error of acceleration: this part of the scale, and this much beyond it.

   Acceleration_Slack   : constant := 2.0**(-38);
   Acceleration_Residue : constant := 2.0**(-730);
   --  How far acceleration as evaluated is from the exact ramp: this part of its size, and this much beyond it.

   function Acceleration_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean;
   --  F is the acceleration of the exact ramp at the time DT into Stage, to within one unit of error for each stage up
   --  to
   --  Stage.

   function Acceleration_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean;
   --  F is the acceleration of the exact ramp at the time T, to within Acceleration_Slack of its size and
   --  Acceleration_Residue.

   procedure Lemma_Acceleration_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post => In_Range (0.0) and then In_Range (Incr) and then Acceleration_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);
   --  The first stage: its polynomial alone.

   procedure Lemma_Acceleration_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Acceleration_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  A later stage: the value at the end of the stage before, which took the time Len, plus its polynomial.

   procedure Lemma_Acceleration_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Acceleration_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The same where the code subtracts its polynomial.

   function Step_Acceleration_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), 1, R (DT)),
     Post =>
       Step_Acceleration_First'Result
       and then In_Range (0.0)
       and then In_Range (Incr)
       and then Acceleration_Tracked (Incr, T1, T2, T3, T4, Cm, DT, 1);

   function Step_Acceleration_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Acceleration_Add'Result
       and then In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Acceleration_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, DT, Stage);

   function Step_Acceleration_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Acceleration_Scale (T1, T2, T3, T4, Cm), Acceleration_Cap)
       and then Ui <= Acceleration_Unit_Slack
       and then Ai <= Acceleration_Unit_Residue
       and then Ni <= Acceleration_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)),
     Post =>
       Step_Acceleration_Subtract'Result
       and then In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Acceleration_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, DT, Stage);
   --  The three lemmas above as functions, for the declarative part of a chain: the value which a stage returns
   --  can then be formed, as the values of the nodes are, once it is known to exist.

   procedure Lemma_Acceleration_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, 0.0), Stage - 1)
       and then Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1)
       and then Formulas.Accel_Increment (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)) = 0.0,
     Post => Acceleration_Tracked (Prev, T1, T2, T3, T4, Cm, DT, Stage);
   --  A stage through which acceleration does not change.

   procedure Lemma_Acceleration_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm)
        then
          Selected (T1, T2, T3, T4, T, DT, Stage)
          and then (if Offset_OK (T1, T2, T3, T4, DT) then Acceleration_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage))),
     Post => (if Inputs_OK (T1, T2, T3, T4, Cm) then Acceleration_Certified (F, T1, T2, T3, T4, Cm, T));
   --  What a nested function returns for the time into the stage found is the acceleration at the time.

   procedure Lemma_Acceleration_Certified (F, T1, T2, T3, T4, Cm, T : Raw)
   with
     Pre  => Acceleration_Certified (F, T1, T2, T3, T4, Cm, T),
     Post =>
       abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Accel)
       <= Acceleration_Slack * Acceleration_Size (T1, T2, T3, T4, Cm) + Acceleration_Residue;
   --  What Acceleration_Certified says.

   ------------------------------------------------------------------------------------------------------------------
   --  Velocity
   ------------------------------------------------------------------------------------------------------------------

   function Velocity_Scale (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm)
       * (Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4) * Padded (T1, T2, T3, T4)));
   --  The scale of the stage polynomials of velocity: the magnitude of the crackle times a power of the padded
   --  duration.

   function Velocity_Size (T1, T2, T3, T4, Cm : Raw) return Real
   is (abs R (Cm)
       * (Exact_Duration (T1, T2, T3, T4)
          * Exact_Duration (T1, T2, T3, T4)
          * Exact_Duration (T1, T2, T3, T4)
          * Exact_Duration (T1, T2, T3, T4)));
   --  The same with the duration itself, which is what the error of velocity is stated relative to.

   function Velocity_Size (T1, T2, T3, T4, Cm, Vs : Raw) return Real
   is (abs R (Vs) + Velocity_Size (T1, T2, T3, T4, Cm));
   --  The size of the terms of the velocity: the starting speed besides.

   Velocity_Cap : constant := 2.0**496;
   --  No scale of velocity of a bounded ramp is larger.

   Velocity_Unit_Magnitude : constant := 9.0;
   Velocity_Unit_Slack     : constant := 16.0 * Step;
   Velocity_Unit_Residue   : constant := 2.0**(-660);
   --  The largest number, relative part and absolute part of the node of a stage polynomial of velocity.

   Velocity_Unit_Error : constant := 2.0**(-41);
   Velocity_Unit_Rest  : constant := 2.0**(-658);
   --  What each stage adds to the error of velocity: this part of the scale, and this much beyond it.

   Velocity_Slack   : constant := 2.0**(-36);
   Velocity_Residue : constant := 2.0**(-630);
   --  How far velocity as evaluated is from the exact ramp: this part of its size, and this much beyond it.

   function Velocity_Tracked (F, T1, T2, T3, T4, Cm, Vs, DT : Raw; Stage : Stage_Index) return Boolean;
   --  F is the velocity of the exact ramp at the time DT into Stage, to within one unit of error for each stage up to
   --  Stage.

   function Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T : Raw) return Boolean;
   --  F is the velocity of the exact ramp at the time T, to within Velocity_Slack of its size and Velocity_Residue.

   procedure Lemma_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), 1, R (DT)),
     Post =>
       In_Range (Vs)
       and then In_Range (Vs + Incr)
       and then Velocity_Tracked (Vs + Incr, T1, T2, T3, T4, Cm, Vs, DT, 1);
   --  The first stage: its polynomial, added to the starting speed.

   procedure Lemma_Velocity_Add
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage - 1)
       and then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Velocity_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, Vs, DT, Stage);
   --  A later stage: the value at the end of the stage before, which took the time Len, plus its polynomial.

   procedure Lemma_Velocity_Subtract
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage - 1)
       and then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)),
     Post =>
       In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Velocity_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, Vs, DT, Stage);
   --  The same where the code subtracts its polynomial.

   function Step_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), 1, R (DT)),
     Post =>
       Step_Velocity_First'Result
       and then In_Range (Vs)
       and then In_Range (Vs + Incr)
       and then Velocity_Tracked (Vs + Incr, T1, T2, T3, T4, Cm, Vs, DT, 1);

   function Step_Velocity_Add
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage - 1)
       and then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)),
     Post =>
       Step_Velocity_Add'Result
       and then In_Range (Prev)
       and then In_Range (Prev + Incr)
       and then Velocity_Tracked (Prev + Incr, T1, T2, T3, T4, Cm, Vs, DT, Stage);

   function Step_Velocity_Subtract
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage - 1)
       and then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1)
       and then Node (Xi, Incr, Mi, Ui, Ai, Ni, Velocity_Scale (T1, T2, T3, T4, Cm), Velocity_Cap)
       and then Ui <= Velocity_Unit_Slack
       and then Ai <= Velocity_Unit_Residue
       and then Ni <= Velocity_Unit_Magnitude
       and then 0.0 - Xi = Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)),
     Post =>
       Step_Velocity_Subtract'Result
       and then In_Range (Prev)
       and then In_Range (Prev - Incr)
       and then Velocity_Tracked (Prev - Incr, T1, T2, T3, T4, Cm, Vs, DT, Stage);
   --  The three lemmas above as functions, for the declarative part of a chain: the value which a stage returns
   --  can then be formed, as the values of the nodes are, once it is known to exist.

   procedure Lemma_Velocity_Pass (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Offset_OK (T1, T2, T3, T4, DT)
       and then Stage >= 2
       and then R (Len) = Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage - 1)
       and then Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1)
       and then Formulas.Velocity_Increment (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)) = 0.0,
     Post => Velocity_Tracked (Prev, T1, T2, T3, T4, Cm, Vs, DT, Stage);
   --  A stage through which velocity does not change.

   procedure Lemma_Velocity_Top (T1, T2, T3, T4, Cm, Vs, T, DT, F : Raw; Stage : Stage_Index)
   with
     Pre  =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs)
        then
          Selected (T1, T2, T3, T4, T, DT, Stage)
          and then (if Offset_OK (T1, T2, T3, T4, DT) then Velocity_Tracked (F, T1, T2, T3, T4, Cm, Vs, DT, Stage))),
     Post =>
       (if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs)
        then Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T));
   --  What a nested function returns for the time into the stage found is the velocity at the time.

   procedure Lemma_Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T : Raw)
   with
     Pre  => Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T),
     Post =>
       abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, Vs), Exact_Time (T1, T2, T3, T4, T)).Vel)
       <= Velocity_Slack * Velocity_Size (T1, T2, T3, T4, Cm, Vs) + Velocity_Residue;
   --  What Velocity_Certified says.

end Prunt.Motion_Planner.Trajectory.Stage_Rounding;
