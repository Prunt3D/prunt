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

--  How far the compensated polynomial of Trajectory.Profiles is from the exact polynomial, for specification and
--  proof only.
--
--  Compensated_Local evaluates a polynomial by the Horner scheme and carries what each product and sum lost in a
--  second Horner scheme, which it adds at the end. Where every product of two 26-bit halves is exact, what is
--  carried is exactly what was lost, and the result is the polynomial rounded once. That exactness is a statement
--  about the bits of a product, which GNATprove cannot make. What it can prove is what the bound of SPARKlib
--  for one rounded operation gives: each of the three building blocks returns what was lost to within a few
--  rounding errors of its operands, so the compensated result is within a few hundred rounding errors of the
--  magnitude of the terms of the polynomial. That is no better than the plain scheme, and far more than the true
--  error, but it is a bound.
--
--  Everything here is about real numbers. Rounds (F, X) says that F is what an operation returns whose exact
--  result is X, as the lemmas of Reals bound it. Profiles states that of each operation of its three building
--  blocks and of the scheme, and the lemmas below conclude.

package Prunt.Motion_Planner.Trajectory.Evaluation.Compensated
  with SPARK_Mode => On, Ghost, Always_Terminates
is

   function Rounds (F, X : Real) return Boolean
   is (abs (F - X) <= Epsilon * abs X + Eta);
   --  F is the rounded value of an operation whose exact result is X.

   Wide_Bound : constant Dimensioned_Float := 2#1.0#E1020;
   --  A sum of two values within this does not overflow.

   function Is_Wide (F : Dimensioned_Float) return Boolean
   is (abs F <= Wide_Bound);

   procedure Lemma_Rounds_Sum (F1, F2 : Dimensioned_Float)
   with Pre => Is_Wide (F1) and then Is_Wide (F2), Post => Rounds (R (F1 + F2), R (F1) + R (F2));

   procedure Lemma_Rounds_Difference (F1, F2 : Dimensioned_Float)
   with Pre => Is_Wide (F1) and then Is_Wide (F2), Post => Rounds (R (F1 - F2), R (F1) - R (F2));

   procedure Lemma_Rounds_Product (F1, F2 : Dimensioned_Float)
   with Pre => In_Range (F1) and then In_Range (F2), Post => Rounds (R (F1 * F2), R (F1) * R (F2));
   --  The bounds of Reals: for a sum or a difference of operands within Wide_Bound, and for a product of operands
   --  within Rounding.Root.

   ------------------------------------------------------------------------------------------------------------------
   --  The upper half of a number
   ------------------------------------------------------------------------------------------------------------------

   Splitter : constant := 134_217_729.0;
   --  2**27 + 1, as in Profiles.

   High_Slack : constant := 2.0**(-25);
   --  How far, relatively, the upper half of a number can be from the number.

   High_Residue : constant := 2.0**(-1072);

   function High_Is_Near (H, A : Real) return Boolean
   is (abs (H - A) <= High_Slack * abs A + High_Residue);
   --  H is A to within its lower half.

   procedure Lemma_High_Half (A, W, D, H : Real)
   with
     Pre  => Rounds (W, Splitter * A) and then Rounds (D, W - A) and then Rounds (H, W - D),
     Post => High_Is_Near (H, A);
   --  High_Half: W = Splitter * A, and H = W - (W - A).

   ------------------------------------------------------------------------------------------------------------------
   --  What a sum lost
   ------------------------------------------------------------------------------------------------------------------

   Sum_Lost_Slack : constant := 2.0**(-51);
   --  How far what Sum_Error returns can be from what the sum lost, relative to the operands: four rounding
   --  errors.

   Sum_Lost_Residue : constant := 2.0**(-1071);

   function Sum_Lost_Is_Near (L, A, B, S : Real) return Boolean
   is (abs (L - (A + B - S)) <= Sum_Lost_Slack * (abs A + abs B + abs S) + Sum_Lost_Residue);
   --  L is what the rounding of A + B to S lost, to within rounding.

   procedure Lemma_Sum_Lost (A, B, S, O, T, U1, U2, L : Real)
   with
     Pre  =>
       Rounds (O, S - A)
       and then Rounds (T, S - O)
       and then Rounds (U1, A - T)
       and then Rounds (U2, B - O)
       and then Rounds (L, U1 + U2),
     Post => Sum_Lost_Is_Near (L, A, B, S);
   --  Sum_Error: O = S - A, and L = (A - (S - O)) + (B - O).

   ------------------------------------------------------------------------------------------------------------------
   --  What a product lost
   ------------------------------------------------------------------------------------------------------------------

   Factor_Max : constant := 2.0**500;
   --  The largest factor for which what a product lost is bounded.

   Product_Lost_Slack : constant := 2.0**(-50);
   --  How far what Product_Error returns can be from what the product lost, relative to the product: eight
   --  rounding errors, of which the product of the two upper halves accounts for one.

   Product_Lost_Residue : constant := 2.0**(-560);

   function Product_Lost_Is_Near (L, A, X, P : Real) return Boolean
   is (abs (L - (A * X - P)) <= Product_Lost_Slack * (abs A * abs X + abs P) + Product_Lost_Residue);
   --  L is what the rounding of A * X to P lost, to within rounding.

   procedure Lemma_Product_Lost (A, AH, X, XH, P, AL, XL, HH, LH, HL, LL, D1, D2, D3, L : Real)
   with
     Pre  =>
       abs A <= Factor_Max
       and then abs X <= Factor_Max
       and then High_Is_Near (AH, A)
       and then High_Is_Near (XH, X)
       and then Rounds (AL, A - AH)
       and then Rounds (XL, X - XH)
       and then Rounds (HH, AH * XH)
       and then Rounds (LH, AL * XH)
       and then Rounds (HL, AH * XL)
       and then Rounds (LL, AL * XL)
       and then Rounds (D1, P - HH)
       and then Rounds (D2, D1 - LH)
       and then Rounds (D3, D2 - HL)
       and then Rounds (L, LL - D3),
     Post => Product_Lost_Is_Near (L, A, X, P);
   --  Product_Error: AL = A - AH and XL = X - XH, and L = AL * XL - (((P - AH * XH) - AL * XH) - AH * XL).

   ------------------------------------------------------------------------------------------------------------------
   --  The three building blocks as Profiles computes them
   --
   --  Each lemma states the expression of a function of Profiles, of floating-point values, and says of it what
   --  the function may then state of its result. The conditions keep every operand within Rounding.Root, so each
   --  statement is conditional: Profiles computes with far larger numbers than these lemmas follow.
   ------------------------------------------------------------------------------------------------------------------

   Splitter_Value : constant Dimensioned_Float := 134_217_729.0;

   Factor_Bound : constant Dimensioned_Float := 2#1.0#E450;
   --  The largest factor whose halves are followed.

   Half_Bound : constant Dimensioned_Float := 2#1.0#E451;
   --  No upper half of such a factor is larger.

   Term_Bound : constant Dimensioned_Float := 2#1.0#E509;
   --  The largest product, and the largest term of a sum, for which what was lost is followed.

   Product_Limit : constant := 2.0**509;
   --  Term_Bound, as a real.

   function Is_High (H, A : Dimensioned_Float) return Boolean
   is (abs H <= Half_Bound and then High_Is_Near (R (H), R (A)));
   --  H is the upper half of A, as High_Half returns it.

   function High_Half_Is (H, A : Dimensioned_Float) return Boolean
   is (if abs A <= Factor_Bound then Is_High (H, A));

   procedure Lemma_High_Half_Value (A : Dimensioned_Float)
   with Post => (if abs A <= Factor_Bound then Is_High (Splitter_Value * A - (Splitter_Value * A - A), A));

   function Sum_Error_Is (L, A, B, S : Dimensioned_Float) return Boolean
   is (if abs A <= Term_Bound and then abs B <= Term_Bound and then abs S <= Term_Bound
       then In_Range (L) and then Sum_Lost_Is_Near (R (L), R (A), R (B), R (S)));
   --  L is what Sum_Error returns for the sum S of A and B.

   procedure Lemma_Sum_Error_Value (A, B, S : Dimensioned_Float)
   with
     Post =>
       (if abs A <= Term_Bound and then abs B <= Term_Bound and then abs S <= Term_Bound
        then
          In_Range ((A - (S - (S - A))) + (B - (S - A)))
          and then Sum_Lost_Is_Near (R ((A - (S - (S - A))) + (B - (S - A))), R (A), R (B), R (S)));

   function Product_Is_Followed (A, AH, X, XH, P : Dimensioned_Float) return Boolean
   is (abs A <= Factor_Bound
       and then abs X <= Factor_Bound
       and then abs P <= Term_Bound
       and then abs R (A) * abs R (X) <= Product_Limit
       and then Is_High (AH, A)
       and then Is_High (XH, X));
   --  A product, its factors and their upper halves, within the limits for which what it lost is followed.

   function Product_Error_Is (L, A, AH, X, XH, P : Dimensioned_Float) return Boolean
   is (if Product_Is_Followed (A, AH, X, XH, P)
       then In_Range (L) and then Product_Lost_Is_Near (R (L), R (A), R (X), R (P)));
   --  L is what Product_Error returns for the product P of A and X.

   procedure Lemma_Product_Error_Value (A, AH, X, XH, P : Dimensioned_Float)
   with
     Post =>
       (if Product_Is_Followed (A, AH, X, XH, P)
        then
          In_Range ((A - AH) * (X - XH) - (((P - AH * XH) - (A - AH) * XH) - AH * (X - XH)))
          and then
            Product_Lost_Is_Near
              (R ((A - AH) * (X - XH) - (((P - AH * XH) - (A - AH) * XH) - AH * (X - XH))), R (A), R (X), R (P)));

   ------------------------------------------------------------------------------------------------------------------
   --  The scheme
   --
   --  The polynomial is X * (C1 + X * (C2 + X * (C3 + X * (C4 + X * C5)))). One level of the scheme takes the sum S
   --  of the level above, multiplies it by X and adds the next coefficient C, and takes what the scheme has lost
   --  so far, multiplies it by X and adds what this product and this sum lost. The lemmas follow a level with two
   --  bounds: Tracks, of the sum against the exact value of the plain scheme, as Rounding has it, and Is_Lost, of
   --  what has been lost, relative to the magnitude of the terms of the sum.
   ------------------------------------------------------------------------------------------------------------------

   Level_Max : constant := 2.0**424;
   --  The largest magnitude of the terms of a sum of the scheme.

   Level_Slack_Max : constant := 8.0 * Step;
   --  The largest relative part of the bound of a sum of the scheme.

   Level_Residue_Max : constant := 2.0**(-600);
   --  The largest absolute part of that bound.

   Lost_Step : constant := 2.0**(-48);
   --  What one level adds to the bound of what the scheme has lost, relative to the magnitude of the terms of
   --  its sum: 32 rounding errors.

   Lost_Slack_Max : constant := 4.0 * Lost_Step;
   --  The largest relative part of the bound of what the scheme has lost.

   Lost_Residue_Max : constant := 2.0**(-120);
   --  The largest absolute part of that bound.

   Lost_Residue_Step : constant := 2.0**(-500);
   --  What one level adds to the absolute part.

   function Tracks (V : Real; S : Dimensioned_Float; M, B, U, A : Real) return Boolean
   is (Close (V, S, M, U, A)
       and then Within_Limits (M, B, U, A)
       and then B <= Level_Max
       and then U <= Level_Slack_Max
       and then A <= Level_Residue_Max);
   --  S is a sum of the plain scheme whose exact value is V and the magnitude of whose terms is M.

   function Is_Lost (RK : Dimensioned_Float; M, Q, B : Real) return Boolean
   is (abs R (RK) <= Q * M + B
       and then Q >= 0.0
       and then Q <= Lost_Slack_Max
       and then B >= 0.0
       and then B <= Lost_Residue_Max);
   --  RK is what the scheme has lost so far, for a sum the magnitude of whose terms is M.

   function Product_Inputs (S_Up, X : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up : Real) return Boolean
   is (X >= 0.0
       and then R (X) <= Offset_Limit
       and then Tracks (V_Up, S_Up, M_Up, B_Up, U_Up, A_Up)
       and then In_Range (S_Up)
       and then In_Range (X)
       and then In_Range (S_Up * X));
   --  A sum of the scheme and the time, within the limits of the lemmas.

   procedure Lemma_Product_Inputs (S_Up, X : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up : Real)
   with
     Pre  => X >= 0.0 and then R (X) <= Offset_Limit and then Tracks (V_Up, S_Up, M_Up, B_Up, U_Up, A_Up),
     Post => Product_Inputs (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up);
   --  The factors of the product of a level, and the product, are within Rounding.Root.

   function Lost_By_Product (LP, S_Up, X : Dimensioned_Float) return Boolean
   is (In_Range (LP) and then Product_Lost_Is_Near (R (LP), R (S_Up), R (X), R (S_Up * X)))
   with Pre => In_Range (S_Up) and then In_Range (X);

   function Lost_By_Sum (LS, P, C : Dimensioned_Float) return Boolean
   is (In_Range (LS) and then Sum_Lost_Is_Near (R (LS), R (P), R (C), R (P + C)))
   with Pre => In_Range (P) and then In_Range (C);
   --  What Product_Error and Sum_Error return for a product and a sum of the scheme.

   function Level_Inputs (S_Up, X, C : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC : Real) return Boolean
   is (Product_Inputs (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up)
       and then abs R (C) <= BC
       and then B_Up * Offset_Limit + BC <= Level_Max
       and then In_Range (C));
   --  The same with the next coefficient, whose magnitude is at most BC.

   procedure Lemma_Level_Inputs (S_Up, X, C : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC : Real)
   with
     Pre  =>
       Product_Inputs (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up)
       and then abs R (C) <= BC
       and then B_Up * Offset_Limit + BC <= Level_Max,
     Post => Level_Inputs (S_Up, X, C, V_Up, M_Up, B_Up, U_Up, A_Up, BC);

   procedure Lemma_Plain_Level (S_Up, X, C : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, U, A : Real)
   with
     Pre  =>
       Level_Inputs (S_Up, X, C, V_Up, M_Up, B_Up, U_Up, A_Up, BC)
       and then U >= U_Up + 2.0 * Step
       and then U <= Level_Slack_Max
       and then A >= 4.0 * Offset_Limit * A_Up + 3.0 * Eta
       and then A <= Level_Residue_Max,
     Post =>
       Tracks (V_Up * R (X) + R (C), S_Up * X + C, M_Up * R (X) + abs R (C), B_Up * Offset_Limit + BC, U, A)
       and then In_Range (S_Up * X + C);
   --  The sum of a level.

   procedure Lemma_First_Lost (S_Up, X, C, LP, LS : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, B : Real)
   with
     Pre  =>
       Level_Inputs (S_Up, X, C, V_Up, M_Up, B_Up, U_Up, A_Up, BC)
       and then Lost_By_Product (LP, S_Up, X)
       and then Lost_By_Sum (LS, S_Up * X, C)
       and then B >= Lost_Residue_Step
       and then B <= Lost_Residue_Max,
     Post => In_Range (LP + LS) and then Is_Lost (LP + LS, M_Up * R (X) + abs R (C), Lost_Step, B);
   --  What the first level has lost: the sum of what its product and its sum lost.

   procedure Lemma_Next_Lost
     (S_Up, X, C, LP, LS, R_Up : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, BC, Q_Up, BR_Up, Q, B : Real)
   with
     Pre  =>
       Level_Inputs (S_Up, X, C, V_Up, M_Up, B_Up, U_Up, A_Up, BC)
       and then Lost_By_Product (LP, S_Up, X)
       and then Lost_By_Sum (LS, S_Up * X, C)
       and then In_Range (R_Up)
       and then Is_Lost (R_Up, M_Up, Q_Up, BR_Up)
       and then Q >= Q_Up + Lost_Step
       and then Q <= Lost_Slack_Max
       and then B >= 2.0 * Offset_Limit * BR_Up + Lost_Residue_Step
       and then B <= Lost_Residue_Max,
     Post =>
       In_Range (LP + LS)
       and then In_Range (R_Up * X)
       and then In_Range (R_Up * X + (LP + LS))
       and then Is_Lost (R_Up * X + (LP + LS), M_Up * R (X) + abs R (C), Q, B);
   --  What a later level has lost: what the level above had lost, times X, and what its own product and sum
   --  lost.

   Compensated_Slack : constant := 2.0**(-44);
   --  How far, relative to the magnitude of its terms, the compensated polynomial is from the exact one: nine
   --  operations of the plain scheme, as Rounding counts them, and what the lost parts are bounded by.

   procedure Lemma_Result (S_Up, X, LP, R_Up : Dimensioned_Float; V_Up, M_Up, B_Up, U_Up, A_Up, Q_Up, BR_Up, A : Real)
   with
     Pre  =>
       Product_Inputs (S_Up, X, V_Up, M_Up, B_Up, U_Up, A_Up)
       and then Lost_By_Product (LP, S_Up, X)
       and then In_Range (R_Up)
       and then Is_Lost (R_Up, M_Up, Q_Up, BR_Up)
       and then A >= 2.0 * Offset_Limit * BR_Up + Lost_Residue_Step,
     Post =>
       In_Range (R_Up * X)
       and then In_Range (R_Up * X + LP)
       and then abs (R (S_Up * X + (R_Up * X + LP)) - V_Up * R (X)) <= Compensated_Slack * (M_Up * R (X)) + A;
   --  The result: the last product of the plain scheme, and what was lost, times X, with what that product lost.

   ------------------------------------------------------------------------------------------------------------------
   --  The scheme as Profiles computes it
   --
   --  Compensated_Local has five coefficients, of which C_5 is that of the highest power, and the time X. Level K
   --  of the scheme forms the sum S_K = S_(K+1) * X + C_K, with S_5 = C_5, and R_K, what the scheme has lost down to
   --  that level. The lemmas below are those above with the bounds of each level filled in, for coefficients
   --  within K_1 to K_5, which the coefficients of a stage of a ramp within the limits of Evaluation are. Like the
   --  lemmas of the building blocks they are conditional, and each states the conditions under which the
   --  floating-point expressions of the next can be written.
   ------------------------------------------------------------------------------------------------------------------

   subtype Level is Integer range 1 .. 5;

   K_1 : constant := 2.0**413;
   K_2 : constant := 2.0**330;
   K_3 : constant := 2.0**248;
   K_4 : constant := 2.0**167;
   K_5 : constant := 2.0**80;
   --  The largest magnitudes of the coefficients.

   Coefficient_Bound : constant Dimensioned_Float := 2#1.0#E424;
   --  No coefficient is larger.

   function Is_Offset_Time (X : Dimensioned_Float) return Boolean
   is (X >= 0.0 and then R (X) <= Offset_Limit);

   function Coefficients_Are_Small (C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float) return Boolean
   is (abs R (C_1) <= K_1
       and then abs R (C_2) <= K_2
       and then abs R (C_3) <= K_3
       and then abs R (C_4) <= K_4
       and then abs R (C_5) <= K_5);

   function Partial (K : Level; C_1, C_2, C_3, C_4, C_5, X : Real) return Real
   is (case K is
         when 5 => C_5,
         when 4 => C_5 * X + C_4,
         when 3 => (C_5 * X + C_4) * X + C_3,
         when 2 => ((C_5 * X + C_4) * X + C_3) * X + C_2,
         when 1 => (((C_5 * X + C_4) * X + C_3) * X + C_2) * X + C_1);
   --  The sum of level K of the plain scheme, in exact arithmetic.

   function Polynomial (C_1, C_2, C_3, C_4, C_5, X : Real) return Real
   is (Partial (1, C_1, C_2, C_3, C_4, C_5, X) * X);
   --  X * (C_1 + X * (C_2 + X * (C_3 + X * (C_4 + X * C_5)))).

   B_5 : constant := K_5;
   B_4 : constant := B_5 * Offset_Limit + K_4;
   B_3 : constant := B_4 * Offset_Limit + K_3;
   B_2 : constant := B_3 * Offset_Limit + K_2;
   B_1 : constant := B_2 * Offset_Limit + K_1;

   function Level_Bound (K : Level) return Real
   is (case K is
         when 5 => B_5,
         when 4 => B_4,
         when 3 => B_3,
         when 2 => B_2,
         when 1 => B_1);

   function Level_Coefficient_Bound (K : Level) return Real
   is (case K is
         when 5 => K_5,
         when 4 => K_4,
         when 3 => K_3,
         when 2 => K_2,
         when 1 => K_1);

   function Level_Slack (K : Level) return Real
   is (case K is
         when 5 => 0.0,
         when 4 => 2.0 * Step,
         when 3 => 4.0 * Step,
         when 2 => 6.0 * Step,
         when 1 => 8.0 * Step);

   A_4 : constant := 2.0**(-1073);
   A_3 : constant := 2.0**(-986);
   A_2 : constant := 2.0**(-899);
   A_1 : constant := 2.0**(-812);

   function Level_Residue (K : Level) return Real
   is (case K is
         when 5 => 0.0,
         when 4 => A_4,
         when 3 => A_3,
         when 2 => A_2,
         when 1 => A_1);

   function Lost_Slack (K : Level) return Real
   is (case K is
         when 5 => 0.0,
         when 4 => Lost_Step,
         when 3 => 2.0 * Lost_Step,
         when 2 => 3.0 * Lost_Step,
         when 1 => 4.0 * Lost_Step);

   BR_4 : constant := 2.0**(-500);
   BR_3 : constant := 2.0**(-414);
   BR_2 : constant := 2.0**(-328);
   BR_1 : constant := 2.0**(-242);

   function Lost_Residue (K : Level) return Real
   is (case K is
         when 5 => 0.0,
         when 4 => BR_4,
         when 3 => BR_3,
         when 2 => BR_2,
         when 1 => BR_1);
   --  The bounds of each level: of the magnitude of the terms of its sum, of the relative and absolute parts of
   --  the bound of the sum, and of the relative and absolute parts of the bound of what has been lost.

   Compensated_Residue : constant := 2.0**(-156);
   --  How far the compensated polynomial is from the exact one beyond Compensated_Slack.

   function Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) return Boolean
   is (Is_Offset_Time (X) and then Coefficients_Are_Small (C_1, C_2, C_3, C_4, C_5));

   function Coefficient (K : Level; C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float) return Dimensioned_Float
   is (case K is
         when 5 => C_5,
         when 4 => C_4,
         when 3 => C_3,
         when 2 => C_2,
         when 1 => C_1);

   function Sum_Tracks
     (S : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) return Boolean
   is (Tracks
         (Partial (K, R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X)),
          S,
          Partial (K, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X)),
          Level_Bound (K),
          Level_Slack (K),
          Level_Residue (K)));
   --  S is the sum of level K.

   function Is_Carried
     (RK : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) return Boolean
   is (In_Range (RK)
       and then
         Is_Lost
           (RK,
            Partial (K, abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X)),
            Lost_Slack (K),
            Lost_Residue (K)));
   --  RK is what the scheme has lost down to level K.

   function Product_Is_Small (S, X : Dimensioned_Float) return Boolean
   is (In_Range (S)
       and then In_Range (X)
       and then In_Range (S * X)
       and then abs S <= Factor_Bound
       and then abs X <= Factor_Bound
       and then abs (S * X) <= Term_Bound
       and then abs R (S) * abs R (X) <= Product_Limit);
   --  The product of a sum of the scheme and the time, within the limits of the building blocks.

   function Coefficients_In_Range (C_1, C_2, C_3, C_4, C_5 : Dimensioned_Float) return Boolean
   is (abs C_1 <= Coefficient_Bound
       and then abs C_2 <= Coefficient_Bound
       and then abs C_3 <= Coefficient_Bound
       and then abs C_4 <= Coefficient_Bound
       and then abs C_5 <= Coefficient_Bound);

   procedure Lemma_Scheme_Start (C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   with
     Post =>
       (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
        then Sum_Tracks (C_5, 5, C_1, C_2, C_3, C_4, C_5, X) and then Coefficients_In_Range (C_1, C_2, C_3, C_4, C_5));
   --  The first sum is the coefficient of the highest power.

   procedure Lemma_Scheme_Product (S : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   with
     Post =>
       (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X) and then Sum_Tracks (S, K, C_1, C_2, C_3, C_4, C_5, X)
        then Product_Is_Small (S, X));
   --  The product of a level may be formed, and Product_Error follows what it lost.

   procedure Lemma_Scheme_Sum (S_Up, C : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   with
     Pre  => K <= 4,
     Post =>
       (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then abs C <= Coefficient_Bound
          and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5)
        then
          In_Range (S_Up * X + C)
          and then abs (S_Up * X + C) <= Term_Bound
          and then Sum_Tracks (S_Up * X + C, K, C_1, C_2, C_3, C_4, C_5, X));
   --  The sum of a level is the sum of that level of the plain scheme.

   procedure Lemma_Scheme_Lost
     (S_Up, C, LP, LS, R_Up : Dimensioned_Float; K : Level; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   with
     Pre  => K <= 4,
     Post =>
       (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then abs C <= Coefficient_Bound
          and then C = Coefficient (K, C_1, C_2, C_3, C_4, C_5)
          and then Lost_By_Product (LP, S_Up, X)
          and then Lost_By_Sum (LS, S_Up * X, C)
          and then In_Range (R_Up)
          and then (if K <= 3 then Is_Carried (R_Up, K + 1, C_1, C_2, C_3, C_4, C_5, X))
        then
          In_Range (LP + LS)
          and then
            (if K = 4
             then Is_Carried (LP + LS, K, C_1, C_2, C_3, C_4, C_5, X)
             else
               In_Range (R_Up * X)
               and then In_Range (R_Up * X + (LP + LS))
               and then Is_Carried (R_Up * X + (LP + LS), K, C_1, C_2, C_3, C_4, C_5, X)));
   --  What the scheme has lost down to a level.

   function Is_Accurate (F, C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float) return Boolean
   is (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
       then
         abs (R (F) - Polynomial (R (C_1), R (C_2), R (C_3), R (C_4), R (C_5), R (X)))
         <= Compensated_Slack
            * Polynomial (abs R (C_1), abs R (C_2), abs R (C_3), abs R (C_4), abs R (C_5), R (X))
            + Compensated_Residue);
   --  F is the polynomial with the coefficients C_1 to C_5 at X, to within Compensated_Slack of the magnitude of
   --  its terms.

   procedure Lemma_Scheme_Result (S_Up, LP, R_Up : Dimensioned_Float; C_1, C_2, C_3, C_4, C_5, X : Dimensioned_Float)
   with
     Post =>
       (if Scheme_Inputs (C_1, C_2, C_3, C_4, C_5, X)
          and then Sum_Tracks (S_Up, 1, C_1, C_2, C_3, C_4, C_5, X)
          and then Product_Is_Small (S_Up, X)
          and then Lost_By_Product (LP, S_Up, X)
          and then In_Range (R_Up)
          and then Is_Carried (R_Up, 1, C_1, C_2, C_3, C_4, C_5, X)
        then
          In_Range (R_Up * X)
          and then In_Range (R_Up * X + LP)
          and then Is_Accurate (S_Up * X + (R_Up * X + LP), C_1, C_2, C_3, C_4, C_5, X));
   --  The result of the scheme.

end Prunt.Motion_Planner.Trajectory.Evaluation.Compensated;
