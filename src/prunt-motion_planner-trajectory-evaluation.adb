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

--  The chains of rounded operations below were written mechanically from the expressions of Distance_At_Time, one
--  call for each operation.

package body Prunt.Motion_Planner.Trajectory.Evaluation
  with SPARK_Mode => On
is

   ------------------------------------------------------------------------------------------------------------------
   --  How the proofs go
   --
   --  Each rounded operation of an expression is one call of a lemma of Trajectory.Rounding, or of the lemmas below
   --  for a division by a constant and a product by an exact time. A call states the exact value, the
   --  floating-point expression, the magnitude of its terms, a named number which the magnitude does not exceed,
   --  and the relative and absolute parts of the bound. The absolute parts of the values of a tracked state are W
   --  times a named number, so that every precondition is linear in U and W.
   ------------------------------------------------------------------------------------------------------------------

   Cap_Snap  : constant := Weight_Limit * Bound_Snap;
   Cap_Jerk  : constant := Weight_Limit * Bound_Jerk;
   Cap_Accel : constant := Weight_Limit * Bound_Accel;
   Cap_Vel   : constant := Weight_Limit * Bound_Vel;
   Cap_Dist  : constant := Weight_Limit * Bound_Dist;
   --  What the magnitudes of the terms of a tracked state of any weight do not exceed.

   Cap_Crackle_Term : constant := Offset_Limit * Crackle_Limit;
   --  Nor the product of a time into a ramp and a crackle.

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Scale_Monotone (A, B, C : Real) with Pre => A <= B and then C >= 0.0, Post => A * C <= B * C is
   begin
      null;
   end Lemma_Scale_Monotone;

   procedure Lemma_Product_Monotone (A, B, C, D : Real)
   with Pre => A >= 0.0 and then A <= B and then C >= 0.0 and then C <= D, Post => A * C <= B * D
   is
   begin
      pragma Assert (A * C <= B * C);
      pragma Assert (B * C <= B * D);
   end Lemma_Product_Monotone;

   procedure Lemma_Nested_Identity (V, A, J, S, C, D : Real)
   with
     Post =>
       S + C * D = S + Local_Snap (C, D)
       and then J + S * D + C * D * D / 2.0 = J + Local_Jerk (S, C, D)
       and then A + J * D + S * D * D / 2.0 + C * D * D * D / 6.0 = A + Local_Accel (J, S, C, D)
       and then
         V + A * D + J * D * D / 2.0 + S * D * D * D / 6.0 + C * D * D * D * D / 24.0 = V + Local_Vel (A, J, S, C, D)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Snap);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Jerk);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Accel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Vel);
   begin
      null;
   end Lemma_Nested_Identity;

   procedure Lemma_Nested_Distance_Identity (X, V, A, J, S, C, D : Real)
   with
     Post =>
       X + V * D + A * D * D / 2.0 + J * D * D * D / 6.0 + S * D * D * D * D / 24.0 + C * D * D * D * D * D / 120.0
       = X + Local_Dist (V, A, J, S, C, D)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Dist);
   begin
      null;
   end Lemma_Nested_Distance_Identity;

   procedure Lemma_Advance_Is_Nested (From : State; C, D : Real) is
   begin
      Lemma_Nested_Identity (From.Vel, From.Accel, From.Jerk, From.Snap, C, D);
      Lemma_Nested_Distance_Identity (From.Dist, From.Vel, From.Accel, From.Jerk, From.Snap, C, D);
   end Lemma_Advance_Is_Nested;

   ------------------------------------------------------------------------------------------------------------------
   --  A division by a constant
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Real_Over_2 (X, F, FQ, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (F - X) <= U * M + A
       and then abs X <= M
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then abs (FQ - F / 2.0) <= Epsilon * abs (F / 2.0) + Eta
       and then UQ >= U + Step
       and then AQ >= A + Eta,
     Post => abs (FQ - X / 2.0) <= UQ * (M / 2.0) + AQ and then abs (X / 2.0) <= M / 2.0
   is
      H : constant Real := M / 2.0;
   begin
      Lemma_Scale_Monotone (U, Slack_Max, M);
      pragma Assert (abs F <= M + Slack_Max * M + A);
      pragma Assert (U * M = 2.0 * (U * H));
      pragma Assert (abs (FQ - X / 2.0) <= Epsilon * (M + Slack_Max * M + A) / 2.0 + Eta + U * H + A / 2.0);
      pragma Assert (abs (FQ - X / 2.0) <= U * H + Step * H + A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, H);
      pragma Assert ((U + Step) * H = U * H + Step * H);
   end Lemma_Real_Over_2;

   procedure Lemma_Over_2 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (2.0) = 2.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, 2.0);
      Lemma_Real_Over_2 (X, R (F), R (F / 2.0), M, U, A, UQ, AQ);

      if Within_Limits (M / 2.0, B / 2.0, UQ, AQ) then
         Lemma_In_Range (X / 2.0, F / 2.0, M / 2.0, B / 2.0, UQ, AQ);
      end if;
   end Lemma_Over_2;

   procedure Lemma_Real_Over_6 (X, F, FQ, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (F - X) <= U * M + A
       and then abs X <= M
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then abs (FQ - F / 6.0) <= Epsilon * abs (F / 6.0) + Eta
       and then UQ >= U + Step
       and then AQ >= A + Eta,
     Post => abs (FQ - X / 6.0) <= UQ * (M / 6.0) + AQ and then abs (X / 6.0) <= M / 6.0
   is
      H : constant Real := M / 6.0;
   begin
      Lemma_Scale_Monotone (U, Slack_Max, M);
      pragma Assert (abs F <= M + Slack_Max * M + A);
      pragma Assert (U * M = 6.0 * (U * H));
      pragma Assert (abs (FQ - X / 6.0) <= Epsilon * (M + Slack_Max * M + A) / 6.0 + Eta + U * H + A / 6.0);
      pragma Assert (abs (FQ - X / 6.0) <= U * H + Step * H + A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, H);
      pragma Assert ((U + Step) * H = U * H + Step * H);
   end Lemma_Real_Over_6;

   procedure Lemma_Over_6 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (6.0) = 6.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, 6.0);
      Lemma_Real_Over_6 (X, R (F), R (F / 6.0), M, U, A, UQ, AQ);

      if Within_Limits (M / 6.0, B / 6.0, UQ, AQ) then
         Lemma_In_Range (X / 6.0, F / 6.0, M / 6.0, B / 6.0, UQ, AQ);
      end if;
   end Lemma_Over_6;

   procedure Lemma_Real_Over_12 (X, F, FQ, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (F - X) <= U * M + A
       and then abs X <= M
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then abs (FQ - F / 12.0) <= Epsilon * abs (F / 12.0) + Eta
       and then UQ >= U + Step
       and then AQ >= A + Eta,
     Post => abs (FQ - X / 12.0) <= UQ * (M / 12.0) + AQ and then abs (X / 12.0) <= M / 12.0
   is
      H : constant Real := M / 12.0;
   begin
      Lemma_Scale_Monotone (U, Slack_Max, M);
      pragma Assert (abs F <= M + Slack_Max * M + A);
      pragma Assert (U * M = 12.0 * (U * H));
      pragma Assert (abs (FQ - X / 12.0) <= Epsilon * (M + Slack_Max * M + A) / 12.0 + Eta + U * H + A / 12.0);
      pragma Assert (abs (FQ - X / 12.0) <= U * H + Step * H + A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, H);
      pragma Assert ((U + Step) * H = U * H + Step * H);
   end Lemma_Real_Over_12;

   procedure Lemma_Over_12 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (12.0) = 12.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, 12.0);
      Lemma_Real_Over_12 (X, R (F), R (F / 12.0), M, U, A, UQ, AQ);

      if Within_Limits (M / 12.0, B / 12.0, UQ, AQ) then
         Lemma_In_Range (X / 12.0, F / 12.0, M / 12.0, B / 12.0, UQ, AQ);
      end if;
   end Lemma_Over_12;

   procedure Lemma_Real_Over_24 (X, F, FQ, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (F - X) <= U * M + A
       and then abs X <= M
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then abs (FQ - F / 24.0) <= Epsilon * abs (F / 24.0) + Eta
       and then UQ >= U + Step
       and then AQ >= A + Eta,
     Post => abs (FQ - X / 24.0) <= UQ * (M / 24.0) + AQ and then abs (X / 24.0) <= M / 24.0
   is
      H : constant Real := M / 24.0;
   begin
      Lemma_Scale_Monotone (U, Slack_Max, M);
      pragma Assert (abs F <= M + Slack_Max * M + A);
      pragma Assert (U * M = 24.0 * (U * H));
      pragma Assert (abs (FQ - X / 24.0) <= Epsilon * (M + Slack_Max * M + A) / 24.0 + Eta + U * H + A / 24.0);
      pragma Assert (abs (FQ - X / 24.0) <= U * H + Step * H + A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, H);
      pragma Assert ((U + Step) * H = U * H + Step * H);
   end Lemma_Real_Over_24;

   procedure Lemma_Over_24 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (24.0) = 24.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, 24.0);
      Lemma_Real_Over_24 (X, R (F), R (F / 24.0), M, U, A, UQ, AQ);

      if Within_Limits (M / 24.0, B / 24.0, UQ, AQ) then
         Lemma_In_Range (X / 24.0, F / 24.0, M / 24.0, B / 24.0, UQ, AQ);
      end if;
   end Lemma_Over_24;

   procedure Lemma_Real_Over_120 (X, F, FQ, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (F - X) <= U * M + A
       and then abs X <= M
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then abs (FQ - F / 120.0) <= Epsilon * abs (F / 120.0) + Eta
       and then UQ >= U + Step
       and then AQ >= A + Eta,
     Post => abs (FQ - X / 120.0) <= UQ * (M / 120.0) + AQ and then abs (X / 120.0) <= M / 120.0
   is
      H : constant Real := M / 120.0;
   begin
      Lemma_Scale_Monotone (U, Slack_Max, M);
      pragma Assert (abs F <= M + Slack_Max * M + A);
      pragma Assert (U * M = 120.0 * (U * H));
      pragma Assert (abs (FQ - X / 120.0) <= Epsilon * (M + Slack_Max * M + A) / 120.0 + Eta + U * H + A / 120.0);
      pragma Assert (abs (FQ - X / 120.0) <= U * H + Step * H + A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, H);
      pragma Assert ((U + Step) * H = U * H + Step * H);
   end Lemma_Real_Over_120;

   procedure Lemma_Over_120 (X : Real; F : Dimensioned_Float; M, B, U, A, UQ, AQ : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (120.0) = 120.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, 120.0);
      Lemma_Real_Over_120 (X, R (F), R (F / 120.0), M, U, A, UQ, AQ);

      if Within_Limits (M / 120.0, B / 120.0, UQ, AQ) then
         Lemma_In_Range (X / 120.0, F / 120.0, M / 120.0, B / 120.0, UQ, AQ);
      end if;
   end Lemma_Over_120;

   ------------------------------------------------------------------------------------------------------------------
   --  A product by an exact time
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Scale (DT, F : Dimensioned_Float; X, M, B, U, A, UP, AP : Real)
   with
     Pre  =>
       DT >= 0.0
       and then R (DT) <= Offset_Limit
       and then Close (X, F, M, U, A)
       and then Within_Limits (M, B, U, A)
       and then UP >= U + Step
       and then AP >= 2.0 * Offset_Limit * A + Eta,
     Post =>
       Close (R (DT) * X, DT * F, R (DT) * M, UP, AP)
       and then R (DT) * M <= Offset_Limit * B
       and then (if Within_Limits (R (DT) * M, Offset_Limit * B, UP, AP) then In_Range (DT * F))
   is
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, R (DT));
      Lemma_In_Range (X, F, M, B, U, A);
      Lemma_Product
        (X1 => R (DT),
         X2 => X,
         F1 => DT,
         F2 => F,
         M1 => R (DT),
         M2 => M,
         B1 => Offset_Limit,
         B2 => B,
         U1 => 0.0,
         U2 => U,
         A1 => 0.0,
         A2 => A,
         U  => UP,
         A  => AP);
   end Lemma_Scale;
   --  DT is the time into a stage, or a phase time.

   ------------------------------------------------------------------------------------------------------------------
   --  The motion within a stage
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Zero_Is_Tracked is
   begin
      pragma Assert (R (0.0) = 0.0);
   end Lemma_Zero_Is_Tracked;

   procedure Lemma_Local_Snap (DT, Cr : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Snap);
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, D);
      Lemma_Exact (Cr, MC);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (C, Cr, MC, Crackle_Limit, 0.0, 0.0);
      Lemma_Product
        (X1 => D,
         X2 => C,
         F1 => DT,
         F2 => Cr,
         M1 => D,
         M2 => MC,
         B1 => Offset_Limit,
         B2 => Crackle_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
   end Lemma_Local_Snap;

   Cap_First_1 : constant := Cap_Snap + Offset_Limit * Crackle_Limit / 2.0;
   Res_First_1 : constant := 2.0 * (Residue_Snap + Eta + Twice_Eta) + Eta;

   procedure Lemma_First_1 (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real)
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
       Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Plus (Sn, Over (Times (DT, Cr), 2.0)))
       and then MS + R (DT) * abs R (Cr) / 2.0 <= Cap_First_1
       and then
         Close
           (XS + R (DT) * R (Cr) / 2.0,
            Plus (Sn, Over (Times (DT, Cr), 2.0)),
            MS + R (DT) * abs R (Cr) / 2.0,
            U + Steps_3,
            W * Res_First_1)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, D);
      Lemma_Exact (Cr, MC);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (C, Cr, MC, Crackle_Limit, 0.0, 0.0);
      Lemma_In_Range (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap);
      Lemma_Product
        (X1 => D,
         X2 => C,
         F1 => DT,
         F2 => Cr,
         M1 => D,
         M2 => MC,
         B1 => Offset_Limit,
         B2 => Crackle_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      Lemma_Over_2 (D * C, Times (DT, Cr), D * MC, Cap_Crackle_Term, Steps_1, Eta, Steps_2, Twice_Eta);
      Lemma_Sum
        (X1 => XS,
         X2 => D * C / 2.0,
         F1 => Sn,
         F2 => Over (Times (DT, Cr), 2.0),
         M1 => MS,
         M2 => D * MC / 2.0,
         B1 => Cap_Snap,
         B2 => Cap_Crackle_Term / 2.0,
         U1 => U,
         U2 => Steps_2,
         A1 => W * Residue_Snap,
         A2 => Twice_Eta,
         U  => U + Steps_3,
         A  => W * Res_First_1);
   end Lemma_First_1;

   Cap_First_2 : constant := Cap_Snap / 2.0 + Offset_Limit * Crackle_Limit / 6.0;
   Res_First_2 : constant := 2.0 * (Residue_Snap + Eta + Twice_Eta) + Eta;

   procedure Lemma_First_2 (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real)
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
       Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))
       and then MS / 2.0 + R (DT) * abs R (Cr) / 6.0 <= Cap_First_2
       and then
         Close
           (XS / 2.0 + R (DT) * R (Cr) / 6.0,
            Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)),
            MS / 2.0 + R (DT) * abs R (Cr) / 6.0,
            U + Steps_3,
            W * Res_First_2)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, D);
      Lemma_Exact (Cr, MC);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (C, Cr, MC, Crackle_Limit, 0.0, 0.0);
      Lemma_In_Range (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap);
      Lemma_Product
        (X1 => D,
         X2 => C,
         F1 => DT,
         F2 => Cr,
         M1 => D,
         M2 => MC,
         B1 => Offset_Limit,
         B2 => Crackle_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      Lemma_Over_6 (D * C, Times (DT, Cr), D * MC, Cap_Crackle_Term, Steps_1, Eta, Steps_2, Twice_Eta);
      Lemma_Over_2 (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap, U + Steps_1, W * Residue_Snap + Eta);
      Lemma_Sum
        (X1 => XS / 2.0,
         X2 => D * C / 6.0,
         F1 => Over (Sn, 2.0),
         F2 => Over (Times (DT, Cr), 6.0),
         M1 => MS / 2.0,
         M2 => D * MC / 6.0,
         B1 => Cap_Snap / 2.0,
         B2 => Cap_Crackle_Term / 6.0,
         U1 => U + Steps_1,
         U2 => Steps_2,
         A1 => W * Residue_Snap + Eta,
         A2 => Twice_Eta,
         U  => U + Steps_3,
         A  => W * Res_First_2);
   end Lemma_First_2;

   Cap_First_6 : constant := Cap_Snap / 6.0 + Offset_Limit * Crackle_Limit / 24.0;
   Res_First_6 : constant := 2.0 * (Residue_Snap + Eta + Twice_Eta) + Eta;

   procedure Lemma_First_6 (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real)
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
       Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))
       and then MS / 6.0 + R (DT) * abs R (Cr) / 24.0 <= Cap_First_6
       and then
         Close
           (XS / 6.0 + R (DT) * R (Cr) / 24.0,
            Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)),
            MS / 6.0 + R (DT) * abs R (Cr) / 24.0,
            U + Steps_3,
            W * Res_First_6)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, D);
      Lemma_Exact (Cr, MC);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (C, Cr, MC, Crackle_Limit, 0.0, 0.0);
      Lemma_In_Range (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap);
      Lemma_Product
        (X1 => D,
         X2 => C,
         F1 => DT,
         F2 => Cr,
         M1 => D,
         M2 => MC,
         B1 => Offset_Limit,
         B2 => Crackle_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      Lemma_Over_24 (D * C, Times (DT, Cr), D * MC, Cap_Crackle_Term, Steps_1, Eta, Steps_2, Twice_Eta);
      Lemma_Over_6 (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap, U + Steps_1, W * Residue_Snap + Eta);
      Lemma_Sum
        (X1 => XS / 6.0,
         X2 => D * C / 24.0,
         F1 => Over (Sn, 6.0),
         F2 => Over (Times (DT, Cr), 24.0),
         M1 => MS / 6.0,
         M2 => D * MC / 24.0,
         B1 => Cap_Snap / 6.0,
         B2 => Cap_Crackle_Term / 24.0,
         U1 => U + Steps_1,
         U2 => Steps_2,
         A1 => W * Residue_Snap + Eta,
         A2 => Twice_Eta,
         U  => U + Steps_3,
         A  => W * Res_First_6);
   end Lemma_First_6;

   Cap_First_24 : constant := Cap_Snap / 24.0 + Offset_Limit * Crackle_Limit / 120.0;
   Res_First_24 : constant := 2.0 * (Residue_Snap + Eta + Twice_Eta) + Eta;

   procedure Lemma_First_24 (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real)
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
       Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then In_Range (Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))
       and then MS / 24.0 + R (DT) * abs R (Cr) / 120.0 <= Cap_First_24
       and then
         Close
           (XS / 24.0 + R (DT) * R (Cr) / 120.0,
            Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)),
            MS / 24.0 + R (DT) * abs R (Cr) / 120.0,
            U + Steps_3,
            W * Res_First_24)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Exact (DT, D);
      Lemma_Exact (Cr, MC);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (C, Cr, MC, Crackle_Limit, 0.0, 0.0);
      Lemma_In_Range (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap);
      Lemma_Product
        (X1 => D,
         X2 => C,
         F1 => DT,
         F2 => Cr,
         M1 => D,
         M2 => MC,
         B1 => Offset_Limit,
         B2 => Crackle_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      Lemma_Over_120 (D * C, Times (DT, Cr), D * MC, Cap_Crackle_Term, Steps_1, Eta, Steps_2, Twice_Eta);
      Lemma_Over_24 (XS, Sn, MS, Cap_Snap, U, W * Residue_Snap, U + Steps_1, W * Residue_Snap + Eta);
      Lemma_Sum
        (X1 => XS / 24.0,
         X2 => D * C / 120.0,
         F1 => Over (Sn, 24.0),
         F2 => Over (Times (DT, Cr), 120.0),
         M1 => MS / 24.0,
         M2 => D * MC / 120.0,
         B1 => Cap_Snap / 24.0,
         B2 => Cap_Crackle_Term / 120.0,
         U1 => U + Steps_1,
         U2 => Steps_2,
         A1 => W * Residue_Snap + Eta,
         A2 => Twice_Eta,
         U  => U + Steps_3,
         A  => W * Res_First_24);
   end Lemma_First_24;

   procedure Lemma_Level_1 (Co, DT, Inner : Dimensioned_Float; XC, XI, MC, MI, BC, BI, UC, UI, AC, AI, UO, AO : Real)
   with
     Pre  =>
       DT >= 0.0
       and then R (DT) <= Offset_Limit
       and then Close (XC, Co, MC, UC, AC)
       and then Within_Limits (MC, BC, UC, AC)
       and then Close (XI, Inner, MI, UI, AI)
       and then Within_Limits (MI, BI, UI, AI)
       and then UO >= UC + Steps_2
       and then UO >= UI + Steps_2
       and then UO <= Slack_Max
       and then AO >= 2.0 * (AC + Eta + 2.0 * Offset_Limit * AI + Eta) + Eta
       and then AO <= Residue_Max
       and then BC + Offset_Limit * BI <= Magnitude_Max,
     Post =>
       In_Range (DT)
       and then In_Range (Co)
       and then In_Range (Inner)
       and then In_Range (Times (DT, Inner))
       and then In_Range (Plus (Co, Times (DT, Inner)))
       and then MC + R (DT) * MI <= BC + Offset_Limit * BI
       and then Close (XC + R (DT) * XI, Plus (Co, Times (DT, Inner)), MC + R (DT) * MI, UO, AO)
   is
      D : constant Real := R (DT);
   begin
      Lemma_Nonnegative (DT);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (XC, Co, MC, BC, UC, AC);
      Lemma_In_Range (XI, Inner, MI, BI, UI, AI);
      Lemma_Scale (DT, Inner, XI, MI, BI, UI, AI, UI + Steps_1, 2.0 * Offset_Limit * AI + Eta);
      Lemma_Sum
        (X1 => XC,
         X2 => D * XI,
         F1 => Co,
         F2 => Times (DT, Inner),
         M1 => MC,
         M2 => D * MI,
         B1 => BC,
         B2 => Offset_Limit * BI,
         U1 => UC,
         U2 => UI + Steps_1,
         A1 => AC,
         A2 => 2.0 * Offset_Limit * AI + Eta,
         U  => UO,
         A  => AO);
   end Lemma_Level_1;

   procedure Lemma_Level_2 (Co, DT, Inner : Dimensioned_Float; XC, XI, MC, MI, BC, BI, UC, UI, AC, AI, UO, AO : Real)
   with
     Pre  =>
       DT >= 0.0
       and then R (DT) <= Offset_Limit
       and then Close (XC, Co, MC, UC, AC)
       and then Within_Limits (MC, BC, UC, AC)
       and then Close (XI, Inner, MI, UI, AI)
       and then Within_Limits (MI, BI, UI, AI)
       and then UO >= UC + Steps_2
       and then UO >= UI + Steps_2
       and then UO <= Slack_Max
       and then AO >= 2.0 * (AC + Eta + 2.0 * Offset_Limit * AI + Eta) + Eta
       and then AO <= Residue_Max
       and then BC / 2.0 + Offset_Limit * BI <= Magnitude_Max,
     Post =>
       In_Range (DT)
       and then In_Range (Co)
       and then In_Range (Inner)
       and then In_Range (Times (DT, Inner))
       and then In_Range (Plus (Over (Co, 2.0), Times (DT, Inner)))
       and then MC / 2.0 + R (DT) * MI <= BC / 2.0 + Offset_Limit * BI
       and then
         Close (XC / 2.0 + R (DT) * XI, Plus (Over (Co, 2.0), Times (DT, Inner)), MC / 2.0 + R (DT) * MI, UO, AO)
   is
      D : constant Real := R (DT);
   begin
      Lemma_Nonnegative (DT);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (XC, Co, MC, BC, UC, AC);
      Lemma_In_Range (XI, Inner, MI, BI, UI, AI);
      Lemma_Over_2 (XC, Co, MC, BC, UC, AC, UC + Steps_1, AC + Eta);
      Lemma_Scale (DT, Inner, XI, MI, BI, UI, AI, UI + Steps_1, 2.0 * Offset_Limit * AI + Eta);
      Lemma_Sum
        (X1 => XC / 2.0,
         X2 => D * XI,
         F1 => Over (Co, 2.0),
         F2 => Times (DT, Inner),
         M1 => MC / 2.0,
         M2 => D * MI,
         B1 => BC / 2.0,
         B2 => Offset_Limit * BI,
         U1 => UC + Steps_1,
         U2 => UI + Steps_1,
         A1 => AC + Eta,
         A2 => 2.0 * Offset_Limit * AI + Eta,
         U  => UO,
         A  => AO);
   end Lemma_Level_2;

   procedure Lemma_Level_6 (Co, DT, Inner : Dimensioned_Float; XC, XI, MC, MI, BC, BI, UC, UI, AC, AI, UO, AO : Real)
   with
     Pre  =>
       DT >= 0.0
       and then R (DT) <= Offset_Limit
       and then Close (XC, Co, MC, UC, AC)
       and then Within_Limits (MC, BC, UC, AC)
       and then Close (XI, Inner, MI, UI, AI)
       and then Within_Limits (MI, BI, UI, AI)
       and then UO >= UC + Steps_2
       and then UO >= UI + Steps_2
       and then UO <= Slack_Max
       and then AO >= 2.0 * (AC + Eta + 2.0 * Offset_Limit * AI + Eta) + Eta
       and then AO <= Residue_Max
       and then BC / 6.0 + Offset_Limit * BI <= Magnitude_Max,
     Post =>
       In_Range (DT)
       and then In_Range (Co)
       and then In_Range (Inner)
       and then In_Range (Times (DT, Inner))
       and then In_Range (Plus (Over (Co, 6.0), Times (DT, Inner)))
       and then MC / 6.0 + R (DT) * MI <= BC / 6.0 + Offset_Limit * BI
       and then
         Close (XC / 6.0 + R (DT) * XI, Plus (Over (Co, 6.0), Times (DT, Inner)), MC / 6.0 + R (DT) * MI, UO, AO)
   is
      D : constant Real := R (DT);
   begin
      Lemma_Nonnegative (DT);
      Lemma_In_Range (D, DT, D, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (XC, Co, MC, BC, UC, AC);
      Lemma_In_Range (XI, Inner, MI, BI, UI, AI);
      Lemma_Over_6 (XC, Co, MC, BC, UC, AC, UC + Steps_1, AC + Eta);
      Lemma_Scale (DT, Inner, XI, MI, BI, UI, AI, UI + Steps_1, 2.0 * Offset_Limit * AI + Eta);
      Lemma_Sum
        (X1 => XC / 6.0,
         X2 => D * XI,
         F1 => Over (Co, 6.0),
         F2 => Times (DT, Inner),
         M1 => MC / 6.0,
         M2 => D * MI,
         B1 => BC / 6.0,
         B2 => Offset_Limit * BI,
         U1 => UC + Steps_1,
         U2 => UI + Steps_1,
         A1 => AC + Eta,
         A2 => 2.0 * Offset_Limit * AI + Eta,
         U  => UO,
         A  => AO);
   end Lemma_Level_6;

   Res_J_Local : constant := 2.0 * Offset_Limit * Res_First_1 + Eta;

   procedure Lemma_Local_Jerk (Sn, DT, Cr : Dimensioned_Float; XS, MS, U, W : Real) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Jerk);
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_First_1 (Sn, DT, Cr, XS, MS, U, W);
      Lemma_Scale
        (DT => DT,
         F  => Plus (Sn, Over (Times (DT, Cr), 2.0)),
         X  => XS + D * C / 2.0,
         M  => MS + D * MC / 2.0,
         B  => Cap_First_1,
         U  => U + Steps_3,
         A  => W * Res_First_1,
         UP => U + Steps_4,
         AP => W * Res_J_Local);
      pragma Assert (Res_J_Local <= Residue_Local_Jerk);
   end Lemma_Local_Jerk;

   Cap_A_2     : constant := Cap_Jerk + Offset_Limit * Cap_First_2;
   Res_A_2     : constant := 2.0 * (Residue_Jerk + Eta + 2.0 * Offset_Limit * Res_First_2 + Eta) + Eta;
   Res_A_Local : constant := 2.0 * Offset_Limit * Res_A_2 + Eta;

   procedure Lemma_Local_Accel (Jr, Sn, DT, Cr : Dimensioned_Float; XJ, XS, MJ, MS, U, W : Real) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Accel);
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_First_2 (Sn, DT, Cr, XS, MS, U, W);
      Lemma_Level_1
        (Co    => Jr,
         DT    => DT,
         Inner => Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)),
         XC    => XJ,
         XI    => XS / 2.0 + D * C / 6.0,
         MC    => MJ,
         MI    => MS / 2.0 + D * MC / 6.0,
         BC    => Cap_Jerk,
         BI    => Cap_First_2,
         UC    => U,
         UI    => U + Steps_3,
         AC    => W * Residue_Jerk,
         AI    => W * Res_First_2,
         UO    => U + Steps_5,
         AO    => W * Res_A_2);
      Lemma_Scale
        (DT => DT,
         F  => Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))),
         X  => XJ + D * (XS / 2.0 + D * C / 6.0),
         M  => MJ + D * (MS / 2.0 + D * MC / 6.0),
         B  => Cap_A_2,
         U  => U + Steps_5,
         A  => W * Res_A_2,
         UP => U + Steps_6,
         AP => W * Res_A_Local);
      pragma Assert (Res_A_Local <= Residue_Local_Accel);
   end Lemma_Local_Accel;

   Cap_V_2     : constant := Cap_Jerk / 2.0 + Offset_Limit * Cap_First_6;
   Res_V_2     : constant := 2.0 * (Residue_Jerk + Eta + 2.0 * Offset_Limit * Res_First_6 + Eta) + Eta;
   Cap_V_3     : constant := Cap_Accel + Offset_Limit * Cap_V_2;
   Res_V_3     : constant := 2.0 * (Residue_Accel + Eta + 2.0 * Offset_Limit * Res_V_2 + Eta) + Eta;
   Res_V_Local : constant := 2.0 * Offset_Limit * Res_V_3 + Eta;

   procedure Lemma_Local_Vel (Acc, Jr, Sn, DT, Cr : Dimensioned_Float; XA, XJ, XS, MA, MJ, MS, U, W : Real) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Vel);
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_First_6 (Sn, DT, Cr, XS, MS, U, W);
      Lemma_Level_2
        (Co    => Jr,
         DT    => DT,
         Inner => Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)),
         XC    => XJ,
         XI    => XS / 6.0 + D * C / 24.0,
         MC    => MJ,
         MI    => MS / 6.0 + D * MC / 24.0,
         BC    => Cap_Jerk,
         BI    => Cap_First_6,
         UC    => U,
         UI    => U + Steps_3,
         AC    => W * Residue_Jerk,
         AI    => W * Res_First_6,
         UO    => U + Steps_5,
         AO    => W * Res_V_2);
      Lemma_Level_1
        (Co    => Acc,
         DT    => DT,
         Inner => Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))),
         XC    => XA,
         XI    => XJ / 2.0 + D * (XS / 6.0 + D * C / 24.0),
         MC    => MA,
         MI    => MJ / 2.0 + D * (MS / 6.0 + D * MC / 24.0),
         BC    => Cap_Accel,
         BI    => Cap_V_2,
         UC    => U,
         UI    => U + Steps_5,
         AC    => W * Residue_Accel,
         AI    => W * Res_V_2,
         UO    => U + Steps_7,
         AO    => W * Res_V_3);
      Lemma_Scale
        (DT => DT,
         F  =>
           Plus
             (Acc, Times (DT, Plus (Over (Jr, 2.0), Times (DT, Plus (Over (Sn, 6.0), Over (Times (DT, Cr), 24.0)))))),
         X  => XA + D * (XJ / 2.0 + D * (XS / 6.0 + D * C / 24.0)),
         M  => MA + D * (MJ / 2.0 + D * (MS / 6.0 + D * MC / 24.0)),
         B  => Cap_V_3,
         U  => U + Steps_7,
         A  => W * Res_V_3,
         UP => U + Steps_8,
         AP => W * Res_V_Local);
      pragma Assert (Res_V_Local <= Residue_Local_Vel);
   end Lemma_Local_Vel;

   Cap_D_2     : constant := Cap_Jerk / 6.0 + Offset_Limit * Cap_First_24;
   Res_D_2     : constant := 2.0 * (Residue_Jerk + Eta + 2.0 * Offset_Limit * Res_First_24 + Eta) + Eta;
   Cap_D_3     : constant := Cap_Accel / 2.0 + Offset_Limit * Cap_D_2;
   Res_D_3     : constant := 2.0 * (Residue_Accel + Eta + 2.0 * Offset_Limit * Res_D_2 + Eta) + Eta;
   Cap_D_4     : constant := Cap_Vel + Offset_Limit * Cap_D_3;
   Res_D_4     : constant := 2.0 * (Residue_Vel + Eta + 2.0 * Offset_Limit * Res_D_3 + Eta) + Eta;
   Cap_D_Local : constant := Offset_Limit * Cap_D_4;
   Res_D_Local : constant := 2.0 * Offset_Limit * Res_D_4 + Eta;

   procedure Lemma_Local_Dist
     (Vel, Acc, Jr, Sn, DT, Cr : Dimensioned_Float; XV, XA, XJ, XS, MV, MA, MJ, MS, U, W : Real)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Dist);
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_First_24 (Sn, DT, Cr, XS, MS, U, W);
      Lemma_Level_6
        (Co    => Jr,
         DT    => DT,
         Inner => Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)),
         XC    => XJ,
         XI    => XS / 24.0 + D * C / 120.0,
         MC    => MJ,
         MI    => MS / 24.0 + D * MC / 120.0,
         BC    => Cap_Jerk,
         BI    => Cap_First_24,
         UC    => U,
         UI    => U + Steps_3,
         AC    => W * Residue_Jerk,
         AI    => W * Res_First_24,
         UO    => U + Steps_5,
         AO    => W * Res_D_2);
      Lemma_Level_2
        (Co    => Acc,
         DT    => DT,
         Inner => Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))),
         XC    => XA,
         XI    => XJ / 6.0 + D * (XS / 24.0 + D * C / 120.0),
         MC    => MA,
         MI    => MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0),
         BC    => Cap_Accel,
         BI    => Cap_D_2,
         UC    => U,
         UI    => U + Steps_5,
         AC    => W * Residue_Accel,
         AI    => W * Res_D_2,
         UO    => U + Steps_7,
         AO    => W * Res_D_3);
      Lemma_Level_1
        (Co    => Vel,
         DT    => DT,
         Inner =>
           Plus
             (Over (Acc, 2.0),
              Times (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))),
         XC    => XV,
         XI    => XA / 2.0 + D * (XJ / 6.0 + D * (XS / 24.0 + D * C / 120.0)),
         MC    => MV,
         MI    => MA / 2.0 + D * (MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0)),
         BC    => Cap_Vel,
         BI    => Cap_D_3,
         UC    => U,
         UI    => U + Steps_7,
         AC    => W * Residue_Vel,
         AI    => W * Res_D_3,
         UO    => U + Steps_9,
         AO    => W * Res_D_4);
      Lemma_Scale
        (DT => DT,
         F  =>
           Plus
             (Vel,
              Times
                (DT,
                 Plus
                   (Over (Acc, 2.0),
                    Times
                      (DT, Plus (Over (Jr, 6.0), Times (DT, Plus (Over (Sn, 24.0), Over (Times (DT, Cr), 120.0)))))))),
         X  => XV + D * (XA / 2.0 + D * (XJ / 6.0 + D * (XS / 24.0 + D * C / 120.0))),
         M  => MV + D * (MA / 2.0 + D * (MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0))),
         B  => Cap_D_4,
         U  => U + Steps_9,
         A  => W * Res_D_4,
         UP => U + Steps_10,
         AP => W * Res_D_Local);
      pragma Assert (Res_D_Local <= Residue_Local_Dist);
      pragma Assert (Cap_D_Local <= Bound_Local_Dist);
   end Lemma_Local_Dist;

   ------------------------------------------------------------------------------------------------------------------
   --  A state advanced through a complete stage
   ------------------------------------------------------------------------------------------------------------------

   Stage_Snap  : constant := Time_Limit * Crackle_Limit;
   Stage_Jerk  : constant := Time_Limit * (Bound_Snap + Time_Limit * Crackle_Limit / 2.0);
   Stage_Accel : constant :=
     Time_Limit * (Bound_Jerk + Time_Limit * (Bound_Snap / 2.0 + Time_Limit * Crackle_Limit / 6.0));
   Stage_Vel   : constant :=
     Time_Limit
     * (Bound_Accel
        + Time_Limit * (Bound_Jerk / 2.0 + Time_Limit * (Bound_Snap / 6.0 + Time_Limit * Crackle_Limit / 24.0)));
   Stage_Dist  : constant :=
     Time_Limit
     * (Bound_Vel
        + Time_Limit
          * (Bound_Accel / 2.0
             + Time_Limit
               * (Bound_Jerk / 6.0 + Time_Limit * (Bound_Snap / 24.0 + Time_Limit * Crackle_Limit / 120.0))));
   --  What the magnitudes of the local terms of a state of weight one, over a complete stage, do not exceed.

   Cap_Stage_Snap  : constant := Stage_Snap;
   Cap_Stage_Jerk  : constant := Weight_Limit * Stage_Jerk;
   Cap_Stage_Accel : constant := Weight_Limit * Stage_Accel;
   Cap_Stage_Vel   : constant := Weight_Limit * Stage_Vel;
   Cap_Stage_Dist  : constant := Weight_Limit * Stage_Dist;

   procedure Lemma_Nested_Bound (D, L, P, PB, I, IB : Real)
   with
     Pre  => D >= 0.0 and then D <= L and then P >= 0.0 and then P <= PB and then I >= 0.0 and then I <= IB,
     Post => P + D * I >= 0.0 and then P + D * I <= PB + L * IB and then D * I >= 0.0 and then D * I <= L * IB
   is
   begin
      Lemma_Product_Monotone (D, L, I, IB);
      Lemma_Product_Monotone (0.0, D, 0.0, I);
   end Lemma_Nested_Bound;
   --  One level of a nested form: a coefficient P plus the time D times the inner value I.

   procedure Lemma_Stage_Magnitudes (MV, MA, MJ, MS, MC, D, W : Real)
   with
     Pre  =>
       D >= 0.0
       and then D <= Time_Limit
       and then MC >= 0.0
       and then MC <= Crackle_Limit
       and then W >= 1.0
       and then MV >= 0.0
       and then MV <= W * Bound_Vel
       and then MA >= 0.0
       and then MA <= W * Bound_Accel
       and then MJ >= 0.0
       and then MJ <= W * Bound_Jerk
       and then MS >= 0.0
       and then MS <= W * Bound_Snap,
     Post =>
       Local_Snap (MC, D) >= 0.0
       and then Local_Snap (MC, D) <= Stage_Snap
       and then Local_Jerk (MS, MC, D) >= 0.0
       and then Local_Jerk (MS, MC, D) <= W * Stage_Jerk
       and then Local_Accel (MJ, MS, MC, D) >= 0.0
       and then Local_Accel (MJ, MS, MC, D) <= W * Stage_Accel
       and then Local_Vel (MA, MJ, MS, MC, D) >= 0.0
       and then Local_Vel (MA, MJ, MS, MC, D) <= W * Stage_Vel
       and then Local_Dist (MV, MA, MJ, MS, MC, D) >= 0.0
       and then Local_Dist (MV, MA, MJ, MS, MC, D) <= W * Stage_Dist
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Snap);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Jerk);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Accel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Vel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", Local_Dist);
      T : constant := Time_Limit;
      K : constant := Crackle_Limit;
   begin
      --  The crackle term of every nested form.
      Lemma_Nested_Bound (D, T, 0.0, 0.0, MC, K);
      pragma Assert (D * MC >= 0.0 and then D * MC <= T * K);

      --  Jerk
      Lemma_Nested_Bound (D, T, 0.0, 0.0, MS + D * MC / 2.0, W * Bound_Snap + T * K / 2.0);
      pragma Assert (Local_Jerk (MS, MC, D) <= W * Stage_Jerk);

      --  Acceleration
      Lemma_Nested_Bound (D, T, MJ, W * Bound_Jerk, MS / 2.0 + D * MC / 6.0, W * Bound_Snap / 2.0 + T * K / 6.0);
      Lemma_Nested_Bound
        (D,
         T,
         0.0,
         0.0,
         MJ + D * (MS / 2.0 + D * MC / 6.0),
         W * Bound_Jerk + T * (W * Bound_Snap / 2.0 + T * K / 6.0));
      pragma Assert (Local_Accel (MJ, MS, MC, D) <= W * Stage_Accel);

      --  Velocity
      Lemma_Nested_Bound
        (D, T, MJ / 2.0, W * Bound_Jerk / 2.0, MS / 6.0 + D * MC / 24.0, W * Bound_Snap / 6.0 + T * K / 24.0);
      Lemma_Nested_Bound
        (D,
         T,
         MA,
         W * Bound_Accel,
         MJ / 2.0 + D * (MS / 6.0 + D * MC / 24.0),
         W * Bound_Jerk / 2.0 + T * (W * Bound_Snap / 6.0 + T * K / 24.0));
      Lemma_Nested_Bound
        (D,
         T,
         0.0,
         0.0,
         MA + D * (MJ / 2.0 + D * (MS / 6.0 + D * MC / 24.0)),
         W * Bound_Accel + T * (W * Bound_Jerk / 2.0 + T * (W * Bound_Snap / 6.0 + T * K / 24.0)));
      pragma Assert (Local_Vel (MA, MJ, MS, MC, D) <= W * Stage_Vel);

      --  Distance
      Lemma_Nested_Bound
        (D, T, MJ / 6.0, W * Bound_Jerk / 6.0, MS / 24.0 + D * MC / 120.0, W * Bound_Snap / 24.0 + T * K / 120.0);
      Lemma_Nested_Bound
        (D,
         T,
         MA / 2.0,
         W * Bound_Accel / 2.0,
         MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0),
         W * Bound_Jerk / 6.0 + T * (W * Bound_Snap / 24.0 + T * K / 120.0));
      Lemma_Nested_Bound
        (D,
         T,
         MV,
         W * Bound_Vel,
         MA / 2.0 + D * (MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0)),
         W * Bound_Accel / 2.0 + T * (W * Bound_Jerk / 6.0 + T * (W * Bound_Snap / 24.0 + T * K / 120.0)));
      Lemma_Nested_Bound
        (D,
         T,
         0.0,
         0.0,
         MV + D * (MA / 2.0 + D * (MJ / 6.0 + D * (MS / 24.0 + D * MC / 120.0))),
         W * Bound_Vel
         + T * (W * Bound_Accel / 2.0 + T * (W * Bound_Jerk / 6.0 + T * (W * Bound_Snap / 24.0 + T * K / 120.0))));
      pragma Assert (Local_Dist (MV, MA, MJ, MS, MC, D) <= W * Stage_Dist);
   end Lemma_Stage_Magnitudes;
   --  The magnitudes of the local terms over a complete stage, whose time is a phase time.

   procedure Lemma_Component
     (X0, XL, XN : Real; F0, FL : Dimensioned_Float; M0, ML, MN, B0, BL, U0, UL, A0, AL, UN, AN : Real)
   with
     Pre  =>
       Close (X0, F0, M0, U0, A0)
       and then Within_Limits (M0, B0, U0, A0)
       and then Close (XL, FL, ML, UL, AL)
       and then Within_Limits (ML, BL, UL, AL)
       and then XN = X0 + XL
       and then MN = M0 + ML
       and then UN >= U0 + Step
       and then UN >= UL + Step
       and then AN >= 2.0 * (A0 + AL) + Eta,
     Post => In_Range (F0) and then In_Range (FL) and then Close (XN, Plus (F0, FL), MN, UN, AN)
   is
   begin
      Lemma_In_Range (X0, F0, M0, B0, U0, A0);
      Lemma_In_Range (XL, FL, ML, BL, UL, AL);
      Lemma_Sum
        (X1 => X0,
         X2 => XL,
         F1 => F0,
         F2 => FL,
         M1 => M0,
         M2 => ML,
         B1 => B0,
         B2 => BL,
         U1 => U0,
         U2 => UL,
         A1 => A0,
         A2 => AL,
         U  => UN,
         A  => AN);
   end Lemma_Component;
   --  One value of a state and its local term over a stage: XN and MN are the value and the magnitude of the
   --  terms of the state at the end of the stage.

   pragma Assert (Bound_Snap + Stage_Snap <= Weight_Advance * Bound_Snap);
   pragma Assert (Bound_Jerk + Stage_Jerk <= Weight_Advance * Bound_Jerk);
   pragma Assert (Bound_Accel + Stage_Accel <= Weight_Advance * Bound_Accel);
   pragma Assert (Bound_Vel + Stage_Vel <= Weight_Advance * Bound_Vel);
   pragma Assert (Bound_Dist + Stage_Dist <= Weight_Advance * Bound_Dist);
   --  A state advanced through a stage is within four times what it was within.

   procedure Lemma_Advance_Snap (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Pre  => Stage_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W) and then Can_Advance (U, W),
     Post =>
       Snap_Chain (DT, Cr)
       and then In_Range (Sn)
       and then Advance (M, abs R (Cr), R (DT)).Snap <= Weight_Advance * W * Bound_Snap
       and then
         Close
           (Advance (X, R (Cr), R (DT)).Snap,
            Plus (Sn, Times (DT, Cr)),
            Advance (M, abs R (Cr), R (DT)).Snap,
            U + Slack_Advance,
            Weight_Advance * W * Residue_Snap)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Advance_Is_Nested (X, C, D);
      Lemma_Advance_Is_Nested (M, MC, D);
      Lemma_Stage_Magnitudes (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D, W);
      Lemma_Local_Snap (DT, Cr);
      Lemma_Component
        (X0 => X.Snap,
         XL => Local_Snap (C, D),
         XN => Advance (X, C, D).Snap,
         F0 => Sn,
         FL => Times (DT, Cr),
         M0 => M.Snap,
         ML => Local_Snap (MC, D),
         MN => Advance (M, MC, D).Snap,
         B0 => Cap_Snap,
         BL => Cap_Stage_Snap,
         U0 => U,
         UL => Slack_Local_Snap,
         A0 => W * Residue_Snap,
         AL => Residue_Local_Snap,
         UN => U + Slack_Advance,
         AN => Weight_Advance * W * Residue_Snap);
   end Lemma_Advance_Snap;

   procedure Lemma_Advance_Jerk (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Pre  => Stage_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W) and then Can_Advance (U, W),
     Post =>
       Jerk_Chain (Sn, DT, Cr)
       and then In_Range (Jr)
       and then Advance (M, abs R (Cr), R (DT)).Jerk <= Weight_Advance * W * Bound_Jerk
       and then
         Close
           (Advance (X, R (Cr), R (DT)).Jerk,
            Plus (Jr, Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0)))),
            Advance (M, abs R (Cr), R (DT)).Jerk,
            U + Slack_Advance,
            Weight_Advance * W * Residue_Jerk)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Advance_Is_Nested (X, C, D);
      Lemma_Advance_Is_Nested (M, MC, D);
      Lemma_Stage_Magnitudes (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D, W);
      Lemma_Local_Jerk (Sn, DT, Cr, X.Snap, M.Snap, U, W);
      Lemma_Component
        (X0 => X.Jerk,
         XL => Local_Jerk (X.Snap, C, D),
         XN => Advance (X, C, D).Jerk,
         F0 => Jr,
         FL => Times (DT, Plus (Sn, Over (Times (DT, Cr), 2.0))),
         M0 => M.Jerk,
         ML => Local_Jerk (M.Snap, MC, D),
         MN => Advance (M, MC, D).Jerk,
         B0 => Cap_Jerk,
         BL => Cap_Stage_Jerk,
         U0 => U,
         UL => U + Slack_Local_Jerk,
         A0 => W * Residue_Jerk,
         AL => W * Residue_Local_Jerk,
         UN => U + Slack_Advance,
         AN => Weight_Advance * W * Residue_Jerk);
   end Lemma_Advance_Jerk;

   procedure Lemma_Advance_Accel (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Pre  => Stage_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W) and then Can_Advance (U, W),
     Post =>
       Accel_Chain (Jr, Sn, DT, Cr)
       and then In_Range (Acc)
       and then Advance (M, abs R (Cr), R (DT)).Accel <= Weight_Advance * W * Bound_Accel
       and then
         Close
           (Advance (X, R (Cr), R (DT)).Accel,
            Plus (Acc, Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0)))))),
            Advance (M, abs R (Cr), R (DT)).Accel,
            U + Slack_Advance,
            Weight_Advance * W * Residue_Accel)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Advance_Is_Nested (X, C, D);
      Lemma_Advance_Is_Nested (M, MC, D);
      Lemma_Stage_Magnitudes (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D, W);
      Lemma_Local_Accel (Jr, Sn, DT, Cr, X.Jerk, X.Snap, M.Jerk, M.Snap, U, W);
      Lemma_Component
        (X0 => X.Accel,
         XL => Local_Accel (X.Jerk, X.Snap, C, D),
         XN => Advance (X, C, D).Accel,
         F0 => Acc,
         FL => Times (DT, Plus (Jr, Times (DT, Plus (Over (Sn, 2.0), Over (Times (DT, Cr), 6.0))))),
         M0 => M.Accel,
         ML => Local_Accel (M.Jerk, M.Snap, MC, D),
         MN => Advance (M, MC, D).Accel,
         B0 => Cap_Accel,
         BL => Cap_Stage_Accel,
         U0 => U,
         UL => U + Slack_Local_Accel,
         A0 => W * Residue_Accel,
         AL => W * Residue_Local_Accel,
         UN => U + Slack_Advance,
         AN => Weight_Advance * W * Residue_Accel);
   end Lemma_Advance_Accel;

   procedure Lemma_Advance_Vel (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Pre  =>
       Stage_OK (DT, Cr)
       and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
       and then Can_Advance (U, W)
       and then Local_Vel_Is_Close (LV, DT, Cr, X, M, U, W),
     Post =>
       In_Range (Vel)
       and then In_Range (LV)
       and then Advance (M, abs R (Cr), R (DT)).Vel <= Weight_Advance * W * Bound_Vel
       and then
         Close
           (Advance (X, R (Cr), R (DT)).Vel,
            Plus (Vel, LV),
            Advance (M, abs R (Cr), R (DT)).Vel,
            U + Slack_Advance,
            Weight_Advance * W * Residue_Vel)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Advance_Is_Nested (X, C, D);
      Lemma_Advance_Is_Nested (M, MC, D);
      Lemma_Stage_Magnitudes (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D, W);
      Lemma_Component
        (X0 => X.Vel,
         XL => Local_Vel (X.Accel, X.Jerk, X.Snap, C, D),
         XN => Advance (X, C, D).Vel,
         F0 => Vel,
         FL => LV,
         M0 => M.Vel,
         ML => Local_Vel (M.Accel, M.Jerk, M.Snap, MC, D),
         MN => Advance (M, MC, D).Vel,
         B0 => Cap_Vel,
         BL => Cap_Stage_Vel,
         U0 => U,
         UL => U + Slack_Local_Vel,
         A0 => W * Residue_Vel,
         AL => W * Residue_Local_Vel,
         UN => U + Slack_Advance,
         AN => Weight_Advance * W * Residue_Vel);
   end Lemma_Advance_Vel;

   procedure Lemma_Advance_Dist (Sn, Jr, Acc, Vel, Dist, DT, Cr, LD : Dimensioned_Float; X, M : State; U, W : Real)
   with
     Pre  =>
       Stage_OK (DT, Cr)
       and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W)
       and then Can_Advance (U, W)
       and then Local_Dist_Is_Close (LD, DT, Cr, X, M, U, W),
     Post =>
       In_Range (Dist)
       and then In_Range (LD)
       and then Advance (M, abs R (Cr), R (DT)).Dist <= Weight_Advance * W * Bound_Dist
       and then
         Close
           (Advance (X, R (Cr), R (DT)).Dist,
            Plus (Dist, LD),
            Advance (M, abs R (Cr), R (DT)).Dist,
            U + Slack_Advance,
            Weight_Advance * W * Residue_Dist)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
   begin
      Lemma_Nonnegative (DT);
      Lemma_Advance_Is_Nested (X, C, D);
      Lemma_Advance_Is_Nested (M, MC, D);
      Lemma_Stage_Magnitudes (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D, W);
      Lemma_Component
        (X0 => X.Dist,
         XL => Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, C, D),
         XN => Advance (X, C, D).Dist,
         F0 => Dist,
         FL => LD,
         M0 => M.Dist,
         ML => Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D),
         MN => Advance (M, MC, D).Dist,
         B0 => Cap_Dist,
         BL => Cap_Stage_Dist,
         U0 => U,
         UL => U + Slack_Local_Dist,
         A0 => W * Residue_Dist,
         AL => W * Residue_Local_Dist,
         UN => U + Slack_Advance,
         AN => Weight_Advance * W * Residue_Dist);
   end Lemma_Advance_Dist;

   procedure Lemma_Advance (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, LD : Dimensioned_Float; X, M : State; U, W : Real) is
   begin
      if Advance_Is_Tracked (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, LD, X, M, U, W) then
         Lemma_Advance_Snap (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
         Lemma_Advance_Jerk (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
         Lemma_Advance_Accel (Sn, Jr, Acc, Vel, Dist, DT, Cr, X, M, U, W);
         Lemma_Advance_Vel (Sn, Jr, Acc, Vel, Dist, DT, Cr, LV, X, M, U, W);
         Lemma_Advance_Dist (Sn, Jr, Acc, Vel, Dist, DT, Cr, LD, X, M, U, W);
      end if;
   end Lemma_Advance;

   procedure Lemma_Local_Vel_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   is
   begin
      if Offset_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W) then
         Lemma_Local_Vel (Acc, Jr, Sn, DT, Cr, X.Accel, X.Jerk, X.Snap, M.Accel, M.Jerk, M.Snap, U, W);
      end if;
   end Lemma_Local_Vel_Of_State;

   procedure Lemma_Local_Dist_Of_State (Sn, Jr, Acc, Vel, Dist, DT, Cr : Dimensioned_Float; X, M : State; U, W : Real)
   is
   begin
      if Offset_OK (DT, Cr) and then Tracked (Sn, Jr, Acc, Vel, Dist, X, M, U, W) then
         Lemma_Local_Dist
           (Vel, Acc, Jr, Sn, DT, Cr, X.Vel, X.Accel, X.Jerk, X.Snap, M.Vel, M.Accel, M.Jerk, M.Snap, U, W);
      end if;
   end Lemma_Local_Dist_Of_State;

   ------------------------------------------------------------------------------------------------------------------
   --  The states which the evaluation starts from
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Checkpoint_12_Accel (C, T1, T2, T3 : Real)
   with
     Post =>
       C * T1 * (T1 + T2) * (2.0 * T1 + T2 + T3) - C * T1 * (T1 + T2) * (2.0 * T1 + T2) / 2.0
       = C * T1 * (T1 + T2) * (2.0 * T1 + T2 + 2.0 * T3) / 2.0
   is
   begin
      null;
   end Lemma_Checkpoint_12_Accel;

   procedure Lemma_Checkpoint_Is_Start (R : Ramp; Boundary : Boundary_Index) is
   begin
      Lemma_Start_Derivatives (R, Boundary);
      case Boundary is
         when 4      =>
            Lemma_Checkpoint_4 (R);

         when 8      =>
            Lemma_Checkpoint_8 (R);

         when 12     =>
            Lemma_Checkpoint_12 (R);
            Lemma_Checkpoint_12_Accel (R.C, R.T1, R.T2, R.T3);
            pragma Assert (Start_Accel (R, 12) = Checkpoint_12_Accel (R));

         when others =>
            null;
      end case;
   end Lemma_Checkpoint_Is_Start;

   procedure Lemma_Inputs (T1, T2, T3, T4, Cm, Vs : Dimensioned_Float) is
   begin
      if not Inputs_Bounded (T1, T2, T3, T4, Cm, Vs) then
         return;
      end if;
      pragma Assert (R (Phase_Max) = Time_Limit);
      pragma Assert (R (Crackle_Max) = Crackle_Limit);
      pragma Assert (R (Speed_Max) = Speed_Limit);
      pragma Assert (R (0.0) = 0.0);
      Rounding.Lemma_Order (T1, Phase_Max);
      Rounding.Lemma_Order (T2, Phase_Max);
      Rounding.Lemma_Order (T3, Phase_Max);
      Rounding.Lemma_Order (T4, Phase_Max);
      Lemma_Bounded (Cm, Crackle_Max);
      Lemma_Bounded (-Cm, Crackle_Max);
      Lemma_Bounded (Vs, Speed_Max);
   end Lemma_Inputs;

   procedure Lemma_Offset (T, DT, Cr : Dimensioned_Float) is
      pragma Unreferenced (Cr);
   begin
      pragma Assert (R (Offset_Max) = Offset_Limit);
      Rounding.Lemma_Order (T, Offset_Max);
      Rounding.Lemma_Order (DT, T);
   end Lemma_Offset;

   procedure Lemma_Negate (X : Real; F : Dimensioned_Float; M, B, U, A : Real) is
   begin
      Lemma_In_Range (X, F, M, B, U, A);
      pragma Assert (R (-F) = 0.0 - R (F));
   end Lemma_Negate;

   procedure Lemma_Weaken (X : Real; F : Dimensioned_Float; M, U, A, UW, AW : Real) is
      pragma Unreferenced (X, F, A, AW);
   begin
      Lemma_Scale_Monotone (U, UW, M);
   end Lemma_Weaken;

   procedure Lemma_Phase_Time (T : Dimensioned_Float) is
   begin
      if Is_Phase_Time (T) then
         pragma Assert (R (Phase_Max) = Time_Limit);
         Lemma_Nonnegative (T);
         Rounding.Lemma_Order (T, Phase_Max);
         Lemma_Exact (T, R (T));
         Lemma_In_Range (R (T), T, R (T), Time_Limit, 0.0, 0.0);
      end if;
   end Lemma_Phase_Time;

   procedure Lemma_Crackle (Cm : Dimensioned_Float) is
   begin
      if abs Cm <= Crackle_Max then
         pragma Assert (R (Crackle_Max) = Crackle_Limit);
         Lemma_Bounded (Cm, Crackle_Max);
         Lemma_Exact (Cm, abs R (Cm));
         Lemma_In_Range (R (Cm), Cm, abs R (Cm), Crackle_Limit, 0.0, 0.0);
      end if;
   end Lemma_Crackle;

   procedure Lemma_Next_Start (X, M : State; Exact : Ramp; Boundary : Boundary_Index; Cr, DT : Dimensioned_Float) is
      pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Advance);
      --  The proof is by the definitions of the states, whatever advancing a state does.
   begin
      if At_Start (X, M, Exact, Boundary) and then Is_Stage (Exact, Boundary, Cr, DT) then
         pragma
           Assert
             (Start_State (Exact, Boundary + 1)
              = Advance
                  (Start_State (Exact, Boundary), Stage_Crackle (Exact, Boundary), Stage_Time (Exact, Boundary)));
         pragma
           Assert
             (Magnitude_Start (Exact, Boundary + 1)
              = Advance
                  (Magnitude_Start (Exact, Boundary),
                   abs Stage_Crackle (Exact, Boundary),
                   Stage_Time (Exact, Boundary)));
      end if;
   end Lemma_Next_Start;

   procedure Lemma_Zero_Is_Start (Exact : Ramp) is
   begin
      null;
   end Lemma_Zero_Is_Start;

   procedure Lemma_Level_Kept (U, W : Real; Stages : Natural) is
   begin
      null;
   end Lemma_Level_Kept;

   procedure Lemma_Level (U, W : Real; Stages : Natural) is
   begin
      null;
   end Lemma_Level;

   ------------------------------------------------------------------------------------------------------------------
   --  The distance at a time
   ------------------------------------------------------------------------------------------------------------------

   Cap_Start_Travel : constant := Speed_Limit * Offset_Limit;
   Cap_Travel_1     : constant := Cap_Start_Travel + Cap_Dist;

   Res_Travel_1 : constant := 2.0 * (Eta + Residue_Dist) + Eta;
   Res_Travel_2 : constant := 2.0 * (Res_Travel_1 + Residue_Local_Dist) + Eta;

   procedure Lemma_Travel (Vs, T, Dist, LD : Dimensioned_Float; XD, XL, MD, ML, U, W : Real) is
      V  : constant Real := R (Vs);
      TT : constant Real := R (T);
   begin
      Lemma_Nonnegative (T);
      Lemma_Exact (T, TT);
      Lemma_Exact (Vs, abs V);
      Lemma_In_Range (TT, T, TT, Offset_Limit, 0.0, 0.0);
      Lemma_In_Range (V, Vs, abs V, Speed_Limit, 0.0, 0.0);
      Lemma_In_Range (XD, Dist, MD, Cap_Dist, U, W * Residue_Dist);
      Lemma_In_Range (XL, LD, ML, Bound_Local_Dist, U + Slack_Local_Dist, W * Residue_Local_Dist);
      Lemma_Product
        (X1 => V,
         X2 => TT,
         F1 => Vs,
         F2 => T,
         M1 => abs V,
         M2 => TT,
         B1 => Speed_Limit,
         B2 => Offset_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      Lemma_Sum
        (X1 => V * TT,
         X2 => XD,
         F1 => Times (Vs, T),
         F2 => Dist,
         M1 => abs V * TT,
         M2 => MD,
         B1 => Cap_Start_Travel,
         B2 => Cap_Dist,
         U1 => Steps_1,
         U2 => U,
         A1 => Eta,
         A2 => W * Residue_Dist,
         U  => U + Steps_2,
         A  => W * Res_Travel_1);
      Lemma_Sum
        (X1 => V * TT + XD,
         X2 => XL,
         F1 => Plus (Times (Vs, T), Dist),
         F2 => LD,
         M1 => abs V * TT + MD,
         M2 => ML,
         B1 => Cap_Travel_1,
         B2 => Bound_Local_Dist,
         U1 => U + Steps_2,
         U2 => U + Slack_Local_Dist,
         A1 => W * Res_Travel_1,
         A2 => W * Residue_Local_Dist,
         U  => U + Slack_Travel,
         A  => W * Res_Travel_2);
      pragma Assert (Weight_Limit * Res_Travel_2 <= Residue_Travel);
   end Lemma_Travel;

   procedure Lemma_Exact_Distance (Exact : Ramp; Stage : Stage_Index; X : State; C, D : Real)
   with
     Pre  => X = Start_State (Exact, Stage) and then C = Stage_Crackle (Exact, Stage),
     Post => State_In (Exact, Stage, D).Dist = X.Dist + Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, C, D)
   is
   begin
      Lemma_Advance_Is_Nested (X, C, D);
      pragma Assert (State_In (Exact, Stage, D) = Advance (X, C, D));
   end Lemma_Exact_Distance;
   --  The exact distance at a time into a stage, from the state at the start of the stage.

   procedure Lemma_Magnitude_Distance (Exact : Ramp; Stage : Stage_Index; M : State; MC, D : Real)
   with
     Pre  => M = Magnitude_Start (Exact, Stage) and then MC = abs Stage_Crackle (Exact, Stage),
     Post => Distance_Magnitude (Exact, Stage, D) = M.Dist + Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D)
   is
   begin
      Lemma_Advance_Is_Nested (M, MC, D);
      pragma Assert (Distance_Magnitude (Exact, Stage, D) = Advance (M, MC, D).Dist);
   end Lemma_Magnitude_Distance;
   --  The magnitude of its terms, likewise.

   procedure Lemma_Distance
     (Vs, T, Sn, Jr, Acc, Vel, Dist, LD, DT, Cr : Dimensioned_Float;
      Exact                                     : Ramp;
      Stage                                     : Stage_Index;
      X, M                                      : State;
      U, W                                      : Real)
   is
      D  : constant Real := R (DT);
      C  : constant Real := R (Cr);
      MC : constant Real := abs R (Cr);
      XL : constant Real := Local_Dist (X.Vel, X.Accel, X.Jerk, X.Snap, C, D);
      ML : constant Real := Local_Dist (M.Vel, M.Accel, M.Jerk, M.Snap, MC, D);
   begin
      if not Distance_Is_Tracked (Vs, T, Sn, Jr, Acc, Vel, Dist, LD, DT, Cr, Exact, Stage, X, M, U, W) then
         return;
      end if;
      Lemma_Travel (Vs, T, Dist, LD, X.Dist, XL, M.Dist, ML, U, W);
      Lemma_Exact_Distance (Exact, Stage, X, C, D);
      Lemma_Magnitude_Distance (Exact, Stage, M, MC, D);
      Lemma_Meets
        (X       => R (Vs) * R (T) + X.Dist + XL,
         F       => Plus (Plus (Times (Vs, T), Dist), LD),
         M       => abs R (Vs) * R (T) + M.Dist + ML,
         U       => U + Slack_Travel,
         A       => Residue_Travel,
         Slack   => Distance_Slack,
         Residue => Distance_Residue);
   end Lemma_Distance;

end Prunt.Motion_Planner.Trajectory.Evaluation;
