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

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding
  with SPARK_Mode => On
is

   function Node (X : Real; F : Raw; M, U, A, N, S, C : Real) return Boolean
   is (Close (X, F, M, U, A)
       and then M <= N * S
       and then S >= 0.0
       and then S <= C
       and then N >= 0.0
       and then N * C <= Magnitude_Max
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then A <= Residue_Max);

   Root_Real : constant := 2.0**511;
   Cube_Real : constant := 2.0**300;

   ------------------------------------------------------------------------------------------------------------------
   --  Real arithmetic
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Product_Monotone (A, B, C, D : Real)
   with Pre => A >= 0.0 and then A <= B and then C >= 0.0 and then C <= D, Post => A * C <= B * D
   is
   begin
      pragma Assert (A * C <= B * C);
      pragma Assert (B * C <= B * D);
   end Lemma_Product_Monotone;

   procedure Lemma_Scale_Monotone (A, B, C : Real)
   with Pre => A <= B and then C >= 0.0, Post => A * C <= B * C and then C * A <= C * B
   is
   begin
      null;
   end Lemma_Scale_Monotone;

   procedure Lemma_Grade_Product (M1, M2, N1, S1, N2, S2, N, S : Real)
   with
     Pre  =>
       M1 >= 0.0
       and then M1 <= N1 * S1
       and then M2 >= 0.0
       and then M2 <= N2 * S2
       and then N1 >= 0.0
       and then N2 >= 0.0
       and then S1 >= 0.0
       and then S2 >= 0.0
       and then N >= N1 * N2
       and then S = S1 * S2,
     Post => M1 * M2 <= N * S and then S >= 0.0
   is
   begin
      Lemma_Product_Monotone (M1, N1 * S1, M2, N2 * S2);
      pragma Assert ((N1 * S1) * (N2 * S2) = (N1 * N2) * (S1 * S2));
      Lemma_Scale_Monotone (N1 * N2, N, S);
   end Lemma_Grade_Product;

   ------------------------------------------------------------------------------------------------------------------
   --  Floating-point facts
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Constants is null;

   procedure Lemma_Negation (F : Raw) with Post => R (-F) = 0.0 - R (F) is
   begin
      null;
   end Lemma_Negation;

   procedure Lemma_Difference (F1, F2 : Raw)
   with Pre => In_Range (F1) and then In_Range (F2), Post => F1 - F2 = F1 + (-F2)
   is
   begin
      null;
   end Lemma_Difference;

   procedure Lemma_Square (F : Raw) with Pre => In_Range (F), Post => F**2 = F * F is
   begin
      null;
   end Lemma_Square;

   procedure Lemma_Cube (F : Raw) with Pre => In_Range (F) and then In_Range (F * F), Post => F**3 = F * F * F is
   begin
      null;
   end Lemma_Cube;

   ------------------------------------------------------------------------------------------------------------------
   --  Steps
   ------------------------------------------------------------------------------------------------------------------

   procedure Lemma_Node_Limits (X : Real; F : Raw; M, U, A, N, S, C : Real)
   with
     Pre  => Node (X, F, M, U, A, N, S, C),
     Post => Within_Limits (M, N * C, U, A) and then In_Range (F) and then M >= 0.0
   is
   begin
      Lemma_Scale_Monotone (S, C, N);
      Lemma_In_Range (X, F, M, N * C, U, A);
   end Lemma_Node_Limits;

   procedure Lemma_Node_Range (X : Real; F : Raw; M, U, A, N, S, C : Real)
   with
     Pre  =>
       Close (X, F, M, U, A)
       and then M <= N * S
       and then S >= 0.0
       and then S <= C
       and then N >= 0.0
       and then N * C <= Magnitude_Max
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then A <= Residue_Max,
     Post => In_Range (F)
   is
   begin
      Lemma_Scale_Monotone (S, C, N);
      Lemma_In_Range (X, F, M, N * C, U, A);
   end Lemma_Node_Range;

   function Step_Product
     (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, S1, C1, M2, U2, A2, N2, S2, C2, U, A, N, S, C : Real) return Boolean
   is
   begin
      Lemma_Node_Limits (X1, F1, M1, U1, A1, N1, S1, C1);
      Lemma_Node_Limits (X2, F2, M2, U2, A2, N2, S2, C2);
      Lemma_Product (X1, X2, F1, F2, M1, M2, N1 * C1, N2 * C2, U1, U2, A1, A2, U, A);
      Lemma_Grade_Product (M1, M2, N1, S1, N2, S2, N, S);
      Lemma_Product_Monotone (S1, C1, S2, C2);
      Lemma_Node_Range (X1 * X2, F1 * F2, M1 * M2, U, A, N, S, C);
      return True;
   end Step_Product;

   function Step_Sum (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, M2, U2, A2, N2, S, C, U, A, N : Real) return Boolean
   is
   begin
      Lemma_Node_Limits (X1, F1, M1, U1, A1, N1, S, C);
      Lemma_Node_Limits (X2, F2, M2, U2, A2, N2, S, C);
      Lemma_Sum (X1, X2, F1, F2, M1, M2, N1 * C, N2 * C, U1, U2, A1, A2, U, A);
      pragma Assert (M1 + M2 <= (N1 + N2) * S);
      Lemma_Scale_Monotone (N1 + N2, N, S);
      Lemma_Node_Range (X1 + X2, F1 + F2, M1 + M2, U, A, N, S, C);
      return True;
   end Step_Sum;

   function Step_Negation (X : Real; F : Raw; M, U, A, N, S, C : Real) return Boolean is
   begin
      Lemma_Node_Limits (X, F, M, U, A, N, S, C);
      Lemma_Negation (F);
      pragma Assert (abs (R (-F) - (0.0 - X)) = abs (R (F) - X));
      Lemma_Node_Range (0.0 - X, -F, M, U, A, N, S, C);
      return True;
   end Step_Negation;

   function Step_Difference
     (X1, X2 : Real; F1, F2 : Raw; M1, U1, A1, N1, M2, U2, A2, N2, S, C, U, A, N : Real) return Boolean
   is
      Negated : constant Boolean := Step_Negation (X2, F2, M2, U2, A2, N2, S, C);
      Added   : constant Boolean := Step_Sum (X1, 0.0 - X2, F1, -F2, M1, U1, A1, N1, M2, U2, A2, N2, S, C, U, A, N);
   begin
      Lemma_Node_Limits (X1, F1, M1, U1, A1, N1, S, C);
      Lemma_Node_Limits (X2, F2, M2, U2, A2, N2, S, C);
      Lemma_Difference (F1, F2);
      Lemma_Same (F1 - F2, F1 + (-F2));
      pragma Assert (X1 + (0.0 - X2) = X1 - X2);
      pragma Assert (Close (X1 - X2, F1 - F2, M1 + M2, U, A));
      Lemma_Node_Range (X1 - X2, F1 - F2, M1 + M2, U, A, N, S, C);
      return Negated and then Added;
   end Step_Difference;

   function Step_Scale (K : Real; KF : Raw; X : Real; F : Raw; M, U, A, N, S, C, UK, AK, NK : Real) return Boolean is
   begin
      Lemma_Node_Limits (X, F, M, U, A, N, S, C);
      pragma Assert (Close (K, KF, K, 0.0, 0.0));
      pragma Assert (Within_Limits (K, K, 0.0, 0.0));
      Lemma_Product (K, X, KF, F, K, M, K, N * C, 0.0, U, 0.0, A, UK, AK);
      Lemma_Scale_Monotone (M, N * S, K);
      pragma Assert (K * (N * S) = (K * N) * S);
      Lemma_Scale_Monotone (K * N, NK, S);
      Lemma_Node_Range (K * X, KF * F, K * M, UK, AK, NK, S, C);
      return True;
   end Step_Scale;

   procedure Lemma_Real_Quotient (X, RF, RQ, K, M, U, A, UQ, AQ : Real)
   with
     Pre  =>
       abs (RF - X) <= U * M + A
       and then abs X <= M
       and then K >= 1.0
       and then abs (RQ - RF / K) <= Epsilon * abs (RF / K) + Eta
       and then U >= 0.0
       and then U <= Slack_Max
       and then A >= 0.0
       and then UQ >= U + Step
       and then AQ >= 2.0 * A + Eta,
     Post => abs (RQ - X / K) <= UQ * (M / K) + AQ and then abs (X / K) <= M / K and then M / K <= M
   is
      MK : constant Real := M / K;
      XK : constant Real := X / K;
      FK : constant Real := RF / K;
      E  : constant Real := U * M + A;
   begin
      pragma Assert (MK * K = M);
      pragma Assert (MK >= 0.0);
      pragma Assert (MK <= M);
      pragma Assert (abs XK <= MK);
      pragma Assert (FK - XK = (RF - X) / K);
      pragma Assert (abs ((RF - X) / K) <= E / K);
      pragma Assert (E / K = U * MK + A / K);
      pragma Assert (A / K <= A);
      pragma Assert (abs (FK - XK) <= U * MK + A);
      pragma Assert (abs FK <= MK + U * MK + A);
      Lemma_Scale_Monotone (U, Slack_Max, MK);
      pragma Assert (Epsilon * abs FK <= Epsilon * (MK + Slack_Max * MK + A));
      pragma Assert (abs (RQ - XK) <= U * MK + A + Epsilon * (MK + Slack_Max * MK + A) + Eta);
      pragma Assert (abs (RQ - XK) <= U * MK + Step * MK + 2.0 * A + Eta);
      Lemma_Scale_Monotone (U + Step, UQ, MK);
      pragma Assert ((U + Step) * MK = U * MK + Step * MK);
   end Lemma_Real_Quotient;

   function Step_Quotient (K : Real; KF : Raw; X : Real; F : Raw; M, U, A, N, S, C, UQ, AQ, NQ : Real) return Boolean
   is
   begin
      Lemma_Node_Limits (X, F, M, U, A, N, S, C);
      Lemma_Constants;
      Lemma_Order (1.0, KF);
      pragma Assert (KF >= 1.0);
      Float_Lemmas.Lemma_Rounding_Error_Div (F, KF);
      Lemma_Real_Quotient (X, R (F), R (F / KF), K, M, U, A, UQ, AQ);
      pragma Assert (M <= (NQ * K) * S);
      pragma Assert ((NQ * K) * S = (NQ * S) * K);
      pragma Assert (M / K <= NQ * S);
      Lemma_Scale_Monotone (NQ, N, C);
      Lemma_Node_Range (X / K, F / KF, M / K, UQ, AQ, NQ, S, C);
      return True;
   end Step_Quotient;

   function Step_Square (X : Real; F : Raw; M, U, A, N, S, C, U2, A2, N2, S2, C2 : Real) return Boolean is
      Squared : constant Boolean := Step_Product (X, X, F, F, M, U, A, N, S, C, M, U, A, N, S, C, U2, A2, N2, S2, C2);
   begin
      Lemma_Node_Limits (X, F, M, U, A, N, S, C);
      Lemma_Square (F);
      Lemma_Same (F**2, F * F);
      Lemma_Node_Range (X * X, F**2, M * M, U2, A2, N2, S2, C2);
      return Squared;
   end Step_Square;

   function Step_Cube (X : Real; F : Raw; M, U, A, N, S, C, U2, A2, N2, C2, U3, A3, N3, S3, C3 : Real) return Boolean
   is
      Squared : constant Boolean :=
        Step_Product (X, X, F, F, M, U, A, N, S, C, M, U, A, N, S, C, U2, A2, N2, S * S, C2);
      Cubed   : constant Boolean :=
        Step_Product (X * X, X, F * F, F, M * M, U2, A2, N2, S * S, C2, M, U, A, N, S, C, U3, A3, N3, S3, C3);
   begin
      Lemma_Node_Limits (X, F, M, U, A, N, S, C);
      Lemma_Cube (F);
      Lemma_Same (F**3, F * F * F);
      Lemma_Node_Range (X * X * X, F**3, M * M * M, U3, A3, N3, S3, C3);
      return Squared and then Cubed;
   end Step_Cube;

   Phase_Cap    : constant := 2.0**100;
   Duration_Cap : constant := 15.0 * 2.0**100;
   --  The largest phase time and the largest duration of a bounded ramp, as reals.

   procedure Lemma_Duration (T1, T2, T3, T4 : Raw)
   with
     Pre  => Times_OK (T1, T2, T3, T4),
     Post =>
       R (T1) >= 0.0
       and then R (T2) >= 0.0
       and then R (T3) >= 0.0
       and then R (T4) >= 0.0
       and then R (T1) <= Exact_Duration (T1, T2, T3, T4)
       and then R (T2) <= Exact_Duration (T1, T2, T3, T4)
       and then R (T3) <= Exact_Duration (T1, T2, T3, T4)
       and then R (T4) <= Exact_Duration (T1, T2, T3, T4)
       and then Exact_Duration (T1, T2, T3, T4) <= Duration_Cap
       and then Exact_Duration (T1, T2, T3, T4) <= Padded (T1, T2, T3, T4)
       and then Padded (T1, T2, T3, T4) <= Time_Cap
   is
   begin
      Lemma_Nonnegative (T1);
      Lemma_Nonnegative (T2);
      Lemma_Nonnegative (T3);
      Lemma_Nonnegative (T4);
      Lemma_Order (T1, Time_Limit);
      Lemma_Order (T2, Time_Limit);
      Lemma_Order (T3, Time_Limit);
      Lemma_Order (T4, Time_Limit);
      pragma Assert (R (Time_Limit) = Phase_Cap);
   end Lemma_Duration;

   function Step_Inputs (T1, T2, T3, T4, Cm, DT : Raw) return Boolean is
   begin
      Lemma_Duration (T1, T2, T3, T4);
      Lemma_Nonnegative (DT);
      pragma Assert (R (Cube_Limit) = Cube_Real);
      Lemma_Order (DT, Cube_Limit);
      pragma Assert (DT <= Cube_Limit);
      Lemma_Bounded (Cm, Crackle_Limit);
      pragma Assert (R (Crackle_Limit) = Crackle_Cap);
      Lemma_Exact (Cm, abs R (Cm));
      Lemma_Exact (T1, R (T1));
      Lemma_Exact (T2, R (T2));
      Lemma_Exact (T3, R (T3));
      Lemma_Exact (T4, R (T4));
      Lemma_Exact (DT, R (DT));
      return True;
   end Step_Inputs;

   function Step_Constants return Boolean is
   begin
      Lemma_Constants;
      return True;
   end Step_Constants;

   procedure Lemma_Phase_Offsets (T1, T2, T3, T4 : Raw) is
   begin
      Lemma_Duration (T1, T2, T3, T4);
      pragma Assert (R (0.0) = 0.0);
   end Lemma_Phase_Offsets;

   ------------------------------------------------------------------------------------------------------------------
   --  The stage which a time is found in
   ------------------------------------------------------------------------------------------------------------------

   function Boundary_Tracked (F, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index) return Boolean
   is (abs (R (F) - Boundary_Time (Times_Model (T1, T2, T3, T4), Boundary))
       <= Boundary_Unit_Slack * Exact_Duration (T1, T2, T3, T4) + Boundary_Unit_Residue);

   function Selected (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index) return Boolean
   is (DT >= 0.0
       and then T >= 0.0
       and then R (DT) <= Stage_Time (Times_Model (T1, T2, T3, T4), Stage) + Time_Error (T1, T2, T3, T4)
       and then
         abs (Boundary_Time (Times_Model (T1, T2, T3, T4), Stage) + R (DT) - Exact_Time (T1, T2, T3, T4, T))
         <= Time_Error (T1, T2, T3, T4));

   procedure Lemma_Times_Model (T1, T2, T3, T4 : Raw; Boundary : Boundary_Index)
   with
     Pre  => Times_OK (T1, T2, T3, T4),
     Post =>
       Is_Ramp (Times_Model (T1, T2, T3, T4))
       and then Total_Time (Times_Model (T1, T2, T3, T4)) = Exact_Duration (T1, T2, T3, T4)
       and then Boundary_Time (Times_Model (T1, T2, T3, T4), Boundary) >= 0.0
       and then Boundary_Time (Times_Model (T1, T2, T3, T4), Boundary) <= Exact_Duration (T1, T2, T3, T4)
   is
   begin
      Lemma_Duration (T1, T2, T3, T4);
      Continuity.Lemma_Boundary_Range (Times_Model (T1, T2, T3, T4), Boundary);
   end Lemma_Times_Model;

   procedure Lemma_Real_Range (F : Raw) with Pre => abs R (F) <= Root_Real, Post => In_Range (F) is
   begin
      pragma Assert (R (Root) = Root_Real);
      pragma Assert (R (-Root) = 0.0 - Root_Real);
      Lemma_Order (F, Root);
      Lemma_Order (-Root, F);
   end Lemma_Real_Range;
   --  A value which denotes a real within the limit is within it.

   procedure Lemma_Boundary (T1, T2, T3, T4, F : Raw; X, M, U, A, N : Real; Boundary : Boundary_Index) is
      D : constant Real := Exact_Duration (T1, T2, T3, T4);
   begin
      Lemma_Times_Model (T1, T2, T3, T4, Boundary);
      Lemma_Node_Limits (X, F, M, U, A, N, Padded (T1, T2, T3, T4), Time_Cap);
      Lemma_Scale_Monotone (M, D, U);
      Lemma_Scale_Monotone (U, Boundary_Unit_Slack, D);
      pragma Assert (abs (R (F) - X) <= Boundary_Unit_Slack * D + Boundary_Unit_Residue);
   end Lemma_Boundary;

   procedure Lemma_Boundary_Same (F1, F2, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index) is
   begin
      Lemma_Same (F1, F2);
   end Lemma_Boundary_Same;

   procedure Lemma_Boundary_Range (F, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index)
   with
     Pre  => Times_OK (T1, T2, T3, T4) and then Boundary_Tracked (F, T1, T2, T3, T4, Boundary),
     Post => In_Range (F) and then abs R (F) <= Time_Cap
   is
   begin
      Lemma_Times_Model (T1, T2, T3, T4, Boundary);
      Lemma_Real_Range (F);
   end Lemma_Boundary_Range;

   procedure Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper : Raw; Stage : Stage_Index) is
      Ex    : constant Ramp := Times_Model (T1, T2, T3, T4);
      D     : constant Real := Exact_Duration (T1, T2, T3, T4);
      BL    : constant Real := Boundary_Time (Ex, Stage);
      Len   : constant Real := Stage_Time (Ex, Stage);
      Beta  : constant Real := Boundary_Unit_Slack * D + Boundary_Unit_Residue;
      Gap   : constant Real := R (T) - R (Lower);
      Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
   begin
      Lemma_Times_Model (T1, T2, T3, T4, Stage);
      Lemma_Times_Model (T1, T2, T3, T4, Stage + 1);
      Continuity.Lemma_Next_Boundary (Ex, Stage);
      Lemma_Boundary_Range (Lower, T1, T2, T3, T4, Stage);
      Lemma_Boundary_Range (Upper, T1, T2, T3, T4, Stage + 1);
      Lemma_Nonnegative (T);
      Lemma_Order (T, Upper);
      Lemma_Order (Lower, T);
      Lemma_Real_Range (T);
      pragma Assert (T - Lower >= 0.0);
      Lemma_Nonnegative (T - Lower);
      Float_Lemmas.Lemma_Rounding_Error_Sub (T, Lower);
      pragma Assert (Gap >= 0.0);
      pragma Assert (Gap <= Len + 2.0 * Beta);
      pragma Assert (Len <= D);
      pragma Assert (abs (R (T - Lower) - Gap) <= Epsilon * (D + 2.0 * Beta) + Eta);
      pragma Assert (R (T - Lower) <= Len + Time_Error (T1, T2, T3, T4));
      pragma Assert (abs (R (T) - Tstar) <= Beta);
      pragma Assert (BL + R (T - Lower) - Tstar = (BL - R (Lower)) + (R (T - Lower) - Gap) + (R (T) - Tstar));
      pragma Assert (abs (BL + R (T - Lower) - Tstar) <= Time_Error (T1, T2, T3, T4));
   end Lemma_Selected;

   procedure Lemma_Selected_First (T1, T2, T3, T4, T, Upper : Raw) is
      Ex   : constant Ramp := Times_Model (T1, T2, T3, T4);
      D    : constant Real := Exact_Duration (T1, T2, T3, T4);
      Beta : constant Real := Boundary_Unit_Slack * D + Boundary_Unit_Residue;
   begin
      Lemma_Times_Model (T1, T2, T3, T4, 1);
      Lemma_Times_Model (T1, T2, T3, T4, 2);
      Lemma_Boundary_Range (Upper, T1, T2, T3, T4, 2);
      Lemma_Nonnegative (T);
      Lemma_Order (T, Upper);
      pragma Assert (Boundary_Time (Ex, 1) = 0.0);
      pragma Assert (Boundary_Time (Ex, 2) = Stage_Time (Ex, 1));
      pragma Assert (R (T) <= Stage_Time (Ex, 1) + Beta);
      pragma Assert (abs (R (T) - Exact_Time (T1, T2, T3, T4, T)) <= Beta);
   end Lemma_Selected_First;

   procedure Lemma_Selected_Offset (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index) is
      Ex : constant Ramp := Times_Model (T1, T2, T3, T4);
   begin
      Lemma_Times_Model (T1, T2, T3, T4, Stage);
      Lemma_Times_Model (T1, T2, T3, T4, Stage + 1);
      Continuity.Lemma_Next_Boundary (Ex, Stage);
      pragma Assert (Stage_Time (Ex, Stage) <= Exact_Duration (T1, T2, T3, T4));
   end Lemma_Selected_Offset;

   procedure Lemma_Boundary_Meaning (F, T1, T2, T3, T4 : Raw; Boundary : Boundary_Index) is null;

   procedure Lemma_Selected_Meaning (T1, T2, T3, T4, T, DT : Raw; Stage : Stage_Index) is null;

   procedure Lemma_Selected_Same (T1, T2, T3, T4, T, DT_1, DT_2 : Raw; Stage : Stage_Index) is
   begin
      Lemma_Same (DT_1, DT_2);
   end Lemma_Selected_Same;

   procedure Lemma_Selected_Capped (T1, T2, T3, T4, T, DT, Upper, Len, X : Raw; Stage : Stage_Index) is
      Ex    : constant Ramp := Times_Model (T1, T2, T3, T4);
      D     : constant Real := Exact_Duration (T1, T2, T3, T4);
      BL    : constant Real := Boundary_Time (Ex, Stage);
      Beta  : constant Real := Boundary_Unit_Slack * D + Boundary_Unit_Residue;
      Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
   begin
      Lemma_Times_Model (T1, T2, T3, T4, Stage);
      Lemma_Times_Model (T1, T2, T3, T4, Stage + 1);
      Continuity.Lemma_Next_Boundary (Ex, Stage);
      Lemma_Order (T, Upper);
      Lemma_Order (X, DT);
      Lemma_Order (X, Len);
      Lemma_Nonnegative (Len);
      pragma Assert (D >= 0.0);
      pragma Assert (Beta <= Time_Error (T1, T2, T3, T4));
      if X = DT then
         Lemma_Same (X, DT);
         pragma Assert (abs (BL + R (X) - Tstar) <= Time_Error (T1, T2, T3, T4));
      else
         Lemma_Same (X, Len);
         pragma Assert (R (X) = Stage_Time (Ex, Stage));
         pragma Assert (BL + R (X) = Boundary_Time (Ex, Stage + 1));
         pragma Assert (Tstar <= R (T));
         pragma Assert (R (T) <= Boundary_Time (Ex, Stage + 1) + Beta);
         pragma Assert (BL + R (X) - Tstar >= 0.0 - Time_Error (T1, T2, T3, T4));
         pragma Assert (BL + R (X) <= BL + R (DT));
         pragma Assert (BL + R (X) - Tstar <= Time_Error (T1, T2, T3, T4));
         pragma Assert (abs (BL + R (X) - Tstar) <= Time_Error (T1, T2, T3, T4));
      end if;
   end Lemma_Selected_Capped;

   ------------------------------------------------------------------------------------------------------------------
   --  What the quantities share
   ------------------------------------------------------------------------------------------------------------------

   function Count (Stage : Stage_Index) return Real
   is (case Stage is
         when 1  => 1.0,
         when 2  => 2.0,
         when 3  => 3.0,
         when 4  => 4.0,
         when 5  => 5.0,
         when 6  => 6.0,
         when 7  => 7.0,
         when 8  => 8.0,
         when 9  => 9.0,
         when 10 => 10.0,
         when 11 => 11.0,
         when 12 => 12.0,
         when 13 => 13.0,
         when 14 => 14.0,
         when 15 => 15.0);
   --  The number of a stage, as a real: how many units of error a stage may have.

   procedure Lemma_Count (Stage : Stage_Index)
   with
     Post =>
       Count (Stage) >= 1.0
       and then Count (Stage) <= 15.0
       and then (if Stage >= 2 then Count (Stage) = Count (Stage - 1) + 1.0 and then Count (Stage - 1) <= 14.0)
   is
   begin
      null;
   end Lemma_Count;

   procedure Lemma_Same_Times (T1, T2, T3, T4, Cm, Vs : Raw; Stage : Stage_Index)
   with
     Pre  => Times_OK (T1, T2, T3, T4),
     Post =>
       Is_Ramp (Model (T1, T2, T3, T4, Cm, Vs))
       and then Total_Time (Model (T1, T2, T3, T4, Cm, Vs)) = Exact_Duration (T1, T2, T3, T4)
       and then Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage) = Stage_Time (Times_Model (T1, T2, T3, T4), Stage)
       and then
         Boundary_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage) = Boundary_Time (Times_Model (T1, T2, T3, T4), Stage)
       and then Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage) >= 0.0
       and then Stage_Time (Model (T1, T2, T3, T4, Cm, Vs), Stage) <= Exact_Duration (T1, T2, T3, T4)
   is
   begin
      Lemma_Duration (T1, T2, T3, T4);
   end Lemma_Same_Times;
   --  The boundaries of a ramp are those of its phase times, whatever its crackle and starting speed.

   procedure Lemma_Scales (T1, T2, T3, T4, Cm : Raw)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm),
     Post =>
       abs R (Cm) <= Crackle_Cap
       and then Padded (T1, T2, T3, T4) >= 0.0
       and then Padded (T1, T2, T3, T4) <= Time_Cap
       and then Snap_Scale (T1, T2, T3, T4, Cm) >= 0.0
       and then Snap_Scale (T1, T2, T3, T4, Cm) <= Snap_Cap
       and then Jerk_Scale (T1, T2, T3, T4, Cm) >= 0.0
       and then Jerk_Scale (T1, T2, T3, T4, Cm) <= Jerk_Cap
       and then Acceleration_Scale (T1, T2, T3, T4, Cm) >= 0.0
       and then Acceleration_Scale (T1, T2, T3, T4, Cm) <= Acceleration_Cap
       and then Velocity_Scale (T1, T2, T3, T4, Cm) >= 0.0
       and then Velocity_Scale (T1, T2, T3, T4, Cm) <= Velocity_Cap
       and then Snap_Scale (T1, T2, T3, T4, Cm) = abs R (Cm) * Padded (T1, T2, T3, T4)
       and then Jerk_Scale (T1, T2, T3, T4, Cm) = Snap_Scale (T1, T2, T3, T4, Cm) * Padded (T1, T2, T3, T4)
       and then Acceleration_Scale (T1, T2, T3, T4, Cm) = Jerk_Scale (T1, T2, T3, T4, Cm) * Padded (T1, T2, T3, T4)
       and then Velocity_Scale (T1, T2, T3, T4, Cm) = Acceleration_Scale (T1, T2, T3, T4, Cm) * Padded (T1, T2, T3, T4)
   is
      AC : constant Real := abs R (Cm);
      P  : constant Real := Padded (T1, T2, T3, T4);
   begin
      Lemma_Duration (T1, T2, T3, T4);
      Lemma_Bounded (Cm, Crackle_Limit);
      pragma Assert (R (Crackle_Limit) = Crackle_Cap);
      Lemma_Product_Monotone (AC, Crackle_Cap, P, Time_Cap);
      Lemma_Product_Monotone (AC * P, Snap_Cap, P, Time_Cap);
      pragma Assert (AC * P * P = AC * (P * P));
      Lemma_Product_Monotone (AC * (P * P), Jerk_Cap, P, Time_Cap);
      pragma Assert (AC * (P * P) * P = AC * (P * P * P));
      Lemma_Product_Monotone (AC * (P * P * P), Acceleration_Cap, P, Time_Cap);
      pragma Assert (AC * (P * P * P) * P = AC * (P * P * P * P));
   end Lemma_Scales;

   Padding_Growth : constant := 7.0 * Padding;
   Padding_Rest_1 : constant := 2.0**(-920);
   Padding_Rest_2 : constant := 2.0**(-810);
   Padding_Rest_3 : constant := 2.0**(-700);
   Padding_Rest_4 : constant := 2.0**(-600);
   --  How much larger a scale is than the size which it pads: this part of the size, and this much beyond it,
   --  for each power of the duration.

   procedure Lemma_Padded_Real (D, P, AC : Real)
   with
     Pre  =>
       D >= 0.0
       and then D <= Duration_Cap
       and then P = D + Padding * D + Pad_Residue
       and then AC >= 0.0
       and then AC <= Crackle_Cap,
     Post =>
       AC * P <= (1.0 + Padding_Growth) * (AC * D) + Padding_Rest_1
       and then AC * (P * P) <= (1.0 + Padding_Growth) * (AC * (D * D)) + Padding_Rest_2
       and then AC * (P * P * P) <= (1.0 + Padding_Growth) * (AC * (D * D * D)) + Padding_Rest_3
       and then AC * (P * P * P * P) <= (1.0 + Padding_Growth) * (AC * (D * D * D * D)) + Padding_Rest_4
   is
      G1 : constant := 1.0 + Padding;
      G2 : constant := 1.0 + 3.0 * Padding;
      G3 : constant := 1.0 + 5.0 * Padding;
      G4 : constant := 1.0 + 7.0 * Padding;
      R2 : constant := 2.0**(-890);
      R3 : constant := 2.0**(-780);
      R4 : constant := 2.0**(-681);
      D2 : constant Real := D * D;
      D3 : constant Real := D * D * D;
      D4 : constant Real := D * D * D * D;
      C1 : constant := 15.0 * 2.0**100;
      C2 : constant := 225.0 * 2.0**200;
      C3 : constant := 3375.0 * 2.0**300;
   begin
      pragma Assert (P = G1 * D + Pad_Residue);
      Lemma_Product_Monotone (D, C1, D, C1);
      pragma Assert (D2 <= C2);
      Lemma_Product_Monotone (D2, C2, D, C1);
      pragma Assert (D3 <= C3);
      pragma Assert (D4 = D3 * D);
      pragma Assert (D4 >= 0.0);
      --  The square.
      pragma Assert (P * P = G1 * G1 * D2 + 2.0 * G1 * Pad_Residue * D + Pad_Residue * Pad_Residue);
      pragma Assert (G1 * G1 * D2 <= G2 * D2);
      pragma Assert (P * P <= G2 * D2 + R2);
      --  The cube.
      Lemma_Product_Monotone (P * P, G2 * D2 + R2, P, G1 * D + Pad_Residue);
      pragma
        Assert
          ((G2 * D2 + R2) * (G1 * D + Pad_Residue)
           = G2 * G1 * D3 + G2 * Pad_Residue * D2 + R2 * G1 * D + R2 * Pad_Residue);
      pragma Assert (G2 * G1 * D3 <= G3 * D3);
      pragma Assert (P * P * P <= G3 * D3 + R3);
      --  The fourth power.
      Lemma_Product_Monotone (P * P * P, G3 * D3 + R3, P, G1 * D + Pad_Residue);
      pragma
        Assert
          ((G3 * D3 + R3) * (G1 * D + Pad_Residue)
           = G3 * G1 * D4 + G3 * Pad_Residue * D3 + R3 * G1 * D + R3 * Pad_Residue);
      pragma Assert (G3 * G1 * D4 <= G4 * D4);
      pragma Assert (P * P * P * P <= G4 * D4 + R4);
      --  Times the crackle.
      Lemma_Scale_Monotone (P, G1 * D + Pad_Residue, AC);
      Lemma_Scale_Monotone (P * P, G2 * D2 + R2, AC);
      Lemma_Scale_Monotone (P * P * P, G3 * D3 + R3, AC);
      Lemma_Scale_Monotone (P * P * P * P, G4 * D4 + R4, AC);
      pragma Assert (AC * (G1 * D + Pad_Residue) = G1 * (AC * D) + AC * Pad_Residue);
      pragma Assert (AC * (G2 * D2 + R2) = G2 * (AC * D2) + AC * R2);
      pragma Assert (AC * (G3 * D3 + R3) = G3 * (AC * D3) + AC * R3);
      pragma Assert (AC * (G4 * D4 + R4) = G4 * (AC * D4) + AC * R4);
      pragma Assert (AC * D >= 0.0 and then AC * D2 >= 0.0 and then AC * D3 >= 0.0 and then AC * D4 >= 0.0);
   end Lemma_Padded_Real;

   procedure Lemma_Padded_Scales (T1, T2, T3, T4, Cm : Raw)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm),
     Post =>
       Exact_Duration (T1, T2, T3, T4) >= 0.0
       and then Exact_Duration (T1, T2, T3, T4) <= Padded (T1, T2, T3, T4)
       and then Snap_Size (T1, T2, T3, T4, Cm) >= 0.0
       and then Jerk_Size (T1, T2, T3, T4, Cm) >= 0.0
       and then Acceleration_Size (T1, T2, T3, T4, Cm) >= 0.0
       and then Velocity_Size (T1, T2, T3, T4, Cm) >= 0.0
       and then
         Snap_Scale (T1, T2, T3, T4, Cm) <= (1.0 + Padding_Growth) * Snap_Size (T1, T2, T3, T4, Cm) + Padding_Rest_1
       and then
         Jerk_Scale (T1, T2, T3, T4, Cm) <= (1.0 + Padding_Growth) * Jerk_Size (T1, T2, T3, T4, Cm) + Padding_Rest_2
       and then
         Acceleration_Scale (T1, T2, T3, T4, Cm)
         <= (1.0 + Padding_Growth) * Acceleration_Size (T1, T2, T3, T4, Cm) + Padding_Rest_3
       and then
         Velocity_Scale (T1, T2, T3, T4, Cm)
         <= (1.0 + Padding_Growth) * Velocity_Size (T1, T2, T3, T4, Cm) + Padding_Rest_4
   is
      D : constant Real := Exact_Duration (T1, T2, T3, T4);
   begin
      Lemma_Duration (T1, T2, T3, T4);
      Lemma_Bounded (Cm, Crackle_Limit);
      pragma Assert (R (Crackle_Limit) = Crackle_Cap);
      Lemma_Padded_Real (D, Padded (T1, T2, T3, T4), abs R (Cm));
      pragma Assert (D * D >= 0.0);
      pragma Assert (D * D * D >= 0.0);
      pragma Assert (D * D * D * D >= 0.0);
   end Lemma_Padded_Scales;

   procedure Lemma_Peak_Scales (T1, T2, T3, T4, Cm, Vs : Raw)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm),
     Post =>
       abs Peak_Snap (Model (T1, T2, T3, T4, Cm, Vs)) <= Snap_Scale (T1, T2, T3, T4, Cm)
       and then abs Peak_Jerk (Model (T1, T2, T3, T4, Cm, Vs)) <= Jerk_Scale (T1, T2, T3, T4, Cm)
       and then abs Peak_Accel (Model (T1, T2, T3, T4, Cm, Vs)) <= Acceleration_Scale (T1, T2, T3, T4, Cm)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
      AC : constant Real := abs R (Cm);
      D  : constant Real := Exact_Duration (T1, T2, T3, T4);
      P  : constant Real := Padded (T1, T2, T3, T4);
   begin
      Lemma_Duration (T1, T2, T3, T4);
      Continuity.Lemma_Peaks (Ex);
      pragma Assert (Total_Time (Ex) = D);
      Lemma_Product_Monotone (D, P, D, P);
      Lemma_Product_Monotone (D * D, P * P, D, P);
      Lemma_Scale_Monotone (D, P, AC);
      Lemma_Scale_Monotone (D * D, P * P, AC);
      Lemma_Scale_Monotone (D * D * D, P * P * P, AC);
   end Lemma_Peak_Scales;
   --  The peaks of a ramp are within the scales of the quantities which they are peaks of.

   ------------------------------------------------------------------------------------------------------------------
   --  Snap
   ------------------------------------------------------------------------------------------------------------------

   function Snap_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean
   is (abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Snap)
       <= Count (Stage) * (Snap_Unit_Error * (0.0 + Snap_Scale (T1, T2, T3, T4, Cm)) + Snap_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Snap - 0.0)
         <= Count (Stage) * (Snap_Unit_Magnitude * Snap_Scale (T1, T2, T3, T4, Cm)));

   function Snap_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean
   is (abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Snap)
       <= Snap_Slack * Snap_Size (T1, T2, T3, T4, Cm) + Snap_Residue);

   procedure Lemma_Snap_Budget (EP, MP, SI, AB, RP, QP, QB, RI, Xi, Mi, Ui, Ai, Ni, RS, FS, QS : Real)
   with
     Pre  =>
       EP >= 0.0
       and then EP <= 14.0 * (Snap_Unit_Error * (AB + SI) + Snap_Unit_Rest)
       and then MP >= 0.0
       and then MP <= 14.0 * (Snap_Unit_Magnitude * SI)
       and then SI >= 0.0
       and then SI <= Snap_Cap
       and then AB >= 0.0
       and then AB <= Speed_Cap
       and then abs (RP - QP) <= EP
       and then abs (QP - QB) <= MP
       and then abs QB <= AB
       and then abs (RI - Xi) <= Ui * Mi + Ai
       and then abs Xi <= Mi
       and then Mi <= Ni * SI
       and then Ui >= 0.0
       and then Ui <= Snap_Unit_Slack
       and then Ai >= 0.0
       and then Ai <= Snap_Unit_Residue
       and then Ni >= 0.0
       and then Ni <= Snap_Unit_Magnitude
       and then abs (RS - FS) <= Epsilon * abs FS + Eta
       and then abs (FS - QS) <= abs (RP - QP) + abs (RI - Xi)
       and then abs (QS - QB) <= abs (QP - QB) + abs Xi,
     Post =>
       abs (RS - QS) <= EP + (Snap_Unit_Error * (AB + SI) + Snap_Unit_Rest)
       and then abs (QS - QB) <= MP + Snap_Unit_Magnitude * SI
       and then abs RS <= Root_Real
   is
      UE   : constant Real := Snap_Unit_Error * (AB + SI) + Snap_Unit_Rest;
      Erri : constant Real := Snap_Unit_Slack * (Snap_Unit_Magnitude * SI) + Snap_Unit_Residue;
   begin
      Lemma_Scale_Monotone (Ni, Snap_Unit_Magnitude, SI);
      pragma Assert (Mi <= Snap_Unit_Magnitude * SI);
      Lemma_Product_Monotone (Ui, Snap_Unit_Slack, Mi, Snap_Unit_Magnitude * SI);
      pragma Assert (abs (RI - Xi) <= Erri);
      pragma Assert (abs QS <= AB + 15.0 * (Snap_Unit_Magnitude * SI));
      pragma Assert (abs FS <= AB + 15.0 * (Snap_Unit_Magnitude * SI) + EP + Erri);
      pragma
        Assert (abs (RS - QS) <= EP + Erri + Epsilon * (AB + 15.0 * (Snap_Unit_Magnitude * SI) + EP + Erri) + Eta);
      pragma Assert (Erri + Epsilon * (AB + 15.0 * (Snap_Unit_Magnitude * SI) + EP + Erri) + Eta <= UE);
      pragma Assert (abs RS <= AB + 15.0 * (Snap_Unit_Magnitude * SI) + 15.0 * UE);
   end Lemma_Snap_Budget;
   --  One stage of snap over reals: RP and QP are the value at the end of the stage before, as computed and
   --  exactly, QB what its magnitude is measured from, RI and Xi the polynomial, RS the rounding of FS, their sum
   --  or difference, and QS the exact one.

   procedure Lemma_Snap_Unfold (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm) and then Snap_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage),
     Post =>
       abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Snap)
       <= 15.0 * (Snap_Unit_Error * (0.0 + Snap_Scale (T1, T2, T3, T4, Cm)) + Snap_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Snap - 0.0)
         <= 15.0 * (Snap_Unit_Magnitude * Snap_Scale (T1, T2, T3, T4, Cm))
       and then In_Range (F)
   is
      SI : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Snap_Unit_Error * (0.0 + SI) + Snap_Unit_Rest;
      QF : constant Real := State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Snap;
   begin
      pragma Assert (abs (R (F) - QF) <= Count (Stage) * UE);
      pragma Assert (abs (QF - 0.0) <= Count (Stage) * (Snap_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Scale_Monotone (Count (Stage), 15.0, UE);
      Lemma_Scale_Monotone (Count (Stage), 15.0, Snap_Unit_Magnitude * SI);
      pragma Assert (abs (R (F) - QF) <= 15.0 * UE);
      pragma Assert (abs (QF - 0.0) <= 15.0 * (Snap_Unit_Magnitude * SI));
      pragma Assert (abs QF <= 0.0 + 15.0 * (Snap_Unit_Magnitude * SI));
      pragma Assert (abs R (F) <= 0.0 + 15.0 * (Snap_Unit_Magnitude * SI) + 15.0 * UE);
      Lemma_Real_Range (F);
   end Lemma_Snap_Unfold;
   --  What Snap_Tracked says, with the largest number of units for the number of the stage.

   procedure Lemma_Snap_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
   begin
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Formulas.Lemma_Snap_Formula (Ex, 1, R (DT));
      pragma Assert (Start_State (Ex, 1).Snap = 0.0);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Snap_Cap);
      Lemma_Real_Range (0.0);
      pragma Assert (0.0 + R (Incr) = R (Incr));
      Lemma_Snap_Budget
        (0.0,
         0.0,
         SI,
         0.0,
         0.0,
         0.0,
         0.0,
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Incr),
         0.0 + R (Incr),
         State_In (Ex, 1, R (DT)).Snap);
      Lemma_Real_Range (Incr);
   end Lemma_Snap_First;

   procedure Lemma_Snap_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Snap_Unit_Error * (0.0 + SI) + Snap_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Snap;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Snap;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Snap_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Snap_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP + Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Snap_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Snap_Cap);
      Lemma_Snap_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Add (Prev, Incr);
      Lemma_Snap_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev + Incr), R (Prev) + R (Incr), QS);
      Lemma_Real_Range (Prev + Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Snap_Unit_Magnitude * SI) = MP + Snap_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev + Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Snap_Unit_Magnitude * SI));
   end Lemma_Snap_Add;

   procedure Lemma_Snap_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Snap_Unit_Error * (0.0 + SI) + Snap_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Snap;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Snap;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Snap_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Snap_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP - Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Snap_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Snap_Cap);
      Lemma_Snap_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Prev, Incr);
      Lemma_Snap_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev - Incr), R (Prev) - R (Incr), QS);
      Lemma_Real_Range (Prev - Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Snap_Unit_Magnitude * SI) = MP + Snap_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev - Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Snap_Unit_Magnitude * SI));
   end Lemma_Snap_Subtract;

   function Step_Snap_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Snap_First (T1, T2, T3, T4, Cm, DT, Incr, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Snap_First;

   function Step_Snap_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Snap_Add (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Snap_Add;

   function Step_Snap_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Snap_Subtract (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Snap_Subtract;

   procedure Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Snap_Unit_Error * (0.0 + SI) + Snap_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Snap;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Snap;
   begin
      pragma Assert (abs (R (Prev) - QP) <= Count (Stage - 1) * UE);
      pragma Assert (abs (QP - 0.0) <= Count (Stage - 1) * (Snap_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Formulas.Lemma_Snap_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), UE);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), Snap_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Snap_Unit_Magnitude * SI));
   end Lemma_Snap_Pass;

   procedure Lemma_Snap_Assemble (RF, QF, QC, QT, AB, W, WP, WD, D, P, X, XC, TE, Gap : Real)
   with
     Pre  =>
       abs (RF - QF) <= 15.0 * (Snap_Unit_Error * (AB + WP) + Snap_Unit_Rest)
       and then abs (QF - QC) <= 1.0 * W * (X - XC)
       and then abs (QT - QC) <= W * Gap
       and then Gap <= 2.0 * TE
       and then XC <= X
       and then X - XC <= TE
       and then TE = Time_Slack * D + Time_Residue
       and then D >= 0.0
       and then D <= P
       and then W >= 0.0
       and then W <= Crackle_Cap
       and then WP = W * P
       and then WP <= (1.0 + Padding_Growth) * WD + Padding_Rest_1
       and then WD >= 0.0
       and then AB >= 0.0,
     Post => abs (RF - QT) <= Snap_Slack * (AB + WD) + Snap_Residue
   is
   begin
      Lemma_Scale_Monotone (X - XC, TE, 1.0 * W);
      Lemma_Scale_Monotone (Gap, 2.0 * TE, W);
      pragma Assert (abs (QF - QT) <= 5.0 * (W * TE));
      pragma Assert (W * TE = Time_Slack * (W * D) + Time_Residue * W);
      Lemma_Scale_Monotone (D, P, W);
      pragma Assert (W * D <= WP);
      pragma Assert (abs (QF - QT) <= 5.0 * Time_Slack * WP + 5.0 * Time_Residue * Crackle_Cap);
      pragma
        Assert
          (abs (RF - QT)
           <= 15.0 * Snap_Unit_Error * AB + (15.0 * Snap_Unit_Error + 5.0 * Time_Slack) * WP + 15.0 * Snap_Unit_Rest
              + 5.0 * Time_Residue * Crackle_Cap);
   end Lemma_Snap_Assemble;
   --  The error of a nested function, the change of its polynomial from the time it was given to the nearest
   --  time within the stage, and the change of the ramp from there to the time, over reals.

   procedure Lemma_Snap_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) then
         declare
            Ex    : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
            D     : constant Real := Exact_Duration (T1, T2, T3, T4);
            P     : constant Real := Padded (T1, T2, T3, T4);
            X     : constant Real := R (DT);
            Len   : constant Real := Stage_Time (Ex, Stage);
            XC    : constant Real := (if X <= Len then X else Len);
            Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
            KS    : constant Stage_Index := Continuity.Stage_Of (Ex, Tstar);
            DS    : constant Real := Continuity.Offset_Of (Ex, Tstar);
            TE    : constant Real := Time_Error (T1, T2, T3, T4);
            W     : constant Real := abs R (Cm);
            Gap   : constant Real := abs (Continuity.Time_Of (Ex, KS, DS) - Continuity.Time_Of (Ex, Stage, XC));
         begin
            Lemma_Selected_Offset (T1, T2, T3, T4, T, DT, Stage);
            Lemma_Same_Times (T1, T2, T3, T4, Cm, 0.0, Stage);
            Lemma_Scales (T1, T2, T3, T4, Cm);
            Lemma_Padded_Scales (T1, T2, T3, T4, Cm);
            Lemma_Nonnegative (DT);
            Lemma_Nonnegative (T);
            Lemma_Snap_Unfold (F, T1, T2, T3, T4, Cm, DT, Stage);
            Continuity.Lemma_Extension (Ex, Stage, XC, X, P);
            Continuity.Lemma_Stage_Of (Ex, Tstar);
            Continuity.Lemma_Lipschitz (Ex, Stage, XC, KS, DS);
            Lemma_Peak_Scales (T1, T2, T3, T4, Cm, 0.0);
            pragma Assert (abs Ex.C <= W);
            Lemma_Scale_Monotone (abs Ex.C, W, Gap);
            pragma Assert (Continuity.Time_Of (Ex, KS, DS) = Tstar);
            pragma Assert (Gap <= 2.0 * TE);
            Lemma_Snap_Assemble
              (R (F),
               State_In (Ex, Stage, X).Snap,
               State_In (Ex, Stage, XC).Snap,
               State_In (Ex, KS, DS).Snap,
               0.0,
               W,
               Snap_Scale (T1, T2, T3, T4, Cm),
               Snap_Size (T1, T2, T3, T4, Cm),
               D,
               P,
               X,
               XC,
               TE,
               Gap);
         end;
      end if;
   end Lemma_Snap_Top;

   procedure Lemma_Snap_Certified (F, T1, T2, T3, T4, Cm, T : Raw) is
   begin
      null;
   end Lemma_Snap_Certified;

   ------------------------------------------------------------------------------------------------------------------
   --  Jerk
   ------------------------------------------------------------------------------------------------------------------

   function Jerk_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean
   is (abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Jerk)
       <= Count (Stage) * (Jerk_Unit_Error * (0.0 + Jerk_Scale (T1, T2, T3, T4, Cm)) + Jerk_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Jerk - 0.0)
         <= Count (Stage) * (Jerk_Unit_Magnitude * Jerk_Scale (T1, T2, T3, T4, Cm)));

   function Jerk_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean
   is (abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Jerk)
       <= Jerk_Slack * Jerk_Size (T1, T2, T3, T4, Cm) + Jerk_Residue);

   procedure Lemma_Jerk_Budget (EP, MP, SI, AB, RP, QP, QB, RI, Xi, Mi, Ui, Ai, Ni, RS, FS, QS : Real)
   with
     Pre  =>
       EP >= 0.0
       and then EP <= 14.0 * (Jerk_Unit_Error * (AB + SI) + Jerk_Unit_Rest)
       and then MP >= 0.0
       and then MP <= 14.0 * (Jerk_Unit_Magnitude * SI)
       and then SI >= 0.0
       and then SI <= Jerk_Cap
       and then AB >= 0.0
       and then AB <= Speed_Cap
       and then abs (RP - QP) <= EP
       and then abs (QP - QB) <= MP
       and then abs QB <= AB
       and then abs (RI - Xi) <= Ui * Mi + Ai
       and then abs Xi <= Mi
       and then Mi <= Ni * SI
       and then Ui >= 0.0
       and then Ui <= Jerk_Unit_Slack
       and then Ai >= 0.0
       and then Ai <= Jerk_Unit_Residue
       and then Ni >= 0.0
       and then Ni <= Jerk_Unit_Magnitude
       and then abs (RS - FS) <= Epsilon * abs FS + Eta
       and then abs (FS - QS) <= abs (RP - QP) + abs (RI - Xi)
       and then abs (QS - QB) <= abs (QP - QB) + abs Xi,
     Post =>
       abs (RS - QS) <= EP + (Jerk_Unit_Error * (AB + SI) + Jerk_Unit_Rest)
       and then abs (QS - QB) <= MP + Jerk_Unit_Magnitude * SI
       and then abs RS <= Root_Real
   is
      UE   : constant Real := Jerk_Unit_Error * (AB + SI) + Jerk_Unit_Rest;
      Erri : constant Real := Jerk_Unit_Slack * (Jerk_Unit_Magnitude * SI) + Jerk_Unit_Residue;
   begin
      Lemma_Scale_Monotone (Ni, Jerk_Unit_Magnitude, SI);
      pragma Assert (Mi <= Jerk_Unit_Magnitude * SI);
      Lemma_Product_Monotone (Ui, Jerk_Unit_Slack, Mi, Jerk_Unit_Magnitude * SI);
      pragma Assert (abs (RI - Xi) <= Erri);
      pragma Assert (abs QS <= AB + 15.0 * (Jerk_Unit_Magnitude * SI));
      pragma Assert (abs FS <= AB + 15.0 * (Jerk_Unit_Magnitude * SI) + EP + Erri);
      pragma
        Assert (abs (RS - QS) <= EP + Erri + Epsilon * (AB + 15.0 * (Jerk_Unit_Magnitude * SI) + EP + Erri) + Eta);
      pragma Assert (Erri + Epsilon * (AB + 15.0 * (Jerk_Unit_Magnitude * SI) + EP + Erri) + Eta <= UE);
      pragma Assert (abs RS <= AB + 15.0 * (Jerk_Unit_Magnitude * SI) + 15.0 * UE);
   end Lemma_Jerk_Budget;
   --  One stage of jerk over reals: RP and QP are the value at the end of the stage before, as computed and
   --  exactly, QB what its magnitude is measured from, RI and Xi the polynomial, RS the rounding of FS, their sum
   --  or difference, and QS the exact one.

   procedure Lemma_Jerk_Unfold (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm) and then Jerk_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage),
     Post =>
       abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Jerk)
       <= 15.0 * (Jerk_Unit_Error * (0.0 + Jerk_Scale (T1, T2, T3, T4, Cm)) + Jerk_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Jerk - 0.0)
         <= 15.0 * (Jerk_Unit_Magnitude * Jerk_Scale (T1, T2, T3, T4, Cm))
       and then In_Range (F)
   is
      SI : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Jerk_Unit_Error * (0.0 + SI) + Jerk_Unit_Rest;
      QF : constant Real := State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Jerk;
   begin
      pragma Assert (abs (R (F) - QF) <= Count (Stage) * UE);
      pragma Assert (abs (QF - 0.0) <= Count (Stage) * (Jerk_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Scale_Monotone (Count (Stage), 15.0, UE);
      Lemma_Scale_Monotone (Count (Stage), 15.0, Jerk_Unit_Magnitude * SI);
      pragma Assert (abs (R (F) - QF) <= 15.0 * UE);
      pragma Assert (abs (QF - 0.0) <= 15.0 * (Jerk_Unit_Magnitude * SI));
      pragma Assert (abs QF <= 0.0 + 15.0 * (Jerk_Unit_Magnitude * SI));
      pragma Assert (abs R (F) <= 0.0 + 15.0 * (Jerk_Unit_Magnitude * SI) + 15.0 * UE);
      Lemma_Real_Range (F);
   end Lemma_Jerk_Unfold;
   --  What Jerk_Tracked says, with the largest number of units for the number of the stage.

   procedure Lemma_Jerk_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
   begin
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Formulas.Lemma_Jerk_Formula (Ex, 1, R (DT));
      pragma Assert (Start_State (Ex, 1).Jerk = 0.0);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Jerk_Cap);
      Lemma_Real_Range (0.0);
      pragma Assert (0.0 + R (Incr) = R (Incr));
      Lemma_Jerk_Budget
        (0.0,
         0.0,
         SI,
         0.0,
         0.0,
         0.0,
         0.0,
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Incr),
         0.0 + R (Incr),
         State_In (Ex, 1, R (DT)).Jerk);
      Lemma_Real_Range (Incr);
   end Lemma_Jerk_First;

   procedure Lemma_Jerk_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Jerk_Unit_Error * (0.0 + SI) + Jerk_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Jerk;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Jerk;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Jerk_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Jerk_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP + Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Jerk_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Jerk_Cap);
      Lemma_Jerk_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Add (Prev, Incr);
      Lemma_Jerk_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev + Incr), R (Prev) + R (Incr), QS);
      Lemma_Real_Range (Prev + Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Jerk_Unit_Magnitude * SI) = MP + Jerk_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev + Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Jerk_Unit_Magnitude * SI));
   end Lemma_Jerk_Add;

   procedure Lemma_Jerk_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Jerk_Unit_Error * (0.0 + SI) + Jerk_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Jerk;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Jerk;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Jerk_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Jerk_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP - Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Jerk_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Jerk_Cap);
      Lemma_Jerk_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Prev, Incr);
      Lemma_Jerk_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev - Incr), R (Prev) - R (Incr), QS);
      Lemma_Real_Range (Prev - Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Jerk_Unit_Magnitude * SI) = MP + Jerk_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev - Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Jerk_Unit_Magnitude * SI));
   end Lemma_Jerk_Subtract;

   function Step_Jerk_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Jerk_First (T1, T2, T3, T4, Cm, DT, Incr, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Jerk_First;

   function Step_Jerk_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Jerk_Add (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Jerk_Add;

   function Step_Jerk_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Jerk_Subtract (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Jerk_Subtract;

   procedure Lemma_Jerk_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Jerk_Unit_Error * (0.0 + SI) + Jerk_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Jerk;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Jerk;
   begin
      pragma Assert (abs (R (Prev) - QP) <= Count (Stage - 1) * UE);
      pragma Assert (abs (QP - 0.0) <= Count (Stage - 1) * (Jerk_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Formulas.Lemma_Jerk_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), UE);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), Jerk_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Jerk_Unit_Magnitude * SI));
   end Lemma_Jerk_Pass;

   procedure Lemma_Jerk_Assemble (RF, QF, QC, QT, AB, W, WP, WD, D, P, X, XC, TE, Gap : Real)
   with
     Pre  =>
       abs (RF - QF) <= 15.0 * (Jerk_Unit_Error * (AB + WP) + Jerk_Unit_Rest)
       and then abs (QF - QC) <= 2.0 * W * (X - XC)
       and then abs (QT - QC) <= W * Gap
       and then Gap <= 2.0 * TE
       and then XC <= X
       and then X - XC <= TE
       and then TE = Time_Slack * D + Time_Residue
       and then D >= 0.0
       and then D <= P
       and then W >= 0.0
       and then W <= Snap_Cap
       and then WP = W * P
       and then WP <= (1.0 + Padding_Growth) * WD + Padding_Rest_2
       and then WD >= 0.0
       and then AB >= 0.0,
     Post => abs (RF - QT) <= Jerk_Slack * (AB + WD) + Jerk_Residue
   is
   begin
      Lemma_Scale_Monotone (X - XC, TE, 2.0 * W);
      Lemma_Scale_Monotone (Gap, 2.0 * TE, W);
      pragma Assert (abs (QF - QT) <= 5.0 * (W * TE));
      pragma Assert (W * TE = Time_Slack * (W * D) + Time_Residue * W);
      Lemma_Scale_Monotone (D, P, W);
      pragma Assert (W * D <= WP);
      pragma Assert (abs (QF - QT) <= 5.0 * Time_Slack * WP + 5.0 * Time_Residue * Snap_Cap);
      pragma
        Assert
          (abs (RF - QT)
           <= 15.0 * Jerk_Unit_Error * AB + (15.0 * Jerk_Unit_Error + 5.0 * Time_Slack) * WP + 15.0 * Jerk_Unit_Rest
              + 5.0 * Time_Residue * Snap_Cap);
   end Lemma_Jerk_Assemble;
   --  The error of a nested function, the change of its polynomial from the time it was given to the nearest
   --  time within the stage, and the change of the ramp from there to the time, over reals.

   procedure Lemma_Jerk_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) then
         declare
            Ex    : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
            D     : constant Real := Exact_Duration (T1, T2, T3, T4);
            P     : constant Real := Padded (T1, T2, T3, T4);
            X     : constant Real := R (DT);
            Len   : constant Real := Stage_Time (Ex, Stage);
            XC    : constant Real := (if X <= Len then X else Len);
            Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
            KS    : constant Stage_Index := Continuity.Stage_Of (Ex, Tstar);
            DS    : constant Real := Continuity.Offset_Of (Ex, Tstar);
            TE    : constant Real := Time_Error (T1, T2, T3, T4);
            W     : constant Real := Snap_Scale (T1, T2, T3, T4, Cm);
            Gap   : constant Real := abs (Continuity.Time_Of (Ex, KS, DS) - Continuity.Time_Of (Ex, Stage, XC));
         begin
            Lemma_Selected_Offset (T1, T2, T3, T4, T, DT, Stage);
            Lemma_Same_Times (T1, T2, T3, T4, Cm, 0.0, Stage);
            Lemma_Scales (T1, T2, T3, T4, Cm);
            Lemma_Padded_Scales (T1, T2, T3, T4, Cm);
            Lemma_Nonnegative (DT);
            Lemma_Nonnegative (T);
            Lemma_Jerk_Unfold (F, T1, T2, T3, T4, Cm, DT, Stage);
            Continuity.Lemma_Extension (Ex, Stage, XC, X, P);
            Continuity.Lemma_Stage_Of (Ex, Tstar);
            Continuity.Lemma_Lipschitz (Ex, Stage, XC, KS, DS);
            Lemma_Peak_Scales (T1, T2, T3, T4, Cm, 0.0);
            pragma Assert (abs Peak_Snap (Ex) <= W);
            Lemma_Scale_Monotone (abs Peak_Snap (Ex), W, Gap);
            pragma Assert (Continuity.Time_Of (Ex, KS, DS) = Tstar);
            pragma Assert (Gap <= 2.0 * TE);
            Lemma_Jerk_Assemble
              (R (F),
               State_In (Ex, Stage, X).Jerk,
               State_In (Ex, Stage, XC).Jerk,
               State_In (Ex, KS, DS).Jerk,
               0.0,
               W,
               Jerk_Scale (T1, T2, T3, T4, Cm),
               Jerk_Size (T1, T2, T3, T4, Cm),
               D,
               P,
               X,
               XC,
               TE,
               Gap);
         end;
      end if;
   end Lemma_Jerk_Top;

   procedure Lemma_Jerk_Certified (F, T1, T2, T3, T4, Cm, T : Raw) is
   begin
      null;
   end Lemma_Jerk_Certified;

   ------------------------------------------------------------------------------------------------------------------
   --  Acceleration
   ------------------------------------------------------------------------------------------------------------------

   function Acceleration_Tracked (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index) return Boolean
   is (abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Accel)
       <= Count (Stage)
          * (Acceleration_Unit_Error * (0.0 + Acceleration_Scale (T1, T2, T3, T4, Cm)) + Acceleration_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Accel - 0.0)
         <= Count (Stage) * (Acceleration_Unit_Magnitude * Acceleration_Scale (T1, T2, T3, T4, Cm)));

   function Acceleration_Certified (F, T1, T2, T3, T4, Cm, T : Raw) return Boolean
   is (abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, 0.0), Exact_Time (T1, T2, T3, T4, T)).Accel)
       <= Acceleration_Slack * Acceleration_Size (T1, T2, T3, T4, Cm) + Acceleration_Residue);

   procedure Lemma_Acceleration_Budget (EP, MP, SI, AB, RP, QP, QB, RI, Xi, Mi, Ui, Ai, Ni, RS, FS, QS : Real)
   with
     Pre  =>
       EP >= 0.0
       and then EP <= 14.0 * (Acceleration_Unit_Error * (AB + SI) + Acceleration_Unit_Rest)
       and then MP >= 0.0
       and then MP <= 14.0 * (Acceleration_Unit_Magnitude * SI)
       and then SI >= 0.0
       and then SI <= Acceleration_Cap
       and then AB >= 0.0
       and then AB <= Speed_Cap
       and then abs (RP - QP) <= EP
       and then abs (QP - QB) <= MP
       and then abs QB <= AB
       and then abs (RI - Xi) <= Ui * Mi + Ai
       and then abs Xi <= Mi
       and then Mi <= Ni * SI
       and then Ui >= 0.0
       and then Ui <= Acceleration_Unit_Slack
       and then Ai >= 0.0
       and then Ai <= Acceleration_Unit_Residue
       and then Ni >= 0.0
       and then Ni <= Acceleration_Unit_Magnitude
       and then abs (RS - FS) <= Epsilon * abs FS + Eta
       and then abs (FS - QS) <= abs (RP - QP) + abs (RI - Xi)
       and then abs (QS - QB) <= abs (QP - QB) + abs Xi,
     Post =>
       abs (RS - QS) <= EP + (Acceleration_Unit_Error * (AB + SI) + Acceleration_Unit_Rest)
       and then abs (QS - QB) <= MP + Acceleration_Unit_Magnitude * SI
       and then abs RS <= Root_Real
   is
      UE   : constant Real := Acceleration_Unit_Error * (AB + SI) + Acceleration_Unit_Rest;
      Erri : constant Real := Acceleration_Unit_Slack * (Acceleration_Unit_Magnitude * SI) + Acceleration_Unit_Residue;
   begin
      Lemma_Scale_Monotone (Ni, Acceleration_Unit_Magnitude, SI);
      pragma Assert (Mi <= Acceleration_Unit_Magnitude * SI);
      Lemma_Product_Monotone (Ui, Acceleration_Unit_Slack, Mi, Acceleration_Unit_Magnitude * SI);
      pragma Assert (abs (RI - Xi) <= Erri);
      pragma Assert (abs QS <= AB + 15.0 * (Acceleration_Unit_Magnitude * SI));
      pragma Assert (abs FS <= AB + 15.0 * (Acceleration_Unit_Magnitude * SI) + EP + Erri);
      pragma
        Assert
          (abs (RS - QS) <= EP + Erri + Epsilon * (AB + 15.0 * (Acceleration_Unit_Magnitude * SI) + EP + Erri) + Eta);
      pragma Assert (Erri + Epsilon * (AB + 15.0 * (Acceleration_Unit_Magnitude * SI) + EP + Erri) + Eta <= UE);
      pragma Assert (abs RS <= AB + 15.0 * (Acceleration_Unit_Magnitude * SI) + 15.0 * UE);
   end Lemma_Acceleration_Budget;
   --  One stage of acceleration over reals: RP and QP are the value at the end of the stage before, as computed and
   --  exactly, QB what its magnitude is measured from, RI and Xi the polynomial, RS the rounding of FS, their sum
   --  or difference, and QS the exact one.

   procedure Lemma_Acceleration_Unfold (F, T1, T2, T3, T4, Cm, DT : Raw; Stage : Stage_Index)
   with
     Pre  => Inputs_OK (T1, T2, T3, T4, Cm) and then Acceleration_Tracked (F, T1, T2, T3, T4, Cm, DT, Stage),
     Post =>
       abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Accel)
       <= 15.0 * (Acceleration_Unit_Error * (0.0 + Acceleration_Scale (T1, T2, T3, T4, Cm)) + Acceleration_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Accel - 0.0)
         <= 15.0 * (Acceleration_Unit_Magnitude * Acceleration_Scale (T1, T2, T3, T4, Cm))
       and then In_Range (F)
   is
      SI : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Acceleration_Unit_Error * (0.0 + SI) + Acceleration_Unit_Rest;
      QF : constant Real := State_In (Model (T1, T2, T3, T4, Cm, 0.0), Stage, R (DT)).Accel;
   begin
      pragma Assert (abs (R (F) - QF) <= Count (Stage) * UE);
      pragma Assert (abs (QF - 0.0) <= Count (Stage) * (Acceleration_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Scale_Monotone (Count (Stage), 15.0, UE);
      Lemma_Scale_Monotone (Count (Stage), 15.0, Acceleration_Unit_Magnitude * SI);
      pragma Assert (abs (R (F) - QF) <= 15.0 * UE);
      pragma Assert (abs (QF - 0.0) <= 15.0 * (Acceleration_Unit_Magnitude * SI));
      pragma Assert (abs QF <= 0.0 + 15.0 * (Acceleration_Unit_Magnitude * SI));
      pragma Assert (abs R (F) <= 0.0 + 15.0 * (Acceleration_Unit_Magnitude * SI) + 15.0 * UE);
      Lemma_Real_Range (F);
   end Lemma_Acceleration_Unfold;
   --  What Acceleration_Tracked says, with the largest number of units for the number of the stage.

   procedure Lemma_Acceleration_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
   begin
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Formulas.Lemma_Accel_Formula (Ex, 1, R (DT));
      pragma Assert (Start_State (Ex, 1).Accel = 0.0);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Acceleration_Cap);
      Lemma_Real_Range (0.0);
      pragma Assert (0.0 + R (Incr) = R (Incr));
      Lemma_Acceleration_Budget
        (0.0,
         0.0,
         SI,
         0.0,
         0.0,
         0.0,
         0.0,
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Incr),
         0.0 + R (Incr),
         State_In (Ex, 1, R (DT)).Accel);
      Lemma_Real_Range (Incr);
   end Lemma_Acceleration_First;

   procedure Lemma_Acceleration_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Acceleration_Unit_Error * (0.0 + SI) + Acceleration_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Accel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Accel;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Acceleration_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Accel_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP + Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Acceleration_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Acceleration_Cap);
      Lemma_Acceleration_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Add (Prev, Incr);
      Lemma_Acceleration_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev + Incr), R (Prev) + R (Incr), QS);
      Lemma_Real_Range (Prev + Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Acceleration_Unit_Magnitude * SI) = MP + Acceleration_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev + Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Acceleration_Unit_Magnitude * SI));
   end Lemma_Acceleration_Add;

   procedure Lemma_Acceleration_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Acceleration_Unit_Error * (0.0 + SI) + Acceleration_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Accel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Accel;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Acceleration_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - 0.0) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (0.0, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Accel_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP - Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Acceleration_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Acceleration_Cap);
      Lemma_Acceleration_Unfold (Prev, T1, T2, T3, T4, Cm, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Prev, Incr);
      Lemma_Acceleration_Budget
        (EP, MP, SI, 0.0, R (Prev), QP, 0.0, R (Incr), Xi, Mi, Ui, Ai, Ni, R (Prev - Incr), R (Prev) - R (Incr), QS);
      Lemma_Real_Range (Prev - Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Acceleration_Unit_Magnitude * SI) = MP + Acceleration_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev - Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Acceleration_Unit_Magnitude * SI));
   end Lemma_Acceleration_Subtract;

   function Step_Acceleration_First (T1, T2, T3, T4, Cm, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Acceleration_First (T1, T2, T3, T4, Cm, DT, Incr, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Acceleration_First;

   function Step_Acceleration_Add
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Acceleration_Add (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Acceleration_Add;

   function Step_Acceleration_Subtract
     (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Acceleration_Subtract (T1, T2, T3, T4, Cm, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Acceleration_Subtract;

   procedure Lemma_Acceleration_Pass (T1, T2, T3, T4, Cm, DT, Len, Prev : Raw; Stage : Stage_Index) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
      SI : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Acceleration_Unit_Error * (0.0 + SI) + Acceleration_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Accel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Accel;
   begin
      pragma Assert (abs (R (Prev) - QP) <= Count (Stage - 1) * UE);
      pragma Assert (abs (QP - 0.0) <= Count (Stage - 1) * (Acceleration_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Formulas.Lemma_Accel_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), UE);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), Acceleration_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - 0.0) <= Count (Stage) * (Acceleration_Unit_Magnitude * SI));
   end Lemma_Acceleration_Pass;

   procedure Lemma_Acceleration_Assemble (RF, QF, QC, QT, AB, W, WP, WD, D, P, X, XC, TE, Gap : Real)
   with
     Pre  =>
       abs (RF - QF) <= 15.0 * (Acceleration_Unit_Error * (AB + WP) + Acceleration_Unit_Rest)
       and then abs (QF - QC) <= 3.0 * W * (X - XC)
       and then abs (QT - QC) <= W * Gap
       and then Gap <= 2.0 * TE
       and then XC <= X
       and then X - XC <= TE
       and then TE = Time_Slack * D + Time_Residue
       and then D >= 0.0
       and then D <= P
       and then W >= 0.0
       and then W <= Jerk_Cap
       and then WP = W * P
       and then WP <= (1.0 + Padding_Growth) * WD + Padding_Rest_3
       and then WD >= 0.0
       and then AB >= 0.0,
     Post => abs (RF - QT) <= Acceleration_Slack * (AB + WD) + Acceleration_Residue
   is
   begin
      Lemma_Scale_Monotone (X - XC, TE, 3.0 * W);
      Lemma_Scale_Monotone (Gap, 2.0 * TE, W);
      pragma Assert (abs (QF - QT) <= 5.0 * (W * TE));
      pragma Assert (W * TE = Time_Slack * (W * D) + Time_Residue * W);
      Lemma_Scale_Monotone (D, P, W);
      pragma Assert (W * D <= WP);
      pragma Assert (abs (QF - QT) <= 5.0 * Time_Slack * WP + 5.0 * Time_Residue * Jerk_Cap);
      pragma
        Assert
          (abs (RF - QT)
           <= 15.0 * Acceleration_Unit_Error * AB + (15.0 * Acceleration_Unit_Error + 5.0 * Time_Slack) * WP
              + 15.0 * Acceleration_Unit_Rest
              + 5.0 * Time_Residue * Jerk_Cap);
   end Lemma_Acceleration_Assemble;
   --  The error of a nested function, the change of its polynomial from the time it was given to the nearest
   --  time within the stage, and the change of the ramp from there to the time, over reals.

   procedure Lemma_Acceleration_Top (T1, T2, T3, T4, Cm, T, DT, F : Raw; Stage : Stage_Index) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) then
         declare
            Ex    : constant Ramp := Model (T1, T2, T3, T4, Cm, 0.0);
            D     : constant Real := Exact_Duration (T1, T2, T3, T4);
            P     : constant Real := Padded (T1, T2, T3, T4);
            X     : constant Real := R (DT);
            Len   : constant Real := Stage_Time (Ex, Stage);
            XC    : constant Real := (if X <= Len then X else Len);
            Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
            KS    : constant Stage_Index := Continuity.Stage_Of (Ex, Tstar);
            DS    : constant Real := Continuity.Offset_Of (Ex, Tstar);
            TE    : constant Real := Time_Error (T1, T2, T3, T4);
            W     : constant Real := Jerk_Scale (T1, T2, T3, T4, Cm);
            Gap   : constant Real := abs (Continuity.Time_Of (Ex, KS, DS) - Continuity.Time_Of (Ex, Stage, XC));
         begin
            Lemma_Selected_Offset (T1, T2, T3, T4, T, DT, Stage);
            Lemma_Same_Times (T1, T2, T3, T4, Cm, 0.0, Stage);
            Lemma_Scales (T1, T2, T3, T4, Cm);
            Lemma_Padded_Scales (T1, T2, T3, T4, Cm);
            Lemma_Nonnegative (DT);
            Lemma_Nonnegative (T);
            Lemma_Acceleration_Unfold (F, T1, T2, T3, T4, Cm, DT, Stage);
            Continuity.Lemma_Extension (Ex, Stage, XC, X, P);
            Continuity.Lemma_Stage_Of (Ex, Tstar);
            Continuity.Lemma_Lipschitz (Ex, Stage, XC, KS, DS);
            Lemma_Peak_Scales (T1, T2, T3, T4, Cm, 0.0);
            pragma Assert (abs Peak_Jerk (Ex) <= W);
            Lemma_Scale_Monotone (abs Peak_Jerk (Ex), W, Gap);
            pragma Assert (Continuity.Time_Of (Ex, KS, DS) = Tstar);
            pragma Assert (Gap <= 2.0 * TE);
            Lemma_Acceleration_Assemble
              (R (F),
               State_In (Ex, Stage, X).Accel,
               State_In (Ex, Stage, XC).Accel,
               State_In (Ex, KS, DS).Accel,
               0.0,
               W,
               Acceleration_Scale (T1, T2, T3, T4, Cm),
               Acceleration_Size (T1, T2, T3, T4, Cm),
               D,
               P,
               X,
               XC,
               TE,
               Gap);
         end;
      end if;
   end Lemma_Acceleration_Top;

   procedure Lemma_Acceleration_Certified (F, T1, T2, T3, T4, Cm, T : Raw) is
   begin
      null;
   end Lemma_Acceleration_Certified;

   ------------------------------------------------------------------------------------------------------------------
   --  Velocity
   ------------------------------------------------------------------------------------------------------------------

   function Velocity_Tracked (F, T1, T2, T3, T4, Cm, Vs, DT : Raw; Stage : Stage_Index) return Boolean
   is (abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)).Vel)
       <= Count (Stage)
          * (Velocity_Unit_Error * (abs R (Vs) + Velocity_Scale (T1, T2, T3, T4, Cm)) + Velocity_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)).Vel - R (Vs))
         <= Count (Stage) * (Velocity_Unit_Magnitude * Velocity_Scale (T1, T2, T3, T4, Cm)));

   function Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T : Raw) return Boolean
   is (abs (R (F) - Continuity.State_At (Model (T1, T2, T3, T4, Cm, Vs), Exact_Time (T1, T2, T3, T4, T)).Vel)
       <= Velocity_Slack * Velocity_Size (T1, T2, T3, T4, Cm, Vs) + Velocity_Residue);

   procedure Lemma_Velocity_Budget (EP, MP, SI, AB, RP, QP, QB, RI, Xi, Mi, Ui, Ai, Ni, RS, FS, QS : Real)
   with
     Pre  =>
       EP >= 0.0
       and then EP <= 14.0 * (Velocity_Unit_Error * (AB + SI) + Velocity_Unit_Rest)
       and then MP >= 0.0
       and then MP <= 14.0 * (Velocity_Unit_Magnitude * SI)
       and then SI >= 0.0
       and then SI <= Velocity_Cap
       and then AB >= 0.0
       and then AB <= Speed_Cap
       and then abs (RP - QP) <= EP
       and then abs (QP - QB) <= MP
       and then abs QB <= AB
       and then abs (RI - Xi) <= Ui * Mi + Ai
       and then abs Xi <= Mi
       and then Mi <= Ni * SI
       and then Ui >= 0.0
       and then Ui <= Velocity_Unit_Slack
       and then Ai >= 0.0
       and then Ai <= Velocity_Unit_Residue
       and then Ni >= 0.0
       and then Ni <= Velocity_Unit_Magnitude
       and then abs (RS - FS) <= Epsilon * abs FS + Eta
       and then abs (FS - QS) <= abs (RP - QP) + abs (RI - Xi)
       and then abs (QS - QB) <= abs (QP - QB) + abs Xi,
     Post =>
       abs (RS - QS) <= EP + (Velocity_Unit_Error * (AB + SI) + Velocity_Unit_Rest)
       and then abs (QS - QB) <= MP + Velocity_Unit_Magnitude * SI
       and then abs RS <= Root_Real
   is
      UE   : constant Real := Velocity_Unit_Error * (AB + SI) + Velocity_Unit_Rest;
      Erri : constant Real := Velocity_Unit_Slack * (Velocity_Unit_Magnitude * SI) + Velocity_Unit_Residue;
   begin
      Lemma_Scale_Monotone (Ni, Velocity_Unit_Magnitude, SI);
      pragma Assert (Mi <= Velocity_Unit_Magnitude * SI);
      Lemma_Product_Monotone (Ui, Velocity_Unit_Slack, Mi, Velocity_Unit_Magnitude * SI);
      pragma Assert (abs (RI - Xi) <= Erri);
      pragma Assert (abs QS <= AB + 15.0 * (Velocity_Unit_Magnitude * SI));
      pragma Assert (abs FS <= AB + 15.0 * (Velocity_Unit_Magnitude * SI) + EP + Erri);
      pragma
        Assert (abs (RS - QS) <= EP + Erri + Epsilon * (AB + 15.0 * (Velocity_Unit_Magnitude * SI) + EP + Erri) + Eta);
      pragma Assert (Erri + Epsilon * (AB + 15.0 * (Velocity_Unit_Magnitude * SI) + EP + Erri) + Eta <= UE);
      pragma Assert (abs RS <= AB + 15.0 * (Velocity_Unit_Magnitude * SI) + 15.0 * UE);
   end Lemma_Velocity_Budget;
   --  One stage of velocity over reals: RP and QP are the value at the end of the stage before, as computed and
   --  exactly, QB what its magnitude is measured from, RI and Xi the polynomial, RS the rounding of FS, their sum
   --  or difference, and QS the exact one.

   procedure Lemma_Velocity_Unfold (F, T1, T2, T3, T4, Cm, Vs, DT : Raw; Stage : Stage_Index)
   with
     Pre  =>
       Inputs_OK (T1, T2, T3, T4, Cm)
       and then Speed_OK (Vs)
       and then Velocity_Tracked (F, T1, T2, T3, T4, Cm, Vs, DT, Stage),
     Post =>
       abs (R (F) - State_In (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)).Vel)
       <= 15.0 * (Velocity_Unit_Error * (abs R (Vs) + Velocity_Scale (T1, T2, T3, T4, Cm)) + Velocity_Unit_Rest)
       and then
         abs (State_In (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)).Vel - R (Vs))
         <= 15.0 * (Velocity_Unit_Magnitude * Velocity_Scale (T1, T2, T3, T4, Cm))
       and then In_Range (F)
   is
      SI : constant Real := Velocity_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Velocity_Unit_Error * (abs R (Vs) + SI) + Velocity_Unit_Rest;
      QF : constant Real := State_In (Model (T1, T2, T3, T4, Cm, Vs), Stage, R (DT)).Vel;
   begin
      pragma Assert (abs (R (F) - QF) <= Count (Stage) * UE);
      pragma Assert (abs (QF - R (Vs)) <= Count (Stage) * (Velocity_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Lemma_Bounded (Vs, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Scale_Monotone (Count (Stage), 15.0, UE);
      Lemma_Scale_Monotone (Count (Stage), 15.0, Velocity_Unit_Magnitude * SI);
      pragma Assert (abs (R (F) - QF) <= 15.0 * UE);
      pragma Assert (abs (QF - R (Vs)) <= 15.0 * (Velocity_Unit_Magnitude * SI));
      pragma Assert (abs QF <= abs R (Vs) + 15.0 * (Velocity_Unit_Magnitude * SI));
      pragma Assert (abs R (F) <= abs R (Vs) + 15.0 * (Velocity_Unit_Magnitude * SI) + 15.0 * UE);
      Lemma_Real_Range (F);
   end Lemma_Velocity_Unfold;
   --  What Velocity_Tracked says, with the largest number of units for the number of the stage.

   procedure Lemma_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
      SI : constant Real := Velocity_Scale (T1, T2, T3, T4, Cm);
   begin
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (Vs, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Formulas.Lemma_Velocity_Formula (Ex, 1, R (DT));
      pragma Assert (Start_State (Ex, 1).Vel = R (Vs));
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Velocity_Cap);
      Lemma_Real_Range (Vs);
      Float_Lemmas.Lemma_Rounding_Error_Add (Vs, Incr);
      Lemma_Velocity_Budget
        (0.0,
         0.0,
         SI,
         abs R (Vs),
         R (Vs),
         R (Vs),
         R (Vs),
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Vs + Incr),
         R (Vs) + R (Incr),
         State_In (Ex, 1, R (DT)).Vel);
      Lemma_Real_Range (Vs + Incr);
   end Lemma_Velocity_First;

   procedure Lemma_Velocity_Add
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
      SI : constant Real := Velocity_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Velocity_Unit_Error * (abs R (Vs) + SI) + Velocity_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Vel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Vel;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Velocity_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - R (Vs)) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (Vs, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Velocity_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP + Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Velocity_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Velocity_Cap);
      Lemma_Velocity_Unfold (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Add (Prev, Incr);
      Lemma_Velocity_Budget
        (EP,
         MP,
         SI,
         abs R (Vs),
         R (Prev),
         QP,
         R (Vs),
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Prev + Incr),
         R (Prev) + R (Incr),
         QS);
      Lemma_Real_Range (Prev + Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Velocity_Unit_Magnitude * SI) = MP + Velocity_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev + Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - R (Vs)) <= Count (Stage) * (Velocity_Unit_Magnitude * SI));
   end Lemma_Velocity_Add;

   procedure Lemma_Velocity_Subtract
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real)
   is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
      SI : constant Real := Velocity_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Velocity_Unit_Error * (abs R (Vs) + SI) + Velocity_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Vel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Vel;
      EP : constant Real := Count (Stage - 1) * UE;
      MP : constant Real := Count (Stage - 1) * (Velocity_Unit_Magnitude * SI);
   begin
      pragma Assert (abs (R (Prev) - QP) <= EP);
      pragma Assert (abs (QP - R (Vs)) <= MP);
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Bounded (Vs, Speed_Limit);
      pragma Assert (R (Speed_Limit) = Speed_Cap);
      Lemma_Count (Stage);
      Formulas.Lemma_Velocity_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP - Xi);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, UE);
      Lemma_Scale_Monotone (Count (Stage - 1), 14.0, Velocity_Unit_Magnitude * SI);
      Lemma_Node_Limits (Xi, Incr, Mi, Ui, Ai, Ni, SI, Velocity_Cap);
      Lemma_Velocity_Unfold (Prev, T1, T2, T3, T4, Cm, Vs, Len, Stage - 1);
      Float_Lemmas.Lemma_Rounding_Error_Sub (Prev, Incr);
      Lemma_Velocity_Budget
        (EP,
         MP,
         SI,
         abs R (Vs),
         R (Prev),
         QP,
         R (Vs),
         R (Incr),
         Xi,
         Mi,
         Ui,
         Ai,
         Ni,
         R (Prev - Incr),
         R (Prev) - R (Incr),
         QS);
      Lemma_Real_Range (Prev - Incr);
      pragma Assert (Count (Stage) * UE = EP + UE);
      pragma Assert (Count (Stage) * (Velocity_Unit_Magnitude * SI) = MP + Velocity_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev - Incr) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - R (Vs)) <= Count (Stage) * (Velocity_Unit_Magnitude * SI));
   end Lemma_Velocity_Subtract;

   function Step_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, Incr : Raw; Xi, Mi, Ui, Ai, Ni : Real) return Boolean is
   begin
      Lemma_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, Incr, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Velocity_First;

   function Step_Velocity_Add
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   is
   begin
      Lemma_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Velocity_Add;

   function Step_Velocity_Subtract
     (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr : Raw; Stage : Stage_Index; Xi, Mi, Ui, Ai, Ni : Real) return Boolean
   is
   begin
      Lemma_Velocity_Subtract (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev, Incr, Stage, Xi, Mi, Ui, Ai, Ni);
      return True;
   end Step_Velocity_Subtract;

   procedure Lemma_Velocity_Pass (T1, T2, T3, T4, Cm, Vs, DT, Len, Prev : Raw; Stage : Stage_Index) is
      Ex : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
      SI : constant Real := Velocity_Scale (T1, T2, T3, T4, Cm);
      UE : constant Real := Velocity_Unit_Error * (abs R (Vs) + SI) + Velocity_Unit_Rest;
      QP : constant Real := State_In (Ex, Stage - 1, R (Len)).Vel;
      QS : constant Real := State_In (Ex, Stage, R (DT)).Vel;
   begin
      pragma Assert (abs (R (Prev) - QP) <= Count (Stage - 1) * UE);
      pragma Assert (abs (QP - R (Vs)) <= Count (Stage - 1) * (Velocity_Unit_Magnitude * SI));
      Lemma_Scales (T1, T2, T3, T4, Cm);
      Lemma_Count (Stage);
      Formulas.Lemma_Velocity_Formula (Ex, Stage, R (DT));
      Formulas.Lemma_Stage_Chain (Ex, Stage);
      pragma Assert (QS = QP);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), UE);
      Lemma_Scale_Monotone (Count (Stage - 1), Count (Stage), Velocity_Unit_Magnitude * SI);
      pragma Assert (abs (R (Prev) - QS) <= Count (Stage) * UE);
      pragma Assert (abs (QS - R (Vs)) <= Count (Stage) * (Velocity_Unit_Magnitude * SI));
   end Lemma_Velocity_Pass;

   procedure Lemma_Velocity_Assemble (RF, QF, QC, QT, AB, W, WP, WD, D, P, X, XC, TE, Gap : Real)
   with
     Pre  =>
       abs (RF - QF) <= 15.0 * (Velocity_Unit_Error * (AB + WP) + Velocity_Unit_Rest)
       and then abs (QF - QC) <= 3.0 * W * (X - XC)
       and then abs (QT - QC) <= W * Gap
       and then Gap <= 2.0 * TE
       and then XC <= X
       and then X - XC <= TE
       and then TE = Time_Slack * D + Time_Residue
       and then D >= 0.0
       and then D <= P
       and then W >= 0.0
       and then W <= Acceleration_Cap
       and then WP = W * P
       and then WP <= (1.0 + Padding_Growth) * WD + Padding_Rest_4
       and then WD >= 0.0
       and then AB >= 0.0,
     Post => abs (RF - QT) <= Velocity_Slack * (AB + WD) + Velocity_Residue
   is
   begin
      Lemma_Scale_Monotone (X - XC, TE, 3.0 * W);
      Lemma_Scale_Monotone (Gap, 2.0 * TE, W);
      pragma Assert (abs (QF - QT) <= 5.0 * (W * TE));
      pragma Assert (W * TE = Time_Slack * (W * D) + Time_Residue * W);
      Lemma_Scale_Monotone (D, P, W);
      pragma Assert (W * D <= WP);
      pragma Assert (abs (QF - QT) <= 5.0 * Time_Slack * WP + 5.0 * Time_Residue * Acceleration_Cap);
      pragma
        Assert
          (abs (RF - QT)
           <= 15.0 * Velocity_Unit_Error * AB + (15.0 * Velocity_Unit_Error + 5.0 * Time_Slack) * WP
              + 15.0 * Velocity_Unit_Rest
              + 5.0 * Time_Residue * Acceleration_Cap);
   end Lemma_Velocity_Assemble;
   --  The error of a nested function, the change of its polynomial from the time it was given to the nearest
   --  time within the stage, and the change of the ramp from there to the time, over reals.

   procedure Lemma_Velocity_Top (T1, T2, T3, T4, Cm, Vs, T, DT, F : Raw; Stage : Stage_Index) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) then
         declare
            Ex    : constant Ramp := Model (T1, T2, T3, T4, Cm, Vs);
            D     : constant Real := Exact_Duration (T1, T2, T3, T4);
            P     : constant Real := Padded (T1, T2, T3, T4);
            X     : constant Real := R (DT);
            Len   : constant Real := Stage_Time (Ex, Stage);
            XC    : constant Real := (if X <= Len then X else Len);
            Tstar : constant Real := Exact_Time (T1, T2, T3, T4, T);
            KS    : constant Stage_Index := Continuity.Stage_Of (Ex, Tstar);
            DS    : constant Real := Continuity.Offset_Of (Ex, Tstar);
            TE    : constant Real := Time_Error (T1, T2, T3, T4);
            W     : constant Real := Acceleration_Scale (T1, T2, T3, T4, Cm);
            Gap   : constant Real := abs (Continuity.Time_Of (Ex, KS, DS) - Continuity.Time_Of (Ex, Stage, XC));
         begin
            Lemma_Selected_Offset (T1, T2, T3, T4, T, DT, Stage);
            Lemma_Same_Times (T1, T2, T3, T4, Cm, Vs, Stage);
            Lemma_Scales (T1, T2, T3, T4, Cm);
            Lemma_Padded_Scales (T1, T2, T3, T4, Cm);
            Lemma_Nonnegative (DT);
            Lemma_Nonnegative (T);
            Lemma_Velocity_Unfold (F, T1, T2, T3, T4, Cm, Vs, DT, Stage);
            Continuity.Lemma_Extension (Ex, Stage, XC, X, P);
            Continuity.Lemma_Stage_Of (Ex, Tstar);
            Continuity.Lemma_Lipschitz (Ex, Stage, XC, KS, DS);
            Lemma_Peak_Scales (T1, T2, T3, T4, Cm, Vs);
            pragma Assert (abs Peak_Accel (Ex) <= W);
            Lemma_Scale_Monotone (abs Peak_Accel (Ex), W, Gap);
            pragma Assert (Continuity.Time_Of (Ex, KS, DS) = Tstar);
            pragma Assert (Gap <= 2.0 * TE);
            Lemma_Velocity_Assemble
              (R (F),
               State_In (Ex, Stage, X).Vel,
               State_In (Ex, Stage, XC).Vel,
               State_In (Ex, KS, DS).Vel,
               abs R (Vs),
               W,
               Velocity_Scale (T1, T2, T3, T4, Cm),
               Velocity_Size (T1, T2, T3, T4, Cm),
               D,
               P,
               X,
               XC,
               TE,
               Gap);
         end;
      end if;
   end Lemma_Velocity_Top;

   procedure Lemma_Velocity_Certified (F, T1, T2, T3, T4, Cm, Vs, T : Raw) is
   begin
      null;
   end Lemma_Velocity_Certified;

end Prunt.Motion_Planner.Trajectory.Stage_Rounding;
