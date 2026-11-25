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

--  Each Lemma_Boundary writes its sum as a chain of steps, as the children of Stage_Rounding for the stages
--  write their polynomials.

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding.Selection
  with SPARK_Mode => On
is

   U_1     : constant := 1.0 * Step;
   U_2     : constant := 2.0 * Step;
   U_3     : constant := 3.0 * Step;
   U_4     : constant := 4.0 * Step;
   A_M1075 : constant := 2.0**(-1075);
   A_M1073 : constant := 2.0**(-1073);
   A_M1072 : constant := 2.0**(-1072);
   A_M1071 : constant := 2.0**(-1071);
   A_M1070 : constant := 2.0**(-1070);
   A_M1068 : constant := 2.0**(-1068);
   Cap_104 : constant := 2.0**104;

   procedure Lemma_Boundary_2 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            A1     : constant Real := R (T1);
            pragma Unreferenced (Inputs);
         begin
            Lemma_Boundary (T1, T2, T3, T4, T1, A1, A1, 0.0, 0.0, 1.0, 2);
         end;
      end if;
   end Lemma_Boundary_2;

   procedure Lemma_Boundary_3 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := A1 + A2;
            M1     : constant Real := A1 + A2;
            K1     : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W1     : constant Raw := Add (T1, T2);
            F1     : constant Raw := T1 + T2;
            pragma Unreferenced (Inputs, K1, W1);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F1, X1, M1, U_1, A_M1075, 2.0, 3);
         end;
      end if;
   end Lemma_Boundary_3;

   procedure Lemma_Boundary_4 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 2.0 * A1;
            M1     : constant Real := 2.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W1     : constant Raw := Scl (2.0, T1);
            F1     : constant Raw := 2.0 * T1;
            X2     : constant Real := X1 + A2;
            M2     : constant Real := M1 + A2;
            K2     : constant Boolean :=
              Step_Sum (X1, A2, F1, T2, M1, U_1, A_M1075, 2.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_2, A_M1073, 3.0);
            W2     : constant Raw := Add (F1, T2);
            F2     : constant Raw := F1 + T2;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F2, X2, M2, U_2, A_M1073, 3.0, 4);
         end;
      end if;
   end Lemma_Boundary_4;

   procedure Lemma_Boundary_5 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 2.0 * A1;
            M1     : constant Real := 2.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W1     : constant Raw := Scl (2.0, T1);
            F1     : constant Raw := 2.0 * T1;
            X2     : constant Real := X1 + A2;
            M2     : constant Real := M1 + A2;
            K2     : constant Boolean :=
              Step_Sum (X1, A2, F1, T2, M1, U_1, A_M1075, 2.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_2, A_M1073, 3.0);
            W2     : constant Raw := Add (F1, T2);
            F2     : constant Raw := F1 + T2;
            X3     : constant Real := X2 + A3;
            M3     : constant Real := M2 + A3;
            K3     : constant Boolean :=
              Step_Sum (X2, A3, F2, T3, M2, U_2, A_M1073, 3.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1071, 4.0);
            W3     : constant Raw := Add (F2, T3);
            F3     : constant Raw := F2 + T3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F3, X3, M3, U_3, A_M1071, 4.0, 5);
         end;
      end if;
   end Lemma_Boundary_5;

   procedure Lemma_Boundary_6 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 3.0 * A1;
            M1     : constant Real := 3.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W1     : constant Raw := Scl (3.0, T1);
            F1     : constant Raw := 3.0 * T1;
            X2     : constant Real := X1 + A2;
            M2     : constant Real := M1 + A2;
            K2     : constant Boolean :=
              Step_Sum (X1, A2, F1, T2, M1, U_1, A_M1075, 3.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_2, A_M1073, 4.0);
            W2     : constant Raw := Add (F1, T2);
            F2     : constant Raw := F1 + T2;
            X3     : constant Real := X2 + A3;
            M3     : constant Real := M2 + A3;
            K3     : constant Boolean :=
              Step_Sum (X2, A3, F2, T3, M2, U_2, A_M1073, 4.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1071, 5.0);
            W3     : constant Raw := Add (F2, T3);
            F3     : constant Raw := F2 + T3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F3, X3, M3, U_3, A_M1071, 5.0, 6);
         end;
      end if;
   end Lemma_Boundary_6;

   procedure Lemma_Boundary_7 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 3.0 * A1;
            M1     : constant Real := 3.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W1     : constant Raw := Scl (3.0, T1);
            F1     : constant Raw := 3.0 * T1;
            X2     : constant Real := 2.0 * A2;
            M2     : constant Real := 2.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2     : constant Raw := Scl (2.0, T2);
            F2     : constant Raw := 2.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 3.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 5.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 5.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 6.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F4, X4, M4, U_3, A_M1070, 6.0, 7);
         end;
      end if;
   end Lemma_Boundary_7;

   procedure Lemma_Boundary_8 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 4.0 * A1;
            M1     : constant Real := 4.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (4.0, 4.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W1     : constant Raw := Scl (4.0, T1);
            F1     : constant Raw := 4.0 * T1;
            X2     : constant Real := 2.0 * A2;
            M2     : constant Real := 2.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2     : constant Raw := Scl (2.0, T2);
            F2     : constant Raw := 2.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 4.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 6.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 6.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 7.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F4, X4, M4, U_3, A_M1070, 7.0, 8);
         end;
      end if;
   end Lemma_Boundary_8;

   procedure Lemma_Boundary_9 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 4.0 * A1;
            M1     : constant Real := 4.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (4.0, 4.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W1     : constant Raw := Scl (4.0, T1);
            F1     : constant Raw := 4.0 * T1;
            X2     : constant Real := 2.0 * A2;
            M2     : constant Real := 2.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2     : constant Raw := Scl (2.0, T2);
            F2     : constant Raw := 2.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 4.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 6.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 6.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 7.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            X5     : constant Real := X4 + A4;
            M5     : constant Real := M4 + A4;
            K5     : constant Boolean :=
              Step_Sum (X4, A4, F4, T4, M4, U_3, A_M1070, 7.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 8.0);
            W5     : constant Raw := Add (F4, T4);
            F5     : constant Raw := F4 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F5, X5, M5, U_4, A_M1068, 8.0, 9);
         end;
      end if;
   end Lemma_Boundary_9;

   procedure Lemma_Boundary_10 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 5.0 * A1;
            M1     : constant Real := 5.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (5.0, 5.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 5.0);
            W1     : constant Raw := Scl (5.0, T1);
            F1     : constant Raw := 5.0 * T1;
            X2     : constant Real := 2.0 * A2;
            M2     : constant Real := 2.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2     : constant Raw := Scl (2.0, T2);
            F2     : constant Raw := 2.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 5.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 7.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 7.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 8.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            X5     : constant Real := X4 + A4;
            M5     : constant Real := M4 + A4;
            K5     : constant Boolean :=
              Step_Sum (X4, A4, F4, T4, M4, U_3, A_M1070, 8.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 9.0);
            W5     : constant Raw := Add (F4, T4);
            F5     : constant Raw := F4 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F5, X5, M5, U_4, A_M1068, 9.0, 10);
         end;
      end if;
   end Lemma_Boundary_10;

   procedure Lemma_Boundary_11 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 5.0 * A1;
            M1     : constant Real := 5.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (5.0, 5.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 5.0);
            W1     : constant Raw := Scl (5.0, T1);
            F1     : constant Raw := 5.0 * T1;
            X2     : constant Real := 3.0 * A2;
            M2     : constant Real := 3.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (3.0, 3.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W2     : constant Raw := Scl (3.0, T2);
            F2     : constant Raw := 3.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 5.0, M2, U_1, A_M1075, 3.0, P, Cap_104, U_2, A_M1072, 8.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 8.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 9.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            X5     : constant Real := X4 + A4;
            M5     : constant Real := M4 + A4;
            K5     : constant Boolean :=
              Step_Sum (X4, A4, F4, T4, M4, U_3, A_M1070, 9.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 10.0);
            W5     : constant Raw := Add (F4, T4);
            F5     : constant Raw := F4 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F5, X5, M5, U_4, A_M1068, 10.0, 11);
         end;
      end if;
   end Lemma_Boundary_11;

   procedure Lemma_Boundary_12 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 6.0 * A1;
            M1     : constant Real := 6.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W1     : constant Raw := Scl (6.0, T1);
            F1     : constant Raw := 6.0 * T1;
            X2     : constant Real := 3.0 * A2;
            M2     : constant Real := 3.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (3.0, 3.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W2     : constant Raw := Scl (3.0, T2);
            F2     : constant Raw := 3.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 6.0, M2, U_1, A_M1075, 3.0, P, Cap_104, U_2, A_M1072, 9.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := X3 + A3;
            M4     : constant Real := M3 + A3;
            K4     : constant Boolean :=
              Step_Sum (X3, A3, F3, T3, M3, U_2, A_M1072, 9.0, A3, 0.0, 0.0, 1.0, P, Cap_104, U_3, A_M1070, 10.0);
            W4     : constant Raw := Add (F3, T3);
            F4     : constant Raw := F3 + T3;
            X5     : constant Real := X4 + A4;
            M5     : constant Real := M4 + A4;
            K5     : constant Boolean :=
              Step_Sum (X4, A4, F4, T4, M4, U_3, A_M1070, 10.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 11.0);
            W5     : constant Raw := Add (F4, T4);
            F5     : constant Raw := F4 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F5, X5, M5, U_4, A_M1068, 11.0, 12);
         end;
      end if;
   end Lemma_Boundary_12;

   procedure Lemma_Boundary_13 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 6.0 * A1;
            M1     : constant Real := 6.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W1     : constant Raw := Scl (6.0, T1);
            F1     : constant Raw := 6.0 * T1;
            X2     : constant Real := 3.0 * A2;
            M2     : constant Real := 3.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (3.0, 3.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W2     : constant Raw := Scl (3.0, T2);
            F2     : constant Raw := 3.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 6.0, M2, U_1, A_M1075, 3.0, P, Cap_104, U_2, A_M1072, 9.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := 2.0 * A3;
            M4     : constant Real := 2.0 * A3;
            K4     : constant Boolean :=
              Step_Scale (2.0, 2.0, A3, T3, A3, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4     : constant Raw := Scl (2.0, T3);
            F4     : constant Raw := 2.0 * T3;
            X5     : constant Real := X3 + X4;
            M5     : constant Real := M3 + M4;
            K5     : constant Boolean :=
              Step_Sum (X3, X4, F3, F4, M3, U_2, A_M1072, 9.0, M4, U_1, A_M1075, 2.0, P, Cap_104, U_3, A_M1070, 11.0);
            W5     : constant Raw := Add (F3, F4);
            F5     : constant Raw := F3 + F4;
            X6     : constant Real := X5 + A4;
            M6     : constant Real := M5 + A4;
            K6     : constant Boolean :=
              Step_Sum (X5, A4, F5, T4, M5, U_3, A_M1070, 11.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 12.0);
            W6     : constant Raw := Add (F5, T4);
            F6     : constant Raw := F5 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, K6, W6);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F6, X6, M6, U_4, A_M1068, 12.0, 13);
         end;
      end if;
   end Lemma_Boundary_13;

   procedure Lemma_Boundary_14 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 7.0 * A1;
            M1     : constant Real := 7.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (7.0, 7.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 7.0);
            W1     : constant Raw := Scl (7.0, T1);
            F1     : constant Raw := 7.0 * T1;
            X2     : constant Real := 3.0 * A2;
            M2     : constant Real := 3.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (3.0, 3.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W2     : constant Raw := Scl (3.0, T2);
            F2     : constant Raw := 3.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 7.0, M2, U_1, A_M1075, 3.0, P, Cap_104, U_2, A_M1072, 10.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := 2.0 * A3;
            M4     : constant Real := 2.0 * A3;
            K4     : constant Boolean :=
              Step_Scale (2.0, 2.0, A3, T3, A3, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4     : constant Raw := Scl (2.0, T3);
            F4     : constant Raw := 2.0 * T3;
            X5     : constant Real := X3 + X4;
            M5     : constant Real := M3 + M4;
            K5     : constant Boolean :=
              Step_Sum (X3, X4, F3, F4, M3, U_2, A_M1072, 10.0, M4, U_1, A_M1075, 2.0, P, Cap_104, U_3, A_M1070, 12.0);
            W5     : constant Raw := Add (F3, F4);
            F5     : constant Raw := F3 + F4;
            X6     : constant Real := X5 + A4;
            M6     : constant Real := M5 + A4;
            K6     : constant Boolean :=
              Step_Sum (X5, A4, F5, T4, M5, U_3, A_M1070, 12.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 13.0);
            W6     : constant Raw := Add (F5, T4);
            F6     : constant Raw := F5 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, K6, W6);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F6, X6, M6, U_4, A_M1068, 13.0, 14);
         end;
      end if;
   end Lemma_Boundary_14;

   procedure Lemma_Boundary_15 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 7.0 * A1;
            M1     : constant Real := 7.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (7.0, 7.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 7.0);
            W1     : constant Raw := Scl (7.0, T1);
            F1     : constant Raw := 7.0 * T1;
            X2     : constant Real := 4.0 * A2;
            M2     : constant Real := 4.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (4.0, 4.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W2     : constant Raw := Scl (4.0, T2);
            F2     : constant Raw := 4.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 7.0, M2, U_1, A_M1075, 4.0, P, Cap_104, U_2, A_M1072, 11.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := 2.0 * A3;
            M4     : constant Real := 2.0 * A3;
            K4     : constant Boolean :=
              Step_Scale (2.0, 2.0, A3, T3, A3, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4     : constant Raw := Scl (2.0, T3);
            F4     : constant Raw := 2.0 * T3;
            X5     : constant Real := X3 + X4;
            M5     : constant Real := M3 + M4;
            K5     : constant Boolean :=
              Step_Sum (X3, X4, F3, F4, M3, U_2, A_M1072, 11.0, M4, U_1, A_M1075, 2.0, P, Cap_104, U_3, A_M1070, 13.0);
            W5     : constant Raw := Add (F3, F4);
            F5     : constant Raw := F3 + F4;
            X6     : constant Real := X5 + A4;
            M6     : constant Real := M5 + A4;
            K6     : constant Boolean :=
              Step_Sum (X5, A4, F5, T4, M5, U_3, A_M1070, 13.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 14.0);
            W6     : constant Raw := Add (F5, T4);
            F6     : constant Raw := F5 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, K6, W6);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F6, X6, M6, U_4, A_M1068, 14.0, 15);
         end;
      end if;
   end Lemma_Boundary_15;

   procedure Lemma_Boundary_16 (T1, T2, T3, T4 : Raw) is
   begin
      if Times_OK (T1, T2, T3, T4) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs : constant Boolean := Step_Inputs (T1, T2, T3, T4, 0.0, 0.0);
            Consts : constant Boolean := Step_Constants;
            A1     : constant Real := R (T1);
            A2     : constant Real := R (T2);
            A3     : constant Real := R (T3);
            A4     : constant Real := R (T4);
            P      : constant Real := Padded (T1, T2, T3, T4);
            X1     : constant Real := 8.0 * A1;
            M1     : constant Real := 8.0 * A1;
            K1     : constant Boolean :=
              Step_Scale (8.0, 8.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 8.0);
            W1     : constant Raw := Scl (8.0, T1);
            F1     : constant Raw := 8.0 * T1;
            X2     : constant Real := 4.0 * A2;
            M2     : constant Real := 4.0 * A2;
            K2     : constant Boolean :=
              Step_Scale (4.0, 4.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W2     : constant Raw := Scl (4.0, T2);
            F2     : constant Raw := 4.0 * T2;
            X3     : constant Real := X1 + X2;
            M3     : constant Real := M1 + M2;
            K3     : constant Boolean :=
              Step_Sum (X1, X2, F1, F2, M1, U_1, A_M1075, 8.0, M2, U_1, A_M1075, 4.0, P, Cap_104, U_2, A_M1072, 12.0);
            W3     : constant Raw := Add (F1, F2);
            F3     : constant Raw := F1 + F2;
            X4     : constant Real := 2.0 * A3;
            M4     : constant Real := 2.0 * A3;
            K4     : constant Boolean :=
              Step_Scale (2.0, 2.0, A3, T3, A3, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4     : constant Raw := Scl (2.0, T3);
            F4     : constant Raw := 2.0 * T3;
            X5     : constant Real := X3 + X4;
            M5     : constant Real := M3 + M4;
            K5     : constant Boolean :=
              Step_Sum (X3, X4, F3, F4, M3, U_2, A_M1072, 12.0, M4, U_1, A_M1075, 2.0, P, Cap_104, U_3, A_M1070, 14.0);
            W5     : constant Raw := Add (F3, F4);
            F5     : constant Raw := F3 + F4;
            X6     : constant Real := X5 + A4;
            M6     : constant Real := M5 + A4;
            K6     : constant Boolean :=
              Step_Sum (X5, A4, F5, T4, M5, U_3, A_M1070, 14.0, A4, 0.0, 0.0, 1.0, P, Cap_104, U_4, A_M1068, 15.0);
            W6     : constant Raw := Add (F5, T4);
            F6     : constant Raw := F5 + T4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, K6, W6);
         begin
            Lemma_Boundary (T1, T2, T3, T4, F6, X6, M6, U_4, A_M1068, 15.0, 16);
         end;
      end if;
   end Lemma_Boundary_16;

   procedure Lemma_Total (T1, T2, T3, T4, Total : Raw) is
   begin
      Lemma_Boundary_16 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Total = 8.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4 then
         Lemma_Boundary_Same (8.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4, Total, T1, T2, T3, T4, 16);
      end if;
   end Lemma_Total;

   procedure Lemma_Selected_1 (T1, T2, T3, T4, T, Upper : Raw) is
   begin
      Lemma_Boundary_2 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Upper = T1 then
         Lemma_Boundary_Same (T1, Upper, T1, T2, T3, T4, 2);
         Lemma_Selected_First (T1, T2, T3, T4, T, Upper);
      end if;
   end Lemma_Selected_1;

   procedure Lemma_Selected_2 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_2 (T1, T2, T3, T4);
      Lemma_Boundary_3 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = T1 and then Upper = T1 + T2 then
         Lemma_Boundary_Same (T1, Lower, T1, T2, T3, T4, 2);
         Lemma_Boundary_Same (T1 + T2, Upper, T1, T2, T3, T4, 3);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 2);
      end if;
   end Lemma_Selected_2;

   procedure Lemma_Selected_3 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_3 (T1, T2, T3, T4);
      Lemma_Boundary_4 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = T1 + T2 and then Upper = 2.0 * T1 + T2 then
         Lemma_Boundary_Same (T1 + T2, Lower, T1, T2, T3, T4, 3);
         Lemma_Boundary_Same (2.0 * T1 + T2, Upper, T1, T2, T3, T4, 4);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 3);
      end if;
   end Lemma_Selected_3;

   procedure Lemma_Selected_4 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_4 (T1, T2, T3, T4);
      Lemma_Boundary_5 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = 2.0 * T1 + T2 and then Upper = 2.0 * T1 + T2 + T3 then
         Lemma_Boundary_Same (2.0 * T1 + T2, Lower, T1, T2, T3, T4, 4);
         Lemma_Boundary_Same (2.0 * T1 + T2 + T3, Upper, T1, T2, T3, T4, 5);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 4);
      end if;
   end Lemma_Selected_4;

   procedure Lemma_Selected_5 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_5 (T1, T2, T3, T4);
      Lemma_Boundary_6 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = 2.0 * T1 + T2 + T3 and then Upper = 3.0 * T1 + T2 + T3 then
         Lemma_Boundary_Same (2.0 * T1 + T2 + T3, Lower, T1, T2, T3, T4, 5);
         Lemma_Boundary_Same (3.0 * T1 + T2 + T3, Upper, T1, T2, T3, T4, 6);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 5);
      end if;
   end Lemma_Selected_5;

   procedure Lemma_Selected_6 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_6 (T1, T2, T3, T4);
      Lemma_Boundary_7 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = 3.0 * T1 + T2 + T3 and then Upper = 3.0 * T1 + 2.0 * T2 + T3 then
         Lemma_Boundary_Same (3.0 * T1 + T2 + T3, Lower, T1, T2, T3, T4, 6);
         Lemma_Boundary_Same (3.0 * T1 + 2.0 * T2 + T3, Upper, T1, T2, T3, T4, 7);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 6);
      end if;
   end Lemma_Selected_6;

   procedure Lemma_Selected_7 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_7 (T1, T2, T3, T4);
      Lemma_Boundary_8 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4) and then Lower = 3.0 * T1 + 2.0 * T2 + T3 and then Upper = 4.0 * T1 + 2.0 * T2 + T3
      then
         Lemma_Boundary_Same (3.0 * T1 + 2.0 * T2 + T3, Lower, T1, T2, T3, T4, 7);
         Lemma_Boundary_Same (4.0 * T1 + 2.0 * T2 + T3, Upper, T1, T2, T3, T4, 8);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 7);
      end if;
   end Lemma_Selected_7;

   procedure Lemma_Selected_8 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_8 (T1, T2, T3, T4);
      Lemma_Boundary_9 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 4.0 * T1 + 2.0 * T2 + T3
        and then Upper = 4.0 * T1 + 2.0 * T2 + T3 + T4
      then
         Lemma_Boundary_Same (4.0 * T1 + 2.0 * T2 + T3, Lower, T1, T2, T3, T4, 8);
         Lemma_Boundary_Same (4.0 * T1 + 2.0 * T2 + T3 + T4, Upper, T1, T2, T3, T4, 9);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 8);
      end if;
   end Lemma_Selected_8;

   procedure Lemma_Selected_9 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_9 (T1, T2, T3, T4);
      Lemma_Boundary_10 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 4.0 * T1 + 2.0 * T2 + T3 + T4
        and then Upper = 5.0 * T1 + 2.0 * T2 + T3 + T4
      then
         Lemma_Boundary_Same (4.0 * T1 + 2.0 * T2 + T3 + T4, Lower, T1, T2, T3, T4, 9);
         Lemma_Boundary_Same (5.0 * T1 + 2.0 * T2 + T3 + T4, Upper, T1, T2, T3, T4, 10);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 9);
      end if;
   end Lemma_Selected_9;

   procedure Lemma_Selected_10 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_10 (T1, T2, T3, T4);
      Lemma_Boundary_11 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 5.0 * T1 + 2.0 * T2 + T3 + T4
        and then Upper = 5.0 * T1 + 3.0 * T2 + T3 + T4
      then
         Lemma_Boundary_Same (5.0 * T1 + 2.0 * T2 + T3 + T4, Lower, T1, T2, T3, T4, 10);
         Lemma_Boundary_Same (5.0 * T1 + 3.0 * T2 + T3 + T4, Upper, T1, T2, T3, T4, 11);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 10);
      end if;
   end Lemma_Selected_10;

   procedure Lemma_Selected_11 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_11 (T1, T2, T3, T4);
      Lemma_Boundary_12 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 5.0 * T1 + 3.0 * T2 + T3 + T4
        and then Upper = 6.0 * T1 + 3.0 * T2 + T3 + T4
      then
         Lemma_Boundary_Same (5.0 * T1 + 3.0 * T2 + T3 + T4, Lower, T1, T2, T3, T4, 11);
         Lemma_Boundary_Same (6.0 * T1 + 3.0 * T2 + T3 + T4, Upper, T1, T2, T3, T4, 12);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 11);
      end if;
   end Lemma_Selected_11;

   procedure Lemma_Selected_12 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_12 (T1, T2, T3, T4);
      Lemma_Boundary_13 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 6.0 * T1 + 3.0 * T2 + T3 + T4
        and then Upper = 6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
      then
         Lemma_Boundary_Same (6.0 * T1 + 3.0 * T2 + T3 + T4, Lower, T1, T2, T3, T4, 12);
         Lemma_Boundary_Same (6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, Upper, T1, T2, T3, T4, 13);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 12);
      end if;
   end Lemma_Selected_12;

   procedure Lemma_Selected_13 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_13 (T1, T2, T3, T4);
      Lemma_Boundary_14 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
        and then Upper = 7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
      then
         Lemma_Boundary_Same (6.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, Lower, T1, T2, T3, T4, 13);
         Lemma_Boundary_Same (7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, Upper, T1, T2, T3, T4, 14);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 13);
      end if;
   end Lemma_Selected_13;

   procedure Lemma_Selected_14 (T1, T2, T3, T4, T, Lower, Upper : Raw) is
   begin
      Lemma_Boundary_14 (T1, T2, T3, T4);
      Lemma_Boundary_15 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4
        and then Upper = 7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4
      then
         Lemma_Boundary_Same (7.0 * T1 + 3.0 * T2 + 2.0 * T3 + T4, Lower, T1, T2, T3, T4, 14);
         Lemma_Boundary_Same (7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4, Upper, T1, T2, T3, T4, 15);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Upper, 14);
      end if;
   end Lemma_Selected_14;

   procedure Lemma_Selected_15 (T1, T2, T3, T4, T, Lower, Total : Raw) is
   begin
      Lemma_Boundary_15 (T1, T2, T3, T4);
      if Times_OK (T1, T2, T3, T4)
        and then Lower = 7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4
        and then Boundary_Tracked (Total, T1, T2, T3, T4, 16)
      then
         Lemma_Boundary_Same (7.0 * T1 + 4.0 * T2 + 2.0 * T3 + T4, Lower, T1, T2, T3, T4, 15);
         Lemma_Selected (T1, T2, T3, T4, T, Lower, Total, 15);
      end if;
   end Lemma_Selected_15;
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Selection;
