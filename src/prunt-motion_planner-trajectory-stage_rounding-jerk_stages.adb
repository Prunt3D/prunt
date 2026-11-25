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

pragma Assertion_Policy (Ignore);
--  Every contract and assertion of this unit is proved, so none is executed, whatever the build profile.

--  Each lemma writes the polynomial of its stage as a chain of steps: X is the exact value of a node, M its
--  magnitude, K the step which tracks it, W the operation as the parent checks it once and for all, and F
--  the floating-point value, which is the value of W. Model says that the exact value of the last node is the
--  polynomial of Profile_Model.Formulas, and the step of the parent that the value which the stage returns
--  is tracked.

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding.Jerk_Stages
  with SPARK_Mode => On
is

   U_1     : constant := 1.0 * Step;
   U_2     : constant := 2.0 * Step;
   U_3     : constant := 3.0 * Step;
   U_4     : constant := 4.0 * Step;
   U_5     : constant := 5.0 * Step;
   A_M1075 : constant := 2.0**(-1075);
   A_M1073 : constant := 2.0**(-1073);
   A_M993  : constant := 2.0**(-993);
   A_M991  : constant := 2.0**(-991);
   A_M969  : constant := 2.0**(-969);
   A_M887  : constant := 2.0**(-887);
   A_M885  : constant := 2.0**(-885);
   N_1_2   : constant := 1.0 / 2.0;
   N_3_2   : constant := 3.0 / 2.0;
   Cap_80  : constant := 2.0**80;
   Cap_104 : constant := 2.0**104;
   Cap_184 : constant := 2.0**184;
   Cap_208 : constant := 2.0**208;
   Cap_288 : constant := 2.0**288;

   function Model_1 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X) / 2.0,
     Post => Model_1'Result and then I = Formulas.Jerk_Increment (Ex, 1, X);

   procedure Lemma_Stage_1 (T1, T2, T3, T4, Cm, DT : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := X * X;
            M1      : constant Real := X * X;
            K1      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W1      : constant Raw := Sqr (DT);
            F1      : constant Raw := DT**2;
            X2      : constant Real := C * X1;
            M2      : constant Real := AC * M1;
            K2      : constant Boolean :=
              Step_Product
                (C,
                 X1,
                 Cm,
                 F1,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_2,
                 A_M993,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 2.0;
            M3      : constant Real := M2 / 2.0;
            K3      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X2, F2, M2, U_2, A_M993, 1.0, CP2, Cap_288, U_3, A_M991, N_1_2);
            W3      : constant Raw := Quo (F2, 2.0);
            F3      : constant Raw := F2 / 2.0;
            Formula : constant Boolean := Model_1 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean := Step_Jerk_First (T1, T2, T3, T4, Cm, DT, F3, X3, M3, U_3, A_M991, N_1_2);
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, Formula, Tracked);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_1;

   function Model_2 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1,
     Post => Model_2'Result and then I = Formulas.Jerk_Increment (Ex, 2, X);

   procedure Lemma_Stage_2 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := X1 * A1;
            M2      : constant Real := M1 * A1;
            K2      : constant Boolean :=
              Step_Product
                (X1,
                 A1,
                 F1,
                 T1,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (F1, T1);
            F2      : constant Raw := F1 * T1;
            Formula : constant Boolean := Model_2 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X2);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F2, 2, X2, M2, U_2, A_M969, 1.0);
            Whole   : constant Raw := Add (Prev, F2);
            Total   : constant Raw := Prev + F2;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_2;

   function Model_3 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (0.0 - X + 2.0 * A1) / 2.0,
     Post => Model_3'Result and then I = Formulas.Jerk_Increment (Ex, 3, X);

   procedure Lemma_Stage_3 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := 0.0 - X;
            M2      : constant Real := X;
            K2      : constant Boolean := Step_Negation (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104);
            F2      : constant Raw := -DT;
            X3      : constant Real := 2.0 * A1;
            M3      : constant Real := 2.0 * A1;
            K3      : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Scl (2.0, T1);
            F3      : constant Raw := 2.0 * T1;
            X4      : constant Real := X2 + X3;
            M4      : constant Real := M2 + M3;
            K4      : constant Boolean :=
              Step_Sum (X2, X3, F2, F3, M2, 0.0, 0.0, 1.0, M3, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W4      : constant Raw := Add (F2, F3);
            F4      : constant Raw := F2 + F3;
            X5      : constant Real := X1 * X4;
            M5      : constant Real := M1 * M4;
            K5      : constant Boolean :=
              Step_Product
                (X1,
                 X4,
                 F1,
                 F4,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M4,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M887,
                 3.0,
                 CP2,
                 Cap_288);
            W5      : constant Raw := Mul (F1, F4);
            F5      : constant Raw := F1 * F4;
            X6      : constant Real := X5 / 2.0;
            M6      : constant Real := M5 / 2.0;
            K6      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X5, F5, M5, U_4, A_M887, 3.0, CP2, Cap_288, U_5, A_M885, N_3_2);
            W6      : constant Raw := Quo (F5, 2.0);
            F6      : constant Raw := F5 / 2.0;
            Formula : constant Boolean := Model_3 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X6);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F6, 3, X6, M6, U_5, A_M885, N_3_2);
            Whole   : constant Raw := Add (Prev, F6);
            Total   : constant Raw := Prev + F6;
            pragma
              Unreferenced
                (Inputs, Consts, K1, W1, K2, K3, W3, K4, W4, K5, W5, K6, W6, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_3;

   procedure Lemma_Stage_4 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Jerk_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 4);
      end if;
   end Lemma_Stage_4;

   function Model_5 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X) / 2.0,
     Post => Model_5'Result and then 0.0 - I = Formulas.Jerk_Increment (Ex, 5, X);

   procedure Lemma_Stage_5 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := X * X;
            M1      : constant Real := X * X;
            K1      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W1      : constant Raw := Sqr (DT);
            F1      : constant Raw := DT**2;
            X2      : constant Real := C * X1;
            M2      : constant Real := AC * M1;
            K2      : constant Boolean :=
              Step_Product
                (C,
                 X1,
                 Cm,
                 F1,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_2,
                 A_M993,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 2.0;
            M3      : constant Real := M2 / 2.0;
            K3      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X2, F2, M2, U_2, A_M993, 1.0, CP2, Cap_288, U_3, A_M991, N_1_2);
            W3      : constant Raw := Quo (F2, 2.0);
            F3      : constant Raw := F2 / 2.0;
            Formula : constant Boolean := Model_5 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean :=
              Step_Jerk_Subtract (T1, T2, T3, T4, Cm, DT, T3, Prev, F3, 5, X3, M3, U_3, A_M991, N_1_2);
            Whole   : constant Raw := Sub (Prev, F3);
            Total   : constant Raw := Prev - F3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_5;

   function Model_6 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1,
     Post => Model_6'Result and then 0.0 - I = Formulas.Jerk_Increment (Ex, 6, X);

   procedure Lemma_Stage_6 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := X1 * A1;
            M2      : constant Real := M1 * A1;
            K2      : constant Boolean :=
              Step_Product
                (X1,
                 A1,
                 F1,
                 T1,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (F1, T1);
            F2      : constant Raw := F1 * T1;
            Formula : constant Boolean := Model_6 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X2);
            Tracked : constant Boolean :=
              Step_Jerk_Subtract (T1, T2, T3, T4, Cm, DT, T1, Prev, F2, 6, X2, M2, U_2, A_M969, 1.0);
            Whole   : constant Raw := Sub (Prev, F2);
            Total   : constant Raw := Prev - F2;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_6;

   function Model_7 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (X - 2.0 * A1) / 2.0,
     Post => Model_7'Result and then I = Formulas.Jerk_Increment (Ex, 7, X);

   procedure Lemma_Stage_7 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := 2.0 * A1;
            M2      : constant Real := 2.0 * A1;
            K2      : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2      : constant Raw := Scl (2.0, T1);
            F2      : constant Raw := 2.0 * T1;
            X3      : constant Real := X - X2;
            M3      : constant Real := X + M2;
            K3      : constant Boolean :=
              Step_Difference (X, X2, DT, F2, X, 0.0, 0.0, 1.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W3      : constant Raw := Sub (DT, F2);
            F3      : constant Raw := DT - F2;
            X4      : constant Real := X1 * X3;
            M4      : constant Real := M1 * M3;
            K4      : constant Boolean :=
              Step_Product
                (X1,
                 X3,
                 F1,
                 F3,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M3,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M887,
                 3.0,
                 CP2,
                 Cap_288);
            W4      : constant Raw := Mul (F1, F3);
            F4      : constant Raw := F1 * F3;
            X5      : constant Real := X4 / 2.0;
            M5      : constant Real := M4 / 2.0;
            K5      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X4, F4, M4, U_4, A_M887, 3.0, CP2, Cap_288, U_5, A_M885, N_3_2);
            W5      : constant Raw := Quo (F4, 2.0);
            F5      : constant Raw := F4 / 2.0;
            Formula : constant Boolean := Model_7 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X5);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F5, 7, X5, M5, U_5, A_M885, N_3_2);
            Whole   : constant Raw := Add (Prev, F5);
            Total   : constant Raw := Prev + F5;
            pragma
              Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_7;

   procedure Lemma_Stage_8 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Jerk_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 8);
      end if;
   end Lemma_Stage_8;

   function Model_9 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X) / 2.0,
     Post => Model_9'Result and then 0.0 - I = Formulas.Jerk_Increment (Ex, 9, X);

   procedure Lemma_Stage_9 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := X * X;
            M1      : constant Real := X * X;
            K1      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W1      : constant Raw := Sqr (DT);
            F1      : constant Raw := DT**2;
            X2      : constant Real := C * X1;
            M2      : constant Real := AC * M1;
            K2      : constant Boolean :=
              Step_Product
                (C,
                 X1,
                 Cm,
                 F1,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_2,
                 A_M993,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 2.0;
            M3      : constant Real := M2 / 2.0;
            K3      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X2, F2, M2, U_2, A_M993, 1.0, CP2, Cap_288, U_3, A_M991, N_1_2);
            W3      : constant Raw := Quo (F2, 2.0);
            F3      : constant Raw := F2 / 2.0;
            Formula : constant Boolean := Model_9 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean :=
              Step_Jerk_Subtract (T1, T2, T3, T4, Cm, DT, T4, Prev, F3, 9, X3, M3, U_3, A_M991, N_1_2);
            Whole   : constant Raw := Sub (Prev, F3);
            Total   : constant Raw := Prev - F3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_9;

   function Model_10 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1,
     Post => Model_10'Result and then 0.0 - I = Formulas.Jerk_Increment (Ex, 10, X);

   procedure Lemma_Stage_10 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := X1 * A1;
            M2      : constant Real := M1 * A1;
            K2      : constant Boolean :=
              Step_Product
                (X1,
                 A1,
                 F1,
                 T1,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (F1, T1);
            F2      : constant Raw := F1 * T1;
            Formula : constant Boolean := Model_10 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X2);
            Tracked : constant Boolean :=
              Step_Jerk_Subtract (T1, T2, T3, T4, Cm, DT, T1, Prev, F2, 10, X2, M2, U_2, A_M969, 1.0);
            Whole   : constant Raw := Sub (Prev, F2);
            Total   : constant Raw := Prev - F2;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_10;

   function Model_11 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (X - 2.0 * A1) / 2.0,
     Post => Model_11'Result and then I = Formulas.Jerk_Increment (Ex, 11, X);

   procedure Lemma_Stage_11 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := 2.0 * A1;
            M2      : constant Real := 2.0 * A1;
            K2      : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W2      : constant Raw := Scl (2.0, T1);
            F2      : constant Raw := 2.0 * T1;
            X3      : constant Real := X - X2;
            M3      : constant Real := X + M2;
            K3      : constant Boolean :=
              Step_Difference (X, X2, DT, F2, X, 0.0, 0.0, 1.0, M2, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W3      : constant Raw := Sub (DT, F2);
            F3      : constant Raw := DT - F2;
            X4      : constant Real := X1 * X3;
            M4      : constant Real := M1 * M3;
            K4      : constant Boolean :=
              Step_Product
                (X1,
                 X3,
                 F1,
                 F3,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M3,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M887,
                 3.0,
                 CP2,
                 Cap_288);
            W4      : constant Raw := Mul (F1, F3);
            F4      : constant Raw := F1 * F3;
            X5      : constant Real := X4 / 2.0;
            M5      : constant Real := M4 / 2.0;
            K5      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X4, F4, M4, U_4, A_M887, 3.0, CP2, Cap_288, U_5, A_M885, N_3_2);
            W5      : constant Raw := Quo (F4, 2.0);
            F5      : constant Raw := F4 / 2.0;
            Formula : constant Boolean := Model_11 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X5);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F5, 11, X5, M5, U_5, A_M885, N_3_2);
            Whole   : constant Raw := Add (Prev, F5);
            Total   : constant Raw := Prev + F5;
            pragma
              Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_11;

   procedure Lemma_Stage_12 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Jerk_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 12);
      end if;
   end Lemma_Stage_12;

   function Model_13 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X) / 2.0,
     Post => Model_13'Result and then I = Formulas.Jerk_Increment (Ex, 13, X);

   procedure Lemma_Stage_13 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := X * X;
            M1      : constant Real := X * X;
            K1      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W1      : constant Raw := Sqr (DT);
            F1      : constant Raw := DT**2;
            X2      : constant Real := C * X1;
            M2      : constant Real := AC * M1;
            K2      : constant Boolean :=
              Step_Product
                (C,
                 X1,
                 Cm,
                 F1,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_2,
                 A_M993,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 2.0;
            M3      : constant Real := M2 / 2.0;
            K3      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X2, F2, M2, U_2, A_M993, 1.0, CP2, Cap_288, U_3, A_M991, N_1_2);
            W3      : constant Raw := Quo (F2, 2.0);
            F3      : constant Raw := F2 / 2.0;
            Formula : constant Boolean := Model_13 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T3, Prev, F3, 13, X3, M3, U_3, A_M991, N_1_2);
            Whole   : constant Raw := Add (Prev, F3);
            Total   : constant Raw := Prev + F3;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_13;

   function Model_14 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1,
     Post => Model_14'Result and then I = Formulas.Jerk_Increment (Ex, 14, X);

   procedure Lemma_Stage_14 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := X1 * A1;
            M2      : constant Real := M1 * A1;
            K2      : constant Boolean :=
              Step_Product
                (X1,
                 A1,
                 F1,
                 T1,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288);
            W2      : constant Raw := Mul (F1, T1);
            F2      : constant Raw := F1 * T1;
            Formula : constant Boolean := Model_14 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X2);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F2, 14, X2, M2, U_2, A_M969, 1.0);
            Whole   : constant Raw := Add (Prev, F2);
            Total   : constant Raw := Prev + F2;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_14;

   function Model_15 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (0.0 - X + 2.0 * A1) / 2.0,
     Post => Model_15'Result and then I = Formulas.Jerk_Increment (Ex, 15, X);

   procedure Lemma_Stage_15 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            X1      : constant Real := C * X;
            M1      : constant Real := AC * X;
            K1      : constant Boolean :=
              Step_Product
                (C,
                 X,
                 Cm,
                 DT,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184);
            W1      : constant Raw := Mul (Cm, DT);
            F1      : constant Raw := Cm * DT;
            X2      : constant Real := 0.0 - X;
            M2      : constant Real := X;
            K2      : constant Boolean := Step_Negation (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104);
            F2      : constant Raw := -DT;
            X3      : constant Real := 2.0 * A1;
            M3      : constant Real := 2.0 * A1;
            K3      : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Scl (2.0, T1);
            F3      : constant Raw := 2.0 * T1;
            X4      : constant Real := X2 + X3;
            M4      : constant Real := M2 + M3;
            K4      : constant Boolean :=
              Step_Sum (X2, X3, F2, F3, M2, 0.0, 0.0, 1.0, M3, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W4      : constant Raw := Add (F2, F3);
            F4      : constant Raw := F2 + F3;
            X5      : constant Real := X1 * X4;
            M5      : constant Real := M1 * M4;
            K5      : constant Boolean :=
              Step_Product
                (X1,
                 X4,
                 F1,
                 F4,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M4,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M887,
                 3.0,
                 CP2,
                 Cap_288);
            W5      : constant Raw := Mul (F1, F4);
            F5      : constant Raw := F1 * F4;
            X6      : constant Real := X5 / 2.0;
            M6      : constant Real := M5 / 2.0;
            K6      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X5, F5, M5, U_4, A_M887, 3.0, CP2, Cap_288, U_5, A_M885, N_3_2);
            W6      : constant Raw := Quo (F5, 2.0);
            F6      : constant Raw := F5 / 2.0;
            Formula : constant Boolean := Model_15 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X6);
            Tracked : constant Boolean :=
              Step_Jerk_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F6, 15, X6, M6, U_5, A_M885, N_3_2);
            Whole   : constant Raw := Add (Prev, F6);
            Total   : constant Raw := Prev + F6;
            pragma
              Unreferenced
                (Inputs, Consts, K1, W1, K2, K3, W3, K4, W4, K5, W5, K6, W6, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_15;
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Jerk_Stages;
