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

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding.Acceleration_Stages
  with SPARK_Mode => On
is

   U_1     : constant := 1.0 * Step;
   U_2     : constant := 2.0 * Step;
   U_3     : constant := 3.0 * Step;
   U_4     : constant := 4.0 * Step;
   U_5     : constant := 5.0 * Step;
   U_6     : constant := 6.0 * Step;
   U_7     : constant := 7.0 * Step;
   U_8     : constant := 8.0 * Step;
   A_M1075 : constant := 2.0**(-1075);
   A_M1073 : constant := 2.0**(-1073);
   A_M1072 : constant := 2.0**(-1072);
   A_M969  : constant := 2.0**(-969);
   A_M967  : constant := 2.0**(-967);
   A_M966  : constant := 2.0**(-966);
   A_M965  : constant := 2.0**(-965);
   A_M964  : constant := 2.0**(-964);
   A_M887  : constant := 2.0**(-887);
   A_M885  : constant := 2.0**(-885);
   A_M785  : constant := 2.0**(-785);
   A_M783  : constant := 2.0**(-783);
   A_M782  : constant := 2.0**(-782);
   A_M780  : constant := 2.0**(-780);
   A_M779  : constant := 2.0**(-779);
   A_M778  : constant := 2.0**(-778);
   A_M777  : constant := 2.0**(-777);
   A_M776  : constant := 2.0**(-776);
   N_1_6   : constant := 1.0 / 6.0;
   N_7_6   : constant := 7.0 / 6.0;
   N_13_6  : constant := 13.0 / 6.0;
   Cap_80  : constant := 2.0**80;
   Cap_104 : constant := 2.0**104;
   Cap_184 : constant := 2.0**184;
   Cap_208 : constant := 2.0**208;
   Cap_288 : constant := 2.0**288;
   Cap_312 : constant := 2.0**312;
   Cap_392 : constant := 2.0**392;

   function Model_1 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X * X) / 6.0,
     Post => Model_1'Result and then I = Formulas.Accel_Increment (Ex, 1, X);

   procedure Lemma_Stage_1 (T1, T2, T3, T4, Cm, DT : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP3     : constant Real := AC * (P * P * P);
            X1      : constant Real := X * X * X;
            M1      : constant Real := X * X * X;
            K1      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W1      : constant Raw := Cub (DT);
            F1      : constant Raw := DT**3;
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
                 U_2,
                 A_M969,
                 1.0,
                 P3,
                 Cap_312,
                 U_3,
                 A_M887,
                 1.0,
                 CP3,
                 Cap_392);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 6.0;
            M3      : constant Real := M2 / 6.0;
            K3      : constant Boolean :=
              Step_Quotient (6.0, 6.0, X2, F2, M2, U_3, A_M887, 1.0, CP3, Cap_392, U_4, A_M885, N_1_6);
            W3      : constant Raw := Quo (F2, 6.0);
            F3      : constant Raw := F2 / 6.0;
            Formula : constant Boolean := Model_1 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean :=
              Step_Acceleration_First (T1, T2, T3, T4, Cm, DT, F3, X3, M3, U_4, A_M885, N_1_6);
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, Formula, Tracked);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_1;

   function Model_2 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1 * (X + A1) / 2.0,
     Post => Model_2'Result and then I = Formulas.Accel_Increment (Ex, 2, X);

   procedure Lemma_Stage_2 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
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
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := X + A1;
            M3      : constant Real := X + A1;
            K3      : constant Boolean :=
              Step_Sum (X, A1, DT, T1, X, 0.0, 0.0, 1.0, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Add (DT, T1);
            F3      : constant Raw := DT + T1;
            X4      : constant Real := X2 * X3;
            M4      : constant Real := M2 * M3;
            K4      : constant Boolean :=
              Step_Product
                (X2,
                 X3,
                 F2,
                 F3,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M3,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M785,
                 2.0,
                 CP3,
                 Cap_392);
            W4      : constant Raw := Mul (F2, F3);
            F4      : constant Raw := F2 * F3;
            X5      : constant Real := X4 / 2.0;
            M5      : constant Real := M4 / 2.0;
            K5      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X4, F4, M4, U_4, A_M785, 2.0, CP3, Cap_392, U_5, A_M783, 1.0);
            W5      : constant Raw := Quo (F4, 2.0);
            F5      : constant Raw := F4 / 2.0;
            Formula : constant Boolean := Model_2 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X5);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F5, 2, X5, M5, U_5, A_M783, 1.0);
            Whole   : constant Raw := Add (Prev, F5);
            Total   : constant Raw := Prev + F5;
            pragma
              Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, K5, W5, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_2;

   function Model_3 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then I = C * X * (0.0 - X * X + 3.0 * X * A1 + 3.0 * A1 * (A1 + 2.0 * A2)) / 6.0,
     Post => Model_3'Result and then I = Formulas.Accel_Increment (Ex, 3, X);

   procedure Lemma_Stage_3 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_1, A_M1075, 1.0, P2, Cap_208);
            F3      : constant Raw := -F2;
            X4      : constant Real := 3.0 * X;
            M4      : constant Real := 3.0 * X;
            K4      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W4      : constant Raw := Scl (3.0, DT);
            F4      : constant Raw := 3.0 * DT;
            X5      : constant Real := X4 * A1;
            M5      : constant Real := M4 * A1;
            K5      : constant Boolean :=
              Step_Product
                (X4,
                 A1,
                 F4,
                 T1,
                 M4,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 3.0,
                 P2,
                 Cap_208);
            W5      : constant Raw := Mul (F4, T1);
            F5      : constant Raw := F4 * T1;
            X6      : constant Real := X3 + X5;
            M6      : constant Real := M3 + M5;
            K6      : constant Boolean :=
              Step_Sum (X3, X5, F3, F5, M3, U_1, A_M1075, 1.0, M5, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 4.0);
            W6      : constant Raw := Add (F3, F5);
            F6      : constant Raw := F3 + F5;
            X7      : constant Real := 3.0 * A1;
            M7      : constant Real := 3.0 * A1;
            K7      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W7      : constant Raw := Scl (3.0, T1);
            F7      : constant Raw := 3.0 * T1;
            X8      : constant Real := 2.0 * A2;
            M8      : constant Real := 2.0 * A2;
            K8      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W8      : constant Raw := Scl (2.0, T2);
            F8      : constant Raw := 2.0 * T2;
            X9      : constant Real := A1 + X8;
            M9      : constant Real := A1 + M8;
            K9      : constant Boolean :=
              Step_Sum (A1, X8, T1, F8, A1, 0.0, 0.0, 1.0, M8, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W9      : constant Raw := Add (T1, F8);
            F9      : constant Raw := T1 + F8;
            X10     : constant Real := X7 * X9;
            M10     : constant Real := M7 * M9;
            K10     : constant Boolean :=
              Step_Product
                (X7,
                 X9,
                 F7,
                 F9,
                 M7,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 M9,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M966,
                 9.0,
                 P2,
                 Cap_208);
            W10     : constant Raw := Mul (F7, F9);
            F10     : constant Raw := F7 * F9;
            X11     : constant Real := X6 + X10;
            M11     : constant Real := M6 + M10;
            K11     : constant Boolean :=
              Step_Sum (X6, X10, F6, F10, M6, U_3, A_M967, 4.0, M10, U_4, A_M966, 9.0, P2, Cap_208, U_5, A_M964, 13.0);
            W11     : constant Raw := Add (F6, F10);
            F11     : constant Raw := F6 + F10;
            X12     : constant Real := X1 * X11;
            M12     : constant Real := M1 * M11;
            K12     : constant Boolean :=
              Step_Product
                (X1,
                 X11,
                 F1,
                 F11,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M11,
                 U_5,
                 A_M964,
                 13.0,
                 P2,
                 Cap_208,
                 U_7,
                 A_M778,
                 13.0,
                 CP3,
                 Cap_392);
            W12     : constant Raw := Mul (F1, F11);
            F12     : constant Raw := F1 * F11;
            X13     : constant Real := X12 / 6.0;
            M13     : constant Real := M12 / 6.0;
            K13     : constant Boolean :=
              Step_Quotient (6.0, 6.0, X12, F12, M12, U_7, A_M778, 13.0, CP3, Cap_392, U_8, A_M776, N_13_6);
            W13     : constant Raw := Quo (F12, 6.0);
            F13     : constant Raw := F12 / 6.0;
            Formula : constant Boolean := Model_3 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X13);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F13, 3, X13, M13, U_8, A_M776, N_13_6);
            Whole   : constant Raw := Add (Prev, F13);
            Total   : constant Raw := Prev + F13;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 K9,
                 W9,
                 K10,
                 W10,
                 K11,
                 W11,
                 K12,
                 W12,
                 K13,
                 W13,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_3;

   function Model_4 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then Ex.T2 = A2 and then I = C * X * A1 * (A1 + A2),
     Post => Model_4'Result and then I = Formulas.Accel_Increment (Ex, 4, X);

   procedure Lemma_Stage_4 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := A1 + A2;
            M3      : constant Real := A1 + A2;
            K3      : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Add (T1, T2);
            F3      : constant Raw := T1 + T2;
            X4      : constant Real := X2 * X3;
            M4      : constant Real := M2 * M3;
            K4      : constant Boolean :=
              Step_Product
                (X2,
                 X3,
                 F2,
                 F3,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M3,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M785,
                 2.0,
                 CP3,
                 Cap_392);
            W4      : constant Raw := Mul (F2, F3);
            F4      : constant Raw := F2 * F3;
            Formula : constant Boolean := Model_4 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X4);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F4, 4, X4, M4, U_4, A_M785, 2.0);
            Whole   : constant Raw := Add (Prev, F4);
            Total   : constant Raw := Prev + F4;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, K3, W3, K4, W4, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_4;

   function Model_5 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then I = C * X * (0.0 - X * X + 6.0 * A1 * (A1 + A2)) / 6.0,
     Post => Model_5'Result and then I = Formulas.Accel_Increment (Ex, 5, X);

   procedure Lemma_Stage_5 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_1, A_M1075, 1.0, P2, Cap_208);
            F3      : constant Raw := -F2;
            X4      : constant Real := 6.0 * A1;
            M4      : constant Real := 6.0 * A1;
            K4      : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W4      : constant Raw := Scl (6.0, T1);
            F4      : constant Raw := 6.0 * T1;
            X5      : constant Real := A1 + A2;
            M5      : constant Real := A1 + A2;
            K5      : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W5      : constant Raw := Add (T1, T2);
            F5      : constant Raw := T1 + T2;
            X6      : constant Real := X4 * X5;
            M6      : constant Real := M4 * M5;
            K6      : constant Boolean :=
              Step_Product
                (X4,
                 X5,
                 F4,
                 F5,
                 M4,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 M5,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M966,
                 12.0,
                 P2,
                 Cap_208);
            W6      : constant Raw := Mul (F4, F5);
            F6      : constant Raw := F4 * F5;
            X7      : constant Real := X3 + X6;
            M7      : constant Real := M3 + M6;
            K7      : constant Boolean :=
              Step_Sum (X3, X6, F3, F6, M3, U_1, A_M1075, 1.0, M6, U_3, A_M966, 12.0, P2, Cap_208, U_4, A_M964, 13.0);
            W7      : constant Raw := Add (F3, F6);
            F7      : constant Raw := F3 + F6;
            X8      : constant Real := X1 * X7;
            M8      : constant Real := M1 * M7;
            K8      : constant Boolean :=
              Step_Product
                (X1,
                 X7,
                 F1,
                 F7,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M7,
                 U_4,
                 A_M964,
                 13.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M778,
                 13.0,
                 CP3,
                 Cap_392);
            W8      : constant Raw := Mul (F1, F7);
            F8      : constant Raw := F1 * F7;
            X9      : constant Real := X8 / 6.0;
            M9      : constant Real := M8 / 6.0;
            K9      : constant Boolean :=
              Step_Quotient (6.0, 6.0, X8, F8, M8, U_6, A_M778, 13.0, CP3, Cap_392, U_7, A_M776, N_13_6);
            W9      : constant Raw := Quo (F8, 6.0);
            F9      : constant Raw := F8 / 6.0;
            Formula : constant Boolean := Model_5 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X9);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T3, Prev, F9, 5, X9, M9, U_7, A_M776, N_13_6);
            Whole   : constant Raw := Add (Prev, F9);
            Total   : constant Raw := Prev + F9;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 K9,
                 W9,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_5;

   function Model_6 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C and then Ex.T1 = A1 and then Ex.T2 = A2 and then I = C * X * A1 * (0.0 - X + A1 + 2.0 * A2) / 2.0,
     Post => Model_6'Result and then I = Formulas.Accel_Increment (Ex, 6, X);

   procedure Lemma_Stage_6 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := 0.0 - X;
            M3      : constant Real := X;
            K3      : constant Boolean := Step_Negation (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104);
            F3      : constant Raw := -DT;
            X4      : constant Real := X3 + A1;
            M4      : constant Real := M3 + A1;
            K4      : constant Boolean :=
              Step_Sum (X3, A1, F3, T1, M3, 0.0, 0.0, 1.0, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4      : constant Raw := Add (F3, T1);
            F4      : constant Raw := F3 + T1;
            X5      : constant Real := 2.0 * A2;
            M5      : constant Real := 2.0 * A2;
            K5      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W5      : constant Raw := Scl (2.0, T2);
            F5      : constant Raw := 2.0 * T2;
            X6      : constant Real := X4 + X5;
            M6      : constant Real := M4 + M5;
            K6      : constant Boolean :=
              Step_Sum (X4, X5, F4, F5, M4, U_1, A_M1075, 2.0, M5, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 4.0);
            W6      : constant Raw := Add (F4, F5);
            F6      : constant Raw := F4 + F5;
            X7      : constant Real := X2 * X6;
            M7      : constant Real := M2 * M6;
            K7      : constant Boolean :=
              Step_Product
                (X2,
                 X6,
                 F2,
                 F6,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M6,
                 U_2,
                 A_M1072,
                 4.0,
                 P,
                 Cap_104,
                 U_5,
                 A_M782,
                 4.0,
                 CP3,
                 Cap_392);
            W7      : constant Raw := Mul (F2, F6);
            F7      : constant Raw := F2 * F6;
            X8      : constant Real := X7 / 2.0;
            M8      : constant Real := M7 / 2.0;
            K8      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X7, F7, M7, U_5, A_M782, 4.0, CP3, Cap_392, U_6, A_M780, 2.0);
            W8      : constant Raw := Quo (F7, 2.0);
            F8      : constant Raw := F7 / 2.0;
            Formula : constant Boolean := Model_6 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X8);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F8, 6, X8, M8, U_6, A_M780, 2.0);
            Whole   : constant Raw := Add (Prev, F8);
            Total   : constant Raw := Prev + F8;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_6;

   function Model_7 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (X * X - 3.0 * X * A1 + 3.0 * (A1 * A1)) / 6.0,
     Post => Model_7'Result and then I = Formulas.Accel_Increment (Ex, 7, X);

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
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 3.0 * X;
            M3      : constant Real := 3.0 * X;
            K3      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W3      : constant Raw := Scl (3.0, DT);
            F3      : constant Raw := 3.0 * DT;
            X4      : constant Real := X3 * A1;
            M4      : constant Real := M3 * A1;
            K4      : constant Boolean :=
              Step_Product
                (X3,
                 A1,
                 F3,
                 T1,
                 M3,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 3.0,
                 P2,
                 Cap_208);
            W4      : constant Raw := Mul (F3, T1);
            F4      : constant Raw := F3 * T1;
            X5      : constant Real := X2 - X4;
            M5      : constant Real := M2 + M4;
            K5      : constant Boolean :=
              Step_Difference
                (X2, X4, F2, F4, M2, U_1, A_M1075, 1.0, M4, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 4.0);
            W5      : constant Raw := Sub (F2, F4);
            F5      : constant Raw := F2 - F4;
            X6      : constant Real := A1 * A1;
            M6      : constant Real := A1 * A1;
            K6      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W6      : constant Raw := Sqr (T1);
            F6      : constant Raw := T1**2;
            X7      : constant Real := 3.0 * X6;
            M7      : constant Real := 3.0 * M6;
            K7      : constant Boolean :=
              Step_Scale (3.0, 3.0, X6, F6, M6, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 3.0);
            W7      : constant Raw := Scl (3.0, F6);
            F7      : constant Raw := 3.0 * F6;
            X8      : constant Real := X5 + X7;
            M8      : constant Real := M5 + M7;
            K8      : constant Boolean :=
              Step_Sum (X5, X7, F5, F7, M5, U_3, A_M967, 4.0, M7, U_2, A_M1072, 3.0, P2, Cap_208, U_4, A_M965, 7.0);
            W8      : constant Raw := Add (F5, F7);
            F8      : constant Raw := F5 + F7;
            X9      : constant Real := X1 * X8;
            M9      : constant Real := M1 * M8;
            K9      : constant Boolean :=
              Step_Product
                (X1,
                 X8,
                 F1,
                 F8,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M8,
                 U_4,
                 A_M965,
                 7.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M779,
                 7.0,
                 CP3,
                 Cap_392);
            W9      : constant Raw := Mul (F1, F8);
            F9      : constant Raw := F1 * F8;
            X10     : constant Real := X9 / 6.0;
            M10     : constant Real := M9 / 6.0;
            K10     : constant Boolean :=
              Step_Quotient (6.0, 6.0, X9, F9, M9, U_6, A_M779, 7.0, CP3, Cap_392, U_7, A_M777, N_7_6);
            W10     : constant Raw := Quo (F9, 6.0);
            F10     : constant Raw := F9 / 6.0;
            Formula : constant Boolean := Model_7 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X10);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F10, 7, X10, M10, U_7, A_M777, N_7_6);
            Whole   : constant Raw := Add (Prev, F10);
            Total   : constant Raw := Prev + F10;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 W3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 K9,
                 W9,
                 K10,
                 W10,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_7;

   procedure Lemma_Stage_8 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Acceleration_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 8);
      end if;
   end Lemma_Stage_8;

   function Model_9 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * (X * X * X) / 6.0,
     Post => Model_9'Result and then 0.0 - I = Formulas.Accel_Increment (Ex, 9, X);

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
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP3     : constant Real := AC * (P * P * P);
            X1      : constant Real := X * X * X;
            M1      : constant Real := X * X * X;
            K1      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W1      : constant Raw := Cub (DT);
            F1      : constant Raw := DT**3;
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
                 U_2,
                 A_M969,
                 1.0,
                 P3,
                 Cap_312,
                 U_3,
                 A_M887,
                 1.0,
                 CP3,
                 Cap_392);
            W2      : constant Raw := Mul (Cm, F1);
            F2      : constant Raw := Cm * F1;
            X3      : constant Real := X2 / 6.0;
            M3      : constant Real := M2 / 6.0;
            K3      : constant Boolean :=
              Step_Quotient (6.0, 6.0, X2, F2, M2, U_3, A_M887, 1.0, CP3, Cap_392, U_4, A_M885, N_1_6);
            W3      : constant Raw := Quo (F2, 6.0);
            F3      : constant Raw := F2 / 6.0;
            Formula : constant Boolean := Model_9 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X3);
            Tracked : constant Boolean :=
              Step_Acceleration_Subtract (T1, T2, T3, T4, Cm, DT, T4, Prev, F3, 9, X3, M3, U_4, A_M885, N_1_6);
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
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1 * (0.0 - X - A1) / 2.0,
     Post => Model_10'Result and then I = Formulas.Accel_Increment (Ex, 10, X);

   procedure Lemma_Stage_10 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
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
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := 0.0 - X;
            M3      : constant Real := X;
            K3      : constant Boolean := Step_Negation (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104);
            F3      : constant Raw := -DT;
            X4      : constant Real := X3 - A1;
            M4      : constant Real := M3 + A1;
            K4      : constant Boolean :=
              Step_Difference (X3, A1, F3, T1, M3, 0.0, 0.0, 1.0, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4      : constant Raw := Sub (F3, T1);
            F4      : constant Raw := F3 - T1;
            X5      : constant Real := X2 * X4;
            M5      : constant Real := M2 * M4;
            K5      : constant Boolean :=
              Step_Product
                (X2,
                 X4,
                 F2,
                 F4,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M4,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M785,
                 2.0,
                 CP3,
                 Cap_392);
            W5      : constant Raw := Mul (F2, F4);
            F5      : constant Raw := F2 * F4;
            X6      : constant Real := X5 / 2.0;
            M6      : constant Real := M5 / 2.0;
            K6      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X5, F5, M5, U_4, A_M785, 2.0, CP3, Cap_392, U_5, A_M783, 1.0);
            W6      : constant Raw := Quo (F5, 2.0);
            F6      : constant Raw := F5 / 2.0;
            Formula : constant Boolean := Model_10 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X6);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F6, 10, X6, M6, U_5, A_M783, 1.0);
            Whole   : constant Raw := Add (Prev, F6);
            Total   : constant Raw := Prev + F6;
            pragma
              Unreferenced
                (Inputs, Consts, K1, W1, K2, W2, K3, K4, W4, K5, W5, K6, W6, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_10;

   function Model_11 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then I = C * X * (X * X - 3.0 * X * A1 - 3.0 * A1 * (A1 + 2.0 * A2)) / 6.0,
     Post => Model_11'Result and then I = Formulas.Accel_Increment (Ex, 11, X);

   procedure Lemma_Stage_11 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 3.0 * X;
            M3      : constant Real := 3.0 * X;
            K3      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W3      : constant Raw := Scl (3.0, DT);
            F3      : constant Raw := 3.0 * DT;
            X4      : constant Real := X3 * A1;
            M4      : constant Real := M3 * A1;
            K4      : constant Boolean :=
              Step_Product
                (X3,
                 A1,
                 F3,
                 T1,
                 M3,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 3.0,
                 P2,
                 Cap_208);
            W4      : constant Raw := Mul (F3, T1);
            F4      : constant Raw := F3 * T1;
            X5      : constant Real := X2 - X4;
            M5      : constant Real := M2 + M4;
            K5      : constant Boolean :=
              Step_Difference
                (X2, X4, F2, F4, M2, U_1, A_M1075, 1.0, M4, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 4.0);
            W5      : constant Raw := Sub (F2, F4);
            F5      : constant Raw := F2 - F4;
            X6      : constant Real := 3.0 * A1;
            M6      : constant Real := 3.0 * A1;
            K6      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W6      : constant Raw := Scl (3.0, T1);
            F6      : constant Raw := 3.0 * T1;
            X7      : constant Real := 2.0 * A2;
            M7      : constant Real := 2.0 * A2;
            K7      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W7      : constant Raw := Scl (2.0, T2);
            F7      : constant Raw := 2.0 * T2;
            X8      : constant Real := A1 + X7;
            M8      : constant Real := A1 + M7;
            K8      : constant Boolean :=
              Step_Sum (A1, X7, T1, F7, A1, 0.0, 0.0, 1.0, M7, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W8      : constant Raw := Add (T1, F7);
            F8      : constant Raw := T1 + F7;
            X9      : constant Real := X6 * X8;
            M9      : constant Real := M6 * M8;
            K9      : constant Boolean :=
              Step_Product
                (X6,
                 X8,
                 F6,
                 F8,
                 M6,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 M8,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M966,
                 9.0,
                 P2,
                 Cap_208);
            W9      : constant Raw := Mul (F6, F8);
            F9      : constant Raw := F6 * F8;
            X10     : constant Real := X5 - X9;
            M10     : constant Real := M5 + M9;
            K10     : constant Boolean :=
              Step_Difference
                (X5, X9, F5, F9, M5, U_3, A_M967, 4.0, M9, U_4, A_M966, 9.0, P2, Cap_208, U_5, A_M964, 13.0);
            W10     : constant Raw := Sub (F5, F9);
            F10     : constant Raw := F5 - F9;
            X11     : constant Real := X1 * X10;
            M11     : constant Real := M1 * M10;
            K11     : constant Boolean :=
              Step_Product
                (X1,
                 X10,
                 F1,
                 F10,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M10,
                 U_5,
                 A_M964,
                 13.0,
                 P2,
                 Cap_208,
                 U_7,
                 A_M778,
                 13.0,
                 CP3,
                 Cap_392);
            W11     : constant Raw := Mul (F1, F10);
            F11     : constant Raw := F1 * F10;
            X12     : constant Real := X11 / 6.0;
            M12     : constant Real := M11 / 6.0;
            K12     : constant Boolean :=
              Step_Quotient (6.0, 6.0, X11, F11, M11, U_7, A_M778, 13.0, CP3, Cap_392, U_8, A_M776, N_13_6);
            W12     : constant Raw := Quo (F11, 6.0);
            F12     : constant Raw := F11 / 6.0;
            Formula : constant Boolean := Model_11 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X12);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F12, 11, X12, M12, U_8, A_M776, N_13_6);
            Whole   : constant Raw := Add (Prev, F12);
            Total   : constant Raw := Prev + F12;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 W3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 K9,
                 W9,
                 K10,
                 W10,
                 K11,
                 W11,
                 K12,
                 W12,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_11;

   function Model_12 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then Ex.T2 = A2 and then I = C * X * A1 * (A1 + A2),
     Post => Model_12'Result and then 0.0 - I = Formulas.Accel_Increment (Ex, 12, X);

   procedure Lemma_Stage_12 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := A1 + A2;
            M3      : constant Real := A1 + A2;
            K3      : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Add (T1, T2);
            F3      : constant Raw := T1 + T2;
            X4      : constant Real := X2 * X3;
            M4      : constant Real := M2 * M3;
            K4      : constant Boolean :=
              Step_Product
                (X2,
                 X3,
                 F2,
                 F3,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M3,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M785,
                 2.0,
                 CP3,
                 Cap_392);
            W4      : constant Raw := Mul (F2, F3);
            F4      : constant Raw := F2 * F3;
            Formula : constant Boolean := Model_12 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X4);
            Tracked : constant Boolean :=
              Step_Acceleration_Subtract (T1, T2, T3, T4, Cm, DT, T1, Prev, F4, 12, X4, M4, U_4, A_M785, 2.0);
            Whole   : constant Raw := Sub (Prev, F4);
            Total   : constant Raw := Prev - F4;
            pragma Unreferenced (Inputs, K1, W1, K2, W2, K3, W3, K4, W4, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_12;

   function Model_13 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C and then Ex.T1 = A1 and then Ex.T2 = A2 and then I = C * X * (X * X - 6.0 * A1 * (A1 + A2)) / 6.0,
     Post => Model_13'Result and then I = Formulas.Accel_Increment (Ex, 13, X);

   procedure Lemma_Stage_13 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 6.0 * A1;
            M3      : constant Real := 6.0 * A1;
            K3      : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W3      : constant Raw := Scl (6.0, T1);
            F3      : constant Raw := 6.0 * T1;
            X4      : constant Real := A1 + A2;
            M4      : constant Real := A1 + A2;
            K4      : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4      : constant Raw := Add (T1, T2);
            F4      : constant Raw := T1 + T2;
            X5      : constant Real := X3 * X4;
            M5      : constant Real := M3 * M4;
            K5      : constant Boolean :=
              Step_Product
                (X3,
                 X4,
                 F3,
                 F4,
                 M3,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 M4,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M966,
                 12.0,
                 P2,
                 Cap_208);
            W5      : constant Raw := Mul (F3, F4);
            F5      : constant Raw := F3 * F4;
            X6      : constant Real := X2 - X5;
            M6      : constant Real := M2 + M5;
            K6      : constant Boolean :=
              Step_Difference
                (X2, X5, F2, F5, M2, U_1, A_M1075, 1.0, M5, U_3, A_M966, 12.0, P2, Cap_208, U_4, A_M964, 13.0);
            W6      : constant Raw := Sub (F2, F5);
            F6      : constant Raw := F2 - F5;
            X7      : constant Real := X1 * X6;
            M7      : constant Real := M1 * M6;
            K7      : constant Boolean :=
              Step_Product
                (X1,
                 X6,
                 F1,
                 F6,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M6,
                 U_4,
                 A_M964,
                 13.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M778,
                 13.0,
                 CP3,
                 Cap_392);
            W7      : constant Raw := Mul (F1, F6);
            F7      : constant Raw := F1 * F6;
            X8      : constant Real := X7 / 6.0;
            M8      : constant Real := M7 / 6.0;
            K8      : constant Boolean :=
              Step_Quotient (6.0, 6.0, X7, F7, M7, U_6, A_M778, 13.0, CP3, Cap_392, U_7, A_M776, N_13_6);
            W8      : constant Raw := Quo (F7, 6.0);
            F8      : constant Raw := F7 / 6.0;
            Formula : constant Boolean := Model_13 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X8);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T3, Prev, F8, 13, X8, M8, U_7, A_M776, N_13_6);
            Whole   : constant Raw := Add (Prev, F8);
            Total   : constant Raw := Prev + F8;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 W3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_13;

   function Model_14 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then Ex.T2 = A2 and then I = C * X * A1 * (X - A1 - 2.0 * A2) / 2.0,
     Post => Model_14'Result and then I = Formulas.Accel_Increment (Ex, 14, X);

   procedure Lemma_Stage_14 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP3     : constant Real := AC * (P * P * P);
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
            X3      : constant Real := X - A1;
            M3      : constant Real := X + A1;
            K3      : constant Boolean :=
              Step_Difference (X, A1, DT, T1, X, 0.0, 0.0, 1.0, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W3      : constant Raw := Sub (DT, T1);
            F3      : constant Raw := DT - T1;
            X4      : constant Real := 2.0 * A2;
            M4      : constant Real := 2.0 * A2;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W4      : constant Raw := Scl (2.0, T2);
            F4      : constant Raw := 2.0 * T2;
            X5      : constant Real := X3 - X4;
            M5      : constant Real := M3 + M4;
            K5      : constant Boolean :=
              Step_Difference
                (X3, X4, F3, F4, M3, U_1, A_M1075, 2.0, M4, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1072, 4.0);
            W5      : constant Raw := Sub (F3, F4);
            F5      : constant Raw := F3 - F4;
            X6      : constant Real := X2 * X5;
            M6      : constant Real := M2 * M5;
            K6      : constant Boolean :=
              Step_Product
                (X2,
                 X5,
                 F2,
                 F5,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M5,
                 U_2,
                 A_M1072,
                 4.0,
                 P,
                 Cap_104,
                 U_5,
                 A_M782,
                 4.0,
                 CP3,
                 Cap_392);
            W6      : constant Raw := Mul (F2, F5);
            F6      : constant Raw := F2 * F5;
            X7      : constant Real := X6 / 2.0;
            M7      : constant Real := M6 / 2.0;
            K7      : constant Boolean :=
              Step_Quotient (2.0, 2.0, X6, F6, M6, U_5, A_M782, 4.0, CP3, Cap_392, U_6, A_M780, 2.0);
            W7      : constant Raw := Quo (F6, 2.0);
            F7      : constant Raw := F6 / 2.0;
            Formula : constant Boolean := Model_14 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, A2, X, X7);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T1, Prev, F7, 14, X7, M7, U_6, A_M780, 2.0);
            Whole   : constant Raw := Add (Prev, F7);
            Total   : constant Raw := Prev + F7;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 W3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_14;

   function Model_15 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then Ex.T1 = A1 and then I = C * X * (0.0 - X * X + 3.0 * X * A1 - 3.0 * (A1 * A1)) / 6.0,
     Post => Model_15'Result and then I = Formulas.Accel_Increment (Ex, 15, X);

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
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP3     : constant Real := AC * (P * P * P);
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
            X2      : constant Real := X * X;
            M2      : constant Real := X * X;
            K2      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W2      : constant Raw := Sqr (DT);
            F2      : constant Raw := DT**2;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_1, A_M1075, 1.0, P2, Cap_208);
            F3      : constant Raw := -F2;
            X4      : constant Real := 3.0 * X;
            M4      : constant Real := 3.0 * X;
            K4      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W4      : constant Raw := Scl (3.0, DT);
            F4      : constant Raw := 3.0 * DT;
            X5      : constant Real := X4 * A1;
            M5      : constant Real := M4 * A1;
            K5      : constant Boolean :=
              Step_Product
                (X4,
                 A1,
                 F4,
                 T1,
                 M4,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 3.0,
                 P2,
                 Cap_208);
            W5      : constant Raw := Mul (F4, T1);
            F5      : constant Raw := F4 * T1;
            X6      : constant Real := X3 + X5;
            M6      : constant Real := M3 + M5;
            K6      : constant Boolean :=
              Step_Sum (X3, X5, F3, F5, M3, U_1, A_M1075, 1.0, M5, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 4.0);
            W6      : constant Raw := Add (F3, F5);
            F6      : constant Raw := F3 + F5;
            X7      : constant Real := A1 * A1;
            M7      : constant Real := A1 * A1;
            K7      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W7      : constant Raw := Sqr (T1);
            F7      : constant Raw := T1**2;
            X8      : constant Real := 3.0 * X7;
            M8      : constant Real := 3.0 * M7;
            K8      : constant Boolean :=
              Step_Scale (3.0, 3.0, X7, F7, M7, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 3.0);
            W8      : constant Raw := Scl (3.0, F7);
            F8      : constant Raw := 3.0 * F7;
            X9      : constant Real := X6 - X8;
            M9      : constant Real := M6 + M8;
            K9      : constant Boolean :=
              Step_Difference
                (X6, X8, F6, F8, M6, U_3, A_M967, 4.0, M8, U_2, A_M1072, 3.0, P2, Cap_208, U_4, A_M965, 7.0);
            W9      : constant Raw := Sub (F6, F8);
            F9      : constant Raw := F6 - F8;
            X10     : constant Real := X1 * X9;
            M10     : constant Real := M1 * M9;
            K10     : constant Boolean :=
              Step_Product
                (X1,
                 X9,
                 F1,
                 F9,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M9,
                 U_4,
                 A_M965,
                 7.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M779,
                 7.0,
                 CP3,
                 Cap_392);
            W10     : constant Raw := Mul (F1, F9);
            F10     : constant Raw := F1 * F9;
            X11     : constant Real := X10 / 6.0;
            M11     : constant Real := M10 / 6.0;
            K11     : constant Boolean :=
              Step_Quotient (6.0, 6.0, X10, F10, M10, U_6, A_M779, 7.0, CP3, Cap_392, U_7, A_M777, N_7_6);
            W11     : constant Raw := Quo (F10, 6.0);
            F11     : constant Raw := F10 / 6.0;
            Formula : constant Boolean := Model_15 (Model (T1, T2, T3, T4, Cm, 0.0), C, A1, X, X11);
            Tracked : constant Boolean :=
              Step_Acceleration_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F11, 15, X11, M11, U_7, A_M777, N_7_6);
            Whole   : constant Raw := Add (Prev, F11);
            Total   : constant Raw := Prev + F11;
            pragma
              Unreferenced
                (Inputs,
                 Consts,
                 K1,
                 W1,
                 K2,
                 W2,
                 K3,
                 K4,
                 W4,
                 K5,
                 W5,
                 K6,
                 W6,
                 K7,
                 W7,
                 K8,
                 W8,
                 K9,
                 W9,
                 K10,
                 W10,
                 K11,
                 W11,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_15;
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Acceleration_Stages;
