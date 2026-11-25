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

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding.Velocity_Stages
  with SPARK_Mode => On
is

   U_1      : constant := 1.0 * Step;
   U_2      : constant := 2.0 * Step;
   U_3      : constant := 3.0 * Step;
   U_4      : constant := 4.0 * Step;
   U_5      : constant := 5.0 * Step;
   U_6      : constant := 6.0 * Step;
   U_7      : constant := 7.0 * Step;
   U_8      : constant := 8.0 * Step;
   U_9      : constant := 9.0 * Step;
   U_10     : constant := 10.0 * Step;
   U_11     : constant := 11.0 * Step;
   U_12     : constant := 12.0 * Step;
   U_13     : constant := 13.0 * Step;
   U_14     : constant := 14.0 * Step;
   A_M1075  : constant := 2.0**(-1075);
   A_M1073  : constant := 2.0**(-1073);
   A_M1072  : constant := 2.0**(-1072);
   A_M1071  : constant := 2.0**(-1071);
   A_M1070  : constant := 2.0**(-1070);
   A_M1069  : constant := 2.0**(-1069);
   A_M969   : constant := 2.0**(-969);
   A_M967   : constant := 2.0**(-967);
   A_M966   : constant := 2.0**(-966);
   A_M965   : constant := 2.0**(-965);
   A_M964   : constant := 2.0**(-964);
   A_M963   : constant := 2.0**(-963);
   A_M962   : constant := 2.0**(-962);
   A_M961   : constant := 2.0**(-961);
   A_M960   : constant := 2.0**(-960);
   A_M959   : constant := 2.0**(-959);
   A_M958   : constant := 2.0**(-958);
   A_M957   : constant := 2.0**(-957);
   A_M956   : constant := 2.0**(-956);
   A_M954   : constant := 2.0**(-954);
   A_M865   : constant := 2.0**(-865);
   A_M864   : constant := 2.0**(-864);
   A_M863   : constant := 2.0**(-863);
   A_M861   : constant := 2.0**(-861);
   A_M860   : constant := 2.0**(-860);
   A_M859   : constant := 2.0**(-859);
   A_M858   : constant := 2.0**(-858);
   A_M857   : constant := 2.0**(-857);
   A_M856   : constant := 2.0**(-856);
   A_M855   : constant := 2.0**(-855);
   A_M854   : constant := 2.0**(-854);
   A_M853   : constant := 2.0**(-853);
   A_M852   : constant := 2.0**(-852);
   A_M851   : constant := 2.0**(-851);
   A_M850   : constant := 2.0**(-850);
   A_M849   : constant := 2.0**(-849);
   A_M782   : constant := 2.0**(-782);
   A_M780   : constant := 2.0**(-780);
   A_M675   : constant := 2.0**(-675);
   A_M673   : constant := 2.0**(-673);
   A_M671   : constant := 2.0**(-671);
   A_M669   : constant := 2.0**(-669);
   A_M668   : constant := 2.0**(-668);
   A_M667   : constant := 2.0**(-667);
   A_M666   : constant := 2.0**(-666);
   A_M665   : constant := 2.0**(-665);
   A_M664   : constant := 2.0**(-664);
   A_M663   : constant := 2.0**(-663);
   A_M662   : constant := 2.0**(-662);
   A_M661   : constant := 2.0**(-661);
   N_1_24   : constant := 1.0 / 24.0;
   N_7_12   : constant := 7.0 / 12.0;
   N_5_8    : constant := 5.0 / 8.0;
   N_25_12  : constant := 25.0 / 12.0;
   N_17_8   : constant := 17.0 / 8.0;
   N_97_24  : constant := 97.0 / 24.0;
   N_145_24 : constant := 145.0 / 24.0;
   N_31_4   : constant := 31.0 / 4.0;
   N_187_24 : constant := 187.0 / 24.0;
   N_193_24 : constant := 193.0 / 24.0;
   N_33_4   : constant := 33.0 / 4.0;
   N_199_24 : constant := 199.0 / 24.0;
   Cap_80   : constant := 2.0**80;
   Cap_104  : constant := 2.0**104;
   Cap_184  : constant := 2.0**184;
   Cap_208  : constant := 2.0**208;
   Cap_288  : constant := 2.0**288;
   Cap_312  : constant := 2.0**312;
   Cap_416  : constant := 2.0**416;
   Cap_496  : constant := 2.0**496;

   function Model_1 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * ((X * X) * (X * X)) / 24.0,
     Post => Model_1'Result and then I = Formulas.Velocity_Increment (Ex, 1, X);

   procedure Lemma_Stage_1 (T1, T2, T3, T4, Cm, Vs, DT : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P4      : constant Real := P * P * P * P;
            AC      : constant Real := abs R (Cm);
            CP4     : constant Real := AC * (P * P * P * P);
            X1      : constant Real := X * X;
            M1      : constant Real := X * X;
            K1      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W1      : constant Raw := Sqr (DT);
            F1      : constant Raw := DT**2;
            X2      : constant Real := X1 * X1;
            M2      : constant Real := M1 * M1;
            K2      : constant Boolean :=
              Step_Square (X1, F1, M1, U_1, A_M1075, 1.0, P2, Cap_208, U_3, A_M864, 1.0, P4, Cap_416);
            W2      : constant Raw := Sqr (F1);
            F2      : constant Raw := F1**2;
            X3      : constant Real := C * X2;
            M3      : constant Real := AC * M2;
            K3      : constant Boolean :=
              Step_Product
                (C,
                 X2,
                 Cm,
                 F2,
                 AC,
                 0.0,
                 0.0,
                 1.0,
                 AC,
                 Cap_80,
                 M2,
                 U_3,
                 A_M864,
                 1.0,
                 P4,
                 Cap_416,
                 U_4,
                 A_M782,
                 1.0,
                 CP4,
                 Cap_496);
            W3      : constant Raw := Mul (Cm, F2);
            F3      : constant Raw := Cm * F2;
            X4      : constant Real := X3 / 24.0;
            M4      : constant Real := M3 / 24.0;
            K4      : constant Boolean :=
              Step_Quotient (24.0, 24.0, X3, F3, M3, U_4, A_M782, 1.0, CP4, Cap_496, U_5, A_M780, N_1_24);
            W4      : constant Raw := Quo (F3, 24.0);
            F4      : constant Raw := F3 / 24.0;
            Formula : constant Boolean := Model_1 (Model (T1, T2, T3, T4, Cm, Vs), C, X, X4);
            Tracked : constant Boolean :=
              Step_Velocity_First (T1, T2, T3, T4, Cm, Vs, DT, F4, X4, M4, U_5, A_M780, N_1_24);
            Whole   : constant Raw := Add (Vs, F4);
            Total   : constant Raw := Vs + F4;
            pragma Unreferenced (Inputs, Consts, K1, W1, K2, W2, K3, W3, K4, W4, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_1;

   function Model_2 (Ex : Ramp; C, A1, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C and then Ex.T1 = A1 and then I = C * X * A1 * (2.0 * (X * X) + 3.0 * X * A1 + 2.0 * (A1 * A1)) / 12.0,
     Post => Model_2'Result and then I = Formulas.Velocity_Increment (Ex, 2, X);

   procedure Lemma_Stage_2 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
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
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 2.0 * X3;
            M4      : constant Real := 2.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W4      : constant Raw := Scl (2.0, F3);
            F4      : constant Raw := 2.0 * F3;
            X5      : constant Real := 3.0 * X;
            M5      : constant Real := 3.0 * X;
            K5      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W5      : constant Raw := Scl (3.0, DT);
            F5      : constant Raw := 3.0 * DT;
            X6      : constant Real := X5 * A1;
            M6      : constant Real := M5 * A1;
            K6      : constant Boolean :=
              Step_Product
                (X5,
                 A1,
                 F5,
                 T1,
                 M5,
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
            W6      : constant Raw := Mul (F5, T1);
            F6      : constant Raw := F5 * T1;
            X7      : constant Real := X4 + X6;
            M7      : constant Real := M4 + M6;
            K7      : constant Boolean :=
              Step_Sum (X4, X6, F4, F6, M4, U_2, A_M1072, 2.0, M6, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W7      : constant Raw := Add (F4, F6);
            F7      : constant Raw := F4 + F6;
            X8      : constant Real := A1 * A1;
            M8      : constant Real := A1 * A1;
            K8      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W8      : constant Raw := Sqr (T1);
            F8      : constant Raw := T1**2;
            X9      : constant Real := 2.0 * X8;
            M9      : constant Real := 2.0 * M8;
            K9      : constant Boolean :=
              Step_Scale (2.0, 2.0, X8, F8, M8, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W9      : constant Raw := Scl (2.0, F8);
            F9      : constant Raw := 2.0 * F8;
            X10     : constant Real := X7 + X9;
            M10     : constant Real := M7 + M9;
            K10     : constant Boolean :=
              Step_Sum (X7, X9, F7, F9, M7, U_3, A_M967, 5.0, M9, U_2, A_M1072, 2.0, P2, Cap_208, U_4, A_M965, 7.0);
            W10     : constant Raw := Add (F7, F9);
            F10     : constant Raw := F7 + F9;
            X11     : constant Real := X2 * X10;
            M11     : constant Real := M2 * M10;
            K11     : constant Boolean :=
              Step_Product
                (X2,
                 X10,
                 F2,
                 F10,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M10,
                 U_4,
                 A_M965,
                 7.0,
                 P2,
                 Cap_208,
                 U_7,
                 A_M675,
                 7.0,
                 CP4,
                 Cap_496);
            W11     : constant Raw := Mul (F2, F10);
            F11     : constant Raw := F2 * F10;
            X12     : constant Real := X11 / 12.0;
            M12     : constant Real := M11 / 12.0;
            K12     : constant Boolean :=
              Step_Quotient (12.0, 12.0, X11, F11, M11, U_7, A_M675, 7.0, CP4, Cap_496, U_8, A_M673, N_7_12);
            W12     : constant Raw := Quo (F11, 12.0);
            F12     : constant Raw := F11 / 12.0;
            Formula : constant Boolean := Model_2 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, X, X12);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F12, 2, X12, M12, U_8, A_M673, N_7_12);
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
   end Lemma_Stage_2;

   function Model_3 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then
         I
         = C
           * X
           * (0.0 - X * X * X + 4.0 * (X * X) * A1 + 6.0 * X * A1 * (A1 + 2.0 * A2)
              + 4.0 * A1 * (A1 * A1 + 3.0 * A1 * A2 + 3.0 * (A2 * A2)))
           / 24.0,
     Post => Model_3'Result and then I = Formulas.Velocity_Increment (Ex, 3, X);

   procedure Lemma_Stage_3 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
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
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_2, A_M969, 1.0, P3, Cap_312);
            F3      : constant Raw := -F2;
            X4      : constant Real := X * X;
            M4      : constant Real := X * X;
            K4      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W4      : constant Raw := Sqr (DT);
            F4      : constant Raw := DT**2;
            X5      : constant Real := 4.0 * X4;
            M5      : constant Real := 4.0 * M4;
            K5      : constant Boolean :=
              Step_Scale (4.0, 4.0, X4, F4, M4, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 4.0);
            W5      : constant Raw := Scl (4.0, F4);
            F5      : constant Raw := 4.0 * F4;
            X6      : constant Real := X5 * A1;
            M6      : constant Real := M5 * A1;
            K6      : constant Boolean :=
              Step_Product
                (X5,
                 A1,
                 F5,
                 T1,
                 M5,
                 U_2,
                 A_M1071,
                 4.0,
                 P2,
                 Cap_208,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M965,
                 4.0,
                 P3,
                 Cap_312);
            W6      : constant Raw := Mul (F5, T1);
            F6      : constant Raw := F5 * T1;
            X7      : constant Real := X3 + X6;
            M7      : constant Real := M3 + M6;
            K7      : constant Boolean :=
              Step_Sum (X3, X6, F3, F6, M3, U_2, A_M969, 1.0, M6, U_3, A_M965, 4.0, P3, Cap_312, U_4, A_M963, 5.0);
            W7      : constant Raw := Add (F3, F6);
            F7      : constant Raw := F3 + F6;
            X8      : constant Real := 6.0 * X;
            M8      : constant Real := 6.0 * X;
            K8      : constant Boolean :=
              Step_Scale (6.0, 6.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W8      : constant Raw := Scl (6.0, DT);
            F8      : constant Raw := 6.0 * DT;
            X9      : constant Real := X8 * A1;
            M9      : constant Real := M8 * A1;
            K9      : constant Boolean :=
              Step_Product
                (X8,
                 A1,
                 F8,
                 T1,
                 M8,
                 U_1,
                 A_M1075,
                 6.0,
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
                 6.0,
                 P2,
                 Cap_208);
            W9      : constant Raw := Mul (F8, T1);
            F9      : constant Raw := F8 * T1;
            X10     : constant Real := 2.0 * A2;
            M10     : constant Real := 2.0 * A2;
            K10     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W10     : constant Raw := Scl (2.0, T2);
            F10     : constant Raw := 2.0 * T2;
            X11     : constant Real := A1 + X10;
            M11     : constant Real := A1 + M10;
            K11     : constant Boolean :=
              Step_Sum (A1, X10, T1, F10, A1, 0.0, 0.0, 1.0, M10, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W11     : constant Raw := Add (T1, F10);
            F11     : constant Raw := T1 + F10;
            X12     : constant Real := X9 * X11;
            M12     : constant Real := M9 * M11;
            K12     : constant Boolean :=
              Step_Product
                (X9,
                 X11,
                 F9,
                 F11,
                 M9,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208,
                 M11,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_5,
                 A_M860,
                 18.0,
                 P3,
                 Cap_312);
            W12     : constant Raw := Mul (F9, F11);
            F12     : constant Raw := F9 * F11;
            X13     : constant Real := X7 + X12;
            M13     : constant Real := M7 + M12;
            K13     : constant Boolean :=
              Step_Sum
                (X7, X12, F7, F12, M7, U_4, A_M963, 5.0, M12, U_5, A_M860, 18.0, P3, Cap_312, U_6, A_M858, 23.0);
            W13     : constant Raw := Add (F7, F12);
            F13     : constant Raw := F7 + F12;
            X14     : constant Real := 4.0 * A1;
            M14     : constant Real := 4.0 * A1;
            K14     : constant Boolean :=
              Step_Scale (4.0, 4.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W14     : constant Raw := Scl (4.0, T1);
            F14     : constant Raw := 4.0 * T1;
            X15     : constant Real := A1 * A1;
            M15     : constant Real := A1 * A1;
            K15     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W15     : constant Raw := Sqr (T1);
            F15     : constant Raw := T1**2;
            X16     : constant Real := 3.0 * A1;
            M16     : constant Real := 3.0 * A1;
            K16     : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W16     : constant Raw := Scl (3.0, T1);
            F16     : constant Raw := 3.0 * T1;
            X17     : constant Real := X16 * A2;
            M17     : constant Real := M16 * A2;
            K17     : constant Boolean :=
              Step_Product
                (X16,
                 A2,
                 F16,
                 T2,
                 M16,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W17     : constant Raw := Mul (F16, T2);
            F17     : constant Raw := F16 * T2;
            X18     : constant Real := X15 + X17;
            M18     : constant Real := M15 + M17;
            K18     : constant Boolean :=
              Step_Sum
                (X15, X17, F15, F17, M15, U_1, A_M1075, 1.0, M17, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 4.0);
            W18     : constant Raw := Add (F15, F17);
            F18     : constant Raw := F15 + F17;
            X19     : constant Real := A2 * A2;
            M19     : constant Real := A2 * A2;
            K19     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W19     : constant Raw := Sqr (T2);
            F19     : constant Raw := T2**2;
            X20     : constant Real := 3.0 * X19;
            M20     : constant Real := 3.0 * M19;
            K20     : constant Boolean :=
              Step_Scale (3.0, 3.0, X19, F19, M19, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 3.0);
            W20     : constant Raw := Scl (3.0, F19);
            F20     : constant Raw := 3.0 * F19;
            X21     : constant Real := X18 + X20;
            M21     : constant Real := M18 + M20;
            K21     : constant Boolean :=
              Step_Sum
                (X18, X20, F18, F20, M18, U_3, A_M967, 4.0, M20, U_2, A_M1072, 3.0, P2, Cap_208, U_4, A_M965, 7.0);
            W21     : constant Raw := Add (F18, F20);
            F21     : constant Raw := F18 + F20;
            X22     : constant Real := X14 * X21;
            M22     : constant Real := M14 * M21;
            K22     : constant Boolean :=
              Step_Product
                (X14,
                 X21,
                 F14,
                 F21,
                 M14,
                 U_1,
                 A_M1075,
                 4.0,
                 P,
                 Cap_104,
                 M21,
                 U_4,
                 A_M965,
                 7.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M857,
                 28.0,
                 P3,
                 Cap_312);
            W22     : constant Raw := Mul (F14, F21);
            F22     : constant Raw := F14 * F21;
            X23     : constant Real := X13 + X22;
            M23     : constant Real := M13 + M22;
            K23     : constant Boolean :=
              Step_Sum
                (X13, X22, F13, F22, M13, U_6, A_M858, 23.0, M22, U_6, A_M857, 28.0, P3, Cap_312, U_7, A_M855, 51.0);
            W23     : constant Raw := Add (F13, F22);
            F23     : constant Raw := F13 + F22;
            X24     : constant Real := X1 * X23;
            M24     : constant Real := M1 * M23;
            K24     : constant Boolean :=
              Step_Product
                (X1,
                 X23,
                 F1,
                 F23,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M23,
                 U_7,
                 A_M855,
                 51.0,
                 P3,
                 Cap_312,
                 U_9,
                 A_M669,
                 51.0,
                 CP4,
                 Cap_496);
            W24     : constant Raw := Mul (F1, F23);
            F24     : constant Raw := F1 * F23;
            X25     : constant Real := X24 / 24.0;
            M25     : constant Real := M24 / 24.0;
            K25     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X24, F24, M24, U_9, A_M669, 51.0, CP4, Cap_496, U_10, A_M667, N_17_8);
            W25     : constant Raw := Quo (F24, 24.0);
            F25     : constant Raw := F24 / 24.0;
            Formula : constant Boolean := Model_3 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, X, X25);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T2, Prev, F25, 3, X25, M25, U_10, A_M667, N_17_8);
            Whole   : constant Raw := Add (Prev, F25);
            Total   : constant Raw := Prev + F25;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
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
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then I = C * X * A1 * (X * (A1 + A2) + 2.0 * (A1 * A1) + 3.0 * A1 * A2 + A2 * A2) / 2.0,
     Post => Model_4'Result and then I = Formulas.Velocity_Increment (Ex, 4, X);

   procedure Lemma_Stage_4 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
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
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X4      : constant Real := X * X3;
            M4      : constant Real := X * M3;
            K4      : constant Boolean :=
              Step_Product
                (X,
                 X3,
                 DT,
                 F3,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 M3,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W4      : constant Raw := Mul (DT, F3);
            F4      : constant Raw := DT * F3;
            X5      : constant Real := A1 * A1;
            M5      : constant Real := A1 * A1;
            K5      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W5      : constant Raw := Sqr (T1);
            F5      : constant Raw := T1**2;
            X6      : constant Real := 2.0 * X5;
            M6      : constant Real := 2.0 * M5;
            K6      : constant Boolean :=
              Step_Scale (2.0, 2.0, X5, F5, M5, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W6      : constant Raw := Scl (2.0, F5);
            F6      : constant Raw := 2.0 * F5;
            X7      : constant Real := X4 + X6;
            M7      : constant Real := M4 + M6;
            K7      : constant Boolean :=
              Step_Sum (X4, X6, F4, F6, M4, U_2, A_M969, 2.0, M6, U_2, A_M1072, 2.0, P2, Cap_208, U_3, A_M967, 4.0);
            W7      : constant Raw := Add (F4, F6);
            F7      : constant Raw := F4 + F6;
            X8      : constant Real := 3.0 * A1;
            M8      : constant Real := 3.0 * A1;
            K8      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W8      : constant Raw := Scl (3.0, T1);
            F8      : constant Raw := 3.0 * T1;
            X9      : constant Real := X8 * A2;
            M9      : constant Real := M8 * A2;
            K9      : constant Boolean :=
              Step_Product
                (X8,
                 A2,
                 F8,
                 T2,
                 M8,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W9      : constant Raw := Mul (F8, T2);
            F9      : constant Raw := F8 * T2;
            X10     : constant Real := X7 + X9;
            M10     : constant Real := M7 + M9;
            K10     : constant Boolean :=
              Step_Sum (X7, X9, F7, F9, M7, U_3, A_M967, 4.0, M9, U_2, A_M969, 3.0, P2, Cap_208, U_4, A_M965, 7.0);
            W10     : constant Raw := Add (F7, F9);
            F10     : constant Raw := F7 + F9;
            X11     : constant Real := A2 * A2;
            M11     : constant Real := A2 * A2;
            K11     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W11     : constant Raw := Sqr (T2);
            F11     : constant Raw := T2**2;
            X12     : constant Real := X10 + X11;
            M12     : constant Real := M10 + M11;
            K12     : constant Boolean :=
              Step_Sum
                (X10, X11, F10, F11, M10, U_4, A_M965, 7.0, M11, U_1, A_M1075, 1.0, P2, Cap_208, U_5, A_M963, 8.0);
            W12     : constant Raw := Add (F10, F11);
            F12     : constant Raw := F10 + F11;
            X13     : constant Real := X2 * X12;
            M13     : constant Real := M2 * M12;
            K13     : constant Boolean :=
              Step_Product
                (X2,
                 X12,
                 F2,
                 F12,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M12,
                 U_5,
                 A_M963,
                 8.0,
                 P2,
                 Cap_208,
                 U_8,
                 A_M673,
                 8.0,
                 CP4,
                 Cap_496);
            W13     : constant Raw := Mul (F2, F12);
            F13     : constant Raw := F2 * F12;
            X14     : constant Real := X13 / 2.0;
            M14     : constant Real := M13 / 2.0;
            K14     : constant Boolean :=
              Step_Quotient (2.0, 2.0, X13, F13, M13, U_8, A_M673, 8.0, CP4, Cap_496, U_9, A_M671, 4.0);
            W14     : constant Raw := Quo (F13, 2.0);
            F14     : constant Raw := F13 / 2.0;
            Formula : constant Boolean := Model_4 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, X, X14);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F14, 4, X14, M14, U_9, A_M671, 4.0);
            Whole   : constant Raw := Add (Prev, F14);
            Total   : constant Raw := Prev + F14;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_4;

   function Model_5 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * (0.0 - X * X * X + 12.0 * X * A1 * (A1 + A2)
              + 12.0 * A1 * (2.0 * (A1 * A1) + 3.0 * A1 * A2 + 2.0 * A1 * A3 + A2 * A2 + 2.0 * A2 * A3))
           / 24.0,
     Post => Model_5'Result and then I = Formulas.Velocity_Increment (Ex, 5, X);

   procedure Lemma_Stage_5 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_2, A_M969, 1.0, P3, Cap_312);
            F3      : constant Raw := -F2;
            X4      : constant Real := 12.0 * X;
            M4      : constant Real := 12.0 * X;
            K4      : constant Boolean :=
              Step_Scale (12.0, 12.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W4      : constant Raw := Scl (12.0, DT);
            F4      : constant Raw := 12.0 * DT;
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
                 12.0,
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
                 12.0,
                 P2,
                 Cap_208);
            W5      : constant Raw := Mul (F4, T1);
            F5      : constant Raw := F4 * T1;
            X6      : constant Real := A1 + A2;
            M6      : constant Real := A1 + A2;
            K6      : constant Boolean :=
              Step_Sum (A1, A2, T1, T2, A1, 0.0, 0.0, 1.0, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W6      : constant Raw := Add (T1, T2);
            F6      : constant Raw := T1 + T2;
            X7      : constant Real := X5 * X6;
            M7      : constant Real := M5 * M6;
            K7      : constant Boolean :=
              Step_Product
                (X5,
                 X6,
                 F5,
                 F6,
                 M5,
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208,
                 M6,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M861,
                 24.0,
                 P3,
                 Cap_312);
            W7      : constant Raw := Mul (F5, F6);
            F7      : constant Raw := F5 * F6;
            X8      : constant Real := X3 + X7;
            M8      : constant Real := M3 + M7;
            K8      : constant Boolean :=
              Step_Sum (X3, X7, F3, F7, M3, U_2, A_M969, 1.0, M7, U_4, A_M861, 24.0, P3, Cap_312, U_5, A_M859, 25.0);
            W8      : constant Raw := Add (F3, F7);
            F8      : constant Raw := F3 + F7;
            X9      : constant Real := 12.0 * A1;
            M9      : constant Real := 12.0 * A1;
            K9      : constant Boolean :=
              Step_Scale (12.0, 12.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W9      : constant Raw := Scl (12.0, T1);
            F9      : constant Raw := 12.0 * T1;
            X10     : constant Real := A1 * A1;
            M10     : constant Real := A1 * A1;
            K10     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W10     : constant Raw := Sqr (T1);
            F10     : constant Raw := T1**2;
            X11     : constant Real := 2.0 * X10;
            M11     : constant Real := 2.0 * M10;
            K11     : constant Boolean :=
              Step_Scale (2.0, 2.0, X10, F10, M10, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W11     : constant Raw := Scl (2.0, F10);
            F11     : constant Raw := 2.0 * F10;
            X12     : constant Real := 3.0 * A1;
            M12     : constant Real := 3.0 * A1;
            K12     : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W12     : constant Raw := Scl (3.0, T1);
            F12     : constant Raw := 3.0 * T1;
            X13     : constant Real := X12 * A2;
            M13     : constant Real := M12 * A2;
            K13     : constant Boolean :=
              Step_Product
                (X12,
                 A2,
                 F12,
                 T2,
                 M12,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W13     : constant Raw := Mul (F12, T2);
            F13     : constant Raw := F12 * T2;
            X14     : constant Real := X11 + X13;
            M14     : constant Real := M11 + M13;
            K14     : constant Boolean :=
              Step_Sum
                (X11, X13, F11, F13, M11, U_2, A_M1072, 2.0, M13, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W14     : constant Raw := Add (F11, F13);
            F14     : constant Raw := F11 + F13;
            X15     : constant Real := 2.0 * A1;
            M15     : constant Real := 2.0 * A1;
            K15     : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W15     : constant Raw := Scl (2.0, T1);
            F15     : constant Raw := 2.0 * T1;
            X16     : constant Real := X15 * A3;
            M16     : constant Real := M15 * A3;
            K16     : constant Boolean :=
              Step_Product
                (X15,
                 A3,
                 F15,
                 T3,
                 M15,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W16     : constant Raw := Mul (F15, T3);
            F16     : constant Raw := F15 * T3;
            X17     : constant Real := X14 + X16;
            M17     : constant Real := M14 + M16;
            K17     : constant Boolean :=
              Step_Sum
                (X14, X16, F14, F16, M14, U_3, A_M967, 5.0, M16, U_2, A_M969, 2.0, P2, Cap_208, U_4, A_M965, 7.0);
            W17     : constant Raw := Add (F14, F16);
            F17     : constant Raw := F14 + F16;
            X18     : constant Real := A2 * A2;
            M18     : constant Real := A2 * A2;
            K18     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W18     : constant Raw := Sqr (T2);
            F18     : constant Raw := T2**2;
            X19     : constant Real := X17 + X18;
            M19     : constant Real := M17 + M18;
            K19     : constant Boolean :=
              Step_Sum
                (X17, X18, F17, F18, M17, U_4, A_M965, 7.0, M18, U_1, A_M1075, 1.0, P2, Cap_208, U_5, A_M963, 8.0);
            W19     : constant Raw := Add (F17, F18);
            F19     : constant Raw := F17 + F18;
            X20     : constant Real := 2.0 * A2;
            M20     : constant Real := 2.0 * A2;
            K20     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W20     : constant Raw := Scl (2.0, T2);
            F20     : constant Raw := 2.0 * T2;
            X21     : constant Real := X20 * A3;
            M21     : constant Real := M20 * A3;
            K21     : constant Boolean :=
              Step_Product
                (X20,
                 A3,
                 F20,
                 T3,
                 M20,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W21     : constant Raw := Mul (F20, T3);
            F21     : constant Raw := F20 * T3;
            X22     : constant Real := X19 + X21;
            M22     : constant Real := M19 + M21;
            K22     : constant Boolean :=
              Step_Sum
                (X19, X21, F19, F21, M19, U_5, A_M963, 8.0, M21, U_2, A_M969, 2.0, P2, Cap_208, U_6, A_M961, 10.0);
            W22     : constant Raw := Add (F19, F21);
            F22     : constant Raw := F19 + F21;
            X23     : constant Real := X9 * X22;
            M23     : constant Real := M9 * M22;
            K23     : constant Boolean :=
              Step_Product
                (X9,
                 X22,
                 F9,
                 F22,
                 M9,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 M22,
                 U_6,
                 A_M961,
                 10.0,
                 P2,
                 Cap_208,
                 U_8,
                 A_M852,
                 120.0,
                 P3,
                 Cap_312);
            W23     : constant Raw := Mul (F9, F22);
            F23     : constant Raw := F9 * F22;
            X24     : constant Real := X8 + X23;
            M24     : constant Real := M8 + M23;
            K24     : constant Boolean :=
              Step_Sum
                (X8, X23, F8, F23, M8, U_5, A_M859, 25.0, M23, U_8, A_M852, 120.0, P3, Cap_312, U_9, A_M850, 145.0);
            W24     : constant Raw := Add (F8, F23);
            F24     : constant Raw := F8 + F23;
            X25     : constant Real := X1 * X24;
            M25     : constant Real := M1 * M24;
            K25     : constant Boolean :=
              Step_Product
                (X1,
                 X24,
                 F1,
                 F24,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M24,
                 U_9,
                 A_M850,
                 145.0,
                 P3,
                 Cap_312,
                 U_11,
                 A_M664,
                 145.0,
                 CP4,
                 Cap_496);
            W25     : constant Raw := Mul (F1, F24);
            F25     : constant Raw := F1 * F24;
            X26     : constant Real := X25 / 24.0;
            M26     : constant Real := M25 / 24.0;
            K26     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X25, F25, M25, U_11, A_M664, 145.0, CP4, Cap_496, U_12, A_M662, N_145_24);
            W26     : constant Raw := Quo (F25, 24.0);
            F26     : constant Raw := F25 / 24.0;
            Formula : constant Boolean := Model_5 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X26);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T3, Prev, F26, 5, X26, M26, U_12, A_M662, N_145_24);
            Whole   : constant Raw := Add (Prev, F26);
            Total   : constant Raw := Prev + F26;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
                 K26,
                 W26,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_5;

   function Model_6 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * A1
           * (0.0 - 2.0 * (X * X) + 3.0 * X * (A1 + 2.0 * A2) + 22.0 * (A1 * A1) + 30.0 * A1 * A2 + 12.0 * A1 * A3
              + 6.0 * (A2 * A2)
              + 12.0 * A2 * A3)
           / 12.0,
     Post => Model_6'Result and then I = Formulas.Velocity_Increment (Ex, 6, X);

   procedure Lemma_Stage_6 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 2.0 * X3;
            M4      : constant Real := 2.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W4      : constant Raw := Scl (2.0, F3);
            F4      : constant Raw := 2.0 * F3;
            X5      : constant Real := 0.0 - X4;
            M5      : constant Real := M4;
            K5      : constant Boolean := Step_Negation (X4, F4, M4, U_2, A_M1072, 2.0, P2, Cap_208);
            F5      : constant Raw := -F4;
            X6      : constant Real := 3.0 * X;
            M6      : constant Real := 3.0 * X;
            K6      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W6      : constant Raw := Scl (3.0, DT);
            F6      : constant Raw := 3.0 * DT;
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
            X10     : constant Real := X5 + X9;
            M10     : constant Real := M5 + M9;
            K10     : constant Boolean :=
              Step_Sum (X5, X9, F5, F9, M5, U_2, A_M1072, 2.0, M9, U_4, A_M966, 9.0, P2, Cap_208, U_5, A_M964, 11.0);
            W10     : constant Raw := Add (F5, F9);
            F10     : constant Raw := F5 + F9;
            X11     : constant Real := A1 * A1;
            M11     : constant Real := A1 * A1;
            K11     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W11     : constant Raw := Sqr (T1);
            F11     : constant Raw := T1**2;
            X12     : constant Real := 22.0 * X11;
            M12     : constant Real := 22.0 * M11;
            K12     : constant Boolean :=
              Step_Scale (22.0, 22.0, X11, F11, M11, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1069, 22.0);
            W12     : constant Raw := Scl (22.0, F11);
            F12     : constant Raw := 22.0 * F11;
            X13     : constant Real := X10 + X12;
            M13     : constant Real := M10 + M12;
            K13     : constant Boolean :=
              Step_Sum
                (X10, X12, F10, F12, M10, U_5, A_M964, 11.0, M12, U_2, A_M1069, 22.0, P2, Cap_208, U_6, A_M962, 33.0);
            W13     : constant Raw := Add (F10, F12);
            F13     : constant Raw := F10 + F12;
            X14     : constant Real := 30.0 * A1;
            M14     : constant Real := 30.0 * A1;
            K14     : constant Boolean :=
              Step_Scale (30.0, 30.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 30.0);
            W14     : constant Raw := Scl (30.0, T1);
            F14     : constant Raw := 30.0 * T1;
            X15     : constant Real := X14 * A2;
            M15     : constant Real := M14 * A2;
            K15     : constant Boolean :=
              Step_Product
                (X14,
                 A2,
                 F14,
                 T2,
                 M14,
                 U_1,
                 A_M1075,
                 30.0,
                 P,
                 Cap_104,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 30.0,
                 P2,
                 Cap_208);
            W15     : constant Raw := Mul (F14, T2);
            F15     : constant Raw := F14 * T2;
            X16     : constant Real := X13 + X15;
            M16     : constant Real := M13 + M15;
            K16     : constant Boolean :=
              Step_Sum
                (X13, X15, F13, F15, M13, U_6, A_M962, 33.0, M15, U_2, A_M969, 30.0, P2, Cap_208, U_7, A_M960, 63.0);
            W16     : constant Raw := Add (F13, F15);
            F16     : constant Raw := F13 + F15;
            X17     : constant Real := 12.0 * A1;
            M17     : constant Real := 12.0 * A1;
            K17     : constant Boolean :=
              Step_Scale (12.0, 12.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W17     : constant Raw := Scl (12.0, T1);
            F17     : constant Raw := 12.0 * T1;
            X18     : constant Real := X17 * A3;
            M18     : constant Real := M17 * A3;
            K18     : constant Boolean :=
              Step_Product
                (X17,
                 A3,
                 F17,
                 T3,
                 M17,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208);
            W18     : constant Raw := Mul (F17, T3);
            F18     : constant Raw := F17 * T3;
            X19     : constant Real := X16 + X18;
            M19     : constant Real := M16 + M18;
            K19     : constant Boolean :=
              Step_Sum
                (X16, X18, F16, F18, M16, U_7, A_M960, 63.0, M18, U_2, A_M969, 12.0, P2, Cap_208, U_8, A_M958, 75.0);
            W19     : constant Raw := Add (F16, F18);
            F19     : constant Raw := F16 + F18;
            X20     : constant Real := A2 * A2;
            M20     : constant Real := A2 * A2;
            K20     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W20     : constant Raw := Sqr (T2);
            F20     : constant Raw := T2**2;
            X21     : constant Real := 6.0 * X20;
            M21     : constant Real := 6.0 * M20;
            K21     : constant Boolean :=
              Step_Scale (6.0, 6.0, X20, F20, M20, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 6.0);
            W21     : constant Raw := Scl (6.0, F20);
            F21     : constant Raw := 6.0 * F20;
            X22     : constant Real := X19 + X21;
            M22     : constant Real := M19 + M21;
            K22     : constant Boolean :=
              Step_Sum
                (X19, X21, F19, F21, M19, U_8, A_M958, 75.0, M21, U_2, A_M1071, 6.0, P2, Cap_208, U_9, A_M956, 81.0);
            W22     : constant Raw := Add (F19, F21);
            F22     : constant Raw := F19 + F21;
            X23     : constant Real := 12.0 * A2;
            M23     : constant Real := 12.0 * A2;
            K23     : constant Boolean :=
              Step_Scale (12.0, 12.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W23     : constant Raw := Scl (12.0, T2);
            F23     : constant Raw := 12.0 * T2;
            X24     : constant Real := X23 * A3;
            M24     : constant Real := M23 * A3;
            K24     : constant Boolean :=
              Step_Product
                (X23,
                 A3,
                 F23,
                 T3,
                 M23,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208);
            W24     : constant Raw := Mul (F23, T3);
            F24     : constant Raw := F23 * T3;
            X25     : constant Real := X22 + X24;
            M25     : constant Real := M22 + M24;
            K25     : constant Boolean :=
              Step_Sum
                (X22, X24, F22, F24, M22, U_9, A_M956, 81.0, M24, U_2, A_M969, 12.0, P2, Cap_208, U_10, A_M954, 93.0);
            W25     : constant Raw := Add (F22, F24);
            F25     : constant Raw := F22 + F24;
            X26     : constant Real := X2 * X25;
            M26     : constant Real := M2 * M25;
            K26     : constant Boolean :=
              Step_Product
                (X2,
                 X25,
                 F2,
                 F25,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M25,
                 U_10,
                 A_M954,
                 93.0,
                 P2,
                 Cap_208,
                 U_13,
                 A_M664,
                 93.0,
                 CP4,
                 Cap_496);
            W26     : constant Raw := Mul (F2, F25);
            F26     : constant Raw := F2 * F25;
            X27     : constant Real := X26 / 12.0;
            M27     : constant Real := M26 / 12.0;
            K27     : constant Boolean :=
              Step_Quotient (12.0, 12.0, X26, F26, M26, U_13, A_M664, 93.0, CP4, Cap_496, U_14, A_M662, N_31_4);
            W27     : constant Raw := Quo (F26, 12.0);
            F27     : constant Raw := F26 / 12.0;
            Formula : constant Boolean := Model_6 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X27);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F27, 6, X27, M27, U_14, A_M662, N_31_4);
            Whole   : constant Raw := Add (Prev, F27);
            Total   : constant Raw := Prev + F27;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
                 K26,
                 W26,
                 K27,
                 W27,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_6;

   function Model_7 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * (X * X * X - 4.0 * (X * X) * A1 + 6.0 * X * (A1 * A1)
              + 4.0 * A1 * (11.0 * (A1 * A1) + 18.0 * A1 * A2 + 6.0 * A1 * A3 + 6.0 * (A2 * A2) + 6.0 * A2 * A3))
           / 24.0,
     Post => Model_7'Result and then I = Formulas.Velocity_Increment (Ex, 7, X);

   procedure Lemma_Stage_7 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 4.0 * X3;
            M4      : constant Real := 4.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (4.0, 4.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 4.0);
            W4      : constant Raw := Scl (4.0, F3);
            F4      : constant Raw := 4.0 * F3;
            X5      : constant Real := X4 * A1;
            M5      : constant Real := M4 * A1;
            K5      : constant Boolean :=
              Step_Product
                (X4,
                 A1,
                 F4,
                 T1,
                 M4,
                 U_2,
                 A_M1071,
                 4.0,
                 P2,
                 Cap_208,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M965,
                 4.0,
                 P3,
                 Cap_312);
            W5      : constant Raw := Mul (F4, T1);
            F5      : constant Raw := F4 * T1;
            X6      : constant Real := X2 - X5;
            M6      : constant Real := M2 + M5;
            K6      : constant Boolean :=
              Step_Difference
                (X2, X5, F2, F5, M2, U_2, A_M969, 1.0, M5, U_3, A_M965, 4.0, P3, Cap_312, U_4, A_M963, 5.0);
            W6      : constant Raw := Sub (F2, F5);
            F6      : constant Raw := F2 - F5;
            X7      : constant Real := 6.0 * X;
            M7      : constant Real := 6.0 * X;
            K7      : constant Boolean :=
              Step_Scale (6.0, 6.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W7      : constant Raw := Scl (6.0, DT);
            F7      : constant Raw := 6.0 * DT;
            X8      : constant Real := A1 * A1;
            M8      : constant Real := A1 * A1;
            K8      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W8      : constant Raw := Sqr (T1);
            F8      : constant Raw := T1**2;
            X9      : constant Real := X7 * X8;
            M9      : constant Real := M7 * M8;
            K9      : constant Boolean :=
              Step_Product
                (X7,
                 X8,
                 F7,
                 F8,
                 M7,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 M8,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_3,
                 A_M865,
                 6.0,
                 P3,
                 Cap_312);
            W9      : constant Raw := Mul (F7, F8);
            F9      : constant Raw := F7 * F8;
            X10     : constant Real := X6 + X9;
            M10     : constant Real := M6 + M9;
            K10     : constant Boolean :=
              Step_Sum (X6, X9, F6, F9, M6, U_4, A_M963, 5.0, M9, U_3, A_M865, 6.0, P3, Cap_312, U_5, A_M863, 11.0);
            W10     : constant Raw := Add (F6, F9);
            F10     : constant Raw := F6 + F9;
            X11     : constant Real := 4.0 * A1;
            M11     : constant Real := 4.0 * A1;
            K11     : constant Boolean :=
              Step_Scale (4.0, 4.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W11     : constant Raw := Scl (4.0, T1);
            F11     : constant Raw := 4.0 * T1;
            X12     : constant Real := A1 * A1;
            M12     : constant Real := A1 * A1;
            K12     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W12     : constant Raw := Sqr (T1);
            F12     : constant Raw := T1**2;
            X13     : constant Real := 11.0 * X12;
            M13     : constant Real := 11.0 * M12;
            K13     : constant Boolean :=
              Step_Scale (11.0, 11.0, X12, F12, M12, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1070, 11.0);
            W13     : constant Raw := Scl (11.0, F12);
            F13     : constant Raw := 11.0 * F12;
            X14     : constant Real := 18.0 * A1;
            M14     : constant Real := 18.0 * A1;
            K14     : constant Boolean :=
              Step_Scale (18.0, 18.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 18.0);
            W14     : constant Raw := Scl (18.0, T1);
            F14     : constant Raw := 18.0 * T1;
            X15     : constant Real := X14 * A2;
            M15     : constant Real := M14 * A2;
            K15     : constant Boolean :=
              Step_Product
                (X14,
                 A2,
                 F14,
                 T2,
                 M14,
                 U_1,
                 A_M1075,
                 18.0,
                 P,
                 Cap_104,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 18.0,
                 P2,
                 Cap_208);
            W15     : constant Raw := Mul (F14, T2);
            F15     : constant Raw := F14 * T2;
            X16     : constant Real := X13 + X15;
            M16     : constant Real := M13 + M15;
            K16     : constant Boolean :=
              Step_Sum
                (X13, X15, F13, F15, M13, U_2, A_M1070, 11.0, M15, U_2, A_M969, 18.0, P2, Cap_208, U_3, A_M967, 29.0);
            W16     : constant Raw := Add (F13, F15);
            F16     : constant Raw := F13 + F15;
            X17     : constant Real := 6.0 * A1;
            M17     : constant Real := 6.0 * A1;
            K17     : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W17     : constant Raw := Scl (6.0, T1);
            F17     : constant Raw := 6.0 * T1;
            X18     : constant Real := X17 * A3;
            M18     : constant Real := M17 * A3;
            K18     : constant Boolean :=
              Step_Product
                (X17,
                 A3,
                 F17,
                 T3,
                 M17,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208);
            W18     : constant Raw := Mul (F17, T3);
            F18     : constant Raw := F17 * T3;
            X19     : constant Real := X16 + X18;
            M19     : constant Real := M16 + M18;
            K19     : constant Boolean :=
              Step_Sum
                (X16, X18, F16, F18, M16, U_3, A_M967, 29.0, M18, U_2, A_M969, 6.0, P2, Cap_208, U_4, A_M965, 35.0);
            W19     : constant Raw := Add (F16, F18);
            F19     : constant Raw := F16 + F18;
            X20     : constant Real := A2 * A2;
            M20     : constant Real := A2 * A2;
            K20     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W20     : constant Raw := Sqr (T2);
            F20     : constant Raw := T2**2;
            X21     : constant Real := 6.0 * X20;
            M21     : constant Real := 6.0 * M20;
            K21     : constant Boolean :=
              Step_Scale (6.0, 6.0, X20, F20, M20, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 6.0);
            W21     : constant Raw := Scl (6.0, F20);
            F21     : constant Raw := 6.0 * F20;
            X22     : constant Real := X19 + X21;
            M22     : constant Real := M19 + M21;
            K22     : constant Boolean :=
              Step_Sum
                (X19, X21, F19, F21, M19, U_4, A_M965, 35.0, M21, U_2, A_M1071, 6.0, P2, Cap_208, U_5, A_M963, 41.0);
            W22     : constant Raw := Add (F19, F21);
            F22     : constant Raw := F19 + F21;
            X23     : constant Real := 6.0 * A2;
            M23     : constant Real := 6.0 * A2;
            K23     : constant Boolean :=
              Step_Scale (6.0, 6.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W23     : constant Raw := Scl (6.0, T2);
            F23     : constant Raw := 6.0 * T2;
            X24     : constant Real := X23 * A3;
            M24     : constant Real := M23 * A3;
            K24     : constant Boolean :=
              Step_Product
                (X23,
                 A3,
                 F23,
                 T3,
                 M23,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208);
            W24     : constant Raw := Mul (F23, T3);
            F24     : constant Raw := F23 * T3;
            X25     : constant Real := X22 + X24;
            M25     : constant Real := M22 + M24;
            K25     : constant Boolean :=
              Step_Sum
                (X22, X24, F22, F24, M22, U_5, A_M963, 41.0, M24, U_2, A_M969, 6.0, P2, Cap_208, U_6, A_M961, 47.0);
            W25     : constant Raw := Add (F22, F24);
            F25     : constant Raw := F22 + F24;
            X26     : constant Real := X11 * X25;
            M26     : constant Real := M11 * M25;
            K26     : constant Boolean :=
              Step_Product
                (X11,
                 X25,
                 F11,
                 F25,
                 M11,
                 U_1,
                 A_M1075,
                 4.0,
                 P,
                 Cap_104,
                 M25,
                 U_6,
                 A_M961,
                 47.0,
                 P2,
                 Cap_208,
                 U_8,
                 A_M853,
                 188.0,
                 P3,
                 Cap_312);
            W26     : constant Raw := Mul (F11, F25);
            F26     : constant Raw := F11 * F25;
            X27     : constant Real := X10 + X26;
            M27     : constant Real := M10 + M26;
            K27     : constant Boolean :=
              Step_Sum
                (X10, X26, F10, F26, M10, U_5, A_M863, 11.0, M26, U_8, A_M853, 188.0, P3, Cap_312, U_9, A_M851, 199.0);
            W27     : constant Raw := Add (F10, F26);
            F27     : constant Raw := F10 + F26;
            X28     : constant Real := X1 * X27;
            M28     : constant Real := M1 * M27;
            K28     : constant Boolean :=
              Step_Product
                (X1,
                 X27,
                 F1,
                 F27,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M27,
                 U_9,
                 A_M851,
                 199.0,
                 P3,
                 Cap_312,
                 U_11,
                 A_M665,
                 199.0,
                 CP4,
                 Cap_496);
            W28     : constant Raw := Mul (F1, F27);
            F28     : constant Raw := F1 * F27;
            X29     : constant Real := X28 / 24.0;
            M29     : constant Real := M28 / 24.0;
            K29     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X28, F28, M28, U_11, A_M665, 199.0, CP4, Cap_496, U_12, A_M663, N_199_24);
            W29     : constant Raw := Quo (F28, 24.0);
            F29     : constant Raw := F28 / 24.0;
            Formula : constant Boolean := Model_7 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X29);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T2, Prev, F29, 7, X29, M29, U_12, A_M663, N_199_24);
            Whole   : constant Raw := Add (Prev, F29);
            Total   : constant Raw := Prev + F29;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
                 K26,
                 W26,
                 K27,
                 W27,
                 K28,
                 W28,
                 K29,
                 W29,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_7;

   function Model_8 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then I = C * X * A1 * (2.0 * (A1 * A1) + 3.0 * A1 * A2 + A1 * A3 + A2 * A2 + A2 * A3),
     Post => Model_8'Result and then I = Formulas.Velocity_Increment (Ex, 8, X);

   procedure Lemma_Stage_8 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X3      : constant Real := A1 * A1;
            M3      : constant Real := A1 * A1;
            K3      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (T1);
            F3      : constant Raw := T1**2;
            X4      : constant Real := 2.0 * X3;
            M4      : constant Real := 2.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W4      : constant Raw := Scl (2.0, F3);
            F4      : constant Raw := 2.0 * F3;
            X5      : constant Real := 3.0 * A1;
            M5      : constant Real := 3.0 * A1;
            K5      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W5      : constant Raw := Scl (3.0, T1);
            F5      : constant Raw := 3.0 * T1;
            X6      : constant Real := X5 * A2;
            M6      : constant Real := M5 * A2;
            K6      : constant Boolean :=
              Step_Product
                (X5,
                 A2,
                 F5,
                 T2,
                 M5,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W6      : constant Raw := Mul (F5, T2);
            F6      : constant Raw := F5 * T2;
            X7      : constant Real := X4 + X6;
            M7      : constant Real := M4 + M6;
            K7      : constant Boolean :=
              Step_Sum (X4, X6, F4, F6, M4, U_2, A_M1072, 2.0, M6, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W7      : constant Raw := Add (F4, F6);
            F7      : constant Raw := F4 + F6;
            X8      : constant Real := A1 * A3;
            M8      : constant Real := A1 * A3;
            K8      : constant Boolean :=
              Step_Product
                (A1,
                 A3,
                 T1,
                 T3,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208);
            W8      : constant Raw := Mul (T1, T3);
            F8      : constant Raw := T1 * T3;
            X9      : constant Real := X7 + X8;
            M9      : constant Real := M7 + M8;
            K9      : constant Boolean :=
              Step_Sum (X7, X8, F7, F8, M7, U_3, A_M967, 5.0, M8, U_1, A_M1075, 1.0, P2, Cap_208, U_4, A_M965, 6.0);
            W9      : constant Raw := Add (F7, F8);
            F9      : constant Raw := F7 + F8;
            X10     : constant Real := A2 * A2;
            M10     : constant Real := A2 * A2;
            K10     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W10     : constant Raw := Sqr (T2);
            F10     : constant Raw := T2**2;
            X11     : constant Real := X9 + X10;
            M11     : constant Real := M9 + M10;
            K11     : constant Boolean :=
              Step_Sum (X9, X10, F9, F10, M9, U_4, A_M965, 6.0, M10, U_1, A_M1075, 1.0, P2, Cap_208, U_5, A_M963, 7.0);
            W11     : constant Raw := Add (F9, F10);
            F11     : constant Raw := F9 + F10;
            X12     : constant Real := A2 * A3;
            M12     : constant Real := A2 * A3;
            K12     : constant Boolean :=
              Step_Product
                (A2,
                 A3,
                 T2,
                 T3,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208);
            W12     : constant Raw := Mul (T2, T3);
            F12     : constant Raw := T2 * T3;
            X13     : constant Real := X11 + X12;
            M13     : constant Real := M11 + M12;
            K13     : constant Boolean :=
              Step_Sum
                (X11, X12, F11, F12, M11, U_5, A_M963, 7.0, M12, U_1, A_M1075, 1.0, P2, Cap_208, U_6, A_M961, 8.0);
            W13     : constant Raw := Add (F11, F12);
            F13     : constant Raw := F11 + F12;
            X14     : constant Real := X2 * X13;
            M14     : constant Real := M2 * M13;
            K14     : constant Boolean :=
              Step_Product
                (X2,
                 X13,
                 F2,
                 F13,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M13,
                 U_6,
                 A_M961,
                 8.0,
                 P2,
                 Cap_208,
                 U_9,
                 A_M671,
                 8.0,
                 CP4,
                 Cap_496);
            W14     : constant Raw := Mul (F2, F13);
            F14     : constant Raw := F2 * F13;
            Formula : constant Boolean := Model_8 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X14);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F14, 8, X14, M14, U_9, A_M671, 8.0);
            Whole   : constant Raw := Add (Prev, F14);
            Total   : constant Raw := Prev + F14;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_8;

   function Model_9 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * (0.0 - X * X * X + 24.0 * A1 * (2.0 * (A1 * A1) + 3.0 * A1 * A2 + A1 * A3 + A2 * A2 + A2 * A3))
           / 24.0,
     Post => Model_9'Result and then I = Formulas.Velocity_Increment (Ex, 9, X);

   procedure Lemma_Stage_9 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_2, A_M969, 1.0, P3, Cap_312);
            F3      : constant Raw := -F2;
            X4      : constant Real := 24.0 * A1;
            M4      : constant Real := 24.0 * A1;
            K4      : constant Boolean :=
              Step_Scale (24.0, 24.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 24.0);
            W4      : constant Raw := Scl (24.0, T1);
            F4      : constant Raw := 24.0 * T1;
            X5      : constant Real := A1 * A1;
            M5      : constant Real := A1 * A1;
            K5      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W5      : constant Raw := Sqr (T1);
            F5      : constant Raw := T1**2;
            X6      : constant Real := 2.0 * X5;
            M6      : constant Real := 2.0 * M5;
            K6      : constant Boolean :=
              Step_Scale (2.0, 2.0, X5, F5, M5, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W6      : constant Raw := Scl (2.0, F5);
            F6      : constant Raw := 2.0 * F5;
            X7      : constant Real := 3.0 * A1;
            M7      : constant Real := 3.0 * A1;
            K7      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W7      : constant Raw := Scl (3.0, T1);
            F7      : constant Raw := 3.0 * T1;
            X8      : constant Real := X7 * A2;
            M8      : constant Real := M7 * A2;
            K8      : constant Boolean :=
              Step_Product
                (X7,
                 A2,
                 F7,
                 T2,
                 M7,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W8      : constant Raw := Mul (F7, T2);
            F8      : constant Raw := F7 * T2;
            X9      : constant Real := X6 + X8;
            M9      : constant Real := M6 + M8;
            K9      : constant Boolean :=
              Step_Sum (X6, X8, F6, F8, M6, U_2, A_M1072, 2.0, M8, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W9      : constant Raw := Add (F6, F8);
            F9      : constant Raw := F6 + F8;
            X10     : constant Real := A1 * A3;
            M10     : constant Real := A1 * A3;
            K10     : constant Boolean :=
              Step_Product
                (A1,
                 A3,
                 T1,
                 T3,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208);
            W10     : constant Raw := Mul (T1, T3);
            F10     : constant Raw := T1 * T3;
            X11     : constant Real := X9 + X10;
            M11     : constant Real := M9 + M10;
            K11     : constant Boolean :=
              Step_Sum (X9, X10, F9, F10, M9, U_3, A_M967, 5.0, M10, U_1, A_M1075, 1.0, P2, Cap_208, U_4, A_M965, 6.0);
            W11     : constant Raw := Add (F9, F10);
            F11     : constant Raw := F9 + F10;
            X12     : constant Real := A2 * A2;
            M12     : constant Real := A2 * A2;
            K12     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W12     : constant Raw := Sqr (T2);
            F12     : constant Raw := T2**2;
            X13     : constant Real := X11 + X12;
            M13     : constant Real := M11 + M12;
            K13     : constant Boolean :=
              Step_Sum
                (X11, X12, F11, F12, M11, U_4, A_M965, 6.0, M12, U_1, A_M1075, 1.0, P2, Cap_208, U_5, A_M963, 7.0);
            W13     : constant Raw := Add (F11, F12);
            F13     : constant Raw := F11 + F12;
            X14     : constant Real := A2 * A3;
            M14     : constant Real := A2 * A3;
            K14     : constant Boolean :=
              Step_Product
                (A2,
                 A3,
                 T2,
                 T3,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208);
            W14     : constant Raw := Mul (T2, T3);
            F14     : constant Raw := T2 * T3;
            X15     : constant Real := X13 + X14;
            M15     : constant Real := M13 + M14;
            K15     : constant Boolean :=
              Step_Sum
                (X13, X14, F13, F14, M13, U_5, A_M963, 7.0, M14, U_1, A_M1075, 1.0, P2, Cap_208, U_6, A_M961, 8.0);
            W15     : constant Raw := Add (F13, F14);
            F15     : constant Raw := F13 + F14;
            X16     : constant Real := X4 * X15;
            M16     : constant Real := M4 * M15;
            K16     : constant Boolean :=
              Step_Product
                (X4,
                 X15,
                 F4,
                 F15,
                 M4,
                 U_1,
                 A_M1075,
                 24.0,
                 P,
                 Cap_104,
                 M15,
                 U_6,
                 A_M961,
                 8.0,
                 P2,
                 Cap_208,
                 U_8,
                 A_M851,
                 192.0,
                 P3,
                 Cap_312);
            W16     : constant Raw := Mul (F4, F15);
            F16     : constant Raw := F4 * F15;
            X17     : constant Real := X3 + X16;
            M17     : constant Real := M3 + M16;
            K17     : constant Boolean :=
              Step_Sum
                (X3, X16, F3, F16, M3, U_2, A_M969, 1.0, M16, U_8, A_M851, 192.0, P3, Cap_312, U_9, A_M849, 193.0);
            W17     : constant Raw := Add (F3, F16);
            F17     : constant Raw := F3 + F16;
            X18     : constant Real := X1 * X17;
            M18     : constant Real := M1 * M17;
            K18     : constant Boolean :=
              Step_Product
                (X1,
                 X17,
                 F1,
                 F17,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M17,
                 U_9,
                 A_M849,
                 193.0,
                 P3,
                 Cap_312,
                 U_11,
                 A_M663,
                 193.0,
                 CP4,
                 Cap_496);
            W18     : constant Raw := Mul (F1, F17);
            F18     : constant Raw := F1 * F17;
            X19     : constant Real := X18 / 24.0;
            M19     : constant Real := M18 / 24.0;
            K19     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X18, F18, M18, U_11, A_M663, 193.0, CP4, Cap_496, U_12, A_M661, N_193_24);
            W19     : constant Raw := Quo (F18, 24.0);
            F19     : constant Raw := F18 / 24.0;
            Formula : constant Boolean := Model_9 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X19);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T4, Prev, F19, 9, X19, M19, U_12, A_M661, N_193_24);
            Whole   : constant Raw := Add (Prev, F19);
            Total   : constant Raw := Prev + F19;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_9;

   function Model_10 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * A1
           * (0.0 - 2.0 * (X * X) - 3.0 * X * A1 + 22.0 * (A1 * A1) + 36.0 * A1 * A2 + 12.0 * A1 * A3
              + 12.0 * (A2 * A2)
              + 12.0 * A2 * A3)
           / 12.0,
     Post => Model_10'Result and then I = Formulas.Velocity_Increment (Ex, 10, X);

   procedure Lemma_Stage_10 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 2.0 * X3;
            M4      : constant Real := 2.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W4      : constant Raw := Scl (2.0, F3);
            F4      : constant Raw := 2.0 * F3;
            X5      : constant Real := 0.0 - X4;
            M5      : constant Real := M4;
            K5      : constant Boolean := Step_Negation (X4, F4, M4, U_2, A_M1072, 2.0, P2, Cap_208);
            F5      : constant Raw := -F4;
            X6      : constant Real := 3.0 * X;
            M6      : constant Real := 3.0 * X;
            K6      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W6      : constant Raw := Scl (3.0, DT);
            F6      : constant Raw := 3.0 * DT;
            X7      : constant Real := X6 * A1;
            M7      : constant Real := M6 * A1;
            K7      : constant Boolean :=
              Step_Product
                (X6,
                 A1,
                 F6,
                 T1,
                 M6,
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
            W7      : constant Raw := Mul (F6, T1);
            F7      : constant Raw := F6 * T1;
            X8      : constant Real := X5 - X7;
            M8      : constant Real := M5 + M7;
            K8      : constant Boolean :=
              Step_Difference
                (X5, X7, F5, F7, M5, U_2, A_M1072, 2.0, M7, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W8      : constant Raw := Sub (F5, F7);
            F8      : constant Raw := F5 - F7;
            X9      : constant Real := A1 * A1;
            M9      : constant Real := A1 * A1;
            K9      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W9      : constant Raw := Sqr (T1);
            F9      : constant Raw := T1**2;
            X10     : constant Real := 22.0 * X9;
            M10     : constant Real := 22.0 * M9;
            K10     : constant Boolean :=
              Step_Scale (22.0, 22.0, X9, F9, M9, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1069, 22.0);
            W10     : constant Raw := Scl (22.0, F9);
            F10     : constant Raw := 22.0 * F9;
            X11     : constant Real := X8 + X10;
            M11     : constant Real := M8 + M10;
            K11     : constant Boolean :=
              Step_Sum
                (X8, X10, F8, F10, M8, U_3, A_M967, 5.0, M10, U_2, A_M1069, 22.0, P2, Cap_208, U_4, A_M965, 27.0);
            W11     : constant Raw := Add (F8, F10);
            F11     : constant Raw := F8 + F10;
            X12     : constant Real := 36.0 * A1;
            M12     : constant Real := 36.0 * A1;
            K12     : constant Boolean :=
              Step_Scale (36.0, 36.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 36.0);
            W12     : constant Raw := Scl (36.0, T1);
            F12     : constant Raw := 36.0 * T1;
            X13     : constant Real := X12 * A2;
            M13     : constant Real := M12 * A2;
            K13     : constant Boolean :=
              Step_Product
                (X12,
                 A2,
                 F12,
                 T2,
                 M12,
                 U_1,
                 A_M1075,
                 36.0,
                 P,
                 Cap_104,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 36.0,
                 P2,
                 Cap_208);
            W13     : constant Raw := Mul (F12, T2);
            F13     : constant Raw := F12 * T2;
            X14     : constant Real := X11 + X13;
            M14     : constant Real := M11 + M13;
            K14     : constant Boolean :=
              Step_Sum
                (X11, X13, F11, F13, M11, U_4, A_M965, 27.0, M13, U_2, A_M969, 36.0, P2, Cap_208, U_5, A_M963, 63.0);
            W14     : constant Raw := Add (F11, F13);
            F14     : constant Raw := F11 + F13;
            X15     : constant Real := 12.0 * A1;
            M15     : constant Real := 12.0 * A1;
            K15     : constant Boolean :=
              Step_Scale (12.0, 12.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W15     : constant Raw := Scl (12.0, T1);
            F15     : constant Raw := 12.0 * T1;
            X16     : constant Real := X15 * A3;
            M16     : constant Real := M15 * A3;
            K16     : constant Boolean :=
              Step_Product
                (X15,
                 A3,
                 F15,
                 T3,
                 M15,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208);
            W16     : constant Raw := Mul (F15, T3);
            F16     : constant Raw := F15 * T3;
            X17     : constant Real := X14 + X16;
            M17     : constant Real := M14 + M16;
            K17     : constant Boolean :=
              Step_Sum
                (X14, X16, F14, F16, M14, U_5, A_M963, 63.0, M16, U_2, A_M969, 12.0, P2, Cap_208, U_6, A_M961, 75.0);
            W17     : constant Raw := Add (F14, F16);
            F17     : constant Raw := F14 + F16;
            X18     : constant Real := A2 * A2;
            M18     : constant Real := A2 * A2;
            K18     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W18     : constant Raw := Sqr (T2);
            F18     : constant Raw := T2**2;
            X19     : constant Real := 12.0 * X18;
            M19     : constant Real := 12.0 * M18;
            K19     : constant Boolean :=
              Step_Scale (12.0, 12.0, X18, F18, M18, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1070, 12.0);
            W19     : constant Raw := Scl (12.0, F18);
            F19     : constant Raw := 12.0 * F18;
            X20     : constant Real := X17 + X19;
            M20     : constant Real := M17 + M19;
            K20     : constant Boolean :=
              Step_Sum
                (X17, X19, F17, F19, M17, U_6, A_M961, 75.0, M19, U_2, A_M1070, 12.0, P2, Cap_208, U_7, A_M959, 87.0);
            W20     : constant Raw := Add (F17, F19);
            F20     : constant Raw := F17 + F19;
            X21     : constant Real := 12.0 * A2;
            M21     : constant Real := 12.0 * A2;
            K21     : constant Boolean :=
              Step_Scale (12.0, 12.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W21     : constant Raw := Scl (12.0, T2);
            F21     : constant Raw := 12.0 * T2;
            X22     : constant Real := X21 * A3;
            M22     : constant Real := M21 * A3;
            K22     : constant Boolean :=
              Step_Product
                (X21,
                 A3,
                 F21,
                 T3,
                 M21,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208);
            W22     : constant Raw := Mul (F21, T3);
            F22     : constant Raw := F21 * T3;
            X23     : constant Real := X20 + X22;
            M23     : constant Real := M20 + M22;
            K23     : constant Boolean :=
              Step_Sum
                (X20, X22, F20, F22, M20, U_7, A_M959, 87.0, M22, U_2, A_M969, 12.0, P2, Cap_208, U_8, A_M957, 99.0);
            W23     : constant Raw := Add (F20, F22);
            F23     : constant Raw := F20 + F22;
            X24     : constant Real := X2 * X23;
            M24     : constant Real := M2 * M23;
            K24     : constant Boolean :=
              Step_Product
                (X2,
                 X23,
                 F2,
                 F23,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M23,
                 U_8,
                 A_M957,
                 99.0,
                 P2,
                 Cap_208,
                 U_11,
                 A_M667,
                 99.0,
                 CP4,
                 Cap_496);
            W24     : constant Raw := Mul (F2, F23);
            F24     : constant Raw := F2 * F23;
            X25     : constant Real := X24 / 12.0;
            M25     : constant Real := M24 / 12.0;
            K25     : constant Boolean :=
              Step_Quotient (12.0, 12.0, X24, F24, M24, U_11, A_M667, 99.0, CP4, Cap_496, U_12, A_M665, N_33_4);
            W25     : constant Raw := Quo (F24, 12.0);
            F25     : constant Raw := F24 / 12.0;
            Formula : constant Boolean := Model_10 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X25);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F25, 10, X25, M25, U_12, A_M665, N_33_4);
            Whole   : constant Raw := Add (Prev, F25);
            Total   : constant Raw := Prev + F25;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_10;

   function Model_11 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * (X * X * X - 4.0 * (X * X) * A1 - 6.0 * X * A1 * (A1 + 2.0 * A2)
              + 4.0 * A1 * (11.0 * (A1 * A1) + 15.0 * A1 * A2 + 6.0 * A1 * A3 + 3.0 * (A2 * A2) + 6.0 * A2 * A3))
           / 24.0,
     Post => Model_11'Result and then I = Formulas.Velocity_Increment (Ex, 11, X);

   procedure Lemma_Stage_11 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 4.0 * X3;
            M4      : constant Real := 4.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (4.0, 4.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 4.0);
            W4      : constant Raw := Scl (4.0, F3);
            F4      : constant Raw := 4.0 * F3;
            X5      : constant Real := X4 * A1;
            M5      : constant Real := M4 * A1;
            K5      : constant Boolean :=
              Step_Product
                (X4,
                 A1,
                 F4,
                 T1,
                 M4,
                 U_2,
                 A_M1071,
                 4.0,
                 P2,
                 Cap_208,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M965,
                 4.0,
                 P3,
                 Cap_312);
            W5      : constant Raw := Mul (F4, T1);
            F5      : constant Raw := F4 * T1;
            X6      : constant Real := X2 - X5;
            M6      : constant Real := M2 + M5;
            K6      : constant Boolean :=
              Step_Difference
                (X2, X5, F2, F5, M2, U_2, A_M969, 1.0, M5, U_3, A_M965, 4.0, P3, Cap_312, U_4, A_M963, 5.0);
            W6      : constant Raw := Sub (F2, F5);
            F6      : constant Raw := F2 - F5;
            X7      : constant Real := 6.0 * X;
            M7      : constant Real := 6.0 * X;
            K7      : constant Boolean :=
              Step_Scale (6.0, 6.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W7      : constant Raw := Scl (6.0, DT);
            F7      : constant Raw := 6.0 * DT;
            X8      : constant Real := X7 * A1;
            M8      : constant Real := M7 * A1;
            K8      : constant Boolean :=
              Step_Product
                (X7,
                 A1,
                 F7,
                 T1,
                 M7,
                 U_1,
                 A_M1075,
                 6.0,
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
                 6.0,
                 P2,
                 Cap_208);
            W8      : constant Raw := Mul (F7, T1);
            F8      : constant Raw := F7 * T1;
            X9      : constant Real := 2.0 * A2;
            M9      : constant Real := 2.0 * A2;
            K9      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W9      : constant Raw := Scl (2.0, T2);
            F9      : constant Raw := 2.0 * T2;
            X10     : constant Real := A1 + X9;
            M10     : constant Real := A1 + M9;
            K10     : constant Boolean :=
              Step_Sum (A1, X9, T1, F9, A1, 0.0, 0.0, 1.0, M9, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W10     : constant Raw := Add (T1, F9);
            F10     : constant Raw := T1 + F9;
            X11     : constant Real := X8 * X10;
            M11     : constant Real := M8 * M10;
            K11     : constant Boolean :=
              Step_Product
                (X8,
                 X10,
                 F8,
                 F10,
                 M8,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208,
                 M10,
                 U_2,
                 A_M1073,
                 3.0,
                 P,
                 Cap_104,
                 U_5,
                 A_M860,
                 18.0,
                 P3,
                 Cap_312);
            W11     : constant Raw := Mul (F8, F10);
            F11     : constant Raw := F8 * F10;
            X12     : constant Real := X6 - X11;
            M12     : constant Real := M6 + M11;
            K12     : constant Boolean :=
              Step_Difference
                (X6, X11, F6, F11, M6, U_4, A_M963, 5.0, M11, U_5, A_M860, 18.0, P3, Cap_312, U_6, A_M858, 23.0);
            W12     : constant Raw := Sub (F6, F11);
            F12     : constant Raw := F6 - F11;
            X13     : constant Real := 4.0 * A1;
            M13     : constant Real := 4.0 * A1;
            K13     : constant Boolean :=
              Step_Scale (4.0, 4.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 4.0);
            W13     : constant Raw := Scl (4.0, T1);
            F13     : constant Raw := 4.0 * T1;
            X14     : constant Real := A1 * A1;
            M14     : constant Real := A1 * A1;
            K14     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W14     : constant Raw := Sqr (T1);
            F14     : constant Raw := T1**2;
            X15     : constant Real := 11.0 * X14;
            M15     : constant Real := 11.0 * M14;
            K15     : constant Boolean :=
              Step_Scale (11.0, 11.0, X14, F14, M14, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1070, 11.0);
            W15     : constant Raw := Scl (11.0, F14);
            F15     : constant Raw := 11.0 * F14;
            X16     : constant Real := 15.0 * A1;
            M16     : constant Real := 15.0 * A1;
            K16     : constant Boolean :=
              Step_Scale (15.0, 15.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 15.0);
            W16     : constant Raw := Scl (15.0, T1);
            F16     : constant Raw := 15.0 * T1;
            X17     : constant Real := X16 * A2;
            M17     : constant Real := M16 * A2;
            K17     : constant Boolean :=
              Step_Product
                (X16,
                 A2,
                 F16,
                 T2,
                 M16,
                 U_1,
                 A_M1075,
                 15.0,
                 P,
                 Cap_104,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 15.0,
                 P2,
                 Cap_208);
            W17     : constant Raw := Mul (F16, T2);
            F17     : constant Raw := F16 * T2;
            X18     : constant Real := X15 + X17;
            M18     : constant Real := M15 + M17;
            K18     : constant Boolean :=
              Step_Sum
                (X15, X17, F15, F17, M15, U_2, A_M1070, 11.0, M17, U_2, A_M969, 15.0, P2, Cap_208, U_3, A_M967, 26.0);
            W18     : constant Raw := Add (F15, F17);
            F18     : constant Raw := F15 + F17;
            X19     : constant Real := 6.0 * A1;
            M19     : constant Real := 6.0 * A1;
            K19     : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W19     : constant Raw := Scl (6.0, T1);
            F19     : constant Raw := 6.0 * T1;
            X20     : constant Real := X19 * A3;
            M20     : constant Real := M19 * A3;
            K20     : constant Boolean :=
              Step_Product
                (X19,
                 A3,
                 F19,
                 T3,
                 M19,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208);
            W20     : constant Raw := Mul (F19, T3);
            F20     : constant Raw := F19 * T3;
            X21     : constant Real := X18 + X20;
            M21     : constant Real := M18 + M20;
            K21     : constant Boolean :=
              Step_Sum
                (X18, X20, F18, F20, M18, U_3, A_M967, 26.0, M20, U_2, A_M969, 6.0, P2, Cap_208, U_4, A_M965, 32.0);
            W21     : constant Raw := Add (F18, F20);
            F21     : constant Raw := F18 + F20;
            X22     : constant Real := A2 * A2;
            M22     : constant Real := A2 * A2;
            K22     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W22     : constant Raw := Sqr (T2);
            F22     : constant Raw := T2**2;
            X23     : constant Real := 3.0 * X22;
            M23     : constant Real := 3.0 * M22;
            K23     : constant Boolean :=
              Step_Scale (3.0, 3.0, X22, F22, M22, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 3.0);
            W23     : constant Raw := Scl (3.0, F22);
            F23     : constant Raw := 3.0 * F22;
            X24     : constant Real := X21 + X23;
            M24     : constant Real := M21 + M23;
            K24     : constant Boolean :=
              Step_Sum
                (X21, X23, F21, F23, M21, U_4, A_M965, 32.0, M23, U_2, A_M1072, 3.0, P2, Cap_208, U_5, A_M963, 35.0);
            W24     : constant Raw := Add (F21, F23);
            F24     : constant Raw := F21 + F23;
            X25     : constant Real := 6.0 * A2;
            M25     : constant Real := 6.0 * A2;
            K25     : constant Boolean :=
              Step_Scale (6.0, 6.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W25     : constant Raw := Scl (6.0, T2);
            F25     : constant Raw := 6.0 * T2;
            X26     : constant Real := X25 * A3;
            M26     : constant Real := M25 * A3;
            K26     : constant Boolean :=
              Step_Product
                (X25,
                 A3,
                 F25,
                 T3,
                 M25,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208);
            W26     : constant Raw := Mul (F25, T3);
            F26     : constant Raw := F25 * T3;
            X27     : constant Real := X24 + X26;
            M27     : constant Real := M24 + M26;
            K27     : constant Boolean :=
              Step_Sum
                (X24, X26, F24, F26, M24, U_5, A_M963, 35.0, M26, U_2, A_M969, 6.0, P2, Cap_208, U_6, A_M961, 41.0);
            W27     : constant Raw := Add (F24, F26);
            F27     : constant Raw := F24 + F26;
            X28     : constant Real := X13 * X27;
            M28     : constant Real := M13 * M27;
            K28     : constant Boolean :=
              Step_Product
                (X13,
                 X27,
                 F13,
                 F27,
                 M13,
                 U_1,
                 A_M1075,
                 4.0,
                 P,
                 Cap_104,
                 M27,
                 U_6,
                 A_M961,
                 41.0,
                 P2,
                 Cap_208,
                 U_8,
                 A_M853,
                 164.0,
                 P3,
                 Cap_312);
            W28     : constant Raw := Mul (F13, F27);
            F28     : constant Raw := F13 * F27;
            X29     : constant Real := X12 + X28;
            M29     : constant Real := M12 + M28;
            K29     : constant Boolean :=
              Step_Sum
                (X12, X28, F12, F28, M12, U_6, A_M858, 23.0, M28, U_8, A_M853, 164.0, P3, Cap_312, U_9, A_M851, 187.0);
            W29     : constant Raw := Add (F12, F28);
            F29     : constant Raw := F12 + F28;
            X30     : constant Real := X1 * X29;
            M30     : constant Real := M1 * M29;
            K30     : constant Boolean :=
              Step_Product
                (X1,
                 X29,
                 F1,
                 F29,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M29,
                 U_9,
                 A_M851,
                 187.0,
                 P3,
                 Cap_312,
                 U_11,
                 A_M665,
                 187.0,
                 CP4,
                 Cap_496);
            W30     : constant Raw := Mul (F1, F29);
            F30     : constant Raw := F1 * F29;
            X31     : constant Real := X30 / 24.0;
            M31     : constant Real := M30 / 24.0;
            K31     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X30, F30, M30, U_11, A_M665, 187.0, CP4, Cap_496, U_12, A_M663, N_187_24);
            W31     : constant Raw := Quo (F30, 24.0);
            F31     : constant Raw := F30 / 24.0;
            Formula : constant Boolean := Model_11 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X31);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T2, Prev, F31, 11, X31, M31, U_12, A_M663, N_187_24);
            Whole   : constant Raw := Add (Prev, F31);
            Total   : constant Raw := Prev + F31;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 K22,
                 W22,
                 K23,
                 W23,
                 K24,
                 W24,
                 K25,
                 W25,
                 K26,
                 W26,
                 K27,
                 W27,
                 K28,
                 W28,
                 K29,
                 W29,
                 K30,
                 W30,
                 K31,
                 W31,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_11;

   function Model_12 (Ex : Ramp; C, A1, A2, A3, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then Ex.T3 = A3
       and then
         I
         = C
           * X
           * A1
           * (0.0 - X * (A1 + A2) + 2.0 * (A1 * A1) + 3.0 * A1 * A2 + 2.0 * A1 * A3 + A2 * A2 + 2.0 * A2 * A3)
           / 2.0,
     Post => Model_12'Result and then I = Formulas.Velocity_Increment (Ex, 12, X);

   procedure Lemma_Stage_12 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            A2      : constant Real := R (T2);
            A3      : constant Real := R (T3);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X4      : constant Real := X * X3;
            M4      : constant Real := X * M3;
            K4      : constant Boolean :=
              Step_Product
                (X,
                 X3,
                 DT,
                 F3,
                 X,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 M3,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W4      : constant Raw := Mul (DT, F3);
            F4      : constant Raw := DT * F3;
            X5      : constant Real := 0.0 - X4;
            M5      : constant Real := M4;
            K5      : constant Boolean := Step_Negation (X4, F4, M4, U_2, A_M969, 2.0, P2, Cap_208);
            F5      : constant Raw := -F4;
            X6      : constant Real := A1 * A1;
            M6      : constant Real := A1 * A1;
            K6      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W6      : constant Raw := Sqr (T1);
            F6      : constant Raw := T1**2;
            X7      : constant Real := 2.0 * X6;
            M7      : constant Real := 2.0 * M6;
            K7      : constant Boolean :=
              Step_Scale (2.0, 2.0, X6, F6, M6, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W7      : constant Raw := Scl (2.0, F6);
            F7      : constant Raw := 2.0 * F6;
            X8      : constant Real := X5 + X7;
            M8      : constant Real := M5 + M7;
            K8      : constant Boolean :=
              Step_Sum (X5, X7, F5, F7, M5, U_2, A_M969, 2.0, M7, U_2, A_M1072, 2.0, P2, Cap_208, U_3, A_M967, 4.0);
            W8      : constant Raw := Add (F5, F7);
            F8      : constant Raw := F5 + F7;
            X9      : constant Real := 3.0 * A1;
            M9      : constant Real := 3.0 * A1;
            K9      : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W9      : constant Raw := Scl (3.0, T1);
            F9      : constant Raw := 3.0 * T1;
            X10     : constant Real := X9 * A2;
            M10     : constant Real := M9 * A2;
            K10     : constant Boolean :=
              Step_Product
                (X9,
                 A2,
                 F9,
                 T2,
                 M9,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W10     : constant Raw := Mul (F9, T2);
            F10     : constant Raw := F9 * T2;
            X11     : constant Real := X8 + X10;
            M11     : constant Real := M8 + M10;
            K11     : constant Boolean :=
              Step_Sum (X8, X10, F8, F10, M8, U_3, A_M967, 4.0, M10, U_2, A_M969, 3.0, P2, Cap_208, U_4, A_M965, 7.0);
            W11     : constant Raw := Add (F8, F10);
            F11     : constant Raw := F8 + F10;
            X12     : constant Real := 2.0 * A1;
            M12     : constant Real := 2.0 * A1;
            K12     : constant Boolean :=
              Step_Scale (2.0, 2.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W12     : constant Raw := Scl (2.0, T1);
            F12     : constant Raw := 2.0 * T1;
            X13     : constant Real := X12 * A3;
            M13     : constant Real := M12 * A3;
            K13     : constant Boolean :=
              Step_Product
                (X12,
                 A3,
                 F12,
                 T3,
                 M12,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W13     : constant Raw := Mul (F12, T3);
            F13     : constant Raw := F12 * T3;
            X14     : constant Real := X11 + X13;
            M14     : constant Real := M11 + M13;
            K14     : constant Boolean :=
              Step_Sum
                (X11, X13, F11, F13, M11, U_4, A_M965, 7.0, M13, U_2, A_M969, 2.0, P2, Cap_208, U_5, A_M963, 9.0);
            W14     : constant Raw := Add (F11, F13);
            F14     : constant Raw := F11 + F13;
            X15     : constant Real := A2 * A2;
            M15     : constant Real := A2 * A2;
            K15     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W15     : constant Raw := Sqr (T2);
            F15     : constant Raw := T2**2;
            X16     : constant Real := X14 + X15;
            M16     : constant Real := M14 + M15;
            K16     : constant Boolean :=
              Step_Sum
                (X14, X15, F14, F15, M14, U_5, A_M963, 9.0, M15, U_1, A_M1075, 1.0, P2, Cap_208, U_6, A_M961, 10.0);
            W16     : constant Raw := Add (F14, F15);
            F16     : constant Raw := F14 + F15;
            X17     : constant Real := 2.0 * A2;
            M17     : constant Real := 2.0 * A2;
            K17     : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W17     : constant Raw := Scl (2.0, T2);
            F17     : constant Raw := 2.0 * T2;
            X18     : constant Real := X17 * A3;
            M18     : constant Real := M17 * A3;
            K18     : constant Boolean :=
              Step_Product
                (X17,
                 A3,
                 F17,
                 T3,
                 M17,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 A3,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 2.0,
                 P2,
                 Cap_208);
            W18     : constant Raw := Mul (F17, T3);
            F18     : constant Raw := F17 * T3;
            X19     : constant Real := X16 + X18;
            M19     : constant Real := M16 + M18;
            K19     : constant Boolean :=
              Step_Sum
                (X16, X18, F16, F18, M16, U_6, A_M961, 10.0, M18, U_2, A_M969, 2.0, P2, Cap_208, U_7, A_M959, 12.0);
            W19     : constant Raw := Add (F16, F18);
            F19     : constant Raw := F16 + F18;
            X20     : constant Real := X2 * X19;
            M20     : constant Real := M2 * M19;
            K20     : constant Boolean :=
              Step_Product
                (X2,
                 X19,
                 F2,
                 F19,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M19,
                 U_7,
                 A_M959,
                 12.0,
                 P2,
                 Cap_208,
                 U_10,
                 A_M669,
                 12.0,
                 CP4,
                 Cap_496);
            W20     : constant Raw := Mul (F2, F19);
            F20     : constant Raw := F2 * F19;
            X21     : constant Real := X20 / 2.0;
            M21     : constant Real := M20 / 2.0;
            K21     : constant Boolean :=
              Step_Quotient (2.0, 2.0, X20, F20, M20, U_10, A_M669, 12.0, CP4, Cap_496, U_11, A_M667, 6.0);
            W21     : constant Raw := Quo (F20, 2.0);
            F21     : constant Raw := F20 / 2.0;
            Formula : constant Boolean := Model_12 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, A3, X, X21);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F21, 12, X21, M21, U_11, A_M667, 6.0);
            Whole   : constant Raw := Add (Prev, F21);
            Total   : constant Raw := Prev + F21;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
                 K21,
                 W21,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_12;

   function Model_13 (Ex : Ramp; C, A1, A2, X, I : Real) return Boolean
   is (True)
   with
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then
         I
         = C
           * X
           * (X * X * X - 12.0 * X * A1 * (A1 + A2) + 12.0 * A1 * (2.0 * (A1 * A1) + 3.0 * A1 * A2 + A2 * A2))
           / 24.0,
     Post => Model_13'Result and then I = Formulas.Velocity_Increment (Ex, 13, X);

   procedure Lemma_Stage_13 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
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
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := 12.0 * X;
            M3      : constant Real := 12.0 * X;
            K3      : constant Boolean :=
              Step_Scale (12.0, 12.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W3      : constant Raw := Scl (12.0, DT);
            F3      : constant Raw := 12.0 * DT;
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
                 12.0,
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
                 12.0,
                 P2,
                 Cap_208);
            W4      : constant Raw := Mul (F3, T1);
            F4      : constant Raw := F3 * T1;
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
                 U_2,
                 A_M969,
                 12.0,
                 P2,
                 Cap_208,
                 M5,
                 U_1,
                 A_M1075,
                 2.0,
                 P,
                 Cap_104,
                 U_4,
                 A_M861,
                 24.0,
                 P3,
                 Cap_312);
            W6      : constant Raw := Mul (F4, F5);
            F6      : constant Raw := F4 * F5;
            X7      : constant Real := X2 - X6;
            M7      : constant Real := M2 + M6;
            K7      : constant Boolean :=
              Step_Difference
                (X2, X6, F2, F6, M2, U_2, A_M969, 1.0, M6, U_4, A_M861, 24.0, P3, Cap_312, U_5, A_M859, 25.0);
            W7      : constant Raw := Sub (F2, F6);
            F7      : constant Raw := F2 - F6;
            X8      : constant Real := 12.0 * A1;
            M8      : constant Real := 12.0 * A1;
            K8      : constant Boolean :=
              Step_Scale (12.0, 12.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 12.0);
            W8      : constant Raw := Scl (12.0, T1);
            F8      : constant Raw := 12.0 * T1;
            X9      : constant Real := A1 * A1;
            M9      : constant Real := A1 * A1;
            K9      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W9      : constant Raw := Sqr (T1);
            F9      : constant Raw := T1**2;
            X10     : constant Real := 2.0 * X9;
            M10     : constant Real := 2.0 * M9;
            K10     : constant Boolean :=
              Step_Scale (2.0, 2.0, X9, F9, M9, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W10     : constant Raw := Scl (2.0, F9);
            F10     : constant Raw := 2.0 * F9;
            X11     : constant Real := 3.0 * A1;
            M11     : constant Real := 3.0 * A1;
            K11     : constant Boolean :=
              Step_Scale (3.0, 3.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W11     : constant Raw := Scl (3.0, T1);
            F11     : constant Raw := 3.0 * T1;
            X12     : constant Real := X11 * A2;
            M12     : constant Real := M11 * A2;
            K12     : constant Boolean :=
              Step_Product
                (X11,
                 A2,
                 F11,
                 T2,
                 M11,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 A2,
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
            W12     : constant Raw := Mul (F11, T2);
            F12     : constant Raw := F11 * T2;
            X13     : constant Real := X10 + X12;
            M13     : constant Real := M10 + M12;
            K13     : constant Boolean :=
              Step_Sum
                (X10, X12, F10, F12, M10, U_2, A_M1072, 2.0, M12, U_2, A_M969, 3.0, P2, Cap_208, U_3, A_M967, 5.0);
            W13     : constant Raw := Add (F10, F12);
            F13     : constant Raw := F10 + F12;
            X14     : constant Real := A2 * A2;
            M14     : constant Real := A2 * A2;
            K14     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W14     : constant Raw := Sqr (T2);
            F14     : constant Raw := T2**2;
            X15     : constant Real := X13 + X14;
            M15     : constant Real := M13 + M14;
            K15     : constant Boolean :=
              Step_Sum
                (X13, X14, F13, F14, M13, U_3, A_M967, 5.0, M14, U_1, A_M1075, 1.0, P2, Cap_208, U_4, A_M965, 6.0);
            W15     : constant Raw := Add (F13, F14);
            F15     : constant Raw := F13 + F14;
            X16     : constant Real := X8 * X15;
            M16     : constant Real := M8 * M15;
            K16     : constant Boolean :=
              Step_Product
                (X8,
                 X15,
                 F8,
                 F15,
                 M8,
                 U_1,
                 A_M1075,
                 12.0,
                 P,
                 Cap_104,
                 M15,
                 U_4,
                 A_M965,
                 6.0,
                 P2,
                 Cap_208,
                 U_6,
                 A_M856,
                 72.0,
                 P3,
                 Cap_312);
            W16     : constant Raw := Mul (F8, F15);
            F16     : constant Raw := F8 * F15;
            X17     : constant Real := X7 + X16;
            M17     : constant Real := M7 + M16;
            K17     : constant Boolean :=
              Step_Sum
                (X7, X16, F7, F16, M7, U_5, A_M859, 25.0, M16, U_6, A_M856, 72.0, P3, Cap_312, U_7, A_M854, 97.0);
            W17     : constant Raw := Add (F7, F16);
            F17     : constant Raw := F7 + F16;
            X18     : constant Real := X1 * X17;
            M18     : constant Real := M1 * M17;
            K18     : constant Boolean :=
              Step_Product
                (X1,
                 X17,
                 F1,
                 F17,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M17,
                 U_7,
                 A_M854,
                 97.0,
                 P3,
                 Cap_312,
                 U_9,
                 A_M668,
                 97.0,
                 CP4,
                 Cap_496);
            W18     : constant Raw := Mul (F1, F17);
            F18     : constant Raw := F1 * F17;
            X19     : constant Real := X18 / 24.0;
            M19     : constant Real := M18 / 24.0;
            K19     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X18, F18, M18, U_9, A_M668, 97.0, CP4, Cap_496, U_10, A_M666, N_97_24);
            W19     : constant Raw := Quo (F18, 24.0);
            F19     : constant Raw := F18 / 24.0;
            Formula : constant Boolean := Model_13 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, X, X19);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T3, Prev, F19, 13, X19, M19, U_10, A_M666, N_97_24);
            Whole   : constant Raw := Add (Prev, F19);
            Total   : constant Raw := Prev + F19;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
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
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then Ex.T2 = A2
       and then
         I
         = C
           * X
           * A1
           * (2.0 * (X * X) - 3.0 * X * (A1 + 2.0 * A2) + 2.0 * (A1 * A1) + 6.0 * A1 * A2 + 6.0 * (A2 * A2))
           / 12.0,
     Post => Model_14'Result and then I = Formulas.Velocity_Increment (Ex, 14, X);

   procedure Lemma_Stage_14 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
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
            CP2     : constant Real := AC * (P * P);
            CP4     : constant Real := AC * (P * P * P * P);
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
            X3      : constant Real := X * X;
            M3      : constant Real := X * X;
            K3      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W3      : constant Raw := Sqr (DT);
            F3      : constant Raw := DT**2;
            X4      : constant Real := 2.0 * X3;
            M4      : constant Real := 2.0 * M3;
            K4      : constant Boolean :=
              Step_Scale (2.0, 2.0, X3, F3, M3, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W4      : constant Raw := Scl (2.0, F3);
            F4      : constant Raw := 2.0 * F3;
            X5      : constant Real := 3.0 * X;
            M5      : constant Real := 3.0 * X;
            K5      : constant Boolean :=
              Step_Scale (3.0, 3.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 3.0);
            W5      : constant Raw := Scl (3.0, DT);
            F5      : constant Raw := 3.0 * DT;
            X6      : constant Real := 2.0 * A2;
            M6      : constant Real := 2.0 * A2;
            K6      : constant Boolean :=
              Step_Scale (2.0, 2.0, A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 2.0);
            W6      : constant Raw := Scl (2.0, T2);
            F6      : constant Raw := 2.0 * T2;
            X7      : constant Real := A1 + X6;
            M7      : constant Real := A1 + M6;
            K7      : constant Boolean :=
              Step_Sum (A1, X6, T1, F6, A1, 0.0, 0.0, 1.0, M6, U_1, A_M1075, 2.0, P, Cap_104, U_2, A_M1073, 3.0);
            W7      : constant Raw := Add (T1, F6);
            F7      : constant Raw := T1 + F6;
            X8      : constant Real := X5 * X7;
            M8      : constant Real := M5 * M7;
            K8      : constant Boolean :=
              Step_Product
                (X5,
                 X7,
                 F5,
                 F7,
                 M5,
                 U_1,
                 A_M1075,
                 3.0,
                 P,
                 Cap_104,
                 M7,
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
            W8      : constant Raw := Mul (F5, F7);
            F8      : constant Raw := F5 * F7;
            X9      : constant Real := X4 - X8;
            M9      : constant Real := M4 + M8;
            K9      : constant Boolean :=
              Step_Difference
                (X4, X8, F4, F8, M4, U_2, A_M1072, 2.0, M8, U_4, A_M966, 9.0, P2, Cap_208, U_5, A_M964, 11.0);
            W9      : constant Raw := Sub (F4, F8);
            F9      : constant Raw := F4 - F8;
            X10     : constant Real := A1 * A1;
            M10     : constant Real := A1 * A1;
            K10     : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W10     : constant Raw := Sqr (T1);
            F10     : constant Raw := T1**2;
            X11     : constant Real := 2.0 * X10;
            M11     : constant Real := 2.0 * M10;
            K11     : constant Boolean :=
              Step_Scale (2.0, 2.0, X10, F10, M10, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1072, 2.0);
            W11     : constant Raw := Scl (2.0, F10);
            F11     : constant Raw := 2.0 * F10;
            X12     : constant Real := X9 + X11;
            M12     : constant Real := M9 + M11;
            K12     : constant Boolean :=
              Step_Sum
                (X9, X11, F9, F11, M9, U_5, A_M964, 11.0, M11, U_2, A_M1072, 2.0, P2, Cap_208, U_6, A_M962, 13.0);
            W12     : constant Raw := Add (F9, F11);
            F12     : constant Raw := F9 + F11;
            X13     : constant Real := 6.0 * A1;
            M13     : constant Real := 6.0 * A1;
            K13     : constant Boolean :=
              Step_Scale (6.0, 6.0, A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W13     : constant Raw := Scl (6.0, T1);
            F13     : constant Raw := 6.0 * T1;
            X14     : constant Real := X13 * A2;
            M14     : constant Real := M13 * A2;
            K14     : constant Boolean :=
              Step_Product
                (X13,
                 A2,
                 F13,
                 T2,
                 M13,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 A2,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_2,
                 A_M969,
                 6.0,
                 P2,
                 Cap_208);
            W14     : constant Raw := Mul (F13, T2);
            F14     : constant Raw := F13 * T2;
            X15     : constant Real := X12 + X14;
            M15     : constant Real := M12 + M14;
            K15     : constant Boolean :=
              Step_Sum
                (X12, X14, F12, F14, M12, U_6, A_M962, 13.0, M14, U_2, A_M969, 6.0, P2, Cap_208, U_7, A_M960, 19.0);
            W15     : constant Raw := Add (F12, F14);
            F15     : constant Raw := F12 + F14;
            X16     : constant Real := A2 * A2;
            M16     : constant Real := A2 * A2;
            K16     : constant Boolean :=
              Step_Square (A2, T2, A2, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W16     : constant Raw := Sqr (T2);
            F16     : constant Raw := T2**2;
            X17     : constant Real := 6.0 * X16;
            M17     : constant Real := 6.0 * M16;
            K17     : constant Boolean :=
              Step_Scale (6.0, 6.0, X16, F16, M16, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 6.0);
            W17     : constant Raw := Scl (6.0, F16);
            F17     : constant Raw := 6.0 * F16;
            X18     : constant Real := X15 + X17;
            M18     : constant Real := M15 + M17;
            K18     : constant Boolean :=
              Step_Sum
                (X15, X17, F15, F17, M15, U_7, A_M960, 19.0, M17, U_2, A_M1071, 6.0, P2, Cap_208, U_8, A_M958, 25.0);
            W18     : constant Raw := Add (F15, F17);
            F18     : constant Raw := F15 + F17;
            X19     : constant Real := X2 * X18;
            M19     : constant Real := M2 * M18;
            K19     : constant Boolean :=
              Step_Product
                (X2,
                 X18,
                 F2,
                 F18,
                 M2,
                 U_2,
                 A_M969,
                 1.0,
                 CP2,
                 Cap_288,
                 M18,
                 U_8,
                 A_M958,
                 25.0,
                 P2,
                 Cap_208,
                 U_11,
                 A_M668,
                 25.0,
                 CP4,
                 Cap_496);
            W19     : constant Raw := Mul (F2, F18);
            F19     : constant Raw := F2 * F18;
            X20     : constant Real := X19 / 12.0;
            M20     : constant Real := M19 / 12.0;
            K20     : constant Boolean :=
              Step_Quotient (12.0, 12.0, X19, F19, M19, U_11, A_M668, 25.0, CP4, Cap_496, U_12, A_M666, N_25_12);
            W20     : constant Raw := Quo (F19, 12.0);
            F20     : constant Raw := F19 / 12.0;
            Formula : constant Boolean := Model_14 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, A2, X, X20);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T1, Prev, F20, 14, X20, M20, U_12, A_M666, N_25_12);
            Whole   : constant Raw := Add (Prev, F20);
            Total   : constant Raw := Prev + F20;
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
                 K13,
                 W13,
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 K17,
                 W17,
                 K18,
                 W18,
                 K19,
                 W19,
                 K20,
                 W20,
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
     Pre  =>
       Ex.C = C
       and then Ex.T1 = A1
       and then I = C * X * (0.0 - X * X * X + 4.0 * (X * X) * A1 - 6.0 * X * (A1 * A1) + 4.0 * (A1 * A1 * A1)) / 24.0,
     Post => Model_15'Result and then I = Formulas.Velocity_Increment (Ex, 15, X);

   procedure Lemma_Stage_15 (T1, T2, T3, T4, Cm, Vs, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Speed_OK (Vs) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            Consts  : constant Boolean := Step_Constants;
            C       : constant Real := R (Cm);
            A1      : constant Real := R (T1);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            P2      : constant Real := P * P;
            P3      : constant Real := P * P * P;
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
            CP4     : constant Real := AC * (P * P * P * P);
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
            X2      : constant Real := X * X * X;
            M2      : constant Real := X * X * X;
            K2      : constant Boolean :=
              Step_Cube
                (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W2      : constant Raw := Cub (DT);
            F2      : constant Raw := DT**3;
            X3      : constant Real := 0.0 - X2;
            M3      : constant Real := M2;
            K3      : constant Boolean := Step_Negation (X2, F2, M2, U_2, A_M969, 1.0, P3, Cap_312);
            F3      : constant Raw := -F2;
            X4      : constant Real := X * X;
            M4      : constant Real := X * X;
            K4      : constant Boolean :=
              Step_Square (X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W4      : constant Raw := Sqr (DT);
            F4      : constant Raw := DT**2;
            X5      : constant Real := 4.0 * X4;
            M5      : constant Real := 4.0 * M4;
            K5      : constant Boolean :=
              Step_Scale (4.0, 4.0, X4, F4, M4, U_1, A_M1075, 1.0, P2, Cap_208, U_2, A_M1071, 4.0);
            W5      : constant Raw := Scl (4.0, F4);
            F5      : constant Raw := 4.0 * F4;
            X6      : constant Real := X5 * A1;
            M6      : constant Real := M5 * A1;
            K6      : constant Boolean :=
              Step_Product
                (X5,
                 A1,
                 F5,
                 T1,
                 M5,
                 U_2,
                 A_M1071,
                 4.0,
                 P2,
                 Cap_208,
                 A1,
                 0.0,
                 0.0,
                 1.0,
                 P,
                 Cap_104,
                 U_3,
                 A_M965,
                 4.0,
                 P3,
                 Cap_312);
            W6      : constant Raw := Mul (F5, T1);
            F6      : constant Raw := F5 * T1;
            X7      : constant Real := X3 + X6;
            M7      : constant Real := M3 + M6;
            K7      : constant Boolean :=
              Step_Sum (X3, X6, F3, F6, M3, U_2, A_M969, 1.0, M6, U_3, A_M965, 4.0, P3, Cap_312, U_4, A_M963, 5.0);
            W7      : constant Raw := Add (F3, F6);
            F7      : constant Raw := F3 + F6;
            X8      : constant Real := 6.0 * X;
            M8      : constant Real := 6.0 * X;
            K8      : constant Boolean :=
              Step_Scale (6.0, 6.0, X, DT, X, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 6.0);
            W8      : constant Raw := Scl (6.0, DT);
            F8      : constant Raw := 6.0 * DT;
            X9      : constant Real := A1 * A1;
            M9      : constant Real := A1 * A1;
            K9      : constant Boolean :=
              Step_Square (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, P2, Cap_208);
            W9      : constant Raw := Sqr (T1);
            F9      : constant Raw := T1**2;
            X10     : constant Real := X8 * X9;
            M10     : constant Real := M8 * M9;
            K10     : constant Boolean :=
              Step_Product
                (X8,
                 X9,
                 F8,
                 F9,
                 M8,
                 U_1,
                 A_M1075,
                 6.0,
                 P,
                 Cap_104,
                 M9,
                 U_1,
                 A_M1075,
                 1.0,
                 P2,
                 Cap_208,
                 U_3,
                 A_M865,
                 6.0,
                 P3,
                 Cap_312);
            W10     : constant Raw := Mul (F8, F9);
            F10     : constant Raw := F8 * F9;
            X11     : constant Real := X7 - X10;
            M11     : constant Real := M7 + M10;
            K11     : constant Boolean :=
              Step_Difference
                (X7, X10, F7, F10, M7, U_4, A_M963, 5.0, M10, U_3, A_M865, 6.0, P3, Cap_312, U_5, A_M863, 11.0);
            W11     : constant Raw := Sub (F7, F10);
            F11     : constant Raw := F7 - F10;
            X12     : constant Real := A1 * A1 * A1;
            M12     : constant Real := A1 * A1 * A1;
            K12     : constant Boolean :=
              Step_Cube
                (A1, T1, A1, 0.0, 0.0, 1.0, P, Cap_104, U_1, A_M1075, 1.0, Cap_208, U_2, A_M969, 1.0, P3, Cap_312);
            W12     : constant Raw := Cub (T1);
            F12     : constant Raw := T1**3;
            X13     : constant Real := 4.0 * X12;
            M13     : constant Real := 4.0 * M12;
            K13     : constant Boolean :=
              Step_Scale (4.0, 4.0, X12, F12, M12, U_2, A_M969, 1.0, P3, Cap_312, U_3, A_M965, 4.0);
            W13     : constant Raw := Scl (4.0, F12);
            F13     : constant Raw := 4.0 * F12;
            X14     : constant Real := X11 + X13;
            M14     : constant Real := M11 + M13;
            K14     : constant Boolean :=
              Step_Sum
                (X11, X13, F11, F13, M11, U_5, A_M863, 11.0, M13, U_3, A_M965, 4.0, P3, Cap_312, U_6, A_M861, 15.0);
            W14     : constant Raw := Add (F11, F13);
            F14     : constant Raw := F11 + F13;
            X15     : constant Real := X1 * X14;
            M15     : constant Real := M1 * M14;
            K15     : constant Boolean :=
              Step_Product
                (X1,
                 X14,
                 F1,
                 F14,
                 M1,
                 U_1,
                 A_M1075,
                 1.0,
                 CP1,
                 Cap_184,
                 M14,
                 U_6,
                 A_M861,
                 15.0,
                 P3,
                 Cap_312,
                 U_8,
                 A_M675,
                 15.0,
                 CP4,
                 Cap_496);
            W15     : constant Raw := Mul (F1, F14);
            F15     : constant Raw := F1 * F14;
            X16     : constant Real := X15 / 24.0;
            M16     : constant Real := M15 / 24.0;
            K16     : constant Boolean :=
              Step_Quotient (24.0, 24.0, X15, F15, M15, U_8, A_M675, 15.0, CP4, Cap_496, U_9, A_M673, N_5_8);
            W16     : constant Raw := Quo (F15, 24.0);
            F16     : constant Raw := F15 / 24.0;
            Formula : constant Boolean := Model_15 (Model (T1, T2, T3, T4, Cm, Vs), C, A1, X, X16);
            Tracked : constant Boolean :=
              Step_Velocity_Add (T1, T2, T3, T4, Cm, Vs, DT, T2, Prev, F16, 15, X16, M16, U_9, A_M673, N_5_8);
            Whole   : constant Raw := Add (Prev, F16);
            Total   : constant Raw := Prev + F16;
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
                 K14,
                 W14,
                 K15,
                 W15,
                 K16,
                 W16,
                 Formula,
                 Tracked,
                 Whole,
                 Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_15;
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Velocity_Stages;
