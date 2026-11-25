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

package body Prunt.Motion_Planner.Trajectory.Stage_Rounding.Snap_Stages
  with SPARK_Mode => On
is

   U_1     : constant := 1.0 * Step;
   A_M1075 : constant := 2.0**(-1075);
   Cap_80  : constant := 2.0**80;
   Cap_104 : constant := 2.0**104;
   Cap_184 : constant := 2.0**184;

   function Model_1 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with Pre => Ex.C = C and then I = C * X, Post => Model_1'Result and then I = Formulas.Snap_Increment (Ex, 1, X);

   procedure Lemma_Stage_1 (T1, T2, T3, T4, Cm, DT : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_1 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean := Step_Snap_First (T1, T2, T3, T4, Cm, DT, F1, X1, M1, U_1, A_M1075, 1.0);
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_1;

   procedure Lemma_Stage_2 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 2);
      end if;
   end Lemma_Stage_2;

   function Model_3 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * X,
     Post => Model_3'Result and then 0.0 - I = Formulas.Snap_Increment (Ex, 3, X);

   procedure Lemma_Stage_3 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_3 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Subtract (T1, T2, T3, T4, Cm, DT, T2, Prev, F1, 3, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Sub (Prev, F1);
            Total   : constant Raw := Prev - F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_3;

   procedure Lemma_Stage_4 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 4);
      end if;
   end Lemma_Stage_4;

   function Model_5 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * X,
     Post => Model_5'Result and then 0.0 - I = Formulas.Snap_Increment (Ex, 5, X);

   procedure Lemma_Stage_5 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_5 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Subtract (T1, T2, T3, T4, Cm, DT, T3, Prev, F1, 5, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Sub (Prev, F1);
            Total   : constant Raw := Prev - F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_5;

   procedure Lemma_Stage_6 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 6);
      end if;
   end Lemma_Stage_6;

   function Model_7 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with Pre => Ex.C = C and then I = C * X, Post => Model_7'Result and then I = Formulas.Snap_Increment (Ex, 7, X);

   procedure Lemma_Stage_7 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_7 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F1, 7, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Add (Prev, F1);
            Total   : constant Raw := Prev + F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_7;

   procedure Lemma_Stage_8 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 8);
      end if;
   end Lemma_Stage_8;

   function Model_9 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * X,
     Post => Model_9'Result and then 0.0 - I = Formulas.Snap_Increment (Ex, 9, X);

   procedure Lemma_Stage_9 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_9 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Subtract (T1, T2, T3, T4, Cm, DT, T4, Prev, F1, 9, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Sub (Prev, F1);
            Total   : constant Raw := Prev - F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_9;

   procedure Lemma_Stage_10 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 10);
      end if;
   end Lemma_Stage_10;

   function Model_11 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with Pre => Ex.C = C and then I = C * X, Post => Model_11'Result and then I = Formulas.Snap_Increment (Ex, 11, X);

   procedure Lemma_Stage_11 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_11 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Add (T1, T2, T3, T4, Cm, DT, T2, Prev, F1, 11, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Add (Prev, F1);
            Total   : constant Raw := Prev + F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_11;

   procedure Lemma_Stage_12 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 12);
      end if;
   end Lemma_Stage_12;

   function Model_13 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with Pre => Ex.C = C and then I = C * X, Post => Model_13'Result and then I = Formulas.Snap_Increment (Ex, 13, X);

   procedure Lemma_Stage_13 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_13 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Add (T1, T2, T3, T4, Cm, DT, T3, Prev, F1, 13, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Add (Prev, F1);
            Total   : constant Raw := Prev + F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_13;

   procedure Lemma_Stage_14 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         Lemma_Snap_Pass (T1, T2, T3, T4, Cm, DT, T1, Prev, 14);
      end if;
   end Lemma_Stage_14;

   function Model_15 (Ex : Ramp; C, X, I : Real) return Boolean
   is (True)
   with
     Pre  => Ex.C = C and then I = C * X,
     Post => Model_15'Result and then 0.0 - I = Formulas.Snap_Increment (Ex, 15, X);

   procedure Lemma_Stage_15 (T1, T2, T3, T4, Cm, DT, Prev : Raw) is
   begin
      if Inputs_OK (T1, T2, T3, T4, Cm) and then Offset_OK (T1, T2, T3, T4, DT) then
         Lemma_Phase_Offsets (T1, T2, T3, T4);
         declare
            Inputs  : constant Boolean := Step_Inputs (T1, T2, T3, T4, Cm, DT);
            C       : constant Real := R (Cm);
            X       : constant Real := R (DT);
            P       : constant Real := Padded (T1, T2, T3, T4);
            AC      : constant Real := abs R (Cm);
            CP1     : constant Real := AC * P;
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
            Formula : constant Boolean := Model_15 (Model (T1, T2, T3, T4, Cm, 0.0), C, X, X1);
            Tracked : constant Boolean :=
              Step_Snap_Subtract (T1, T2, T3, T4, Cm, DT, T2, Prev, F1, 15, X1, M1, U_1, A_M1075, 1.0);
            Whole   : constant Raw := Sub (Prev, F1);
            Total   : constant Raw := Prev - F1;
            pragma Unreferenced (Inputs, K1, W1, Formula, Tracked, Whole, Total);
         begin
            null;
         end;
      end if;
   end Lemma_Stage_15;
end Prunt.Motion_Planner.Trajectory.Stage_Rounding.Snap_Stages;
