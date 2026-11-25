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

--  The chains of rounded operations below were written mechanically from the closed forms, one call for each
--  operation.

package body Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints
  with SPARK_Mode => On
is

   procedure Lemma_C4_Jerk (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Jerk);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Jerk);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Jerk_B1 : constant := Crackle_Limit * Time_Limit;
      C4_Jerk_B2 : constant := Time_Limit + Time_Limit;
      C4_Jerk_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C4_Jerk_B4 : constant := C4_Jerk_B1 * C4_Jerk_B2;
      C4_Jerk_A5 : constant := 2.0 * (Eta * C4_Jerk_B2 + C4_Jerk_A3 * C4_Jerk_B1 + Eta * C4_Jerk_A3) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C4_Jerk_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C4_Jerk_B1,
         B2 => C4_Jerk_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C4_Jerk_A3,
         U  => Steps_3,
         A  => C4_Jerk_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (C4_Jerk_B4 <= B_C4_Jerk);
      pragma Assert (C4_Jerk_A5 <= A_C4_Jerk);
      Lemma_Weaken
        (C * A1 * (A1 + A2),
         Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         Steps_3,
         C4_Jerk_A5,
         Steps_3,
         A_C4_Jerk);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (M_C4_Jerk (MC, A1, A2) <= B_C4_Jerk);
      pragma
        Assert
          (Close
             (X_C4_Jerk (C, A1, A2),
              Times (Times (Cm, T1), Plus (T1, T2)),
              M_C4_Jerk (MC, A1, A2),
              Steps_3,
              A_C4_Jerk));
   end Lemma_C4_Jerk;

   procedure Lemma_C4_Accel_L (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Accel_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Accel_L_B1  : constant := Crackle_Limit * Time_Limit;
      C4_Accel_L_B2  : constant := Time_Limit + Time_Limit;
      C4_Accel_L_A3  : constant := 2.0 * (0.0 + 0.0) + Eta;
      C4_Accel_L_B4  : constant := C4_Accel_L_B1 * C4_Accel_L_B2;
      C4_Accel_L_A5  : constant :=
        2.0 * (Eta * C4_Accel_L_B2 + C4_Accel_L_A3 * C4_Accel_L_B1 + Eta * C4_Accel_L_A3) + Eta;
      C4_Accel_L_B6  : constant := 2.0 * Time_Limit;
      C4_Accel_L_B7  : constant := C4_Accel_L_B6 + Time_Limit;
      C4_Accel_L_A8  : constant := 2.0 * (Eta + 0.0) + Eta;
      C4_Accel_L_B9  : constant := C4_Accel_L_B4 * C4_Accel_L_B7;
      C4_Accel_L_A10 : constant :=
        2.0 * (C4_Accel_L_A5 * C4_Accel_L_B7 + C4_Accel_L_A8 * C4_Accel_L_B4 + C4_Accel_L_A5 * C4_Accel_L_A8) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C4_Accel_L_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C4_Accel_L_B1,
         B2 => C4_Accel_L_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C4_Accel_L_A3,
         U  => Steps_3,
         A  => C4_Accel_L_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C4_Accel_L_B6,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C4_Accel_L_A8);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => (2.0 * A1 + A2),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => Plus (Times (2.0, T1), T2),
         M1 => MC * A1 * (A1 + A2),
         M2 => (2.0 * A1 + A2),
         B1 => C4_Accel_L_B4,
         B2 => C4_Accel_L_B7,
         U1 => Steps_3,
         U2 => Steps_2,
         A1 => C4_Accel_L_A5,
         A2 => C4_Accel_L_A8,
         U  => Steps_6,
         A  => C4_Accel_L_A10);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2))));
      pragma Assert (C4_Accel_L_B9 <= B_C4_Accel_L);
      pragma Assert (C4_Accel_L_A10 <= A_C4_Accel_L);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * (2.0 * A1 + A2),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
         MC * A1 * (A1 + A2) * (2.0 * A1 + A2),
         Steps_6,
         C4_Accel_L_A10,
         Steps_6,
         A_C4_Accel_L);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2))));
      pragma Assert (M_C4_Accel_L (MC, A1, A2) <= B_C4_Accel_L);
      pragma
        Assert
          (Close
             (X_C4_Accel_L (C, A1, A2),
              Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
              M_C4_Accel_L (MC, A1, A2),
              Steps_6,
              A_C4_Accel_L));
   end Lemma_C4_Accel_L;

   procedure Lemma_C4_Accel (P, Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Accel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Accel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Accel_B1 : constant := B_C4_Accel_L / 2.0;
      C4_Accel_A2 : constant := A_C4_Accel_L + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then
                Close
                  (X_C4_Accel_L (R (Cm), R (T1), R (T2)),
                   P,
                   M_C4_Accel_L (abs R (Cm), R (T1), R (T2)),
                   Steps_6,
                   A_C4_Accel_L)
              and then M_C4_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel_L)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range (X_C4_Accel_L (C, A1, A2), P, M_C4_Accel_L (MC, A1, A2), B_C4_Accel_L, Steps_6, A_C4_Accel_L);
      Lemma_Over_2
        (X_C4_Accel_L (C, A1, A2),
         P,
         M_C4_Accel_L (MC, A1, A2),
         B_C4_Accel_L,
         Steps_6,
         A_C4_Accel_L,
         Steps_7,
         C4_Accel_A2);
      pragma Assert (In_Range (Over (P, 2.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Accel_L (C, A1, A2), P, M_C4_Accel_L (MC, A1, A2), Steps_6, A_C4_Accel_L)
           and then M_C4_Accel_L (MC, A1, A2) <= B_C4_Accel_L
           and then In_Range (Over (P, 2.0))
           and then
             Close
               (X_C4_Accel_L (C, A1, A2) / 2.0, Over (P, 2.0), M_C4_Accel_L (MC, A1, A2) / 2.0, Steps_7, C4_Accel_A2)
           and then M_C4_Accel_L (MC, A1, A2) / 2.0 <= C4_Accel_B1);
      pragma Assert (C4_Accel_B1 <= B_C4_Accel);
      pragma Assert (C4_Accel_A2 <= A_C4_Accel);
      Lemma_Weaken
        (X_C4_Accel_L (C, A1, A2) / 2.0,
         Over (P, 2.0),
         M_C4_Accel_L (MC, A1, A2) / 2.0,
         Steps_7,
         C4_Accel_A2,
         Steps_7,
         A_C4_Accel);
      pragma Assert (In_Range (Over (P, 2.0)));
      pragma Assert (M_C4_Accel (MC, A1, A2) <= B_C4_Accel);
      pragma Assert (Close (X_C4_Accel (C, A1, A2), Over (P, 2.0), M_C4_Accel (MC, A1, A2), Steps_7, A_C4_Accel));
   end Lemma_C4_Accel;

   procedure Lemma_C4_Vel_L_R_1 (T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel_L_R_1);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Vel_L_R_1_B1 : constant := Time_Limit * Time_Limit;
      C4_Vel_L_R_1_B2 : constant := 7.0 * C4_Vel_L_R_1_B1;
      C4_Vel_L_R_1_A3 : constant := 2.0 * (0.0 * C4_Vel_L_R_1_B1 + Eta * 7.0 + 0.0 * Eta) + Eta;
      C4_Vel_L_R_1_B4 : constant := 7.0 * Time_Limit;
      C4_Vel_L_R_1_B5 : constant := C4_Vel_L_R_1_B4 * Time_Limit;
      C4_Vel_L_R_1_A6 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C4_Vel_L_R_1_B4 + Eta * 0.0) + Eta;
      C4_Vel_L_R_1_B7 : constant := C4_Vel_L_R_1_B2 + C4_Vel_L_R_1_B5;
      C4_Vel_L_R_1_A8 : constant := 2.0 * (C4_Vel_L_R_1_A3 + C4_Vel_L_R_1_A6) + Eta;
   begin
      if not (Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      pragma Assert (R (7.0) = 7.0);
      Lemma_Exact (7.0, 7.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      Lemma_Product
        (X1 => 7.0,
         X2 => (A1 * A1),
         F1 => 7.0,
         F2 => Times (T1, T1),
         M1 => 7.0,
         M2 => (A1 * A1),
         B1 => 7.0,
         B2 => C4_Vel_L_R_1_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C4_Vel_L_R_1_A3);
      pragma Assert (In_Range (Times (7.0, Times (T1, T1))));
      Lemma_Product
        (X1 => 7.0,
         X2 => A1,
         F1 => 7.0,
         F2 => T1,
         M1 => 7.0,
         M2 => A1,
         B1 => 7.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (7.0, T1)));
      Lemma_Product
        (X1 => 7.0 * A1,
         X2 => A2,
         F1 => Times (7.0, T1),
         F2 => T2,
         M1 => 7.0 * A1,
         M2 => A2,
         B1 => C4_Vel_L_R_1_B4,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C4_Vel_L_R_1_A6);
      pragma Assert (In_Range (Times (Times (7.0, T1), T2)));
      Lemma_Sum
        (X1 => 7.0 * (A1 * A1),
         X2 => 7.0 * A1 * A2,
         F1 => Times (7.0, Times (T1, T1)),
         F2 => Times (Times (7.0, T1), T2),
         M1 => 7.0 * (A1 * A1),
         M2 => 7.0 * A1 * A2,
         B1 => C4_Vel_L_R_1_B2,
         B2 => C4_Vel_L_R_1_B5,
         U1 => Steps_2,
         U2 => Steps_2,
         A1 => C4_Vel_L_R_1_A3,
         A2 => C4_Vel_L_R_1_A6,
         U  => Steps_3,
         A  => C4_Vel_L_R_1_A8);
      pragma Assert (In_Range (Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2))));
      pragma Assert (C4_Vel_L_R_1_B7 <= B_C4_Vel_L_R_1);
      pragma Assert (C4_Vel_L_R_1_A8 <= A_C4_Vel_L_R_1);
      Lemma_Weaken
        (7.0 * (A1 * A1) + 7.0 * A1 * A2,
         Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2)),
         7.0 * (A1 * A1) + 7.0 * A1 * A2,
         Steps_3,
         C4_Vel_L_R_1_A8,
         Steps_3,
         A_C4_Vel_L_R_1);
      pragma Assert (In_Range (Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2))));
      pragma Assert (M_C4_Vel_L_R_1 (A1, A2) <= B_C4_Vel_L_R_1);
      pragma
        Assert
          (Close
             (X_C4_Vel_L_R_1 (A1, A2),
              Plus (Times (7.0, Times (T1, T1)), Times (Times (7.0, T1), T2)),
              M_C4_Vel_L_R_1 (A1, A2),
              Steps_3,
              A_C4_Vel_L_R_1));
   end Lemma_C4_Vel_L_R_1;

   procedure Lemma_C4_Vel_L_R_2 (P, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel_L_R_2);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Vel_L_R_2_B1 : constant := Time_Limit * Time_Limit;
      C4_Vel_L_R_2_B2 : constant := 2.0 * C4_Vel_L_R_2_B1;
      C4_Vel_L_R_2_A3 : constant := 2.0 * (0.0 * C4_Vel_L_R_2_B1 + Eta * 2.0 + 0.0 * Eta) + Eta;
      C4_Vel_L_R_2_B4 : constant := B_C4_Vel_L_R_1 + C4_Vel_L_R_2_B2;
      C4_Vel_L_R_2_A5 : constant := 2.0 * (A_C4_Vel_L_R_1 + C4_Vel_L_R_2_A3) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then
                Close (X_C4_Vel_L_R_1 (R (T1), R (T2)), P, M_C4_Vel_L_R_1 (R (T1), R (T2)), Steps_3, A_C4_Vel_L_R_1)
              and then M_C4_Vel_L_R_1 (R (T1), R (T2)) <= B_C4_Vel_L_R_1)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range (X_C4_Vel_L_R_1 (A1, A2), P, M_C4_Vel_L_R_1 (A1, A2), B_C4_Vel_L_R_1, Steps_3, A_C4_Vel_L_R_1);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_1 (A1, A2), P, M_C4_Vel_L_R_1 (A1, A2), Steps_3, A_C4_Vel_L_R_1)
           and then M_C4_Vel_L_R_1 (A1, A2) <= B_C4_Vel_L_R_1
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C4_Vel_L_R_2_B1);
      Lemma_Product
        (X1 => 2.0,
         X2 => (A2 * A2),
         F1 => 2.0,
         F2 => Times (T2, T2),
         M1 => 2.0,
         M2 => (A2 * A2),
         B1 => 2.0,
         B2 => C4_Vel_L_R_2_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C4_Vel_L_R_2_A3);
      pragma Assert (In_Range (Times (2.0, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_1 (A1, A2), P, M_C4_Vel_L_R_1 (A1, A2), Steps_3, A_C4_Vel_L_R_1)
           and then M_C4_Vel_L_R_1 (A1, A2) <= B_C4_Vel_L_R_1
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (2.0, Times (T2, T2)))
           and then Close (2.0 * (A2 * A2), Times (2.0, Times (T2, T2)), 2.0 * (A2 * A2), Steps_2, C4_Vel_L_R_2_A3)
           and then 2.0 * (A2 * A2) <= C4_Vel_L_R_2_B2);
      Lemma_Sum
        (X1 => X_C4_Vel_L_R_1 (A1, A2),
         X2 => 2.0 * (A2 * A2),
         F1 => P,
         F2 => Times (2.0, Times (T2, T2)),
         M1 => M_C4_Vel_L_R_1 (A1, A2),
         M2 => 2.0 * (A2 * A2),
         B1 => B_C4_Vel_L_R_1,
         B2 => C4_Vel_L_R_2_B2,
         U1 => Steps_3,
         U2 => Steps_2,
         A1 => A_C4_Vel_L_R_1,
         A2 => C4_Vel_L_R_2_A3,
         U  => Steps_4,
         A  => C4_Vel_L_R_2_A5);
      pragma Assert (In_Range (Plus (P, Times (2.0, Times (T2, T2)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_1 (A1, A2), P, M_C4_Vel_L_R_1 (A1, A2), Steps_3, A_C4_Vel_L_R_1)
           and then M_C4_Vel_L_R_1 (A1, A2) <= B_C4_Vel_L_R_1
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (2.0, Times (T2, T2)))
           and then In_Range (Plus (P, Times (2.0, Times (T2, T2))))
           and then
             Close
               (X_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2),
                Plus (P, Times (2.0, Times (T2, T2))),
                M_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2),
                Steps_4,
                C4_Vel_L_R_2_A5)
           and then M_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2) <= C4_Vel_L_R_2_B4);
      pragma Assert (C4_Vel_L_R_2_B4 <= B_C4_Vel_L_R_2);
      pragma Assert (C4_Vel_L_R_2_A5 <= A_C4_Vel_L_R_2);
      Lemma_Weaken
        (X_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2),
         Plus (P, Times (2.0, Times (T2, T2))),
         M_C4_Vel_L_R_1 (A1, A2) + 2.0 * (A2 * A2),
         Steps_4,
         C4_Vel_L_R_2_A5,
         Steps_4,
         A_C4_Vel_L_R_2);
      pragma Assert (In_Range (Plus (P, Times (2.0, Times (T2, T2)))));
      pragma Assert (M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2);
      pragma
        Assert
          (Close
             (X_C4_Vel_L_R_2 (A1, A2),
              Plus (P, Times (2.0, Times (T2, T2))),
              M_C4_Vel_L_R_2 (A1, A2),
              Steps_4,
              A_C4_Vel_L_R_2));
   end Lemma_C4_Vel_L_R_2;

   procedure Lemma_C4_Vel (P, Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Vel_B1 : constant := Crackle_Limit * Time_Limit;
      C4_Vel_B2 : constant := Time_Limit + Time_Limit;
      C4_Vel_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C4_Vel_B4 : constant := C4_Vel_B1 * C4_Vel_B2;
      C4_Vel_A5 : constant := 2.0 * (Eta * C4_Vel_B2 + C4_Vel_A3 * C4_Vel_B1 + Eta * C4_Vel_A3) + Eta;
      C4_Vel_B6 : constant := C4_Vel_B4 * B_C4_Vel_L_R_2;
      C4_Vel_A7 : constant :=
        2.0 * (C4_Vel_A5 * B_C4_Vel_L_R_2 + A_C4_Vel_L_R_2 * C4_Vel_B4 + C4_Vel_A5 * A_C4_Vel_L_R_2) + Eta;
      C4_Vel_B8 : constant := C4_Vel_B6 / 12.0;
      C4_Vel_A9 : constant := C4_Vel_A7 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then
                Close (X_C4_Vel_L_R_2 (R (T1), R (T2)), P, M_C4_Vel_L_R_2 (R (T1), R (T2)), Steps_4, A_C4_Vel_L_R_2)
              and then M_C4_Vel_L_R_2 (R (T1), R (T2)) <= B_C4_Vel_L_R_2)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), B_C4_Vel_L_R_2, Steps_4, A_C4_Vel_L_R_2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), Steps_4, A_C4_Vel_L_R_2)
           and then M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2
           and then In_Range (Times (Cm, T1))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C4_Vel_B1);
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C4_Vel_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), Steps_4, A_C4_Vel_L_R_2)
           and then M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C4_Vel_B1
           and then Close (A1 + A2, Plus (T1, T2), A1 + A2, Steps_1, C4_Vel_A3)
           and then A1 + A2 <= C4_Vel_B2);
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C4_Vel_B1,
         B2 => C4_Vel_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C4_Vel_A3,
         U  => Steps_3,
         A  => C4_Vel_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), Steps_4, A_C4_Vel_L_R_2)
           and then M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then
             Close (C * A1 * (A1 + A2), Times (Times (Cm, T1), Plus (T1, T2)), MC * A1 * (A1 + A2), Steps_3, C4_Vel_A5)
           and then MC * A1 * (A1 + A2) <= C4_Vel_B4);
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => X_C4_Vel_L_R_2 (A1, A2),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => P,
         M1 => MC * A1 * (A1 + A2),
         M2 => M_C4_Vel_L_R_2 (A1, A2),
         B1 => C4_Vel_B4,
         B2 => B_C4_Vel_L_R_2,
         U1 => Steps_3,
         U2 => Steps_4,
         A1 => C4_Vel_A5,
         A2 => A_C4_Vel_L_R_2,
         U  => Steps_8,
         A  => C4_Vel_A7);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), Steps_4, A_C4_Vel_L_R_2)
           and then M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C4_Vel_L_R_2 (A1, A2),
                Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
                MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2),
                Steps_8,
                C4_Vel_A7)
           and then MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2) <= C4_Vel_B6);
      Lemma_Over_12
        (C * A1 * (A1 + A2) * X_C4_Vel_L_R_2 (A1, A2),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
         MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2),
         C4_Vel_B6,
         Steps_8,
         C4_Vel_A7,
         Steps_9,
         C4_Vel_A9);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Vel_L_R_2 (A1, A2), P, M_C4_Vel_L_R_2 (A1, A2), Steps_4, A_C4_Vel_L_R_2)
           and then M_C4_Vel_L_R_2 (A1, A2) <= B_C4_Vel_L_R_2
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C4_Vel_L_R_2 (A1, A2) / 12.0,
                Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
                MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2) / 12.0,
                Steps_9,
                C4_Vel_A9)
           and then MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2) / 12.0 <= C4_Vel_B8);
      pragma Assert (C4_Vel_B8 <= B_C4_Vel);
      pragma Assert (C4_Vel_A9 <= A_C4_Vel);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * X_C4_Vel_L_R_2 (A1, A2) / 12.0,
         Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
         MC * A1 * (A1 + A2) * M_C4_Vel_L_R_2 (A1, A2) / 12.0,
         Steps_9,
         C4_Vel_A9,
         Steps_9,
         A_C4_Vel);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0)));
      pragma Assert (M_C4_Vel (MC, A1, A2) <= B_C4_Vel);
      pragma
        Assert
          (Close
             (X_C4_Vel (C, A1, A2),
              Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
              M_C4_Vel (MC, A1, A2),
              Steps_9,
              A_C4_Vel));
   end Lemma_C4_Vel;

   procedure Lemma_C4_Dist_L_R_1 (T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_R_1);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Dist_L_R_1_B1 : constant := Time_Limit * Time_Limit;
      C4_Dist_L_R_1_B2 : constant := 3.0 * C4_Dist_L_R_1_B1;
      C4_Dist_L_R_1_A3 : constant := 2.0 * (0.0 * C4_Dist_L_R_1_B1 + Eta * 3.0 + 0.0 * Eta) + Eta;
      C4_Dist_L_R_1_B4 : constant := 3.0 * Time_Limit;
      C4_Dist_L_R_1_B5 : constant := C4_Dist_L_R_1_B4 * Time_Limit;
      C4_Dist_L_R_1_A6 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C4_Dist_L_R_1_B4 + Eta * 0.0) + Eta;
      C4_Dist_L_R_1_B7 : constant := C4_Dist_L_R_1_B2 + C4_Dist_L_R_1_B5;
      C4_Dist_L_R_1_A8 : constant := 2.0 * (C4_Dist_L_R_1_A3 + C4_Dist_L_R_1_A6) + Eta;
   begin
      if not (Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      pragma Assert (R (3.0) = 3.0);
      Lemma_Exact (3.0, 3.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      Lemma_Product
        (X1 => 3.0,
         X2 => (A1 * A1),
         F1 => 3.0,
         F2 => Times (T1, T1),
         M1 => 3.0,
         M2 => (A1 * A1),
         B1 => 3.0,
         B2 => C4_Dist_L_R_1_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C4_Dist_L_R_1_A3);
      pragma Assert (In_Range (Times (3.0, Times (T1, T1))));
      Lemma_Product
        (X1 => 3.0,
         X2 => A1,
         F1 => 3.0,
         F2 => T1,
         M1 => 3.0,
         M2 => A1,
         B1 => 3.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (3.0, T1)));
      Lemma_Product
        (X1 => 3.0 * A1,
         X2 => A2,
         F1 => Times (3.0, T1),
         F2 => T2,
         M1 => 3.0 * A1,
         M2 => A2,
         B1 => C4_Dist_L_R_1_B4,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C4_Dist_L_R_1_A6);
      pragma Assert (In_Range (Times (Times (3.0, T1), T2)));
      Lemma_Sum
        (X1 => 3.0 * (A1 * A1),
         X2 => 3.0 * A1 * A2,
         F1 => Times (3.0, Times (T1, T1)),
         F2 => Times (Times (3.0, T1), T2),
         M1 => 3.0 * (A1 * A1),
         M2 => 3.0 * A1 * A2,
         B1 => C4_Dist_L_R_1_B2,
         B2 => C4_Dist_L_R_1_B5,
         U1 => Steps_2,
         U2 => Steps_2,
         A1 => C4_Dist_L_R_1_A3,
         A2 => C4_Dist_L_R_1_A6,
         U  => Steps_3,
         A  => C4_Dist_L_R_1_A8);
      pragma Assert (In_Range (Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2))));
      pragma Assert (C4_Dist_L_R_1_B7 <= B_C4_Dist_L_R_1);
      pragma Assert (C4_Dist_L_R_1_A8 <= A_C4_Dist_L_R_1);
      Lemma_Weaken
        (3.0 * (A1 * A1) + 3.0 * A1 * A2,
         Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2)),
         3.0 * (A1 * A1) + 3.0 * A1 * A2,
         Steps_3,
         C4_Dist_L_R_1_A8,
         Steps_3,
         A_C4_Dist_L_R_1);
      pragma Assert (In_Range (Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2))));
      pragma Assert (M_C4_Dist_L_R_1 (A1, A2) <= B_C4_Dist_L_R_1);
      pragma
        Assert
          (Close
             (X_C4_Dist_L_R_1 (A1, A2),
              Plus (Times (3.0, Times (T1, T1)), Times (Times (3.0, T1), T2)),
              M_C4_Dist_L_R_1 (A1, A2),
              Steps_3,
              A_C4_Dist_L_R_1));
   end Lemma_C4_Dist_L_R_1;

   procedure Lemma_C4_Dist_L_R_2 (P, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_R_2);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Dist_L_R_2_B1 : constant := Time_Limit * Time_Limit;
      C4_Dist_L_R_2_B2 : constant := B_C4_Dist_L_R_1 + C4_Dist_L_R_2_B1;
      C4_Dist_L_R_2_A3 : constant := 2.0 * (A_C4_Dist_L_R_1 + Eta) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then
                Close (X_C4_Dist_L_R_1 (R (T1), R (T2)), P, M_C4_Dist_L_R_1 (R (T1), R (T2)), Steps_3, A_C4_Dist_L_R_1)
              and then M_C4_Dist_L_R_1 (R (T1), R (T2)) <= B_C4_Dist_L_R_1)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range
        (X_C4_Dist_L_R_1 (A1, A2), P, M_C4_Dist_L_R_1 (A1, A2), B_C4_Dist_L_R_1, Steps_3, A_C4_Dist_L_R_1);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Dist_L_R_1 (A1, A2), P, M_C4_Dist_L_R_1 (A1, A2), Steps_3, A_C4_Dist_L_R_1)
           and then M_C4_Dist_L_R_1 (A1, A2) <= B_C4_Dist_L_R_1
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C4_Dist_L_R_2_B1);
      Lemma_Sum
        (X1 => X_C4_Dist_L_R_1 (A1, A2),
         X2 => A2 * A2,
         F1 => P,
         F2 => Times (T2, T2),
         M1 => M_C4_Dist_L_R_1 (A1, A2),
         M2 => A2 * A2,
         B1 => B_C4_Dist_L_R_1,
         B2 => C4_Dist_L_R_2_B1,
         U1 => Steps_3,
         U2 => Steps_1,
         A1 => A_C4_Dist_L_R_1,
         A2 => Eta,
         U  => Steps_4,
         A  => C4_Dist_L_R_2_A3);
      pragma Assert (In_Range (Plus (P, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Dist_L_R_1 (A1, A2), P, M_C4_Dist_L_R_1 (A1, A2), Steps_3, A_C4_Dist_L_R_1)
           and then M_C4_Dist_L_R_1 (A1, A2) <= B_C4_Dist_L_R_1
           and then In_Range (Times (T2, T2))
           and then In_Range (Plus (P, Times (T2, T2)))
           and then
             Close
               (X_C4_Dist_L_R_1 (A1, A2) + A2 * A2,
                Plus (P, Times (T2, T2)),
                M_C4_Dist_L_R_1 (A1, A2) + A2 * A2,
                Steps_4,
                C4_Dist_L_R_2_A3)
           and then M_C4_Dist_L_R_1 (A1, A2) + A2 * A2 <= C4_Dist_L_R_2_B2);
      pragma Assert (C4_Dist_L_R_2_B2 <= B_C4_Dist_L_R_2);
      pragma Assert (C4_Dist_L_R_2_A3 <= A_C4_Dist_L_R_2);
      Lemma_Weaken
        (X_C4_Dist_L_R_1 (A1, A2) + A2 * A2,
         Plus (P, Times (T2, T2)),
         M_C4_Dist_L_R_1 (A1, A2) + A2 * A2,
         Steps_4,
         C4_Dist_L_R_2_A3,
         Steps_4,
         A_C4_Dist_L_R_2);
      pragma Assert (In_Range (Plus (P, Times (T2, T2))));
      pragma Assert (M_C4_Dist_L_R_2 (A1, A2) <= B_C4_Dist_L_R_2);
      pragma
        Assert
          (Close
             (X_C4_Dist_L_R_2 (A1, A2), Plus (P, Times (T2, T2)), M_C4_Dist_L_R_2 (A1, A2), Steps_4, A_C4_Dist_L_R_2));
   end Lemma_C4_Dist_L_R_2;

   procedure Lemma_C4_Dist_L_L (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Dist_L_L_B1  : constant := Crackle_Limit * Time_Limit;
      C4_Dist_L_L_B2  : constant := Time_Limit + Time_Limit;
      C4_Dist_L_L_A3  : constant := 2.0 * (0.0 + 0.0) + Eta;
      C4_Dist_L_L_B4  : constant := C4_Dist_L_L_B1 * C4_Dist_L_L_B2;
      C4_Dist_L_L_A5  : constant :=
        2.0 * (Eta * C4_Dist_L_L_B2 + C4_Dist_L_L_A3 * C4_Dist_L_L_B1 + Eta * C4_Dist_L_L_A3) + Eta;
      C4_Dist_L_L_B6  : constant := 2.0 * Time_Limit;
      C4_Dist_L_L_B7  : constant := C4_Dist_L_L_B6 + Time_Limit;
      C4_Dist_L_L_A8  : constant := 2.0 * (Eta + 0.0) + Eta;
      C4_Dist_L_L_B9  : constant := C4_Dist_L_L_B4 * C4_Dist_L_L_B7;
      C4_Dist_L_L_A10 : constant :=
        2.0
        * (C4_Dist_L_L_A5 * C4_Dist_L_L_B7 + C4_Dist_L_L_A8 * C4_Dist_L_L_B4 + C4_Dist_L_L_A5 * C4_Dist_L_L_A8)
        + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C4_Dist_L_L_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C4_Dist_L_L_B1,
         B2 => C4_Dist_L_L_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C4_Dist_L_L_A3,
         U  => Steps_3,
         A  => C4_Dist_L_L_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C4_Dist_L_L_B6,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C4_Dist_L_L_A8);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => (2.0 * A1 + A2),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => Plus (Times (2.0, T1), T2),
         M1 => MC * A1 * (A1 + A2),
         M2 => (2.0 * A1 + A2),
         B1 => C4_Dist_L_L_B4,
         B2 => C4_Dist_L_L_B7,
         U1 => Steps_3,
         U2 => Steps_2,
         A1 => C4_Dist_L_L_A5,
         A2 => C4_Dist_L_L_A8,
         U  => Steps_6,
         A  => C4_Dist_L_L_A10);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2))));
      pragma Assert (C4_Dist_L_L_B9 <= B_C4_Dist_L_L);
      pragma Assert (C4_Dist_L_L_A10 <= A_C4_Dist_L_L);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * (2.0 * A1 + A2),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
         MC * A1 * (A1 + A2) * (2.0 * A1 + A2),
         Steps_6,
         C4_Dist_L_L_A10,
         Steps_6,
         A_C4_Dist_L_L);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2))));
      pragma Assert (M_C4_Dist_L_L (MC, A1, A2) <= B_C4_Dist_L_L);
      pragma
        Assert
          (Close
             (X_C4_Dist_L_L (C, A1, A2),
              Times (Times (Times (Cm, T1), Plus (T1, T2)), Plus (Times (2.0, T1), T2)),
              M_C4_Dist_L_L (MC, A1, A2),
              Steps_6,
              A_C4_Dist_L_L));
   end Lemma_C4_Dist_L_L;

   procedure Lemma_C4_Dist (P, Q, Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C4_Dist_B1 : constant := B_C4_Dist_L_L * B_C4_Dist_L_R_2;
      C4_Dist_A2 : constant :=
        2.0
        * (A_C4_Dist_L_L * B_C4_Dist_L_R_2 + A_C4_Dist_L_R_2 * B_C4_Dist_L_L + A_C4_Dist_L_L * A_C4_Dist_L_R_2)
        + Eta;
      C4_Dist_B3 : constant := C4_Dist_B1 / 24.0;
      C4_Dist_A4 : constant := C4_Dist_A2 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then
                Close
                  (X_C4_Dist_L_L (R (Cm), R (T1), R (T2)),
                   P,
                   M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)),
                   Steps_6,
                   A_C4_Dist_L_L)
              and then M_C4_Dist_L_L (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist_L_L
              and then
                Close (X_C4_Dist_L_R_2 (R (T1), R (T2)), Q, M_C4_Dist_L_R_2 (R (T1), R (T2)), Steps_4, A_C4_Dist_L_R_2)
              and then M_C4_Dist_L_R_2 (R (T1), R (T2)) <= B_C4_Dist_L_R_2)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range (X_C4_Dist_L_L (C, A1, A2), P, M_C4_Dist_L_L (MC, A1, A2), B_C4_Dist_L_L, Steps_6, A_C4_Dist_L_L);
      Lemma_In_Range
        (X_C4_Dist_L_R_2 (A1, A2), Q, M_C4_Dist_L_R_2 (A1, A2), B_C4_Dist_L_R_2, Steps_4, A_C4_Dist_L_R_2);
      Lemma_Product
        (X1 => X_C4_Dist_L_L (C, A1, A2),
         X2 => X_C4_Dist_L_R_2 (A1, A2),
         F1 => P,
         F2 => Q,
         M1 => M_C4_Dist_L_L (MC, A1, A2),
         M2 => M_C4_Dist_L_R_2 (A1, A2),
         B1 => B_C4_Dist_L_L,
         B2 => B_C4_Dist_L_R_2,
         U1 => Steps_6,
         U2 => Steps_4,
         A1 => A_C4_Dist_L_L,
         A2 => A_C4_Dist_L_R_2,
         U  => Steps_11,
         A  => C4_Dist_A2);
      pragma Assert (In_Range (Times (P, Q)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Dist_L_L (C, A1, A2), P, M_C4_Dist_L_L (MC, A1, A2), Steps_6, A_C4_Dist_L_L)
           and then M_C4_Dist_L_L (MC, A1, A2) <= B_C4_Dist_L_L
           and then In_Range (Q)
           and then Close (X_C4_Dist_L_R_2 (A1, A2), Q, M_C4_Dist_L_R_2 (A1, A2), Steps_4, A_C4_Dist_L_R_2)
           and then M_C4_Dist_L_R_2 (A1, A2) <= B_C4_Dist_L_R_2
           and then In_Range (Times (P, Q))
           and then
             Close
               (X_C4_Dist_L_L (C, A1, A2) * X_C4_Dist_L_R_2 (A1, A2),
                Times (P, Q),
                M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2),
                Steps_11,
                C4_Dist_A2)
           and then M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2) <= C4_Dist_B1);
      Lemma_Over_24
        (X_C4_Dist_L_L (C, A1, A2) * X_C4_Dist_L_R_2 (A1, A2),
         Times (P, Q),
         M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2),
         C4_Dist_B1,
         Steps_11,
         C4_Dist_A2,
         Steps_12,
         C4_Dist_A4);
      pragma Assert (In_Range (Over (Times (P, Q), 24.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C4_Dist_L_L (C, A1, A2), P, M_C4_Dist_L_L (MC, A1, A2), Steps_6, A_C4_Dist_L_L)
           and then M_C4_Dist_L_L (MC, A1, A2) <= B_C4_Dist_L_L
           and then In_Range (Q)
           and then Close (X_C4_Dist_L_R_2 (A1, A2), Q, M_C4_Dist_L_R_2 (A1, A2), Steps_4, A_C4_Dist_L_R_2)
           and then M_C4_Dist_L_R_2 (A1, A2) <= B_C4_Dist_L_R_2
           and then In_Range (Times (P, Q))
           and then In_Range (Over (Times (P, Q), 24.0))
           and then
             Close
               (X_C4_Dist_L_L (C, A1, A2) * X_C4_Dist_L_R_2 (A1, A2) / 24.0,
                Over (Times (P, Q), 24.0),
                M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2) / 24.0,
                Steps_12,
                C4_Dist_A4)
           and then M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2) / 24.0 <= C4_Dist_B3);
      pragma Assert (C4_Dist_B3 <= B_C4_Dist);
      pragma Assert (C4_Dist_A4 <= A_C4_Dist);
      Lemma_Weaken
        (X_C4_Dist_L_L (C, A1, A2) * X_C4_Dist_L_R_2 (A1, A2) / 24.0,
         Over (Times (P, Q), 24.0),
         M_C4_Dist_L_L (MC, A1, A2) * M_C4_Dist_L_R_2 (A1, A2) / 24.0,
         Steps_12,
         C4_Dist_A4,
         Steps_12,
         A_C4_Dist);
      pragma Assert (In_Range (Over (Times (P, Q), 24.0)));
      pragma Assert (M_C4_Dist (MC, A1, A2) <= B_C4_Dist);
      pragma
        Assert (Close (X_C4_Dist (C, A1, A2), Over (Times (P, Q), 24.0), M_C4_Dist (MC, A1, A2), Steps_12, A_C4_Dist));
   end Lemma_C4_Dist;

   procedure Lemma_C8_Accel_L (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Accel_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C8_Accel_L_B1 : constant := Crackle_Limit * Time_Limit;
      C8_Accel_L_B2 : constant := Time_Limit + Time_Limit;
      C8_Accel_L_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C8_Accel_L_B4 : constant := C8_Accel_L_B1 * C8_Accel_L_B2;
      C8_Accel_L_A5 : constant :=
        2.0 * (Eta * C8_Accel_L_B2 + C8_Accel_L_A3 * C8_Accel_L_B1 + Eta * C8_Accel_L_A3) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C8_Accel_L_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C8_Accel_L_B1,
         B2 => C8_Accel_L_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C8_Accel_L_A3,
         U  => Steps_3,
         A  => C8_Accel_L_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (C8_Accel_L_B4 <= B_C8_Accel_L);
      pragma Assert (C8_Accel_L_A5 <= A_C8_Accel_L);
      Lemma_Weaken
        (C * A1 * (A1 + A2),
         Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         Steps_3,
         C8_Accel_L_A5,
         Steps_3,
         A_C8_Accel_L);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (M_C8_Accel_L (MC, A1, A2) <= B_C8_Accel_L);
      pragma
        Assert
          (Close
             (X_C8_Accel_L (C, A1, A2),
              Times (Times (Cm, T1), Plus (T1, T2)),
              M_C8_Accel_L (MC, A1, A2),
              Steps_3,
              A_C8_Accel_L));
   end Lemma_C8_Accel_L;

   procedure Lemma_C8_Accel (P, Cm, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Accel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Accel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Accel_B1 : constant := 2.0 * Time_Limit;
      C8_Accel_B2 : constant := C8_Accel_B1 + Time_Limit;
      C8_Accel_A3 : constant := 2.0 * (Eta + 0.0) + Eta;
      C8_Accel_B4 : constant := C8_Accel_B2 + Time_Limit;
      C8_Accel_A5 : constant := 2.0 * (C8_Accel_A3 + 0.0) + Eta;
      C8_Accel_B6 : constant := B_C8_Accel_L * C8_Accel_B4;
      C8_Accel_A7 : constant :=
        2.0 * (A_C8_Accel_L * C8_Accel_B4 + C8_Accel_A5 * B_C8_Accel_L + A_C8_Accel_L * C8_Accel_A5) + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C8_Accel_L (R (Cm), R (T1), R (T2)),
                   P,
                   M_C8_Accel_L (abs R (Cm), R (T1), R (T2)),
                   Steps_3,
                   A_C8_Accel_L)
              and then M_C8_Accel_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Accel_L)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range (X_C8_Accel_L (C, A1, A2), P, M_C8_Accel_L (MC, A1, A2), B_C8_Accel_L, Steps_3, A_C8_Accel_L);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Accel_L (C, A1, A2), P, M_C8_Accel_L (MC, A1, A2), Steps_3, A_C8_Accel_L)
           and then M_C8_Accel_L (MC, A1, A2) <= B_C8_Accel_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then Close (2.0 * A1, Times (2.0, T1), 2.0 * A1, Steps_1, Eta)
           and then 2.0 * A1 <= C8_Accel_B1);
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C8_Accel_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Accel_A3);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Accel_L (C, A1, A2), P, M_C8_Accel_L (MC, A1, A2), Steps_3, A_C8_Accel_L)
           and then M_C8_Accel_L (MC, A1, A2) <= B_C8_Accel_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then Close (2.0 * A1 + A2, Plus (Times (2.0, T1), T2), 2.0 * A1 + A2, Steps_2, C8_Accel_A3)
           and then 2.0 * A1 + A2 <= C8_Accel_B2);
      Lemma_Sum
        (X1 => 2.0 * A1 + A2,
         X2 => A3,
         F1 => Plus (Times (2.0, T1), T2),
         F2 => T3,
         M1 => 2.0 * A1 + A2,
         M2 => A3,
         B1 => C8_Accel_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C8_Accel_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C8_Accel_A5);
      pragma Assert (In_Range (Plus (Plus (Times (2.0, T1), T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Accel_L (C, A1, A2), P, M_C8_Accel_L (MC, A1, A2), Steps_3, A_C8_Accel_L)
           and then M_C8_Accel_L (MC, A1, A2) <= B_C8_Accel_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then
             Close
               (2.0 * A1 + A2 + A3, Plus (Plus (Times (2.0, T1), T2), T3), 2.0 * A1 + A2 + A3, Steps_3, C8_Accel_A5)
           and then 2.0 * A1 + A2 + A3 <= C8_Accel_B4);
      Lemma_Product
        (X1 => X_C8_Accel_L (C, A1, A2),
         X2 => (2.0 * A1 + A2 + A3),
         F1 => P,
         F2 => Plus (Plus (Times (2.0, T1), T2), T3),
         M1 => M_C8_Accel_L (MC, A1, A2),
         M2 => (2.0 * A1 + A2 + A3),
         B1 => B_C8_Accel_L,
         B2 => C8_Accel_B4,
         U1 => Steps_3,
         U2 => Steps_3,
         A1 => A_C8_Accel_L,
         A2 => C8_Accel_A5,
         U  => Steps_7,
         A  => C8_Accel_A7);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Accel_L (C, A1, A2), P, M_C8_Accel_L (MC, A1, A2), Steps_3, A_C8_Accel_L)
           and then M_C8_Accel_L (MC, A1, A2) <= B_C8_Accel_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
           and then
             Close
               (X_C8_Accel_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
                Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
                M_C8_Accel_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
                Steps_7,
                C8_Accel_A7)
           and then M_C8_Accel_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) <= C8_Accel_B6);
      pragma Assert (C8_Accel_B6 <= B_C8_Accel);
      pragma Assert (C8_Accel_A7 <= A_C8_Accel);
      Lemma_Weaken
        (X_C8_Accel_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
         Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
         M_C8_Accel_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
         Steps_7,
         C8_Accel_A7,
         Steps_7,
         A_C8_Accel);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3))));
      pragma Assert (M_C8_Accel (MC, A1, A2, A3) <= B_C8_Accel);
      pragma
        Assert
          (Close
             (X_C8_Accel (C, A1, A2, A3),
              Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
              M_C8_Accel (MC, A1, A2, A3),
              Steps_7,
              A_C8_Accel));
   end Lemma_C8_Accel;

   procedure Lemma_C8_Vel_L_L_L (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel_L_L_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C8_Vel_L_L_L_B1 : constant := Crackle_Limit * Time_Limit;
      C8_Vel_L_L_L_B2 : constant := Time_Limit + Time_Limit;
      C8_Vel_L_L_L_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C8_Vel_L_L_L_B4 : constant := C8_Vel_L_L_L_B1 * C8_Vel_L_L_L_B2;
      C8_Vel_L_L_L_A5 : constant :=
        2.0 * (Eta * C8_Vel_L_L_L_B2 + C8_Vel_L_L_L_A3 * C8_Vel_L_L_L_B1 + Eta * C8_Vel_L_L_L_A3) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C8_Vel_L_L_L_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C8_Vel_L_L_L_B1,
         B2 => C8_Vel_L_L_L_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C8_Vel_L_L_L_A3,
         U  => Steps_3,
         A  => C8_Vel_L_L_L_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (C8_Vel_L_L_L_B4 <= B_C8_Vel_L_L_L);
      pragma Assert (C8_Vel_L_L_L_A5 <= A_C8_Vel_L_L_L);
      Lemma_Weaken
        (C * A1 * (A1 + A2),
         Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         Steps_3,
         C8_Vel_L_L_L_A5,
         Steps_3,
         A_C8_Vel_L_L_L);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (M_C8_Vel_L_L_L (MC, A1, A2) <= B_C8_Vel_L_L_L);
      pragma
        Assert
          (Close
             (X_C8_Vel_L_L_L (C, A1, A2),
              Times (Times (Cm, T1), Plus (T1, T2)),
              M_C8_Vel_L_L_L (MC, A1, A2),
              Steps_3,
              A_C8_Vel_L_L_L));
   end Lemma_C8_Vel_L_L_L;

   procedure Lemma_C8_Vel_L_L (P, Cm, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel_L_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Vel_L_L_B1 : constant := 2.0 * Time_Limit;
      C8_Vel_L_L_B2 : constant := C8_Vel_L_L_B1 + Time_Limit;
      C8_Vel_L_L_A3 : constant := 2.0 * (Eta + 0.0) + Eta;
      C8_Vel_L_L_B4 : constant := C8_Vel_L_L_B2 + Time_Limit;
      C8_Vel_L_L_A5 : constant := 2.0 * (C8_Vel_L_L_A3 + 0.0) + Eta;
      C8_Vel_L_L_B6 : constant := B_C8_Vel_L_L_L * C8_Vel_L_L_B4;
      C8_Vel_L_L_A7 : constant :=
        2.0 * (A_C8_Vel_L_L_L * C8_Vel_L_L_B4 + C8_Vel_L_L_A5 * B_C8_Vel_L_L_L + A_C8_Vel_L_L_L * C8_Vel_L_L_A5) + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C8_Vel_L_L_L (R (Cm), R (T1), R (T2)),
                   P,
                   M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)),
                   Steps_3,
                   A_C8_Vel_L_L_L)
              and then M_C8_Vel_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Vel_L_L_L)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C8_Vel_L_L_L (C, A1, A2), P, M_C8_Vel_L_L_L (MC, A1, A2), B_C8_Vel_L_L_L, Steps_3, A_C8_Vel_L_L_L);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L_L (C, A1, A2), P, M_C8_Vel_L_L_L (MC, A1, A2), Steps_3, A_C8_Vel_L_L_L)
           and then M_C8_Vel_L_L_L (MC, A1, A2) <= B_C8_Vel_L_L_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then Close (2.0 * A1, Times (2.0, T1), 2.0 * A1, Steps_1, Eta)
           and then 2.0 * A1 <= C8_Vel_L_L_B1);
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C8_Vel_L_L_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Vel_L_L_A3);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L_L (C, A1, A2), P, M_C8_Vel_L_L_L (MC, A1, A2), Steps_3, A_C8_Vel_L_L_L)
           and then M_C8_Vel_L_L_L (MC, A1, A2) <= B_C8_Vel_L_L_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then Close (2.0 * A1 + A2, Plus (Times (2.0, T1), T2), 2.0 * A1 + A2, Steps_2, C8_Vel_L_L_A3)
           and then 2.0 * A1 + A2 <= C8_Vel_L_L_B2);
      Lemma_Sum
        (X1 => 2.0 * A1 + A2,
         X2 => A3,
         F1 => Plus (Times (2.0, T1), T2),
         F2 => T3,
         M1 => 2.0 * A1 + A2,
         M2 => A3,
         B1 => C8_Vel_L_L_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C8_Vel_L_L_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C8_Vel_L_L_A5);
      pragma Assert (In_Range (Plus (Plus (Times (2.0, T1), T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L_L (C, A1, A2), P, M_C8_Vel_L_L_L (MC, A1, A2), Steps_3, A_C8_Vel_L_L_L)
           and then M_C8_Vel_L_L_L (MC, A1, A2) <= B_C8_Vel_L_L_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then
             Close
               (2.0 * A1 + A2 + A3, Plus (Plus (Times (2.0, T1), T2), T3), 2.0 * A1 + A2 + A3, Steps_3, C8_Vel_L_L_A5)
           and then 2.0 * A1 + A2 + A3 <= C8_Vel_L_L_B4);
      Lemma_Product
        (X1 => X_C8_Vel_L_L_L (C, A1, A2),
         X2 => (2.0 * A1 + A2 + A3),
         F1 => P,
         F2 => Plus (Plus (Times (2.0, T1), T2), T3),
         M1 => M_C8_Vel_L_L_L (MC, A1, A2),
         M2 => (2.0 * A1 + A2 + A3),
         B1 => B_C8_Vel_L_L_L,
         B2 => C8_Vel_L_L_B4,
         U1 => Steps_3,
         U2 => Steps_3,
         A1 => A_C8_Vel_L_L_L,
         A2 => C8_Vel_L_L_A5,
         U  => Steps_7,
         A  => C8_Vel_L_L_A7);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L_L (C, A1, A2), P, M_C8_Vel_L_L_L (MC, A1, A2), Steps_3, A_C8_Vel_L_L_L)
           and then M_C8_Vel_L_L_L (MC, A1, A2) <= B_C8_Vel_L_L_L
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
           and then
             Close
               (X_C8_Vel_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
                Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
                M_C8_Vel_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
                Steps_7,
                C8_Vel_L_L_A7)
           and then M_C8_Vel_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) <= C8_Vel_L_L_B6);
      pragma Assert (C8_Vel_L_L_B6 <= B_C8_Vel_L_L);
      pragma Assert (C8_Vel_L_L_A7 <= A_C8_Vel_L_L);
      Lemma_Weaken
        (X_C8_Vel_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
         Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
         M_C8_Vel_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
         Steps_7,
         C8_Vel_L_L_A7,
         Steps_7,
         A_C8_Vel_L_L);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3))));
      pragma Assert (M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L);
      pragma
        Assert
          (Close
             (X_C8_Vel_L_L (C, A1, A2, A3),
              Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
              M_C8_Vel_L_L (MC, A1, A2, A3),
              Steps_7,
              A_C8_Vel_L_L));
   end Lemma_C8_Vel_L_L;

   procedure Lemma_C8_Vel (P, Cm, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Vel_B1  : constant := 4.0 * Time_Limit;
      C8_Vel_B2  : constant := 2.0 * Time_Limit;
      C8_Vel_B3  : constant := C8_Vel_B1 + C8_Vel_B2;
      C8_Vel_A4  : constant := 2.0 * (Eta + Eta) + Eta;
      C8_Vel_B5  : constant := C8_Vel_B3 + Time_Limit;
      C8_Vel_A6  : constant := 2.0 * (C8_Vel_A4 + 0.0) + Eta;
      C8_Vel_B7  : constant := B_C8_Vel_L_L * C8_Vel_B5;
      C8_Vel_A8  : constant :=
        2.0 * (A_C8_Vel_L_L * C8_Vel_B5 + C8_Vel_A6 * B_C8_Vel_L_L + A_C8_Vel_L_L * C8_Vel_A6) + Eta;
      C8_Vel_B9  : constant := C8_Vel_B7 / 2.0;
      C8_Vel_A10 : constant := C8_Vel_A8 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C8_Vel_L_L (R (Cm), R (T1), R (T2), R (T3)),
                   P,
                   M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)),
                   Steps_7,
                   A_C8_Vel_L_L)
              and then M_C8_Vel_L_L (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel_L_L)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), B_C8_Vel_L_L, Steps_7, A_C8_Vel_L_L);
      pragma Assert (R (4.0) = 4.0);
      Lemma_Exact (4.0, 4.0);
      Lemma_Product
        (X1 => 4.0,
         X2 => A1,
         F1 => 4.0,
         F2 => T1,
         M1 => 4.0,
         M2 => A1,
         B1 => 4.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (4.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then Close (4.0 * A1, Times (4.0, T1), 4.0 * A1, Steps_1, Eta)
           and then 4.0 * A1 <= C8_Vel_B1);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A2,
         F1 => 2.0,
         F2 => T2,
         M1 => 2.0,
         M2 => A2,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then In_Range (Times (2.0, T2))
           and then Close (4.0 * A1, Times (4.0, T1), 4.0 * A1, Steps_1, Eta)
           and then 4.0 * A1 <= C8_Vel_B1
           and then Close (2.0 * A2, Times (2.0, T2), 2.0 * A2, Steps_1, Eta)
           and then 2.0 * A2 <= C8_Vel_B2);
      Lemma_Sum
        (X1 => 4.0 * A1,
         X2 => 2.0 * A2,
         F1 => Times (4.0, T1),
         F2 => Times (2.0, T2),
         M1 => 4.0 * A1,
         M2 => 2.0 * A2,
         B1 => C8_Vel_B1,
         B2 => C8_Vel_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_2,
         A  => C8_Vel_A4);
      pragma Assert (In_Range (Plus (Times (4.0, T1), Times (2.0, T2))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then In_Range (Times (2.0, T2))
           and then In_Range (Plus (Times (4.0, T1), Times (2.0, T2)))
           and then
             Close
               (4.0 * A1 + 2.0 * A2, Plus (Times (4.0, T1), Times (2.0, T2)), 4.0 * A1 + 2.0 * A2, Steps_2, C8_Vel_A4)
           and then 4.0 * A1 + 2.0 * A2 <= C8_Vel_B3);
      Lemma_Sum
        (X1 => 4.0 * A1 + 2.0 * A2,
         X2 => A3,
         F1 => Plus (Times (4.0, T1), Times (2.0, T2)),
         F2 => T3,
         M1 => 4.0 * A1 + 2.0 * A2,
         M2 => A3,
         B1 => C8_Vel_B3,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C8_Vel_A4,
         A2 => 0.0,
         U  => Steps_3,
         A  => C8_Vel_A6);
      pragma Assert (In_Range (Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then In_Range (Times (2.0, T2))
           and then In_Range (Plus (Times (4.0, T1), Times (2.0, T2)))
           and then In_Range (Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3))
           and then
             Close
               (4.0 * A1 + 2.0 * A2 + A3,
                Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3),
                4.0 * A1 + 2.0 * A2 + A3,
                Steps_3,
                C8_Vel_A6)
           and then 4.0 * A1 + 2.0 * A2 + A3 <= C8_Vel_B5);
      Lemma_Product
        (X1 => X_C8_Vel_L_L (C, A1, A2, A3),
         X2 => (4.0 * A1 + 2.0 * A2 + A3),
         F1 => P,
         F2 => Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3),
         M1 => M_C8_Vel_L_L (MC, A1, A2, A3),
         M2 => (4.0 * A1 + 2.0 * A2 + A3),
         B1 => B_C8_Vel_L_L,
         B2 => C8_Vel_B5,
         U1 => Steps_7,
         U2 => Steps_3,
         A1 => A_C8_Vel_L_L,
         A2 => C8_Vel_A6,
         U  => Steps_11,
         A  => C8_Vel_A8);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then In_Range (Times (2.0, T2))
           and then In_Range (Plus (Times (4.0, T1), Times (2.0, T2)))
           and then In_Range (Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3))
           and then In_Range (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)))
           and then
             Close
               (X_C8_Vel_L_L (C, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3),
                Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)),
                M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3),
                Steps_11,
                C8_Vel_A8)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) <= C8_Vel_B7);
      Lemma_Over_2
        (X_C8_Vel_L_L (C, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3),
         Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)),
         M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3),
         C8_Vel_B7,
         Steps_11,
         C8_Vel_A8,
         Steps_12,
         C8_Vel_A10);
      pragma Assert (In_Range (Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Vel_L_L (C, A1, A2, A3), P, M_C8_Vel_L_L (MC, A1, A2, A3), Steps_7, A_C8_Vel_L_L)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) <= B_C8_Vel_L_L
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (4.0, T1))
           and then In_Range (Times (2.0, T2))
           and then In_Range (Plus (Times (4.0, T1), Times (2.0, T2)))
           and then In_Range (Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3))
           and then In_Range (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)))
           and then In_Range (Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0))
           and then
             Close
               (X_C8_Vel_L_L (C, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0,
                Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0),
                M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0,
                Steps_12,
                C8_Vel_A10)
           and then M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0 <= C8_Vel_B9);
      pragma Assert (C8_Vel_B9 <= B_C8_Vel);
      pragma Assert (C8_Vel_A10 <= A_C8_Vel);
      Lemma_Weaken
        (X_C8_Vel_L_L (C, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0,
         Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0),
         M_C8_Vel_L_L (MC, A1, A2, A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0,
         Steps_12,
         C8_Vel_A10,
         Steps_12,
         A_C8_Vel);
      pragma Assert (In_Range (Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0)));
      pragma Assert (M_C8_Vel (MC, A1, A2, A3) <= B_C8_Vel);
      pragma
        Assert
          (Close
             (X_C8_Vel (C, A1, A2, A3),
              Over (Times (P, Plus (Plus (Times (4.0, T1), Times (2.0, T2)), T3)), 2.0),
              M_C8_Vel (MC, A1, A2, A3),
              Steps_12,
              A_C8_Vel));
   end Lemma_C8_Vel;

   procedure Lemma_C8_Dist_L_L_L (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_L_L);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C8_Dist_L_L_L_B1 : constant := Crackle_Limit * Time_Limit;
      C8_Dist_L_L_L_B2 : constant := Time_Limit + Time_Limit;
      C8_Dist_L_L_L_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C8_Dist_L_L_L_B4 : constant := C8_Dist_L_L_L_B1 * C8_Dist_L_L_L_B2;
      C8_Dist_L_L_L_A5 : constant :=
        2.0 * (Eta * C8_Dist_L_L_L_B2 + C8_Dist_L_L_L_A3 * C8_Dist_L_L_L_B1 + Eta * C8_Dist_L_L_L_A3) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C8_Dist_L_L_L_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C8_Dist_L_L_L_B1,
         B2 => C8_Dist_L_L_L_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C8_Dist_L_L_L_A3,
         U  => Steps_3,
         A  => C8_Dist_L_L_L_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (C8_Dist_L_L_L_B4 <= B_C8_Dist_L_L_L);
      pragma Assert (C8_Dist_L_L_L_A5 <= A_C8_Dist_L_L_L);
      Lemma_Weaken
        (C * A1 * (A1 + A2),
         Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         Steps_3,
         C8_Dist_L_L_L_A5,
         Steps_3,
         A_C8_Dist_L_L_L);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L);
      pragma
        Assert
          (Close
             (X_C8_Dist_L_L_L (C, A1, A2),
              Times (Times (Cm, T1), Plus (T1, T2)),
              M_C8_Dist_L_L_L (MC, A1, A2),
              Steps_3,
              A_C8_Dist_L_L_L));
   end Lemma_C8_Dist_L_L_L;

   procedure Lemma_C8_Dist_L_R_1 (T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_1);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C8_Dist_L_R_1_B1 : constant := Time_Limit * Time_Limit;
      C8_Dist_L_R_1_B2 : constant := 27.0 * C8_Dist_L_R_1_B1;
      C8_Dist_L_R_1_A3 : constant := 2.0 * (0.0 * C8_Dist_L_R_1_B1 + Eta * 27.0 + 0.0 * Eta) + Eta;
      C8_Dist_L_R_1_B4 : constant := 27.0 * Time_Limit;
      C8_Dist_L_R_1_B5 : constant := C8_Dist_L_R_1_B4 * Time_Limit;
      C8_Dist_L_R_1_A6 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C8_Dist_L_R_1_B4 + Eta * 0.0) + Eta;
      C8_Dist_L_R_1_B7 : constant := C8_Dist_L_R_1_B2 + C8_Dist_L_R_1_B5;
      C8_Dist_L_R_1_A8 : constant := 2.0 * (C8_Dist_L_R_1_A3 + C8_Dist_L_R_1_A6) + Eta;
   begin
      if not (Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      pragma Assert (R (27.0) = 27.0);
      Lemma_Exact (27.0, 27.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      Lemma_Product
        (X1 => 27.0,
         X2 => (A1 * A1),
         F1 => 27.0,
         F2 => Times (T1, T1),
         M1 => 27.0,
         M2 => (A1 * A1),
         B1 => 27.0,
         B2 => C8_Dist_L_R_1_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C8_Dist_L_R_1_A3);
      pragma Assert (In_Range (Times (27.0, Times (T1, T1))));
      Lemma_Product
        (X1 => 27.0,
         X2 => A1,
         F1 => 27.0,
         F2 => T1,
         M1 => 27.0,
         M2 => A1,
         B1 => 27.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (27.0, T1)));
      Lemma_Product
        (X1 => 27.0 * A1,
         X2 => A2,
         F1 => Times (27.0, T1),
         F2 => T2,
         M1 => 27.0 * A1,
         M2 => A2,
         B1 => C8_Dist_L_R_1_B4,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Dist_L_R_1_A6);
      pragma Assert (In_Range (Times (Times (27.0, T1), T2)));
      Lemma_Sum
        (X1 => 27.0 * (A1 * A1),
         X2 => 27.0 * A1 * A2,
         F1 => Times (27.0, Times (T1, T1)),
         F2 => Times (Times (27.0, T1), T2),
         M1 => 27.0 * (A1 * A1),
         M2 => 27.0 * A1 * A2,
         B1 => C8_Dist_L_R_1_B2,
         B2 => C8_Dist_L_R_1_B5,
         U1 => Steps_2,
         U2 => Steps_2,
         A1 => C8_Dist_L_R_1_A3,
         A2 => C8_Dist_L_R_1_A6,
         U  => Steps_3,
         A  => C8_Dist_L_R_1_A8);
      pragma Assert (In_Range (Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2))));
      pragma Assert (C8_Dist_L_R_1_B7 <= B_C8_Dist_L_R_1);
      pragma Assert (C8_Dist_L_R_1_A8 <= A_C8_Dist_L_R_1);
      Lemma_Weaken
        (27.0 * (A1 * A1) + 27.0 * A1 * A2,
         Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2)),
         27.0 * (A1 * A1) + 27.0 * A1 * A2,
         Steps_3,
         C8_Dist_L_R_1_A8,
         Steps_3,
         A_C8_Dist_L_R_1);
      pragma Assert (In_Range (Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2))));
      pragma Assert (M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1);
      pragma
        Assert
          (Close
             (X_C8_Dist_L_R_1 (A1, A2),
              Plus (Times (27.0, Times (T1, T1)), Times (Times (27.0, T1), T2)),
              M_C8_Dist_L_R_1 (A1, A2),
              Steps_3,
              A_C8_Dist_L_R_1));
   end Lemma_C8_Dist_L_R_1;

   procedure Lemma_C8_Dist_L_R_2 (P, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_2);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Dist_L_R_2_B1  : constant := 14.0 * Time_Limit;
      C8_Dist_L_R_2_B2  : constant := C8_Dist_L_R_2_B1 * Time_Limit;
      C8_Dist_L_R_2_A3  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C8_Dist_L_R_2_B1 + Eta * 0.0) + Eta;
      C8_Dist_L_R_2_B4  : constant := B_C8_Dist_L_R_1 + C8_Dist_L_R_2_B2;
      C8_Dist_L_R_2_A5  : constant := 2.0 * (A_C8_Dist_L_R_1 + C8_Dist_L_R_2_A3) + Eta;
      C8_Dist_L_R_2_B6  : constant := Time_Limit * Time_Limit;
      C8_Dist_L_R_2_B7  : constant := 7.0 * C8_Dist_L_R_2_B6;
      C8_Dist_L_R_2_A8  : constant := 2.0 * (0.0 * C8_Dist_L_R_2_B6 + Eta * 7.0 + 0.0 * Eta) + Eta;
      C8_Dist_L_R_2_B9  : constant := C8_Dist_L_R_2_B4 + C8_Dist_L_R_2_B7;
      C8_Dist_L_R_2_A10 : constant := 2.0 * (C8_Dist_L_R_2_A5 + C8_Dist_L_R_2_A8) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close (X_C8_Dist_L_R_1 (R (T1), R (T2)), P, M_C8_Dist_L_R_1 (R (T1), R (T2)), Steps_3, A_C8_Dist_L_R_1)
              and then M_C8_Dist_L_R_1 (R (T1), R (T2)) <= B_C8_Dist_L_R_1)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), B_C8_Dist_L_R_1, Steps_3, A_C8_Dist_L_R_1);
      pragma Assert (R (14.0) = 14.0);
      Lemma_Exact (14.0, 14.0);
      Lemma_Product
        (X1 => 14.0,
         X2 => A1,
         F1 => 14.0,
         F2 => T1,
         M1 => 14.0,
         M2 => A1,
         B1 => 14.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (14.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then Close (14.0 * A1, Times (14.0, T1), 14.0 * A1, Steps_1, Eta)
           and then 14.0 * A1 <= C8_Dist_L_R_2_B1);
      Lemma_Product
        (X1 => 14.0 * A1,
         X2 => A3,
         F1 => Times (14.0, T1),
         F2 => T3,
         M1 => 14.0 * A1,
         M2 => A3,
         B1 => C8_Dist_L_R_2_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Dist_L_R_2_A3);
      pragma Assert (In_Range (Times (Times (14.0, T1), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then In_Range (Times (Times (14.0, T1), T3))
           and then Close (14.0 * A1 * A3, Times (Times (14.0, T1), T3), 14.0 * A1 * A3, Steps_2, C8_Dist_L_R_2_A3)
           and then 14.0 * A1 * A3 <= C8_Dist_L_R_2_B2);
      Lemma_Sum
        (X1 => X_C8_Dist_L_R_1 (A1, A2),
         X2 => 14.0 * A1 * A3,
         F1 => P,
         F2 => Times (Times (14.0, T1), T3),
         M1 => M_C8_Dist_L_R_1 (A1, A2),
         M2 => 14.0 * A1 * A3,
         B1 => B_C8_Dist_L_R_1,
         B2 => C8_Dist_L_R_2_B2,
         U1 => Steps_3,
         U2 => Steps_2,
         A1 => A_C8_Dist_L_R_1,
         A2 => C8_Dist_L_R_2_A3,
         U  => Steps_4,
         A  => C8_Dist_L_R_2_A5);
      pragma Assert (In_Range (Plus (P, Times (Times (14.0, T1), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then In_Range (Times (Times (14.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (14.0, T1), T3)))
           and then
             Close
               (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Plus (P, Times (Times (14.0, T1), T3)),
                M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Steps_4,
                C8_Dist_L_R_2_A5)
           and then M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 <= C8_Dist_L_R_2_B4);
      pragma Assert (R (7.0) = 7.0);
      Lemma_Exact (7.0, 7.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then In_Range (Times (Times (14.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (14.0, T1), T3)))
           and then In_Range (Times (T2, T2))
           and then
             Close
               (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Plus (P, Times (Times (14.0, T1), T3)),
                M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Steps_4,
                C8_Dist_L_R_2_A5)
           and then M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 <= C8_Dist_L_R_2_B4
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C8_Dist_L_R_2_B6);
      Lemma_Product
        (X1 => 7.0,
         X2 => (A2 * A2),
         F1 => 7.0,
         F2 => Times (T2, T2),
         M1 => 7.0,
         M2 => (A2 * A2),
         B1 => 7.0,
         B2 => C8_Dist_L_R_2_B6,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C8_Dist_L_R_2_A8);
      pragma Assert (In_Range (Times (7.0, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then In_Range (Times (Times (14.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (14.0, T1), T3)))
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (7.0, Times (T2, T2)))
           and then
             Close
               (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Plus (P, Times (Times (14.0, T1), T3)),
                M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
                Steps_4,
                C8_Dist_L_R_2_A5)
           and then M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 <= C8_Dist_L_R_2_B4
           and then Close (7.0 * (A2 * A2), Times (7.0, Times (T2, T2)), 7.0 * (A2 * A2), Steps_2, C8_Dist_L_R_2_A8)
           and then 7.0 * (A2 * A2) <= C8_Dist_L_R_2_B7);
      Lemma_Sum
        (X1 => X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
         X2 => 7.0 * (A2 * A2),
         F1 => Plus (P, Times (Times (14.0, T1), T3)),
         F2 => Times (7.0, Times (T2, T2)),
         M1 => M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3,
         M2 => 7.0 * (A2 * A2),
         B1 => C8_Dist_L_R_2_B4,
         B2 => C8_Dist_L_R_2_B7,
         U1 => Steps_4,
         U2 => Steps_2,
         A1 => C8_Dist_L_R_2_A5,
         A2 => C8_Dist_L_R_2_A8,
         U  => Steps_5,
         A  => C8_Dist_L_R_2_A10);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_1 (A1, A2), P, M_C8_Dist_L_R_1 (A1, A2), Steps_3, A_C8_Dist_L_R_1)
           and then M_C8_Dist_L_R_1 (A1, A2) <= B_C8_Dist_L_R_1
           and then R (14.0) = 14.0
           and then Close (14.0, 14.0, 14.0, 0.0, 0.0)
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (14.0, T1))
           and then In_Range (Times (Times (14.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (14.0, T1), T3)))
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (7.0, Times (T2, T2)))
           and then In_Range (Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))))
           and then
             Close
               (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2),
                Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))),
                M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2),
                Steps_5,
                C8_Dist_L_R_2_A10)
           and then M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2) <= C8_Dist_L_R_2_B9);
      pragma Assert (C8_Dist_L_R_2_B9 <= B_C8_Dist_L_R_2);
      pragma Assert (C8_Dist_L_R_2_A10 <= A_C8_Dist_L_R_2);
      Lemma_Weaken
        (X_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2),
         Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))),
         M_C8_Dist_L_R_1 (A1, A2) + 14.0 * A1 * A3 + 7.0 * (A2 * A2),
         Steps_5,
         C8_Dist_L_R_2_A10,
         Steps_5,
         A_C8_Dist_L_R_2);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2)))));
      pragma Assert (M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2);
      pragma
        Assert
          (Close
             (X_C8_Dist_L_R_2 (A1, A2, A3),
              Plus (Plus (P, Times (Times (14.0, T1), T3)), Times (7.0, Times (T2, T2))),
              M_C8_Dist_L_R_2 (A1, A2, A3),
              Steps_5,
              A_C8_Dist_L_R_2));
   end Lemma_C8_Dist_L_R_2;

   procedure Lemma_C8_Dist_L_R_3 (P, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_3);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Dist_L_R_3_B1  : constant := 7.0 * Time_Limit;
      C8_Dist_L_R_3_B2  : constant := C8_Dist_L_R_3_B1 * Time_Limit;
      C8_Dist_L_R_3_A3  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C8_Dist_L_R_3_B1 + Eta * 0.0) + Eta;
      C8_Dist_L_R_3_B4  : constant := B_C8_Dist_L_R_2 + C8_Dist_L_R_3_B2;
      C8_Dist_L_R_3_A5  : constant := 2.0 * (A_C8_Dist_L_R_2 + C8_Dist_L_R_3_A3) + Eta;
      C8_Dist_L_R_3_B6  : constant := Time_Limit * Time_Limit;
      C8_Dist_L_R_3_B7  : constant := 2.0 * C8_Dist_L_R_3_B6;
      C8_Dist_L_R_3_A8  : constant := 2.0 * (0.0 * C8_Dist_L_R_3_B6 + Eta * 2.0 + 0.0 * Eta) + Eta;
      C8_Dist_L_R_3_B9  : constant := C8_Dist_L_R_3_B4 + C8_Dist_L_R_3_B7;
      C8_Dist_L_R_3_A10 : constant := 2.0 * (C8_Dist_L_R_3_A5 + C8_Dist_L_R_3_A8) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
                   P,
                   M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)),
                   Steps_5,
                   A_C8_Dist_L_R_2)
              and then M_C8_Dist_L_R_2 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_2)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), B_C8_Dist_L_R_2, Steps_5, A_C8_Dist_L_R_2);
      pragma Assert (R (7.0) = 7.0);
      Lemma_Exact (7.0, 7.0);
      Lemma_Product
        (X1 => 7.0,
         X2 => A2,
         F1 => 7.0,
         F2 => T2,
         M1 => 7.0,
         M2 => A2,
         B1 => 7.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (7.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then Close (7.0 * A2, Times (7.0, T2), 7.0 * A2, Steps_1, Eta)
           and then 7.0 * A2 <= C8_Dist_L_R_3_B1);
      Lemma_Product
        (X1 => 7.0 * A2,
         X2 => A3,
         F1 => Times (7.0, T2),
         F2 => T3,
         M1 => 7.0 * A2,
         M2 => A3,
         B1 => C8_Dist_L_R_3_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Dist_L_R_3_A3);
      pragma Assert (In_Range (Times (Times (7.0, T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then In_Range (Times (Times (7.0, T2), T3))
           and then Close (7.0 * A2 * A3, Times (Times (7.0, T2), T3), 7.0 * A2 * A3, Steps_2, C8_Dist_L_R_3_A3)
           and then 7.0 * A2 * A3 <= C8_Dist_L_R_3_B2);
      Lemma_Sum
        (X1 => X_C8_Dist_L_R_2 (A1, A2, A3),
         X2 => 7.0 * A2 * A3,
         F1 => P,
         F2 => Times (Times (7.0, T2), T3),
         M1 => M_C8_Dist_L_R_2 (A1, A2, A3),
         M2 => 7.0 * A2 * A3,
         B1 => B_C8_Dist_L_R_2,
         B2 => C8_Dist_L_R_3_B2,
         U1 => Steps_5,
         U2 => Steps_2,
         A1 => A_C8_Dist_L_R_2,
         A2 => C8_Dist_L_R_3_A3,
         U  => Steps_6,
         A  => C8_Dist_L_R_3_A5);
      pragma Assert (In_Range (Plus (P, Times (Times (7.0, T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then In_Range (Times (Times (7.0, T2), T3))
           and then In_Range (Plus (P, Times (Times (7.0, T2), T3)))
           and then
             Close
               (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Plus (P, Times (Times (7.0, T2), T3)),
                M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Steps_6,
                C8_Dist_L_R_3_A5)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 <= C8_Dist_L_R_3_B4);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then In_Range (Times (Times (7.0, T2), T3))
           and then In_Range (Plus (P, Times (Times (7.0, T2), T3)))
           and then In_Range (Times (T3, T3))
           and then
             Close
               (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Plus (P, Times (Times (7.0, T2), T3)),
                M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Steps_6,
                C8_Dist_L_R_3_A5)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 <= C8_Dist_L_R_3_B4
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C8_Dist_L_R_3_B6);
      Lemma_Product
        (X1 => 2.0,
         X2 => (A3 * A3),
         F1 => 2.0,
         F2 => Times (T3, T3),
         M1 => 2.0,
         M2 => (A3 * A3),
         B1 => 2.0,
         B2 => C8_Dist_L_R_3_B6,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C8_Dist_L_R_3_A8);
      pragma Assert (In_Range (Times (2.0, Times (T3, T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then In_Range (Times (Times (7.0, T2), T3))
           and then In_Range (Plus (P, Times (Times (7.0, T2), T3)))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (2.0, Times (T3, T3)))
           and then
             Close
               (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Plus (P, Times (Times (7.0, T2), T3)),
                M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
                Steps_6,
                C8_Dist_L_R_3_A5)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 <= C8_Dist_L_R_3_B4
           and then Close (2.0 * (A3 * A3), Times (2.0, Times (T3, T3)), 2.0 * (A3 * A3), Steps_2, C8_Dist_L_R_3_A8)
           and then 2.0 * (A3 * A3) <= C8_Dist_L_R_3_B7);
      Lemma_Sum
        (X1 => X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
         X2 => 2.0 * (A3 * A3),
         F1 => Plus (P, Times (Times (7.0, T2), T3)),
         F2 => Times (2.0, Times (T3, T3)),
         M1 => M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3,
         M2 => 2.0 * (A3 * A3),
         B1 => C8_Dist_L_R_3_B4,
         B2 => C8_Dist_L_R_3_B7,
         U1 => Steps_6,
         U2 => Steps_2,
         A1 => C8_Dist_L_R_3_A5,
         A2 => C8_Dist_L_R_3_A8,
         U  => Steps_7,
         A  => C8_Dist_L_R_3_A10);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_R_2 (A1, A2, A3), P, M_C8_Dist_L_R_2 (A1, A2, A3), Steps_5, A_C8_Dist_L_R_2)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) <= B_C8_Dist_L_R_2
           and then R (7.0) = 7.0
           and then Close (7.0, 7.0, 7.0, 0.0, 0.0)
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (7.0, T2))
           and then In_Range (Times (Times (7.0, T2), T3))
           and then In_Range (Plus (P, Times (Times (7.0, T2), T3)))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (2.0, Times (T3, T3)))
           and then In_Range (Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))))
           and then
             Close
               (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3),
                Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))),
                M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3),
                Steps_7,
                C8_Dist_L_R_3_A10)
           and then M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3) <= C8_Dist_L_R_3_B9);
      pragma Assert (C8_Dist_L_R_3_B9 <= B_C8_Dist_L_R_3);
      pragma Assert (C8_Dist_L_R_3_A10 <= A_C8_Dist_L_R_3);
      Lemma_Weaken
        (X_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3),
         Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))),
         M_C8_Dist_L_R_2 (A1, A2, A3) + 7.0 * A2 * A3 + 2.0 * (A3 * A3),
         Steps_7,
         C8_Dist_L_R_3_A10,
         Steps_7,
         A_C8_Dist_L_R_3);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3)))));
      pragma Assert (M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3);
      pragma
        Assert
          (Close
             (X_C8_Dist_L_R_3 (A1, A2, A3),
              Plus (Plus (P, Times (Times (7.0, T2), T3)), Times (2.0, Times (T3, T3))),
              M_C8_Dist_L_R_3 (A1, A2, A3),
              Steps_7,
              A_C8_Dist_L_R_3));
   end Lemma_C8_Dist_L_R_3;

   procedure Lemma_C8_Dist (P, Q, Cm, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C8_Dist_B1  : constant := 2.0 * Time_Limit;
      C8_Dist_B2  : constant := C8_Dist_B1 + Time_Limit;
      C8_Dist_A3  : constant := 2.0 * (Eta + 0.0) + Eta;
      C8_Dist_B4  : constant := C8_Dist_B2 + Time_Limit;
      C8_Dist_A5  : constant := 2.0 * (C8_Dist_A3 + 0.0) + Eta;
      C8_Dist_B6  : constant := B_C8_Dist_L_L_L * C8_Dist_B4;
      C8_Dist_A7  : constant :=
        2.0 * (A_C8_Dist_L_L_L * C8_Dist_B4 + C8_Dist_A5 * B_C8_Dist_L_L_L + A_C8_Dist_L_L_L * C8_Dist_A5) + Eta;
      C8_Dist_B8  : constant := C8_Dist_B6 * B_C8_Dist_L_R_3;
      C8_Dist_A9  : constant :=
        2.0 * (C8_Dist_A7 * B_C8_Dist_L_R_3 + A_C8_Dist_L_R_3 * C8_Dist_B6 + C8_Dist_A7 * A_C8_Dist_L_R_3) + Eta;
      C8_Dist_B10 : constant := C8_Dist_B8 / 12.0;
      C8_Dist_A11 : constant := C8_Dist_A9 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C8_Dist_L_L_L (R (Cm), R (T1), R (T2)),
                   P,
                   M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)),
                   Steps_3,
                   A_C8_Dist_L_L_L)
              and then M_C8_Dist_L_L_L (abs R (Cm), R (T1), R (T2)) <= B_C8_Dist_L_L_L
              and then
                Close
                  (X_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                   Q,
                   M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                   Steps_7,
                   A_C8_Dist_L_R_3)
              and then M_C8_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C8_Dist_L_R_3)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), B_C8_Dist_L_L_L, Steps_3, A_C8_Dist_L_L_L);
      Lemma_In_Range
        (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), B_C8_Dist_L_R_3, Steps_7, A_C8_Dist_L_R_3);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then Close (2.0 * A1, Times (2.0, T1), 2.0 * A1, Steps_1, Eta)
           and then 2.0 * A1 <= C8_Dist_B1);
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C8_Dist_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C8_Dist_A3);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then Close (2.0 * A1 + A2, Plus (Times (2.0, T1), T2), 2.0 * A1 + A2, Steps_2, C8_Dist_A3)
           and then 2.0 * A1 + A2 <= C8_Dist_B2);
      Lemma_Sum
        (X1 => 2.0 * A1 + A2,
         X2 => A3,
         F1 => Plus (Times (2.0, T1), T2),
         F2 => T3,
         M1 => 2.0 * A1 + A2,
         M2 => A3,
         B1 => C8_Dist_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C8_Dist_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C8_Dist_A5);
      pragma Assert (In_Range (Plus (Plus (Times (2.0, T1), T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then
             Close (2.0 * A1 + A2 + A3, Plus (Plus (Times (2.0, T1), T2), T3), 2.0 * A1 + A2 + A3, Steps_3, C8_Dist_A5)
           and then 2.0 * A1 + A2 + A3 <= C8_Dist_B4);
      Lemma_Product
        (X1 => X_C8_Dist_L_L_L (C, A1, A2),
         X2 => (2.0 * A1 + A2 + A3),
         F1 => P,
         F2 => Plus (Plus (Times (2.0, T1), T2), T3),
         M1 => M_C8_Dist_L_L_L (MC, A1, A2),
         M2 => (2.0 * A1 + A2 + A3),
         B1 => B_C8_Dist_L_L_L,
         B2 => C8_Dist_B4,
         U1 => Steps_3,
         U2 => Steps_3,
         A1 => A_C8_Dist_L_L_L,
         A2 => C8_Dist_A5,
         U  => Steps_7,
         A  => C8_Dist_A7);
      pragma Assert (In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
           and then
             Close
               (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
                Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
                M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
                Steps_7,
                C8_Dist_A7)
           and then M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) <= C8_Dist_B6);
      Lemma_Product
        (X1 => X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3),
         X2 => X_C8_Dist_L_R_3 (A1, A2, A3),
         F1 => Times (P, Plus (Plus (Times (2.0, T1), T2), T3)),
         F2 => Q,
         M1 => M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3),
         M2 => M_C8_Dist_L_R_3 (A1, A2, A3),
         B1 => C8_Dist_B6,
         B2 => B_C8_Dist_L_R_3,
         U1 => Steps_7,
         U2 => Steps_7,
         A1 => C8_Dist_A7,
         A2 => A_C8_Dist_L_R_3,
         U  => Steps_15,
         A  => C8_Dist_A9);
      pragma Assert (In_Range (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
           and then In_Range (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q))
           and then
             Close
               (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3) * X_C8_Dist_L_R_3 (A1, A2, A3),
                Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q),
                M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3),
                Steps_15,
                C8_Dist_A9)
           and then M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3) <= C8_Dist_B8);
      Lemma_Over_12
        (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3) * X_C8_Dist_L_R_3 (A1, A2, A3),
         Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q),
         M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3),
         C8_Dist_B8,
         Steps_15,
         C8_Dist_A9,
         Steps_16,
         C8_Dist_A11);
      pragma Assert (In_Range (Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C8_Dist_L_L_L (C, A1, A2), P, M_C8_Dist_L_L_L (MC, A1, A2), Steps_3, A_C8_Dist_L_L_L)
           and then M_C8_Dist_L_L_L (MC, A1, A2) <= B_C8_Dist_L_L_L
           and then In_Range (Q)
           and then Close (X_C8_Dist_L_R_3 (A1, A2, A3), Q, M_C8_Dist_L_R_3 (A1, A2, A3), Steps_7, A_C8_Dist_L_R_3)
           and then M_C8_Dist_L_R_3 (A1, A2, A3) <= B_C8_Dist_L_R_3
           and then R (2.0) = 2.0
           and then Close (2.0, 2.0, 2.0, 0.0, 0.0)
           and then In_Range (Times (2.0, T1))
           and then In_Range (Plus (Times (2.0, T1), T2))
           and then In_Range (Plus (Plus (Times (2.0, T1), T2), T3))
           and then In_Range (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)))
           and then In_Range (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q))
           and then In_Range (Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0))
           and then
             Close
               (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3) * X_C8_Dist_L_R_3 (A1, A2, A3) / 12.0,
                Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0),
                M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3) / 12.0,
                Steps_16,
                C8_Dist_A11)
           and then
             M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3) / 12.0 <= C8_Dist_B10);
      pragma Assert (C8_Dist_B10 <= B_C8_Dist);
      pragma Assert (C8_Dist_A11 <= A_C8_Dist);
      Lemma_Weaken
        (X_C8_Dist_L_L_L (C, A1, A2) * (2.0 * A1 + A2 + A3) * X_C8_Dist_L_R_3 (A1, A2, A3) / 12.0,
         Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0),
         M_C8_Dist_L_L_L (MC, A1, A2) * (2.0 * A1 + A2 + A3) * M_C8_Dist_L_R_3 (A1, A2, A3) / 12.0,
         Steps_16,
         C8_Dist_A11,
         Steps_16,
         A_C8_Dist);
      pragma Assert (In_Range (Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0)));
      pragma Assert (M_C8_Dist (MC, A1, A2, A3) <= B_C8_Dist);
      pragma
        Assert
          (Close
             (X_C8_Dist (C, A1, A2, A3),
              Over (Times (Times (P, Plus (Plus (Times (2.0, T1), T2), T3)), Q), 12.0),
              M_C8_Dist (MC, A1, A2, A3),
              Steps_16,
              A_C8_Dist));
   end Lemma_C8_Dist;

   procedure Lemma_C12_Jerk (Cm, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Jerk);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Jerk);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C12_Jerk_B1 : constant := Crackle_Limit * Time_Limit;
      C12_Jerk_B2 : constant := Time_Limit + Time_Limit;
      C12_Jerk_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C12_Jerk_B4 : constant := C12_Jerk_B1 * C12_Jerk_B2;
      C12_Jerk_A5 : constant := 2.0 * (Eta * C12_Jerk_B2 + C12_Jerk_A3 * C12_Jerk_B1 + Eta * C12_Jerk_A3) + Eta;
   begin
      if not (abs Cm <= Crackle_Max and then Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C12_Jerk_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C12_Jerk_B1,
         B2 => C12_Jerk_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C12_Jerk_A3,
         U  => Steps_3,
         A  => C12_Jerk_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      Lemma_Negate
        (C * A1 * (A1 + A2),
         Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         C12_Jerk_B4,
         Steps_3,
         C12_Jerk_A5);
      pragma Assert (C12_Jerk_B4 <= B_C12_Jerk);
      pragma Assert (C12_Jerk_A5 <= A_C12_Jerk);
      Lemma_Weaken
        (0.0 - C * A1 * (A1 + A2),
         -Times (Times (Cm, T1), Plus (T1, T2)),
         MC * A1 * (A1 + A2),
         Steps_3,
         C12_Jerk_A5,
         Steps_3,
         A_C12_Jerk);
      pragma Assert (In_Range (-Times (Times (Cm, T1), Plus (T1, T2))));
      pragma Assert (M_C12_Jerk (MC, A1, A2) <= B_C12_Jerk);
      pragma
        Assert
          (Close
             (X_C12_Jerk (C, A1, A2),
              -Times (Times (Cm, T1), Plus (T1, T2)),
              M_C12_Jerk (MC, A1, A2),
              Steps_3,
              A_C12_Jerk));
   end Lemma_C12_Jerk;

   procedure Lemma_C12_Accel_L_R (T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Accel_L_R);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Accel_L_R);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C12_Accel_L_R_B1 : constant := 2.0 * Time_Limit;
      C12_Accel_L_R_B2 : constant := C12_Accel_L_R_B1 + Time_Limit;
      C12_Accel_L_R_A3 : constant := 2.0 * (Eta + 0.0) + Eta;
      C12_Accel_L_R_B4 : constant := 2.0 * Time_Limit;
      C12_Accel_L_R_B5 : constant := C12_Accel_L_R_B2 + C12_Accel_L_R_B4;
      C12_Accel_L_R_A6 : constant := 2.0 * (C12_Accel_L_R_A3 + Eta) + Eta;
   begin
      if not (Is_Phase_Time (T1) and then Is_Phase_Time (T2) and then Is_Phase_Time (T3)) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      pragma Assert (R (2.0) = 2.0);
      Lemma_Exact (2.0, 2.0);
      Lemma_Product
        (X1 => 2.0,
         X2 => A1,
         F1 => 2.0,
         F2 => T1,
         M1 => 2.0,
         M2 => A1,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T1)));
      Lemma_Sum
        (X1 => 2.0 * A1,
         X2 => A2,
         F1 => Times (2.0, T1),
         F2 => T2,
         M1 => 2.0 * A1,
         M2 => A2,
         B1 => C12_Accel_L_R_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Accel_L_R_A3);
      pragma Assert (In_Range (Plus (Times (2.0, T1), T2)));
      Lemma_Product
        (X1 => 2.0,
         X2 => A3,
         F1 => 2.0,
         F2 => T3,
         M1 => 2.0,
         M2 => A3,
         B1 => 2.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (2.0, T3)));
      Lemma_Sum
        (X1 => 2.0 * A1 + A2,
         X2 => 2.0 * A3,
         F1 => Plus (Times (2.0, T1), T2),
         F2 => Times (2.0, T3),
         M1 => 2.0 * A1 + A2,
         M2 => 2.0 * A3,
         B1 => C12_Accel_L_R_B2,
         B2 => C12_Accel_L_R_B4,
         U1 => Steps_2,
         U2 => Steps_1,
         A1 => C12_Accel_L_R_A3,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Accel_L_R_A6);
      pragma Assert (In_Range (Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3))));
      pragma Assert (C12_Accel_L_R_B5 <= B_C12_Accel_L_R);
      pragma Assert (C12_Accel_L_R_A6 <= A_C12_Accel_L_R);
      Lemma_Weaken
        (2.0 * A1 + A2 + 2.0 * A3,
         Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3)),
         2.0 * A1 + A2 + 2.0 * A3,
         Steps_3,
         C12_Accel_L_R_A6,
         Steps_3,
         A_C12_Accel_L_R);
      pragma Assert (In_Range (Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3))));
      pragma Assert (M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R);
      pragma
        Assert
          (Close
             (X_C12_Accel_L_R (A1, A2, A3),
              Plus (Plus (Times (2.0, T1), T2), Times (2.0, T3)),
              M_C12_Accel_L_R (A1, A2, A3),
              Steps_3,
              A_C12_Accel_L_R));
   end Lemma_C12_Accel_L_R;

   procedure Lemma_C12_Accel (P, Cm, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Accel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Accel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C12_Accel_B1 : constant := Crackle_Limit * Time_Limit;
      C12_Accel_B2 : constant := Time_Limit + Time_Limit;
      C12_Accel_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C12_Accel_B4 : constant := C12_Accel_B1 * C12_Accel_B2;
      C12_Accel_A5 : constant := 2.0 * (Eta * C12_Accel_B2 + C12_Accel_A3 * C12_Accel_B1 + Eta * C12_Accel_A3) + Eta;
      C12_Accel_B6 : constant := C12_Accel_B4 * B_C12_Accel_L_R;
      C12_Accel_A7 : constant :=
        2.0 * (C12_Accel_A5 * B_C12_Accel_L_R + A_C12_Accel_L_R * C12_Accel_B4 + C12_Accel_A5 * A_C12_Accel_L_R) + Eta;
      C12_Accel_B8 : constant := C12_Accel_B6 / 2.0;
      C12_Accel_A9 : constant := C12_Accel_A7 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C12_Accel_L_R (R (T1), R (T2), R (T3)),
                   P,
                   M_C12_Accel_L_R (R (T1), R (T2), R (T3)),
                   Steps_3,
                   A_C12_Accel_L_R)
              and then M_C12_Accel_L_R (R (T1), R (T2), R (T3)) <= B_C12_Accel_L_R)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), B_C12_Accel_L_R, Steps_3, A_C12_Accel_L_R);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), Steps_3, A_C12_Accel_L_R)
           and then M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R
           and then In_Range (Times (Cm, T1))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Accel_B1);
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C12_Accel_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), Steps_3, A_C12_Accel_L_R)
           and then M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Accel_B1
           and then Close (A1 + A2, Plus (T1, T2), A1 + A2, Steps_1, C12_Accel_A3)
           and then A1 + A2 <= C12_Accel_B2);
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C12_Accel_B1,
         B2 => C12_Accel_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C12_Accel_A3,
         U  => Steps_3,
         A  => C12_Accel_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), Steps_3, A_C12_Accel_L_R)
           and then M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then
             Close
               (C * A1 * (A1 + A2), Times (Times (Cm, T1), Plus (T1, T2)), MC * A1 * (A1 + A2), Steps_3, C12_Accel_A5)
           and then MC * A1 * (A1 + A2) <= C12_Accel_B4);
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => X_C12_Accel_L_R (A1, A2, A3),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => P,
         M1 => MC * A1 * (A1 + A2),
         M2 => M_C12_Accel_L_R (A1, A2, A3),
         B1 => C12_Accel_B4,
         B2 => B_C12_Accel_L_R,
         U1 => Steps_3,
         U2 => Steps_3,
         A1 => C12_Accel_A5,
         A2 => A_C12_Accel_L_R,
         U  => Steps_7,
         A  => C12_Accel_A7);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), Steps_3, A_C12_Accel_L_R)
           and then M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Accel_L_R (A1, A2, A3),
                Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
                MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3),
                Steps_7,
                C12_Accel_A7)
           and then MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3) <= C12_Accel_B6);
      Lemma_Over_2
        (C * A1 * (A1 + A2) * X_C12_Accel_L_R (A1, A2, A3),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
         MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3),
         C12_Accel_B6,
         Steps_7,
         C12_Accel_A7,
         Steps_8,
         C12_Accel_A9);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Accel_L_R (A1, A2, A3), P, M_C12_Accel_L_R (A1, A2, A3), Steps_3, A_C12_Accel_L_R)
           and then M_C12_Accel_L_R (A1, A2, A3) <= B_C12_Accel_L_R
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Accel_L_R (A1, A2, A3) / 2.0,
                Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0),
                MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3) / 2.0,
                Steps_8,
                C12_Accel_A9)
           and then MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3) / 2.0 <= C12_Accel_B8);
      pragma Assert (C12_Accel_B8 <= B_C12_Accel);
      pragma Assert (C12_Accel_A9 <= A_C12_Accel);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * X_C12_Accel_L_R (A1, A2, A3) / 2.0,
         Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0),
         MC * A1 * (A1 + A2) * M_C12_Accel_L_R (A1, A2, A3) / 2.0,
         Steps_8,
         C12_Accel_A9,
         Steps_8,
         A_C12_Accel);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0)));
      pragma Assert (M_C12_Accel (MC, A1, A2, A3) <= B_C12_Accel);
      pragma
        Assert
          (Close
             (X_C12_Accel (C, A1, A2, A3),
              Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 2.0),
              M_C12_Accel (MC, A1, A2, A3),
              Steps_8,
              A_C12_Accel));
   end Lemma_C12_Accel;

   procedure Lemma_C12_Vel_L_R_1 (T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_1);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C12_Vel_L_R_1_B1 : constant := Time_Limit * Time_Limit;
      C12_Vel_L_R_1_B2 : constant := 89.0 * C12_Vel_L_R_1_B1;
      C12_Vel_L_R_1_A3 : constant := 2.0 * (0.0 * C12_Vel_L_R_1_B1 + Eta * 89.0 + 0.0 * Eta) + Eta;
      C12_Vel_L_R_1_B4 : constant := 89.0 * Time_Limit;
      C12_Vel_L_R_1_B5 : constant := C12_Vel_L_R_1_B4 * Time_Limit;
      C12_Vel_L_R_1_A6 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_1_B4 + Eta * 0.0) + Eta;
      C12_Vel_L_R_1_B7 : constant := C12_Vel_L_R_1_B2 + C12_Vel_L_R_1_B5;
      C12_Vel_L_R_1_A8 : constant := 2.0 * (C12_Vel_L_R_1_A3 + C12_Vel_L_R_1_A6) + Eta;
   begin
      if not (Is_Phase_Time (T1) and then Is_Phase_Time (T2)) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      pragma Assert (R (89.0) = 89.0);
      Lemma_Exact (89.0, 89.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      Lemma_Product
        (X1 => 89.0,
         X2 => (A1 * A1),
         F1 => 89.0,
         F2 => Times (T1, T1),
         M1 => 89.0,
         M2 => (A1 * A1),
         B1 => 89.0,
         B2 => C12_Vel_L_R_1_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Vel_L_R_1_A3);
      pragma Assert (In_Range (Times (89.0, Times (T1, T1))));
      Lemma_Product
        (X1 => 89.0,
         X2 => A1,
         F1 => 89.0,
         F2 => T1,
         M1 => 89.0,
         M2 => A1,
         B1 => 89.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (89.0, T1)));
      Lemma_Product
        (X1 => 89.0 * A1,
         X2 => A2,
         F1 => Times (89.0, T1),
         F2 => T2,
         M1 => 89.0 * A1,
         M2 => A2,
         B1 => C12_Vel_L_R_1_B4,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_1_A6);
      pragma Assert (In_Range (Times (Times (89.0, T1), T2)));
      Lemma_Sum
        (X1 => 89.0 * (A1 * A1),
         X2 => 89.0 * A1 * A2,
         F1 => Times (89.0, Times (T1, T1)),
         F2 => Times (Times (89.0, T1), T2),
         M1 => 89.0 * (A1 * A1),
         M2 => 89.0 * A1 * A2,
         B1 => C12_Vel_L_R_1_B2,
         B2 => C12_Vel_L_R_1_B5,
         U1 => Steps_2,
         U2 => Steps_2,
         A1 => C12_Vel_L_R_1_A3,
         A2 => C12_Vel_L_R_1_A6,
         U  => Steps_3,
         A  => C12_Vel_L_R_1_A8);
      pragma Assert (In_Range (Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2))));
      pragma Assert (C12_Vel_L_R_1_B7 <= B_C12_Vel_L_R_1);
      pragma Assert (C12_Vel_L_R_1_A8 <= A_C12_Vel_L_R_1);
      Lemma_Weaken
        (89.0 * (A1 * A1) + 89.0 * A1 * A2,
         Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2)),
         89.0 * (A1 * A1) + 89.0 * A1 * A2,
         Steps_3,
         C12_Vel_L_R_1_A8,
         Steps_3,
         A_C12_Vel_L_R_1);
      pragma Assert (In_Range (Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2))));
      pragma Assert (M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1);
      pragma
        Assert
          (Close
             (X_C12_Vel_L_R_1 (A1, A2),
              Plus (Times (89.0, Times (T1, T1)), Times (Times (89.0, T1), T2)),
              M_C12_Vel_L_R_1 (A1, A2),
              Steps_3,
              A_C12_Vel_L_R_1));
   end Lemma_C12_Vel_L_R_1;

   procedure Lemma_C12_Vel_L_R_2 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_2);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Vel_L_R_2_B1  : constant := 60.0 * Time_Limit;
      C12_Vel_L_R_2_B2  : constant := C12_Vel_L_R_2_B1 * Time_Limit;
      C12_Vel_L_R_2_A3  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_2_B1 + Eta * 0.0) + Eta;
      C12_Vel_L_R_2_B4  : constant := B_C12_Vel_L_R_1 + C12_Vel_L_R_2_B2;
      C12_Vel_L_R_2_A5  : constant := 2.0 * (A_C12_Vel_L_R_1 + C12_Vel_L_R_2_A3) + Eta;
      C12_Vel_L_R_2_B6  : constant := 24.0 * Time_Limit;
      C12_Vel_L_R_2_B7  : constant := C12_Vel_L_R_2_B6 * Time_Limit;
      C12_Vel_L_R_2_A8  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_2_B6 + Eta * 0.0) + Eta;
      C12_Vel_L_R_2_B9  : constant := C12_Vel_L_R_2_B4 + C12_Vel_L_R_2_B7;
      C12_Vel_L_R_2_A10 : constant := 2.0 * (C12_Vel_L_R_2_A5 + C12_Vel_L_R_2_A8) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close (X_C12_Vel_L_R_1 (R (T1), R (T2)), P, M_C12_Vel_L_R_1 (R (T1), R (T2)), Steps_3, A_C12_Vel_L_R_1)
              and then M_C12_Vel_L_R_1 (R (T1), R (T2)) <= B_C12_Vel_L_R_1)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), B_C12_Vel_L_R_1, Steps_3, A_C12_Vel_L_R_1);
      pragma Assert (R (60.0) = 60.0);
      Lemma_Exact (60.0, 60.0);
      Lemma_Product
        (X1 => 60.0,
         X2 => A1,
         F1 => 60.0,
         F2 => T1,
         M1 => 60.0,
         M2 => A1,
         B1 => 60.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (60.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then Close (60.0 * A1, Times (60.0, T1), 60.0 * A1, Steps_1, Eta)
           and then 60.0 * A1 <= C12_Vel_L_R_2_B1);
      Lemma_Product
        (X1 => 60.0 * A1,
         X2 => A3,
         F1 => Times (60.0, T1),
         F2 => T3,
         M1 => 60.0 * A1,
         M2 => A3,
         B1 => C12_Vel_L_R_2_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_2_A3);
      pragma Assert (In_Range (Times (Times (60.0, T1), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (Times (60.0, T1), T3))
           and then Close (60.0 * A1 * A3, Times (Times (60.0, T1), T3), 60.0 * A1 * A3, Steps_2, C12_Vel_L_R_2_A3)
           and then 60.0 * A1 * A3 <= C12_Vel_L_R_2_B2);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_1 (A1, A2),
         X2 => 60.0 * A1 * A3,
         F1 => P,
         F2 => Times (Times (60.0, T1), T3),
         M1 => M_C12_Vel_L_R_1 (A1, A2),
         M2 => 60.0 * A1 * A3,
         B1 => B_C12_Vel_L_R_1,
         B2 => C12_Vel_L_R_2_B2,
         U1 => Steps_3,
         U2 => Steps_2,
         A1 => A_C12_Vel_L_R_1,
         A2 => C12_Vel_L_R_2_A3,
         U  => Steps_4,
         A  => C12_Vel_L_R_2_A5);
      pragma Assert (In_Range (Plus (P, Times (Times (60.0, T1), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (Times (60.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (60.0, T1), T3)))
           and then
             Close
               (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Plus (P, Times (Times (60.0, T1), T3)),
                M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Steps_4,
                C12_Vel_L_R_2_A5)
           and then M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 <= C12_Vel_L_R_2_B4);
      pragma Assert (R (24.0) = 24.0);
      Lemma_Exact (24.0, 24.0);
      Lemma_Product
        (X1 => 24.0,
         X2 => A1,
         F1 => 24.0,
         F2 => T1,
         M1 => 24.0,
         M2 => A1,
         B1 => 24.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (24.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (Times (60.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (60.0, T1), T3)))
           and then In_Range (Times (24.0, T1))
           and then
             Close
               (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Plus (P, Times (Times (60.0, T1), T3)),
                M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Steps_4,
                C12_Vel_L_R_2_A5)
           and then M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 <= C12_Vel_L_R_2_B4
           and then Close (24.0 * A1, Times (24.0, T1), 24.0 * A1, Steps_1, Eta)
           and then 24.0 * A1 <= C12_Vel_L_R_2_B6);
      Lemma_Product
        (X1 => 24.0 * A1,
         X2 => A4,
         F1 => Times (24.0, T1),
         F2 => T4,
         M1 => 24.0 * A1,
         M2 => A4,
         B1 => C12_Vel_L_R_2_B6,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_2_A8);
      pragma Assert (In_Range (Times (Times (24.0, T1), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (Times (60.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (60.0, T1), T3)))
           and then In_Range (Times (24.0, T1))
           and then In_Range (Times (Times (24.0, T1), T4))
           and then
             Close
               (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Plus (P, Times (Times (60.0, T1), T3)),
                M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
                Steps_4,
                C12_Vel_L_R_2_A5)
           and then M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 <= C12_Vel_L_R_2_B4
           and then Close (24.0 * A1 * A4, Times (Times (24.0, T1), T4), 24.0 * A1 * A4, Steps_2, C12_Vel_L_R_2_A8)
           and then 24.0 * A1 * A4 <= C12_Vel_L_R_2_B7);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
         X2 => 24.0 * A1 * A4,
         F1 => Plus (P, Times (Times (60.0, T1), T3)),
         F2 => Times (Times (24.0, T1), T4),
         M1 => M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3,
         M2 => 24.0 * A1 * A4,
         B1 => C12_Vel_L_R_2_B4,
         B2 => C12_Vel_L_R_2_B7,
         U1 => Steps_4,
         U2 => Steps_2,
         A1 => C12_Vel_L_R_2_A5,
         A2 => C12_Vel_L_R_2_A8,
         U  => Steps_5,
         A  => C12_Vel_L_R_2_A10);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Vel_L_R_1 (A1, A2), P, M_C12_Vel_L_R_1 (A1, A2), Steps_3, A_C12_Vel_L_R_1)
           and then M_C12_Vel_L_R_1 (A1, A2) <= B_C12_Vel_L_R_1
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (Times (60.0, T1), T3))
           and then In_Range (Plus (P, Times (Times (60.0, T1), T3)))
           and then In_Range (Times (24.0, T1))
           and then In_Range (Times (Times (24.0, T1), T4))
           and then In_Range (Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)))
           and then
             Close
               (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4,
                Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)),
                M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4,
                Steps_5,
                C12_Vel_L_R_2_A10)
           and then M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4 <= C12_Vel_L_R_2_B9);
      pragma Assert (C12_Vel_L_R_2_B9 <= B_C12_Vel_L_R_2);
      pragma Assert (C12_Vel_L_R_2_A10 <= A_C12_Vel_L_R_2);
      Lemma_Weaken
        (X_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4,
         Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)),
         M_C12_Vel_L_R_1 (A1, A2) + 60.0 * A1 * A3 + 24.0 * A1 * A4,
         Steps_5,
         C12_Vel_L_R_2_A10,
         Steps_5,
         A_C12_Vel_L_R_2);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4))));
      pragma Assert (M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2);
      pragma
        Assert
          (Close
             (X_C12_Vel_L_R_2 (A1, A2, A3, A4),
              Plus (Plus (P, Times (Times (60.0, T1), T3)), Times (Times (24.0, T1), T4)),
              M_C12_Vel_L_R_2 (A1, A2, A3, A4),
              Steps_5,
              A_C12_Vel_L_R_2));
   end Lemma_C12_Vel_L_R_2;

   procedure Lemma_C12_Vel_L_R_3 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_3);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Vel_L_R_3_B1  : constant := Time_Limit * Time_Limit;
      C12_Vel_L_R_3_B2  : constant := 22.0 * C12_Vel_L_R_3_B1;
      C12_Vel_L_R_3_A3  : constant := 2.0 * (0.0 * C12_Vel_L_R_3_B1 + Eta * 22.0 + 0.0 * Eta) + Eta;
      C12_Vel_L_R_3_B4  : constant := B_C12_Vel_L_R_2 + C12_Vel_L_R_3_B2;
      C12_Vel_L_R_3_A5  : constant := 2.0 * (A_C12_Vel_L_R_2 + C12_Vel_L_R_3_A3) + Eta;
      C12_Vel_L_R_3_B6  : constant := 30.0 * Time_Limit;
      C12_Vel_L_R_3_B7  : constant := C12_Vel_L_R_3_B6 * Time_Limit;
      C12_Vel_L_R_3_A8  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_3_B6 + Eta * 0.0) + Eta;
      C12_Vel_L_R_3_B9  : constant := C12_Vel_L_R_3_B4 + C12_Vel_L_R_3_B7;
      C12_Vel_L_R_3_A10 : constant := 2.0 * (C12_Vel_L_R_3_A5 + C12_Vel_L_R_3_A8) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_5,
                   A_C12_Vel_L_R_2)
              and then M_C12_Vel_L_R_2 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_2)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Vel_L_R_2 (A1, A2, A3, A4),
         P,
         M_C12_Vel_L_R_2 (A1, A2, A3, A4),
         B_C12_Vel_L_R_2,
         Steps_5,
         A_C12_Vel_L_R_2);
      pragma Assert (R (22.0) = 22.0);
      Lemma_Exact (22.0, 22.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C12_Vel_L_R_3_B1);
      Lemma_Product
        (X1 => 22.0,
         X2 => (A2 * A2),
         F1 => 22.0,
         F2 => Times (T2, T2),
         M1 => 22.0,
         M2 => (A2 * A2),
         B1 => 22.0,
         B2 => C12_Vel_L_R_3_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Vel_L_R_3_A3);
      pragma Assert (In_Range (Times (22.0, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (22.0, Times (T2, T2)))
           and then Close (22.0 * (A2 * A2), Times (22.0, Times (T2, T2)), 22.0 * (A2 * A2), Steps_2, C12_Vel_L_R_3_A3)
           and then 22.0 * (A2 * A2) <= C12_Vel_L_R_3_B2);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_2 (A1, A2, A3, A4),
         X2 => 22.0 * (A2 * A2),
         F1 => P,
         F2 => Times (22.0, Times (T2, T2)),
         M1 => M_C12_Vel_L_R_2 (A1, A2, A3, A4),
         M2 => 22.0 * (A2 * A2),
         B1 => B_C12_Vel_L_R_2,
         B2 => C12_Vel_L_R_3_B2,
         U1 => Steps_5,
         U2 => Steps_2,
         A1 => A_C12_Vel_L_R_2,
         A2 => C12_Vel_L_R_3_A3,
         U  => Steps_6,
         A  => C12_Vel_L_R_3_A5);
      pragma Assert (In_Range (Plus (P, Times (22.0, Times (T2, T2)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (22.0, Times (T2, T2)))
           and then In_Range (Plus (P, Times (22.0, Times (T2, T2))))
           and then
             Close
               (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Plus (P, Times (22.0, Times (T2, T2))),
                M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Steps_6,
                C12_Vel_L_R_3_A5)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) <= C12_Vel_L_R_3_B4);
      pragma Assert (R (30.0) = 30.0);
      Lemma_Exact (30.0, 30.0);
      Lemma_Product
        (X1 => 30.0,
         X2 => A2,
         F1 => 30.0,
         F2 => T2,
         M1 => 30.0,
         M2 => A2,
         B1 => 30.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (30.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (22.0, Times (T2, T2)))
           and then In_Range (Plus (P, Times (22.0, Times (T2, T2))))
           and then In_Range (Times (30.0, T2))
           and then
             Close
               (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Plus (P, Times (22.0, Times (T2, T2))),
                M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Steps_6,
                C12_Vel_L_R_3_A5)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) <= C12_Vel_L_R_3_B4
           and then Close (30.0 * A2, Times (30.0, T2), 30.0 * A2, Steps_1, Eta)
           and then 30.0 * A2 <= C12_Vel_L_R_3_B6);
      Lemma_Product
        (X1 => 30.0 * A2,
         X2 => A3,
         F1 => Times (30.0, T2),
         F2 => T3,
         M1 => 30.0 * A2,
         M2 => A3,
         B1 => C12_Vel_L_R_3_B6,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_3_A8);
      pragma Assert (In_Range (Times (Times (30.0, T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (22.0, Times (T2, T2)))
           and then In_Range (Plus (P, Times (22.0, Times (T2, T2))))
           and then In_Range (Times (30.0, T2))
           and then In_Range (Times (Times (30.0, T2), T3))
           and then
             Close
               (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Plus (P, Times (22.0, Times (T2, T2))),
                M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
                Steps_6,
                C12_Vel_L_R_3_A5)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) <= C12_Vel_L_R_3_B4
           and then Close (30.0 * A2 * A3, Times (Times (30.0, T2), T3), 30.0 * A2 * A3, Steps_2, C12_Vel_L_R_3_A8)
           and then 30.0 * A2 * A3 <= C12_Vel_L_R_3_B7);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
         X2 => 30.0 * A2 * A3,
         F1 => Plus (P, Times (22.0, Times (T2, T2))),
         F2 => Times (Times (30.0, T2), T3),
         M1 => M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2),
         M2 => 30.0 * A2 * A3,
         B1 => C12_Vel_L_R_3_B4,
         B2 => C12_Vel_L_R_3_B7,
         U1 => Steps_6,
         U2 => Steps_2,
         A1 => C12_Vel_L_R_3_A5,
         A2 => C12_Vel_L_R_3_A8,
         U  => Steps_7,
         A  => C12_Vel_L_R_3_A10);
      pragma Assert (In_Range (Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_2 (A1, A2, A3, A4), P, M_C12_Vel_L_R_2 (A1, A2, A3, A4), Steps_5, A_C12_Vel_L_R_2)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) <= B_C12_Vel_L_R_2
           and then R (22.0) = 22.0
           and then Close (22.0, 22.0, 22.0, 0.0, 0.0)
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (22.0, Times (T2, T2)))
           and then In_Range (Plus (P, Times (22.0, Times (T2, T2))))
           and then In_Range (Times (30.0, T2))
           and then In_Range (Times (Times (30.0, T2), T3))
           and then In_Range (Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)))
           and then
             Close
               (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3,
                Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)),
                M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3,
                Steps_7,
                C12_Vel_L_R_3_A10)
           and then M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3 <= C12_Vel_L_R_3_B9);
      pragma Assert (C12_Vel_L_R_3_B9 <= B_C12_Vel_L_R_3);
      pragma Assert (C12_Vel_L_R_3_A10 <= A_C12_Vel_L_R_3);
      Lemma_Weaken
        (X_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3,
         Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)),
         M_C12_Vel_L_R_2 (A1, A2, A3, A4) + 22.0 * (A2 * A2) + 30.0 * A2 * A3,
         Steps_7,
         C12_Vel_L_R_3_A10,
         Steps_7,
         A_C12_Vel_L_R_3);
      pragma Assert (In_Range (Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3))));
      pragma Assert (M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3);
      pragma
        Assert
          (Close
             (X_C12_Vel_L_R_3 (A1, A2, A3, A4),
              Plus (Plus (P, Times (22.0, Times (T2, T2))), Times (Times (30.0, T2), T3)),
              M_C12_Vel_L_R_3 (A1, A2, A3, A4),
              Steps_7,
              A_C12_Vel_L_R_3));
   end Lemma_C12_Vel_L_R_3;

   procedure Lemma_C12_Vel_L_R_4 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_4);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Vel_L_R_4_B1  : constant := 12.0 * Time_Limit;
      C12_Vel_L_R_4_B2  : constant := C12_Vel_L_R_4_B1 * Time_Limit;
      C12_Vel_L_R_4_A3  : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_4_B1 + Eta * 0.0) + Eta;
      C12_Vel_L_R_4_B4  : constant := B_C12_Vel_L_R_3 + C12_Vel_L_R_4_B2;
      C12_Vel_L_R_4_A5  : constant := 2.0 * (A_C12_Vel_L_R_3 + C12_Vel_L_R_4_A3) + Eta;
      C12_Vel_L_R_4_B6  : constant := Time_Limit * Time_Limit;
      C12_Vel_L_R_4_B7  : constant := 6.0 * C12_Vel_L_R_4_B6;
      C12_Vel_L_R_4_A8  : constant := 2.0 * (0.0 * C12_Vel_L_R_4_B6 + Eta * 6.0 + 0.0 * Eta) + Eta;
      C12_Vel_L_R_4_B9  : constant := C12_Vel_L_R_4_B4 + C12_Vel_L_R_4_B7;
      C12_Vel_L_R_4_A10 : constant := 2.0 * (C12_Vel_L_R_4_A5 + C12_Vel_L_R_4_A8) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_7,
                   A_C12_Vel_L_R_3)
              and then M_C12_Vel_L_R_3 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_3)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Vel_L_R_3 (A1, A2, A3, A4),
         P,
         M_C12_Vel_L_R_3 (A1, A2, A3, A4),
         B_C12_Vel_L_R_3,
         Steps_7,
         A_C12_Vel_L_R_3);
      pragma Assert (R (12.0) = 12.0);
      Lemma_Exact (12.0, 12.0);
      Lemma_Product
        (X1 => 12.0,
         X2 => A2,
         F1 => 12.0,
         F2 => T2,
         M1 => 12.0,
         M2 => A2,
         B1 => 12.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (12.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then Close (12.0 * A2, Times (12.0, T2), 12.0 * A2, Steps_1, Eta)
           and then 12.0 * A2 <= C12_Vel_L_R_4_B1);
      Lemma_Product
        (X1 => 12.0 * A2,
         X2 => A4,
         F1 => Times (12.0, T2),
         F2 => T4,
         M1 => 12.0 * A2,
         M2 => A4,
         B1 => C12_Vel_L_R_4_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_4_A3);
      pragma Assert (In_Range (Times (Times (12.0, T2), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (Times (12.0, T2), T4))
           and then Close (12.0 * A2 * A4, Times (Times (12.0, T2), T4), 12.0 * A2 * A4, Steps_2, C12_Vel_L_R_4_A3)
           and then 12.0 * A2 * A4 <= C12_Vel_L_R_4_B2);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_3 (A1, A2, A3, A4),
         X2 => 12.0 * A2 * A4,
         F1 => P,
         F2 => Times (Times (12.0, T2), T4),
         M1 => M_C12_Vel_L_R_3 (A1, A2, A3, A4),
         M2 => 12.0 * A2 * A4,
         B1 => B_C12_Vel_L_R_3,
         B2 => C12_Vel_L_R_4_B2,
         U1 => Steps_7,
         U2 => Steps_2,
         A1 => A_C12_Vel_L_R_3,
         A2 => C12_Vel_L_R_4_A3,
         U  => Steps_8,
         A  => C12_Vel_L_R_4_A5);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T2), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (Times (12.0, T2), T4))
           and then In_Range (Plus (P, Times (Times (12.0, T2), T4)))
           and then
             Close
               (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Plus (P, Times (Times (12.0, T2), T4)),
                M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Steps_8,
                C12_Vel_L_R_4_A5)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 <= C12_Vel_L_R_4_B4);
      pragma Assert (R (6.0) = 6.0);
      Lemma_Exact (6.0, 6.0);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then R (6.0) = 6.0
           and then Close (6.0, 6.0, 6.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (Times (12.0, T2), T4))
           and then In_Range (Plus (P, Times (Times (12.0, T2), T4)))
           and then In_Range (Times (T3, T3))
           and then
             Close
               (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Plus (P, Times (Times (12.0, T2), T4)),
                M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Steps_8,
                C12_Vel_L_R_4_A5)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 <= C12_Vel_L_R_4_B4
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C12_Vel_L_R_4_B6);
      Lemma_Product
        (X1 => 6.0,
         X2 => (A3 * A3),
         F1 => 6.0,
         F2 => Times (T3, T3),
         M1 => 6.0,
         M2 => (A3 * A3),
         B1 => 6.0,
         B2 => C12_Vel_L_R_4_B6,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Vel_L_R_4_A8);
      pragma Assert (In_Range (Times (6.0, Times (T3, T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then R (6.0) = 6.0
           and then Close (6.0, 6.0, 6.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (Times (12.0, T2), T4))
           and then In_Range (Plus (P, Times (Times (12.0, T2), T4)))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (6.0, Times (T3, T3)))
           and then
             Close
               (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Plus (P, Times (Times (12.0, T2), T4)),
                M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
                Steps_8,
                C12_Vel_L_R_4_A5)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 <= C12_Vel_L_R_4_B4
           and then Close (6.0 * (A3 * A3), Times (6.0, Times (T3, T3)), 6.0 * (A3 * A3), Steps_2, C12_Vel_L_R_4_A8)
           and then 6.0 * (A3 * A3) <= C12_Vel_L_R_4_B7);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
         X2 => 6.0 * (A3 * A3),
         F1 => Plus (P, Times (Times (12.0, T2), T4)),
         F2 => Times (6.0, Times (T3, T3)),
         M1 => M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4,
         M2 => 6.0 * (A3 * A3),
         B1 => C12_Vel_L_R_4_B4,
         B2 => C12_Vel_L_R_4_B7,
         U1 => Steps_8,
         U2 => Steps_2,
         A1 => C12_Vel_L_R_4_A5,
         A2 => C12_Vel_L_R_4_A8,
         U  => Steps_9,
         A  => C12_Vel_L_R_4_A10);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_3 (A1, A2, A3, A4), P, M_C12_Vel_L_R_3 (A1, A2, A3, A4), Steps_7, A_C12_Vel_L_R_3)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) <= B_C12_Vel_L_R_3
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then R (6.0) = 6.0
           and then Close (6.0, 6.0, 6.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (Times (12.0, T2), T4))
           and then In_Range (Plus (P, Times (Times (12.0, T2), T4)))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (6.0, Times (T3, T3)))
           and then In_Range (Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))))
           and then
             Close
               (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3),
                Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))),
                M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3),
                Steps_9,
                C12_Vel_L_R_4_A10)
           and then M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3) <= C12_Vel_L_R_4_B9);
      pragma Assert (C12_Vel_L_R_4_B9 <= B_C12_Vel_L_R_4);
      pragma Assert (C12_Vel_L_R_4_A10 <= A_C12_Vel_L_R_4);
      Lemma_Weaken
        (X_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3),
         Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))),
         M_C12_Vel_L_R_3 (A1, A2, A3, A4) + 12.0 * A2 * A4 + 6.0 * (A3 * A3),
         Steps_9,
         C12_Vel_L_R_4_A10,
         Steps_9,
         A_C12_Vel_L_R_4);
      pragma Assert (In_Range (Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3)))));
      pragma Assert (M_C12_Vel_L_R_4 (A1, A2, A3, A4) <= B_C12_Vel_L_R_4);
      pragma
        Assert
          (Close
             (X_C12_Vel_L_R_4 (A1, A2, A3, A4),
              Plus (Plus (P, Times (Times (12.0, T2), T4)), Times (6.0, Times (T3, T3))),
              M_C12_Vel_L_R_4 (A1, A2, A3, A4),
              Steps_9,
              A_C12_Vel_L_R_4));
   end Lemma_C12_Vel_L_R_4;

   procedure Lemma_C12_Vel_L_R_5 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_5);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Vel_L_R_5_B1 : constant := 12.0 * Time_Limit;
      C12_Vel_L_R_5_B2 : constant := C12_Vel_L_R_5_B1 * Time_Limit;
      C12_Vel_L_R_5_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Vel_L_R_5_B1 + Eta * 0.0) + Eta;
      C12_Vel_L_R_5_B4 : constant := B_C12_Vel_L_R_4 + C12_Vel_L_R_5_B2;
      C12_Vel_L_R_5_A5 : constant := 2.0 * (A_C12_Vel_L_R_4 + C12_Vel_L_R_5_A3) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_9,
                   A_C12_Vel_L_R_4)
              and then M_C12_Vel_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_4)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Vel_L_R_4 (A1, A2, A3, A4),
         P,
         M_C12_Vel_L_R_4 (A1, A2, A3, A4),
         B_C12_Vel_L_R_4,
         Steps_9,
         A_C12_Vel_L_R_4);
      pragma Assert (R (12.0) = 12.0);
      Lemma_Exact (12.0, 12.0);
      Lemma_Product
        (X1 => 12.0,
         X2 => A3,
         F1 => 12.0,
         F2 => T3,
         M1 => 12.0,
         M2 => A3,
         B1 => 12.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (12.0, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_4 (A1, A2, A3, A4), P, M_C12_Vel_L_R_4 (A1, A2, A3, A4), Steps_9, A_C12_Vel_L_R_4)
           and then M_C12_Vel_L_R_4 (A1, A2, A3, A4) <= B_C12_Vel_L_R_4
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then Close (12.0 * A3, Times (12.0, T3), 12.0 * A3, Steps_1, Eta)
           and then 12.0 * A3 <= C12_Vel_L_R_5_B1);
      Lemma_Product
        (X1 => 12.0 * A3,
         X2 => A4,
         F1 => Times (12.0, T3),
         F2 => T4,
         M1 => 12.0 * A3,
         M2 => A4,
         B1 => C12_Vel_L_R_5_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Vel_L_R_5_A3);
      pragma Assert (In_Range (Times (Times (12.0, T3), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_4 (A1, A2, A3, A4), P, M_C12_Vel_L_R_4 (A1, A2, A3, A4), Steps_9, A_C12_Vel_L_R_4)
           and then M_C12_Vel_L_R_4 (A1, A2, A3, A4) <= B_C12_Vel_L_R_4
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then In_Range (Times (Times (12.0, T3), T4))
           and then Close (12.0 * A3 * A4, Times (Times (12.0, T3), T4), 12.0 * A3 * A4, Steps_2, C12_Vel_L_R_5_A3)
           and then 12.0 * A3 * A4 <= C12_Vel_L_R_5_B2);
      Lemma_Sum
        (X1 => X_C12_Vel_L_R_4 (A1, A2, A3, A4),
         X2 => 12.0 * A3 * A4,
         F1 => P,
         F2 => Times (Times (12.0, T3), T4),
         M1 => M_C12_Vel_L_R_4 (A1, A2, A3, A4),
         M2 => 12.0 * A3 * A4,
         B1 => B_C12_Vel_L_R_4,
         B2 => C12_Vel_L_R_5_B2,
         U1 => Steps_9,
         U2 => Steps_2,
         A1 => A_C12_Vel_L_R_4,
         A2 => C12_Vel_L_R_5_A3,
         U  => Steps_10,
         A  => C12_Vel_L_R_5_A5);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T3), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_4 (A1, A2, A3, A4), P, M_C12_Vel_L_R_4 (A1, A2, A3, A4), Steps_9, A_C12_Vel_L_R_4)
           and then M_C12_Vel_L_R_4 (A1, A2, A3, A4) <= B_C12_Vel_L_R_4
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then In_Range (Times (Times (12.0, T3), T4))
           and then In_Range (Plus (P, Times (Times (12.0, T3), T4)))
           and then
             Close
               (X_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4,
                Plus (P, Times (Times (12.0, T3), T4)),
                M_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4,
                Steps_10,
                C12_Vel_L_R_5_A5)
           and then M_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4 <= C12_Vel_L_R_5_B4);
      pragma Assert (C12_Vel_L_R_5_B4 <= B_C12_Vel_L_R_5);
      pragma Assert (C12_Vel_L_R_5_A5 <= A_C12_Vel_L_R_5);
      Lemma_Weaken
        (X_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4,
         Plus (P, Times (Times (12.0, T3), T4)),
         M_C12_Vel_L_R_4 (A1, A2, A3, A4) + 12.0 * A3 * A4,
         Steps_10,
         C12_Vel_L_R_5_A5,
         Steps_10,
         A_C12_Vel_L_R_5);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T3), T4))));
      pragma Assert (M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5);
      pragma
        Assert
          (Close
             (X_C12_Vel_L_R_5 (A1, A2, A3, A4),
              Plus (P, Times (Times (12.0, T3), T4)),
              M_C12_Vel_L_R_5 (A1, A2, A3, A4),
              Steps_10,
              A_C12_Vel_L_R_5));
   end Lemma_C12_Vel_L_R_5;

   procedure Lemma_C12_Vel (P, Cm, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Vel_B1 : constant := Crackle_Limit * Time_Limit;
      C12_Vel_B2 : constant := Time_Limit + Time_Limit;
      C12_Vel_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C12_Vel_B4 : constant := C12_Vel_B1 * C12_Vel_B2;
      C12_Vel_A5 : constant := 2.0 * (Eta * C12_Vel_B2 + C12_Vel_A3 * C12_Vel_B1 + Eta * C12_Vel_A3) + Eta;
      C12_Vel_B6 : constant := C12_Vel_B4 * B_C12_Vel_L_R_5;
      C12_Vel_A7 : constant :=
        2.0 * (C12_Vel_A5 * B_C12_Vel_L_R_5 + A_C12_Vel_L_R_5 * C12_Vel_B4 + C12_Vel_A5 * A_C12_Vel_L_R_5) + Eta;
      C12_Vel_B8 : constant := C12_Vel_B6 / 12.0;
      C12_Vel_A9 : constant := C12_Vel_A7 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_10,
                   A_C12_Vel_L_R_5)
              and then M_C12_Vel_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel_L_R_5)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Vel_L_R_5 (A1, A2, A3, A4),
         P,
         M_C12_Vel_L_R_5 (A1, A2, A3, A4),
         B_C12_Vel_L_R_5,
         Steps_10,
         A_C12_Vel_L_R_5);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_5 (A1, A2, A3, A4), P, M_C12_Vel_L_R_5 (A1, A2, A3, A4), Steps_10, A_C12_Vel_L_R_5)
           and then M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5
           and then In_Range (Times (Cm, T1))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Vel_B1);
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C12_Vel_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_5 (A1, A2, A3, A4), P, M_C12_Vel_L_R_5 (A1, A2, A3, A4), Steps_10, A_C12_Vel_L_R_5)
           and then M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Vel_B1
           and then Close (A1 + A2, Plus (T1, T2), A1 + A2, Steps_1, C12_Vel_A3)
           and then A1 + A2 <= C12_Vel_B2);
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C12_Vel_B1,
         B2 => C12_Vel_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C12_Vel_A3,
         U  => Steps_3,
         A  => C12_Vel_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_5 (A1, A2, A3, A4), P, M_C12_Vel_L_R_5 (A1, A2, A3, A4), Steps_10, A_C12_Vel_L_R_5)
           and then M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then
             Close
               (C * A1 * (A1 + A2), Times (Times (Cm, T1), Plus (T1, T2)), MC * A1 * (A1 + A2), Steps_3, C12_Vel_A5)
           and then MC * A1 * (A1 + A2) <= C12_Vel_B4);
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => X_C12_Vel_L_R_5 (A1, A2, A3, A4),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => P,
         M1 => MC * A1 * (A1 + A2),
         M2 => M_C12_Vel_L_R_5 (A1, A2, A3, A4),
         B1 => C12_Vel_B4,
         B2 => B_C12_Vel_L_R_5,
         U1 => Steps_3,
         U2 => Steps_10,
         A1 => C12_Vel_A5,
         A2 => A_C12_Vel_L_R_5,
         U  => Steps_14,
         A  => C12_Vel_A7);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_5 (A1, A2, A3, A4), P, M_C12_Vel_L_R_5 (A1, A2, A3, A4), Steps_10, A_C12_Vel_L_R_5)
           and then M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Vel_L_R_5 (A1, A2, A3, A4),
                Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
                MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4),
                Steps_14,
                C12_Vel_A7)
           and then MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= C12_Vel_B6);
      Lemma_Over_12
        (C * A1 * (A1 + A2) * X_C12_Vel_L_R_5 (A1, A2, A3, A4),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
         MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4),
         C12_Vel_B6,
         Steps_14,
         C12_Vel_A7,
         Steps_15,
         C12_Vel_A9);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Vel_L_R_5 (A1, A2, A3, A4), P, M_C12_Vel_L_R_5 (A1, A2, A3, A4), Steps_10, A_C12_Vel_L_R_5)
           and then M_C12_Vel_L_R_5 (A1, A2, A3, A4) <= B_C12_Vel_L_R_5
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0,
                Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
                MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0,
                Steps_15,
                C12_Vel_A9)
           and then MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0 <= C12_Vel_B8);
      pragma Assert (C12_Vel_B8 <= B_C12_Vel);
      pragma Assert (C12_Vel_A9 <= A_C12_Vel);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * X_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0,
         Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
         MC * A1 * (A1 + A2) * M_C12_Vel_L_R_5 (A1, A2, A3, A4) / 12.0,
         Steps_15,
         C12_Vel_A9,
         Steps_15,
         A_C12_Vel);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0)));
      pragma Assert (M_C12_Vel (MC, A1, A2, A3, A4) <= B_C12_Vel);
      pragma
        Assert
          (Close
             (X_C12_Vel (C, A1, A2, A3, A4),
              Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 12.0),
              M_C12_Vel (MC, A1, A2, A3, A4),
              Steps_15,
              A_C12_Vel));
   end Lemma_C12_Vel;

   procedure Lemma_C12_Dist_L_R_1 (T1 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_1);
      A1 : constant Real := R (T1);

      C12_Dist_L_R_1_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_1_B2 : constant := C12_Dist_L_R_1_B1 * Time_Limit;
      C12_Dist_L_R_1_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_1_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_1_B4 : constant := 390.0 * C12_Dist_L_R_1_B2;
      C12_Dist_L_R_1_A5 : constant :=
        2.0 * (0.0 * C12_Dist_L_R_1_B2 + C12_Dist_L_R_1_A3 * 390.0 + 0.0 * C12_Dist_L_R_1_A3) + Eta;
   begin
      if not Is_Phase_Time (T1) then
         return;
      end if;
      Lemma_Phase_Time (T1);
      pragma Assert (R (390.0) = 390.0);
      Lemma_Exact (390.0, 390.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      Lemma_Product
        (X1 => A1 * A1,
         X2 => A1,
         F1 => Times (T1, T1),
         F2 => T1,
         M1 => A1 * A1,
         M2 => A1,
         B1 => C12_Dist_L_R_1_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_1_A3);
      pragma Assert (In_Range (Times (Times (T1, T1), T1)));
      Lemma_Product
        (X1 => 390.0,
         X2 => (A1 * A1 * A1),
         F1 => 390.0,
         F2 => Times (Times (T1, T1), T1),
         M1 => 390.0,
         M2 => (A1 * A1 * A1),
         B1 => 390.0,
         B2 => C12_Dist_L_R_1_B2,
         U1 => 0.0,
         U2 => Steps_2,
         A1 => 0.0,
         A2 => C12_Dist_L_R_1_A3,
         U  => Steps_3,
         A  => C12_Dist_L_R_1_A5);
      pragma Assert (In_Range (Times (390.0, Times (Times (T1, T1), T1))));
      pragma Assert (C12_Dist_L_R_1_B4 <= B_C12_Dist_L_R_1);
      pragma Assert (C12_Dist_L_R_1_A5 <= A_C12_Dist_L_R_1);
      Lemma_Weaken
        (390.0 * (A1 * A1 * A1),
         Times (390.0, Times (Times (T1, T1), T1)),
         390.0 * (A1 * A1 * A1),
         Steps_3,
         C12_Dist_L_R_1_A5,
         Steps_3,
         A_C12_Dist_L_R_1);
      pragma Assert (In_Range (Times (390.0, Times (Times (T1, T1), T1))));
      pragma Assert (M_C12_Dist_L_R_1 (A1) <= B_C12_Dist_L_R_1);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_1 (A1),
              Times (390.0, Times (Times (T1, T1), T1)),
              M_C12_Dist_L_R_1 (A1),
              Steps_3,
              A_C12_Dist_L_R_1));
   end Lemma_C12_Dist_L_R_1;

   procedure Lemma_C12_Dist_L_R_2 (P, T1, T2 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_2);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);

      C12_Dist_L_R_2_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_2_B2 : constant := 585.0 * C12_Dist_L_R_2_B1;
      C12_Dist_L_R_2_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_2_B1 + Eta * 585.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_2_B4 : constant := C12_Dist_L_R_2_B2 * Time_Limit;
      C12_Dist_L_R_2_A5 : constant :=
        2.0 * (C12_Dist_L_R_2_A3 * Time_Limit + 0.0 * C12_Dist_L_R_2_B2 + C12_Dist_L_R_2_A3 * 0.0) + Eta;
      C12_Dist_L_R_2_B6 : constant := B_C12_Dist_L_R_1 + C12_Dist_L_R_2_B4;
      C12_Dist_L_R_2_A7 : constant := 2.0 * (A_C12_Dist_L_R_1 + C12_Dist_L_R_2_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Close (X_C12_Dist_L_R_1 (R (T1)), P, M_C12_Dist_L_R_1 (R (T1)), Steps_3, A_C12_Dist_L_R_1)
              and then M_C12_Dist_L_R_1 (R (T1)) <= B_C12_Dist_L_R_1)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_In_Range (X_C12_Dist_L_R_1 (A1), P, M_C12_Dist_L_R_1 (A1), B_C12_Dist_L_R_1, Steps_3, A_C12_Dist_L_R_1);
      pragma Assert (R (585.0) = 585.0);
      Lemma_Exact (585.0, 585.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_1 (A1), P, M_C12_Dist_L_R_1 (A1), Steps_3, A_C12_Dist_L_R_1)
           and then M_C12_Dist_L_R_1 (A1) <= B_C12_Dist_L_R_1
           and then R (585.0) = 585.0
           and then Close (585.0, 585.0, 585.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then Close (A1 * A1, Times (T1, T1), A1 * A1, Steps_1, Eta)
           and then A1 * A1 <= C12_Dist_L_R_2_B1);
      Lemma_Product
        (X1 => 585.0,
         X2 => (A1 * A1),
         F1 => 585.0,
         F2 => Times (T1, T1),
         M1 => 585.0,
         M2 => (A1 * A1),
         B1 => 585.0,
         B2 => C12_Dist_L_R_2_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_2_A3);
      pragma Assert (In_Range (Times (585.0, Times (T1, T1))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_1 (A1), P, M_C12_Dist_L_R_1 (A1), Steps_3, A_C12_Dist_L_R_1)
           and then M_C12_Dist_L_R_1 (A1) <= B_C12_Dist_L_R_1
           and then R (585.0) = 585.0
           and then Close (585.0, 585.0, 585.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (585.0, Times (T1, T1)))
           and then
             Close (585.0 * (A1 * A1), Times (585.0, Times (T1, T1)), 585.0 * (A1 * A1), Steps_2, C12_Dist_L_R_2_A3)
           and then 585.0 * (A1 * A1) <= C12_Dist_L_R_2_B2);
      Lemma_Product
        (X1 => 585.0 * (A1 * A1),
         X2 => A2,
         F1 => Times (585.0, Times (T1, T1)),
         F2 => T2,
         M1 => 585.0 * (A1 * A1),
         M2 => A2,
         B1 => C12_Dist_L_R_2_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_2_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_2_A5);
      pragma Assert (In_Range (Times (Times (585.0, Times (T1, T1)), T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_1 (A1), P, M_C12_Dist_L_R_1 (A1), Steps_3, A_C12_Dist_L_R_1)
           and then M_C12_Dist_L_R_1 (A1) <= B_C12_Dist_L_R_1
           and then R (585.0) = 585.0
           and then Close (585.0, 585.0, 585.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (585.0, Times (T1, T1)))
           and then In_Range (Times (Times (585.0, Times (T1, T1)), T2))
           and then
             Close
               (585.0 * (A1 * A1) * A2,
                Times (Times (585.0, Times (T1, T1)), T2),
                585.0 * (A1 * A1) * A2,
                Steps_3,
                C12_Dist_L_R_2_A5)
           and then 585.0 * (A1 * A1) * A2 <= C12_Dist_L_R_2_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_1 (A1),
         X2 => 585.0 * (A1 * A1) * A2,
         F1 => P,
         F2 => Times (Times (585.0, Times (T1, T1)), T2),
         M1 => M_C12_Dist_L_R_1 (A1),
         M2 => 585.0 * (A1 * A1) * A2,
         B1 => B_C12_Dist_L_R_1,
         B2 => C12_Dist_L_R_2_B4,
         U1 => Steps_3,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_1,
         A2 => C12_Dist_L_R_2_A5,
         U  => Steps_4,
         A  => C12_Dist_L_R_2_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (585.0, Times (T1, T1)), T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_1 (A1), P, M_C12_Dist_L_R_1 (A1), Steps_3, A_C12_Dist_L_R_1)
           and then M_C12_Dist_L_R_1 (A1) <= B_C12_Dist_L_R_1
           and then R (585.0) = 585.0
           and then Close (585.0, 585.0, 585.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (585.0, Times (T1, T1)))
           and then In_Range (Times (Times (585.0, Times (T1, T1)), T2))
           and then In_Range (Plus (P, Times (Times (585.0, Times (T1, T1)), T2)))
           and then
             Close
               (X_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2,
                Plus (P, Times (Times (585.0, Times (T1, T1)), T2)),
                M_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2,
                Steps_4,
                C12_Dist_L_R_2_A7)
           and then M_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2 <= C12_Dist_L_R_2_B6);
      pragma Assert (C12_Dist_L_R_2_B6 <= B_C12_Dist_L_R_2);
      pragma Assert (C12_Dist_L_R_2_A7 <= A_C12_Dist_L_R_2);
      Lemma_Weaken
        (X_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2,
         Plus (P, Times (Times (585.0, Times (T1, T1)), T2)),
         M_C12_Dist_L_R_1 (A1) + 585.0 * (A1 * A1) * A2,
         Steps_4,
         C12_Dist_L_R_2_A7,
         Steps_4,
         A_C12_Dist_L_R_2);
      pragma Assert (In_Range (Plus (P, Times (Times (585.0, Times (T1, T1)), T2))));
      pragma Assert (M_C12_Dist_L_R_2 (A1, A2) <= B_C12_Dist_L_R_2);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_2 (A1, A2),
              Plus (P, Times (Times (585.0, Times (T1, T1)), T2)),
              M_C12_Dist_L_R_2 (A1, A2),
              Steps_4,
              A_C12_Dist_L_R_2));
   end Lemma_C12_Dist_L_R_2;

   procedure Lemma_C12_Dist_L_R_3 (P, T1, T2, T3 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_3);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);

      C12_Dist_L_R_3_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_3_B2 : constant := 302.0 * C12_Dist_L_R_3_B1;
      C12_Dist_L_R_3_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_3_B1 + Eta * 302.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_3_B4 : constant := C12_Dist_L_R_3_B2 * Time_Limit;
      C12_Dist_L_R_3_A5 : constant :=
        2.0 * (C12_Dist_L_R_3_A3 * Time_Limit + 0.0 * C12_Dist_L_R_3_B2 + C12_Dist_L_R_3_A3 * 0.0) + Eta;
      C12_Dist_L_R_3_B6 : constant := B_C12_Dist_L_R_2 + C12_Dist_L_R_3_B4;
      C12_Dist_L_R_3_A7 : constant := 2.0 * (A_C12_Dist_L_R_2 + C12_Dist_L_R_3_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then
                Close
                  (X_C12_Dist_L_R_2 (R (T1), R (T2)), P, M_C12_Dist_L_R_2 (R (T1), R (T2)), Steps_4, A_C12_Dist_L_R_2)
              and then M_C12_Dist_L_R_2 (R (T1), R (T2)) <= B_C12_Dist_L_R_2)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_In_Range
        (X_C12_Dist_L_R_2 (A1, A2), P, M_C12_Dist_L_R_2 (A1, A2), B_C12_Dist_L_R_2, Steps_4, A_C12_Dist_L_R_2);
      pragma Assert (R (302.0) = 302.0);
      Lemma_Exact (302.0, 302.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_2 (A1, A2), P, M_C12_Dist_L_R_2 (A1, A2), Steps_4, A_C12_Dist_L_R_2)
           and then M_C12_Dist_L_R_2 (A1, A2) <= B_C12_Dist_L_R_2
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then Close (A1 * A1, Times (T1, T1), A1 * A1, Steps_1, Eta)
           and then A1 * A1 <= C12_Dist_L_R_3_B1);
      Lemma_Product
        (X1 => 302.0,
         X2 => (A1 * A1),
         F1 => 302.0,
         F2 => Times (T1, T1),
         M1 => 302.0,
         M2 => (A1 * A1),
         B1 => 302.0,
         B2 => C12_Dist_L_R_3_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_3_A3);
      pragma Assert (In_Range (Times (302.0, Times (T1, T1))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_2 (A1, A2), P, M_C12_Dist_L_R_2 (A1, A2), Steps_4, A_C12_Dist_L_R_2)
           and then M_C12_Dist_L_R_2 (A1, A2) <= B_C12_Dist_L_R_2
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (302.0, Times (T1, T1)))
           and then
             Close (302.0 * (A1 * A1), Times (302.0, Times (T1, T1)), 302.0 * (A1 * A1), Steps_2, C12_Dist_L_R_3_A3)
           and then 302.0 * (A1 * A1) <= C12_Dist_L_R_3_B2);
      Lemma_Product
        (X1 => 302.0 * (A1 * A1),
         X2 => A3,
         F1 => Times (302.0, Times (T1, T1)),
         F2 => T3,
         M1 => 302.0 * (A1 * A1),
         M2 => A3,
         B1 => C12_Dist_L_R_3_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_3_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_3_A5);
      pragma Assert (In_Range (Times (Times (302.0, Times (T1, T1)), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_2 (A1, A2), P, M_C12_Dist_L_R_2 (A1, A2), Steps_4, A_C12_Dist_L_R_2)
           and then M_C12_Dist_L_R_2 (A1, A2) <= B_C12_Dist_L_R_2
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (302.0, Times (T1, T1)))
           and then In_Range (Times (Times (302.0, Times (T1, T1)), T3))
           and then
             Close
               (302.0 * (A1 * A1) * A3,
                Times (Times (302.0, Times (T1, T1)), T3),
                302.0 * (A1 * A1) * A3,
                Steps_3,
                C12_Dist_L_R_3_A5)
           and then 302.0 * (A1 * A1) * A3 <= C12_Dist_L_R_3_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_2 (A1, A2),
         X2 => 302.0 * (A1 * A1) * A3,
         F1 => P,
         F2 => Times (Times (302.0, Times (T1, T1)), T3),
         M1 => M_C12_Dist_L_R_2 (A1, A2),
         M2 => 302.0 * (A1 * A1) * A3,
         B1 => B_C12_Dist_L_R_2,
         B2 => C12_Dist_L_R_3_B4,
         U1 => Steps_4,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_2,
         A2 => C12_Dist_L_R_3_A5,
         U  => Steps_5,
         A  => C12_Dist_L_R_3_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (302.0, Times (T1, T1)), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_2 (A1, A2), P, M_C12_Dist_L_R_2 (A1, A2), Steps_4, A_C12_Dist_L_R_2)
           and then M_C12_Dist_L_R_2 (A1, A2) <= B_C12_Dist_L_R_2
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (302.0, Times (T1, T1)))
           and then In_Range (Times (Times (302.0, Times (T1, T1)), T3))
           and then In_Range (Plus (P, Times (Times (302.0, Times (T1, T1)), T3)))
           and then
             Close
               (X_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3,
                Plus (P, Times (Times (302.0, Times (T1, T1)), T3)),
                M_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3,
                Steps_5,
                C12_Dist_L_R_3_A7)
           and then M_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3 <= C12_Dist_L_R_3_B6);
      pragma Assert (C12_Dist_L_R_3_B6 <= B_C12_Dist_L_R_3);
      pragma Assert (C12_Dist_L_R_3_A7 <= A_C12_Dist_L_R_3);
      Lemma_Weaken
        (X_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3,
         Plus (P, Times (Times (302.0, Times (T1, T1)), T3)),
         M_C12_Dist_L_R_2 (A1, A2) + 302.0 * (A1 * A1) * A3,
         Steps_5,
         C12_Dist_L_R_3_A7,
         Steps_5,
         A_C12_Dist_L_R_3);
      pragma Assert (In_Range (Plus (P, Times (Times (302.0, Times (T1, T1)), T3))));
      pragma Assert (M_C12_Dist_L_R_3 (A1, A2, A3) <= B_C12_Dist_L_R_3);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_3 (A1, A2, A3),
              Plus (P, Times (Times (302.0, Times (T1, T1)), T3)),
              M_C12_Dist_L_R_3 (A1, A2, A3),
              Steps_5,
              A_C12_Dist_L_R_3));
   end Lemma_C12_Dist_L_R_3;

   procedure Lemma_C12_Dist_L_R_4 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_4);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_4_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_4_B2 : constant := 192.0 * C12_Dist_L_R_4_B1;
      C12_Dist_L_R_4_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_4_B1 + Eta * 192.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_4_B4 : constant := C12_Dist_L_R_4_B2 * Time_Limit;
      C12_Dist_L_R_4_A5 : constant :=
        2.0 * (C12_Dist_L_R_4_A3 * Time_Limit + 0.0 * C12_Dist_L_R_4_B2 + C12_Dist_L_R_4_A3 * 0.0) + Eta;
      C12_Dist_L_R_4_B6 : constant := B_C12_Dist_L_R_3 + C12_Dist_L_R_4_B4;
      C12_Dist_L_R_4_A7 : constant := 2.0 * (A_C12_Dist_L_R_3 + C12_Dist_L_R_4_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                   P,
                   M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)),
                   Steps_5,
                   A_C12_Dist_L_R_3)
              and then M_C12_Dist_L_R_3 (R (T1), R (T2), R (T3)) <= B_C12_Dist_L_R_3)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_3 (A1, A2, A3), P, M_C12_Dist_L_R_3 (A1, A2, A3), B_C12_Dist_L_R_3, Steps_5, A_C12_Dist_L_R_3);
      pragma Assert (R (192.0) = 192.0);
      Lemma_Exact (192.0, 192.0);
      Lemma_Product
        (X1 => A1,
         X2 => A1,
         F1 => T1,
         F2 => T1,
         M1 => A1,
         M2 => A1,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T1, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_3 (A1, A2, A3), P, M_C12_Dist_L_R_3 (A1, A2, A3), Steps_5, A_C12_Dist_L_R_3)
           and then M_C12_Dist_L_R_3 (A1, A2, A3) <= B_C12_Dist_L_R_3
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then Close (A1 * A1, Times (T1, T1), A1 * A1, Steps_1, Eta)
           and then A1 * A1 <= C12_Dist_L_R_4_B1);
      Lemma_Product
        (X1 => 192.0,
         X2 => (A1 * A1),
         F1 => 192.0,
         F2 => Times (T1, T1),
         M1 => 192.0,
         M2 => (A1 * A1),
         B1 => 192.0,
         B2 => C12_Dist_L_R_4_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_4_A3);
      pragma Assert (In_Range (Times (192.0, Times (T1, T1))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_3 (A1, A2, A3), P, M_C12_Dist_L_R_3 (A1, A2, A3), Steps_5, A_C12_Dist_L_R_3)
           and then M_C12_Dist_L_R_3 (A1, A2, A3) <= B_C12_Dist_L_R_3
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (192.0, Times (T1, T1)))
           and then
             Close (192.0 * (A1 * A1), Times (192.0, Times (T1, T1)), 192.0 * (A1 * A1), Steps_2, C12_Dist_L_R_4_A3)
           and then 192.0 * (A1 * A1) <= C12_Dist_L_R_4_B2);
      Lemma_Product
        (X1 => 192.0 * (A1 * A1),
         X2 => A4,
         F1 => Times (192.0, Times (T1, T1)),
         F2 => T4,
         M1 => 192.0 * (A1 * A1),
         M2 => A4,
         B1 => C12_Dist_L_R_4_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_4_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_4_A5);
      pragma Assert (In_Range (Times (Times (192.0, Times (T1, T1)), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_3 (A1, A2, A3), P, M_C12_Dist_L_R_3 (A1, A2, A3), Steps_5, A_C12_Dist_L_R_3)
           and then M_C12_Dist_L_R_3 (A1, A2, A3) <= B_C12_Dist_L_R_3
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (192.0, Times (T1, T1)))
           and then In_Range (Times (Times (192.0, Times (T1, T1)), T4))
           and then
             Close
               (192.0 * (A1 * A1) * A4,
                Times (Times (192.0, Times (T1, T1)), T4),
                192.0 * (A1 * A1) * A4,
                Steps_3,
                C12_Dist_L_R_4_A5)
           and then 192.0 * (A1 * A1) * A4 <= C12_Dist_L_R_4_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_3 (A1, A2, A3),
         X2 => 192.0 * (A1 * A1) * A4,
         F1 => P,
         F2 => Times (Times (192.0, Times (T1, T1)), T4),
         M1 => M_C12_Dist_L_R_3 (A1, A2, A3),
         M2 => 192.0 * (A1 * A1) * A4,
         B1 => B_C12_Dist_L_R_3,
         B2 => C12_Dist_L_R_4_B4,
         U1 => Steps_5,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_3,
         A2 => C12_Dist_L_R_4_A5,
         U  => Steps_6,
         A  => C12_Dist_L_R_4_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (192.0, Times (T1, T1)), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then Close (X_C12_Dist_L_R_3 (A1, A2, A3), P, M_C12_Dist_L_R_3 (A1, A2, A3), Steps_5, A_C12_Dist_L_R_3)
           and then M_C12_Dist_L_R_3 (A1, A2, A3) <= B_C12_Dist_L_R_3
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (T1, T1))
           and then In_Range (Times (192.0, Times (T1, T1)))
           and then In_Range (Times (Times (192.0, Times (T1, T1)), T4))
           and then In_Range (Plus (P, Times (Times (192.0, Times (T1, T1)), T4)))
           and then
             Close
               (X_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4,
                Plus (P, Times (Times (192.0, Times (T1, T1)), T4)),
                M_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4,
                Steps_6,
                C12_Dist_L_R_4_A7)
           and then M_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4 <= C12_Dist_L_R_4_B6);
      pragma Assert (C12_Dist_L_R_4_B6 <= B_C12_Dist_L_R_4);
      pragma Assert (C12_Dist_L_R_4_A7 <= A_C12_Dist_L_R_4);
      Lemma_Weaken
        (X_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4,
         Plus (P, Times (Times (192.0, Times (T1, T1)), T4)),
         M_C12_Dist_L_R_3 (A1, A2, A3) + 192.0 * (A1 * A1) * A4,
         Steps_6,
         C12_Dist_L_R_4_A7,
         Steps_6,
         A_C12_Dist_L_R_4);
      pragma Assert (In_Range (Plus (P, Times (Times (192.0, Times (T1, T1)), T4))));
      pragma Assert (M_C12_Dist_L_R_4 (A1, A2, A3, A4) <= B_C12_Dist_L_R_4);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_4 (A1, A2, A3, A4),
              Plus (P, Times (Times (192.0, Times (T1, T1)), T4)),
              M_C12_Dist_L_R_4 (A1, A2, A3, A4),
              Steps_6,
              A_C12_Dist_L_R_4));
   end Lemma_C12_Dist_L_R_4;

   procedure Lemma_C12_Dist_L_R_5 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_5);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_5_B1 : constant := 293.0 * Time_Limit;
      C12_Dist_L_R_5_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_5_B3 : constant := C12_Dist_L_R_5_B1 * C12_Dist_L_R_5_B2;
      C12_Dist_L_R_5_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_5_B2 + Eta * C12_Dist_L_R_5_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_5_B5 : constant := B_C12_Dist_L_R_4 + C12_Dist_L_R_5_B3;
      C12_Dist_L_R_5_A6 : constant := 2.0 * (A_C12_Dist_L_R_4 + C12_Dist_L_R_5_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_6,
                   A_C12_Dist_L_R_4)
              and then M_C12_Dist_L_R_4 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_4)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_4 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_4 (A1, A2, A3, A4),
         B_C12_Dist_L_R_4,
         Steps_6,
         A_C12_Dist_L_R_4);
      pragma Assert (R (293.0) = 293.0);
      Lemma_Exact (293.0, 293.0);
      Lemma_Product
        (X1 => 293.0,
         X2 => A1,
         F1 => 293.0,
         F2 => T1,
         M1 => 293.0,
         M2 => A1,
         B1 => 293.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (293.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_4 (A1, A2, A3, A4), P, M_C12_Dist_L_R_4 (A1, A2, A3, A4), Steps_6, A_C12_Dist_L_R_4)
           and then M_C12_Dist_L_R_4 (A1, A2, A3, A4) <= B_C12_Dist_L_R_4
           and then R (293.0) = 293.0
           and then Close (293.0, 293.0, 293.0, 0.0, 0.0)
           and then In_Range (Times (293.0, T1))
           and then Close (293.0 * A1, Times (293.0, T1), 293.0 * A1, Steps_1, Eta)
           and then 293.0 * A1 <= C12_Dist_L_R_5_B1);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_4 (A1, A2, A3, A4), P, M_C12_Dist_L_R_4 (A1, A2, A3, A4), Steps_6, A_C12_Dist_L_R_4)
           and then M_C12_Dist_L_R_4 (A1, A2, A3, A4) <= B_C12_Dist_L_R_4
           and then R (293.0) = 293.0
           and then Close (293.0, 293.0, 293.0, 0.0, 0.0)
           and then In_Range (Times (293.0, T1))
           and then In_Range (Times (T2, T2))
           and then Close (293.0 * A1, Times (293.0, T1), 293.0 * A1, Steps_1, Eta)
           and then 293.0 * A1 <= C12_Dist_L_R_5_B1
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C12_Dist_L_R_5_B2);
      Lemma_Product
        (X1 => 293.0 * A1,
         X2 => (A2 * A2),
         F1 => Times (293.0, T1),
         F2 => Times (T2, T2),
         M1 => 293.0 * A1,
         M2 => (A2 * A2),
         B1 => C12_Dist_L_R_5_B1,
         B2 => C12_Dist_L_R_5_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_5_A4);
      pragma Assert (In_Range (Times (Times (293.0, T1), Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_4 (A1, A2, A3, A4), P, M_C12_Dist_L_R_4 (A1, A2, A3, A4), Steps_6, A_C12_Dist_L_R_4)
           and then M_C12_Dist_L_R_4 (A1, A2, A3, A4) <= B_C12_Dist_L_R_4
           and then R (293.0) = 293.0
           and then Close (293.0, 293.0, 293.0, 0.0, 0.0)
           and then In_Range (Times (293.0, T1))
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (Times (293.0, T1), Times (T2, T2)))
           and then
             Close
               (293.0 * A1 * (A2 * A2),
                Times (Times (293.0, T1), Times (T2, T2)),
                293.0 * A1 * (A2 * A2),
                Steps_3,
                C12_Dist_L_R_5_A4)
           and then 293.0 * A1 * (A2 * A2) <= C12_Dist_L_R_5_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_4 (A1, A2, A3, A4),
         X2 => 293.0 * A1 * (A2 * A2),
         F1 => P,
         F2 => Times (Times (293.0, T1), Times (T2, T2)),
         M1 => M_C12_Dist_L_R_4 (A1, A2, A3, A4),
         M2 => 293.0 * A1 * (A2 * A2),
         B1 => B_C12_Dist_L_R_4,
         B2 => C12_Dist_L_R_5_B3,
         U1 => Steps_6,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_4,
         A2 => C12_Dist_L_R_5_A4,
         U  => Steps_7,
         A  => C12_Dist_L_R_5_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (293.0, T1), Times (T2, T2)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_4 (A1, A2, A3, A4), P, M_C12_Dist_L_R_4 (A1, A2, A3, A4), Steps_6, A_C12_Dist_L_R_4)
           and then M_C12_Dist_L_R_4 (A1, A2, A3, A4) <= B_C12_Dist_L_R_4
           and then R (293.0) = 293.0
           and then Close (293.0, 293.0, 293.0, 0.0, 0.0)
           and then In_Range (Times (293.0, T1))
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (Times (293.0, T1), Times (T2, T2)))
           and then In_Range (Plus (P, Times (Times (293.0, T1), Times (T2, T2))))
           and then
             Close
               (X_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2),
                Plus (P, Times (Times (293.0, T1), Times (T2, T2))),
                M_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2),
                Steps_7,
                C12_Dist_L_R_5_A6)
           and then M_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2) <= C12_Dist_L_R_5_B5);
      pragma Assert (C12_Dist_L_R_5_B5 <= B_C12_Dist_L_R_5);
      pragma Assert (C12_Dist_L_R_5_A6 <= A_C12_Dist_L_R_5);
      Lemma_Weaken
        (X_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2),
         Plus (P, Times (Times (293.0, T1), Times (T2, T2))),
         M_C12_Dist_L_R_4 (A1, A2, A3, A4) + 293.0 * A1 * (A2 * A2),
         Steps_7,
         C12_Dist_L_R_5_A6,
         Steps_7,
         A_C12_Dist_L_R_5);
      pragma Assert (In_Range (Plus (P, Times (Times (293.0, T1), Times (T2, T2)))));
      pragma Assert (M_C12_Dist_L_R_5 (A1, A2, A3, A4) <= B_C12_Dist_L_R_5);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_5 (A1, A2, A3, A4),
              Plus (P, Times (Times (293.0, T1), Times (T2, T2))),
              M_C12_Dist_L_R_5 (A1, A2, A3, A4),
              Steps_7,
              A_C12_Dist_L_R_5));
   end Lemma_C12_Dist_L_R_5;

   procedure Lemma_C12_Dist_L_R_6 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_6);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_6);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_6_B1 : constant := 302.0 * Time_Limit;
      C12_Dist_L_R_6_B2 : constant := C12_Dist_L_R_6_B1 * Time_Limit;
      C12_Dist_L_R_6_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_6_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_6_B4 : constant := C12_Dist_L_R_6_B2 * Time_Limit;
      C12_Dist_L_R_6_A5 : constant :=
        2.0 * (C12_Dist_L_R_6_A3 * Time_Limit + 0.0 * C12_Dist_L_R_6_B2 + C12_Dist_L_R_6_A3 * 0.0) + Eta;
      C12_Dist_L_R_6_B6 : constant := B_C12_Dist_L_R_5 + C12_Dist_L_R_6_B4;
      C12_Dist_L_R_6_A7 : constant := 2.0 * (A_C12_Dist_L_R_5 + C12_Dist_L_R_6_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_7,
                   A_C12_Dist_L_R_5)
              and then M_C12_Dist_L_R_5 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_5)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_5 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_5 (A1, A2, A3, A4),
         B_C12_Dist_L_R_5,
         Steps_7,
         A_C12_Dist_L_R_5);
      pragma Assert (R (302.0) = 302.0);
      Lemma_Exact (302.0, 302.0);
      Lemma_Product
        (X1 => 302.0,
         X2 => A1,
         F1 => 302.0,
         F2 => T1,
         M1 => 302.0,
         M2 => A1,
         B1 => 302.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (302.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_5 (A1, A2, A3, A4), P, M_C12_Dist_L_R_5 (A1, A2, A3, A4), Steps_7, A_C12_Dist_L_R_5)
           and then M_C12_Dist_L_R_5 (A1, A2, A3, A4) <= B_C12_Dist_L_R_5
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (302.0, T1))
           and then Close (302.0 * A1, Times (302.0, T1), 302.0 * A1, Steps_1, Eta)
           and then 302.0 * A1 <= C12_Dist_L_R_6_B1);
      Lemma_Product
        (X1 => 302.0 * A1,
         X2 => A2,
         F1 => Times (302.0, T1),
         F2 => T2,
         M1 => 302.0 * A1,
         M2 => A2,
         B1 => C12_Dist_L_R_6_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_6_A3);
      pragma Assert (In_Range (Times (Times (302.0, T1), T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_5 (A1, A2, A3, A4), P, M_C12_Dist_L_R_5 (A1, A2, A3, A4), Steps_7, A_C12_Dist_L_R_5)
           and then M_C12_Dist_L_R_5 (A1, A2, A3, A4) <= B_C12_Dist_L_R_5
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (302.0, T1))
           and then In_Range (Times (Times (302.0, T1), T2))
           and then Close (302.0 * A1 * A2, Times (Times (302.0, T1), T2), 302.0 * A1 * A2, Steps_2, C12_Dist_L_R_6_A3)
           and then 302.0 * A1 * A2 <= C12_Dist_L_R_6_B2);
      Lemma_Product
        (X1 => 302.0 * A1 * A2,
         X2 => A3,
         F1 => Times (Times (302.0, T1), T2),
         F2 => T3,
         M1 => 302.0 * A1 * A2,
         M2 => A3,
         B1 => C12_Dist_L_R_6_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_6_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_6_A5);
      pragma Assert (In_Range (Times (Times (Times (302.0, T1), T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_5 (A1, A2, A3, A4), P, M_C12_Dist_L_R_5 (A1, A2, A3, A4), Steps_7, A_C12_Dist_L_R_5)
           and then M_C12_Dist_L_R_5 (A1, A2, A3, A4) <= B_C12_Dist_L_R_5
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (302.0, T1))
           and then In_Range (Times (Times (302.0, T1), T2))
           and then In_Range (Times (Times (Times (302.0, T1), T2), T3))
           and then
             Close
               (302.0 * A1 * A2 * A3,
                Times (Times (Times (302.0, T1), T2), T3),
                302.0 * A1 * A2 * A3,
                Steps_3,
                C12_Dist_L_R_6_A5)
           and then 302.0 * A1 * A2 * A3 <= C12_Dist_L_R_6_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_5 (A1, A2, A3, A4),
         X2 => 302.0 * A1 * A2 * A3,
         F1 => P,
         F2 => Times (Times (Times (302.0, T1), T2), T3),
         M1 => M_C12_Dist_L_R_5 (A1, A2, A3, A4),
         M2 => 302.0 * A1 * A2 * A3,
         B1 => B_C12_Dist_L_R_5,
         B2 => C12_Dist_L_R_6_B4,
         U1 => Steps_7,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_5,
         A2 => C12_Dist_L_R_6_A5,
         U  => Steps_8,
         A  => C12_Dist_L_R_6_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (302.0, T1), T2), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_5 (A1, A2, A3, A4), P, M_C12_Dist_L_R_5 (A1, A2, A3, A4), Steps_7, A_C12_Dist_L_R_5)
           and then M_C12_Dist_L_R_5 (A1, A2, A3, A4) <= B_C12_Dist_L_R_5
           and then R (302.0) = 302.0
           and then Close (302.0, 302.0, 302.0, 0.0, 0.0)
           and then In_Range (Times (302.0, T1))
           and then In_Range (Times (Times (302.0, T1), T2))
           and then In_Range (Times (Times (Times (302.0, T1), T2), T3))
           and then In_Range (Plus (P, Times (Times (Times (302.0, T1), T2), T3)))
           and then
             Close
               (X_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3,
                Plus (P, Times (Times (Times (302.0, T1), T2), T3)),
                M_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3,
                Steps_8,
                C12_Dist_L_R_6_A7)
           and then M_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3 <= C12_Dist_L_R_6_B6);
      pragma Assert (C12_Dist_L_R_6_B6 <= B_C12_Dist_L_R_6);
      pragma Assert (C12_Dist_L_R_6_A7 <= A_C12_Dist_L_R_6);
      Lemma_Weaken
        (X_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3,
         Plus (P, Times (Times (Times (302.0, T1), T2), T3)),
         M_C12_Dist_L_R_5 (A1, A2, A3, A4) + 302.0 * A1 * A2 * A3,
         Steps_8,
         C12_Dist_L_R_6_A7,
         Steps_8,
         A_C12_Dist_L_R_6);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (302.0, T1), T2), T3))));
      pragma Assert (M_C12_Dist_L_R_6 (A1, A2, A3, A4) <= B_C12_Dist_L_R_6);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_6 (A1, A2, A3, A4),
              Plus (P, Times (Times (Times (302.0, T1), T2), T3)),
              M_C12_Dist_L_R_6 (A1, A2, A3, A4),
              Steps_8,
              A_C12_Dist_L_R_6));
   end Lemma_C12_Dist_L_R_6;

   procedure Lemma_C12_Dist_L_R_7 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_7);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_7);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_7_B1 : constant := 192.0 * Time_Limit;
      C12_Dist_L_R_7_B2 : constant := C12_Dist_L_R_7_B1 * Time_Limit;
      C12_Dist_L_R_7_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_7_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_7_B4 : constant := C12_Dist_L_R_7_B2 * Time_Limit;
      C12_Dist_L_R_7_A5 : constant :=
        2.0 * (C12_Dist_L_R_7_A3 * Time_Limit + 0.0 * C12_Dist_L_R_7_B2 + C12_Dist_L_R_7_A3 * 0.0) + Eta;
      C12_Dist_L_R_7_B6 : constant := B_C12_Dist_L_R_6 + C12_Dist_L_R_7_B4;
      C12_Dist_L_R_7_A7 : constant := 2.0 * (A_C12_Dist_L_R_6 + C12_Dist_L_R_7_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_8,
                   A_C12_Dist_L_R_6)
              and then M_C12_Dist_L_R_6 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_6)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_6 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_6 (A1, A2, A3, A4),
         B_C12_Dist_L_R_6,
         Steps_8,
         A_C12_Dist_L_R_6);
      pragma Assert (R (192.0) = 192.0);
      Lemma_Exact (192.0, 192.0);
      Lemma_Product
        (X1 => 192.0,
         X2 => A1,
         F1 => 192.0,
         F2 => T1,
         M1 => 192.0,
         M2 => A1,
         B1 => 192.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (192.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_6 (A1, A2, A3, A4), P, M_C12_Dist_L_R_6 (A1, A2, A3, A4), Steps_8, A_C12_Dist_L_R_6)
           and then M_C12_Dist_L_R_6 (A1, A2, A3, A4) <= B_C12_Dist_L_R_6
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (192.0, T1))
           and then Close (192.0 * A1, Times (192.0, T1), 192.0 * A1, Steps_1, Eta)
           and then 192.0 * A1 <= C12_Dist_L_R_7_B1);
      Lemma_Product
        (X1 => 192.0 * A1,
         X2 => A2,
         F1 => Times (192.0, T1),
         F2 => T2,
         M1 => 192.0 * A1,
         M2 => A2,
         B1 => C12_Dist_L_R_7_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_7_A3);
      pragma Assert (In_Range (Times (Times (192.0, T1), T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_6 (A1, A2, A3, A4), P, M_C12_Dist_L_R_6 (A1, A2, A3, A4), Steps_8, A_C12_Dist_L_R_6)
           and then M_C12_Dist_L_R_6 (A1, A2, A3, A4) <= B_C12_Dist_L_R_6
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (192.0, T1))
           and then In_Range (Times (Times (192.0, T1), T2))
           and then Close (192.0 * A1 * A2, Times (Times (192.0, T1), T2), 192.0 * A1 * A2, Steps_2, C12_Dist_L_R_7_A3)
           and then 192.0 * A1 * A2 <= C12_Dist_L_R_7_B2);
      Lemma_Product
        (X1 => 192.0 * A1 * A2,
         X2 => A4,
         F1 => Times (Times (192.0, T1), T2),
         F2 => T4,
         M1 => 192.0 * A1 * A2,
         M2 => A4,
         B1 => C12_Dist_L_R_7_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_7_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_7_A5);
      pragma Assert (In_Range (Times (Times (Times (192.0, T1), T2), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_6 (A1, A2, A3, A4), P, M_C12_Dist_L_R_6 (A1, A2, A3, A4), Steps_8, A_C12_Dist_L_R_6)
           and then M_C12_Dist_L_R_6 (A1, A2, A3, A4) <= B_C12_Dist_L_R_6
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (192.0, T1))
           and then In_Range (Times (Times (192.0, T1), T2))
           and then In_Range (Times (Times (Times (192.0, T1), T2), T4))
           and then
             Close
               (192.0 * A1 * A2 * A4,
                Times (Times (Times (192.0, T1), T2), T4),
                192.0 * A1 * A2 * A4,
                Steps_3,
                C12_Dist_L_R_7_A5)
           and then 192.0 * A1 * A2 * A4 <= C12_Dist_L_R_7_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_6 (A1, A2, A3, A4),
         X2 => 192.0 * A1 * A2 * A4,
         F1 => P,
         F2 => Times (Times (Times (192.0, T1), T2), T4),
         M1 => M_C12_Dist_L_R_6 (A1, A2, A3, A4),
         M2 => 192.0 * A1 * A2 * A4,
         B1 => B_C12_Dist_L_R_6,
         B2 => C12_Dist_L_R_7_B4,
         U1 => Steps_8,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_6,
         A2 => C12_Dist_L_R_7_A5,
         U  => Steps_9,
         A  => C12_Dist_L_R_7_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (192.0, T1), T2), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_6 (A1, A2, A3, A4), P, M_C12_Dist_L_R_6 (A1, A2, A3, A4), Steps_8, A_C12_Dist_L_R_6)
           and then M_C12_Dist_L_R_6 (A1, A2, A3, A4) <= B_C12_Dist_L_R_6
           and then R (192.0) = 192.0
           and then Close (192.0, 192.0, 192.0, 0.0, 0.0)
           and then In_Range (Times (192.0, T1))
           and then In_Range (Times (Times (192.0, T1), T2))
           and then In_Range (Times (Times (Times (192.0, T1), T2), T4))
           and then In_Range (Plus (P, Times (Times (Times (192.0, T1), T2), T4)))
           and then
             Close
               (X_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4,
                Plus (P, Times (Times (Times (192.0, T1), T2), T4)),
                M_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4,
                Steps_9,
                C12_Dist_L_R_7_A7)
           and then M_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4 <= C12_Dist_L_R_7_B6);
      pragma Assert (C12_Dist_L_R_7_B6 <= B_C12_Dist_L_R_7);
      pragma Assert (C12_Dist_L_R_7_A7 <= A_C12_Dist_L_R_7);
      Lemma_Weaken
        (X_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4,
         Plus (P, Times (Times (Times (192.0, T1), T2), T4)),
         M_C12_Dist_L_R_6 (A1, A2, A3, A4) + 192.0 * A1 * A2 * A4,
         Steps_9,
         C12_Dist_L_R_7_A7,
         Steps_9,
         A_C12_Dist_L_R_7);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (192.0, T1), T2), T4))));
      pragma Assert (M_C12_Dist_L_R_7 (A1, A2, A3, A4) <= B_C12_Dist_L_R_7);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_7 (A1, A2, A3, A4),
              Plus (P, Times (Times (Times (192.0, T1), T2), T4)),
              M_C12_Dist_L_R_7 (A1, A2, A3, A4),
              Steps_9,
              A_C12_Dist_L_R_7));
   end Lemma_C12_Dist_L_R_7;

   procedure Lemma_C12_Dist_L_R_8 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_8);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_8);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_8_B1 : constant := 60.0 * Time_Limit;
      C12_Dist_L_R_8_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_8_B3 : constant := C12_Dist_L_R_8_B1 * C12_Dist_L_R_8_B2;
      C12_Dist_L_R_8_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_8_B2 + Eta * C12_Dist_L_R_8_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_8_B5 : constant := B_C12_Dist_L_R_7 + C12_Dist_L_R_8_B3;
      C12_Dist_L_R_8_A6 : constant := 2.0 * (A_C12_Dist_L_R_7 + C12_Dist_L_R_8_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_9,
                   A_C12_Dist_L_R_7)
              and then M_C12_Dist_L_R_7 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_7)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_7 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_7 (A1, A2, A3, A4),
         B_C12_Dist_L_R_7,
         Steps_9,
         A_C12_Dist_L_R_7);
      pragma Assert (R (60.0) = 60.0);
      Lemma_Exact (60.0, 60.0);
      Lemma_Product
        (X1 => 60.0,
         X2 => A1,
         F1 => 60.0,
         F2 => T1,
         M1 => 60.0,
         M2 => A1,
         B1 => 60.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (60.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_7 (A1, A2, A3, A4), P, M_C12_Dist_L_R_7 (A1, A2, A3, A4), Steps_9, A_C12_Dist_L_R_7)
           and then M_C12_Dist_L_R_7 (A1, A2, A3, A4) <= B_C12_Dist_L_R_7
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then Close (60.0 * A1, Times (60.0, T1), 60.0 * A1, Steps_1, Eta)
           and then 60.0 * A1 <= C12_Dist_L_R_8_B1);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_7 (A1, A2, A3, A4), P, M_C12_Dist_L_R_7 (A1, A2, A3, A4), Steps_9, A_C12_Dist_L_R_7)
           and then M_C12_Dist_L_R_7 (A1, A2, A3, A4) <= B_C12_Dist_L_R_7
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (T3, T3))
           and then Close (60.0 * A1, Times (60.0, T1), 60.0 * A1, Steps_1, Eta)
           and then 60.0 * A1 <= C12_Dist_L_R_8_B1
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C12_Dist_L_R_8_B2);
      Lemma_Product
        (X1 => 60.0 * A1,
         X2 => (A3 * A3),
         F1 => Times (60.0, T1),
         F2 => Times (T3, T3),
         M1 => 60.0 * A1,
         M2 => (A3 * A3),
         B1 => C12_Dist_L_R_8_B1,
         B2 => C12_Dist_L_R_8_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_8_A4);
      pragma Assert (In_Range (Times (Times (60.0, T1), Times (T3, T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_7 (A1, A2, A3, A4), P, M_C12_Dist_L_R_7 (A1, A2, A3, A4), Steps_9, A_C12_Dist_L_R_7)
           and then M_C12_Dist_L_R_7 (A1, A2, A3, A4) <= B_C12_Dist_L_R_7
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (60.0, T1), Times (T3, T3)))
           and then
             Close
               (60.0 * A1 * (A3 * A3),
                Times (Times (60.0, T1), Times (T3, T3)),
                60.0 * A1 * (A3 * A3),
                Steps_3,
                C12_Dist_L_R_8_A4)
           and then 60.0 * A1 * (A3 * A3) <= C12_Dist_L_R_8_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_7 (A1, A2, A3, A4),
         X2 => 60.0 * A1 * (A3 * A3),
         F1 => P,
         F2 => Times (Times (60.0, T1), Times (T3, T3)),
         M1 => M_C12_Dist_L_R_7 (A1, A2, A3, A4),
         M2 => 60.0 * A1 * (A3 * A3),
         B1 => B_C12_Dist_L_R_7,
         B2 => C12_Dist_L_R_8_B3,
         U1 => Steps_9,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_7,
         A2 => C12_Dist_L_R_8_A4,
         U  => Steps_10,
         A  => C12_Dist_L_R_8_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (60.0, T1), Times (T3, T3)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close (X_C12_Dist_L_R_7 (A1, A2, A3, A4), P, M_C12_Dist_L_R_7 (A1, A2, A3, A4), Steps_9, A_C12_Dist_L_R_7)
           and then M_C12_Dist_L_R_7 (A1, A2, A3, A4) <= B_C12_Dist_L_R_7
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T1))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (60.0, T1), Times (T3, T3)))
           and then In_Range (Plus (P, Times (Times (60.0, T1), Times (T3, T3))))
           and then
             Close
               (X_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3),
                Plus (P, Times (Times (60.0, T1), Times (T3, T3))),
                M_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3),
                Steps_10,
                C12_Dist_L_R_8_A6)
           and then M_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3) <= C12_Dist_L_R_8_B5);
      pragma Assert (C12_Dist_L_R_8_B5 <= B_C12_Dist_L_R_8);
      pragma Assert (C12_Dist_L_R_8_A6 <= A_C12_Dist_L_R_8);
      Lemma_Weaken
        (X_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3),
         Plus (P, Times (Times (60.0, T1), Times (T3, T3))),
         M_C12_Dist_L_R_7 (A1, A2, A3, A4) + 60.0 * A1 * (A3 * A3),
         Steps_10,
         C12_Dist_L_R_8_A6,
         Steps_10,
         A_C12_Dist_L_R_8);
      pragma Assert (In_Range (Plus (P, Times (Times (60.0, T1), Times (T3, T3)))));
      pragma Assert (M_C12_Dist_L_R_8 (A1, A2, A3, A4) <= B_C12_Dist_L_R_8);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_8 (A1, A2, A3, A4),
              Plus (P, Times (Times (60.0, T1), Times (T3, T3))),
              M_C12_Dist_L_R_8 (A1, A2, A3, A4),
              Steps_10,
              A_C12_Dist_L_R_8));
   end Lemma_C12_Dist_L_R_8;

   procedure Lemma_C12_Dist_L_R_9 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_9);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_9);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_9_B1 : constant := 120.0 * Time_Limit;
      C12_Dist_L_R_9_B2 : constant := C12_Dist_L_R_9_B1 * Time_Limit;
      C12_Dist_L_R_9_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_9_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_9_B4 : constant := C12_Dist_L_R_9_B2 * Time_Limit;
      C12_Dist_L_R_9_A5 : constant :=
        2.0 * (C12_Dist_L_R_9_A3 * Time_Limit + 0.0 * C12_Dist_L_R_9_B2 + C12_Dist_L_R_9_A3 * 0.0) + Eta;
      C12_Dist_L_R_9_B6 : constant := B_C12_Dist_L_R_8 + C12_Dist_L_R_9_B4;
      C12_Dist_L_R_9_A7 : constant := 2.0 * (A_C12_Dist_L_R_8 + C12_Dist_L_R_9_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_10,
                   A_C12_Dist_L_R_8)
              and then M_C12_Dist_L_R_8 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_8)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_8 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_8 (A1, A2, A3, A4),
         B_C12_Dist_L_R_8,
         Steps_10,
         A_C12_Dist_L_R_8);
      pragma Assert (R (120.0) = 120.0);
      Lemma_Exact (120.0, 120.0);
      Lemma_Product
        (X1 => 120.0,
         X2 => A1,
         F1 => 120.0,
         F2 => T1,
         M1 => 120.0,
         M2 => A1,
         B1 => 120.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (120.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_8 (A1, A2, A3, A4), P, M_C12_Dist_L_R_8 (A1, A2, A3, A4), Steps_10, A_C12_Dist_L_R_8)
           and then M_C12_Dist_L_R_8 (A1, A2, A3, A4) <= B_C12_Dist_L_R_8
           and then R (120.0) = 120.0
           and then Close (120.0, 120.0, 120.0, 0.0, 0.0)
           and then In_Range (Times (120.0, T1))
           and then Close (120.0 * A1, Times (120.0, T1), 120.0 * A1, Steps_1, Eta)
           and then 120.0 * A1 <= C12_Dist_L_R_9_B1);
      Lemma_Product
        (X1 => 120.0 * A1,
         X2 => A3,
         F1 => Times (120.0, T1),
         F2 => T3,
         M1 => 120.0 * A1,
         M2 => A3,
         B1 => C12_Dist_L_R_9_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_9_A3);
      pragma Assert (In_Range (Times (Times (120.0, T1), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_8 (A1, A2, A3, A4), P, M_C12_Dist_L_R_8 (A1, A2, A3, A4), Steps_10, A_C12_Dist_L_R_8)
           and then M_C12_Dist_L_R_8 (A1, A2, A3, A4) <= B_C12_Dist_L_R_8
           and then R (120.0) = 120.0
           and then Close (120.0, 120.0, 120.0, 0.0, 0.0)
           and then In_Range (Times (120.0, T1))
           and then In_Range (Times (Times (120.0, T1), T3))
           and then Close (120.0 * A1 * A3, Times (Times (120.0, T1), T3), 120.0 * A1 * A3, Steps_2, C12_Dist_L_R_9_A3)
           and then 120.0 * A1 * A3 <= C12_Dist_L_R_9_B2);
      Lemma_Product
        (X1 => 120.0 * A1 * A3,
         X2 => A4,
         F1 => Times (Times (120.0, T1), T3),
         F2 => T4,
         M1 => 120.0 * A1 * A3,
         M2 => A4,
         B1 => C12_Dist_L_R_9_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_9_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_9_A5);
      pragma Assert (In_Range (Times (Times (Times (120.0, T1), T3), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_8 (A1, A2, A3, A4), P, M_C12_Dist_L_R_8 (A1, A2, A3, A4), Steps_10, A_C12_Dist_L_R_8)
           and then M_C12_Dist_L_R_8 (A1, A2, A3, A4) <= B_C12_Dist_L_R_8
           and then R (120.0) = 120.0
           and then Close (120.0, 120.0, 120.0, 0.0, 0.0)
           and then In_Range (Times (120.0, T1))
           and then In_Range (Times (Times (120.0, T1), T3))
           and then In_Range (Times (Times (Times (120.0, T1), T3), T4))
           and then
             Close
               (120.0 * A1 * A3 * A4,
                Times (Times (Times (120.0, T1), T3), T4),
                120.0 * A1 * A3 * A4,
                Steps_3,
                C12_Dist_L_R_9_A5)
           and then 120.0 * A1 * A3 * A4 <= C12_Dist_L_R_9_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_8 (A1, A2, A3, A4),
         X2 => 120.0 * A1 * A3 * A4,
         F1 => P,
         F2 => Times (Times (Times (120.0, T1), T3), T4),
         M1 => M_C12_Dist_L_R_8 (A1, A2, A3, A4),
         M2 => 120.0 * A1 * A3 * A4,
         B1 => B_C12_Dist_L_R_8,
         B2 => C12_Dist_L_R_9_B4,
         U1 => Steps_10,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_8,
         A2 => C12_Dist_L_R_9_A5,
         U  => Steps_11,
         A  => C12_Dist_L_R_9_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (120.0, T1), T3), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_8 (A1, A2, A3, A4), P, M_C12_Dist_L_R_8 (A1, A2, A3, A4), Steps_10, A_C12_Dist_L_R_8)
           and then M_C12_Dist_L_R_8 (A1, A2, A3, A4) <= B_C12_Dist_L_R_8
           and then R (120.0) = 120.0
           and then Close (120.0, 120.0, 120.0, 0.0, 0.0)
           and then In_Range (Times (120.0, T1))
           and then In_Range (Times (Times (120.0, T1), T3))
           and then In_Range (Times (Times (Times (120.0, T1), T3), T4))
           and then In_Range (Plus (P, Times (Times (Times (120.0, T1), T3), T4)))
           and then
             Close
               (X_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4,
                Plus (P, Times (Times (Times (120.0, T1), T3), T4)),
                M_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4,
                Steps_11,
                C12_Dist_L_R_9_A7)
           and then M_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4 <= C12_Dist_L_R_9_B6);
      pragma Assert (C12_Dist_L_R_9_B6 <= B_C12_Dist_L_R_9);
      pragma Assert (C12_Dist_L_R_9_A7 <= A_C12_Dist_L_R_9);
      Lemma_Weaken
        (X_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4,
         Plus (P, Times (Times (Times (120.0, T1), T3), T4)),
         M_C12_Dist_L_R_8 (A1, A2, A3, A4) + 120.0 * A1 * A3 * A4,
         Steps_11,
         C12_Dist_L_R_9_A7,
         Steps_11,
         A_C12_Dist_L_R_9);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (120.0, T1), T3), T4))));
      pragma Assert (M_C12_Dist_L_R_9 (A1, A2, A3, A4) <= B_C12_Dist_L_R_9);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_9 (A1, A2, A3, A4),
              Plus (P, Times (Times (Times (120.0, T1), T3), T4)),
              M_C12_Dist_L_R_9 (A1, A2, A3, A4),
              Steps_11,
              A_C12_Dist_L_R_9));
   end Lemma_C12_Dist_L_R_9;

   procedure Lemma_C12_Dist_L_R_10 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_10);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_10);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_10_B1 : constant := 24.0 * Time_Limit;
      C12_Dist_L_R_10_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_10_B3 : constant := C12_Dist_L_R_10_B1 * C12_Dist_L_R_10_B2;
      C12_Dist_L_R_10_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_10_B2 + Eta * C12_Dist_L_R_10_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_10_B5 : constant := B_C12_Dist_L_R_9 + C12_Dist_L_R_10_B3;
      C12_Dist_L_R_10_A6 : constant := 2.0 * (A_C12_Dist_L_R_9 + C12_Dist_L_R_10_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_11,
                   A_C12_Dist_L_R_9)
              and then M_C12_Dist_L_R_9 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_9)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_9 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_9 (A1, A2, A3, A4),
         B_C12_Dist_L_R_9,
         Steps_11,
         A_C12_Dist_L_R_9);
      pragma Assert (R (24.0) = 24.0);
      Lemma_Exact (24.0, 24.0);
      Lemma_Product
        (X1 => 24.0,
         X2 => A1,
         F1 => 24.0,
         F2 => T1,
         M1 => 24.0,
         M2 => A1,
         B1 => 24.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (24.0, T1)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_9 (A1, A2, A3, A4), P, M_C12_Dist_L_R_9 (A1, A2, A3, A4), Steps_11, A_C12_Dist_L_R_9)
           and then M_C12_Dist_L_R_9 (A1, A2, A3, A4) <= B_C12_Dist_L_R_9
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (24.0, T1))
           and then Close (24.0 * A1, Times (24.0, T1), 24.0 * A1, Steps_1, Eta)
           and then 24.0 * A1 <= C12_Dist_L_R_10_B1);
      Lemma_Product
        (X1 => A4,
         X2 => A4,
         F1 => T4,
         F2 => T4,
         M1 => A4,
         M2 => A4,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T4, T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_9 (A1, A2, A3, A4), P, M_C12_Dist_L_R_9 (A1, A2, A3, A4), Steps_11, A_C12_Dist_L_R_9)
           and then M_C12_Dist_L_R_9 (A1, A2, A3, A4) <= B_C12_Dist_L_R_9
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (24.0, T1))
           and then In_Range (Times (T4, T4))
           and then Close (24.0 * A1, Times (24.0, T1), 24.0 * A1, Steps_1, Eta)
           and then 24.0 * A1 <= C12_Dist_L_R_10_B1
           and then Close (A4 * A4, Times (T4, T4), A4 * A4, Steps_1, Eta)
           and then A4 * A4 <= C12_Dist_L_R_10_B2);
      Lemma_Product
        (X1 => 24.0 * A1,
         X2 => (A4 * A4),
         F1 => Times (24.0, T1),
         F2 => Times (T4, T4),
         M1 => 24.0 * A1,
         M2 => (A4 * A4),
         B1 => C12_Dist_L_R_10_B1,
         B2 => C12_Dist_L_R_10_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_10_A4);
      pragma Assert (In_Range (Times (Times (24.0, T1), Times (T4, T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_9 (A1, A2, A3, A4), P, M_C12_Dist_L_R_9 (A1, A2, A3, A4), Steps_11, A_C12_Dist_L_R_9)
           and then M_C12_Dist_L_R_9 (A1, A2, A3, A4) <= B_C12_Dist_L_R_9
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (24.0, T1))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (24.0, T1), Times (T4, T4)))
           and then
             Close
               (24.0 * A1 * (A4 * A4),
                Times (Times (24.0, T1), Times (T4, T4)),
                24.0 * A1 * (A4 * A4),
                Steps_3,
                C12_Dist_L_R_10_A4)
           and then 24.0 * A1 * (A4 * A4) <= C12_Dist_L_R_10_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_9 (A1, A2, A3, A4),
         X2 => 24.0 * A1 * (A4 * A4),
         F1 => P,
         F2 => Times (Times (24.0, T1), Times (T4, T4)),
         M1 => M_C12_Dist_L_R_9 (A1, A2, A3, A4),
         M2 => 24.0 * A1 * (A4 * A4),
         B1 => B_C12_Dist_L_R_9,
         B2 => C12_Dist_L_R_10_B3,
         U1 => Steps_11,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_9,
         A2 => C12_Dist_L_R_10_A4,
         U  => Steps_12,
         A  => C12_Dist_L_R_10_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (24.0, T1), Times (T4, T4)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_9 (A1, A2, A3, A4), P, M_C12_Dist_L_R_9 (A1, A2, A3, A4), Steps_11, A_C12_Dist_L_R_9)
           and then M_C12_Dist_L_R_9 (A1, A2, A3, A4) <= B_C12_Dist_L_R_9
           and then R (24.0) = 24.0
           and then Close (24.0, 24.0, 24.0, 0.0, 0.0)
           and then In_Range (Times (24.0, T1))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (24.0, T1), Times (T4, T4)))
           and then In_Range (Plus (P, Times (Times (24.0, T1), Times (T4, T4))))
           and then
             Close
               (X_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4),
                Plus (P, Times (Times (24.0, T1), Times (T4, T4))),
                M_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4),
                Steps_12,
                C12_Dist_L_R_10_A6)
           and then M_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4) <= C12_Dist_L_R_10_B5);
      pragma Assert (C12_Dist_L_R_10_B5 <= B_C12_Dist_L_R_10);
      pragma Assert (C12_Dist_L_R_10_A6 <= A_C12_Dist_L_R_10);
      Lemma_Weaken
        (X_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4),
         Plus (P, Times (Times (24.0, T1), Times (T4, T4))),
         M_C12_Dist_L_R_9 (A1, A2, A3, A4) + 24.0 * A1 * (A4 * A4),
         Steps_12,
         C12_Dist_L_R_10_A6,
         Steps_12,
         A_C12_Dist_L_R_10);
      pragma Assert (In_Range (Plus (P, Times (Times (24.0, T1), Times (T4, T4)))));
      pragma Assert (M_C12_Dist_L_R_10 (A1, A2, A3, A4) <= B_C12_Dist_L_R_10);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_10 (A1, A2, A3, A4),
              Plus (P, Times (Times (24.0, T1), Times (T4, T4))),
              M_C12_Dist_L_R_10 (A1, A2, A3, A4),
              Steps_12,
              A_C12_Dist_L_R_10));
   end Lemma_C12_Dist_L_R_10;

   procedure Lemma_C12_Dist_L_R_11 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_11);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_11);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_11_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_11_B2 : constant := C12_Dist_L_R_11_B1 * Time_Limit;
      C12_Dist_L_R_11_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_11_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_11_B4 : constant := 49.0 * C12_Dist_L_R_11_B2;
      C12_Dist_L_R_11_A5 : constant :=
        2.0 * (0.0 * C12_Dist_L_R_11_B2 + C12_Dist_L_R_11_A3 * 49.0 + 0.0 * C12_Dist_L_R_11_A3) + Eta;
      C12_Dist_L_R_11_B6 : constant := B_C12_Dist_L_R_10 + C12_Dist_L_R_11_B4;
      C12_Dist_L_R_11_A7 : constant := 2.0 * (A_C12_Dist_L_R_10 + C12_Dist_L_R_11_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_12,
                   A_C12_Dist_L_R_10)
              and then M_C12_Dist_L_R_10 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_10)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_10 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_10 (A1, A2, A3, A4),
         B_C12_Dist_L_R_10,
         Steps_12,
         A_C12_Dist_L_R_10);
      pragma Assert (R (49.0) = 49.0);
      Lemma_Exact (49.0, 49.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_10 (A1, A2, A3, A4), P, M_C12_Dist_L_R_10 (A1, A2, A3, A4), Steps_12, A_C12_Dist_L_R_10)
           and then M_C12_Dist_L_R_10 (A1, A2, A3, A4) <= B_C12_Dist_L_R_10
           and then R (49.0) = 49.0
           and then Close (49.0, 49.0, 49.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C12_Dist_L_R_11_B1);
      Lemma_Product
        (X1 => A2 * A2,
         X2 => A2,
         F1 => Times (T2, T2),
         F2 => T2,
         M1 => A2 * A2,
         M2 => A2,
         B1 => C12_Dist_L_R_11_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_11_A3);
      pragma Assert (In_Range (Times (Times (T2, T2), T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_10 (A1, A2, A3, A4), P, M_C12_Dist_L_R_10 (A1, A2, A3, A4), Steps_12, A_C12_Dist_L_R_10)
           and then M_C12_Dist_L_R_10 (A1, A2, A3, A4) <= B_C12_Dist_L_R_10
           and then R (49.0) = 49.0
           and then Close (49.0, 49.0, 49.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (Times (T2, T2), T2))
           and then Close (A2 * A2 * A2, Times (Times (T2, T2), T2), A2 * A2 * A2, Steps_2, C12_Dist_L_R_11_A3)
           and then A2 * A2 * A2 <= C12_Dist_L_R_11_B2);
      Lemma_Product
        (X1 => 49.0,
         X2 => (A2 * A2 * A2),
         F1 => 49.0,
         F2 => Times (Times (T2, T2), T2),
         M1 => 49.0,
         M2 => (A2 * A2 * A2),
         B1 => 49.0,
         B2 => C12_Dist_L_R_11_B2,
         U1 => 0.0,
         U2 => Steps_2,
         A1 => 0.0,
         A2 => C12_Dist_L_R_11_A3,
         U  => Steps_3,
         A  => C12_Dist_L_R_11_A5);
      pragma Assert (In_Range (Times (49.0, Times (Times (T2, T2), T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_10 (A1, A2, A3, A4), P, M_C12_Dist_L_R_10 (A1, A2, A3, A4), Steps_12, A_C12_Dist_L_R_10)
           and then M_C12_Dist_L_R_10 (A1, A2, A3, A4) <= B_C12_Dist_L_R_10
           and then R (49.0) = 49.0
           and then Close (49.0, 49.0, 49.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (Times (T2, T2), T2))
           and then In_Range (Times (49.0, Times (Times (T2, T2), T2)))
           and then
             Close
               (49.0 * (A2 * A2 * A2),
                Times (49.0, Times (Times (T2, T2), T2)),
                49.0 * (A2 * A2 * A2),
                Steps_3,
                C12_Dist_L_R_11_A5)
           and then 49.0 * (A2 * A2 * A2) <= C12_Dist_L_R_11_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_10 (A1, A2, A3, A4),
         X2 => 49.0 * (A2 * A2 * A2),
         F1 => P,
         F2 => Times (49.0, Times (Times (T2, T2), T2)),
         M1 => M_C12_Dist_L_R_10 (A1, A2, A3, A4),
         M2 => 49.0 * (A2 * A2 * A2),
         B1 => B_C12_Dist_L_R_10,
         B2 => C12_Dist_L_R_11_B4,
         U1 => Steps_12,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_10,
         A2 => C12_Dist_L_R_11_A5,
         U  => Steps_13,
         A  => C12_Dist_L_R_11_A7);
      pragma Assert (In_Range (Plus (P, Times (49.0, Times (Times (T2, T2), T2)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_10 (A1, A2, A3, A4), P, M_C12_Dist_L_R_10 (A1, A2, A3, A4), Steps_12, A_C12_Dist_L_R_10)
           and then M_C12_Dist_L_R_10 (A1, A2, A3, A4) <= B_C12_Dist_L_R_10
           and then R (49.0) = 49.0
           and then Close (49.0, 49.0, 49.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (Times (T2, T2), T2))
           and then In_Range (Times (49.0, Times (Times (T2, T2), T2)))
           and then In_Range (Plus (P, Times (49.0, Times (Times (T2, T2), T2))))
           and then
             Close
               (X_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2),
                Plus (P, Times (49.0, Times (Times (T2, T2), T2))),
                M_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2),
                Steps_13,
                C12_Dist_L_R_11_A7)
           and then M_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2) <= C12_Dist_L_R_11_B6);
      pragma Assert (C12_Dist_L_R_11_B6 <= B_C12_Dist_L_R_11);
      pragma Assert (C12_Dist_L_R_11_A7 <= A_C12_Dist_L_R_11);
      Lemma_Weaken
        (X_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2),
         Plus (P, Times (49.0, Times (Times (T2, T2), T2))),
         M_C12_Dist_L_R_10 (A1, A2, A3, A4) + 49.0 * (A2 * A2 * A2),
         Steps_13,
         C12_Dist_L_R_11_A7,
         Steps_13,
         A_C12_Dist_L_R_11);
      pragma Assert (In_Range (Plus (P, Times (49.0, Times (Times (T2, T2), T2)))));
      pragma Assert (M_C12_Dist_L_R_11 (A1, A2, A3, A4) <= B_C12_Dist_L_R_11);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_11 (A1, A2, A3, A4),
              Plus (P, Times (49.0, Times (Times (T2, T2), T2))),
              M_C12_Dist_L_R_11 (A1, A2, A3, A4),
              Steps_13,
              A_C12_Dist_L_R_11));
   end Lemma_C12_Dist_L_R_11;

   procedure Lemma_C12_Dist_L_R_12 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_12);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_12);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_12_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_12_B2 : constant := 76.0 * C12_Dist_L_R_12_B1;
      C12_Dist_L_R_12_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_12_B1 + Eta * 76.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_12_B4 : constant := C12_Dist_L_R_12_B2 * Time_Limit;
      C12_Dist_L_R_12_A5 : constant :=
        2.0 * (C12_Dist_L_R_12_A3 * Time_Limit + 0.0 * C12_Dist_L_R_12_B2 + C12_Dist_L_R_12_A3 * 0.0) + Eta;
      C12_Dist_L_R_12_B6 : constant := B_C12_Dist_L_R_11 + C12_Dist_L_R_12_B4;
      C12_Dist_L_R_12_A7 : constant := 2.0 * (A_C12_Dist_L_R_11 + C12_Dist_L_R_12_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_13,
                   A_C12_Dist_L_R_11)
              and then M_C12_Dist_L_R_11 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_11)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_11 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_11 (A1, A2, A3, A4),
         B_C12_Dist_L_R_11,
         Steps_13,
         A_C12_Dist_L_R_11);
      pragma Assert (R (76.0) = 76.0);
      Lemma_Exact (76.0, 76.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_11 (A1, A2, A3, A4), P, M_C12_Dist_L_R_11 (A1, A2, A3, A4), Steps_13, A_C12_Dist_L_R_11)
           and then M_C12_Dist_L_R_11 (A1, A2, A3, A4) <= B_C12_Dist_L_R_11
           and then R (76.0) = 76.0
           and then Close (76.0, 76.0, 76.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C12_Dist_L_R_12_B1);
      Lemma_Product
        (X1 => 76.0,
         X2 => (A2 * A2),
         F1 => 76.0,
         F2 => Times (T2, T2),
         M1 => 76.0,
         M2 => (A2 * A2),
         B1 => 76.0,
         B2 => C12_Dist_L_R_12_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_12_A3);
      pragma Assert (In_Range (Times (76.0, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_11 (A1, A2, A3, A4), P, M_C12_Dist_L_R_11 (A1, A2, A3, A4), Steps_13, A_C12_Dist_L_R_11)
           and then M_C12_Dist_L_R_11 (A1, A2, A3, A4) <= B_C12_Dist_L_R_11
           and then R (76.0) = 76.0
           and then Close (76.0, 76.0, 76.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (76.0, Times (T2, T2)))
           and then
             Close (76.0 * (A2 * A2), Times (76.0, Times (T2, T2)), 76.0 * (A2 * A2), Steps_2, C12_Dist_L_R_12_A3)
           and then 76.0 * (A2 * A2) <= C12_Dist_L_R_12_B2);
      Lemma_Product
        (X1 => 76.0 * (A2 * A2),
         X2 => A3,
         F1 => Times (76.0, Times (T2, T2)),
         F2 => T3,
         M1 => 76.0 * (A2 * A2),
         M2 => A3,
         B1 => C12_Dist_L_R_12_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_12_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_12_A5);
      pragma Assert (In_Range (Times (Times (76.0, Times (T2, T2)), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_11 (A1, A2, A3, A4), P, M_C12_Dist_L_R_11 (A1, A2, A3, A4), Steps_13, A_C12_Dist_L_R_11)
           and then M_C12_Dist_L_R_11 (A1, A2, A3, A4) <= B_C12_Dist_L_R_11
           and then R (76.0) = 76.0
           and then Close (76.0, 76.0, 76.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (76.0, Times (T2, T2)))
           and then In_Range (Times (Times (76.0, Times (T2, T2)), T3))
           and then
             Close
               (76.0 * (A2 * A2) * A3,
                Times (Times (76.0, Times (T2, T2)), T3),
                76.0 * (A2 * A2) * A3,
                Steps_3,
                C12_Dist_L_R_12_A5)
           and then 76.0 * (A2 * A2) * A3 <= C12_Dist_L_R_12_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_11 (A1, A2, A3, A4),
         X2 => 76.0 * (A2 * A2) * A3,
         F1 => P,
         F2 => Times (Times (76.0, Times (T2, T2)), T3),
         M1 => M_C12_Dist_L_R_11 (A1, A2, A3, A4),
         M2 => 76.0 * (A2 * A2) * A3,
         B1 => B_C12_Dist_L_R_11,
         B2 => C12_Dist_L_R_12_B4,
         U1 => Steps_13,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_11,
         A2 => C12_Dist_L_R_12_A5,
         U  => Steps_14,
         A  => C12_Dist_L_R_12_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (76.0, Times (T2, T2)), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_11 (A1, A2, A3, A4), P, M_C12_Dist_L_R_11 (A1, A2, A3, A4), Steps_13, A_C12_Dist_L_R_11)
           and then M_C12_Dist_L_R_11 (A1, A2, A3, A4) <= B_C12_Dist_L_R_11
           and then R (76.0) = 76.0
           and then Close (76.0, 76.0, 76.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (76.0, Times (T2, T2)))
           and then In_Range (Times (Times (76.0, Times (T2, T2)), T3))
           and then In_Range (Plus (P, Times (Times (76.0, Times (T2, T2)), T3)))
           and then
             Close
               (X_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3,
                Plus (P, Times (Times (76.0, Times (T2, T2)), T3)),
                M_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3,
                Steps_14,
                C12_Dist_L_R_12_A7)
           and then M_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3 <= C12_Dist_L_R_12_B6);
      pragma Assert (C12_Dist_L_R_12_B6 <= B_C12_Dist_L_R_12);
      pragma Assert (C12_Dist_L_R_12_A7 <= A_C12_Dist_L_R_12);
      Lemma_Weaken
        (X_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3,
         Plus (P, Times (Times (76.0, Times (T2, T2)), T3)),
         M_C12_Dist_L_R_11 (A1, A2, A3, A4) + 76.0 * (A2 * A2) * A3,
         Steps_14,
         C12_Dist_L_R_12_A7,
         Steps_14,
         A_C12_Dist_L_R_12);
      pragma Assert (In_Range (Plus (P, Times (Times (76.0, Times (T2, T2)), T3))));
      pragma Assert (M_C12_Dist_L_R_12 (A1, A2, A3, A4) <= B_C12_Dist_L_R_12);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_12 (A1, A2, A3, A4),
              Plus (P, Times (Times (76.0, Times (T2, T2)), T3)),
              M_C12_Dist_L_R_12 (A1, A2, A3, A4),
              Steps_14,
              A_C12_Dist_L_R_12));
   end Lemma_C12_Dist_L_R_12;

   procedure Lemma_C12_Dist_L_R_13 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_13);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_13);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_13_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_13_B2 : constant := 48.0 * C12_Dist_L_R_13_B1;
      C12_Dist_L_R_13_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_13_B1 + Eta * 48.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_13_B4 : constant := C12_Dist_L_R_13_B2 * Time_Limit;
      C12_Dist_L_R_13_A5 : constant :=
        2.0 * (C12_Dist_L_R_13_A3 * Time_Limit + 0.0 * C12_Dist_L_R_13_B2 + C12_Dist_L_R_13_A3 * 0.0) + Eta;
      C12_Dist_L_R_13_B6 : constant := B_C12_Dist_L_R_12 + C12_Dist_L_R_13_B4;
      C12_Dist_L_R_13_A7 : constant := 2.0 * (A_C12_Dist_L_R_12 + C12_Dist_L_R_13_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_14,
                   A_C12_Dist_L_R_12)
              and then M_C12_Dist_L_R_12 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_12)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_12 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_12 (A1, A2, A3, A4),
         B_C12_Dist_L_R_12,
         Steps_14,
         A_C12_Dist_L_R_12);
      pragma Assert (R (48.0) = 48.0);
      Lemma_Exact (48.0, 48.0);
      Lemma_Product
        (X1 => A2,
         X2 => A2,
         F1 => T2,
         F2 => T2,
         M1 => A2,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T2, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_12 (A1, A2, A3, A4), P, M_C12_Dist_L_R_12 (A1, A2, A3, A4), Steps_14, A_C12_Dist_L_R_12)
           and then M_C12_Dist_L_R_12 (A1, A2, A3, A4) <= B_C12_Dist_L_R_12
           and then R (48.0) = 48.0
           and then Close (48.0, 48.0, 48.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then Close (A2 * A2, Times (T2, T2), A2 * A2, Steps_1, Eta)
           and then A2 * A2 <= C12_Dist_L_R_13_B1);
      Lemma_Product
        (X1 => 48.0,
         X2 => (A2 * A2),
         F1 => 48.0,
         F2 => Times (T2, T2),
         M1 => 48.0,
         M2 => (A2 * A2),
         B1 => 48.0,
         B2 => C12_Dist_L_R_13_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_13_A3);
      pragma Assert (In_Range (Times (48.0, Times (T2, T2))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_12 (A1, A2, A3, A4), P, M_C12_Dist_L_R_12 (A1, A2, A3, A4), Steps_14, A_C12_Dist_L_R_12)
           and then M_C12_Dist_L_R_12 (A1, A2, A3, A4) <= B_C12_Dist_L_R_12
           and then R (48.0) = 48.0
           and then Close (48.0, 48.0, 48.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (48.0, Times (T2, T2)))
           and then
             Close (48.0 * (A2 * A2), Times (48.0, Times (T2, T2)), 48.0 * (A2 * A2), Steps_2, C12_Dist_L_R_13_A3)
           and then 48.0 * (A2 * A2) <= C12_Dist_L_R_13_B2);
      Lemma_Product
        (X1 => 48.0 * (A2 * A2),
         X2 => A4,
         F1 => Times (48.0, Times (T2, T2)),
         F2 => T4,
         M1 => 48.0 * (A2 * A2),
         M2 => A4,
         B1 => C12_Dist_L_R_13_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_13_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_13_A5);
      pragma Assert (In_Range (Times (Times (48.0, Times (T2, T2)), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_12 (A1, A2, A3, A4), P, M_C12_Dist_L_R_12 (A1, A2, A3, A4), Steps_14, A_C12_Dist_L_R_12)
           and then M_C12_Dist_L_R_12 (A1, A2, A3, A4) <= B_C12_Dist_L_R_12
           and then R (48.0) = 48.0
           and then Close (48.0, 48.0, 48.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (48.0, Times (T2, T2)))
           and then In_Range (Times (Times (48.0, Times (T2, T2)), T4))
           and then
             Close
               (48.0 * (A2 * A2) * A4,
                Times (Times (48.0, Times (T2, T2)), T4),
                48.0 * (A2 * A2) * A4,
                Steps_3,
                C12_Dist_L_R_13_A5)
           and then 48.0 * (A2 * A2) * A4 <= C12_Dist_L_R_13_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_12 (A1, A2, A3, A4),
         X2 => 48.0 * (A2 * A2) * A4,
         F1 => P,
         F2 => Times (Times (48.0, Times (T2, T2)), T4),
         M1 => M_C12_Dist_L_R_12 (A1, A2, A3, A4),
         M2 => 48.0 * (A2 * A2) * A4,
         B1 => B_C12_Dist_L_R_12,
         B2 => C12_Dist_L_R_13_B4,
         U1 => Steps_14,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_12,
         A2 => C12_Dist_L_R_13_A5,
         U  => Steps_15,
         A  => C12_Dist_L_R_13_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (48.0, Times (T2, T2)), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_12 (A1, A2, A3, A4), P, M_C12_Dist_L_R_12 (A1, A2, A3, A4), Steps_14, A_C12_Dist_L_R_12)
           and then M_C12_Dist_L_R_12 (A1, A2, A3, A4) <= B_C12_Dist_L_R_12
           and then R (48.0) = 48.0
           and then Close (48.0, 48.0, 48.0, 0.0, 0.0)
           and then In_Range (Times (T2, T2))
           and then In_Range (Times (48.0, Times (T2, T2)))
           and then In_Range (Times (Times (48.0, Times (T2, T2)), T4))
           and then In_Range (Plus (P, Times (Times (48.0, Times (T2, T2)), T4)))
           and then
             Close
               (X_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4,
                Plus (P, Times (Times (48.0, Times (T2, T2)), T4)),
                M_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4,
                Steps_15,
                C12_Dist_L_R_13_A7)
           and then M_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4 <= C12_Dist_L_R_13_B6);
      pragma Assert (C12_Dist_L_R_13_B6 <= B_C12_Dist_L_R_13);
      pragma Assert (C12_Dist_L_R_13_A7 <= A_C12_Dist_L_R_13);
      Lemma_Weaken
        (X_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4,
         Plus (P, Times (Times (48.0, Times (T2, T2)), T4)),
         M_C12_Dist_L_R_12 (A1, A2, A3, A4) + 48.0 * (A2 * A2) * A4,
         Steps_15,
         C12_Dist_L_R_13_A7,
         Steps_15,
         A_C12_Dist_L_R_13);
      pragma Assert (In_Range (Plus (P, Times (Times (48.0, Times (T2, T2)), T4))));
      pragma Assert (M_C12_Dist_L_R_13 (A1, A2, A3, A4) <= B_C12_Dist_L_R_13);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_13 (A1, A2, A3, A4),
              Plus (P, Times (Times (48.0, Times (T2, T2)), T4)),
              M_C12_Dist_L_R_13 (A1, A2, A3, A4),
              Steps_15,
              A_C12_Dist_L_R_13));
   end Lemma_C12_Dist_L_R_13;

   procedure Lemma_C12_Dist_L_R_14 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_14);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_14);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_14_B1 : constant := 30.0 * Time_Limit;
      C12_Dist_L_R_14_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_14_B3 : constant := C12_Dist_L_R_14_B1 * C12_Dist_L_R_14_B2;
      C12_Dist_L_R_14_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_14_B2 + Eta * C12_Dist_L_R_14_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_14_B5 : constant := B_C12_Dist_L_R_13 + C12_Dist_L_R_14_B3;
      C12_Dist_L_R_14_A6 : constant := 2.0 * (A_C12_Dist_L_R_13 + C12_Dist_L_R_14_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_15,
                   A_C12_Dist_L_R_13)
              and then M_C12_Dist_L_R_13 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_13)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_13 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_13 (A1, A2, A3, A4),
         B_C12_Dist_L_R_13,
         Steps_15,
         A_C12_Dist_L_R_13);
      pragma Assert (R (30.0) = 30.0);
      Lemma_Exact (30.0, 30.0);
      Lemma_Product
        (X1 => 30.0,
         X2 => A2,
         F1 => 30.0,
         F2 => T2,
         M1 => 30.0,
         M2 => A2,
         B1 => 30.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (30.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_13 (A1, A2, A3, A4), P, M_C12_Dist_L_R_13 (A1, A2, A3, A4), Steps_15, A_C12_Dist_L_R_13)
           and then M_C12_Dist_L_R_13 (A1, A2, A3, A4) <= B_C12_Dist_L_R_13
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (30.0, T2))
           and then Close (30.0 * A2, Times (30.0, T2), 30.0 * A2, Steps_1, Eta)
           and then 30.0 * A2 <= C12_Dist_L_R_14_B1);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_13 (A1, A2, A3, A4), P, M_C12_Dist_L_R_13 (A1, A2, A3, A4), Steps_15, A_C12_Dist_L_R_13)
           and then M_C12_Dist_L_R_13 (A1, A2, A3, A4) <= B_C12_Dist_L_R_13
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (30.0, T2))
           and then In_Range (Times (T3, T3))
           and then Close (30.0 * A2, Times (30.0, T2), 30.0 * A2, Steps_1, Eta)
           and then 30.0 * A2 <= C12_Dist_L_R_14_B1
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C12_Dist_L_R_14_B2);
      Lemma_Product
        (X1 => 30.0 * A2,
         X2 => (A3 * A3),
         F1 => Times (30.0, T2),
         F2 => Times (T3, T3),
         M1 => 30.0 * A2,
         M2 => (A3 * A3),
         B1 => C12_Dist_L_R_14_B1,
         B2 => C12_Dist_L_R_14_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_14_A4);
      pragma Assert (In_Range (Times (Times (30.0, T2), Times (T3, T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_13 (A1, A2, A3, A4), P, M_C12_Dist_L_R_13 (A1, A2, A3, A4), Steps_15, A_C12_Dist_L_R_13)
           and then M_C12_Dist_L_R_13 (A1, A2, A3, A4) <= B_C12_Dist_L_R_13
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (30.0, T2))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (30.0, T2), Times (T3, T3)))
           and then
             Close
               (30.0 * A2 * (A3 * A3),
                Times (Times (30.0, T2), Times (T3, T3)),
                30.0 * A2 * (A3 * A3),
                Steps_3,
                C12_Dist_L_R_14_A4)
           and then 30.0 * A2 * (A3 * A3) <= C12_Dist_L_R_14_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_13 (A1, A2, A3, A4),
         X2 => 30.0 * A2 * (A3 * A3),
         F1 => P,
         F2 => Times (Times (30.0, T2), Times (T3, T3)),
         M1 => M_C12_Dist_L_R_13 (A1, A2, A3, A4),
         M2 => 30.0 * A2 * (A3 * A3),
         B1 => B_C12_Dist_L_R_13,
         B2 => C12_Dist_L_R_14_B3,
         U1 => Steps_15,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_13,
         A2 => C12_Dist_L_R_14_A4,
         U  => Steps_16,
         A  => C12_Dist_L_R_14_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (30.0, T2), Times (T3, T3)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_13 (A1, A2, A3, A4), P, M_C12_Dist_L_R_13 (A1, A2, A3, A4), Steps_15, A_C12_Dist_L_R_13)
           and then M_C12_Dist_L_R_13 (A1, A2, A3, A4) <= B_C12_Dist_L_R_13
           and then R (30.0) = 30.0
           and then Close (30.0, 30.0, 30.0, 0.0, 0.0)
           and then In_Range (Times (30.0, T2))
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (30.0, T2), Times (T3, T3)))
           and then In_Range (Plus (P, Times (Times (30.0, T2), Times (T3, T3))))
           and then
             Close
               (X_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3),
                Plus (P, Times (Times (30.0, T2), Times (T3, T3))),
                M_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3),
                Steps_16,
                C12_Dist_L_R_14_A6)
           and then M_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3) <= C12_Dist_L_R_14_B5);
      pragma Assert (C12_Dist_L_R_14_B5 <= B_C12_Dist_L_R_14);
      pragma Assert (C12_Dist_L_R_14_A6 <= A_C12_Dist_L_R_14);
      Lemma_Weaken
        (X_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3),
         Plus (P, Times (Times (30.0, T2), Times (T3, T3))),
         M_C12_Dist_L_R_13 (A1, A2, A3, A4) + 30.0 * A2 * (A3 * A3),
         Steps_16,
         C12_Dist_L_R_14_A6,
         Steps_16,
         A_C12_Dist_L_R_14);
      pragma Assert (In_Range (Plus (P, Times (Times (30.0, T2), Times (T3, T3)))));
      pragma Assert (M_C12_Dist_L_R_14 (A1, A2, A3, A4) <= B_C12_Dist_L_R_14);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_14 (A1, A2, A3, A4),
              Plus (P, Times (Times (30.0, T2), Times (T3, T3))),
              M_C12_Dist_L_R_14 (A1, A2, A3, A4),
              Steps_16,
              A_C12_Dist_L_R_14));
   end Lemma_C12_Dist_L_R_14;

   procedure Lemma_C12_Dist_L_R_15 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_15);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_15);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_15_B1 : constant := 60.0 * Time_Limit;
      C12_Dist_L_R_15_B2 : constant := C12_Dist_L_R_15_B1 * Time_Limit;
      C12_Dist_L_R_15_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_15_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_15_B4 : constant := C12_Dist_L_R_15_B2 * Time_Limit;
      C12_Dist_L_R_15_A5 : constant :=
        2.0 * (C12_Dist_L_R_15_A3 * Time_Limit + 0.0 * C12_Dist_L_R_15_B2 + C12_Dist_L_R_15_A3 * 0.0) + Eta;
      C12_Dist_L_R_15_B6 : constant := B_C12_Dist_L_R_14 + C12_Dist_L_R_15_B4;
      C12_Dist_L_R_15_A7 : constant := 2.0 * (A_C12_Dist_L_R_14 + C12_Dist_L_R_15_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_16,
                   A_C12_Dist_L_R_14)
              and then M_C12_Dist_L_R_14 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_14)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_14 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_14 (A1, A2, A3, A4),
         B_C12_Dist_L_R_14,
         Steps_16,
         A_C12_Dist_L_R_14);
      pragma Assert (R (60.0) = 60.0);
      Lemma_Exact (60.0, 60.0);
      Lemma_Product
        (X1 => 60.0,
         X2 => A2,
         F1 => 60.0,
         F2 => T2,
         M1 => 60.0,
         M2 => A2,
         B1 => 60.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (60.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_14 (A1, A2, A3, A4), P, M_C12_Dist_L_R_14 (A1, A2, A3, A4), Steps_16, A_C12_Dist_L_R_14)
           and then M_C12_Dist_L_R_14 (A1, A2, A3, A4) <= B_C12_Dist_L_R_14
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T2))
           and then Close (60.0 * A2, Times (60.0, T2), 60.0 * A2, Steps_1, Eta)
           and then 60.0 * A2 <= C12_Dist_L_R_15_B1);
      Lemma_Product
        (X1 => 60.0 * A2,
         X2 => A3,
         F1 => Times (60.0, T2),
         F2 => T3,
         M1 => 60.0 * A2,
         M2 => A3,
         B1 => C12_Dist_L_R_15_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_15_A3);
      pragma Assert (In_Range (Times (Times (60.0, T2), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_14 (A1, A2, A3, A4), P, M_C12_Dist_L_R_14 (A1, A2, A3, A4), Steps_16, A_C12_Dist_L_R_14)
           and then M_C12_Dist_L_R_14 (A1, A2, A3, A4) <= B_C12_Dist_L_R_14
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T2))
           and then In_Range (Times (Times (60.0, T2), T3))
           and then Close (60.0 * A2 * A3, Times (Times (60.0, T2), T3), 60.0 * A2 * A3, Steps_2, C12_Dist_L_R_15_A3)
           and then 60.0 * A2 * A3 <= C12_Dist_L_R_15_B2);
      Lemma_Product
        (X1 => 60.0 * A2 * A3,
         X2 => A4,
         F1 => Times (Times (60.0, T2), T3),
         F2 => T4,
         M1 => 60.0 * A2 * A3,
         M2 => A4,
         B1 => C12_Dist_L_R_15_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_15_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_15_A5);
      pragma Assert (In_Range (Times (Times (Times (60.0, T2), T3), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_14 (A1, A2, A3, A4), P, M_C12_Dist_L_R_14 (A1, A2, A3, A4), Steps_16, A_C12_Dist_L_R_14)
           and then M_C12_Dist_L_R_14 (A1, A2, A3, A4) <= B_C12_Dist_L_R_14
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T2))
           and then In_Range (Times (Times (60.0, T2), T3))
           and then In_Range (Times (Times (Times (60.0, T2), T3), T4))
           and then
             Close
               (60.0 * A2 * A3 * A4,
                Times (Times (Times (60.0, T2), T3), T4),
                60.0 * A2 * A3 * A4,
                Steps_3,
                C12_Dist_L_R_15_A5)
           and then 60.0 * A2 * A3 * A4 <= C12_Dist_L_R_15_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_14 (A1, A2, A3, A4),
         X2 => 60.0 * A2 * A3 * A4,
         F1 => P,
         F2 => Times (Times (Times (60.0, T2), T3), T4),
         M1 => M_C12_Dist_L_R_14 (A1, A2, A3, A4),
         M2 => 60.0 * A2 * A3 * A4,
         B1 => B_C12_Dist_L_R_14,
         B2 => C12_Dist_L_R_15_B4,
         U1 => Steps_16,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_14,
         A2 => C12_Dist_L_R_15_A5,
         U  => Steps_17,
         A  => C12_Dist_L_R_15_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (60.0, T2), T3), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_14 (A1, A2, A3, A4), P, M_C12_Dist_L_R_14 (A1, A2, A3, A4), Steps_16, A_C12_Dist_L_R_14)
           and then M_C12_Dist_L_R_14 (A1, A2, A3, A4) <= B_C12_Dist_L_R_14
           and then R (60.0) = 60.0
           and then Close (60.0, 60.0, 60.0, 0.0, 0.0)
           and then In_Range (Times (60.0, T2))
           and then In_Range (Times (Times (60.0, T2), T3))
           and then In_Range (Times (Times (Times (60.0, T2), T3), T4))
           and then In_Range (Plus (P, Times (Times (Times (60.0, T2), T3), T4)))
           and then
             Close
               (X_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4,
                Plus (P, Times (Times (Times (60.0, T2), T3), T4)),
                M_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4,
                Steps_17,
                C12_Dist_L_R_15_A7)
           and then M_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4 <= C12_Dist_L_R_15_B6);
      pragma Assert (C12_Dist_L_R_15_B6 <= B_C12_Dist_L_R_15);
      pragma Assert (C12_Dist_L_R_15_A7 <= A_C12_Dist_L_R_15);
      Lemma_Weaken
        (X_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4,
         Plus (P, Times (Times (Times (60.0, T2), T3), T4)),
         M_C12_Dist_L_R_14 (A1, A2, A3, A4) + 60.0 * A2 * A3 * A4,
         Steps_17,
         C12_Dist_L_R_15_A7,
         Steps_17,
         A_C12_Dist_L_R_15);
      pragma Assert (In_Range (Plus (P, Times (Times (Times (60.0, T2), T3), T4))));
      pragma Assert (M_C12_Dist_L_R_15 (A1, A2, A3, A4) <= B_C12_Dist_L_R_15);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_15 (A1, A2, A3, A4),
              Plus (P, Times (Times (Times (60.0, T2), T3), T4)),
              M_C12_Dist_L_R_15 (A1, A2, A3, A4),
              Steps_17,
              A_C12_Dist_L_R_15));
   end Lemma_C12_Dist_L_R_15;

   procedure Lemma_C12_Dist_L_R_16 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_16);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_16);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_16_B1 : constant := 12.0 * Time_Limit;
      C12_Dist_L_R_16_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_16_B3 : constant := C12_Dist_L_R_16_B1 * C12_Dist_L_R_16_B2;
      C12_Dist_L_R_16_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_16_B2 + Eta * C12_Dist_L_R_16_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_16_B5 : constant := B_C12_Dist_L_R_15 + C12_Dist_L_R_16_B3;
      C12_Dist_L_R_16_A6 : constant := 2.0 * (A_C12_Dist_L_R_15 + C12_Dist_L_R_16_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_17,
                   A_C12_Dist_L_R_15)
              and then M_C12_Dist_L_R_15 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_15)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_15 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_15 (A1, A2, A3, A4),
         B_C12_Dist_L_R_15,
         Steps_17,
         A_C12_Dist_L_R_15);
      pragma Assert (R (12.0) = 12.0);
      Lemma_Exact (12.0, 12.0);
      Lemma_Product
        (X1 => 12.0,
         X2 => A2,
         F1 => 12.0,
         F2 => T2,
         M1 => 12.0,
         M2 => A2,
         B1 => 12.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (12.0, T2)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_15 (A1, A2, A3, A4), P, M_C12_Dist_L_R_15 (A1, A2, A3, A4), Steps_17, A_C12_Dist_L_R_15)
           and then M_C12_Dist_L_R_15 (A1, A2, A3, A4) <= B_C12_Dist_L_R_15
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then Close (12.0 * A2, Times (12.0, T2), 12.0 * A2, Steps_1, Eta)
           and then 12.0 * A2 <= C12_Dist_L_R_16_B1);
      Lemma_Product
        (X1 => A4,
         X2 => A4,
         F1 => T4,
         F2 => T4,
         M1 => A4,
         M2 => A4,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T4, T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_15 (A1, A2, A3, A4), P, M_C12_Dist_L_R_15 (A1, A2, A3, A4), Steps_17, A_C12_Dist_L_R_15)
           and then M_C12_Dist_L_R_15 (A1, A2, A3, A4) <= B_C12_Dist_L_R_15
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (T4, T4))
           and then Close (12.0 * A2, Times (12.0, T2), 12.0 * A2, Steps_1, Eta)
           and then 12.0 * A2 <= C12_Dist_L_R_16_B1
           and then Close (A4 * A4, Times (T4, T4), A4 * A4, Steps_1, Eta)
           and then A4 * A4 <= C12_Dist_L_R_16_B2);
      Lemma_Product
        (X1 => 12.0 * A2,
         X2 => (A4 * A4),
         F1 => Times (12.0, T2),
         F2 => Times (T4, T4),
         M1 => 12.0 * A2,
         M2 => (A4 * A4),
         B1 => C12_Dist_L_R_16_B1,
         B2 => C12_Dist_L_R_16_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_16_A4);
      pragma Assert (In_Range (Times (Times (12.0, T2), Times (T4, T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_15 (A1, A2, A3, A4), P, M_C12_Dist_L_R_15 (A1, A2, A3, A4), Steps_17, A_C12_Dist_L_R_15)
           and then M_C12_Dist_L_R_15 (A1, A2, A3, A4) <= B_C12_Dist_L_R_15
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (12.0, T2), Times (T4, T4)))
           and then
             Close
               (12.0 * A2 * (A4 * A4),
                Times (Times (12.0, T2), Times (T4, T4)),
                12.0 * A2 * (A4 * A4),
                Steps_3,
                C12_Dist_L_R_16_A4)
           and then 12.0 * A2 * (A4 * A4) <= C12_Dist_L_R_16_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_15 (A1, A2, A3, A4),
         X2 => 12.0 * A2 * (A4 * A4),
         F1 => P,
         F2 => Times (Times (12.0, T2), Times (T4, T4)),
         M1 => M_C12_Dist_L_R_15 (A1, A2, A3, A4),
         M2 => 12.0 * A2 * (A4 * A4),
         B1 => B_C12_Dist_L_R_15,
         B2 => C12_Dist_L_R_16_B3,
         U1 => Steps_17,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_15,
         A2 => C12_Dist_L_R_16_A4,
         U  => Steps_18,
         A  => C12_Dist_L_R_16_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T2), Times (T4, T4)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_15 (A1, A2, A3, A4), P, M_C12_Dist_L_R_15 (A1, A2, A3, A4), Steps_17, A_C12_Dist_L_R_15)
           and then M_C12_Dist_L_R_15 (A1, A2, A3, A4) <= B_C12_Dist_L_R_15
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T2))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (12.0, T2), Times (T4, T4)))
           and then In_Range (Plus (P, Times (Times (12.0, T2), Times (T4, T4))))
           and then
             Close
               (X_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4),
                Plus (P, Times (Times (12.0, T2), Times (T4, T4))),
                M_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4),
                Steps_18,
                C12_Dist_L_R_16_A6)
           and then M_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4) <= C12_Dist_L_R_16_B5);
      pragma Assert (C12_Dist_L_R_16_B5 <= B_C12_Dist_L_R_16);
      pragma Assert (C12_Dist_L_R_16_A6 <= A_C12_Dist_L_R_16);
      Lemma_Weaken
        (X_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4),
         Plus (P, Times (Times (12.0, T2), Times (T4, T4))),
         M_C12_Dist_L_R_15 (A1, A2, A3, A4) + 12.0 * A2 * (A4 * A4),
         Steps_18,
         C12_Dist_L_R_16_A6,
         Steps_18,
         A_C12_Dist_L_R_16);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T2), Times (T4, T4)))));
      pragma Assert (M_C12_Dist_L_R_16 (A1, A2, A3, A4) <= B_C12_Dist_L_R_16);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_16 (A1, A2, A3, A4),
              Plus (P, Times (Times (12.0, T2), Times (T4, T4))),
              M_C12_Dist_L_R_16 (A1, A2, A3, A4),
              Steps_18,
              A_C12_Dist_L_R_16));
   end Lemma_C12_Dist_L_R_16;

   procedure Lemma_C12_Dist_L_R_17 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_17);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_17);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_17_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_17_B2 : constant := C12_Dist_L_R_17_B1 * Time_Limit;
      C12_Dist_L_R_17_A3 : constant := 2.0 * (Eta * Time_Limit + 0.0 * C12_Dist_L_R_17_B1 + Eta * 0.0) + Eta;
      C12_Dist_L_R_17_B4 : constant := 4.0 * C12_Dist_L_R_17_B2;
      C12_Dist_L_R_17_A5 : constant :=
        2.0 * (0.0 * C12_Dist_L_R_17_B2 + C12_Dist_L_R_17_A3 * 4.0 + 0.0 * C12_Dist_L_R_17_A3) + Eta;
      C12_Dist_L_R_17_B6 : constant := B_C12_Dist_L_R_16 + C12_Dist_L_R_17_B4;
      C12_Dist_L_R_17_A7 : constant := 2.0 * (A_C12_Dist_L_R_16 + C12_Dist_L_R_17_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_18,
                   A_C12_Dist_L_R_16)
              and then M_C12_Dist_L_R_16 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_16)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_16 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_16 (A1, A2, A3, A4),
         B_C12_Dist_L_R_16,
         Steps_18,
         A_C12_Dist_L_R_16);
      pragma Assert (R (4.0) = 4.0);
      Lemma_Exact (4.0, 4.0);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_16 (A1, A2, A3, A4), P, M_C12_Dist_L_R_16 (A1, A2, A3, A4), Steps_18, A_C12_Dist_L_R_16)
           and then M_C12_Dist_L_R_16 (A1, A2, A3, A4) <= B_C12_Dist_L_R_16
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C12_Dist_L_R_17_B1);
      Lemma_Product
        (X1 => A3 * A3,
         X2 => A3,
         F1 => Times (T3, T3),
         F2 => T3,
         M1 => A3 * A3,
         M2 => A3,
         B1 => C12_Dist_L_R_17_B1,
         B2 => Time_Limit,
         U1 => Steps_1,
         U2 => 0.0,
         A1 => Eta,
         A2 => 0.0,
         U  => Steps_2,
         A  => C12_Dist_L_R_17_A3);
      pragma Assert (In_Range (Times (Times (T3, T3), T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_16 (A1, A2, A3, A4), P, M_C12_Dist_L_R_16 (A1, A2, A3, A4), Steps_18, A_C12_Dist_L_R_16)
           and then M_C12_Dist_L_R_16 (A1, A2, A3, A4) <= B_C12_Dist_L_R_16
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (T3, T3), T3))
           and then Close (A3 * A3 * A3, Times (Times (T3, T3), T3), A3 * A3 * A3, Steps_2, C12_Dist_L_R_17_A3)
           and then A3 * A3 * A3 <= C12_Dist_L_R_17_B2);
      Lemma_Product
        (X1 => 4.0,
         X2 => (A3 * A3 * A3),
         F1 => 4.0,
         F2 => Times (Times (T3, T3), T3),
         M1 => 4.0,
         M2 => (A3 * A3 * A3),
         B1 => 4.0,
         B2 => C12_Dist_L_R_17_B2,
         U1 => 0.0,
         U2 => Steps_2,
         A1 => 0.0,
         A2 => C12_Dist_L_R_17_A3,
         U  => Steps_3,
         A  => C12_Dist_L_R_17_A5);
      pragma Assert (In_Range (Times (4.0, Times (Times (T3, T3), T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_16 (A1, A2, A3, A4), P, M_C12_Dist_L_R_16 (A1, A2, A3, A4), Steps_18, A_C12_Dist_L_R_16)
           and then M_C12_Dist_L_R_16 (A1, A2, A3, A4) <= B_C12_Dist_L_R_16
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (T3, T3), T3))
           and then In_Range (Times (4.0, Times (Times (T3, T3), T3)))
           and then
             Close
               (4.0 * (A3 * A3 * A3),
                Times (4.0, Times (Times (T3, T3), T3)),
                4.0 * (A3 * A3 * A3),
                Steps_3,
                C12_Dist_L_R_17_A5)
           and then 4.0 * (A3 * A3 * A3) <= C12_Dist_L_R_17_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_16 (A1, A2, A3, A4),
         X2 => 4.0 * (A3 * A3 * A3),
         F1 => P,
         F2 => Times (4.0, Times (Times (T3, T3), T3)),
         M1 => M_C12_Dist_L_R_16 (A1, A2, A3, A4),
         M2 => 4.0 * (A3 * A3 * A3),
         B1 => B_C12_Dist_L_R_16,
         B2 => C12_Dist_L_R_17_B4,
         U1 => Steps_18,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_16,
         A2 => C12_Dist_L_R_17_A5,
         U  => Steps_19,
         A  => C12_Dist_L_R_17_A7);
      pragma Assert (In_Range (Plus (P, Times (4.0, Times (Times (T3, T3), T3)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_16 (A1, A2, A3, A4), P, M_C12_Dist_L_R_16 (A1, A2, A3, A4), Steps_18, A_C12_Dist_L_R_16)
           and then M_C12_Dist_L_R_16 (A1, A2, A3, A4) <= B_C12_Dist_L_R_16
           and then R (4.0) = 4.0
           and then Close (4.0, 4.0, 4.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (Times (T3, T3), T3))
           and then In_Range (Times (4.0, Times (Times (T3, T3), T3)))
           and then In_Range (Plus (P, Times (4.0, Times (Times (T3, T3), T3))))
           and then
             Close
               (X_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3),
                Plus (P, Times (4.0, Times (Times (T3, T3), T3))),
                M_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3),
                Steps_19,
                C12_Dist_L_R_17_A7)
           and then M_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3) <= C12_Dist_L_R_17_B6);
      pragma Assert (C12_Dist_L_R_17_B6 <= B_C12_Dist_L_R_17);
      pragma Assert (C12_Dist_L_R_17_A7 <= A_C12_Dist_L_R_17);
      Lemma_Weaken
        (X_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3),
         Plus (P, Times (4.0, Times (Times (T3, T3), T3))),
         M_C12_Dist_L_R_16 (A1, A2, A3, A4) + 4.0 * (A3 * A3 * A3),
         Steps_19,
         C12_Dist_L_R_17_A7,
         Steps_19,
         A_C12_Dist_L_R_17);
      pragma Assert (In_Range (Plus (P, Times (4.0, Times (Times (T3, T3), T3)))));
      pragma Assert (M_C12_Dist_L_R_17 (A1, A2, A3, A4) <= B_C12_Dist_L_R_17);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_17 (A1, A2, A3, A4),
              Plus (P, Times (4.0, Times (Times (T3, T3), T3))),
              M_C12_Dist_L_R_17 (A1, A2, A3, A4),
              Steps_19,
              A_C12_Dist_L_R_17));
   end Lemma_C12_Dist_L_R_17;

   procedure Lemma_C12_Dist_L_R_18 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_18);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_18);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_18_B1 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_18_B2 : constant := 12.0 * C12_Dist_L_R_18_B1;
      C12_Dist_L_R_18_A3 : constant := 2.0 * (0.0 * C12_Dist_L_R_18_B1 + Eta * 12.0 + 0.0 * Eta) + Eta;
      C12_Dist_L_R_18_B4 : constant := C12_Dist_L_R_18_B2 * Time_Limit;
      C12_Dist_L_R_18_A5 : constant :=
        2.0 * (C12_Dist_L_R_18_A3 * Time_Limit + 0.0 * C12_Dist_L_R_18_B2 + C12_Dist_L_R_18_A3 * 0.0) + Eta;
      C12_Dist_L_R_18_B6 : constant := B_C12_Dist_L_R_17 + C12_Dist_L_R_18_B4;
      C12_Dist_L_R_18_A7 : constant := 2.0 * (A_C12_Dist_L_R_17 + C12_Dist_L_R_18_A5) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_19,
                   A_C12_Dist_L_R_17)
              and then M_C12_Dist_L_R_17 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_17)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_17 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_17 (A1, A2, A3, A4),
         B_C12_Dist_L_R_17,
         Steps_19,
         A_C12_Dist_L_R_17);
      pragma Assert (R (12.0) = 12.0);
      Lemma_Exact (12.0, 12.0);
      Lemma_Product
        (X1 => A3,
         X2 => A3,
         F1 => T3,
         F2 => T3,
         M1 => A3,
         M2 => A3,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T3, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_17 (A1, A2, A3, A4), P, M_C12_Dist_L_R_17 (A1, A2, A3, A4), Steps_19, A_C12_Dist_L_R_17)
           and then M_C12_Dist_L_R_17 (A1, A2, A3, A4) <= B_C12_Dist_L_R_17
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then Close (A3 * A3, Times (T3, T3), A3 * A3, Steps_1, Eta)
           and then A3 * A3 <= C12_Dist_L_R_18_B1);
      Lemma_Product
        (X1 => 12.0,
         X2 => (A3 * A3),
         F1 => 12.0,
         F2 => Times (T3, T3),
         M1 => 12.0,
         M2 => (A3 * A3),
         B1 => 12.0,
         B2 => C12_Dist_L_R_18_B1,
         U1 => 0.0,
         U2 => Steps_1,
         A1 => 0.0,
         A2 => Eta,
         U  => Steps_2,
         A  => C12_Dist_L_R_18_A3);
      pragma Assert (In_Range (Times (12.0, Times (T3, T3))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_17 (A1, A2, A3, A4), P, M_C12_Dist_L_R_17 (A1, A2, A3, A4), Steps_19, A_C12_Dist_L_R_17)
           and then M_C12_Dist_L_R_17 (A1, A2, A3, A4) <= B_C12_Dist_L_R_17
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (12.0, Times (T3, T3)))
           and then
             Close (12.0 * (A3 * A3), Times (12.0, Times (T3, T3)), 12.0 * (A3 * A3), Steps_2, C12_Dist_L_R_18_A3)
           and then 12.0 * (A3 * A3) <= C12_Dist_L_R_18_B2);
      Lemma_Product
        (X1 => 12.0 * (A3 * A3),
         X2 => A4,
         F1 => Times (12.0, Times (T3, T3)),
         F2 => T4,
         M1 => 12.0 * (A3 * A3),
         M2 => A4,
         B1 => C12_Dist_L_R_18_B2,
         B2 => Time_Limit,
         U1 => Steps_2,
         U2 => 0.0,
         A1 => C12_Dist_L_R_18_A3,
         A2 => 0.0,
         U  => Steps_3,
         A  => C12_Dist_L_R_18_A5);
      pragma Assert (In_Range (Times (Times (12.0, Times (T3, T3)), T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_17 (A1, A2, A3, A4), P, M_C12_Dist_L_R_17 (A1, A2, A3, A4), Steps_19, A_C12_Dist_L_R_17)
           and then M_C12_Dist_L_R_17 (A1, A2, A3, A4) <= B_C12_Dist_L_R_17
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (12.0, Times (T3, T3)))
           and then In_Range (Times (Times (12.0, Times (T3, T3)), T4))
           and then
             Close
               (12.0 * (A3 * A3) * A4,
                Times (Times (12.0, Times (T3, T3)), T4),
                12.0 * (A3 * A3) * A4,
                Steps_3,
                C12_Dist_L_R_18_A5)
           and then 12.0 * (A3 * A3) * A4 <= C12_Dist_L_R_18_B4);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_17 (A1, A2, A3, A4),
         X2 => 12.0 * (A3 * A3) * A4,
         F1 => P,
         F2 => Times (Times (12.0, Times (T3, T3)), T4),
         M1 => M_C12_Dist_L_R_17 (A1, A2, A3, A4),
         M2 => 12.0 * (A3 * A3) * A4,
         B1 => B_C12_Dist_L_R_17,
         B2 => C12_Dist_L_R_18_B4,
         U1 => Steps_19,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_17,
         A2 => C12_Dist_L_R_18_A5,
         U  => Steps_20,
         A  => C12_Dist_L_R_18_A7);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, Times (T3, T3)), T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_17 (A1, A2, A3, A4), P, M_C12_Dist_L_R_17 (A1, A2, A3, A4), Steps_19, A_C12_Dist_L_R_17)
           and then M_C12_Dist_L_R_17 (A1, A2, A3, A4) <= B_C12_Dist_L_R_17
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (T3, T3))
           and then In_Range (Times (12.0, Times (T3, T3)))
           and then In_Range (Times (Times (12.0, Times (T3, T3)), T4))
           and then In_Range (Plus (P, Times (Times (12.0, Times (T3, T3)), T4)))
           and then
             Close
               (X_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4,
                Plus (P, Times (Times (12.0, Times (T3, T3)), T4)),
                M_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4,
                Steps_20,
                C12_Dist_L_R_18_A7)
           and then M_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4 <= C12_Dist_L_R_18_B6);
      pragma Assert (C12_Dist_L_R_18_B6 <= B_C12_Dist_L_R_18);
      pragma Assert (C12_Dist_L_R_18_A7 <= A_C12_Dist_L_R_18);
      Lemma_Weaken
        (X_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4,
         Plus (P, Times (Times (12.0, Times (T3, T3)), T4)),
         M_C12_Dist_L_R_17 (A1, A2, A3, A4) + 12.0 * (A3 * A3) * A4,
         Steps_20,
         C12_Dist_L_R_18_A7,
         Steps_20,
         A_C12_Dist_L_R_18);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, Times (T3, T3)), T4))));
      pragma Assert (M_C12_Dist_L_R_18 (A1, A2, A3, A4) <= B_C12_Dist_L_R_18);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_18 (A1, A2, A3, A4),
              Plus (P, Times (Times (12.0, Times (T3, T3)), T4)),
              M_C12_Dist_L_R_18 (A1, A2, A3, A4),
              Steps_20,
              A_C12_Dist_L_R_18));
   end Lemma_C12_Dist_L_R_18;

   procedure Lemma_C12_Dist_L_R_19 (P, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_19);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_19);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_L_R_19_B1 : constant := 12.0 * Time_Limit;
      C12_Dist_L_R_19_B2 : constant := Time_Limit * Time_Limit;
      C12_Dist_L_R_19_B3 : constant := C12_Dist_L_R_19_B1 * C12_Dist_L_R_19_B2;
      C12_Dist_L_R_19_A4 : constant := 2.0 * (Eta * C12_Dist_L_R_19_B2 + Eta * C12_Dist_L_R_19_B1 + Eta * Eta) + Eta;
      C12_Dist_L_R_19_B5 : constant := B_C12_Dist_L_R_18 + C12_Dist_L_R_19_B3;
      C12_Dist_L_R_19_A6 : constant := 2.0 * (A_C12_Dist_L_R_18 + C12_Dist_L_R_19_A4) + Eta;
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_20,
                   A_C12_Dist_L_R_18)
              and then M_C12_Dist_L_R_18 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_18)
      then
         return;
      end if;
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_18 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_18 (A1, A2, A3, A4),
         B_C12_Dist_L_R_18,
         Steps_20,
         A_C12_Dist_L_R_18);
      pragma Assert (R (12.0) = 12.0);
      Lemma_Exact (12.0, 12.0);
      Lemma_Product
        (X1 => 12.0,
         X2 => A3,
         F1 => 12.0,
         F2 => T3,
         M1 => 12.0,
         M2 => A3,
         B1 => 12.0,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (12.0, T3)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_18 (A1, A2, A3, A4), P, M_C12_Dist_L_R_18 (A1, A2, A3, A4), Steps_20, A_C12_Dist_L_R_18)
           and then M_C12_Dist_L_R_18 (A1, A2, A3, A4) <= B_C12_Dist_L_R_18
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then Close (12.0 * A3, Times (12.0, T3), 12.0 * A3, Steps_1, Eta)
           and then 12.0 * A3 <= C12_Dist_L_R_19_B1);
      Lemma_Product
        (X1 => A4,
         X2 => A4,
         F1 => T4,
         F2 => T4,
         M1 => A4,
         M2 => A4,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (T4, T4)));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_18 (A1, A2, A3, A4), P, M_C12_Dist_L_R_18 (A1, A2, A3, A4), Steps_20, A_C12_Dist_L_R_18)
           and then M_C12_Dist_L_R_18 (A1, A2, A3, A4) <= B_C12_Dist_L_R_18
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then In_Range (Times (T4, T4))
           and then Close (12.0 * A3, Times (12.0, T3), 12.0 * A3, Steps_1, Eta)
           and then 12.0 * A3 <= C12_Dist_L_R_19_B1
           and then Close (A4 * A4, Times (T4, T4), A4 * A4, Steps_1, Eta)
           and then A4 * A4 <= C12_Dist_L_R_19_B2);
      Lemma_Product
        (X1 => 12.0 * A3,
         X2 => (A4 * A4),
         F1 => Times (12.0, T3),
         F2 => Times (T4, T4),
         M1 => 12.0 * A3,
         M2 => (A4 * A4),
         B1 => C12_Dist_L_R_19_B1,
         B2 => C12_Dist_L_R_19_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => Eta,
         U  => Steps_3,
         A  => C12_Dist_L_R_19_A4);
      pragma Assert (In_Range (Times (Times (12.0, T3), Times (T4, T4))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_18 (A1, A2, A3, A4), P, M_C12_Dist_L_R_18 (A1, A2, A3, A4), Steps_20, A_C12_Dist_L_R_18)
           and then M_C12_Dist_L_R_18 (A1, A2, A3, A4) <= B_C12_Dist_L_R_18
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (12.0, T3), Times (T4, T4)))
           and then
             Close
               (12.0 * A3 * (A4 * A4),
                Times (Times (12.0, T3), Times (T4, T4)),
                12.0 * A3 * (A4 * A4),
                Steps_3,
                C12_Dist_L_R_19_A4)
           and then 12.0 * A3 * (A4 * A4) <= C12_Dist_L_R_19_B3);
      Lemma_Sum
        (X1 => X_C12_Dist_L_R_18 (A1, A2, A3, A4),
         X2 => 12.0 * A3 * (A4 * A4),
         F1 => P,
         F2 => Times (Times (12.0, T3), Times (T4, T4)),
         M1 => M_C12_Dist_L_R_18 (A1, A2, A3, A4),
         M2 => 12.0 * A3 * (A4 * A4),
         B1 => B_C12_Dist_L_R_18,
         B2 => C12_Dist_L_R_19_B3,
         U1 => Steps_20,
         U2 => Steps_3,
         A1 => A_C12_Dist_L_R_18,
         A2 => C12_Dist_L_R_19_A4,
         U  => Steps_21,
         A  => C12_Dist_L_R_19_A6);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T3), Times (T4, T4)))));
      pragma
        Assert_And_Cut
          (In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_18 (A1, A2, A3, A4), P, M_C12_Dist_L_R_18 (A1, A2, A3, A4), Steps_20, A_C12_Dist_L_R_18)
           and then M_C12_Dist_L_R_18 (A1, A2, A3, A4) <= B_C12_Dist_L_R_18
           and then R (12.0) = 12.0
           and then Close (12.0, 12.0, 12.0, 0.0, 0.0)
           and then In_Range (Times (12.0, T3))
           and then In_Range (Times (T4, T4))
           and then In_Range (Times (Times (12.0, T3), Times (T4, T4)))
           and then In_Range (Plus (P, Times (Times (12.0, T3), Times (T4, T4))))
           and then
             Close
               (X_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4),
                Plus (P, Times (Times (12.0, T3), Times (T4, T4))),
                M_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4),
                Steps_21,
                C12_Dist_L_R_19_A6)
           and then M_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4) <= C12_Dist_L_R_19_B5);
      pragma Assert (C12_Dist_L_R_19_B5 <= B_C12_Dist_L_R_19);
      pragma Assert (C12_Dist_L_R_19_A6 <= A_C12_Dist_L_R_19);
      Lemma_Weaken
        (X_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4),
         Plus (P, Times (Times (12.0, T3), Times (T4, T4))),
         M_C12_Dist_L_R_18 (A1, A2, A3, A4) + 12.0 * A3 * (A4 * A4),
         Steps_21,
         C12_Dist_L_R_19_A6,
         Steps_21,
         A_C12_Dist_L_R_19);
      pragma Assert (In_Range (Plus (P, Times (Times (12.0, T3), Times (T4, T4)))));
      pragma Assert (M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19);
      pragma
        Assert
          (Close
             (X_C12_Dist_L_R_19 (A1, A2, A3, A4),
              Plus (P, Times (Times (12.0, T3), Times (T4, T4))),
              M_C12_Dist_L_R_19 (A1, A2, A3, A4),
              Steps_21,
              A_C12_Dist_L_R_19));
   end Lemma_C12_Dist_L_R_19;

   procedure Lemma_C12_Dist (P, Cm, T1, T2, T3, T4 : Dimensioned_Float) is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist);
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);

      C12_Dist_B1 : constant := Crackle_Limit * Time_Limit;
      C12_Dist_B2 : constant := Time_Limit + Time_Limit;
      C12_Dist_A3 : constant := 2.0 * (0.0 + 0.0) + Eta;
      C12_Dist_B4 : constant := C12_Dist_B1 * C12_Dist_B2;
      C12_Dist_A5 : constant := 2.0 * (Eta * C12_Dist_B2 + C12_Dist_A3 * C12_Dist_B1 + Eta * C12_Dist_A3) + Eta;
      C12_Dist_B6 : constant := C12_Dist_B4 * B_C12_Dist_L_R_19;
      C12_Dist_A7 : constant :=
        2.0
        * (C12_Dist_A5 * B_C12_Dist_L_R_19 + A_C12_Dist_L_R_19 * C12_Dist_B4 + C12_Dist_A5 * A_C12_Dist_L_R_19)
        + Eta;
      C12_Dist_B8 : constant := C12_Dist_B6 / 24.0;
      C12_Dist_A9 : constant := C12_Dist_A7 + Eta;
   begin
      if not (abs Cm <= Crackle_Max
              and then Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then
                Close
                  (X_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
                   P,
                   M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)),
                   Steps_21,
                   A_C12_Dist_L_R_19)
              and then M_C12_Dist_L_R_19 (R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist_L_R_19)
      then
         return;
      end if;
      Lemma_Crackle (Cm);
      Lemma_Phase_Time (T1);
      Lemma_Phase_Time (T2);
      Lemma_Phase_Time (T3);
      Lemma_Phase_Time (T4);
      Lemma_In_Range
        (X_C12_Dist_L_R_19 (A1, A2, A3, A4),
         P,
         M_C12_Dist_L_R_19 (A1, A2, A3, A4),
         B_C12_Dist_L_R_19,
         Steps_21,
         A_C12_Dist_L_R_19);
      Lemma_Product
        (X1 => C,
         X2 => A1,
         F1 => Cm,
         F2 => T1,
         M1 => MC,
         M2 => A1,
         B1 => Crackle_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => Eta);
      pragma Assert (In_Range (Times (Cm, T1)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_19 (A1, A2, A3, A4), P, M_C12_Dist_L_R_19 (A1, A2, A3, A4), Steps_21, A_C12_Dist_L_R_19)
           and then M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19
           and then In_Range (Times (Cm, T1))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Dist_B1);
      Lemma_Sum
        (X1 => A1,
         X2 => A2,
         F1 => T1,
         F2 => T2,
         M1 => A1,
         M2 => A2,
         B1 => Time_Limit,
         B2 => Time_Limit,
         U1 => 0.0,
         U2 => 0.0,
         A1 => 0.0,
         A2 => 0.0,
         U  => Steps_1,
         A  => C12_Dist_A3);
      pragma Assert (In_Range (Plus (T1, T2)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_19 (A1, A2, A3, A4), P, M_C12_Dist_L_R_19 (A1, A2, A3, A4), Steps_21, A_C12_Dist_L_R_19)
           and then M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then Close (C * A1, Times (Cm, T1), MC * A1, Steps_1, Eta)
           and then MC * A1 <= C12_Dist_B1
           and then Close (A1 + A2, Plus (T1, T2), A1 + A2, Steps_1, C12_Dist_A3)
           and then A1 + A2 <= C12_Dist_B2);
      Lemma_Product
        (X1 => C * A1,
         X2 => (A1 + A2),
         F1 => Times (Cm, T1),
         F2 => Plus (T1, T2),
         M1 => MC * A1,
         M2 => (A1 + A2),
         B1 => C12_Dist_B1,
         B2 => C12_Dist_B2,
         U1 => Steps_1,
         U2 => Steps_1,
         A1 => Eta,
         A2 => C12_Dist_A3,
         U  => Steps_3,
         A  => C12_Dist_A5);
      pragma Assert (In_Range (Times (Times (Cm, T1), Plus (T1, T2))));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_19 (A1, A2, A3, A4), P, M_C12_Dist_L_R_19 (A1, A2, A3, A4), Steps_21, A_C12_Dist_L_R_19)
           and then M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then
             Close
               (C * A1 * (A1 + A2), Times (Times (Cm, T1), Plus (T1, T2)), MC * A1 * (A1 + A2), Steps_3, C12_Dist_A5)
           and then MC * A1 * (A1 + A2) <= C12_Dist_B4);
      Lemma_Product
        (X1 => C * A1 * (A1 + A2),
         X2 => X_C12_Dist_L_R_19 (A1, A2, A3, A4),
         F1 => Times (Times (Cm, T1), Plus (T1, T2)),
         F2 => P,
         M1 => MC * A1 * (A1 + A2),
         M2 => M_C12_Dist_L_R_19 (A1, A2, A3, A4),
         B1 => C12_Dist_B4,
         B2 => B_C12_Dist_L_R_19,
         U1 => Steps_3,
         U2 => Steps_21,
         A1 => C12_Dist_A5,
         A2 => A_C12_Dist_L_R_19,
         U  => Steps_25,
         A  => C12_Dist_A7);
      pragma Assert (In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_19 (A1, A2, A3, A4), P, M_C12_Dist_L_R_19 (A1, A2, A3, A4), Steps_21, A_C12_Dist_L_R_19)
           and then M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Dist_L_R_19 (A1, A2, A3, A4),
                Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
                MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4),
                Steps_25,
                C12_Dist_A7)
           and then MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= C12_Dist_B6);
      Lemma_Over_24
        (C * A1 * (A1 + A2) * X_C12_Dist_L_R_19 (A1, A2, A3, A4),
         Times (Times (Times (Cm, T1), Plus (T1, T2)), P),
         MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4),
         C12_Dist_B6,
         Steps_25,
         C12_Dist_A7,
         Steps_26,
         C12_Dist_A9);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0)));
      pragma
        Assert_And_Cut
          (In_Range (Cm)
           and then MC <= Crackle_Limit
           and then Close (C, Cm, MC, 0.0, 0.0)
           and then In_Range (T1)
           and then A1 >= 0.0
           and then A1 <= Time_Limit
           and then Close (A1, T1, A1, 0.0, 0.0)
           and then In_Range (T2)
           and then A2 >= 0.0
           and then A2 <= Time_Limit
           and then Close (A2, T2, A2, 0.0, 0.0)
           and then In_Range (T3)
           and then A3 >= 0.0
           and then A3 <= Time_Limit
           and then Close (A3, T3, A3, 0.0, 0.0)
           and then In_Range (T4)
           and then A4 >= 0.0
           and then A4 <= Time_Limit
           and then Close (A4, T4, A4, 0.0, 0.0)
           and then In_Range (P)
           and then
             Close
               (X_C12_Dist_L_R_19 (A1, A2, A3, A4), P, M_C12_Dist_L_R_19 (A1, A2, A3, A4), Steps_21, A_C12_Dist_L_R_19)
           and then M_C12_Dist_L_R_19 (A1, A2, A3, A4) <= B_C12_Dist_L_R_19
           and then In_Range (Times (Cm, T1))
           and then In_Range (Plus (T1, T2))
           and then In_Range (Times (Times (Cm, T1), Plus (T1, T2)))
           and then In_Range (Times (Times (Times (Cm, T1), Plus (T1, T2)), P))
           and then In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0))
           and then
             Close
               (C * A1 * (A1 + A2) * X_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0,
                Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0),
                MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0,
                Steps_26,
                C12_Dist_A9)
           and then MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0 <= C12_Dist_B8);
      pragma Assert (C12_Dist_B8 <= B_C12_Dist);
      pragma Assert (C12_Dist_A9 <= A_C12_Dist);
      Lemma_Weaken
        (C * A1 * (A1 + A2) * X_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0,
         Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0),
         MC * A1 * (A1 + A2) * M_C12_Dist_L_R_19 (A1, A2, A3, A4) / 24.0,
         Steps_26,
         C12_Dist_A9,
         Steps_26,
         A_C12_Dist);
      pragma Assert (In_Range (Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0)));
      pragma Assert (M_C12_Dist (MC, A1, A2, A3, A4) <= B_C12_Dist);
      pragma
        Assert
          (Close
             (X_C12_Dist (C, A1, A2, A3, A4),
              Over (Times (Times (Times (Cm, T1), Plus (T1, T2)), P), 24.0),
              M_C12_Dist (MC, A1, A2, A3, A4),
              Steps_26,
              A_C12_Dist));
   end Lemma_C12_Dist;

   procedure Lemma_C4_Jerk_Identity (C, A1, A2, A3, A4 : Real) with Post => X_C4_Jerk (C, A1, A2) = C * A1 * (A1 + A2)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Jerk);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Jerk_Identity;

   procedure Lemma_C4_Jerk_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C4_Jerk (MC, A1, A2) = MC * A1 * (A1 + A2)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Jerk);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Jerk_Magnitude_Identity;

   procedure Lemma_C4_Jerk_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 4).Jerk = X_C4_Jerk (C, A1, A2)
       and then Checkpoint_Magnitude (Exact, 4).Jerk = M_C4_Jerk (abs C, A1, A2)
   is
   begin
      Lemma_C4_Jerk_Identity (C, A1, A2, A3, A4);
      Lemma_C4_Jerk_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma Assert (First_Half_Jerk (Exact, 4) = C * A1 * (A1 + A2));
      pragma Assert (First_Half_Jerk (Magnitudes (Exact), 4) = abs C * A1 * (A1 + A2));
   end Lemma_C4_Jerk_Model;

   procedure Lemma_C4_Accel_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C4_Accel (C, A1, A2) = C * A1 * (A1 + A2) * (2.0 * A1 + A2) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Accel);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Accel_Identity;

   procedure Lemma_C4_Accel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C4_Accel (MC, A1, A2) = MC * A1 * (A1 + A2) * (2.0 * A1 + A2) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Accel);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Accel_Magnitude_Identity;

   procedure Lemma_C4_Accel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 4).Accel = X_C4_Accel (C, A1, A2)
       and then Checkpoint_Magnitude (Exact, 4).Accel = M_C4_Accel (abs C, A1, A2)
   is
   begin
      Lemma_C4_Accel_Identity (C, A1, A2, A3, A4);
      Lemma_C4_Accel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma Assert (First_Half_Accel (Exact, 4) = C * A1 * (A1 + A2) * (2.0 * A1 + A2) / 2.0);
      pragma Assert (First_Half_Accel (Magnitudes (Exact), 4) = abs C * A1 * (A1 + A2) * (2.0 * A1 + A2) / 2.0);
   end Lemma_C4_Accel_Model;

   procedure Lemma_C4_Vel_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C4_Vel (C, A1, A2) = C * A1 * (A1 + A2) * (7.0 * A1 * A1 + 7.0 * A1 * A2 + 2.0 * A2 * A2) / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Vel);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Vel_Identity;

   procedure Lemma_C4_Vel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C4_Vel (MC, A1, A2) = MC * A1 * (A1 + A2) * (7.0 * A1 * A1 + 7.0 * A1 * A2 + 2.0 * A2 * A2) / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Vel);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Vel_Magnitude_Identity;

   procedure Lemma_C4_Vel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 4).Vel = X_C4_Vel (C, A1, A2)
       and then Checkpoint_Magnitude (Exact, 4).Vel = M_C4_Vel (abs C, A1, A2)
   is
   begin
      Lemma_C4_Vel_Identity (C, A1, A2, A3, A4);
      Lemma_C4_Vel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_4_Vel (Exact) = C * A1 * (A1 + A2) * (7.0 * A1 * A1 + 7.0 * A1 * A2 + 2.0 * A2 * A2) / 12.0);
      pragma
        Assert
          (Checkpoint_4_Vel (Magnitudes (Exact))
           = abs C * A1 * (A1 + A2) * (7.0 * A1 * A1 + 7.0 * A1 * A2 + 2.0 * A2 * A2) / 12.0);
   end Lemma_C4_Vel_Model;

   procedure Lemma_C4_Dist_Identity (C, A1, A2, A3, A4 : Real)
   with
     Post =>
       X_C4_Dist (C, A1, A2) = C * A1 * (A1 + A2) * (2.0 * A1 + A2) * (3.0 * A1 * A1 + 3.0 * A1 * A2 + A2 * A2) / 24.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C4_Dist);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Dist_Identity;

   procedure Lemma_C4_Dist_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with
     Post =>
       M_C4_Dist (MC, A1, A2)
       = MC * A1 * (A1 + A2) * (2.0 * A1 + A2) * (3.0 * A1 * A1 + 3.0 * A1 * A2 + A2 * A2) / 24.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C4_Dist);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C4_Dist_Magnitude_Identity;

   procedure Lemma_C4_Dist_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 4).Dist = X_C4_Dist (C, A1, A2)
       and then Checkpoint_Magnitude (Exact, 4).Dist = M_C4_Dist (abs C, A1, A2)
   is
   begin
      Lemma_C4_Dist_Identity (C, A1, A2, A3, A4);
      Lemma_C4_Dist_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_4_Dist (Exact)
           = C * A1 * (A1 + A2) * (2.0 * A1 + A2) * (3.0 * A1 * A1 + 3.0 * A1 * A2 + A2 * A2) / 24.0);
      pragma
        Assert
          (Checkpoint_4_Dist (Magnitudes (Exact))
           = abs C * A1 * (A1 + A2) * (2.0 * A1 + A2) * (3.0 * A1 * A1 + 3.0 * A1 * A2 + A2 * A2) / 24.0);
   end Lemma_C4_Dist_Model;

   procedure Lemma_C8_Accel_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C8_Accel (C, A1, A2, A3) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Accel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Accel_Identity;

   procedure Lemma_C8_Accel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C8_Accel (MC, A1, A2, A3) = MC * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Accel_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Accel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Accel_Magnitude_Identity;

   procedure Lemma_C8_Accel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 8).Accel = X_C8_Accel (C, A1, A2, A3)
       and then Checkpoint_Magnitude (Exact, 8).Accel = M_C8_Accel (abs C, A1, A2, A3)
   is
   begin
      Lemma_C8_Accel_Identity (C, A1, A2, A3, A4);
      Lemma_C8_Accel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma Assert (First_Half_Accel (Exact, 8) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3));
      pragma Assert (First_Half_Accel (Magnitudes (Exact), 8) = abs C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3));
   end Lemma_C8_Accel_Model;

   procedure Lemma_C8_Vel_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C8_Vel (C, A1, A2, A3) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Vel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Vel_Identity;

   procedure Lemma_C8_Vel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with
     Post => M_C8_Vel (MC, A1, A2, A3) = MC * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Vel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Vel_Magnitude_Identity;

   procedure Lemma_C8_Vel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 8).Vel = X_C8_Vel (C, A1, A2, A3)
       and then Checkpoint_Magnitude (Exact, 8).Vel = M_C8_Vel (abs C, A1, A2, A3)
   is
   begin
      Lemma_C8_Vel_Identity (C, A1, A2, A3, A4);
      Lemma_C8_Vel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_8_Vel (Exact) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0);
      pragma
        Assert
          (Checkpoint_8_Vel (Magnitudes (Exact))
           = abs C * A1 * (A1 + A2) * (2.0 * A1 + A2 + A3) * (4.0 * A1 + 2.0 * A2 + A3) / 2.0);
   end Lemma_C8_Vel_Model;

   procedure Lemma_C8_Dist_Identity (C, A1, A2, A3, A4 : Real)
   with
     Post =>
       X_C8_Dist (C, A1, A2, A3)
       = C
         * A1
         * (A1 + A2)
         * (2.0 * A1 + A2 + A3)
         * (27.0 * A1 * A1 + 27.0 * A1 * A2 + 14.0 * A1 * A3 + 7.0 * A2 * A2 + 7.0 * A2 * A3 + 2.0 * A3 * A3)
         / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C8_Dist);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Dist_Identity;

   procedure Lemma_C8_Dist_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with
     Post =>
       M_C8_Dist (MC, A1, A2, A3)
       = MC
         * A1
         * (A1 + A2)
         * (2.0 * A1 + A2 + A3)
         * (27.0 * A1 * A1 + 27.0 * A1 * A2 + 14.0 * A1 * A3 + 7.0 * A2 * A2 + 7.0 * A2 * A3 + 2.0 * A3 * A3)
         / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_L_L);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C8_Dist);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C8_Dist_Magnitude_Identity;

   procedure Lemma_C8_Dist_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 8).Dist = X_C8_Dist (C, A1, A2, A3)
       and then Checkpoint_Magnitude (Exact, 8).Dist = M_C8_Dist (abs C, A1, A2, A3)
   is
   begin
      Lemma_C8_Dist_Identity (C, A1, A2, A3, A4);
      Lemma_C8_Dist_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_8_Dist (Exact)
           = C
             * A1
             * (A1 + A2)
             * (2.0 * A1 + A2 + A3)
             * (27.0 * A1 * A1 + 27.0 * A1 * A2 + 14.0 * A1 * A3 + 7.0 * A2 * A2 + 7.0 * A2 * A3 + 2.0 * A3 * A3)
             / 12.0);
      pragma
        Assert
          (Checkpoint_8_Dist (Magnitudes (Exact))
           = abs C
             * A1
             * (A1 + A2)
             * (2.0 * A1 + A2 + A3)
             * (27.0 * A1 * A1 + 27.0 * A1 * A2 + 14.0 * A1 * A3 + 7.0 * A2 * A2 + 7.0 * A2 * A3 + 2.0 * A3 * A3)
             / 12.0);
   end Lemma_C8_Dist_Model;

   procedure Lemma_C12_Jerk_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C12_Jerk (C, A1, A2) = 0.0 - C * A1 * (A1 + A2)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Jerk);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C12_Jerk_Identity;

   procedure Lemma_C12_Jerk_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C12_Jerk (MC, A1, A2) = MC * A1 * (A1 + A2)
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Jerk);
      pragma Unreferenced (A3, A4);
   begin
      null;
   end Lemma_C12_Jerk_Magnitude_Identity;

   procedure Lemma_C12_Jerk_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 12).Jerk = X_C12_Jerk (C, A1, A2)
       and then Checkpoint_Magnitude (Exact, 12).Jerk = M_C12_Jerk (abs C, A1, A2)
   is
   begin
      Lemma_C12_Jerk_Identity (C, A1, A2, A3, A4);
      Lemma_C12_Jerk_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma Assert (0.0 - First_Half_Jerk (Exact, 4) = 0.0 - C * A1 * (A1 + A2));
      pragma Assert (First_Half_Jerk (Magnitudes (Exact), 4) = abs C * A1 * (A1 + A2));
   end Lemma_C12_Jerk_Model;

   procedure Lemma_C12_Accel_Identity (C, A1, A2, A3, A4 : Real)
   with Post => X_C12_Accel (C, A1, A2, A3) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + 2.0 * A3) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Accel_L_R);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Accel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C12_Accel_Identity;

   procedure Lemma_C12_Accel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with Post => M_C12_Accel (MC, A1, A2, A3) = MC * A1 * (A1 + A2) * (2.0 * A1 + A2 + 2.0 * A3) / 2.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Accel_L_R);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Accel);
      pragma Unreferenced (A4);
   begin
      null;
   end Lemma_C12_Accel_Magnitude_Identity;

   procedure Lemma_C12_Accel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 12).Accel = X_C12_Accel (C, A1, A2, A3)
       and then Checkpoint_Magnitude (Exact, 12).Accel = M_C12_Accel (abs C, A1, A2, A3)
   is
   begin
      Lemma_C12_Accel_Identity (C, A1, A2, A3, A4);
      Lemma_C12_Accel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma Assert (Checkpoint_12_Accel (Exact) = C * A1 * (A1 + A2) * (2.0 * A1 + A2 + 2.0 * A3) / 2.0);
      pragma
        Assert (Checkpoint_12_Accel (Magnitudes (Exact)) = abs C * A1 * (A1 + A2) * (2.0 * A1 + A2 + 2.0 * A3) / 2.0);
   end Lemma_C12_Accel_Model;

   procedure Lemma_C12_Vel_Identity (C, A1, A2, A3, A4 : Real)
   with
     Post =>
       X_C12_Vel (C, A1, A2, A3, A4)
       = C
         * A1
         * (A1 + A2)
         * (89.0 * A1 * A1 + 89.0 * A1 * A2 + 60.0 * A1 * A3 + 24.0 * A1 * A4 + 22.0 * A2 * A2 + 30.0 * A2 * A3
            + 12.0 * A2 * A4
            + 6.0 * A3 * A3
            + 12.0 * A3 * A4)
         / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Vel);

   begin
      null;
   end Lemma_C12_Vel_Identity;

   procedure Lemma_C12_Vel_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with
     Post =>
       M_C12_Vel (MC, A1, A2, A3, A4)
       = MC
         * A1
         * (A1 + A2)
         * (89.0 * A1 * A1 + 89.0 * A1 * A2 + 60.0 * A1 * A3 + 24.0 * A1 * A4 + 22.0 * A2 * A2 + 30.0 * A2 * A3
            + 12.0 * A2 * A4
            + 6.0 * A3 * A3
            + 12.0 * A3 * A4)
         / 12.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Vel);

   begin
      null;
   end Lemma_C12_Vel_Magnitude_Identity;

   procedure Lemma_C12_Vel_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 12).Vel = X_C12_Vel (C, A1, A2, A3, A4)
       and then Checkpoint_Magnitude (Exact, 12).Vel = M_C12_Vel (abs C, A1, A2, A3, A4)
   is
   begin
      Lemma_C12_Vel_Identity (C, A1, A2, A3, A4);
      Lemma_C12_Vel_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_12_Vel (Exact)
           = C
             * A1
             * (A1 + A2)
             * (89.0 * A1 * A1 + 89.0 * A1 * A2 + 60.0 * A1 * A3 + 24.0 * A1 * A4 + 22.0 * A2 * A2 + 30.0 * A2 * A3
                + 12.0 * A2 * A4
                + 6.0 * A3 * A3
                + 12.0 * A3 * A4)
             / 12.0);
      pragma
        Assert
          (Checkpoint_12_Vel (Magnitudes (Exact))
           = abs C
             * A1
             * (A1 + A2)
             * (89.0 * A1 * A1 + 89.0 * A1 * A2 + 60.0 * A1 * A3 + 24.0 * A1 * A4 + 22.0 * A2 * A2 + 30.0 * A2 * A3
                + 12.0 * A2 * A4
                + 6.0 * A3 * A3
                + 12.0 * A3 * A4)
             / 12.0);
   end Lemma_C12_Vel_Model;

   procedure Lemma_C12_Dist_Identity (C, A1, A2, A3, A4 : Real)
   with
     Post =>
       X_C12_Dist (C, A1, A2, A3, A4)
       = C
         * A1
         * (A1 + A2)
         * (390.0 * A1 * A1 * A1 + 585.0 * A1 * A1 * A2 + 302.0 * A1 * A1 * A3 + 192.0 * A1 * A1 * A4
            + 293.0 * A1 * A2 * A2
            + 302.0 * A1 * A2 * A3
            + 192.0 * A1 * A2 * A4
            + 60.0 * A1 * A3 * A3
            + 120.0 * A1 * A3 * A4
            + 24.0 * A1 * A4 * A4
            + 49.0 * A2 * A2 * A2
            + 76.0 * A2 * A2 * A3
            + 48.0 * A2 * A2 * A4
            + 30.0 * A2 * A3 * A3
            + 60.0 * A2 * A3 * A4
            + 12.0 * A2 * A4 * A4
            + 4.0 * A3 * A3 * A3
            + 12.0 * A3 * A3 * A4
            + 12.0 * A3 * A4 * A4)
         / 24.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_6);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_7);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_8);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_9);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_10);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_11);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_12);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_13);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_14);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_15);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_16);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_17);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_18);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist_L_R_19);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", X_C12_Dist);

   begin
      null;
   end Lemma_C12_Dist_Identity;

   procedure Lemma_C12_Dist_Magnitude_Identity (MC, A1, A2, A3, A4 : Real)
   with
     Post =>
       M_C12_Dist (MC, A1, A2, A3, A4)
       = MC
         * A1
         * (A1 + A2)
         * (390.0 * A1 * A1 * A1 + 585.0 * A1 * A1 * A2 + 302.0 * A1 * A1 * A3 + 192.0 * A1 * A1 * A4
            + 293.0 * A1 * A2 * A2
            + 302.0 * A1 * A2 * A3
            + 192.0 * A1 * A2 * A4
            + 60.0 * A1 * A3 * A3
            + 120.0 * A1 * A3 * A4
            + 24.0 * A1 * A4 * A4
            + 49.0 * A2 * A2 * A2
            + 76.0 * A2 * A2 * A3
            + 48.0 * A2 * A2 * A4
            + 30.0 * A2 * A3 * A3
            + 60.0 * A2 * A3 * A4
            + 12.0 * A2 * A4 * A4
            + 4.0 * A3 * A3 * A3
            + 12.0 * A3 * A3 * A4
            + 12.0 * A3 * A4 * A4)
         / 24.0
   is
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_1);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_2);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_3);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_4);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_5);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_6);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_7);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_8);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_9);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_10);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_11);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_12);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_13);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_14);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_15);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_16);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_17);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_18);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist_L_R_19);
      pragma Annotate (GNATprove, Unhide_Info, "Expression_Function_Body", M_C12_Dist);

   begin
      null;
   end Lemma_C12_Dist_Magnitude_Identity;

   procedure Lemma_C12_Dist_Model (Exact : Ramp; C, A1, A2, A3, A4 : Real)
   with
     Pre  => Exact.C = C and then Exact.T1 = A1 and then Exact.T2 = A2 and then Exact.T3 = A3 and then Exact.T4 = A4,
     Post =>
       Checkpoint (Exact, 12).Dist = X_C12_Dist (C, A1, A2, A3, A4)
       and then Checkpoint_Magnitude (Exact, 12).Dist = M_C12_Dist (abs C, A1, A2, A3, A4)
   is
   begin
      Lemma_C12_Dist_Identity (C, A1, A2, A3, A4);
      Lemma_C12_Dist_Magnitude_Identity (abs C, A1, A2, A3, A4);
      pragma
        Assert
          (Checkpoint_12_Dist (Exact)
           = C
             * A1
             * (A1 + A2)
             * (390.0 * A1 * A1 * A1 + 585.0 * A1 * A1 * A2 + 302.0 * A1 * A1 * A3 + 192.0 * A1 * A1 * A4
                + 293.0 * A1 * A2 * A2
                + 302.0 * A1 * A2 * A3
                + 192.0 * A1 * A2 * A4
                + 60.0 * A1 * A3 * A3
                + 120.0 * A1 * A3 * A4
                + 24.0 * A1 * A4 * A4
                + 49.0 * A2 * A2 * A2
                + 76.0 * A2 * A2 * A3
                + 48.0 * A2 * A2 * A4
                + 30.0 * A2 * A3 * A3
                + 60.0 * A2 * A3 * A4
                + 12.0 * A2 * A4 * A4
                + 4.0 * A3 * A3 * A3
                + 12.0 * A3 * A3 * A4
                + 12.0 * A3 * A4 * A4)
             / 24.0);
      pragma
        Assert
          (Checkpoint_12_Dist (Magnitudes (Exact))
           = abs C
             * A1
             * (A1 + A2)
             * (390.0 * A1 * A1 * A1 + 585.0 * A1 * A1 * A2 + 302.0 * A1 * A1 * A3 + 192.0 * A1 * A1 * A4
                + 293.0 * A1 * A2 * A2
                + 302.0 * A1 * A2 * A3
                + 192.0 * A1 * A2 * A4
                + 60.0 * A1 * A3 * A3
                + 120.0 * A1 * A3 * A4
                + 24.0 * A1 * A4 * A4
                + 49.0 * A2 * A2 * A2
                + 76.0 * A2 * A2 * A3
                + 48.0 * A2 * A2 * A4
                + 30.0 * A2 * A3 * A3
                + 60.0 * A2 * A3 * A4
                + 12.0 * A2 * A4 * A4
                + 4.0 * A3 * A3 * A3
                + 12.0 * A3 * A3 * A4
                + 12.0 * A3 * A4 * A4)
             / 24.0);
   end Lemma_C12_Dist_Model;

   procedure Lemma_Checkpoint_4 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp) is
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then abs Cm <= Crackle_Max
              and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
              and then
                Close
                  (X_C4_Jerk (R (Cm), R (T1), R (T2)), Jr, M_C4_Jerk (abs R (Cm), R (T1), R (T2)), Steps_3, A_C4_Jerk)
              and then M_C4_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C4_Jerk
              and then
                Close
                  (X_C4_Accel (R (Cm), R (T1), R (T2)),
                   Acc,
                   M_C4_Accel (abs R (Cm), R (T1), R (T2)),
                   Steps_7,
                   A_C4_Accel)
              and then M_C4_Accel (abs R (Cm), R (T1), R (T2)) <= B_C4_Accel
              and then
                Close
                  (X_C4_Vel (R (Cm), R (T1), R (T2)), Vel, M_C4_Vel (abs R (Cm), R (T1), R (T2)), Steps_9, A_C4_Vel)
              and then M_C4_Vel (abs R (Cm), R (T1), R (T2)) <= B_C4_Vel
              and then
                Close
                  (X_C4_Dist (R (Cm), R (T1), R (T2)),
                   Dist,
                   M_C4_Dist (abs R (Cm), R (T1), R (T2)),
                   Steps_12,
                   A_C4_Dist)
              and then M_C4_Dist (abs R (Cm), R (T1), R (T2)) <= B_C4_Dist)
      then
         return;
      end if;
      pragma Assert (R (0.0) = 0.0);
      Lemma_C4_Jerk_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C4_Jerk <= Bound_Jerk);
      Lemma_Weaken
        (X_C4_Jerk (C, A1, A2), Jr, M_C4_Jerk (MC, A1, A2), Steps_3, A_C4_Jerk, Slack_Checkpoint, Residue_Jerk);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 4).Jerk,
              Jr,
              Checkpoint_Magnitude (Exact, 4).Jerk,
              Slack_Checkpoint,
              1.0 * Residue_Jerk)
           and then Checkpoint_Magnitude (Exact, 4).Jerk <= 1.0 * Bound_Jerk);
      Lemma_C4_Accel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C4_Accel <= Bound_Accel);
      Lemma_Weaken
        (X_C4_Accel (C, A1, A2), Acc, M_C4_Accel (MC, A1, A2), Steps_7, A_C4_Accel, Slack_Checkpoint, Residue_Accel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 4).Accel,
              Acc,
              Checkpoint_Magnitude (Exact, 4).Accel,
              Slack_Checkpoint,
              1.0 * Residue_Accel)
           and then Checkpoint_Magnitude (Exact, 4).Accel <= 1.0 * Bound_Accel);
      Lemma_C4_Vel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C4_Vel <= Bound_Vel);
      Lemma_Weaken
        (X_C4_Vel (C, A1, A2), Vel, M_C4_Vel (MC, A1, A2), Steps_9, A_C4_Vel, Slack_Checkpoint, Residue_Vel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 4).Vel, Vel, Checkpoint_Magnitude (Exact, 4).Vel, Slack_Checkpoint, 1.0 * Residue_Vel)
           and then Checkpoint_Magnitude (Exact, 4).Vel <= 1.0 * Bound_Vel);
      Lemma_C4_Dist_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C4_Dist <= Bound_Dist);
      Lemma_Weaken
        (X_C4_Dist (C, A1, A2), Dist, M_C4_Dist (MC, A1, A2), Steps_12, A_C4_Dist, Slack_Checkpoint, Residue_Dist);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 4).Dist,
              Dist,
              Checkpoint_Magnitude (Exact, 4).Dist,
              Slack_Checkpoint,
              1.0 * Residue_Dist)
           and then Checkpoint_Magnitude (Exact, 4).Dist <= 1.0 * Bound_Dist);
   end Lemma_Checkpoint_4;

   procedure Lemma_Checkpoint_8 (Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp) is
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then abs Cm <= Crackle_Max
              and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
              and then
                Close
                  (X_C8_Accel (R (Cm), R (T1), R (T2), R (T3)),
                   Acc,
                   M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
                   Steps_7,
                   A_C8_Accel)
              and then M_C8_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Accel
              and then
                Close
                  (X_C8_Vel (R (Cm), R (T1), R (T2), R (T3)),
                   Vel,
                   M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)),
                   Steps_12,
                   A_C8_Vel)
              and then M_C8_Vel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Vel
              and then
                Close
                  (X_C8_Dist (R (Cm), R (T1), R (T2), R (T3)),
                   Dist,
                   M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)),
                   Steps_16,
                   A_C8_Dist)
              and then M_C8_Dist (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C8_Dist)
      then
         return;
      end if;
      pragma Assert (R (0.0) = 0.0);
      Lemma_C8_Accel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C8_Accel <= Bound_Accel);
      Lemma_Weaken
        (X_C8_Accel (C, A1, A2, A3),
         Acc,
         M_C8_Accel (MC, A1, A2, A3),
         Steps_7,
         A_C8_Accel,
         Slack_Checkpoint,
         Residue_Accel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 8).Accel,
              Acc,
              Checkpoint_Magnitude (Exact, 8).Accel,
              Slack_Checkpoint,
              1.0 * Residue_Accel)
           and then Checkpoint_Magnitude (Exact, 8).Accel <= 1.0 * Bound_Accel);
      Lemma_C8_Vel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C8_Vel <= Bound_Vel);
      Lemma_Weaken
        (X_C8_Vel (C, A1, A2, A3), Vel, M_C8_Vel (MC, A1, A2, A3), Steps_12, A_C8_Vel, Slack_Checkpoint, Residue_Vel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 8).Vel, Vel, Checkpoint_Magnitude (Exact, 8).Vel, Slack_Checkpoint, 1.0 * Residue_Vel)
           and then Checkpoint_Magnitude (Exact, 8).Vel <= 1.0 * Bound_Vel);
      Lemma_C8_Dist_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C8_Dist <= Bound_Dist);
      Lemma_Weaken
        (X_C8_Dist (C, A1, A2, A3),
         Dist,
         M_C8_Dist (MC, A1, A2, A3),
         Steps_16,
         A_C8_Dist,
         Slack_Checkpoint,
         Residue_Dist);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 8).Dist,
              Dist,
              Checkpoint_Magnitude (Exact, 8).Dist,
              Slack_Checkpoint,
              1.0 * Residue_Dist)
           and then Checkpoint_Magnitude (Exact, 8).Dist <= 1.0 * Bound_Dist);
   end Lemma_Checkpoint_8;

   procedure Lemma_Checkpoint_12 (Jr, Acc, Vel, Dist, T1, T2, T3, T4, Cm : Dimensioned_Float; Exact : Ramp) is
      C  : constant Real := R (Cm);
      MC : constant Real := abs R (Cm);
      A1 : constant Real := R (T1);
      A2 : constant Real := R (T2);
      A3 : constant Real := R (T3);
      A4 : constant Real := R (T4);
   begin
      if not (Is_Phase_Time (T1)
              and then Is_Phase_Time (T2)
              and then Is_Phase_Time (T3)
              and then Is_Phase_Time (T4)
              and then abs Cm <= Crackle_Max
              and then Is_Ramp_Of (Exact, T1, T2, T3, T4, Cm)
              and then
                Close
                  (X_C12_Jerk (R (Cm), R (T1), R (T2)),
                   Jr,
                   M_C12_Jerk (abs R (Cm), R (T1), R (T2)),
                   Steps_3,
                   A_C12_Jerk)
              and then M_C12_Jerk (abs R (Cm), R (T1), R (T2)) <= B_C12_Jerk
              and then
                Close
                  (X_C12_Accel (R (Cm), R (T1), R (T2), R (T3)),
                   Acc,
                   M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)),
                   Steps_8,
                   A_C12_Accel)
              and then M_C12_Accel (abs R (Cm), R (T1), R (T2), R (T3)) <= B_C12_Accel
              and then
                Close
                  (X_C12_Vel (R (Cm), R (T1), R (T2), R (T3), R (T4)),
                   Vel,
                   M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
                   Steps_15,
                   A_C12_Vel)
              and then M_C12_Vel (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Vel
              and then
                Close
                  (X_C12_Dist (R (Cm), R (T1), R (T2), R (T3), R (T4)),
                   Dist,
                   M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)),
                   Steps_26,
                   A_C12_Dist)
              and then M_C12_Dist (abs R (Cm), R (T1), R (T2), R (T3), R (T4)) <= B_C12_Dist)
      then
         return;
      end if;
      pragma Assert (R (0.0) = 0.0);
      Lemma_C12_Jerk_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C12_Jerk <= Bound_Jerk);
      Lemma_Weaken
        (X_C12_Jerk (C, A1, A2), Jr, M_C12_Jerk (MC, A1, A2), Steps_3, A_C12_Jerk, Slack_Checkpoint, Residue_Jerk);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 12).Jerk,
              Jr,
              Checkpoint_Magnitude (Exact, 12).Jerk,
              Slack_Checkpoint,
              1.0 * Residue_Jerk)
           and then Checkpoint_Magnitude (Exact, 12).Jerk <= 1.0 * Bound_Jerk);
      Lemma_C12_Accel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C12_Accel <= Bound_Accel);
      Lemma_Weaken
        (X_C12_Accel (C, A1, A2, A3),
         Acc,
         M_C12_Accel (MC, A1, A2, A3),
         Steps_8,
         A_C12_Accel,
         Slack_Checkpoint,
         Residue_Accel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 12).Accel,
              Acc,
              Checkpoint_Magnitude (Exact, 12).Accel,
              Slack_Checkpoint,
              1.0 * Residue_Accel)
           and then Checkpoint_Magnitude (Exact, 12).Accel <= 1.0 * Bound_Accel);
      Lemma_C12_Vel_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C12_Vel <= Bound_Vel);
      Lemma_Weaken
        (X_C12_Vel (C, A1, A2, A3, A4),
         Vel,
         M_C12_Vel (MC, A1, A2, A3, A4),
         Steps_15,
         A_C12_Vel,
         Slack_Checkpoint,
         Residue_Vel);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 12).Vel,
              Vel,
              Checkpoint_Magnitude (Exact, 12).Vel,
              Slack_Checkpoint,
              1.0 * Residue_Vel)
           and then Checkpoint_Magnitude (Exact, 12).Vel <= 1.0 * Bound_Vel);
      Lemma_C12_Dist_Model (Exact, C, A1, A2, A3, A4);
      pragma Assert (B_C12_Dist <= Bound_Dist);
      Lemma_Weaken
        (X_C12_Dist (C, A1, A2, A3, A4),
         Dist,
         M_C12_Dist (MC, A1, A2, A3, A4),
         Steps_26,
         A_C12_Dist,
         Slack_Checkpoint,
         Residue_Dist);
      pragma
        Assert
          (Close
             (Checkpoint (Exact, 12).Dist,
              Dist,
              Checkpoint_Magnitude (Exact, 12).Dist,
              Slack_Checkpoint,
              1.0 * Residue_Dist)
           and then Checkpoint_Magnitude (Exact, 12).Dist <= 1.0 * Bound_Dist);
   end Lemma_Checkpoint_12;

end Prunt.Motion_Planner.Trajectory.Evaluation.Checkpoints;
