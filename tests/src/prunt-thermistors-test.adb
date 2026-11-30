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

with System.Assertions;
with Trendy_Test; use Trendy_Test;

package body Prunt.Thermistors.Test is

   pragma Extensions_Allowed (On);

   procedure Test_Thermistor (T : in out Trendy_Test.Operation'Class) is
      Minimum_Test_Temperature : constant Integer := (if Params.Kind = Callendar_Van_Dusen_Kind then -200 else -250);
   begin
      T.Register;
      if Params.Kind not in Steinhart_Hart_Kind | Callendar_Van_Dusen_Kind then
         raise Constraint_Error;
      end if;

      for I in Minimum_Test_Temperature .. 2000 loop
         Temp                  : constant Temperature := Dimensionless (I) * celsius;
         Calculated_Resistance : constant Resistance :=
           Temperature_To_Resistance
             ((Params
               with delta
                 Minimum_Temperature => Dimensionless (Minimum_Test_Temperature) * celsius,
                 Maximum_Temperature => 2000.0 * celsius),
              Temp);
         Expected_Resistance   : constant Resistance :=
           (if Params.Kind = Steinhart_Hart_Kind
            then Newton_Inverse_Solve_Steinhart_Hart (Params, Temp)
            else Solve_Callendar_Van_Dusen (Params, Temp));
         Difference            : constant Resistance := abs (Calculated_Resistance - Expected_Resistance);
         Tolerance             : constant Resistance := abs (Expected_Resistance * 1.0E-12);

         T.Assert
           (Difference < Tolerance,
            "Failed at "
            & Dimensionless'Image (Temp / celsius)
            & " degC. Expected "
            & Dimensionless'Image (Expected_Resistance / ohm)
            & " ohm, got"
            & Dimensionless'Image (Calculated_Resistance / ohm)
            & " ohm.");
      end loop;
   end Test_Thermistor;

   function Newton_Inverse_Solve_Steinhart_Hart (Params : Thermistor_Parameters; Temp : Temperature) return Resistance
   is
      Temp_K  : constant Dimensionless := Temp / celsius + 273.15;
      R_Guess : Dimensionless := 10.0;
   begin
      for I in 1 .. 100 loop
         Body_Val       : constant Dimensionless :=
           Params.SH_A
           + Params.SH_B * Dimensioned_Float_Math.Log (R_Guess)
           + Params.SH_C * Dimensioned_Float_Math.Log (R_Guess)**3
           - 1.0 / Temp_K;
         Derivative_Val : constant Dimensionless :=
           (Params.SH_B + 3.0 * Params.SH_C * Dimensioned_Float_Math.Log (R_Guess)**2) / R_Guess;

         R_Guess := Dimensionless'Max (1.0E-9, R_Guess - Body_Val / Derivative_Val);
      end loop;
      return Resistance (R_Guess * ohm);
   end Newton_Inverse_Solve_Steinhart_Hart;

   function Solve_Callendar_Van_Dusen (Params : Thermistor_Parameters; Temp : Temperature) return Resistance is
   begin
      return Params.CVD_R0 * (1.0 + Params.CVD_A * Temp / celsius + Params.CVD_B * (Temp / celsius)**2);
   end Solve_Callendar_Van_Dusen;

   procedure Test_ATC_Semitec_104GT_2 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 8.0965E-4,
         SH_B                => 2.1163E-4,
         SH_C                => 7.0742E-8,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_ATC_Semitec_104NT_4_R025H42G is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 7.9582E-4,
         SH_B                => 2.1360E-4,
         SH_C                => 6.4830E-8,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_EPCOS_100K_B57560G104F is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 7.2213E-4,
         SH_B                => 2.1676E-4,
         SH_C                => 8.9293E-8,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_Generic_3950 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 7.9347E-4,
         SH_B                => 2.0076E-4,
         SH_C                => 1.6328E-7,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_SliceEngineering_450 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 3.0553E-4,
         SH_B                => 2.1171E-4,
         SH_C                => 1.1962E-7,
         SH_Reference_Resistance => 500_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_TDK_NTCG104LH104JT1 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 9.7639E-4,
         SH_B                => 1.9688E-4,
         SH_C                => 7.2671E-8,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_Honeywell_100K_135_104LAG_J01 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 4.5695E-4,
         SH_B                => 2.5163E-4,
         SH_C                => 0.0,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_NTC_100K_MGB18_104F39050L32 is new
     Test_Thermistor
       ((Kind                => Steinhart_Hart_Kind,
         SH_A                => 5.4598E-4,
         SH_B                => 2.4390E-4,
         SH_C                => 0.0,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_PT_1000_PT_385 is new
     Test_Thermistor
       ((Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 3.9083E-3,
         CVD_B               => -5.775E-7,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_PT_1000_PT_392 is new
     Test_Thermistor
       ((Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 3.9827E-3,
         CVD_B               => -5.875E-7,
         Minimum_Temperature => <>,
         Maximum_Temperature => <>));

   procedure Test_Disabled (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      R : constant Resistance :=
        Temperature_To_Resistance
          ((Kind => Disabled_Kind, Minimum_Temperature => 0.0 * celsius, Maximum_Temperature => 100.0 * celsius),
           50.0 * celsius)
      with Unreferenced;

      T.Fail ("Should have raised Constraint_Error");
   exception
      when Constraint_Error | System.Assertions.Assert_Failure =>
         null;
   end Test_Disabled;

   procedure Test_Callendar_Van_Dusen_Custom_Validation (T : in out Trendy_Test.Operation'Class) is
      Increasing : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 4.0E-3,
         CVD_B               => -6.0E-7,
         Minimum_Temperature => -200.0 * celsius,
         Maximum_Temperature => 2_000.0 * celsius);

      Decreasing : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 4.0E-3,
         CVD_B               => -6.0E-7,
         Minimum_Temperature => 4_000.0 * celsius,
         Maximum_Temperature => 6_000.0 * celsius);

      Linear : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 1.0E-3,
         CVD_B               => 0.0,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 100.0 * celsius);

      Degenerate : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 0.0,
         CVD_B               => 0.0,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 100.0 * celsius);

      Non_Monotonic : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 4.0E-3,
         CVD_B               => -6.0E-7,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 5_000.0 * celsius);

      Out_Of_Range : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => Maximum_Supported_Resistance,
         CVD_A               => 1.0,
         CVD_B               => 0.0,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 1.0 * celsius);

      Negative_Resistance : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => -1.0,
         CVD_B               => 0.0,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 2.0 * celsius);

      At_Absolute_Zero : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 1.0E-3,
         CVD_B               => 0.0,
         Minimum_Temperature => Absolute_Zero,
         Maximum_Temperature => 0.0 * celsius);

      --  Every input is within its own bounds, but R0 * (1 + A * T + B * T ** 2) overflows at the maximum temperature.
      Overflowing : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 0.0,
         CVD_B               => 1.0E100,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 1.0E100 * celsius);

      Overflowing_Largest_R0 : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => Maximum_Supported_Resistance,
         CVD_A               => 0.0,
         CVD_B               => 1.0E100,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 1.0E100 * celsius);

      Overflowing_Negative : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => 1_000.0 * ohm,
         CVD_A               => 0.0,
         CVD_B               => -1.0E100,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 1.0E100 * celsius);

      --  Spans the whole supported resistance range: 1.0E-100 ohm at 0 °C and 1.0E98 ohm at 1.0E99 °C.
      Widest : constant Thermistor_Parameters :=
        (Kind                => Callendar_Van_Dusen_Kind,
         CVD_R0              => Minimum_Supported_Resistance,
         CVD_A               => 0.0,
         CVD_B               => 1.0,
         Minimum_Temperature => 0.0 * celsius,
         Maximum_Temperature => 1.0E99 * celsius);
   begin
      T.Register;

      T.Assert (Callendar_Van_Dusen_Model_Is_Valid (Increasing));
      T.Assert (Callendar_Van_Dusen_Model_Is_Valid (Decreasing));
      declare
         Expected : constant Resistance := Solve_Callendar_Van_Dusen (Decreasing, 5_000.0 * celsius);
      begin
         T.Assert (abs (Temperature_To_Resistance (Decreasing, 5_000.0 * celsius) - Expected) < Expected * 1.0E-12);
      end;
      T.Assert (Callendar_Van_Dusen_Model_Is_Valid (Linear));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Degenerate));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Non_Monotonic));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Out_Of_Range));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Negative_Resistance));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (At_Absolute_Zero));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Overflowing));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Overflowing_Largest_R0));
      T.Assert (not Callendar_Van_Dusen_Model_Is_Valid (Overflowing_Negative));
      T.Assert (Callendar_Van_Dusen_Model_Is_Valid (Widest));
      declare
         Expected : constant Resistance := 1.0E98 * ohm;
      begin
         T.Assert
           (abs (Temperature_To_Resistance (Widest, Widest.Maximum_Temperature) - Expected) < Expected * 1.0E-12);
      end;
   end Test_Callendar_Van_Dusen_Custom_Validation;

   procedure Test_Steinhart_Hart_Custom_Validation (T : in out Trendy_Test.Operation'Class) is
      Temp       : constant Temperature := 25.0 * celsius;
      Inv_T      : constant Dimensionless := 1.0 / ((Temp - Absolute_Zero) / celsius);
      Expected_X : constant Dimensionless := 10.0;

      Expected_Resistance  : constant Resistance := Dimensioned_Float_Math.Exp (Expected_X) * ohm;
      Reflected_Resistance : constant Resistance := Dimensioned_Float_Math.Exp (-Expected_X) * ohm;

      Small_B_And_C : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T - 1.0E-15 * Expected_X - 5.0E-13 * Expected_X**3,
         SH_B                    => 1.0E-15,
         SH_C                    => 5.0E-13,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 24.99 * celsius,
         Maximum_Temperature     => 25.01 * celsius);

      Zero_Reference : constant Thermistor_Parameters :=
        (Small_B_And_C with delta SH_Reference_Resistance => 0.0 * ohm);
      Huge_Reference : constant Thermistor_Parameters :=
        (Small_B_And_C with delta SH_Reference_Resistance => Maximum_Supported_Resistance * 10.0);

      Zero_B : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T - 5.0E-7 * Expected_X**3,
         SH_B                    => 0.0,
         SH_C                    => 5.0E-7,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 30.0 * celsius);

      Zero_A : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 0.0,
         SH_B                    => 1.0E-3,
         SH_C                    => 0.0,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 0.0 * celsius,
         Maximum_Temperature     => 100.0 * celsius);

      Decreasing : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T + 1.0E-3 * Expected_X,
         SH_B                    => -1.0E-3,
         SH_C                    => 0.0,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 30.0 * celsius);

      Degenerate : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T,
         SH_B                    => 0.0,
         SH_C                    => 0.0,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 30.0 * celsius);

      --  The model turns back at ln(R) = ±1, where 1/T = Inv_T ± 2.0E-4. Between the turning points it decreases and
      --  covers 24 to 26 °C, with 1 ohm at 25 °C. Outside them it increases.
      Middle_Branch : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T,
         SH_B                    => -3.0E-4,
         SH_C                    => 1.0E-4,
         SH_Reference_Resistance => 1.0 * ohm,
         Minimum_Temperature     => 24.0 * celsius,
         Maximum_Temperature     => 26.0 * celsius);

      --  As Middle_Branch, but no branch covers 0 to 50 °C.
      Non_Monotonic : constant Thermistor_Parameters :=
        (Middle_Branch with delta Minimum_Temperature => 0.0 * celsius, Maximum_Temperature => 50.0 * celsius);

      --  The model turns back at ln(R) = ±(1.0E-12 / 1.5E-6) ** 0.5, which is below 0.001, so only the branch above
      --  the turning points covers 20 to 30 °C. It runs the other way from the middle one.
      Upper_Outer_Branch : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => Inv_T + 1.0E-12 * Expected_X - 5.0E-7 * Expected_X**3,
         SH_B                    => -1.0E-12,
         SH_C                    => 5.0E-7,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 30.0 * celsius);

      --  Upper_Outer_Branch reflected about ln(R) = 0, so only the branch below the turning points covers 20 to 30 °C.
      Lower_Outer_Branch : constant Thermistor_Parameters :=
        (Upper_Outer_Branch
         with delta SH_B => 1.0E-12, SH_C => -5.0E-7, SH_Reference_Resistance => Reflected_Resistance);

      --  The reference resistance picks the branch even where another one would cover the configured temperatures.
      Upper_Outer_Branch_Middle_Reference : constant Thermistor_Parameters :=
        (Upper_Outer_Branch with delta SH_Reference_Resistance => 1.0 * ohm);
      Lower_Outer_Branch_Middle_Reference : constant Thermistor_Parameters :=
        (Lower_Outer_Branch with delta SH_Reference_Resistance => 1.0 * ohm);

      --  A fit with C negative whose middle branch covers 20 to 300 °C, with about 147 kohm at 25 °C, but turns back
      --  at about 16.4 °C. From 0 °C only the branch below the turning points covers the range, and it would give
      --  about 8.5E-13 ohm at 25 °C, with resistance rising with temperature.
      Negative_C_Fit           : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 2.0E-4,
         SH_B                    => 3.5E-4,
         SH_C                    => -6.0E-7,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 300.0 * celsius);
      Negative_C_Fit_From_Zero : constant Thermistor_Parameters :=
        (Negative_C_Fit with delta Minimum_Temperature => 0.0 * celsius);

      --  A custom NTC fit with one resistance at every temperature from 20 to 100 °C: about 115.7 kohm at 20 °C,
      --  100 kohm at 25 °C and 12.1 kohm at 100 °C. The model turns back at ln(R) = ±(1.0E-5 / 3.0E-6) ** 0.5, about
      --  ±1.83, so these lie on the branch above the turning points. The other two branches only produce temperatures
      --  from about 238 °C, and all three produce 239 to 244 °C, where this branch gives about 30.3 ohm at 240 °C.
      One_Root_NTC                  : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 0.0019431367451101253,
         SH_B                    => -1.0E-5,
         SH_C                    => 1.0E-6,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature     => 20.0 * celsius,
         Maximum_Temperature     => 100.0 * celsius);
      One_Root_NTC_Middle_Reference : constant Thermistor_Parameters :=
        (One_Root_NTC with delta SH_Reference_Resistance => 1.0 * ohm);
      One_Root_NTC_Three_Roots      : constant Thermistor_Parameters :=
        (One_Root_NTC with delta Minimum_Temperature => 239.0 * celsius, Maximum_Temperature => 244.0 * celsius);

      Out_Of_Range : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 0.0,
         SH_B                    => 1.0E-7,
         SH_C                    => 0.0,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => 24.0 * celsius,
         Maximum_Temperature     => 26.0 * celsius);

      At_Absolute_Zero : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 1.0E-3,
         SH_B                    => 2.0E-4,
         SH_C                    => 0.0,
         SH_Reference_Resistance => Expected_Resistance,
         Minimum_Temperature     => Absolute_Zero,
         Maximum_Temperature     => 0.0 * celsius);
   begin
      T.Register;

      T.Assert (Steinhart_Hart_Model_Is_Valid (Small_B_And_C));
      T.Assert
        (abs (Temperature_To_Resistance (Small_B_And_C, Temp) - Expected_Resistance) < Expected_Resistance * 1.0E-8,
         "Expected"
         & Dimensionless'Image (Expected_Resistance / ohm)
         & " ohm, got"
         & Dimensionless'Image (Temperature_To_Resistance (Small_B_And_C, Temp) / ohm)
         & " ohm.");
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Zero_Reference));
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Huge_Reference));

      T.Assert (Steinhart_Hart_Model_Is_Valid (Zero_B));
      T.Assert (abs (Temperature_To_Resistance (Zero_B, Temp) - Expected_Resistance) < Expected_Resistance * 1.0E-12);

      T.Assert (Steinhart_Hart_Model_Is_Valid (Zero_A));
      T.Assert (Steinhart_Hart_Model_Is_Valid (Decreasing));
      T.Assert
        (abs (Temperature_To_Resistance (Decreasing, Temp) - Expected_Resistance) < Expected_Resistance * 1.0E-12);
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Degenerate));
      T.Assert (Steinhart_Hart_Model_Is_Valid (Middle_Branch));
      T.Assert (abs (Temperature_To_Resistance (Middle_Branch, Temp) - 1.0 * ohm) < 1.0E-12 * ohm);
      T.Assert (Steinhart_Hart_Model_Is_Valid (Upper_Outer_Branch));
      T.Assert
        (abs (Temperature_To_Resistance (Upper_Outer_Branch, Temp) - Expected_Resistance)
         < Expected_Resistance * 1.0E-12);
      T.Assert (Steinhart_Hart_Model_Is_Valid (Lower_Outer_Branch));
      T.Assert
        (abs (Temperature_To_Resistance (Lower_Outer_Branch, Temp) - Reflected_Resistance)
         < Reflected_Resistance * 1.0E-12);
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Upper_Outer_Branch_Middle_Reference));
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Lower_Outer_Branch_Middle_Reference));

      T.Assert (Steinhart_Hart_Model_Is_Valid (Negative_C_Fit));
      T.Assert
        (Temperature_To_Resistance (Negative_C_Fit, Temp) > 1.4E5 * ohm
         and then Temperature_To_Resistance (Negative_C_Fit, Temp) < 1.5E5 * ohm,
         "a fit with C negative must take resistances from the middle branch");
      T.Assert
        (not Steinhart_Hart_Model_Is_Valid (Negative_C_Fit_From_Zero),
         "changing only the configured temperatures must not move the curve to a branch that runs the other way");

      T.Assert
        (Steinhart_Hart_Model_Is_Valid (One_Root_NTC),
         "a fit with one resistance at every configured temperature must be accepted");
      T.Assert (abs (Temperature_To_Resistance (One_Root_NTC, Temp) - 100_000.0 * ohm) < 1.0E-3 * ohm);
      T.Assert
        (Temperature_To_Resistance (One_Root_NTC, 20.0 * celsius) > 115_600.0 * ohm
         and then Temperature_To_Resistance (One_Root_NTC, 20.0 * celsius) < 115_800.0 * ohm);
      T.Assert
        (Temperature_To_Resistance (One_Root_NTC, 100.0 * celsius) > 12_000.0 * ohm
         and then Temperature_To_Resistance (One_Root_NTC, 100.0 * celsius) < 12_200.0 * ohm);
      T.Assert
        (not Steinhart_Hart_Model_Is_Valid (One_Root_NTC_Middle_Reference),
         "a reference between the turning points must select the middle branch");
      T.Assert (Steinhart_Hart_Model_Is_Valid (One_Root_NTC_Three_Roots));
      T.Assert
        (Temperature_To_Resistance (One_Root_NTC_Three_Roots, 240.0 * celsius) > 30.3 * ohm
         and then Temperature_To_Resistance (One_Root_NTC_Three_Roots, 240.0 * celsius) < 30.4 * ohm,
         "changing only the configured temperatures must not move the curve off the reference's branch");

      T.Assert (not Steinhart_Hart_Model_Is_Valid (Non_Monotonic));
      T.Assert (not Steinhart_Hart_Model_Is_Valid (Out_Of_Range));
      T.Assert (not Steinhart_Hart_Model_Is_Valid (At_Absolute_Zero));
   end Test_Steinhart_Hart_Custom_Validation;

   procedure Test_Steinhart_Hart_Negative_C (T : in out Trendy_Test.Operation'Class) is
      --  A three-point fit of a Beta 3950 100k sensor with 2% error on the 280 °C point. The model turns back at
      --  ln(R) = ±74.6, far outside the resistances it gives between 0 and 300 °C, so it is monotonic there.
      Params : constant Thermistor_Parameters :=
        (Kind                    => Steinhart_Hart_Kind,
         SH_A                    => 4.1354E-4,
         SH_B                    => 2.5745E-4,
         SH_C                    => -1.5438E-8,
         SH_Reference_Resistance => 100_000.0 * ohm,
         Minimum_Temperature     => 0.0 * celsius,
         Maximum_Temperature     => 300.0 * celsius);

      Previous_Resistance : Resistance := Maximum_Supported_Resistance;
   begin
      T.Register;

      T.Assert (Steinhart_Hart_Model_Is_Valid (Params));

      for I in 0 .. 300 loop
         Temp       : constant Temperature := Dimensionless (I) * celsius;
         Inv_T      : constant Dimensionless := 1.0 / ((Temp - Absolute_Zero) / celsius);
         Calculated : constant Resistance := Temperature_To_Resistance (Params, Temp);
         Ln_R       : constant Dimensionless := Dimensioned_Float_Math.Log (Calculated / ohm);

         T.Assert
           (Ln_R > 0.0 and then Ln_R < 20.0,
            "Resistance at" & Dimensionless'Image (Temp / celsius) & " degC is on the wrong branch.");
         T.Assert (abs (Steinhart_Hart_Value (Params, Ln_R) - Inv_T) < Inv_T * 1.0E-12);
         T.Assert (Calculated < Previous_Resistance);
         Previous_Resistance := Calculated;
      end loop;

      T.Assert (abs (Temperature_To_Resistance (Params, 25.0 * celsius) - 100_000.0 * ohm) < 100.0 * ohm);
   end Test_Steinhart_Hart_Negative_C;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_ATC_Semitec_104GT_2'Access,
         Test_ATC_Semitec_104NT_4_R025H42G'Access,
         Test_EPCOS_100K_B57560G104F'Access,
         Test_Generic_3950'Access,
         Test_SliceEngineering_450'Access,
         Test_TDK_NTCG104LH104JT1'Access,
         Test_Honeywell_100K_135_104LAG_J01'Access,
         Test_NTC_100K_MGB18_104F39050L32'Access,
         Test_PT_1000_PT_385'Access,
         Test_PT_1000_PT_392'Access,
         Test_Callendar_Van_Dusen_Custom_Validation'Access,
         Test_Steinhart_Hart_Custom_Validation'Access,
         Test_Steinhart_Hart_Negative_C'Access,
         Test_Disabled'Access];
   end All_Tests;

end Prunt.Thermistors.Test;
