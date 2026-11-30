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

pragma Extensions_Allowed (On);

private with Ada.Numerics.Generic_Elementary_Functions;

package Prunt.Thermistors is

   type Thermistor_Kind is (Disabled_Kind, Steinhart_Hart_Kind, Callendar_Van_Dusen_Kind);

   Absolute_Zero : constant Temperature := -273.15 * celsius;

   Minimum_Supported_Resistance : constant Resistance := 1.0E-100 * ohm;
   Maximum_Supported_Resistance : constant Resistance := 1.0E100 * ohm;

   --  TODO: Should a polynomial mode be added? It would allow for higher accuracy, but what we already have is more
   --  than good enough for 3d printers.
   type Thermistor_Parameters (Kind : Thermistor_Kind := Disabled_Kind) is record
      Minimum_Temperature : Temperature := 0.0 * celsius;
      Maximum_Temperature : Temperature := 0.0 * celsius;

      case Kind is
         when Disabled_Kind =>
            null;

         when Steinhart_Hart_Kind =>
            SH_A, SH_B, SH_C        : Dimensionless;
            SH_Reference_Resistance : Resistance;
            --  A resistance on the part of the curve that the sensor follows. See Steinhart_Hart_Model_Is_Valid.

         when Callendar_Van_Dusen_Kind =>
            CVD_R0       : Resistance;
            CVD_A, CVD_B : Dimensionless;
      end case;
   end record;

   function Steinhart_Hart_Model_Is_Valid (Params : Thermistor_Parameters) return Boolean
   with Pre => Params.Kind = Steinhart_Hart_Kind;
   --  Return whether SH_Reference_Resistance is supported and the largest interval of supported resistances that holds
   --  it and on which the model is strictly monotonic produces every temperature in the configured interval.
   --  Temperature_To_Resistance gives resistances in that interval.
   --
   --  When B and C have opposite signs the model turns back at ln(R) = ±(-B / (3 * C)) ** 0.5, so a temperature may
   --  have up to three resistances: one between the turning points and one on each side of them. The interval is then
   --  the one of those three that holds the reference resistance, or the middle one if the reference is at a turning
   --  point. Fits of real sensors land on the middle interval or on an outer one, so the coefficients alone cannot
   --  choose it, and the configured temperatures must not: changing only them could otherwise move the curve to
   --  another interval, which may run the other way.

   function Callendar_Van_Dusen_Model_Is_Valid (Params : Thermistor_Parameters) return Boolean
   with Pre => Params.Kind = Callendar_Van_Dusen_Kind;
   --  Return whether the model is single-valued and produces a supported resistance throughout its configured
   --  temperature interval.

   function Temperature_To_Resistance (Params : Thermistor_Parameters; Temp : Temperature) return Resistance
   with
     Pre =>
       Temp >= Params.Minimum_Temperature
       and then Temp <= Params.Maximum_Temperature
       and then Params.Kind /= Disabled_Kind
       and then (Params.Kind /= Steinhart_Hart_Kind or else Steinhart_Hart_Model_Is_Valid (Params))
       and then (Params.Kind /= Callendar_Van_Dusen_Kind or else Callendar_Van_Dusen_Model_Is_Valid (Params));
   --  Convert Temp to the resistance predicted by the configured thermistor model.

private

   package Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   Coefficient_Limit : constant Dimensionless := 1.0E100;

   Minimum_Ln_R     : constant Dimensionless := Math.Log (Minimum_Supported_Resistance / ohm);
   Maximum_Ln_R     : constant Dimensionless := Math.Log (Maximum_Supported_Resistance / ohm);
   Maximum_Abs_Ln_R : constant Dimensionless := Dimensionless'Max (abs Minimum_Ln_R, abs Maximum_Ln_R);

   function Steinhart_Hart_Value (Params : Thermistor_Parameters; Ln_R : Dimensionless) return Dimensionless
   with Pre => Params.Kind = Steinhart_Hart_Kind;

   type Steinhart_Hart_Branch is record
      Exists     : Boolean := False;
      Increasing : Boolean := False;
      Low        : Dimensionless := 0.0;
      High       : Dimensionless := 0.0;
   end record;
   --  An interval Low .. High of ln(R) on which the Steinhart-Hart model is strictly monotonic, increasing if
   --  Increasing is set.

   function Covering_Steinhart_Hart_Branch (Params : Thermistor_Parameters) return Steinhart_Hart_Branch
   with
     Pre =>
       Params.Kind = Steinhart_Hart_Kind
       and then Params.Minimum_Temperature > Absolute_Zero
       and then Params.Maximum_Temperature > Params.Minimum_Temperature
       and then Params.SH_Reference_Resistance >= Minimum_Supported_Resistance
       and then Params.SH_Reference_Resistance <= Maximum_Supported_Resistance;
   --  Return the interval described for Steinhart_Hart_Model_Is_Valid, with Exists set, or a result with Exists clear
   --  if there is none.

   function Callendar_Van_Dusen_Factor (Params : Thermistor_Parameters; Temp : Temperature) return Dimensionless
   with Pre => Params.Kind = Callendar_Van_Dusen_Kind;
   --  Return the model's resistance at Temp divided by CVD_R0. This is finite whenever CVD_A, CVD_B and Temp / celsius
   --  are at most 1.0E100 in magnitude, but multiplying it by CVD_R0 may still overflow.

end Prunt.Thermistors;
