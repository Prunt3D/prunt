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

package body Prunt.Thermistors is

   pragma Extensions_Allowed (On);

   function Steinhart_Hart_Value (Params : Thermistor_Parameters; Ln_R : Dimensionless) return Dimensionless is
   begin
      return Params.SH_A + Ln_R * (Params.SH_B + Params.SH_C * Ln_R**2);
   end Steinhart_Hart_Value;

   function Covering_Steinhart_Hart_Branch (Params : Thermistor_Parameters) return Steinhart_Hart_Branch is
      B : constant Dimensionless := Params.SH_B;
      C : constant Dimensionless := Params.SH_C;

      Lowest_Inv_T  : constant Dimensionless := 1.0 / ((Params.Maximum_Temperature - Absolute_Zero) / celsius);
      Highest_Inv_T : constant Dimensionless := 1.0 / ((Params.Minimum_Temperature - Absolute_Zero) / celsius);

      function Branch_If_Covering (Low, High : Dimensionless; Increasing : Boolean) return Steinhart_Hart_Branch;
      --  Return the branch Low .. High if it produces every configured temperature, given that the model is strictly
      --  monotonic on it in the sense given by Increasing.

      function Branch_If_Covering (Low, High : Dimensionless; Increasing : Boolean) return Steinhart_Hart_Branch is
         Low_Value  : constant Dimensionless := Steinhart_Hart_Value (Params, Low);
         High_Value : constant Dimensionless := Steinhart_Hart_Value (Params, High);
         Covers     : constant Boolean :=
           (if Increasing
            then Low_Value <= Lowest_Inv_T and then Highest_Inv_T <= High_Value
            else Low_Value >= Highest_Inv_T and then Lowest_Inv_T >= High_Value);
      begin
         if Covers then
            return (Exists => True, Increasing => Increasing, Low => Low, High => High);
         else
            return (others => <>);
         end if;
      end Branch_If_Covering;
   begin
      --  The derivative of the model with respect to ln(R) is B + 3 * C * ln(R) ** 2. Unless B and C have opposite
      --  signs it keeps one sign everywhere, and otherwise it changes sign only at
      --  ln(R) = ±(abs B / (3 * abs C)) ** 0.5.
      if B = 0.0 and then C = 0.0 then
         return (others => <>);
      elsif (B >= 0.0 and then C >= 0.0)
        or else (B <= 0.0 and then C <= 0.0)
        or else abs B >= 3.0 * abs C * Maximum_Abs_Ln_R**2
      then
         --  The derivative has one sign over all supported resistances and is zero only at isolated points.
         return Branch_If_Covering (Minimum_Ln_R, Maximum_Ln_R, B > 0.0 or else (B = 0.0 and then C > 0.0));
      end if;

      --  B and C have opposite signs and the derivative changes sign at ±Turning_Point, inside the supported range.
      --  Dividing cannot overflow since the previous condition bounds abs B / (3 * abs C) by Maximum_Abs_Ln_R ** 2.
      --  The reference resistance alone picks the interval, so the configured temperatures can only decide whether
      --  it is valid. The precondition keeps Reference_Ln_R within Minimum_Ln_R .. Maximum_Ln_R, so an outer
      --  interval that holds it is not empty.
      declare
         Turning_Point  : constant Dimensionless := Math.Sqrt (abs B / (3.0 * abs C));
         Reference_Ln_R : constant Dimensionless := Math.Log (Params.SH_Reference_Resistance / ohm);
      begin
         if Reference_Ln_R < -Turning_Point then
            return Branch_If_Covering (Minimum_Ln_R, -Turning_Point, Increasing => C > 0.0);
         elsif Reference_Ln_R > Turning_Point then
            return Branch_If_Covering (Turning_Point, Maximum_Ln_R, Increasing => C > 0.0);
         else
            return
              Branch_If_Covering
                (Dimensionless'Max (Minimum_Ln_R, -Turning_Point),
                 Dimensionless'Min (Maximum_Ln_R, Turning_Point),
                 Increasing => B > 0.0);
         end if;
      end;
   end Covering_Steinhart_Hart_Branch;

   function Steinhart_Hart_Model_Is_Valid (Params : Thermistor_Parameters) return Boolean is
   begin
      return
        Params.Minimum_Temperature > Absolute_Zero
        and then Params.Maximum_Temperature > Params.Minimum_Temperature
        and then Params.Maximum_Temperature <= 1.0E100 * celsius
        and then abs Params.SH_A <= Coefficient_Limit
        and then abs Params.SH_B <= Coefficient_Limit
        and then abs Params.SH_C <= Coefficient_Limit
        and then Params.SH_Reference_Resistance >= Minimum_Supported_Resistance
        and then Params.SH_Reference_Resistance <= Maximum_Supported_Resistance
        and then Covering_Steinhart_Hart_Branch (Params).Exists;
   end Steinhart_Hart_Model_Is_Valid;

   function Callendar_Van_Dusen_Factor (Params : Thermistor_Parameters; Temp : Temperature) return Dimensionless is
      Temp_C : constant Dimensionless := Temp / celsius;
   begin
      return 1.0 + Temp_C * (Params.CVD_A + Params.CVD_B * Temp_C);
   end Callendar_Van_Dusen_Factor;

   function Callendar_Van_Dusen_Model_Is_Valid (Params : Thermistor_Parameters) return Boolean is
   begin
      if Params.Minimum_Temperature <= Absolute_Zero
        or else Params.Maximum_Temperature <= Params.Minimum_Temperature
        or else Params.Maximum_Temperature > 1.0E100 * celsius
        or else Params.CVD_R0 < Minimum_Supported_Resistance
        or else Params.CVD_R0 > Maximum_Supported_Resistance
        or else abs Params.CVD_A > Coefficient_Limit
        or else abs Params.CVD_B > Coefficient_Limit
      then
         return False;
      end if;

      declare
         Minimum_Temp_C     : constant Dimensionless := Params.Minimum_Temperature / celsius;
         Maximum_Temp_C     : constant Dimensionless := Params.Maximum_Temperature / celsius;
         Minimum_Derivative : constant Dimensionless := Params.CVD_A + 2.0 * Params.CVD_B * Minimum_Temp_C;
         Maximum_Derivative : constant Dimensionless := Params.CVD_A + 2.0 * Params.CVD_B * Maximum_Temp_C;
         Increasing         : constant Boolean :=
           Minimum_Derivative >= 0.0
           and then Maximum_Derivative >= 0.0
           and then (Minimum_Derivative > 0.0 or else Maximum_Derivative > 0.0);
         Decreasing         : constant Boolean :=
           Minimum_Derivative <= 0.0
           and then Maximum_Derivative <= 0.0
           and then (Minimum_Derivative < 0.0 or else Maximum_Derivative < 0.0);

         function Resistance_Is_Supported (Temp : Temperature) return Boolean;
         --  Return whether the model produces a supported resistance at Temp, which is one of the configured
         --  temperatures.

         function Resistance_Is_Supported (Temp : Temperature) return Boolean is
            --  The checks above bound the factor by about 1.0E300, but multiplying it by CVD_R0 can still overflow.
            --  CVD_R0 is positive, so a factor that is not positive or that exceeds twice the one reaching
            --  Maximum_Supported_Resistance gives an unsupported resistance however the operations round. Rejecting
            --  those first bounds the product by about twice Maximum_Supported_Resistance.
            Factor : constant Dimensionless := Callendar_Van_Dusen_Factor (Params, Temp);
         begin
            if Factor <= 0.0 or else Factor > 2.0 * (Maximum_Supported_Resistance / Params.CVD_R0) then
               return False;
            end if;

            declare
               Resistance_At_Temp : constant Resistance := Params.CVD_R0 * Factor;
            begin
               return
                 Resistance_At_Temp >= Minimum_Supported_Resistance
                 and then Resistance_At_Temp <= Maximum_Supported_Resistance;
            end;
         end Resistance_Is_Supported;
      begin
         return
           (Increasing or else Decreasing)
           and then Resistance_Is_Supported (Params.Minimum_Temperature)
           and then Resistance_Is_Supported (Params.Maximum_Temperature);
      end;
   end Callendar_Van_Dusen_Model_Is_Valid;

   function Temperature_To_Resistance (Params : Thermistor_Parameters; Temp : Temperature) return Resistance is
   begin
      case Params.Kind is
         when Disabled_Kind            =>
            pragma Annotate (Xcov, Exempt_On, "Handled by precondition.");
            raise Constraint_Error with "Thermistor is disabled.";
            pragma Annotate (Xcov, Exempt_Off);

         when Steinhart_Hart_Kind      =>
            --  The standard Steinhart-Hart equation is:
            --
            --  1/T = A + B*ln(R) + C*(ln(R))^3
            --  C*ln(R)^3 + B*ln(R) + (A - 1/T) = 0
            --
            declare
               Inv_T      : constant Dimensionless := 1.0 / ((Temp - Absolute_Zero) / celsius);
               Branch     : constant Steinhart_Hart_Branch := Covering_Steinhart_Hart_Branch (Params);
               Increasing : constant Boolean := Branch.Increasing;
               Low        : Dimensionless := Branch.Low;
               High       : Dimensionless := Branch.High;
            begin
               --  Validation guarantees that the model is strictly monotonic on this branch and produces every
               --  configured temperature there, so the branch holds one root, and every configured temperature
               --  takes its root from the same branch. Bisection avoids dividing by either coefficient and remains
               --  stable when B or C is zero or very small.
               for I in 1 .. Dimensioned_Float'Machine_Mantissa + 8 loop
                  declare
                     Mid       : constant Dimensionless := Low + (High - Low) / 2.0;
                     Mid_Value : constant Dimensionless := Steinhart_Hart_Value (Params, Mid);
                  begin
                     if (Increasing and then Mid_Value < Inv_T) or else (not Increasing and then Mid_Value > Inv_T)
                     then
                        Low := Mid;
                     else
                        High := Mid;
                     end if;
                  end;
               end loop;

               return Math.Exp (Low + (High - Low) / 2.0) * ohm;
            end;

         when Callendar_Van_Dusen_Kind =>
            --  Validation guarantees that the model is monotonic over the configured interval and gives supported
            --  resistances at its ends, so the resistance at Temp lies between those and the product cannot overflow.
            return Params.CVD_R0 * Callendar_Van_Dusen_Factor (Params, Temp);
      end case;
   end Temperature_To_Resistance;

end Prunt.Thermistors;
