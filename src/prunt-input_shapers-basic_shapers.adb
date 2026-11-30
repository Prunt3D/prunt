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

with Ada.Numerics.Generic_Elementary_Functions;
with Ada.Numerics; use Ada.Numerics;

package body Prunt.Input_Shapers.Basic_Shapers is

   pragma Extensions_Allowed (On);

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   function Lowest_Frequency
     (Mode : Single_Mode_Parameters; Interpolation_Time : Time; Delay_Limit : Cycle_Count) return Frequency
   with Pre => Mode_Damping_Ratio (Mode) < 1.0;
   --  Return the lowest frequency with which Mode, with its other values, delays its last impulse by at most
   --  Delay_Limit cycles.

   function Mode_Is_Supported
     (Mode : Single_Mode_Parameters; Interpolation_Time : Time; Delay_Limit : Cycle_Count) return Boolean;
   --  Return whether Mode delays its last impulse by at most Delay_Limit cycles, which needs a damping ratio below 1.0
   --  and a frequency of at least Lowest_Frequency.

   function Convolve (Left : Impulses_Array; Right : Impulses_Array) return Impulses_Array
   with Pre => Left'Length * Right'Length <= Impulse_Index'Last;
   --  Return the impulses of the shaper which applies Left and then Right, in order of delay.

   function Lowest_Frequency
     (Mode : Single_Mode_Parameters; Interpolation_Time : Time; Delay_Limit : Cycle_Count) return Frequency
   is
      Last_Delay : constant Dimensionless :=
        (case Mode.Kind is
           when Zero_Vibration          => 0.5 * (Dimensionless (Mode.Zero_Vibration_Deriviatives) + 1.0),
           when Modified_Zero_Vibration => 0.75,
           when Extra_Insensitive       => 0.5 * (Dimensionless (Mode.Extra_Insensitive_Humps) + 1.0));
      --  The delay of the last impulse which Compute_Impulses returns, in damped periods.
   begin
      return
        Last_Delay / ((1.0 - Mode_Damping_Ratio (Mode)**2)**0.5 * Interpolation_Time * Dimensionless (Delay_Limit));
   end Lowest_Frequency;

   function Mode_Is_Supported
     (Mode : Single_Mode_Parameters; Interpolation_Time : Time; Delay_Limit : Cycle_Count) return Boolean is
   begin
      --  Written as comparisons that are True when supported so that a NaN frequency is not supported. A damping ratio
      --  of 1.0 leaves no damped oscillation to delay the impulses by, so no buffer is long enough.
      return
        Mode_Damping_Ratio (Mode) < 1.0
        and then Mode_Frequency (Mode) >= Lowest_Frequency (Mode, Interpolation_Time, Delay_Limit);
   end Mode_Is_Supported;

   function Minimum_Frequency (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Frequency is
   begin
      return Lowest_Frequency (To_Single_Mode_Parameters (Parameters), Interpolation_Time, Maximum_Delay);
   end Minimum_Frequency;

   function Minimum_Two_Mode_Frequency (Mode : Single_Mode_Parameters; Interpolation_Time : Time) return Frequency is
   begin
      return Lowest_Frequency (Mode, Interpolation_Time, Maximum_Mode_Delay);
   end Minimum_Two_Mode_Frequency;

   function Is_Supported (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Boolean is
   begin
      case Parameters.Kind is
         when No_Shaper               =>
            return True;

         when Single_Mode_Shaper_Kind =>
            return Mode_Is_Supported (To_Single_Mode_Parameters (Parameters), Interpolation_Time, Maximum_Delay);

         when Two_Mode                =>
            return
              Mode_Is_Supported (Parameters.First_Mode, Interpolation_Time, Maximum_Mode_Delay)
              and then Mode_Is_Supported (Parameters.Second_Mode, Interpolation_Time, Maximum_Mode_Delay);

         when Pressure_Advance        =>
            raise Constraint_Error with "Wrong Create function called for given shaper parameters.";
      end case;
   end Is_Supported;

   function Create
     (Parameters : Shaper_Parameters; Interpolation_Time : Time; Start_Position : Length) return Basic_Shaper is
   begin
      --  Checked before Compute_Impulses, whose conversions to Cycle_Count could overflow first.
      if not Is_Supported (Parameters, Interpolation_Time) then
         raise Constraint_Error
           with "Shaper frequency is too low, or damping ratio too high, for its delay buffer to be allocated.";
      end if;

      declare
         Impulses : constant Impulses_Array := Compute_Impulses (Parameters, Interpolation_Time);
      begin
         return
           (Input_Offset         => Compute_Input_Offset (Impulses),
            Extra_End_Time       => Impulses (Impulses'Last).Output_Delay + 1,
            Impulse_Count        => Impulses'Length,
            Buffer_Size          => Impulses (Impulses'Last).Output_Delay + 1,
            Impulses             => Impulses,
            Buffer               => [others => Start_Position],
            Current_Buffer_Index => 0);
      end;
   end Create;

   overriding
   function Do_Step (This : in out Basic_Shaper; Step : Length) return Length is
      Result    : Length := 0.0 * mm;
      All_Equal : Boolean := True;
   begin
      This.Current_Buffer_Index := (@ + 1) mod This.Buffer_Size;
      This.Buffer (This.Current_Buffer_Index) := Step;

      for I of This.Impulses loop
         declare
            Sample : constant Length :=
              This.Buffer ((This.Current_Buffer_Index - I.Output_Delay) mod This.Buffer_Size);
         begin
            All_Equal := @ and then Sample = Step;
            Result := Result + Sample * I.Output_Ratio;
         end;
      end loop;

      --  The weights only sum to about 1, so the weighted sum of equal samples can round to a neighbour of the step.
      --  Returning the step itself keeps a stationary axis exactly where it is, which the cold extrusion check relies
      --  on for E. The steps between the impulses do not reach the output, so they need not be equal as well.
      return (if All_Equal then Step else Result);
   end Do_Step;

   function Compute_Impulses (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Impulses_Array is
   begin
      case Parameters.Kind is
         when No_Shaper               =>
            return [1 => (Output_Delay => 0, Output_Ratio => 1.0)];

         when Zero_Vibration          =>
            --  https://doi.org/10.1115/1.2894142
            declare
               K  : constant Dimensionless :=
                 Dimensionless_Math.Exp
                   (-Parameters.Zero_Vibration_Damping_Ratio * Pi
                    / (1.0 - Parameters.Zero_Vibration_Damping_Ratio**2)**0.5);
               TD : constant Dimensionless :=
                 1.0
                 / (Parameters.Zero_Vibration_Frequency
                    * (1.0 - Parameters.Zero_Vibration_Damping_Ratio**2)**0.5
                    * Interpolation_Time);
               --  Note that the original paper uses rad/s, but we use hertz here so the 2 * pi term has been removed.
            begin
               case Parameters.Zero_Vibration_Deriviatives is
                  when 0 =>
                     return
                       [(Output_Delay => 0, Output_Ratio => 1.0 / (1.0 + K)),
                        (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => K / (1.0 + K))];

                  when 1 =>
                     declare
                        A1         : constant Dimensionless := 1.0;
                        A2         : constant Dimensionless := 2.0 * K;
                        A3         : constant Dimensionless := K**2;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum)];
                     end;

                  when 2 =>
                     declare
                        A1         : constant Dimensionless := 1.0;
                        A2         : constant Dimensionless := 3.0 * K;
                        A3         : constant Dimensionless := 3.0 * K**2;
                        A4         : constant Dimensionless := K**3;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3 + A4;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum),
                           (Output_Delay => Cycle_Count (1.5 * TD), Output_Ratio => A4 / Output_Sum)];
                     end;

                  when 3 =>
                     declare
                        A1         : constant Dimensionless := 1.0;
                        A2         : constant Dimensionless := 4.0 * K;
                        A3         : constant Dimensionless := 6.0 * K**2;
                        A4         : constant Dimensionless := 4.0 * K**3;
                        A5         : constant Dimensionless := K**4;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3 + A4 + A5;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum),
                           (Output_Delay => Cycle_Count (1.5 * TD), Output_Ratio => A4 / Output_Sum),
                           (Output_Delay => Cycle_Count (2.0 * TD), Output_Ratio => A5 / Output_Sum)];
                     end;
               end case;
            end;

         when Modified_Zero_Vibration =>
            --  Three impulses 3/8 of a damped period apart, so that the shaper lasts 3/4 of a period: longer than ZV
            --  (1/2), so it tolerates more frequency error, and shorter than ZVD (1), so it smooths corners less.
            --  Dmitry Butyugin chose this duration for Klipper, which calls the shaper MZV. No paper describes it, so
            --  the sources are Klipper's documentation and his explanation of how he derived it:
            --  https://www.klipper3d.org/Resonance_Compensation.html
            --  https://klipper.discourse.group/t/what-is-mzv-short-of/11906
            --
            --  The amplitudes follow from the zero vibration condition of https://doi.org/10.1115/1.2894142, drawn as
            --  a vector diagram as in https://doi.org/10.1109/ROBOT.1990.126108. Impulse I points at
            --  (I - 1) * 135 degrees of the damped oscillation, and its vector is its amplitude scaled by
            --  exp (zeta * omega * t) to undo the decay up to its time t. The outer vectors, of length 1 at 0 and 270
            --  degrees, sum to a vector of length -2 * cos (135 degrees) = sqrt 2 at 315 degrees, which a middle
            --  vector of length sqrt 2 at 135 degrees cancels. Undoing the scaling gives amplitudes of 1, sqrt 2 * K
            --  and K**2, where K is the decay over 3/8 of a damped period. With no damping they normalize to
            --  1 - 1 / sqrt 2, sqrt 2 - 1 and 1 - 1 / sqrt 2.
            declare
               K  : constant Dimensionless :=
                 Dimensionless_Math.Exp
                   (-0.75 * Parameters.Modified_Zero_Vibration_Damping_Ratio * Pi
                    / (1.0 - Parameters.Modified_Zero_Vibration_Damping_Ratio**2)**0.5);
               TD : constant Dimensionless :=
                 1.0
                 / (Parameters.Modified_Zero_Vibration_Frequency
                    * (1.0 - Parameters.Modified_Zero_Vibration_Damping_Ratio**2)**0.5
                    * Interpolation_Time);
               --  The damped period in cycles, as for ZV.

               A1         : constant Dimensionless := 1.0;
               A2         : constant Dimensionless := 2.0**0.5 * K;
               A3         : constant Dimensionless := K**2;
               Output_Sum : constant Dimensionless := A1 + A2 + A3;
            begin
               return
                 [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                  (Output_Delay => Cycle_Count (0.375 * TD), Output_Ratio => A2 / Output_Sum),
                  (Output_Delay => Cycle_Count (0.75 * TD), Output_Ratio => A3 / Output_Sum)];
            end;

         when Extra_Insensitive       =>
            --  https://doi.org/10.1115/1.2801257
            declare
               K  : constant Dimensionless :=
                 Dimensionless_Math.Exp
                   (-Parameters.Extra_Insensitive_Damping_Ratio * Pi
                    / (1.0 - Parameters.Extra_Insensitive_Damping_Ratio**2)**0.5);
               TD : constant Dimensionless :=
                 1.0
                 / (Parameters.Extra_Insensitive_Frequency
                    * (1.0 - Parameters.Extra_Insensitive_Damping_Ratio**2)**0.5
                    * Interpolation_Time);
               --  Note that the original paper uses rad/s, but we use hertz here so the 2 * pi term has been removed.

               V : constant Residual_Vibration_Level := Parameters.Extra_Insensitive_Residual_Vibration;
            begin
               case Parameters.Extra_Insensitive_Humps is
                  when 1 =>
                     declare
                        A1         : constant Dimensionless := (1.0 + V) / 4.0;
                        A2         : constant Dimensionless := K * (1.0 - V) / 2.0;
                        A3         : constant Dimensionless := K**2 * (1.0 + V) / 4.0;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum)];
                     end;

                  when 2 =>
                     declare
                        X          : constant Dimensionless := (V**2 * ((1.0 - V**2)**0.5 + 1.0))**(1.0 / 3.0);
                        --  X is 0 when V is 0, or so small that V**2 underflows. A1 then takes its limit as V goes
                        --  to 0, 1/8, giving the ZV shaper with two derivatives, as the other EI shapers give the ZV
                        --  shaper with as many derivatives as humps when V is 0.
                        A1         : constant Dimensionless :=
                          (if X = 0.0 then 0.125 else (3.0 * X**2 + 2.0 * X + 3.0 * V**2) / (16.0 * X));
                        A2         : constant Dimensionless := (0.5 - A1) * K;
                        A3         : constant Dimensionless := (0.5 - A1) * K**2;
                        A4         : constant Dimensionless := A1 * K**3;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3 + A4;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum),
                           (Output_Delay => Cycle_Count (1.5 * TD), Output_Ratio => A4 / Output_Sum)];
                     end;

                  when 3 =>
                     declare
                        A1         : constant Dimensionless := (1.0 + 3.0 * V + 2.0 * (2.0 * (V**2 + V))**0.5) / 16.0;
                        A2         : constant Dimensionless := K * (1.0 - V) / 4.0;
                        A3         : constant Dimensionless := K**2 * (1.0 - 2.0 * (A1 + (1.0 - V) / 4.0));
                        A4         : constant Dimensionless := K**3 * (1.0 - V) / 4.0;
                        A5         : constant Dimensionless := K**4 * A1;
                        Output_Sum : constant Dimensionless := A1 + A2 + A3 + A4 + A5;
                     begin
                        return
                          [(Output_Delay => 0, Output_Ratio => A1 / Output_Sum),
                           (Output_Delay => Cycle_Count (0.5 * TD), Output_Ratio => A2 / Output_Sum),
                           (Output_Delay => Cycle_Count (TD), Output_Ratio => A3 / Output_Sum),
                           (Output_Delay => Cycle_Count (1.5 * TD), Output_Ratio => A4 / Output_Sum),
                           (Output_Delay => Cycle_Count (2.0 * TD), Output_Ratio => A5 / Output_Sum)];
                     end;
               end case;
            end;

         when Two_Mode                =>
            --  The convolution of the shapers of the two modes, which is the same as shaping with one and then the
            --  other. In the residual vibration expression of https://doi.org/10.1115/1.2894142, the sum over the
            --  convolved impulses factors into the sums over the impulses of each shaper, so the residual vibration of
            --  the convolution at any frequency is the product of those of the two shapers, and is zero wherever
            --  either is. Convolving single-mode shapers is the usual way to cancel several modes, against which
            --  https://doi.org/10.1109/ROBOT.1991.132020 solves for all of them at once to get shorter, but
            --  numerically designed, sequences.
            return
              Convolve
                (Compute_Impulses (To_Shaper_Parameters (Parameters.First_Mode), Interpolation_Time),
                 Compute_Impulses (To_Shaper_Parameters (Parameters.Second_Mode), Interpolation_Time));

         when Pressure_Advance        =>
            raise Constraint_Error with "Wrong Create function called for given shaper parameters.";
      end case;
   end Compute_Impulses;

   function Convolve (Left : Impulses_Array; Right : Impulses_Array) return Impulses_Array is
      Result : Impulses_Array (1 .. Impulse_Index (Left'Length * Right'Length)) :=
        [others => (Output_Delay => 0, Output_Ratio => 0.0)];
      Last   : Impulse_Index'Base := 0;
      --  Result (1 .. Last) holds the products so far, in order of delay.
   begin
      for L of Left loop
         for R of Right loop
            declare
               Product_Delay : constant Cycle_Count := L.Output_Delay + R.Output_Delay;
               Product_Ratio : constant Impulse_Ratio := L.Output_Ratio * R.Output_Ratio;
               Position      : Impulse_Index'Base := Result'First;
            begin
               --  An insertion sort, as there are at most 25 products and Create runs once for each axis of a block.
               while Position <= Last and then Result (Position).Output_Delay < Product_Delay loop
                  Position := Position + 1;
               end loop;

               if Position <= Last and then Result (Position).Output_Delay = Product_Delay then
                  --  Products at one delay, such as those of two modes at one frequency, act as one impulse. The
                  --  ratios of each mode only sum to about 1, so a sum which holds all of them could round past 1.
                  Result (Position).Output_Ratio :=
                    Dimensionless'Min (1.0, Result (Position).Output_Ratio + Product_Ratio);
               else
                  Result (Position + 1 .. Last + 1) := Result (Position .. Last);
                  Result (Position) := (Output_Delay => Product_Delay, Output_Ratio => Product_Ratio);
                  Last := Last + 1;
               end if;
            end;
         end loop;
      end loop;

      return Result (Result'First .. Last);
   end Convolve;

   function Compute_Input_Offset (Impulses : Impulses_Array) return Cycle_Count is
      Sum : Dimensionless := 0.0;
   begin
      for I of Impulses loop
         Sum := @ + I.Output_Ratio * Dimensionless (I.Output_Delay);
      end loop;

      return Cycle_Count (-Sum);
   end Compute_Input_Offset;

end Prunt.Input_Shapers.Basic_Shapers;
