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

   function Minimum_Frequency (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Frequency is
      Damping_Ratio : Shaper_Damping_Ratio;
      Last_Delay    : Dimensionless;
      --  The delay of the last impulse which Compute_Impulses returns, in damped periods.
   begin
      case Parameters.Kind is
         when Zero_Vibration    =>
            Damping_Ratio := Parameters.Zero_Vibration_Damping_Ratio;
            Last_Delay := 0.5 * (Dimensionless (Parameters.Zero_Vibration_Deriviatives) + 1.0);

         when Extra_Insensitive =>
            Damping_Ratio := Parameters.Extra_Insensitive_Damping_Ratio;
            Last_Delay := 0.5 * (Dimensionless (Parameters.Extra_Insensitive_Humps) + 1.0);

         when others            =>
            raise Constraint_Error with "Minimum frequency requested for a shaper without a frequency.";
      end case;

      return Last_Delay / ((1.0 - Damping_Ratio**2)**0.5 * Interpolation_Time * Dimensionless (Maximum_Delay));
   end Minimum_Frequency;

   function Is_Supported (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Boolean is
   begin
      --  Written as comparisons that are True when supported so that a NaN frequency is not supported.
      case Parameters.Kind is
         when No_Shaper         =>
            return True;

         --  A damping ratio of 1.0 leaves no damped oscillation to delay the impulses by, so no buffer is long enough.
         when Zero_Vibration    =>
            return
              Parameters.Zero_Vibration_Damping_Ratio < 1.0
              and then Parameters.Zero_Vibration_Frequency >= Minimum_Frequency (Parameters, Interpolation_Time);

         when Extra_Insensitive =>
            return
              Parameters.Extra_Insensitive_Damping_Ratio < 1.0
              and then Parameters.Extra_Insensitive_Frequency >= Minimum_Frequency (Parameters, Interpolation_Time);

         when others            =>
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
         when No_Shaper         =>
            return [1 => (Output_Delay => 0, Output_Ratio => 1.0)];

         when Zero_Vibration    =>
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

         when Extra_Insensitive =>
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

         when others            =>
            raise Constraint_Error with "Wrong Create function called for given shaper parameters.";
      end case;
   end Compute_Impulses;

   function Compute_Input_Offset (Impulses : Impulses_Array) return Cycle_Count is
      Sum : Dimensionless := 0.0;
   begin
      for I of Impulses loop
         Sum := @ + I.Output_Ratio * Dimensionless (I.Output_Delay);
      end loop;

      return Cycle_Count (-Sum);
   end Compute_Input_Offset;

end Prunt.Input_Shapers.Basic_Shapers;
