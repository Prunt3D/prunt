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

with Ada.Numerics.Long_Elementary_Functions;

package body Prunt.Thermal_Control is

   use type Programs.Value;

   use Programs;

   function Input (This : in out Builder; Source : Programs.Input_Source) return Ref is
   begin
      for I in This.Sources.First_Index .. This.Sources.Last_Index loop
         if This.Sources (I) = Source then
            return (Kind => Input_Slot, Ordinal => I);
         end if;
      end loop;
      This.Sources.Append (Source);
      return (Kind => Input_Slot, Ordinal => This.Sources.Last_Index);
   end Input;

   function To_Value (Value : Long_Float) return Programs.Value;
   --  Round Value to a program value, raising Program_Too_Large if it is beyond Programs.Value_Limit.

   function To_Value (Value : Long_Float) return Programs.Value is
   begin
      if not (abs Value <= Long_Float (Programs.Value_Limit)) then
         raise Program_Too_Large with "A heater control program constant is out of range:" & Value'Image;
      end if;
      return Programs.Value (Value);
   end To_Value;

   function Const (This : in out Builder; Value : Long_Float) return Ref is
      Rounded : constant Programs.Value := To_Value (Value);
   begin
      for I in This.Constants.First_Index .. This.Constants.Last_Index loop
         if This.Constants (I) = Rounded then
            return (Kind => Constant_Slot, Ordinal => I);
         end if;
      end loop;
      This.Constants.Append (Rounded);
      return (Kind => Constant_Slot, Ordinal => This.Constants.Last_Index);
   end Const;

   function Variable (This : in out Builder; Initial : Long_Float := 0.0) return Ref is
   begin
      This.Variables.Append (To_Value (Initial));
      return (Kind => Variable_Slot, Ordinal => This.Variables.Last_Index);
   end Variable;

   procedure Emit (This : in out Builder; Op : Programs.Operation; Target, A : Ref; B, C : Ref := No_Ref) is
   begin
      if Target.Kind /= Variable_Slot then
         raise Program_Error with "A heater control program instruction must write a variable.";
      end if;
      This.Code.Append (Symbolic_Instruction'(Op => Op, Target => Target, A => A, B => B, C => C));
   end Emit;

   function Apply (This : in out Builder; Op : Programs.Operation; A : Ref; B, C : Ref := No_Ref) return Ref is
      Result : constant Ref := This.Variable;
   begin
      This.Emit (Op, Result, A, B, C);
      return Result;
   end Apply;

   function Finish (This : Builder; Duty : Ref; Fault : Ref := No_Ref) return Thermal_Program is
      Input_Count    : constant Natural := Natural (This.Sources.Length);
      Constant_Count : constant Natural := Natural (This.Constants.Length);
      Variable_Count : constant Natural := Natural (This.Variables.Length);
      Total          : constant Natural := Input_Count + Constant_Count + Variable_Count;

      function Slot (R : Ref) return Programs.Slot_Count;
      --  Return R's slot, or 0 for No_Ref.

      function Slot (R : Ref) return Programs.Slot_Count is
      begin
         case R.Kind is
            when No_Slot       =>
               return 0;

            when Input_Slot    =>
               return Programs.Slot_Count (R.Ordinal + 1);

            when Constant_Slot =>
               return Programs.Slot_Count (Input_Count + R.Ordinal + 1);

            when Variable_Slot =>
               return Programs.Slot_Count (Input_Count + Constant_Count + R.Ordinal + 1);
         end case;
      end Slot;

      function Operand (R : Ref) return Programs.Slot_Index;
      --  Return R's slot, or any slot for an operand that is not used.

      function Operand (R : Ref) return Programs.Slot_Index
      is (if R.Kind = No_Slot then 1 else Slot (R));
   begin
      if Input_Count > Programs.Maximum_Inputs
        or else Total > Programs.Maximum_Slots
        or else Natural (This.Code.Length) > Programs.Maximum_Instructions
      then
         raise Program_Too_Large
           with
             "A heater control program needs"
             & Input_Count'Image
             & " inputs,"
             & Total'Image
             & " slots and"
             & This.Code.Length'Image
             & " instructions.";
      end if;

      if Duty.Kind = No_Slot then
         raise Program_Error with "A heater control program needs a duty slot.";
      end if;

      return
         Result :
           Thermal_Program
             (Inputs => Programs.Input_Count (Input_Count),
              Slots => Programs.Slot_Count (Total),
              Length => Programs.Instruction_Count (This.Code.Length))
      do
         Result.Last_Constant := Programs.Slot_Count (Input_Count + Constant_Count);

         for I in 0 .. Input_Count - 1 loop
            Result.Sources (Programs.Input_Index (I + 1)) := This.Sources (I);
         end loop;

         for I in 0 .. Constant_Count - 1 loop
            Result.Initial (Programs.Slot_Index (Input_Count + I + 1)) := This.Constants (I);
         end loop;

         for I in 0 .. Variable_Count - 1 loop
            Result.Initial (Programs.Slot_Index (Input_Count + Constant_Count + I + 1)) := This.Variables (I);
         end loop;

         for I in 0 .. Natural (This.Code.Length) - 1 loop
            declare
               Ins : constant Symbolic_Instruction := This.Code (I);
            begin
               Result.Code (Programs.Instruction_Index (I + 1)) :=
                 (Op     => Ins.Op,
                  Target => Slot (Ins.Target),
                  A      => Operand (Ins.A),
                  B      => Operand (Ins.B),
                  C      => Operand (Ins.C));
            end;
         end loop;

         Result.Duty := Slot (Duty);
         Result.Fault := Slot (Fault);

         if not Programs.Is_Valid (Result) then
            raise Program_Error with "Generated heater control program is not valid.";
         end if;
      end return;
   end Finish;

   function Measured (This : in out Builder) return Ref
   is (This.Input ((Kind => Measured_Temperature)));

   function Target (This : in out Builder) return Ref
   is (This.Input ((Kind => Target_Temperature)));

   function Server (This : in out Builder; Channel : Programs.Server_Channel) return Ref
   is (This.Input ((Kind => Server_Value, Channel => Channel)));

   function Bang_Bang_Program (Settings : Bang_Bang_Settings) return Thermal_Program is
      B      : Builder;
      Y      : constant Ref := B.Measured;
      R      : constant Ref := B.Target;
      Half   : constant Ref := B.Const (Long_Float (0.5 * Settings.Hysteresis / celsius));
      Zero   : constant Ref := B.Const (0.0);
      One    : constant Ref := B.Const (1.0);
      Output : constant Ref := B.Variable (0.0);
      High   : constant Ref := B.Apply (Add, R, Half);
      Low    : constant Ref := B.Apply (Subtract, R, Half);
   begin
      B.Emit (Select_Less, Output, High, Y, Zero);
      B.Emit (Select_Less, Output, Y, Low, One);
      return B.Finish (Duty => Output);
   end Bang_Bang_Program;

   function Flow_Value (B : in out Builder; Flow : Flow_Settings) return Ref;
   --  The planned filament flow in mm/s, never below 0. Only with Flow.Enabled.

   function Flow_Value (B : in out Builder; Flow : Flow_Settings) return Ref is
   begin
      pragma Assert (Flow.Enabled);
      return B.Apply (Maximum, B.Server (Flow_Channel), B.Const (0.0));
   end Flow_Value;

   function Boosted_Target (B : in out Builder; Flow : Flow_Settings; Filament_Flow : Ref) return Ref;
   --  The target, raised with the flow when Flow asks for a boost.

   function Boosted_Target (B : in out Builder; Flow : Flow_Settings; Filament_Flow : Ref) return Ref is
   begin
      if Flow.Enabled and then Flow.Target_Boost /= 0.0 * celsius * s / (mm * mm * mm) then
         return
           B.Apply
             (Multiply_Add,
              B.Const (Long_Float (Flow.Target_Boost * Flow.Filament_Area / (celsius * s / mm))),
              Filament_Flow,
              B.Target);
      else
         return B.Target;
      end if;
   end Boosted_Target;

   function PID_Program (Settings : PID_Settings; Period : Time; Flow : Flow_Settings) return Thermal_Program is
      use Ada.Numerics.Long_Elementary_Functions;

      B       : Builder;
      Y       : constant Ref := B.Measured;
      Zero    : constant Ref := B.Const (0.0);
      Half    : constant Ref := B.Const (0.5);
      One     : constant Ref := B.Const (1.0);
      Started : constant Ref := B.Variable (0.0);
      Y_Prev  : constant Ref := B.Variable (0.0);
      Output  : constant Ref := B.Variable (0.0);
      Dt      : constant Long_Float := Long_Float (Period / s);
      Kp      : constant Long_Float := Long_Float (Settings.Proportional_Scale * celsius);
      Ki_Dt   : constant Long_Float := Long_Float (Settings.Integral_Scale * celsius * s) * Dt;
      Kd_Dt   : constant Long_Float := Long_Float (Settings.Derivative_Scale * celsius / s) / Dt;

      Filament_Flow : constant Ref := (if Flow.Enabled then Flow_Value (B, Flow) else No_Ref);
      Wanted        : Ref;
      Error         : Ref;
      Proportional  : Ref;
      Derivative    : Ref;
      Feed_Forward  : Ref := No_Ref;
   begin
      if Dt <= 0.0 then
         raise Constraint_Error with "Heater control period must be positive.";
      end if;

      B.Emit (Select_Less, Y_Prev, Started, Half, Y);

      Wanted := Boosted_Target (B, Flow, Filament_Flow);
      Error := B.Apply (Subtract, Wanted, Y);

      if Settings.Setpoint_Weight = 1.0 or else Ki_Dt <= 0.0 or else Kp <= 0.0 then
         Proportional := B.Apply (Multiply, B.Const (Kp), Error);
      else
         --  Weight the target's changes rather than the target itself: the proportional term sees only
         --  Setpoint_Weight of a change at first, and the rest as the change passes through a filter with the
         --  integral time. A weight on the whole target would leave a proportional offset of
         --  (1 - Setpoint_Weight) * Kp * target, which for a heater is many times full duty, more than an integral
         --  kept within 0 .. 1 could make up.
         declare
            Followed : constant Ref := B.Variable (0.0);
            Alpha    : constant Long_Float := 1.0 - Exp (-Ki_Dt / Kp);
            --  The share of the remaining change that the filter follows per frame, for a time constant of the
            --  integral time Kp / Ki.
         begin
            B.Emit (Select_Less, Followed, Started, Half, Wanted);
            B.Emit (Multiply_Add, Followed, B.Const (Alpha), B.Apply (Subtract, Wanted, Followed), Followed);
            Proportional :=
              B.Apply
                (Multiply,
                 B.Const (Kp),
                 B.Apply
                   (Multiply_Add,
                    B.Const (Long_Float (Settings.Setpoint_Weight) - 1.0),
                    B.Apply (Subtract, Wanted, Followed),
                    Error));
         end;
      end if;

      Derivative := B.Apply (Multiply, B.Const (-Kd_Dt), B.Apply (Subtract, Y, Y_Prev));
      if Settings.Derivative_Filter_Time > 0.0 * s then
         declare
            Filtered : constant Ref := B.Variable (0.0);
            Alpha    : constant Long_Float := Dt / (Long_Float (Settings.Derivative_Filter_Time / s) + Dt);
         begin
            B.Emit (Multiply_Add, Filtered, B.Const (Alpha), B.Apply (Subtract, Derivative, Filtered), Filtered);
            Derivative := Filtered;
         end;
      end if;

      if Flow.Enabled and then Settings.Flow_Feed_Forward /= 0.0 * s / (mm * mm * mm) then
         Feed_Forward :=
           B.Apply
             (Multiply,
              B.Const (Long_Float (Settings.Flow_Feed_Forward * Flow.Filament_Area / (s / mm))),
              Filament_Flow);
      end if;

      case Settings.Form is
         when Positional_Form =>
            declare
               Integral     : constant Ref := B.Variable (0.0);
               New_Integral : constant Ref := B.Apply (Multiply_Add, B.Const (Ki_Dt), Error, Integral);
               Sum          : Ref;
            begin
               case Settings.Anti_Windup is
                  when Clamp_Integral          =>
                     B.Emit (Clamp, Integral, New_Integral, Zero, One);

                  when Conditional_Integration =>
                     Sum := B.Apply (Add, Proportional, New_Integral);
                     Sum := B.Apply (Add, Sum, Derivative);
                     if Feed_Forward /= No_Ref then
                        Sum := B.Apply (Add, Sum, Feed_Forward);
                     end if;

                     declare
                        Above : constant Ref := B.Variable (0.0);
                        Below : constant Ref := B.Variable (0.0);
                        Hold  : constant Ref := B.Variable (0.0);
                        Next  : constant Ref := B.Variable (0.0);
                     begin
                        --  Hold the integral while the sum is beyond 0 .. 1 and the error pushes it further.
                        B.Emit (Copy, Above, Zero);
                        B.Emit (Select_Less, Above, One, Sum, One);
                        B.Emit (Copy, Below, Zero);
                        B.Emit (Select_Less, Below, Sum, Zero, One);
                        B.Emit (Copy, Hold, Zero);
                        B.Emit (Select_Less, Hold, Zero, Error, Above);
                        B.Emit (Select_Less, Hold, Error, Zero, Below);
                        B.Emit (Copy, Next, New_Integral);
                        B.Emit (Select_Less, Next, Half, Hold, Integral);
                        B.Emit (Clamp, Integral, Next, B.Const (-1.0), One);
                     end;
               end case;

               declare
                  Total : Ref := B.Apply (Add, Proportional, Integral);
               begin
                  if Feed_Forward /= No_Ref then
                     Total := B.Apply (Add, Total, Feed_Forward);
                  end if;
                  B.Emit (Add, Output, Total, Derivative);
               end;
            end;

         when Velocity_Form   =>
            declare
               Applied : constant Ref := B.Input ((Kind => Applied_Duty));
               P_Prev  : constant Ref := B.Variable (0.0);
               D_Prev  : constant Ref := B.Variable (0.0);
               F_Prev  : constant Ref := B.Variable (0.0);
               Change  : Ref;
            begin
               --  The first frame continues from the applied duty without a kick from the terms' first values.
               B.Emit (Select_Less, P_Prev, Started, Half, Proportional);
               B.Emit (Select_Less, D_Prev, Started, Half, Derivative);
               Change := B.Apply (Subtract, Proportional, P_Prev);
               Change := B.Apply (Multiply_Add, B.Const (Ki_Dt), Error, Change);
               Change := B.Apply (Add, Change, B.Apply (Subtract, Derivative, D_Prev));
               if Feed_Forward /= No_Ref then
                  B.Emit (Select_Less, F_Prev, Started, Half, Feed_Forward);
                  Change := B.Apply (Add, Change, B.Apply (Subtract, Feed_Forward, F_Prev));
                  B.Emit (Copy, F_Prev, Feed_Forward);
               end if;
               B.Emit (Clamp, Output, B.Apply (Add, Applied, Change), Zero, One);
               B.Emit (Copy, P_Prev, Proportional);
               B.Emit (Copy, D_Prev, Derivative);
            end;
      end case;

      B.Emit (Copy, Y_Prev, Y);
      B.Emit (Copy, Started, One);
      return B.Finish (Duty => Output);
   end PID_Program;

   function MPC_Program
     (Settings : MPC_Settings; Fans : Fan_Effect_Array; Period : Time; Flow : Flow_Settings) return Thermal_Program
   is
      use Ada.Numerics.Long_Elementary_Functions;

      B       : Builder;
      Y       : constant Ref := B.Measured;
      R       : constant Ref := B.Target;
      Applied : constant Ref := B.Input ((Kind => Applied_Duty));
      Zero    : constant Ref := B.Const (0.0);
      Half    : constant Ref := B.Const (0.5);
      One     : constant Ref := B.Const (1.0);

      Started  : constant Ref := B.Variable (0.0);
      Block    : constant Ref := B.Variable (0.0);
      Sensor   : constant Ref := B.Variable (0.0);
      Loss     : constant Ref := B.Variable (0.0);
      --  Unexplained heat loss, in W.
      Departed : constant Ref := B.Variable (0.0);
      Fault    : constant Ref := B.Variable (0.0);
      Output   : constant Ref := B.Variable (0.0);

      Dt         : constant Long_Float := Long_Float (Period / s);
      Capacity   : constant Long_Float := Long_Float (Settings.Block_Heat_Capacity * celsius / joule);
      Power_W    : constant Long_Float := Long_Float (Settings.Heater_Power / watt);
      Sensor_R   : constant Long_Float := Long_Float (Settings.Sensor_Responsiveness * s);
      Sensor_A   : constant Long_Float := Exp (-Sensor_R * Dt);
      Sensor_B   : constant Long_Float :=
        (if Sensor_R * Dt < 1.0E-6 then Sensor_R * Dt * Dt / 2.0 else Dt - (1.0 - Sensor_A) / Sensor_R);
      --  Over a frame in which the block warms at a constant rate G, the sensor ends at
      --  A * Sensor + (1 - A) * Block + B * G, exactly.
      Correction : constant Long_Float := 1.0 - Exp (-Long_Float (Settings.Smoothing_Rate * s) * Dt);
      Loss_Gain  : constant Long_Float :=
        Capacity * Long_Float (Settings.Smoothing_Rate * s) / Long_Float (Settings.Loss_Adaptation_Time / s) * Dt;
      --  Learning the loss at this rate per kelvin of error takes it to a step in the real loss with the time
      --  constant Loss_Adaptation_Time, given that the smoothing leaves an error of loss / (capacity * rate).

      Ambient       : Ref;
      Transfer      : Ref := B.Const (Long_Float (Settings.Ambient_Transfer * celsius / watt));
      Filament_Flow : constant Ref := (if Flow.Enabled then Flow_Value (B, Flow) else No_Ref);
      Predict_Scale : Ref := B.Const (Power_W);
      Divide_Scale  : Ref := Predict_Scale;
   begin
      if Dt <= 0.0 then
         raise Constraint_Error with "Heater control period must be positive.";
      elsif Capacity <= 0.0 or else Power_W <= 0.0 or else Sensor_R <= 0.0 then
         raise Constraint_Error with "Heater model needs a positive heater power, heat capacity and responsiveness.";
      elsif Settings.Response_Time <= 0.0 * s or else Settings.Loss_Adaptation_Time <= 0.0 * s then
         raise Constraint_Error with "Heater model needs positive response and adaptation times.";
      end if;

      if Settings.Ambient.From_Thermistor then
         Ambient := B.Input ((Kind => Thermistor_Temperature, Thermistor => Settings.Ambient.Thermistor));
      else
         Ambient := B.Const (Long_Float (Settings.Ambient.Temperature_Value / celsius));
      end if;

      --  The first frame starts the model at the measured temperature, as if the block were at rest.
      B.Emit (Select_Less, Block, Started, Half, Y);
      B.Emit (Select_Less, Sensor, Started, Half, Y);
      B.Emit (Copy, Started, One);

      --  Heat transfer to the room, with each fan's curve and the filament flowing through.
      for F of Fans loop
         declare
            Duty     : constant Ref := B.Input ((Kind => Fan_Duty, Fan => F.Fan));
            Speed    : constant Ref := (if F.Inverted then B.Apply (Subtract, One, Duty) else Duty);
            Previous : Long_Float := 0.0;
         begin
            for Point in F.Curve'Range loop
               declare
                  Value : constant Long_Float := Long_Float (F.Curve (Point) * celsius / watt);
                  Slope : constant Long_Float := (Value - Previous) / 0.25;
               begin
                  if Slope /= 0.0 then
                     Transfer :=
                       B.Apply
                         (Multiply_Add,
                          B.Const (Slope),
                          B.Apply
                            (Clamp,
                             B.Apply (Subtract, Speed, B.Const (0.25 * Long_Float (Point - 1))),
                             Zero,
                             B.Const (0.25)),
                          Transfer);
                  end if;
                  Previous := Value;
               end;
            end loop;
         end;
      end loop;

      if Flow.Enabled and then Settings.Filament_Heat_Capacity > 0.0 * joule / (celsius * mm) then
         Transfer :=
           B.Apply
             (Multiply_Add,
              B.Const (Long_Float (Settings.Filament_Heat_Capacity * celsius * mm / joule)),
              Filament_Flow,
              Transfer);
      end if;

      if Settings.Compensate_Supply_Voltage then
         declare
            Ratio  : constant Ref :=
              B.Apply
                (Clamp,
                 B.Apply
                   (Multiply,
                    B.Input ((Kind => Supply_Voltage)),
                    B.Const (Long_Float (volt / Settings.Nominal_Supply_Voltage))),
                 Zero,
                 B.Const (2.0));
            Square : constant Ref := B.Apply (Multiply, Ratio, Ratio);
         begin
            --  Predict with the power the heater really gets, but never divide by less than a sixteenth of it, so
            --  that a supply that is off does not make the duty huge.
            Predict_Scale := B.Apply (Multiply, Predict_Scale, Square);
            Divide_Scale := B.Apply (Multiply, Divide_Scale, B.Apply (Maximum, Square, B.Const (1.0 / 16.0)));
         end;
      end if;

      if Settings.Power_Temperature_Coefficient /= 0.0 / celsius then
         declare
            Denominator : constant Ref :=
              B.Apply
                (Maximum,
                 B.Apply
                   (Multiply_Add,
                    B.Const (Long_Float (Settings.Power_Temperature_Coefficient * celsius)),
                    B.Apply (Subtract, Block, B.Const (Long_Float (Settings.Power_Reference_Temperature / celsius))),
                    One),
                 B.Const (0.1));
         begin
            Predict_Scale := B.Apply (Divide, Predict_Scale, Denominator);
            Divide_Scale := B.Apply (Divide, Divide_Scale, Denominator);
         end;
      end if;

      declare
         Rate       : constant Ref :=
           B.Apply
             (Multiply,
              B.Apply
                (Subtract,
                 B.Apply (Multiply, Predict_Scale, Applied),
                 B.Apply (Multiply_Add, Transfer, B.Apply (Subtract, Block, Ambient), Loss)),
              B.Const (1.0 / Capacity));
         --  How fast the block warmed over the frame that has just ended, in K/s.
         New_Block  : constant Ref := B.Apply (Multiply_Add, Rate, B.Const (Dt), Block);
         New_Sensor : constant Ref :=
           B.Apply
             (Multiply_Add,
              B.Const (Sensor_B),
              Rate,
              B.Apply (Multiply_Add, B.Const (1.0 - Sensor_A), Block, B.Apply (Multiply, B.Const (Sensor_A), Sensor)));
         Error      : constant Ref := B.Apply (Subtract, Y, New_Sensor);
         Shift      : constant Ref := B.Apply (Multiply, B.Const (Correction), Error);
         Gate       : constant Ref := B.Variable (0.0);
         Not_Off    : constant Ref := B.Variable (0.0);
      begin
         --  Pull the model toward the measurement, moving block and sensor alike so that the lag between them,
         --  which the measurement cannot see, stays as modelled.
         B.Emit (Add, Block, New_Block, Shift);
         B.Emit (Add, Sensor, New_Sensor, Shift);

         --  Learn the unexplained loss while the duty is not saturated, or while the block is close to steady, so
         --  that a heat-up at full power does not mistake a heat capacity error for a loss.
         B.Emit (Copy, Not_Off, Zero);
         B.Emit (Select_Less, Not_Off, B.Const (0.001), Applied, One);
         B.Emit (Copy, Gate, Zero);
         B.Emit (Select_Less, Gate, Applied, B.Const (0.999), Not_Off);
         B.Emit
           (Select_Less,
            Gate,
            B.Apply (Maximum, Rate, B.Apply (Subtract, Zero, Rate)),
            B.Const (Long_Float (Settings.Steady_Rate * s / celsius)),
            One);
         B.Emit
           (Clamp,
            Loss,
            B.Apply (Multiply_Add, B.Const (-Loss_Gain), B.Apply (Multiply, Gate, Error), Loss),
            B.Const (-Long_Float (Settings.Maximum_Unexplained_Loss / watt)),
            B.Const (Long_Float (Settings.Maximum_Unexplained_Loss / watt)));

         if Settings.Departure.Enabled then
            declare
               Decay : constant Long_Float := Exp (-Dt / Long_Float (Settings.Departure.Time_Limit / s));
            begin
               --  How far the model would have drifted from the measurements over about Time_Limit if it were not
               --  pulled toward them and had not learnt an unexplained loss: the pulls and the loss's effect on the
               --  block, each fading with that time constant. The one-frame error alone can not show a lasting
               --  mismatch, since the pull keeps it near the mismatch's rate over Smoothing_Rate, under 3 °C for a
               --  hotend heating at full power with its thermistor out of the block, and the learnt loss takes up
               --  part of it before the duty saturates.
               B.Emit
                 (Multiply_Add,
                  Departed,
                  B.Const (Decay),
                  Departed,
                  B.Apply (Multiply_Add, B.Const (-Dt / Capacity), Loss, Shift));
               B.Emit (Copy, Fault, Zero);
               B.Emit
                 (Select_Less,
                  Fault,
                  B.Const (Long_Float (Settings.Departure.Threshold / celsius)),
                  B.Apply (Maximum, Departed, B.Apply (Subtract, Zero, Departed)),
                  B.Const (Long_Float (Programs.Model_Departure)));
            end;
         end if;
      end;

      declare
         Wanted : constant Ref := Boosted_Target (B, Flow, Filament_Flow);
         Power  : constant Ref :=
           B.Apply
             (Multiply_Add,
              B.Apply (Subtract, Wanted, Block),
              B.Const (Capacity / Long_Float (Settings.Response_Time / s)),
              B.Apply (Multiply_Add, Transfer, B.Apply (Subtract, Block, Ambient), Loss));
         --  Enough to bring the block to its target over the response time, and to cover the losses meanwhile.
      begin
         B.Emit (Divide, Output, Power, Divide_Scale);
         B.Emit (Select_Less, Output, R, Half, Zero);
      end;

      return B.Finish (Duty => Output, Fault => (if Settings.Departure.Enabled then Fault else No_Ref));
   end MPC_Program;

   function Fixed_Duty_Program return Thermal_Program is
      B      : Builder;
      Output : constant Ref := B.Variable (0.0);
   begin
      B.Emit (Copy, Output, B.Server (Duty_Channel));
      return B.Finish (Duty => Output);
   end Fixed_Duty_Program;

   function Relay_Program (Hysteresis : Temperature) return Thermal_Program is
      B         : Builder;
      Y         : constant Ref := B.Measured;
      R         : constant Ref := B.Target;
      Middle    : constant Ref := B.Server (Duty_Channel);
      Amplitude : constant Ref := B.Server (Relay_Amplitude_Channel);
      Half      : constant Ref := B.Const (Long_Float (0.5 * Hysteresis / celsius));
      Zero      : constant Ref := B.Const (0.0);
      One       : constant Ref := B.Const (1.0);
      High_Side : constant Ref := B.Variable (1.0);
      Output    : constant Ref := B.Variable (0.0);
      Low_Duty  : constant Ref := B.Apply (Subtract, Middle, Amplitude);
   begin
      B.Emit (Select_Less, High_Side, B.Apply (Add, R, Half), Y, Zero);
      B.Emit (Select_Less, High_Side, Y, B.Apply (Subtract, R, Half), One);
      B.Emit
        (Multiply_Add, Output, High_Side, B.Apply (Subtract, B.Apply (Add, Middle, Amplitude), Low_Duty), Low_Duty);
      return B.Finish (Duty => Output);
   end Relay_Program;

end Prunt.Thermal_Control;
