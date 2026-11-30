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

with Interfaces;
with Prunt_Thermal_Programs;

private with Ada.Containers.Vectors;

generic
   with package Programs is new Prunt_Thermal_Programs (<>);
package Prunt.Thermal_Control is
   --  The heater control programs that the server sends to boards, see Prunt_Thermal_Programs.
   --
   --  Server value channels: every program reads the planned extrusion flow, when it uses it, from Flow_Channel. The
   --  tuning programs read their duties from the other channels, so tuning never disturbs the flow value.

   subtype Thermal_Program is Programs.Program;

   Flow_Channel : constant Programs.Server_Channel := 0;
   --  Filament flow into the hotend, in mm of filament per second, never negative.

   Duty_Channel : constant Programs.Server_Channel := 1;
   --  The duty of Fixed_Duty_Program, and the middle duty of Relay_Program.

   Relay_Amplitude_Channel : constant Programs.Server_Channel := 2;
   --  How far Relay_Program's duty goes above and below its middle duty.

   type Flow_Settings (Enabled : Boolean := False) is record
      case Enabled is
         when False =>
            null;

         when True =>
            Filament_Area : Area;
            --  Cross-section of the filament, which turns Flow_Channel into a volumetric flow.
            Target_Boost  : Temperature_Per_Flow;
            --  How far the controlled target rises per volumetric flow, as RepRapFirmware's M309 T does. 0 for none.
      end case;
   end record;
   --  How a program uses the planned extrusion flow. The server sends it a lead time early, see the heaters module.

   type Bang_Bang_Settings is record
      Hysteresis : Temperature;
      --  The heater turns fully on below target - Hysteresis / 2 and fully off above target + Hysteresis / 2.
   end record;

   function Bang_Bang_Program (Settings : Bang_Bang_Settings) return Thermal_Program;

   type PID_Form is (Positional_Form, Velocity_Form);
   --  Positional_Form computes the duty from the error, its integral and its derivative each frame. Velocity_Form
   --  adds the change of those terms to the duty applied in the last frame, which cannot wind up.

   type PID_Anti_Windup is (Clamp_Integral, Conditional_Integration);
   --  Clamp_Integral keeps the integral term within 0 .. 1. Conditional_Integration stops integrating while the duty
   --  is beyond 0 .. 1 and the error would take it further, and otherwise keeps the integral term within -1 .. 1.

   type PID_Settings is record
      Proportional_Scale     : Inverse_Temperature;
      Integral_Scale         : Frequency_Over_Temperature;
      Derivative_Scale       : Time_Over_Temperature;
      Form                   : PID_Form := Positional_Form;
      Anti_Windup            : PID_Anti_Windup := Clamp_Integral;
      --  Only for Positional_Form.
      Setpoint_Weight        : Dimensionless := 1.0;
      --  The proportional term sees Setpoint_Weight of a target change at first and the rest over the integral time
      --  (Proportional_Scale / Integral_Scale), so below 1 it overshoots less after a target change, while the held
      --  temperature is unchanged. Without an integral term the weight does nothing. The derivative term always acts
      --  on the temperature alone.
      Derivative_Filter_Time : Time := 0.0 * s;
      --  Time constant of a first-order filter on the derivative term, or 0 for none.
      Flow_Feed_Forward      : Duty_Per_Flow := 0.0 * s / (mm * mm * mm);
      --  Duty added per volumetric flow, as RepRapFirmware's M309 S does. Only with Flow_Settings.Enabled.
   end record;
   --  With the defaults, a positional PID that behaves like the one that boards used to run themselves.

   function PID_Program (Settings : PID_Settings; Period : Time; Flow : Flow_Settings) return Thermal_Program;
   --  Period is the board's control period, see Heater_Hardware_Parameters.

   type Fan_Curve is array (1 .. 4) of Thermal_Conductance;
   --  Extra heat transfer from the heater block to the room with a fan at 25 %, 50 %, 75 % and 100 % duty, over the
   --  transfer with the fan off. Linear between those points, and from 0 at 0 %.

   type Fan_Effect is record
      Fan      : Programs.Fan_Name;
      Inverted : Boolean;
      --  Whether the board's duty for this fan is 1 minus the fan's speed, as with an inverted PWM output.
      Curve    : Fan_Curve;
   end record;

   type Fan_Effect_Array is array (Positive range <>) of Fan_Effect;

   type Ambient_Source (From_Thermistor : Boolean := False) is record
      case From_Thermistor is
         when False =>
            Temperature_Value : Temperature;

         when True =>
            Thermistor : Programs.Thermistor_Name;
      end case;
   end record;

   type Departure_Check (Enabled : Boolean := True) is record
      case Enabled is
         when False =>
            null;

         when True =>
            Threshold  : Temperature;
            Time_Limit : Time;
            --  The program reports Programs.Model_Departure once the model would have drifted more than Threshold
            --  from the measurements over about Time_Limit if it were neither pulled toward them nor learnt an
            --  unexplained loss. A heating rate that is wrong by a constant amount reaches Threshold when the rate
            --  error times Time_Limit does. A learnt loss at Maximum_Unexplained_Loss counts as that loss over the
            --  block heat capacity.
      end case;
   end record;

   type MPC_Settings is record
      Heater_Power                  : Power;
      --  At 100 % duty, at Power_Reference_Temperature and at the nominal supply voltage.
      Block_Heat_Capacity           : Heat_Capacity;
      Sensor_Responsiveness         : Frequency;
      --  How fast the sensor follows the block: its temperature moves toward the block's at this fraction per second.
      Ambient_Transfer              : Thermal_Conductance;
      --  Heat transfer from the block to the room with every fan off.
      Filament_Heat_Capacity        : Linear_Heat_Capacity := 0.0 * joule / (celsius * mm);
      --  Heat to warm 1 mm of filament by 1 °C. Only used with Flow_Settings.Enabled.
      Power_Temperature_Coefficient : Inverse_Temperature := 0.0 / celsius;
      --  For heaters whose power falls as they heat (PTC): power is Heater_Power / (1 + this * (T - reference)).
      Power_Reference_Temperature   : Temperature := 20.0 * celsius;
      Compensate_Supply_Voltage     : Boolean := False;
      Nominal_Supply_Voltage        : Voltage := 24.0 * volt;
      --  With Compensate_Supply_Voltage, power scales with the square of Supply_Voltage over this.
      Ambient                       : Ambient_Source :=
        (From_Thermistor => False, Temperature_Value => 25.0 * celsius);
      Response_Time                 : Time := 2.0 * s;
      --  The time over which the controller plans to bring the block to its target, as Marlin's 2 s.
      Smoothing_Rate                : Frequency := 0.83 * hertz;
      --  How fast the model is pulled toward the measured temperature, as a rate per second.
      Loss_Adaptation_Time          : Time := 20.0 * s;
      --  Time constant over which unexplained heat loss is learnt, while the heater is not saturated.
      Maximum_Unexplained_Loss      : Power := 10.0 * watt;
      Steady_Rate                   : Temperature_Rate := 0.5 * celsius / s;
      --  While the duty is saturated, unexplained loss is only learnt when the block's modelled temperature changes
      --  slower than this, as Marlin's MPC_STEADYSTATE.
      Departure                     : Departure_Check :=
        (Enabled => True, Threshold => 20.0 * celsius, Time_Limit => 10.0 * s);
   end record;
   --  A model of the heater, after Marlin's model predictive control: heat flows from the heater into one block, from
   --  the block to the room (more with fans and filament) and from the block into a lagging sensor.

   function MPC_Program
     (Settings : MPC_Settings; Fans : Fan_Effect_Array; Period : Time; Flow : Flow_Settings) return Thermal_Program;

   function Fixed_Duty_Program return Thermal_Program;
   --  Hold the duty set on Duty_Channel, whatever the temperature, for tuning.

   function Relay_Program (Hysteresis : Temperature) return Thermal_Program;
   --  Switch the duty between Duty_Channel + Relay_Amplitude_Channel and Duty_Channel - Relay_Amplitude_Channel: the
   --  higher once the temperature falls below target - Hysteresis / 2 and the lower once it rises above target +
   --  Hysteresis / 2. Starts with the higher. For PID tuning.

   Program_Too_Large : exception;
   --  Raised by the program generators when a program would not fit, which only very many fans can cause.

private

   type Ref_Kind is (No_Slot, Input_Slot, Constant_Slot, Variable_Slot);

   type Ref is record
      Kind    : Ref_Kind := No_Slot;
      Ordinal : Natural := 0;
   end record;
   --  A slot before the program's layout is fixed, see Finish.

   No_Ref : constant Ref := (Kind => No_Slot, Ordinal => 0);

   type Symbolic_Instruction is record
      Op              : Programs.Operation;
      Target, A, B, C : Ref;
   end record;

   package Source_Vectors is new Ada.Containers.Vectors (Natural, Programs.Input_Source, Programs."=");
   package Value_Vectors is new Ada.Containers.Vectors (Natural, Programs.Value, Interfaces."=");
   package Instruction_Vectors is new Ada.Containers.Vectors (Natural, Symbolic_Instruction);

   type Builder is tagged record
      Sources   : Source_Vectors.Vector;
      Constants : Value_Vectors.Vector;
      Variables : Value_Vectors.Vector;
      Code      : Instruction_Vectors.Vector;
   end record;
   --  A program being written. Slots are allocated as they are needed, and Finish lays them out as inputs, constants
   --  and variables.

   function Input (This : in out Builder; Source : Programs.Input_Source) return Ref;
   --  The slot reading Source, the same one each time.

   function Const (This : in out Builder; Value : Long_Float) return Ref;
   --  A slot holding Value rounded to a program value, shared with other constants of the same value.

   function Variable (This : in out Builder; Initial : Long_Float := 0.0) return Ref;
   --  A new variable starting at Initial.

   procedure Emit (This : in out Builder; Op : Programs.Operation; Target, A : Ref; B, C : Ref := No_Ref);

   function Apply (This : in out Builder; Op : Programs.Operation; A : Ref; B, C : Ref := No_Ref) return Ref;
   --  Emit Op into a new variable and return it.

   function Finish (This : Builder; Duty : Ref; Fault : Ref := No_Ref) return Thermal_Program;
   --  Raise Program_Too_Large if the program does not fit.

end Prunt.Thermal_Control;
