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

with Prunt.Thermal_Control;

private with Ada.Containers.Vectors;

generic
   with package Control is new Prunt.Thermal_Control (<>);
package Prunt.Thermal_Tuning is
   --  Heater tuning that the server runs: it drives the heater through tuning programs on the board, records what it
   --  measures, and works out the parameters itself. Both tuners are fed samples and answer with commands, and do
   --  not wait or touch hardware, so the heaters module runs them against the board and the tests against a
   --  simulated heater in simulated time.

   Maximum_Tuned_Fans : constant := 4;

   type Fan_Index is range 1 .. Maximum_Tuned_Fans;

   type Fan_Duties is array (Fan_Index) of Dimensionless;
   --  Duties of the fans whose cooling is being measured, in the order the heater's settings list them. Only the
   --  first Fan_Count are used.

   type Tuning_Sample is record
      At_Time  : Time;
      --  Since the start of tuning.
      Measured : Temperature;
      Duty     : Dimensionless;
      --  The duty the board applies now.
   end record;

   type Tuner_Command is record
      Program      : Control.Thermal_Program;
      Set_Program  : Boolean := False;
      --  Send Program to the board.
      Duty         : Dimensionless := 0.0;
      Amplitude    : Dimensionless := 0.0;
      Set_Channels : Boolean := False;
      --  Set Control.Duty_Channel to Duty and Control.Relay_Amplitude_Channel to Amplitude.
      Target       : Temperature := 0.0 * celsius;
      Set_Target   : Boolean := False;
      Fans         : Fan_Duties := [others => 0.0];
      Set_Fans     : Boolean := False;
      Message      : Virtual_String;
      --  A line of progress to report, or empty.
      Finished     : Boolean := False;
      Failed       : Boolean := False;
      --  With Finished: Message says why.
   end record;
   --  What the tuner wants done after a sample. The fields that are not set mean no change.

   type Recording is tagged private;
   --  Samples with the fan duties at each.

   procedure Append (This : in out Recording; Sample : Tuning_Sample; Fans : Fan_Duties);

   function Length (This : Recording) return Natural;

   --  MPC tuning.

   type Fan_Curves is array (Fan_Index) of Control.Fan_Curve;

   type Fitted_Model is record
      Block_Heat_Capacity   : Heat_Capacity := 20.0 * joule / celsius;
      Sensor_Responsiveness : Frequency := 0.3 * hertz;
      Ambient_Transfer      : Thermal_Conductance := 0.07 * watt / celsius;
      Fans                  : Fan_Curves := [others => [others => 0.0 * watt / celsius]];
      RMS_Error             : Temperature := 0.0 * celsius;
      --  How far, in root mean square, the model's sensor temperature was from the measurements over the run.
   end record;

   type MPC_Tuning_Settings is record
      Target              : Temperature;
      --  The temperature to hold while measuring the heat transfer.
      Heater_Power        : Power;
      Ambient             : Temperature;
      Maximum_Temperature : Temperature;
      --  Tuning fails at once above this.
      Fan_Count           : Natural range 0 .. Maximum_Tuned_Fans := 0;
      Period              : Time;
      --  The board's control period.
      Base                : Control.MPC_Settings;
      --  The settings that tuning does not measure, such as the response time, used for the holds.
   end record;

   type MPC_Tuner is tagged private;

   procedure Start (Tuner : out MPC_Tuner; Settings : MPC_Tuning_Settings);

   procedure Step (Tuner : in out MPC_Tuner; Sample : Tuning_Sample; Command : out Tuner_Command);
   --  Give the tuner the latest sample, at least every Period. The first command after Start sets the program.

   function Result (Tuner : MPC_Tuner) return Fitted_Model;
   --  Once a command has said Finished without Failed.

   function Fit_Model
     (Data         : Recording;
      Heater_Power : Power;
      Ambient      : Temperature;
      Fan_Count    : Natural;
      Start        : Fitted_Model;
      Fit_Fans     : Boolean;
      From         : Positive := 1) return Fitted_Model;
   --  Fit the model's heat capacity, responsiveness and ambient transfer, and the fan curves with Fit_Fans, to Data
   --  from sample From on by least squares (Levenberg-Marquardt), starting from Start. The model is replayed with the
   --  recorded duties and fan duties, from the block and sensor both at the first sample's temperature plus a
   --  fitted offset of the block.

   --  PID tuning.

   type PID_Tuning_Rule is (Ziegler_Nichols, Some_Overshoot, No_Overshoot, Tyreus_Luyben, Cohen_Coon);
   --  Ways to turn the relay test into gains. Cohen_Coon goes through a first-order plus dead time model, the others
   --  through the ultimate gain and period.

   type PID_Gains is record
      Proportional_Scale : Inverse_Temperature;
      Integral_Scale     : Frequency_Over_Temperature;
      Derivative_Scale   : Time_Over_Temperature;
      Available          : Boolean;
      --  False when the measurements do not allow the rule, which only happens for Cohen_Coon.
   end record;

   type PID_Gain_Array is array (PID_Tuning_Rule) of PID_Gains;

   type Relay_Result is record
      Ultimate_Gain   : Inverse_Temperature;
      Ultimate_Period : Time;
      Middle_Duty     : Dimensionless;
      --  The duty that the adaptive relay settled on, which holds the target on average.
      Static_Gain     : Temperature;
      --  Temperature rise above ambient per unit of duty.
      Time_Constant   : Time;
      Dead_Time       : Time;
      --  Of the first-order plus dead time model, 0 when it could not be worked out.
      Gains           : PID_Gain_Array;
   end record;

   type Relay_Tuning_Settings is record
      Target              : Temperature;
      Ambient             : Temperature;
      Maximum_Temperature : Temperature;
      Hysteresis          : Temperature := 1.0 * celsius;
      --  The relay switches this far apart around the target, which keeps sensor noise from switching it.
      Amplitude           : Dimensionless := 0.5;
      --  The largest step of the duty either side of its middle.
      Cycles              : Positive := 5;
      --  Symmetric cycles to measure once the relay has settled.
   end record;

   type Relay_Tuner is tagged private;

   procedure Start (Tuner : out Relay_Tuner; Settings : Relay_Tuning_Settings);

   procedure Step (Tuner : in out Relay_Tuner; Sample : Tuning_Sample; Command : out Tuner_Command);

   function Result (Tuner : Relay_Tuner) return Relay_Result;

   function Gains_For
     (Ultimate_Gain : Inverse_Temperature; Ultimate_Period : Time; Static_Gain : Temperature) return Relay_Result;
   --  Work out the first-order plus dead time model and the gains of every rule from a relay test's results. The
   --  Middle_Duty of the result is 0.

private

   type Sample_With_Fans is record
      Sample : Tuning_Sample;
      Fans   : Fan_Duties;
   end record;

   package Sample_Vectors is new Ada.Containers.Vectors (Positive, Sample_With_Fans);

   type Recording is tagged record
      Samples : Sample_Vectors.Vector;
   end record;

   type MPC_Phase is (Cooling, Resting, Heating, Coasting, Settling, Measuring, Tuned, Stopped);
   --  Cooling to near ambient with the fans on, resting with everything off, heating at full power, coasting with the
   --  heater off, then for the fans off and for each fan level: settling under MPC, then measuring the power.

   type MPC_Tuner is tagged record
      Settings           : MPC_Tuning_Settings;
      Phase              : MPC_Phase := Cooling;
      Phase_Start        : Time := 0.0 * s;
      Started            : Boolean := False;
      Data               : Recording;
      Fans               : Fan_Duties := [others => 0.0];
      Fan                : Natural := 0;
      --  The fan being measured, or 0 while measuring with every fan off.
      Level              : Natural := 0;
      --  The fan's level, 1 .. 4 for 25 % .. 100 %.
      Estimate           : Fitted_Model;
      Fastest_Rise       : Temperature_Rate := 0.0 * celsius / s;
      Window_Duty        : Long_Float := 0.0;
      Window_Temperature : Long_Float := 0.0;
      Window_Time        : Long_Float := 0.0;
      Window_First       : Temperature := 0.0 * celsius;
      Window_Last        : Temperature := 0.0 * celsius;
      Off_Transfer       : Long_Float := 0.0;
      --  W/K, measured with every fan off.
      Measured_Curves    : Fan_Curves;
      Heat_Start         : Positive := 1;
      --  The first sample after cooling, from which on the fits replay the recording.
      Result_Model       : Fitted_Model;
   end record;

   type Relay_Tuner is tagged record
      Settings       : Relay_Tuning_Settings;
      Started        : Boolean := False;
      Middle         : Dimensionless := 0.5;
      Amplitude      : Dimensionless := 0.5;
      High_Side      : Boolean := True;
      Side_Start     : Time := 0.0 * s;
      Switches       : Natural := 0;
      --  How many times the relay has switched.
      Extreme        : Temperature := 0.0 * celsius;
      --  The lowest temperature on the high side, or the highest on the low side, so far.
      Last_Peak      : Temperature := 0.0 * celsius;
      Last_Valley    : Temperature := 0.0 * celsius;
      Last_High_Time : Time := 0.0 * s;
      Last_Low_Time  : Time := 0.0 * s;
      Levels_Pending : Boolean := True;
      --  New duties were sent and the board has not shown one yet.
      Levels_Set_At  : Time := 0.0 * s;
      Good_Periods   : Natural := 0;
      Sum_Period     : Time := 0.0 * s;
      Sum_Swing      : Temperature := 0.0 * celsius;
      Finished       : Boolean := False;
      Result_Value   : Relay_Result;
   end record;

end Prunt.Thermal_Tuning;
