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

with Ada.Characters.Conversions;
with Ada.Numerics;
with Ada.Numerics.Long_Elementary_Functions;
with VSS.Strings;

package body Prunt.Thermal_Tuning is

   use Ada.Numerics.Long_Elementary_Functions;

   function Text (Message : String) return Virtual_String
   is (VSS.Strings.To_Virtual_String (Ada.Characters.Conversions.To_Wide_Wide_String (Message)));
   --  Message, whose characters are Latin-1 as String literals are, such as "°", as a Virtual_String.

   function Image (Value : Long_Float; Decimals : Natural := 2) return String;
   --  Value with Decimals digits after the point.

   function Image (Value : Long_Float; Decimals : Natural := 2) return String is
      Scale    : constant Long_Long_Integer := 10**Decimals;
      Clipped  : constant Long_Float := Long_Float'Max (-1.0E12, Long_Float'Min (1.0E12, Value));
      Rounded  : constant Long_Long_Integer := Long_Long_Integer (Clipped * Long_Float (Scale));
      Whole    : constant String := Long_Long_Integer'Image (abs Rounded / Scale);
      Fraction : constant String := Long_Long_Integer'Image (abs Rounded mod Scale + Scale);
      Sign     : constant String := (if Rounded < 0 then "-" else "");
   begin
      if Decimals = 0 then
         return Sign & Whole (Whole'First + 1 .. Whole'Last);
      end if;
      return Sign & Whole (Whole'First + 1 .. Whole'Last) & "." & Fraction (Fraction'First + 2 .. Fraction'Last);
   end Image;

   procedure Append (This : in out Recording; Sample : Tuning_Sample; Fans : Fan_Duties) is
   begin
      This.Samples.Append (Sample_With_Fans'(Sample => Sample, Fans => Fans));
   end Append;

   function Length (This : Recording) return Natural
   is (Natural (This.Samples.Length));

   --  Model fitting.

   Fixed_Parameters   : constant := 4;
   Maximum_Parameters : constant := Fixed_Parameters + 4 * Maximum_Tuned_Fans;

   subtype Parameter_Index is Positive range 1 .. Maximum_Parameters;

   type Parameter_Vector is array (Parameter_Index) of Long_Float;
   --  1: log of the heat capacity in J/K, 2: log of the responsiveness in 1/s, 3: log of the ambient transfer in W/K,
   --  4: how far the block starts above the sensor in K, then the fan curves in W/K, four points per fan.

   type Parameter_Matrix is array (Parameter_Index, Parameter_Index) of Long_Float;

   package Long_Float_Vectors is new Ada.Containers.Vectors (Positive, Long_Float);
   package Column_Vectors is new Ada.Containers.Vectors (Positive, Parameter_Vector);

   function Fan_Point (Fan, Point : Positive) return Parameter_Index
   is (Fixed_Parameters + 4 * (Fan - 1) + Point);

   procedure Limit (P : in out Parameter_Vector);
   --  Keep the logarithmic parameters within physically plausible ranges, so that a wild step cannot overflow.

   procedure Limit (P : in out Parameter_Vector) is
   begin
      P (1) := Long_Float'Max (Log (1.0E-3), Long_Float'Min (Log (1.0E6), P (1)));
      P (2) := Long_Float'Max (Log (1.0E-4), Long_Float'Min (Log (1.0E2), P (2)));
      P (3) := Long_Float'Max (Log (1.0E-6), Long_Float'Min (Log (1.0E3), P (3)));
      P (4) := Long_Float'Max (-1.0E3, Long_Float'Min (1.0E3, P (4)));
      for I in Fixed_Parameters + 1 .. Maximum_Parameters loop
         P (I) := Long_Float'Max (-1.0E3, Long_Float'Min (1.0E3, P (I)));
      end loop;
   end Limit;

   function Curve_Transfer (P : Parameter_Vector; Fan : Positive; Duty : Dimensionless) return Long_Float;
   --  The extra transfer of a fan at Duty, in W/K, along its curve.

   function Curve_Transfer (P : Parameter_Vector; Fan : Positive; Duty : Dimensionless) return Long_Float is
      X        : constant Long_Float := Long_Float'Max (0.0, Long_Float'Min (1.0, Long_Float (Duty)));
      Segment  : constant Positive := Positive'Min (4, Natural (Long_Float'Floor (X * 4.0)) + 1);
      Low      : constant Long_Float := (if Segment = 1 then 0.0 else P (Fan_Point (Fan, Segment - 1)));
      High     : constant Long_Float := P (Fan_Point (Fan, Segment));
      Fraction : constant Long_Float := X * 4.0 - Long_Float (Segment - 1);
   begin
      return Low + (High - Low) * Fraction;
   end Curve_Transfer;

   procedure Replay
     (Data         : Recording;
      P            : Parameter_Vector;
      Heater_Power : Long_Float;
      Ambient      : Long_Float;
      Fan_Count    : Natural;
      From         : Positive;
      Residuals    : in out Long_Float_Vectors.Vector;
      Cost         : out Long_Float);
   --  Replay the model over Data from sample From with the recorded duties, leaving the measured minus modelled
   --  sensor temperature of each later sample in Residuals, 0 for the others, and their sum of squares in Cost.

   procedure Replay
     (Data         : Recording;
      P            : Parameter_Vector;
      Heater_Power : Long_Float;
      Ambient      : Long_Float;
      Fan_Count    : Natural;
      From         : Positive;
      Residuals    : in out Long_Float_Vectors.Vector;
      Cost         : out Long_Float)
   is
      Capacity : constant Long_Float := Exp (P (1));
      Rate     : constant Long_Float := Exp (P (2));
      Transfer : constant Long_Float := Exp (P (3));
      First    : constant Sample_With_Fans := Data.Samples (From);
      Sensor   : Long_Float := Long_Float (First.Sample.Measured / celsius);
      Block    : Long_Float := Sensor + P (4);
   begin
      Residuals.Set_Length (Data.Samples.Length);
      for K in 1 .. From loop
         Residuals (K) := 0.0;
      end loop;
      Cost := 0.0;
      for K in From + 1 .. Natural (Data.Samples.Length) loop
         declare
            Previous : constant Sample_With_Fans := Data.Samples (K - 1);
            Current  : constant Sample_With_Fans := Data.Samples (K);
            Dt       : constant Long_Float := Long_Float ((Current.Sample.At_Time - Previous.Sample.At_Time) / s);
         begin
            if Dt > 0.0 then
               declare
                  H    : Long_Float := Transfer;
                  Rise : Long_Float;
                  A    : constant Long_Float := Exp (-Rate * Dt);
                  B    : constant Long_Float :=
                    (if Rate * Dt < 1.0E-6 then Rate * Dt * Dt / 2.0 else Dt - (1.0 - A) / Rate);
               begin
                  for F in 1 .. Fan_Count loop
                     H := H + Curve_Transfer (P, F, Previous.Fans (Fan_Index (F)));
                  end loop;
                  Rise := (Heater_Power * Long_Float (Previous.Sample.Duty) - H * (Block - Ambient)) / Capacity;
                  Sensor := A * Sensor + (1.0 - A) * Block + B * Rise;
                  Block := Block + Rise * Dt;
               end;
            end if;

            Residuals (K) := Long_Float (Current.Sample.Measured / celsius) - Sensor;
            Cost := Cost + Residuals (K) * Residuals (K);
         end;
      end loop;

      if not (Cost <= Long_Float'Last) then
         Cost := Long_Float'Last;
      end if;
   end Replay;

   procedure Solve
     (A : Parameter_Matrix; B : Parameter_Vector; N : Positive; X : out Parameter_Vector; Ok : out Boolean);
   --  Solve A X = B for the leading N by N block of the symmetric positive definite A, by Cholesky decomposition.

   procedure Solve
     (A : Parameter_Matrix; B : Parameter_Vector; N : Positive; X : out Parameter_Vector; Ok : out Boolean)
   is
      L : Parameter_Matrix := [others => [others => 0.0]];
      Y : Parameter_Vector := [others => 0.0];
   begin
      X := [others => 0.0];
      Ok := False;
      for I in 1 .. N loop
         for J in 1 .. I loop
            declare
               Sum : Long_Float := A (I, J);
            begin
               for K in 1 .. J - 1 loop
                  Sum := Sum - L (I, K) * L (J, K);
               end loop;
               if I = J then
                  if not (Sum > 0.0) then
                     return;
                  end if;
                  L (I, I) := Sqrt (Sum);
               else
                  L (I, J) := Sum / L (J, J);
               end if;
            end;
         end loop;
      end loop;

      for I in 1 .. N loop
         declare
            Sum : Long_Float := B (I);
         begin
            for K in 1 .. I - 1 loop
               Sum := Sum - L (I, K) * Y (K);
            end loop;
            Y (I) := Sum / L (I, I);
         end;
      end loop;

      for I in reverse 1 .. N loop
         declare
            Sum : Long_Float := Y (I);
         begin
            for K in I + 1 .. N loop
               Sum := Sum - L (K, I) * X (K);
            end loop;
            X (I) := Sum / L (I, I);
         end;
      end loop;
      Ok := True;
   end Solve;

   function Fit_Model
     (Data         : Recording;
      Heater_Power : Power;
      Ambient      : Temperature;
      Fan_Count    : Natural;
      Start        : Fitted_Model;
      Fit_Fans     : Boolean;
      From         : Positive := 1) return Fitted_Model
   is
      Power_W   : constant Long_Float := Long_Float (Heater_Power / watt);
      Ambient_C : constant Long_Float := Long_Float (Ambient / celsius);
      Count     : constant Positive := Fixed_Parameters + (if Fit_Fans then 4 * Fan_Count else 0);
      P         : Parameter_Vector := [others => 0.0];
      Residuals : Long_Float_Vectors.Vector;
      Trial     : Long_Float_Vectors.Vector;
      Cost      : Long_Float;
      Lambda    : Long_Float := 1.0E-3;
      Columns   : Column_Vectors.Vector;
   begin
      if Length (Data) < From + 10 then
         raise Constraint_Error with "Too few samples to fit a heater model.";
      end if;

      P (1) := Log (Long_Float (Start.Block_Heat_Capacity * celsius / joule));
      P (2) := Log (Long_Float (Start.Sensor_Responsiveness * s));
      P (3) := Log (Long_Float (Start.Ambient_Transfer * celsius / watt));
      P (4) := 0.0;
      for F in 1 .. Fan_Count loop
         for Point in 1 .. 4 loop
            P (Fan_Point (F, Point)) := Long_Float (Start.Fans (Fan_Index (F)) (Point) * celsius / watt);
         end loop;
      end loop;
      Limit (P);

      Replay (Data, P, Power_W, Ambient_C, Fan_Count, From, Residuals, Cost);
      Columns.Set_Length (Data.Samples.Length);

      for Iteration in 1 .. 100 loop
         declare
            Normal   : Parameter_Matrix := [others => [others => 0.0]];
            Gradient : Parameter_Vector := [others => 0.0];
            Improved : Boolean := False;
         begin
            for J in 1 .. Count loop
               declare
                  Shifted : Parameter_Vector := P;
                  Step    : constant Long_Float := 1.0E-5 * Long_Float'Max (1.0, abs P (J));
                  Ignored : Long_Float;
               begin
                  Shifted (J) := P (J) + Step;
                  Replay (Data, Shifted, Power_W, Ambient_C, Fan_Count, From, Trial, Ignored);
                  for K in 1 .. Natural (Data.Samples.Length) loop
                     declare
                        Column : Parameter_Vector := Columns (K);
                     begin
                        Column (J) := (Trial (K) - Residuals (K)) / Step;
                        Columns (K) := Column;
                     end;
                  end loop;
               end;
            end loop;

            for K in 1 .. Natural (Data.Samples.Length) loop
               declare
                  Row : constant Parameter_Vector := Columns (K);
               begin
                  for I in 1 .. Count loop
                     Gradient (I) := Gradient (I) - Row (I) * Residuals (K);
                     for J in 1 .. I loop
                        Normal (I, J) := Normal (I, J) + Row (I) * Row (J);
                     end loop;
                  end loop;
               end;
            end loop;
            for I in 1 .. Count loop
               for J in I + 1 .. Count loop
                  Normal (I, J) := Normal (J, I);
               end loop;
            end loop;

            while Lambda < 1.0E12 loop
               declare
                  Damped    : Parameter_Matrix := Normal;
                  Change    : Parameter_Vector;
                  Ok        : Boolean;
                  Candidate : Parameter_Vector := P;
                  New_Cost  : Long_Float;
               begin
                  for I in 1 .. Count loop
                     Damped (I, I) := Normal (I, I) * (1.0 + Lambda) + 1.0E-12;
                  end loop;
                  Solve (Damped, Gradient, Count, Change, Ok);
                  if Ok then
                     for I in 1 .. Count loop
                        Candidate (I) := P (I) + Change (I);
                     end loop;
                     Limit (Candidate);
                     Replay (Data, Candidate, Power_W, Ambient_C, Fan_Count, From, Trial, New_Cost);
                     if New_Cost < Cost then
                        Improved := Cost - New_Cost > 1.0E-12 * Cost;
                        P := Candidate;
                        Cost := New_Cost;
                        Residuals := Trial;
                        Lambda := Long_Float'Max (1.0E-9, Lambda / 10.0);
                        exit;
                     end if;
                  end if;
                  Lambda := Lambda * 10.0;
               end;
            end loop;

            exit when not Improved or else Iteration = 100;
         end;
      end loop;

      return Result : Fitted_Model := Start do
         Result.Block_Heat_Capacity := Dimensionless (Exp (P (1))) * joule / celsius;
         Result.Sensor_Responsiveness := Dimensionless (Exp (P (2))) * hertz;
         Result.Ambient_Transfer := Dimensionless (Exp (P (3))) * watt / celsius;
         if Fit_Fans then
            for F in 1 .. Fan_Count loop
               for Point in 1 .. 4 loop
                  Result.Fans (Fan_Index (F)) (Point) := Dimensionless (P (Fan_Point (F, Point))) * watt / celsius;
               end loop;
            end loop;
         end if;
         Result.RMS_Error := Dimensionless (Sqrt (Cost / Long_Float (Length (Data) - From))) * celsius;
      end return;
   end Fit_Model;

   --  MPC tuning.

   Near_Ambient     : constant Temperature := 15.0 * celsius;
   Rest_Time        : constant Time := 10.0 * s;
   Coast_Time       : constant Time := 15.0 * s;
   Off_Settle_Time  : constant Time := 30.0 * s;
   Fan_Settle_Time  : constant Time := 20.0 * s;
   Settle_Limit     : constant Time := 240.0 * s;
   Off_Measure_Time : constant Time := 30.0 * s;
   Fan_Measure_Time : constant Time := 20.0 * s;
   Cooling_Limit    : constant Time := 1800.0 * s;
   Heating_Limit    : constant Time := 1200.0 * s;

   function Earlier_Sample (Data : Recording; Before : Time) return Tuning_Sample;
   --  The latest recorded sample at least Before ago from the last, or the first.

   function Earlier_Sample (Data : Recording; Before : Time) return Tuning_Sample is
      Last : constant Time := Data.Samples.Last_Element.Sample.At_Time;
   begin
      for K in reverse 1 .. Natural (Data.Samples.Length) loop
         if Last - Data.Samples (K).Sample.At_Time >= Before then
            return Data.Samples (K).Sample;
         end if;
      end loop;
      return Data.Samples.First_Element.Sample;
   end Earlier_Sample;

   function Hold_Program (Tuner : MPC_Tuner) return Control.Thermal_Program;
   --  An MPC program with the current estimates, without fans, for the holds.

   function Hold_Program (Tuner : MPC_Tuner) return Control.Thermal_Program is
      Model : Control.MPC_Settings := Tuner.Settings.Base;
      None  : Control.Fan_Effect_Array (1 .. 0);
   begin
      Model.Heater_Power := Tuner.Settings.Heater_Power;
      Model.Block_Heat_Capacity := Tuner.Estimate.Block_Heat_Capacity;
      Model.Sensor_Responsiveness := Tuner.Estimate.Sensor_Responsiveness;
      Model.Ambient_Transfer := Tuner.Estimate.Ambient_Transfer;
      Model.Ambient := (From_Thermistor => False, Temperature_Value => Tuner.Settings.Ambient);
      Model.Departure := (Enabled => False);
      Model.Maximum_Unexplained_Loss := Tuner.Settings.Heater_Power;
      --  The holds with a fan on leave its cooling to the unexplained loss, as the fan's curve is what they measure,
      --  so the setting's cap, which can be smaller than a fan's effect, does not apply.
      Model.Compensate_Supply_Voltage := False;
      return Control.MPC_Program (Model, None, Tuner.Settings.Period, (Enabled => False));
   end Hold_Program;

   procedure Start (Tuner : out MPC_Tuner; Settings : MPC_Tuning_Settings) is
   begin
      Tuner :=
        (Settings        => Settings,
         Estimate        =>
           (Block_Heat_Capacity   => 20.0 * joule / celsius,
            Sensor_Responsiveness => 0.3 * hertz,
            Ambient_Transfer      =>
              0.25 * Settings.Heater_Power / Temperature'Max (10.0 * celsius, Settings.Target - Settings.Ambient),
            Fans                  => [others => [others => 0.0 * watt / celsius]],
            RMS_Error             => 0.0 * celsius),
         Measured_Curves => [others => [others => 0.0 * watt / celsius]],
         others          => <>);
      Tuner.Result_Model := Tuner.Estimate;
   end Start;

   procedure Step (Tuner : in out MPC_Tuner; Sample : Tuning_Sample; Command : out Tuner_Command) is
      Settings : MPC_Tuning_Settings renames Tuner.Settings;
      Elapsed  : Time;

      procedure Enter (Phase : MPC_Phase; Message : String);
      procedure Fail (Message : String);
      procedure Set_Duty (Duty : Dimensionless);
      procedure Set_Fans (Fan : Natural; Duty : Dimensionless);
      --  Set Fan to Duty and every other fan off, or every fan to Duty when Fan is 0.
      procedure Finish_Measurement;
      procedure Next_Measurement;

      procedure Enter (Phase : MPC_Phase; Message : String) is
      begin
         Tuner.Phase := Phase;
         Tuner.Phase_Start := Sample.At_Time;
         if Message /= "" then
            Command.Message := Text (Message);
         end if;
      end Enter;

      procedure Fail (Message : String) is
      begin
         Enter (Stopped, Message);
         Command.Program := Control.Fixed_Duty_Program;
         Command.Set_Program := True;
         Command.Duty := 0.0;
         Command.Set_Channels := True;
         Command.Target := 0.0 * celsius;
         Command.Set_Target := True;
         Tuner.Fans := [others => 0.0];
         Command.Fans := Tuner.Fans;
         Command.Set_Fans := True;
         Command.Finished := True;
         Command.Failed := True;
      end Fail;

      procedure Set_Duty (Duty : Dimensionless) is
      begin
         Command.Duty := Duty;
         Command.Set_Channels := True;
      end Set_Duty;

      procedure Set_Fans (Fan : Natural; Duty : Dimensionless) is
      begin
         for F in Fan_Index loop
            Tuner.Fans (F) :=
              (if Natural (F) <= Settings.Fan_Count and then (Fan = 0 or else Natural (F) = Fan) then Duty else 0.0);
         end loop;
         Command.Fans := Tuner.Fans;
         Command.Set_Fans := True;
      end Set_Fans;

      procedure Next_Measurement is
      begin
         if Tuner.Fan = 0 then
            Tuner.Fan := 1;
            Tuner.Level := 1;
         elsif Tuner.Level < 4 then
            Tuner.Level := Tuner.Level + 1;
         else
            Tuner.Fan := Tuner.Fan + 1;
            Tuner.Level := 1;
         end if;

         if Tuner.Fan > Settings.Fan_Count then
            Set_Fans (0, 0.0);
            declare
               Start_Model : Fitted_Model := Tuner.Estimate;
            begin
               Start_Model.Ambient_Transfer := Dimensionless (Tuner.Off_Transfer) * watt / celsius;
               Start_Model.Fans := Tuner.Measured_Curves;
               Tuner.Result_Model :=
                 Fit_Model
                   (Tuner.Data,
                    Settings.Heater_Power,
                    Settings.Ambient,
                    Settings.Fan_Count,
                    Start_Model,
                    True,
                    Tuner.Heat_Start);
            end;
            Enter
              (Tuned,
               "Heater model tuned: block heat capacity "
               & Image (Long_Float (Tuner.Result_Model.Block_Heat_Capacity * celsius / joule))
               & " J/K, sensor responsiveness "
               & Image (Long_Float (Tuner.Result_Model.Sensor_Responsiveness * s), 4)
               & " /s, ambient transfer "
               & Image (Long_Float (Tuner.Result_Model.Ambient_Transfer * celsius / watt), 4)
               & " W/K, fit within "
               & Image (Long_Float (Tuner.Result_Model.RMS_Error / celsius))
               & " °C RMS.");
            Command.Program := Control.Fixed_Duty_Program;
            Command.Set_Program := True;
            Set_Duty (0.0);
            Command.Target := 0.0 * celsius;
            Command.Set_Target := True;
            Command.Finished := True;
         else
            Set_Fans (Tuner.Fan, 0.25 * Dimensionless (Tuner.Level));
            Enter (Settling, "Measuring fan" & Tuner.Fan'Image & " at" & Natural'Image (25 * Tuner.Level) & " %.");
         end if;
      end Next_Measurement;

      procedure Finish_Measurement is
         Duty        : constant Long_Float := Tuner.Window_Duty / Tuner.Window_Time;
         Average     : constant Long_Float := Tuner.Window_Temperature / Tuner.Window_Time;
         Stored      : constant Long_Float :=
           Long_Float (Tuner.Estimate.Block_Heat_Capacity * (Tuner.Window_First - Tuner.Window_Last) / joule)
           / Tuner.Window_Time;
         Power_Value : constant Long_Float := Long_Float (Settings.Heater_Power / watt) * Duty + Stored;
         Above       : constant Long_Float := Average - Long_Float (Settings.Ambient / celsius);
         Transfer    : constant Long_Float := (if Above > 1.0 then Power_Value / Above else 0.0);
      begin
         if Tuner.Fan = 0 then
            Tuner.Off_Transfer := Transfer;
            Command.Message :=
              Text ("Heat loss with the fans off: " & Image (Power_Value) & " W at " & Image (Average) & " °C.");
         else
            Tuner.Measured_Curves (Fan_Index (Tuner.Fan)) (Tuner.Level) :=
              Dimensionless (Transfer - Tuner.Off_Transfer) * watt / celsius;
            Command.Message :=
              Text
                ("Heat loss with fan"
                 & Tuner.Fan'Image
                 & " at"
                 & Natural'Image (25 * Tuner.Level)
                 & " %: "
                 & Image (Power_Value)
                 & " W.");
         end if;
      end Finish_Measurement;
   begin
      Command := (others => <>);

      if Tuner.Phase in Tuned | Stopped then
         Command.Finished := True;
         Command.Failed := Tuner.Phase = Stopped;
         return;
      end if;

      if not Tuner.Started then
         Tuner.Started := True;
         Command.Program := Control.Fixed_Duty_Program;
         Command.Set_Program := True;
         Set_Duty (0.0);
         Command.Target := 0.0 * celsius;
         Command.Set_Target := True;
         if Sample.Measured > Settings.Ambient + Near_Ambient then
            Set_Fans (0, 1.0);
            Enter (Cooling, "Cooling toward ambient before heating.");
         else
            Set_Fans (0, 0.0);
            Tuner.Heat_Start := Length (Tuner.Data) + 1;
            Enter (Resting, "Letting the heater settle before heating.");
         end if;
      end if;

      Tuner.Data.Append (Sample, Tuner.Fans);
      Elapsed := Sample.At_Time - Tuner.Phase_Start;

      if Sample.Measured > Settings.Maximum_Temperature then
         Fail
           ("Tuning stopped: the temperature rose above "
            & Image (Long_Float (Settings.Maximum_Temperature / celsius), 0)
            & " °C.");
         return;
      end if;

      case Tuner.Phase is
         when Cooling         =>
            declare
               Then_Sample : constant Tuning_Sample := Earlier_Sample (Tuner.Data, 60.0 * s);
            begin
               if Sample.Measured <= Settings.Ambient + Near_Ambient
                 or else (Elapsed > 60.0 * s and then Then_Sample.Measured - Sample.Measured < 1.0 * celsius)
               then
                  Set_Fans (0, 0.0);
                  Tuner.Heat_Start := Length (Tuner.Data) + 1;
                  Enter (Resting, "");
               elsif Elapsed > Cooling_Limit then
                  Fail ("Tuning stopped: the heater did not cool toward ambient.");
               end if;
            end;

         when Resting         =>
            if Elapsed >= Rest_Time then
               Set_Duty (1.0);
               Command.Target := Settings.Target;
               Command.Set_Target := True;
               Enter (Heating, "Heating at full power.");
            end if;

         when Heating         =>
            declare
               Then_Sample : constant Tuning_Sample := Earlier_Sample (Tuner.Data, 1.0 * s);
               Switch_At   : constant Temperature :=
                 Settings.Target - Temperature'Max (10.0 * celsius, 0.1 * (Settings.Target - Settings.Ambient));
            begin
               if Sample.At_Time > Then_Sample.At_Time then
                  Tuner.Fastest_Rise :=
                    Temperature_Rate'Max
                      (Tuner.Fastest_Rise,
                       (Sample.Measured - Then_Sample.Measured) / (Sample.At_Time - Then_Sample.At_Time));
               end if;

               if Sample.Measured >= Switch_At then
                  Set_Duty (0.0);
                  Enter (Coasting, "");
               elsif Elapsed > Heating_Limit then
                  Fail ("Tuning stopped: the heater did not reach the target at full power.");
               end if;
            end;

         when Coasting        =>
            if Elapsed >= Coast_Time then
               if Tuner.Fastest_Rise > 0.0 * celsius / s then
                  Tuner.Estimate.Block_Heat_Capacity := Settings.Heater_Power / Tuner.Fastest_Rise;
               end if;
               Tuner.Estimate :=
                 Fit_Model
                   (Tuner.Data, Settings.Heater_Power, Settings.Ambient, 0, Tuner.Estimate, False, Tuner.Heat_Start);
               Command.Program := Hold_Program (Tuner);
               Command.Set_Program := True;
               Enter
                 (Settling,
                  "First estimate: block heat capacity "
                  & Image (Long_Float (Tuner.Estimate.Block_Heat_Capacity * celsius / joule))
                  & " J/K, sensor responsiveness "
                  & Image (Long_Float (Tuner.Estimate.Sensor_Responsiveness * s), 4)
                  & " /s. Holding the target to measure heat loss.");
            end if;

         when Settling        =>
            declare
               Then_Sample : constant Tuning_Sample := Earlier_Sample (Tuner.Data, 10.0 * s);
               Slope       : constant Temperature_Rate :=
                 (if Sample.At_Time > Then_Sample.At_Time
                  then (Sample.Measured - Then_Sample.Measured) / (Sample.At_Time - Then_Sample.At_Time)
                  else 0.0 * celsius / s);
            begin
               if Elapsed >= (if Tuner.Fan = 0 then Off_Settle_Time else Fan_Settle_Time)
                 and then abs (Sample.Measured - Settings.Target) <= 1.0 * celsius
                 and then abs Slope <= 0.05 * celsius / s
               then
                  Tuner.Window_Duty := 0.0;
                  Tuner.Window_Temperature := 0.0;
                  Tuner.Window_Time := 0.0;
                  Tuner.Window_First := Sample.Measured;
                  Tuner.Window_Last := Sample.Measured;
                  Enter (Measuring, "");
               elsif Elapsed > Settle_Limit then
                  Fail ("Tuning stopped: the heater did not settle at the target.");
               end if;
            end;

         when Measuring       =>
            declare
               Count    : constant Natural := Length (Tuner.Data);
               Previous : constant Tuning_Sample := Tuner.Data.Samples (Natural'Max (1, Count - 1)).Sample;
               Dt       : constant Long_Float := Long_Float ((Sample.At_Time - Previous.At_Time) / s);
            begin
               if Dt > 0.0 then
                  Tuner.Window_Duty := Tuner.Window_Duty + Long_Float (Previous.Duty) * Dt;
                  Tuner.Window_Temperature := Tuner.Window_Temperature + Long_Float (Previous.Measured / celsius) * Dt;
                  Tuner.Window_Time := Tuner.Window_Time + Dt;
               end if;
               Tuner.Window_Last := Sample.Measured;

               if Tuner.Window_Time >= Long_Float ((if Tuner.Fan = 0 then Off_Measure_Time else Fan_Measure_Time) / s)
               then
                  Finish_Measurement;
                  declare
                     Measurement_Message : constant Virtual_String := Command.Message;
                  begin
                     Next_Measurement;
                     if Command.Message.Is_Empty then
                        Command.Message := Measurement_Message;
                     else
                        Command.Message := Measurement_Message & " " & Command.Message;
                     end if;
                  end;
               end if;
            end;

         when Tuned | Stopped =>
            null;
      end case;
   end Step;

   function Result (Tuner : MPC_Tuner) return Fitted_Model is
   begin
      if Tuner.Phase /= Tuned then
         raise Constraint_Error with "Heater model tuning has not finished.";
      end if;
      return Tuner.Result_Model;
   end Result;

   --  PID tuning.

   function Gains_For
     (Ultimate_Gain : Inverse_Temperature; Ultimate_Period : Time; Static_Gain : Temperature) return Relay_Result
   is
      Ku    : constant Long_Float := Long_Float (Ultimate_Gain * celsius);
      Pu    : constant Long_Float := Long_Float (Ultimate_Period / s);
      Km    : constant Long_Float := Long_Float (Static_Gain / celsius);
      Omega : constant Long_Float := 2.0 * Ada.Numerics.Pi / Pu;

      function Gains (Kp, Ki, Kd : Long_Float) return PID_Gains
      is ((Proportional_Scale => Dimensionless (Kp) / celsius,
           Integral_Scale     => Dimensionless (Ki) / (celsius * s),
           Derivative_Scale   => Dimensionless (Kd) * s / celsius,
           Available          => True));

      Result : Relay_Result :=
        (Ultimate_Gain   => Ultimate_Gain,
         Ultimate_Period => Ultimate_Period,
         Middle_Duty     => 0.0,
         Static_Gain     => Static_Gain,
         Time_Constant   => 0.0 * s,
         Dead_Time       => 0.0 * s,
         Gains           => [others => (Available => False, others => <>)]);
   begin
      Result.Gains (Ziegler_Nichols) := Gains (0.6 * Ku, 1.2 * Ku / Pu, 0.075 * Ku * Pu);
      Result.Gains (Some_Overshoot) := Gains (0.33 * Ku, 0.66 * Ku / Pu, 0.11 * Ku * Pu);
      Result.Gains (No_Overshoot) := Gains (0.2 * Ku, 0.4 * Ku / Pu, 0.2 * Ku * Pu / 3.0);
      declare
         Kp : constant Long_Float := Ku / 2.2;
      begin
         Result.Gains (Tyreus_Luyben) := Gains (Kp, Kp / (2.2 * Pu), Kp * Pu / 6.3);
      end;

      --  A first-order plus dead time model through the relay test, as Taysom and Sorensen's equations (5) and (6):
      --  the static gain fixes the time constant, and the phase at the ultimate frequency the dead time.
      if Km > 0.0 and then Ku * Km > 1.0 then
         declare
            Tau   : constant Long_Float := Sqrt ((Ku * Km)**2 - 1.0) / Omega;
            Theta : constant Long_Float := (Ada.Numerics.Pi - Arctan (Tau * Omega)) / Omega;
         begin
            Result.Time_Constant := Dimensionless (Tau) * s;
            Result.Dead_Time := Dimensionless (Theta) * s;
            if Theta > 0.0 and then Tau > 0.0 then
               declare
                  Ratio : constant Long_Float := Theta / Tau;
                  Kc    : constant Long_Float := (1.0 / Km) * (1.0 / Ratio) * (4.0 / 3.0 + Ratio / 4.0);
                  Ti    : constant Long_Float := Theta * (32.0 + 6.0 * Ratio) / (13.0 + 8.0 * Ratio);
                  Td    : constant Long_Float := 4.0 * Theta / (11.0 + 2.0 * Ratio);
               begin
                  Result.Gains (Cohen_Coon) := Gains (Kc, Kc / Ti, Kc * Td);
               end;
            end if;
         end;
      end if;

      return Result;
   end Gains_For;

   Relay_Limit : constant Time := 3600.0 * s;

   Level_Tolerance : constant Dimensionless := 0.01;
   --  How close the board's duty must be to a relay level to count as it, allowing for the board's PWM resolution.

   procedure Start (Tuner : out Relay_Tuner; Settings : Relay_Tuning_Settings) is
   begin
      Tuner := (Settings => Settings, others => <>);
      Tuner.Amplitude := Dimensionless'Min (0.5, Settings.Amplitude);
   end Start;

   procedure Step (Tuner : in out Relay_Tuner; Sample : Tuning_Sample; Command : out Tuner_Command) is
      Settings : Relay_Tuning_Settings renames Tuner.Settings;

      procedure Fail (Message : String);
      procedure Set_Middle (Middle : Dimensionless);
      --  Move the relay's middle duty, keeping it within 0 .. 1 with its amplitude.

      procedure Fail (Message : String) is
      begin
         Tuner.Finished := True;
         Command.Program := Control.Fixed_Duty_Program;
         Command.Set_Program := True;
         Command.Duty := 0.0;
         Command.Set_Channels := True;
         Command.Target := 0.0 * celsius;
         Command.Set_Target := True;
         Command.Message := Text (Message);
         Command.Finished := True;
         Command.Failed := True;
      end Fail;

      procedure Set_Middle (Middle : Dimensionless) is
      begin
         Tuner.Middle := Dimensionless'Max (0.02, Dimensionless'Min (0.98, Middle));
         Tuner.Amplitude :=
           Dimensionless'Max
             (0.02,
              Dimensionless'Min
                (Dimensionless'Min (0.5, Settings.Amplitude), Dimensionless'Min (Tuner.Middle, 1.0 - Tuner.Middle)));
         Command.Duty := Tuner.Middle;
         Command.Amplitude := Tuner.Amplitude;
         Command.Set_Channels := True;
         Tuner.Levels_Pending := True;
         Tuner.Levels_Set_At := Sample.At_Time;
      end Set_Middle;

      Now_High : Boolean;
   begin
      Command := (others => <>);

      if Tuner.Finished then
         Command.Finished := True;
         return;
      end if;

      if not Tuner.Started then
         Tuner.Started := True;
         Tuner.High_Side := True;
         Tuner.Side_Start := Sample.At_Time;
         Tuner.Extreme := Sample.Measured;
         Command.Program := Control.Relay_Program (Settings.Hysteresis);
         Command.Set_Program := True;
         Command.Duty := Tuner.Middle;
         Command.Amplitude := Tuner.Amplitude;
         Command.Set_Channels := True;
         Command.Target := Settings.Target;
         Command.Set_Target := True;
         Command.Message := Text ("Heating to the target to start the relay test.");
         Tuner.Levels_Pending := True;
         Tuner.Levels_Set_At := Sample.At_Time;
         return;
      end if;

      if Sample.Measured > Settings.Maximum_Temperature then
         Fail
           ("Tuning stopped: the temperature rose above "
            & Image (Long_Float (Settings.Maximum_Temperature / celsius), 0)
            & " °C.");
         return;
      elsif Sample.At_Time > Relay_Limit then
         Fail ("Tuning stopped: the relay test did not settle within an hour.");
         return;
      end if;

      --  The board takes a frame or more to apply new levels, so until it shows them, which at the start is the high
      --  one, the duty is still that of the old levels and says nothing about the side.
      if Tuner.Levels_Pending then
         if abs (Sample.Duty - (Tuner.Middle + Tuner.Amplitude)) <= Level_Tolerance
           or else
             (Tuner.Switches > 0 and then abs (Sample.Duty - (Tuner.Middle - Tuner.Amplitude)) <= Level_Tolerance)
         then
            Tuner.Levels_Pending := False;
         elsif Sample.At_Time - Tuner.Levels_Set_At > 30.0 * s then
            Fail ("Tuning stopped: the board did not apply the relay's duties.");
            return;
         else
            if Tuner.High_Side then
               Tuner.Extreme := Temperature'Min (Tuner.Extreme, Sample.Measured);
            else
               Tuner.Extreme := Temperature'Max (Tuner.Extreme, Sample.Measured);
            end if;
            return;
         end if;
      end if;

      Now_High :=
        abs (Sample.Duty - (Tuner.Middle + Tuner.Amplitude)) < abs (Sample.Duty - (Tuner.Middle - Tuner.Amplitude));

      if Now_High = Tuner.High_Side then
         if Tuner.High_Side then
            Tuner.Extreme := Temperature'Min (Tuner.Extreme, Sample.Measured);
         else
            Tuner.Extreme := Temperature'Max (Tuner.Extreme, Sample.Measured);
         end if;

         --  Taysom and Sorensen's fault recovery: a side that lasts far longer than the last ones means that its duty
         --  can not take the temperature across the target, so that duty becomes the middle.
         declare
            Side_Time : constant Time := Sample.At_Time - Tuner.Side_Start;
            Limit     : constant Time :=
              (if Tuner.Switches >= 3
               then Time'Max (120.0 * s, 6.0 * Time'Max (Tuner.Last_High_Time, Tuner.Last_Low_Time))
               else 1800.0 * s);
         begin
            if Side_Time > Limit then
               if Tuner.High_Side and then Tuner.Middle + Tuner.Amplitude >= 0.999 then
                  Fail ("Tuning stopped: the heater can not reach the target at full power.");
                  return;
               elsif not Tuner.High_Side and then Tuner.Middle - Tuner.Amplitude <= 0.001 then
                  Fail ("Tuning stopped: the heater does not cool below the target while off.");
                  return;
               end if;
               Set_Middle (if Tuner.High_Side then Tuner.Middle + Tuner.Amplitude else Tuner.Middle - Tuner.Amplitude);
               Tuner.Side_Start := Sample.At_Time;
               Tuner.Good_Periods := 0;
               Tuner.Sum_Period := 0.0 * s;
               Tuner.Sum_Swing := 0.0 * celsius;
               Command.Message :=
                 Text
                   ("The relay is not crossing the target, moving its middle duty to "
                    & Image (100.0 * Long_Float (Tuner.Middle), 0)
                    & " %.");
            end if;
         end;
         return;
      end if;

      --  The relay has switched.
      declare
         Side_Time : constant Time := Sample.At_Time - Tuner.Side_Start;
      begin
         Tuner.Switches := Tuner.Switches + 1;
         if Tuner.High_Side then
            Tuner.Last_Valley := Tuner.Extreme;
            Tuner.Last_High_Time := Side_Time;
         else
            Tuner.Last_Peak := Tuner.Extreme;
            Tuner.Last_Low_Time := Side_Time;
         end if;
         Tuner.High_Side := Now_High;
         Tuner.Side_Start := Sample.At_Time;
         Tuner.Extreme := Sample.Measured;
      end;

      --  The first switch ends the heat-up and the second gives the first peak, which the heat-up still shapes, so
      --  a period counts from the fourth switch on, each time the relay turns back on.
      if not Now_High or else Tuner.Switches < 4 then
         return;
      end if;

      declare
         Period   : constant Time := Tuner.Last_High_Time + Tuner.Last_Low_Time;
         Swing    : constant Temperature := Tuner.Last_Peak - Tuner.Last_Valley;
         High     : constant Dimensionless := Tuner.Middle + Tuner.Amplitude;
         Low      : constant Dimensionless := Tuner.Middle - Tuner.Amplitude;
         New_Mid  : constant Dimensionless :=
           (if Swing > 0.0 * celsius
            then Low + (High - Low) * (Settings.Target - Tuner.Last_Valley) / Swing
            else Tuner.Middle);
         --  Taysom and Sorensen's iterative peak based correction, their equation (18).
         Balanced : constant Boolean :=
           Tuner.Last_High_Time > 0.0 * s
           and then Tuner.Last_Low_Time > 0.0 * s
           and then Tuner.Last_High_Time / Tuner.Last_Low_Time in 0.8 .. 1.25
           and then abs (New_Mid - Tuner.Middle) <= 0.01;
      begin
         if Balanced then
            Tuner.Good_Periods := Tuner.Good_Periods + 1;
            Tuner.Sum_Period := Tuner.Sum_Period + Period;
            Tuner.Sum_Swing := Tuner.Sum_Swing + Swing;
         else
            Tuner.Good_Periods := 0;
            Tuner.Sum_Period := 0.0 * s;
            Tuner.Sum_Swing := 0.0 * celsius;
            Set_Middle (New_Mid);
         end if;

         Command.Message :=
           Text
             ("Relay cycle: period "
              & Image (Long_Float (Period / s), 1)
              & " s, swing "
              & Image (Long_Float (Swing / celsius))
              & " °C, middle duty "
              & Image (100.0 * Long_Float (Tuner.Middle), 1)
              & " %"
              & (if Balanced
                 then ", symmetric" & Natural'Image (Tuner.Good_Periods) & " of" & Settings.Cycles'Image
                 else "")
              & ".");

         if Tuner.Good_Periods >= Settings.Cycles then
            declare
               Mean_Period : constant Time := Tuner.Sum_Period / Dimensionless (Tuner.Good_Periods);
               Half_Swing  : constant Temperature := Tuner.Sum_Swing / Dimensionless (2 * Tuner.Good_Periods);
               Band        : constant Temperature := 0.5 * Settings.Hysteresis;
               Square      : constant Dimensionless := (Half_Swing * Half_Swing - Band * Band) / (celsius * celsius);
               Effective   : constant Temperature :=
                 Temperature'Max (0.1 * Half_Swing, (if Square > 0.0 then Square**0.5 * celsius else 0.0 * celsius));
               Ku          : constant Inverse_Temperature := 4.0 * Tuner.Amplitude / (Ada.Numerics.Pi * Effective);
               Km          : constant Temperature :=
                 (Settings.Target - Settings.Ambient) / Dimensionless'Max (0.001, Tuner.Middle);
            begin
               Tuner.Result_Value := Gains_For (Ku, Mean_Period, Km);
               Tuner.Result_Value.Middle_Duty := Tuner.Middle;
               Tuner.Finished := True;
               Command.Program := Control.Fixed_Duty_Program;
               Command.Set_Program := True;
               Command.Duty := 0.0;
               Command.Set_Channels := True;
               Command.Target := 0.0 * celsius;
               Command.Set_Target := True;
               Command.Finished := True;
               Command.Message :=
                 Command.Message
                 & " Ultimate gain "
                 & (+Image (Long_Float (Ku * celsius), 4))
                 & " /°C, ultimate period "
                 & (+Image (Long_Float (Mean_Period / s), 1))
                 & " s.";
            end;
         end if;
      end;
   end Step;

   function Result (Tuner : Relay_Tuner) return Relay_Result is
   begin
      if not Tuner.Finished or else Tuner.Good_Periods < Tuner.Settings.Cycles then
         raise Constraint_Error with "PID tuning has not finished.";
      end if;
      return Tuner.Result_Value;
   end Result;

end Prunt.Thermal_Tuning;
