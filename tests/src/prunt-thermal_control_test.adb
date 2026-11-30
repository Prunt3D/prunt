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
with Prunt.Thermal_Control;
with Prunt.Thermal_Plants;
with Prunt.Thermal_Tuning;
with Prunt_Thermal_Programs;
with Trendy_Test; use Trendy_Test;
with VSS.Strings.Conversions;

package body Prunt.Thermal_Control_Test is

   pragma Extensions_Allowed (On);

   type Test_Thermistor is (Hotend_Thermistor);
   type Test_Fan is (Part_Fan);

   package Programs is new Prunt_Thermal_Programs (Test_Thermistor, Test_Fan);
   package Control is new Prunt.Thermal_Control (Programs);
   use Control;
   package Tuning is new Prunt.Thermal_Tuning (Control);

   use type Programs.Value;
   use type Programs.Fault_Code;
   use type Programs.Input_Kind;

   Period : constant Time := 0.1 * s;

   No_Fans : constant Fan_Effect_Array (1 .. 0) := [];

   type Channel_Values is array (Programs.Server_Channel) of Programs.Value;

   type Board is record
      Program     : Thermal_Program;
      Machine     : Programs.Machine;
      Plant       : Thermal_Plants.Plant_Parameters;
      State       : Thermal_Plants.Plant_State;
      Target      : Temperature := 0.0 * celsius;
      Applied     : Programs.Value := 0.0;
      Fan         : Dimensionless := 0.0;
      Flow        : Velocity := 0.0 * mm / s;
      --  The filament really flowing, which the plant sees.
      Channels    : Channel_Values := [others => 0.0];
      Fault       : Programs.Fault_Code := Programs.No_Fault;
      Now         : Time := 0.0 * s;
      Reading     : Temperature := 25.0 * celsius;
      Detached    : Boolean := False;
      --  The thermistor has fallen out of the block: its reading relaxes toward the room.
      Detach_Rate : Long_Float := 0.02;
      --  The share of the way to the room that a detached thermistor's reading goes each frame.
   end record;
   --  A board running a heater program against the simulated heater, one frame per Period.

   procedure Load (B : in out Board; Program : Thermal_Program);

   procedure Load (B : in out Board; Program : Thermal_Program) is
   begin
      B.Program := Program;
      Programs.Load (Program, B.Machine);
   end Load;

   function New_Board (Program : Thermal_Program) return Board;

   function New_Board (Program : Thermal_Program) return Board is
   begin
      return Result : Board do
         Result.State := Thermal_Plants.At_Rest (Result.Plant);
         Result.Reading := Result.State.Sensor;
         Load (Result, Program);
      end return;
   end New_Board;

   procedure Frame (B : in out Board);
   --  Read the sensor, run the program and run the heater for a period at its duty.

   procedure Frame (B : in out Board) is
      Inputs : Programs.Input_Values := [others => 0.0];
      Result : Programs.Frame_Result;
   begin
      if B.Detached then
         B.Reading := B.Reading + (B.Plant.Ambient - B.Reading) * Dimensionless (B.Detach_Rate);
      else
         Thermal_Plants.Read (B.Plant, B.State, B.Reading);
      end if;

      for I in 1 .. B.Program.Inputs loop
         declare
            Source : constant Programs.Input_Source := B.Program.Sources (I);
         begin
            Inputs (I) :=
              (case Source.Kind is
                 when Programs.Measured_Temperature   => Programs.Value (B.Reading / celsius),
                 when Programs.Target_Temperature     => Programs.Value (B.Target / celsius),
                 when Programs.Applied_Duty           => B.Applied,
                 when Programs.Thermistor_Temperature => Programs.Value (B.Plant.Ambient / celsius),
                 when Programs.Fan_Duty               => Programs.Value (B.Fan),
                 when Programs.Server_Value           => B.Channels (Source.Channel),
                 when Programs.Supply_Voltage         => 24.0);
         end;
      end loop;

      Programs.Run_Frame (B.Program, B.Machine, Inputs, Result);
      if Result.Fault /= Programs.No_Fault and then B.Fault = Programs.No_Fault then
         B.Fault := Result.Fault;
      end if;

      B.Applied := (if B.Target <= 0.0 * celsius or else B.Fault /= Programs.No_Fault then 0.0 else Result.Duty);
      Thermal_Plants.Advance (B.Plant, B.State, Dimensionless (B.Applied), B.Fan, B.Flow, Period);
      B.Now := B.Now + Period;
   end Frame;

   procedure Run (B : in out Board; Until_Time : Time);

   procedure Run (B : in out Board; Until_Time : Time) is
   begin
      while B.Now < Until_Time loop
         Frame (B);
      end loop;
   end Run;

   function Plant_Model return MPC_Settings;
   --  MPC settings near the simulated heater's own behaviour at about 200 °C.

   function Plant_Model return MPC_Settings is
   begin
      return
        (Heater_Power           => 40.0 * watt,
         Block_Heat_Capacity    => 18.0 * joule / celsius,
         Sensor_Responsiveness  => 0.2 * hertz,
         Ambient_Transfer       => 0.083 * watt / celsius,
         Filament_Heat_Capacity => 0.0054 * joule / (celsius * mm),
         others                 => <>);
   end Plant_Model;

   Plant_Fan : constant Fan_Effect_Array :=
     [1 =>
        (Fan      => Part_Fan,
         Inverted => False,
         Curve    =>
           [0.0174 * watt / celsius, 0.0264 * watt / celsius, 0.0336 * watt / celsius, 0.04 * watt / celsius])];
   --  The simulated heater's fan, 0.04 W/K times the duty to the power 0.6.

   Flow_On : constant Flow_Settings :=
     (Enabled => True, Filament_Area => 2.405 * mm * mm, Target_Boost => 0.0 * celsius * s / (mm * mm * mm));

   procedure Test_Interpreter_Arithmetic (T : in out Trendy_Test.Operation'Class) is
      P : Thermal_Program (Inputs => 1, Slots => 6, Length => 4);
      M : Programs.Machine;
      R : Programs.Frame_Result;
   begin
      T.Register;

      --  Slot 1 is an input, 2 and 3 constants, 4 .. 6 variables.
      P.Last_Constant := 3;
      P.Sources (1) := (Kind => Programs.Measured_Temperature);
      P.Initial (2) := 2.0;
      P.Initial (3) := 0.5;
      P.Code (1) := (Op => Programs.Multiply_Add, Target => 4, A => 1, B => 2, C => 3);
      P.Code (2) := (Op => Programs.Divide, Target => 5, A => 4, B => 2, C => 1);
      P.Code (3) := (Op => Programs.Select_Less, Target => 6, A => 1, B => 2, C => 3);
      P.Code (4) := (Op => Programs.Clamp, Target => 5, A => 5, B => 3, C => 2);
      P.Duty := 5;
      T.Assert (Programs.Is_Valid (P), "the program is valid");

      Programs.Load (P, M);
      Programs.Run_Frame (P, M, [1 => 1.5, others => 0.0], R);
      T.Assert (M.Values (4) = 3.5, "multiply-add");
      T.Assert (M.Values (5) = 1.75, "divide then clamp within range");
      T.Assert (M.Values (6) = 0.5, "select when less");
      T.Assert (R.Duty = 1.0 and then R.Fault = Programs.No_Fault, "duty clamped to 1");

      Programs.Run_Frame (P, M, [1 => 3.0, others => 0.0], R);
      T.Assert (M.Values (6) = 0.5, "select keeps its value otherwise");

      Programs.Run_Frame (P, M, [1 => Programs.Value (2.0E19), others => 0.0], R);
      T.Assert (R.Fault = Programs.Input_Out_Of_Range and then R.Duty = 0.0, "an input beyond the limit faults");

      P.Code (2) := (Op => Programs.Divide, Target => 5, A => 4, B => 6, C => 1);
      Programs.Load (P, M);
      Programs.Run_Frame (P, M, [1 => 1.0, others => 0.0], R);
      T.Assert (R.Fault = Programs.Arithmetic_Fault, "dividing by zero faults");

      P.Code (1).Target := 3;
      T.Assert (not Programs.Is_Valid (P), "writing a constant is invalid");
      P.Code (1).Target := 4;
      P.Code (1).C := 7;
      T.Assert (not Programs.Is_Valid (P), "reading an unused slot is invalid");
   end Test_Interpreter_Arithmetic;

   function Fault_Text (Code : Programs.Fault_Code) return String;
   --  What Programs.Describe_Fault says of Code, in one String.

   function Fault_Text (Code : Programs.Fault_Code) return String is
      Text : VSS.Strings.Virtual_String;

      procedure Put (Piece : String);

      procedure Put (Piece : String) is
      begin
         Text.Append (VSS.Strings.Conversions.To_Virtual_String (Piece));
      end Put;

      procedure Describe is new Programs.Describe_Fault (Put);
   begin
      Describe (Code);
      return VSS.Strings.Conversions.To_UTF_8_String (Text);
   end Fault_Text;

   procedure Test_Interpreter_Faults (T : in out Trendy_Test.Operation'Class) is
      P : Thermal_Program (Inputs => 1, Slots => 2, Length => 1);
      M : Programs.Machine;
      R : Programs.Frame_Result;
   begin
      T.Register;

      P.Last_Constant := 1;
      P.Sources (1) := (Kind => Programs.Server_Value, Channel => 3);
      P.Code (1) := (Op => Programs.Copy, Target => 2, A => 1, others => 1);
      P.Duty := 2;
      P.Fault := 2;
      T.Assert (Programs.Is_Valid (P), "the program is valid");
      Programs.Load (P, M);

      Programs.Run_Frame (P, M, [1 => 0.4, others => 0.0], R);
      T.Assert (R.Fault = Programs.No_Fault and then R.Duty = 0.4, "below 0.5 is no fault");
      Programs.Run_Frame (P, M, [1 => 16.2, others => 0.0], R);
      T.Assert (R.Fault = Programs.Model_Departure and then R.Duty = 0.0, "the nearest code is reported");
      Programs.Run_Frame (P, M, [1 => 1.0E9, others => 0.0], R);
      T.Assert (R.Fault = Programs.Maximum_Fault_Code, "large codes saturate");
      T.Assert
        (Fault_Text (Programs.Model_Departure)'Length > 0
         and then Fault_Text (99) = "A heater control program reported fault code 99.",
         "faults have descriptions");
   end Test_Interpreter_Faults;

   procedure Test_PID_Matches_Board_PID (T : in out Trendy_Test.Operation'Class) is
      Settings : constant PID_Settings :=
        (Proportional_Scale => 0.08 / celsius,
         Integral_Scale     => 0.004 / (celsius * s),
         Derivative_Scale   => 0.4 * s / celsius,
         others             => <>);
      B        : Board := New_Board (PID_Program (Settings, Period, (Enabled => False)));
      Started  : Boolean := False;
      Previous : Long_Float := 0.0;
      Integral : Long_Float := 0.0;
      Worst    : Long_Float := 0.0;
   begin
      T.Register;
      B.Target := 210.0 * celsius;

      --  The PID that boards ran themselves, in double precision, fed the same readings.
      for I in 1 .. 3000 loop
         Frame (B);
         declare
            --  Frame read the sensor before running the program, so the reference uses that reading too.
            Temp     : constant Long_Float := Long_Float (B.Reading / celsius);
            Setpoint : constant Long_Float := Long_Float (B.Target / celsius);
            Dt       : constant Long_Float := Long_Float (Period / s);
            Duty     : Long_Float;
         begin
            if not Started then
               Previous := Temp;
               Started := True;
            end if;
            Integral := Long_Float'Max (0.0, Long_Float'Min (1.0, Integral + 0.004 * Dt * (Setpoint - Temp)));
            Duty :=
              Long_Float'Max
                (0.0, Long_Float'Min (1.0, 0.08 * (Setpoint - Temp) + Integral - 0.4 / Dt * (Temp - Previous)));
            Previous := Temp;
            Worst := Long_Float'Max (Worst, abs (Duty - Long_Float (B.Applied)));
         end;
         if I = 1500 then
            B.Target := 180.0 * celsius;
         end if;
      end loop;

      T.Assert (Worst < 1.0E-3, "the program's duty is the board PID's, worst difference" & Worst'Image);
      T.Assert (abs (B.Reading - 180.0 * celsius) < 2.0 * celsius, "the PID holds the new target");
   end Test_PID_Matches_Board_PID;

   procedure Test_PID_Variants_Hold_Target (T : in out Trendy_Test.Operation'Class) is
      Base : constant PID_Settings :=
        (Proportional_Scale => 0.08 / celsius,
         Integral_Scale     => 0.004 / (celsius * s),
         Derivative_Scale   => 0.4 * s / celsius,
         others             => <>);
   begin
      T.Register;
      for Form in PID_Form loop
         for Windup in PID_Anti_Windup loop
            declare
               Settings : PID_Settings := Base;
               B        : Board;
               Peak     : Temperature := 0.0 * celsius;
            begin
               Settings.Form := Form;
               Settings.Anti_Windup := Windup;
               Settings.Setpoint_Weight := 0.7;
               Settings.Derivative_Filter_Time := 0.5 * s;
               Settings.Flow_Feed_Forward := 0.01 * s / (mm * mm * mm);
               B := New_Board (PID_Program (Settings, Period, Flow_On));
               B.Target := 200.0 * celsius;
               while B.Now < 400.0 * s loop
                  Frame (B);
                  Peak := Temperature'Max (Peak, B.State.Sensor);
               end loop;
               T.Assert
                 (abs (B.State.Sensor - 200.0 * celsius) < 2.0 * celsius,
                  Form'Image & " " & Windup'Image & " holds the target, at" & B.State.Sensor'Image);
               T.Assert (Peak < 215.0 * celsius, Form'Image & " " & Windup'Image & " overshoots little");
            end;
         end loop;
      end loop;
   end Test_PID_Variants_Hold_Target;

   procedure Test_Bang_Bang (T : in out Trendy_Test.Operation'Class) is
      B         : Board := New_Board (Bang_Bang_Program ((Hysteresis => 4.0 * celsius)));
      Low, High : Temperature := 1000.0 * celsius;
   begin
      T.Register;
      B.Target := 100.0 * celsius;
      Run (B, 600.0 * s);
      Low := B.Reading;
      High := B.Reading;
      while B.Now < 900.0 * s loop
         Frame (B);
         if B.Applied = 1.0 then
            T.Assert (B.Reading <= 102.1 * celsius, "on only below the band's top");
         end if;
         Low := Temperature'Min (Low, B.Reading);
         High := Temperature'Max (High, B.Reading);
      end loop;
      T.Assert (Low > 90.0 * celsius and then High < 115.0 * celsius, "bang-bang cycles around the target");
   end Test_Bang_Bang;

   procedure Test_MPC_Control (T : in out Trendy_Test.Operation'Class) is
      B    : Board := New_Board (MPC_Program (Plant_Model, Plant_Fan, Period, Flow_On));
      Peak : Temperature := 0.0 * celsius;
      Dip  : Temperature := 1000.0 * celsius;
   begin
      T.Register;
      B.Target := 210.0 * celsius;
      while B.Now < 150.0 * s loop
         Frame (B);
         Peak := Temperature'Max (Peak, B.State.Block);
      end loop;
      T.Assert (Peak < 213.0 * celsius, "MPC heats up with little overshoot, peak" & Peak'Image);
      T.Assert (abs (B.State.Sensor - 210.0 * celsius) < 1.0 * celsius, "MPC settles at the target");

      --  Full fan, then a heavy flow, both modelled.
      B.Fan := 1.0;
      while B.Now < 250.0 * s loop
         Frame (B);
         Dip := Temperature'Min (Dip, B.State.Sensor);
      end loop;
      T.Assert (Dip > 207.0 * celsius, "MPC rides through the fan turning on, dip to" & Dip'Image);

      B.Flow := 10.0 * mm / s;
      B.Channels (Flow_Channel) := 10.0;
      Dip := 1000.0 * celsius;
      while B.Now < 350.0 * s loop
         Frame (B);
         Dip := Temperature'Min (Dip, B.State.Sensor);
      end loop;
      T.Assert (Dip > 206.0 * celsius, "MPC rides through 24 mm³/s of flow, dip to" & Dip'Image);
      T.Assert (abs (B.State.Sensor - 210.0 * celsius) < 1.0 * celsius, "MPC holds the target with flow");
      T.Assert (B.Fault = Programs.No_Fault, "no departure fault in normal running");
   end Test_MPC_Control;

   procedure Test_MPC_Learns_Unmodelled_Loss (T : in out Trendy_Test.Operation'Class) is
      B : Board := New_Board (MPC_Program (Plant_Model, No_Fans, Period, (Enabled => False)));
   begin
      T.Register;
      B.Target := 210.0 * celsius;
      Run (B, 150.0 * s);
      --  The fan is not in the model, so the unexplained loss has to take it up.
      B.Fan := 1.0;
      Run (B, 300.0 * s);
      T.Assert
        (abs (B.State.Sensor - 210.0 * celsius) < 0.5 * celsius,
         "MPC learns an unmodelled loss, at" & B.State.Sensor'Image);
      T.Assert (B.Fault = Programs.No_Fault, "an unmodelled fan is no fault");
   end Test_MPC_Learns_Unmodelled_Loss;

   procedure Test_MPC_Departure_Fault (T : in out Trendy_Test.Operation'Class) is
      B : Board := New_Board (MPC_Program (Plant_Model, Plant_Fan, Period, Flow_On));
   begin
      T.Register;
      B.Target := 210.0 * celsius;
      Run (B, 200.0 * s);
      T.Assert (B.Fault = Programs.No_Fault, "no fault before the thermistor falls out");
      B.Detached := True;
      Run (B, 230.0 * s);
      T.Assert (B.Fault = Programs.Model_Departure, "a detached thermistor is caught within 30 s");
      T.Assert (B.State.Block < 260.0 * celsius, "and the block did not run away meanwhile");

      --  A thermistor that stays warm in the air cools slowly, so its reading barely changes while the heater runs at
      --  full power. Each frame's prediction error stays small, but the model drifts away all the same.
      declare
         C : Board := New_Board (MPC_Program (Plant_Model, Plant_Fan, Period, Flow_On));
      begin
         C.Target := 210.0 * celsius;
         Run (C, 200.0 * s);
         C.Detached := True;
         C.Detach_Rate := 0.0005;
         Run (C, 240.0 * s);
         T.Assert (C.Fault = Programs.Model_Departure, "a slowly cooling detached thermistor is caught within 40 s");
         T.Assert (C.State.Block < 280.0 * celsius, "and the block did not run away meanwhile");
      end;
   end Test_MPC_Departure_Fault;

   procedure Test_MPC_Supply_And_PTC (T : in out Trendy_Test.Operation'Class) is
      Settings : MPC_Settings := Plant_Model;
      B        : Board;
   begin
      T.Register;
      Settings.Compensate_Supply_Voltage := True;
      Settings.Nominal_Supply_Voltage := 24.0 * volt;
      Settings.Power_Temperature_Coefficient := 0.0001 / celsius;
      B := New_Board (MPC_Program (Settings, No_Fans, Period, (Enabled => False)));
      B.Target := 200.0 * celsius;
      Run (B, 200.0 * s);
      T.Assert (abs (B.State.Sensor - 200.0 * celsius) < 1.0 * celsius, "MPC with supply and PTC terms holds");
      T.Assert
        ((for some I in 1 .. B.Program.Inputs => B.Program.Sources (I).Kind = Programs.Supply_Voltage),
         "the program reads the supply voltage");
   end Test_MPC_Supply_And_PTC;

   procedure Test_Fit_Recovers_Model (T : in out Trendy_Test.Operation'Class) is
      Data     : Tuning.Recording;
      Capacity : constant Long_Float := 17.0;
      Rate     : constant Long_Float := 0.22;
      Transfer : constant Long_Float := 0.075;
      Block    : Long_Float := 25.0;
      Sensor   : Long_Float := 25.0;
      Fitted   : Tuning.Fitted_Model;
   begin
      T.Register;
      --  A recording of the model itself, with a duty pattern rich enough to show all three parameters.
      for K in 0 .. 3000 loop
         declare
            Time_Value : constant Long_Float := Long_Float (K) * 0.1;
            Duty       : constant Long_Float :=
              (if Time_Value < 60.0 then 1.0 elsif Time_Value < 80.0 then 0.0 else 0.3);
            Rise       : constant Long_Float := (40.0 * Duty - Transfer * (Block - 25.0)) / Capacity;
            Follow     : constant Long_Float := 1.0 - Ada.Numerics.Long_Elementary_Functions.Exp (-Rate * 0.1);
         begin
            Data.Append
              ((At_Time  => Dimensionless (Time_Value) * s,
                Measured => Dimensionless (Sensor) * celsius,
                Duty     => Dimensionless (Duty)),
               [others => 0.0]);
            Sensor := Sensor + Follow * (Block - Sensor) + (0.1 - Follow / Rate) * Rise;
            Block := Block + Rise * 0.1;
         end;
      end loop;

      Fitted := Tuning.Fit_Model (Data, 40.0 * watt, 25.0 * celsius, 0, (others => <>), False);
      T.Assert
        (abs (Long_Float (Fitted.Block_Heat_Capacity * celsius / joule) - Capacity) < 0.02 * Capacity,
         "heat capacity recovered:" & Fitted.Block_Heat_Capacity'Image);
      T.Assert
        (abs (Long_Float (Fitted.Sensor_Responsiveness * s) - Rate) < 0.02 * Rate,
         "responsiveness recovered:" & Fitted.Sensor_Responsiveness'Image);
      T.Assert
        (abs (Long_Float (Fitted.Ambient_Transfer * celsius / watt) - Transfer) < 0.02 * Transfer,
         "transfer recovered:" & Fitted.Ambient_Transfer'Image);
      T.Assert (Fitted.RMS_Error < 0.01 * celsius, "the fit is close");
   end Test_Fit_Recovers_Model;

   procedure Drive (B : in out Board; Command : Tuning.Tuner_Command; Log : in out VSS.Strings.Virtual_String);
   --  Do what a tuner asks of the board.

   procedure Drive (B : in out Board; Command : Tuning.Tuner_Command; Log : in out VSS.Strings.Virtual_String) is
   begin
      if Command.Set_Program then
         Load (B, Command.Program);
      end if;
      if Command.Set_Channels then
         B.Channels (Duty_Channel) := Programs.Value (Command.Duty);
         B.Channels (Relay_Amplitude_Channel) := Programs.Value (Command.Amplitude);
      end if;
      if Command.Set_Target then
         B.Target := Command.Target;
      end if;
      if Command.Set_Fans then
         B.Fan := Command.Fans (1);
      end if;
      if not Command.Message.Is_Empty then
         Log.Append (Command.Message);
         Log.Append (VSS.Strings.To_Virtual_String (" | "));
      end if;
   end Drive;

   procedure Test_MPC_Tuning (T : in out Trendy_Test.Operation'Class) is
      B       : Board := New_Board (Fixed_Duty_Program);
      Tuner   : Tuning.MPC_Tuner;
      Command : Tuning.Tuner_Command;
      Log     : VSS.Strings.Virtual_String;
      Model   : Tuning.Fitted_Model;
   begin
      T.Register;
      Tuning.Start
        (Tuner,
         (Target              => 210.0 * celsius,
          Heater_Power        => 40.0 * watt,
          Ambient             => 25.0 * celsius,
          Maximum_Temperature => 240.0 * celsius,
          Fan_Count           => 1,
          Period              => Period,
          Base                => (Plant_Model with delta Departure => (Enabled => False))));
      loop
         Tuner.Step ((At_Time => B.Now, Measured => B.Reading, Duty => Dimensionless (B.Applied)), Command);
         Drive (B, Command, Log);
         exit when Command.Finished or else B.Now > 3600.0 * s;
         Frame (B);
      end loop;

      T.Assert
        (Command.Finished and then not Command.Failed,
         "MPC tuning finishes: " & VSS.Strings.Conversions.To_UTF_8_String (Log));
      Model := Tuner.Result;
      T.Assert
        (Model.Block_Heat_Capacity in 14.0 * joule / celsius .. 24.0 * joule / celsius,
         "tuned heat capacity is plausible:" & Model.Block_Heat_Capacity'Image);
      T.Assert
        (Model.Sensor_Responsiveness in 0.08 * hertz .. 0.5 * hertz,
         "tuned responsiveness is plausible:" & Model.Sensor_Responsiveness'Image);
      T.Assert
        (abs (Model.Ambient_Transfer - 0.083 * watt / celsius) < 0.012 * watt / celsius,
         "tuned ambient transfer is close to the heater's at the target:" & Model.Ambient_Transfer'Image);
      T.Assert
        (abs (Model.Fans (1) (4) - 0.04 * watt / celsius) < 0.008 * watt / celsius
         and then abs (Model.Fans (1) (1) - 0.0174 * watt / celsius) < 0.008 * watt / celsius,
         "tuned fan curve follows the fan:" & Model.Fans (1) (1)'Image & Model.Fans (1) (4)'Image);
      T.Assert (Model.RMS_Error < 1.0 * celsius, "the tuned model fits the run:" & Model.RMS_Error'Image);

      --  The tuned model then controls the heater.
      declare
         Settings : MPC_Settings := Plant_Model;
         Fans     : Fan_Effect_Array := Plant_Fan;
         C        : Board;
         Peak     : Temperature := 0.0 * celsius;
      begin
         Settings.Block_Heat_Capacity := Model.Block_Heat_Capacity;
         Settings.Sensor_Responsiveness := Model.Sensor_Responsiveness;
         Settings.Ambient_Transfer := Model.Ambient_Transfer;
         Fans (1).Curve := Model.Fans (1);
         C := New_Board (MPC_Program (Settings, Fans, Period, (Enabled => False)));
         C.Target := 210.0 * celsius;
         while C.Now < 150.0 * s loop
            Frame (C);
            Peak := Temperature'Max (Peak, C.State.Sensor);
         end loop;
         T.Assert (Peak < 214.0 * celsius, "the tuned model overshoots little, peak" & Peak'Image);
         T.Assert (abs (C.State.Sensor - 210.0 * celsius) < 1.0 * celsius, "the tuned model holds the target");
      end;
   end Test_MPC_Tuning;

   procedure Test_Relay_Tuning (T : in out Trendy_Test.Operation'Class) is
      B       : Board := New_Board (Fixed_Duty_Program);
      Tuner   : Tuning.Relay_Tuner;
      Command : Tuning.Tuner_Command;
      Log     : VSS.Strings.Virtual_String;
      Result  : Tuning.Relay_Result;
   begin
      T.Register;
      Tuning.Start
        (Tuner,
         (Target => 210.0 * celsius, Ambient => 25.0 * celsius, Maximum_Temperature => 240.0 * celsius, others => <>));
      loop
         Tuner.Step ((At_Time => B.Now, Measured => B.Reading, Duty => Dimensionless (B.Applied)), Command);
         Drive (B, Command, Log);
         exit when Command.Finished or else B.Now > 3600.0 * s;
         Frame (B);
      end loop;

      T.Assert
        (Command.Finished and then not Command.Failed,
         "PID tuning finishes: " & VSS.Strings.Conversions.To_UTF_8_String (Log));
      Result := Tuner.Result;
      T.Assert
        (Result.Middle_Duty in 0.25 .. 0.55,
         "the adaptive relay settles near the holding duty:" & Result.Middle_Duty'Image);
      T.Assert (Result.Ultimate_Period in 5.0 * s .. 120.0 * s, "plausible period:" & Result.Ultimate_Period'Image);
      T.Assert (Result.Gains (Tuning.Cohen_Coon).Available, "Cohen-Coon gains are available");

      for Rule in Tuning.PID_Tuning_Rule loop
         declare
            Gains : constant Tuning.PID_Gains := Result.Gains (Rule);
            C     : Board :=
              New_Board
                (PID_Program
                   ((Proportional_Scale => Gains.Proportional_Scale,
                     Integral_Scale     => Gains.Integral_Scale,
                     Derivative_Scale   => Gains.Derivative_Scale,
                     others             => <>),
                    Period,
                    (Enabled => False)));
            Sum   : Temperature := 0.0 * celsius;
            Count : Natural := 0;
         begin
            C.Target := 210.0 * celsius;
            Run (C, 800.0 * s);
            while C.Now < 900.0 * s loop
               Frame (C);
               Sum := Sum + C.State.Sensor;
               Count := Count + 1;
            end loop;
            T.Assert
              (abs (Sum / Dimensionless (Count) - 210.0 * celsius) < 2.0 * celsius,
               Rule'Image & " gains hold the target on average, at" & Temperature'Image (Sum / Dimensionless (Count)));
         end;
      end loop;
   end Test_Relay_Tuning;

   procedure Test_Gain_Rules (T : in out Trendy_Test.Operation'Class) is
      Result : constant Tuning.Relay_Result := Tuning.Gains_For (0.1 / celsius, 40.0 * s, 600.0 * celsius);
      ZN     : constant Tuning.PID_Gains := Result.Gains (Tuning.Ziegler_Nichols);
   begin
      T.Register;
      T.Assert (abs (ZN.Proportional_Scale - 0.06 / celsius) < 1.0E-12 / celsius, "Ziegler-Nichols proportional");
      T.Assert (abs (ZN.Integral_Scale - 0.003 / (celsius * s)) < 1.0E-12 / (celsius * s), "Ziegler-Nichols integral");
      T.Assert (abs (ZN.Derivative_Scale - 0.3 * s / celsius) < 1.0E-12 * s / celsius, "Ziegler-Nichols derivative");
      --  Ku Km = 60, so the time constant is sqrt (3599) / (2 pi / 40) = 381.92 s, and the dead time
      --  (pi - atan (60)) / (2 pi / 40) = 10.106 s.
      T.Assert (abs (Result.Time_Constant - 381.92 * s) < 0.1 * s, "time constant:" & Result.Time_Constant'Image);
      T.Assert (abs (Result.Dead_Time - 10.106 * s) < 0.01 * s, "dead time:" & Result.Dead_Time'Image);
      T.Assert
        (not Tuning.Gains_For (0.1 / celsius, 40.0 * s, 5.0 * celsius).Gains (Tuning.Cohen_Coon).Available,
         "Cohen-Coon needs Ku Km above 1");
   end Test_Gain_Rules;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Interpreter_Arithmetic'Unrestricted_Access,
        Test_Interpreter_Faults'Unrestricted_Access,
        Test_PID_Matches_Board_PID'Unrestricted_Access,
        Test_PID_Variants_Hold_Target'Unrestricted_Access,
        Test_Bang_Bang'Unrestricted_Access,
        Test_MPC_Control'Unrestricted_Access,
        Test_MPC_Learns_Unmodelled_Loss'Unrestricted_Access,
        Test_MPC_Departure_Fault'Unrestricted_Access,
        Test_MPC_Supply_And_PTC'Unrestricted_Access,
        Test_Fit_Recovers_Model'Unrestricted_Access,
        Test_MPC_Tuning'Unrestricted_Access,
        Test_Relay_Tuning'Unrestricted_Access,
        Test_Gain_Rules'Unrestricted_Access]);

end Prunt.Thermal_Control_Test;
