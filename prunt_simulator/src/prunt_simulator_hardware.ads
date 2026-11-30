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

with Prunt;
with Prunt.Thermistors;
with Prunt_Simulator_Types;

package Prunt_Simulator_Hardware is

   use Prunt;
   use Prunt_Simulator_Types;

   subtype Motor_Position is Prunt_Simulator_Types.Generic_Types.Motor_Position;

   procedure Enable_Motor (Motor : Motor_Name);
   procedure Disable_Motor (Motor : Motor_Name);
   procedure Set_Fan_Duty_Cycle (Fan : Fan_Name; Duty_Cycle : PWM_Scale);
   procedure Reconfigure_Fan (Fan : Fan_Name; PWM_Frequency : Frequency);
   function Get_Tachometer_Frequency (Tachometer : Tachometer_Name; Requires_Fresh : Boolean) return Frequency;
   function Get_Input_Switch_State (Switch : Input_Switch_Name) return Boolean;
   function Get_Input_Switch_State_At_Position (Switch : Input_Switch_Name; Position : Motor_Position) return Boolean;
   --  Return the raw electrical state of Switch at Position. Position is expressed in the motor units emitted by
   --  Prunt.

   function Get_Initial_Motor_Position return Motor_Position;
   --  Return the configured physical motor position at simulator power-on.

   procedure Set_Current_Motor_Position (Position : Motor_Position);
   --  Update the position used by Get_Input_Switch_State and therefore by M119 and status reporting.

   procedure Set_Last_Executed_Command (Index : Command_Index);
   --  Record the last command the executor has executed, which server values wait for, see Set_Heater_Program_Input.

   type Heater_Fault_Reporter is access procedure (Message : String);

   procedure Set_Heater_Fault_Reporter (Reporter : Heater_Fault_Reporter);
   --  Report a heater program's faults through Reporter, as a board reports its heater checks.

   procedure Stop_Thermal_Model;
   --  End the task that simulates the heater, so that the simulator can exit.

   --  The simulated heater is a hotend (Prunt.Thermal_Plants) running its control program with Prunt's interpreter,
   --  once per Heater_Control_Period, as a board does. Its thermistor reads the hotend, the fan cools it, and filament
   --  flows through it as the E motor moves (in millimetres, see PRUNT_SIM_MOTOR_E_STEPS_PER_MM).

   Heater_Control_Period : constant Time := 0.1 * s;

   procedure Reconfigure_Heater
     (Heater : Heater_Name; Params : Generic_Types.Heater_Parameters; Assigned_Thermistor : Thermistor_Name);
   procedure Set_Heater_Temperature (Heater : Heater_Name; Target : Temperature);
   procedure Set_Heater_Program_Input
     (Heater       : Heater_Name;
      Channel      : Generic_Types.Thermal_Programs.Server_Channel;
      Value        : Dimensionless;
      Applies_From : Command_Index);
   function Get_Heater_Duty_Cycle (Heater : Heater_Name; Requires_Fresh : Boolean) return PWM_Scale;
   function Get_Heater_Current (Heater : Heater_Name; Requires_Fresh : Boolean) return Current;

   procedure Reconfigure_Thermistor (Thermistor : Thermistor_Name; Params : Thermistors.Thermistor_Parameters);
   function Get_Thermistor_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature;
   function Get_Board_Temperature (Probe : Board_Temperature_Probe_Name; Requires_Fresh : Boolean) return Temperature;
   procedure Turn_Power_Supply_On;
   procedure Turn_Power_Supply_Off;
   function Power_Supply_Is_On return Boolean;

   Hardware : constant Generic_Types.Hardware_Parameters :=
     (Motor_Hardware                   =>
        [others =>
           (Kind                      => Basic_Motor_Kind,
            Maximum_Delta_Per_Command => 1.0,
            Enable                    => Enable_Motor'Access,
            Disable                   => Disable_Motor'Access)],
      Fan_Hardware                     =>
        [others =>
           (Kind                            => Fixed_Switching_Kind,
            Set_Duty_Cycle                  => Set_Fan_Duty_Cycle'Access,
            Gcode_Index                     => 0,
            Reconfigure_Fixed_Switching_Fan => Reconfigure_Fan'Access,
            Maximum_PWM_Frequency           => 25_000.0 * hertz)],
      Tachometer_Hardware              => [others => (Get_Pulse_Frequency => Get_Tachometer_Frequency'Access)],
      Input_Switch_Hardware            =>
        [others => (Visible_To_User => True, Get_State => Get_Input_Switch_State'Access)],
      Heater_Hardware                  =>
        [others =>
           (Control_Period         => Heater_Control_Period,
            Reconfigure            => Reconfigure_Heater'Access,
            Set_Temperature        => Set_Heater_Temperature'Access,
            Set_Program_Input      => Set_Heater_Program_Input'Access,
            Get_Duty_Cycle         => Get_Heater_Duty_Cycle'Access,
            Get_Current            => Get_Heater_Current'Access,
            Reports_Supply_Voltage => True)],
      Thermistor_Hardware              =>
        [others =>
           (Reconfigure => Reconfigure_Thermistor'Access, Get_Temperature => Get_Thermistor_Temperature'Access)],
      Board_Temperature_Probe_Hardware => [others => (Get_Temperature => Get_Board_Temperature'Access)],
      Power_Control_Hardware           =>
        (Turn_On  => Turn_Power_Supply_On'Access,
         Turn_Off => Turn_Power_Supply_Off'Access,
         Is_On    => Power_Supply_Is_On'Access));

end Prunt_Simulator_Hardware;
