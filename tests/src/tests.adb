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

with Ada.Command_Line;
with VSS.Strings;
with Prunt.Bounded_Indefinite_Queues_Test;
with Prunt.Bounded_Indefinite_Vectors_Test;
with Prunt.Config.Test;
with Prunt.Controller_Generic_Types;
with Prunt.Controller_Helpers;
with Prunt.Controller_Helpers.Module_Initialization_Test;
with Prunt.Default_Modules;
with Prunt.Default_Modules.Basic_Motor_Drivers;
with Prunt.Default_Modules.Basic_Motor_Drivers.Registration;
with Prunt.Default_Modules.Basic_Motor_Drivers.Test;
with Prunt.Default_Modules.Blocking_Tracker;
with Prunt.Default_Modules.Blocking_Tracker.Registration.Test;
with Prunt.Default_Modules.Dwell;
with Prunt.Default_Modules.Dwell.Registration;
with Prunt.Default_Modules.Dwell.Registration.Test;
with Prunt.Default_Modules.Fans;
with Prunt.Default_Modules.Thermistors;
with Prunt.Default_Modules.Thermistors.Registration.Test;
with Prunt.Default_Modules.Tachometers;
with Prunt.Default_Modules.Tachometers.Registration.Test;
with Prunt.Default_Modules.Input_Switches;
with Prunt.Default_Modules.Input_Switches.Registration.Test;
with Prunt.Default_Modules.Heaters;
with Prunt.Default_Modules.Heaters.Registration.Test;
with Prunt.Default_Modules.Input_Shapers;
with Prunt.Default_Modules.Homing.Registration.Test;
with Prunt.Default_Modules.Homing.Registration.No_Input_Switches_Test;
with Prunt.Default_Modules.Input_Shapers.Registration.Test;
with Prunt.Default_Modules.Internal_Status_Reporter;
with Prunt.Default_Modules.Internal_Status_Reporter.Registration.Test;
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Config_Saving.Registration;
with Prunt.Default_Modules.Config_Saving.Registration.Test;
with Prunt.Default_Modules.Idle_Emitter;
with Prunt.Default_Modules.Machine_Idle_Timeout;
with Prunt.Default_Modules.Machine_Idle_Timeout.Registration;
with Prunt.Default_Modules.Machine_Idle_Timeout.Registration.Test;
with Prunt.Default_Modules.Motor_Drivers;
with Prunt.Default_Modules.Motor_Drivers.Registration.Test;
with Prunt.Default_Modules.Kinematics;
with Prunt.Default_Modules.Kinematics.Registration.Test;
with Prunt.Default_Modules.Motion;
with Prunt.Default_Modules.Motion.Registration.Test;
with Prunt.Default_Modules.Power_Control;
with Prunt.Default_Modules.Power_Control.Registration;
with Prunt.Default_Modules.Power_Control.Registration.Test;
with Prunt.Default_Modules.Smart_Plugs;
with Prunt.Default_Modules.Smart_Plugs.Registration;
with Prunt.Default_Modules.Smart_Plugs.Registration.Test;
with Prunt.Default_Modules.TMC2240_Drivers;
with Prunt.Default_Modules.TMC2240_Drivers.Test;
with Prunt.Smart_Plugs.Test;
with Prunt.Command_Line_Arguments.Test;
with Prunt.Dummy_Allocator.Test;
with Prunt.Exception_Occurrence_Holders.Test;
with Prunt.Executed_Position_Rings_Test;
with Prunt.Live_Scale_Slews.Test;
with Prunt.Gcode_Arguments.Test;
with Prunt.Gcode_Queues.Test;
with Prunt.Idle_Scheduling.Test;
with Prunt.Generic_Lock.Test;
with Prunt.Indefinite_Ordered_Maps_With_Insertion_Order_Test;
with Prunt.Input_Shapers.Basic_Shapers.Test;
with Prunt.Input_Shapers.Pressure_Advance_Shapers.Test;
with Prunt.Integration_Config_Overlays.Test;
with Prunt.JSON.Test;
with Prunt.Machine_Control.Test;
with Prunt.Kinematic_Transforms_Test;
with Prunt.Kinematic_Transforms;
with Prunt.LAPACK.Test;
with Prunt.Logger;
with Prunt.Logger.Test_Control;
with Prunt.Print_Time_Estimates.Test;
with Prunt.Motion_Planner.Corner_Transitions.Test;
with Prunt.Motion_Planner.Test;
with Prunt.Motion_Planner.Block_Ring_Test;
with Prunt.Motion_Planner.Stereographic_Curves.Test;
with Prunt.Motion_Planner.Planner_Primitive_Jet_Test;
with Prunt.Moving_Averages.Test;
with Prunt.StallGuard_Analysis.Test;
with Prunt.Status_Manager.Test;
with Prunt.Step_Generator_Restart_Test;
with Prunt.Step_Generator_Shaping_Test;
with Prunt.Step_Generator_Timing_Test;
with Prunt.Thermal_Control_Test;
with Prunt.Thermistors.Test;
with Prunt.Motion_Planner.Trajectory.Test;
with Prunt.TMC2240_Test_UART;
with Prunt.Update_Checker_Test;
with Prunt.UTF_8_Text_IO.Test;
with Prunt.WebSocket_Broadcasts.Test;
with Prunt.Wizards.Test;
with Prunt.Worker_Release_Test_Support;
with Trendy_Test.Reports;

procedure Tests is
   package Test_Times is
      use type Prunt.Dimensioned_Float;
      Heater_Period      : constant Prunt.Time := 0.1 * Prunt.s;
      Interpolation_Time : constant Prunt.Time := 0.000_05 * Prunt.s;
      Fan_PWM_Frequency  : constant Prunt.Frequency := 25_000.0 * Prunt.hertz;
   end Test_Times;

   type Machine_Idle_Timeout_Test_Name is (Only_Item);
   pragma Unreferenced (Only_Item);

   package Machine_Idle_Timeout_Test_Controller_Types is new
     Prunt.Controller_Generic_Types
       (Motor_Name                   => Machine_Idle_Timeout_Test_Name,
        Heater_Name                  => Machine_Idle_Timeout_Test_Name,
        Thermistor_Name              => Machine_Idle_Timeout_Test_Name,
        Board_Temperature_Probe_Name => Machine_Idle_Timeout_Test_Name,
        Fan_Name                     => Machine_Idle_Timeout_Test_Name,
        Tachometer_Name              => Machine_Idle_Timeout_Test_Name,
        Input_Switch_Name            => Machine_Idle_Timeout_Test_Name);
   package Machine_Idle_Timeout_Test_Logger is new Prunt.Logger;
   package Machine_Idle_Timeout_Test_Logger_Control is new Machine_Idle_Timeout_Test_Logger.Test_Control;
   package Machine_Idle_Timeout_Test_Default_Modules is new
     Prunt.Default_Modules
       (My_Controller_Generic_Types => Machine_Idle_Timeout_Test_Controller_Types,
        My_Logger                   => Machine_Idle_Timeout_Test_Logger,
        Worker_Stop_Timeout         => 2.0);
   --  A shorter worker stop timeout keeps the stalled-worker release tests quick.
   package Machine_Idle_Timeout_Test_Config_Saving is new Machine_Idle_Timeout_Test_Default_Modules.Config_Saving;
   package Config_Saving_Registration is new Machine_Idle_Timeout_Test_Config_Saving.Registration;
   package Config_Saving_Test is new Config_Saving_Registration.Test;
   package Cold_Extrusion_Thermistors is new
     Machine_Idle_Timeout_Test_Default_Modules.Thermistors
       (Thermistor_Hardware => [others => (Reconfigure => null, Get_Temperature => null)]);
   package Cold_Extrusion_Blocking_Tracker is new Machine_Idle_Timeout_Test_Default_Modules.Blocking_Tracker;
   package Cold_Extrusion_Blocking_Tracker_Registration is new Cold_Extrusion_Blocking_Tracker.Registration;
   package Blocking_Tracker_Test is new Cold_Extrusion_Blocking_Tracker_Registration.Test;
   package Dwell_Module is new Machine_Idle_Timeout_Test_Default_Modules.Dwell;
   package Dwell_Module_Registration is new Dwell_Module.Registration;
   package Dwell_Test is new Dwell_Module_Registration.Test;
   Heater_Disable_Count : Natural := 0;
   Fail_Heater_Start    : Boolean := False;
   Heater_Current_Reads : Prunt.Worker_Release_Test_Support.Read_Fault;

   function Get_Heater_Current
     (Heater : Machine_Idle_Timeout_Test_Name; Requires_Fresh : Boolean) return Prunt.Current
   is
      pragma Unreferenced (Heater, Requires_Fresh);
      use type Prunt.Current;
   begin
      Prunt.Worker_Release_Test_Support.Read (Heater_Current_Reads);
      return 0.0 * Prunt.amp;
   end Get_Heater_Current;

   procedure Reconfigure_Heater
     (Heater     : Machine_Idle_Timeout_Test_Name;
      Parameters : Machine_Idle_Timeout_Test_Controller_Types.Heater_Parameters;
      Thermistor : Machine_Idle_Timeout_Test_Name)
   is
      pragma Unreferenced (Heater, Thermistor);
      use type Machine_Idle_Timeout_Test_Controller_Types.Heater_Kind;
   begin
      if Fail_Heater_Start then
         raise Prunt.Hardware_Communication_Error;
      end if;
      if Parameters.Kind = Machine_Idle_Timeout_Test_Controller_Types.Disabled_Kind then
         Heater_Disable_Count := @ + 1;
      end if;
   end Reconfigure_Heater;

   type Heater_Write_Hook is access procedure;
   Heater_Hardware_Target : Prunt.Temperature := Prunt.Temperature'First;
   On_Heater_Write        : Heater_Write_Hook;

   procedure Set_Heater_Temperature (Heater : Machine_Idle_Timeout_Test_Name; Temperature : Prunt.Temperature) is
      pragma Unreferenced (Heater);
      Hook : constant Heater_Write_Hook := On_Heater_Write;
   begin
      Heater_Hardware_Target := Temperature;
      if Hook /= null then
         On_Heater_Write := null;
         Hook.all;
      end if;
   end Set_Heater_Temperature;

   Program_Input_Count             : Natural := 0;
   Last_Program_Input_Value        : Prunt.Dimensionless := 0.0;
   Last_Program_Input_Applies_From : Prunt.Command_Index := 0;

   procedure Set_Heater_Program_Input
     (Heater       : Machine_Idle_Timeout_Test_Name;
      Channel      : Machine_Idle_Timeout_Test_Controller_Types.Thermal_Programs.Server_Channel;
      Value        : Prunt.Dimensionless;
      Applies_From : Prunt.Command_Index);

   procedure Set_Heater_Program_Input
     (Heater       : Machine_Idle_Timeout_Test_Name;
      Channel      : Machine_Idle_Timeout_Test_Controller_Types.Thermal_Programs.Server_Channel;
      Value        : Prunt.Dimensionless;
      Applies_From : Prunt.Command_Index)
   is
      pragma Unreferenced (Heater, Channel);
   begin
      Program_Input_Count := Program_Input_Count + 1;
      Last_Program_Input_Value := Value;
      Last_Program_Input_Applies_From := Applies_From;
   end Set_Heater_Program_Input;

   procedure Set_Test_Fan_Duty_Cycle (Fan : Machine_Idle_Timeout_Test_Name; Duty_Cycle : Prunt.PWM_Scale) is null;
   procedure Reconfigure_Test_Fan (Fan : Machine_Idle_Timeout_Test_Name; PWM_Frequency : Prunt.Frequency) is null;
   package Cold_Extrusion_Fans is new
     Machine_Idle_Timeout_Test_Default_Modules.Fans
       (Fan_Hardware =>
          [others =>
             (Kind                            => Prunt.Fixed_Switching_Kind,
              Set_Duty_Cycle                  => Set_Test_Fan_Duty_Cycle'Unrestricted_Access,
              Gcode_Index                     => 0,
              Reconfigure_Fixed_Switching_Fan => Reconfigure_Test_Fan'Unrestricted_Access,
              Maximum_PWM_Frequency           => Test_Times.Fan_PWM_Frequency)]);
   package Cold_Extrusion_Heaters is new
     Machine_Idle_Timeout_Test_Default_Modules.Heaters
       (Heater_Hardware         =>
          [others =>
             (Control_Period    => Test_Times.Heater_Period,
              Reconfigure       => Reconfigure_Heater'Unrestricted_Access,
              Set_Temperature   => Set_Heater_Temperature'Unrestricted_Access,
              Get_Current       => Get_Heater_Current'Unrestricted_Access,
              Set_Program_Input => Set_Heater_Program_Input'Unrestricted_Access,
              others            => <>)],
        Thermistors_Module      => Cold_Extrusion_Thermistors,
        Blocking_Tracker_Module => Cold_Extrusion_Blocking_Tracker,
        Fans_Module             => Cold_Extrusion_Fans,
        Config_Saving_Module    => Machine_Idle_Timeout_Test_Config_Saving,
        Interpolation_Time      => Test_Times.Interpolation_Time);
   package Cold_Extrusion_Heaters_Registration is new Cold_Extrusion_Heaters.Registration;
   package Cold_Extrusion_Test is new
     Cold_Extrusion_Heaters_Registration.Test
       (Heater_Disable_Count,
        Fail_Heater_Start,
        Heater_Current_Reads,
        Heater_Write_Hook,
        Heater_Hardware_Target,
        On_Heater_Write,
        Program_Input_Count,
        Last_Program_Input_Value,
        Last_Program_Input_Applies_From,
        Blocking_Tracker_Registration => Cold_Extrusion_Blocking_Tracker_Registration);
   package Excessive_Extrusion_Motor_Drivers is new Machine_Idle_Timeout_Test_Default_Modules.Motor_Drivers;
   package Excessive_Extrusion_Motor_Drivers_Registration is new Excessive_Extrusion_Motor_Drivers.Registration;
   package Motor_Drivers_Test is new Excessive_Extrusion_Motor_Drivers_Registration.Test;
   Basic_Motor_Power_Trace : VSS.Strings.Virtual_String;
   Fail_Basic_Motor_Power  : Boolean := False;

   --  Two motors, so that the basic motor driver tests can see that a failure does not stop the next motor's callback.
   type Basic_Motor_Test_Name is (First_Basic_Motor, Second_Basic_Motor);
   pragma Unreferenced (First_Basic_Motor, Second_Basic_Motor);

   package Basic_Motor_Test_Controller_Types is new
     Prunt.Controller_Generic_Types
       (Motor_Name                   => Basic_Motor_Test_Name,
        Heater_Name                  => Machine_Idle_Timeout_Test_Name,
        Thermistor_Name              => Machine_Idle_Timeout_Test_Name,
        Board_Temperature_Probe_Name => Machine_Idle_Timeout_Test_Name,
        Fan_Name                     => Machine_Idle_Timeout_Test_Name,
        Tachometer_Name              => Machine_Idle_Timeout_Test_Name,
        Input_Switch_Name            => Machine_Idle_Timeout_Test_Name);
   package Basic_Motor_Test_Default_Modules is new
     Prunt.Default_Modules
       (My_Controller_Generic_Types => Basic_Motor_Test_Controller_Types,
        My_Logger                   => Machine_Idle_Timeout_Test_Logger,
        Worker_Stop_Timeout         => 2.0);
   package Basic_Motor_Test_Motor_Drivers is new Basic_Motor_Test_Default_Modules.Motor_Drivers;
   package Basic_Motor_Test_Motor_Drivers_Registration is new Basic_Motor_Test_Motor_Drivers.Registration;
   package Basic_Motor_Test_Motor_Drivers_Test is new Basic_Motor_Test_Motor_Drivers_Registration.Test;

   procedure Disable_Basic_Motor (Motor : Basic_Motor_Test_Name) is
      pragma Unreferenced (Motor);
   begin
      Basic_Motor_Power_Trace.Append ("disable;");
      if Fail_Basic_Motor_Power then
         raise Prunt.Hardware_Communication_Error;
      end if;
   end Disable_Basic_Motor;

   procedure Enable_Basic_Motor (Motor : Basic_Motor_Test_Name) is
      pragma Unreferenced (Motor);
   begin
      Basic_Motor_Power_Trace.Append ("enable;");
      if Fail_Basic_Motor_Power then
         raise Prunt.Hardware_Communication_Error;
      end if;
   end Enable_Basic_Motor;

   package Basic_Test_Motor_Drivers is new
     Basic_Motor_Test_Default_Modules.Basic_Motor_Drivers
       (Motor_Hardware       =>
          [others =>
             (Kind                      => Prunt.Basic_Motor_Kind,
              Maximum_Delta_Per_Command => 1.0,
              Enable                    => Enable_Basic_Motor'Unrestricted_Access,
              Disable                   => Disable_Basic_Motor'Unrestricted_Access)],
        Motor_Drivers_Module => Basic_Motor_Test_Motor_Drivers);
   package Basic_Motor_Drivers_Test is new
     Basic_Test_Motor_Drivers.Test
       (Power_Trace                   => Basic_Motor_Power_Trace,
        Fail_Power_Change             => Fail_Basic_Motor_Power,
        Create_Motor_Drivers_Instance => Basic_Motor_Test_Motor_Drivers_Test.Create_Unconfigured_Instance);
   procedure Stop_Test_Capture (Result : out Machine_Idle_Timeout_Test_Controller_Types.TMC2240_Capture) is
   begin
      Prunt.TMC2240_Test_UART.Note_Capture_Stopped;
      Result.Count := 2;
      Result.Overflowed := False;
      Result.Final_Steps := 1_000;
      Result.Samples (1) := (Steps => 10, Result => 300, Stalled => False);
      Result.Samples (2) := (Steps => 990, Result => 5, Stalled => True);
   end Stop_Test_Capture;
   --  The capture that every test motor's board returns.

   Excessive_Extrusion_Motor_Hardware :
     constant Machine_Idle_Timeout_Test_Controller_Types.Motor_Hardware_Parameters_Array_Type :=
       [others =>
          (Kind                      => Prunt.TMC2240_UART_Kind,
           Maximum_Delta_Per_Command => 1.0,
           Double_Edge_Stepping      => False,
           TMC2240_UART_Address      => 0,
           TMC2240_Diag_0            => Machine_Idle_Timeout_Test_Name'First,
           TMC2240_Diag_0_Push_Pull  => False,
           TMC2240_UART_Write        => Prunt.TMC2240_Test_UART.Write'Access,
           TMC2240_UART_Read         => Prunt.TMC2240_Test_UART.Read'Access,
           TMC2240_Start_Capture     => Prunt.TMC2240_Test_UART.Start_Capture'Access,
           TMC2240_Stop_Capture      => Stop_Test_Capture'Unrestricted_Access)];
   package TMC2240_Test_Drivers is new
     Machine_Idle_Timeout_Test_Default_Modules.TMC2240_Drivers
       (Motor_Hardware           => Excessive_Extrusion_Motor_Hardware,
        Motor_Drivers_Module     => Excessive_Extrusion_Motor_Drivers,
        Report_Recoverable_Error => Prunt.TMC2240_Test_UART.Record_Reported_Error);
   package Excessive_Extrusion_Basic_Motor_Drivers is new
     Machine_Idle_Timeout_Test_Default_Modules.Basic_Motor_Drivers
       (Motor_Hardware       => Excessive_Extrusion_Motor_Hardware,
        Motor_Drivers_Module => Excessive_Extrusion_Motor_Drivers);
   package TMC2240_Drivers_Test is new
     TMC2240_Test_Drivers.Test (Create_Motor_Drivers_Instance => Motor_Drivers_Test.Create_Unconfigured_Instance);
   package Excessive_Extrusion_Transforms is new
     Prunt.Kinematic_Transforms
       (Machine_Idle_Timeout_Test_Name,
        Machine_Idle_Timeout_Test_Controller_Types.Motor_Position);
   package Excessive_Extrusion_Kinematics is new
     Machine_Idle_Timeout_Test_Default_Modules.Kinematics
       (Transforms                 => Excessive_Extrusion_Transforms,
        Config_Saving_Module       => Machine_Idle_Timeout_Test_Config_Saving,
        Motor_Drivers_Module       => Excessive_Extrusion_Motor_Drivers,
        Basic_Motor_Drivers_Module => Excessive_Extrusion_Basic_Motor_Drivers,
        TMC2240_Drivers_Module     => TMC2240_Test_Drivers);
   package Excessive_Extrusion_Kinematics_Registration is new Excessive_Extrusion_Kinematics.Registration;
   package Kinematics_Test is new Excessive_Extrusion_Kinematics_Registration.Test;
   package Excessive_Extrusion_Motion is new
     Machine_Idle_Timeout_Test_Default_Modules.Motion
       (Config_Saving_Module          => Machine_Idle_Timeout_Test_Config_Saving,
        Kinematics_Module             => Excessive_Extrusion_Kinematics,
        Pending_State_Queue_Length    => 10,
        Pending_Feedrate_Queue_Length => 20);
   package Excessive_Extrusion_Motion_Registration is new Excessive_Extrusion_Motion.Registration;
   package Excessive_Extrusion_Test is new Excessive_Extrusion_Motion_Registration.Test;
   package Input_Shapers_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Input_Shapers
       (Config_Saving_Module => Machine_Idle_Timeout_Test_Config_Saving,
        Kinematics_Module    => Excessive_Extrusion_Kinematics,
        Interpolation_Time   => 0.000_05 * Prunt.s);
   package Input_Shapers_Module_Registration is new Input_Shapers_Module.Registration;
   package Input_Shapers_Test is new Input_Shapers_Module_Registration.Test;
   Power_Trace : VSS.Strings.Virtual_String;

   procedure Turn_Power_On is
   begin
      Power_Trace.Append ("on;");
   end Turn_Power_On;

   procedure Turn_Power_Off is
   begin
      Power_Trace.Append ("off;");
   end Turn_Power_Off;

   function Power_Is_On return Boolean
   is (True);

   procedure Request_Smart_Plug_Shutdown is
   begin
      Power_Trace.Append ("shutdown;");
      raise Prunt.Controller_Shutdown_Requested;
   end Request_Smart_Plug_Shutdown;

   package Power_Control_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Power_Control
       (Power_Control_Hardware =>
          (Turn_On  => Turn_Power_On'Unrestricted_Access,
           Turn_Off => Turn_Power_Off'Unrestricted_Access,
           Is_On    => Power_Is_On'Unrestricted_Access));
   package Smart_Plugs_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Smart_Plugs
       (Request_Smart_Plug_Shutdown => Request_Smart_Plug_Shutdown);
   package Smart_Plugs_Module_Registration is new Smart_Plugs_Module.Registration;
   package Smart_Plugs_Test is new Smart_Plugs_Module_Registration.Test (Power_Trace);
   package Power_Control_Module_Registration is new Power_Control_Module.Registration;
   package Power_Control_Test is new Power_Control_Module_Registration.Test (Power_Trace);

   function Status_Reporter_Position return Prunt.Position is
      use type Prunt.Length;
   begin
      return [others => 0.0 * Prunt.mm];
   end Status_Reporter_Position;
   function Status_Reporter_File_Name return VSS.Strings.Virtual_String
   is (VSS.Strings.Empty_Virtual_String);
   function Status_Reporter_Line return Prunt.File_Line_Count
   is (0);
   function Status_Reporter_Print_Time_Estimate return Prunt.Print_Time_Estimates.Print_Time_Estimate
   is ((others => <>));
   function Status_Reporter_Paused return Boolean
   is (False);
   function Status_Reporter_Pause_Waits return Boolean
   is (False);
   function Status_Reporter_Live_Scale return Prunt.Dimensionless
   is (1.0);
   function Status_Reporter_Axis_Is_Homed (Axis : Prunt.Axis_Name) return Boolean
   is (True);
   package Internal_Status_Reporter_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Internal_Status_Reporter
       (Get_Position            => Status_Reporter_Position,
        Get_File_Name           => Status_Reporter_File_Name,
        Get_Line                => Status_Reporter_Line,
        Get_Print_Time_Estimate => Status_Reporter_Print_Time_Estimate,
        Stepgen_Paused          => Status_Reporter_Paused,
        Stepgen_Pause_Waits     => Status_Reporter_Pause_Waits,
        Live_Feedrate_Scale     => Status_Reporter_Live_Scale,
        Live_Flow_Scale         => Status_Reporter_Live_Scale,
        Maximum_Live_Flow_Scale => Status_Reporter_Live_Scale,
        Axis_Is_Homed           => Status_Reporter_Axis_Is_Homed);
   package Internal_Status_Reporter_Module_Registration is new Internal_Status_Reporter_Module.Registration;
   package Internal_Status_Reporter_Test is new Internal_Status_Reporter_Module_Registration.Test;
   package Dispatch_Helpers is new Prunt.Controller_Helpers (Machine_Idle_Timeout_Test_Controller_Types);
   package Module_Initialization_Test is new Dispatch_Helpers.Module_Initialization_Test;

   procedure Test_Smart_Plugs_Gcode_Routing (T : in out Trendy_Test.Operation'Class) is
      use VSS.Strings;
      use Dispatch_Helpers;
      package Modules renames Machine_Idle_Timeout_Test_Controller_Types.My_Modules;

      Both_Modules     : constant Gcode_Dispatch_Maps.Map :=
        Build_Gcode_Dispatch_Map
          (["Power Control" => Power_Control_Module_Registration.Module'(Modules.Module with null record),
            "Smart Plug"    => Smart_Plugs_Module_Registration.Module'(Modules.Module with null record)]);
      Only_Smart_Plugs : constant Gcode_Dispatch_Maps.Map :=
        Build_Gcode_Dispatch_Map
          (["Smart Plug" => Smart_Plugs_Module_Registration.Module'(Modules.Module with null record)]);
      Bare_Args        : constant Prunt.Gcode_Arguments.Arguments := Prunt.Gcode_Arguments.Parse_Arguments ("M81");
      Plug_Args        : constant Prunt.Gcode_Arguments.Arguments := Prunt.Gcode_Arguments.Parse_Arguments ("M81 P");
   begin
      T.Register;
      T.Assert
        (Find_Module_Name (Both_Modules, ('M', 81), Plug_Args) = "Smart Plug",
         "M81 P must be owned by the smart plug module");
      T.Assert
        (Find_Module_Name (Both_Modules, ('M', 81), Bare_Args) = "Power Control",
         "bare M81 must still be owned by board power control");
      T.Assert
        (Find_Module_Name (Only_Smart_Plugs, ('M', 81), Plug_Args) = "Smart Plug",
         "M81 P must work without a board power-control module");
      T.Assert
        (Find_Module_Name (Only_Smart_Plugs, ('M', 81), Bare_Args).Is_Empty,
         "the smart plug module must not claim bare M81");
   end Test_Smart_Plugs_Gcode_Routing;

   procedure Test_Extra_Modules_Reserve_Default_Names (T : in out Trendy_Test.Operation'Class) is
      use VSS.Strings;
      use Dispatch_Helpers;
      package Modules renames Machine_Idle_Timeout_Test_Controller_Types.My_Modules;

      Plug         : constant Modules.Module'Class :=
        Smart_Plugs_Module_Registration.Module'(Modules.Module with null record);
      Power        : constant Modules.Module'Class :=
        Power_Control_Module_Registration.Module'(Modules.Module with null record);
      Selected     : constant Machine_Idle_Timeout_Test_Controller_Types.Module_Maps.Map := ["Smart Plug" => Plug];
      All_Defaults : constant Machine_Idle_Timeout_Test_Controller_Types.Module_Maps.Map :=
        ["Smart Plug" => Plug, "Power Control" => Power];

      procedure Expect_Rejected (Extra_Name : Virtual_String; Message : String) is
      begin
         declare
            Result : constant Machine_Idle_Timeout_Test_Controller_Types.Module_Maps.Map :=
              Add_Extra_Modules (Selected, All_Defaults, [Extra_Name => Power])
            with Unreferenced;
         begin
            T.Fail (Message);
         end;
      exception
         when Constraint_Error =>
            null;
      end Expect_Rejected;
   begin
      T.Register;

      Expect_Rejected ("Smart Plug", "an extra module must not reuse a selected default module's name");
      Expect_Rejected
        ("Power Control", "an extra module must not reuse the name of a default module this board leaves out");

      declare
         Result : constant Machine_Idle_Timeout_Test_Controller_Types.Module_Maps.Map :=
           Add_Extra_Modules (Selected, All_Defaults, ["Board Power" => Power]);
      begin
         T.Assert (Natural (Result.Length) = 2, "a non-reserved extra module must be added to the selected defaults");
         T.Assert (Result.Contains ("Smart Plug"), "the selected defaults must be kept");
         T.Assert (Result.Contains ("Board Power"), "the extra module must be kept under its own key");
         T.Assert (not Result.Contains ("Power Control"), "unselected defaults must not be added");
      end;
   end Test_Extra_Modules_Reserve_Default_Names;

   Timeout_Report_Count : Natural := 0
   with Atomic, Volatile;

   function Get_Timeout_Report_Count return Natural
   is (Timeout_Report_Count);

   procedure Request_Machine_Idle_Timeout_Shutdown (Message : String) is
      pragma Unreferenced (Message);
   begin
      Timeout_Report_Count := @ + 1;
   end Request_Machine_Idle_Timeout_Shutdown;

   procedure Reset_Timeout_Report_Count is
   begin
      Timeout_Report_Count := 0;
   end Reset_Timeout_Report_Count;

   package Machine_Idle_Timeout_Test_Idle_Emitter is new Machine_Idle_Timeout_Test_Default_Modules.Idle_Emitter;
   package Machine_Idle_Timeout_Test_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Machine_Idle_Timeout
       (Config_Saving_Module => Machine_Idle_Timeout_Test_Config_Saving,
        Idle_Emitter_Module  => Machine_Idle_Timeout_Test_Idle_Emitter,
        Request_Shutdown     => Request_Machine_Idle_Timeout_Shutdown);
   package Machine_Idle_Timeout_Test_Module_Registration is new Machine_Idle_Timeout_Test_Module.Registration;
   package Machine_Idle_Timeout_Test is new
     Machine_Idle_Timeout_Test_Module_Registration.Test
       (Get_Report_Count   => Get_Timeout_Report_Count,
        Reset_Report_Count => Reset_Timeout_Report_Count);

   procedure Test_Machine_Idle_Timeout_Gcode_Routing (T : in out Trendy_Test.Operation'Class) is
      use VSS.Strings;
      use Dispatch_Helpers;
      package Modules renames Machine_Idle_Timeout_Test_Controller_Types.My_Modules;

      Dispatch_Map : constant Gcode_Dispatch_Maps.Map :=
        Build_Gcode_Dispatch_Map
          (["Machine Idle Timeout" =>
              Machine_Idle_Timeout_Test_Module_Registration.Module'(Modules.Module with null record)]);

      function Owner (Line : Virtual_String) return Virtual_String
      is (Find_Module_Name (Dispatch_Map, ('M', 85), Prunt.Gcode_Arguments.Parse_Arguments (Line)));
   begin
      T.Register;
      T.Assert (Owner ("M85 S600") = "Machine Idle Timeout", "M85 with a small integer timeout must be routed");
      T.Assert
        (Owner ("M85 S3600") = "Machine Idle Timeout",
         "M85 with a timeout the parser reports as a float must be routed");
      T.Assert (Owner ("M85 S30.5") = "Machine Idle Timeout", "M85 with a fractional timeout must be routed");
      T.Assert (Owner ("M85") = "Machine Idle Timeout", "bare M85 must be routed");
   end Test_Machine_Idle_Timeout_Gcode_Routing;

   Thermistor_Reads   : Prunt.Worker_Release_Test_Support.Read_Fault;
   Tachometer_Reads   : Prunt.Worker_Release_Test_Support.Read_Fault;
   Input_Switch_Reads : Prunt.Worker_Release_Test_Support.Read_Fault;
   --  Each counts the reads its module's background worker makes and can make them fail.

   procedure Reconfigure_Fault_Injected_Thermistor
     (Thermistor : Machine_Idle_Timeout_Test_Name; Parameters : Prunt.Thermistors.Thermistor_Parameters)
   is null;

   function Get_Fault_Injected_Temperature
     (Thermistor : Machine_Idle_Timeout_Test_Name; Requires_Fresh : Boolean) return Prunt.Temperature
   is
      pragma Unreferenced (Thermistor, Requires_Fresh);
      use type Prunt.Temperature;
   begin
      Prunt.Worker_Release_Test_Support.Read (Thermistor_Reads);
      return 20.0 * Prunt.celsius;
   end Get_Fault_Injected_Temperature;

   function Get_Fault_Injected_Pulse_Frequency
     (Tachometer : Machine_Idle_Timeout_Test_Name; Requires_Fresh : Boolean) return Prunt.Frequency
   is
      pragma Unreferenced (Tachometer, Requires_Fresh);
      use type Prunt.Frequency;
   begin
      Prunt.Worker_Release_Test_Support.Read (Tachometer_Reads);
      return 0.0 * Prunt.hertz;
   end Get_Fault_Injected_Pulse_Frequency;

   function Get_Fault_Injected_Switch_State (Switch : Machine_Idle_Timeout_Test_Name) return Boolean is
      pragma Unreferenced (Switch);
   begin
      Prunt.Worker_Release_Test_Support.Read (Input_Switch_Reads);
      return False;
   end Get_Fault_Injected_Switch_State;

   package Fault_Injected_Thermistors is new
     Machine_Idle_Timeout_Test_Default_Modules.Thermistors
       (Thermistor_Hardware =>
          [others =>
             (Reconfigure     => Reconfigure_Fault_Injected_Thermistor'Unrestricted_Access,
              Get_Temperature => Get_Fault_Injected_Temperature'Unrestricted_Access)]);
   package Fault_Injected_Thermistors_Registration is new Fault_Injected_Thermistors.Registration;
   package Thermistors_Module_Test is new Fault_Injected_Thermistors_Registration.Test (Thermistor_Reads);
   package Fault_Injected_Tachometers is new
     Machine_Idle_Timeout_Test_Default_Modules.Tachometers
       (Tachometer_Hardware =>
          [others => (Get_Pulse_Frequency => Get_Fault_Injected_Pulse_Frequency'Unrestricted_Access)]);
   package Fault_Injected_Tachometers_Registration is new Fault_Injected_Tachometers.Registration;
   package Tachometers_Module_Test is new Fault_Injected_Tachometers_Registration.Test (Tachometer_Reads);
   package Fault_Injected_Input_Switches is new
     Machine_Idle_Timeout_Test_Default_Modules.Input_Switches
       (Input_Switch_Hardware =>
          [others => (Visible_To_User => True, Get_State => Get_Fault_Injected_Switch_State'Unrestricted_Access)]);
   package Fault_Injected_Input_Switches_Registration is new Fault_Injected_Input_Switches.Registration;
   package Input_Switches_Module_Test is new Fault_Injected_Input_Switches_Registration.Test (Input_Switch_Reads);
   package Hidden_Input_Switches is new
     Machine_Idle_Timeout_Test_Default_Modules.Input_Switches
       (Input_Switch_Hardware => [others => (Visible_To_User => False, Get_State => null)]);
   --  Hardware whose only switch is hidden from the user, such as a TMC DIAG0 input.
   Hidden_Input_Switch_Reads : Prunt.Worker_Release_Test_Support.Read_Fault;
   --  Unused: only the visibility tests, which read no switch states, run for Hidden_Input_Switches.
   package Hidden_Input_Switches_Registration is new Hidden_Input_Switches.Registration;
   package Hidden_Input_Switches_Test is new Hidden_Input_Switches_Registration.Test (Hidden_Input_Switch_Reads);
   package Homing_Module is new
     Machine_Idle_Timeout_Test_Default_Modules.Homing
       (Config_Saving_Module   => Machine_Idle_Timeout_Test_Config_Saving,
        Kinematics_Module      => Excessive_Extrusion_Kinematics,
        Input_Switches_Module  => Fault_Injected_Input_Switches,
        TMC2240_Drivers_Module => TMC2240_Test_Drivers,
        Interpolation_Time     => 0.000_1 * Prunt.s);
   package Homing_Module_Registration is new Homing_Module.Registration;
   package Homing_Test is new
     Homing_Module_Registration.Test (Kinematics_Registration => Excessive_Extrusion_Kinematics_Registration);

   type No_Input_Switch_Name is range 1 .. 0;
   --  Hardware without input switches, such as a board with only basic motor drivers.
   package No_Input_Switch_Controller_Types is new
     Prunt.Controller_Generic_Types
       (Motor_Name                   => Machine_Idle_Timeout_Test_Name,
        Heater_Name                  => Machine_Idle_Timeout_Test_Name,
        Thermistor_Name              => Machine_Idle_Timeout_Test_Name,
        Board_Temperature_Probe_Name => Machine_Idle_Timeout_Test_Name,
        Fan_Name                     => Machine_Idle_Timeout_Test_Name,
        Tachometer_Name              => Machine_Idle_Timeout_Test_Name,
        Input_Switch_Name            => No_Input_Switch_Name);
   package No_Input_Switch_Default_Modules is new
     Prunt.Default_Modules
       (My_Controller_Generic_Types => No_Input_Switch_Controller_Types,
        My_Logger                   => Machine_Idle_Timeout_Test_Logger,
        Worker_Stop_Timeout         => 2.0);
   package No_Input_Switch_Config_Saving is new No_Input_Switch_Default_Modules.Config_Saving;
   package No_Input_Switch_Motor_Drivers is new No_Input_Switch_Default_Modules.Motor_Drivers;
   No_Input_Switch_Motor_Hardware : constant No_Input_Switch_Controller_Types.Motor_Hardware_Parameters_Array_Type :=
     [others =>
        (Kind                      => Prunt.Basic_Motor_Kind,
         Maximum_Delta_Per_Command => 1.0,
         Enable                    => null,
         Disable                   => null)];
   --  Without input switches there can be no TMC2240 motors, whose DIAG0 output needs one.
   package No_Input_Switch_Basic_Motor_Drivers is new
     No_Input_Switch_Default_Modules.Basic_Motor_Drivers
       (Motor_Hardware       => No_Input_Switch_Motor_Hardware,
        Motor_Drivers_Module => No_Input_Switch_Motor_Drivers);
   package No_Input_Switch_TMC2240_Drivers is new
     No_Input_Switch_Default_Modules.TMC2240_Drivers
       (Motor_Hardware           => No_Input_Switch_Motor_Hardware,
        Motor_Drivers_Module     => No_Input_Switch_Motor_Drivers,
        Report_Recoverable_Error => Prunt.TMC2240_Test_UART.Record_Reported_Error);
   package No_Input_Switch_Transforms is new
     Prunt.Kinematic_Transforms (Machine_Idle_Timeout_Test_Name, No_Input_Switch_Controller_Types.Motor_Position);
   package No_Input_Switch_Kinematics is new
     No_Input_Switch_Default_Modules.Kinematics
       (Transforms                 => No_Input_Switch_Transforms,
        Config_Saving_Module       => No_Input_Switch_Config_Saving,
        Motor_Drivers_Module       => No_Input_Switch_Motor_Drivers,
        Basic_Motor_Drivers_Module => No_Input_Switch_Basic_Motor_Drivers,
        TMC2240_Drivers_Module     => No_Input_Switch_TMC2240_Drivers);
   package No_Input_Switch_Input_Switches is new
     No_Input_Switch_Default_Modules.Input_Switches (Input_Switch_Hardware => []);
   package No_Input_Switch_Homing is new
     No_Input_Switch_Default_Modules.Homing
       (Config_Saving_Module   => No_Input_Switch_Config_Saving,
        Kinematics_Module      => No_Input_Switch_Kinematics,
        Input_Switches_Module  => No_Input_Switch_Input_Switches,
        TMC2240_Drivers_Module => No_Input_Switch_TMC2240_Drivers,
        Interpolation_Time     => 0.000_1 * Prunt.s);
   package No_Input_Switch_Config_Saving_Registration is new No_Input_Switch_Config_Saving.Registration;
   package No_Input_Switch_Motor_Drivers_Registration is new No_Input_Switch_Motor_Drivers.Registration;
   package No_Input_Switch_Basic_Motor_Drivers_Registration is new No_Input_Switch_Basic_Motor_Drivers.Registration;
   package No_Input_Switch_Kinematics_Registration is new No_Input_Switch_Kinematics.Registration;
   package No_Input_Switch_Homing_Registration is new No_Input_Switch_Homing.Registration;
   package No_Input_Switch_Homing_Test is new
     No_Input_Switch_Homing_Registration.No_Input_Switches_Test
       (Config_Saving_Registration       => No_Input_Switch_Config_Saving_Registration,
        Motor_Drivers_Registration       => No_Input_Switch_Motor_Drivers_Registration,
        Basic_Motor_Drivers_Registration => No_Input_Switch_Basic_Motor_Drivers_Registration,
        Kinematics_Registration          => No_Input_Switch_Kinematics_Registration);

   package Moving_Averages_Float is new Prunt.Moving_Averages (Float);
   package Moving_Averages_Float_Test is new Moving_Averages_Float.Test;
   package Moving_Averages_Length is new Prunt.Moving_Averages (Prunt.Length);
   package Moving_Averages_Length_Test is new Moving_Averages_Length.Test;

   package Generic_Lock is new Prunt.Generic_Lock;
   package Generic_Lock_Test is new Generic_Lock.Test;

   function Is_Xcov_Dump return Boolean;

   function Filter return String is
   begin
      if Is_Xcov_Dump then
         if Ada.Command_Line.Argument_Count >= 2 then
            return Ada.Command_Line.Argument (2);
         else
            return "";
         end if;
      elsif Ada.Command_Line.Argument_Count >= 1 then
         return Ada.Command_Line.Argument (1);
      else
         return "";
      end if;
   end Filter;

   function Is_Xcov_Dump return Boolean
   is (Ada.Command_Line.Argument_Count >= 1 and then Ada.Command_Line.Argument (1) = "xcov_dump");

   procedure Xcov_Dump (Name : String) is
   begin
      pragma Annotate (Xcov, Dump_Buffers, "individual_test-" & Name);
      pragma Annotate (Xcov, Reset_Buffers);
   end Xcov_Dump;
begin
   Trendy_Test.Register (Trendy_Test.Test_Group'[Test_Smart_Plugs_Gcode_Routing'Unrestricted_Access]);
   Trendy_Test.Register (Trendy_Test.Test_Group'[Test_Extra_Modules_Reserve_Default_Names'Unrestricted_Access]);
   Trendy_Test.Register (Module_Initialization_Test.All_Tests);
   Trendy_Test.Register (Smart_Plugs_Test.All_Tests);
   Trendy_Test.Register (Power_Control_Test.All_Tests);
   Trendy_Test.Register (Internal_Status_Reporter_Test.All_Tests);
   Trendy_Test.Register (Config_Saving_Test.All_Tests);
   Trendy_Test.Register (Motor_Drivers_Test.All_Tests);
   Trendy_Test.Register (Basic_Motor_Drivers_Test.All_Tests);
   Trendy_Test.Register (Blocking_Tracker_Test.All_Tests);
   Trendy_Test.Register (Dwell_Test.All_Tests);
   Trendy_Test.Register (Kinematics_Test.All_Tests);
   Trendy_Test.Register (Prunt.Smart_Plugs.Test.All_Tests);
   Trendy_Test.Register (Generic_Lock_Test.All_Tests);
   Trendy_Test.Register (Machine_Idle_Timeout_Test.All_Tests);
   Trendy_Test.Register (Trendy_Test.Test_Group'[Test_Machine_Idle_Timeout_Gcode_Routing'Unrestricted_Access]);
   Trendy_Test.Register (Cold_Extrusion_Test.All_Tests);
   Trendy_Test.Register (Excessive_Extrusion_Test.All_Tests);
   Trendy_Test.Register (Input_Shapers_Test.All_Tests);
   Trendy_Test.Register (TMC2240_Drivers_Test.All_Tests);
   Trendy_Test.Register (Thermistors_Module_Test.All_Tests);
   Trendy_Test.Register (Tachometers_Module_Test.All_Tests);
   Trendy_Test.Register (Input_Switches_Module_Test.All_Tests);
   Trendy_Test.Register (Hidden_Input_Switches_Test.Visibility_Tests);
   Trendy_Test.Register (Homing_Test.All_Tests);
   Trendy_Test.Register (No_Input_Switch_Homing_Test.All_Tests);
   Trendy_Test.Register (Prunt.Wizards.Test.All_Tests);
   Trendy_Test.Register (Prunt.StallGuard_Analysis.Test.All_Tests);
   Trendy_Test.Register (Moving_Averages_Float_Test.All_Tests);
   Trendy_Test.Register (Moving_Averages_Length_Test.All_Tests);
   Trendy_Test.Register (Prunt.Bounded_Indefinite_Queues_Test.All_Tests);
   Trendy_Test.Register (Prunt.Bounded_Indefinite_Vectors_Test.All_Tests);
   Trendy_Test.Register (Prunt.Command_Line_Arguments.Test.All_Tests);
   Trendy_Test.Register (Prunt.Config.Test.All_Tests);
   Trendy_Test.Register (Prunt.Dummy_Allocator.Test.All_Tests);
   Trendy_Test.Register (Prunt.Exception_Occurrence_Holders.Test.All_Tests);
   Trendy_Test.Register (Prunt.Gcode_Arguments.Test.All_Tests);
   Trendy_Test.Register (Prunt.Gcode_Queues.Test.All_Tests);
   Trendy_Test.Register (Prunt.Idle_Scheduling.Test.All_Tests);
   Trendy_Test.Register (Prunt.Print_Time_Estimates.Test.All_Tests);
   Trendy_Test.Register (Prunt.Indefinite_Ordered_Maps_With_Insertion_Order_Test.All_Tests);
   Trendy_Test.Register (Prunt.Input_Shapers.Basic_Shapers.Test.All_Tests);
   Trendy_Test.Register (Prunt.Thermal_Control_Test.All_Tests);
   Trendy_Test.Register (Prunt.Input_Shapers.Pressure_Advance_Shapers.Test.All_Tests);
   Trendy_Test.Register (Prunt.Integration_Config_Overlays.Test.All_Tests);
   Trendy_Test.Register (Prunt.JSON.Test.All_Tests);
   Trendy_Test.Register (Prunt.Machine_Control.Test.All_Tests);
   Trendy_Test.Register (Prunt.Kinematic_Transforms_Test.All_Tests);
   Trendy_Test.Register (Prunt.LAPACK.Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Corner_Transitions.Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Stereographic_Curves.Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Planner_Primitive_Jet_Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Block_Ring_Test.All_Tests);
   Trendy_Test.Register (Prunt.Executed_Position_Rings_Test.All_Tests);
   Trendy_Test.Register (Prunt.Live_Scale_Slews.Test.All_Tests);
   Trendy_Test.Register (Prunt.Step_Generator_Restart_Test.All_Tests);
   Trendy_Test.Register (Prunt.Step_Generator_Shaping_Test.All_Tests);
   Trendy_Test.Register (Prunt.Step_Generator_Timing_Test.All_Tests);
   Trendy_Test.Register (Prunt.Status_Manager.Test.All_Tests);
   Trendy_Test.Register (Prunt.Thermistors.Test.All_Tests);
   Trendy_Test.Register (Prunt.Motion_Planner.Trajectory.Test.All_Tests);
   Trendy_Test.Register (Prunt.Update_Checker_Test.All_Tests);
   Trendy_Test.Register (Prunt.UTF_8_Text_IO.Test.All_Tests);
   Trendy_Test.Register (Prunt.WebSocket_Broadcasts.Test.All_Tests);

   if Is_Xcov_Dump then
      pragma Annotate (Xcov, Dump_Buffers, "individual_test-tests.(startup)");
      pragma Annotate (Xcov, Reset_Buffers);
      Trendy_Test.Reports.Print_Basic_Report (Trendy_Test.Run (Xcov_Dump'Access, Filter));
   else
      Trendy_Test.Reports.Print_Basic_Report (Trendy_Test.Run (Filter => Filter));
      pragma Annotate (Xcov, Dump_Buffers, "all_tests");
   end if;
   Machine_Idle_Timeout_Test_Logger_Control.Stop;
exception
   when others =>
      Machine_Idle_Timeout_Test_Logger_Control.Stop;
      raise;
end Tests;
