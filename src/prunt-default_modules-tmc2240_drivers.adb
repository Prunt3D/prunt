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

with Ada.Real_Time;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded;

with Prunt.Default_Modules.TMC2240_Drivers.Config_Paths;

package body Prunt.Default_Modules.TMC2240_Drivers is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;

   function Build_Schema return Config.Config_Property_Maps.Map is separate;

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config is separate;

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config) is separate;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector is separate;

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier) is separate;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class is
   begin
      return
        Config.Versioned_Config_Schema'
          (Version => 1, Module_Instance_Tag => Module_Instance'Tag, Top_Level_Items => Build_Schema);
   end Config_Schema;

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map is
      function TMC2240_Fields
        (Kind : Status_Manager.Status_Value_Kind; Unit : Virtual_String; Description : Virtual_String)
         return Status_Manager.Status_Value_Maps.Map;

      function TMC2240_Fields
        (Kind : Status_Manager.Status_Value_Kind; Unit : Virtual_String; Description : Virtual_String)
         return Status_Manager.Status_Value_Maps.Map
      is
         Result : Status_Manager.Status_Value_Maps.Map;
      begin
         for M in Motor_Name loop
            if Motor_Hardware (M).Kind in TMC2240_UART_Kind then
               Result.Insert
                 (+M'Image,
                  (Kind        => Kind,
                   Unit        => Unit,
                   Description => Description & Conversions.To_Virtual_String (M'Image),
                   Condition   => ""));
            end if;
         end loop;
         return Result;
      end TMC2240_Fields;
   begin
      return
        ["Temperature"                 =>
           TMC2240_Fields (Status_Manager.Real_Kind, "°C", "Driver temperature of motor "),
         "StallGuard value"            =>
           TMC2240_Fields (Status_Manager.Integer_Kind, "", "StallGuard result of motor "),
         "Supply voltage"              => TMC2240_Fields (Status_Manager.Real_Kind, "V", "Supply voltage of motor "),
         "Overtemperature"             =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Overtemperature flag of motor "),
         "Overtemperature pre-warning" =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Overtemperature pre-warning of motor "),
         "Stall detected"              =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Stall detected for motor "),
         "Driver error"                =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Driver error flag of motor "),
         "Undervoltage charge pump"    =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Undervoltage charge pump flag of motor "),
         "VM undervoltage"             =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "VM undervoltage flag of motor "),
         "Short to VS phase A"         =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Short to VS (phase A) flag of motor "),
         "Short to VS phase B"         =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Short to VS (phase B) flag of motor "),
         "StealthChop active"          =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "StealthChop active flag of motor "),
         "Full step active"            =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Full step active flag of motor "),
         "Short to GND phase A"        =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Short to GND (phase A) flag of motor "),
         "Short to GND phase B"        =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Short to GND (phase B) flag of motor "),
         "Open load phase A"           =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Open load (phase A) flag of motor "),
         "Open load phase B"           =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Open load (phase B) flag of motor "),
         "Motor standstill"            =>
           TMC2240_Fields (Status_Manager.Boolean_Kind, "", "Motor standstill flag of motor ")];
   end Status_Schema;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize
           (Config_In                         => Config_Data_To_User_Config (Config_Data),
            Motor_Drivers_Module_Instance_Ref => Get_Other_Instance (Motor_Drivers_Module.Module_Instance'Tag),
            Report_Config_Error               => Report_Config_Error,
            Status_Emitter_In                 => Status_Emitter);
      end return;
   end Initialize;

   overriding
   procedure Finalize (Object : in out TMC_Motor_Manager) is
      Disable   : constant Boolean := Object.Started;
      Confirmed : Boolean := False;
      Name      : constant String := "The TMC2240 UART manager for motor " & Object.Motor'Image;

      procedure Stop_Manager;
      --  Ask the manager to stop, and to disable the driver if Disable.

      procedure Stop_Manager is
      begin
         --  A manager that does not accept is stuck in a UART call. A disable through the same UART would most likely
         --  wait forever too, and release could then never cut smart plug power or release the other modules, so
         --  leave the driver to that power cut or the next board reset.
         if Disable then
            select
               Object.UART.Get.Stop_And_Disable (Object.Motor, Object.CHOPCONF);
            or
               delay Worker_Stop_Timeout;
               Abandon_Worker (Name);
            end select;
         else
            select
               Object.UART.Get.Stop;
            or
               delay Worker_Stop_Timeout;
               Abandon_Worker (Name);
            end select;
         end if;
      end Stop_Manager;
   begin
      if Object.Kind /= TMC2240_UART_Kind or else (Object.UART.Is_Null and then not Disable) then
         return;
      end if;
      Object.Started := False;

      if Object.UART.Is_Null then
         Object.UART.Set (Create_UART_Manager'Access);
      end if;
      begin
         Stop_Manager;
      exception
         when Tasking_Error =>
            --  An exception escaping an entry body, such as the Constraint_Error from enabling a motor that the
            --  configuration disables, terminates the manager and is reported by the task termination handler. The
            --  manager no longer uses the UART, so a new one must still disable the driver.
            if Disable then
               Object.UART.Set (Create_UART_Manager'Access);
               Stop_Manager;
            end if;
      end;

      if Disable then
         --  A board serializes the drivers that share a UART, so the disable may wait behind another manager that is
         --  stuck in a call. Waiting for it without a limit would then block release as that manager would.
         begin
            select
               Object.UART.Get.Finish (Confirmed);
            or
               delay Worker_Stop_Timeout;
               Abandon_Worker (Name & ", which was disabling the driver,");
            end select;
         exception
            when Tasking_Error =>
               --  The disable raised an unexpected exception, which the task termination handler reports.
               Confirmed := False;
         end;
      end if;

      while not Object.UART.Get.Element.all'Terminated loop
         delay 0.001;
      end loop;

      if Disable and then not Confirmed then
         raise Hardware_Communication_Error with "Unable to confirm motor disable for " & Object.Motor'Image;
      end if;
   end Finalize;

   function Generate_Default_Registers
     (Config              : User_Config_TMC2240;
      Motor_Enabled       : Boolean;
      Report_Config_Error : access procedure (Path : Prunt.Config.Config_Path; Message : Virtual_String);
      Motor               : Motor_Name;
      Distance_Per_Step   : Length) return TMC2240_Registers
   is
      Distance_Per_TSTEP_Microstep : constant Length :=
        Distance_Per_Step * (MRES_To_Dimensionless (Config.MRES) / 256.0);
      --  The driver measures TSTEP between 1/256 microsteps whatever MRES is, so the TSTEP thresholds (TPWMTHRS and
      --  THIGH) are derived from the distance of a 1/256 microstep, not from the distance of a step input.

      Hysteresis_Error_Reported : Boolean := False;
      --  Report_Config_Error only records the error, so the final hysteresis check needs to know whether an error
      --  covering the register values has already been reported.
   begin
      if Motor_Hardware (Motor).TMC2240_Diag_0_Push_Pull
        and then
          (for some Other in Motor_Name =>
             Other /= Motor
             and then Motor_Hardware (Other).Kind = TMC2240_UART_Kind
             and then Motor_Hardware (Other).TMC2240_Diag_0 = Motor_Hardware (Motor).TMC2240_Diag_0)
      then
         raise Constraint_Error with "Drivers sharing a DIAG0 input must use open-collector outputs.";
      end if;

      return
         Result : TMC2240_Registers :=
           (GCONF         =>
              (Reserved_1       => 0,
               Fast_Standstill  => TMC_Boolean (Config.FAST_STANDSTILL),
               En_PWM_Mode      => TMC_Boolean (Config.StealthChop2.Kind = Enabled),
               Multistep_Filt   =>
                 TMC_Boolean
                   (Config.StealthChop2.Kind = Enabled and then Config.StealthChop2.Parameters.MULTISTEP_FILT),
               Invert_Direction => False,
               Diag0_Error      => False,
               Diag0_OTPW       => False,
               Diag0_Stall      => False,
               Diag1_Stall      => False,
               Diag1_Index      => False,
               Diag1_On_State   => False,
               Reserved_2       => 0,
               Diag_0_Push_Pull => TMC_Boolean (Motor_Hardware (Motor).TMC2240_Diag_0_Push_Pull),
               Diag_1_Push_Pull => False,
               Small_Hysteresis => True,
               Stop_Enable      => False,
               Direct_Mode      => False,
               Reserved_3       => 0),
            DRV_CONF      =>
              (Current_Range =>
                 (if Config.Run_Current > 2.0 * amp
                  then Max_3A
                  elsif Config.Run_Current > 1.0 * amp
                  then Max_2A
                  else Max_1A),
               Reserved_1    => 0,
               Slope_Control => Config.SLOPE_CONTROL,
               Reserved_2    => 0),
            GLOBAL_SCALER =>
              (Global_Scaler =>
                 (if Config.Run_Current = 3.0 * amp
                  then 0
                  elsif Config.Run_Current > 2.0 * amp
                  then
                    TMC_Types.TMC2240.Global_Scaler_Type
                      (Dimensionless'Floor (Dimensionless (Config.Run_Current / (3.0 * amp)) * 256.0))
                  elsif Config.Run_Current = 2.0 * amp
                  then 0
                  elsif Config.Run_Current > 1.0 * amp
                  then
                    TMC_Types.TMC2240.Global_Scaler_Type
                      (Dimensionless'Floor (Dimensionless (Config.Run_Current / (2.0 * amp)) * 256.0))
                  elsif Config.Run_Current = 1.0 * amp
                  then 0
                  else
                    TMC_Types.TMC2240.Global_Scaler_Type
                      (Dimensionless'Max
                         (32.0, Dimensionless'Floor (Dimensionless (Config.Run_Current / (1.0 * amp)) * 256.0)))),
               Reserved      => 0),
            IHOLD_IRUN    =>
              (I_Hold       =>
                 (if Motor_Enabled
                  then TMC_Types.Unsigned_5 (Dimensionless'Max (0.0, Dimensionless'Floor (Config.IHOLD * 32.0 - 1.0)))
                  else 0),
               Reserved_1   => 0,
               I_Run        =>
                 (if Motor_Enabled
                  then TMC_Types.Unsigned_5 (Dimensionless'Max (0.0, Dimensionless'Floor (Config.IRUN * 32.0 - 1.0)))
                  else 0),
               Reserved_2   => 0,
               I_Hold_Delay =>
                 TMC_Types.Unsigned_4 (Dimensionless'Floor (Dimensionless (Config.IHOLDDELAY / (21.0 * ms)))),
               Reserved_3   => 0,
               I_Run_Delay  =>
                 TMC_Types.Unsigned_4 (Dimensionless'Floor (Dimensionless (Config.IRUNDELAY / (0.041 * ms)))),
               Reserved_4   => 0),
            TPOWERDOWN    =>
              (T_Power_Down =>
                 TMC_Types.Unsigned_8 (Dimensionless'Floor (Dimensionless (Config.TPOWERDOWN / (21.0 * ms)))),
               Reserved     => 0),
            TPWMTHRS      =>
              (T_PWM_Thrs =>
                 (if Config.StealthChop2.Kind = Enabled
                  then
                    TMC_Types.Unsigned_20
                      (Dimensionless'Floor
                         (Dimensionless'Min
                            (12_500_000.0
                             * hertz
                             * abs (Distance_Per_TSTEP_Microstep)
                             / (Config.StealthChop2.Parameters.TPWMTHRS + 1.0E-100 * mm / s),
                             2.0**20 - 1.0)))
                  else TMC_Types.Unsigned_20'Last),
               Reserved   => 0),
            TCOOLTHRS     => (T_Cool_Thrs => TMC_Types.Unsigned_20'Last, Reserved => 0),
            THIGH         =>
              (T_High   =>
                 TMC_Types.Unsigned_20
                   (Dimensionless'Floor
                      (Dimensionless'Min
                         (12_500_000.0
                          * hertz
                          * abs (Distance_Per_TSTEP_Microstep)
                          / (Config.THIGH + 1.0E-100 * mm / s),
                          2.0**20 - 1.0))),
               Reserved => 0),
            PWMCONF       =>
              (PWM_OFS            =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.PWM_OFS else 29),
               PWM_Grad           =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.PWM_GRAD else 0),
               PWM_Freq           =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.PWM_FREQ else Freq_1024),
               PWM_Auto_Scale     =>
                 (if Config.StealthChop2.Kind = Enabled
                  then TMC_Boolean (Config.StealthChop2.Parameters.PWM_AUTOSCALE)
                  else True),
               PWM_Auto_Grad      =>
                 (if Config.StealthChop2.Kind = Enabled
                  then TMC_Boolean (Config.StealthChop2.Parameters.PWM_AUTOGRAD)
                  else True),
               Freewheel          =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.FREEWHEEL else Normal),
               PWM_Meas_SD_Enable =>
                 (if Config.StealthChop2.Kind = Enabled
                  then TMC_Boolean (Config.StealthChop2.Parameters.PWM_MEAS_SD_ENABLE)
                  else False),
               PWM_Dis_Reg_Stst   =>
                 (if Config.StealthChop2.Kind = Enabled
                  then TMC_Boolean (Config.StealthChop2.Parameters.PWM_DIS_REG_STST)
                  else False),
               PWM_Reg            =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.PWM_REG else 4),
               PWM_Lim            =>
                 (if Config.StealthChop2.Kind = Enabled then Config.StealthChop2.Parameters.PWM_LIM else 12)),
            CHOPCONF      =>
              (TOFF                 => (if Motor_Enabled then Config.TOFF else Disable_Driver),
               HSTRT_TFD210         => 5,
               --  Set later if required.
               HEND_OFFSET          => 3,
               --  Set later if required.
               FD3                  => 0,
               --  Set later if required.
               DISFDCC              => False,
               --  Set later if required.
               Reserved_1           => 0,
               CHM                  => SpreadCycle_Mode,
               --  Set later if required.
               TBL                  => Config.TBL,
               Reserved_2           => 0,
               VHIGHFS              => TMC_Boolean (Config.VHIGHFS),
               VHIGHCHM             => TMC_Boolean (Config.VHIGHCHM),
               TPFD                 => Config.TPFD,
               Microstep_Resolution => Config.MRES,
               Interpolate          => False,
               Double_Edge          => TMC_Boolean (Motor_Hardware (Motor).Double_Edge_Stepping),
               Disable_S2G          => False,
               Disable_S2Vs         => False))
      do
         if Motor_Enabled then
            if Config.IRUN_During_Homing > Config.IRUN then
               Report_Config_Error
                 (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.IRUN_During_Homing,
                  "IRUN during homing must be less than or equal to IRUN.");
            end if;

            if Config.TOFF = Disable_Driver then
               Report_Config_Error
                 (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.TOFF,
                  "Setting TOFF to Disable_Driver will cause the motor to never be powered. If you do not want this "
                  & "motor to be used then use the motor disable toggle.");
            end if;
         end if;

         if not Motor_Enabled then
            --  Use default parameters.
            null;
         elsif Config.CHM.Kind = Constant_Off_Time then
            Result.CHOPCONF.CHM := Constant_Off_Time_Mode;
            Result.CHOPCONF.DISFDCC := TMC_Boolean (Config.CHM.Constant_Off_Time.DISFDCC);
            Result.CHOPCONF.HEND_OFFSET := TMC_Types.Unsigned_4 (Config.CHM.Constant_Off_Time.OFFSET + 3);
            Result.CHOPCONF.HSTRT_TFD210 := TMC_Types.Unsigned_3 (Config.CHM.Constant_Off_Time.TFD rem 8);
            Result.CHOPCONF.FD3 := TMC_Types.Unsigned_1 (Config.CHM.Constant_Off_Time.TFD / 8);
         elsif Config.CHM.Kind = SpreadCycle and then Config.CHM.SpreadCycle.Kind = Manual then
            Result.CHOPCONF.CHM := SpreadCycle_Mode;
            Result.CHOPCONF.HEND_OFFSET := TMC_Types.Unsigned_4 (Config.CHM.SpreadCycle.Manual.HEND + 3);
            Result.CHOPCONF.HSTRT_TFD210 := TMC_Types.Unsigned_3 (Config.CHM.SpreadCycle.Manual.HSTRT - 1);

            if Result.IHOLD_IRUN.I_Run = 31
              and then Config.CHM.SpreadCycle.Manual.HEND + Config.CHM.SpreadCycle.Manual.HSTRT > 14
            then
               --  The TMC2240 datasheet says that the maximum here is 15 rather than 14, but that looks
               --  to be an off-by-one error as the default sine wave peak is 248. 248 + 16/2 = 256 but
               --  the maximum is probably actually 255.
               Report_Config_Error
                 (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.CHM.SpreadCycle.Manual.Path,
                  "HSTRT + HEND must be less than 15 unless IRUN and IRUN During Homing are both reduced to 0.97 "
                  & "or below as otherwise the hysteresis start setting will be greater than the full scale current, "
                  & "leading to incorrect operation.");
               Hysteresis_Error_Reported := True;
            end if;
         elsif Config.CHM.Kind = SpreadCycle and then Config.CHM.SpreadCycle.Kind = Derived then
            Result.CHOPCONF.CHM := SpreadCycle_Mode;
            declare
               Sum_Too_High                : Boolean;
               Sum_Too_High_For_Full_Scale : Boolean;
               Excessive_Heating           : Boolean;
               Driver_Voltage_Too_Low      : Boolean;
            begin
               TMC_Types.TMC2240.Optimize_Spreadcycle
                 (Driver_Voltage              => Config.CHM.SpreadCycle.Derived.Input_Voltage,
                  TBL                         => Result.CHOPCONF.TBL,
                  Motor_Inductance            => Config.CHM.SpreadCycle.Derived.Phase_Inductance,
                  Motor_Resistance            => Config.CHM.SpreadCycle.Derived.Phase_Resistance,
                  Motor_Peak_Current          => Config.Run_Current,
                  TOFF                        => Result.CHOPCONF.TOFF,
                  IRUN                        => Result.IHOLD_IRUN.I_Run,
                  HSTRT                       => Result.CHOPCONF.HSTRT_TFD210,
                  HEND                        => Result.CHOPCONF.HEND_OFFSET,
                  Sum_Too_High                => Sum_Too_High,
                  Sum_Too_High_For_Full_Scale => Sum_Too_High_For_Full_Scale,
                  Excessive_Heating           => Excessive_Heating,
                  Driver_Voltage_Too_Low      => Driver_Voltage_Too_Low);

               if Sum_Too_High then
                  Report_Config_Error
                    (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.CHM.SpreadCycle.Derived.Path,
                     "Automatically computed hysteresis sum is too high. Check that motor parameters are "
                     & "correct. If parameters are correct then decrease TBL, decrease IRUN, or use manual "
                     & "tuning.");
                  Hysteresis_Error_Reported := True;
               elsif Sum_Too_High_For_Full_Scale and then Result.IHOLD_IRUN.I_Run = 31 then
                  Report_Config_Error
                    (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.CHM.SpreadCycle.Derived.Path,
                     "Automatically computed hysteresis sum is too high. Check that motor parameters are "
                     & "correct. If parameters are correct then decrease TBL, decrease IRUN, or use manual "
                     & "tuning. A very small reduction of IRUN and IRUN During Homing to 0.97 will allow the "
                     & "computed parameters to be used.");
                  Hysteresis_Error_Reported := True;
               end if;

               if Excessive_Heating then
                  Report_Config_Error
                    (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.CHM.SpreadCycle.Derived.Path,
                     "The stepper motor is likely to heat up excessively at the given driver voltage. "
                     & "Check that parameters are correct. If parameters are correct and you still want to "
                     & "use this motor then use manual tuning.");
               end if;

               if Driver_Voltage_Too_Low then
                  Report_Config_Error
                    (My_Config_Paths.Root.Motors (Motor).TMC2240_Parameters.CHM.SpreadCycle.Derived.Path,
                     "The stepper motor requires a higher driver voltage to reach full current. Check that "
                     & "parameters are correct. If parameters are correct and you still want to use this "
                     & "motor then use manual tuning.");
               end if;
            end;
         end if;

         --  The TMC2240 datasheet says that the maximum here is 15 rather than 14, but that looks to be an
         --  off-by-one error as the default sine wave peak is 248. 248 + 16/2 = 256 but the maximum is
         --  probably actually 255.
         if not Hysteresis_Error_Reported
           and then Result.CHOPCONF.CHM = TMC_Types.TMC2240.SpreadCycle_Mode
           and then
             (Dimensionless (Result.CHOPCONF.HEND_OFFSET) - 3.0 + Dimensionless (Result.CHOPCONF.HSTRT_TFD210) + 1.0
              > 14.0)
           and then (Result.IHOLD_IRUN.I_Run = 31)
         then
            raise Constraint_Error with "Invalid config should have been caught earlier.";
         end if;
      end return;
   end Generate_Default_Registers;

   procedure Check_Supply_Voltages (Config : User_Config; Motor_Enabled : Motor_Flags) is
      type Display_Volts is delta 0.01 digits 5;

      function Image (Value : Voltage) return String
      is (Ada.Strings.Fixed.Trim
            (Display_Volts'Image (Display_Volts'Round (Dimensionless (Value / volt))), Ada.Strings.Both));

      Mismatch_Count : Natural := 0;
      First_Mismatch : Ada.Strings.Unbounded.Unbounded_String;
      --  GNAT truncates exception messages to 200 characters, so only the first mismatch goes in the exception.
   begin
      for M in Motor_Name loop
         if Config.Motors (M).Fixed_Kind = TMC2240_UART_Kind
           and then Motor_Enabled (M)
           and then Config.Motors (M).TMC2240_Parameters.CHM.Kind = SpreadCycle
           and then Config.Motors (M).TMC2240_Parameters.CHM.SpreadCycle.Kind = Derived
         then
            declare
               Expected : constant Voltage :=
                 Config.Motors (M).TMC2240_Parameters.CHM.SpreadCycle.Derived.Input_Voltage;
               Measured : constant Voltage :=
                 Dimensionless (Read (ADC_VSUPPLY_AIN_Address, M).Content.ADC_VSUPPLY_AIN_Data.ADC_V_Supply) * volt;
            begin
               if abs (Measured - Expected) > 0.1 * Expected then
                  declare
                     Message : constant String :=
                       "Motor "
                       & M'Image
                       & " supply voltage is "
                       & Image (Measured)
                       & " V, but Input_Voltage is "
                       & Image (Expected)
                       & " V. Derived SpreadCycle settings require these to agree within 10%.";
                  begin
                     My_Logger.Log (+Message);
                     if Mismatch_Count = 0 then
                        First_Mismatch := Ada.Strings.Unbounded.To_Unbounded_String (Message);
                     end if;
                     Mismatch_Count := @ + 1;
                  end;
               end if;
            end;
         end if;
      end loop;

      if Mismatch_Count > 0 then
         raise Hardware_Config_Mismatch_Error
           with
             Ada.Strings.Unbounded.To_String (First_Mismatch)
             & (if Mismatch_Count > 1 then " Other motors also differ, see the log." else "");
      end if;
   end Check_Supply_Voltages;

   function MRES_To_Dimensionless (MRES : TMC_Types.TMC2240.Microstep_Resolution_Type) return Dimensionless is
   begin
      case MRES is
         when MS_256        =>
            return 256.0;

         when MS_128        =>
            return 128.0;

         when MS_64         =>
            return 64.0;

         when MS_32         =>
            return 32.0;

         when MS_16         =>
            return 16.0;

         when MS_8          =>
            return 8.0;

         when MS_4          =>
            return 4.0;

         when MS_2          =>
            return 2.0;

         when MS_Full_Steps =>
            return 1.0;
      end case;
   end MRES_To_Dimensionless;

   procedure Write_And_Validate (Message : TMC_Types.TMC2240.UART_Data_Message; Motor : Motor_Name) is
   begin
      if Motor_Hardware (Motor).Kind /= TMC2240_UART_Kind then
         --  This is always going to be a slow procedure so it is fine to have a check here in release builds.
         raise Constraint_Error;
      end if;

      declare
         Message_With_Address : constant TMC_Types.TMC2240.UART_Data_Message :=
           (Message
            with delta Content => (Message.Content with delta Node => Motor_Hardware (Motor).TMC2240_UART_Address));
         Message_With_CRC     : constant TMC_Types.TMC2240.UART_Data_Message :=
           (Message_With_Address
            with delta Content => (Message_With_Address.Content with delta CRC => Message_With_Address.Compute_CRC));
         Query                : TMC_Types.TMC2240.UART_Query_Message :=
           (Bytes_Mode => False,
            Content    =>
              (Node => Message_With_CRC.Content.Node, Register => Message_With_CRC.Content.Register, others => <>));
         Reply                : TMC_Types.TMC2240.UART_Data_Message;
         Receive_Failed       : Boolean;
      begin
         Motor_Hardware (Motor).TMC2240_UART_Write (Message_With_CRC.Bytes);

         Query.Content.CRC := TMC_Types.TMC2240.Compute_CRC (Query);
         Motor_Hardware (Motor).TMC2240_UART_Read (Query.Bytes, Receive_Failed, Reply.Bytes);
         if Receive_Failed then
            raise TMC_UART_Error with "No response from motor driver " & Motor'Image;
         elsif Reply.Content.CRC /= TMC_Types.TMC2240.Compute_CRC (Reply) then
            raise TMC_UART_Error with "Bad CRC from motor driver " & Motor'Image;
         elsif Reply.Content.Node /= 255 then
            raise TMC_UART_Error with "Bad node address from motor driver " & Motor'Image;
         elsif not Has_Register (Reply, Query.Content.Register) then
            raise TMC_UART_Error
              with "Register address read from TMC stepper does not match sent data for stepper " & Motor'Image;
         elsif Query.Content.Register /= TMC_Types.TMC2240.GSTAT_Address
           and then
             (Reply.Content with delta CRC => 0, Node => 0)
             /= (Message.Content with delta CRC => 0, Node => 0, Is_Write => TMC_Types.False)
         then
            raise TMC_UART_Error with "Data read from TMC stepper does not match sent data for stepper " & Motor'Image;
         end if;
      exception
         when TMC_UART_Error =>
            My_Logger.Log ("Data from TMC2240 Write_And_Validate after error:");
            My_Logger.Log (+("Sent: " & Message_With_CRC.Content'Image));
            My_Logger.Log (+("Received: " & Wire_Image (Reply.Bytes)));
            raise;
      end;
   end Write_And_Validate;

   function Read
     (Address : TMC_Types.TMC2240.UART_Register_Address; Motor : Motor_Name) return TMC_Types.TMC2240.UART_Data_Message
   is
   begin
      if Motor_Hardware (Motor).Kind /= TMC2240_UART_Kind then
         --  This is always going to be a slow procedure so it is fine to have a check here in release builds.
         raise Constraint_Error;
      end if;

      declare
         Query          : TMC_Types.TMC2240.UART_Query_Message :=
           (Bytes_Mode => False,
            Content    => (Node => Motor_Hardware (Motor).TMC2240_UART_Address, Register => Address, others => <>));
         Reply          : TMC_Types.TMC2240.UART_Data_Message;
         Receive_Failed : Boolean;
      begin
         Query.Content.CRC := TMC_Types.TMC2240.Compute_CRC (Query);

         Motor_Hardware (Motor).TMC2240_UART_Read (Query.Bytes, Receive_Failed, Reply.Bytes);

         if Receive_Failed then
            raise TMC_UART_Error with "No response from motor driver " & Motor'Image;
         elsif Reply.Content.CRC /= TMC_Types.TMC2240.Compute_CRC (Reply) then
            raise TMC_UART_Error with "Bad CRC from motor driver " & Motor'Image;
         elsif Reply.Content.Node /= 255 then
            raise TMC_UART_Error with "Bad node address from motor driver " & Motor'Image;
         elsif not Has_Register (Reply, Address) then
            raise TMC_UART_Error
              with "Register address read from TMC stepper does not match sent data for stepper " & Motor'Image;
         end if;

         return Reply;
      end;
   end Read;

   function Wire_Image (Bytes : TMC_Types.TMC2240.UART_Data_Byte_Array) return String is
      Hex    : constant String := "0123456789ABCDEF";
      Result : String (1 .. 3 * Bytes'Length - 1) := [others => ' '];
      Next   : Positive := Result'First;
   begin
      for I in reverse Bytes'Range loop
         Result (Next) := Hex (Hex'First + Natural (Bytes (I) / 16));
         Result (Next + 1) := Hex (Hex'First + Natural (Bytes (I) mod 16));
         Next := Next + 3;
      end loop;
      return Result;
   end Wire_Image;

   procedure Report_UART_Failure (Occurrence : Ada.Exceptions.Exception_Occurrence) is
   begin
      Report_Recoverable_Error (Occurrence);
      raise Hardware_Communication_Error with Ada.Exceptions.Exception_Message (Occurrence);
   end Report_UART_Failure;

   function StallGuard_Capture_Query
     (Parameters : Homing_Driver_Parameters) return TMC_Types.TMC2240.UART_Query_Message
   is
      Register : constant TMC_Types.TMC2240.UART_Register_Address :=
        (if Parameters.Kind = StallGuard4_Homing_Detector then SG4_RESULT_Address else DRV_STATUS_Address);
   begin
      return
         Query : TMC_Types.TMC2240.UART_Query_Message :=
           (Bytes_Mode => False,
            Content    =>
              (Node => Motor_Hardware (Parameters.Motor).TMC2240_UART_Address, Register => Register, others => <>))
      do
         Query.Content.CRC := TMC_Types.TMC2240.Compute_CRC (Query);
      end return;
   end StallGuard_Capture_Query;

   function Registers_For_Homing
     (Normal : Homing_Registers; Parameters : Homing_Driver_Parameters; IRUN_During_Homing : Dimensionless)
      return Homing_Registers is
   begin
      return Result : Homing_Registers := Normal do
         Result.GCONF.Diag0_Stall := True;
         Result.IHOLD_IRUN.I_Run :=
           TMC_Types.Unsigned_5 (Dimensionless'Max (0.0, Dimensionless'Floor (IRUN_During_Homing * 32.0 - 1.0)));

         --  Stall detection is off below the TCOOLTHRS velocity and in the high-velocity mode above the THIGH
         --  velocity, so remove both limits.
         Result.TCOOLTHRS.T_Cool_Thrs := TMC_Types.Unsigned_20'Last;
         Result.THIGH.T_High := 0;

         case Parameters.Kind is
            when No_Homing_Detector          =>
               null;

            when StallGuard2_Homing_Detector =>
               --  StallGuard2 only works in SpreadCycle, which Configure_Homing requires CHM to select, so leave
               --  StealthChop2.
               Result.GCONF.En_PWM_Mode := False;
               Result.COOLCONF.SGT := TMC_Types.Unsigned_7 (Parameters.SG2_Threshold mod 128);
               Result.COOLCONF.SFILT := TMC_Boolean (Parameters.Enable_Filter);

            when StallGuard4_Homing_Detector =>
               --  StallGuard4 only works in StealthChop2. The driver leaves StealthChop2 above the TPWMTHRS velocity,
               --  so remove that limit too.
               Result.GCONF.En_PWM_Mode := True;
               Result.TPWMTHRS.T_PWM_Thrs := 0;
               Result.SG4_THRS.SG4_Thrs := TMC_Types.Unsigned_8 (Parameters.SG4_Threshold);
               Result.SG4_THRS.SG4_Filt_En := TMC_Boolean (Parameters.Enable_Filter);
         end case;
      end return;
   end Registers_For_Homing;

   procedure Write_Homing_Registers (Registers : Homing_Registers; Motor : Motor_Name) is
   begin
      Write_And_Validate
        ((Bytes_Mode => False, Content => (Register => GCONF_Address, GCONF_Data => Registers.GCONF, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    => (Register => IHOLD_IRUN_Address, IHOLD_IRUN_Data => Registers.IHOLD_IRUN, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    => (Register => TPWMTHRS_Address, TPWMTHRS_Data => Registers.TPWMTHRS, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    => (Register => TCOOLTHRS_Address, TCOOLTHRS_Data => Registers.TCOOLTHRS, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False, Content => (Register => THIGH_Address, THIGH_Data => Registers.THIGH, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    => (Register => COOLCONF_Address, COOLCONF_Data => Registers.COOLCONF, others => <>)),
         Motor);
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    => (Register => SG4_THRS_Address, SG4_THRS_Data => Registers.SG4_THRS, others => <>)),
         Motor);
   end Write_Homing_Registers;

   overriding
   procedure Enable_Motor (This : in out UART_Motor_Handler) is
   begin
      This.Manager.Get.Enable;
   end Enable_Motor;

   procedure Disable_Hardware (Motor : Motor_Name; Configured : TMC_Types.TMC2240.CHOPCONF) is
   begin
      Write_And_Validate
        ((Bytes_Mode => False,
          Content    =>
            (Register      => CHOPCONF_Address,
             CHOPCONF_Data => (Configured with delta TOFF => Disable_Driver),
             others        => <>)),
         Motor);
   end Disable_Hardware;

   overriding
   procedure Disable_Motor (This : in out UART_Motor_Handler) is
   begin
      This.Manager.Get.Disable;
   end Disable_Motor;

   task body UART_Motor_Manager is
      use type Ada.Real_Time.Time;

      My_Regs           : TMC2240_Registers;
      My_Motor          : Motor_Name;
      Status_Ref        : Status_Manager.Status_Emitter;
      Stop_Requested    : Boolean := False;
      Polling_Started   : Boolean := False;
      Hardware_Failed   : Boolean := False;
      Next_Poll_Time    : Ada.Real_Time.Time := Ada.Real_Time.Time_Last;
      Disable_Requested : Boolean := False;
      Cleanup_Motor     : Motor_Name := Motor_Name'First;
      Cleanup_CHOPCONF  : TMC_Types.TMC2240.CHOPCONF;
      --  The driver that Stop_And_Disable asked to disable, and its configured CHOPCONF.
      Disable_Confirmed : Boolean := False;

      procedure Check_Connection;

      procedure Check_Connection is
      begin
         if Hardware_Failed then
            raise Hardware_Communication_Error with "Motor-driver connection is unavailable.";
         end if;
      end Check_Connection;
   begin
      begin
         select
            accept Setup
              (Regs : TMC2240_Registers; Motor : Motor_Name; Status_Emitter : Status_Manager.Status_Emitter)
            do
               My_Regs := Regs;
               My_Motor := Motor;
               Status_Ref := Status_Emitter;

               if Motor_Hardware (Motor).Kind /= TMC2240_UART_Kind then
                  --  This is always going to be a slow procedure so it is fine to have a check here in release builds.
                  raise Constraint_Error;
               end if;

               --  A failed write leaves the driver's configuration unknown, so the run must end. An exception from an
               --  accept body reaches this task as well as the caller, and a TMC_UART_Error would terminate the
               --  manager and be fatal in the caller, so Report_UART_Failure replaces it. Enable and Disable do the
               --  same.
               begin
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => GCONF_Address, GCONF_Data => Regs.GCONF, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => DRV_CONF_Address, DRV_CONF_Data => Regs.DRV_CONF, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    =>
                        (Register => GLOBAL_SCALER_Address, GLOBAL_SCALER_Data => Regs.GLOBAL_SCALER, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    =>
                        (Register => IHOLD_IRUN_Address, IHOLD_IRUN_Data => Regs.IHOLD_IRUN, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    =>
                        (Register => TPOWERDOWN_Address, TPOWERDOWN_Data => Regs.TPOWERDOWN, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => TPWMTHRS_Address, TPWMTHRS_Data => Regs.TPWMTHRS, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => TCOOLTHRS_Address, TCOOLTHRS_Data => Regs.TCOOLTHRS, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => THIGH_Address, THIGH_Data => Regs.THIGH, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => PWMCONF_Address, PWMCONF_Data => Regs.PWMCONF, others => <>)),
                     Motor);
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => CHOPCONF_Address, CHOPCONF_Data => Regs.CHOPCONF, others => <>)),
                     Motor);
               exception
                  when E : TMC_UART_Error =>
                     Report_UART_Failure (E);
               end;
            end Setup;
         or
            accept Stop;
            Stop_Requested := True;
         or
            accept Stop_And_Disable (Motor : Motor_Name; Configured : TMC_Types.TMC2240.CHOPCONF) do
               Cleanup_Motor := Motor;
               Cleanup_CHOPCONF := Configured;
            end Stop_And_Disable;
            Stop_Requested := True;
            Disable_Requested := True;
         end select;
      exception
         when Hardware_Communication_Error =>
            --  As below, the failure has been reported and the caller has seen it too.
            Hardware_Failed := True;
      end;

      while not Stop_Requested loop
         begin
            select
               accept Start_Polling do
                  Check_Connection;
                  Polling_Started := True;
                  Next_Poll_Time := Ada.Real_Time.Clock;
               end Start_Polling;
            or
               accept Enable do
                  Check_Connection;
                  if My_Regs.CHOPCONF.TOFF = Disable_Driver then
                     raise Constraint_Error with "Tried to enable motor which is disabled in config.";
                  end if;

                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    => (Register => CHOPCONF_Address, CHOPCONF_Data => My_Regs.CHOPCONF, others => <>)),
                     My_Motor);
               exception
                  when E : TMC_UART_Error =>
                     Report_UART_Failure (E);
               end Enable;
            or
               accept Disable do
                  Check_Connection;
                  Write_And_Validate
                    ((Bytes_Mode => False,
                      Content    =>
                        (Register      => CHOPCONF_Address,
                         CHOPCONF_Data => (My_Regs.CHOPCONF with delta TOFF => Disable_Driver),
                         others        => <>)),
                     My_Motor);
               exception
                  when E : TMC_UART_Error =>
                     Report_UART_Failure (E);
               end Disable;
            or
               accept Stop;
               Stop_Requested := True;
            or
               accept Stop_And_Disable (Motor : Motor_Name; Configured : TMC_Types.TMC2240.CHOPCONF) do
                  Cleanup_Motor := Motor;
                  Cleanup_CHOPCONF := Configured;
               end Stop_And_Disable;
               Stop_Requested := True;
               Disable_Requested := True;
            or
               when Polling_Started and not Hardware_Failed =>
                  delay until Next_Poll_Time;

                  declare
                     GSTAT_Reply : TMC_Types.TMC2240.UART_Data_Message;
                  begin
                     GSTAT_Reply := Read (TMC_Types.TMC2240.GSTAT_Address, My_Motor);
                     Status_Ref.Set_Value
                       ("Driver error", +My_Motor'Image, Boolean (GSTAT_Reply.Content.GSTAT_Data.Drv_Err));
                     Status_Ref.Set_Value
                       ("Undervoltage charge pump", +My_Motor'Image, Boolean (GSTAT_Reply.Content.GSTAT_Data.UV_CP));
                     Status_Ref.Set_Value
                       ("VM undervoltage", +My_Motor'Image, Boolean (GSTAT_Reply.Content.GSTAT_Data.VM_UVLO));
                  exception
                     when TMC_UART_Error =>
                        null;
                  end;

                  declare
                     ADC_VSUPPLY_AIN_Reply : TMC_Types.TMC2240.UART_Data_Message;
                  begin
                     ADC_VSUPPLY_AIN_Reply := Read (TMC_Types.TMC2240.ADC_VSUPPLY_AIN_Address, My_Motor);
                     Status_Ref.Set_Value
                       ("Supply voltage",
                        +My_Motor'Image,
                        Dimensionless (ADC_VSUPPLY_AIN_Reply.Content.ADC_VSUPPLY_AIN_Data.ADC_V_Supply));
                  exception
                     when TMC_UART_Error =>
                        null;
                  end;

                  declare
                     ADC_TEMP_Reply : TMC_Types.TMC2240.UART_Data_Message;
                  begin
                     ADC_TEMP_Reply := Read (TMC_Types.TMC2240.ADC_TEMP_Address, My_Motor);
                     Status_Ref.Set_Value
                       ("Temperature",
                        +My_Motor'Image,
                        Dimensionless (ADC_TEMP_Reply.Content.ADC_TEMP_Data.ADC_Temp) - 2038.0 * (10.0 / 77.0));
                  exception
                     when TMC_UART_Error =>
                        null;
                  end;

                  declare
                     DRV_STATUS_Reply : TMC_Types.TMC2240.UART_Data_Message;
                  begin
                     DRV_STATUS_Reply := Read (TMC_Types.TMC2240.DRV_STATUS_Address, My_Motor);
                     Status_Ref.Set_Value
                       ("StallGuard value",
                        +My_Motor'Image,
                        Long_Long_Integer (DRV_STATUS_Reply.Content.DRV_STATUS_Data.SG_Result));
                     Status_Ref.Set_Value
                       ("Short to VS phase A",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.S2VSA));
                     Status_Ref.Set_Value
                       ("Short to VS phase B",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.S2VSB));
                     Status_Ref.Set_Value
                       ("StealthChop active",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.Stealth));
                     Status_Ref.Set_Value
                       ("Full step active",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.FSActive));
                     Status_Ref.Set_Value
                       ("Stall detected",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.StallGuard));
                     Status_Ref.Set_Value
                       ("Overtemperature", +My_Motor'Image, Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.OT));
                     Status_Ref.Set_Value
                       ("Overtemperature pre-warning",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.OTPW));
                     Status_Ref.Set_Value
                       ("Short to GND phase A",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.S2GA));
                     Status_Ref.Set_Value
                       ("Short to GND phase B",
                        +My_Motor'Image,
                        Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.S2GB));
                     Status_Ref.Set_Value
                       ("Open load phase A", +My_Motor'Image, Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.OLA));
                     Status_Ref.Set_Value
                       ("Open load phase B", +My_Motor'Image, Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.OLB));
                     Status_Ref.Set_Value
                       ("Motor standstill", +My_Motor'Image, Boolean (DRV_STATUS_Reply.Content.DRV_STATUS_Data.STST));
                  exception
                     when TMC_UART_Error =>
                        null;
                  end;
                  --  Schedule from completion: a busy shared bus must not cause endless catch-up polling.
                  Next_Poll_Time := Ada.Real_Time.Clock + Ada.Real_Time.Milliseconds (500);
            end select;
         exception
            when Hardware_Communication_Error =>
               --  The adapter or Report_UART_Failure has reported the failure. Reject further operations but still
               --  accept Stop during cleanup, without promoting a recoverable connection failure to an unhandled task
               --  exception.
               Hardware_Failed := True;
         end;
      end loop;

      if Disable_Requested then
         --  Try even after a connection failure, which may have been temporary.
         begin
            Disable_Hardware (Cleanup_Motor, Cleanup_CHOPCONF);
            Disable_Confirmed := True;
         exception
            when TMC_UART_Error | Hardware_Communication_Error =>
               null;
         end;

         select
            accept Finish (Confirmed : out Boolean) do
               Confirmed := Disable_Confirmed;
            end Finish;
         or
            --  Finalize gave up waiting for the disable.
            terminate;
         end select;
      end if;
   end UART_Motor_Manager;

   function Create_UART_Manager return UART_Motor_Manager is
   begin
      return Result : UART_Motor_Manager;
   end Create_UART_Manager;

   protected body Module_Instance is
      procedure Initialize
        (Config_In                         : User_Config;
         Motor_Drivers_Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Report_Config_Error               :
           access procedure (Path : Prunt.Config.Config_Path; Message : Virtual_String);
         Status_Emitter_In                 : Status_Manager.Status_Emitter)
      is
         Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class renames
           Motor_Drivers_Module.Module_Instance_Interface'Class (Motor_Drivers_Module_Instance_Ref.Get.Element.all);
      begin
         Config := Config_In;
         Status_Emitter := Status_Emitter_In;
         Motor_Drivers_Ref := Motor_Drivers_Module_Instance_Ref;

         for M in Motor_Name loop
            case Config.Motors (M).Fixed_Kind is
               when TMC2240_UART_Kind =>
                  Managers (M).Kind := TMC2240_UART_Kind;
                  Managers (M).Motor := M;
                  Managers (M).UART.Set (Create_UART_Manager'Access);

                  Motor_Drivers_Module_Instance.Provide_Motor_Configuration
                    (M,
                     (Microsteps => MRES_To_Dimensionless (Config.Motors (M).TMC2240_Parameters.MRES)),
                     UART_Motor_Handler'(Motor_Drivers_Module.Motor_Handler with Manager => Managers (M).UART));
                  --  We have to provide the motor config before creating the default registers as we need to get back
                  --  distance per unit.

                  Motor_Enabled (M) := Motor_Drivers_Module_Instance.Motor_Is_Enabled_In_Config (M);
                  Registers (M) :=
                    Generate_Default_Registers
                      (Config.Motors (M).TMC2240_Parameters,
                       Motor_Enabled (M),
                       Report_Config_Error,
                       M,
                       Motor_Drivers_Module_Instance.Distance_Per_Unit (M));
                  Managers (M).CHOPCONF := Registers (M).CHOPCONF;

               when others            =>
                  null;
            end case;
         end loop;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Self_Ref := Self_Ref_In;
         for Manager of Managers loop
            Manager.Started := True;
         end loop;

         --  Check every driver before writing any registers, so chopper settings derived for the wrong voltage never
         --  drive a motor. The manager tasks are still waiting for Setup, so nothing else is using the UART. A driver
         --  that does not answer, for example because its supply is off, must not make the error fatal.
         begin
            Check_Supply_Voltages (Config, Motor_Enabled);
         exception
            when E : TMC_UART_Error =>
               Report_UART_Failure (E);
         end;

         for M in Motor_Name loop
            case Managers (M).Kind is
               when TMC2240_UART_Kind =>
                  Managers (M).UART.Get.Setup (Registers (M), M, Status_Emitter);
                  --  Setup has set TOFF for whether the motor is enabled, so the first move need not turn it on.
                  Motor_Drivers_Module.Module_Instance_Interface'Class (Motor_Drivers_Ref.Get.Element.all)
                    .Record_Motor_Power (M, On => Motor_Enabled (M));

               when others            =>
                  null;
            end case;
         end loop;

         --  Finish all register writes before any driver competes for the bus with background status reads.
         for M in Motor_Name loop
            if Managers (M).Kind = TMC2240_UART_Kind then
               Managers (M).UART.Get.Start_Polling;
            end if;
         end loop;
      end Start;

      procedure Configure_Homing (Parameters : Homing_Driver_Parameters) is
         Motor : Motor_Name;
      begin
         if Parameters.Kind = No_Homing_Detector then
            return;
         end if;

         Motor := Parameters.Motor;
         if Motor_Hardware (Motor).Kind /= TMC2240_UART_Kind then
            raise Constraint_Error with "StallGuard homing requires a TMC2240 motor.";
         end if;

         if Parameters.Kind = StallGuard4_Homing_Detector and then not StealthChop2_Is_Enabled_In_Config (Motor) then
            raise Constraint_Error with "StallGuard4 homing requires StealthChop2 to be enabled for the motor.";
         end if;

         if Parameters.Kind = StallGuard2_Homing_Detector and then not SpreadCycle_Is_Selected_In_Config (Motor) then
            raise Constraint_Error with "StallGuard2 homing requires the SpreadCycle chopper for the motor.";
         end if;

         if not Saved_Homing (Motor).Valid then
            Saved_Homing (Motor) :=
              (Valid     => True,
               Registers =>
                 (GCONF      => Read (GCONF_Address, Motor).Content.GCONF_Data,
                  IHOLD_IRUN => Read (IHOLD_IRUN_Address, Motor).Content.IHOLD_IRUN_Data,
                  TPWMTHRS   => Read (TPWMTHRS_Address, Motor).Content.TPWMTHRS_Data,
                  TCOOLTHRS  => Read (TCOOLTHRS_Address, Motor).Content.TCOOLTHRS_Data,
                  THIGH      => Read (THIGH_Address, Motor).Content.THIGH_Data,
                  COOLCONF   => Read (COOLCONF_Address, Motor).Content.COOLCONF_Data,
                  SG4_THRS   => Read (SG4_THRS_Address, Motor).Content.SG4_THRS_Data));
         end if;

         Write_Homing_Registers
           (Registers_For_Homing
              (Normal             => Saved_Homing (Motor).Registers,
               Parameters         => Parameters,
               IRUN_During_Homing => Config.Motors (Motor).TMC2240_Parameters.IRUN_During_Homing),
            Motor);
      exception
         when E : TMC_UART_Error =>
            --  Saved_Homing only becomes valid once every read has succeeded, so a later restore writes back only
            --  registers that were actually read.
            Report_UART_Failure (E);
      end Configure_Homing;

      procedure Restore_After_Homing (Parameters : Homing_Driver_Parameters) is
      begin
         if Parameters.Kind = No_Homing_Detector then
            return;
         end if;

         Restore_Motor_After_Homing (Parameters.Motor);
      exception
         when E : TMC_UART_Error =>
            Report_UART_Failure (E);
      end Restore_After_Homing;

      function StealthChop2_Is_Enabled_In_Config (Motor : Motor_Name) return Boolean is
      begin
         return
           Config.Motors (Motor).Fixed_Kind = TMC2240_UART_Kind
           and then Config.Motors (Motor).TMC2240_Parameters.StealthChop2.Kind = Enabled;
      end StealthChop2_Is_Enabled_In_Config;

      function SpreadCycle_Is_Selected_In_Config (Motor : Motor_Name) return Boolean is
      begin
         return
           Config.Motors (Motor).Fixed_Kind = TMC2240_UART_Kind
           and then Config.Motors (Motor).TMC2240_Parameters.CHM.Kind = SpreadCycle;
      end SpreadCycle_Is_Selected_In_Config;

      procedure Restore_Motor_After_Homing (Motor : Motor_Name) is
      begin
         if not Saved_Homing (Motor).Valid then
            return;
         end if;

         Write_Homing_Registers (Saved_Homing (Motor).Registers, Motor);
         Saved_Homing (Motor) := (Valid => False);
      end Restore_Motor_After_Homing;

      procedure Begin_StallGuard_Capture (Parameters : Homing_Driver_Parameters) is
      begin
         if Parameters.Kind = No_Homing_Detector or else not StallGuard_Capture_Is_Supported (Parameters.Motor) then
            raise Constraint_Error with "The motor's board cannot capture its StallGuard result.";
         elsif (for some M in Motor_Name => Capturing (M)) then
            raise Constraint_Error with "A StallGuard capture is already running.";
         end if;

         Configure_Homing (Parameters);
         --  A start that raises leaves no capture running and the bus free, as TMC2240_Start_Capture requires, so only
         --  a start that returned needs a stop, and the register restore or driver disable after the error does not
         --  wait for one.
         Motor_Hardware (Parameters.Motor).TMC2240_Start_Capture
           (StallGuard_Capture_Query (Parameters).Bytes,
            StallGuard_Capture_Steps_Per_Read (Parameters));
         Capturing (Parameters.Motor) := True;
      end Begin_StallGuard_Capture;

      function StallGuard_Capture_Steps_Per_Read (Parameters : Homing_Driver_Parameters) return Positive is
      begin
         if Config.Motors (Parameters.Motor).Fixed_Kind /= TMC2240_UART_Kind then
            return 1;
         end if;
         return Steps_Per_StallGuard_Result (Parameters, Config.Motors (Parameters.Motor).TMC2240_Parameters.MRES);
      end StallGuard_Capture_Steps_Per_Read;

      procedure End_StallGuard_Capture (Motor : Motor_Name; Result : out TMC2240_Capture) is
      begin
         if not Capturing (Motor) then
            raise Constraint_Error with "No StallGuard capture of " & Motor'Image & " is running.";
         end if;

         --  The capture ends whatever the board replies, as TMC2240_Stop_Capture requires.
         Capturing (Motor) := False;
         Motor_Hardware (Motor).TMC2240_Stop_Capture (Result);
      end End_StallGuard_Capture;

      procedure Stop_Captures is
      begin
         for Motor in Motor_Name loop
            if Capturing (Motor) then
               Capturing (Motor) := False;
               declare
                  Discarded : TMC2240_Capture;
               begin
                  Motor_Hardware (Motor).TMC2240_Stop_Capture (Discarded);
               exception
                  when Hardware_Communication_Error =>
                     null;
               end;
            end if;
         end loop;
      end Stop_Captures;

      procedure Finalize is
      begin
         --  A run that ends without a cancellation, for example because of an error or a reload, can leave a capture
         --  running.
         Stop_Captures;
      end Finalize;

      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position)
      is
         pragma Unreferenced (Executed_Corner_ID, Cancellation_Barrier_ID, Current_Position);
      begin
         --  A capture holds every other UART access on its bus, including the writes that restore the drivers.
         Stop_Captures;

         for Motor in Motor_Name loop
            Restore_Motor_After_Homing (Motor);
         end loop;
      exception
         when E : TMC_UART_Error =>
            --  Releasing the module after the run ends disables every driver, including any left in homing mode.
            Report_UART_Failure (E);
      end Handle_Cancel;

   end Module_Instance;

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      X       : Gcode_Optional_No_Value;
      Y       : Gcode_Optional_No_Value;
      Z       : Gcode_Optional_No_Value;
      E       : Gcode_Optional_No_Value;
      V       : Gcode_Optional_No_Value;
      S       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (I, X, Y, Z, E, V, S, P);
      Planner.Flush (Gcode_Message_Event'(Message => "M122 TMC debug reporting is not implemented yet."));
   end Report_TMC_Debug;

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      N       : Gcode_Arguments.Argument_Integer;
      V       : Gcode_Optional_No_Value;
      S       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (I, N, V, S, P);
      Planner.Flush (Gcode_Message_Event'(Message => "M122 TMC debug reporting by index is not implemented yet."));
   end Report_TMC_Debug;

   procedure Report_TMC_Debug
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_No_Value;
      N       : Virtual_String;
      V       : Gcode_Optional_No_Value;
      S       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (I, N, V, S, P);
      Planner.Flush (Gcode_Message_Event'(Message => "M122 TMC debug reporting by name is not implemented yet."));
   end Report_TMC_Debug;

   procedure Set_TMC_Stepping_Mode
     (Planner : Planner_Interface'Class;
      S       : Gcode_Optional_Integer;
      X       : Gcode_Optional_No_Value;
      Y       : Gcode_Optional_No_Value;
      Z       : Gcode_Optional_No_Value;
      E       : Gcode_Optional_No_Value;
      I       : Gcode_Optional_Integer;
      T       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (Planner, S, X, Y, Z, E, I, T);
      raise Constraint_Error with "M569 is not implemented yet.";
   end Set_TMC_Stepping_Mode;

   procedure Set_TMC_Stepping_Mode
     (Planner : Planner_Interface'Class; S : Gcode_Optional_Integer; N : Gcode_Arguments.Argument_Integer) is
   begin
      pragma Unreferenced (Planner, S, N);
      raise Constraint_Error with "M569 by index is not implemented yet.";
   end Set_TMC_Stepping_Mode;

   procedure Set_TMC_Stepping_Mode (Planner : Planner_Interface'Class; S : Gcode_Optional_Integer; N : Virtual_String)
   is
   begin
      pragma Unreferenced (Planner, S, N);
      raise Constraint_Error with "M569 by name is not implemented yet.";
   end Set_TMC_Stepping_Mode;

   procedure Set_TMC_Current
     (Planner : Planner_Interface'Class;
      E       : Gcode_Optional_Integer;
      I       : Gcode_Optional_Integer;
      T       : Gcode_Optional_Integer;
      X       : Gcode_Optional_Integer;
      Y       : Gcode_Optional_Integer;
      Z       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (Planner, E, I, T, X, Y, Z);
      raise Constraint_Error with "M906 is not implemented yet.";
   end Set_TMC_Current;

   procedure Report_TMC_OT_Prewarn (Planner : Planner_Interface'Class) is
   begin
      Planner.Flush (Gcode_Message_Event'(Message => "M911 TMC OT prewarn reporting is not implemented yet."));
   end Report_TMC_OT_Prewarn;

   procedure Clear_TMC_OT_Prewarn
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      X       : Gcode_Optional_No_Value;
      Y       : Gcode_Optional_No_Value;
      Z       : Gcode_Optional_No_Value;
      E       : Gcode_Optional_No_Value) is
   begin
      pragma Unreferenced (Planner, I, X, Y, Z, E);
      raise Constraint_Error with "M912 is not implemented yet.";
   end Clear_TMC_OT_Prewarn;

   procedure Clear_TMC_OT_Prewarn
     (Planner : Planner_Interface'Class; I : Gcode_Optional_Integer; N : Gcode_Arguments.Argument_Integer) is
   begin
      pragma Unreferenced (Planner, I, N);
      raise Constraint_Error with "M912 by index is not implemented yet.";
   end Clear_TMC_OT_Prewarn;

   procedure Clear_TMC_OT_Prewarn (Planner : Planner_Interface'Class; I : Gcode_Optional_Integer; N : Virtual_String)
   is
   begin
      pragma Unreferenced (Planner, I, N);
      raise Constraint_Error with "M912 by name is not implemented yet.";
   end Clear_TMC_OT_Prewarn;

   procedure Set_Hybrid_Threshold
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      T       : Gcode_Optional_Integer;
      X       : Gcode_Optional_Integer;
      Y       : Gcode_Optional_Integer;
      Z       : Gcode_Optional_Integer;
      A       : Gcode_Optional_Integer;
      B       : Gcode_Optional_Integer;
      C       : Gcode_Optional_Integer;
      U       : Gcode_Optional_Integer;
      V       : Gcode_Optional_Integer;
      W       : Gcode_Optional_Integer;
      E       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (Planner, I, T, X, Y, Z, A, B, C, U, V, W, E);
      raise Constraint_Error with "M913 is not implemented yet.";
   end Set_Hybrid_Threshold;

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Float;
      S       : Gcode_Optional_Integer;
      I       : Gcode_Optional_Integer;
      T       : Gcode_Optional_Integer;
      X       : Gcode_Optional_No_Value;
      Y       : Gcode_Optional_No_Value;
      Z       : Gcode_Optional_No_Value;
      A       : Gcode_Optional_No_Value;
      B       : Gcode_Optional_No_Value;
      C       : Gcode_Optional_No_Value;
      U       : Gcode_Optional_No_Value;
      V       : Gcode_Optional_No_Value;
      W       : Gcode_Optional_No_Value) is
   begin
      pragma Unreferenced (Planner, O, P, S, I, T, X, Y, Z, A, B, C, U, V, W);
      raise Constraint_Error with "M919 is not implemented yet.";
   end Set_TMC_Chopper_Timing;

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Float;
      S       : Gcode_Optional_Integer;
      N       : Gcode_Arguments.Argument_Integer) is
   begin
      pragma Unreferenced (Planner, O, P, S, N);
      raise Constraint_Error with "M919 by index is not implemented yet.";
   end Set_TMC_Chopper_Timing;

   procedure Set_TMC_Chopper_Timing
     (Planner : Planner_Interface'Class;
      O       : Gcode_Optional_Integer;
      P       : Gcode_Optional_Float;
      S       : Gcode_Optional_Integer;
      N       : Virtual_String) is
   begin
      pragma Unreferenced (Planner, O, P, S, N);
      raise Constraint_Error with "M919 by name is not implemented yet.";
   end Set_TMC_Chopper_Timing;

   procedure Set_TMC_Homing_Current
     (Planner : Planner_Interface'Class;
      I       : Gcode_Optional_Integer;
      X       : Gcode_Optional_Integer;
      Y       : Gcode_Optional_Integer;
      Z       : Gcode_Optional_Integer;
      A       : Gcode_Optional_Integer;
      B       : Gcode_Optional_Integer;
      C       : Gcode_Optional_Integer;
      U       : Gcode_Optional_Integer;
      V       : Gcode_Optional_Integer;
      W       : Gcode_Optional_Integer) is
   begin
      pragma Unreferenced (Planner, I, X, Y, Z, A, B, C, U, V, W);
      raise Constraint_Error with "M920 is not implemented yet.";
   end Set_TMC_Homing_Current;
end Prunt.Default_Modules.TMC2240_Drivers;
