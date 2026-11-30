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

with Ada.Exceptions;
with Ada.Numerics;
with Prunt.Thermistors;

with Prunt.Default_Modules.Heaters.Config_Conversions;
with Prunt.Default_Modules.Heaters.Config_Paths;
with Prunt.Default_Modules.Heaters.Status_Keys;
with Prunt.Generic_Lock;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Heaters is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;
   package My_Config_Conversions is new Config_Conversions;
   package My_Status_Keys is new Status_Keys;

   use type Tuning.PID_Tuning_Rule;
   use type Gcode_Arguments.Argument_Integer;

   use type Ada.Real_Time.Time;
   use type Ada.Real_Time.Time_Span;

   type Heater_Flags is array (Heater_Name) of Boolean
   with Atomic_Components;

   Queued_Write_In_Progress : Heater_Flags := [others => False];
   --  Set while the step generator sets a queued target, or a heater wait's, on the hardware and the status and
   --  records it. Only the step generator's task writes these, so Set_Live_Heater_Target can wait for one to finish
   --  without the step generator ever waiting.

   package Live_Target_Lock is new Prunt.Generic_Lock;
   --  Held by Set_Live_Heater_Target, so that live requests set targets one at a time.

   procedure Write_Queued_Target
     (Current_Targets : Atomic_Heater_Target_Pointers.Ref;
      Heater          : Heater_Name;
      Target          : Temperature;
      Target_Status   : Status_Manager.Lock_Free_Dimensionless_Setter);
   --  Set Target on the hardware and the status and record it as the current target, for the step generator. This
   --  does not wait, as it can run while the machine is moving.

   procedure Write_Queued_Target
     (Current_Targets : Atomic_Heater_Target_Pointers.Ref;
      Heater          : Heater_Name;
      Target          : Temperature;
      Target_Status   : Status_Manager.Lock_Free_Dimensionless_Setter) is
   begin
      Queued_Write_In_Progress (Heater) := True;
      Heater_Hardware (Heater).Set_Temperature (Heater, Target);
      Target_Status.Set_Value (Target / celsius);
      --  Not through the module's lock, which G-code handlers hold while they call into the thermistors module.
      Set_Current_Target (Current_Targets, Heater, Target);
      Queued_Write_In_Progress (Heater) := False;
   exception
      when others =>
         Queued_Write_In_Progress (Heater) := False;
         raise;
   end Write_Queued_Target;

   function Pause_Action_Changes_Target (Action : User_Config_Heater_Pause_Action) return Boolean
   is (Action.Kind in Set_Pause_Target);

   function Pause_Target_For_Heater (Action : User_Config_Heater_Pause_Action) return Temperature is
   begin
      case Action.Kind is
         when Keep_Target      =>
            raise Program_Error with "Pause action does not change target.";

         when Set_Pause_Target =>
            return Action.Target;
      end case;
   end Pause_Target_For_Heater;

   function Cooling_Fan_Count (Config : User_Config_Heater_MPC) return Natural is
   begin
      return Count : Natural := 0 do
         for F in Fan_Name loop
            if Config.Fans (F).Kind = Cools_Heater then
               Count := Count + 1;
            end if;
         end loop;
      end return;
   end Cooling_Fan_Count;

   function Flow_Settings_For (Config : User_Config_Heater) return Control.Flow_Settings
   with Pre => Config.Kind = Enabled;
   --  How the heater's program uses the planned extrusion flow.

   function Flow_Settings_For (Config : User_Config_Heater) return Control.Flow_Settings is
   begin
      if Config.Extrusion.Kind = Disabled then
         return (Enabled => False);
      end if;

      return
        (Enabled       => True,
         Filament_Area =>
           Ada.Numerics.Pi / 4.0 * Config.Extrusion.Filament_Diameter * Config.Extrusion.Filament_Diameter,
         Target_Boost  => Config.Extrusion.Target_Boost);
   end Flow_Settings_For;

   function MPC_Settings_For (Config : User_Config_Heater) return Control.MPC_Settings
   with Pre => Config.Kind = Enabled and then Config.Control_Method.Kind = MPC;
   --  The model of an MPC heater, without its fans.

   function MPC_Settings_For (Config : User_Config_Heater) return Control.MPC_Settings is
      Model : User_Config_Heater_MPC renames Config.Control_Method.MPC;
      Flow  : constant Control.Flow_Settings := Flow_Settings_For (Config);
   begin
      return Result : Control.MPC_Settings do
         Result.Heater_Power := Model.Heater_Power;
         Result.Block_Heat_Capacity := Model.Block_Heat_Capacity;
         Result.Sensor_Responsiveness := Model.Sensor_Responsiveness;
         Result.Ambient_Transfer := Model.Ambient_Transfer;
         Result.Filament_Heat_Capacity :=
           (if Flow.Enabled
            then Model.Filament_Density * Model.Filament_Specific_Heat * Flow.Filament_Area
            else 0.0 * joule / (celsius * mm));

         case Model.Power_Temperature_Variation.Kind is
            when Disabled =>
               null;

            when Enabled  =>
               Result.Power_Temperature_Coefficient := Model.Power_Temperature_Variation.Coefficient;
               Result.Power_Reference_Temperature := Model.Power_Temperature_Variation.Reference_Temperature;
         end case;

         case Model.Supply_Voltage_Compensation.Kind is
            when Disabled =>
               null;

            when Enabled  =>
               Result.Compensate_Supply_Voltage := True;
               Result.Nominal_Supply_Voltage := Model.Supply_Voltage_Compensation.Nominal_Voltage;
         end case;

         case Model.Ambient.Kind is
            when Fixed_Temperature =>
               Result.Ambient := (From_Thermistor => False, Temperature_Value => Model.Ambient.Room_Temperature);

            when Thermistor        =>
               Result.Ambient := (From_Thermistor => True, Thermistor => Model.Ambient.Ambient_Thermistor);
         end case;

         Result.Response_Time := Model.Response_Time;
         Result.Smoothing_Rate := Model.Smoothing_Rate;
         Result.Loss_Adaptation_Time := Model.Loss_Adaptation_Time;
         Result.Maximum_Unexplained_Loss := Model.Maximum_Unexplained_Loss * Model.Heater_Power;

         case Model.Model_Check.Kind is
            when Disabled =>
               Result.Departure := (Enabled => False);

            when Enabled  =>
               Result.Departure :=
                 (Enabled    => True,
                  Threshold  => Model.Model_Check.Threshold,
                  Time_Limit => Model.Model_Check.Time_Limit);
         end case;
      end return;
   end MPC_Settings_For;

   function Control_Program
     (Config : User_Config_Heater; Heater : Heater_Name; Inverted : Fan_Inversion) return Control.Thermal_Program
   is
      Period : constant Time := Heater_Hardware (Heater).Control_Period;
      Flow   : constant Control.Flow_Settings := Flow_Settings_For (Config);
   begin
      case Config.Control_Method.Kind is
         when PID       =>
            declare
               Gains : User_Config_Heater_PID renames Config.Control_Method.PID;
            begin
               return
                 Control.PID_Program
                   ((Proportional_Scale     => Gains.Proportional_Scale / celsius,
                     Integral_Scale         => Gains.Integral_Scale / (celsius * s),
                     Derivative_Scale       => Gains.Derivative_Scale * s / celsius,
                     Form                   =>
                       (case Gains.Form is
                          when Positional_PID => Control.Positional_Form,
                          when Velocity_PID   => Control.Velocity_Form),
                     Anti_Windup            =>
                       (case Gains.Anti_Windup is
                          when Clamp_Integral          => Control.Clamp_Integral,
                          when Conditional_Integration => Control.Conditional_Integration),
                     Setpoint_Weight        => Gains.Setpoint_Weight,
                     Derivative_Filter_Time => Gains.Derivative_Filter_Time,
                     Flow_Feed_Forward      => Gains.Flow_Feed_Forward),
                    Period,
                    Flow);
            end;

         when Bang_Bang =>
            return Control.Bang_Bang_Program ((Hysteresis => Config.Control_Method.Bang_Bang.Hysteresis));

         when MPC       =>
            declare
               Model : User_Config_Heater_MPC renames Config.Control_Method.MPC;
               Fans  : Control.Fan_Effect_Array (1 .. Cooling_Fan_Count (Model));
               Next  : Positive := 1;
            begin
               for F in Fan_Name loop
                  if Model.Fans (F).Kind = Cools_Heater then
                     Fans (Next) :=
                       (Fan      => F,
                        Inverted => Inverted (F),
                        Curve    =>
                          [Model.Fans (F).Transfer_At_25,
                           Model.Fans (F).Transfer_At_50,
                           Model.Fans (F).Transfer_At_75,
                           Model.Fans (F).Transfer_At_100]);
                     Next := Next + 1;
                  end if;
               end loop;
               return Control.MPC_Program (MPC_Settings_For (Config), Fans, Period, Flow);
            end;
      end case;
   end Control_Program;

   function To_Heater_Parameters
     (Config : User_Config_Heater; Heater : Heater_Name; Inverted : Fan_Inversion) return Heater_Parameters is
   begin
      if Config.Kind = Disabled then
         return (Kind => Disabled_Kind);
      end if;

      return
        (Kind                       => Program_Kind,
         Safe_Below                 => Config.Safe_Below,
         Check_Max_Cumulative_Error => Config.Check_Maximum_Cumulative_Error,
         Check_Gain_Time            => Config.Check_Gain_Time,
         Check_Minimum_Gain         => Config.Check_Minimum_Gain,
         Check_Hysteresis           => Config.Check_Hysteresis,
         Program                    => Control_Program (Config, Heater, Inverted));
   end To_Heater_Parameters;

   --  Extrusion flow for the heaters whose control models it. The module's protected operations publish the
   --  settings through the atomics below, and only the step generator's task runs the tracker that follows them.

   type Lead_Array is array (Heater_Name) of Command_Index with Atomic_Components;

   type Length_Array is array (Heater_Name) of Length with Atomic_Components;

   type Velocity_Array is array (Heater_Name) of Velocity;

   type Plain_Length_Array is array (Heater_Name) of Length;

   type Plain_Flags is array (Heater_Name) of Boolean;

   Flow_Heater       : Heater_Flags := [others => False];
   Flow_Lead         : Lead_Array := [others => 0];
   --  In commands.
   Flow_Credit_Limit : Length_Array := [others => 0.0 * mm];
   Flow_Generation   : Natural := 0
   with Atomic;
   --  Counts changes to the settings above, so that the tracker starts afresh after one.

   Flow_Window : constant Positive :=
     Positive'Max (1, Integer (Dimensionless'Rounding (0.1 * s / Interpolation_Time)));
   --  Commands per flow measurement, about 0.1 s, so that the board gets at most about ten values a second.

   Flow_Jump_Limit : constant Length := 1000.0 * mm / s * Interpolation_Time;
   --  A larger step of E between two commands is a position reset rather than motion.

   Tracker_Generation : Natural := Natural'Last;
   Last_E             : Length := 0.0 * mm;
   Has_Last_E         : Boolean := False;
   Window_Delta       : Length := 0.0 * mm;
   Window_Count       : Natural := 0;
   Run_Start          : Command_Index := 0;
   Retracted          : Plain_Length_Array := [others => 0.0 * mm];
   --  Filament retracted that may be pushed back without counting as fresh filament.
   Last_Sent          : Velocity_Array := [others => 0.0 * mm / s];
   Has_Sent           : Plain_Flags := [others => False];

   procedure Follow_Flow_Settings;
   --  Start the tracker afresh if the settings changed.

   procedure Follow_Flow_Settings is
      Generation : constant Natural := Flow_Generation;
   begin
      if Generation /= Tracker_Generation then
         --  The settings change when the module starts, and a reload also starts the command indices over.
         Tracker_Generation := Generation;
         Retracted := [others => 0.0 * mm];
         Last_Sent := [others => 0.0 * mm / s];
         Has_Sent := [others => False];
         Has_Last_E := False;
         Window_Delta := 0.0 * mm;
         Window_Count := 0;
         Run_Start := 0;
      end if;
   end Follow_Flow_Settings;

   function Applies_From (Heater : Heater_Name; Index : Command_Index) return Command_Index;
   --  The command a value measured at Index takes effect from: the heater's lead earlier, but never before the run
   --  and never after Index, the last command queued, so that it can not wait for a command that never comes.

   function Applies_From (Heater : Heater_Name; Index : Command_Index) return Command_Index is
      Lead : constant Command_Index := Flow_Lead (Heater);
   begin
      return Command_Index'Min (Index, Command_Index'Max (Run_Start, (if Index > Lead then Index - Lead else 0)));
   end Applies_From;

   procedure Send_Flow (Heater : Heater_Name; Flow : Velocity; Index : Command_Index);
   --  Send Flow to the heater if it differs enough from the last value sent.

   procedure Send_Flow (Heater : Heater_Name; Flow : Velocity; Index : Command_Index) is
      Tolerance : constant Velocity := Velocity'Max (0.01 * mm / s, 0.02 * abs Last_Sent (Heater));
   begin
      if not Has_Sent (Heater)
        or else abs (Flow - Last_Sent (Heater)) > Tolerance
        or else (Flow = 0.0 * mm / s and then Last_Sent (Heater) /= 0.0 * mm / s)
      then
         Heater_Hardware (Heater).Set_Program_Input
           (Heater, Control.Flow_Channel, Flow / (mm / s), Applies_From (Heater, Index));
         Last_Sent (Heater) := Flow;
         Has_Sent (Heater) := True;
      end if;
   end Send_Flow;

   procedure Finish_Flow_Window (Index : Command_Index);
   --  Work out each flow heater's flow over the window that ends at Index and send it.

   procedure Finish_Flow_Window (Index : Command_Index) is
      Window_Time : constant Time := Dimensionless (Window_Count) * Interpolation_Time;
   begin
      for H in Heater_Name loop
         if Flow_Heater (H) then
            declare
               Fed : Length := Window_Delta;
            begin
               if Fed < 0.0 * mm then
                  Retracted (H) := Length'Min (Flow_Credit_Limit (H), Retracted (H) - Fed);
                  Fed := 0.0 * mm;
               else
                  declare
                     Refed : constant Length := Length'Min (Retracted (H), Fed);
                  begin
                     Retracted (H) := Retracted (H) - Refed;
                     Fed := Fed - Refed;
                  end;
               end if;
               Send_Flow (H, Fed / Window_Time, Index);
            end;
         end if;
      end loop;
      Window_Delta := 0.0 * mm;
      Window_Count := 0;
   end Finish_Flow_Window;

   procedure Observe_Queued_Position (E_Position : Length; Index : Command_Index) is
   begin
      Follow_Flow_Settings;
      if Has_Last_E and then abs (E_Position - Last_E) <= Flow_Jump_Limit then
         Window_Delta := Window_Delta + (E_Position - Last_E);
      end if;
      Last_E := E_Position;
      Has_Last_E := True;
      Window_Count := Window_Count + 1;
      if Window_Count >= Flow_Window then
         Finish_Flow_Window (Index);
      end if;
   end Observe_Queued_Position;

   procedure Observe_Block_End (Next_E_Position : Length; Last_Index : Command_Index) is
   begin
      Follow_Flow_Settings;
      if Window_Count > 0 then
         Finish_Flow_Window (Last_Index);
      end if;
      for H in Heater_Name loop
         if Flow_Heater (H) then
            Send_Flow (H, 0.0 * mm / s, Last_Index);
         end if;
      end loop;
      Last_E := Next_E_Position;
      Has_Last_E := True;
      Run_Start := Last_Index + 1;
   end Observe_Block_End;

   procedure Publish_Flow_Settings (Config : User_Config);
   --  Make the tracker follow Config, or no heater when Config enables none.

   procedure Publish_Flow_Settings (Config : User_Config) is
   begin
      for H in Heater_Name loop
         if Config.Heaters (H).Kind = Enabled
           and then Config.Heaters (H).Extrusion.Kind = Enabled
           and then Heater_Hardware (H).Set_Program_Input /= null
         then
            Flow_Lead (H) :=
              Command_Index (Dimensionless'Rounding (Config.Heaters (H).Extrusion.Lead_Time / Interpolation_Time));
            Flow_Credit_Limit (H) := Config.Heaters (H).Extrusion.Retraction_Credit;
            Flow_Heater (H) := True;
         else
            Flow_Heater (H) := False;
         end if;
      end loop;
      Flow_Generation := Flow_Generation + 1;
   end Publish_Flow_Settings;

   procedure Clear_Flow_Settings;
   --  Stop sending flow to any heater.

   procedure Clear_Flow_Settings is
   begin
      Flow_Heater := [others => False];
      Flow_Generation := Flow_Generation + 1;
   end Clear_Flow_Settings;

   procedure Set_Current_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name; Target : Temperature) is
   begin
      Targets.Get.Values (Heater) := Atomic_Temperature (Target);
      Targets.Get.Generations (Heater) := Targets.Get.Generations (Heater) + 1;
   end Set_Current_Target;

   function Get_Current_Targets (Targets : Atomic_Heater_Target_Pointers.Ref) return Heater_Target_Array is
   begin
      return Result : Heater_Target_Array do
         for H in Heater_Name loop
            Result (H) := Temperature (Targets.Get.Values (H));
         end loop;
      end return;
   end Get_Current_Targets;

   function Get_Recorded_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name) return Recorded_Heater_Target
   is
      Generation : constant Target_Generation := Target_Generation (Targets.Get.Generations (Heater));
   begin
      return (Target => Temperature (Targets.Get.Values (Heater)), Generation => Generation);
   end Get_Recorded_Target;

   procedure Set_Live_Target (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name; Target : Temperature)
   is
   begin
      Targets.Get.Live_Values (Heater) := Atomic_Temperature (Target);
      Targets.Get.Live_Generations (Heater) := Targets.Get.Live_Generations (Heater) + 1;
   end Set_Live_Target;

   function Get_Live_Target
     (Targets : Atomic_Heater_Target_Pointers.Ref; Heater : Heater_Name) return Recorded_Heater_Target
   is
      Generation : constant Target_Generation := Target_Generation (Targets.Get.Live_Generations (Heater));
   begin
      return (Target => Temperature (Targets.Get.Live_Values (Heater)), Generation => Generation);
   end Get_Live_Target;

   overriding
   procedure Process (This : Heater_Target_Command; Last_Command_Index : Command_Index) is
      pragma Unreferenced (Last_Command_Index);
   begin
      Write_Queued_Target (This.Current_Targets, This.Heater, This.Target, This.Target_Status);
   end Process;

   overriding
   procedure Process_After_Block (This : Heater_Temperature_Wait; Context : Block_End_Context'Class) is
      Thermistors_Module_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
        Thermistors_Module.Module_Instance_Interface'Class (This.Thermistors_Module_Instance_Ref.Get.Element.all);
      Heaters_Module_Instance     : Module_Instance renames Module_Instance (This.Module_Instance_Ref.Get.Element.all);
      Live_Seen                   : Target_Generation :=
        Get_Live_Target (This.Current_Targets, This.Heater).Generation;
      --  The count of live targets already followed. This first count is taken before the wait sets its own target,
      --  which replaces any live target set before it.
      Target                      : Temperature := This.Target;
      --  The target to wait for, which is the latest live target once one is set during the wait.
      Following_Live_Target       : Boolean := False;
      Ramp_Start_Temperature      : constant Temperature :=
        Thermistors_Module_Instance.Get_Temperature (This.Assigned_Thermistor, Requires_Fresh => True);

      procedure Set_Target (Value : Temperature);

      procedure Follow_Live_Target;
      --  If a live target has been set since the last call, make it Target and set it.

      procedure Set_Target (Value : Temperature) is
      begin
         Write_Queued_Target (This.Current_Targets, This.Heater, Value, This.Target_Status);
      end Set_Target;

      procedure Follow_Live_Target is
         Followed : Boolean := False;
      begin
         loop
            declare
               Live : constant Recorded_Heater_Target := Get_Live_Target (This.Current_Targets, This.Heater);
            begin
               exit when Live.Generation = Live_Seen;
               Live_Seen := Live.Generation;
               Target := Live.Target;
               Followed := True;
            end;
            --  Set it as well, because a ramp step or this wait's own target can be recorded after the live target
            --  and so be the one that the hardware ends up with. Check again afterwards so that a live target set
            --  meanwhile is not lost.
            Set_Target (Target);
         end loop;

         if Followed then
            Following_Live_Target := True;
            Context.Log_If_Interactive
              ("Waiting for heater "
               & (+This.Heater'Image)
               & " to reach its new target of "
               & (+Dimensionless'Image (Target / celsius))
               & " °C.");
         end if;
      end Follow_Live_Target;
   begin

      Context.Log_If_Interactive
        ("Waiting for heater "
         & (+This.Heater'Image)
         & " to reach "
         & (+Dimensionless'Image (This.Target / celsius))
         & " °C.");

      if This.Ramp_Duration > 0.0
        and then (not This.Ramp_Only_If_Heating or else Ramp_Start_Temperature < This.Target)
      then
         Heaters_Module_Instance.Set_Blocking_Tracker ("Waiting for heater temperature.");

         declare
            Ramp_Start : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
         begin
            loop
               --  A live target ends the ramp, which would otherwise overwrite it.
               Follow_Live_Target;
               exit when Following_Live_Target;

               declare
                  Ratio : constant Dimensionless :=
                    Dimensionless'Min
                      (1.0,
                       Dimensionless
                         (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Ramp_Start) / This.Ramp_Duration));
               begin
                  Set_Target (Ramp_Start_Temperature + (This.Target - Ramp_Start_Temperature) * Ratio);
                  exit when Ratio >= 1.0;
               end;

               --  Cancelling mid-ramp leaves the partially ramped target instead of jumping to the final one.
               exit when Context.Cancellation_Is_Active;
               delay Wait_Period;
            end loop;
         end;
      else
         Set_Target (This.Target);
      end if;

      Heaters_Module_Instance.Set_Blocking_Tracker ("Waiting for heater temperature.");

      loop
         Follow_Live_Target;

         if This.Wait_Only_If_Heating then
            exit when
              Thermistors_Module_Instance.Get_Temperature (This.Assigned_Thermistor, Requires_Fresh => True)
              >= Target;
         else
            exit when
              abs (Thermistors_Module_Instance.Get_Temperature (This.Assigned_Thermistor, Requires_Fresh => True)
                   - Target)
              <= This.Check_Hysteresis;
         end if;

         --  The step generator can not pause or reset until this returns, so cancellation and shutdown would
         --  otherwise wait forever on a heater that never reaches its target.
         if Context.Cancellation_Is_Active then
            Context.Log_If_Interactive
              ("Stopped waiting for heater " & (+This.Heater'Image) & " because G-code was cancelled.");
            exit;
         end if;

         delay Wait_Period;
      end loop;

      Heaters_Module_Instance.Clear_Blocking_Tracker;
   end Process_After_Block;

   overriding
   function Describe_Block_End (This : Heater_Temperature_Wait) return Block_End_Description
   is ((Reason           => "Waiting for heater " & (+This.Heater'Image),
        Unknown_Duration => True,
        Known_Duration   =>
          (if This.Ramp_Duration > 0.0 and then not This.Ramp_Only_If_Heating
           then Dimensionless (This.Ramp_Duration) * s
           else 0.0 * s),
        Ends_Run         => False));

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      Thermistors_Module_Instance_Ref      : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Thermistors_Module.Module_Instance'Tag);
      Blocking_Tracker_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Blocking_Tracker_Module.Module_Instance'Tag);
      Fans_Module_Instance_Ref             : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Fans_Module.Module_Instance'Tag);
      Config_Saving_Module_Instance_Ref    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Config_Saving_Module.Module_Instance'Tag);
      Fans_Module_Instance                 : Fans_Module.Module_Instance_Interface'Class renames
        Fans_Module.Module_Instance_Interface'Class (Fans_Module_Instance_Ref.Get.Element.all);
      Config_Saver                         : Config_Saving_Module.Config_Saver'Class renames
        Config_Saving_Module.Config_Saver'Class (Config_Saving_Module_Instance_Ref.Get.Element.all);
      Inverted                             : constant Fan_Inversion :=
        [for F in Fan_Name => Fans_Module_Instance.Fan_Is_Inverted (F)];
   begin
      return Result : Module_Instance do
         declare
            Thermistors_Module_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
              Thermistors_Module.Module_Instance_Interface'Class (Thermistors_Module_Instance_Ref.Get.Element.all);
         begin
            Config_Saver.Register_For_Saving (Config_Data);
            Result.Initialize
              (Parsed_Config,
               Config_Data,
               Status_Emitter,
               Thermistors_Module_Instance_Ref,
               Blocking_Tracker_Module_Instance_Ref,
               Fans_Module_Instance_Ref,
               Inverted);

            for H in Heater_Name loop
               if Parsed_Config.Heaters (H).Kind /= Disabled then
                  if not Thermistors_Module_Instance.Thermistor_Is_Enabled_In_Config
                           (Parsed_Config.Heaters (H).Thermistor)
                  then
                     Report_Config_Error (My_Config_Paths.Root.Heaters (H).Thermistor, "This thermistor is disabled.");
                  elsif Parsed_Config.Heaters (H).Pause_Action.Kind = Set_Pause_Target then
                     declare
                        Thermistor_Params : constant Prunt.Thermistors.Thermistor_Parameters :=
                          Thermistors_Module_Instance.Get_Thermistor_Parameters (Parsed_Config.Heaters (H).Thermistor);
                        Target_Path       : constant Config.Config_Path :=
                          My_Config_Paths.Root.Heaters (H).Pause_Action.Target;
                     begin
                        if Parsed_Config.Heaters (H).Pause_Action.Target < Thermistor_Params.Minimum_Temperature then
                           Report_Config_Error (Target_Path, "This target is below the thermistor minimum.");
                        end if;

                        if Parsed_Config.Heaters (H).Pause_Action.Target > Thermistor_Params.Maximum_Temperature then
                           Report_Config_Error (Target_Path, "This target is above the thermistor maximum.");
                        end if;
                     end;
                  end if;
                  if Parsed_Config.Heaters (H).Cold_Extrusion_Prevention.Kind = Enabled
                    and then
                      Thermistors_Module_Instance.Thermistor_Is_Enabled_In_Config
                        (Parsed_Config.Heaters (H).Thermistor)
                    and then
                      Parsed_Config.Heaters (H).Cold_Extrusion_Prevention.Minimum_Temperature
                      > Thermistors_Module_Instance.Get_Thermistor_Parameters (Parsed_Config.Heaters (H).Thermistor)
                          .Maximum_Temperature
                  then
                     Report_Config_Error
                       (My_Config_Paths.Root.Heaters (H).Cold_Extrusion_Prevention.Minimum_Temperature,
                        "The minimum extrusion temperature is above the thermistor maximum.");
                  end if;

                  if Parsed_Config.Heaters (H).Extrusion.Kind = Enabled
                    and then Heater_Hardware (H).Set_Program_Input = null
                  then
                     Report_Config_Error
                       (My_Config_Paths.Root.Heaters (H).Extrusion.Kind,
                        "This board can not send extrusion to its heater control.");
                  end if;

                  if Parsed_Config.Heaters (H).Control_Method.Kind = MPC then
                     declare
                        Model : User_Config_Heater_MPC renames Parsed_Config.Heaters (H).Control_Method.MPC;
                     begin
                        declare
                           Cooling_Fans : Natural := 0;
                        begin
                           for F in Fan_Name loop
                              if Model.Fans (F).Kind = Cools_Heater then
                                 Cooling_Fans := Cooling_Fans + 1;
                                 if not Fans_Module_Instance.Fan_Has_Dynamic_Duty_Cycle (F) then
                                    Report_Config_Error
                                      (My_Config_Paths.Root.Heaters (H).Control_Method.MPC.Fans (F).Kind,
                                       "Only fans with a dynamic duty cycle can be modelled. An always-on fan's "
                                       & "cooling is part of the ambient transfer.");
                                 elsif Cooling_Fans > Tuning.Maximum_Tuned_Fans then
                                    Report_Config_Error
                                      (My_Config_Paths.Root.Heaters (H).Control_Method.MPC.Fans (F).Kind,
                                       +("At most" & Tuning.Maximum_Tuned_Fans'Image & " fans can cool one heater."));
                                 end if;
                              end if;
                           end loop;
                        end;

                        if Model.Ambient.Kind = Thermistor
                          and then
                            not Thermistors_Module_Instance.Thermistor_Is_Enabled_In_Config
                                  (Model.Ambient.Ambient_Thermistor)
                        then
                           Report_Config_Error
                             (My_Config_Paths.Root.Heaters (H).Control_Method.MPC.Ambient.Ambient_Thermistor,
                              "This thermistor is disabled.");
                        end if;

                        if Model.Supply_Voltage_Compensation.Kind = Enabled
                          and then not Heater_Hardware (H).Reports_Supply_Voltage
                        then
                           Report_Config_Error
                             (My_Config_Paths.Root.Heaters (H).Control_Method.MPC.Supply_Voltage_Compensation.Kind,
                              "This board does not report its heater supply voltage.");
                        end if;
                     end;
                  end if;

                  begin
                     declare
                        Program : constant Control.Thermal_Program :=
                          Control_Program (Parsed_Config.Heaters (H), H, Inverted)
                        with Unreferenced;
                     begin
                        null;
                     end;
                  exception
                     when E : Control.Program_Too_Large | Constraint_Error =>
                        Report_Config_Error
                          (My_Config_Paths.Root.Heaters (H).Control_Method.Kind,
                           "These settings can not be turned into a control program: "
                           & VSS.Strings.Conversions.To_Virtual_String (Ada.Exceptions.Exception_Message (E)));
                  end;
               end if;
            end loop;

            declare
               procedure Validate_Default (Selection : User_Config_Default_Heater; Path : Config.Config_Path);

               procedure Check_Overlap
                 (Left_Name       : Virtual_String;
                  Left_Selection  : User_Config_Default_Heater;
                  Right_Selection : User_Config_Default_Heater;
                  Right_Path      : Config.Config_Path);

               procedure Validate_Default (Selection : User_Config_Default_Heater; Path : Config.Config_Path) is
               begin
                  if Selection.Kind = Enabled and then Parsed_Config.Heaters (Selection.Heater).Kind = Disabled then
                     Report_Config_Error (Path, "This heater is disabled.");
                  end if;
               end Validate_Default;

               procedure Check_Overlap
                 (Left_Name       : Virtual_String;
                  Left_Selection  : User_Config_Default_Heater;
                  Right_Selection : User_Config_Default_Heater;
                  Right_Path      : Config.Config_Path) is
               begin
                  if Left_Selection.Kind = Enabled
                    and then Right_Selection.Kind = Enabled
                    and then Left_Selection.Heater = Right_Selection.Heater
                  then
                     Report_Config_Error (Right_Path, "This heater is already selected for " & Left_Name & ".");
                  end if;
               end Check_Overlap;
            begin
               Validate_Default
                 (Parsed_Config.Gcode_Defaults.Hotend, My_Config_Paths.Root.Gcode_Defaults.Hotend.Heater);
               Validate_Default (Parsed_Config.Gcode_Defaults.Bed, My_Config_Paths.Root.Gcode_Defaults.Bed.Heater);
               Validate_Default
                 (Parsed_Config.Gcode_Defaults.Chamber, My_Config_Paths.Root.Gcode_Defaults.Chamber.Heater);

               Check_Overlap
                 ("Hotend",
                  Parsed_Config.Gcode_Defaults.Hotend,
                  Parsed_Config.Gcode_Defaults.Bed,
                  My_Config_Paths.Root.Gcode_Defaults.Bed.Heater);
               Check_Overlap
                 ("Hotend",
                  Parsed_Config.Gcode_Defaults.Hotend,
                  Parsed_Config.Gcode_Defaults.Chamber,
                  My_Config_Paths.Root.Gcode_Defaults.Chamber.Heater);
               Check_Overlap
                 ("Bed",
                  Parsed_Config.Gcode_Defaults.Bed,
                  Parsed_Config.Gcode_Defaults.Chamber,
                  My_Config_Paths.Root.Gcode_Defaults.Chamber.Heater);
            end;
         end;
      end return;
   end Create;

   function Extrusion_Is_Allowed return Boolean is
      Deadline : constant Ada.Real_Time.Time := Extrusion_Allowed_Until;
   begin
      return Deadline = Ada.Real_Time.Time_Last or else Ada.Real_Time.Clock <= Deadline;
   end Extrusion_Is_Allowed;

   function Extrusion_Temperature_Is_Safe
     (Settings : User_Config; Thermistors_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) return Boolean
   is
      Thermistors_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
        Thermistors_Module.Module_Instance_Interface'Class (Thermistors_Ref.Get.Element.all);
   begin
      for H in Heater_Name loop
         if Settings.Heaters (H).Kind = Enabled
           and then Settings.Heaters (H).Cold_Extrusion_Prevention.Kind = Enabled
           and then
             not (Thermistors_Instance.Get_Temperature (Settings.Heaters (H).Thermistor, Requires_Fresh => True)
                  >= Settings.Heaters (H).Cold_Extrusion_Prevention.Minimum_Temperature)
         then
            return False;
         end if;
      end loop;
      return True;
   end Extrusion_Temperature_Is_Safe;

   task body Extrusion_Temperature_Monitor is
      Config  : User_Config;
      Sensors : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Stopped : Boolean := False;
   begin
      select
         accept Stop;
         Stopped := True;
      or
         accept Start (Settings : User_Config; Thermistors_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) do
            Config := Settings;
            Sensors := Thermistors_Ref;
            Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
         end Start;
      end select;

      while not Stopped loop
         declare
            Sample_Start : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
         begin
            if Extrusion_Temperature_Is_Safe (Config, Sensors) then
               --  Date the permission before sampling: a stalled sensor call cannot publish a fresh permission.
               Extrusion_Allowed_Until := Sample_Start + Ada.Real_Time.To_Time_Span (Extrusion_Permission_Lifetime);
            else
               Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
            end if;
         end;

         select
            accept Stop do
               Stopped := True;
               Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
            end Stop;
         or
            delay Extrusion_Sample_Period;
         end select;
      end loop;
   exception
      when others =>
         Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
         raise;
   end Extrusion_Temperature_Monitor;

   overriding
   procedure Finalize (Object : in out Extrusion_Temperature_Monitor_Wrapper) is
   begin
      begin
         select
            Object.Monitor.Stop;
         or
            delay Worker_Stop_Timeout;
            --  The stalled monitor cannot revoke its permission, so revoke it here.
            Extrusion_Allowed_Until := Ada.Real_Time.Time_First;
            Abandon_Worker ("The extrusion temperature monitor");
         end select;
      exception
         when Tasking_Error =>
            --  A failed sensor read has already terminated the monitor, and its handler revoked the permission.
            null;
      end;
      while not Object.Monitor'Terminated loop
         delay 0.001;
      end loop;
   end Finalize;

   task body Current_Reporter is
      Status_Setters : Heater_Reading_Setters;
      Stopped        : Boolean := False;
   begin
      select
         accept Stop;
         Stopped := True;
      or
         accept Start (Setters : Heater_Reading_Setters) do
            Status_Setters := Setters;
         end Start;
      end select;

      while not Stopped loop
         for H in Heater_Name loop
            if Heater_Hardware (H).Get_Current /= null then
               Status_Setters.Current (H).Set_Value
                 (Heater_Hardware (H).Get_Current (H, Requires_Fresh => False) / amp);
            end if;
            if Heater_Hardware (H).Get_Duty_Cycle /= null then
               Status_Setters.Duty (H).Set_Value (Heater_Hardware (H).Get_Duty_Cycle (H, Requires_Fresh => False));
            end if;
         end loop;
         select
            accept Stop;
            Stopped := True;
         or
            delay 0.5;
         end select;
      end loop;
   end Current_Reporter;

   overriding
   procedure Finalize (Object : in out Current_Reporter_Wrapper) is
   begin
      begin
         select
            Object.Reporter.Stop;
         or
            delay Worker_Stop_Timeout;
            Abandon_Worker ("The heater current and duty reporter");
         end select;
      exception
         when Tasking_Error =>
            --  A failed current read has already terminated the reporter.
            null;
      end;
      while not Object.Reporter'Terminated loop
         delay 0.001;
      end loop;
   end Finalize;

   protected body Module_Instance is
      procedure Finalize is
         Failed : Boolean := False;
      begin
         --  Disable the heaters before releasing the background workers. Releasing a worker waits for it to stop, so a
         --  worker stalled in a sensor read or a failure while stopping one must not leave the last targets active.
         if Started then
            Started := False;
            Clear_Flow_Settings;
            for H in Heater_Name loop
               begin
                  --  Disable control itself: a zero target can still leave an accumulated PID output active.
                  Heater_Hardware (H).Reconfigure (H, (Kind => Disabled_Kind), Thermistor_Name'First);
               exception
                  when Hardware_Communication_Error =>
                     Failed := True;
               end;
            end loop;
         end if;
         Monitor := Extrusion_Temperature_Monitor_Pointers.Null_Ref;
         Current_Reporting := Current_Reporter_Pointers.Null_Ref;
         if Failed then
            raise Hardware_Communication_Error with "Unable to disable every heater.";
         end if;
      end Finalize;

      procedure Initialize
        (Config_In                           : User_Config;
         Config_Data_In                      : Prunt.Config.Config_Data;
         Status_Emitter_In                   : Status_Manager.Status_Emitter;
         Thermistors_Module_Instance_In      : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Blocking_Tracker_Module_Instance_In : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Fans_Module_Instance_In             : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Inverted_In                         : Fan_Inversion)
      is
         function Make_Monitor return Extrusion_Temperature_Monitor_Wrapper;
         function Make_Current_Reporter return Current_Reporter_Wrapper;
         function Make_Current_Targets return Atomic_Heater_Targets;

         function Make_Monitor return Extrusion_Temperature_Monitor_Wrapper is
         begin
            return Result : Extrusion_Temperature_Monitor_Wrapper;
         end Make_Monitor;

         function Make_Current_Reporter return Current_Reporter_Wrapper is
         begin
            return Result : Current_Reporter_Wrapper;
         end Make_Current_Reporter;

         function Make_Current_Targets return Atomic_Heater_Targets is
         begin
            return
              (Values           => [others => Atomic_Temperature (0.0 * celsius)],
               Generations      => [others => 0],
               Live_Values      => [others => Atomic_Temperature (0.0 * celsius)],
               Live_Generations => [others => 0]);
         end Make_Current_Targets;
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
         Fans_Module_Instance_Ref := Fans_Module_Instance_In;
         Inverted := Inverted_In;
         Current_Targets.Set (Make_Current_Targets'Access);
         if (for some H in Heater_Name =>
               Config.Heaters (H).Kind = Enabled and then Config.Heaters (H).Cold_Extrusion_Prevention.Kind = Enabled)
         then
            Monitor.Set (Make_Monitor'Access);
         end if;

         Thermistors_Module_Instance_Ref := Thermistors_Module_Instance_In;
         Blocking_Tracker_Module_Instance_Ref := Blocking_Tracker_Module_Instance_In;
         Status_Emitter := Status_Emitter_In;

         for H in Heater_Name loop
            Target_Status_Setters (H) := Status_Emitter_In.Get_Lock_Free_Setter (My_Status_Keys.Target (H));
            if Heater_Hardware (H).Get_Current /= null then
               Reading_Setters.Current (H) := Status_Emitter_In.Get_Lock_Free_Setter (My_Status_Keys.Current (H));
            end if;
            if Heater_Hardware (H).Get_Duty_Cycle /= null then
               Reading_Setters.Duty (H) := Status_Emitter_In.Get_Lock_Free_Setter (My_Status_Keys.Duty (H));
            end if;
         end loop;
         if (for some H in Heater_Name =>
               Heater_Hardware (H).Get_Current /= null or else Heater_Hardware (H).Get_Duty_Cycle /= null)
         then
            Current_Reporting.Set (Make_Current_Reporter'Access);
         end if;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Started := True;
         Self_Ref := Self_Ref_In;

         for H in Heater_Name loop
            declare
               Min_Temp : constant Temperature :=
                 (if Config.Heaters (H).Kind = Disabled
                  then 0.0 * celsius
                  else
                    Thermistors_Module.Module_Instance_Interface'Class
                      (Thermistors_Module_Instance_Ref.Get.Element.all)
                      .Get_Thermistor_Parameters (Config.Heaters (H).Thermistor)
                      .Minimum_Temperature);
            begin
               Heater_Hardware (H).Reconfigure
                 (H,
                  To_Heater_Parameters (Config.Heaters (H), H, Inverted),
                  (if Config.Heaters (H).Kind = Disabled
                   then Thermistor_Name'First
                   else Config.Heaters (H).Thermistor));
               Heater_Hardware (H).Set_Temperature (H, Min_Temp);
               Target_Status_Setters (H).Set_Value (Min_Temp / celsius);
               --  The status page pairs each heater with this thermistor rather than the one in the saved
               --  configuration, which can differ until the next restart. The status collection outlives this
               --  instance, so a disabled heater has to clear the thermistor an earlier run published.
               Status_Emitter.Set_Value
                 (My_Status_Keys.Thermistor (H),
                  Virtual_String'
                    (if Config.Heaters (H).Kind = Disabled then "" else +Config.Heaters (H).Thermistor'Image));
               Set_Current_Target (Current_Targets, H, Min_Temp);
               Planned_Targets (H) := Min_Temp;
            end;
         end loop;
         if Monitor.Is_Null then
            Extrusion_Allowed_Until := Ada.Real_Time.Time_Last;
         else
            Monitor.Get.Monitor.Start (Config, Thermistors_Module_Instance_Ref);
         end if;
         if not Current_Reporting.Is_Null then
            Current_Reporting.Get.Reporter.Start (Reading_Setters);
         end if;
         Publish_Flow_Settings (Config);
      end Start;

      procedure Handle_Pause (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) is
         pragma Unreferenced (Context);
      begin
         Save_Pause_Targets;

         for H in Heater_Name loop
            if Config.Heaters (H).Kind = Enabled and then Pause_Action_Changes_Target (Config.Heaters (H).Pause_Action)
            then
               Planner.Add_Corner_Data
                 (Build_Target_Command (H, Pause_Target_For_Heater (Config.Heaters (H).Pause_Action)));
            end if;
         end loop;
      end Handle_Pause;

      procedure Handle_Resume (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) is
         pragma Unreferenced (Context);

         Saved_Pause_Targets : constant Heater_Target_Array := Get_Pause_Targets;
      begin
         for H in Heater_Name loop
            if Config.Heaters (H).Kind = Enabled and then Pause_Action_Changes_Target (Config.Heaters (H).Pause_Action)
            then
               Planner.Add_Corner_Data (Build_Target_Command (H, Saved_Pause_Targets (H)));
            end if;
         end loop;

         for H in Heater_Name loop
            if Config.Heaters (H).Kind = Enabled and then Pause_Action_Changes_Target (Config.Heaters (H).Pause_Action)
            then
               Planner.Flush
                 (Build_Temperature_Wait
                    (Heater               => H,
                     Target               => Saved_Pause_Targets (H),
                     Wait_Only_If_Heating => True,
                     Ramp_Duration        => 0.0,
                     Ramp_Only_If_Heating => True));
            end if;
         end loop;

         Clear_Pause_Targets;
      end Handle_Resume;

      function Build_Target_Command (Heater : Heater_Name; Target : Temperature) return Heater_Target_Command is
         Junk : Dummy_Type := Validate_Target (Heater, Target);
      begin
         return
           Heater_Target_Command'
             (Current_Targets => Current_Targets,
              Heater          => Heater,
              Target_Status   => Target_Status_Setters (Heater),
              Target          => Target);
      end Build_Target_Command;

      procedure Record_Planned_Target (Heater : Heater_Name; Target : Temperature) is
      begin
         Planned_Targets (Heater) := Target;
      end Record_Planned_Target;

      procedure Prepare_Live_Target
        (Heater        : Heater_Name;
         Target        : Temperature;
         Target_Status : out Status_Manager.Lock_Free_Dimensionless_Setter)
      is
         Junk : Dummy_Type := Validate_Target (Heater, Target);
      begin
         Target_Status := Target_Status_Setters (Heater);
      end Prepare_Live_Target;

      procedure Record_Live_Target (Heater : Heater_Name; Target : Temperature; Recorded : out Recorded_Heater_Target)
      is
      begin
         Set_Live_Target (Current_Targets, Heater, Target);
         Set_Current_Target (Current_Targets, Heater, Target);
         Planned_Targets (Heater) := Target;
         if Pause_Targets_Valid then
            Pause_Targets (Heater) := Target;
         end if;
         Recorded := Recorded_Target (Heater);
      end Record_Live_Target;

      function Recorded_Target (Heater : Heater_Name) return Recorded_Heater_Target is
      begin
         return Get_Recorded_Target (Current_Targets, Heater);
      end Recorded_Target;

      procedure Validate_Extrusion_Setpoints is
      begin
         for H in Heater_Name loop
            if Config.Heaters (H).Kind = Enabled
              and then Config.Heaters (H).Cold_Extrusion_Prevention.Kind = Enabled
              and then Planned_Targets (H) < Config.Heaters (H).Cold_Extrusion_Prevention.Minimum_Temperature
            then
               raise Gcode_Bad_Inputs_Error
                 with
                   "Cold extrusion prevented: heater "
                   & H'Image
                   & " has a queued setpoint of "
                   & Dimensionless'Image (Planned_Targets (H) / celsius)
                   & " C; minimum extrusion temperature is "
                   & Dimensionless'Image (Config.Heaters (H).Cold_Extrusion_Prevention.Minimum_Temperature / celsius)
                   & " C.";
            end if;
         end loop;
      end Validate_Extrusion_Setpoints;

      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position)
      is
         pragma Unreferenced (Executed_Corner_ID, Cancellation_Barrier_ID, Current_Position);
      begin
         --  Hardware target commands take effect when processed, so Current_Targets is authoritative after the
         --  cancellation barrier. Cancelling always pauses first and then resets the step generator, which abandons
         --  the pause cycle without running Handle_Resume, so any pause override stays on the hardware and the targets
         --  saved before it are never restored.
         Planned_Targets := Get_Current_Targets (Current_Targets);
         Clear_Pause_Targets;
      end Handle_Cancel;

      function Capture_Estimation_State return Estimation_State'Class is
      begin
         return Heaters_Estimation_State'(Targets => Planned_Targets);
      end Capture_Estimation_State;

      procedure Restore_Estimation_State (State : Estimation_State'Class; Planner : Planner_Interface'Class) is
         pragma Unreferenced (Planner);
      begin
         Planned_Targets := Heaters_Estimation_State (State).Targets;
         for H in Heater_Name loop
            Set_Current_Target (Current_Targets, H, Planned_Targets (H));
         end loop;
         Pause_Targets_Valid := False;
      end Restore_Estimation_State;

      procedure Save_Pause_Targets is
      begin
         Pause_Targets := Get_Current_Targets (Current_Targets);
         Pause_Targets_Valid := True;
      end Save_Pause_Targets;

      function Get_Pause_Targets return Heater_Target_Array is
      begin
         if not Pause_Targets_Valid then
            raise Constraint_Error with "Heater pause targets were not saved before resume.";
         end if;

         return Pause_Targets;
      end Get_Pause_Targets;

      procedure Clear_Pause_Targets is
      begin
         Pause_Targets_Valid := False;
      end Clear_Pause_Targets;

      function Build_Temperature_Wait
        (Heater               : Heater_Name;
         Target               : Temperature;
         Wait_Only_If_Heating : Boolean;
         Ramp_Duration        : Duration;
         Ramp_Only_If_Heating : Boolean) return Heater_Temperature_Wait
      is
         Self_Ref_Strong : My_Modules.Module_Instance_Shared_Pointers.Ref;

         Junk : Dummy_Type := Validate_Target (Heater, Target);
      begin
         Self_Ref_Strong.Set (Self_Ref);
         return
           Heater_Temperature_Wait'
             (Module_Instance_Ref             => Self_Ref_Strong,
              Current_Targets                 => Current_Targets,
              Heater                          => Heater,
              Target_Status                   => Target_Status_Setters (Heater),
              Thermistors_Module_Instance_Ref => Thermistors_Module_Instance_Ref,
              Assigned_Thermistor             => Config.Heaters (Heater).Thermistor,
              Target                          => Target,
              Check_Hysteresis                => Config.Heaters (Heater).Check_Hysteresis,
              Wait_Only_If_Heating            => Wait_Only_If_Heating,
              Ramp_Duration                   => Ramp_Duration,
              Ramp_Only_If_Heating            => Ramp_Only_If_Heating);
      end Build_Temperature_Wait;

      function Validate_Target (Heater : Heater_Name; Target : Temperature) return Dummy_Type is
         Thermistors_Module_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
           Thermistors_Module.Module_Instance_Interface'Class (Thermistors_Module_Instance_Ref.Get.Element.all);
      begin
         if Config.Heaters (Heater).Kind = Disabled then
            raise Gcode_Bad_Inputs_Error with "This heater is disabled in config.";
         end if;

         declare
            Thermistor_Params : constant Prunt.Thermistors.Thermistor_Parameters :=
              Thermistors_Module_Instance.Get_Thermistor_Parameters (Config.Heaters (Heater).Thermistor);
         begin
            if Target < Thermistor_Params.Minimum_Temperature then
               raise Gcode_Bad_Inputs_Error
                 with
                   Conversions.To_UTF_8_String
                     ("Target temperature must not be less than "
                      & (+Dimensionless'Image (Thermistor_Params.Minimum_Temperature / celsius))
                      & " °C.");
            end if;

            if Target > Thermistor_Params.Maximum_Temperature then
               raise Gcode_Bad_Inputs_Error
                 with
                   Conversions.To_UTF_8_String
                     ("Target temperature must not be greater than "
                      & (+Dimensionless'Image (Thermistor_Params.Maximum_Temperature / celsius))
                      & " °C.");
            end if;
         end;

         return (null record);
      end Validate_Target;

      function Get_Default_Heater (Selection : User_Config_Default_Heater; Display_Name : String) return Heater_Name is
      begin
         if Selection.Kind = Disabled then
            raise Gcode_Bad_Inputs_Error with "The default " & Display_Name & " heater is disabled in config.";
         end if;

         return Selection.Heater;
      end Get_Default_Heater;

      procedure Set_Blocking_Tracker (Value : Virtual_String) is
         Blocking_Tracker_Instance : Blocking_Tracker_Module.Module_Instance_Interface'Class renames
           Blocking_Tracker_Module.Module_Instance_Interface'Class
             (Blocking_Tracker_Module_Instance_Ref.Get.Element.all);
      begin
         Blocking_Tracker_Instance.Set_Blocker (Value);
      end Set_Blocking_Tracker;

      procedure Clear_Blocking_Tracker is
         Blocking_Tracker_Instance : Blocking_Tracker_Module.Module_Instance_Interface'Class renames
           Blocking_Tracker_Module.Module_Instance_Interface'Class
             (Blocking_Tracker_Module_Instance_Ref.Get.Element.all);
      begin
         Blocking_Tracker_Instance.Clear_Blocker;
      end Clear_Blocking_Tracker;

      function Heater_Is_Enabled_In_Config (Heater : Heater_Name) return Boolean is
      begin
         return Config.Heaters (Heater).Kind /= Disabled;
      end Heater_Is_Enabled_In_Config;

      function Assigned_Thermistor (Heater : Heater_Name) return Thermistor_Name is
      begin
         if Config.Heaters (Heater).Kind = Disabled then
            raise Constraint_Error with "Disabled heaters do not have assigned thermistors.";
         end if;

         return Config.Heaters (Heater).Thermistor;
      end Assigned_Thermistor;

      function Get_Heater_Parameters (Heater : Heater_Name) return Heater_Parameters is
      begin
         return To_Heater_Parameters (Config.Heaters (Heater), Heater, Inverted);
      end Get_Heater_Parameters;

      function Build_Tuning_Run
        (Heater : Heater_Name;
         Kind   : Tuning_Kind;
         Target : Temperature;
         Cycles : Positive;
         Rule   : Tuning.PID_Tuning_Rule) return Heater_Tuning_Run
      is
         Junk                        : Dummy_Type := Validate_Target (Heater, Target);
         Heater_Config               : User_Config_Heater renames Config.Heaters (Heater);
         Thermistors_Module_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
           Thermistors_Module.Module_Instance_Interface'Class (Thermistors_Module_Instance_Ref.Get.Element.all);
         Thermistor_Maximum          : constant Temperature :=
           Thermistors_Module_Instance.Get_Thermistor_Parameters (Heater_Config.Thermistor).Maximum_Temperature;
         Self_Ref_Strong             : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Tuned_Path                  : constant Prunt.Config.Config_Data_Paths.Vector :=
           (case Kind is
              when PID_Tuning   => My_Config_Paths.Root.Heaters (Heater).Control_Method.PID.Path.Path,
              when Model_Tuning => My_Config_Paths.Root.Heaters (Heater).Control_Method.MPC.Path.Path);
      begin
         if Heater_Hardware (Heater).Set_Program_Input = null or else Heater_Hardware (Heater).Get_Duty_Cycle = null
         then
            raise Gcode_Bad_Inputs_Error with "This board can not run heater tuning.";
         end if;

         case Kind is
            when PID_Tuning   =>
               if Heater_Config.Control_Method.Kind /= PID then
                  raise Gcode_Bad_Inputs_Error
                    with "Set heater " & Heater'Image & "'s control method to PID before tuning it with M303.";
               end if;

            when Model_Tuning =>
               if Heater_Config.Control_Method.Kind /= MPC then
                  raise Gcode_Bad_Inputs_Error
                    with "Set heater " & Heater'Image & "'s control method to MPC before tuning it with M306 T.";
               end if;
         end case;

         if Prunt.Config.Is_Overridden (Config_Data, Tuned_Path) then
            raise Gcode_Bad_Inputs_Error with "This heater's settings are fixed by the board and can not be tuned.";
         end if;

         Self_Ref_Strong.Set (Self_Ref);
         return
            Result : Heater_Tuning_Run :=
              (Module_Instance_Ref             => Self_Ref_Strong,
               Thermistors_Module_Instance_Ref => Thermistors_Module_Instance_Ref,
               Fans_Module_Instance_Ref        => Fans_Module_Instance_Ref,
               Current_Targets                 => Current_Targets,
               Target_Status                   => Target_Status_Setters (Heater),
               Heater                          => Heater,
               Assigned_Thermistor             => Heater_Config.Thermistor,
               Safety                          =>
                 (Kind                       => Program_Kind,
                  Safe_Below                 => Heater_Config.Safe_Below,
                  Check_Max_Cumulative_Error => Heater_Config.Check_Maximum_Cumulative_Error,
                  Check_Gain_Time            => Heater_Config.Check_Gain_Time,
                  Check_Minimum_Gain         => Heater_Config.Check_Minimum_Gain,
                  Check_Hysteresis           => Heater_Config.Check_Hysteresis,
                  Program                    => Control.Fixed_Duty_Program),
               Kind                            => Kind,
               Target                          => Target,
               Maximum_Temperature             =>
                 Temperature'Min (Thermistor_Maximum, Target + (if Kind = PID_Tuning then 20.0 else 25.0) * celsius),
               Cycles                          => Cycles,
               Rule                            => Rule,
               Fan_Count                       => 0,
               Fans                            => [others => Fan_Name'First],
               Ambient_From_Thermistor         => False,
               Ambient_Thermistor              => Thermistor_Name'First,
               Ambient_Value                   => 25.0 * celsius,
               Model_Base                      => <>)
         do
            if Kind = Model_Tuning then
               declare
                  Model : User_Config_Heater_MPC renames Heater_Config.Control_Method.MPC;
               begin
                  Result.Model_Base := MPC_Settings_For (Heater_Config);
                  for F in Fan_Name loop
                     if Model.Fans (F).Kind = Cools_Heater then
                        Result.Fan_Count := Result.Fan_Count + 1;
                        Result.Fans (Tuning.Fan_Index (Result.Fan_Count)) := F;
                     end if;
                  end loop;
                  case Model.Ambient.Kind is
                     when Fixed_Temperature =>
                        Result.Ambient_Value := Model.Ambient.Room_Temperature;

                     when Thermistor        =>
                        Result.Ambient_From_Thermistor := True;
                        Result.Ambient_Thermistor := Model.Ambient.Ambient_Thermistor;
                  end case;
               end;
            end if;
         end return;
      end Build_Tuning_Run;

      procedure Store_Heater_Config (Heater : Heater_Name; Path : Prunt.Config.Config_Data_Paths.Vector);
      --  Write the heater's settings below Path into the configuration that M500 saves, and load its new control.

      procedure Store_Heater_Config (Heater : Heater_Name; Path : Prunt.Config.Config_Data_Paths.Vector) is
         Changed_Data : Prunt.Config.Config_Data := Prunt.Config.Restrict_Writes (Config_Data, [Path]);
      begin
         --  Changed_Data shares its store with Config_Data, so the writes take effect although this copy is never read
         --  again.
         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         My_Config_Conversions.User_Config_To_Config_Data (Changed_Data, Config);
         pragma Warnings (On, "*modified by call, but value might not be referenced");
         Restore_Control (Heater);
      end Store_Heater_Config;

      procedure Apply_Tuned_PID (Heater : Heater_Name; Gains : Tuning.PID_Gains) is
      begin
         Config.Heaters (Heater).Control_Method.PID.Proportional_Scale := Gains.Proportional_Scale * celsius;
         Config.Heaters (Heater).Control_Method.PID.Integral_Scale := Gains.Integral_Scale * celsius * s;
         Config.Heaters (Heater).Control_Method.PID.Derivative_Scale := Gains.Derivative_Scale * celsius / s;
         Store_Heater_Config (Heater, My_Config_Paths.Root.Heaters (Heater).Control_Method.PID.Path.Path);
      end Apply_Tuned_PID;

      procedure Apply_Tuned_Model (Heater : Heater_Name; Model : Tuning.Fitted_Model) is
         Settings : User_Config_Heater_MPC := Config.Heaters (Heater).Control_Method.MPC;
         Next     : Natural := 0;
      begin
         Settings.Block_Heat_Capacity := Model.Block_Heat_Capacity;
         Settings.Sensor_Responsiveness := Model.Sensor_Responsiveness;
         Settings.Ambient_Transfer := Model.Ambient_Transfer;
         for F in Fan_Name loop
            if Settings.Fans (F).Kind = Cools_Heater then
               Next := Next + 1;
               declare
                  Curve : Control.Fan_Curve renames Model.Fans (Tuning.Fan_Index (Next));
                  Zero  : constant Thermal_Conductance := 0.0 * watt / celsius;
               begin
                  --  A noisy measurement can make a weak fan's extra loss slightly negative, which the setting can not
                  --  hold.
                  Settings.Fans (F) :=
                    (Kind            => Cools_Heater,
                     Transfer_At_25  => Thermal_Conductance'Max (Zero, Curve (1)),
                     Transfer_At_50  => Thermal_Conductance'Max (Zero, Curve (2)),
                     Transfer_At_75  => Thermal_Conductance'Max (Zero, Curve (3)),
                     Transfer_At_100 => Thermal_Conductance'Max (Zero, Curve (4)));
               end;
            end if;
         end loop;
         Config.Heaters (Heater).Control_Method.MPC := Settings;
         Store_Heater_Config (Heater, My_Config_Paths.Root.Heaters (Heater).Control_Method.MPC.Path.Path);
      end Apply_Tuned_Model;

      procedure Restore_Control (Heater : Heater_Name) is
      begin
         Heater_Hardware (Heater).Reconfigure
           (Heater,
            To_Heater_Parameters (Config.Heaters (Heater), Heater, Inverted),
            Config.Heaters (Heater).Thermistor);
      end Restore_Control;

      function Heater_For_Index (E : Dimensionless) return Heater_Name is
      begin
         if E = 0.0 then
            return Get_Default_Heater (Config.Gcode_Defaults.Hotend, "hotend");
         elsif E = -1.0 then
            return Get_Default_Heater (Config.Gcode_Defaults.Bed, "bed");
         elsif E = -2.0 then
            return Get_Default_Heater (Config.Gcode_Defaults.Chamber, "chamber");
         else
            raise Gcode_Bad_Inputs_Error with "E must be 0 for the hotend, -1 for the bed or -2 for the chamber.";
         end if;
      end Heater_For_Index;

      function Get_Config return User_Config is
      begin
         return Config;
      end Get_Config;
   end Module_Instance;

   overriding
   function Describe_Block_End (This : Heater_Tuning_Run) return Block_End_Description
   is ((Reason           => "Tuning heater " & (+This.Heater'Image),
        Unknown_Duration => True,
        Known_Duration   => 0.0 * s,
        Ends_Run         => False));

   overriding
   procedure Process_After_Block (This : Heater_Tuning_Run; Context : Block_End_Context'Class) is
      Instance    : Module_Instance renames Module_Instance (This.Module_Instance_Ref.Get.Element.all);
      Thermistors : Thermistors_Module.Module_Instance_Interface'Class renames
        Thermistors_Module.Module_Instance_Interface'Class (This.Thermistors_Module_Instance_Ref.Get.Element.all);
      Heater      : constant Heater_Name := This.Heater;
      Hardware    : My_Controller_Generic_Types.Heater_Hardware_Parameters renames Heater_Hardware (Heater);
      Start_Time  : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
      Period      : constant Ada.Real_Time.Time_Span :=
        Ada.Real_Time.To_Time_Span (Duration (Hardware.Control_Period / s));
      Next_Sample : Ada.Real_Time.Time := Start_Time;
      Model_Tuner : Tuning.MPC_Tuner;
      PID_Tuner   : Tuning.Relay_Tuner;
      Command     : Tuning.Tuner_Command;

      procedure Apply (Command : Tuning.Tuner_Command);
      --  Do on the hardware what the tuner asks.

      procedure Set_Fans (Duty : PWM_Scale);

      procedure Clean_Up;
      --  Leave the heater off with its configured control and its fans off.

      procedure Apply (Command : Tuning.Tuner_Command) is
      begin
         if Command.Set_Program then
            Hardware.Reconfigure
              (Heater, (This.Safety with delta Program => Command.Program), This.Assigned_Thermistor);
         end if;
         if Command.Set_Channels then
            Hardware.Set_Program_Input (Heater, Control.Duty_Channel, Command.Duty, 0);
            Hardware.Set_Program_Input (Heater, Control.Relay_Amplitude_Channel, Command.Amplitude, 0);
         end if;
         if Command.Set_Target then
            Write_Queued_Target (This.Current_Targets, Heater, Command.Target, This.Target_Status);
         end if;
         if Command.Set_Fans then
            for I in 1 .. This.Fan_Count loop
               Fans_Module.Set_Fan_Duty_Cycle_Now
                 (This.Fans_Module_Instance_Ref,
                  This.Fans (Tuning.Fan_Index (I)),
                  PWM_Scale'Max (0.0, PWM_Scale'Min (1.0, Command.Fans (Tuning.Fan_Index (I)))));
            end loop;
         end if;
         if not Command.Message.Is_Empty then
            Context.Log (Command.Message);
         end if;
      end Apply;

      procedure Set_Fans (Duty : PWM_Scale) is
      begin
         for I in 1 .. This.Fan_Count loop
            Fans_Module.Set_Fan_Duty_Cycle_Now (This.Fans_Module_Instance_Ref, This.Fans (Tuning.Fan_Index (I)), Duty);
         end loop;
      end Set_Fans;

      procedure Clean_Up is
      begin
         Write_Queued_Target (This.Current_Targets, Heater, 0.0 * celsius, This.Target_Status);
         Instance.Restore_Control (Heater);
         Set_Fans (0.0);
         Instance.Clear_Blocking_Tracker;
      end Clean_Up;
   begin
      Instance.Set_Blocking_Tracker ("Tuning heater " & (+Heater'Image) & ".");

      declare
         Ambient : constant Temperature :=
           (if This.Ambient_From_Thermistor
            then Thermistors.Get_Temperature (This.Ambient_Thermistor, Requires_Fresh => True)
            else This.Ambient_Value);
      begin
         case This.Kind is
            when Model_Tuning =>
               Tuning.Start
                 (Model_Tuner,
                  (Target              => This.Target,
                   Heater_Power        => This.Model_Base.Heater_Power,
                   Ambient             => Ambient,
                   Maximum_Temperature => This.Maximum_Temperature,
                   Fan_Count           => This.Fan_Count,
                   Period              => Hardware.Control_Period,
                   Base                => This.Model_Base));

            when PID_Tuning   =>
               declare
                  Measured : constant Temperature :=
                    Thermistors.Get_Temperature (This.Assigned_Thermistor, Requires_Fresh => True);
               begin
                  --  The relay's static gain is the rise per duty above where the heater starts, which is the room
                  --  temperature only when it starts cold.
                  Tuning.Start
                    (PID_Tuner,
                     (Target              => This.Target,
                      Ambient             => (if Measured < 40.0 * celsius then Measured else 25.0 * celsius),
                      Maximum_Temperature => This.Maximum_Temperature,
                      Cycles              => This.Cycles,
                      others              => <>));
               end;
         end case;
      end;

      loop
         declare
            Sample : constant Tuning.Tuning_Sample :=
              (At_Time  => Dimensionless (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Start_Time)) * s,
               Measured => Thermistors.Get_Temperature (This.Assigned_Thermistor, Requires_Fresh => True),
               Duty     => Hardware.Get_Duty_Cycle (Heater, Requires_Fresh => True));
         begin
            case This.Kind is
               when Model_Tuning =>
                  Model_Tuner.Step (Sample, Command);

               when PID_Tuning   =>
                  PID_Tuner.Step (Sample, Command);
            end case;
         end;
         Apply (Command);
         exit when Command.Finished;

         if Context.Cancellation_Is_Active then
            Context.Log ("Stopped tuning heater " & (+Heater'Image) & " because G-code was cancelled.");
            Clean_Up;
            return;
         end if;

         Next_Sample := Next_Sample + Period;
         delay until Next_Sample;
      end loop;

      if not Command.Failed then
         case This.Kind is
            when Model_Tuning =>
               Instance.Apply_Tuned_Model (Heater, Model_Tuner.Result);
               Context.Log ("Applied the new model to heater " & (+Heater'Image) & ". Send M500 to save it.");

            when PID_Tuning   =>
               declare
                  Result : constant Tuning.Relay_Result := PID_Tuner.Result;
               begin
                  for Rule in Tuning.PID_Tuning_Rule loop
                     if Result.Gains (Rule).Available then
                        Context.Log
                          (+(Rule'Image
                             & ": Kp"
                             & Dimensionless'Image (Result.Gains (Rule).Proportional_Scale * celsius)
                             & ", Ki"
                             & Dimensionless'Image (Result.Gains (Rule).Integral_Scale * celsius * s)
                             & ", Kd"
                             & Dimensionless'Image (Result.Gains (Rule).Derivative_Scale * celsius / s)
                             & (if Rule = This.Rule then " (applied)" else "")));
                     end if;
                  end loop;

                  if Result.Gains (This.Rule).Available then
                     Instance.Apply_Tuned_PID (Heater, Result.Gains (This.Rule));
                     Context.Log ("Applied the new gains to heater " & (+Heater'Image) & ". Send M500 to save them.");
                  else
                     Context.Log
                       (+("The "
                          & This.Rule'Image
                          & " rule needs a model that this test could not give, so the "
                          & "gains were not changed. Run M303 again with another rule."));
                  end if;
               end;
         end case;
      end if;

      Clean_Up;
   exception
      when others =>
         begin
            Clean_Up;
         exception
            when others =>
               null;
         end;
         raise;
   end Process_After_Block;

   procedure Set_Live_Heater_Target
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Heater : Heater_Name; Target : Temperature)
   is
      This          : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Lock          : Live_Target_Lock.Lock_Holder := Live_Target_Lock.Lock;
      pragma Unreferenced (Lock);
      Target_Status : Status_Manager.Lock_Free_Dimensionless_Setter;
      Written       : Recorded_Heater_Target;
   begin
      This.Prepare_Live_Target (Heater, Target, Target_Status);
      This.Record_Live_Target (Heater, Target, Written);

      --  As Heater_Target_Command.Process sets a queued target, outside the module's lock. A queued target that the
      --  step generator sets at the same time can reach the hardware before this one and be recorded after it, so
      --  once no queued target is being set, set the latest recorded target again until none was recorded meanwhile.
      --  The hardware and the status then show the target recorded last.
      loop
         Heater_Hardware (Heater).Set_Temperature (Heater, Written.Target);
         Target_Status.Set_Value (Written.Target / celsius);

         while Queued_Write_In_Progress (Heater) loop
            delay 0.001;
         end loop;

         declare
            Latest : constant Recorded_Heater_Target := This.Recorded_Target (Heater);
         begin
            exit when Latest.Generation = Written.Generation;
            Written := Latest;
         end;
      end loop;
   end Set_Live_Heater_Target;

   procedure Set_Hotend_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Hotend, "hotend");
   begin
      Validate_Tool_Zero (T);
      Planner.Add_Corner_Data (This.Build_Target_Command (Heater, S * celsius));
      This.Record_Planned_Target (Heater, S * celsius);
   end Set_Hotend_Temperature;

   procedure Wait_For_Hotend_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Hotend, "hotend");
   begin
      Validate_Tool_Zero (T);
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => S * celsius,
            Wait_Only_If_Heating => True,
            Ramp_Duration        => 0.0,
            Ramp_Only_If_Heating => True));
      This.Record_Planned_Target (Heater, S * celsius);
   end Wait_For_Hotend_Temperature_Heat;

   procedure Wait_For_Hotend_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Hotend, "hotend");
   begin
      Validate_Tool_Zero (T);
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => R * celsius,
            Wait_Only_If_Heating => False,
            Ramp_Duration        => 0.0,
            Ramp_Only_If_Heating => True));
      This.Record_Planned_Target (Heater, R * celsius);
   end Wait_For_Hotend_Temperature_Heat_Or_Cool;

   procedure Set_Bed_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Bed, "bed");
   begin
      Planner.Add_Corner_Data (This.Build_Target_Command (Heater, S * celsius));
      This.Record_Planned_Target (Heater, S * celsius);
   end Set_Bed_Temperature;

   procedure Set_Chamber_Temperature
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Chamber, "chamber");
   begin
      Planner.Add_Corner_Data (This.Build_Target_Command (Heater, S * celsius));
      This.Record_Planned_Target (Heater, S * celsius);
   end Set_Chamber_Temperature;

   function Ramp_Duration_Parameter (T : Dimensionless) return Duration is
   begin
      --  Release builds do not range check the conversion below, where a T above Duration'Last gives a garbage
      --  Duration (Duration'First on x86-64) instead of raising. Dimensionless (Duration'Last) rounds up to the
      --  nearest Dimensionless above Duration'Last, hence >= rather than >. The conversion truncates, so the lower
      --  bound keeps the result nonzero.
      if T < 0.0 then
         raise Gcode_Bad_Inputs_Error with "The T parameter must not be less than 0.";
      elsif T = 0.0 then
         return 0.0;
      elsif T < Dimensionless (Duration'Small) then
         raise Gcode_Bad_Inputs_Error
           with "The T parameter must be 0 or at least" & Duration'Image (Duration'Small) & ".";
      elsif T >= Dimensionless (Duration'Last) then
         raise Gcode_Bad_Inputs_Error with "The T parameter must be less than" & Duration'Last'Image & ".";
      end if;

      return Duration (T);
   end Ramp_Duration_Parameter;

   procedure Wait_For_Bed_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      T        : Dimensionless := 0.0)
   is
      This          : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config        : constant User_Config := This.Get_Config;
      Heater        : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Bed, "bed");
      Ramp_Duration : constant Duration := Ramp_Duration_Parameter (T);
   begin
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => S * celsius,
            Wait_Only_If_Heating => True,
            Ramp_Duration        => Ramp_Duration,
            Ramp_Only_If_Heating => True));
      This.Record_Planned_Target (Heater, S * celsius);
   end Wait_For_Bed_Temperature_Heat;

   procedure Wait_For_Bed_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Dimensionless;
      T        : Dimensionless := 0.0)
   is
      This          : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config        : constant User_Config := This.Get_Config;
      Heater        : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Bed, "bed");
      Ramp_Duration : constant Duration := Ramp_Duration_Parameter (T);
   begin
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => R * celsius,
            Wait_Only_If_Heating => False,
            Ramp_Duration        => Ramp_Duration,
            Ramp_Only_If_Heating => False));
      This.Record_Planned_Target (Heater, R * celsius);
   end Wait_For_Bed_Temperature_Heat_Or_Cool;

   procedure Wait_For_Chamber_Temperature_Heat
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Chamber, "chamber");
   begin
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => S * celsius,
            Wait_Only_If_Heating => True,
            Ramp_Duration        => 0.0,
            Ramp_Only_If_Heating => False));
      This.Record_Planned_Target (Heater, S * celsius);
   end Wait_For_Chamber_Temperature_Heat;

   procedure Wait_For_Chamber_Temperature_Heat_Or_Cool
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; R : Dimensionless)
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Config : constant User_Config := This.Get_Config;
      Heater : constant Heater_Name := This.Get_Default_Heater (Config.Gcode_Defaults.Chamber, "chamber");
   begin
      Planner.Flush
        (This.Build_Temperature_Wait
           (Heater               => Heater,
            Target               => R * celsius,
            Wait_Only_If_Heating => False,
            Ramp_Duration        => 0.0,
            Ramp_Only_If_Heating => False));
      This.Record_Planned_Target (Heater, R * celsius);
   end Wait_For_Chamber_Temperature_Heat_Or_Cool;

   procedure Tune_PID
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      E        : Dimensionless := 0.0;
      C        : Gcode_Arguments.Argument_Integer := 5;
      R        : Virtual_String := "Ziegler_Nichols")
   is
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Heater : constant Heater_Name := This.Heater_For_Index (E);
      Rule   : Tuning.PID_Tuning_Rule;
   begin
      begin
         Rule := Tuning.PID_Tuning_Rule'Value (VSS.Strings.Conversions.To_UTF_8_String (R));
      exception
         when Constraint_Error =>
            raise Gcode_Bad_Inputs_Error
              with
                "R must be ""Ziegler_Nichols"", ""Some_Overshoot"", ""No_Overshoot"", ""Tyreus_Luyben"" or "
                & """Cohen_Coon"".";
      end;

      if C < 3 or else C > 100 then
         raise Gcode_Bad_Inputs_Error with "C must be from 3 to 100.";
      end if;

      Planner.Flush (This.Build_Tuning_Run (Heater, PID_Tuning, S * celsius, Positive (C), Rule));
      This.Record_Planned_Target (Heater, 0.0 * celsius);
   end Tune_PID;

   procedure Tune_Model
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      T        : Gcode_No_Value;
      S        : Dimensionless := 200.0;
      E        : Dimensionless := 0.0)
   is
      pragma Unreferenced (T);
      This   : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      Heater : constant Heater_Name := This.Heater_For_Index (E);
   begin
      Planner.Flush (This.Build_Tuning_Run (Heater, Model_Tuning, S * celsius, 5, Tuning.Ziegler_Nichols));
      This.Record_Planned_Target (Heater, 0.0 * celsius);
   end Tune_Model;

end Prunt.Default_Modules.Heaters;
