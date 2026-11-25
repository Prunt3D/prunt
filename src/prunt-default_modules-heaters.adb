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

with Prunt.Thermistors;

with Prunt.Default_Modules.Heaters.Config_Paths;
with Prunt.Generic_Lock;

package body Prunt.Default_Modules.Heaters is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;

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

   function To_Heater_Parameters (Config : User_Config_Heater) return Heater_Parameters is
   begin
      if Config.Kind = Disabled then
         return (Kind => Disabled_Kind);
      end if;

      case Config.Control_Method.Kind is
         when PID       =>
            return
              (Kind                       => PID_Kind,
               Safe_Below                 => Config.Safe_Below,
               Check_Max_Cumulative_Error => Config.Check_Maximum_Cumulative_Error,
               Check_Gain_Time            => Config.Check_Gain_Time,
               Check_Minimum_Gain         => Config.Check_Minimum_Gain,
               Check_Hysteresis           => Config.Check_Hysteresis,
               Proportional_Scale         => Config.Control_Method.PID.Proportional_Scale,
               Integral_Scale             => Config.Control_Method.PID.Integral_Scale,
               Derivative_Scale           => Config.Control_Method.PID.Derivative_Scale);

         when Bang_Bang =>
            return
              (Kind                       => Bang_Bang_Kind,
               Safe_Below                 => Config.Safe_Below,
               Check_Max_Cumulative_Error => Config.Check_Maximum_Cumulative_Error,
               Check_Gain_Time            => Config.Check_Gain_Time,
               Check_Minimum_Gain         => Config.Check_Minimum_Gain,
               Check_Hysteresis           => Config.Check_Hysteresis,
               Bang_Bang_Hysteresis       => Config.Control_Method.Bang_Bang.Hysteresis);
      end case;
   end To_Heater_Parameters;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class is
   begin
      return
        Config.Versioned_Config_Schema'
          (Version => 1, Module_Instance_Tag => Module_Instance'Tag, Top_Level_Items => Build_Schema);
   end Config_Schema;

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map is
      pragma Unreferenced (This);

      Result   : Status_Manager.Status_Group_Maps.Map :=
        ["Target"     =>
           [for H in Heater_Name use+H'Image =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "°C",
               Description => "Requested target temperature of heater " & (+H'Image),
               Condition   => "")],
         "Thermistor" =>
           [for H in Heater_Name use+H'Image =>
              (Kind        => Status_Manager.String_Kind,
               Unit        => "",
               Description =>
                 "Thermistor that heater "
                 & (+H'Image)
                 & " is controlled by in the running configuration, or empty if the heater is disabled. A saved "
                 & "change to the configuration only shows here once the server restarts with it.",
               Condition   => "")]];
      Currents : Status_Manager.Status_Value_Maps.Map;
   begin
      for H in Heater_Name loop
         if Heater_Hardware (H).Get_Current /= null then
            Currents.Insert
              (+H'Image,
               (Kind        => Status_Manager.Real_Kind,
                Unit        => "A",
                Description =>
                  "Last measured load current of heater "
                  & (+H'Image)
                  & ". Reported even when disabled; the hardware may average measurements over time.",
                Condition   => ""));
         end if;
      end loop;
      if not Currents.Is_Empty then
         Result.Insert ("Current", Currents);
      end if;
      return Result;
   end Status_Schema;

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

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      pragma Unreferenced (This);

      Parsed_Config                        : constant User_Config := Config_Data_To_User_Config (Config_Data);
      Thermistors_Module_Instance_Ref      : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Thermistors_Module.Module_Instance'Tag);
      Blocking_Tracker_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Blocking_Tracker_Module.Module_Instance'Tag);
   begin
      return Result : Module_Instance do
         declare
            Thermistors_Module_Instance : Thermistors_Module.Module_Instance_Interface'Class renames
              Thermistors_Module.Module_Instance_Interface'Class (Thermistors_Module_Instance_Ref.Get.Element.all);
         begin
            Result.Initialize
              (Parsed_Config, Status_Emitter, Thermistors_Module_Instance_Ref, Blocking_Tracker_Module_Instance_Ref);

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
   end Initialize;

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
      Status_Setters : Heater_Current_Status_Setters;
      Stopped        : Boolean := False;
   begin
      select
         accept Stop;
         Stopped := True;
      or
         accept Start (Setters : Heater_Current_Status_Setters) do
            Status_Setters := Setters;
         end Start;
      end select;

      while not Stopped loop
         for H in Heater_Name loop
            if Heater_Hardware (H).Get_Current /= null then
               Status_Setters (H).Set_Value (Heater_Hardware (H).Get_Current (H, Requires_Fresh => False) / amp);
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
            Abandon_Worker ("The heater current reporter");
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
         Status_Emitter_In                   : Status_Manager.Status_Emitter;
         Thermistors_Module_Instance_In      : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Blocking_Tracker_Module_Instance_In : My_Modules.Module_Instance_Shared_Pointers.Ref)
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
            Target_Status_Setters (H) := Status_Emitter_In.Get_Lock_Free_Setter ("Target", +H'Image);
            if Heater_Hardware (H).Get_Current /= null then
               Current_Status_Setters (H) := Status_Emitter_In.Get_Lock_Free_Setter ("Current", +H'Image);
            end if;
         end loop;
         if (for some H in Heater_Name => Heater_Hardware (H).Get_Current /= null) then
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
                  To_Heater_Parameters (Config.Heaters (H)),
                  (if Config.Heaters (H).Kind = Disabled
                   then Thermistor_Name'First
                   else Config.Heaters (H).Thermistor));
               Heater_Hardware (H).Set_Temperature (H, Min_Temp);
               Target_Status_Setters (H).Set_Value (Min_Temp / celsius);
               --  The status page pairs each heater with this thermistor rather than the one in the saved
               --  configuration, which can differ until the next restart. The status collection outlives this
               --  instance, so a disabled heater has to clear the thermistor an earlier run published.
               Status_Emitter.Set_Value
                 ("Thermistor",
                  +H'Image,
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
            Current_Reporting.Get.Reporter.Start (Current_Status_Setters);
         end if;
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
         return To_Heater_Parameters (Config.Heaters (Heater));
      end Get_Heater_Parameters;

      function Get_Config return User_Config is
      begin
         return Config;
      end Get_Config;
   end Module_Instance;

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

end Prunt.Default_Modules.Heaters;
