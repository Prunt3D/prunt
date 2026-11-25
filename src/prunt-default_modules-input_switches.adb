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

with Prunt.Default_Modules.Input_Switches.Status_Keys;

package body Prunt.Default_Modules.Input_Switches is

   pragma Extensions_Allowed (On);

   package My_Status_Keys is new Status_Keys;

   function Switch_Is_Triggered (Config : User_Config; Switch : Input_Switch_Name) return Boolean is
   begin
      return
        (if Config.Switches (Switch).Kind = Normally_Closed
         then not Input_Switch_Hardware (Switch).Get_State (Switch)
         else Input_Switch_Hardware (Switch).Get_State (Switch));
   end Switch_Is_Triggered;

   overriding
   procedure Process_After_Block (This : Endstop_Report_Event; Context : Block_End_Context'Class) is
      Found_Enabled_Switch : Boolean := False;
   begin
      Context.Wait_For_Idle;

      Context.Log ("Input switch status:");

      for Switch in Input_Switch_Name loop
         if This.Config.Switches (Switch).Enabled then
            Found_Enabled_Switch := True;
            Context.Log
              (+(Switch'Image
                 & ": "
                 & (if Switch_Is_Triggered (This.Config, Switch) then "Triggered" else "Not triggered")));
         end if;
      end loop;

      if not Found_Enabled_Switch then
         Context.Log ("No input switches are enabled.");
      end if;
   end Process_After_Block;

   function Create
     (Parsed_Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter)
      return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Parsed_Config, Status_Emitter);
      end return;
   end Create;

   task body Status_Updater is
      Config_Ref    : User_Config;
      Status_Ref    : Status_Manager.Status_Emitter;
      Stop_Received : Boolean := False;
   begin
      select
         accept Stop;
         Stop_Received := True;
      or
         accept Start (Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter) do
            Config_Ref := Config;
            Status_Ref := Status_Emitter;
         end Start;
      end select;

      while not Stop_Received loop
         select
            accept Stop;
            Stop_Received := True;
         or
            delay Status_Report_Period;

            for S in Input_Switch_Name loop
               Status_Ref.Set_Value (My_Status_Keys.Triggered (S), Switch_Is_Triggered (Config_Ref, S));
            end loop;
         end select;
      end loop;
   end Status_Updater;

   overriding
   procedure Finalize (Object : in out Status_Updater_Wrapper) is
   begin
      select
         Object.Updater.Stop;
      or
         delay Worker_Stop_Timeout;
         Abandon_Worker ("The input switch status updater");
      end select;
   exception
      when Tasking_Error =>
         --  A failed switch state read, such as a Hardware_Communication_Error, has already terminated the updater and
         --  was reported by the task termination handler. Release must still succeed so the controller can reset the
         --  hardware.
         null;
   end Finalize;

   protected body Module_Instance is
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter) is
         function Make_Updater_Task return Status_Updater_Wrapper;

         function Make_Updater_Task return Status_Updater_Wrapper is
         begin
            return Result : Status_Updater_Wrapper;
         end Make_Updater_Task;
      begin
         Config := Config_In;
         Status_Emitter := Status_Emitter_In;
         Updater.Set (Make_Updater_Task'Access);
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Self_Ref_In, Planner);
      begin
         Updater.Get.Updater.Start (Config, Status_Emitter);
      end Start;

      function Switch_Is_Enabled_In_Config (Switch : Input_Switch_Name) return Boolean is
      begin
         return Config.Switches (Switch).Enabled;
      end Switch_Is_Enabled_In_Config;

      function Switch_Is_Normally_Closed (Switch : Input_Switch_Name) return Boolean is
      begin
         return Config.Switches (Switch).Kind = Normally_Closed;
      end Switch_Is_Normally_Closed;

      function Get_Config return User_Config is
      begin
         return Config;
      end Get_Config;
   end Module_Instance;

   procedure Report_Endstop_States (This : Module_Instance; Planner : Planner_Interface'Class) is
   begin
      Planner.Flush (Endstop_Report_Event'(Config => This.Get_Config));
   end Report_Endstop_States;

end Prunt.Default_Modules.Input_Switches;
