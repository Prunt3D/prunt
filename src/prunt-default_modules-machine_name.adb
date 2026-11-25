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

with Prunt.Default_Modules.Machine_Name.Config_Paths;

package body Prunt.Default_Modules.Machine_Name is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;

   function Build_Schema return Config.Config_Property_Maps.Map is separate;

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config is separate;

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config) is separate;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class is
   begin
      return
        Config.Versioned_Config_Schema'
          (Version => 1, Module_Instance_Tag => Module_Instance'Tag, Top_Level_Items => Build_Schema);
   end Config_Schema;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector is separate;

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map is
      pragma Unreferenced (This);
   begin
      return
        ["Identity" =>
           ["Machine name" =>
              (Kind        => Status_Manager.String_Kind,
               Unit        => "",
               Description => "Current machine name.",
               Condition   => "")]];
   end Status_Schema;

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier) is separate;

   overriding
   procedure Process_After_Block (This : Machine_Name_Update; Context : Block_End_Context'Class) is
      pragma Unreferenced (Context);
   begin
      Module_Instance (This.Module_Instance_Ref.Get.Element.all).Apply_Runtime_Name (This.Name);
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Machine_Name_Report_Event; Context : Block_End_Context'Class) is
   begin
      Context.Log ("Machine name: " & Module_Instance (This.Module_Instance_Ref.Get.Element.all).Get_Current_Name);
   end Process_After_Block;

   function Mismatch_Message (Expected_Name, Current_Name : Virtual_String) return Virtual_String
   is ("Expected machine name """ & Expected_Name & """ but current machine name is """ & Current_Name & """.");
   --  Explain why M16 stops the machine.

   Cancellation_Poll_Period : constant Duration := 0.01;
   --  How often a failed machine-name check looks for the controller to start stopping the machine.

   overriding
   procedure Process_After_Block (This : Machine_Name_Check; Context : Block_End_Context'Class) is
      --  Block ends run in order on the step generator's task, so every M550 before this line has changed the name.
      Current_Name : constant Virtual_String :=
        Module_Instance (This.Module_Instance_Ref.Get.Element.all).Get_Current_Name;
   begin
      if This.Expected_Name = Current_Name then
         return;
      end if;

      --  Report the error once the printer has reached this line, and log it with the line, which the error does not
      --  name.
      Context.Wait_For_Idle;
      Context.Log (Mismatch_Message (This.Expected_Name, Current_Name));
      begin
         raise Machine_Name_Mismatch_Error
           with Conversions.To_UTF_8_String (Mismatch_Message (This.Expected_Name, Current_Name));
      exception
         when E : Machine_Name_Mismatch_Error =>
            Report_Recoverable_Error (E);
      end;

      --  The error only asks the controller to stop the machine, which it starts by cancelling G-code, and the step
      --  generator would run the next block if this returned first.
      while not Context.Cancellation_Is_Active loop
         delay Cancellation_Poll_Period;
      end loop;
   end Process_After_Block;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      pragma Unreferenced (This, Report_Config_Error);

      Parsed_Config                     : constant User_Config := Config_Data_To_User_Config (Config_Data);
      Config_Saving_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Config_Saving_Module.Module_Instance'Tag);
      Config_Saver                      : Config_Saving_Module.Config_Saver'Class renames
        Config_Saving_Module.Config_Saver'Class (Config_Saving_Module_Instance_Ref.Get.Element.all);
   begin
      return Result : Module_Instance do
         Config_Saver.Register_For_Saving (Config_Data);
         Result.Initialize (Parsed_Config, Config_Data, Status_Emitter);
      end return;
   end Initialize;

   protected body Module_Instance is
      procedure Initialize
        (Config_In         : User_Config;
         Config_Data_In    : Prunt.Config.Config_Data;
         Status_Emitter_In : Status_Manager.Status_Emitter) is
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
         Status_Emitter := Status_Emitter_In;
         Status_Emitter.Set_Value ("Identity", "Machine name", Config.Machine_Name.Name);
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class) is
      begin
         pragma Unreferenced (Planner);
         Self_Ref := Self_Ref_In;
      end Start;

      procedure Apply_Runtime_Name (Value : Virtual_String) is
      begin
         Config.Machine_Name.Name := Value;
         User_Config_To_Config_Data (Config_Data, Config);
         Status_Emitter.Set_Value ("Identity", "Machine name", Config.Machine_Name.Name);
      end Apply_Runtime_Name;

      function Get_Current_Name return Virtual_String is
      begin
         return Config.Machine_Name.Name;
      end Get_Current_Name;

      function Name_Is_Overridden return Boolean is
      begin
         return Prunt.Config.Is_Overridden (Config_Data, My_Config_Paths.Root.Machine_Name.Name.Path);
      end Name_Is_Overridden;

      function Capture_Estimation_State return Estimation_State'Class is
      begin
         return Machine_Name_Estimation_State'(Name => Config.Machine_Name.Name);
      end Capture_Estimation_State;

      procedure Restore_Estimation_State (State : Estimation_State'Class; Planner : Planner_Interface'Class) is
         pragma Unreferenced (Planner);
      begin
         Set_Estimated_Name (Machine_Name_Estimation_State (State).Name);
      end Restore_Estimation_State;

      procedure Set_Estimated_Name (Value : Virtual_String) is
      begin
         Config.Machine_Name.Name := Value;
      end Set_Estimated_Name;
   end Module_Instance;

   procedure Expected_Printer_Check
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String) is
   begin
      if Planner.Is_Estimate then
         --  The block end never runs on an estimation instance, which takes each M550's name as it is dispatched, so
         --  the name here is the one the check would see on the machine. The estimate then ends the file at this line.
         declare
            Current_Name : constant Virtual_String := This.Get_Current_Name;
         begin
            if P /= Current_Name then
               raise Machine_Name_Mismatch_Error with Conversions.To_UTF_8_String (Mismatch_Message (P, Current_Name));
            end if;
         end;
      end if;

      Planner.Flush (Machine_Name_Check'(Module_Instance_Ref => Self_Ref, Expected_Name => P));
   end Expected_Printer_Check;

   procedure Set_Machine_Name
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String) is
   begin
      --  Applying the name at the end of the block would raise outside of g-code handling.
      if This.Name_Is_Overridden then
         raise Gcode_Bad_Inputs_Error
           with "The machine name is fixed by a configuration override and cannot be changed.";
      end if;

      Planner.Flush (Machine_Name_Update'(Module_Instance_Ref => Self_Ref, Name => P));
      if Planner.Is_Estimate then
         --  The block end never runs on an estimation instance, so that a later M16 in the file checks the new name.
         Module_Instance (Self_Ref.Get.Element.all).Set_Estimated_Name (P);
      end if;
   end Set_Machine_Name;

   procedure Report_Machine_Name
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class) is
   begin
      pragma Unreferenced (This);
      Planner.Flush (Machine_Name_Report_Event'(Module_Instance_Ref => Self_Ref));
   end Report_Machine_Name;

end Prunt.Default_Modules.Machine_Name;
