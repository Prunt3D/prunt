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
with Ada.Tags;
with Prunt.Exception_Occurrence_Holders;

package body Prunt.Default_Modules.Config_Saving is

   pragma Extensions_Allowed (On);

   function Error_Text (Error : Ada.Exceptions.Exception_Occurrence) return Virtual_String;
   --  Return the message of Error, or its name if it has no message.

   function Error_Text (Error : Ada.Exceptions.Exception_Occurrence) return Virtual_String is
      Message : constant String := Ada.Exceptions.Exception_Message (Error);
   begin
      --  The message can be from the filesystem, so it can hold any bytes.
      return
        Exception_Occurrence_Holders.UTF_8_Text
          (if Message = "" then Ada.Exceptions.Exception_Name (Error) else Message);
   end Error_Text;

   function Save_Failure
     (Module_Name : Virtual_String; Error : Ada.Exceptions.Exception_Occurrence) return Virtual_String
   is ("The settings of module """ & Module_Name & """ were not saved: " & Error_Text (Error));
   --  Return the message that reports that saving the settings of Module_Name failed with Error.

   overriding
   procedure Process_After_Block (This : Config_Save_Event; Context : Block_End_Context'Class) is
      Instance : Module_Instance renames Module_Instance (This.Module_Instance_Ref.Get.Element.all);
      Failures : VSS.String_Vectors.Virtual_String_Vector;
   begin
      --  This runs on the step generator, which keeps its planner block until this returns, and the catch-up and
      --  preparation take the motion module's lock. That is only safe while no module operation waits for the planner
      --  inside its lock, see Planner_State_Handler.
      Context.Wait_For_Idle;
      Context.Catch_Up_Planner_State;

      --  An exception from here on would end the step generator, which would stop the machine and the controller, for
      --  a failure that leaves the machine as it was. The configuration only drops a module's changes once they are
      --  written, so a later save can retry them.
      begin
         Context.Prepare_Config_For_Save;
      exception
         when E : others =>
            --  Some modules may not have prepared their current settings, so saving any could store old ones.
            Context.Log ("The settings were not saved: " & Error_Text (E));
            return;
      end;

      case This.Save_All is
         when False =>
            Instance.Process_Save_Settings (This.Config_To_Save, Failures);

         when True  =>
            Instance.Process_Save_All_Settings (Failures);
      end case;

      for Failure of Failures loop
         Context.Log (Failure);
      end loop;
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Config_List_Event; Context : Block_End_Context'Class) is
   begin
      Context.Log (Module_Instance (This.Module_Instance_Ref.Get.Element.all).Config_List);
   end Process_After_Block;

   protected body Module_Instance is
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Self_Ref_In, Planner);
      begin
         Started := True;
      end Start;

      procedure Register_For_Saving (Config_Data : Config.Config_Data) is
      begin
         if Started then
            raise Constraint_Error with "Configs must be registered before Start is called.";
         end if;

         Configs_To_Save.Insert (Config_Data.Module_Name, Config_Data);
      end Register_For_Saving;

      procedure Process_Save_All_Settings (Failures : out VSS.String_Vectors.Virtual_String_Vector) is
      begin
         Failures.Clear;
         --  Each module's save writes the file on its own, so one that fails does not stop the others from saving.
         for C of Configs_To_Save loop
            begin
               C.Save;
            exception
               when E : others =>
                  Failures.Append (Save_Failure (C.Module_Name, E));
            end;
         end loop;
      end Process_Save_All_Settings;

      procedure Process_Save_Settings (I : Virtual_String; Failures : out VSS.String_Vectors.Virtual_String_Vector) is
         Config_To_Save : constant Config_Data_Maps.Reference_Type := Configs_To_Save.Reference (I);
      begin
         Failures.Clear;
         Config.Save (Config_To_Save.Element.all);
      exception
         when E : others =>
            Failures.Append (Save_Failure (I, E));
      end Process_Save_Settings;

      function Contains_Config_To_Save (I : Virtual_String) return Boolean is
      begin
         return Configs_To_Save.Contains (I);
      end Contains_Config_To_Save;

      function Config_List return Virtual_String is
         Module_List : Virtual_String := "Modules with savable settings: ";
      begin
         for C in Configs_To_Save.Iterate loop
            Module_List := @ & C.Key & (if C.Key = Configs_To_Save.Last_Key then +"" else +", ");
         end loop;

         return Module_List;
      end Config_List;
   end Module_Instance;

   procedure Queue_Save_All
     (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class)
   is
      use type Ada.Tags.Tag;
   begin
      --  A membership test against Module_Instance is False here even for this module's own instance, so compare tags
      --  as the controller does.
      if Instance_Ref.Is_Null or else Instance_Ref.Get.Element'Tag /= Module_Instance'Tag then
         raise Constraint_Error with "Queue_Save_All needs the configuration saving module's instance.";
      end if;

      Planner.Flush (Config_Save_Event'(Save_All => True, Module_Instance_Ref => Instance_Ref));
   end Queue_Save_All;

   procedure Save_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class) is
   begin
      Queue_Save_All (Self_Ref, Planner);
   end Save_Settings;

   procedure Save_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      I        : Virtual_String) is
   begin
      if not This.Contains_Config_To_Save (I) then
         raise Gcode_Bad_Inputs_Error
           with "Module """ & Conversions.To_UTF_8_String (I) & """ not known or does not have savable settings.";
      end if;

      Planner.Flush (Config_Save_Event'(Save_All => False, Module_Instance_Ref => Self_Ref, Config_To_Save => I));
   end Save_Settings;

   procedure List_Savable_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; I : Gcode_No_Value)
   is
      pragma Unreferenced (I);
   begin
      Planner.Flush (Config_List_Event'(Module_Instance_Ref => Self_Ref));
   end List_Savable_Settings;

end Prunt.Default_Modules.Config_Saving;
