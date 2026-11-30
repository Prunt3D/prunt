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

pragma Extensions_Allowed (On);

with Prunt.Config;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Containers.Ordered_Maps;
private with VSS.String_Vectors;

generic
package Prunt.Default_Modules.Config_Saving is

   type Config_Saver is synchronized interface;

   procedure Register_For_Saving (This : in out Config_Saver; Config_Data : Config.Config_Data) is abstract;
   --  Must be called before `Start` is called.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Config_Saver with private
   with Annotate => (Prunt_Config, Module_Instance);

   procedure Queue_Save_All
     (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class);
   --  Queue the save that M500 queues: once the current block's motion stops, the settings of every module registered
   --  for saving are written to the configuration file. Instance_Ref must refer to this module's instance. Other
   --  modules use this to save without G-code.

private

   function Return_False (Left, Right : Config.Config_Data with Unreferenced) return Boolean
   is (False);
   --  Return False.

   package Config_Data_Maps is new
     Ada.Containers.Ordered_Maps (Virtual_String, Config.Config_Data, "=" => Return_False);

   type Config_Save_Event (Save_All : Boolean) is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;

      case Save_All is
         when False =>
            Config_To_Save : Virtual_String;

         when True =>
            null;
      end case;
   end record;

   overriding
   procedure Process_After_Block (This : Config_Save_Event; Context : Block_End_Context'Class);
   --  Save the selected configuration. A save that fails, such as for a value outside its schema or a full or
   --  read-only filesystem, is logged through Context and does not propagate: it must not stop the step generator,
   --  and the configuration keeps the unsaved changes for a later save.

   overriding
   function Describe_Block_End (This : Config_Save_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Saving the configuration", others => <>));

   type Config_List_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
   end record;

   overriding
   procedure Process_After_Block (This : Config_List_Event; Context : Block_End_Context'Class);
   --  List modules with savable settings.

   overriding
   function Describe_Block_End (This : Config_List_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Listing configuration settings", others => <>));

   procedure Save_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M500");
   --  Save all runtime setting changes made by G-code commands across every module to the configuration file.
   --
   --  Waits for queued motion to finish before writing. Only settings that note `M500` support in their documentation
   --  are saved (for example, `M85`, `M200`, `M203`, `M205`, `M207`, `M208`, `M493`, `M550`, and `M900`).
   --
   --  If a module's settings can not be saved, for example because a value is outside the range that the
   --  configuration allows or the configuration file can not be written, the error is logged, the other modules'
   --  settings are still saved, and a print goes on. The unsaved changes are kept, so a later `M500` can save them.
   --
   --  Marlin differences: The exact set of savable settings differs from Marlin.

   procedure Save_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      I        : Virtual_String
      --  Exact name of the module to save, wrapped in quotes (for example, `M500 I"Motion"`). Run `M500 I` to list
      --  available module names.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M500");
   --  Save runtime setting changes made by G-code commands for a single module to the configuration file.
   --
   --  Waits for queued motion to finish before writing. Use `M500 I` with no value to list modules that have savable
   --  settings. If the settings can not be saved, the error is logged and the unsaved changes are kept.
   --
   --  Marlin differences: This variant is specific to Prunt and is not present in Marlin.

   procedure List_Savable_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      I        : Gcode_No_Value
      --  Flag with no value (`M500 I`) that requests a list of modules with savable settings.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M500");
   --  Print the names of all modules that support saving runtime G-code settings to the log.
   --
   --  Use any listed name with `M500 I"<name>"` to save only that module's settings.
   --
   --  Marlin differences: This variant is specific to Prunt and is not present in Marlin.

   protected type Module_Instance is new My_Modules.Module_Instance and Config_Saver with
      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Register_For_Saving (Config_Data : Config.Config_Data);
      --  Must be called before module starts, therefore `Contains_Config_To_Save` can be used to check arguments early
      --  in g-code processing.

      procedure Process_Save_All_Settings (Failures : out VSS.String_Vectors.Virtual_String_Vector);
      --  Save the settings of every registered module, going on past each module whose save fails. Failures gets a
      --  message naming each such module and the error. The caller logs them, as logging can block and this holds
      --  the module's lock.

      procedure Process_Save_Settings (I : Virtual_String; Failures : out VSS.String_Vectors.Virtual_String_Vector);
      --  Save the settings of module I, which must be registered. Failures is as for Process_Save_All_Settings.

      function Contains_Config_To_Save (I : Virtual_String) return Boolean;

      function Config_List return Virtual_String;
   private
      Started         : Boolean := False;
      Configs_To_Save : Config_Data_Maps.Map := [];
   end Module_Instance;

end Prunt.Default_Modules.Config_Saving;
