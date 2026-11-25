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

with Ada.Tags;
with Prunt.Config;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Containers.Ordered_Maps;

generic
package Prunt.Default_Modules.Config_Saving is

   type Module is new My_Modules.Module with null record;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   type Config_Saver is synchronized interface;

   procedure Register_For_Saving (This : in out Config_Saver; Config_Data : Config.Config_Data) is abstract;
   --  Must be called before `Start` is called.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Config_Saver with private;

   overriding
   procedure Finalize (This : in out Module_Instance) is null;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class;
   --  Create a module instance.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Dispatch a G-code command.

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
   --  Save the selected configuration.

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
   --  Save all configurable settings for all modules that have been temporarily set as a result of g-code commands.
   --  Settings and g-code commands which use this functionality make a note of this in their own descriptions.
   --
   --  This command differs from Marlin in that the exact settings that are available to be saved may not be the
   --  same.

   procedure Save_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      I        : Virtual_String
      --  The name of the module to save.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M500");
   --  Save all configurable settings for a specific module that have been temporarily set as a result of g-code
   --  commands. Settings and g-code commands which use this functionality make a note of this in their own
   --  descriptions.
   --
   --  This command is not present in Marlin.

   procedure List_Savable_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      I        : Gcode_No_Value
      --  When providing no value a listing of modules with savable settings will be emitted.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M500");
   --  List modules with savable settings.
   --
   --  This command is not present in Marlin.

   protected type Module_Instance is new My_Modules.Module_Instance and Config_Saver with
      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Register_For_Saving (Config_Data : Config.Config_Data);
      --  Must be called before module starts, therefore `Contains_Config_To_Save` can be used to check arguments early
      --  in g-code processing.

      procedure Process_Save_All_Settings;

      procedure Process_Save_Settings (I : Virtual_String);

      function Contains_Config_To_Save (I : Virtual_String) return Boolean;

      function Config_List return Virtual_String;
   private
      Started         : Boolean := False;
      Configs_To_Save : Config_Data_Maps.Map := [];
   end Module_Instance;

end Prunt.Default_Modules.Config_Saving;
