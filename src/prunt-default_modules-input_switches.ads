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

with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Finalization;
private with Prunt.Limited_Shared_Pointers;

generic
   Input_Switch_Hardware : My_Controller_Generic_Types.Input_Switch_Hardware_Parameters_Array_Type;
package Prunt.Default_Modules.Input_Switches is

   use My_Controller_Generic_Types;

   type Module_Instance_Interface is synchronized interface;

   function Switch_Is_Enabled_In_Config (This : Module_Instance_Interface; Switch : Input_Switch_Name) return Boolean
   is abstract;
   --  Return whether Switch is enabled.

   function Switch_Is_Normally_Closed (This : Module_Instance_Interface; Switch : Input_Switch_Name) return Boolean
   is abstract;
   --  Return whether Switch is normally closed.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   Status_Report_Period : constant Duration := 0.5;

   type User_Config_Switch_Kind is (Normally_Open, Normally_Closed) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Switch is record
      Enabled : Boolean := False;
      --  Enable this switch input so it can be monitored in Status and used by features such as
      --  [Homing](config:Homing.Homing).

      Kind : User_Config_Switch_Kind := Normally_Open;
      --  Wiring polarity of the switch when it is **not** pressed:
      --
      --  **Normally Open (NO):** Circuit is open at rest and closes when triggered.
      --
      --  **Normally Closed (NC):** Circuit is closed at rest and opens when triggered. NC is recommended for endstops
      --  because a broken or unplugged wire immediately reads as triggered instead of letting the axis crash.
      --
      --  You can check each switch's live state on the Status page or by running
      --  [M119](gcode:Input_Switches.Report_Endstop_States).

      --  TODO: Add a simple wiring and state diagram comparing Normally Open (NO) vs Normally Closed (NC) switches,
      --  showing what happens when pressed and when a wire disconnects.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Switch_Array is array (Input_Switch_Name) of User_Config_Input_Switch
   with
     Annotate => (Prunt_Config, Tabbed),
     Annotate => (Prunt_Config, Present_When, "Input_Switch_Hardware (Index_?).Visible_To_User"),
     Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Switches : User_Config_Input_Switch_Array := [others => <>] with
        Annotate => (Prunt_Config, Category, "inputs", "Inputs & switches", 70);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config that reports switch states through Status_Emitter.

   type Status_Triggered is array (Input_Switch_Name) of Boolean;

   type Module_Status is record
      Triggered : Status_Triggered;
      --  True if input switch ? is currently triggered.
   end record
   with Annotate => (Prunt_Config, Root_Status);

   type Endstop_Report_Event is new Extra_Block_Resetting_Data with record
      Config : User_Config;
   end record;

   overriding
   procedure Process_After_Block (This : Endstop_Report_Event; Context : Block_End_Context'Class);
   --  Log the captured switch states.

   overriding
   function Describe_Block_End (This : Endstop_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Reporting input switch states", others => <>));

   procedure Report_Endstop_States (This : Module_Instance; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M119");
   --  Print the current state (triggered or open) of every enabled input switch to the log after queued motion
   --  finishes.
   --
   --  Useful for verifying endstop wiring and Normally Open / Normally Closed settings before homing.

   task type Status_Updater is
      entry Start (Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter);
      entry Stop;
   end Status_Updater;

   type Status_Updater_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Updater : Status_Updater;
   end record;

   overriding
   procedure Finalize (Object : in out Status_Updater_Wrapper);
   --  Stop the status updater.

   package Status_Updater_Wrapper_Pointers is new Limited_Shared_Pointers (Status_Updater_Wrapper);

   function Switch_Is_Triggered (Config : User_Config; Switch : Input_Switch_Name) return Boolean;
   --  Read the configured switch state.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      function Switch_Is_Enabled_In_Config (Switch : Input_Switch_Name) return Boolean;

      overriding
      function Switch_Is_Normally_Closed (Switch : Input_Switch_Name) return Boolean;

      function Get_Config return User_Config;
   private
      Config         : User_Config;
      Status_Emitter : Status_Manager.Status_Emitter;
      Updater        : Status_Updater_Wrapper_Pointers.Ref;
   end Module_Instance;

end Prunt.Default_Modules.Input_Switches;
