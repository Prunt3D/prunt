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

--  TODO: No hardware that ships with Prunt uses this module. The only power switching in use is the smart plug module
--  (Prunt.Default_Modules.Smart_Plugs), so M80 and M81 here are untested on real boards. Known gaps:
--
--  - Prunt cannot know what the switched supply powers. M81 marks X, Y and Z unhomed in case it powers the motors,
--    and does nothing else about them.
--  - Motor Drivers caches which motors it has turned on (Current_On and Planned_On) and only sends an enable to a
--    motor it believes is off. M81 and M80 leave that cache alone, so if the supply feeds the motor drivers and they
--    come back disabled after M80, the next move or G28 sends no enable: homing fails and E does not extrude, with no
--    error. Forgetting the cache at M81 would be harmless if the motors never lost power.
--  - A TMC2240 loses all of its registers when VM drops and comes back with its power-on defaults. Enable only
--    rewrites CHOPCONF, so forgetting the cache alone would turn the output back on with the default current and
--    chopper settings. The driver reports such a reset in GSTAT (Reset and Register_Reset), which the UART manager
--    already polls but ignores. It could write the full register setup again, or stop the run, when it sees one.

generic
   Power_Control_Hardware : My_Controller_Generic_Types.Power_Control_Hardware_Parameters;
package Prunt.Default_Modules.Power_Control is

   type Module is new My_Modules.Module with null record;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance with private;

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

private

   type Power_State_Change_Event is new Extra_Block_Resetting_Data with record
      Turn_On : Boolean;
   end record;

   overriding
   procedure Process_After_Block (This : Power_State_Change_Event; Context : Block_End_Context'Class);
   --  Forward a power-state change to the board after queued work has stopped. A power-off does nothing if G-code
   --  cancellation is active by then.

   overriding
   function Describe_Block_End (This : Power_State_Change_Event) return Block_End_Description
   is (if This.Turn_On
       then (Reason => "Turning the power supply on", Unknown_Duration => True, others => <>)
       else (Reason => "Turning the power supply off", others => <>));
   --  Turning on runs the board's power-on procedure, which may wait for the supply.

   type Power_State_Report_Event is new Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Power_State_Report_Event; Context : Block_End_Context'Class);
   --  Read the board power state and log it.

   overriding
   function Describe_Block_End (This : Power_State_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Reporting the power supply state", others => <>));

   procedure Power_On (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M80");
   --  Turn on the printer's main power supply after queued motion finishes.

   procedure Report_Power_State
     (Planner : Planner_Interface'Class;
      S       : Gcode_No_Value
      --  Flag with no value (`M80 S`) that reports the power supply state instead of turning power on.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M80");
   --  Print whether the printer's main power supply is currently on or off to the log.

   procedure Power_Off (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M81");
   --  Turn off the printer's main power supply after queued motion finishes.
   --
   --  Because turning off power can release the stepper motors, X, Y, and Z are marked unhomed before power is cut.
   --  If G-code is cancelled before queued moves finish, the power supply stays on.

   protected type Module_Instance is new My_Modules.Module_Instance with
      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Finalize;
   private
      Started  : Boolean := False;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
   end Module_Instance;

end Prunt.Default_Modules.Power_Control;
