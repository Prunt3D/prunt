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
with Prunt.Print_Time_Estimates;
with Prunt.Status_Manager;

private with Ada.Finalization;
private with Prunt.Limited_Shared_Pointers;

generic
   with function Get_Position return Prunt.Position;
   with function Get_File_Name return Virtual_String;
   with function Get_Line return File_Line_Count;
   with function Get_Print_Time_Estimate return Print_Time_Estimates.Print_Time_Estimate;
   with function Stepgen_Paused return Boolean;
   with function Stepgen_Pause_Waits return Boolean;
   --  True while a pause requested during a resume waits for the resume to end.
   with function Live_Feedrate_Scale return Dimensionless;
   with function Live_Flow_Scale return Dimensionless;
   with function Maximum_Live_Flow_Scale return Dimensionless;
   with function Axis_Is_Homed (Axis : Axis_Name) return Boolean;
package Prunt.Default_Modules.Internal_Status_Reporter is

   type Module is new My_Modules.Module with null record;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance with private;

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
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map;
   --  Return the status schema.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Dispatch a G-code command.

private

   Status_Report_Period : constant Duration := 0.5;

   task type Status_Updater is
      entry Start (Status_Emitter : Status_Manager.Status_Emitter);
      entry Set_Position_Auto_Report_Interval (Value : Duration);
      entry Stop;
   end Status_Updater;

   type Status_Updater_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Updater : Status_Updater;
   end record;

   overriding
   procedure Finalize (Object : in out Status_Updater_Wrapper);
   --  Stop the status updater.

   package Status_Updater_Wrapper_Pointers is new Limited_Shared_Pointers (Status_Updater_Wrapper);
   --  TODO: GCC bug in comment below?
   --
   --  The task sometimes does not start if we do not wrap it in a shared pointer. I have no idea why. I do not just
   --  mean that it does not start during the BIP (which it should not do), I mean that it does not start after the
   --  assignment is complete.

   type Position_Report_Event is new Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Position_Report_Event; Context : Block_End_Context'Class);
   --  Log the current position.

   overriding
   function Describe_Block_End (This : Position_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Reporting the position", others => <>));

   type Position_Auto_Report_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Interval            : Duration;
   end record;

   overriding
   procedure Process_After_Block (This : Position_Auto_Report_Event; Context : Block_End_Context'Class);
   --  Update periodic position reporting.

   overriding
   function Describe_Block_End (This : Position_Auto_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Changing position reporting", others => <>));

   function Current_Position_Report (Pos : Position) return Virtual_String;
   --  Format a position report.

   procedure Log_Position;
   --  Log the current position.

   procedure Report_Print_Estimate (Status_Ref : Status_Manager.Status_Emitter);
   --  Publish the print-time estimate and the running file's progress.

   procedure Report_Current_Position (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M114");
   --  Print the machine's current physical X, Y, Z, and E position to the log after queued motion finishes.
   --
   --  The reported coordinates are raw machine coordinates without `G92` offsets. Because Prunt automatically shifts
   --  large `E` positions into the `G92` offset when stopped, `E` resets to `0` periodically during long prints.
   --
   --  Marlin differences: The `D`, `E`, and `R` detail flags from Marlin are not supported.

   procedure Set_Position_Auto_Report
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Time between position reports in seconds (for example, `M154 S2`). Use `S0` to turn off auto-reporting.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M154");
   --  Automatically print the machine's position to the log at a regular interval.
   --
   --  Calling this command again replaces the previous interval. Use `M154 S0` to stop periodic reports.
   --
   --  Marlin differences: The `S` parameter is required (bare `M154` is not accepted) and accepts decimal values.

   protected type Module_Instance is new My_Modules.Module_Instance with
      procedure Initialize (Status_Emitter_In : Status_Manager.Status_Emitter);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      procedure Set_Position_Auto_Report_Interval (Value : Duration);
   private
      Status_Emitter : Status_Manager.Status_Emitter;
      Updater        : Status_Updater_Wrapper_Pointers.Ref;
   end Module_Instance;

end Prunt.Default_Modules.Internal_Status_Reporter;
