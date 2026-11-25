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

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   function Create (Status_Emitter : Status_Manager.Status_Emitter) return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance whose status updater reports through Status_Emitter.

   type Status_Homed is array (Axis_Name) of Boolean;

   type Status_Position is array (Axis_Name) of Dimensionless;

   type Status_Print_Status is record
      File_Name : Virtual_String;
      --  Name of the running g-code file.

      Current_Line : Long_Long_Integer;
      --  Line of the running g-code file whose motion or block end, such as a heater wait, the machine has most
      --  recently reached.

      Paused : Boolean;
      --  True if printer is currently paused.

      Pause_Waits_For_Resume : Boolean;
      --  True while a pause requested during a resume waits for the resume to finish, a reheat included. The machine
      --  then pauses again where it paused before.
   end record;

   type Status_Live_Overrides is record
      Feedrate_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Live feedrate scale set from the web interface. It slows motion as it is executed, on top of the M220 scale
      --  that the motion was planned with, and slews to a new value as a pause slows down.

      Flow_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Live flow scale set from the web interface. It scales E-axis motion as it is executed, on top of the M221
      --  scale that the motion was planned with, and slews to a new value as a pause slows down.

      Maximum_Flow_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Highest live flow scale allowed, the Kinematics module's Maximum live flow scale. The extruder is planned
      --  with this much room on its limits.
   end record;

   type Status_Print_Estimate is record
      State : Virtual_String;
      --  State of the print-time estimate of the file that started last: none, estimating, estimated or cancelled.
      --  Estimates assume that motion planning keeps up with the machine.

      File_Name : Virtual_String;
      --  Name of the estimated g-code file.

      Accounted_For : Dimensionless with Annotate => (Prunt_Config, Unit, "%");
      --  How much of the file the estimate has read.

      Total_Time : Dimensionless with Annotate => (Prunt_Config, Unit, "s");
      --  Estimated time of the file's motion and of the waits whose length is known, or of the lines accounted for so
      --  far while estimating.

      Running : Boolean;
      --  True while the estimated file is running.

      Time_Left : Dimensionless with Annotate => (Prunt_Config, Unit, "s");
      --  Estimated time left of the running file's motion and known waits. Changes in the estimate are eased in over a
      --  few seconds.

      Time_Left_Error : Dimensionless with Annotate => (Prunt_Config, Unit, "s");
      --  How far the estimate behind the time left can be off because lines were merged to bound memory.

      Unknown_Waits : Long_Long_Integer;
      --  Stops in the file whose length can not be known in advance, such as heater waits.

      Unknown_Waits_Left : Long_Long_Integer;
      --  Unknown waits that the running file has not reached.

      Waits : Virtual_String;
      --  The reasons for the unknown waits and how many each has.

      Waits_Left : Virtual_String;
      --  The reasons for the unknown waits that the running file has not reached and how many each has.

      Problem_Line : Long_Long_Integer;
      --  Line at which the file would be rejected or stop the machine, or 0.

      Problem : Virtual_String;
      --  Why the file would stop at the problem line.
   end record;

   type Module_Status is record
      Homed          : Status_Homed;
      --  True if axis ? is currently homed.
      Position       : Status_Position with Annotate => (Prunt_Config, Unit, "mm");
      --  Position of axis ?
      Print_Status   : Status_Print_Status;
      Live_Overrides : Status_Live_Overrides;
      Print_Estimate : Status_Print_Estimate;
   end record
   with Annotate => (Prunt_Config, Root_Status);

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
