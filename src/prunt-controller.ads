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

with Ada.Exceptions;
with Ada.Streams;
with GNAT.Sockets;
with Prunt.Command_Line_Arguments;
with Prunt.Config;
with Prunt.Controller_Generic_Types;
with Prunt.Exception_Occurrence_Holders;
with Prunt.Gcode_Queues;
with Prunt.Machine_Control;
with Prunt.Motion_Planner;
with Prunt.Print_Time_Estimates;
with System.Multiprocessors;

private with Ada.Containers.Indefinite_Holders;
private with Ada.Containers.Ordered_Maps;
private with Ada.Containers.Vectors;
private with Prunt.Controller_Helpers;
private with Prunt.Default_Modules;
private with Prunt.Default_Modules.Basic_Config;
private with Prunt.Default_Modules.Basic_Config.Registration;
private with Prunt.Default_Modules.Basic_Motor_Drivers;
private with Prunt.Default_Modules.Basic_Motor_Drivers.Registration;
private with Prunt.Default_Modules.Blocking_Tracker;
private with Prunt.Default_Modules.Blocking_Tracker.Registration;
private with Prunt.Default_Modules.Config_Saving;
private with Prunt.Default_Modules.Config_Saving.Registration;
private with Prunt.Default_Modules.Dwell;
private with Prunt.Default_Modules.Dwell.Registration;
private with Prunt.Default_Modules.Fans;
private with Prunt.Default_Modules.Fans.Registration;
private with Prunt.Default_Modules.Heaters;
private with Prunt.Default_Modules.Heaters.Registration;
private with Prunt.Default_Modules.Homing;
private with Prunt.Default_Modules.Homing.Registration;
private with Prunt.Default_Modules.Idle_Emitter;
private with Prunt.Default_Modules.Idle_Emitter.Registration;
private with Prunt.Default_Modules.Input_Shapers;
private with Prunt.Default_Modules.Input_Shapers.Registration;
private with Prunt.Default_Modules.Input_Switches;
private with Prunt.Default_Modules.Input_Switches.Registration;
private with Prunt.Default_Modules.Internal_Status_Reporter;
private with Prunt.Default_Modules.Internal_Status_Reporter.Registration;
private with Prunt.Default_Modules.Kinematics;
private with Prunt.Default_Modules.Kinematics.Registration;
private with Prunt.Default_Modules.Machine_Idle_Timeout;
private with Prunt.Default_Modules.Machine_Idle_Timeout.Registration;
private with Prunt.Default_Modules.Machine_Name;
private with Prunt.Default_Modules.Machine_Name.Registration;
private with Prunt.Default_Modules.Motion;
private with Prunt.Default_Modules.Motion.Registration;
private with Prunt.Default_Modules.Motor_Drivers;
private with Prunt.Default_Modules.Motor_Drivers.Registration;
private with Prunt.Default_Modules.Power_Control;
private with Prunt.Default_Modules.Power_Control.Registration;
private with Prunt.Default_Modules.Smart_Plugs;
private with Prunt.Default_Modules.Smart_Plugs.Registration;
private with Prunt.Default_Modules.StallGuard_Calibration;
private with Prunt.Default_Modules.StallGuard_Calibration.Registration;
private with Prunt.Default_Modules.TMC2240_Drivers;
private with Prunt.Default_Modules.TMC2240_Drivers.Registration;
private with Prunt.Default_Modules.Tachometers;
private with Prunt.Default_Modules.Tachometers.Registration;
private with Prunt.Default_Modules.Thermistors;
private with Prunt.Default_Modules.Thermistors.Registration;
private with Prunt.Executed_Position_Rings;
private with Prunt.Kinematic_Transforms;
private with Prunt.Live_Scale_Slews;
private with Prunt.Logger;
private with Prunt.Module_Types;
private with Prunt.Idle_Scheduling;
private with Prunt.Motion_Planner.Planner;
private with Prunt.Status_Manager;
private with Prunt.Smart_Plugs;
private with Prunt.Step_Generator;
private with Prunt.Update_Checker;
private with Prunt.Web_Server;
private with Prunt.Wizards;
private with System.Atomic_Operations.Modular_Arithmetic;
private with System.Storage_Elements;

generic
   with package Generic_Types is new Controller_Generic_Types (<>);
   use Generic_Types;

   Hardware : Generic_Types.Hardware_Parameters;

   Interpolation_Time : Time;
   --  The time delta for all moves.

   Maximum_Loop_Move_Tail_Length : Positive;
   --  Maximum number of queued commands after a loop command, including the first Safe_Stop_After command.

   with procedure Enqueue_Command (Command : Queued_Command);
   --  Enqueue a command to be executed.
   --
   --  If the queue runs dry on a move where Safe_Stop_After = False then Report_External_Error should be called
   --  and all heaters and motors should be disabled. Keep in mind that the motors may still be moving when the queue
   --  runs dry, so a delay may be required before disabling the motors.

   with procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup);
   --  Configure the next call to Enqueue_Command as a loop move. A motor participates exactly when that command's
   --  position differs from its position in the preceding command. Each participating motor repeats its command offset
   --  until its assigned stop condition is met, then executes its copy of the queued deceleration tail and remains
   --  stationary while the other motors continue. Motors assigned the same input stop together. Stop conditions for
   --  motors with zero command offsets are ignored, and those motors remain stationary through the tail. A
   --  participating motor whose condition watches no input repeats its offset exactly Setup.Maximum_Loop_Count times
   --  without an error, see Loop_Move_Setup, so the hardware must handle conditions without an input: they have no
   --  Input_Switch to read.

   with procedure Reset_Position (Pos : Motor_Position);
   --  Reset the position of all motors to the given position. This procedure should not cause the motors to move, it
   --  just informs the motors of their position. This procedure will always be called before Enqueue_Command is
   --  first called. This procedure will not be called if the last call to Enqueue_Command had the Safe_Stop_After
   --  parameter set to False.

   with procedure Wait_Until_Idle (Last_Command_Index : Command_Index);
   --  Block until all queued commands are completed. This procedure will not be called if the last call to
   --  Enqueue_Command had the Safe_Stop_After parameter set to False. Must support callers other than the task
   --  executing Enqueue_Command.
   --
   --  Executing a command also confirms execution of all output changes queued before that command. Shutdown uses
   --  a stationary command to fence module shutdown changes before its settling delay.

   with procedure Stop_Hardware;
   --  Stop all motion at once, without decelerating, including a loop move still waiting for its stop condition,
   --  discard every queued command, and turn off every motor and heater. Keep them off and refuse motion until the
   --  next Start_Hardware: from now on, including in a task already blocked in one of them, Enqueue_Command,
   --  Setup_For_Loop_Move and Reset_Position raise Hardware_Communication_Error, and so does Wait_Until_Idle for a
   --  command that was not executed. Other hardware calls, such as setting a heater target, must still return but
   --  leave the outputs off. Raise Hardware_Communication_Error if the hardware did not confirm the stop.
   --
   --  Prunt calls this for an emergency stop, which is how one stops a homing move, and before every Start_Hardware.
   --  Called from any task once Run has started, while other tasks may be in any hardware call, including another
   --  Stop_Hardware or Start_Hardware, and again while the hardware is already stopped. A call during Start_Hardware
   --  may leave the hardware stopped or not, or make Start_Hardware raise Hardware_Communication_Error; Prunt then
   --  restarts the hardware before it uses it again. It must not wait for queued motion and must return in bounded
   --  time.

   with procedure Start_Hardware;
   --  Return the stopped hardware to its power-on state, ready for motion: connected, idle, with no commands queued
   --  and every output off. Called only after Stop_Hardware, once the controller and module workers have stopped.
   --  Normal shutdown disables and settles the outputs before stopping the hardware; emergency shutdown and
   --  reconnection may stop it without confirmed physical idle. Explicit smart plug power-off skips this restart and
   --  leaves outputs disabled until a subsequent reload.

   Config_Path : String;
   --  Path of the printer configuration file.

   Config_Overrides : Config.Config_Override_Vectors.Vector := [];
   --  Immutable configuration values used by modules but hidden from the web interface and omitted from the
   --  configuration file.

   with
     function Get_Extra_HTTP_Content (Name : Virtual_String) return access constant Ada.Streams.Stream_Element_Array;
   --  Get a file to be exposed via the built in web server under the extras/ path. This is intended to be used for
   --  images for board-specific documentation but can also be used for other files such as firmware binaries. The
   --  web server keeps reading the returned array after this returns, until it passes it to
   --  Release_Extra_HTTP_Content.

   with
     procedure Release_Extra_HTTP_Content (Content : not null access constant Ada.Streams.Stream_Element_Array)
     is null;
   --  Called exactly once for each non-null result of Get_Extra_HTTP_Content, once the web server has finished reading
   --  it: after the response body has been sent, or when its connection closes or the request fails first. Content
   --  generated per request may be freed here. Responses to concurrent requests may be released in any order, and not
   --  necessarily by the task that called Get_Extra_HTTP_Content. The default suits content that lives for the whole
   --  program.

   with
     function Get_Board_Specific_Documentation
       (Module_Name : Virtual_String; Path : Config.Config_Data_Paths.Vector) return Virtual_String;
   --  Get board-specific documentation for a configuration option, or an empty string for none. The web interface
   --  shows it after the option's description, untranslated, in the same markup as descriptions: one paragraph per
   --  line, with inline **bold**, *emphasis*, `code`, [label](target) links and [alt text](image:extras/name.png)
   --  images, where the image is served by Get_Extra_HTTP_Content. Run calls it for every option when it starts, never
   --  while the instance elaborates, so it may be defined after the instantiation. Until then the web interface is
   --  served the schema without board-specific documentation.
   --
   --  Module_Name is the option's module and Path is the option's path in that module's configuration, in the format
   --  of Config_Overrides, for example ("Fans", ["Fans", "FAN_1"]) (see Config.Get_Schema_String). The Developer mode
   --  toggle on the configuration page shows each option's module name and path.

   Update_Check : Update_Check_Details := (Method => None);
   --  Method to be used for update checking. When an update is available it will be displayed via the web interface.

   Executed_Command_Position_Ring_Capacity : Positive;
   --  Capacity of the ring buffer used to transfer queued execution positions from the step generator path to
   --  execution reporting. This sets an upper bound on how many commands may be queued before new commands stop being
   --  emitted. A block end's position, where the next block starts, shares its last command's slot.

   Web_Server_Port : GNAT.Sockets.Port_Type := Command_Line_Arguments.Web_Server_Port;
   --  Port used by this controller's web server. Defaults to the value from Prunt.Command_Line_Arguments.

   Motion_Planner_CPU : System.Multiprocessors.CPU_Range := Command_Line_Arguments.Motion_Planner_CPU;
   --  CPU used by this controller's motion planner, or 0 to allow the runtime to select one. Defaults to the value
   --  from Prunt.Command_Line_Arguments.

   Step_Generator_CPU : System.Multiprocessors.CPU_Range := Command_Line_Arguments.Step_Generator_CPU;
   --  CPU used by this controller's step generator, or 0 to allow the runtime to select one. Defaults to the value
   --  from Prunt.Command_Line_Arguments.

   Max_Planner_Block_Corners : Motion_Planner.Max_Corners_Type := Command_Line_Arguments.Max_Planner_Block_Corners;
   --  Maximum number of corners in a planner block for this controller. Defaults to the value from
   --  Prunt.Command_Line_Arguments.

   Print_Time_Estimate_Settings : Print_Time_Estimates.Estimator_Settings := (others => <>);
   --  How this controller estimates print times. See Get_Print_Time_Estimate.

   Extra_Modules : Module_Maps.Map := [];
   --  Board-specific modules to run alongside the default modules. The controller selects the default modules from
   --  the hardware generic parameters: some, such as Kinematics and Input Shapers, are always present because the
   --  controller itself uses them, while others, such as Fans or Thermistors, are only present when the board has
   --  that hardware. Every default module's name is reserved whether or not this board selects that module, so that
   --  adding hardware later cannot make an existing key collide: a key that matches any default module's name, such
   --  as Fans on a board with no fan hardware, raises Constraint_Error when the instance elaborates. The default
   --  module names are those in Get_Default_Modules in the private part.
package Prunt.Controller is

   pragma Extensions_Allowed (On);
   --  TODO: We need to repeat this here or we get errors, but it's unclear why. Does the pragma above the generic not
   --  carry through to the instantiation?

   pragma Assert (Executed_Command_Position_Ring_Capacity >= 2);

   procedure Prompt_For_Update;
   --  Prompts the user to click a button to allow a firmware update in the GUI and returns when the user clicks the
   --  button. This is used to prevent a broken firmware updater from getting stuck in a loop and wearing out the flash
   --  of the board being updated. Each call waits for its own click, so an update that is retried, for example after
   --  the board disconnected part way through, is approved again.
   --
   --  Should only be called before Run, or from Start_Hardware, which returns the board to its power-on state and so
   --  may find that it needs an update, for example after the board was replaced. The GUI shows the update as running
   --  from the click until Run starts or Start_Hardware returns or raises.

   procedure Run;
   --  Start the controller. Does not return while the controller is running. Call it with the hardware as
   --  Start_Hardware leaves it: connected, idle and with no commands queued.

   procedure Report_Last_Command_Executed (Index : Command_Index);
   --  Report the last command that has been fully executed. There are no restrictions on how often this procedure
   --  needs to be called.

   procedure Report_External_Error (Message : String; Is_Fatal : Boolean := True);
   --  Report an error to Prunt and soft-halt the printer. Recoverable errors allow an in-process reload; fatal errors
   --  require the controller process to be restarted.

   procedure Report_External_Error (Occurrence : Ada.Exceptions.Exception_Occurrence; Is_Fatal : Boolean := True);
   --  Report an error to Prunt and soft-halt the printer. Recoverable errors allow an in-process reload; fatal errors
   --  require the controller process to be restarted.

   function Last_Error_Message return String;
   --  Return the stored controller error message, or an empty string if no error has been stored.

   procedure Log (Message : String);
   --  Log a message for the user.

   procedure Submit_Gcode_Command
     (Command : Virtual_String; Succeeded : out Boolean; Command_ID : out Gcode_Command_ID);
   --  Queue a single G-code command for execution.

   procedure Submit_Gcode_File (Path : Virtual_String; Result : out Gcode_Queues.File_Submission_Result);
   --  Queue a G-code file for execution. Result is Queue_Busy while another file is queued or running, which lasts
   --  until the hardware has executed all of its motion, as the Print status that the web interface shows says, and
   --  while the controller is cancelling G-code or shutting down. Otherwise it is File_Open_Failed if the file can not
   --  be opened for reading.

   function Parse_Machine_Control is new Machine_Control.Parse_Request (Heater_Name);
   --  Parse a machine control request from the web interface, naming this controller's heaters.

   procedure Submit_Machine_Control
     (Request    : Machine_Control.Request;
      Result     : out Machine_Control.Submission_Result;
      Command_ID : out Gcode_Command_ID;
      Message    : out Virtual_String);
   --  Submit a machine control request from the web interface, see Prunt.Machine_Control for the two sorts of
   --  request and what each result means. A Machine_Control.Idle_Request_Kind is only queued while the machine is
   --  fully idle: no file is queued or running, which lasts until its last move has been executed, as the Print
   --  status that the web interface shows says; no interactive command or other request is queued or running; the
   --  hardware has executed everything queued for it; and the machine is not paused. Once Result is Accepted, the
   --  request is reported through Command_ID as an interactive command is, and ends as a command does, by stopping the
   --  machine, completing once that has been executed. A Machine_Control.Live_Request_Kind takes effect before this
   --  returns, with Result Applied, or is refused with Result Rejected and the reason in Message. Command_ID is 0
   --  unless Result is Accepted, and Message is empty unless Result is Rejected.

   procedure Submit_Print_Time_Estimate (Path : Virtual_String; Result : out Gcode_Queues.File_Submission_Result);
   --  Estimate the print time of a G-code file as if it started once the G-code queued before it has been
   --  dispatched, without running it. Result is Queue_Busy while G-code is queued or running or a file's moves are
   --  still running, and while the controller is cancelling G-code or shutting down. Otherwise it is
   --  File_Open_Failed if the file can not be opened for reading. An estimate of another file that is still in
   --  progress is cancelled, as only one estimate runs at a time. See Get_Print_Time_Estimate.

   procedure Forget_Replaced_File (Path : Virtual_String);
   --  Drop every print-time estimate of the file at Path, done, in progress or queued, other than that of a file that
   --  is running from it, as an upload has just replaced the file. The web server calls this. Does not wait.

   procedure Cancel_Gcode (Succeeded : out Boolean);
   --  Cancel all pending G-code, stop motion, wait for the hardware to execute every queued command, and restart the
   --  runtime planners where the machine stopped. Raise Hardware_Communication_Error if the step generator could not
   --  confirm where it stopped. That and any other exception from the cancellation, which may leave the step generator
   --  or the planners stopped, also end the run as a recoverable error, so that a reload sets them up again.

   procedure Emergency_Stop (Accepted : out Boolean; Failure : out Virtual_String);
   --  Stop the machine at once and keep it stopped until the user reloads, as the web interface's emergency stop
   --  button does. Unlike Cancel_Gcode or a pause, this also stops a homing move, and it returns without waiting for
   --  the run to end. Stop_Hardware stops all motion at once and turns off the motors and heaters, and if the
   --  hardware does not confirm the stop, this also cuts smart plug power. The run then ends with a recoverable error,
   --  every axis has to be homed again, and Prunt only starts again after a reload requested after the stop. Accepted
   --  is False only before Run has started, when nothing can be moving. Failure is empty when the hardware confirmed
   --  the stop. Otherwise it tells the user so, and whether the smart plug took the request to cut the power, which it
   --  does not confirm, or could not take it, so that the user must cut the power. May be called from any task, at any
   --  time, and repeatedly.

   procedure Reload_Server;
   --  Request a reload, as the web interface's Restart Server button does: end the run, reset the hardware and start
   --  again with the stored configuration. Before Run has started, only apply the stored configuration.

   procedure Pause_Stepgen;
   --  Request runtime pause handling.

   procedure Resume_Stepgen;
   --  Request runtime resume handling. Ignored while G-code is being cancelled, see Cancel_Gcode.

   function Stepgen_Paused return Boolean;
   --  Return True while the step generator is paused.

   function Stepgen_Pause_Waits_For_Resume return Boolean;
   --  Return True while a pause requested during a resume waits for the resume to end, see
   --  Step_Generator.Is_Pause_Waiting_For_Resume.

   function Live_Feedrate_Scale return Dimensionless;
   --  Return the live feedrate scale that the web interface last set, see Prunt.Machine_Control.

   function Live_Flow_Scale return Dimensionless;
   --  Return the live flow scale that the web interface last set, see Prunt.Machine_Control.

   function Maximum_Live_Flow_Scale return Dimensionless;
   --  Return the highest live flow scale allowed, the Kinematics module's Maximum_Live_Flow_Scale.

   function Ready_For_Gcode return Boolean;
   --  Return True once the G-code processor task is running and ready to consume queued commands/files.

   subtype Print_Time_Estimate is Print_Time_Estimates.Print_Time_Estimate;
   --  See Prunt.Print_Time_Estimates, which also declares its phase and progress types and their literals.

   function Get_Print_Time_Estimate return Print_Time_Estimate;
   --  Return the estimate of the file that started last and, while it runs, its progress. Estimates run in the
   --  background at idle priority as each file starts, and assume that motion planning keeps up with execution. While
   --  the file runs, estimates are repeated from its start whenever merged lines make the estimate of the next few
   --  minutes inexact, and only the lines that have not run are kept in detail.

   function Print_Time_Estimate_Summary return Virtual_String;
   --  Describe the estimate of the file that started last and its progress for the user.

   procedure Apply_Untrusted_Config_Patch
     (Patch    : Virtual_String;
      Result   : out Virtual_String;
      Revision : out Virtual_String;
      Errors   : out Config.Config_Error_Vectors.Vector;
      Conflict : out Boolean);
   --  Apply the same validated configuration patch format used by the web UI. See Config.Apply_Untrusted_Patch for
   --  the meaning of Revision and Conflict. Errors also holds errors found by loading the modules on the result.

   procedure Apply_Untrusted_Config_Patch
     (Patch : Virtual_String; Result : out Virtual_String; Errors : out Config.Config_Error_Vectors.Vector);
   --  The same as the procedure above, without returning the revision or the conflict flag.

   function Get_Config_Schema_String return Virtual_String;
   --  Return the JSON configuration schema currently used by this controller instance. It includes the
   --  board-specific documentation once Run has started.

   function Get_Config_Save_Count return Config.Save_Counter;
   --  Return a counter that changes whenever the stored configuration is written, so web clients know to refetch it.

   procedure Reset_Live_Config_To_Stored;
   --  Replace the live configuration with the stored configuration values.

private

   use Prunt.Module_Types;

   package My_Logger is new Prunt.Logger;

   package My_Controller_Helpers is new Prunt.Controller_Helpers (Generic_Types);
   use My_Controller_Helpers;

   package My_Default_Modules is new Default_Modules (Generic_Types, My_Logger);

   package Transforms is new Prunt.Kinematic_Transforms (Motor_Name, Motor_Position);

   function Get_Current_Position return Position;
   --  Return the most recently reported executed cartesian position for status reporting.

   function Get_Current_File_Name return Virtual_String;
   --  Return the path of the G-code file that is running, or an empty string when none is. A file runs from when the
   --  G-code processor takes it until the hardware has executed the motion of its last line or it is cancelled.

   function Get_Current_File_Line return File_Line_Count;
   --  Return the line of the running file whose motion or block end, such as a heater wait, the machine has most
   --  recently reached, or 0 before any.

   function Primary_Axis_Is_Homed (Axis : Axis_Name) return Boolean;
   --  Return the homing state used by the primary planner.

   Machine_Idle_Timeout_Error : exception;

   procedure Request_Machine_Idle_Timeout_Shutdown (Message : String);
   --  Report a recoverable controller error after an M85 timeout.

   procedure Report_Recoverable_Module_Error (Occurrence : Ada.Exceptions.Exception_Occurrence);
   --  Report Occurrence as a recoverable controller error for a module that has detected a failure itself, such as of
   --  its hardware or of an M16 machine-name check.

   procedure Request_Smart_Plug_Shutdown;
   --  Leave the current block without allowing subsequent hardware commands to run.

   procedure Cut_Smart_Plug_Power;

   procedure Cut_Smart_Plug_Power (Requested : out Boolean);
   --  As above, and set Requested when the smart plug took the power-off request, which it then carries out without
   --  confirming that the power is off. It is False when the plug is disabled or not ready.

   Emergency_Stop_Error : exception;

   procedure Report_Emergency_Stop (Message : String);
   --  Report Message as a recoverable Emergency_Stop_Error, which ends the run, and then log it. Ill-formed UTF-8 in
   --  Message is logged as U+FFFD.

   type Stop_Generation is mod 2 ** 32
   with Atomic;

   package Stop_Generation_Atomics is new System.Atomic_Operations.Modular_Arithmetic (Stop_Generation);

   Emergency_Stop_Generation : aliased Stop_Generation := 0;
   --  Advanced by every emergency stop before and after it calls Stop_Hardware. Run only starts the hardware with the
   --  permission of a generation, and leaves it stopped once this has moved past that generation.

   Reload_Request_Stop_Generation : Stop_Generation := 0;
   --  Emergency_Stop_Generation as of the last reload request. That request permits Run to restart the hardware after
   --  the emergency stops before it, but not after a later one.

   package My_Default_Modules_Children is
      package Idle_Emitter is new My_Default_Modules.Idle_Emitter;
      package Basic_Config is new My_Default_Modules.Basic_Config;
      package Blocking_Tracker is new My_Default_Modules.Blocking_Tracker;
      package Config_Saving is new My_Default_Modules.Config_Saving;
      package Machine_Name is new
        My_Default_Modules.Machine_Name
          (Config_Saving_Module     => Config_Saving,
           Report_Recoverable_Error => Report_Recoverable_Module_Error);
      package Machine_Idle_Timeout is new
        My_Default_Modules.Machine_Idle_Timeout
          (Config_Saving_Module => Config_Saving,
           Idle_Emitter_Module  => Idle_Emitter,
           Request_Shutdown     => Request_Machine_Idle_Timeout_Shutdown);
      package Power_Control is new
        My_Default_Modules.Power_Control (Power_Control_Hardware => Hardware.Power_Control_Hardware);
      package Dwell is new My_Default_Modules.Dwell;
      package Input_Switches is new
        My_Default_Modules.Input_Switches (Input_Switch_Hardware => Hardware.Input_Switch_Hardware);
      package Internal_Status_Reporter is new
        My_Default_Modules.Internal_Status_Reporter
          (Get_Position            => Get_Current_Position,
           Get_File_Name           => Get_Current_File_Name,
           Get_Line                => Get_Current_File_Line,
           Get_Print_Time_Estimate => Get_Print_Time_Estimate,
           Stepgen_Paused          => Stepgen_Paused,
           Stepgen_Pause_Waits     => Stepgen_Pause_Waits_For_Resume,
           Live_Feedrate_Scale     => Live_Feedrate_Scale,
           Live_Flow_Scale         => Live_Flow_Scale,
           Maximum_Live_Flow_Scale => Maximum_Live_Flow_Scale,
           Axis_Is_Homed           => Primary_Axis_Is_Homed);
      package Fans is new My_Default_Modules.Fans (Fan_Hardware => Hardware.Fan_Hardware);
      package Tachometers is new My_Default_Modules.Tachometers (Tachometer_Hardware => Hardware.Tachometer_Hardware);
      package Motor_Drivers is new My_Default_Modules.Motor_Drivers;
      package Basic_Motor_Drivers is new
        My_Default_Modules.Basic_Motor_Drivers
          (Motor_Hardware       => Hardware.Motor_Hardware,
           Motor_Drivers_Module => Motor_Drivers);
      package TMC2240_Drivers is new
        My_Default_Modules.TMC2240_Drivers
          (Motor_Hardware           => Hardware.Motor_Hardware,
           Motor_Drivers_Module     => Motor_Drivers,
           Report_Recoverable_Error => Report_Recoverable_Module_Error);
      package Kinematics is new
        My_Default_Modules.Kinematics
          (Transforms                 => Transforms,
           Config_Saving_Module       => Config_Saving,
           Motor_Drivers_Module       => Motor_Drivers,
           Basic_Motor_Drivers_Module => Basic_Motor_Drivers,
           TMC2240_Drivers_Module     => TMC2240_Drivers);
      package Homing is new
        My_Default_Modules.Homing
          (Config_Saving_Module   => Config_Saving,
           Kinematics_Module      => Kinematics,
           Input_Switches_Module  => Input_Switches,
           TMC2240_Drivers_Module => TMC2240_Drivers,
           Interpolation_Time     => Interpolation_Time);
      package StallGuard_Calibration is new My_Default_Modules.StallGuard_Calibration (Homing_Module => Homing);
      package Input_Shapers is new
        My_Default_Modules.Input_Shapers
          (Config_Saving_Module => Config_Saving,
           Kinematics_Module    => Kinematics,
           Interpolation_Time   => Interpolation_Time);
      package Motion is new
        My_Default_Modules.Motion
          (Config_Saving_Module          => Config_Saving,
           Kinematics_Module             => Kinematics,
           Pending_State_Queue_Length    => Max_Planner_Block_Corners,
           Pending_Feedrate_Queue_Length => Motion_Planner.Max_Unexecuted_Corners (Max_Planner_Block_Corners));
      package Thermistors is new My_Default_Modules.Thermistors (Thermistor_Hardware => Hardware.Thermistor_Hardware);
      package Heaters is new
        My_Default_Modules.Heaters
          (Heater_Hardware         => Hardware.Heater_Hardware,
           Thermistors_Module      => Thermistors,
           Blocking_Tracker_Module => Blocking_Tracker,
           Fans_Module             => Fans,
           Config_Saving_Module    => Config_Saving,
           Interpolation_Time      => Interpolation_Time);
      package Smart_Plugs is new
        My_Default_Modules.Smart_Plugs (Request_Smart_Plug_Shutdown => Request_Smart_Plug_Shutdown);
   end My_Default_Modules_Children;

   package Registrations is
      package Basic_Config is new My_Default_Modules_Children.Basic_Config.Registration;
      package Basic_Motor_Drivers is new My_Default_Modules_Children.Basic_Motor_Drivers.Registration;
      package Blocking_Tracker is new My_Default_Modules_Children.Blocking_Tracker.Registration;
      package Config_Saving is new My_Default_Modules_Children.Config_Saving.Registration;
      package Dwell is new My_Default_Modules_Children.Dwell.Registration;
      package Fans is new My_Default_Modules_Children.Fans.Registration;
      package Heaters is new My_Default_Modules_Children.Heaters.Registration;
      package Homing is new My_Default_Modules_Children.Homing.Registration;
      package Idle_Emitter is new My_Default_Modules_Children.Idle_Emitter.Registration;
      package Input_Shapers is new My_Default_Modules_Children.Input_Shapers.Registration;
      package Input_Switches is new My_Default_Modules_Children.Input_Switches.Registration;
      package Internal_Status_Reporter is new My_Default_Modules_Children.Internal_Status_Reporter.Registration;
      package Kinematics is new My_Default_Modules_Children.Kinematics.Registration;
      package Machine_Idle_Timeout is new My_Default_Modules_Children.Machine_Idle_Timeout.Registration;
      package Machine_Name is new My_Default_Modules_Children.Machine_Name.Registration;
      package Motion is new My_Default_Modules_Children.Motion.Registration;
      package Motor_Drivers is new My_Default_Modules_Children.Motor_Drivers.Registration;
      package Power_Control is new My_Default_Modules_Children.Power_Control.Registration;
      package Smart_Plugs is new My_Default_Modules_Children.Smart_Plugs.Registration;
      package StallGuard_Calibration is new My_Default_Modules_Children.StallGuard_Calibration.Registration;
      package TMC2240_Drivers is new My_Default_Modules_Children.TMC2240_Drivers.Registration;
      package Tachometers is new My_Default_Modules_Children.Tachometers.Registration;
      package Thermistors is new My_Default_Modules_Children.Thermistors.Registration;
   end Registrations;
   --  The generated Module type of every default module, which Get_Default_Modules lists.

   procedure Setup_Planner_Runners
     (Params              : Motion_Planner.Kinematic_Parameters;
      Transform           : Transforms.Kinematic_Transform;
      Start_Position      : Position;
      Reset_Command_Index : Boolean);
   --  Configure each planner with its effective parameters and projection map, and the step generator with the exact
   --  transform. All three start at Start_Position, which must be where the machine is stopped and the position the
   --  hardware is told. Reset the command index for a fresh hardware run, preserving it when cancelling queued work.

   function Apply_Global_Delta_Velocity_Limit
     (Params : Motion_Planner.Kinematic_Parameters; Transform : Transforms.Kinematic_Transform)
      return Motion_Planner.Kinematic_Parameters;
   --  Fold the globally conservative delta tower command-rate limit into the ordinary tangential velocity limit.

   Maximum_Live_Flow_Scale_Value : Dimensionless := 1.0
   with Atomic, Volatile;
   --  The Kinematics module's Maximum_Live_Flow_Scale for this run of the controller. Set before the planners are,
   --  and read by Submit_Machine_Control on the web server's task.

   Live_Scale_Overshoot_Value : Dimensionless := Live_Scale_Slews.Default_Overshoot
   with Atomic, Volatile;
   --  The Kinematics module's Maximum_Pause_Overshoot for this run of the controller. Set before the planners are,
   --  and read by the step generator's runner.

   function Live_Scale_Overshoot return Dimensionless
   is (Live_Scale_Overshoot_Value);
   --  Return Live_Scale_Overshoot_Value, for the step generator.

   function With_Flow_Headroom (Motor_Map : Transforms.Motor_Position_Map) return Transforms.Motor_Position_Map;
   --  Return Motor_Map with the E axis's entries multiplied by Maximum_Live_Flow_Scale_Value, for the planners whose
   --  motion the live flow scale may scale: the primary planner and the estimating planner, which must plan as the
   --  primary one does. The planner then caps each extruder motor's steps per command with room for that flow scale,
   --  which the hardware cannot exceed. The planner uses E's entries only for such limits, and the step generator uses
   --  the real transform. Every kinematic limit, E's included, is planned as configured: a live flow scale above 1.0
   --  takes E over its limits in proportion, and the step generator pauses and changes the live scales within
   --  Live_Scale_Overshoot of the limits, E's taken as Maximum_Live_Flow_Scale_Value times the configured ones.

   type Executed_Command_Position is record
      Index : Command_Index;
      Pos   : Position;
   end record;

   package Last_Command_Executed is new Executed_Position_Rings (Capacity => Executed_Command_Position_Ring_Capacity);
   --  Where the machine is once each queued command has executed, as the hardware reports execution.

   use type Module_Maps.Map;

   pragma Warnings (Off, "use of an anonymous access type allocator");
   Exception_Occurrence_Holder : constant access Exception_Occurrence_Holders.Exception_Occurrence_Holder_Type :=
     new Exception_Occurrence_Holders.Exception_Occurrence_Holder_Type;
   --  This needs to be an allocation is so that we can safely call 'Access on the Set procedure to be passed to
   --  Ada.Task_Termination.Set_Specific_Handler. This of course leaks memory, but no one should be instantiating this
   --  package thousands of times, which is the only time a leak will matter.
   pragma Warnings (On, "use of an anonymous access type allocator");

   function Get_Default_Modules (Include_Unsupported : Boolean) return Module_Maps.Map;
   --  Return one instance of every default module supported by the configured hardware generic parameters, or of every
   --  default module whatever the hardware when Include_Unsupported is True.

   function Has_Motor_Kind (Kind : Motor_Hardware_Kind) return Boolean
   is (for some M in Motor_Name => Hardware.Motor_Hardware (M).Kind = Kind);

   function Module_If
     (Condition : Boolean; Name : Virtual_String; Item : My_Modules.Module'Class) return Module_Maps.Map
   is (if Condition then [Name => Item] else []);

   function Get_Default_Modules (Include_Unsupported : Boolean) return Module_Maps.Map
   is (Module_If (True, "Basic Config", Registrations.Basic_Config.Module'(My_Modules.Module with null record))
       & Module_If (True, "Config Saving", Registrations.Config_Saving.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Heater_Hardware'Length > 0,
            "Blocking Tracker",
            Registrations.Blocking_Tracker.Module'(My_Modules.Module with null record))
       & Module_If (True, "Dwell", Registrations.Dwell.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Fan_Hardware'Length > 0,
            "Fans",
            Registrations.Fans.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Heater_Hardware'Length > 0,
            "Heaters",
            Registrations.Heaters.Module'(My_Modules.Module with null record))
       & Module_If (True, "Homing", Registrations.Homing.Module'(My_Modules.Module with null record))
       & Module_If (True, "Idle Emitter", Registrations.Idle_Emitter.Module'(My_Modules.Module with null record))
       & Module_If (True, "Input Shapers", Registrations.Input_Shapers.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Input_Switch_Hardware'Length > 0,
            "Input Switches",
            Registrations.Input_Switches.Module'(My_Modules.Module with null record))
       & Module_If
           (True,
            "Internal Status Reporter",
            Registrations.Internal_Status_Reporter.Module'(My_Modules.Module with null record))
       & Module_If
           (True,
            "Machine Idle Timeout",
            Registrations.Machine_Idle_Timeout.Module'(My_Modules.Module with null record))
       & Module_If (True, "Machine Name", Registrations.Machine_Name.Module'(My_Modules.Module with null record))
       & Module_If (True, "Smart Plug", Registrations.Smart_Plugs.Module'(My_Modules.Module with null record))
       & Module_If (True, "Motion", Registrations.Motion.Module'(My_Modules.Module with null record))
       & Module_If (True, "Motor Drivers", Registrations.Motor_Drivers.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Has_Motor_Kind (Basic_Motor_Kind),
            "Basic Motor Drivers",
            Registrations.Basic_Motor_Drivers.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Has_Motor_Kind (TMC2240_UART_Kind),
            "TMC2240 Drivers",
            Registrations.TMC2240_Drivers.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Has_Motor_Kind (TMC2240_UART_Kind),
            "StallGuard Calibration",
            Registrations.StallGuard_Calibration.Module'(My_Modules.Module with null record))
       & Module_If (True, "Kinematics", Registrations.Kinematics.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Power_Control_Hardware.Turn_On /= null,
            "Power Control",
            Registrations.Power_Control.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Tachometer_Hardware'Length > 0,
            "Tachometers",
            Registrations.Tachometers.Module'(My_Modules.Module with null record))
       & Module_If
           (Include_Unsupported or else Hardware.Thermistor_Hardware'Length > 0,
            "Thermistors",
            Registrations.Thermistors.Module'(My_Modules.Module with null record)));

   Active_Modules : constant Module_Maps.Map :=
     Add_Extra_Modules
       (Default_Modules => Get_Default_Modules (Include_Unsupported => False),
        Reserved_Names  => Get_Default_Modules (Include_Unsupported => True),
        Extra_Modules   => Extra_Modules);
   --  Every default module's name is reserved, not only those of the defaults this board's hardware selects, so that
   --  adding hardware to a board later cannot make one of its Extra_Modules keys collide.

   Active_Module_Config_Schemas : constant Config.Config_Schema_Maps.Map :=
     [for C in Active_Modules.Iterate use Module_Maps.Key (C) => Module_Maps.Element (C).Config_Schema];

   Active_Module_Status_Schemas : constant Status_Manager.Status_Module_Maps.Map :=
     [for C in Active_Modules.Iterate use Module_Maps.Key (C) => Module_Maps.Element (C).Status_Schema];

   My_Status_Data : constant Status_Manager.Status_Data_Collection :=
     Status_Manager.Build_Collection (Active_Module_Status_Schemas);

   Scratch_Status_Data : constant Status_Manager.Status_Data_Collection :=
     Status_Manager.Build_Collection (Active_Module_Status_Schemas);
   --  Receives the status values of temporary instances, those created to validate a config and the estimation
   --  instances that dispatch can update, so that they never reach the live status. Nothing reads it.

   package Module_Instance_Vectors is new
     Ada.Containers.Vectors
       (Positive,
        My_Modules.Module_Instance_Shared_Pointers.Ref,
        "=" => My_Modules.Module_Instance_Shared_Pointers."=");

   procedure Migrate_Active_Module_Config is new Migrate_Module_Config (Active_Modules);

   Active_Config_File : constant Config.Config_File :=
     Config.Create (Config_Path, Active_Module_Config_Schemas, Config_Overrides, Migrate_Active_Module_Config'Access);

   function Board_Documentation
     (Module_Name : Virtual_String; Path : Config.Config_Data_Paths.Vector) return Virtual_String
   is (Get_Board_Specific_Documentation (Module_Name, Path));
   --  GNAT rejects Get_Board_Specific_Documentation'Access because it is a formal subprogram.

   protected Config_Schema is
      procedure Set (Schema : Virtual_String);
      function Get return Virtual_String;
   private
      Current : Virtual_String := Active_Config_File.Get_Schema_String;
   end Config_Schema;
   --  The configuration schema served to the web interface. It starts without the board-specific documentation, as a
   --  board may define Get_Board_Specific_Documentation after the instantiation, so calling it while the instance
   --  elaborates could raise Program_Error. Run generates the documented schema and sets it here when it starts.

   Smart_Plug_Control : aliased Prunt.Smart_Plugs.Controller;
   Smart_Plug_Worker  : Prunt.Smart_Plugs.Worker (Smart_Plug_Control'Access);

   procedure Configure_Smart_Plug;
   --  Apply the configuration module's live settings to the plug controller.

   procedure Switch_Smart_Plug (Enabled : Boolean; Accepted : out Boolean; Request : out Natural; Held : out Boolean);
   --  Request is the number of the accepted request, see Prunt.Smart_Plugs.Switch. Held is True for a power-off held
   --  until a safe shutdown has finished, which only then becomes a request, and Request is then its held number, see
   --  Prunt.Smart_Plugs.Hold_Power_Off.

   package My_Update_Checker is new Update_Checker (My_Logger, Update_Check);

   package Extra_Block_Resetting_Data_Holders is new
     Ada.Containers.Indefinite_Holders (Module_Types.Extra_Block_Resetting_Data'Class, Module_Types."=");

   type Gcode_Source_Kind is (Internal_Source, Interactive_Source, File_Source);

   type File_Run_ID is range 0 .. 2**62;
   --  Numbers the runs of G-code files, and the estimates of files that are not run, so that each can be told apart
   --  from an earlier one of the same file. It can not run out.

   type Gcode_Source (Kind : Gcode_Source_Kind := Internal_Source) is record
      case Kind is
         when Internal_Source =>
            null;

         when Interactive_Source =>
            Command_ID : Gcode_Command_ID;

         when File_Source =>
            File_Name   : Virtual_String;
            Line_Number : File_Line_Count;
            Run         : File_Run_ID;
            --  The run of the file that the line is from, or 0 for a line that is only estimated.
      end case;
   end record;

   type Gcode_Block_End_Data is new Module_Types.Extra_Block_Resetting_Data with record
      Nested_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Source      : Gcode_Source;
      Final       : Boolean;
      Live_Scales : Boolean;
   end record;
   --  Associates a module block-end handler with the G-code line which emitted it. Final is set only on the
   --  controller-added terminal block for an interactive command. Live_Scales is the Live_Scales of the planner the
   --  line used, see Block_Uses_Live_Scales.

   function Describe_Nested_Block_End (Data : Extra_Block_Resetting_Data_Holders.Holder) return Block_End_Description
   is (if Data.Is_Empty then Block_End_Description'(others => <>) else Data.Element.Describe_Block_End);
   --  Describe the module data that a controller wrapper forwards block completion to.

   overriding
   function Describe_Block_End (This : Gcode_Block_End_Data) return Block_End_Description
   is (Describe_Nested_Block_End (This.Nested_Data));

   type Loop_Move_Request is record
      Stop_Conditions : Stop_Condition_Array;
      Maximum_Travel  : Length;
   end record;
   --  A module's loop move. Setup_Loop_Move turns it into the hardware's Loop_Move_Setup once the step generator knows
   --  how far the command that the hardware repeats moves.

   type Loop_Move_Block_End_Data is new Module_Types.Extra_Block_Resetting_Data with record
      Nested_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Request     : Loop_Move_Request;
   end record;

   type Motor_Loop_Move_Block_End_Data is new Module_Types.Extra_Block_Resetting_Data with record
      Nested_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Request     : Loop_Move_Request;
      Motor       : Motor_Name;
   end record;

   type Motor_Move_Block_End_Data is new Module_Types.Extra_Block_Resetting_Data with record
      Nested_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Motor       : Motor_Name;
   end record;

   overriding
   procedure Process_After_Block (This : Loop_Move_Block_End_Data; Context : Block_End_Context'Class);
   --  Forward block completion to the module data supplied with Flush_Loop_Move.

   overriding
   function Describe_Block_End (This : Loop_Move_Block_End_Data) return Block_End_Description
   is (Describe_Nested_Block_End (This.Nested_Data));

   overriding
   procedure Process_After_Block (This : Motor_Loop_Move_Block_End_Data; Context : Block_End_Context'Class);
   --  Forward block completion to the module data supplied with Flush_Motor_Loop_Move.

   overriding
   function Describe_Block_End (This : Motor_Loop_Move_Block_End_Data) return Block_End_Description
   is (Describe_Nested_Block_End (This.Nested_Data));

   overriding
   procedure Process_After_Block (This : Motor_Move_Block_End_Data; Context : Block_End_Context'Class);
   --  Forward block completion to the module data supplied with Flush_Motor_Move.

   overriding
   function Describe_Block_End (This : Motor_Move_Block_End_Data) return Block_End_Description
   is (Describe_Nested_Block_End (This.Nested_Data));

   Hardware_Maximum_Deltas_Per_Command : constant Motor_Position :=
     [for M in Motor_Name => Hardware.Motor_Hardware (M).Maximum_Delta_Per_Command];
   Global_Delta_Velocity_Safety_Factor : constant Dimensionless := 0.999;

   function Block_Allows_Blended_Entry (Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean;
   --  Motor-selective moves change execution throughout the block, so they require a stopped entry as well as exit.

   function Block_Allows_Blended_Entry (Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean
   is (if Data.Is_Empty
       then True
       elsif Data.Element in Gcode_Block_End_Data
       then Block_Allows_Blended_Entry (Gcode_Block_End_Data (Data.Element).Nested_Data)
       else Data.Element not in Motor_Move_Block_End_Data | Motor_Loop_Move_Block_End_Data);

   function Block_Uses_Live_Scales (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean
   is (if Resetting_Data.Is_Empty
       then True
       elsif Resetting_Data.Element in Gcode_Block_End_Data
       then Gcode_Block_End_Data (Resetting_Data.Element).Live_Scales
       else False);
   --  Return whether the live feedrate and flow scales apply to the run that starts with the block ending in
   --  Resetting_Data: motion from G-code lines does, unless its flush says otherwise or it is a machine control
   --  request such as a jog, and internal motion such as a setup wizard's does not. A block with no data is a part
   --  that the planner split off a block that grew too large, which only G-code makes, so it is scaled.

   function Primary_Block_Allows_Blended_Entry (Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean
   is (Block_Allows_Blended_Entry (Data) and then Block_Uses_Live_Scales (Data));
   --  As Block_Allows_Blended_Entry, and a block that the live scales do not apply to also starts from a stop. Its
   --  end already stops, as a block whose flush has data never ends blendable, so the step generator, which decides
   --  the scales once for each run between stops, never scales part of such a block. The estimating planner must
   --  plan as the primary planner does, so it uses this too.

   Gcode_Line_Planner_Input_Reserve : constant Ada.Containers.Count_Type := 64;
   --  Free primary planner input entries to wait for before each line. A line that enqueues more than this may
   --  still wait for space from inside a module's lock, which deadlocks if the step generator needs that lock for a
   --  pause handler or a block-end handler such as M500's before it can release its block. Motion lines enqueue a few
   --  entries at most.

   Gcode_Line_Planner_Corner_Data_Reserve : constant System.Storage_Elements.Storage_Count := 250_000;
   --  Free storage in the primary planner's corner data store to wait for before each line, for the same reason as
   --  Gcode_Line_Planner_Input_Reserve. This is a quarter of the store's default 1 MB. The lines of the default
   --  modules enqueue a few items of under 200 bytes each, bookkeeping included, so even a full input queue of such
   --  items holds a fifth of the store at most and this wait never holds them up.

   package My_Motion_Planner is new
     Motion_Planner.Planner
       (Motor_Name                        => Motor_Name,
        Motor_Position_Map                => Transforms.Motor_Position_Map,
        Motor_Delta_Limits                => Motor_Position,
        Maximum_Deltas_Per_Command        => Hardware_Maximum_Deltas_Per_Command,
        Flush_Resetting_Data_Type         => Extra_Block_Resetting_Data_Holders.Holder,
        Flush_Resetting_Data_Type_Default => Extra_Block_Resetting_Data_Holders.Empty_Holder,
        Corner_Extra_Data_Type            => Module_Types.Extra_Corner_Data'Class,
        Home_Move_Minimum_Coast_Time      => 5.0 * Interpolation_Time,
        Home_Move_Maximum_Tail_Time       => Dimensionless (Maximum_Loop_Move_Tail_Length) * 0.99 * Interpolation_Time,
        Interpolation_Time                => Interpolation_Time,
        Runner_CPU                        => Motion_Planner_CPU,
        Max_Corners                       => Max_Planner_Block_Corners,
        Allow_Blended_Entry               => Primary_Block_Allows_Blended_Entry,
        Input_Queue_Wait_Threshold        => Gcode_Line_Planner_Input_Reserve,
        Extra_Data_Storage_Wait_Threshold => Gcode_Line_Planner_Corner_Data_Reserve);

   package My_Pause_Motion_Planner is new
     Motion_Planner.Planner
       (Motor_Name                        => Motor_Name,
        Motor_Position_Map                => Transforms.Motor_Position_Map,
        Motor_Delta_Limits                => Motor_Position,
        Maximum_Deltas_Per_Command        => Hardware_Maximum_Deltas_Per_Command,
        Flush_Resetting_Data_Type         => Extra_Block_Resetting_Data_Holders.Holder,
        Flush_Resetting_Data_Type_Default => Extra_Block_Resetting_Data_Holders.Empty_Holder,
        Corner_Extra_Data_Type            => Module_Types.Extra_Corner_Data'Class,
        Home_Move_Minimum_Coast_Time      => 5.0 * Interpolation_Time,
        Home_Move_Maximum_Tail_Time       => Dimensionless (Maximum_Loop_Move_Tail_Length) * 0.99 * Interpolation_Time,
        Interpolation_Time                => Interpolation_Time,
        Max_Corners                       => 100,
        Allow_Blended_Entry               => Block_Allows_Blended_Entry);

   type Estimate_Corner_Data is null record;
   --  Stands in for each item of corner data on the estimating planner, which never processes it. The per-corner and
   --  per-block counts of corner data still end blocks where they end on the machine. The storage limit is never
   --  reached on the estimating planner, but the count limits are reached long before it on the machine too.

   package My_Estimating_Motion_Planner is new
     Motion_Planner.Planner
       (Motor_Name                        => Motor_Name,
        Motor_Position_Map                => Transforms.Motor_Position_Map,
        Motor_Delta_Limits                => Motor_Position,
        Maximum_Deltas_Per_Command        => Hardware_Maximum_Deltas_Per_Command,
        Flush_Resetting_Data_Type         => Extra_Block_Resetting_Data_Holders.Holder,
        Flush_Resetting_Data_Type_Default => Extra_Block_Resetting_Data_Holders.Empty_Holder,
        Corner_Extra_Data_Type            => Estimate_Corner_Data,
        Home_Move_Minimum_Coast_Time      => 5.0 * Interpolation_Time,
        Home_Move_Maximum_Tail_Time       => Dimensionless (Maximum_Loop_Move_Tail_Length) * 0.99 * Interpolation_Time,
        Interpolation_Time                => Interpolation_Time,
        Max_Corners                       => Max_Planner_Block_Corners,
        Allow_Blended_Entry               => Primary_Block_Allows_Blended_Entry,
        Input_Queue_Wait_Threshold        => Gcode_Line_Planner_Input_Reserve,
        Extra_Data_Storage_Wait_Threshold => Gcode_Line_Planner_Corner_Data_Reserve,
        Estimation_Mode                   => True,
        Prepare_Planner_Task              => Idle_Scheduling.Use_Idle_Scheduling);
   --  Plans print-time estimates with the primary planner's limits, so that its blocks end where the machine's do. Its
   --  tasks float on any CPU at idle priority, so that only idle time is spent on estimates.

   procedure Start_Planner_Block
     (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder; Last_Command_Index : Command_Index);
   --  Receive notification that step generation has started a planner block.

   procedure Enqueue_Command_Internal
     (Pos             : Position;
      Motor_Pos       : Motor_Position;
      Index           : Command_Index;
      Safe_Stop_After : Boolean;
      Vel_Ratio       : Dimensionless);
   --  Record the cartesian position for Index and forward the corresponding motor command to the hardware queue.

   procedure Start_Corner (Last_Command_Index : Command_Index; Data : Module_Types.Extra_Corner_Data'Class);
   --  Process a corner's extra data after the final command reaching that corner has been queued.

   procedure Finish_Planner_Block
     (Resetting_Data       : Extra_Block_Resetting_Data_Holders.Holder;
      Next_Block_Pos       : Position;
      Next_Block_Motor_Pos : Motor_Position;
      Last_Command_Index   : Command_Index);
   --  Record where the next block starts, process block-reset data, and reset the hardware position when step
   --  generation finishes a planner block.

   procedure Handle_Pause (Pause_Position : Position; Last_Command_Index : Command_Index);
   --  Ask registered pause handlers to build a pause plan from Pause_Position: Motion first, then the others in
   --  initialization order.

   procedure Handle_Resume (Pause_Position : Position; Last_Command_Index : Command_Index);
   --  Ask registered pause handlers, in the reverse of Handle_Pause's order, to build the resume plan from
   --  Pause_Position.

   function Is_Pause_Plan_Done (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean;
   --  Return True when Resetting_Data marks the terminal block of a generated pause or resume plan.

   function Gcode_Cancellation_Is_Active return Boolean;
   --  Return True while a G-code cancellation barrier is active.

   function Loop_Move_Request_Of (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder) return Loop_Move_Request;
   --  Return the loop move that a loop-move block's data requests.

   procedure Check_Loop_Move (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder; Repeated_Step : Length);
   --  Before a loop-move block starts, raise Loop_Move_Rejected, reported as a recoverable error, when the repetitions
   --  of a command that moves Repeated_Step that cover the requested maximum travel do not fit in a Loop_Move_Count.

   procedure Setup_Loop_Move (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder; Repeated_Step : Length);
   --  Configure the hardware from the loop-move block data, allowing the repetitions of a command that moves
   --  Repeated_Step that cover the requested maximum travel. Check_Loop_Move has checked that they fit in a
   --  Loop_Move_Count.

   function Pin_Motor_To_Block_Start
     (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Transform      : Transforms.Kinematic_Transform;
      Motor          : Motor_Name) return Boolean;
   --  Return whether the step generator must pin Motor at its block-start position.

   package My_Step_Generator is new
     Step_Generator
       (Planner                      => My_Motion_Planner,
        Pause_Planner                => My_Pause_Motion_Planner,
        Motor_Name                   => Motor_Name,
        Setup_Loop_Move              => Setup_Loop_Move,
        Check_Loop_Move              => Check_Loop_Move,
        Pin_Motor_To_Block_Start     => Pin_Motor_To_Block_Start,
        Block_Uses_Live_Scales       => Block_Uses_Live_Scales,
        Maximum_Live_Flow_Scale      => Maximum_Live_Flow_Scale,
        Live_Scale_Overshoot         => Live_Scale_Overshoot,
        Kinematic_Transform          => Transforms.Kinematic_Transform,
        Transform_To_Motor_Position  => Transforms.To_Motor_Position,
        Transform_Motor_Affects_Axis => Transforms.Motor_Affects_Axis,
        Motor_Position               => Motor_Position,
        Motor_Delta_Limits           => Motor_Position,
        Maximum_Deltas_Per_Command   => Hardware_Maximum_Deltas_Per_Command,
        Extrusion_Is_Allowed         => My_Default_Modules_Children.Heaters.Extrusion_Is_Allowed,
        Start_Planner_Block          => Start_Planner_Block,
        Start_Pause_Planner_Block    => Start_Planner_Block,
        Enqueue_Command              => Enqueue_Command_Internal,
        Start_Corner                 => Start_Corner,
        Start_Pause_Corner           => Start_Corner,
        Finish_Planner_Block         => Finish_Planner_Block,
        Finish_Pause_Planner_Block   => Finish_Planner_Block,
        Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
        Handle_Pause                 => Handle_Pause,
        Handle_Resume                => Handle_Resume,
        Cancellation_Is_Active       => Gcode_Cancellation_Is_Active,
        Wait_Until_Idle              => Wait_Until_Idle,
        Interpolation_Time           => Interpolation_Time,
        Runner_CPU                   => Step_Generator_CPU);

   My_Gcode_Queue : Gcode_Queues.Queue;

   function Get_Status_Values_String return Virtual_String
   is (My_Status_Data.JSON_Data);
   --  Return the current status values encoded as JSON for the web server.

   function Get_Config_Save_Count return Config.Save_Counter
   is (Active_Config_File.Last_Save);

   Active_Module_Gcode_Dispatch_Map : constant Gcode_Dispatch_Maps.Map := Build_Gcode_Dispatch_Map (Active_Modules);

   Active_Module_Gcode_JSON_String : constant Virtual_String := Build_Gcode_JSON (Active_Modules).Write;

   function Get_Busy_Reason return Virtual_String
   is (My_Gcode_Queue.Claim_Reason);
   --  Return why G-code is refused for now, such as a running setup wizard, or an empty string.

   function Get_Wizard_List return Virtual_String;
   --  Return the setup wizards that the running modules offer, with whether each can run now, as JSON.

   function Get_Wizard_List_Revision return Natural;
   --  Return a number that changes whenever the modules offering setup wizards are loaded or cleared, such as when
   --  the runtime starts or reloads, so web clients know to fetch the wizard list again.

   function Get_Wizard_State return Virtual_String;
   --  Return the state of the active or last setup wizard run as JSON.

   procedure Handle_Wizard_Request
     (Action : String; Request : Virtual_String; Status : out Positive; Response : out Virtual_String);
   --  Start, answer, cancel or dismiss a setup wizard run for the web server. Cancelling waits as Cancel_Gcode does,
   --  so the web server does it from its cancellation task.

   package My_Web_Server is new
     Web_Server
       (Apply_Config_Patch          => Apply_Untrusted_Config_Patch,
        My_Logger                   => My_Logger,
        My_Update_Checker           => My_Update_Checker,
        Submit_Gcode_Command        => Submit_Gcode_Command,
        Submit_Gcode_File           => Submit_Gcode_File,
        Parse_Machine_Control       => Parse_Machine_Control,
        Submit_Machine_Control      => Submit_Machine_Control,
        Submit_Print_Time_Estimate  => Submit_Print_Time_Estimate,
        Forget_Replaced_File        => Forget_Replaced_File,
        Pause_Stepgen               => Pause_Stepgen,
        Resume_Stepgen              => Resume_Stepgen,
        Cancel_Gcode                => Cancel_Gcode,
        Emergency_Stop              => Emergency_Stop,
        Reload_Server               => Reload_Server,
        Get_Extra_HTTP_Content      => Get_Extra_HTTP_Content,
        Release_Extra_HTTP_Content  => Release_Extra_HTTP_Content,
        Exception_Occurrence_Holder => Exception_Occurrence_Holder.all,
        Get_Config_Schema_String    => Get_Config_Schema_String,
        Status_Schema_String        => My_Status_Data.JSON_Schema,
        Gcode_JSON_String           => Active_Module_Gcode_JSON_String,
        Get_Status_Values_String    => Get_Status_Values_String,
        Get_Config_Save_Count       => Get_Config_Save_Count,
        Get_Smart_Plug              => Smart_Plug_Control.Status_JSON,
        Switch_Smart_Plug           => Switch_Smart_Plug,
        Get_Busy_Reason             => Get_Busy_Reason,
        Get_Wizard_List             => Get_Wizard_List,
        Get_Wizard_List_Revision    => Get_Wizard_List_Revision,
        Get_Wizard_State            => Get_Wizard_State,
        Handle_Wizard_Request       => Handle_Wizard_Request,
        Port                        => Web_Server_Port);

   function Recursive_Module_Initialization
     (Report_Config_Error : access procedure (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String);
      My_Config_File      : Config.Config_File;
      Log_Dependency_Tree : Boolean := False;
      Use_Scratch_Status  : Boolean) return Module_Instance_Maps.Map;
   --  Initialize every active module after recursively satisfying its dependencies. Instances publish their status to
   --  Scratch_Status_Data instead of the live status when Use_Scratch_Status is True, which every caller other than
   --  the one creating the active instances must ask for.

   protected Patch_Processor is
      procedure Apply
        (Patch    : Virtual_String;
         Result   : out Virtual_String;
         Revision : out Virtual_String;
         Errors   : out Config.Config_Error_Vectors.Vector;
         Conflict : out Boolean);
   private
      Cached_Result       : Virtual_String;
      Cached_Revision     : Virtual_String;
      Cached_Errors       : Config.Config_Error_Vectors.Vector;
      Cached_Save_Counter : Config.Save_Counter;
      Has_Cache           : Boolean := False;
   end Patch_Processor;

   protected Reload_Signal is
      entry Wait (Power_Off : out Boolean);
      procedure Signal;
      procedure Request_Power_Off (Queued : out Boolean);
      procedure Request_Power_Off (Queued : out Boolean; Request : out Natural);
      --  As above, and when queued, set Request to the number that Smart_Plug_Control holds the power-off under.
      procedure Mark_Startup_Done;
      procedure Reset_Configuration;
      function Startup_Is_Done return Boolean;
      --  True once Run has started.
   private
      Reload_Requested    : Boolean := False;
      Power_Off_Requested : Boolean := False;
      Startup_Done        : Boolean := False;
   end Reload_Signal;

   procedure Signal_Reload;
   --  Forward a reload request to Reload_Signal so the controller task can process it safely.

   procedure Catch_Up_Planner_State_Handlers (Executed_Corner_ID : Planner_Corner_ID);
   --  Notify loaded planner-state handlers that all primary planner corners up to Executed_Corner_ID have executed.
   --  Handlers should commit any speculative state anchored at or before this ID and leave later state pending.

   procedure Prepare_Config_For_Save_Handlers;
   --  Notify loaded config-save preparers to copy their current runtime state into their registered Config_Data
   --  handles before config saving persists those handles.

   procedure Handle_Cancellation_Handlers
     (Executed_Corner_ID      : Planner_Corner_ID;
      Cancellation_Barrier_ID : Planner_Corner_ID;
      Current_Position        : Position);
   --  Notify loaded cancellation handlers after G-code intake has been stopped, in-flight G-code processing has
   --  drained, the step generator has stopped and the hardware has executed every command it queued.
   --  Executed_Corner_ID is the last primary planner corner executed before cancellation.
   --  Cancellation_Barrier_ID is the last primary planner corner assigned before the pending planner work is flushed.
   --  Current_Position is the physical position that planning will restart from.

   Startup_Position : constant Position := [others => 0.0 * mm];

   type Gcode_Command_Lifecycle_State is (Queued_State, Running_State);

   package Gcode_Command_Lifecycle_Maps is new
     Ada.Containers.Ordered_Maps (Gcode_Command_ID, Gcode_Command_Lifecycle_State);

   package Gcode_Command_ID_Vectors is new Ada.Containers.Vectors (Positive, Gcode_Command_ID);

   protected Gcode_Command_Lifecycle is
      procedure Prepare_Submission (Command_ID : out Gcode_Command_ID);
      procedure Prepare_Idle_Submission (Command_ID : out Gcode_Command_ID);
      --  As Prepare_Submission, but only while no other interactive command or control request is queued or running.
      --  Command_ID is 0 when one is.
      procedure Reject_Submission (Command_ID : Gcode_Command_ID);
      procedure Mark_Running (Command_ID : Gcode_Command_ID; Changed : out Boolean);
      procedure Mark_Terminal (Command_ID : Gcode_Command_ID; Changed : out Boolean);
      function Is_Active (Command_ID : Gcode_Command_ID) return Boolean;
      function Any_Active return Boolean;
      --  Return whether an interactive command or control request is queued or running.
      function Others_Active (Command_ID : Gcode_Command_ID) return Boolean;
      --  Return whether an interactive command or control request other than Command_ID is queued or running.
      procedure Cancel_All (Command_IDs : out Gcode_Command_ID_Vectors.Vector);
      procedure Reset;
   private
      Next_Command_ID : Gcode_Command_ID := 0;
      Active_Commands : Gcode_Command_Lifecycle_Maps.Map;
   end Gcode_Command_Lifecycle;

   procedure Publish_Gcode_Command_Update
     (Command_ID : Gcode_Command_ID; Kind : Gcode_Command_Update_Kind; Message : Virtual_String := "");
   --  Broadcast an interactive command update through the web server.

   type Idle_Notification_Phase is (Active, Starting_Idle, Idle, Ending_Idle);

   type Idle_Activity_Generation is mod 2**64;

   type Idle_Completion_Serial is mod 2**64;

   type Idle_Activity_Completion is record
      Generation         : Idle_Activity_Generation;
      Completion_Serial  : Idle_Completion_Serial;
      Last_Command_Index : Command_Index;
   end record;

   protected Idle_Notification_State is
      procedure Reset;
      --  Discard all tracked activity and pending completions for a fresh controller run. Any completion already held
      --  by the notification worker is invalidated by advancing the generation.

      entry Begin_Activity (Notify : out Boolean);
      --  Record the start of a planner block before it can emit commands. Notify is True only when this is the first
      --  activity after an idle interval, in which case the caller must emit Idle_End and then call Finish_Idle_End.

      procedure Finish_Idle_End;
      --  Complete an Idle_End notification and mark the controller active.

      procedure Complete_Activity (Last_Command_Index : Command_Index);
      --  Record that a planner block and its block-end handler have finished. When this completes the outermost active
      --  block, publish Last_Command_Index for the notification worker to wait on.

      entry Abandon_Activities (Last_Command_Index : Command_Index);
      --  Discard activities interrupted by cancellation. If the controller was active, publish Last_Command_Index as
      --  the new completion boundary; if it was already idle, preserve the idle state without another notification.

      procedure Publish_Completion_When_Inactive (Last_Command_Index : Command_Index);
      --  Publish a completion boundary only when no planner block is active. Used to establish the initial idle state
      --  after module startup.

      entry Wait_For_Completion (Completion : out Idle_Activity_Completion);
      --  Wait for and consume the newest completion boundary that the notification worker must observe.

      procedure Begin_Idle (Completion : Idle_Activity_Completion; Notify : out Boolean);
      --  Begin an Idle_Start transition if Completion is still the newest boundary and no activity has since started.
      --  Notify is True only when the caller must emit Idle_Start and then call Finish_Idle.

      procedure Finish_Idle;
      --  Complete an Idle_Start notification and allow a waiting activity start to emit Idle_End.

      entry Begin_Hold (Notify : out Boolean);
      --  Keep the controller active, for a setup wizard that may wait a long time for an answer. Notify is True only
      --  when the controller was idle, in which case the caller must emit Idle_End and then call Finish_Idle_End.

      procedure End_Hold (Last_Command_Index : Command_Index);
      --  End a hold and publish Last_Command_Index, so that Idle_Start follows once the hardware has executed it.
   private
      Hold                     : Boolean := False;
      Phase                    : Idle_Notification_Phase := Active;
      Generation               : Idle_Activity_Generation := 0;
      Active_Activity_Count    : Natural := 0;
      Latest_Completion_Serial : Idle_Completion_Serial := 0;
      Completion_Pending       : Boolean := False;
      Pending_Completion       : Idle_Activity_Completion :=
        (Generation => 0, Completion_Serial => 0, Last_Command_Index => 0);
   end Idle_Notification_State;

   protected type Handler_Instances is
      procedure Load (New_Handlers : Module_Instance_Vectors.Vector);
      procedure Clear;
      procedure Snapshot (Result : out Module_Instance_Vectors.Vector);
      function Revision return Natural;
      --  Changes, wrapping to 0, whenever Load or Clear replaces the handlers.
   private
      Handlers         : Module_Instance_Vectors.Vector;
      Current_Revision : Natural := 0;
   end Handler_Instances;

   Pause_Handler_Instances         : Handler_Instances;
   Planner_State_Handler_Instances : Handler_Instances;
   Config_Save_Preparer_Instances  : Handler_Instances;
   Cancellation_Handler_Instances  : Handler_Instances;
   Idle_Notification_Instances     : Handler_Instances;
   Extrusion_Validator_Instances   : Handler_Instances;
   Motion_Preparer_Instances       : Handler_Instances;
   Wizard_Provider_Instances       : Handler_Instances;
   Live_Control_Instances          : Handler_Instances;
   --  The Heaters and Dwell module instances, which Submit_Machine_Control sets heater targets on and continues user
   --  waits on directly.
   --  We use these wrappers because the instances need to be accessed from multiple threads.

   Wizard_Run_State : Wizards.Run_State;
   --  The active or last setup wizard run. A run owns the primary planner from Handle_Wizard_Request starting it until
   --  the wizard task ends it: the G-code queue is claimed for it, so no G-code is processed meanwhile. A run only
   --  starts once earlier G-code has run on the hardware and while the machine is not paused. Its session is open
   --  while the wizard task of a started controller run can take a run.

   protected Gcode_Cancellation_Barrier is
      entry Start_Cancellation;
      --  Begin a cancellation barrier. This entry is only open when no cancellation is active. Callers that should
      --  reject duplicate cancellation requests must use a conditional entry call. This rejects new work but does
      --  not wait for already-started submissions or line processing to finish.

      procedure Finish_Cancellation;
      --  End the active cancellation barrier and allow queued submissions and line processing to start again.

      procedure Hand_Over_Cancellation;
      --  End the caller's part in the active cancellation barrier but leave the barrier active for the shutdown that
      --  is ending the run, which takes it over with Take_Over_Cancellation. Only call this once that shutdown is
      --  certain: nothing else ends the barrier until the controller's next run starts. Ending it instead would let
      --  work that it holds back go on until the shutdown starts its own, such as a resume plan whose reheat wait it
      --  cut short, or the next queued line.

      entry Take_Over_Cancellation;
      --  Begin the shutdown's cancellation barrier. This entry is open when no cancellation is active, or when the
      --  active one has been handed over with Hand_Over_Cancellation, which it then continues without the barrier
      --  ending in between.

      entry Start_Submission;
      --  Register a G-code command or file submission. This entry is only open when no cancellation is active.
      --  Successful calls must be paired with Finish_Submission.

      procedure Finish_Submission;
      --  Mark one active G-code submission as finished.

      entry Start_Line;
      --  Register processing of one dequeued G-code line. This entry is only open when no cancellation is active.
      --  Successful calls must be paired with Finish_Line. A cancellation may have finished between the dequeue and
      --  this call without waiting for the line, so callers must drop the line if the queue reports it stale.

      procedure Finish_Line;
      --  Mark the current G-code line as finished.

      entry Wait_Until_Not_Processing;
      --  Wait until no G-code line is being processed and no command or file submission is active.

      entry Wait_Until_Not_Submitting;
      --  Wait until no command or file submission is active.

      entry Wait_Until_Not_Cancelling;
      --  Wait until the active cancellation barrier has finished.

      function Is_Cancellation_Active return Boolean;
      --  Return True while a cancellation barrier is active, including one handed over and not yet taken over.

   private
      Processing_Line          : Boolean := False;
      Active_Submissions       : Natural := 0;
      Cancellation_Active      : Boolean := False;
      Cancellation_Handed_Over : Boolean := False;
      --  The active cancellation has been handed over and waits for Take_Over_Cancellation.
   end Gcode_Cancellation_Barrier;

   type Homed_Axis_Array is array (Axis_Name) of Boolean;
   type Homing_Update_Generation is mod 2**64;
   type Homing_Update_Generation_Array is array (Axis_Name) of Homing_Update_Generation;
   type Homing_Update_Processed_Array is array (Axis_Name) of Boolean;

   protected type Planner_State_Type is
      procedure Reset;
      function Get_Last_Position return Position;
      function Get_Last_Kinematic_Parameters return Motion_Planner.Kinematic_Parameters;
      function Get_Homed_Axes return Homed_Axis_Array;
      procedure Set_Last_Position (Pos : Position);
      function Next_Move_Starts_From_Stop return Boolean;
      procedure Set_Next_Move_Starts_From_Stop (Value : Boolean);
      --  Record whether the last motion-relevant input queued was a stop (True) or a move (False).
      procedure Set_Last_Kinematic_Parameters (Params : Motion_Planner.Kinematic_Parameters);
      procedure Set_Homed_Axes (Axes : Homed_Axis_Array);
      procedure Mark_Axis_Homed (Axis : Axis_Name);
      procedure Mark_Axis_Unhomed (Axis : Axis_Name);
      function Axis_Is_Homed (Axis : Axis_Name) return Boolean;
      procedure Start_Homing_Update (Axis : Axis_Name; Generation : out Homing_Update_Generation);
      procedure Apply_Homing_Update (Axis : Axis_Name; Homed : Boolean; Generation : Homing_Update_Generation);
      function Homing_Update_Completed (Axis : Axis_Name; Generation : Homing_Update_Generation) return Boolean;
   private
      Last_Position             : Position := [others => 0.0 * mm];
      Starts_From_Stop          : Boolean := True;
      Last_Kinematic_Parameters : Motion_Planner.Kinematic_Parameters := (others => <>);
      Homed_Axes                : Homed_Axis_Array := [others => False];
      Homing_Update_Generations : Homing_Update_Generation_Array := [others => 0];
      Homing_Updates_Processed  : Homing_Update_Processed_Array := [others => True];
   end Planner_State_Type;

   Primary_Planner_State  : Planner_State_Type;
   Pause_Planner_State    : Planner_State_Type;
   Pause_Default_State    : Planner_State_Type;
   Estimate_Planner_State : Planner_State_Type;

   type Planner_Target_Kind is (Primary_Planner_Target, Pause_Planner_Target, Estimate_Planner_Target);
   --  Estimate_Planner_Target plans a print-time estimate on My_Estimating_Motion_Planner, for estimation instances of
   --  the modules. Nothing it plans is executed.

   type Planner_Wrapper is new Generic_Types.Planner_Interface with record
      Startup_Mode : Boolean := False;
      Target       : Planner_Target_Kind := Primary_Planner_Target;
      Source       : Gcode_Source := (Kind => Internal_Source);
      Live_Scales  : Boolean := True;
      --  False for a machine control request, such as a jog, whose motion the live feedrate and flow scales must not
      --  change. Only matters for a G-code Source.
   end record;

   function Build_Block_End_Data
     (This        : Planner_Wrapper;
      Extra_Data  : Extra_Block_Resetting_Data'Class;
      Final       : Boolean := False;
      Live_Scales : Boolean := True) return Extra_Block_Resetting_Data_Holders.Holder;
   --  Wrap block-end data with This's G-code source when it has one. The live scales apply to the block only if both
   --  Live_Scales and This.Live_Scales say so, see Block_Uses_Live_Scales. For the estimating planner, also tell
   --  Estimates.Note_Estimate_Flush about the block end that the data is for.

   procedure Flush_Final_Interactive_Command (This : Planner_Wrapper);
   --  Append the terminal full block for an interactively submitted command.

   type Axis_Homing_Update_Event is new Module_Types.Extra_Block_Resetting_Data with record
      Target     : Planner_Target_Kind;
      Axis       : Axis_Name;
      Homed      : Boolean;
      Generation : Homing_Update_Generation;
   end record;

   overriding
   procedure Process_After_Block (This : Axis_Homing_Update_Event; Context : Block_End_Context'Class);
   --  Apply a homing-state update once execution reaches its planner block.

   overriding
   function Describe_Block_End (This : Axis_Homing_Update_Event) return Block_End_Description
   is ((Reason => (if This.Homed then "Marking an axis homed" else "Marking an axis unhomed"), others => <>));

   type Pause_Plan_End_Event is new Module_Types.Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Pause_Plan_End_Event; Context : Block_End_Context'Class);
   --  Process the marker at the terminal block of a pause plan.

   type Pause_Park_Done_Event is new Module_Types.Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Pause_Park_Done_Event; Context : Block_End_Context'Class);
   --  Wait for the hardware to execute Motion's pause park, which ends the block, so that the pause work of the other
   --  modules only runs once the machine is parked.

   type Axis_Motors_Enabled_Array is array (Axis_Name) of Boolean;

   function Axis_Motors_Enabled return Axis_Motors_Enabled_Array;
   --  Return, for each axis, whether every Motion_Preparer module reports every motor that moves it as on now.

   type Pause_Context_Data is new Pause_Context with record
      Pause_Position     : Position;
      Last_Command_Index : Command_Index;
      Motors_Enabled     : Axis_Motors_Enabled_Array;
      Extrusion_Allowed  : Boolean;
   end record;

   overriding
   function Get_Pause_Position (This : Pause_Context_Data) return Position;
   --  Return the physical position at which pause handling began.

   overriding
   function Get_Last_Command_Index (This : Pause_Context_Data) return Command_Index;
   --  Return the last command index assigned before pause handling began.

   overriding
   function Axis_Motors_Are_Enabled (This : Pause_Context_Data; Axis : Axis_Name) return Boolean;
   --  Return whether the motors moving Axis were on when pause or resume handling began.

   overriding
   function Extrusion_Is_Allowed (This : Pause_Context_Data) return Boolean;
   --  Return whether the extruder temperature allowed extrusion when pause or resume handling began.

   type Planner_Block_End_Context is limited new Module_Types.Block_End_Context with record
      Last_Command_Index       : Command_Index;
      State_Catch_Up_Corner_ID : Planner_Corner_ID;
      Source                   : Gcode_Source;
   end record;

   overriding
   function Get_Last_Position (This : Planner_Wrapper) return Position;
   --  Return the tracked endpoint of the planner selected by This.

   overriding
   function Next_Move_Starts_From_Stop (This : Planner_Wrapper) return Boolean;
   --  Report whether the primary planner has queued no move since its last stop. False for the pause planner.

   overriding
   function Get_Last_Kinematic_Parameters (This : Planner_Wrapper) return Motion_Planner.Kinematic_Parameters;
   --  Return the tracked kinematic parameters of the planner selected by This.

   overriding
   function Get_State_Anchor_Corner_ID (This : Planner_Wrapper) return Planner_Corner_ID;
   --  Return the primary-planner corner that anchors speculative module state for This's target planner.

   overriding
   function Get_Last_Executed_Corner_ID (This : Planner_Wrapper) return Planner_Corner_ID;
   --  Return the last primary-planner corner whose final step-generator command has been queued.

   overriding
   procedure Mark_Axis_Homed (This : Planner_Wrapper; Axis : Axis_Name);
   --  Mark Axis homed after a blocking primary-planner marker reaches execution, unless cancellation supersedes it.

   overriding
   procedure Mark_Axis_Unhomed (This : Planner_Wrapper; Axis : Axis_Name);
   --  Mark Axis unhomed immediately, then block on a primary-planner marker unless cancellation supersedes it.

   overriding
   function Axis_Is_Homed (This : Planner_Wrapper; Axis : Axis_Name) return Boolean;
   --  Report whether Axis is marked as homed.

   overriding
   function Cancellation_Is_Active (This : Planner_Wrapper) return Boolean;
   --  Report whether cancellation is currently interrupting primary G-code processing.

   overriding
   function Is_Estimate (This : Planner_Wrapper) return Boolean
   is (This.Target = Estimate_Planner_Target);

   overriding
   function Get_Last_Command_Index (This : Planner_Block_End_Context) return Command_Index;
   --  Return the final command index assigned to the completed planner block.

   overriding
   procedure Wait_For_Idle (This : Planner_Block_End_Context);
   --  Wait until hardware has completed every command through This's final command index.

   overriding
   procedure Catch_Up_Planner_State (This : Planner_Block_End_Context);
   --  Commit speculative module state through the corner recorded for this completed block.

   overriding
   procedure Prepare_Config_For_Save (This : Planner_Block_End_Context);
   --  Ask registered modules to copy their current runtime state into their savable configuration handles.

   overriding
   procedure Log (This : Planner_Block_End_Context; Message : Virtual_String);
   --  Route command output to an interactive card or source-prefixed global log entry.

   overriding
   procedure Log_If_Interactive (This : Planner_Block_End_Context; Message : Virtual_String);
   --  Route output only when This belongs to an interactive command.

   overriding
   function Cancellation_Is_Active (This : Planner_Block_End_Context) return Boolean;
   --  Report whether the G-code cancellation barrier is active, which covers both cancellation and shutdown.

   overriding
   function Extrusion_Is_Allowed (This : Planner_Block_End_Context) return Boolean;
   --  Return the measured permission that the step generator checks before it moves E.

   overriding
   procedure Validate_Extrusion (This : Planner_Wrapper; E_Delta : Length);
   --  Check queued heater setpoints before accepting user extrusion commands.

   type Moving_Axis_Array is array (Axis_Name) of Boolean;

   procedure Prepare_Motors_For_Motion (This : Planner_Wrapper; Moving_Axes : Moving_Axis_Array);
   --  Pass the motors that a move changing Moving_Axes steps to every Motion_Preparer module, which may queue
   --  block-end work such as turning motors on ahead of the move. Call this after the move's checks and before it is
   --  queued. A pause or resume plan does not change motor state, so for one this instead raises Constraint_Error if
   --  any of those motors is off.

   overriding
   procedure Prepare_Axis_For_Motion (This : Planner_Wrapper; Axis : Axis_Name);
   --  Prepare the motors that move Axis as a move on Axis would.

   overriding
   procedure Add_Corner
     (This          : Planner_Wrapper;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False);
   --  Queue a linear move on This's selected planner and update its tracked endpoint.

   overriding
   procedure Add_Helix
     (This          : Planner_Wrapper;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True);
   --  Queue a helical move on This's selected planner and update its tracked endpoint.

   overriding
   procedure Add_Corner_Data (This : Planner_Wrapper; Corner_Data : Extra_Corner_Data'Class);
   --  Attach extra data to the latest corner of This's selected planner.

   overriding
   procedure Flush
     (This        : Planner_Wrapper;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);
   --  Queue a flush on This's selected planner, carrying Extra_Data to block completion.

   overriding
   function Flush_Loop_Move
     (This            : Planner_Wrapper;
      Stop_Conditions : Stop_Condition_Array;
      Maximum_Travel  : Length;
      Extra_Data      : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time     : Time := 0.0 * s)
      return Position_Offset;
   --  Queue a primary-planner loop move.

   overriding
   function Flush_Motor_Loop_Move
     (This           : Planner_Wrapper;
      Motor          : Motor_Name;
      Stop_Condition : Generic_Types.Stop_Condition;
      Maximum_Travel : Length;
      Extra_Data     : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time    : Time := 0.0 * s)
      return Position_Offset;
   --  Queue a primary-planner loop move for the selected motor's independently movable group.

   overriding
   procedure Flush_Motor_Move
     (This        : Planner_Wrapper;
      Motor       : Motor_Name;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);
   --  Queue a primary-planner block in which only the selected motor's independently movable group moves.

   overriding
   procedure Resolve_Homing_Move (This : Planner_Wrapper; Stopped_Position : Position);
   --  Resolve the pending homing boundary with its true stopped position.

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Planner_Wrapper;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record));
   --  Queue a flush that changes the selected planner's kinematic parameters for subsequent motion.

   overriding
   procedure Change_Move_Limits (This : Planner_Wrapper; Limits : Motion_Planner.Motion_Limits);
   --  Cap the limits of subsequent moves on the selected planner without flushing.

   overriding
   function Get_Move_Limits (This : Planner_Wrapper) return Motion_Planner.Motion_Limits;
   --  Return the selected planner's current move caps.

   overriding
   procedure Flush_And_Reset_Position
     (This          : Planner_Wrapper;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False);
   --  Queue a flush that resets the selected planner's tracked and planned position to New_Position.

   Shutdown_In_Progress        : Boolean := False
   with Atomic, Volatile;
   Pipeline_Is_Set_Up          : Boolean := False;
   Gcode_Processor_Is_Running  : Boolean := False
   with Atomic, Volatile;
   Current_Kinematic_Transform : Transforms.Kinematic_Transform := Transforms.Default_Transform;
   --  Runtime setup state shared between Run and package-level callbacks such as G-code cancellation.
   --  Pipeline_Is_Set_Up tracks whether the planners and step generator have accepted Setup and can therefore be reset
   --  or reused safely. Current_Kinematic_Transform caches the active kinematics module's transform
   --  after startup; Cancel_Gcode resets the planners and step generator without rebuilding the module tree, so it
   --  reuses this transform to restart the same mechanical mapping at the current executed position.
   --
   --  This empty initial transform is overwritten before Pipeline_Is_Set_Up is set True.

   procedure Notify_Activity_Start;

   procedure Notify_Idle_Start (Completion : Idle_Activity_Completion);

end Prunt.Controller;
