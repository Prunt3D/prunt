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

with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Ordered_Maps;
with Prunt.Gcode_Arguments;
with Prunt.Motion_Planner;

package Prunt.Module_Types is

   use type Gcode_Arguments.Argument_Integer;

   type User_Config_Integer is range -1_000_000 .. 1_000_000 with Annotate => (Prunt_Config, User_Config);

   function Loop_Repetitions (Maximum_Travel, Repeated_Step : Length) return Dimensionless
   is (Dimensionless'Max (1.0, Dimensionless'Ceiling (Maximum_Travel / Repeated_Step + 2.0)))
   with Pre => Repeated_Step > 0.0 * mm;
   --  Return how many times the hardware may repeat a loop command that moves Repeated_Step, so that the loop move
   --  covers Maximum_Travel: enough repetitions for Maximum_Travel and two more, and at least one. The result can be
   --  larger than Loop_Move_Count'Last.

   type Planner_Interface is limited interface;
   --  Subprograms towards end of file.

   type Gcode_Argument_Allowed_Kinds is array (Gcode_Arguments.Argument_Kind) of Boolean;

   subtype Gcode_Identifier_Argument_Index is Gcode_Arguments.Arguments_Index
   with Static_Predicate => Gcode_Identifier_Argument_Index in 'G' | 'M';

   subtype Gcode_User_Argument_Index is Gcode_Arguments.Arguments_Index
   with Static_Predicate => Gcode_User_Argument_Index not in Gcode_Identifier_Argument_Index;

   type Gcode_Argument_Definition is record
      Description   : Virtual_String;
      Allowed_Kinds : Gcode_Argument_Allowed_Kinds;
   end record
   with
     Dynamic_Predicate =>
       (Allowed_Kinds with delta Gcode_Arguments.Non_Existent_Kind => False)
       /= Gcode_Argument_Allowed_Kinds'(others => False);

   package Gcode_Argument_Maps is new
     Ada.Containers.Ordered_Maps (Gcode_User_Argument_Index, Gcode_Argument_Definition);

   Gcode_Bad_Inputs_Error : exception;
   --  Raised by a module when a G-code line or machine control request is invalid. Planner work queued before the
   --  exception can not be withdrawn, so check every input before queuing anything, and a rejected line then leaves
   --  the machine and the module's state unchanged. On the machine, work that is queued anyway runs with the rejected
   --  line, as the controller ends the planner block after a rejection wherever it would after the accepted line.

   Gcode_Temporarily_Rejected_Error : exception;
   --  Raised by a module when it cannot accept more G-code right now without exceeding a bounded internal queue. The
   --  controller will flush already-accepted planner work and retry the same line later unless cancellation interrupts
   --  the retry.

   Hardware_Config_Mismatch_Error : exception;
   --  Raised by a module's Start when the connected hardware does not match the configuration. The controller reports
   --  this as a recoverable error, so the configuration can be corrected and reloaded without restarting Prunt.

   Machine_Name_Mismatch_Error : exception;
   --  Reported as a recoverable error, which stops the machine, when M16 finds that the machine name is not the one
   --  that the G-code expects.

   type Gcode_Command_Identifier is record
      Argument : Gcode_Identifier_Argument_Index;
      Number   : Gcode_Arguments.Argument_Integer;
   end record;

   procedure Validate_Tool_Zero (Tool : Gcode_Arguments.Argument_Integer);
   --  Reject tool numbers other than zero until multiple toolheads are supported. When they are, this procedure can be
   --  removed to find all commands that need to be edited.

   type Gcode_Command is record
      Identifier  : Gcode_Command_Identifier;
      Name        : Virtual_String;
      Description : Virtual_String;
      Arguments   : Gcode_Argument_Maps.Map;
   end record;

   type Gcode_Optional_Integer (Present : Boolean := True) is record
      case Present is
         when False =>
            null;

         when True =>
            Value : Gcode_Arguments.Argument_Integer;
      end case;
   end record;

   type Gcode_Optional_Float (Present : Boolean := True) is record
      case Present is
         when False =>
            null;

         when True =>
            Value : Dimensionless;
      end case;
   end record;

   type Gcode_Optional_String (Present : Boolean := True) is record
      case Present is
         when False =>
            null;

         when True =>
            Value : Virtual_String;
      end case;
   end record;

   type Gcode_Optional_No_Value (Present : Boolean := True) is record
      case Present is
         when False | True =>
            null;
      end case;
   end record;

   type Gcode_Optional_Or_No_Value_Kind is (Gcode_Value_Not_Present, Gcode_No_Value_Present, Gcode_Value_Present);

   type Gcode_Optional_Float_Or_No_Value (Kind : Gcode_Optional_Or_No_Value_Kind := Gcode_Value_Present) is record
      case Kind is
         when Gcode_Value_Not_Present | Gcode_No_Value_Present =>
            null;

         when Gcode_Value_Present =>
            Value : Dimensionless;
      end case;
   end record;

   type Gcode_Optional_Integer_Or_No_Value (Kind : Gcode_Optional_Or_No_Value_Kind := Gcode_Value_Present) is record
      case Kind is
         when Gcode_Value_Not_Present | Gcode_No_Value_Present =>
            null;

         when Gcode_Value_Present =>
            Value : Gcode_Arguments.Argument_Integer;
      end case;
   end record;

   type Gcode_Value_Or_No_Value_Kind is (Gcode_No_Value_Present, Gcode_Value_Present);

   type Gcode_Float_Or_No_Value (Kind : Gcode_Value_Or_No_Value_Kind := Gcode_Value_Present) is record
      case Kind is
         when Gcode_No_Value_Present =>
            null;

         when Gcode_Value_Present =>
            Value : Dimensionless;
      end case;
   end record;

   type Gcode_Integer_Or_No_Value (Kind : Gcode_Value_Or_No_Value_Kind := Gcode_Value_Present) is record
      case Kind is
         when Gcode_No_Value_Present =>
            null;

         when Gcode_Value_Present =>
            Value : Gcode_Arguments.Argument_Integer;
      end case;
   end record;

   type Gcode_No_Value is null record;

   function "<" (Left, Right : Gcode_Command_Identifier) return Boolean
   is (if Left.Argument /= Right.Argument then Left.Argument < Right.Argument else Left.Number < Right.Number);
   --  Order command identifiers first by their G or M argument and then by command number.

   package Gcode_Command_Vectors is new Ada.Containers.Indefinite_Vectors (Positive, Gcode_Command);

   function Get_Last_Position (This : Planner_Interface) return Position is abstract;
   --  Return the current queued/planner endpoint used as the start of subsequently queued motion.

   function Next_Move_Starts_From_Stop (This : Planner_Interface) return Boolean is abstract;
   --  Return True when no move has been queued since the primary planner last queued a stop, so the next move starts
   --  from a standstill and a Flush_And_Reset_Position queued before it adds no stop to the motion. Every Flush and
   --  every flushing operation of this interface queues a stop. Always False for the pause planner, whose coordinates
   --  must stay those of the primary planner for the resume plan to return to the pause position.

   function Get_Last_Kinematic_Parameters (This : Planner_Interface) return Motion_Planner.Kinematic_Parameters
   is abstract;
   --  Return the current planner parameters that apply to subsequently queued motion.
   --
   --  TODO: This should probably be changed to a set of procedures to update a particular field without reading all
   --  the kinematic limits so that there are less restrictions on the planner.

   function Get_State_Anchor_Corner_ID (This : Planner_Interface) return Planner_Corner_ID is abstract;
   --  Returns the primary corner ID that newly planned module state should be anchored to. If primary planner work is
   --  already queued, this is the latest primary corner that must execute before the newly planned state becomes
   --  committed. If no primary corner is pending, this is the already-executed/cancelled state anchor and the state
   --  may be committed immediately. Pause planner motion does not create primary corner anchors, but may still observe
   --  the current primary anchor for cancellation consistency. Once a cancellation has discarded primary planner
   --  input, this is Planner_Corner_ID'Last, which never executes, until the planner is reset: state planned with a
   --  command that was dropped must not be committed, and the cancellation then restores the committed state.

   function Get_Last_Executed_Corner_ID (This : Planner_Interface) return Planner_Corner_ID is abstract;
   --  Returns the last primary planner corner that step generation has actually reached, including dummy corners used
   --  to process primary extra corner data. Pause/park/resume motion does not advance this value. Modules use this to
   --  catch committed state up to physical motion progress before reporting status or handling cancellation; it may
   --  lag Get_State_Anchor_Corner_ID while primary motion is queued or after a cancellation barrier has been
   --  established.

   type Extra_Corner_Data is tagged null record;
   --  Use this for non-blocking handlers with a low cost that should not interrupt motion. If this procedure takes too
   --  long then the motion queue will run dry in an unsafe state.

   procedure Process (This : Extra_Corner_Data; Last_Command_Index : Command_Index) is null;
   --  Process non-blocking data attached to a planner corner after its motion commands have been queued.

   type Extra_Block_Resetting_Data is tagged null record;
   --  Use this for handlers which need motion to stop before processing.

   --  procedure Process_Before_Block (This : Extra_Block_Resetting_Data; Last_Command_Index : Command_Index) is null;
   --  TODO: Do we need the above? It's probably a bad idea to have this with the module system. Modules should instead
   --  just use Process_After_Block for everything.

   type Block_End_Context is limited interface;

   function Get_Last_Command_Index (This : Block_End_Context) return Command_Index is abstract;
   --  Return the last interpolation or step-generator command index queued for the completed block.

   procedure Wait_For_Idle (This : Block_End_Context) is abstract;
   --  Wait until hardware execution has reached the end of the completed block.

   procedure Catch_Up_Planner_State (This : Block_End_Context) is abstract;
   --  Commit speculative module state through the last physically executed primary-planner corner. This takes the
   --  lock of every Planner_State_Handler before the step generator releases the completed block.

   procedure Prepare_Config_For_Save (This : Block_End_Context) is abstract;
   --  Ask registered modules to copy their current runtime settings into their persistent configuration handles. This
   --  takes the lock of every Config_Save_Preparer before the step generator releases the completed block.

   procedure Log (This : Block_End_Context; Message : Virtual_String) is abstract;
   --  Emit command output using the source associated with this block. Interactive commands send output to their web
   --  card, file commands include their source location in the global log, and internal blocks use the global log.

   procedure Log_If_Interactive (This : Block_End_Context; Message : Virtual_String) is abstract;
   --  Emit Message only when this block belongs to an interactively submitted command.

   function Cancellation_Is_Active (This : Block_End_Context) return Boolean is abstract;
   --  Return whether G-code cancellation or shutdown is discarding queued work. Pausing and cancellation can not take
   --  effect until Process_After_Block returns, so any handler that may wait indefinitely must poll this and return
   --  early once it is True.

   function Extrusion_Is_Allowed (This : Block_End_Context) return Boolean is abstract;
   --  Return whether every heater with cold extrusion prevention measures at least its minimum temperature now. The
   --  step generator stops the machine if E moves while one does not.

   procedure Process_After_Block (This : Extra_Block_Resetting_Data; Context : Block_End_Context'Class) is null;
   --  Process resetting data after motion has stopped at the end of a planner block.

   type Block_End_Description is record
      Reason           : Virtual_String;
      --  Why motion stops for this block end, such as "Waiting for heater temperature". Estimates count stops by
      --  reason, so use the same text for every block end of a kind, without values such as a target temperature.
      --  Empty when the command that queued the block end explains it well enough.
      Unknown_Duration : Boolean := False;
      --  Whether Process_After_Block can run for a time that cannot be known in advance, such as while it waits for a
      --  heater, a sensor or the user.
      Known_Duration   : Time := 0.0 * s;
      --  How long Process_After_Block runs or, when Unknown_Duration is True, the part of that time known in advance.
      Ends_Run         : Boolean := False;
      --  Whether Process_After_Block ends the controller's run, such as by shutting it down, so that nothing queued
      --  after it runs and an estimate ends there.
   end record;

   function Describe_Block_End (This : Extra_Block_Resetting_Data with Unreferenced) return Block_End_Description
   is (Block_End_Description'(others => <>));
   --  Describe what Process_After_Block does for a print-time estimate, which never calls it. By default the block end
   --  takes no time and needs no reason. This runs on the estimator's task and must not touch hardware or module
   --  state.

   type Gcode_Message_Event is new Extra_Block_Resetting_Data with record
      Message : Virtual_String;
   end record;

   overriding
   procedure Process_After_Block (This : Gcode_Message_Event; Context : Block_End_Context'Class);
   --  Emit a preformatted G-code reply at its block boundary.

   overriding
   function Describe_Block_End (This : Gcode_Message_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Replying to a command", others => <>));

   type Pause_Context is abstract tagged null record;

   function Get_Pause_Position (This : Pause_Context) return Position is abstract;
   --  Return the physical position at which pause handling begins or resume handling ends.

   function Get_Last_Command_Index (This : Pause_Context) return Command_Index is abstract;
   --  Return the last command index queued before the pause transition.

   function Axis_Motors_Are_Enabled (This : Pause_Context; Axis : Axis_Name) return Boolean is abstract;
   --  Return whether every motor that moves Axis was on when pause or resume handling began. Pause and resume plans
   --  do not turn motors on, so a move on an axis whose motors are off is rejected.

   function Extrusion_Is_Allowed (This : Pause_Context) return Boolean is abstract;
   --  Return whether every heater with cold extrusion prevention measured at least its minimum temperature when pause
   --  or resume handling began. The step generator stops the machine if E moves while one does not, so a pause plan
   --  should only move E if this is True. A resume plan runs after the resume work of other modules, which may reheat
   --  the extruder, and may have to move E back, so it should instead wait at a block end until
   --  Block_End_Context.Extrusion_Is_Allowed before moving E.

   type Pause_Handler is synchronized interface;

   procedure Handle_Pause
     (This : in out Pause_Handler; Planner : Planner_Interface'Class; Context : Pause_Context'Class)
   is null;
   --  Add any module-specific parking or shutdown work to Planner when a pause begins. Motion's park is queued before
   --  every other module's pause work, and that work only runs once the hardware has executed the park.

   procedure Handle_Resume
     (This : in out Pause_Handler; Planner : Planner_Interface'Class; Context : Pause_Context'Class)
   is null;
   --  Add any module-specific restoration work to Planner before normal motion resumes. Motion's return is queued
   --  after every other module's resume work, so the machine stays parked until that work is done.

   type Idle_Notification_Receiver is synchronized interface;

   procedure Idle_Start (This : in out Idle_Notification_Receiver) is abstract;
   --  Called when command execution catches up to the last emitted command and there is no end-of-block handler
   --  running.

   procedure Idle_End (This : in out Idle_Notification_Receiver) is abstract;
   --  Called before a new command is emitted after command execution catches up to the last emitted command. This
   --  procedure is allowed to block to stop the given command from being enqueued until the machine is in a state
   --  where it is ready to do so. For example, a module might need to wait for heaters to heat back up.

   type Planner_State_Handler is synchronized interface;
   --  The step generator calls Catch_Up_Planner_State and Prepare_Config_For_Save from block-end handlers such as
   --  M500's, and calls pause handlers, before it releases its current planner block. A protected operation of a
   --  Pause_Handler, Planner_State_Handler or Config_Save_Preparer must therefore never wait for queued motion to be
   --  planned or executed while it holds the module's lock. Enqueueing planner input from inside the lock is safe only
   --  because the G-code processor waits before each line, outside every module lock, for 64 free input entries and
   --  for 250 kB of free storage in the planner's 1 MB store of queued corner data. A line that enqueues at most that
   --  many entries, with corner data that takes at most that much storage, never waits for queue space. Each item of
   --  corner data takes its own size plus a node of three pointers, each rounded up to the largest alignment.

   procedure Catch_Up_Planner_State (This : in out Planner_State_Handler; Executed_Corner_ID : Planner_Corner_ID)
   is null;
   --  Commit pending module state anchored at or before Executed_Corner_ID.

   type Config_Save_Preparer is synchronized interface;
   --  See Planner_State_Handler for what this module's protected operations may not wait for.

   procedure Prepare_Config_For_Save (This : in out Config_Save_Preparer) is null;
   --  Copy the module's current runtime settings into the configuration data used for saving.

   type Cancellation_Handler is synchronized interface;

   procedure Handle_Cancel
     (This                    : in out Cancellation_Handler;
      Executed_Corner_ID      : Planner_Corner_ID;
      Cancellation_Barrier_ID : Planner_Corner_ID;
      Current_Position        : Position)
   is null;
   --  Discard or commit pending module state at a cancellation barrier and synchronize it with Current_Position.

   type Extrusion_Setpoint_Validator is synchronized interface;

   procedure Validate_Extrusion_Setpoints (This : in out Extrusion_Setpoint_Validator) is abstract;
   --  Reject extrusion against insufficient queued heater setpoints with Gcode_Bad_Inputs_Error. This is a
   --  command-planning check; it must not consult the current measured temperature or run in the real-time path.

   --  A print-time estimate runs G-code through estimation instances of every module: instances that are initialized
   --  but never started, whose corner and block-end handlers never run, and whose dispatches plan on an estimating
   --  planner (Planner_Interface.Is_Estimate). An estimation instance is built from the live one's configuration, so
   --  it dispatches as the live one does unless its dispatch reads state that earlier G-code or execution can change.

   type Estimation_State is abstract tagged null record;
   --  A copy of a module's state, captured from its live instance when an estimate starts. It must hold only values,
   --  no references to module instances or other shared objects, as it outlives the capture and is used by another
   --  instance.

   type Estimation_State_Handler is synchronized interface;
   --  For a module whose G-code dispatch reads state that earlier G-code or execution can change, for example a
   --  feedrate left by an earlier move. The estimator copies that state from the live instance into the estimation
   --  instance. A module that does not implement this has nothing copied.

   function Capture_Estimation_State (This : Estimation_State_Handler) return Estimation_State'Class is abstract;
   --  Return the state that the next dispatched line would see: the planned state, including changes queued but not
   --  yet executed. Called on the G-code processor's task between lines, so it must not wait.

   procedure Restore_Estimation_State
     (This : in out Estimation_State_Handler; State : Estimation_State'Class; Planner : Planner_Interface'Class)
   is abstract;
   --  Make State both the planned and the committed state of an estimation instance, as if everything planned had
   --  executed up to Planner's current state anchor. State was captured from a live instance of the same module, and
   --  Planner is the estimating planner. Called once, before any G-code is dispatched to the instance.

   procedure Mark_Axis_Homed (This : Planner_Interface; Axis : Axis_Name) is abstract;
   --  Mark Axis as homed. Primary planners block on an execution marker so cancellation leaves Axis unhomed; isolated
   --  pause planners update only their speculative pause state.

   procedure Mark_Axis_Unhomed (This : Planner_Interface; Axis : Axis_Name) is abstract;
   --  Unconditionally mark Axis as unhomed. Primary planners then block on an execution marker; isolated pause
   --  planners update only their speculative pause state.

   function Axis_Is_Homed (This : Planner_Interface; Axis : Axis_Name) return Boolean is abstract;
   --  Return whether Axis is currently marked as homed.

   function Cancellation_Is_Active (This : Planner_Interface) return Boolean is abstract;
   --  Return whether processing through This is being interrupted by cancellation.

   function Is_Estimate (This : Planner_Interface) return Boolean is abstract;
   --  Return whether This plans a print-time estimate on estimation instances rather than motion for the machine.
   --  Code reached from Gcode_Dispatch or Prepare_For_Motion with such a planner must not touch hardware, for example
   --  to read a switch, and must assume a value instead. Where no value fits, as for the motion of G28's detector
   --  passes, it can queue a block end whose Describe_Block_End reports an unknown duration in place of the work.
   --  Nothing it queues is ever executed.

   procedure Validate_Extrusion (This : Planner_Interface; E_Delta : Length) is null;
   --  Preflight user-command extrusion before changing motion state or queuing any part of a compound move.  Zero
   --  displacement and machines without an extruder motor do not require a setpoint check.

   procedure Prepare_Axis_For_Motion (This : Planner_Interface; Axis : Axis_Name) is null;
   --  Let modules prepare Axis as they would before a move on it is queued, for example by turning its motors on.
   --  Moves do this themselves. Homing calls this for every axis it homes, so that an axis homed without moving also
   --  has its motors on.

   procedure Add_Corner
     (This          : Planner_Interface;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is abstract;
   --  Append a linear move to Pos, optionally requiring every moving axis to have been homed. Unless Ignore_Bounds is
   --  True, a Pos outside the workspace raises an error that stops the machine, so callers must check Pos first.
   --  Homing sets Ignore_Bounds for moves in homing coordinates, which are not workspace coordinates.

   procedure Add_Helix
     (This          : Planner_Interface;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is abstract;
   --  Append a clockwise or counter-clockwise XY helix ending at Pos around Center.

   procedure Add_Corner_Data (This : Planner_Interface; Corner_Data : Extra_Corner_Data'Class) is abstract;
   --  May be attached to a dummy corner in the next block.

   procedure Flush
     (This        : Planner_Interface;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is abstract;
   --  Finish the current planner block and attach Extra_Data for processing once its motion stops. With Live_Scales
   --  False, the live feedrate and flow scales that the web interface sets do not apply to the block's motion, and
   --  the block starts and ends at a stop rather than blending with the motion around it, as homing needs. The flag
   --  covers the motion queued since the previous flush. The planner splits a block that reaches its corner limit,
   --  and the parts it splits off before the flush are scaled, so keep such motion to a few corners.

   procedure Resolve_Homing_Move (This : Planner_Interface; Stopped_Position : Position) is abstract;
   --  Supply the true stopped position calculated by the homing module and reopen the motion-input queue. This must be
   --  called exactly once after each successful loop-move flush.

   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Planner_Interface;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is abstract;
   --  Flush pending motion, process Extra_Data, and make Params apply to subsequently planned motion.

   procedure Change_Move_Limits (This : Planner_Interface; Limits : Motion_Planner.Motion_Limits) is abstract;
   --  Cap the velocity and derivative limits of moves queued after this on This's planner, until the next change or a
   --  planner reset. Caps only lower the configured limits and do not flush, so motion continues through the change.
   --  Motion_Planner.No_Motion_Limits removes them. Raises Constraint_Error unless every cap is positive.

   function Get_Move_Limits (This : Planner_Interface) return Motion_Planner.Motion_Limits is abstract;
   --  Return the caps that a move queued now on This's planner would carry.

   procedure Flush_And_Reset_Position
     (This          : Planner_Interface;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False)
   is abstract;
   --  Flush pending motion, process Extra_Data, and reset the subsequent planner position to New_Position. Unless
   --  Ignore_Bounds is True, New_Position must be inside the workspace, as for Add_Corner.

end Prunt.Module_Types;
