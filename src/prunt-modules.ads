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
with Prunt.Limited_Shared_Pointers;
with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Status_Manager;
with Prunt.Wizards;

generic
   type Motor_Name is (<>);
   type Input_Switch_Name is (<>);
package Prunt.Modules is

   type Loop_Move_Stop_Condition (Watches_Input : Boolean := True) is record
      case Watches_Input is
         when True =>
            Input_Switch : Input_Switch_Name := Input_Switch_Name'First;
            --  Input switch monitored for the corresponding motor when its loop-command offset is nonzero. Motors may
            --  share an input.
            Stop_State   : Boolean := True;
            --  Input-switch state that stops the corresponding motor.

         when False =>
            null;
      end case;
   end record;
   --  What stops the corresponding motor repeating a loop command. A motor that watches no input repeats it for the
   --  loop's whole count, and reaching the count is not a failure for it.

   No_Stop_Condition : constant Loop_Move_Stop_Condition := (Watches_Input => False);
   --  A condition that never stops a motor early, for a loop meant to run its whole count, such as one that measures a
   --  detector along a homing move's exact motion.

   type Loop_Move_Stop_Condition_Array is array (Motor_Name) of Loop_Move_Stop_Condition;

   type Loop_Move_Planner_Interface is limited interface and Module_Types.Planner_Interface;
   --  Optional planner capability for modules which generate hardware loop moves.

   function Flush_Loop_Move
     (This            : Loop_Move_Planner_Interface;
      Stop_Conditions : Loop_Move_Stop_Condition_Array;
      Maximum_Travel  : Length;
      Extra_Data      : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time     : Time := 0.0 * s)
      return Position_Offset
   is abstract;
   --  Finish the current block as a loop move and return its retained-tail Cartesian offset. A condition is used only
   --  when the corresponding motor has a nonzero loop-command offset. The hardware repeats the loop command
   --  Loop_Repetitions (Maximum_Travel, Step) times at most, where Step is how far the repeated command moves, so the
   --  loop covers Maximum_Travel at whatever speed the planner gives it, before the hardware reports that no condition
   --  was met. A motor given No_Stop_Condition always repeats it that many times, which is not a failure. If that
   --  count is not a Loop_Move_Count, the move does not start and the controller stops the run with an error.
   --  Flush_Loop_Move returns before that is known.
   --
   --  The loop command, which arms the stop conditions, comes at least Settle_Time after the move reaches its full
   --  speed, so that a detector such as StallGuard can settle after the acceleration. The planner lowers the speed
   --  until the acceleration, that time and the deceleration fit in the move, which the caller limits to how far it
   --  may safely run before or past the detector.

   function Flush_Motor_Loop_Move
     (This           : Loop_Move_Planner_Interface;
      Motor          : Motor_Name;
      Stop_Condition : Loop_Move_Stop_Condition;
      Maximum_Travel : Length;
      Extra_Data     : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time    : Time := 0.0 * s)
      return Position_Offset
   is abstract;
   --  Finish the current block as a loop move in which only the selected motor group executes the planned transformed
   --  motion. For Cartesian kinematics the group contains every motor assigned to Motor's axis, including duplicated
   --  axis motors. Motor-selective moves are rejected for CoreXY and other linear kinematics in which a motor affects
   --  multiple Cartesian axes. For delta kinematics the group contains every motor assigned to Motor's tower; the
   --  independent extruder forms a group by itself. An unused Motor is rejected. Stop_Condition applies to every motor
   --  in the group. All motors outside the group are held at their block-start positions throughout the move and its
   --  retained tail. Maximum_Travel, Settle_Time and No_Stop_Condition are as for Flush_Loop_Move, Maximum_Travel
   --  measured along the planned Cartesian path.

   procedure Flush_Motor_Move
     (This        : Loop_Move_Planner_Interface;
      Motor       : Motor_Name;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is abstract;
   --  Finish the current block with only the selected motor group executing the planned transformed motion. For
   --  Cartesian kinematics the group contains every motor assigned to Motor's axis, including duplicated axis motors.
   --  The move is rejected for CoreXY and other linear kinematics in which a motor affects multiple Cartesian axes.
   --  For delta kinematics the group contains every motor assigned to Motor's tower; the independent extruder forms a
   --  group by itself. An unused Motor is rejected. All motors outside the group are held at their block-start
   --  positions. This operation does not configure a repeated command or a stop condition. Live_Scales is as for
   --  Flush.

   type Module is abstract tagged private;

   function Instance_Tag (This : Module) return Ada.Tags.Tag is abstract;
   --  Return the tag of the instances that Initialize returns. The controller uses it to find the module that
   --  Get_Other_Instance requests without initializing any other module, and checks it against every returned
   --  instance.

   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class
   is (Config.Versioned_Config_Schema'(Version => 1, Module_Instance_Tag => Ada.Tags.No_Tag, Top_Level_Items => []));
   --  Return this module's versioned configuration schema, or an empty version-one schema by default.

   procedure Migrate_Config
     (This : Module; Old_Version : Config.Config_Schema_Version; Data : in out Config.Config_Data)
   is null;
   --  Migrate Data, this module's configuration as saved with schema version Old_Version, to the version that
   --  Config_Schema returns. The controller calls this as the Migrate of Config.Create, which describes Data. The
   --  default changes nothing, which leaves Config.Create to add new fields with their defaults and remove old ones.

   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector
   is ([]);
   --  Return the G-code commands implemented by this module, or an empty vector by default.

   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map
   is ([]);
   --  Return the status groups emitted by this module, or an empty map by default.

   type Module_Instance_Parent is synchronized interface;

   procedure Finalize (This : in out Module_Instance_Parent) is null;
   --  Optional cleanup, called when the last shared reference is released, before the instance and its components are
   --  finalized. This hook is not called for an unmanaged instance leaving scope. This primarily exists so that module
   --  instances don't need to get creative with nested objects to get finalization since they're usually POs.

   procedure Release_Module_Instance (This : in out Module_Instance_Parent'Class);
   --  Dispatch Finalize for the shared-pointer release hook.

   package Module_Instance_Shared_Pointers is new
     Limited_Shared_Pointers (Module_Instance_Parent'Class, Release => Release_Module_Instance);
   --  We need this outer type so that we can use it in a primitive on Module_Instance. This is a bit messy, but
   --  users of Module_Instance_Shared_Pointers are always going to cast the result to a more specific type anyway.

   type Module_Instance is synchronized interface and Module_Instance_Parent;
   --  Children of Module_Instance should be declared with an unknown discriminant part to prevent accidental
   --  instantiation without a constructor.
   --
   --  Override the inherited Finalize hook for instance cleanup when the last shared reference is released.

   procedure Start
     (This     : in out Module_Instance;
      Self_Ref : Module_Instance_Shared_Pointers.Weak_Ref;
      Planner  : Planner_Interface'Class)
   is abstract;
   --  Modules should not start in the initialize procedure as the initialize procedure can be used to check for config
   --  errors without actually starting.
   --
   --  Self_Ref is a reference to the instance that this is being called on and is mainly useful for g-code commands
   --  which need to make use of the instance.
   --
   --  Access to a planner is provided here mainly for setting kinematic limits, motion should not be generated during
   --  startup.
   --
   --  Checks that need the hardware cannot run in the initialize procedure, so they run here and raise
   --  Hardware_Config_Mismatch_Error when the hardware does not match the configuration.
   --
   --  TODO: Default to null if this GCC bug is ever fixed: https://gcc.gnu.org/bugzilla/show_bug.cgi?id=124418

   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return Module_Instance_Shared_Pointers.Ref)
      return Module_Instance'Class
   is abstract;
   --  Get_Other_Instance returns the instance of the active module whose Instance_Tag is Tag, first initializing that
   --  module (and in turn the modules it requests) if it has not been initialized yet. No other module is initialized
   --  on the way, so a request fails only when no active module has the requested tag or when the requested module is
   --  still initializing because it depends on the requester, which is a dependency loop. The controller then logs
   --  the request and the initialization chain and raises an exception.
   --
   --  All instances returned from Get_Other_Instance will not be started at this point.
   --
   --  Config_Data values share the underlying module configuration state, so copies may be kept after this function
   --  returns to be used in g-code commands.

   procedure Gcode_Dispatch
     (This               : Module;
      Self_Ref           : Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Run the command identified by Command_Identifier on the instance that Self_Ref references, which This's
   --  Initialize returned. The default raises Program_Error, for a module without G-code commands. The instance is
   --  passed as a reference rather than as an in out instance to discourage changing it here: G-code is only meant to
   --  take effect once it has gone through the planner.
   --
   --  When Planner.Is_Estimate is True, Self_Ref references an estimation instance and the dispatch must not touch
   --  hardware. See Module_Types.Estimation_State_Handler.

   type Wizard_Provider is synchronized interface;
   --  For a module instance that offers setup wizards.

   function Wizard_Declarations (This : Wizard_Provider) return Prunt.Wizards.Wizard_Declaration_Vectors.Vector
   is abstract;
   --  Return the wizards that this instance offers. The instance's configuration decides them, so the parameter
   --  options can be limited to the values that make sense for it.

   function Wizard_Availability
     (This : Wizard_Provider; Wizard : Virtual_String; Parameters : Prunt.Wizards.Wizard_Parameters)
      return Virtual_String
   is abstract;
   --  Return why Wizard cannot run with Parameters now, or an empty string if it can. Called from the web server, so
   --  it must not wait.

   function Create_Wizard_Run
     (This       : Wizard_Provider;
      Self_Ref   : Module_Instance_Shared_Pointers.Ref;
      Wizard     : Virtual_String;
      Parameters : Prunt.Wizards.Wizard_Parameters) return Prunt.Wizards.Wizard_Run'Class
   is abstract;
   --  Return a run of Wizard with Parameters, which Wizard_Availability has just accepted. Self_Ref refers to This.
   --  The run is carried out later on the wizard task.

   type Motor_Selection is array (Motor_Name) of Boolean;

   type Motion_Preparer is synchronized interface;

   procedure Prepare_For_Motion
     (This          : Motion_Preparer;
      Self_Ref      : Module_Instance_Shared_Pointers.Ref;
      Planner       : Planner_Interface'Class;
      Moving_Motors : Motor_Selection)
   is abstract;
   --  Called before a move that steps Moving_Motors is queued on Planner, after the move has passed the homing checks.
   --  Self_Ref refers to This. An implementation may queue block-end work ahead of the move with Planner.Flush, which
   --  is processed before any of the move's commands are queued, or reject the move with Gcode_Bad_Inputs_Error.
   --  Pause and resume plans do not call this, as they must not change motor state. They only move motors that
   --  Motors_Are_Enabled reports as on.
   --
   --  This is called from inside other modules' protected operations, and Planner.Flush can block until the executor
   --  drains the queue, so implement it outside any protected action and do not hold a lock across Planner.Flush.
   --  As for Gcode_Dispatch, it must not touch hardware when Planner.Is_Estimate is True.

   function Motors_Are_Enabled (This : Motion_Preparer; Motors : Motor_Selection) return Boolean is abstract;
   --  Return whether every motor in Motors that This turns on and off is on now, not counting power changes that are
   --  queued but not yet applied. This is called from inside other modules' protected operations.

private

   type Module is abstract tagged null record;

end Prunt.Modules;
