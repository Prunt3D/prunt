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

with System.Multiprocessors;
with Prunt.Live_Scale_Slews;
with Prunt.Motion_Planner.Planner;

generic
   with package Planner is new Motion_Planner.Planner (<>);
   with package Pause_Planner is new Motion_Planner.Planner (<>);

   type Motor_Name is (<>);

   type Motor_Position is array (Motor_Name) of Dimensionless;

   type Kinematic_Transform is private;

   with procedure Setup_Loop_Move (Resetting_Data : Planner.Flush_Resetting_Data_Type; Repeated_Step : Length);
   --  Configure the hardware immediately before the repeated command is enqueued. Repeated_Step is how far that
   --  command moves along the planned Cartesian path, which is always more than zero.

   with procedure Check_Loop_Move (Resetting_Data : Planner.Flush_Resetting_Data_Type; Repeated_Step : Length);
   --  Called for a homing move before any of its commands are queued, with the Repeated_Step that Setup_Loop_Move
   --  gets for it. Raise Loop_Move_Rejected, after reporting why, if the hardware can not run it. The worker then
   --  abandons the move at the safe stop before it and waits there to be halted and reset.

   with
     function Pin_Motor_To_Block_Start
       (Resetting_Data : Planner.Flush_Resetting_Data_Type; Transform : Kinematic_Transform; Motor : Motor_Name)
        return Boolean;
   --  Return True when the step generator must override Motor's transformed positions and hold it at its block-start
   --  position throughout the primary-planner block. A pause waits until such a block has finished, but a soft halt
   --  or a reset, which never resumes the block, does not.

   with function Block_Uses_Live_Scales (Resetting_Data : Planner.Flush_Resetting_Data_Type) return Boolean;
   --  Return whether the live feedrate and flow scales, see Set_Live_Feedrate_Scale, apply to the run of
   --  primary-planner blocks that starts with this one. Called at the stop the run starts from.

   pragma Warnings (Off, "function ""Maximum_Live_Flow_Scale"" is not referenced");
   with function Maximum_Live_Flow_Scale return Dimensionless is Live_Scale_Slews.No_Flow_Headroom;
   pragma Warnings (On, "function ""Maximum_Live_Flow_Scale"" is not referenced");
   --  Return the highest live flow scale that primary-planner motion was planned with room for on
   --  Maximum_Deltas_Per_Command, see Set_Live_Flow_Scale. At least 1.0. Called in the real-time path, so it must not
   --  block, wait, or call a protected object.

   pragma Warnings (Off, "function ""Live_Scale_Overshoot"" is not referenced");
   with function Live_Scale_Overshoot return Dimensionless is Live_Scale_Slews.Default_Slew_Overshoot;
   pragma Warnings (On, "function ""Live_Scale_Overshoot"" is not referenced");
   --  Return the fraction of the acceleration, jerk, snap and crackle limits that executed motion may exceed them by
   --  while pausing, resuming or a live scale changes it, in Live_Scale_Slews.Minimum_Overshoot ..
   --  Live_Scale_Slews.Maximum_Overshoot. Called in the real-time path like Maximum_Live_Flow_Scale.

   with function Transform_To_Motor_Position (Pos : Position; Transform : Kinematic_Transform) return Motor_Position;
   with
     function Transform_Motor_Affects_Axis
       (Transform : Kinematic_Transform; Motor : Motor_Name; Axis : Axis_Name) return Boolean;

   type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

   Maximum_Deltas_Per_Command : Motor_Delta_Limits;

   with
     procedure Start_Planner_Block
       (Resetting_Data : Planner.Flush_Resetting_Data_Type; Last_Command_Index : Command_Index);

   with
     procedure Start_Pause_Planner_Block
       (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type; Last_Command_Index : Command_Index);

   with
     procedure Enqueue_Command
       (Pos             : Position;
        Motor_Pos       : Motor_Position;
        Index           : Command_Index;
        Safe_Stop_After : Boolean;
        Vel_Ratio       : Dimensionless);

   with function Extrusion_Is_Allowed return Boolean;
   --  Called on extrusion at most once per 100 ms worth of interpolation cycles, with an immediate first check after
   --  setup. Called in the real-time path, so avoid long waits and locks.

   with procedure Start_Corner (Last_Command_Index : Command_Index; Data : Planner.Corner_Extra_Data_Type);

   with procedure Start_Pause_Corner (Last_Command_Index : Command_Index; Data : Pause_Planner.Corner_Extra_Data_Type);
   --  Called for each extra data element after the final stepgen command reaching that corner has been queued. For the
   --  first corner in a block, this happens at block start because that corner is already reached.
   --
   --  This is not included in Enqueue_Command as floating point inaccuracy could potentially cause a very short
   --  segment to not contain any command even though segments have a minimum length.

   with
     procedure Finish_Planner_Block
       (Resetting_Data       : Planner.Flush_Resetting_Data_Type;
        Next_Block_Pos       : Position;
        Next_Block_Motor_Pos : Motor_Position;
        Last_Command_Index   : Command_Index);

   with
     procedure Finish_Pause_Planner_Block
       (Resetting_Data       : Pause_Planner.Flush_Resetting_Data_Type;
        Next_Block_Pos       : Position;
        Next_Block_Motor_Pos : Motor_Position;
        Last_Command_Index   : Command_Index);
   --  Called once a block's commands through Last_Command_Index are queued. The next block starts from Next_Block_Pos,
   --  and Next_Block_Motor_Pos is that position transformed. After a position reset or a homing move it is not the
   --  position of the last queued command.

   with function Is_Pause_Plan_Done (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type) return Boolean;

   with procedure Handle_Pause (Pause_Position : Position; Last_Command_Index : Command_Index);

   with procedure Handle_Resume (Pause_Position : Position; Last_Command_Index : Command_Index);
   --  The resume plan must end at Pause_Position with the machine moved back there. A position reset in the pause or
   --  resume plan moves the coordinates without moving the machine, so between them such resets must leave the X, Y
   --  and Z coordinates where they were, or the step generator stops with Constraint_Error.

   with function Cancellation_Is_Active return Boolean;
   --  True while the controller cancels, which cuts block-end waits short, such as a heater wait, before it pauses and
   --  resets the step generator, or before it halts it on shutdown. Until that stop arrives, the step generator starts
   --  no primary block and does not resume a pause cycle, so nothing that such a wait held back runs early, such as
   --  extrusion with a cold nozzle. A cancellation still runs the pause plan, and Resume is ignored during one. This
   --  is only called while stopped, at block boundaries and in the pause cycle, and by Resume on its caller's task,
   --  so it may block briefly.

   with procedure Wait_Until_Idle (Last_Command_Index : Command_Index);
   --  Block until the hardware has executed through Last_Command_Index.

   pragma Warnings (Off, "formal object ""Interpolation_Time"" is not referenced");
   Interpolation_Time : Time;
   pragma Warnings (On, "formal object ""Interpolation_Time"" is not referenced");

   Runner_CPU : System.Multiprocessors.CPU_Range;
package Prunt.Step_Generator is
   use Planner;

   task Runner
     with
       CPU          => Runner_CPU,
       Storage_Size => 32 * 1024 * 1024
       --  Allows for very large shapers and shaper buffers to be allocated.
   is
      entry Setup (Transform : Kinematic_Transform; Start_Position : Position; Reset_Command_Index : Boolean := False);
      --  Configure the step generator with the motor transform. This must be called before any steps can be
      --  generated. Start_Position is where the machine is stopped, matching the position the hardware has been
      --  told. A pause before the first block pauses there. Set Reset_Command_Index after a hardware reset so idle
      --  waits start from zero. Leave it False when cancelling queued work without resetting the hardware, to
      --  preserve the command-index stream.
   end Runner;

   procedure Reset;
   --  Reset the step generator state. This should be called when the machine is disabled or reset.

   procedure Reset (Stop_Known : out Boolean; Last_Command_Index : out Command_Index; Stop_Position : out Position);
   --  Reset as above and report where the worker stopped. A reset slews moving execution to a standstill, so the
   --  worker can stop after the hardware has been sent commands it has not yet executed. Last_Command_Index is the
   --  last command queued before the stop, and Stop_Position is where the machine stands once the hardware has
   --  executed through it, in the coordinates the hardware was last given. Stop_Known is False, and the other values
   --  are meaningless, if the worker terminated or lost hardware communication instead of stopping normally. It is
   --  also False if the worker stopped in a block that holds motors at their block-start positions, see
   --  Pin_Motor_To_Block_Start, once that block's motion has moved away from them: the hardware still executes the
   --  stop, but those motors are then at no position in its coordinates.

   procedure Soft_Halt;
   --  Slew to a safe stop, wait for the hardware to execute the stop, and reset the step generator. This blocks until
   --  the halt is complete. Raise Hardware_Communication_Error if physical idle could not be confirmed. A pause or
   --  resume plan stops the same way, and the rest of it is abandoned, so reset the pause planner afterwards.

   procedure Soft_Halt (Idle_Confirmed : out Boolean; Last_Command_Index : out Command_Index);
   --  Stop the worker even after a hardware failure. Idle_Confirmed reports whether physical idle was acknowledged,
   --  and stays True if subsequent cleanup fails. Without that acknowledgement a failed or terminated worker returns
   --  False. Last_Command_Index is the final command submitted before stopping. If a reset has already stopped the
   --  worker, this waits for the hardware to execute the commands it queued before that stop. A planner whose runner
   --  has terminated, for example on a planning failure, leaves the worker waiting at the stop it took its last block
   --  at, as does a homing move that Check_Loop_Move rejects, so a halt then still confirms physical idle.

   procedure Pause;
   --  Request the step generator to pause execution. This call is non-blocking. Use Is_Paused to check if the pause
   --  has taken effect. Motion slows to its pause point by moving the speed scale that the live feedrate scale also
   --  moves, see Live_Scale_Slews, to 0.0, as fast as the limits that the motion was planned with allow: the executed
   --  velocity stays within those limits, and the acceleration, jerk, snap and crackle within 1 + Live_Scale_Overshoot
   --  times them, on every axis and along the path. The slower the machine reaches its top speed, and the smaller the
   --  overshoot, the longer that takes, at most the Kinematics module's Maximum_Pause_Time from full speed for limits
   --  that it accepts. After resuming, the speed scale moves back up to the live feedrate scale. A
   --  pause, halt or reset that comes while it does so turns it smoothly back down, once any change of its rate that
   --  has begun has ended.
   procedure Resume;
   --  Request the step generator to resume execution from a paused state. Ignored while a soft halt is active or
   --  Cancellation_Is_Active is True: a cancellation pauses before it stops the step generator, and a resume would
   --  undo that pause, so a moving block would run on. A paused step generator also does not leave its pause while
   --  Cancellation_Is_Active is True, for a resume requested just before the cancellation began.
   function Is_Paused return Boolean;
   --  Returns True from the moment the step generator has queued the stop at its pause point until it returns to the
   --  primary plan, which includes running the pause and resume plans. It does not mean the machine has stopped: the
   --  hardware may still be executing queued commands, and the pause plan may still be moving it.
   function Is_Pause_Requested return Boolean;
   --  Returns True from the moment Pause is called until Resume is without being ignored, or until the step generator
   --  is next reset, and during a soft halt. Unlike Is_Paused, it is True as soon as Pause returns, before the step
   --  generator reaches its pause point, which an idle one only does once it next looks for a block or before it runs
   --  the next one.
   function Is_Pause_Waiting_For_Resume return Boolean;
   --  Returns True while a pause requested during a resume plan waits for that plan to end. The plan runs to its end,
   --  any block-end wait in it such as a reheat included, as the modules that planned it cannot take part of it back,
   --  and the step generator then pauses again at once at the pause position. False during a soft halt or while
   --  Cancellation_Is_Active is True, which stop the plan instead.

   function Get_Last_Executed_Primary_Corner_ID return Planner_Corner_ID;
   --  Returns the last primary planner corner whose final stepgen command has been queued.

   procedure Set_Live_Feedrate_Scale (Scale : Dimensionless)
   with Pre => Scale > 0.0 and then Scale <= 1.0;
   --  Scale the speed of primary-planner motion as it is executed, on top of the speed it was planned for, by slowing
   --  the clock that the planned trajectory is sampled with. A change moves the speed scale that pausing also moves,
   --  within the same limits, as described for Pause: while it moves, its rate of change times the planned velocity
   --  adds to the executed acceleration, and so on for the higher derivatives, so it moves only as fast as keeps the
   --  executed motion within the limits. A value set while the scale is moving is taken up at once, or once a change
   --  of the scale's rate that has begun has ended. A run that starts from a stop starts at the latest scale. Homing
   --  moves, pause plans and runs for which Block_Uses_Live_Scales returns False are not scaled. The scale is at most
   --  1.0, as faster execution would exceed the acceleration and jerk limits that the motion was planned with.

   procedure Set_Live_Flow_Scale (Scale : Dimensionless)
   with Pre => Scale > 0.0;
   --  Scale the E axis motion of primary-planner motion as it is executed, applying to the same motion as
   --  Set_Live_Feedrate_Scale. Within a run the E position sent to the hardware then differs from the planned E
   --  position by the extrusion that the scale added or removed, until the run's stop, where Finish_Planner_Block
   --  gives the hardware the planned position again without moving. While the scale holds, the E velocity,
   --  acceleration and higher derivatives, and each command's E motor steps, grow by up to the scale. E may then
   --  exceed the limits that it was planned with, as a scale above 1.0 asks for, but its motors may not exceed
   --  Maximum_Deltas_Per_Command, so the motion must have been planned with room on it for a Maximum_Live_Flow_Scale
   --  of at least the scale; a higher scale is taken as Maximum_Live_Flow_Scale. A change moves the flow scale,
   --  separately from the speed scale, as fast as keeps E within Live_Scale_Overshoot of Maximum_Live_Flow_Scale times
   --  its planned limits whatever the speed scale does, see Live_Scale_Slews; a value set while it moves is taken up
   --  as for the speed scale.

   function Live_Feedrate_Scale return Dimensionless;
   --  Return the latest live feedrate scale set, which execution may still be slewing to. It is 1.0 initially.

   function Live_Flow_Scale return Dimensionless;
   --  Return the latest live flow scale set, which execution may still be slewing to. It is 1.0 initially.

private

   Live_Feedrate_Scale_Value : Dimensionless := 1.0
   with Atomic, Volatile;
   Live_Flow_Scale_Value     : Dimensionless := 1.0
   with Atomic, Volatile;
   --  Read by the block executor on every command, so they are atomics rather than protected data.

   type Motor_Pin_Selection is array (Motor_Name) of Boolean;

   Extrusion_Check_Interval_Cycles : constant Positive :=
     Positive (Dimensionless'Ceiling (0.1 * s / Interpolation_Time));

   type Command_State is record
      Current_Command_Index            : Command_Index := 0;
      Last_Queued_Position             : Position := [others => 0.0 * mm];
      Motors_Pinned_Away               : Boolean := False;
      --  True when the last queued command held a motor at its block-start position away from where
      --  Last_Queued_Position puts it, see Pin_Motor_To_Block_Start. The motors then stand at no position in the
      --  hardware's coordinates until the block's end gives the hardware every motor's position.
      Extrusion_Check_Cycles_Remaining : Natural range 0 .. Extrusion_Check_Interval_Cycles := 0;
      Coordinate_Shift                 : Position_Offset := [others => 0.0 * mm];
      --  The sum, over the blocks executed since this was last cleared, of how far each block's Next_Block_Pos is
      --  from where its commands left the machine, which is how far position resets have moved the coordinates
      --  without moving the machine. On E it also counts the planner's rebasing after path-length extrusion
      --  correction and the flow scale's offset. Run_Pause_Cycle clears it before a pause plan and checks it after
      --  the resume plan.
   end record;
   --  Tracks the shared command-index stream and last queued position across primary and pause execution.

   Planner_Terminated : exception;
   --  Raised where the worker waits for a block from a planner whose runner has terminated. Blocks are only taken at
   --  a safe stop, so the last queued command is one.

   type Catch_Up_Axis_Set is array (Axis_Name) of Boolean;

   procedure Queue_Command
     (State              : in out Command_State;
      Pos                : Position;
      Transform          : Kinematic_Transform;
      Safe_Stop_After    : Boolean;
      Vel_Ratio          : Dimensionless;
      Catch_Up_Axes      : Catch_Up_Axis_Set;
      Pin_To_Block_Start : Motor_Pin_Selection;
      Stationary_Pos     : Motor_Position);
   --  Append one shaped command to the shared step queue and update State.

   function No_Pause_Requested return Boolean;
   --  Default pause-policy hook that always reports no pending pause request.

   procedure No_Pause_Handler (Pause_Position : Position; Reset_Requested : out Boolean);
   --  Default pause handler that performs no motion and reports that no reset was requested.

   type Axis_Fractions is array (Axis_Name) of Dimensionless;

   function Command_Fractions
     (Start_Pos, Target_Pos : Position; Transform : Kinematic_Transform; Catch_Up_Axes : Catch_Up_Axis_Set)
      return Axis_Fractions;
   --  Return per-axis fractions that keep pressure-advance catch-up within every motor's per-command delta limit.

end Prunt.Step_Generator;
