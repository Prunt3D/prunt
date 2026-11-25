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

with Ada.Finalization;
with Prunt.Float_Environment;
with Prunt.Step_Generator.Block_Executor;

package body Prunt.Step_Generator is

   pragma Extensions_Allowed (On);

   --  Keep rounded PA catch-up commands below the exact hardware limit.
   Catch_Up_Numerical_Safety_Factor : constant Dimensionless := 0.999;

   type Stop_Report is record
      Known              : Boolean := True;
      --  False if the hardware may never execute through Last_Command_Index.
      Position_Known     : Boolean := True;
      --  False if the motors will not be at Stop_Position, see Command_State.Motors_Pinned_Away.
      Last_Command_Index : Command_Index := 0;
      Stop_Position      : Position := [others => 0.0 * mm];
   end record;
   --  Where the runner stopped. See the Reset overload that reports it.

   package Reset_Control is
      procedure Request;
      --  Request that the runner stop at the next reset check. If the runner is idle, acknowledge immediately.

      function Pending return Boolean;
      --  True while an active runner has not yet acknowledged the current reset request. This does not take a lock
      --  because Runner polls it while moving, where a protected call could block.

      procedure Mark_Running;
      --  Mark the runner as active after setup has completed.

      procedure Acknowledge (Stop : Stop_Report);
      --  Mark the runner as stopped at Stop and clear any pending reset request.

      procedure Acknowledge_Termination;
      --  Mark a terminated runner as stopped at an unknown point and clear any pending reset request.

      procedure Get_Stop (Runner_Stopped : out Boolean; Stop : out Stop_Report);
      --  Runner_Stopped is True when the runner has stopped and not been set up again, and Stop is where it stopped.

      procedure Wait_For_Acknowledgement (Timeout : Duration; Acknowledged : out Boolean; Stop : out Stop_Report);
      --  Block until Request has been acknowledged or there was no active runner to reset. Acknowledged is False if
      --  Timeout expired first. Stop is where the runner last stopped, which stays valid while it is not running
      --  because it queues nothing until the next setup.
   end Reset_Control;

   package body Reset_Control is
      Reset_Pending : Boolean := False
      with Atomic, Volatile;
      --  Only Lifecycle writes this, so it always agrees with the protected runner state.

      protected Lifecycle is
         procedure Request;
         procedure Mark_Running;
         procedure Acknowledge (Stop : Stop_Report);
         procedure Get_Stop (Runner_Stopped : out Boolean; Stop : out Stop_Report);
         entry Wait_For_Acknowledgement (Stop : out Stop_Report);
      private
         Reset_Acknowledged : Boolean := True;
         Runner_Running     : Boolean := False;
         Last_Stop          : Stop_Report;
      end Lifecycle;

      protected body Lifecycle is
         procedure Request is
         begin
            if Runner_Running then
               Reset_Pending := True;
               Reset_Acknowledged := False;
            else
               Reset_Pending := False;
               Reset_Acknowledged := True;
            end if;
         end Request;

         procedure Mark_Running is
         begin
            Runner_Running := True;
            Reset_Pending := False;
            Reset_Acknowledged := True;
         end Mark_Running;

         procedure Acknowledge (Stop : Stop_Report) is
         begin
            Runner_Running := False;
            Reset_Pending := False;
            Reset_Acknowledged := True;
            Last_Stop := Stop;
         end Acknowledge;

         procedure Get_Stop (Runner_Stopped : out Boolean; Stop : out Stop_Report) is
         begin
            Runner_Stopped := not Runner_Running;
            Stop := Last_Stop;
         end Get_Stop;

         entry Wait_For_Acknowledgement (Stop : out Stop_Report) when Reset_Acknowledged is
         begin
            Stop := Last_Stop;
         end Wait_For_Acknowledgement;
      end Lifecycle;

      procedure Request is
      begin
         Lifecycle.Request;
      end Request;

      function Pending return Boolean
      is (Reset_Pending);

      procedure Mark_Running is
      begin
         Lifecycle.Mark_Running;
      end Mark_Running;

      procedure Acknowledge (Stop : Stop_Report) is
      begin
         Lifecycle.Acknowledge (Stop);
      end Acknowledge;

      procedure Acknowledge_Termination is
      begin
         Lifecycle.Acknowledge ((Known => False, Position_Known => False, others => <>));
      end Acknowledge_Termination;

      procedure Get_Stop (Runner_Stopped : out Boolean; Stop : out Stop_Report) is
      begin
         Lifecycle.Get_Stop (Runner_Stopped, Stop);
      end Get_Stop;

      procedure Wait_For_Acknowledgement (Timeout : Duration; Acknowledged : out Boolean; Stop : out Stop_Report) is
      begin
         select
            Lifecycle.Wait_For_Acknowledgement (Stop);
            Acknowledged := True;
         or
            delay Timeout;
            Acknowledged := False;
            Stop := (Known => False, Position_Known => False, others => <>);
         end select;
      end Wait_For_Acknowledgement;
   end Reset_Control;

   protected Halt_Control is
      procedure Request;
      procedure Acknowledge (Idle_Confirmed : Boolean; Last_Command_Index : Command_Index);
      entry Wait_For_Acknowledgement (Idle_Confirmed : out Boolean; Last_Command_Index : out Command_Index);
   private
      Halt_Acknowledged   : Boolean := False;
      Hardware_Is_Idle    : Boolean := False;
      Final_Command_Index : Command_Index := 0;
   end Halt_Control;

   protected body Halt_Control is
      procedure Request is
      begin
         Halt_Acknowledged := False;
      end Request;

      procedure Acknowledge (Idle_Confirmed : Boolean; Last_Command_Index : Command_Index) is
      begin
         Hardware_Is_Idle := Idle_Confirmed;
         Final_Command_Index := Last_Command_Index;
         Halt_Acknowledged := True;
      end Acknowledge;

      entry Wait_For_Acknowledgement (Idle_Confirmed : out Boolean; Last_Command_Index : out Command_Index)
        when Halt_Acknowledged
      is
      begin
         Idle_Confirmed := Hardware_Is_Idle;
         Last_Command_Index := Final_Command_Index;
      end Wait_For_Acknowledgement;
   end Halt_Control;

   Do_Pause : Boolean := False
   with Atomic, Volatile;
   Do_Halt  : Boolean := False
   with Atomic, Volatile;
   Paused   : Boolean := False
   with Atomic, Volatile;
   Resuming : Boolean := False
   with Atomic, Volatile;
   --  True while Run_Pause_Cycle runs a resume plan.

   Last_Executed_Primary_Corner_ID : Planner_Corner_ID := 0
   with Atomic, Volatile;

   procedure Reset (Stop_Known : out Boolean; Last_Command_Index : out Command_Index; Stop_Position : out Position) is
      Acknowledged : Boolean;
      Stop         : Stop_Report;
   begin
      Reset_Control.Request;

      loop
         Reset_Control.Wait_For_Acknowledgement (0.1, Acknowledged, Stop);
         exit when Acknowledged;

         if Runner'Terminated then
            Reset_Control.Acknowledge_Termination;
            Stop := (Known => False, Position_Known => False, others => <>);
            exit;
         end if;
      end loop;

      Stop_Known := Stop.Known and then Stop.Position_Known;
      Last_Command_Index := Stop.Last_Command_Index;
      Stop_Position := Stop.Stop_Position;
   end Reset;

   procedure Reset is
      Stop_Known         : Boolean;
      Last_Command_Index : Command_Index;
      Stop_Position      : Position;
      pragma Unreferenced (Stop_Known, Last_Command_Index, Stop_Position);
   begin
      Reset (Stop_Known, Last_Command_Index, Stop_Position);
   end Reset;

   procedure Soft_Halt is
      Idle_Confirmed     : Boolean;
      Last_Command_Index : Command_Index;
   begin
      Soft_Halt (Idle_Confirmed, Last_Command_Index);
      if not Idle_Confirmed then
         raise Hardware_Communication_Error with "Step generator stopped without confirming physical idle.";
      end if;
   end Soft_Halt;

   procedure Soft_Halt (Idle_Confirmed : out Boolean; Last_Command_Index : out Command_Index) is
      Runner_Stopped : Boolean;
      Stop           : Stop_Report;
   begin
      Idle_Confirmed := False;
      Last_Command_Index := 0;

      Reset_Control.Get_Stop (Runner_Stopped, Stop);
      if Runner_Stopped then
         --  A reset has already stopped the worker, for example a cancellation that could not confirm its stop. It
         --  queues nothing until the next setup, so it can not acknowledge a halt, but the hardware may still be
         --  executing what it queued. It does so even when the stop has no known position.
         Last_Command_Index := Stop.Last_Command_Index;
         if Stop.Known then
            begin
               Wait_Until_Idle (Stop.Last_Command_Index);
               Idle_Confirmed := True;
            exception
               when Hardware_Communication_Error =>
                  null;
            end;
         end if;
         return;
      end if;

      Halt_Control.Request;
      Do_Halt := True;
      Do_Pause := True;

      loop
         select
            Halt_Control.Wait_For_Acknowledgement (Idle_Confirmed, Last_Command_Index);
            exit;
         or
            delay 0.1;

            if Runner'Terminated then
               exit;
            end if;
         end select;
      end loop;

      Reset;
   end Soft_Halt;

   procedure Pause is
   begin
      Do_Pause := True;
   end Pause;

   procedure Resume is
   begin
      if Do_Halt or else Cancellation_Is_Active then
         return;
      end if;

      Do_Pause := False;

      --  A cancellation pauses once it is active. If it became active since the check above, the clear may have undone
      --  its pause, and a moving block would then run on until the cancellation requests the pause again, so restore
      --  it. One that becomes active after this check pauses after the clear.
      if Cancellation_Is_Active then
         Do_Pause := True;
      end if;
   end Resume;

   function Is_Paused return Boolean is
   begin
      return Paused;
   end Is_Paused;

   function Is_Pause_Requested return Boolean is
   begin
      return Do_Pause;
   end Is_Pause_Requested;

   function Is_Pause_Waiting_For_Resume return Boolean is
   begin
      return Resuming and then Do_Pause and then not Do_Halt and then not Cancellation_Is_Active;
   end Is_Pause_Waiting_For_Resume;

   function Get_Last_Executed_Primary_Corner_ID return Planner_Corner_ID is
   begin
      return Last_Executed_Primary_Corner_ID;
   end Get_Last_Executed_Primary_Corner_ID;

   procedure Set_Live_Feedrate_Scale (Scale : Dimensionless) is
   begin
      Live_Feedrate_Scale_Value := Scale;
   end Set_Live_Feedrate_Scale;

   procedure Set_Live_Flow_Scale (Scale : Dimensionless) is
   begin
      Live_Flow_Scale_Value := Scale;
   end Set_Live_Flow_Scale;

   function Live_Feedrate_Scale return Dimensionless is
   begin
      return Live_Feedrate_Scale_Value;
   end Live_Feedrate_Scale;

   function Live_Flow_Scale return Dimensionless is
   begin
      return Live_Flow_Scale_Value;
   end Live_Flow_Scale;

   function Command_Fractions
     (Start_Pos, Target_Pos : Position; Transform : Kinematic_Transform; Catch_Up_Axes : Catch_Up_Axis_Set)
      return Axis_Fractions
   is
      Start_Motor_Pos  : constant Motor_Position := Transform_To_Motor_Position (Start_Pos, Transform);
      Target_Motor_Pos : constant Motor_Position := Transform_To_Motor_Position (Target_Pos, Transform);
      Result           : Axis_Fractions := [others => 1.0];
   begin
      for Motor in Motor_Name loop
         declare
            Motor_Delta       : constant Dimensionless := Target_Motor_Pos (Motor) - Start_Motor_Pos (Motor);
            Limit             : constant Dimensionless := abs Maximum_Deltas_Per_Command (Motor);
            Safe_Limit        : constant Dimensionless := Catch_Up_Numerical_Safety_Factor * Limit;
            Catch_Up_Axis     : Axis_Name := Axis_Name'First;
            Has_Catch_Up_Axis : Boolean := False;
         begin
            for Axis in Axis_Name loop
               if Transform_Motor_Affects_Axis (Transform, Motor, Axis) then
                  if Catch_Up_Axes (Axis) then
                     Catch_Up_Axis := Axis;
                     Has_Catch_Up_Axis := True;
                  end if;
               end if;
            end loop;

            if abs Motor_Delta > Limit then
               if not Has_Catch_Up_Axis then
                  raise Constraint_Error with "Maximum_Delta_Per_Command exceeded without pressure advance catch-up.";
               elsif Limit <= 0.0 then
                  Result (Catch_Up_Axis) := 0.0;
               else
                  Result (Catch_Up_Axis) := Dimensionless'Min (Result (Catch_Up_Axis), Safe_Limit / abs Motor_Delta);
               end if;
            end if;
         end;
      end loop;

      return Result;
   end Command_Fractions;

   procedure Queue_Command
     (State              : in out Command_State;
      Pos                : Position;
      Transform          : Kinematic_Transform;
      Safe_Stop_After    : Boolean;
      Vel_Ratio          : Dimensionless;
      Catch_Up_Axes      : Catch_Up_Axis_Set;
      Pin_To_Block_Start : Motor_Pin_Selection;
      Stationary_Pos     : Motor_Position)
   is
      procedure Emit (Emit_Pos : Position; Emit_Safe_Stop_After : Boolean);

      procedure Emit (Emit_Pos : Position; Emit_Safe_Stop_After : Boolean) is
         Motor_Pos   : Motor_Position := Transform_To_Motor_Position (Emit_Pos, Transform);
         Pinned_Away : Boolean := False;
      begin
         for Motor in Motor_Name loop
            if Pin_To_Block_Start (Motor) then
               Pinned_Away := @ or else Motor_Pos (Motor) /= Stationary_Pos (Motor);
               Motor_Pos (Motor) := Stationary_Pos (Motor);
            end if;
         end loop;

         if State.Extrusion_Check_Cycles_Remaining > 0 then
            State.Extrusion_Check_Cycles_Remaining := @ - 1;
         elsif Emit_Pos (E_Axis) /= State.Last_Queued_Position (E_Axis) then
            for Motor in Motor_Name loop
               if not Pin_To_Block_Start (Motor) and then Transform_Motor_Affects_Axis (Transform, Motor, E_Axis) then
                  if not Extrusion_Is_Allowed then
                     raise Constraint_Error with "Cold extrusion prevented.";
                  end if;
                  State.Extrusion_Check_Cycles_Remaining := Extrusion_Check_Interval_Cycles - 1;
                  exit;
               end if;
            end loop;
         end if;

         State.Current_Command_Index := @ + 1;
         State.Last_Queued_Position := Emit_Pos;
         State.Motors_Pinned_Away := Pinned_Away;
         Enqueue_Command
           (Pos             => Emit_Pos,
            Motor_Pos       => Motor_Pos,
            Index           => State.Current_Command_Index,
            Safe_Stop_After => Emit_Safe_Stop_After,
            Vel_Ratio       => Vel_Ratio);
      end Emit;

      Target_Pos : constant Position := Pos;
   begin
      loop
         declare
            Fractions : constant Axis_Fractions :=
              Command_Fractions
                (Start_Pos     => State.Last_Queued_Position,
                 Target_Pos    => Target_Pos,
                 Transform     => Transform,
                 Catch_Up_Axes => Catch_Up_Axes);
            Complete  : Boolean := True;
         begin
            for Axis in Axis_Name loop
               if Fractions (Axis) < 1.0 then
                  Complete := False;
                  if Fractions (Axis) <= 0.0 then
                     raise Constraint_Error with "Maximum_Delta_Per_Command catch-up can not make progress.";
                  end if;
               end if;
            end loop;

            if Complete then
               Emit (Target_Pos, Safe_Stop_After);
               exit;
            end if;

            declare
               Intermediate_Pos : Position := State.Last_Queued_Position;
            begin
               for Axis in Axis_Name loop
                  Intermediate_Pos (Axis) :=
                    State.Last_Queued_Position (Axis)
                    + (Target_Pos (Axis) - State.Last_Queued_Position (Axis)) * Fractions (Axis);
               end loop;

               if Intermediate_Pos = State.Last_Queued_Position then
                  raise Constraint_Error with "Maximum_Delta_Per_Command catch-up stalled.";
               end if;

               Emit (Intermediate_Pos, False);
            end;

            exit when not Safe_Stop_After;
         end;
      end loop;
   end Queue_Command;

   function No_Pause_Requested return Boolean is
   begin
      return False;
   end No_Pause_Requested;

   procedure No_Pause_Handler (Pause_Position : Position; Reset_Requested : out Boolean) is
      pragma Unreferenced (Pause_Position);
   begin
      Reset_Requested := False;
   end No_Pause_Handler;

   task body Runner is
      Commands         : Command_State;
      Active_Transform : Kinematic_Transform;
      Stop_Known       : Boolean := True;
      --  False once hardware communication has failed, as the hardware may never execute the queued commands.

      type Runner_Finalizer is new Ada.Finalization.Limited_Controlled with null record;

      overriding
      procedure Finalize (This : in out Runner_Finalizer);

      overriding
      procedure Finalize (This : in out Runner_Finalizer) is
         pragma Unreferenced (This);
      begin
         Paused := False;
      end Finalize;

      Lifetime    : Runner_Finalizer;
      pragma Unreferenced (Lifetime);
      Block       : Planner.Block_Handle;
      Pause_Block : Pause_Planner.Block_Handle;
      --  Each handle releases its slot on task exit, including abort or a failure finalizing the other handle.

      procedure Run_Pause_Cycle (Pause_Position : Position; Reset_Requested : out Boolean);

      procedure Wait_At_Stop_For_Reset;
      --  Wait for a reset after Planner_Terminated or Loop_Move_Rejected, acknowledging a halt meanwhile once the
      --  hardware has executed the last queued command, which is a safe stop.

      procedure Enter_Halted_State (Reset_Requested : out Boolean);
      --  Acknowledge the halt once the hardware has executed every queued command, then wait for the reset that
      --  follows it. Only call this stopped, after a command that is safe to stop after.

      procedure Halt_Pause_Plan (Pause_Position : Position; Reset_Requested : out Boolean);

      procedure Hold_Primary_Block (Reset_Requested : out Boolean);
      --  Before the dequeued primary block starts, wait while cancellation is active for the pause or halt that
      --  follows it, and run the pause cycle when it arrives, or for a reset. A block-end wait that the cancellation
      --  cut short, such as a heater wait, would otherwise let the next block extrude with a cold nozzle.

      function Primary_Pause_Requested return Boolean;

      function Halt_Requested return Boolean;

      procedure Publish_Primary_Corner_ID (Corner_ID : Planner_Corner_ID);

      procedure Ignore_Corner_ID_Publication (Corner_ID : Planner_Corner_ID);

      procedure Reject_Pause_Loop_Move
        (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type; Repeated_Step : Length);

      function No_Pause_Motor_Is_Pinned
        (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type; Transform : Kinematic_Transform; Motor : Motor_Name)
         return Boolean;

      function No_Pause_Live_Scales (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type) return Boolean;

      procedure Enter_Halted_State (Reset_Requested : out Boolean) is
      begin
         Wait_Until_Idle (Commands.Current_Command_Index);
         Halt_Control.Acknowledge (True, Commands.Current_Command_Index);

         loop
            Reset_Requested := Reset_Control.Pending;
            exit when Reset_Requested;
            delay 0.1;
         end loop;
      end Enter_Halted_State;

      procedure Halt_Pause_Plan (Pause_Position : Position; Reset_Requested : out Boolean) is
         pragma Unreferenced (Pause_Position);
      begin
         Enter_Halted_State (Reset_Requested);
      end Halt_Pause_Plan;

      function Primary_Pause_Requested return Boolean is
      begin
         return Do_Pause or else Do_Halt;
      end Primary_Pause_Requested;

      function Halt_Requested return Boolean is
      begin
         return Do_Halt;
      end Halt_Requested;

      procedure Publish_Primary_Corner_ID (Corner_ID : Planner_Corner_ID) is
         Last_Executed : constant Planner_Corner_ID := Last_Executed_Primary_Corner_ID;
      begin
         if Corner_ID < Last_Executed then
            raise Constraint_Error
              with "Corner ID publication moved backwards from" & Last_Executed'Image & " to" & Corner_ID'Image & ".";
         end if;

         Last_Executed_Primary_Corner_ID := Corner_ID;
      end Publish_Primary_Corner_ID;

      procedure Ignore_Corner_ID_Publication (Corner_ID : Planner_Corner_ID) is
         pragma Unreferenced (Corner_ID);
      begin
         null;
      end Ignore_Corner_ID_Publication;

      procedure Reject_Pause_Loop_Move
        (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type with Unreferenced;
         Repeated_Step  : Length with Unreferenced) is
      begin
         raise Program_Error with "Homing moves are not allowed in pause plans.";
      end Reject_Pause_Loop_Move;

      function No_Pause_Motor_Is_Pinned
        (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type with Unreferenced;
         Transform      : Kinematic_Transform with Unreferenced;
         Motor          : Motor_Name with Unreferenced) return Boolean
      is (False);

      function No_Pause_Live_Scales (Resetting_Data : Pause_Planner.Flush_Resetting_Data_Type with Unreferenced)
      return Boolean
      is (False);

      package Primary_Block_Executor is new
        Block_Executor
          (Active_Planner                    => Planner,
           Allow_Homing                      => True,
           Reset_Pending                     => Reset_Control.Pending,
           Start_Block_Callback              => Start_Planner_Block,
           Setup_Loop_Move_Callback          => Setup_Loop_Move,
           Check_Loop_Move_Callback          => Check_Loop_Move,
           Pin_Motor_To_Block_Start_Callback => Pin_Motor_To_Block_Start,
           Uses_Live_Scales_Callback         => Block_Uses_Live_Scales,
           Start_Corner_Callback             => Start_Corner,
           Finish_Block_Callback             => Finish_Planner_Block,
           Publish_Corner_ID                 => Publish_Primary_Corner_ID,
           Pause_Requested                   => Primary_Pause_Requested,
           Halt_Requested                    => Halt_Requested,
           Handle_Pause                      => Run_Pause_Cycle);

      package Pause_Block_Executor is new
        Block_Executor
          (Active_Planner                    => Pause_Planner,
           Allow_Homing                      => False,
           Reset_Pending                     => Reset_Control.Pending,
           Start_Block_Callback              => Start_Pause_Planner_Block,
           Setup_Loop_Move_Callback          => Reject_Pause_Loop_Move,
           Check_Loop_Move_Callback          => Reject_Pause_Loop_Move,
           Pin_Motor_To_Block_Start_Callback => No_Pause_Motor_Is_Pinned,
           Uses_Live_Scales_Callback         => No_Pause_Live_Scales,
           Start_Corner_Callback             => Start_Pause_Corner,
           Finish_Block_Callback             => Finish_Pause_Planner_Block,
           Publish_Corner_ID                 => Ignore_Corner_ID_Publication,
           Pause_Requested                   => Halt_Requested,
           Halt_Requested                    => Halt_Requested,
           Handle_Pause                      => Halt_Pause_Plan);
      --  A halt slews a pause or resume plan to a stop like primary motion, or stops it between blocks, and abandons
      --  the rest of the plan. Running on after a halt would move the machine after a safe stop was requested, and
      --  after a block-end wait that cancellation cut short, such as a resume plan's reheat, the rest of the plan
      --  could extrude with a cold nozzle. The controller resets the pause planner after the halt, which drops the
      --  blocks left in it.

      procedure Run_Pause_Cycle (Pause_Position : Position; Reset_Requested : out Boolean) is
         Stable_Pause_Position : constant Position := Pause_Position;
         --  Implicit pass-by-reference was a mistake.

         procedure Execute_Pause_Plan (Resume_Plan : Boolean);
         procedure Wait_For_Resume;

         procedure Hold_While_Cancelling;
         --  Cancellation cuts block-end waits short, such as a resume plan's reheat, and the reset or halt that
         --  follows it may come later. Until then the resume goes no further: the rest of the plan could unretract
         --  with a cold nozzle, and the primary block would print. Stop when either arrives, or go on if the
         --  cancellation ends without one. A pending halt also stops here when there is no cancellation.

         procedure Hold_While_Cancelling is
         begin
            loop
               Reset_Requested := Reset_Control.Pending;
               if Reset_Requested then
                  return;
               end if;

               if Do_Halt then
                  Enter_Halted_State (Reset_Requested);
                  return;
               end if;

               exit when not Cancellation_Is_Active;

               delay 0.01;
            end loop;
         end Hold_While_Cancelling;

         procedure Execute_Pause_Plan (Resume_Plan : Boolean) is
            Plan_Done : Boolean;
         begin
            if Resume_Plan then
               Handle_Resume (Stable_Pause_Position, Commands.Current_Command_Index);
            else
               Handle_Pause (Stable_Pause_Position, Commands.Current_Command_Index);
            end if;

            loop
               Pause_Block_Executor.Dequeue_Block (Pause_Block, Commands, Reset_Requested);
               if Reset_Requested then
                  return;
               end if;
               Pause_Block_Executor.Execute_Block (Pause_Block, Active_Transform, Commands, Reset_Requested);
               if Reset_Requested then
                  return;
               end if;
               Plan_Done := Is_Pause_Plan_Done (Pause_Planner.Flush_Resetting_Data (Pause_Block));
               Pause_Planner.Release (Pause_Block);
               --  Also after the last block, so a halt during its block-end callback does not resume the primary
               --  block. A cancellation runs the pause plan to its end, so only the resume plan holds.
               if Resume_Plan then
                  Hold_While_Cancelling;
                  if Reset_Requested then
                     return;
                  end if;
               end if;
               exit when Plan_Done;
            end loop;
         end Execute_Pause_Plan;

         procedure Wait_For_Resume is
         begin
            loop
               Reset_Requested := Reset_Control.Pending;
               if Reset_Requested then
                  return;
               end if;

               --  Resume ignores requests during a cancellation, but one requested just before it began waits here for
               --  the reset or halt that follows it.
               exit when Do_Halt or else (not Do_Pause and then not Cancellation_Is_Active);

               delay 0.1;
            end loop;
         end Wait_For_Resume;
      begin
         Reset_Requested := False;
         Paused := True;
         Commands.Coordinate_Shift := [others => 0.0 * mm];

         if Do_Halt then
            Enter_Halted_State (Reset_Requested);
            return;
         end if;

         Execute_Pause_Plan (Resume_Plan => False);
         if Reset_Requested then
            return;
         end if;

         --  A halt during the plan's last block-end callback is only seen here.
         if Do_Halt then
            Enter_Halted_State (Reset_Requested);
            return;
         end if;

         Wait_For_Resume;
         if Reset_Requested then
            return;
         end if;

         if Do_Halt then
            Enter_Halted_State (Reset_Requested);
            return;
         end if;

         --  A pause requested from here on is seen once the plan has ended, see Is_Pause_Waiting_For_Resume.
         Resuming := True;
         Execute_Pause_Plan (Resume_Plan => True);
         Resuming := False;
         if Reset_Requested then
            return;
         end if;

         if Commands.Last_Queued_Position /= Stable_Pause_Position then
            raise Constraint_Error with "Pause resume plan did not return to the pause position.";
         end if;

         --  A position reset moves the coordinates without moving the machine, so a plan can end at the pause
         --  position's coordinates with the machine elsewhere, such as one that resets to them at the park instead of
         --  moving back. Primary motion would then go on from the wrong place. E has no such position: the hardware is
         --  given the commanded E at the end of every stopped block, which path-length extrusion correction and its
         --  rounding can move the last command away from.
         for A in Axis_Name loop
            if A /= E_Axis and then Commands.Coordinate_Shift (A) /= 0.0 * mm then
               raise Constraint_Error
                 with "Pause resume plan did not move the machine back to the pause position: position resets moved "
                      & A'Image & " by" & Dimensionless'Image (Commands.Coordinate_Shift (A) / mm) & " mm.";
            end if;
         end loop;

         Paused := False;
      exception
         when others =>
            Paused := False;
            Resuming := False;
            raise;
      end Run_Pause_Cycle;

      procedure Wait_At_Stop_For_Reset is
         Idle_Checked   : Boolean := False;
         Idle_Confirmed : Boolean := False;
      begin
         loop
            exit when Reset_Control.Pending;

            if Do_Halt then
               if not Idle_Checked then
                  Idle_Checked := True;
                  begin
                     Wait_Until_Idle (Commands.Current_Command_Index);
                     Idle_Confirmed := True;
                  exception
                     when Hardware_Communication_Error =>
                        Stop_Known := False;
                  end;
               end if;
               Halt_Control.Acknowledge (Idle_Confirmed, Commands.Current_Command_Index);
            end if;

            delay 0.01;
         end loop;
      end Wait_At_Stop_For_Reset;

      procedure Hold_Primary_Block (Reset_Requested : out Boolean) is
      begin
         Reset_Requested := False;

         while Cancellation_Is_Active loop
            Reset_Requested := Reset_Control.Pending;
            exit when Reset_Requested;

            if Primary_Pause_Requested then
               --  The pause cycle does not resume while the cancellation is active.
               Run_Pause_Cycle (Commands.Last_Queued_Position, Reset_Requested);
               exit when Reset_Requested;
            else
               delay 0.01;
            end if;
         end loop;
      end Hold_Primary_Block;
   begin
      loop
         Paused := False;
         Do_Pause := False;
         Do_Halt := False;
         Planner.Release (Block);
         Pause_Planner.Release (Pause_Block);
         --  Main only exits once the last queued command is a safe stop. Unless hardware communication failed,
         --  Last_Queued_Position is then where the hardware will be after executing it: the slewed stop of a reset,
         --  or the position the last finished block reset the hardware to. A reset or a halt may stop a block that
         --  holds motors at their block start before the block's end gives the hardware their positions, and those
         --  motors are then not where that stop puts them.
         Reset_Control.Acknowledge
           ((Known              => Stop_Known,
             Position_Known     => not Commands.Motors_Pinned_Away,
             Last_Command_Index => Commands.Current_Command_Index,
             Stop_Position      => Commands.Last_Queued_Position));
         Commands.Extrusion_Check_Cycles_Remaining := 0;

         accept Setup
           (Transform : Kinematic_Transform; Start_Position : Position; Reset_Command_Index : Boolean := False)
         do
            --  The accept body runs on this task's thread, which evaluates the proved profiles and blends of each
            --  block it executes.
            Float_Environment.Check;
            Active_Transform := Transform;
            --  A pause before the first block pauses here. Cancellation restarts wherever the machine stopped.
            Commands.Last_Queued_Position := Start_Position;
            Commands.Motors_Pinned_Away := False;
            if Reset_Command_Index then
               Commands.Current_Command_Index := 0;
            end if;
            Stop_Known := True;
            Reset_Control.Mark_Running;
         end Setup;

         Main : loop
            declare
               Reset_Requested : Boolean;
            begin
               Primary_Block_Executor.Dequeue_Block (Block, Commands, Reset_Requested);
               exit Main when Reset_Requested;

               Hold_Primary_Block (Reset_Requested);
               exit Main when Reset_Requested;

               Primary_Block_Executor.Execute_Block (Block, Active_Transform, Commands, Reset_Requested);
               Planner.Release (Block);
               exit Main when Reset_Requested;
            exception
               when Hardware_Communication_Error =>
                  Stop_Known := False;
                  loop
                     Halt_Control.Acknowledge (False, Commands.Current_Command_Index);
                     exit when Reset_Control.Pending;
                     delay 0.01;
                  end loop;
                  exit Main;
               when Controller_Shutdown_Requested =>
                  --  This exception is only raised after the shutdown block has confirmed hardware idle.
                  loop
                     Halt_Control.Acknowledge (True, Commands.Current_Command_Index);
                     exit when Reset_Control.Pending;
                     delay 0.01;
                  end loop;
                  exit Main;
               when Planner_Terminated =>
                  --  The planner reports why its runner terminated, and the controller then halts and resets this
                  --  worker, which must stay alive for that: a halt that finds it terminated can not confirm that the
                  --  machine stopped, so shutdown would cut power instead of fencing its output changes.
                  Wait_At_Stop_For_Reset;
                  exit Main;
               when Loop_Move_Rejected =>
                  --  Check_Loop_Move has reported why, and as for Planner_Terminated the controller then halts and
                  --  resets this worker. It rejected the homing block before queueing any of its commands, so the last
                  --  queued command is the safe stop before that block. Running the blocks queued after it would move
                  --  from a homed position that was never reached.
                  Wait_At_Stop_For_Reset;
                  exit Main;
            end;
         end loop Main;
      end loop;
   end Runner;

end Prunt.Step_Generator;
