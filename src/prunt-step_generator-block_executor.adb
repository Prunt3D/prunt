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

with Prunt.Input_Shapers.Shapers;

package body Prunt.Step_Generator.Block_Executor is

   pragma Extensions_Allowed (On);

   use type Active_Planner.Corners_Index;
   use type Input_Shapers.Cycle_Count;
   use type Input_Shapers.Shaper_Kind;
   use type Motion_Planner.Kinematic_Parameters;

   Cached_Params     : Motion_Planner.Kinematic_Parameters;
   Cached_Flow_Scale : Dimensionless := 0.0;
   Cached_Overshoot  : Dimensionless := 0.0;
   Cached_Timings    : Slew_Timings;
   --  The last timings that Run_Slew_Timings worked out, for Cached_Params, Cached_Flow_Scale and Cached_Overshoot, or
   --  none while Cached_Flow_Scale is 0.0. Only the step generator's runner uses them.

   function Run_Slew_Timings (Params : Motion_Planner.Kinematic_Parameters) return Slew_Timings is
      Flow_Scale : constant Dimensionless := Maximum_Live_Flow_Scale;
      Overshoot  : constant Dimensionless := Live_Scale_Overshoot;
   begin
      if Cached_Flow_Scale /= Flow_Scale or else Cached_Overshoot /= Overshoot or else Cached_Params /= Params then
         declare
            Limits : constant Live_Scale_Slews.Slew_Limits :=
              Live_Scale_Slews.Planned_Slew_Limits (Params, Flow_Scale, Overshoot);
         begin
            Cached_Timings :=
              (Speed => Live_Scale_Slews.Timing (Limits, Live_Scale_Slews.Speed_Scale),
               Flow  => Live_Scale_Slews.Timing (Limits, Live_Scale_Slews.Flow_Scale));
            Cached_Params := Params;
            Cached_Flow_Scale := Flow_Scale;
            Cached_Overshoot := Overshoot;
         end;
      end if;
      return Cached_Timings;
   end Run_Slew_Timings;

   type Pausing_State_Kind is (Running_Kind, Stopping_Kind, Resuming_Kind);
   --  Stopping_Kind takes the speed scale to a stop for a pause, halt or reset, and Resuming_Kind back up after a
   --  pause until it is at rest at the live feedrate scale.

   procedure Dequeue_Block
     (Block : in out Active_Planner.Block_Handle; Commands : in out Command_State; Reset_Requested : out Boolean)
   is
      Timed_Out : Boolean;
   begin
      Reset_Requested := False;

      loop
         begin
            Active_Planner.Dequeue (Block, Timed_Out);
         exception
            when Tasking_Error =>
               raise Planner_Terminated with "Motion planner runner has terminated.";
         end;

         Reset_Requested := Reset_Pending;
         if Reset_Requested then
            return;
         end if;

         if Pause_Requested then
            Handle_Pause (Commands.Last_Queued_Position, Reset_Requested);
            if Reset_Requested then
               return;
            end if;
         end if;

         exit when not Timed_Out;
      end loop;
   end Dequeue_Block;

   procedure Execute_Block
     (Block           : in out Active_Planner.Block_Handle;
      Transform       : Kinematic_Transform;
      Commands        : in out Command_State;
      Reset_Requested : out Boolean)
   is
      N_Corners          : Active_Planner.Corners_Index := Active_Planner.Corner_Count (Block);
      Pausing_State      : Pausing_State_Kind := Running_Kind;
      Current_Time       : Time := 0.0 * s;
      Shapers            : Input_Shapers.Shapers.Axial_Shapers;
      Has_Loop_Move      : Boolean := False;
      Catch_Up_Axes      : Catch_Up_Axis_Set := [others => False];
      Pin_To_Block_Start : constant Motor_Pin_Selection :=
        [for Motor in Motor_Name =>
           Pin_Motor_To_Block_Start_Callback (Active_Planner.Flush_Resetting_Data (Block), Transform, Motor)];
      Stationary_Pos     : constant Motor_Position :=
        Transform_To_Motor_Position (Active_Planner.Block_Start_Pos (Block), Transform);
      Has_Pinned_Motor   : constant Boolean := (for some Is_Pinned of Pin_To_Block_Start => Is_Pinned);
      Use_Input_Shapers  : constant Boolean := not Active_Planner.Is_Homing_Move (Block) and then not Has_Pinned_Motor;
      Live_Scales        : constant Boolean :=
        not Active_Planner.Is_Homing_Move (Block)
        and then Uses_Live_Scales_Callback (Active_Planner.Flush_Resetting_Data (Block));
      Timings            : constant Slew_Timings :=
        Run_Slew_Timings (Active_Planner.Block_Kinematic_Parameters (Block));
      --  Every block of a run has the same kinematic parameters, as the planner only blends blocks whose parameters
      --  are equal.
      --  The run starts from a stop, so it can start at the latest scales without moving them there.
      Speed              : Live_Scale_Slews.Scale_Cursor :=
        Live_Scale_Slews.At_Rest
          (Timing => Timings.Speed, Value => (if Live_Scales then Live_Feedrate_Scale_Value else 1.0));
      Flow               : Live_Scale_Slews.Scale_Cursor :=
        Live_Scale_Slews.At_Rest
          (Timing => Timings.Flow, Value => (if Live_Scales then Live_Flow_Scale_Value else 1.0));
      Flow_Offset        : Length := 0.0 * mm;
      --  How far the E position sent to the hardware is from the planned E position because of the flow scale.
      Last_Planned_E     : Length := Active_Planner.Block_Start_Pos (Block) (E_Axis);
      Entry_Position     : constant Position := Commands.Last_Queued_Position;
      Entry_Index        : constant Command_Index := Commands.Current_Command_Index;
      --  Where the machine is before the block, and the last command queued before it. A block without motion can
      --  start from an older position, such as a pause plan's first reset from where the previous pause plan ended.

      procedure Process_Corner_Extra_Data (Data : in out Active_Planner.Corner_Extra_Data_Type);
      procedure Publish_Block_Corner_ID (Corner : Active_Planner.Corners_Index);
      function Executed_Position (Planned : Position) return Position;
      --  Return the position to send to the hardware for the planned position Planned, which is the next one in the
      --  run, applying the flow scale in use to the E motion since the previous one. Updates Flow_Offset.
      procedure Queue_Block_Command
        (Pos             : Position;
         Safe_Stop_After : Boolean;
         Vel_Ratio       : Dimensionless;
         Catch_Up_Axes   : Catch_Up_Axis_Set := [others => False]);
      procedure Queue_Loop_Command (Pos : Position; Safe_Stop_After : Boolean; Vel_Ratio : Dimensionless);
      function Planned_Loop_Step return Length
      with Pre => Active_Planner.Is_Homing_Move (Block);
      --  Return the step that Queue_Loop_Command will give the hardware for this homing block, before any of the
      --  block's commands are queued. Raise Constraint_Error if the block would end without a loop command.

      procedure Process_Corner_Extra_Data (Data : in out Active_Planner.Corner_Extra_Data_Type) is
      begin
         Start_Corner_Callback (Commands.Current_Command_Index, Data);
      end Process_Corner_Extra_Data;

      procedure Publish_Block_Corner_ID (Corner : Active_Planner.Corners_Index) is
         Corner_ID : constant Planner_Corner_ID := Active_Planner.Corner_ID (Block, Corner);
      begin
         if Corner = N_Corners and then Active_Planner.Has_Associated_Overflow_Block (Block) then
            return;
         end if;

         Publish_Corner_ID (Corner_ID);
      end Publish_Block_Corner_ID;

      function Executed_Position (Planned : Position) return Position is
         Result : Position := Planned;
      begin
         if Live_Scales then
            --  Only touch E when the flow scale has changed it, so that unscaled motion stays bit for bit as planned.
            if Live_Scale_Slews.Value (Flow) /= 1.0 then
               Flow_Offset :=
                 Flow_Offset + (Live_Scale_Slews.Value (Flow) - 1.0) * (Planned (E_Axis) - Last_Planned_E);
            end if;
            Last_Planned_E := Planned (E_Axis);

            if Flow_Offset /= 0.0 * mm then
               Result (E_Axis) := Planned (E_Axis) + Flow_Offset;
            end if;
         end if;

         return Result;
      end Executed_Position;

      procedure Queue_Block_Command
        (Pos             : Position;
         Safe_Stop_After : Boolean;
         Vel_Ratio       : Dimensionless;
         Catch_Up_Axes   : Catch_Up_Axis_Set := [others => False]) is
      begin
         Queue_Command
           (State              => Commands,
            Pos                => Pos,
            Transform          => Transform,
            Safe_Stop_After    => Safe_Stop_After,
            Vel_Ratio          => Vel_Ratio,
            Catch_Up_Axes      => Catch_Up_Axes,
            Pin_To_Block_Start => Pin_To_Block_Start,
            Stationary_Pos     => Stationary_Pos);
      end Queue_Block_Command;

      procedure Queue_Loop_Command (Pos : Position; Safe_Stop_After : Boolean; Vel_Ratio : Dimensionless) is
         Fractions  : constant Axis_Fractions :=
           Command_Fractions
             (Start_Pos     => Commands.Last_Queued_Position,
              Target_Pos    => Pos,
              Transform     => Transform,
              Catch_Up_Axes => [others => False]);
         Motor_Pos   : Motor_Position := Transform_To_Motor_Position (Pos, Transform);
         Next_Index  : constant Command_Index := Commands.Current_Command_Index + 1;
         Step        : constant Length := abs (Pos - Commands.Last_Queued_Position);
         Pinned_Away : Boolean := False;
      begin
         for Axis in Axis_Name loop
            if Fractions (Axis) < 1.0 then
               raise Constraint_Error with "A loop command unexpectedly requires subdivision.";
            end if;
         end loop;

         for Motor in Motor_Name loop
            if Pin_To_Block_Start (Motor) then
               Pinned_Away := @ or else Motor_Pos (Motor) /= Stationary_Pos (Motor);
               Motor_Pos (Motor) := Stationary_Pos (Motor);
            end if;
         end loop;

         --  The hardware repeats this command's own step, whatever speed the planner chose for the homing move. It is
         --  the step that Planned_Loop_Step gave Check_Loop_Move_Callback before the block started.
         if Step <= 0.0 * mm then
            raise Constraint_Error with "A loop command unexpectedly does not move.";
         end if;
         Setup_Loop_Move_Callback (Active_Planner.Flush_Resetting_Data (Block), Step);
         Enqueue_Command
           (Pos             => Pos,
            Motor_Pos       => Motor_Pos,
            Index           => Next_Index,
            Safe_Stop_After => Safe_Stop_After,
            Vel_Ratio       => Vel_Ratio);
         Commands.Current_Command_Index := Next_Index;
         Commands.Last_Queued_Position := Pos;
         Commands.Motors_Pinned_Away := Pinned_Away;
      end Queue_Loop_Command;

      function Planned_Loop_Step return Length is
         --  A homing block is a single segment that runs from a stop to a stop at the full interpolation period,
         --  unshaped, unscaled and without pausing, so its commands are the planned positions at the times that the
         --  loop below steps Current_Time through. The loop command is the first at or after Loop_Move_Minimum_Time.
         --  The planner keeps each command's motor deltas within Maximum_Deltas_Per_Command, so Queue_Command queues
         --  the command before it at its planned position rather than subdividing it.
         Segment_End  : constant Time := Active_Planner.Segment_Time (Block, 2);
         Loop_Start   : constant Time := Active_Planner.Loop_Move_Minimum_Time (Block);
         Sample       : Time := 0.0 * s;
         Previous     : Time := 0.0 * s;
         Has_Previous : Boolean := False;
      begin
         loop
            if Sample > Segment_End then
               Sample := Segment_End;
            end if;

            exit when Sample >= Loop_Start;

            if Sample = Segment_End then
               raise Constraint_Error with "Homing block ended before its loop command was emitted.";
            end if;

            Previous := Sample;
            Has_Previous := True;
            Sample := Sample + Interpolation_Time;
         end loop;

         return
           abs (Active_Planner.Segment_Pos_At_Time (Block, 2, Sample)
                - (if Has_Previous
                   then Active_Planner.Segment_Pos_At_Time (Block, 2, Previous)
                   else Active_Planner.Block_Start_Pos (Block)));
      end Planned_Loop_Step;
   begin
      Reset_Requested := False;
      Commands.Last_Queued_Position := Active_Planner.Block_Start_Pos (Block);

      if Active_Planner.Is_Homing_Move (Block) then
         if not Allow_Homing then
            raise Constraint_Error with "Homing moves are not allowed in pause plans.";
         end if;

         if N_Corners /= 2 then
            raise Constraint_Error with "Homing move must have exactly 2 corners.";
         end if;

         --  Check the loop move while the machine is still at the safe stop before the block, so that a rejection
         --  leaves nothing of the block queued. A homing block never blends, so preparing its segment early chooses
         --  the same stopping tail as the loop below does.
         Active_Planner.Prepare_Segment (Block, 2);
         Check_Loop_Move_Callback (Active_Planner.Flush_Resetting_Data (Block), Planned_Loop_Step);
      end if;

      if Use_Input_Shapers then
         Shapers :=
           Input_Shapers.Shapers.Create
             (Active_Planner.Block_Kinematic_Parameters (Block).Axial_Shapers,
              Interpolation_Time,
              Active_Planner.Block_Start_Pos (Block));

         for A in Axis_Name loop
            if Active_Planner.Block_Kinematic_Parameters (Block).Axial_Shapers (A).Kind
              = Input_Shapers.Pressure_Advance
            then
               Catch_Up_Axes (A) := True;
            end if;
         end loop;
      else
         Shapers :=
           Input_Shapers.Shapers.Create
             ([others => (Kind => Input_Shapers.No_Shaper)],
              Interpolation_Time,
              Active_Planner.Block_Start_Pos (Block));
      end if;

      Start_Block_Callback (Active_Planner.Flush_Resetting_Data (Block), Commands.Current_Command_Index);

      loop
         Active_Planner.Corner_Extra_Data
           (Block, Active_Planner.Corners_Index'First, Process_Corner_Extra_Data'Access);
         Publish_Block_Corner_ID (Active_Planner.Corners_Index'First);

         for I in 2 .. N_Corners loop
            Active_Planner.Prepare_Segment (Block, I);
            declare
               --  Prepare_Segment fixes the segment's trajectory and whether the block continues into a successor.
               Finishing_Corner : constant Active_Planner.Finishing_Corners_Index := I;
               Segment_Time     : constant Time := Active_Planner.Segment_Time (Block, Finishing_Corner);
               Ends_At_Stop     : constant Boolean :=
                 Finishing_Corner = N_Corners and then not Active_Planner.Has_Next_Block (Block);
            begin
               loop
                  --  Current_Time is the time of the next command, measured from this segment's start. Each pass past
                  --  this check queues the commands for Current_Time, so a segment which that time has already passed
                  --  is left before the clock or the speed scale moves.
                  if Current_Time > Segment_Time then
                     exit when not Ends_At_Stop;
                     --  Enqueue the exact stopped endpoint. Shortening this interpolation period is fine because the
                     --  final part of a stopped block has very low velocity.
                     Current_Time := Segment_Time;
                  end if;

                  case Pausing_State is
                     when Running_Kind  =>
                        if not Active_Planner.Is_Homing_Move (Block) then
                           --  A reset slews to a standstill exactly like a pause, then returns from the stop.
                           --
                           --  A block with pinned motors runs to its end before pausing. The pause plan tells the
                           --  hardware that every motor is at the transformed pause position while pinned motors are
                           --  still at Stationary_Pos, so resuming into the block would pin them back in one command.
                           --  At the block's end Finish_Block_Callback has given the hardware every motor's position.
                           --  A reset or a halt never returns to the block, so it may still stop it early.
                           if Reset_Pending
                             or else (Pause_Requested and then (Halt_Requested or else not Has_Pinned_Motor))
                           then
                              Pausing_State := Stopping_Kind;
                           end if;
                        end if;

                     when Stopping_Kind =>
                        null;

                     when Resuming_Kind =>
                        --  The speed scale turns back down to a stop, smoothly, see Live_Scale_Slews.Advance.
                        if Reset_Pending or else Pause_Requested then
                           Pausing_State := Stopping_Kind;
                        end if;
                  end case;

                  Live_Scale_Slews.Advance
                    (Cursor => Speed,
                     Target =>
                       (if Pausing_State = Stopping_Kind
                        then 0.0
                        elsif Live_Scales
                        then Live_Feedrate_Scale_Value
                        else 1.0),
                     Step   => Interpolation_Time);
                  if Live_Scales then
                     Live_Scale_Slews.Advance
                       (Cursor => Flow, Target => Live_Flow_Scale_Value, Step => Interpolation_Time);
                  end if;

                  if Pausing_State = Resuming_Kind
                    and then Live_Scale_Slews.Is_At_Rest (Speed)
                    and then Live_Scale_Slews.Value (Speed) /= 0.0
                  then
                     Pausing_State := Running_Kind;
                  end if;

                  declare
                     Speed_Scale                : constant Dimensionless := Live_Scale_Slews.Value (Speed);
                     Current_Interpolation_Time : constant Time :=
                       (if Speed_Scale = 1.0 then Interpolation_Time else Speed_Scale * Interpolation_Time);
                     Pause_Stopped              : constant Boolean :=
                       Pausing_State = Stopping_Kind
                       and then Live_Scale_Slews.Is_At_Rest (Speed)
                       and then Speed_Scale = 0.0;
                     --  The speed scale may come to rest at the live feedrate scale for one command after a stop is
                     --  wanted, when the stop came during a change of the scale's rate.
                     Unshaped_Pos               : constant Position :=
                       Executed_Position (Active_Planner.Segment_Pos_At_Time (Block, Finishing_Corner, Current_Time));
                     Shaped_Pos                 : Position := Unshaped_Pos;
                     Vel_Ratio                  : constant Dimensionless :=
                       Active_Planner.Segment_Vel_Ratio_At_Time (Block, Finishing_Corner, Current_Time);
                     At_Stop                    : constant Boolean :=
                       Pause_Stopped or else (Ends_At_Stop and then Current_Time >= Segment_Time);
                  begin
                     if Use_Input_Shapers then
                        Shaped_Pos := Input_Shapers.Shapers.Do_Step (Shapers, Unshaped_Pos);
                     end if;

                     if Use_Input_Shapers and then At_Stop then
                        declare
                           Extra_Loops_Required : constant Input_Shapers.Cycle_Count :=
                             Input_Shapers.Cycle_Count'Max
                               (0, Input_Shapers.Shapers.Extra_End_Steps_Required (Shapers));
                        begin
                           for J in 0 .. Extra_Loops_Required loop
                              if J > 0 then
                                 Shaped_Pos := Input_Shapers.Shapers.Do_Step (Shapers, Unshaped_Pos);
                              end if;

                              if J = Extra_Loops_Required then
                                 --  Filters can leave a rounding residual. Finish at the exact input position for the
                                 --  pause/return resume check. Complete pressure-advance catch-up before marking the
                                 --  command safe to stop after.
                                 Shaped_Pos := Unshaped_Pos;
                              end if;

                              Queue_Block_Command
                                (Pos             => Shaped_Pos,
                                 Safe_Stop_After => J = Extra_Loops_Required,
                                 Vel_Ratio       => Vel_Ratio,
                                 Catch_Up_Axes   => Catch_Up_Axes);
                           end loop;
                        end;
                     else
                        if Active_Planner.Is_Homing_Move (Block)
                          and then not Has_Loop_Move
                          and then Current_Time >= Active_Planner.Loop_Move_Minimum_Time (Block)
                        then
                           Has_Loop_Move := True;
                           Queue_Loop_Command (Pos => Shaped_Pos, Safe_Stop_After => At_Stop, Vel_Ratio => Vel_Ratio);
                        else
                           Queue_Block_Command
                             (Pos             => Shaped_Pos,
                              Safe_Stop_After => At_Stop,
                              Vel_Ratio       => Vel_Ratio,
                              Catch_Up_Axes   => Catch_Up_Axes);
                        end if;
                     end if;

                     if Pause_Stopped then
                        Reset_Requested := Reset_Pending;
                        if not Reset_Requested then
                           Handle_Pause (Commands.Last_Queued_Position, Reset_Requested);
                        end if;
                        if Reset_Requested then
                           return;
                        end if;

                        Pausing_State := Resuming_Kind;
                     end if;

                     --  The stopped endpoint ends the block. Elsewhere a command at the segment's end time advances
                     --  the clock like any other, so the next segment does not repeat it at its own start.
                     exit when Ends_At_Stop and then Current_Time = Segment_Time;

                     if not Pause_Stopped then
                        Current_Time := Current_Time + Current_Interpolation_Time;
                     end if;

                     exit when not Ends_At_Stop and then Current_Time >= Segment_Time;
                  end;
               end loop;

               Active_Planner.Corner_Extra_Data (Block, I, Process_Corner_Extra_Data'Access);
               Publish_Block_Corner_ID (I);

               Current_Time := Current_Time - Segment_Time;
            end;
         end loop;

         exit when not Active_Planner.Has_Next_Block (Block);
         Active_Planner.Advance_Block (Block);
         N_Corners := Active_Planner.Corner_Count (Block);
      end loop;

      if Active_Planner.Is_Homing_Move (Block) and then not Has_Loop_Move then
         raise Constraint_Error with "Homing block ended before its loop command was emitted.";
      end if;

      if Has_Loop_Move then
         Wait_Until_Idle (Commands.Current_Command_Index);
      end if;

      Finish_Block_Callback
        (Resetting_Data       => Active_Planner.Flush_Resetting_Data (Block),
         Next_Block_Pos       => Active_Planner.Next_Block_Pos (Block),
         Next_Block_Motor_Pos => Transform_To_Motor_Position (Active_Planner.Next_Block_Pos (Block), Transform),
         Last_Command_Index   => Commands.Current_Command_Index);

      --  The next block starts from Next_Block_Pos, which is not the last queued command after a position reset or a
      --  homing move. A pause before that block pauses there. Finish_Block_Callback has given the hardware every
      --  motor's position there, including any that the block held at its start, without moving the machine, which
      --  Coordinate_Shift keeps apart from the motion.
      declare
         Next_Pos    : constant Position := Active_Planner.Next_Block_Pos (Block);
         Stopped_Pos : constant Position :=
           (if Commands.Current_Command_Index = Entry_Index then Entry_Position else Commands.Last_Queued_Position);
      begin
         for A in Axis_Name loop
            Commands.Coordinate_Shift (A) := @ + (Next_Pos (A) - Stopped_Pos (A));
         end loop;
         Commands.Last_Queued_Position := Next_Pos;
         Commands.Motors_Pinned_Away := False;
      end;
   end Execute_Block;

end Prunt.Step_Generator.Block_Executor;
