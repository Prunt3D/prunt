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
with System.Multiprocessors;
with Prunt.Motion_Planner.Planner;
with Prunt.Step_Generator;

package body Prunt.Step_Generator_Restart_Test is

   pragma Extensions_Allowed (On);

   function Not_Cancelling return Boolean
   is (False);

   function Block_Allows_Blended_Entry (Data : Boolean) return Boolean is
      pragma Unreferenced (Data);
   begin
      return True;
   end Block_Allows_Blended_Entry;

   procedure Test_Command_Indices_After_Restart (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         protected Hardware is
            procedure Check_Idle (Index : Command_Index);
            procedure Complete_Block (Index : Command_Index);
            procedure Execute (Index : Command_Index);
            procedure Reset;
            procedure Request_Shutdown;
            procedure Fail_Next_Idle;
            function Accessed_After_Shutdown return Boolean;
            function Last_Command return Command_Index;
            entry Wait_For_Shutdown;
            entry Wait_For_Idle_Failure;
            entry Wait_For_Block (Index : out Command_Index; Invalid_Wait : out Boolean);
         private
            Shut_Down                  : Boolean := False;
            Unexpected_Access          : Boolean := False;
            Fail_Idle                  : Boolean := False;
            Idle_Failed                : Boolean := False;
            Last_Executed              : Command_Index := 0;
            Last_Block                 : Command_Index := 0;
            Block_Complete             : Boolean := False;
            Waited_For_Missing_Command : Boolean := False;
         end Hardware;

         protected body Hardware is
            procedure Check_Idle (Index : Command_Index) is
            begin
               Unexpected_Access := @ or else Shut_Down;
               --  Record the impossible wait instead of hanging the test like real hardware would.
               Waited_For_Missing_Command := @ or else Index > Last_Executed;
               if Fail_Idle then
                  Idle_Failed := True;
                  raise Hardware_Communication_Error;
               end if;
            end Check_Idle;

            procedure Complete_Block (Index : Command_Index) is
            begin
               Unexpected_Access := @ or else Shut_Down;
               Last_Block := Index;
               Block_Complete := True;
            end Complete_Block;

            procedure Execute (Index : Command_Index) is
            begin
               Unexpected_Access := @ or else Shut_Down;
               Last_Executed := Index;
            end Execute;

            procedure Reset is
            begin
               Last_Executed := 0;
               Shut_Down := False;
               Unexpected_Access := False;
               Fail_Idle := False;
               Idle_Failed := False;
            end Reset;

            procedure Request_Shutdown is
            begin
               Shut_Down := True;
            end Request_Shutdown;

            procedure Fail_Next_Idle is
            begin
               Fail_Idle := True;
            end Fail_Next_Idle;

            entry Wait_For_Idle_Failure when Idle_Failed is
            begin
               null;
            end Wait_For_Idle_Failure;

            function Accessed_After_Shutdown return Boolean
            is (Unexpected_Access);

            function Last_Command return Command_Index
            is (Last_Executed);

            entry Wait_For_Shutdown when Shut_Down is
            begin
               null;
            end Wait_For_Shutdown;

            entry Wait_For_Block (Index : out Command_Index; Invalid_Wait : out Boolean) when Block_Complete is
            begin
               Index := Last_Block;
               Invalid_Wait := Waited_For_Missing_Command;
               Block_Complete := False;
               Waited_For_Missing_Command := False;
            end Wait_For_Block;
         end Hardware;

         procedure Wait_Until_Idle (Index : Command_Index);

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Pos, Motor_Pos, Safe_Stop_After, Vel_Ratio);
         begin
            Hardware.Execute (Index);
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Motor_Pos);
         begin
            --  Homing and other blocking commands wait here, before any following block can execute.
            Wait_Until_Idle (Index);
            if Data then
               Hardware.Request_Shutdown;
               raise Controller_Shutdown_Requested;
            end if;
            Hardware.Complete_Block (Index);
         end Finish_Block;

         protected Pause_Gate is
            procedure Arm;
            procedure Enter_Block;
            entry Wait_For_Block;
            procedure Release;
            entry Wait_For_Release;
         private
            Entered  : Boolean := False;
            Released : Boolean := False;
         end Pause_Gate;

         protected body Pause_Gate is
            procedure Arm is
            begin
               Entered := False;
               Released := False;
            end Arm;

            procedure Enter_Block is
            begin
               Entered := True;
            end Enter_Block;
            entry Wait_For_Block when Entered is
            begin
               null;
            end Wait_For_Block;
            procedure Release is
            begin
               Released := True;
            end Release;
            entry Wait_For_Release when Released is
            begin
               null;
            end Wait_For_Release;
         end Pause_Gate;

         procedure Start_Pause_Block (Data : Boolean; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            if not Data then
               Pause_Gate.Enter_Block;
               Pause_Gate.Wait_For_Release;
            end if;
         end Start_Pause_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            Pause_Planner.Enqueue_Flush (False);
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Pause;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is
            pragma Unreferenced (Data, Pos, Motor_Pos);
         begin
            Wait_Until_Idle (Index);
         end Finish_Pause_Block;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Wait_Until_Idle (Index : Command_Index) is
         begin
            Hardware.Check_Idle (Index);
         end Wait_Until_Idle;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Pause_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Pause,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params          : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
            others                   => <>);
         Motor_Map       : constant Motor_Position_Map :=
           [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];
         Previous_Index  : Command_Index;
         Current_Index   : Command_Index;
         Idle_Confirmed  : Boolean;
         Halt_Index      : Command_Index;
         Primary_Running : Boolean := False;
         Pause_Running   : Boolean := False;
         Runners_Stopped : Boolean := False;

         procedure Move is
         begin
            Planner.Enqueue_Move ([X_Axis => 1.0 * mm, others => 0.0 * mm], 10.0 * mm / s, Ignore_Bounds => True);
            Planner.Enqueue_Flush (False);
         end Move;

         procedure Setup (Reset_Command_Index : Boolean := False) is
         begin
            Planner.Runner.Setup (Params, Motor_Map);
            Primary_Running := True;
            Pause_Planner.Runner.Setup (Params, Motor_Map);
            Pause_Running := True;
            Stepgen.Runner.Setup (False, [others => 0.0 * mm], Reset_Command_Index);
         end Setup;

         procedure Reset_Planners (Include_Pause : Boolean := True) is
         begin
            if Primary_Running then
               Planner.Reset;
               Primary_Running := False;
            end if;
            if Include_Pause and Pause_Running then
               Pause_Planner.Reset;
               Pause_Running := False;
            end if;
         end Reset_Planners;

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            Pause_Gate.Release;
            --  Release preprocessing before stopping the step generator, and do not reset planners already
            --  awaiting Setup after a halt. This also permits cleanup after a failed assertion.
            Reset_Planners;
            Stepgen.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;

         procedure Wait_For_Block (Index : out Command_Index) is
            Invalid_Wait : Boolean;
         begin
            select
               Hardware.Wait_For_Block (Index, Invalid_Wait);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for step generator block completion");
               return;
            end select;
            T.Assert (not Invalid_Wait, "Block waited for a command from before the hardware restart");
         end Wait_For_Block;

      begin
         Setup (Reset_Command_Index => True);
         Move;
         Wait_For_Block (Previous_Index);
         T.Assert (Previous_Index > 0, "Initial motion must execute commands");

         --  Cancellation resets the planners without resetting the hardware command stream.
         Stepgen.Reset;
         Reset_Planners;
         Setup;
         Planner.Enqueue_Flush (False);
         Wait_For_Block (Current_Index);
         T.Assert (Current_Index = Previous_Index, "Cancellation must preserve the command index");
         Move;
         Wait_For_Block (Current_Index);
         T.Assert (Current_Index > Previous_Index, "Commands after cancellation must keep increasing");

         for Restart in 1 .. 2 loop
            --  Match the controller's web-restart sequence, including the hardware losing its command history.
            Reset_Planners (Include_Pause => False);
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
            Reset_Planners;
            T.Assert (Idle_Confirmed, "normal halt must confirm physical idle");
            T.Assert (Halt_Index = Hardware.Last_Command, "halt must return the last emitted command index");
            Wait_Until_Idle (Halt_Index);
            Hardware.Reset;
            Setup (Reset_Command_Index => True);

            --  Startup marks the extruder homed and waits for an empty block before starting the G-code worker.
            Planner.Enqueue_Flush (False);
            Wait_For_Block (Current_Index);
            T.Assert (Current_Index = 0, "A fresh hardware run must begin at command index zero");
            Move;
            Wait_For_Block (Current_Index);
            T.Assert (Current_Index > 0, "Motion must execute after each restart");
         end loop;

         --  A shutdown block must prevent the next queued block and the normal block-completion callback from
         --  touching hardware, even before the controller gets around to halting the pipeline.
         Planner.Enqueue_Flush (True);
         Move;
         select
            Hardware.Wait_For_Shutdown;
         or
            delay 5.0;
            T.Fail ("Timed out waiting for shutdown block");
         end select;
         delay 0.05;
         Reset_Planners (Include_Pause => False);
         select
            delay 5.0;
            T.Fail ("Shutdown must allow soft halt to finish without waiting for hardware");
         then abort
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         end select;
         Reset_Planners;
         T.Assert (not Hardware.Accessed_After_Shutdown, "No hardware calls may follow a shutdown block");
         T.Assert (Idle_Confirmed, "the shutdown block already confirmed physical idle");
         T.Assert
           (not Stepgen.Runner'Terminated, "Orderly shutdown must keep the step generator available for reload");
         Hardware.Reset;
         Setup (Reset_Command_Index => True);
         Move;
         Wait_For_Block (Current_Index);
         T.Assert (Current_Index > 0, "Motion must work after reloading a shut down controller");

         Hardware.Fail_Next_Idle;
         Planner.Enqueue_Flush (False);
         select
            Hardware.Wait_For_Idle_Failure;
         or
            delay 5.0;
            T.Fail ("Timed out waiting for simulated hardware failure");
         end select;
         Reset_Planners (Include_Pause => False);
         Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         Reset_Planners;
         T.Assert (not Idle_Confirmed, "hardware failure must not masquerade as confirmed idle");
         T.Assert (Halt_Index = Current_Index, "failure must retain the last submitted command index");
         Hardware.Reset;
         Setup (Reset_Command_Index => True);
         Move;
         Wait_For_Block (Current_Index);
         T.Assert (Current_Index > 0, "communication failure must leave the worker available for reload");

         --  Keep the pause completion marker available until the step generator acknowledges the halt.
         Stepgen.Pause;
         select
            Pause_Gate.Wait_For_Block;
         or
            delay 5.0;
            T.Fail ("Timed out entering the pause block");
         end select;
         Reset_Planners (Include_Pause => False);
         Pause_Gate.Release;
         select
            delay 1.0;
            T.Fail ("Soft halt deadlocked while executing a pause plan");
         then abort
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
            T.Assert (Idle_Confirmed, "halting a pause plan must confirm physical idle");
         end select;
         Reset_Planners;
         Hardware.Reset;
         Setup (Reset_Command_Index => True);

         --  Abort inside the pause callback while Dequeue_Block still owns the primary block. Both handles must
         --  already be populated in the runner, even though Dequeue_Block has not returned yet.
         Pause_Gate.Arm;
         Stepgen.Pause;
         Planner.Enqueue_Flush (False);
         select
            Pause_Gate.Wait_For_Block;
         or
            delay 5.0;
            T.Fail ("Timed out borrowing primary and pause blocks before abort");
         end select;
         abort Stepgen.Runner;
         Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         T.Assert (not Idle_Confirmed, "a terminated worker must not be reported as physically idle");
         begin
            Stepgen.Soft_Halt;
            T.Fail ("the legacy halt API must also report a failed stop");
         exception
            when Hardware_Communication_Error =>
               null;
         end;

         Reset_Planners;
         Planner.Runner.Setup (Params, Motor_Map);
         Primary_Running := True;
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         Pause_Running := True;
         declare
            Blocks       : array (1 .. Planner.Block_Capacity) of Planner.Block_Handle;
            Pause_Blocks : array (1 .. Pause_Planner.Block_Capacity) of Pause_Planner.Block_Handle;
            Timed_Out    : Boolean;
         begin
            for I in Blocks'Range loop
               Planner.Enqueue_Flush (False);
               Pause_Planner.Enqueue_Flush (False);
            end loop;
            for I in Blocks'Range loop
               Planner.Dequeue (Blocks (I), Timed_Out);
               T.Assert (not Timed_Out, "Abort must release every borrowed primary slot");
               Pause_Planner.Dequeue (Pause_Blocks (I), Timed_Out);
               T.Assert (not Timed_Out, "Abort must release every borrowed pause slot");
            end loop;
            --  Both arrays return their slots automatically when this scope ends.
         end;

         Stop_Runners;
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Test_Command_Indices_After_Restart;

   procedure Test_Halt_With_Cleanup_Failure (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      for Shutdown in Boolean loop
         declare
            protected Hardware is
               procedure Execute (Index : Command_Index);
               procedure Finish_Block (Index : Command_Index);
               procedure Finalize_Data (Fail : out Boolean);
               function Finalizer_Failed return Boolean;
               entry Wait_For_Stop (Index : out Command_Index);
            private
               Last_Command           : Command_Index := 0;
               Stopped, Armed, Failed : Boolean := False;
            end Hardware;

            protected body Hardware is
               procedure Execute (Index : Command_Index) is
               begin
                  Last_Command := Index;
               end Execute;

               procedure Finalize_Data (Fail : out Boolean) is
               begin
                  Fail := Armed;
                  Armed := False;
                  Failed := @ or else Fail;
               end Finalize_Data;

               function Finalizer_Failed return Boolean
               is (Failed);

               procedure Finish_Block (Index : Command_Index) is
               begin
                  pragma Assert (Index = Last_Command);
                  Stopped := True;
                  Armed := True;
               end Finish_Block;

               entry Wait_For_Stop (Index : out Command_Index) when Stopped is
               begin
                  Index := Last_Command;
               end Wait_For_Stop;
            end Hardware;

            type Data is new Ada.Finalization.Controlled with record
               Inject_Failure : Boolean := False;
            end record;
            overriding
            procedure Finalize (Object : in out Data);

            type Motor_Name is (Motor);
            type Motor_Position is array (Motor_Name) of Dimensionless;
            type Motor_Map is array (Axis_Name, Motor_Name) of Curvature;
            type Motor_Limits is array (Motor_Name) of Dimensionless;
            package Planner is new
              Motion_Planner.Planner
                (Motor_Name,
                 Motor_Map,
                 Motor_Limits,
                 [others => 1.0],
                 Boolean,
                 False,
                 Data,
                 0.005 * s,
                 1.0 * s,
                 0.001 * s,
                 Max_Corners                    => 4,
                 Max_Corners_Extra_Data_Count   => 4,
                 Max_Corners_Extra_Data_Storage => 512,
                 Input_Queue_Length             => 8,
                 Allow_Blended_Entry            => Block_Allows_Blended_Entry);
            package Pause_Planner is new
              Motion_Planner.Planner
                (Motor_Name,
                 Motor_Map,
                 Motor_Limits,
                 [others => 1.0],
                 Boolean,
                 False,
                 Data,
                 0.005 * s,
                 1.0 * s,
                 0.001 * s,
                 Max_Corners                    => 4,
                 Max_Corners_Extra_Data_Count   => 4,
                 Max_Corners_Extra_Data_Storage => 512,
                 Input_Queue_Length             => 8,
                 Allow_Blended_Entry            => Block_Allows_Blended_Entry);

            function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
               pragma Unreferenced (Transform, Motor);
            begin
               return Axis = X_Axis;
            end Affects_Axis;

            procedure Enqueue_Command
              (Pos             : Position;
               Motor_Pos       : Motor_Position;
               Index           : Command_Index;
               Safe_Stop_After : Boolean;
               Vel_Ratio       : Dimensionless)
            is
               pragma Unreferenced (Pos, Motor_Pos, Safe_Stop_After, Vel_Ratio);
            begin
               Hardware.Execute (Index);
            end Enqueue_Command;

            function Extrusion_Is_Allowed return Boolean
            is (True);

            overriding
            procedure Finalize (Object : in out Data) is
               Fail : Boolean;
            begin
               if Object.Inject_Failure then
                  Object.Inject_Failure := False;
                  Hardware.Finalize_Data (Fail);
                  if Fail then
                     raise Constraint_Error with "Injected halt cleanup failure";
                  end if;
               end if;
            end Finalize;

            procedure Finish_Block
              (Resetting_Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
            is
               pragma Unreferenced (Resetting_Data, Pos, Motor_Pos);
            begin
               Hardware.Finish_Block (Index);
               if Shutdown then
                  raise Controller_Shutdown_Requested;
               else
                  raise Hardware_Communication_Error;
               end if;
            end Finish_Block;

            procedure Finish_Pause_Block
              (Resetting_Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
            is null;
            procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
            function Is_Pause_Plan_Done (Resetting_Data : Boolean) return Boolean
            is (Resetting_Data);

            function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

            function Pin_Motor (Resetting_Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
               pragma Unreferenced (Resetting_Data, Transform, Motor);
            begin
               return False;
            end Pin_Motor;

            procedure Setup_Loop_Move (Resetting_Data : Boolean; Repeated_Step : Length) is null;
            procedure Check_Loop_Move (Resetting_Data : Boolean; Repeated_Step : Length) is null;
            procedure Start_Block (Resetting_Data : Boolean; Index : Command_Index) is null;
            procedure Start_Corner (Index : Command_Index; Extra : Data) is null;

            function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position;

            procedure Wait_Until_Idle (Index : Command_Index);

            package Stepgen is new
              Step_Generator
                (Planner                      => Planner,
                 Pause_Planner                => Pause_Planner,
                 Motor_Name                   => Motor_Name,
                 Motor_Position               => Motor_Position,
                 Kinematic_Transform          => Boolean,
                 Setup_Loop_Move              => Setup_Loop_Move,
                 Check_Loop_Move              => Check_Loop_Move,
                 Pin_Motor_To_Block_Start     => Pin_Motor,
                 Block_Uses_Live_Scales       => Live_Scales,
                 Transform_To_Motor_Position  => To_Motor,
                 Transform_Motor_Affects_Axis => Affects_Axis,
                 Motor_Delta_Limits           => Motor_Limits,
                 Maximum_Deltas_Per_Command   => [others => 1.0],
                 Start_Planner_Block          => Start_Block,
                 Start_Pause_Planner_Block    => Start_Block,
                 Enqueue_Command              => Enqueue_Command,
                 Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
                 Start_Corner                 => Start_Corner,
                 Start_Pause_Corner           => Start_Corner,
                 Finish_Planner_Block         => Finish_Block,
                 Finish_Pause_Planner_Block   => Finish_Pause_Block,
                 Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
                 Handle_Pause                 => Handle_Pause,
                 Handle_Resume                => Handle_Pause,
                 Cancellation_Is_Active       => Not_Cancelling,
                 Wait_Until_Idle              => Wait_Until_Idle,
                 Interpolation_Time           => 0.001 * s,
                 Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

            Params                     : constant Motion_Planner.Kinematic_Parameters :=
              (Tangential_Velocity_Max  => 10.0 * mm / s,
               Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
               Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
               Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
               Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
               Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
               others                   => <>);
            Map                        : constant Motor_Map :=
              [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];
            Idle_Confirmed             : Boolean;
            Expected_Index, Halt_Index : Command_Index;

            procedure Stop_Runners is
            begin
               abort Stepgen.Runner;
               begin
                  select
                     delay 5.0;
                  then abort
                     Planner.Reset;
                     Pause_Planner.Reset;
                  end select;
               exception
                  when others =>
                     null;
               end;
               abort Planner.Runner, Pause_Planner.Runner;
            end Stop_Runners;

            function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
               pragma Unreferenced (Transform);
            begin
               return [Motor => Pos (X_Axis) / mm];
            end To_Motor;

            procedure Wait_Until_Idle (Index : Command_Index) is null;
         begin
            Planner.Runner.Setup (Params, Map);
            Pause_Planner.Runner.Setup (Params, Map);
            Planner.Enqueue_Move ([X_Axis => 1.0 * mm, others => 0.0 * mm], 10.0 * mm / s, Ignore_Bounds => True);
            Planner.Enqueue_Corner_Extra_Data ((Ada.Finalization.Controlled with Inject_Failure => True));
            Planner.Enqueue_Flush (False);
            Stepgen.Runner.Setup (False, [others => 0.0 * mm], Reset_Command_Index => True);
            select
               Hardware.Wait_For_Stop (Expected_Index);
            or
               delay 5.0;
               T.Fail ("The block must reach its shutdown or hardware-error callback");
            end select;
            select
               delay 5.0;
               T.Fail ("A cleanup failure must not prevent halt acknowledgement");
            then abort
               Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
            end select;
            T.Assert
              (Expected_Index > 0 and then Halt_Index = Expected_Index,
               "Halt preserves the final command index even when cleanup fails");
            T.Assert
              (Idle_Confirmed = Shutdown,
               "Cleanup cannot erase confirmed idle or disguise a hardware communication error");
            T.Assert (Hardware.Finalizer_Failed, "The borrowed block's finalizer must have failed during cleanup");
            Stop_Runners;
         exception
            when others =>
               Stop_Runners;
               raise;
         end;
      end loop;
   end Test_Halt_With_Cleanup_Failure;

   procedure Test_Pause_Position_Between_Blocks (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         protected Recorder is
            procedure Record_Pause (Pos : Position);
            entry Wait_For_Pause (Pos : out Position);
            procedure Record_Command (Pos : Position);
            procedure Clear_Commands;
            function Lowest_Command_X return Length;
            function Command_Count return Natural;
            procedure Record_Block;
            entry Wait_For_Block;
         private
            Has_Pause      : Boolean := False;
            Pause_Pos      : Position := [others => 0.0 * mm];
            Commands       : Natural := 0;
            Lowest_X       : Length := Length'Last;
            Block_Finished : Boolean := False;
         end Recorder;

         protected body Recorder is
            procedure Record_Pause (Pos : Position) is
            begin
               Pause_Pos := Pos;
               Has_Pause := True;
            end Record_Pause;

            entry Wait_For_Pause (Pos : out Position) when Has_Pause is
            begin
               Pos := Pause_Pos;
               Has_Pause := False;
            end Wait_For_Pause;

            procedure Record_Command (Pos : Position) is
            begin
               Commands := @ + 1;
               Lowest_X := Length'Min (Lowest_X, Pos (X_Axis));
            end Record_Command;

            procedure Clear_Commands is
            begin
               Commands := 0;
               Lowest_X := Length'Last;
            end Clear_Commands;

            function Lowest_Command_X return Length
            is (Lowest_X);

            function Command_Count return Natural
            is (Commands);

            procedure Record_Block is
            begin
               Block_Finished := True;
            end Record_Block;

            entry Wait_For_Block when Block_Finished is
            begin
               Block_Finished := False;
            end Wait_For_Block;
         end Recorder;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Index, Safe_Stop_After, Vel_Ratio);
         begin
            Recorder.Record_Command (Pos);
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Recorder.Record_Block;
         end Finish_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Recorder.Record_Pause (Pos);
            --  Like the controller, start the pause plan by resetting the pause planner to the pause position.
            Pause_Planner.Enqueue_Flush_And_Reset_Position (True, Pos, Ignore_Bounds => True);
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Resume;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Resume,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map := [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];

         function At_X (X : Length) return Position
         is ([X_Axis => X, others => 0.0 * mm]);

         procedure Setup (Start : Position) is
         begin
            Planner.Runner.Setup (Params, Motor_Map, Start);
            Pause_Planner.Runner.Setup (Params, Motor_Map, Start);
            Stepgen.Runner.Setup (False, Start, Reset_Command_Index => True);
         end Setup;

         procedure Reset_Runners is
         begin
            --  Match Cancel_Gcode: stop the step generator before the planners it borrows blocks from.
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
         end Reset_Runners;

         procedure Wait_For_Block is
         begin
            select
               Recorder.Wait_For_Block;
            or
               delay 5.0;
               T.Fail ("Timed out waiting for a primary block to finish");
            end select;
         end Wait_For_Block;

         procedure Check_Pause_Position (Expected : Position; Message : String) is
            Pos : Position := [others => Length'Last];
         begin
            Stepgen.Pause;
            select
               Recorder.Wait_For_Pause (Pos);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the pause plan: " & Message);
               return;
            end select;
            T.Assert (Pos = Expected, Message & ", but paused at X =" & Pos (X_Axis)'Image);

            --  Paused is already set once the pause plan has been requested.
            T.Assert (Stepgen.Is_Paused, "The step generator must report the pause while running its plan");
            Stepgen.Resume;
            for Attempt in 1 .. 500 loop
               exit when not Stepgen.Is_Paused;
               delay 0.01;
            end loop;
            T.Assert (not Stepgen.Is_Paused, "Timed out waiting for the resume plan: " & Message);
         end Check_Pause_Position;
      begin
         Setup (At_X (5.0 * mm));
         Check_Pause_Position (At_X (5.0 * mm), "A pause before the first block must pause at the start position");

         Planner.Enqueue_Move (At_X (6.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Block;
         T.Assert (Recorder.Command_Count > 0, "The move must queue commands");
         T.Assert
           (Recorder.Lowest_Command_X >= 5.0 * mm,
            "The first block must start at the start position, but X reached" & Recorder.Lowest_Command_X'Image);
         Check_Pause_Position (At_X (6.0 * mm), "A pause after a move must pause at the move's end");

         --  The next block starts from the reset position, and Finish_Block has told the hardware it is there.
         Planner.Enqueue_Flush_And_Reset_Position (False, At_X (20.0 * mm), Ignore_Bounds => True);
         Wait_For_Block;
         Check_Pause_Position (At_X (20.0 * mm), "A pause after a position reset must pause at the reset position");

         --  Cancellation restarts the pipeline wherever the machine stopped.
         Reset_Runners;
         Recorder.Clear_Commands;
         Setup (At_X (7.0 * mm));
         Check_Pause_Position (At_X (7.0 * mm), "A pause after a restart must pause at the new start position");

         Planner.Enqueue_Move (At_X (8.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Block;
         T.Assert
           (Recorder.Lowest_Command_X >= 7.0 * mm,
            "The first block after a restart must start at the new start position, but X reached"
            & Recorder.Lowest_Command_X'Image);

         Reset_Runners;
         abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
      exception
         when others =>
            --  The runners may be waiting anywhere, so do not wait for them to reset.
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Test_Pause_Position_Between_Blocks;

   type Resume_Plan_Kind is (Move_Back, Reset_At_Park, Reset_Then_Move_Back, Reset_There_And_Back);
   --  How the resume plan in Check_Resume_Plan returns from the park, which is 10 mm below the pause position in X.

   procedure Check_Resume_Plan (T : in out Trendy_Test.Operation'Class; Plan : Resume_Plan_Kind) is
      Pause_X  : constant Length := 40.0 * mm;
      Park_X   : constant Length := 30.0 * mm;
      Accepted : constant Boolean := Plan in Move_Back | Reset_There_And_Back;
   begin
      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         --  Models the hardware's X motor. A command moves it to the command's position, and a block end gives the
         --  hardware a new position without moving it, which Reset_Offset keeps track of.
         protected Hardware is
            procedure Record_Pause;
            entry Wait_For_Pause;
            procedure Execute (Motor_Pos : Dimensionless);
            procedure Reset (Motor_Pos : Dimensionless);
            procedure Record_Primary_Block;
            function Primary_Block_Finished return Boolean;
            function Machine_Position return Dimensionless;
         private
            Paused         : Boolean := False;
            Told_Position  : Dimensionless := Pause_X / mm;
            Reset_Offset   : Dimensionless := 0.0;
            Block_Finished : Boolean := False;
         end Hardware;

         protected body Hardware is
            procedure Record_Pause is
            begin
               Paused := True;
            end Record_Pause;

            entry Wait_For_Pause when Paused is
            begin
               Paused := False;
            end Wait_For_Pause;

            procedure Execute (Motor_Pos : Dimensionless) is
            begin
               Told_Position := Motor_Pos;
            end Execute;

            procedure Reset (Motor_Pos : Dimensionless) is
            begin
               Reset_Offset := @ + (Motor_Pos - Told_Position);
               Told_Position := Motor_Pos;
            end Reset;

            procedure Record_Primary_Block is
            begin
               Block_Finished := True;
            end Record_Primary_Block;

            function Primary_Block_Finished return Boolean
            is (Block_Finished);

            function Machine_Position return Dimensionless
            is (Told_Position - Reset_Offset);
         end Hardware;

         function At_X (X : Length) return Position
         is ([X_Axis => X, others => 0.0 * mm]);

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Pos, Index, Safe_Stop_After, Vel_Ratio);
         begin
            Hardware.Execute (Motor_Pos (X_Motor));
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Index);
         begin
            Hardware.Reset (Motor_Pos (X_Motor));
            Hardware.Record_Primary_Block;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is
            pragma Unreferenced (Data, Pos, Index);
         begin
            Hardware.Reset (Motor_Pos (X_Motor));
         end Finish_Pause_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Hardware.Record_Pause;
            Pause_Planner.Enqueue_Flush_And_Reset_Position (False, Pos, Ignore_Bounds => True);
            Pause_Planner.Enqueue_Move (At_X (Park_X), 10.0 * mm / s, Ignore_Bounds => True);
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            case Plan is
               when Move_Back            =>
                  Pause_Planner.Enqueue_Move (Pos, 10.0 * mm / s, Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Flush (True);

               when Reset_At_Park        =>
                  --  The coordinates are back at the pause position, but the machine is still at the park.
                  Pause_Planner.Enqueue_Flush_And_Reset_Position (True, Pos, Ignore_Bounds => True);

               when Reset_Then_Move_Back =>
                  --  The plan ends at the pause position's coordinates without a reset, but moving 20 mm from the park
                  --  takes the machine 10 mm past the pause position.
                  Pause_Planner.Enqueue_Flush_And_Reset_Position
                    (False, At_X (Park_X - 10.0 * mm), Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Move (Pos, 10.0 * mm / s, Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Flush (True);

               when Reset_There_And_Back =>
                  --  The 10 mm move between the resets takes the machine back, and the second reset, at the end of
                  --  that move's block, undoes the first.
                  Pause_Planner.Enqueue_Flush_And_Reset_Position
                    (False, At_X (Park_X - 20.0 * mm), Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Move (At_X (Park_X - 10.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Flush_And_Reset_Position (True, Pos, Ignore_Bounds => True);
            end case;
         end Handle_Resume;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean
         is (False);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Resume,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map := [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];

         Pause_Timed_Out    : Boolean := False;
         Runner_Terminated  : Boolean;
         Primary_Block_Done : Boolean;
      begin
         Planner.Runner.Setup (Params, Motor_Map, At_X (Pause_X));
         Pause_Planner.Runner.Setup (Params, Motor_Map, At_X (Pause_X));
         Stepgen.Runner.Setup (False, At_X (Pause_X), Reset_Command_Index => True);

         --  Pause before the first block, so the pause position is the start position.
         Stepgen.Pause;
         select
            Hardware.Wait_For_Pause;
         or
            delay 5.0;
            Pause_Timed_Out := True;
         end select;
         Stepgen.Resume;
         Planner.Enqueue_Move (At_X (Pause_X + 5.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);

         for Attempt in 1 .. 2_000 loop
            exit when Stepgen.Runner'Terminated or else Hardware.Primary_Block_Finished;
            delay 0.01;
         end loop;
         --  Give a worker that has resumed the time to terminate anyway, or one that has stopped the time to run on.
         delay 0.2;
         Runner_Terminated := Stepgen.Runner'Terminated;
         Primary_Block_Done := Hardware.Primary_Block_Finished;

         --  A runner waiting for input waits inside a protected action, where it can not be aborted, so reset them
         --  first, the step generator before the planners it borrows blocks from. Reset does not wait for a step
         --  generator that has terminated.
         Stepgen.Reset;
         Planner.Reset;
         Pause_Planner.Reset;
         abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;

         T.Assert (not Pause_Timed_Out, Plan'Image & ": timed out waiting for the pause plan");
         if Accepted then
            T.Assert
              (not Runner_Terminated and then Primary_Block_Done,
               Plan'Image & ": the step generator must resume primary motion after a plan that moves back");
            T.Assert
              (Hardware.Machine_Position = (Pause_X + 5.0 * mm) / mm,
               Plan'Image & ": the primary move must end at its target, but the machine is at"
               & Hardware.Machine_Position'Image);
         else
            T.Assert
              (Runner_Terminated and then not Primary_Block_Done,
               Plan'Image & ": the step generator must stop rather than resume with the machine away from the pause");
            T.Assert
              (Hardware.Machine_Position /= Pause_X / mm,
               Plan'Image & ": the plan must leave the machine away from the pause position");
         end if;
      exception
         when others =>
            --  The runners may be waiting anywhere, so do not wait for them to reset.
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Check_Resume_Plan;

   procedure Test_Resume_Plan_Must_Move_Back (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      for Plan in Resume_Plan_Kind loop
         Check_Resume_Plan (T, Plan);
      end loop;
   end Test_Resume_Plan_Must_Move_Back;

   procedure Test_Reset_Reports_Stop (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         Hold_Command : constant Positive := 200;
         --  Commands after Arm_Hold at which Enqueue_Command stalls, so the test can act while a move is under way.

         protected Recorder is
            procedure Record_Command
              (Pos : Position; Index : Command_Index; Safe_Stop_After : Boolean; Hold : out Boolean);
            procedure Arm_Hold;
            entry Wait_For_Hold (Pos : out Position);
            procedure Record_Block (Fail : out Boolean);
            entry Wait_For_Block;
            procedure Arm_Block_Failure;
            entry Wait_For_Block_Failure;
            procedure Record_Pause (Pos : Position);
            entry Wait_For_Pause (Pos : out Position);
            procedure Record_Idle_Wait (Index : Command_Index);
            function Last_Index return Command_Index;
            function Last_Pos return Position;
            function Last_Safe_Stop return Boolean;
            function Idle_Wait_Index return Command_Index;
         private
            Index_Value     : Command_Index := 0;
            Pos_Value       : Position := [others => 0.0 * mm];
            Safe_Stop_Value : Boolean := True;
            Hold_Armed      : Boolean := False;
            Hold_Countdown  : Natural := 0;
            Held            : Boolean := False;
            Hold_Pos        : Position := [others => 0.0 * mm];
            Block_Finished  : Boolean := False;
            Failure_Armed   : Boolean := False;
            Block_Failed    : Boolean := False;
            Has_Pause       : Boolean := False;
            Pause_Pos       : Position := [others => 0.0 * mm];
            Idle_Index      : Command_Index := 0;
         end Recorder;

         protected body Recorder is
            procedure Record_Command
              (Pos : Position; Index : Command_Index; Safe_Stop_After : Boolean; Hold : out Boolean) is
            begin
               Index_Value := Index;
               Pos_Value := Pos;
               Safe_Stop_Value := Safe_Stop_After;
               Hold := False;
               if Hold_Armed then
                  Hold_Countdown := @ - 1;
                  if Hold_Countdown = 0 then
                     Hold_Armed := False;
                     Held := True;
                     Hold_Pos := Pos;
                     Hold := True;
                  end if;
               end if;
            end Record_Command;

            procedure Arm_Hold is
            begin
               Hold_Armed := True;
               Hold_Countdown := Hold_Command;
            end Arm_Hold;

            entry Wait_For_Hold (Pos : out Position) when Held is
            begin
               Pos := Hold_Pos;
               Held := False;
            end Wait_For_Hold;

            procedure Record_Block (Fail : out Boolean) is
            begin
               Fail := Failure_Armed;
               Failure_Armed := False;
               Block_Failed := @ or else Fail;
               Block_Finished := not Fail;
            end Record_Block;

            entry Wait_For_Block when Block_Finished is
            begin
               Block_Finished := False;
            end Wait_For_Block;

            procedure Arm_Block_Failure is
            begin
               Failure_Armed := True;
            end Arm_Block_Failure;

            entry Wait_For_Block_Failure when Block_Failed is
            begin
               Block_Failed := False;
            end Wait_For_Block_Failure;

            procedure Record_Pause (Pos : Position) is
            begin
               Pause_Pos := Pos;
               Has_Pause := True;
            end Record_Pause;

            entry Wait_For_Pause (Pos : out Position) when Has_Pause is
            begin
               Pos := Pause_Pos;
               Has_Pause := False;
            end Wait_For_Pause;

            procedure Record_Idle_Wait (Index : Command_Index) is
            begin
               Idle_Index := Index;
            end Record_Idle_Wait;

            function Last_Index return Command_Index
            is (Index_Value);

            function Last_Pos return Position
            is (Pos_Value);

            function Last_Safe_Stop return Boolean
            is (Safe_Stop_Value);

            function Idle_Wait_Index return Command_Index
            is (Idle_Index);
         end Recorder;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Vel_Ratio);
            Hold : Boolean;
         begin
            Recorder.Record_Command (Pos, Index, Safe_Stop_After, Hold);
            if Hold then
               --  Like a full hardware queue. The test makes its request while this command is stuck.
               delay 0.5;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
            Fail : Boolean;
         begin
            Recorder.Record_Block (Fail);
            if Fail then
               raise Hardware_Communication_Error with "Injected block failure";
            end if;
         end Finish_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Recorder.Record_Pause (Pos);
            Pause_Planner.Enqueue_Flush_And_Reset_Position (True, Pos, Ignore_Bounds => True);
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Resume;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         procedure Wait_Until_Idle (Index : Command_Index) is
         begin
            Recorder.Record_Idle_Wait (Index);
         end Wait_Until_Idle;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Resume,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map := [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];

         Stop_Known     : Boolean;
         Stop_Index     : Command_Index;
         Stop_Pos       : Position;
         Hold_Pos       : Position;
         Pause_Pos      : Position;
         Idle_Confirmed : Boolean;
         Halt_Index     : Command_Index;

         function At_X (X : Length) return Position
         is ([X_Axis => X, others => 0.0 * mm]);

         procedure Setup (Start : Position; Reset_Command_Index : Boolean := False) is
         begin
            Planner.Runner.Setup (Params, Motor_Map, Start);
            Pause_Planner.Runner.Setup (Params, Motor_Map, Start);
            Stepgen.Runner.Setup (False, Start, Reset_Command_Index);
         end Setup;

         procedure Reset_Stepgen is
         begin
            --  Match Cancel_Gcode: stop the step generator before the planners it borrows blocks from.
            Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
            Planner.Reset;
            Pause_Planner.Reset;
         end Reset_Stepgen;

         procedure Check_Stop (Expected_Index : Command_Index; Expected_Pos : Position; Message : String) is
         begin
            T.Assert (Stop_Known, Message & ": the stop must be known");
            T.Assert
              (Stop_Index = Expected_Index,
               Message & ": stopped after command" & Stop_Index'Image & " instead of" & Expected_Index'Image);
            T.Assert
              (Stop_Pos = Expected_Pos,
               Message & ": stopped at X =" & Stop_Pos (X_Axis)'Image & " instead of" & Expected_Pos (X_Axis)'Image);
         end Check_Stop;

         procedure Wait_For_Block is
         begin
            select
               Recorder.Wait_For_Block;
            or
               delay 5.0;
               T.Fail ("Timed out waiting for a primary block to finish");
            end select;
         end Wait_For_Block;

         procedure Start_Held_Move (Target : Position) is
         begin
            Recorder.Arm_Hold;
            Planner.Enqueue_Move (Target, 10.0 * mm / s, Ignore_Bounds => True);
            Planner.Enqueue_Flush (False);
            select
               Recorder.Wait_For_Hold (Hold_Pos);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the move to start");
            end select;
         end Start_Held_Move;
      begin
         Setup (At_X (5.0 * mm), Reset_Command_Index => True);
         Reset_Stepgen;
         Check_Stop (0, At_X (5.0 * mm), "A reset before the first block");

         Setup (At_X (5.0 * mm));
         Planner.Enqueue_Move (At_X (6.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Block;
         T.Assert (Recorder.Last_Index > 0, "The move must queue commands");
         Reset_Stepgen;
         Check_Stop (Recorder.Last_Index, At_X (6.0 * mm), "A reset after a move");

         --  The hardware has been told it is at the reset position, which no command has visited.
         Setup (At_X (6.0 * mm));
         Planner.Enqueue_Flush_And_Reset_Position (False, At_X (20.0 * mm), Ignore_Bounds => True);
         Wait_For_Block;
         Reset_Stepgen;
         Check_Stop (Recorder.Last_Index, At_X (20.0 * mm), "A reset after a position reset");

         --  A reset of a moving block slews to a stop past where the move was when the reset was requested.
         Setup (At_X (20.0 * mm));
         Start_Held_Move (At_X (100.0 * mm));
         Reset_Stepgen;
         Check_Stop (Recorder.Last_Index, Recorder.Last_Pos, "A reset of a moving block");
         T.Assert (Recorder.Last_Safe_Stop, "A reset must stop on a command that is safe to stop after");
         T.Assert
           (Stop_Pos (X_Axis) > Hold_Pos (X_Axis) and then Stop_Pos (X_Axis) < 100.0 * mm,
            "A reset must slew to a stop between the request and the target, but stopped at X ="
            & Stop_Pos (X_Axis)'Image);

         --  A cancellation resets the step generator while it is paused.
         Setup (Stop_Pos);
         Start_Held_Move (At_X (100.0 * mm));
         Stepgen.Pause;
         select
            Recorder.Wait_For_Pause (Pause_Pos);
         or
            delay 5.0;
            T.Fail ("Timed out waiting for the pause plan");
         end select;
         T.Assert (Stepgen.Is_Paused, "The step generator must report the pause while running its plan");
         Reset_Stepgen;
         Check_Stop (Recorder.Last_Index, Pause_Pos, "A reset while paused");
         T.Assert (Pause_Pos = Recorder.Last_Pos, "The pause must stop on the last queued command");

         --  A halt after the reset has no worker to stop, so it waits for the hardware to execute the stop instead.
         select
            delay 5.0;
            T.Fail ("Halting a step generator that a reset already stopped must not wait for the worker");
         then abort
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         end select;
         T.Assert (Idle_Confirmed, "Halting after a known stop must confirm physical idle");
         T.Assert (Halt_Index = Stop_Index, "Halting after a reset must report the command the reset stopped after");
         T.Assert
           (Recorder.Idle_Wait_Index = Stop_Index, "Halting after a reset must wait for the command it stopped after");

         --  After a hardware failure the queued commands may never execute.
         Setup (Stop_Pos);
         Recorder.Arm_Block_Failure;
         Planner.Enqueue_Flush (False);
         select
            Recorder.Wait_For_Block_Failure;
         or
            delay 5.0;
            T.Fail ("Timed out waiting for the injected block failure");
         end select;
         Reset_Stepgen;
         T.Assert (not Stop_Known, "A reset after a hardware failure must not report a known stop");
         Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         T.Assert (not Idle_Confirmed, "Halting after a hardware failure must not confirm physical idle");
         T.Assert (Halt_Index = Recorder.Last_Index, "Halting after a failure must retain the last queued command");

         --  The next run reports its stops again.
         Setup (Pause_Pos);
         Planner.Enqueue_Flush (False);
         Wait_For_Block;
         Reset_Stepgen;
         Check_Stop (Recorder.Last_Index, Pause_Pos, "A reset after recovering from a hardware failure");

         --  A planner whose runner terminates, as one does on a planning failure, wakes the worker's wait for its next
         --  block. The worker took its last block at a stop, so a halt still confirms that the hardware executed it.
         Setup (Pause_Pos);
         Planner.Enqueue_Move (At_X (Pause_Pos (X_Axis) + 1.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Block;
         --  A runner waiting for input waits inside a protected action, where it can not be aborted, so reset it first.
         --  The worker is not borrowing a block now.
         Planner.Reset;
         abort Planner.Runner;
         for Attempt in 1 .. 500 loop
            exit when Planner.Runner'Terminated;
            delay 0.01;
         end loop;
         T.Assert (Planner.Runner'Terminated, "The aborted planner runner must terminate");
         select
            delay 5.0;
            T.Fail ("Halting after the planner terminated must not wait for a block");
         then abort
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         end select;
         T.Assert (Idle_Confirmed, "Halting after the planner terminated must confirm physical idle");
         T.Assert
           (Halt_Index = Recorder.Last_Index, "Halting after the planner terminated must report the last command");
         T.Assert
           (Recorder.Idle_Wait_Index = Recorder.Last_Index,
            "Halting after the planner terminated must wait for the last command");
         T.Assert (not Stepgen.Runner'Terminated, "A terminated planner must not end the step generator");

         --  The primary planner can not be set up again, and the worker does not need it to start.
         Stepgen.Runner.Setup (False, Pause_Pos);
         abort Stepgen.Runner;
         Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
         Pause_Planner.Reset;
         T.Assert (not Stop_Known, "A reset of a terminated worker must not report a known stop");
         Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         T.Assert (not Idle_Confirmed, "Halting a terminated worker must not confirm physical idle");

         abort Planner.Runner, Pause_Planner.Runner;
      exception
         when others =>
            --  The runners may be waiting anywhere, so do not wait long for them to reset. A planner runner waiting
            --  for input waits inside a protected action, where an abort would wait for ever, so reset the planners
            --  first, which an aborted or terminated runner refuses.
            abort Stepgen.Runner;
            select
               delay 5.0;
            then abort
               begin
                  Planner.Reset;
               exception
                  when Tasking_Error =>
                     null;
               end;
            end select;
            select
               delay 5.0;
            then abort
               begin
                  Pause_Planner.Reset;
               exception
                  when Tasking_Error =>
                     null;
               end;
            end select;
            abort Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Test_Reset_Reports_Stop;

   procedure Test_Reset_In_Pinned_Block (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor, Y_Motor);
         --  A block with True data holds Y_Motor at its block start, like a motor-selective move of X_Motor.
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         Hold_Command : constant Positive := 200;
         --  Commands after Arm_Hold at which Enqueue_Command stalls, so the test can reset while a move is under way.

         protected Recorder is
            procedure Record_Command
              (Pos       : Position;
               Motor_Pos : Motor_Position;
               Index     : Command_Index;
               Safe_Stop : Boolean;
               Hold      : out Boolean);
            procedure Arm_Hold;
            entry Wait_For_Hold;
            procedure Record_Block;
            entry Wait_For_Block;
            procedure Record_Idle_Wait (Index : Command_Index);
            function Last_Index return Command_Index;
            function Last_Pos return Position;
            function Last_Motor_Pos return Motor_Position;
            function Last_Safe_Stop return Boolean;
            function Blocks_Finished return Natural;
            function Idle_Wait_Index return Command_Index;
         private
            Index_Value     : Command_Index := 0;
            Pos_Value       : Position := [others => 0.0 * mm];
            Motor_Pos_Value : Motor_Position := [others => 0.0];
            Safe_Stop_Value : Boolean := True;
            Hold_Armed      : Boolean := False;
            Hold_Countdown  : Natural := 0;
            Held            : Boolean := False;
            Block_Count     : Natural := 0;
            Block_Finished  : Boolean := False;
            Idle_Index      : Command_Index := 0;
         end Recorder;

         protected body Recorder is
            procedure Record_Command
              (Pos       : Position;
               Motor_Pos : Motor_Position;
               Index     : Command_Index;
               Safe_Stop : Boolean;
               Hold      : out Boolean) is
            begin
               Index_Value := Index;
               Pos_Value := Pos;
               Motor_Pos_Value := Motor_Pos;
               Safe_Stop_Value := Safe_Stop;
               Hold := False;
               if Hold_Armed then
                  Hold_Countdown := @ - 1;
                  if Hold_Countdown = 0 then
                     Hold_Armed := False;
                     Held := True;
                     Hold := True;
                  end if;
               end if;
            end Record_Command;

            procedure Arm_Hold is
            begin
               Hold_Armed := True;
               Hold_Countdown := Hold_Command;
            end Arm_Hold;

            entry Wait_For_Hold when Held is
            begin
               Held := False;
            end Wait_For_Hold;

            procedure Record_Block is
            begin
               Block_Count := @ + 1;
               Block_Finished := True;
            end Record_Block;

            entry Wait_For_Block when Block_Finished is
            begin
               Block_Finished := False;
            end Wait_For_Block;

            procedure Record_Idle_Wait (Index : Command_Index) is
            begin
               Idle_Index := Index;
            end Record_Idle_Wait;

            function Last_Index return Command_Index
            is (Index_Value);

            function Last_Pos return Position
            is (Pos_Value);

            function Last_Motor_Pos return Motor_Position
            is (Motor_Pos_Value);

            function Last_Safe_Stop return Boolean
            is (Safe_Stop_Value);

            function Blocks_Finished return Natural
            is (Block_Count);

            function Idle_Wait_Index return Command_Index
            is (Idle_Index);
         end Recorder;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform);
         begin
            return (Motor = X_Motor and then Axis = X_Axis) or else (Motor = Y_Motor and then Axis = Y_Axis);
         end Affects_Axis;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm, Y_Motor => Pos (Y_Axis) / mm];
         end To_Motor;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Vel_Ratio);
            Hold : Boolean;
         begin
            Recorder.Record_Command (Pos, Motor_Pos, Index, Safe_Stop_After, Hold);
            if Hold then
               --  Like a full hardware queue. The test resets while this command is stuck.
               delay 0.5;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Recorder.Record_Block;
         end Finish_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
         procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Transform);
         begin
            return Data and then Motor = Y_Motor;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         procedure Wait_Until_Idle (Index : Command_Index) is
         begin
            Recorder.Record_Idle_Wait (Index);
         end Wait_Until_Idle;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Resume,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 1_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 10_000.0 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 100_000.0 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [X_Axis => [X_Motor => 1.0 / mm, Y_Motor => 0.0 / mm],
            Y_Axis => [X_Motor => 0.0 / mm, Y_Motor => 1.0 / mm],
            others => [others => 0.0 / mm]];

         Origin         : constant Position := [others => 0.0 * mm];
         Stop_Known     : Boolean;
         Stop_Index     : Command_Index;
         Stop_Pos       : Position;
         Idle_Confirmed : Boolean;
         Halt_Index     : Command_Index;
         Blocks_Before  : Natural;

         function At_XY (X, Y : Length) return Position
         is ([X_Axis => X, Y_Axis => Y, others => 0.0 * mm]);

         procedure Setup (Start : Position; Reset_Command_Index : Boolean := False) is
         begin
            Planner.Runner.Setup (Params, Motor_Map, Start);
            Pause_Planner.Runner.Setup (Params, Motor_Map, Start);
            Stepgen.Runner.Setup (False, Start, Reset_Command_Index);
         end Setup;

         procedure Reset_Stepgen is
         begin
            --  Match Cancel_Gcode: stop the step generator before the planners it borrows blocks from.
            Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
            Planner.Reset;
            Pause_Planner.Reset;
         end Reset_Stepgen;

         procedure Start_Held_Pinned_Move (Target : Position) is
         begin
            Recorder.Arm_Hold;
            Planner.Enqueue_Move (Target, 10.0 * mm / s, Ignore_Bounds => True);
            Planner.Enqueue_Flush (True);
            select
               Recorder.Wait_For_Hold;
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the move to start");
            end select;
         end Start_Held_Pinned_Move;
      begin
         --  A reset that stops the block once its motion has moved the held motor away leaves that motor where no
         --  Cartesian position puts it.
         Setup (Origin, Reset_Command_Index => True);
         Blocks_Before := Recorder.Blocks_Finished;
         Start_Held_Pinned_Move (At_XY (50.0 * mm, 50.0 * mm));
         Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
         T.Assert (Recorder.Blocks_Finished = Blocks_Before, "The reset must stop the block before its end");
         T.Assert (Recorder.Last_Safe_Stop, "A reset must stop on a command that is safe to stop after");
         T.Assert
           (Recorder.Last_Pos (Y_Axis) > 0.0 * mm and then Recorder.Last_Motor_Pos (Y_Motor) = 0.0,
            "The block must have moved Y while holding its motor; Y ="
            & Recorder.Last_Pos (Y_Axis)'Image
            & ", motor at"
            & Recorder.Last_Motor_Pos (Y_Motor)'Image);
         T.Assert
           (not Stop_Known, "A reset in a block holding a motor away from its stop must not report a known stop");

         --  The stopped worker keeps reporting that stop.
         Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
         T.Assert (not Stop_Known, "A second reset must still not report a known stop");

         --  The hardware still executes the stop, so a halt confirms physical idle.
         select
            delay 5.0;
            T.Fail ("Halting a step generator that a reset already stopped must not wait for the worker");
         then abort
            Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
         end select;
         T.Assert (Idle_Confirmed, "Halting after a reset in a block holding a motor must confirm physical idle");
         T.Assert
           (Halt_Index = Recorder.Last_Index and then Recorder.Idle_Wait_Index = Recorder.Last_Index,
            "Halting after the reset must wait for the command it stopped after");
         Planner.Reset;
         Pause_Planner.Reset;

         --  Setting the worker up again gives it a position.
         Setup (Origin);
         Reset_Stepgen;
         T.Assert (Stop_Known and then Stop_Pos = Origin, "A reset after setting up again must report the start");

         --  Where the block's motion has not moved the held motor, the stop is still known.
         Setup (Origin);
         Blocks_Before := Recorder.Blocks_Finished;
         --  Long enough that the reset's slew to a standstill, like a pause's, ends well before the block does.
         Start_Held_Pinned_Move (At_XY (200.0 * mm, 0.0 * mm));
         Reset_Stepgen;
         T.Assert (Recorder.Blocks_Finished = Blocks_Before, "The reset must stop the X block before its end");
         T.Assert
           (Stop_Known and then Stop_Index = Recorder.Last_Index and then Stop_Pos = Recorder.Last_Pos,
            "A reset in a block holding a motor that its motion has not moved must report its stop; known="
            & Stop_Known'Image
            & ", X ="
            & Stop_Pos (X_Axis)'Image);
         T.Assert
           (Stop_Pos (X_Axis) > 0.0 * mm and then Stop_Pos (X_Axis) < 200.0 * mm,
            "The X block must stop part way; X =" & Stop_Pos (X_Axis)'Image);

         --  At the end of a block the hardware is given every motor's position, so the stop is known again.
         declare
            Start  : constant Position := Stop_Pos;
            Target : constant Position := At_XY (Start (X_Axis) + 1.0 * mm, Start (Y_Axis) + 1.0 * mm);
         begin
            Setup (Start);
            Planner.Enqueue_Move (Target, 10.0 * mm / s, Ignore_Bounds => True);
            Planner.Enqueue_Flush (True);
            select
               Recorder.Wait_For_Block;
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the block to finish");
            end select;
            T.Assert
              (Recorder.Last_Motor_Pos (Y_Motor) = Start (Y_Axis) / mm,
               "The finished block must have held its motor; motor at" & Recorder.Last_Motor_Pos (Y_Motor)'Image);
            Reset_Stepgen;
            T.Assert
              (Stop_Known and then Stop_Pos = Target,
               "A reset after a block holding a motor has finished must report where the next block starts");
         end;

         abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
      exception
         when others =>
            --  As in Test_Reset_Reports_Stop.
            abort Stepgen.Runner;
            select
               delay 5.0;
            then abort
               begin
                  Planner.Reset;
               exception
                  when Tasking_Error =>
                     null;
               end;
            end select;
            select
               delay 5.0;
            then abort
               begin
                  Pause_Planner.Reset;
               exception
                  when Tasking_Error =>
                     null;
               end;
            end select;
            abort Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Test_Reset_In_Pinned_Block;

   procedure Test_Halt_And_Cancellation_During_Pauses (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         package Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         package Pause_Planner is new
           Motion_Planner.Planner
             (Motor_Name                        => Motor_Name,
              Motor_Position_Map                => Motor_Position_Map,
              Motor_Delta_Limits                => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command        => [others => 1.0],
              Flush_Resetting_Data_Type         => Boolean,
              Flush_Resetting_Data_Type_Default => False,
              Corner_Extra_Data_Type            => Boolean,
              Home_Move_Minimum_Coast_Time      => 0.005 * s,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => 0.001 * s,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         type Resume_Plan_Kind is (Wait_Then_Move, Long_Move, Wait_At_End, Return_At_Once);
         --  Wait_Then_Move: a block-end wait, like a reheat, then a move away from the pause position and back.
         --  Long_Move: a long move away from the pause position and back.
         --  Wait_At_End: a block-end wait in the plan's last block.
         --  Return_At_Once: only the plan's last block, without a wait.

         Hold_Command : constant Positive := 200;
         --  Commands after Arm_Command_Hold at which Enqueue_Command stalls, so the test can act while a move is under
         --  way.

         protected Recorder is
            procedure Set_Resume_Plan (Kind : Resume_Plan_Kind);
            function Resume_Plan return Resume_Plan_Kind;
            procedure Record_Command
              (Pos : Position; Index : Command_Index; Safe_Stop_After : Boolean; Hold : out Boolean);
            procedure Arm_Command_Hold;
            procedure Record_Block_End (Primary, Data : Boolean; Index : Command_Index; Hold : out Boolean);
            procedure Arm_Block_End_Hold (Primary, Data : Boolean);
            --  Hold the next end of a primary or pause planner block whose data is Data.
            entry Wait_For_Hold (Index : out Command_Index; Pos : out Position);
            procedure Record_Pause (Pos : Position);
            entry Wait_For_Pause (Pos : out Position);
            procedure Record_Resume;
            function Resume_Count return Natural;
            procedure Restart;
            --  Forget the commands of the previous run, whose indices the next setup restarts.
            procedure Clear_Lowest;
            function Last_Index return Command_Index;
            function Last_Pos return Position;
            function Last_Safe_Stop return Boolean;
            function Lowest_X return Length;
         private
            Plan              : Resume_Plan_Kind := Wait_Then_Move;
            Index_Value       : Command_Index := 0;
            Pos_Value         : Position := [others => 0.0 * mm];
            Safe_Stop_Value   : Boolean := True;
            Lowest_X_Value    : Length := Length'Last;
            Command_Armed     : Boolean := False;
            Hold_Countdown    : Natural := 0;
            Block_End_Armed   : Boolean := False;
            Block_End_Primary : Boolean := False;
            Block_End_Data    : Boolean := False;
            Held              : Boolean := False;
            Held_Index        : Command_Index := 0;
            Held_Pos          : Position := [others => 0.0 * mm];
            Has_Pause         : Boolean := False;
            Pause_Pos         : Position := [others => 0.0 * mm];
            Resumes           : Natural := 0;
         end Recorder;

         protected body Recorder is
            procedure Set_Resume_Plan (Kind : Resume_Plan_Kind) is
            begin
               Plan := Kind;
            end Set_Resume_Plan;

            function Resume_Plan return Resume_Plan_Kind
            is (Plan);

            procedure Record_Command
              (Pos : Position; Index : Command_Index; Safe_Stop_After : Boolean; Hold : out Boolean) is
            begin
               Index_Value := Index;
               Pos_Value := Pos;
               Safe_Stop_Value := Safe_Stop_After;
               Lowest_X_Value := Length'Min (Lowest_X_Value, Pos (X_Axis));
               Hold := False;
               if Command_Armed then
                  Hold_Countdown := @ - 1;
                  if Hold_Countdown = 0 then
                     Command_Armed := False;
                     Held := True;
                     Held_Index := Index;
                     Held_Pos := Pos;
                     Hold := True;
                  end if;
               end if;
            end Record_Command;

            procedure Arm_Command_Hold is
            begin
               Command_Armed := True;
               Hold_Countdown := Hold_Command;
            end Arm_Command_Hold;

            procedure Record_Block_End (Primary, Data : Boolean; Index : Command_Index; Hold : out Boolean) is
            begin
               Hold := Block_End_Armed and then Primary = Block_End_Primary and then Data = Block_End_Data;
               if Hold then
                  Block_End_Armed := False;
                  Held := True;
                  Held_Index := Index;
                  Held_Pos := Pos_Value;
               end if;
            end Record_Block_End;

            procedure Arm_Block_End_Hold (Primary, Data : Boolean) is
            begin
               Block_End_Armed := True;
               Block_End_Primary := Primary;
               Block_End_Data := Data;
            end Arm_Block_End_Hold;

            entry Wait_For_Hold (Index : out Command_Index; Pos : out Position) when Held is
            begin
               Index := Held_Index;
               Pos := Held_Pos;
               Held := False;
            end Wait_For_Hold;

            procedure Record_Pause (Pos : Position) is
            begin
               Pause_Pos := Pos;
               Has_Pause := True;
            end Record_Pause;

            entry Wait_For_Pause (Pos : out Position) when Has_Pause is
            begin
               Pos := Pause_Pos;
               Has_Pause := False;
            end Wait_For_Pause;

            procedure Record_Resume is
            begin
               Resumes := @ + 1;
            end Record_Resume;

            function Resume_Count return Natural
            is (Resumes);

            procedure Restart is
            begin
               Index_Value := 0;
               Safe_Stop_Value := True;
               Lowest_X_Value := Length'Last;
            end Restart;

            procedure Clear_Lowest is
            begin
               Lowest_X_Value := Length'Last;
            end Clear_Lowest;

            function Last_Index return Command_Index
            is (Index_Value);

            function Last_Pos return Position
            is (Pos_Value);

            function Last_Safe_Stop return Boolean
            is (Safe_Stop_Value);

            function Lowest_X return Length
            is (Lowest_X_Value);
         end Recorder;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Vel_Ratio);
            Hold : Boolean;
         begin
            Recorder.Record_Command (Pos, Index, Safe_Stop_After, Hold);
            if Hold then
               --  Like a full hardware queue. The test halts while this command is stuck.
               delay 0.5;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Motor_Pos);
            Hold : Boolean;
         begin
            Recorder.Record_Block_End (True, Data, Index, Hold);
            if Hold then
               --  Like a heater wait, which returns early once cancellation starts. The test cancels while it waits.
               delay 0.5;
            end if;
         end Finish_Block;

         Cancelling : Boolean := False
         with Atomic, Volatile;

         function Cancellation_Is_Active return Boolean
         is (Cancelling);

         function At_Offset (Pos : Position; Offset : Length) return Position is
            Result : Position := Pos;
         begin
            Result (X_Axis) := Pos (X_Axis) + Offset;
            return Result;
         end At_Offset;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Recorder.Record_Pause (Pos);
            Pause_Planner.Enqueue_Flush_And_Reset_Position (True, Pos, Ignore_Bounds => True);
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Recorder.Record_Resume;
            --  Arm the holds here, after the pause plan's own block end.
            case Recorder.Resume_Plan is
               when Wait_Then_Move =>
                  Recorder.Arm_Block_End_Hold (Primary => False, Data => False);
                  Pause_Planner.Enqueue_Flush (False);
                  Pause_Planner.Enqueue_Move (At_Offset (Pos, -10.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Move (Pos, 10.0 * mm / s, Ignore_Bounds => True);

               when Long_Move =>
                  Recorder.Arm_Command_Hold;
                  Pause_Planner.Enqueue_Move (At_Offset (Pos, -40.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
                  Pause_Planner.Enqueue_Move (Pos, 10.0 * mm / s, Ignore_Bounds => True);

               when Wait_At_End =>
                  Recorder.Arm_Block_End_Hold (Primary => False, Data => True);

               when Return_At_Once =>
                  null;
            end case;
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Resume;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is
            pragma Unreferenced (Pos, Motor_Pos);
            Hold : Boolean;
         begin
            Recorder.Record_Block_End (False, Data, Index, Hold);
            if Hold then
               --  Like a reheat wait, which returns early once cancellation starts. The test halts or cancels while it
               --  waits.
               delay 0.5;
            end if;
         end Finish_Pause_Block;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         package Stepgen is new
           Step_Generator
             (Planner                      => Planner,
              Pause_Planner                => Pause_Planner,
              Motor_Name                   => Motor_Name,
              Motor_Position               => Motor_Position,
              Kinematic_Transform          => Boolean,
              Setup_Loop_Move              => Setup_Loop_Move,
              Check_Loop_Move              => Check_Loop_Move,
              Pin_Motor_To_Block_Start     => Pin_Motor,
              Block_Uses_Live_Scales       => Live_Scales,
              Transform_To_Motor_Position  => To_Motor,
              Transform_Motor_Affects_Axis => Affects_Axis,
              Motor_Delta_Limits           => Motor_Delta_Limits,
              Maximum_Deltas_Per_Command   => [others => 1.0],
              Start_Planner_Block          => Start_Block,
              Start_Pause_Planner_Block    => Start_Block,
              Enqueue_Command              => Enqueue_Command,
              Extrusion_Is_Allowed         => Extrusion_Is_Allowed,
              Start_Corner                 => Start_Corner,
              Start_Pause_Corner           => Start_Corner,
              Finish_Planner_Block         => Finish_Block,
              Finish_Pause_Planner_Block   => Finish_Pause_Block,
              Is_Pause_Plan_Done           => Is_Pause_Plan_Done,
              Handle_Pause                 => Handle_Pause,
              Handle_Resume                => Handle_Resume,
              Cancellation_Is_Active       => Cancellation_Is_Active,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => 0.001 * s,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => 10.0 * mm / s,
            Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         --  The jerk, snap and crackle limits are the multiples of the acceleration limit that the Kinematics module
         --  suggests, so a pause from full speed takes about 0.64 s. With each limit ten times the one below it, the
         --  crackle limit would make it take over 9 s, longer than the resume plan's move.
         Motor_Map : constant Motor_Position_Map := [X_Axis => [others => 1.0 / mm], others => [others => 0.0 / mm]];

         Pause_Pos      : Position;
         Hold_Index     : Command_Index;
         Hold_Pos       : Position;
         Idle_Confirmed : Boolean;
         Halt_Index     : Command_Index;
         Stop_Known     : Boolean;
         Stop_Index     : Command_Index;
         Stop_Pos       : Position;
         Resumes        : Natural;

         function At_X (X : Length) return Position
         is ([X_Axis => X, others => 0.0 * mm]);

         procedure Setup (Start : Position) is
         begin
            Recorder.Restart;
            Planner.Runner.Setup (Params, Motor_Map, Start);
            Pause_Planner.Runner.Setup (Params, Motor_Map, Start);
            Stepgen.Runner.Setup (False, Start, Reset_Command_Index => True);
         end Setup;

         procedure Pause (Message : String) is
         begin
            Stepgen.Pause;
            select
               Recorder.Wait_For_Pause (Pause_Pos);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the pause plan: " & Message);
            end select;
         end Pause;

         procedure Wait_For_Hold (Message : String) is
         begin
            select
               Recorder.Wait_For_Hold (Hold_Index, Hold_Pos);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the hold: " & Message);
            end select;
         end Wait_For_Hold;

         procedure Halt (Message : String) is
         begin
            --  Match Stop_Runtime_Pipeline: reset the primary planner, halt, then reset the pause planner.
            Planner.Reset;
            select
               delay 5.0;
               T.Fail ("Timed out halting: " & Message);
            then abort
               Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
            end select;
            Pause_Planner.Reset;
            T.Assert (Idle_Confirmed, Message & ": the halt must confirm physical idle");
            T.Assert
              (Halt_Index = Recorder.Last_Index,
               Message
               & ": the halt reported command"
               & Halt_Index'Image
               & " but the last queued command is"
               & Recorder.Last_Index'Image);
            T.Assert
              (Recorder.Last_Safe_Stop, Message & ": the halt must stop on a command that is safe to stop after");
         end Halt;

         procedure Reset_Stepgen (Message : String) is
         begin
            --  Match Cancel_Gcode: stop the step generator before the planners it borrows blocks from.
            select
               delay 5.0;
               T.Fail ("Timed out resetting: " & Message);
            then abort
               Stepgen.Reset (Stop_Known, Stop_Index, Stop_Pos);
            end select;
            Planner.Reset;
            Pause_Planner.Reset;
            T.Assert (Stop_Known, Message & ": the stop must be known");
            T.Assert
              (Stop_Index = Recorder.Last_Index,
               Message
               & ": the reset reported command"
               & Stop_Index'Image
               & " but the last queued command is"
               & Recorder.Last_Index'Image);
         end Reset_Stepgen;

         procedure Check_Held (Message : String) is
         begin
            --  Leave the step generator time to run on past the wait, as it did before cancellation held it.
            delay 1.0;
            T.Assert
              (Recorder.Last_Index = Hold_Index,
               Message
               & ", but commands up to"
               & Recorder.Last_Index'Image
               & " were queued after the wait ended at"
               & Hold_Index'Image);
         end Check_Held;
      begin
         --  A halt during a block-end wait, such as the reheat that cancellation cuts short, must not run the rest of
         --  the resume plan, which could extrude with a cold nozzle.
         Setup (At_X (50.0 * mm));
         Recorder.Set_Resume_Plan (Wait_Then_Move);
         Pause ("Wait_Then_Move");
         Recorder.Clear_Lowest;
         Stepgen.Resume;
         Wait_For_Hold ("the resume plan's block-end wait");
         Halt ("A halt during a resume plan's block-end wait");
         T.Assert
           (Halt_Index = Hold_Index,
            "A halt during a resume plan's block-end wait must stop before the next block, but queued commands up to"
            & Halt_Index'Image
            & " after the wait ended at"
            & Hold_Index'Image);
         T.Assert
           (Recorder.Lowest_X >= Pause_Pos (X_Axis),
            "A halt during a resume plan's block-end wait must not run the rest of the plan, but X reached"
            & Recorder.Lowest_X'Image);

         --  A pause during a resume plan's block-end wait, such as a reheat, waits for the plan to end, and the step
         --  generator then pauses again at once at the pause position. Meanwhile it says so, for the web interface.
         declare
            First_Pause : Position;
         begin
            Setup (At_X (50.0 * mm));
            Recorder.Set_Resume_Plan (Wait_Then_Move);
            Pause ("Wait_Then_Move before a second pause");
            First_Pause := Pause_Pos;
            T.Assert
              (not Stepgen.Is_Pause_Waiting_For_Resume, "A pause before any resume must not wait for a resume");
            Recorder.Clear_Lowest;
            Stepgen.Resume;
            Wait_For_Hold ("the resume plan's block-end wait before a second pause");
            T.Assert
              (not Stepgen.Is_Pause_Waiting_For_Resume,
               "A resume plan without a pause requested must not wait for one");
            --  The wait lasts 0.5 s from the hold, so the plan is still in it here.
            Stepgen.Pause;
            T.Assert
              (Stepgen.Is_Pause_Waiting_For_Resume and then Stepgen.Is_Paused,
               "A pause during a resume plan's block-end wait must say that it waits for the resume");
            select
               Recorder.Wait_For_Pause (Pause_Pos);
            or
               delay 5.0;
               T.Fail ("Timed out waiting for the pause after a resume plan");
            end select;
            T.Assert
              (Pause_Pos = First_Pause,
               "A pause during a resume plan must pause again at the pause position, but paused at X ="
               & Pause_Pos (X_Axis)'Image);
            T.Assert
              (Recorder.Lowest_X <= First_Pause (X_Axis) - 10.0 * mm,
               "A pause during a resume plan must let the plan finish, but X only went down to"
               & Recorder.Lowest_X'Image);
            T.Assert
              (Stepgen.Is_Paused and then not Stepgen.Is_Pause_Waiting_For_Resume,
               "Once paused again, the pause no longer waits for the resume");
            Halt ("A halt after a pause during a resume plan");
         end;

         --  A halt slews a moving resume plan to a stop like primary motion, and does not finish the plan.
         Setup (At_X (50.0 * mm));
         Recorder.Set_Resume_Plan (Long_Move);
         Pause ("Long_Move");
         Recorder.Clear_Lowest;
         Stepgen.Resume;
         Wait_For_Hold ("the resume plan's move");
         Halt ("A halt during a resume plan's move");
         T.Assert
           (Recorder.Last_Pos (X_Axis) < Hold_Pos (X_Axis) and then Recorder.Last_Pos (X_Axis) > 10.0 * mm,
            "A halt must slew a resume plan's move to a stop between the request and the move's target, but stopped at"
            & " X ="
            & Recorder.Last_Pos (X_Axis)'Image);
         T.Assert
           (Recorder.Lowest_X = Recorder.Last_Pos (X_Axis),
            "A halted resume plan must not return towards the pause position, but went as far as X ="
            & Recorder.Lowest_X'Image
            & " before stopping at X ="
            & Recorder.Last_Pos (X_Axis)'Image);

         --  A halt during the resume plan's last block-end callback must not return to the primary block it paused.
         Setup (At_X (20.0 * mm));
         Recorder.Set_Resume_Plan (Wait_At_End);
         Recorder.Arm_Command_Hold;
         Planner.Enqueue_Move (At_X (100.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Hold ("the primary move");
         Pause ("Wait_At_End");
         Stepgen.Resume;
         Wait_For_Hold ("the resume plan's last block end");
         Halt ("A halt at the end of a resume plan");
         T.Assert
           (Halt_Index = Hold_Index,
            "A halt at the end of a resume plan must not resume the primary block, but it queued commands up to"
            & Halt_Index'Image
            & " after the plan ended at"
            & Hold_Index'Image);
         T.Assert
           (Recorder.Last_Pos = Pause_Pos,
            "A halt at the end of a resume plan must stop at the pause position, but stopped at X ="
            & Recorder.Last_Pos (X_Axis)'Image);

         --  Cancellation cuts a resume plan's block-end wait short, such as a reheat, before Cancel_Gcode resets the
         --  step generator. Until the reset arrives, the rest of the plan must not start: it could unretract with a
         --  cold nozzle.
         Setup (At_X (50.0 * mm));
         Recorder.Set_Resume_Plan (Wait_Then_Move);
         Pause ("Wait_Then_Move with a cancellation");
         Recorder.Clear_Lowest;
         Stepgen.Resume;
         Wait_For_Hold ("the resume plan's block-end wait before a cancellation");
         Cancelling := True;
         Check_Held ("Cancellation during a resume plan's block-end wait must hold the plan");
         T.Assert (Stepgen.Is_Paused, "A resume plan held by cancellation must still report the pause");
         Reset_Stepgen ("A reset of a resume plan held by cancellation");
         Cancelling := False;
         T.Assert
           (Stop_Index = Hold_Index and then Stop_Pos = Pause_Pos,
            "A reset of a held resume plan must stop where it was held, but stopped after command"
            & Stop_Index'Image
            & " at X ="
            & Stop_Pos (X_Axis)'Image);
         T.Assert
           (Recorder.Lowest_X >= Pause_Pos (X_Axis),
            "A resume plan held by cancellation must not run on, but X reached" & Recorder.Lowest_X'Image);

         --  On shutdown the halt follows the cancellation instead.
         Setup (At_X (50.0 * mm));
         Recorder.Set_Resume_Plan (Wait_Then_Move);
         Pause ("Wait_Then_Move with a shutdown");
         Stepgen.Resume;
         Wait_For_Hold ("the resume plan's block-end wait before a shutdown");
         Cancelling := True;
         Check_Held ("Cancellation during a resume plan's block-end wait must hold the plan until the halt");
         Halt ("A halt of a resume plan held by cancellation");
         Cancelling := False;
         T.Assert
           (Halt_Index = Hold_Index,
            "A halt of a held resume plan must stop where it was held, but stopped after command" & Halt_Index'Image);

         --  A resume requested during a cancellation is ignored, even once the cancellation ends.
         Setup (At_X (50.0 * mm));
         Recorder.Set_Resume_Plan (Return_At_Once);
         Pause ("Return_At_Once");
         Resumes := Recorder.Resume_Count;
         Cancelling := True;
         Stepgen.Resume;
         delay 0.5;
         T.Assert
           (Stepgen.Is_Paused and then Stepgen.Is_Pause_Requested and then Recorder.Resume_Count = Resumes,
            "A resume requested during a cancellation must not start the resume plan");
         Cancelling := False;
         delay 0.5;
         T.Assert
           (Stepgen.Is_Paused and then Recorder.Resume_Count = Resumes,
            "A resume requested during a cancellation must not start the resume plan once the cancellation ends");
         Stepgen.Resume;
         for Attempt in 1 .. 500 loop
            exit when not Stepgen.Is_Paused;
            delay 0.01;
         end loop;
         T.Assert
           (not Stepgen.Is_Paused and then Recorder.Resume_Count = Resumes + 1,
            "A resume requested after a cancellation ends must go ahead");
         Halt ("A halt after a resume following a cancellation");

         --  Cancellation cuts a primary block-end wait short, such as M109, before the pause or halt that follows it
         --  arrives. The next primary block must not start meanwhile, and the pause must still run its plan.
         Setup (At_X (20.0 * mm));
         Recorder.Arm_Block_End_Hold (Primary => True, Data => True);
         Planner.Enqueue_Move (At_X (25.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (True);
         Planner.Enqueue_Move (At_X (30.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Hold ("the primary block-end wait");
         Cancelling := True;
         Check_Held ("Cancellation during a primary block-end wait must hold the next block");
         T.Assert
           (Recorder.Last_Pos = At_X (25.0 * mm),
            "Cancellation during a primary block-end wait must not start the next block, but X reached"
            & Recorder.Last_Pos (X_Axis)'Image);
         Pause ("a primary block held by cancellation");
         T.Assert
           (Pause_Pos = At_X (25.0 * mm),
            "The pause of a held primary block must pause where it would start, but paused at X ="
            & Pause_Pos (X_Axis)'Image);
         Reset_Stepgen ("A reset of a primary block held by cancellation");
         Cancelling := False;
         T.Assert
           (Stop_Pos = At_X (25.0 * mm),
            "A reset of a held primary block must stop where it was held, but stopped at X ="
            & Stop_Pos (X_Axis)'Image);

         --  A resume after the pause that a cancellation requests, such as one from another web client, must not undo
         --  it before a moving block sees it. The block would run on until the cancellation next requests the pause.
         Setup (At_X (20.0 * mm));
         Recorder.Arm_Command_Hold;
         Planner.Enqueue_Move (At_X (100.0 * mm), 10.0 * mm / s, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Wait_For_Hold ("the primary move before a cancellation");
         --  The step generator is stuck in Enqueue_Command, so it has not seen the pause when the resume comes.
         Cancelling := True;
         Stepgen.Pause;
         Stepgen.Resume;
         T.Assert
           (Stepgen.Is_Pause_Requested, "A resume during a cancellation must not withdraw the cancellation's pause");
         select
            Recorder.Wait_For_Pause (Pause_Pos);
         or
            delay 5.0;
            T.Fail ("A moving block must still pause for a cancellation after a resume during it");
         end select;
         T.Assert
           (Pause_Pos (X_Axis) > Hold_Pos (X_Axis) and then Pause_Pos (X_Axis) < 100.0 * mm,
            "A moving block must slew to a stop for a cancellation after a resume during it, but paused at X ="
            & Pause_Pos (X_Axis)'Image);
         Reset_Stepgen ("A reset of a block paused by a cancellation after a resume");
         Cancelling := False;
         T.Assert
           (Stop_Pos = Pause_Pos,
            "A reset of a block paused by a cancellation must stop at its pause, but stopped at X ="
            & Stop_Pos (X_Axis)'Image);

         abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
      exception
         when others =>
            --  The runners may be waiting anywhere, so do not wait for them to reset.
            Cancelling := False;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Test_Halt_And_Cancellation_During_Pauses;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Command_Indices_After_Restart'Access,
        Test_Halt_With_Cleanup_Failure'Access,
        Test_Pause_Position_Between_Blocks'Access,
        Test_Resume_Plan_Must_Move_Back'Access,
        Test_Reset_Reports_Stop'Access,
        Test_Reset_In_Pinned_Block'Access,
        Test_Halt_And_Cancellation_During_Pauses'Access]);

end Prunt.Step_Generator_Restart_Test;
