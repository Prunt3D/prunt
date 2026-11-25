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

with Ada.Synchronous_Task_Control;
with System.Multiprocessors;
with Prunt.Input_Shapers.Shapers;
with Prunt.Live_Scale_Slews;
with Prunt.Module_Types;
with Prunt.Motion_Planner.Planner;
with Prunt.Step_Generator;

package body Prunt.Step_Generator_Timing_Test is

   pragma Extensions_Allowed (On);

   function Not_Cancelling return Boolean
   is (False);

   function Block_Allows_Blended_Entry (Data : Boolean) return Boolean is
      pragma Unreferenced (Data);
   begin
      return True;
   end Block_Allows_Blended_Entry;

   procedure Check_Stop_During_Resume_Slew
     (T : in out Trendy_Test.Operation'Class; Reset_Instead : Boolean; Request_At : Dimensionless)
   is
      --  Request_At is how far into the resume the pause or reset is requested, as a fraction of a full resume.
   begin
      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick           : constant Time := 0.001 * s;
         Feedrate       : constant Velocity := 10.0 * mm / s;
         First_Pause_At : constant := 1_000;
         --  The move is at full speed long before this command.
         Limit_Room     : constant := (1.0 + Live_Scale_Slews.Default_Overshoot) * 1.002;
         --  The executed motion stays within 1 + Live_Scale_Slews.Default_Overshoot times the limits that it was
         --  planned with, and the differences of the steps, a tick apart, are a little off the derivatives of that
         --  motion.

         Params      : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         Speed       : constant Live_Scale_Slews.Slew_Timing :=
           Live_Scale_Slews.Timing
             (Live_Scale_Slews.Planned_Slew_Limits
                (Params, Live_Scale_Slews.No_Flow_Headroom, Live_Scale_Slews.Default_Overshoot),
              Live_Scale_Slews.Speed_Scale);
         Full        : constant Positive :=
           Positive (Dimensionless'Ceiling (Live_Scale_Slews.Full_Slew_Time (Speed) / Tick));
         --  How many commands a pause from full speed, or a resume to it, takes: about 640 here, as every axis takes
         --  0.1 s to reach its top speed and E has half of the overshoot.
         Transitions : constant Positive :=
           Positive (Dimensionless'Ceiling (Live_Scale_Slews.Transition_Time (Speed) / Tick));
         --  How many commands a change of the speed scale's rate takes.
         Request_After_Resume : constant Positive := Positive'Max (1, Natural (Request_At * Dimensionless (Full)));
         Accel_Limit : constant Length := Limit_Room * 100.0 * mm / s**2 * Tick**2;
         Jerk_Limit  : constant Length := Limit_Room * 10_000.0 * mm / s**3 * Tick**3;
         --  The largest second and third differences of the steps that the limits allow.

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
              Interpolation_Time                => Tick,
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
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         End_Pos             : constant Position := [X_Axis => 100.0 * mm, others => 0.0 * mm];
         Request_Pause       : access procedure;
         Request_Resume      : access procedure;
         Reset_Gate          : Ada.Synchronous_Task_Control.Suspension_Object;
         Commands            : Natural := 0;
         Pause_Count         : Natural := 0;
         Resume_Start        : Natural := 0;
         --  Commands queued when the first resume plan was requested. The resume slew follows that plan.
         Request_Count       : Natural := 0;
         --  Commands queued when the pause or reset was requested during the resume slew.
         Stop_Count          : Natural := 0;
         --  Commands queued at the first safe stop after that request.
         Last_Pos            : Position := [others => 0.0 * mm];
         Last_Step           : Length := 0.0 * mm;
         Step_Before_Last    : Length := 0.0 * mm;
         Third_Last_Step     : Length := 0.0 * mm;
         Last_Safe           : Boolean := False;
         Pause_Second_Diff   : Length := 0.0 * mm;
         Pause_Third_Diff    : Length := 0.0 * mm;
         --  The largest second and third differences of the steps during the first pause, from full speed.
         Request_Second_Diff : Length := 0.0 * mm;
         Request_Third_Diff  : Length := 0.0 * mm;
         --  The same from the request to the stop that follows it.
         Timed_Out           : Boolean := False;
         Runners_Stopped     : Boolean := False;

         protected Completion is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Completion;

         protected body Completion is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Completion;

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
            pragma Unreferenced (Motor_Pos, Index, Vel_Ratio);
            Step        : constant Length := Pos (X_Axis) - Last_Pos (X_Axis);
            Second_Diff : constant Length := abs (Step - 2.0 * Last_Step + Step_Before_Last);
            Third_Diff  : constant Length := abs (Step - 3.0 * Last_Step + 3.0 * Step_Before_Last - Third_Last_Step);
         begin
            Commands := @ + 1;

            if Commands > First_Pause_At + 3 and then Pause_Count = 0 then
               --  The differences only look at steps of the cruise and the pause that follows it.
               Pause_Second_Diff := Length'Max (Pause_Second_Diff, Second_Diff);
               Pause_Third_Diff := Length'Max (Pause_Third_Diff, Third_Diff);
            end if;

            if Request_Count > 0 and then Stop_Count = 0 then
               Request_Second_Diff := Length'Max (Request_Second_Diff, Second_Diff);
               Request_Third_Diff := Length'Max (Request_Third_Diff, Third_Diff);

               if Safe_Stop_After then
                  Stop_Count := Commands;
               elsif Reset_Instead then
                  --  Pace commands like hardware, so the resetter's request lands within a few ticks.
                  delay 0.001;
               end if;
            end if;

            Last_Pos := Pos;
            Third_Last_Step := Step_Before_Last;
            Step_Before_Last := Last_Step;
            Last_Step := Step;
            Last_Safe := Safe_Stop_After;

            if Resume_Start > 0 and then Request_Count = 0 and then Commands = Resume_Start + Request_After_Resume then
               Request_Count := Commands;
               if Reset_Instead then
                  Ada.Synchronous_Task_Control.Set_True (Reset_Gate);
               else
                  Request_Pause.all;
               end if;
            elsif Pause_Count = 0 and then Commands = First_Pause_At then
               Request_Pause.all;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Completion.Finish;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Pause_Count := @ + 1;
            Pause_Planner.Enqueue_Flush_And_Reset_Position (False, Pos, Ignore_Bounds => True);
            Pause_Planner.Enqueue_Flush (True);
            Request_Resume.all;
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            if Resume_Start = 0 then
               Resume_Start := Commands;
            end if;
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Resume;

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

         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];

         task Resetter;
         task body Resetter is
         begin
            Ada.Synchronous_Task_Control.Suspend_Until_True (Reset_Gate);
            --  Reset waits for Runner to acknowledge, so it can not be called from Runner's own callbacks.
            Stepgen.Reset;
            Completion.Finish;
         end Resetter;

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            abort Resetter;
            if Timed_Out then
               --  A reset which the runner never acknowledges, as the reset test can find, would hang here instead of
               --  reporting the timeout.
               abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
               return;
            end if;
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;
      begin
         Request_Pause := Stepgen.Pause'Access;
         Request_Resume := Stepgen.Resume'Access;
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         Planner.Enqueue_Move (End_Pos, Feedrate, Ignore_Bounds => True);
         Planner.Enqueue_Flush (False);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Completion.Wait;
         or
            delay 30.0;
            Timed_Out := True;
         end select;
         Stop_Runners;

         T.Assert
           (not Timed_Out,
            "Timed out; commands="
            & Commands'Image
            & ", pauses="
            & Pause_Count'Image
            & ", resume start="
            & Resume_Start'Image
            & ", request="
            & Request_Count'Image
            & ", stop="
            & Stop_Count'Image);
         T.Assert
           (Request_Count > 0 and then Stop_Count > 0,
            "The request is made during the resume and motion then stops; request="
            & Request_Count'Image
            & ", stop="
            & Stop_Count'Image);
         T.Assert
           (Pause_Second_Diff > 0.0 * mm and then Pause_Third_Diff > 0.0 * mm,
            "The first pause slows from full speed; second difference="
            & Pause_Second_Diff'Image
            & ", third difference="
            & Pause_Third_Diff'Image);
         T.Assert
           (Pause_Second_Diff <= Accel_Limit and then Pause_Third_Diff <= Jerk_Limit,
            "The first pause keeps to the acceleration and jerk limits; second difference"
            & Pause_Second_Diff'Image
            & " against"
            & Accel_Limit'Image
            & ", third difference"
            & Pause_Third_Diff'Image
            & " against"
            & Jerk_Limit'Image);
         T.Assert
           (Request_Second_Diff <= Accel_Limit and then Request_Third_Diff <= Jerk_Limit,
            "Turning the resume back down keeps to the acceleration and jerk limits; second difference"
            & Request_Second_Diff'Image
            & " against"
            & Accel_Limit'Image
            & ", third difference"
            & Request_Third_Diff'Image
            & " against"
            & Jerk_Limit'Image);
         declare
            Took    : constant Integer := Stop_Count - Request_Count;
            Longest : constant Integer := Full + 3 * Transitions + 10;
            --  A request during a change of the speed scale's rate waits for it to end. The scale then slows to a stop
            --  if it was still rising, and goes down from there, which takes no longer than a pause from full speed.
         begin
            T.Assert
              (Took >= 1 and then Took <= Longest,
               (if Reset_Instead then "A reset" else "A pause")
               & Request_After_Resume'Image
               & " commands into the resume took"
               & Took'Image
               & " commands to stop, at most"
               & Longest'Image
               & " expected");
            if Reset_Instead then
               T.Assert (Pause_Count = 1 and then Last_Safe, "The reset ends at a safe stop without a second pause");
            else
               T.Assert
                 (Pause_Count = 2 and then Last_Pos = End_Pos,
                  "The second pause resumes and the move finishes; pauses="
                  & Pause_Count'Image
                  & ", last="
                  & Last_Pos'Image);
            end if;
         end;
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Check_Stop_During_Resume_Slew;

   procedure Test_Pause_During_Resume_Slew (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      --  A third of the way into the resume, while the speed scale rises at its top rate.
      Check_Stop_During_Resume_Slew (T, Reset_Instead => False, Request_At => 0.3);
   end Test_Pause_During_Resume_Slew;

   procedure Test_Pause_Late_In_Resume_Slew (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      --  Near the end of the resume, while the speed scale's rise slows to its end.
      Check_Stop_During_Resume_Slew (T, Reset_Instead => False, Request_At => 0.97);
   end Test_Pause_Late_In_Resume_Slew;

   procedure Test_Reset_During_Resume_Slew (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      --  A cancel just after the resume starts, while the speed scale's rise is still speeding up.
      Check_Stop_During_Resume_Slew (T, Reset_Instead => True, Request_At => 0.02);
   end Test_Reset_During_Resume_Slew;

   procedure Test_Sub_Tick_Segments (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick       : constant Time := 0.001 * s;
         Feedrate   : constant Velocity := 10.0 * mm / s;
         Short_Move : constant Length := 0.000_5 * mm;
         --  The planners' minimum segment time is a hundredth of the step generator's tick, so each short move is
         --  crossed in 50 us at full speed and most of them hold no command.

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
              Interpolation_Time                => Tick / 100.0,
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
              Interpolation_Time                => Tick / 100.0,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         Long_Ends     : constant array (1 .. 4) of Length := [10.0 * mm, 20.0 * mm, 30.0 * mm, 40.0 * mm];
         End_Pos       : constant Position := [X_Axis => Long_Ends (Long_Ends'Last), others => 0.0 * mm];
         Commands      : Natural := 0;
         Safe_Stops    : Natural := 0;
         Last_Pos      : Position := [others => 0.0 * mm];
         Last_Safe     : Boolean := False;
         Largest_Step  : Length := 0.0 * mm;
         Smallest_Step : Length := 0.0 * mm;
         Timed_Out     : Boolean := False;

         protected Completion is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Completion;

         protected body Completion is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Completion;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Index, Vel_Ratio);
         begin
            if Commands > 0 then
               Largest_Step := Length'Max (Largest_Step, Pos (X_Axis) - Last_Pos (X_Axis));
               Smallest_Step := Length'Min (Smallest_Step, Pos (X_Axis) - Last_Pos (X_Axis));
            end if;
            Commands := @ + 1;
            Last_Pos := Pos;
            Last_Safe := Safe_Stop_After;
            if Safe_Stop_After then
               Safe_Stops := @ + 1;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Completion.Finish;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;
         procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
         procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;
         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];

         Runners_Stopped : Boolean := False;

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;
      begin
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         --  Each short move continues the long move before it in a straight line, so the path never slows for them.
         for Long_End of Long_Ends loop
            Planner.Enqueue_Move ([X_Axis => Long_End, others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
            if Long_End /= Long_Ends (Long_Ends'Last) then
               Planner.Enqueue_Move
                 ([X_Axis => Long_End + Short_Move, others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
            end if;
         end loop;
         Planner.Enqueue_Flush (False);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Completion.Wait;
         or
            delay 30.0;
            Timed_Out := True;
         end select;
         Stop_Runners;

         T.Assert (not Timed_Out, "Timed out executing the block; commands=" & Commands'Image);
         T.Assert (Smallest_Step >= 0.0 * mm, "Commands never move backwards across segment boundaries");
         --  A tick of motion at the feedrate is the largest a command can move. Advancing the clock past a segment
         --  that held no command would move the next command two ticks along the path.
         T.Assert
           (Largest_Step <= 1.000_001 * Feedrate * Tick,
            "No command moves more than one tick of motion; largest step=" & Largest_Step'Image);
         T.Assert
           (Last_Pos = End_Pos and then Last_Safe and then Safe_Stops = 1,
            "The block ends with one safe stop at its exact end; last=" & Last_Pos'Image);
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Test_Sub_Tick_Segments;

   procedure Check_Dwell_Ending_On_A_Tick (T : in out Trendy_Test.Operation'Class; Shaped, Then_Move : Boolean) is
      --  With Then_Move, a move follows the dwell in the same block, so the dwell ends on a tick inside the block.
   begin
      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick      : constant Time := 0.000_05 * s;
         --  The simulator's tick. A stationary G4 S0.00005 there is one tick of dwell with no motion, so the clock's
         --  first step from zero lands exactly on the block's end.
         Feedrate  : constant Velocity := 10.0 * mm / s;
         Start_Pos : constant Position := [others => 0.0 * mm];
         Move_End  : constant Position := [X_Axis => 1.0 * mm, others => 0.0 * mm];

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
              Interpolation_Time                => Tick,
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
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         Commands   : Natural := 0;
         Safe_Stops : Natural := 0;
         Last_Safe  : Boolean := False;
         Moved      : Boolean := False;
         Standstill : Natural := 0;
         --  Commands at Start_Pos before the first one elsewhere.
         Finish_Pos : Position := [others => 0.0 * mm];
         Timed_Out  : Boolean := False;

         Commands_At_Finish   : Natural := 0;
         Safe_Stops_At_Finish : Natural := 0;
         Last_Safe_At_Finish  : Boolean := False;
         --  The counts when Finish_Block runs, so that a command queued after it does not count towards the block.

         protected Completion is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Completion;

         protected body Completion is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Completion;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Index, Vel_Ratio);
         begin
            Commands := @ + 1;
            if Pos /= Start_Pos then
               Moved := True;
            elsif not Moved then
               Standstill := @ + 1;
            end if;
            Last_Safe := Safe_Stop_After;
            if Safe_Stop_After then
               Safe_Stops := @ + 1;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Motor_Pos, Index);
         begin
            Finish_Pos := Pos;
            Commands_At_Finish := Commands;
            Safe_Stops_At_Finish := Safe_Stops;
            Last_Safe_At_Finish := Last_Safe;
            Completion.Finish;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;
         procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
         procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;
         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Shapers   : constant Input_Shapers.Axial_Shaper_Parameters :=
           [X_Axis =>
              (if Shaped
               then
                 (Kind                         => Input_Shapers.Zero_Vibration,
                  Zero_Vibration_Frequency     => 50.0 * hertz,
                  Zero_Vibration_Damping_Ratio => 0.1,
                  Zero_Vibration_Deriviatives  => 1)
               else (Kind => Input_Shapers.No_Shaper)),
            others => (Kind => Input_Shapers.No_Shaper)];
         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            Axial_Shapers            => Shapers,
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];

         Extra_End_Steps   : constant Input_Shapers.Cycle_Count :=
           Input_Shapers.Shapers.Extra_End_Steps_Required (Input_Shapers.Shapers.Create (Shapers, Tick, Start_Pos));
         Expected_Commands : constant Natural := 2 + Natural (Input_Shapers.Cycle_Count'Max (0, Extra_End_Steps));
         --  One command at the dwell's start, then the stopped endpoint one tick later followed by the shaper drain.

         Runners_Stopped : Boolean := False;

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;
      begin
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         --  The dwell module's corner: the current position again, with the requested dwell after it.
         Planner.Enqueue_Move (Start_Pos, Feedrate, Dwell_After => Tick, Ignore_Bounds => True);
         if Then_Move then
            Planner.Enqueue_Move (Move_End, Feedrate, Ignore_Bounds => True);
         end if;
         Planner.Enqueue_Flush (False);
         Stepgen.Runner.Setup (False, Start_Pos, True);
         select
            Completion.Wait;
         or
            delay 30.0;
            Timed_Out := True;
         end select;
         Stop_Runners;

         T.Assert (not Timed_Out, "Timed out executing the dwell; commands=" & Commands'Image);
         if Then_Move then
            T.Assert (Finish_Pos = Move_End, "The block ends at the move's end; finish=" & Finish_Pos'Image);
            --  The command at the dwell's end is the move's first, at the move's start. Without advancing the clock
            --  past a command at a segment's end, the move would queue that instant again: a tick standing still.
            T.Assert
              (Standstill = 2,
               "The dwell's start and its end are each queued once before the move; standstill commands="
               & Standstill'Image);
         else
            T.Assert (Finish_Pos = Start_Pos, "The dwell block ends where it started; finish=" & Finish_Pos'Image);
            T.Assert (not Moved, "A stationary dwell never commands another position");
            T.Assert
              (Commands_At_Finish = Expected_Commands,
               "The dwell's start, its stopped endpoint and the shaper drain are queued before Finish_Block; commands="
               & Commands_At_Finish'Image
               & ", expected="
               & Expected_Commands'Image);
         end if;
         T.Assert
           (Last_Safe_At_Finish and then Safe_Stops_At_Finish = 1,
            "The block's last command is its only safe stop before Finish_Block; safe stops="
            & Safe_Stops_At_Finish'Image);
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Check_Dwell_Ending_On_A_Tick;

   procedure Test_Dwell_Ending_On_A_Tick (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      Check_Dwell_Ending_On_A_Tick (T, Shaped => False, Then_Move => False);
   end Test_Dwell_Ending_On_A_Tick;

   procedure Test_Shaped_Dwell_Ending_On_A_Tick (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      Check_Dwell_Ending_On_A_Tick (T, Shaped => True, Then_Move => False);
   end Test_Shaped_Dwell_Ending_On_A_Tick;

   procedure Test_Dwell_Ending_On_A_Tick_Before_A_Move (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;
      Check_Dwell_Ending_On_A_Tick (T, Shaped => False, Then_Move => True);
   end Test_Dwell_Ending_On_A_Tick_Before_A_Move;

   procedure Test_Pause_Waits_For_Pinned_Block (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Moving_Motor, Pinned_Motor);
         --  Both motors follow X, like delta towers in a Z move. The block pins one, like a single-tower back-off.
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick           : constant Time := 0.001 * s;
         Feedrate       : constant Velocity := 10.0 * mm / s;
         First_Pause_At : constant := 1_000;
         --  The block has about 4 s of motion left here, more than a pause slew uses.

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
              Interpolation_Time                => Tick,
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
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         End_Pos               : constant Position := [X_Axis => 50.0 * mm, others => 0.0 * mm];
         Request_Pause         : access procedure;
         Request_Resume        : access procedure;
         Hardware_Pos          : Motor_Position := [others => 0.0];
         --  What the hardware counts each motor at: the last command, or the last position reset.
         Largest_Jump          : Dimensionless := 0.0;
         Commands              : Natural := 0;
         Pause_Count           : Natural := 0;
         Pause_Pos             : Position := [others => 0.0 * mm];
         Block_Finished        : Boolean := False;
         Finished_Before_Pause : Boolean := False;
         Resuming              : Boolean := False;
         Resume_Finished       : Boolean := False;
         Timed_Out             : Boolean := False;
         Runners_Stopped       : Boolean := False;

         protected Completion is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Completion;

         protected body Completion is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Completion;

         procedure Check_Completion is
         begin
            if Block_Finished and then Resume_Finished then
               Completion.Finish;
            end if;
         end Check_Completion;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [others => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Pos, Index, Safe_Stop_After, Vel_Ratio);
         begin
            for Motor in Motor_Name loop
               Largest_Jump := Dimensionless'Max (Largest_Jump, abs (Motor_Pos (Motor) - Hardware_Pos (Motor)));
            end loop;
            Hardware_Pos := Motor_Pos;

            Commands := @ + 1;
            if Commands = First_Pause_At then
               Request_Pause.all;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Index);
         begin
            Hardware_Pos := Motor_Pos;
            Block_Finished := True;
            Finished_Before_Pause := Pause_Count = 0;
            Check_Completion;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is
            pragma Unreferenced (Pos, Index);
         begin
            Hardware_Pos := Motor_Pos;
            if Resuming and then Data then
               Resume_Finished := True;
               Check_Completion;
            end if;
         end Finish_Pause_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Index);
         begin
            Pause_Count := @ + 1;
            Pause_Pos := Pos;
            Pause_Planner.Enqueue_Flush_And_Reset_Position (False, Pos, Ignore_Bounds => True);
            Pause_Planner.Enqueue_Flush (True);
            Request_Resume.all;
         end Handle_Pause;

         procedure Handle_Resume (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            Resuming := True;
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Resume;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Transform);
         begin
            return Data and then Motor = Pinned_Motor;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;
         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [others => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;
      begin
         Request_Pause := Stepgen.Pause'Access;
         Request_Resume := Stepgen.Resume'Access;
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         Planner.Enqueue_Move (End_Pos, Feedrate, Ignore_Bounds => True);
         Planner.Enqueue_Flush (True);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Completion.Wait;
         or
            delay 30.0;
            Timed_Out := True;
         end select;
         Stop_Runners;

         T.Assert
           (not Timed_Out,
            "Timed out; commands="
            & Commands'Image
            & ", pauses="
            & Pause_Count'Image
            & ", block finished="
            & Block_Finished'Image
            & ", resume finished="
            & Resume_Finished'Image);
         T.Assert
           (Pause_Count = 1 and then Finished_Before_Pause and then Pause_Pos = End_Pos,
            "A pause requested during a block with a pinned motor waits for the block to finish; pauses="
            & Pause_Count'Image
            & ", finished first="
            & Finished_Before_Pause'Image
            & ", pause position="
            & Pause_Pos'Image);
         T.Assert
           (Largest_Jump <= 1.000_001 * Feedrate * Tick / mm,
            "No motor moves more than one tick of motion from where the hardware counts it; largest jump="
            & Largest_Jump'Image);
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Test_Pause_Waits_For_Pinned_Block;

   procedure Test_Halt_Stops_Pinned_Block (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      declare
         type Motor_Name is (Moving_Motor, Pinned_Motor);
         --  As in Test_Pause_Waits_For_Pinned_Block.
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick           : constant Time := 0.001 * s;
         Feedrate       : constant Velocity := 10.0 * mm / s;
         Halt_At        : constant := 1_000;
         --  The block has about 4 s of motion left here, more than a pause slew uses.
         Block_Commands : constant := 5_000;
         --  The whole 50 mm block takes more commands than this.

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
              Interpolation_Time                => Tick,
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
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         End_Pos         : constant Position := [X_Axis => 50.0 * mm, others => 0.0 * mm];
         Hardware_Pos    : Motor_Position := [others => 0.0];
         --  What the hardware counts each motor at: the last command, or the last position reset.
         Largest_Jump    : Dimensionless := 0.0;
         Commands        : Natural := 0;
         Block_Finished  : Boolean := False;
         Pause_Count     : Natural := 0;
         Last_Safe_Stop  : Boolean := False;
         Idle_Wait_Index : Command_Index := 0;
         Last_Index      : Command_Index := 0;
         Runners_Stopped : Boolean := False;

         protected Halt_Gate is
            procedure Open;
            entry Wait;
         private
            Is_Open : Boolean := False;
         end Halt_Gate;

         protected body Halt_Gate is
            procedure Open is
            begin
               Is_Open := True;
            end Open;

            entry Wait when Is_Open is
            begin
               null;
            end Wait;
         end Halt_Gate;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [others => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Pos, Vel_Ratio);
         begin
            for Motor in Motor_Name loop
               Largest_Jump := Dimensionless'Max (Largest_Jump, abs (Motor_Pos (Motor) - Hardware_Pos (Motor)));
            end loop;
            Hardware_Pos := Motor_Pos;
            Last_Safe_Stop := Safe_Stop_After;
            Last_Index := Index;

            Commands := @ + 1;
            if Commands = Halt_At then
               Halt_Gate.Open;
               --  Like a full hardware queue, so the halt is requested while this command is stuck.
               delay 0.2;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Index);
         begin
            Hardware_Pos := Motor_Pos;
            Block_Finished := True;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is
            pragma Unreferenced (Data, Pos, Index);
         begin
            Hardware_Pos := Motor_Pos;
         end Finish_Pause_Block;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is
            pragma Unreferenced (Pos, Index);
         begin
            --  A halt does not run the pause plan.
            Pause_Count := @ + 1;
            Pause_Planner.Enqueue_Flush (True);
         end Handle_Pause;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean is (True);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Transform);
         begin
            return Data and then Motor = Pinned_Motor;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Check_Loop_Move (Data : Boolean; Repeated_Step : Length) is null;
         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         procedure Wait_Until_Idle (Index : Command_Index) is
         begin
            Idle_Wait_Index := Index;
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
              Handle_Resume                => Handle_Pause,
              Cancellation_Is_Active       => Not_Cancelling,
              Wait_Until_Idle              => Wait_Until_Idle,
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [others => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];

         Idle_Confirmed : Boolean := False;
         Halt_Index     : Command_Index := 0;
         Halt_Returned  : Boolean := False;

         procedure Stop_Runners is
         begin
            if Runners_Stopped then
               return;
            end if;
            Runners_Stopped := True;
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
         end Stop_Runners;
      begin
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         Planner.Enqueue_Move (End_Pos, Feedrate, Ignore_Bounds => True);
         Planner.Enqueue_Flush (True);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Halt_Gate.Wait;
            select
               delay 30.0;
            then abort
               Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);
               Halt_Returned := True;
            end select;
         or
            delay 30.0;
         end select;
         Stop_Runners;

         T.Assert
           (Halt_Returned and then Idle_Confirmed,
            "A halt during a block with a pinned motor is confirmed; commands=" & Commands'Image);
         T.Assert
           (not Block_Finished and then Commands < Block_Commands and then Pause_Count = 0,
            "A halt does not wait for a block with a pinned motor to finish; commands="
            & Commands'Image
            & ", block finished="
            & Block_Finished'Image);
         T.Assert
           (Last_Safe_Stop and then Halt_Index = Last_Index and then Idle_Wait_Index = Last_Index,
            "A halt stops on a safe stop and waits for it to execute");
         T.Assert
           (Largest_Jump <= 1.000_001 * Feedrate * Tick / mm,
            "No motor moves more than one tick of motion from where the hardware counts it; largest jump="
            & Largest_Jump'Image);
      exception
         when others =>
            Stop_Runners;
            raise;
      end;
   end Test_Halt_Stops_Pinned_Block;

   type Live_Scale_Change is record
      At_Command : Positive;
      Scale      : Dimensionless;
   end record;
   --  Set the live feedrate scale to Scale once At_Command commands have been queued.

   type Live_Scale_Changes is array (Positive range <>) of Live_Scale_Change;

   No_Live_Scale_Changes : constant Live_Scale_Changes (1 .. 0) := [others => (1, 1.0)];

   type Probe_Commands is array (Positive range <>) of Positive;

   No_Probes : constant Probe_Commands (1 .. 0) := [others => 1];

   Maximum_Probes : constant := 5;

   type Probe_Steps is array (1 .. Maximum_Probes) of Length;

   type Live_Scale_Result is record
      Commands            : Natural := 0;
      Final_X             : Length := 0.0 * mm;
      Final_E             : Length := 0.0 * mm;
      --  Where the last queued command put X and E.
      Largest_Step_Change : Length := 0.0 * mm;
      --  The largest change in X step between two commands, from the first change to Step_Change_Window commands
      --  later, while the move cruises.
      Steps               : Probe_Steps := [others => 0.0 * mm];
      --  The X step of each probed command.
      Timed_Out           : Boolean := False;
   end record;

   Step_Change_Window : constant := 7_000;

   type Live_Scale_Result_Array is array (Positive range <>) of Live_Scale_Result;

   procedure Run_Live_Scale_Move
     (Feed_Scale : Dimensionless;
      Flow_Scale : Dimensionless;
      Use_Live   : Boolean;
      Changes    : Live_Scale_Changes;
      Probes     : Probe_Commands;
      Result     : out Live_Scale_Result)
   with Pre => Probes'Length <= Maximum_Probes;
   --  Move X by 100 mm and E by 10 mm at 10 mm/s with the live scales set to Feed_Scale and Flow_Scale before the run
   --  starts, and Block_Uses_Live_Scales returning Use_Live. Make each of Changes, in order, and record the X step of
   --  each of Probes.

   procedure Run_Live_Scale_Move
     (Feed_Scale : Dimensionless;
      Flow_Scale : Dimensionless;
      Use_Live   : Boolean;
      Changes    : Live_Scale_Changes;
      Probes     : Probe_Commands;
      Result     : out Live_Scale_Result)
   is
      type Motor_Name is (X_Motor, E_Motor);
      type Motor_Position is array (Motor_Name) of Dimensionless;
      type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
      type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

      Tick     : constant Time := 0.001 * s;
      Feedrate : constant Velocity := 10.0 * mm / s;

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
           Interpolation_Time                => Tick,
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
           Interpolation_Time                => Tick,
           Max_Corners                       => 10,
           Max_Corners_Extra_Data_Count      => 10,
           Max_Corners_Extra_Data_Storage    => 1_024,
           Input_Queue_Length                => 10,
           Allow_Blended_Entry               => Block_Allows_Blended_Entry);

      End_Pos   : constant Position := [X_Axis => 100.0 * mm, E_Axis => 10.0 * mm, others => 0.0 * mm];
      Last_Pos  : Position := [others => 0.0 * mm];
      Last_Step : Length := 0.0 * mm;
      Set_Feed  : access procedure (Scale : Dimensionless);

      protected Completion is
         procedure Finish;
         entry Wait;
      private
         Done : Boolean := False;
      end Completion;

      protected body Completion is
         procedure Finish is
         begin
            Done := True;
         end Finish;

         entry Wait when Done is
         begin
            null;
         end Wait;
      end Completion;

      function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
         pragma Unreferenced (Transform);
      begin
         return (Motor = X_Motor and then Axis = X_Axis) or else (Motor = E_Motor and then Axis = E_Axis);
      end Affects_Axis;

      procedure Enqueue_Command
        (Pos             : Position;
         Motor_Pos       : Motor_Position;
         Index           : Command_Index;
         Safe_Stop_After : Boolean;
         Vel_Ratio       : Dimensionless)
      is
         pragma Unreferenced (Motor_Pos, Index, Safe_Stop_After, Vel_Ratio);
         Step : constant Length := Pos (X_Axis) - Last_Pos (X_Axis);
      begin
         Result.Commands := @ + 1;
         if Changes'Length > 0
           and then Result.Commands > Changes (Changes'First).At_Command
           and then Result.Commands <= Changes (Changes'First).At_Command + Step_Change_Window
         then
            Result.Largest_Step_Change := Length'Max (Result.Largest_Step_Change, abs (Step - Last_Step));
         end if;
         for I in Probes'Range loop
            if Result.Commands = Probes (I) then
               Result.Steps (I - Probes'First + 1) := Step;
            end if;
         end loop;
         for Change of Changes loop
            if Result.Commands = Change.At_Command then
               Set_Feed.all (Change.Scale);
            end if;
         end loop;

         Last_Pos := Pos;
         Last_Step := Step;
      end Enqueue_Command;

      function Extrusion_Is_Allowed return Boolean
      is (True);

      procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
         pragma Unreferenced (Data, Pos, Motor_Pos, Index);
      begin
         Completion.Finish;
      end Finish_Block;

      procedure Finish_Pause_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
      is null;

      procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
      procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;

      function Is_Pause_Plan_Done (Data : Boolean) return Boolean
      is (Data);

      function Live_Scales (Data : Boolean with Unreferenced) return Boolean
      is (Use_Live);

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
         return [X_Motor => Pos (X_Axis) / mm, E_Motor => Pos (E_Axis) / mm];
      end To_Motor;

      procedure Wait_Until_Idle (Index : Command_Index) is null;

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
           Interpolation_Time           => Tick,
           Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

      Params    : constant Motion_Planner.Kinematic_Parameters :=
        (Tangential_Velocity_Max  => Feedrate,
         Axial_Velocity_Maxes     => [others => Feedrate],
         Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
         Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
         Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
         Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
         others                   => <>);
      Motor_Map : constant Motor_Position_Map :=
        [for Axis in Axis_Name =>
           [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm),
            E_Motor => (if Axis = E_Axis then 1.0 / mm else 0.0 / mm)]];
   begin
      Result := (others => <>);
      Set_Feed := Stepgen.Set_Live_Feedrate_Scale'Access;
      Stepgen.Set_Live_Feedrate_Scale (Feed_Scale);
      Stepgen.Set_Live_Flow_Scale (Flow_Scale);
      Planner.Runner.Setup (Params, Motor_Map);
      Pause_Planner.Runner.Setup (Params, Motor_Map);
      Planner.Enqueue_Move (End_Pos, Feedrate, Ignore_Bounds => True);
      Planner.Enqueue_Flush (False);
      Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
      select
         Completion.Wait;
      or
         delay 60.0;
         Result.Timed_Out := True;
      end select;

      Stepgen.Reset;
      Planner.Reset;
      Pause_Planner.Reset;
      abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;

      Result.Final_X := Last_Pos (X_Axis);
      Result.Final_E := Last_Pos (E_Axis);
   end Run_Live_Scale_Move;

   procedure Test_Live_Scales (T : in out Trendy_Test.Operation'Class) is
      Plain     : Live_Scale_Result;
      Slow      : Live_Scale_Result;
      Thin      : Live_Scale_Result;
      Unscaled  : Live_Scale_Result;
      Slowed    : Live_Scale_Result;
      Tolerance : constant Length := 1.0E-9 * mm;
      Full_Step : Length;
      --  How far X moves per command while cruising at full speed, measured before the first change.
      Step_Room : constant Length :=
        (1.0 + Live_Scale_Slews.Default_Overshoot) * 1.002 * 100.0 * mm / s**2 * (0.001 * s)**2;
      --  The largest change of the X step from one command to the next that X's acceleration limit of 100 mm/s^2
      --  allows, with room for Live_Scale_Slews.Default_Overshoot and for the steps being a tick apart.
   begin
      T.Register;

      Run_Live_Scale_Move (1.0, 1.0, True, No_Live_Scale_Changes, No_Probes, Plain);
      Run_Live_Scale_Move (0.5, 1.0, True, No_Live_Scale_Changes, No_Probes, Slow);
      Run_Live_Scale_Move (1.0, 0.5, True, No_Live_Scale_Changes, No_Probes, Thin);
      Run_Live_Scale_Move (0.5, 0.5, False, No_Live_Scale_Changes, No_Probes, Unscaled);
      --  Three changes in quick succession during the cruise. A pause from full speed takes about 640 commands here,
      --  and each change is taken up as it comes, so the scale goes on to the last value set and settles there.
      Run_Live_Scale_Move
        (1.0, 1.0, True, [(2_000, 0.5), (2_100, 0.8), (2_200, 0.3)], [2_001, 3_500, 1_500], Slowed);
      Full_Step := Slowed.Steps (3);

      for R of Live_Scale_Result_Array'[Plain, Slow, Thin, Unscaled, Slowed] loop
         T.Assert (not R.Timed_Out, "Timed out after" & R.Commands'Image & " commands");
         T.Assert (abs (R.Final_X - 100.0 * mm) <= Tolerance, "Every run ends at X 100 mm");
      end loop;

      T.Assert
        (Slow.Commands > 19 * Plain.Commands / 10 and then Slow.Commands < 21 * Plain.Commands / 10,
         "Half the feedrate takes twice the commands; plain" & Plain.Commands'Image & ", slow" & Slow.Commands'Image);
      T.Assert (abs (Slow.Final_E - 10.0 * mm) <= Tolerance, "The feedrate scale leaves E alone");

      T.Assert (Thin.Commands = Plain.Commands, "The flow scale leaves the timing alone");
      T.Assert
        (abs (Thin.Final_E - 5.0 * mm) <= Tolerance,
         "Half the flow moves E half as far; E ended at" & Dimensionless'Image (Thin.Final_E / mm));

      T.Assert
        (Unscaled.Commands = Plain.Commands and then Unscaled.Final_E = Plain.Final_E,
         "A run that Block_Uses_Live_Scales excludes is not scaled");

      T.Assert
        (abs (Slowed.Steps (1) - Full_Step) <= 1.0E-6 * mm,
         "The scale starts to move smoothly from full speed; step" & Dimensionless'Image (Slowed.Steps (1) / mm));
      T.Assert
        (abs (Slowed.Steps (2) - 0.3 * Full_Step) <= 1.0E-9 * mm,
         "The scale settles at the last value set; step" & Dimensionless'Image (Slowed.Steps (2) / mm));
      T.Assert
        (Slowed.Largest_Step_Change > 0.0 * mm and then Slowed.Largest_Step_Change <= Step_Room,
         "Changes made in quick succession move the scale within X's acceleration limit; largest step change"
         & Dimensionless'Image (Slowed.Largest_Step_Change / mm)
         & " mm");
   end Test_Live_Scales;

   type Bounded_Slew_Result is record
      Commands             : Natural := 0;
      Final                : Position := [others => 0.0 * mm];
      --  Where the last queued command put each axis.
      Largest_Acceleration : Axial_Accelerations := [others => 0.0 * mm / s**2];
      --  The largest second difference of each axis's commanded position over a tick squared.
      Probe_Step           : Position_Offset := [others => 0.0 * mm];
      --  How far each axis moved in the probed command.
      Full_Step            : Position_Offset := [others => 0.0 * mm];
      --  How far each axis moved in the command at which the scale was changed.
      Timed_Out            : Boolean := False;
   end record;

   procedure Run_Bounded_Slew_Move
     (Configured   : Motion_Planner.Kinematic_Parameters;
      Maximum_Flow : Dimensionless;
      End_Pos      : Position;
      Feedrate     : Velocity;
      Flow_Scale   : Dimensionless;
      Change_At    : Positive;
      Change_Feed  : Boolean;
      New_Scale    : Dimensionless;
      Probe_At     : Positive;
      Result       : out Bounded_Slew_Result)
   with Pre => Probe_At > Change_At;
   --  Move from the origin to End_Pos at Feedrate, planned as the controller plans live-scaled motion for the
   --  Configured limits and Maximum_Flow, with the live flow scale at Flow_Scale. Once Change_At commands have been
   --  queued, set the live feedrate scale, if Change_Feed, or else the flow scale, to New_Scale.

   procedure Run_Bounded_Slew_Move
     (Configured   : Motion_Planner.Kinematic_Parameters;
      Maximum_Flow : Dimensionless;
      End_Pos      : Position;
      Feedrate     : Velocity;
      Flow_Scale   : Dimensionless;
      Change_At    : Positive;
      Change_Feed  : Boolean;
      New_Scale    : Dimensionless;
      Probe_At     : Positive;
      Result       : out Bounded_Slew_Result)
   is
      type Motor_Name is (X_Motor, E_Motor);
      type Motor_Position is array (Motor_Name) of Dimensionless;
      type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
      type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

      Tick : constant Time := 0.001 * s;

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
           Interpolation_Time                => Tick,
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
           Interpolation_Time                => Tick,
           Max_Corners                       => 10,
           Max_Corners_Extra_Data_Count      => 10,
           Max_Corners_Extra_Data_Storage    => 1_024,
           Input_Queue_Length                => 10,
           Allow_Blended_Entry               => Block_Allows_Blended_Entry);

      Last_Pos    : Position := [others => 0.0 * mm];
      Before_Last : Position := [others => 0.0 * mm];
      Set_Scale   : access procedure (Scale : Dimensionless);

      protected Completion is
         procedure Finish;
         entry Wait;
      private
         Done : Boolean := False;
      end Completion;

      protected body Completion is
         procedure Finish is
         begin
            Done := True;
         end Finish;

         entry Wait when Done is
         begin
            null;
         end Wait;
      end Completion;

      function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
         pragma Unreferenced (Transform);
      begin
         return (Motor = X_Motor and then Axis = X_Axis) or else (Motor = E_Motor and then Axis = E_Axis);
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
         Result.Commands := @ + 1;
         for Axis in Axis_Name loop
            Result.Largest_Acceleration (Axis) :=
              Acceleration'Max
                (Result.Largest_Acceleration (Axis),
                 abs (Pos (Axis) - 2.0 * Last_Pos (Axis) + Before_Last (Axis)) / Tick**2);
         end loop;
         if Result.Commands = Change_At then
            Result.Full_Step := Pos - Last_Pos;
            Set_Scale.all (New_Scale);
         elsif Result.Commands = Probe_At then
            Result.Probe_Step := Pos - Last_Pos;
         end if;

         Before_Last := Last_Pos;
         Last_Pos := Pos;
      end Enqueue_Command;

      function Extrusion_Is_Allowed return Boolean
      is (True);

      procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
         pragma Unreferenced (Data, Pos, Motor_Pos, Index);
      begin
         Completion.Finish;
      end Finish_Block;

      procedure Finish_Pause_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
      is null;

      procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
      procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;

      function Is_Pause_Plan_Done (Data : Boolean) return Boolean
      is (Data);

      function Live_Scales (Data : Boolean with Unreferenced) return Boolean
      is (True);

      function Flow_Room return Dimensionless
      is (Maximum_Flow);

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
         return [X_Motor => Pos (X_Axis) / mm, E_Motor => Pos (E_Axis) / mm];
      end To_Motor;

      procedure Wait_Until_Idle (Index : Command_Index) is null;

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
           Maximum_Live_Flow_Scale      => Flow_Room,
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
           Interpolation_Time           => Tick,
           Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

      Motor_Map : constant Motor_Position_Map :=
        [for Axis in Axis_Name =>
           [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm),
            E_Motor => (if Axis = E_Axis then 1.0 / mm else 0.0 / mm)]];
   begin
      Result := (others => <>);
      Set_Scale :=
        (if Change_Feed then Stepgen.Set_Live_Feedrate_Scale'Access else Stepgen.Set_Live_Flow_Scale'Access);
      Stepgen.Set_Live_Feedrate_Scale (1.0);
      Stepgen.Set_Live_Flow_Scale (Flow_Scale);
      Planner.Runner.Setup (Configured, Motor_Map);
      Pause_Planner.Runner.Setup (Configured, Motor_Map);
      Planner.Enqueue_Move (End_Pos, Feedrate, Ignore_Bounds => True);
      Planner.Enqueue_Flush (False);
      Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
      select
         Completion.Wait;
      or
         delay 120.0;
         Result.Timed_Out := True;
      end select;

      Stepgen.Reset;
      Planner.Reset;
      Pause_Planner.Reset;
      abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;

      Result.Final := Last_Pos;
   end Run_Bounded_Slew_Move;

   procedure Test_Live_Scale_Slews_Keep_To_Limits (T : in out Trendy_Test.Operation'Class) is
      Weak_E : constant Motion_Planner.Kinematic_Parameters :=
        (Tangential_Velocity_Max  => 10.0 * mm / s,
         Axial_Velocity_Maxes     => [E_Axis => 13.0 * mm / s, others => 10.0 * mm / s],
         Axial_Acceleration_Maxes => [E_Axis => 10.0 * mm / s**2, others => 100.0 * mm / s**2],
         Axial_Jerk_Maxes         => [E_Axis => 1_000.0 * mm / s**3, others => 10_000.0 * mm / s**3],
         Axial_Snap_Maxes         => [E_Axis => 1.0E6 * mm / s**4, others => 1.0E7 * mm / s**4],
         Axial_Crackle_Maxes      => [E_Axis => 1.0E10 * mm / s**5, others => 1.0E11 * mm / s**5],
         others                   => <>);
      --  The extruder of the review that this was found in, planned at these limits, which 130 % flow takes E 1.3 times
      --  over. A flow change from 10 % to 130 % over 3 s, at a constant 10 mm/s, added 20 mm/s**2 at its middle. The
      --  Kinematics module would reject these limits, as the change takes about 12 s and a pause about 8 s, but the
      --  step generator keeps to them all the same.
      Weak_X : constant Motion_Planner.Kinematic_Parameters :=
        (Tangential_Velocity_Max  => 10.0 * mm / s,
         Axial_Velocity_Maxes     => [others => 10.0 * mm / s],
         Axial_Acceleration_Maxes => [others => 2.0 * mm / s**2],
         Axial_Jerk_Maxes         => [others => 200.0 * mm / s**3],
         Axial_Snap_Maxes         => [others => 2.0E5 * mm / s**4],
         Axial_Crackle_Maxes      => [others => 2.0E9 * mm / s**5],
         others                   => <>);
      --  An axis that takes 5 s to reach its top speed, which the Kinematics module would also reject. A feedrate
      --  change from 100 % to 50 % over 3 s, at 10 mm/s, added about 8 mm/s**2 at its middle.
      Room   : constant := (1.0 + Live_Scale_Slews.Default_Overshoot) * 1.000_1;
      --  For the overshoot, and the commanded positions being samples, a tick apart, of the motion that the bounds
      --  are for.
      Flow   : Bounded_Slew_Result;
      Slowed : Bounded_Slew_Result;
   begin
      T.Register;

      Run_Bounded_Slew_Move
        (Configured   => Weak_E,
         Maximum_Flow => 1.3,
         End_Pos      => [E_Axis => 400.0 * mm, others => 0.0 * mm],
         Feedrate     => 10.0 * mm / s,
         Flow_Scale   => 0.1,
         Change_At    => 3_000,
         Change_Feed  => False,
         New_Scale    => 1.3,
         Probe_At     => 6_000,
         Result       => Flow);
      Run_Bounded_Slew_Move
        (Configured   => Weak_X,
         Maximum_Flow => 1.3,
         End_Pos      => [X_Axis => 300.0 * mm, others => 0.0 * mm],
         Feedrate     => 10.0 * mm / s,
         Flow_Scale   => 1.0,
         Change_At    => 6_000,
         Change_Feed  => True,
         New_Scale    => 0.5,
         Probe_At     => 9_000,
         Result       => Slowed);

      T.Assert (not Flow.Timed_Out and then not Slowed.Timed_Out, "Both moves finish");

      T.Assert
        (Flow.Largest_Acceleration (E_Axis) <= Room * 1.3 * Weak_E.Axial_Acceleration_Maxes (E_Axis),
         "A flow change from 10 % to 130 % keeps E within 130 % of its acceleration limit; largest"
         & Dimensionless'Image (Flow.Largest_Acceleration (E_Axis) / (mm / s**2))
         & " mm/s**2");
      --  E is planned at its limits, so at 130 % flow the stop decelerates E at 130 % of its limit.
      T.Assert
        (Flow.Largest_Acceleration (E_Axis) >= 0.99 * 1.3 * Weak_E.Axial_Acceleration_Maxes (E_Axis),
         "The flow reaches 130 % before the stop, which then decelerates E at 130 % of its limit; largest"
         & Dimensionless'Image (Flow.Largest_Acceleration (E_Axis) / (mm / s**2))
         & " mm/s**2");
      --  The extruder takes 1.3 s to reach its top speed, so the change takes about 12 s. A 3 s change would have
      --  reached 13 times the step at 10 % flow by then.
      T.Assert
        (Flow.Probe_Step (E_Axis) < 12.9 * Flow.Full_Step (E_Axis),
         "The flow change takes longer than 3 s on this extruder; three seconds in, E moves"
         & Dimensionless'Image (Flow.Probe_Step (E_Axis) / Flow.Full_Step (E_Axis))
         & " times as far a command as at 10 %");
      --  About 25 mm of E at 10 %, 119 mm over the change, at about 105 % on average, and the last 256 mm at 130 %:
      --  about 460 mm.
      T.Assert
        (Flow.Final (E_Axis) > 440.0 * mm and then Flow.Final (E_Axis) < 490.0 * mm,
         "The flow change finishes well before the move ends; E ended at"
         & Dimensionless'Image (Flow.Final (E_Axis) / mm));

      T.Assert
        (Slowed.Largest_Acceleration (X_Axis) <= Room * Weak_X.Axial_Acceleration_Maxes (X_Axis),
         "A feedrate change from 100 % to 50 % keeps X within its acceleration limit; largest"
         & Dimensionless'Image (Slowed.Largest_Acceleration (X_Axis) / (mm / s**2))
         & " mm/s**2");
      T.Assert
        (Slowed.Probe_Step (X_Axis) > 0.9 * Slowed.Full_Step (X_Axis),
         "The feedrate change takes longer than 3 s on this axis; three seconds in, X moves"
         & Dimensionless'Image (Slowed.Probe_Step (X_Axis) / Slowed.Full_Step (X_Axis))
         & " times as far a command as before it");
      T.Assert (abs (Slowed.Final (X_Axis) - 300.0 * mm) <= 1.0E-9 * mm, "The slowed move still ends at X 300 mm");
   end Test_Live_Scale_Slews_Keep_To_Limits;

   procedure Test_Lowered_Homing_Speed (T : in out Trendy_Test.Operation'Class) is
   begin
      --  Set up after Register, which ends the first call, so that no task outlives that call.
      T.Register;

      declare
         type Motor_Name is (X_Motor);
         type Motor_Position is array (Motor_Name) of Dimensionless;
         type Motor_Position_Map is array (Axis_Name, Motor_Name) of Curvature;
         type Motor_Delta_Limits is array (Motor_Name) of Dimensionless;

         Tick           : constant Time := 0.001 * s;
         Feedrate       : constant Velocity := 50.0 * mm / s;
         Overtravel     : constant Length := 1.0 * mm;
         Maximum_Travel : constant Length := 400.0 * mm;
         --  The homing defaults. At the default 100 mm/s**2, a 1 mm pass is far too short to reach 50 mm/s and stop
         --  again.
         Long_Travel    : constant Length := 1.0E8 * mm;
         --  A maximum travel that homing's validation accepts, as at 50 mm/s it needs 2_000_000_002 repetitions, but
         --  that the pass as planned, at under half that speed, needs over four billion for.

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
              Interpolation_Time                => Tick,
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
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         Loop_Setups       : Natural := 0;
         Repeated_Step     : Length := 0.0 * mm;
         Loop_Checks       : Natural := 0;
         Checked_Step      : Length := 0.0 * mm;
         Commands_Queued   : Natural := 0;
         Commands_At_Check : Natural := Natural'Last;
         Blocks_Started    : Natural := 0;
         Blocks_Finished   : Natural := 0;
         Timed_Out         : Boolean := False;
         --  The worker writes these and the test reads them only after a rendezvous with it or a halt it acknowledged.

         protected type Signal is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Signal;

         protected body Signal is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Signal;

         Completion : Signal;
         Rejection  : Signal;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Check_Loop_Move (Data : Boolean; Step : Length) is
         begin
            Loop_Checks := @ + 1;
            Checked_Step := Step;
            Commands_At_Check := Commands_Queued;
            --  A pass flushed with True asks for Long_Travel, and is rejected as the controller rejects it.
            if Data then
               Rejection.Finish;
               if Module_Types.Loop_Repetitions (Long_Travel, Step) > Dimensionless (Loop_Move_Count'Last) then
                  raise Loop_Move_Rejected with "The pass needs more repetitions than the hardware allows.";
               end if;
            end if;
         end Check_Loop_Move;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Pos, Motor_Pos, Index, Safe_Stop_After, Vel_Ratio);
         begin
            Commands_Queued := @ + 1;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Blocks_Finished := @ + 1;
            Completion.Finish;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
         procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean
         is (False);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Step : Length) is
            pragma Unreferenced (Data);
         begin
            Loop_Setups := @ + 1;
            Repeated_Step := Step;
         end Setup_Loop_Move;

         procedure Start_Block (Data : Boolean; Index : Command_Index) is
            pragma Unreferenced (Data, Index);
         begin
            Blocks_Started := @ + 1;
         end Start_Block;

         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 100.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 10_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E7 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E11 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];
         Tail      : Position_Offset;

         Rejection_Timeout : Boolean := False;
         Runner_Survived   : Boolean;
         Idle_Confirmed    : Boolean;
         Halt_Index        : Command_Index;
      begin
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);

         --  First the same pass with Long_Travel, which the worker must reject before it queues anything. The move
         --  queued after it starts from the home position that the pass never reached, so it must not run either.
         Planner.Enqueue_Move ([X_Axis => Overtravel, others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
         Tail := Planner.Enqueue_Homing_Flush (True);
         Planner.Resolve_Homing_Position ([X_Axis => Overtravel, others => 0.0 * mm] + Tail);
         Planner.Enqueue_Move ([others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
         Planner.Enqueue_Flush (True);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Rejection.Wait;
         or
            delay 60.0;
            Rejection_Timeout := True;
         end select;
         --  Give a worker that does not stop at the check the time to queue commands or to terminate.
         delay 0.2;
         Runner_Survived := not Stepgen.Runner'Terminated;
         --  As the controller ends the run after the rejection: the halt must still confirm that the machine stopped.
         Stepgen.Soft_Halt (Idle_Confirmed, Halt_Index);

         --  Before the planner is reset, which the cleanup below may only do once until the next setup.
         T.Assert (not Rejection_Timeout, "The long homing move reached its loop-move check");
         T.Assert (Loop_Checks = 1, "The long homing move was checked once; checks:" & Loop_Checks'Image);
         T.Assert
           (Module_Types.Loop_Repetitions (Long_Travel, Feedrate * Tick) <= Dimensionless (Loop_Move_Count'Last),
            "The long homing move's count for its requested feedrate fits, so its configuration is accepted");
         T.Assert
           (Module_Types.Loop_Repetitions (Long_Travel, Checked_Step) > Dimensionless (Loop_Move_Count'Last),
            "The long homing move as planned needs too many repetitions; checked step"
            & Dimensionless'Image (Checked_Step / mm)
            & " mm");
         T.Assert (Runner_Survived, "The worker survived the rejected homing move");
         T.Assert
           (Commands_Queued = 0 and then Blocks_Started = 0,
            "The rejected homing move queued nothing; commands:"
            & Commands_Queued'Image
            & ", block starts:"
            & Blocks_Started'Image);
         T.Assert
           (Loop_Setups = 0 and then Blocks_Finished = 0,
            "The rejected homing move set up no loop and finished no block");
         T.Assert
           (Idle_Confirmed and then Halt_Index = 0,
            "The halt after the rejection confirmed idle at the stop before the move; last command:"
            & Halt_Index'Image);

         Planner.Reset;
         Loop_Checks := 0;
         Commands_Queued := 0;
         Commands_At_Check := Natural'Last;

         --  Then, on the same worker, the pass with Maximum_Travel runs.
         Planner.Runner.Setup (Params, Motor_Map);
         --  A fast homing pass: Overtravel towards the detector at the fast approach velocity, as a loop move.
         Planner.Enqueue_Move ([X_Axis => Overtravel, others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
         Tail := Planner.Enqueue_Homing_Flush (False);
         Planner.Resolve_Homing_Position ([X_Axis => Overtravel, others => 0.0 * mm] + Tail);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Completion.Wait;
         or
            delay 60.0;
            Timed_Out := True;
         end select;

         Stepgen.Reset;
         Planner.Reset;
         Pause_Planner.Reset;
         abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;

         T.Assert (not Timed_Out, "The homing move finished");
         T.Assert (Loop_Checks = 1, "The homing move was checked once; checks:" & Loop_Checks'Image);
         T.Assert (Commands_At_Check = 0, "The homing move was checked before any of its commands were queued");
         T.Assert
           (Checked_Step = Repeated_Step,
            "The check got the step that the loop command repeats; checked"
            & Dimensionless'Image (Checked_Step / mm)
            & " mm, repeated"
            & Dimensionless'Image (Repeated_Step / mm)
            & " mm");
         T.Assert (Loop_Setups = 1, "The homing move has one loop command; loop setups:" & Loop_Setups'Image);
         T.Assert
           (Repeated_Step > 0.0 * mm and then Repeated_Step < 0.5 * Feedrate * Tick,
            "The planner coasts the pass below half its requested feedrate; repeated step"
            & Dimensionless'Image (Repeated_Step / mm)
            & " mm");
         T.Assert
           (Module_Types.Loop_Repetitions (Maximum_Travel, Repeated_Step) * Repeated_Step >= Maximum_Travel,
            "The loop count for the repeated step lets the pass travel its whole maximum travel");
         T.Assert
           (Module_Types.Loop_Repetitions (Maximum_Travel, Feedrate * Tick) * Repeated_Step < 0.5 * Maximum_Travel,
            "A count for the requested feedrate would stop the pass short of its maximum travel");
      exception
         when others =>
            --  Runners left alive would keep this call from returning.
            Stepgen.Reset;
            Planner.Reset;
            Pause_Planner.Reset;
            abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
            raise;
      end;
   end Test_Lowered_Homing_Speed;

   procedure Test_Homing_Settle_Time (T : in out Trendy_Test.Operation'Class) is
      Tick      : constant Time := 0.001 * s;
      Min_Coast : constant Time := 0.005 * s;
      Feedrate  : constant Velocity := 20.0 * mm / s;

      type Pass_Result is record
         Finished       : Boolean := False;
         Loop_Setups    : Natural := 0;
         Repeated_Step  : Length := 0.0 * mm;
         Coast_Commands : Natural := 0;
         --  The commands that move as far as the loop command, which end with it.
         Ramp_Before    : Boolean := False;
         --  Whether a shorter command, on the ramp, comes before those.
      end record;

      type Pass_Results is array (Positive range <>) of Pass_Result;

      function Run_Pass (Settle_Time : Time; Overtravel : Length) return Pass_Result;
      --  Plan and run a homing pass of Overtravel at Feedrate with Settle_Time, and describe the commands up to its
      --  loop command.

      function Run_Pass (Settle_Time : Time; Overtravel : Length) return Pass_Result is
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
              Home_Move_Minimum_Coast_Time      => Min_Coast,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => Tick,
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
              Home_Move_Minimum_Coast_Time      => Min_Coast,
              Home_Move_Maximum_Tail_Time       => 1.0 * s,
              Interpolation_Time                => Tick,
              Max_Corners                       => 10,
              Max_Corners_Extra_Data_Count      => 10,
              Max_Corners_Extra_Data_Storage    => 1_024,
              Input_Queue_Length                => 10,
              Allow_Blended_Entry               => Block_Allows_Blended_Entry);

         type Position_Array is array (1 .. 5_000) of Length;

         Positions : Position_Array := [others => 0.0 * mm];
         Count     : Natural := 0;
         Loop_Next : Boolean := False;
         Loop_At   : Natural := 0;
         Result    : Pass_Result;
         Timed_Out : Boolean := False;
         Stopped   : Boolean := False;
         --  The worker writes the commands and the loop setup, and the test reads them only after the block finished.

         protected Completion is
            procedure Finish;
            entry Wait;
         private
            Done : Boolean := False;
         end Completion;

         protected body Completion is
            procedure Finish is
            begin
               Done := True;
            end Finish;

            entry Wait when Done is
            begin
               null;
            end Wait;
         end Completion;

         function Affects_Axis (Transform : Boolean; Motor : Motor_Name; Axis : Axis_Name) return Boolean is
            pragma Unreferenced (Transform, Motor);
         begin
            return Axis = X_Axis;
         end Affects_Axis;

         procedure Check_Loop_Move (Data : Boolean; Step : Length) is null;

         procedure Enqueue_Command
           (Pos             : Position;
            Motor_Pos       : Motor_Position;
            Index           : Command_Index;
            Safe_Stop_After : Boolean;
            Vel_Ratio       : Dimensionless)
         is
            pragma Unreferenced (Motor_Pos, Index, Safe_Stop_After, Vel_Ratio);
         begin
            if Count < Positions'Last then
               Count := @ + 1;
               Positions (Count) := Pos (X_Axis);
               if Loop_Next then
                  Loop_At := Count;
                  Loop_Next := False;
               end if;
            end if;
         end Enqueue_Command;

         function Extrusion_Is_Allowed return Boolean
         is (True);

         procedure Finish_Block (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index) is
            pragma Unreferenced (Data, Pos, Motor_Pos, Index);
         begin
            Completion.Finish;
         end Finish_Block;

         procedure Finish_Pause_Block
           (Data : Boolean; Pos : Position; Motor_Pos : Motor_Position; Index : Command_Index)
         is null;

         procedure Handle_Pause (Pos : Position; Index : Command_Index) is null;
         procedure Handle_Resume (Pos : Position; Index : Command_Index) is null;

         function Is_Pause_Plan_Done (Data : Boolean) return Boolean
         is (Data);

         function Live_Scales (Data : Boolean with Unreferenced) return Boolean
         is (False);

         function Pin_Motor (Data, Transform : Boolean; Motor : Motor_Name) return Boolean is
            pragma Unreferenced (Data, Transform, Motor);
         begin
            return False;
         end Pin_Motor;

         procedure Setup_Loop_Move (Data : Boolean; Step : Length) is
            pragma Unreferenced (Data);
         begin
            Result.Loop_Setups := @ + 1;
            Result.Repeated_Step := Step;
            Loop_Next := True;
         end Setup_Loop_Move;

         procedure Start_Block (Data : Boolean; Index : Command_Index) is null;
         procedure Start_Corner (Index : Command_Index; Data : Boolean) is null;

         function To_Motor (Pos : Position; Transform : Boolean) return Motor_Position is
            pragma Unreferenced (Transform);
         begin
            return [X_Motor => Pos (X_Axis) / mm];
         end To_Motor;

         procedure Wait_Until_Idle (Index : Command_Index) is null;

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
              Interpolation_Time           => Tick,
              Runner_CPU                   => System.Multiprocessors.Not_A_Specific_CPU);

         Params    : constant Motion_Planner.Kinematic_Parameters :=
           (Tangential_Velocity_Max  => Feedrate,
            Axial_Velocity_Maxes     => [others => Feedrate],
            Axial_Acceleration_Maxes => [others => 1_000.0 * mm / s**2],
            Axial_Jerk_Maxes         => [others => 100_000.0 * mm / s**3],
            Axial_Snap_Maxes         => [others => 1.0E9 * mm / s**4],
            Axial_Crackle_Maxes      => [others => 1.0E13 * mm / s**5],
            others                   => <>);
         Motor_Map : constant Motor_Position_Map :=
           [for Axis in Axis_Name => [X_Motor => (if Axis = X_Axis then 1.0 / mm else 0.0 / mm)]];
         Tail      : Position_Offset;

         procedure Stop_Runners;
         --  Stop the worker and the planners, once.

         procedure Stop_Runners is
         begin
            if not Stopped then
               Stopped := True;
               Stepgen.Reset;
               Planner.Reset;
               Pause_Planner.Reset;
               abort Stepgen.Runner, Planner.Runner, Pause_Planner.Runner;
            end if;
         end Stop_Runners;

         function Step_At (I : Positive) return Length
         is (Positions (I) - (if I = 1 then 0.0 * mm else Positions (I - 1)));
      begin
         Planner.Runner.Setup (Params, Motor_Map);
         Pause_Planner.Runner.Setup (Params, Motor_Map);
         Planner.Enqueue_Move ([X_Axis => Overtravel, others => 0.0 * mm], Feedrate, Ignore_Bounds => True);
         Tail := Planner.Enqueue_Homing_Flush (False, Settle_Time);
         Planner.Resolve_Homing_Position ([X_Axis => Overtravel, others => 0.0 * mm] + Tail);
         Stepgen.Runner.Setup (False, [others => 0.0 * mm], True);
         select
            Completion.Wait;
         or
            delay 60.0;
            Timed_Out := True;
         end select;
         Stop_Runners;

         Result.Finished := not Timed_Out and then Loop_At > 0;
         if Result.Finished then
            declare
               I : Natural := Loop_At;
            begin
               while I >= 1
                 and then abs (Step_At (I) - Result.Repeated_Step) <= 1.0E-9 * Result.Repeated_Step
               loop
                  Result.Coast_Commands := @ + 1;
                  I := I - 1;
               end loop;
               Result.Ramp_Before := I >= 1 and then Step_At (I) < Result.Repeated_Step;
            end;
         end if;
         return Result;
      exception
         when others =>
            --  Runners left alive would keep this call from returning.
            Stop_Runners;
            raise;
      end Run_Pass;

      function Image (Result : Pass_Result) return String
      is ("finished "
          & Result.Finished'Image
          & ", loop setups"
          & Result.Loop_Setups'Image
          & ", repeated step"
          & Dimensionless'Image (Result.Repeated_Step / mm)
          & " mm, coast commands"
          & Result.Coast_Commands'Image
          & ", ramp before "
          & Result.Ramp_Before'Image);

      Full_Step : constant Length := Feedrate * Tick;
   begin
      --  Set up after Register, which ends the first call, so that no task outlives that call.
      T.Register;

      --  A safe move of 10 mm holds the 0.2 mm ramps and a long coast, so it is not slowed.
      Unsettled : constant Pass_Result := Run_Pass (0.0 * s, 10.0 * mm);
      Settled   : constant Pass_Result := Run_Pass (20.0 * ms, 10.0 * mm);
      --  A 0.5 mm safe move holds the ramps to 20 mm/s and 31 ms between them only below about 10 mm/s.
      Slowed    : constant Pass_Result := Run_Pass (20.0 * ms, 0.5 * mm);

      for Pass of Pass_Results'[Unsettled, Settled, Slowed] loop
         T.Assert
           (Pass.Finished and then Pass.Loop_Setups = 1 and then Pass.Ramp_Before,
            "A pass has one loop command, after its ramp: " & Image (Pass));
      end loop;
      T.Assert
        (abs (Unsettled.Repeated_Step - Full_Step) <= 0.01 * Full_Step
         and then abs (Settled.Repeated_Step - Full_Step) <= 0.01 * Full_Step,
         "A long safe move runs at its feedrate with or without a settle time: "
         & Image (Unsettled)
         & "; "
         & Image (Settled));
      T.Assert
        (Dimensionless (Unsettled.Coast_Commands) >= Min_Coast / Tick - 1.0,
         "Without a settle time, the loop command still waits for the minimum coast: " & Image (Unsettled));
      T.Assert
        (Dimensionless (Settled.Coast_Commands) >= (Min_Coast + 20.0 * ms) / Tick - 1.0
         and then Settled.Coast_Commands >= Unsettled.Coast_Commands + 19,
         "The loop command comes the settle time later on the coast: "
         & Image (Settled)
         & "; without it "
         & Image (Unsettled));
      T.Assert
        (Slowed.Repeated_Step < 0.6 * Full_Step
         and then Dimensionless (Slowed.Coast_Commands) >= (Min_Coast + 20.0 * ms) / Tick - 1.0,
         "A safe move too short for the settle time at the feedrate is slowed until it holds it: " & Image (Slowed));
   end Test_Homing_Settle_Time;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Sub_Tick_Segments'Access,
        Test_Dwell_Ending_On_A_Tick'Access,
        Test_Shaped_Dwell_Ending_On_A_Tick'Access,
        Test_Dwell_Ending_On_A_Tick_Before_A_Move'Access,
        Test_Pause_During_Resume_Slew'Access,
        Test_Pause_Late_In_Resume_Slew'Access,
        Test_Reset_During_Resume_Slew'Access,
        Test_Pause_Waits_For_Pinned_Block'Access,
        Test_Halt_Stops_Pinned_Block'Access,
        Test_Live_Scales'Access,
        Test_Live_Scale_Slews_Keep_To_Limits'Access,
        Test_Lowered_Homing_Speed'Access,
        Test_Homing_Settle_Time'Access]);

end Prunt.Step_Generator_Timing_Test;
