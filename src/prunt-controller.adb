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

with Ada.Containers.Ordered_Sets;
with Ada.Exceptions.Is_Null_Occurrence;
with Ada.Strings;
with Ada.Strings.Fixed;
with Ada.Tags;
with Ada.Task_Identification;
with Ada.Task_Termination;
with Prunt.Cleanup_Exceptions;
with Prunt.Gcode_Arguments;
with Prunt.JSON;
with VSS.Strings.Conversions;

package body Prunt.Controller is

   pragma Extensions_Allowed (On);

   Exception_Report_Printer : Exception_Occurrence_Holders.Report_Printer (Exception_Occurrence_Holder);
   pragma Unreferenced (Exception_Report_Printer);
   --  Prints what is reported to Exception_Occurrence_Holder, so that a stalled standard output cannot delay the tasks
   --  that wait on the holder, Run among them.

   procedure Configure_Smart_Plug is
      use type Ada.Tags.Tag;
   begin
      for C in Active_Modules.Iterate loop
         if Module_Maps.Element (C)'Tag = My_Default_Modules_Children.Smart_Plugs.Module'Tag then
            Smart_Plug_Control.Configure
              (My_Default_Modules_Children.Smart_Plugs.Read_Configuration
                 (Active_Config_File.Get_Data (Module_Maps.Key (C))));
            return;
         end if;
      end loop;
   end Configure_Smart_Plug;

   procedure Request_Smart_Plug_Shutdown is
   begin
      raise Controller_Shutdown_Requested;
   end Request_Smart_Plug_Shutdown;

   procedure Cut_Smart_Plug_Power is
      Requested : Boolean;
      pragma Unreferenced (Requested);
   begin
      Cut_Smart_Plug_Power (Requested);
   end Cut_Smart_Plug_Power;

   procedure Cut_Smart_Plug_Power (Requested : out Boolean) is
   begin
      Smart_Plug_Control.Switch (False, Requested);
      if Requested then
         My_Logger.Log ("Smart plug power off requested. Reload after powering on.");
      else
         My_Logger.Log ("Unable to switch off smart plug power: the plug is disabled or not ready.");
      end if;
   end Cut_Smart_Plug_Power;

   procedure Switch_Smart_Plug (Enabled : Boolean; Accepted : out Boolean) is
      Queued : Boolean;
   begin
      if not Enabled then
         Reload_Signal.Request_Power_Off (Queued);
         if Queued then
            Accepted := True;
            return;
         end if;
      end if;
      Smart_Plug_Control.Switch (Enabled, Accepted);
   end Switch_Smart_Plug;

   protected body Gcode_Command_Lifecycle is
      procedure Prepare_Submission (Command_ID : out Gcode_Command_ID) is
      begin
         if Next_Command_ID = Gcode_Command_ID'Last then
            raise Constraint_Error with "Interactive G-code command ID space exhausted.";
         end if;

         Next_Command_ID := @ + 1;
         Command_ID := Next_Command_ID;
         Active_Commands.Insert (Command_ID, Queued_State);
      end Prepare_Submission;

      procedure Prepare_Idle_Submission (Command_ID : out Gcode_Command_ID) is
      begin
         if Active_Commands.Is_Empty then
            Prepare_Submission (Command_ID);
         else
            Command_ID := 0;
         end if;
      end Prepare_Idle_Submission;

      procedure Reject_Submission (Command_ID : Gcode_Command_ID) is
      begin
         if Active_Commands.Contains (Command_ID) then
            Active_Commands.Delete (Command_ID);
         end if;
      end Reject_Submission;

      procedure Mark_Running (Command_ID : Gcode_Command_ID; Changed : out Boolean) is
      begin
         Changed := Active_Commands.Contains (Command_ID) and then Active_Commands (Command_ID) = Queued_State;
         if Changed then
            Active_Commands.Replace (Command_ID, Running_State);
         end if;
      end Mark_Running;

      procedure Mark_Terminal (Command_ID : Gcode_Command_ID; Changed : out Boolean) is
      begin
         Changed := Active_Commands.Contains (Command_ID);
         if Changed then
            Active_Commands.Delete (Command_ID);
         end if;
      end Mark_Terminal;

      function Is_Active (Command_ID : Gcode_Command_ID) return Boolean is
      begin
         return Active_Commands.Contains (Command_ID);
      end Is_Active;

      function Any_Active return Boolean
      is (not Active_Commands.Is_Empty);

      procedure Cancel_All (Command_IDs : out Gcode_Command_ID_Vectors.Vector) is
      begin
         Command_IDs.Clear;
         for C in Active_Commands.Iterate loop
            Command_IDs.Append (Gcode_Command_Lifecycle_Maps.Key (C));
         end loop;
         Active_Commands.Clear;
      end Cancel_All;

      procedure Reset is
      begin
         Active_Commands.Clear;
      end Reset;
   end Gcode_Command_Lifecycle;

   procedure Publish_Gcode_Command_Update
     (Command_ID : Gcode_Command_ID; Kind : Gcode_Command_Update_Kind; Message : Virtual_String := "") is
   begin
      My_Web_Server.Publish_Gcode_Command_Update (Command_ID, Kind, Message);
   end Publish_Gcode_Command_Update;

   protected body Idle_Notification_State is
      procedure Reset is
      begin
         Hold := False;
         Phase := Active;
         Generation := @ + 1;
         Active_Activity_Count := 0;
         Latest_Completion_Serial := @ + 1;
         Completion_Pending := False;
      end Reset;

      entry Begin_Activity (Notify : out Boolean) when Phase /= Starting_Idle is
      begin
         Generation := @ + 1;
         Active_Activity_Count := @ + 1;
         Notify := Phase = Idle;
         if Notify then
            Phase := Ending_Idle;
         end if;
      end Begin_Activity;

      procedure Finish_Idle_End is
      begin
         if Phase = Ending_Idle then
            Phase := Active;
         end if;
      end Finish_Idle_End;

      procedure Complete_Activity (Last_Command_Index : Command_Index) is
      begin
         if Active_Activity_Count = 0 then
            raise Constraint_Error with "Completed idle-notification activity without a matching start.";
         end if;

         Active_Activity_Count := @ - 1;
         if Active_Activity_Count = 0 then
            Publish_Completion_When_Inactive (Last_Command_Index);
         end if;
      end Complete_Activity;

      entry Abandon_Activities (Last_Command_Index : Command_Index) when Phase in Active | Idle is
      begin
         Generation := @ + 1;
         Active_Activity_Count := 0;
         Completion_Pending := False;

         if Phase = Active then
            Publish_Completion_When_Inactive (Last_Command_Index);
         end if;
      end Abandon_Activities;

      procedure Publish_Completion_When_Inactive (Last_Command_Index : Command_Index) is
      begin
         if Active_Activity_Count = 0 then
            Latest_Completion_Serial := @ + 1;
            Pending_Completion :=
              (Generation         => Generation,
               Completion_Serial  => Latest_Completion_Serial,
               Last_Command_Index => Last_Command_Index);
            Completion_Pending := True;
         end if;
      end Publish_Completion_When_Inactive;

      entry Wait_For_Completion (Completion : out Idle_Activity_Completion) when Completion_Pending is
      begin
         Completion := Pending_Completion;
         Completion_Pending := False;
      end Wait_For_Completion;

      procedure Begin_Idle (Completion : Idle_Activity_Completion; Notify : out Boolean) is
      begin
         Notify :=
           Phase = Active
           and then not Hold
           and then Active_Activity_Count = 0
           and then Completion.Generation = Generation
           and then Completion.Completion_Serial = Latest_Completion_Serial;
         if Notify then
            Phase := Starting_Idle;
         end if;
      end Begin_Idle;

      procedure Finish_Idle is
      begin
         if Phase = Starting_Idle then
            Phase := Idle;
         end if;
      end Finish_Idle;

      entry Begin_Hold (Notify : out Boolean) when Phase /= Starting_Idle is
      begin
         Hold := True;
         Notify := Phase = Idle;
         if Notify then
            Phase := Ending_Idle;
         end if;
      end Begin_Hold;

      procedure End_Hold (Last_Command_Index : Command_Index) is
      begin
         Hold := False;
         Publish_Completion_When_Inactive (Last_Command_Index);
      end End_Hold;
   end Idle_Notification_State;

   protected body Handler_Instances is
      procedure Load (New_Handlers : Module_Instance_Vectors.Vector) is
      begin
         Handlers := New_Handlers;
         Current_Revision := (if Current_Revision = Natural'Last then 0 else Current_Revision + 1);
      end Load;

      procedure Clear is
      begin
         Handlers.Clear;
         Handlers.Reserve_Capacity (0);
         Current_Revision := (if Current_Revision = Natural'Last then 0 else Current_Revision + 1);
      end Clear;

      procedure Snapshot (Result : out Module_Instance_Vectors.Vector) is
      begin
         Result := Handlers;
      end Snapshot;

      function Revision return Natural
      is (Current_Revision);
   end Handler_Instances;

   procedure Notify_Activity_Start is
      Handlers : Module_Instance_Vectors.Vector;
      Notify   : Boolean;
   begin
      Idle_Notification_State.Begin_Activity (Notify);
      if not Notify then
         return;
      end if;

      Idle_Notification_Instances.Snapshot (Handlers);
      for Instance of Handlers loop
         Idle_Notification_Receiver'Class (Instance.Get.Element.all).Idle_End;
      end loop;
      Idle_Notification_State.Finish_Idle_End;
   exception
      when others =>
         Idle_Notification_State.Finish_Idle_End;
         raise;
   end Notify_Activity_Start;

   procedure Notify_Idle_Start (Completion : Idle_Activity_Completion) is
      Handlers : Module_Instance_Vectors.Vector;
      Notify   : Boolean;
   begin
      Idle_Notification_State.Begin_Idle (Completion, Notify);
      if not Notify then
         return;
      end if;

      Idle_Notification_Instances.Snapshot (Handlers);
      for Instance of Handlers loop
         Idle_Notification_Receiver'Class (Instance.Get.Element.all).Idle_Start;
      end loop;
      Idle_Notification_State.Finish_Idle;
   exception
      when others =>
         Idle_Notification_State.Finish_Idle;
         raise;
   end Notify_Idle_Start;

   protected body Gcode_Cancellation_Barrier is
      entry Start_Cancellation when not Cancellation_Active is
      begin
         Cancellation_Active := True;
      end Start_Cancellation;

      procedure Finish_Cancellation is
      begin
         Cancellation_Active := False;
      end Finish_Cancellation;

      entry Start_Submission when not Cancellation_Active is
      begin
         Active_Submissions := @ + 1;
      end Start_Submission;

      procedure Finish_Submission is
      begin
         Active_Submissions := @ - 1;
      end Finish_Submission;

      entry Start_Line when not Cancellation_Active is
      begin
         Processing_Line := True;
      end Start_Line;

      procedure Finish_Line is
      begin
         Processing_Line := False;
      end Finish_Line;

      entry Wait_Until_Not_Processing when not Processing_Line and then Active_Submissions = 0 is
      begin
         null;
      end Wait_Until_Not_Processing;

      entry Wait_Until_Not_Submitting when Active_Submissions = 0 is
      begin
         null;
      end Wait_Until_Not_Submitting;

      entry Wait_Until_Not_Cancelling when not Cancellation_Active is
      begin
         null;
      end Wait_Until_Not_Cancelling;

      function Is_Cancellation_Active return Boolean is
      begin
         return Cancellation_Active;
      end Is_Cancellation_Active;
   end Gcode_Cancellation_Barrier;

   protected body Planner_State_Type is
      procedure Reset is
      begin
         Last_Position := [others => 0.0 * mm];
         Starts_From_Stop := True;
         Last_Kinematic_Parameters := (others => <>);
         Homed_Axes := [others => False];
         Homing_Update_Generations := [for Axis in Axis_Name => Homing_Update_Generations (Axis) + 1];
         Homing_Updates_Processed := [others => True];
      end Reset;

      function Get_Last_Position return Position is
      begin
         return Last_Position;
      end Get_Last_Position;

      function Get_Last_Kinematic_Parameters return Motion_Planner.Kinematic_Parameters is
      begin
         return Last_Kinematic_Parameters;
      end Get_Last_Kinematic_Parameters;

      function Get_Homed_Axes return Homed_Axis_Array is
      begin
         return Homed_Axes;
      end Get_Homed_Axes;

      procedure Set_Last_Position (Pos : Position) is
      begin
         Last_Position := Pos;
      end Set_Last_Position;

      function Next_Move_Starts_From_Stop return Boolean is
      begin
         return Starts_From_Stop;
      end Next_Move_Starts_From_Stop;

      procedure Set_Next_Move_Starts_From_Stop (Value : Boolean) is
      begin
         Starts_From_Stop := Value;
      end Set_Next_Move_Starts_From_Stop;

      procedure Set_Last_Kinematic_Parameters (Params : Motion_Planner.Kinematic_Parameters) is
      begin
         Last_Kinematic_Parameters := Params;
      end Set_Last_Kinematic_Parameters;

      procedure Set_Homed_Axes (Axes : Homed_Axis_Array) is
      begin
         Homed_Axes := Axes;
         Homing_Update_Generations := [for Axis in Axis_Name => Homing_Update_Generations (Axis) + 1];
         Homing_Updates_Processed := [others => True];
      end Set_Homed_Axes;

      procedure Mark_Axis_Homed (Axis : Axis_Name) is
      begin
         Homed_Axes (Axis) := True;
         Homing_Update_Generations (Axis) := @ + 1;
         Homing_Updates_Processed (Axis) := True;
      end Mark_Axis_Homed;

      procedure Mark_Axis_Unhomed (Axis : Axis_Name) is
      begin
         Homed_Axes (Axis) := False;
         Homing_Update_Generations (Axis) := @ + 1;
         Homing_Updates_Processed (Axis) := True;
      end Mark_Axis_Unhomed;

      function Axis_Is_Homed (Axis : Axis_Name) return Boolean is
      begin
         return Homed_Axes (Axis);
      end Axis_Is_Homed;

      procedure Start_Homing_Update (Axis : Axis_Name; Generation : out Homing_Update_Generation) is
      begin
         Homed_Axes (Axis) := False;
         Homing_Update_Generations (Axis) := @ + 1;
         Homing_Updates_Processed (Axis) := False;
         Generation := Homing_Update_Generations (Axis);
      end Start_Homing_Update;

      procedure Apply_Homing_Update (Axis : Axis_Name; Homed : Boolean; Generation : Homing_Update_Generation) is
      begin
         if Generation = Homing_Update_Generations (Axis) then
            Homed_Axes (Axis) := Homed;
            Homing_Updates_Processed (Axis) := True;
         end if;
      end Apply_Homing_Update;

      function Homing_Update_Completed (Axis : Axis_Name; Generation : Homing_Update_Generation) return Boolean is
      begin
         return Generation /= Homing_Update_Generations (Axis) or else Homing_Updates_Processed (Axis);
      end Homing_Update_Completed;
   end Planner_State_Type;

   function Line_Is_Empty (Args : Gcode_Arguments.Arguments) return Boolean;
   --  Return whether a parsed line has no arguments, such as a blank or comment-only line.

   function Extract_Command_Identifier (Args : in out Gcode_Arguments.Arguments) return Gcode_Command_Identifier;
   --  Consume and return the line's single G or M command identifier.

   function Line_Is_Empty (Args : Gcode_Arguments.Arguments) return Boolean is
      use type Gcode_Arguments.Argument_Kind;
   begin
      for Index in Gcode_Arguments.Arguments_Index loop
         if Gcode_Arguments.Kind (Args, Index) /= Gcode_Arguments.Non_Existent_Kind then
            return False;
         end if;
      end loop;

      return True;
   end Line_Is_Empty;

   function Extract_Command_Identifier (Args : in out Gcode_Arguments.Arguments) return Gcode_Command_Identifier is
      use type Gcode_Arguments.Argument_Kind;

      G_Present : constant Boolean := Gcode_Arguments.Kind (Args, 'G') /= Gcode_Arguments.Non_Existent_Kind;
      M_Present : constant Boolean := Gcode_Arguments.Kind (Args, 'M') /= Gcode_Arguments.Non_Existent_Kind;

      function Extract_Integer_Command_Identifier
        (Argument : Gcode_Identifier_Argument_Index) return Gcode_Command_Identifier;

      function Extract_Integer_Command_Identifier
        (Argument : Gcode_Identifier_Argument_Index) return Gcode_Command_Identifier is
      begin
         if Gcode_Arguments.Kind (Args, Argument) /= Gcode_Arguments.Integer_Kind then
            if Argument = 'G' then
               raise Gcode_Arguments.Parse_Error with "G-code G identifier must be an integer.";
            end if;

            raise Gcode_Arguments.Parse_Error with "G-code M identifier must be an integer.";
         end if;

         return (Argument => Argument, Number => Gcode_Arguments.Consume_Integer (Args, Argument));
      end Extract_Integer_Command_Identifier;
   begin
      if G_Present = M_Present then
         raise Gcode_Arguments.Parse_Error with "Each G-code line must contain exactly one G or M command identifier.";
      end if;

      if G_Present then
         return Extract_Integer_Command_Identifier ('G');
      end if;

      return Extract_Integer_Command_Identifier ('M');
   end Extract_Command_Identifier;

   package Estimates is

      --  Print-time estimates. When a file starts, the G-code processor captures the planned state of the live modules
      --  and of the primary planner, which the file's first line sees, and hands it here with a second reader of the
      --  file. Producer runs the file through estimation instances of the modules, initialized from the configuration
      --  the live ones were built from and restored from the captured state, which plan on Estimate_Planner_Target.
      --  Consumer times every block that My_Estimating_Motion_Planner plans and records it by file line. Both tasks
      --  run at idle priority and nothing waits for their work, so starving them only delays the estimate, although
      --  the G-code processor and the step generator take locks that they hold briefly, so under full load those may
      --  wait for one of them to run again. One estimate runs at a time, and starting another cancels it.

      procedure Start_For_File
        (File_Name : Virtual_String; Live_Instances : Module_Instance_Maps.Map; Run : out File_Run_ID);
      --  Estimate File_Name before the G-code processor dispatches its first line, and track its progress. Run numbers
      --  this run of the file for the sources of its lines, see Note_Block_End. Must be called on the processor's
      --  task, with the live module instances, once the first line has started (Gcode_Cancellation_Barrier.Start_Line)
      --  and is not stale, so that a cancellation either drops the line or waits for this and stops the estimate after
      --  it. Takes the queue's estimate reader. Does not wait.

      procedure Start_For_Idle_File (File_Name : Virtual_String; Live_Instances : Module_Instance_Maps.Map);
      --  Estimate File_Name as if it started now, without running it. Must be called on the processor's task, with
      --  the live module instances, when Get_Next_Line has returned an Estimate_Item, once it has started as a line
      --  does (see Start_For_File) and is not stale. Takes the queue's pending estimate reader. Drops the request
      --  instead if the hardware has not executed all of the motion of the file that started last, which a request
      --  made just as that file's last line left the queue can miss. Does not wait.

      procedure Refresh_Module_Config;
      --  Take a snapshot of the stored configuration, which the live modules have just been initialized from, to
      --  initialize the estimation instances of later estimates.

      procedure Track_Line (Line : File_Line_Count; File_Ended : Boolean);
      --  Record that the G-code processor has finished dispatching Line of the file that started last, and whether no
      --  line of it follows. Must be called on the processor's task after each line of a file, including one that is
      --  rejected.

      procedure Note_Block_End (Run : File_Run_ID; Line : File_Line_Count; After_Command : Command_Index);
      --  Record that the step generator has reached the block end of Line of the run of a file that Start_For_File
      --  numbered Run, which starts once the hardware has executed After_Command. Must be called before the block
      --  end's handlers run.

      procedure Note_Estimate_Flush (Data : Extra_Block_Resetting_Data'Class);
      --  Record that an estimation instance has ended a block of My_Estimating_Motion_Planner with Data. A block end
      --  that ends the controller's run (Block_End_Description.Ends_Run) ends the estimate's file at its line, as
      --  nothing after it would run.

      function Kinematic_Transform return Transforms.Kinematic_Transform;
      --  Return the kinematic transform of the estimate in progress, captured when its file started, which a reload
      --  does not change. Only for the estimation instances, on the estimate's task.

      procedure Stop;
      --  Cancel the estimate in progress, if any, and stop tracking its file's progress. Does not wait.

      function Stopping return Boolean;
      --  Return whether the estimate in progress is being cancelled.

      function Executed_Corner_ID return Planner_Corner_ID;
      --  Return the last corner of My_Estimating_Motion_Planner that the estimate has timed. Estimation instances
      --  treat it as executed.

      procedure Motion_Preparers (Handlers : out Module_Instance_Vectors.Vector);
      --  Return the estimation instances that prepare motion.

      procedure Extrusion_Validators (Handlers : out Module_Instance_Vectors.Vector);
      --  Return the estimation instances that validate extrusion.

      function Summary return Virtual_String;
      --  Describe the latest estimate and its file's progress for the user.

      function Status return Print_Time_Estimate;
      --  Return the latest estimate and its file's progress.

      procedure Forget_File (File_Name : Virtual_String);
      --  Drop every estimate of File_Name, done, being made, handed over or queued, unless it is the estimate of the
      --  file that is running, see Running_File. Does not wait.

      procedure Running_File (File_Name : out Virtual_String; Line : out File_Line_Count; Running : out Boolean);
      --  Return the file that started last and the line whose motion or block end the machine has most recently
      --  reached, while the hardware has not executed all of its motion.

   end Estimates;

   package body Estimates is separate;

   function Get_Print_Time_Estimate return Print_Time_Estimate
   is (Estimates.Status);

   function Print_Time_Estimate_Summary return Virtual_String
   is (Estimates.Summary);

   function Primary_Axis_Is_Homed (Axis : Axis_Name) return Boolean is
   begin
      return Primary_Planner_State.Axis_Is_Homed (Axis);
   end Primary_Axis_Is_Homed;

   overriding
   function Get_Last_Position (This : Planner_Wrapper) return Position is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return Primary_Planner_State.Get_Last_Position;

         when Pause_Planner_Target    =>
            return Pause_Planner_State.Get_Last_Position;

         when Estimate_Planner_Target =>
            return Estimate_Planner_State.Get_Last_Position;
      end case;
   end Get_Last_Position;

   overriding
   function Next_Move_Starts_From_Stop (This : Planner_Wrapper) return Boolean is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return Primary_Planner_State.Next_Move_Starts_From_Stop;

         when Pause_Planner_Target    =>
            return False;

         when Estimate_Planner_Target =>
            return Estimate_Planner_State.Next_Move_Starts_From_Stop;
      end case;
   end Next_Move_Starts_From_Stop;

   overriding
   function Get_Last_Kinematic_Parameters (This : Planner_Wrapper) return Motion_Planner.Kinematic_Parameters is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return Primary_Planner_State.Get_Last_Kinematic_Parameters;

         when Pause_Planner_Target    =>
            return Pause_Planner_State.Get_Last_Kinematic_Parameters;

         when Estimate_Planner_Target =>
            return Estimate_Planner_State.Get_Last_Kinematic_Parameters;
      end case;
   end Get_Last_Kinematic_Parameters;

   overriding
   function Get_State_Anchor_Corner_ID (This : Planner_Wrapper) return Planner_Corner_ID is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return My_Motion_Planner.Get_State_Anchor_Corner_ID;

         when Pause_Planner_Target    =>
            return My_Step_Generator.Get_Last_Executed_Primary_Corner_ID;

         when Estimate_Planner_Target =>
            return My_Estimating_Motion_Planner.Get_Last_Assigned_Corner_ID;
      end case;
   end Get_State_Anchor_Corner_ID;

   overriding
   function Get_Last_Executed_Corner_ID (This : Planner_Wrapper) return Planner_Corner_ID is
   begin
      if This.Target = Estimate_Planner_Target then
         return Estimates.Executed_Corner_ID;
      end if;
      return My_Step_Generator.Get_Last_Executed_Primary_Corner_ID;
   end Get_Last_Executed_Corner_ID;

   overriding
   procedure Mark_Axis_Homed (This : Planner_Wrapper; Axis : Axis_Name) is
      Generation : Homing_Update_Generation;
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            Primary_Planner_State.Start_Homing_Update (Axis, Generation);
            This.Flush
              (Axis_Homing_Update_Event'
                 (Target => Primary_Planner_Target, Axis => Axis, Homed => True, Generation => Generation));

            while not Primary_Planner_State.Homing_Update_Completed (Axis, Generation)
              and then not Gcode_Cancellation_Barrier.Is_Cancellation_Active
            loop
               if Exception_Occurrence_Holder.Is_Set then
                  --  The step generator may have abandoned the block after a hardware failure. In particular, startup
                  --  must leave this wait before the controller can halt the pipeline and handle the error.
                  raise Hardware_Communication_Error with "Homing update cancelled after a controller error.";
               end if;
               delay 0.01;
            end loop;

         when Pause_Planner_Target    =>
            Pause_Planner_State.Mark_Axis_Homed (Axis);

         when Estimate_Planner_Target =>
            --  The machine waits here until the flush executes. An estimate takes the new state at once but keeps the
            --  stop, so that its blocks end where the machine's do.
            Estimate_Planner_State.Mark_Axis_Homed (Axis);
            This.Flush
              (Axis_Homing_Update_Event'
                 (Target => Estimate_Planner_Target, Axis => Axis, Homed => True, Generation => 0));
      end case;
   end Mark_Axis_Homed;

   overriding
   function Get_Last_Command_Index (This : Planner_Block_End_Context) return Command_Index is
   begin
      return This.Last_Command_Index;
   end Get_Last_Command_Index;

   overriding
   procedure Wait_For_Idle (This : Planner_Block_End_Context) is
   begin
      Wait_Until_Idle (This.Last_Command_Index);
   end Wait_For_Idle;

   overriding
   procedure Catch_Up_Planner_State (This : Planner_Block_End_Context) is
   begin
      Catch_Up_Planner_State_Handlers (This.State_Catch_Up_Corner_ID);
   end Catch_Up_Planner_State;

   overriding
   procedure Prepare_Config_For_Save (This : Planner_Block_End_Context) is
      pragma Unreferenced (This);
   begin
      Prepare_Config_For_Save_Handlers;
   end Prepare_Config_For_Save;

   overriding
   procedure Log (This : Planner_Block_End_Context; Message : Virtual_String) is
      use Ada.Strings;
      use Ada.Strings.Fixed;
   begin
      case This.Source.Kind is
         when Interactive_Source =>
            if Gcode_Command_Lifecycle.Is_Active (This.Source.Command_ID) then
               Publish_Gcode_Command_Update (This.Source.Command_ID, Output, Message);
            end if;

         when File_Source        =>
            My_Logger.Log
              ("["
               & This.Source.File_Name
               & ":"
               & Conversions.To_Virtual_String (Trim (This.Source.Line_Number'Image, Both))
               & "] "
               & Message);

         when Internal_Source    =>
            My_Logger.Log (Message);
      end case;
   end Log;

   overriding
   procedure Log_If_Interactive (This : Planner_Block_End_Context; Message : Virtual_String) is
   begin
      if This.Source.Kind = Interactive_Source then
         if Gcode_Command_Lifecycle.Is_Active (This.Source.Command_ID) then
            Publish_Gcode_Command_Update (This.Source.Command_ID, Output, Message);
         end if;
      end if;
   end Log_If_Interactive;

   overriding
   function Cancellation_Is_Active (This : Planner_Block_End_Context) return Boolean is
      pragma Unreferenced (This);
   begin
      return Gcode_Cancellation_Barrier.Is_Cancellation_Active;
   end Cancellation_Is_Active;

   overriding
   procedure Mark_Axis_Unhomed (This : Planner_Wrapper; Axis : Axis_Name) is
      Generation : Homing_Update_Generation;
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            Primary_Planner_State.Start_Homing_Update (Axis, Generation);
            This.Flush
              (Axis_Homing_Update_Event'
                 (Target => Primary_Planner_Target, Axis => Axis, Homed => False, Generation => Generation));

            while not Primary_Planner_State.Homing_Update_Completed (Axis, Generation)
              and then not Gcode_Cancellation_Barrier.Is_Cancellation_Active
            loop
               if Exception_Occurrence_Holder.Is_Set then
                  raise Hardware_Communication_Error with "Homing update cancelled after a controller error.";
               end if;
               delay 0.01;
            end loop;

         when Pause_Planner_Target    =>
            Pause_Planner_State.Mark_Axis_Unhomed (Axis);

         when Estimate_Planner_Target =>
            --  As for Mark_Axis_Homed.
            Estimate_Planner_State.Mark_Axis_Unhomed (Axis);
            This.Flush
              (Axis_Homing_Update_Event'
                 (Target => Estimate_Planner_Target, Axis => Axis, Homed => False, Generation => 0));
      end case;
   end Mark_Axis_Unhomed;

   overriding
   function Axis_Is_Homed (This : Planner_Wrapper; Axis : Axis_Name) return Boolean is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return Primary_Planner_State.Axis_Is_Homed (Axis);

         when Pause_Planner_Target    =>
            return Pause_Planner_State.Axis_Is_Homed (Axis);

         when Estimate_Planner_Target =>
            return Estimate_Planner_State.Axis_Is_Homed (Axis);
      end case;
   end Axis_Is_Homed;

   overriding
   function Cancellation_Is_Active (This : Planner_Wrapper) return Boolean is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            return Gcode_Cancellation_Barrier.Is_Cancellation_Active;

         when Pause_Planner_Target    =>
            return False;

         when Estimate_Planner_Target =>
            return Estimates.Stopping;
      end case;
   end Cancellation_Is_Active;

   overriding
   procedure Process_After_Block (This : Axis_Homing_Update_Event; Context : Block_End_Context'Class) is
   begin
      Context.Wait_For_Idle;

      case This.Target is
         when Primary_Planner_Target  =>
            Primary_Planner_State.Apply_Homing_Update (This.Axis, This.Homed, This.Generation);

         when Pause_Planner_Target    =>
            Pause_Planner_State.Apply_Homing_Update (This.Axis, This.Homed, This.Generation);

         when Estimate_Planner_Target =>
            --  Estimates never run block-end handlers.
            null;
      end case;
   end Process_After_Block;

   function Transform_Of (This : Planner_Wrapper) return Transforms.Kinematic_Transform
   is (if This.Target = Estimate_Planner_Target then Estimates.Kinematic_Transform else Current_Kinematic_Transform);
   --  Return the kinematic transform that This plans with. An estimate keeps the one that its file started with, as a
   --  reload only asks the estimate to stop before it replaces Current_Kinematic_Transform.

   overriding
   procedure Validate_Extrusion (This : Planner_Wrapper; E_Delta : Length) is
      Handlers : Module_Instance_Vectors.Vector;
   begin
      if E_Delta = 0.0 * mm or else This.Target = Pause_Planner_Target then
         return;
      end if;
      declare
         Transform : constant Transforms.Kinematic_Transform := Transform_Of (This);
      begin
         if not (for some Motor in Motor_Name => Transforms.Motor_Affects_Axis (Transform, Motor, E_Axis)) then
            return;
         end if;
      end;

      if This.Target = Estimate_Planner_Target then
         Estimates.Extrusion_Validators (Handlers);
      else
         Extrusion_Validator_Instances.Snapshot (Handlers);
      end if;
      for Instance of Handlers loop
         Extrusion_Setpoint_Validator'Class (Instance.Get.Element.all).Validate_Extrusion_Setpoints;
      end loop;
   end Validate_Extrusion;

   Pause_Plan_Motors_Enabled : Axis_Motors_Enabled_Array := [others => True];
   --  The Pause_Context.Axis_Motors_Are_Enabled answers that the pause or resume plan being built was given. Only the
   --  step generator's task, which builds the plans, uses this.

   procedure Prepare_Motors_For_Motion (This : Planner_Wrapper; Moving_Axes : Moving_Axis_Array) is
      Transform     : constant Transforms.Kinematic_Transform := Transform_Of (This);
      Moving_Motors : constant My_Modules.Motor_Selection :=
        [for Motor in Motor_Name =>
           (for some Axis in Moving_Axes'Range =>
              Moving_Axes (Axis) and then Transforms.Motor_Affects_Axis (Transform, Motor, Axis))];
      Handlers      : Module_Instance_Vectors.Vector;
   begin
      if not (for some Motor in Motor_Name => Moving_Motors (Motor)) then
         return;
      end if;

      if This.Target = Pause_Planner_Target then
         --  Pause handlers check Pause_Context.Axis_Motors_Are_Enabled first. The plan is built while the step
         --  generator stands at its pause point, and only its block ends change motor state, so that answer still
         --  holds here. Asking the Motion_Preparer modules again would call into the module whose protected pause
         --  handler is running, which may be one of them.
         for Axis in Axis_Name loop
            if Moving_Axes (Axis) and then not Pause_Plan_Motors_Enabled (Axis) then
               raise Constraint_Error with "Pause plans cannot move motors that are off.";
            end if;
         end loop;
         return;
      end if;

      if This.Target = Estimate_Planner_Target then
         Estimates.Motion_Preparers (Handlers);
      else
         Motion_Preparer_Instances.Snapshot (Handlers);
      end if;
      for Instance of Handlers loop
         My_Modules.Motion_Preparer'Class (Instance.Get.Element.all).Prepare_For_Motion
           (Self_Ref => Instance, Planner => This, Moving_Motors => Moving_Motors);
      end loop;
   end Prepare_Motors_For_Motion;

   overriding
   procedure Prepare_Axis_For_Motion (This : Planner_Wrapper; Axis : Axis_Name) is
   begin
      This.Prepare_Motors_For_Motion ([for Moving_Axis in Axis_Name => Moving_Axis = Axis]);
   end Prepare_Axis_For_Motion;

   overriding
   procedure Add_Corner
     (This          : Planner_Wrapper;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is
      Last_Position : constant Position := This.Get_Last_Position;
   begin
      if This.Startup_Mode and then Pos /= Last_Position then
         raise Constraint_Error with "Motion not allowed during startup.";
      end if;

      if Require_Homed then
         for Axis in Axis_Name loop
            if Pos (Axis) /= Last_Position (Axis) and then not This.Axis_Is_Homed (Axis) then
               raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
            end if;
         end loop;
      end if;

      --  Anything this queues is processed before any of the move's commands are queued.
      This.Prepare_Motors_For_Motion ([for Axis in Axis_Name => Pos (Axis) /= Last_Position (Axis)]);

      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Enqueue_Move
              (Pos => Pos, Feedrate => Feedrate, Dwell_After => Dwell_After, Ignore_Bounds => Ignore_Bounds);
            Primary_Planner_State.Set_Last_Position (Pos);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (False);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Move
              (Pos => Pos, Feedrate => Feedrate, Dwell_After => Dwell_After, Ignore_Bounds => Ignore_Bounds);
            Pause_Planner_State.Set_Last_Position (Pos);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Move
              (Pos => Pos, Feedrate => Feedrate, Dwell_After => Dwell_After, Ignore_Bounds => Ignore_Bounds);
            Estimate_Planner_State.Set_Last_Position (Pos);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (False);
      end case;
   end Add_Corner;

   overriding
   procedure Add_Helix
     (This          : Planner_Wrapper;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is
      Last_Position : constant Position := This.Get_Last_Position;
   begin
      if This.Startup_Mode then
         raise Constraint_Error with "Motion not allowed during startup.";
      end if;

      if Require_Homed then
         for Axis in Axis_Name loop
            if (Axis in X_Axis | Y_Axis or else Pos (Axis) /= Last_Position (Axis))
              and then not This.Axis_Is_Homed (Axis)
            then
               raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
            end if;
         end loop;
      end if;

      --  A full circle returns to its start but still moves X and Y.
      This.Prepare_Motors_For_Motion
        ([for Axis in Axis_Name => Axis in X_Axis | Y_Axis or else Pos (Axis) /= Last_Position (Axis)]);

      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Enqueue_Helix
              (Pos => Pos, Center => Center, Clockwise => Clockwise, Feedrate => Feedrate, Dwell_After => Dwell_After);
            Primary_Planner_State.Set_Last_Position (Pos);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (False);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Helix
              (Pos => Pos, Center => Center, Clockwise => Clockwise, Feedrate => Feedrate, Dwell_After => Dwell_After);
            Pause_Planner_State.Set_Last_Position (Pos);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Helix
              (Pos => Pos, Center => Center, Clockwise => Clockwise, Feedrate => Feedrate, Dwell_After => Dwell_After);
            Estimate_Planner_State.Set_Last_Position (Pos);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (False);
      end case;
   end Add_Helix;

   overriding
   procedure Add_Corner_Data (This : Planner_Wrapper; Corner_Data : Extra_Corner_Data'Class) is
   begin
      if Corner_Data not in Extra_Corner_Data then
         case This.Target is
            when Primary_Planner_Target  =>
               My_Motion_Planner.Enqueue_Corner_Extra_Data (Corner_Data);

            when Pause_Planner_Target    =>
               My_Pause_Motion_Planner.Enqueue_Corner_Extra_Data (Corner_Data);

            when Estimate_Planner_Target =>
               My_Estimating_Motion_Planner.Enqueue_Corner_Extra_Data (Estimate_Corner_Data'(null record));
         end case;
      end if;
   end Add_Corner_Data;

   function Build_Block_End_Data
     (This        : Planner_Wrapper;
      Extra_Data  : Extra_Block_Resetting_Data'Class;
      Final       : Boolean := False;
      Live_Scales : Boolean := True) return Extra_Block_Resetting_Data_Holders.Holder is
   begin
      if This.Target = Estimate_Planner_Target then
         Estimates.Note_Estimate_Flush (Extra_Data);
      end if;

      if This.Source.Kind = Internal_Source then
         return Extra_Block_Resetting_Data_Holders.To_Holder (Extra_Data);
      end if;

      return
        Extra_Block_Resetting_Data_Holders.To_Holder
          (Gcode_Block_End_Data'
             (Nested_Data => Extra_Block_Resetting_Data_Holders.To_Holder (Extra_Data),
              Source      => This.Source,
              Final       => Final and then This.Source.Kind = Interactive_Source,
              Live_Scales => This.Live_Scales and then Live_Scales));
   end Build_Block_End_Data;

   overriding
   procedure Process_After_Block (This : Loop_Move_Block_End_Data; Context : Block_End_Context'Class) is
   begin
      if not This.Nested_Data.Is_Empty then
         This.Nested_Data.Element.Process_After_Block (Context);
      end if;
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Motor_Loop_Move_Block_End_Data; Context : Block_End_Context'Class) is
   begin
      if not This.Nested_Data.Is_Empty then
         This.Nested_Data.Element.Process_After_Block (Context);
      end if;
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Motor_Move_Block_End_Data; Context : Block_End_Context'Class) is
   begin
      if not This.Nested_Data.Is_Empty then
         This.Nested_Data.Element.Process_After_Block (Context);
      end if;
   end Process_After_Block;

   overriding
   procedure Flush
     (This        : Planner_Wrapper;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is
      Data : constant Extra_Block_Resetting_Data_Holders.Holder :=
        Build_Block_End_Data (This, Extra_Data, Live_Scales => Live_Scales);
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            --  Data from this wrapper is never the default, so the block always ends stopped.
            My_Motion_Planner.Enqueue_Flush (Data);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Flush (Data);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Flush (Data);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
      end case;
   end Flush;

   overriding
   function Flush_Loop_Move
     (This            : Planner_Wrapper;
      Stop_Conditions : Stop_Condition_Array;
      Maximum_Travel  : Length;
      Extra_Data      : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
      return Position_Offset is
   begin
      if This.Target = Pause_Planner_Target then
         raise Constraint_Error with "Loop moves are not allowed in pause plans.";
      end if;

      declare
         Loop_Data : constant Loop_Move_Block_End_Data :=
           (Nested_Data => Extra_Block_Resetting_Data_Holders.To_Holder (Extra_Data),
            Request     => (Stop_Conditions => Stop_Conditions, Maximum_Travel => Maximum_Travel));
      begin
         if This.Target = Estimate_Planner_Target then
            return
               Offset : constant Position_Offset :=
                 My_Estimating_Motion_Planner.Enqueue_Homing_Flush (Build_Block_End_Data (This, Loop_Data))
            do
               Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
            end return;
         end if;
         return
            Offset : constant Position_Offset :=
              My_Motion_Planner.Enqueue_Homing_Flush (Build_Block_End_Data (This, Loop_Data))
         do
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);
         end return;
      end;
   end Flush_Loop_Move;

   overriding
   function Flush_Motor_Loop_Move
     (This           : Planner_Wrapper;
      Motor          : Motor_Name;
      Stop_Condition : Generic_Types.Stop_Condition;
      Maximum_Travel : Length;
      Extra_Data     : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
      return Position_Offset is
   begin
      if This.Target = Pause_Planner_Target then
         raise Constraint_Error with "Motor-space loop moves are not allowed in pause plans.";
      elsif not Transforms.Motor_Is_In_Selective_Move_Group (Transform_Of (This), Motor, Motor) then
         raise Constraint_Error
           with
             "The selected motor does not belong to a motor-selective motion group. Coupled linear kinematics "
             & "such as CoreXY do not support motor-selective moves.";
      end if;

      declare
         Loop_Data : constant Motor_Loop_Move_Block_End_Data :=
           (Nested_Data => Extra_Block_Resetting_Data_Holders.To_Holder (Extra_Data),
            Request     =>
              (Stop_Conditions =>
                 [others => (Input_Switch => Stop_Condition.Input_Switch, Stop_State => Stop_Condition.Stop_State)],
               Maximum_Travel  => Maximum_Travel),
            Motor       => Motor);
      begin
         if This.Target = Estimate_Planner_Target then
            return
               Offset : constant Position_Offset :=
                 My_Estimating_Motion_Planner.Enqueue_Homing_Flush (Build_Block_End_Data (This, Loop_Data))
            do
               Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
            end return;
         end if;
         return
            Offset : constant Position_Offset :=
              My_Motion_Planner.Enqueue_Homing_Flush (Build_Block_End_Data (This, Loop_Data))
         do
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);
         end return;
      end;
   end Flush_Motor_Loop_Move;

   overriding
   procedure Flush_Motor_Move
     (This        : Planner_Wrapper;
      Motor       : Motor_Name;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True) is
   begin
      if This.Target = Pause_Planner_Target then
         raise Constraint_Error with "Motor-space moves are not allowed in pause plans.";
      elsif not Transforms.Motor_Is_In_Selective_Move_Group (Transform_Of (This), Motor, Motor) then
         raise Constraint_Error
           with
             "The selected motor does not belong to a motor-selective motion group. Coupled linear kinematics "
             & "such as CoreXY do not support motor-selective moves.";
      end if;

      declare
         Data : constant Extra_Block_Resetting_Data_Holders.Holder :=
           Build_Block_End_Data
             (This,
              Motor_Move_Block_End_Data'
                (Nested_Data => Extra_Block_Resetting_Data_Holders.To_Holder (Extra_Data), Motor => Motor),
              Live_Scales => Live_Scales);
      begin
         if This.Target = Estimate_Planner_Target then
            My_Estimating_Motion_Planner.Enqueue_Flush (Data);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
         else
            My_Motion_Planner.Enqueue_Flush (Data);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);
         end if;
      end;
   end Flush_Motor_Move;

   overriding
   procedure Resolve_Homing_Move (This : Planner_Wrapper; Stopped_Position : Position) is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Resolve_Homing_Position (Stopped_Position);
            Primary_Planner_State.Set_Last_Position (Stopped_Position);

            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);

         when Pause_Planner_Target    =>
            raise Constraint_Error with "Homing moves are not allowed in pause plans.";

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Resolve_Homing_Position (Stopped_Position);
            Estimate_Planner_State.Set_Last_Position (Stopped_Position);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
      end case;
   end Resolve_Homing_Move;

   procedure Flush_Final_Interactive_Command (This : Planner_Wrapper) is
   begin
      if This.Target /= Primary_Planner_Target or else This.Source.Kind /= Interactive_Source then
         raise Constraint_Error with "A final interactive block requires an interactive primary planner.";
      end if;

      My_Motion_Planner.Enqueue_Flush
        (Build_Block_End_Data (This, Extra_Block_Resetting_Data'(null record), Final => True));
      Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);
   end Flush_Final_Interactive_Command;

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Planner_Wrapper;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is
      Limited_Params : constant Motion_Planner.Kinematic_Parameters :=
        Apply_Global_Delta_Velocity_Limit (Params, Transform_Of (This));
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Enqueue_Flush_And_Change_Kinematic_Parameters
              (Build_Block_End_Data (This, Extra_Data), With_Flow_Headroom (Limited_Params));
            Primary_Planner_State.Set_Last_Kinematic_Parameters (Limited_Params);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Flush_And_Change_Kinematic_Parameters
              (Build_Block_End_Data (This, Extra_Data), Limited_Params);
            Pause_Planner_State.Set_Last_Kinematic_Parameters (Limited_Params);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Flush_And_Change_Kinematic_Parameters
              (Build_Block_End_Data (This, Extra_Data), With_Flow_Headroom (Limited_Params));
            Estimate_Planner_State.Set_Last_Kinematic_Parameters (Limited_Params);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
      end case;
   end Flush_And_Change_Kinematic_Parameters;

   overriding
   procedure Change_Move_Limits (This : Planner_Wrapper; Limits : Motion_Planner.Motion_Limits) is
   begin
      --  Modules are promised Constraint_Error for an invalid cap in every build, where the planner's precondition
      --  would raise Assertion_Error first wherever assertions are enabled.
      if not Motion_Planner.Motion_Limits_Are_Valid (Limits) then
         raise Constraint_Error with "Move limits must be positive.";
      end if;

      --  Caps only lower parameters that Apply_Global_Delta_Velocity_Limit already limited, so they need no transform.
      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Enqueue_Change_Move_Limits (Limits);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Change_Move_Limits (Limits);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Change_Move_Limits (Limits);
      end case;
   end Change_Move_Limits;

   overriding
   function Get_Move_Limits (This : Planner_Wrapper) return Motion_Planner.Motion_Limits
   is (case This.Target is
         when Primary_Planner_Target  => My_Motion_Planner.Get_Move_Limits,
         when Pause_Planner_Target    => My_Pause_Motion_Planner.Get_Move_Limits,
         when Estimate_Planner_Target => My_Estimating_Motion_Planner.Get_Move_Limits);

   overriding
   procedure Flush_And_Reset_Position
     (This          : Planner_Wrapper;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False) is
   begin
      case This.Target is
         when Primary_Planner_Target  =>
            My_Motion_Planner.Enqueue_Flush_And_Reset_Position
              (Data => Build_Block_End_Data (This, Extra_Data), Pos => New_Position, Ignore_Bounds => Ignore_Bounds);
            Primary_Planner_State.Set_Last_Position (New_Position);
            Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);

         when Pause_Planner_Target    =>
            My_Pause_Motion_Planner.Enqueue_Flush_And_Reset_Position
              (Data => Build_Block_End_Data (This, Extra_Data), Pos => New_Position, Ignore_Bounds => Ignore_Bounds);
            Pause_Planner_State.Set_Last_Position (New_Position);

         when Estimate_Planner_Target =>
            My_Estimating_Motion_Planner.Enqueue_Flush_And_Reset_Position
              (Data => Build_Block_End_Data (This, Extra_Data), Pos => New_Position, Ignore_Bounds => Ignore_Bounds);
            Estimate_Planner_State.Set_Last_Position (New_Position);
            Estimate_Planner_State.Set_Next_Move_Starts_From_Stop (True);
      end case;
   end Flush_And_Reset_Position;

   procedure Prompt_For_Update is
   begin
      My_Web_Server.Wait_For_User_To_Allow_Update;
   end Prompt_For_Update;

   procedure Setup_Planner_Runners
     (Params              : Motion_Planner.Kinematic_Parameters;
      Transform           : Transforms.Kinematic_Transform;
      Start_Position      : Position;
      Reset_Command_Index : Boolean)
   is
      Motor_Map       : constant Transforms.Motor_Position_Map := Transforms.Transform_Linear_Map (Transform);
      Limited_Params  : constant Motion_Planner.Kinematic_Parameters :=
        Apply_Global_Delta_Velocity_Limit (Params, Transform);
      Primary_Started : Boolean := False;
      Pause_Started   : Boolean := False;
   begin
      --  The live flow scale can scale primary-planner motion but not pause plans.
      My_Motion_Planner.Runner.Setup
        (With_Flow_Headroom (Limited_Params), With_Flow_Headroom (Motor_Map), Start_Position);
      Primary_Started := True;
      My_Pause_Motion_Planner.Runner.Setup (Limited_Params, Motor_Map, Start_Position);
      Pause_Started := True;
      My_Step_Generator.Runner.Setup (Transform, Start_Position, Reset_Command_Index);
   exception
      when others =>
         --  Pipeline_Is_Set_Up is still false on partial startup. Stop every planner that did start before the caller
         --  enters the shutdown path.
         if Primary_Started then
            begin
               My_Motion_Planner.Reset;
            exception
               when Tasking_Error =>
                  null;
            end;
         end if;
         if Pause_Started then
            begin
               My_Pause_Motion_Planner.Reset;
            exception
               when Tasking_Error =>
                  null;
            end;
         end if;
         raise;
   end Setup_Planner_Runners;

   function With_Flow_Headroom
     (Params : Motion_Planner.Kinematic_Parameters) return Motion_Planner.Kinematic_Parameters
   is
      Scale  : constant Dimensionless := Maximum_Live_Flow_Scale_Value;
      Result : Motion_Planner.Kinematic_Parameters := Params;
   begin
      --  Leave unscaled planning bit for bit as it was.
      if Scale = 1.0 then
         return Result;
      end if;

      Result.Axial_Velocity_Maxes (E_Axis) := Params.Axial_Velocity_Maxes (E_Axis) / Scale;
      Result.Axial_Acceleration_Maxes (E_Axis) := Params.Axial_Acceleration_Maxes (E_Axis) / Scale;
      Result.Axial_Jerk_Maxes (E_Axis) := Params.Axial_Jerk_Maxes (E_Axis) / Scale;
      Result.Axial_Snap_Maxes (E_Axis) := Params.Axial_Snap_Maxes (E_Axis) / Scale;
      Result.Axial_Crackle_Maxes (E_Axis) := Params.Axial_Crackle_Maxes (E_Axis) / Scale;
      return Result;
   end With_Flow_Headroom;

   function With_Flow_Headroom (Motor_Map : Transforms.Motor_Position_Map) return Transforms.Motor_Position_Map is
      Scale  : constant Dimensionless := Maximum_Live_Flow_Scale_Value;
      Result : Transforms.Motor_Position_Map := Motor_Map;
   begin
      if Scale = 1.0 then
         return Result;
      end if;

      for Motor in Motor_Name loop
         Result (E_Axis, Motor) := Motor_Map (E_Axis, Motor) * Scale;
      end loop;
      return Result;
   end With_Flow_Headroom;

   function Apply_Global_Delta_Velocity_Limit
     (Params : Motion_Planner.Kinematic_Parameters; Transform : Transforms.Kinematic_Transform)
      return Motion_Planner.Kinematic_Parameters
   is
      Result : Motion_Planner.Kinematic_Parameters := Params;
   begin
      if Transforms.Transform_Is_Linear (Transform) then
         return Result;
      end if;

      declare
         Jacobian : constant Transforms.Motor_Jacobian_Bounds := Transforms.Conservative_Jacobian_Bounds (Transform);
         Limit    : Velocity := Velocity'Last;
      begin
         for Motor in Motor_Name loop
            declare
               Projection : Curvature := 0.0 / mm;
            begin
               --  XYZ shapers have normalized nonnegative responses. Summing all global component bounds therefore
               --  remains valid even when the shaped axes are delayed independently.
               for Axis in Axis_Name loop
                  if Axis /= E_Axis then
                     Projection := Projection + Jacobian (Motor, Axis);
                  end if;
               end loop;

               if Projection > 0.0 / mm then
                  Limit :=
                    Velocity'Min
                      (Limit,
                       Global_Delta_Velocity_Safety_Factor
                       * Hardware_Maximum_Deltas_Per_Command (Motor)
                       / (Interpolation_Time * Projection));
               end if;
            end;
         end loop;

         Result.Tangential_Velocity_Max := Velocity'Min (Result.Tangential_Velocity_Max, Limit);
      end;

      return Result;
   end Apply_Global_Delta_Velocity_Limit;

   procedure Catch_Up_Planner_State_Handlers (Executed_Corner_ID : Planner_Corner_ID) is
      Handlers : Module_Instance_Vectors.Vector;
   begin
      Planner_State_Handler_Instances.Snapshot (Handlers);

      for Instance of Handlers loop
         Planner_State_Handler'Class (Instance.Get.Element.all).Catch_Up_Planner_State (Executed_Corner_ID);
      end loop;
   end Catch_Up_Planner_State_Handlers;

   procedure Prepare_Config_For_Save_Handlers is
      Handlers : Module_Instance_Vectors.Vector;
   begin
      Config_Save_Preparer_Instances.Snapshot (Handlers);

      for Instance of Handlers loop
         Config_Save_Preparer'Class (Instance.Get.Element.all).Prepare_Config_For_Save;
      end loop;
   end Prepare_Config_For_Save_Handlers;

   procedure Handle_Cancellation_Handlers
     (Executed_Corner_ID : Planner_Corner_ID; Cancellation_Barrier_ID : Planner_Corner_ID; Current_Position : Position)
   is
      Handlers : Module_Instance_Vectors.Vector;
   begin
      Cancellation_Handler_Instances.Snapshot (Handlers);

      for Instance of Handlers loop
         Cancellation_Handler'Class (Instance.Get.Element.all).Handle_Cancel
           (Executed_Corner_ID, Cancellation_Barrier_ID, Current_Position);
      end loop;
   end Handle_Cancellation_Handlers;

   procedure Publish_Wizard_State;
   --  Broadcast the state of the setup wizard run to every web UI tab.

   protected Wizard_State_Publisher is
      procedure Publish;
      --  See Publish_Wizard_State. The request tasks and the wizard task all publish, and a tab shows each state as it
      --  arrives, so the state is taken and queued in one protected action: a state queued later is never older.
   end Wizard_State_Publisher;

   protected body Wizard_State_Publisher is
      procedure Publish is
      begin
         My_Web_Server.Publish_Wizard_Update (Get_Wizard_State);
      end Publish;
   end Wizard_State_Publisher;

   procedure Publish_Wizard_State is
   begin
      Wizard_State_Publisher.Publish;
   end Publish_Wizard_State;

   function Get_Wizard_State return Virtual_String
   is (Wizards.Snapshot_JSON (Wizard_Run_State.Snapshot));

   type Wizard_Motion_Done_Event is new Extra_Block_Resetting_Data with record
      Number : Wizards.Motion_Number;
   end record;
   --  Ends a setup wizard's motion once the hardware has executed its block and the block-end handlers before it have
   --  run.

   overriding
   procedure Process_After_Block (This : Wizard_Motion_Done_Event; Context : Block_End_Context'Class);

   overriding
   function Describe_Block_End (This : Wizard_Motion_Done_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Setup wizard", others => <>));

   overriding
   procedure Process_After_Block (This : Wizard_Motion_Done_Event; Context : Block_End_Context'Class) is
   begin
      --  The block has only been queued, and the hardware may still be running it. The wizard may next ask the user
      --  about where the machine is, or let them move it, so wait until it has stopped, as the end of an interactive
      --  command does.
      Context.Wait_For_Idle;
      Wizard_Run_State.Motion_Done (This.Number);
   end Process_After_Block;

   type Controller_Wizard_Context is new Wizards.Wizard_Context with null record;
   --  How a wizard run reaches the web UI and the primary planner.

   overriding
   function Ask (This : in out Controller_Wizard_Context; Step : Wizards.Wizard_Step) return Wizards.Wizard_Answer;

   overriding
   procedure Show_Progress (This : in out Controller_Wizard_Context; Step : Wizards.Wizard_Step);

   overriding
   procedure Set_Plot_Series
     (This   : in out Controller_Wizard_Context;
      Plot   : Virtual_String;
      Series : Positive;
      Points : Wizards.Plot_Point_Vectors.Vector);

   overriding
   procedure Run_Motion (This : in out Controller_Wizard_Context; Motion : Wizards.Wizard_Motion'Class);

   overriding
   procedure Log (This : in out Controller_Wizard_Context; Message : Virtual_String);

   overriding
   function Ask (This : in out Controller_Wizard_Context; Step : Wizards.Wizard_Step) return Wizards.Wizard_Answer is
      pragma Unreferenced (This);
      Answer        : Wizards.Wizard_Answer;
      Was_Cancelled : Boolean;
   begin
      Wizard_Run_State.Show_Step (Step, Wanting_Answer => True);
      Publish_Wizard_State;
      Wizard_Run_State.Wait_For_Answer (Answer, Was_Cancelled);
      if Was_Cancelled then
         raise Wizards.Wizard_Cancelled;
      end if;
      Publish_Wizard_State;
      return Answer;
   end Ask;

   overriding
   procedure Show_Progress (This : in out Controller_Wizard_Context; Step : Wizards.Wizard_Step) is
      pragma Unreferenced (This);
   begin
      Wizard_Run_State.Show_Step (Step, Wanting_Answer => False);
      Publish_Wizard_State;
   end Show_Progress;

   overriding
   procedure Set_Plot_Series
     (This   : in out Controller_Wizard_Context;
      Plot   : Virtual_String;
      Series : Positive;
      Points : Wizards.Plot_Point_Vectors.Vector)
   is
      pragma Unreferenced (This);
   begin
      Wizard_Run_State.Set_Plot_Series (Plot, Series, Points);
   end Set_Plot_Series;

   overriding
   procedure Run_Motion (This : in out Controller_Wizard_Context; Motion : Wizards.Wizard_Motion'Class) is
      pragma Unreferenced (This);
      Planner       : constant Planner_Wrapper :=
        (Startup_Mode => False,
         Target       => Primary_Planner_Target,
         Source       => (Kind => Internal_Source),
         Live_Scales  => False);
      Number        : Wizards.Motion_Number;
      Was_Cancelled : Boolean;
   begin
      if Wizard_Run_State.Is_Cancelled then
         raise Wizards.Wizard_Cancelled;
      end if;

      --  As the G-code processor does for a line: wait for planner space outside any module lock, then hold off
      --  cancellation while queuing, so that a cancellation waits for this motion to be queued or discarded.
      My_Motion_Planner.Wait_For_Input_Space;
      select
         Gcode_Cancellation_Barrier.Start_Line;
      else
         raise Wizards.Wizard_Cancelled;
      end select;

      --  A cancellation may have run to completion since the check above, as it does not wait for a wizard that is
      --  not queuing. Its request stays until the run ends, so a run that it cancelled queues nothing more.
      if Wizard_Run_State.Is_Cancelled then
         Gcode_Cancellation_Barrier.Finish_Line;
         raise Wizards.Wizard_Cancelled;
      end if;

      Wizard_Run_State.Begin_Motion (Number);
      begin
         Motion.Execute (Planner);
         Planner.Flush (Wizard_Motion_Done_Event'(Number => Number));
      exception
         when others =>
            --  As for a rejected file line, run what was queued rather than leave it for later motion to start.
            begin
               Planner.Flush;
            exception
               when others =>
                  null;
            end;
            Gcode_Cancellation_Barrier.Finish_Line;
            raise;
      end;
      Gcode_Cancellation_Barrier.Finish_Line;

      --  A cancellation discards the completion event, and ends this wait instead.
      Wizard_Run_State.Wait_For_Motion (Was_Cancelled);
      if Was_Cancelled then
         raise Wizards.Wizard_Cancelled;
      end if;
   end Run_Motion;

   overriding
   procedure Log (This : in out Controller_Wizard_Context; Message : Virtual_String) is
      pragma Unreferenced (This);
   begin
      My_Logger.Log ("Setup wizard: " & Message);
   end Log;

   procedure Hold_Idle_Notifications;
   --  Keep the idle notification receivers, such as the M85 inactivity timer, seeing an active controller.

   procedure Hold_Idle_Notifications is
      Handlers : Module_Instance_Vectors.Vector;
      Notify   : Boolean;
   begin
      Idle_Notification_State.Begin_Hold (Notify);
      if Notify then
         Idle_Notification_Instances.Snapshot (Handlers);
         for Instance of Handlers loop
            Idle_Notification_Receiver'Class (Instance.Get.Element.all).Idle_End;
         end loop;
      end if;
      Idle_Notification_State.Finish_Idle_End;
   exception
      when others =>
         Idle_Notification_State.Finish_Idle_End;
         raise;
   end Hold_Idle_Notifications;

   protected Wizard_Run_Ending is
      procedure End_Run (Phase : Wizards.Run_Phase; Message : Virtual_String)
      with Pre => Phase in Wizards.Finished | Wizards.Failed | Wizards.Cancelled;
      --  End the active setup wizard run as Phase, with Message, and give the G-code queue back. Doing both in one
      --  protected action keeps a stop of the wizard task from coming between them, which would leave the queue
      --  claimed for the next controller run, as End_Abandoned_Wizard_Run then sees no run to end.
   end Wizard_Run_Ending;

   protected body Wizard_Run_Ending is
      procedure End_Run (Phase : Wizards.Run_Phase; Message : Virtual_String) is
      begin
         Wizard_Run_State.End_Run (Phase, Message);
         My_Gcode_Queue.Release_Claim;
      end End_Run;
   end Wizard_Run_Ending;

   procedure Run_Wizards;
   --  Carry out each setup wizard run that Handle_Wizard_Request starts, for as long as the controller runs.

   procedure Run_Wizards is
      Run     : Wizards.Wizard_Run_Holders.Holder;
      Number  : Wizards.Run_Number;
      Context : Controller_Wizard_Context;
   begin
      loop
         Wizard_Run_State.Next_Run (Run, Number);

         declare
            Phase   : Wizards.Run_Phase := Wizards.Finished;
            Message : Virtual_String;
         begin
            --  The queue was claimed for this run only once the G-code processor had finished the last item that it
            --  took, so this task is the only one queuing primary motion until the claim is released.
            Hold_Idle_Notifications;

            begin
               Run.Reference.Run (Context);
               if Wizard_Run_State.Is_Cancelled then
                  Phase := Wizards.Cancelled;
               end if;
            exception
               when Wizards.Wizard_Cancelled =>
                  Phase := Wizards.Cancelled;
               when E : others =>
                  Phase := Wizards.Failed;
                  Message := Conversions.To_Virtual_String (Ada.Exceptions.Exception_Message (E));
                  My_Logger.Log ("Setup wizard failed: " & Message);
            end;

            --  A cancellation resets the planners after this run stopped queuing, so let it finish before G-code
            --  can be queued again.
            Gcode_Cancellation_Barrier.Wait_Until_Not_Cancelling;
            Run.Clear;
            Idle_Notification_State.End_Hold (Last_Command_Executed.Get);
            Wizard_Run_Ending.End_Run (Phase, Message);
            Publish_Wizard_State;
         end;
      end loop;
   end Run_Wizards;

   procedure End_Abandoned_Wizard_Run;
   --  End the wizard task's session, as it stops, together with a run that it left or that was started too late for
   --  it to take, and give the G-code queue back.

   procedure End_Abandoned_Wizard_Run is
      Ended_Run : Boolean;
   begin
      Wizard_Run_State.Close ("Prunt stopped while the wizard was running.", Ended_Run);
      if Ended_Run then
         My_Gcode_Queue.Release_Claim;
         Publish_Wizard_State;
      end if;
   end End_Abandoned_Wizard_Run;

   procedure Find_Wizard
     (ID          : Virtual_String;
      Provider    : out My_Modules.Module_Instance_Shared_Pointers.Ref;
      Declaration : out Wizards.Wizard_Declaration;
      Found       : out Boolean);
   --  Find the running module that offers wizard ID.

   procedure Find_Wizard
     (ID          : Virtual_String;
      Provider    : out My_Modules.Module_Instance_Shared_Pointers.Ref;
      Declaration : out Wizards.Wizard_Declaration;
      Found       : out Boolean)
   is
      Handlers : Module_Instance_Vectors.Vector;
   begin
      Found := False;
      Provider := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
      Wizard_Provider_Instances.Snapshot (Handlers);
      for Instance of Handlers loop
         for D of My_Modules.Wizard_Provider'Class (Instance.Get.Element.all).Wizard_Declarations loop
            if D.ID = ID then
               Provider := Instance;
               Declaration := D;
               Found := True;
               return;
            end if;
         end loop;
      end loop;
   end Find_Wizard;

   function Get_Wizard_List_Revision return Natural
   is (Wizard_Provider_Instances.Revision);

   function Get_Wizard_List return Virtual_String is
      Handlers : Module_Instance_Vectors.Vector;
      Result   : JSON.JSON_Array;
   begin
      Wizard_Provider_Instances.Snapshot (Handlers);
      for Instance of Handlers loop
         declare
            Provider : My_Modules.Wizard_Provider'Class renames
              My_Modules.Wizard_Provider'Class (Instance.Get.Element.all);
         begin
            for Declaration of Provider.Wizard_Declarations loop
               JSON.Append
                 (Result,
                  Wizards.Declaration_JSON
                    (Declaration, Provider.Wizard_Availability (Declaration.ID, Wizards.String_Maps.Empty_Map)));
            end loop;
         end;
      end loop;
      return JSON.Write (JSON.Create (Result));
   end Get_Wizard_List;

   procedure Handle_Wizard_Request
     (Action : String; Request : Virtual_String; Status : out Positive; Response : out Virtual_String)
   is
      use type JSON.JSON_Value_Type;
      use type Wizards.Run_Number;
      use type Wizards.Runner_Session;

      Parsed : constant JSON.Read_Result := JSON.Read (Request);

      function Field (Name : Virtual_String) return Virtual_String
      is (if JSON.Has_Field (Parsed.Value, Name)
            and then JSON.Kind (JSON.Get (Parsed.Value, Name)) = JSON.JSON_String_Type
          then Virtual_String'(JSON.Get (Parsed.Value, Name))
          else "");
      --  Return the string field Name of the request, or an empty string.

      function Run_Field return Wizards.Run_Number;
      --  Return the run that the request names. Raises Constraint_Error if it names none.

      function Run_Field return Wizards.Run_Number
      is (Wizards.Run_Number'Value (Conversions.To_UTF_8_String (Field ("Run"))));

      procedure Reply (Code : Positive; Text : Virtual_String);

      procedure Reply (Code : Positive; Text : Virtual_String) is
      begin
         Status := Code;
         Response := Text;
      end Reply;

      procedure Start;
      procedure Answer;
      procedure Cancel;
      procedure Dismiss;

      procedure Start is
         ID          : constant Virtual_String := Field ("Wizard");
         Provider    : My_Modules.Module_Instance_Shared_Pointers.Ref;
         Declaration : Wizards.Wizard_Declaration;
         Found       : Boolean;
         Parameters  : Wizards.Wizard_Parameters;
         Claimed     : Boolean;
         Accepted    : Boolean;
         Number      : Wizards.Run_Number;
         Session     : constant Wizards.Runner_Session := Wizard_Run_State.Current_Session;
         --  Taken before the provider is found, so that Begin_Run refuses the run if the wizard task, and the modules
         --  that it serves, stopped since.
      begin
         if Shutdown_In_Progress or else Session = 0 then
            Reply (503, "Setup wizards can only run while Prunt is running.");
            return;
         end if;

         Find_Wizard (ID, Provider, Declaration, Found);
         if not Found then
            Reply (404, "No running module offers this setup wizard.");
            return;
         end if;

         if JSON.Has_Field (Parsed.Value, "Parameters") then
            declare
               Given : constant JSON.JSON_Value := JSON.Get (Parsed.Value, "Parameters");

               procedure Add (Name : Virtual_String; Value : JSON.JSON_Value);

               procedure Add (Name : Virtual_String; Value : JSON.JSON_Value) is
               begin
                  if JSON.Kind (Value) = JSON.JSON_String_Type then
                     Parameters.Include (Name, JSON.Get (Value));
                  end if;
               end Add;
            begin
               if JSON.Kind (Given) = JSON.JSON_Object_Type then
                  JSON.Map_JSON_Object (Given, Add'Access);
               end if;
            end;
         end if;

         for Parameter of Declaration.Parameters loop
            if not Parameters.Contains (Parameter.Name)
              or else not Parameter.Options.Contains (Parameters (Parameter.Name))
            then
               Reply (400, "The wizard needs a valid value for " & Parameter.Name & ".");
               return;
            end if;
         end loop;

         declare
            Wizard  : My_Modules.Wizard_Provider'Class renames
              My_Modules.Wizard_Provider'Class (Provider.Get.Element.all);
            Problem : constant Virtual_String := Wizard.Wizard_Availability (ID, Parameters);
         begin
            if not Problem.Is_Empty then
               Reply (409, Problem);
               return;
            end if;

            if Gcode_Cancellation_Barrier.Is_Cancellation_Active then
               Reply (409, "A cancellation is in progress.");
               return;
            end if;

            My_Gcode_Queue.Try_Claim (Declaration.Title & " is running.", Claimed);
            if not Claimed then
               Reply
                 (409,
                  (if My_Gcode_Queue.Claim_Reason.Is_Empty
                   then "A setup wizard can not start while G-code is queued or running."
                   else My_Gcode_Queue.Claim_Reason));
               return;
            end if;

            begin
               Wizard_Run_State.Begin_Run
                 (Session,
                  ID,
                  Declaration.Title,
                  Parameters,
                  Wizard.Create_Wizard_Run (Provider, ID, Parameters),
                  Number,
                  Accepted);
            exception
               when others =>
                  My_Gcode_Queue.Release_Claim;
                  raise;
            end;

            if not Accepted then
               My_Gcode_Queue.Release_Claim;
               if Wizard_Run_State.Current_Session = Session then
                  Reply (409, "Another setup wizard is running.");
               else
                  Reply (503, "Setup wizards can only run while Prunt is running.");
               end if;
               return;
            end if;
         end;

         Publish_Wizard_State;
         Reply
           (200,
            "{""Run"":"""
            & Conversions.To_Virtual_String (Ada.Strings.Fixed.Trim (Number'Image, Ada.Strings.Both))
            & """}");
      end Start;

      procedure Answer is
         Result : Wizards.Answer_Result;
      begin
         Wizard_Run_State.Submit_Answer
           (Run_Field,
            Wizards.Step_Number'Value (Conversions.To_UTF_8_String (Field ("Sequence"))),
            Wizards.Parse_Answer
              (Field ("Action"),
               (if JSON.Has_Field (Parsed.Value, "Values") then JSON.Get (Parsed.Value, "Values") else JSON.Create)),
            Result);

         case Result is
            when Wizards.Answer_Accepted       =>
               Reply (200, "{}");

            when Wizards.Answer_Stale          =>
               Reply (409, "This step is no longer shown. The page will show the current one.");

            when Wizards.Answer_Not_Wanted     =>
               Reply (409, "This step has already been answered.");

            when Wizards.Answer_Unknown_Action =>
               Reply (400, "This step does not offer that action.");
         end case;
      end Answer;

      procedure Cancel is
         Snapshot  : constant Wizards.Run_Snapshot := Wizard_Run_State.Snapshot;
         Succeeded : Boolean;
      begin
         if Snapshot.Run /= Run_Field or else Snapshot.Phase not in Wizards.Active_Run_Phase then
            Reply (409, "This setup wizard is not running.");
            return;
         end if;

         Cancel_Gcode (Succeeded);
         if Succeeded then
            Reply (200, "{}");
         else
            Reply (409, "The setup wizard could not be cancelled.");
         end if;
      end Cancel;

      procedure Dismiss is
         Accepted : Boolean;
      begin
         Wizard_Run_State.Dismiss (Run_Field, Accepted);
         if Accepted then
            Publish_Wizard_State;
            Reply (200, "{}");
         else
            Reply (409, "Only a setup wizard that has ended can be dismissed.");
         end if;
      end Dismiss;
   begin
      if not Parsed.Success or else JSON.Kind (Parsed.Value) /= JSON.JSON_Object_Type then
         Reply (400, "The request is not a JSON object.");
      elsif Action = "start" then
         Start;
      elsif Action = "answer" then
         Answer;
      elsif Action = "cancel" then
         Cancel;
      elsif Action = "dismiss" then
         Dismiss;
      else
         Reply (404, "Unknown setup wizard request.");
      end if;
   exception
      when Constraint_Error =>
         Reply (400, "The request names no valid run or step.");
      when E : Wizards.Wizard_Answer_Error =>
         Reply (400, Conversions.To_Virtual_String (Ada.Exceptions.Exception_Message (E)));
   end Handle_Wizard_Request;

   procedure Run is
      Active_Module_Instances : Module_Instance_Maps.Map := [];
      Motion_Idle_Confirmed   : Boolean := True;
      --  True when the hardware is known to have executed every command up to Shutdown_Command_Index, so shutdown
      --  can fence module output changes with a further stationary command. Run starts with the hardware as
      --  Start_Hardware leaves it, so a run that never set up its pipeline has nothing for Soft_Halt to confirm.
      Shutdown_Command_Index  : Command_Index := 0;
      Runtime_Workers_Stopped : Boolean := True;

      procedure Stop_Runtime_Pipeline;
      --  Release blocked planner calls and halt motion before joining the per-run workers.

      procedure Reset_Runtime_State;
      --  Reset runtime queues, planner state, and execution tracking for a fresh controller run.

      procedure Setup_Runtime_Pipeline;
      --  Configure the motion planner and step generator using the active kinematics module.

      procedure Attempt_Start (Started : out Boolean);
      --  Initialize configured modules and start them if no configuration errors are reported.

      procedure Clear_Active_Modules;
      --  Stop and release all active module instances in reverse startup order.

      procedure Process_Gcode_Queue;
      --  Process queued G-code items until the surrounding task is aborted.

      type Run_End_Reason is (Reload_Requested, Power_Off_Requested, Error_Reported);

      procedure Restart_Hardware;
      --  Stop and start the hardware. An emergency stop from now on counts as stopping it again. Run starts the
      --  hardware only through this. After an emergency stop during the restart, which Start_Hardware may have undone,
      --  stop the hardware again and raise Hardware_Communication_Error, so it stays stopped until the next reload.
      --  Only stop it, and raise, once a module worker has been abandoned.

      procedure Safe_Shutdown (Power_Off : Boolean; Reset_Succeeded : out Boolean; Reconnect : Boolean := False);
      --  Stop all remaining hardware users and settle disabled outputs. Then cut smart plug power if requested,
      --  otherwise reset the board. Also cut smart plug power if shutdown fails. After an emergency stop, only release
      --  the modules and leave the hardware stopped until a reload resets it. If the board does not answer, report
      --  that as a recoverable error and release the modules, so that Run waits for a reload to try again.

      procedure Wait_For_Reload_Or_Error (Reason : out Run_End_Reason; Already_Stopped : Boolean := False);
      --  Wait for a control request or error without performing teardown in an abortable region.

      procedure Wait_For_Run_End (Started : Boolean; Reason : out Run_End_Reason);
      --  Join all per-run workers before shutting down hardware.

      procedure Stop_Runtime_Pipeline is
         Errors : Cleanup_Exceptions.Holder;
      begin
         if Pipeline_Is_Set_Up then
            --  Halt motion even when a planner reset fails. A planner whose Runner died on a planning exception
            --  raises Tasking_Error from the reset rendezvous. The dying Runner discards its blocks and wakes their
            --  consumers itself, and the fallback termination handler reports its exception.
            begin
               My_Motion_Planner.Reset;
            exception
               when Tasking_Error =>
                  null;
               when E : others =>
                  Errors.Save (E);
            end;
            begin
               My_Step_Generator.Soft_Halt (Motion_Idle_Confirmed, Shutdown_Command_Index);
            exception
               when E : others =>
                  Motion_Idle_Confirmed := False;
                  Errors.Save (E);
            end;
            begin
               My_Pause_Motion_Planner.Reset;
            exception
               when Tasking_Error =>
                  null;
               when E : others =>
                  Errors.Save (E);
            end;
            Errors.Reraise;
            Pipeline_Is_Set_Up := False;
         end if;
      exception
         when others =>
            Cut_Smart_Plug_Power;
            raise;
      end Stop_Runtime_Pipeline;

      procedure Reset_Runtime_State is
      begin
         Stop_Runtime_Pipeline;
         Gcode_Processor_Is_Running := False;
         Primary_Planner_State.Reset;
         Pause_Planner_State.Reset;
         Pause_Default_State.Reset;
         Last_Command_Executed.Reset
           (Startup_Position,
            Reset_Command_Index => True,
            Corner              => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);
         Idle_Notification_State.Reset;
         My_Gcode_Queue.Cancel_All;
         Gcode_Command_Lifecycle.Reset;
      end Reset_Runtime_State;

      procedure Setup_Runtime_Pipeline is
         Kinematics_Instance_Ref    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           Active_Module_Instances ("Kinematics");
         Kinematics_Instance        : My_Default_Modules_Children.Kinematics.Module_Instance_Interface'Class renames
           My_Default_Modules_Children.Kinematics.Module_Instance_Interface'Class
             (Kinematics_Instance_Ref.Get.Element.all);
         Input_Shapers_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           Active_Module_Instances ("Input Shapers");
         Input_Shapers_Instance     : My_Default_Modules_Children.Input_Shapers.Module_Instance_Interface'Class renames
           My_Default_Modules_Children.Input_Shapers.Module_Instance_Interface'Class
             (Input_Shapers_Instance_Ref.Get.Element.all);

         Startup_Configuration : constant My_Default_Modules_Children.Kinematics.Motion_Planner_Configuration :=
           Kinematics_Instance.Get_Default_Motion_Planner_Configuration;
         Startup_Transform     : constant Transforms.Kinematic_Transform := Startup_Configuration.Transform;
         Startup_Parameters    : constant Motion_Planner.Kinematic_Parameters :=
           Apply_Global_Delta_Velocity_Limit
             ((Startup_Configuration.Parameters
               with delta Axial_Shapers => Input_Shapers_Instance.Get_Current_Axial_Shapers),
              Startup_Transform);
      begin
         Current_Kinematic_Transform := Startup_Transform;
         --  Before the planners are set up, which plan E with room for it.
         Maximum_Live_Flow_Scale_Value := Startup_Configuration.Maximum_Live_Flow_Scale;
         --  Hardware command history starts over on a reload. Startup's empty homing-update block must not wait
         --  for the last command from the previous run before the G-code processor can start.
         Setup_Planner_Runners
           (Startup_Parameters,
            Current_Kinematic_Transform,
            Start_Position      => Startup_Position,
            Reset_Command_Index => True);
         --  Track the running worker before the first hardware call, so a startup communications failure still
         --  halts it before shutdown tries to execute operations on the stopped worker.
         Pipeline_Is_Set_Up := True;

         Primary_Planner_State.Set_Last_Kinematic_Parameters (Startup_Parameters);
         Primary_Planner_State.Set_Last_Position (Startup_Position);
         Pause_Planner_State.Set_Last_Kinematic_Parameters (Startup_Parameters);
         Pause_Planner_State.Set_Last_Position (Startup_Position);
         Pause_Default_State.Set_Last_Kinematic_Parameters (Startup_Parameters);
         Pause_Default_State.Set_Last_Position (Startup_Position);
         Last_Command_Executed.Reset
           (Startup_Position,
            Reset_Command_Index => True,
            Corner              => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);
         Reset_Position ([others => 0.0]);
      end Setup_Runtime_Pipeline;

      procedure Attempt_Start (Started : out Boolean) is
         use type Ada.Tags.Tag;

         Had_Error : Boolean := False;

         procedure Report_Config_Error (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String);
         --  Log a startup configuration error and mark the current start attempt as failed.

         procedure Report_Config_Error (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String) is
         begin
            My_Logger.Log ("Startup error: " & Conversions.To_Virtual_String (Path'Image) & ": " & Message);
            Had_Error := True;
         end Report_Config_Error;

         Startup_Planner : constant Planner_Wrapper :=
           (Startup_Mode => True,
            Target       => Primary_Planner_Target,
            Source       => (Kind => Internal_Source),
            Live_Scales  => False);

         function Is_Motion (Module_Name : Virtual_String) return Boolean
         is (Module_Maps.Element (Active_Modules, Module_Name)'Tag = My_Default_Modules_Children.Motion.Module'Tag);
         --  Return whether Module_Name is the Motion module.

         procedure Load_Pause_Handlers;
         --  Load the pause handlers, Motion first. Motion's park then goes first, so its return comes last, as resume
         --  handlers run in reverse. The machine parks while it is as the print left it, for example with the
         --  extruder still hot enough to retract, and only returns once every other handler has restored its state,
         --  for example once a heater is back from its pause target.

         procedure Load_Pause_Handlers is
            Handlers : Module_Instance_Vectors.Vector;
         begin
            for Motion_Pass in reverse Boolean loop
               for C in Active_Module_Instances.Iterate loop
                  if Module_Instance_Maps.Element (C).Get.Element.all in Pause_Handler'Class
                    and then Is_Motion (Module_Instance_Maps.Key (C)) = Motion_Pass
                  then
                     Handlers.Append (Module_Instance_Maps.Element (C));
                  end if;
               end loop;
            end loop;

            Pause_Handler_Instances.Load (Handlers);
         end Load_Pause_Handlers;
      begin
         if Emergency_Stop_In_Effect then
            --  The restart that led here may have erased the emergency stop's error, or left the hardware stopped.
            Report_Emergency_Stop ("Emergency stop requested while Prunt was starting.");
            Started := False;
            return;
         end if;

         if My_Default_Modules.Worker_Was_Abandoned then
            --  The abandoned worker may still return from its hardware call and carry on with the released module's
            --  settings, so no new module may use the hardware alongside it.
            Report_External_Error
              ("A background task of a released module did not stop and may still be running. Restart Prunt to start "
               & "again.",
               Is_Fatal => False);
            Started := False;
            return;
         end if;

         Active_Module_Instances :=
           Recursive_Module_Initialization
             (Report_Config_Error'Access,
              Active_Config_File,
              Log_Dependency_Tree => False,
              Use_Scratch_Status  => False);

         if Had_Error then
            My_Logger.Log ("Prunt could not start due to configuration errors.");
            Clear_Active_Modules;
            Started := False;
         else
            Setup_Runtime_Pipeline;
            Estimates.Refresh_Module_Config;
            Extrusion_Validator_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in Extrusion_Setpoint_Validator'Class =>
                    Instance]);
            Motion_Preparer_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in My_Modules.Motion_Preparer'Class =>
                    Instance]);
            Load_Pause_Handlers;
            Planner_State_Handler_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in Planner_State_Handler'Class =>
                    Instance]);
            Config_Save_Preparer_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in Config_Save_Preparer'Class =>
                    Instance]);
            Cancellation_Handler_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in Cancellation_Handler'Class =>
                    Instance]);
            Idle_Notification_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in Idle_Notification_Receiver'Class =>
                    Instance]);
            Wizard_Provider_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element.all in My_Modules.Wizard_Provider'Class =>
                    Instance]);
            Live_Control_Instances.Load
              (Module_Instance_Vectors.Vector'
                 [for Instance of
                      Active_Module_Instances
                      when Instance.Get.Element'Tag = My_Default_Modules_Children.Heaters.Module_Instance'Tag =>
                    Instance]);

            --  The live scales are the user's choice for this run of the controller.
            My_Step_Generator.Set_Live_Feedrate_Scale (1.0);
            My_Step_Generator.Set_Live_Flow_Scale (1.0);

            --  Enable temperature limits before slower hardware setup such as motor-driver register writes.
            --  The thermistor module has no module dependencies, so it can start ahead of the dependency order.
            for M of Active_Module_Instances loop
               if M.Get.Element'Tag = My_Default_Modules_Children.Thermistors.Module_Instance'Tag then
                  My_Modules.Module_Instance'Class (M.Get.Element.all).Start (M.Weak, Startup_Planner);
               end if;
            end loop;
            for M of Active_Module_Instances loop
               if M.Get.Element'Tag /= My_Default_Modules_Children.Thermistors.Module_Instance'Tag then
                  My_Modules.Module_Instance'Class (M.Get.Element.all).Start (M.Weak, Startup_Planner);
               end if;
            end loop;

            Idle_Notification_State.Publish_Completion_When_Inactive (Last_Command_Executed.Get);

            Started := True;
         end if;
      exception
         when Hardware_Communication_Error =>
            --  The adapter has already reported the error. Use the common shutdown path even if startup only
            --  configured part of the hardware.
            Started := False;
         when E : Hardware_Config_Mismatch_Error =>
            --  The configuration can be corrected and reloaded in-process, which a fatal error would not allow.
            Report_External_Error (E, Is_Fatal => False);
            Started := False;
         when E : others =>
            Report_External_Error (E);
            Started := False;
      end Attempt_Start;

      procedure Clear_Active_Modules is
         Failed : Boolean := False;
      begin
         Estimates.Stop;
         Extrusion_Validator_Instances.Clear;
         Motion_Preparer_Instances.Clear;
         Pause_Handler_Instances.Clear;
         Planner_State_Handler_Instances.Clear;
         Config_Save_Preparer_Instances.Clear;
         Cancellation_Handler_Instances.Clear;
         Idle_Notification_Instances.Clear;
         Wizard_Provider_Instances.Clear;
         Live_Control_Instances.Clear;
         while not Active_Module_Instances.Is_Empty loop
            begin
               declare
                  Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
                    Active_Module_Instances.Last_Element;
                  pragma Unreferenced (Instance);
               begin
                  --  Remove the map entry before releasing the last reference, so a failing finalizer cannot prevent
                  --  the remaining modules from being released.
                  Active_Module_Instances.Delete (Active_Module_Instances.Last_Key);
               end;
            exception
               when E : others =>
                  Report_External_Error (E, Is_Fatal => False);
                  Motion_Idle_Confirmed := False;
                  if not Failed then
                     Cut_Smart_Plug_Power;
                  end if;
                  Failed := True;
            end;
         end loop;
      end Clear_Active_Modules;

      procedure Process_Gcode_Queue is
         Gcode_Rejection_Retry_Delay : constant Duration := 0.1;

         procedure Dispatch_Gcode_Command (Args : in out Gcode_Arguments.Arguments; Planner : Planner_Wrapper);

         procedure Process_Gcode_Line (Line : Virtual_String; Planner : Planner_Wrapper);

         function Active_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref;
         --  Return the active module instance with Tag, or raise Gcode_Bad_Inputs_Error if there is none.

         procedure Run_Machine_Control
           (Request : Machine_Control.Request; Beside_File : Boolean; Planner : Planner_Wrapper);
         --  Run a queued machine control request, a Machine_Control.Idle_Request_Kind, on the module that does it, as
         --  Process_Gcode_Line runs a line on the module that handles it. Beside_File is True when a file was queued
         --  after the request, or still runs, which the request missed as it came, and the request then fails.

         procedure Process_Next_Gcode_Item (Stopped : out Boolean);

         File_Run : File_Run_ID := 0;
         --  The run of the file that started last, see Estimates.Start_For_File.

         procedure Dispatch_Gcode_Command (Args : in out Gcode_Arguments.Arguments; Planner : Planner_Wrapper) is
            Command_Identifier : constant Gcode_Command_Identifier := Extract_Command_Identifier (Args);
            Module_Name        : constant Virtual_String :=
              Find_Module_Name (Active_Module_Gcode_Dispatch_Map, Command_Identifier, Args);
         begin
            if Module_Name.Is_Empty then
               raise Gcode_Bad_Inputs_Error with "No active module can handle the requested G-code command.";
            end if;

            My_Modules.Module_Instance'Class (Active_Module_Instances (Module_Name).Get.Element.all).Gcode_Dispatch
              (Self_Ref           => Active_Module_Instances (Module_Name),
               Args               => Args,
               Planner            => Planner,
               Command_Identifier => Command_Identifier);
         end Dispatch_Gcode_Command;

         procedure Process_Gcode_Line (Line : Virtual_String; Planner : Planner_Wrapper) is
            Args : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
         begin
            if Line_Is_Empty (Args) then
               return;
            end if;

            Dispatch_Gcode_Command (Args, Planner);

            Gcode_Arguments.Validate_All_Consumed (Args);
         end Process_Gcode_Line;

         function Active_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref is
            use type Ada.Tags.Tag;
         begin
            for Instance of Active_Module_Instances loop
               if Instance.Get.Element'Tag = Tag then
                  return Instance;
               end if;
            end loop;

            raise Gcode_Bad_Inputs_Error with "No active module can handle the requested machine control.";
         end Active_Instance;

         procedure Run_Machine_Control
           (Request : Machine_Control.Request; Beside_File : Boolean; Planner : Planner_Wrapper)
         is
            use all type Machine_Control.Request_Kind;

            package Motion renames My_Default_Modules_Children.Motion;
            package Homing renames My_Default_Modules_Children.Homing;
            package Motor_Drivers renames My_Default_Modules_Children.Motor_Drivers;
         begin
            --  The request was accepted while the machine was idle, but a file was queued before the request could
            --  start, or had just started. Moving or switching motors now would happen as the file runs, which the
            --  user can not have meant, and Submit_Machine_Control would have refused the request at another moment.
            if Beside_File then
               raise Gcode_Bad_Inputs_Error
                 with "A file was started before this request could run, so it did not run.";
            end if;

            case Request.Kind is
               when Jog_Request                 =>
                  Motion.Jog
                    (Self_Ref => Active_Instance (Motion.Module_Instance'Tag),
                     Planner  => Planner,
                     Axis     => Request.Axis,
                     Distance => Request.Distance,
                     Feedrate => Request.Feedrate);

               when Home_Request                =>
                  Homing.Home_Axes
                    (Self_Ref => Active_Instance (Homing.Module_Instance'Tag),
                     Planner  => Planner,
                     X        => Request.Axes (X_Axis),
                     Y        => Request.Axes (Y_Axis),
                     Z        => Request.Axes (Z_Axis));

               when Motors_Off_Request          =>
                  Motor_Drivers.Disable_All_Motors (Active_Instance (Motor_Drivers.Module_Instance'Tag), Planner);

               when Motors_On_Request           =>
                  Motor_Drivers.Enable_All_Motors (Active_Instance (Motor_Drivers.Module_Instance'Tag), Planner);

               when Machine_Control.Live_Request_Kind =>
                  raise Program_Error with "Live machine control requests are never queued.";
            end case;
         end Run_Machine_Control;

         procedure Process_Next_Gcode_Item (Stopped : out Boolean) is
            use type Gcode_Queues.Queue_Item_Kind;

            Line           : Virtual_String;
            Queue_Source   : Gcode_Queues.Queue_Item_Source;
            End_Of_Item    : Boolean;
            Queue_Stopped  : Boolean;
            Active_Planner : Planner_Wrapper;
            Beside_File    : Boolean := False;
            --  For a control request, whether a file was queued in front of it or is still running, see
            --  Run_Machine_Control.
            File_Started   : Boolean := False;
            --  Whether this line has started the run of its file, see Estimates.Start_For_File.
         begin
            My_Gcode_Queue.Get_Next_Line (Line, Queue_Source, End_Of_Item, Queue_Stopped);

            if Queue_Stopped then
               Stopped := True;
               return;
            end if;

            if Queue_Source.Kind = Gcode_Queues.Estimate_Item then
               --  As for a line, so that a cancellation either drops the request or stops the estimate it starts.
               select
                  Gcode_Cancellation_Barrier.Start_Line;
               else
                  Gcode_Cancellation_Barrier.Wait_Until_Not_Cancelling;
                  Stopped := False;
                  return;
               end select;

               begin
                  if not My_Gcode_Queue.Line_Is_Stale (Queue_Source) then
                     --  Every line queued before it has been dispatched, so the modules hold the state that a file
                     --  started now would see.
                     Estimates.Start_For_Idle_File (Queue_Source.File_Name, Active_Module_Instances);
                  end if;
                  Gcode_Cancellation_Barrier.Finish_Line;
               exception
                  when others =>
                     Gcode_Cancellation_Barrier.Finish_Line;
                     raise;
               end;
               Stopped := False;
               return;
            end if;

            if Queue_Source.Kind = Gcode_Queues.Control_Item then
               --  The queue refuses a request while a file is being read, and Submit_Machine_Control while one runs,
               --  but a request made as the last line of a file left the queue can pass both before the file is
               --  tracked. Every line removed before the request has been dispatched by now.
               declare
                  Running_Name : Virtual_String;
                  Running_Line : File_Line_Count;
                  Running      : Boolean;
               begin
                  Estimates.Running_File (Running_Name, Running_Line, Running);
                  Beside_File := Queue_Source.Beside_File or else Running;
               end;
            end if;

            Active_Planner :=
              (Startup_Mode => False,
               Target       => Primary_Planner_Target,
               Source       =>
                 (case Queue_Source.Kind is
                    when Gcode_Queues.Command_Item                           =>
                      (Kind => Interactive_Source, Command_ID => Queue_Source.Command_ID),
                    when Gcode_Queues.Control_Item =>
                      (Kind => Interactive_Source, Command_ID => Queue_Source.Request_ID),
                    when Gcode_Queues.File_Item | Gcode_Queues.Estimate_Item =>
                      (Kind        => File_Source,
                       File_Name   => Queue_Source.File_Name,
                       Line_Number => Queue_Source.Line_Number,
                       Run         => File_Run)),
               Live_Scales  => Queue_Source.Kind /= Gcode_Queues.Control_Item);

            Retry_Line : loop
               --  Modules such as Motion enqueue planner input from inside their protected operations. The step
               --  generator takes those modules' locks before it releases its current block, to run pause handlers and
               --  block-end handlers such as M500's state catch-up, and a full queue can not drain until it does. Wait
               --  for planner space here, outside any module and before starting the line, so that a line never waits
               --  for queue space while holding a lock the step generator needs.
               My_Motion_Planner.Wait_For_Input_Space;

               select
                  Gcode_Cancellation_Barrier.Start_Line;
               else
                  Gcode_Cancellation_Barrier.Wait_Until_Not_Cancelling;
                  Stopped := False;
                  return;
               end select;

               declare
                  Corner_ID_Before_Line : constant Planner_Corner_ID := My_Motion_Planner.Get_Last_Assigned_Corner_ID;
                  --  Accepted planner input gets a corner ID, and nothing is left unflushed when a direct command or
                  --  request starts, so this shows whether the line queued anything.
               begin
                  --  The line was removed from the queue before Start_Line, so a cancellation may have run to
                  --  completion in between without waiting for it. A completed cancellation has cleared the queue, and
                  --  the queue stamps each line as it is removed, so a line from before that clear is dropped here.
                  if My_Gcode_Queue.Line_Is_Stale (Queue_Source) then
                     Gcode_Cancellation_Barrier.Finish_Line;
                     Stopped := False;
                     return;
                  end if;

                  if Queue_Source.Kind = Gcode_Queues.File_Item
                    and then Queue_Source.Line_Number <= 1
                    and then not File_Started
                  then
                     --  No line of the file has been dispatched yet, so the modules hold the state its first line
                     --  sees. A file with no lines comes as line 0 and is tracked too, so that it is shown to finish.
                     --  This is after the stale check, so that a cancelled file is neither estimated nor shown to run.
                     Estimates.Start_For_File (Queue_Source.File_Name, Active_Module_Instances, File_Run);
                     Active_Planner.Source.Run := File_Run;
                     File_Started := True;
                  end if;

                  if Queue_Source.Kind = Gcode_Queues.Control_Item then
                     Run_Machine_Control (Queue_Source.Request, Beside_File, Active_Planner);
                  elsif Queue_Source.Kind = Gcode_Queues.File_Item and then not Queue_Source.Read_Failure.Is_Empty then
                     --  The queue has already ended the file at this line, and the end of the item below ends it here
                     --  as a rejected line would.
                     My_Logger.Log
                       ("["
                        & Queue_Source.File_Name
                        & ":"
                        & Conversions.To_Virtual_String
                            (Ada.Strings.Fixed.Trim (Queue_Source.Line_Number'Image, Ada.Strings.Both))
                        & "] Could not read G-code line, so the file was stopped ("
                        & Queue_Source.Read_Failure
                        & ")");
                  else
                     Process_Gcode_Line (Line, Active_Planner);
                  end if;

                  if End_Of_Item then
                     --  A control request beside a file has failed above, so every request that gets here ends as a
                     --  command does.
                     if Queue_Source.Kind in Gcode_Queues.Command_Item | Gcode_Queues.Control_Item then
                        Flush_Final_Interactive_Command (Active_Planner);
                     else
                        Active_Planner.Flush;
                     end if;
                  end if;

                  if Queue_Source.Kind = Gcode_Queues.File_Item then
                     Estimates.Track_Line (Queue_Source.Line_Number, File_Ended => End_Of_Item);
                  end if;

                  Gcode_Cancellation_Barrier.Finish_Line;
                  exit Retry_Line;
               exception
                  when Gcode_Temporarily_Rejected_Error =>
                     --  The line was not accepted. Force already-accepted work toward execution, then retry after
                     --  leaving the cancellation barrier so cancellation can interrupt the polling delay.
                     Active_Planner.Flush;
                     Gcode_Cancellation_Barrier.Finish_Line;
                     delay Gcode_Rejection_Retry_Delay;

                  when E : Gcode_Bad_Inputs_Error | Gcode_Arguments.Parse_Error =>
                     declare
                        Message : constant Virtual_String :=
                          Conversions.To_Virtual_String (Ada.Exceptions.Exception_Message (E));
                        Changed : Boolean;
                     begin
                        if Active_Planner.Source.Kind = Interactive_Source then
                           Gcode_Command_Lifecycle.Mark_Terminal (Active_Planner.Source.Command_ID, Changed);
                           if Changed then
                              Publish_Gcode_Command_Update (Active_Planner.Source.Command_ID, Failed, Message);
                           end if;
                        else
                           My_Logger.Log
                             ("["
                              & Queue_Source.File_Name
                              & ":"
                              & Conversions.To_Virtual_String
                                  (Ada.Strings.Fixed.Trim (Queue_Source.Line_Number'Image, Ada.Strings.Both))
                              & "] Rejected G-code line: "
                              & Line
                              & " ("
                              & Message
                              & ")");
                        end if;
                     end;
                     if Queue_Source.Kind = Gcode_Queues.File_Item then
                        My_Gcode_Queue.Cancel_File;
                        Active_Planner.Flush;
                        Estimates.Track_Line (Queue_Source.Line_Number, File_Ended => True);
                     elsif not (Queue_Source.Kind = Gcode_Queues.Control_Item and then Beside_File)
                       and then My_Motion_Planner.Get_Last_Assigned_Corner_ID /= Corner_ID_Before_Line
                     then
                        --  A module may have queued motion before rejecting the line, such as the first corner of a
                        --  compound move whose second corner it rejects. Queued motion can not be taken back and the
                        --  planner's last position already includes it, so end the block here and run it now, as for a
                        --  file, rather than with the next command. A request beside a file has queued nothing, and
                        --  must not add a stop in front of the file. A line that queued nothing needs no block either,
                        --  which would count as machine activity, for example for the M85 inactivity timeout.
                        Active_Planner.Flush;
                     end if;
                     Gcode_Cancellation_Barrier.Finish_Line;
                     exit Retry_Line;

                  when others =>
                     Gcode_Cancellation_Barrier.Finish_Line;
                     raise;
               end;
            end loop Retry_Line;

            Stopped := False;
         end Process_Next_Gcode_Item;
      begin
         loop
            declare
               Stopped : Boolean;
            begin
               Process_Next_Gcode_Item (Stopped);
               exit when Stopped;
               --  Only now, when this task has stopped queuing for the item, even between retries of its line, may a
               --  setup wizard claim the queue and take over the primary planner.
               My_Gcode_Queue.Finish_Item;
            end;
         end loop;
      end Process_Gcode_Queue;

      procedure Restart_Hardware is
      begin
         if My_Default_Modules.Worker_Was_Abandoned then
            --  The abandoned worker may still be in a hardware call, which Start_Hardware must not run alongside. Stop
            --  may, and keeps the outputs off should the worker carry on.
            begin
               Stop_Hardware;
            exception
               when Hardware_Communication_Error =>
                  null;
            end;
            raise Hardware_Communication_Error
              with "A background task of a released module did not stop and may still be using the hardware. Restart "
              & "Prunt to start again.";
         end if;

         Stopped_Since_Hardware_Restart := False;
         Stop_Hardware;
         Start_Hardware;
         if Stopped_Since_Hardware_Restart then
            Stop_Hardware;
            raise Hardware_Communication_Error with "Emergency stop requested while the hardware was restarting.";
         end if;
      end Restart_Hardware;

      procedure Safe_Shutdown (Power_Off : Boolean; Reset_Succeeded : out Boolean; Reconnect : Boolean := False) is
         procedure Release_Modules_After_Hardware_Stop;
         --  The emergency stop has stopped the hardware, which runs no commands until it is reset, so no stationary
         --  command can fence the module shutdown. The hardware has already turned off its motors and heaters, so
         --  release the modules and leave it stopped until a reload resets it. Still cut power if requested.

         procedure Release_Modules_After_Hardware_Stop is
         begin
            Motion_Idle_Confirmed := False;
            if Power_Off then
               Cut_Smart_Plug_Power;
            end if;
            Clear_Active_Modules;
         end Release_Modules_After_Hardware_Stop;
      begin
         Reset_Succeeded := False;
         Reset_Runtime_State;
         if not Runtime_Workers_Stopped or Pipeline_Is_Set_Up then
            Motion_Idle_Confirmed := False;
            Cut_Smart_Plug_Power;
            return;
         end if;

         if Reconnect then
            --  A later explicit reload has no live modules; reconnect and confirm the board's state.
            Restart_Hardware;
            Shutdown_Command_Index := 0;
         elsif Stopped_Since_Hardware_Restart then
            Release_Modules_After_Hardware_Stop;
            return;
         elsif not Motion_Idle_Confirmed then
            --  Soft_Halt could not confirm physical idle, for example after a board link failure or the death of the
            --  step generator worker, so a stationary command might never complete. Keep the error that ended the
            --  run, cut power and release the modules. A later explicit reload resets the board without idle.
            My_Logger.Log ("Unable to confirm that motion stopped before shutdown.");
            Cut_Smart_Plug_Power;
            Clear_Active_Modules;
            return;
         end if;

         --  The stopped generator cannot emit anything beyond the index returned by Soft_Halt.
         Wait_Until_Idle (Shutdown_Command_Index);
         Motion_Idle_Confirmed := True;
         Clear_Active_Modules;
         if not Motion_Idle_Confirmed then
            return;
         end if;

         --  Wait for a stationary command after all output changes, then allow one second to settle.
         Reset_Position ([others => 0.0]);
         Shutdown_Command_Index := @ + 1;
         Enqueue_Command ((Index => Shutdown_Command_Index, Pos => [others => 0.0], Safe_Stop_After => True));
         Wait_Until_Idle (Shutdown_Command_Index);
         delay 1.0;
         if Power_Off then
            --  Reset may reconnect and configure the board. Keep outputs disabled until power is removed; a later
            --  explicit reload will reset the board, including when the plug is unavailable.
            Cut_Smart_Plug_Power;
         elsif Stopped_Since_Hardware_Restart then
            --  An emergency stop since the idle wait has stopped the hardware, which stays stopped until a reload
            --  requested after the stop restarts it.
            Release_Modules_After_Hardware_Stop;
         else
            Restart_Hardware;
            Shutdown_Command_Index := 0;
            Reset_Succeeded := True;
         end if;
      exception
         when E : Hardware_Communication_Error =>
            Reset_Succeeded := False;
            if Emergency_Stop_In_Effect then
               --  An emergency stop during the shutdown or its restart may have stopped the hardware.
               Release_Modules_After_Hardware_Stop;
            else
               --  The board did not answer, for example while its link is down, so treat this as a shutdown that
               --  could not confirm idle. Run then waits for a reload, which tries to reset the board again.
               Report_External_Error (E, Is_Fatal => False);
               Motion_Idle_Confirmed := False;
               Cut_Smart_Plug_Power;
               Clear_Active_Modules;
            end if;
         when others =>
            Cut_Smart_Plug_Power;
            raise;
      end Safe_Shutdown;

      procedure Wait_For_Reload_Or_Error (Reason : out Run_End_Reason; Already_Stopped : Boolean := False) is
         Power_Off  : Boolean;
         Occurrence : Ada.Exceptions.Exception_Occurrence;
         Is_Fatal   : Boolean;
         pragma Unreferenced (Occurrence, Is_Fatal);
      begin
         select
            Reload_Signal.Wait (Power_Off);
            Reason := (if Power_Off then Power_Off_Requested else Reload_Requested);
         then abort
            if Already_Stopped then
               Exception_Occurrence_Holder.Enter_When_Fatal_Set;
            else
               Exception_Occurrence_Holder.Get (Occurrence, Is_Fatal);
            end if;
            Reason := Error_Reported;
         end select;
      end Wait_For_Reload_Or_Error;

      procedure Wait_For_Run_End (Started : Boolean; Reason : out Run_End_Reason) is
      begin
         if Started then
            Runtime_Workers_Stopped := False;
            declare
               protected Catch_Up_Stop is
                  procedure Stop;
                  function Stopped return Boolean;
                  entry Wait_Until_Stopped;
               private
                  Stop_Requested : Boolean := False;
               end Catch_Up_Stop;

               protected body Catch_Up_Stop is
                  procedure Stop is
                  begin
                     Stop_Requested := True;
                  end Stop;

                  function Stopped return Boolean is
                  begin
                     return Stop_Requested;
                  end Stopped;

                  entry Wait_Until_Stopped when Stop_Requested is
                  begin
                     null;
                  end Wait_Until_Stopped;
               end Catch_Up_Stop;

               task Gcode_Processor;
               task Idle_Notification_Worker;
               task Planner_State_Catch_Up;
               task Wizard_Runner;

               task body Wizard_Runner is
               begin
                  Wizard_Run_State.Open;
                  select
                     Catch_Up_Stop.Wait_Until_Stopped;
                  then abort
                     Run_Wizards;
                  end select;
                  --  As for the G-code processor: a run stopped while queuing motion, such as while waiting for
                  --  planner space, leaves its line processing, and a cancellation in the next controller run would
                  --  wait for that line for good.
                  Gcode_Cancellation_Barrier.Finish_Line;
                  End_Abandoned_Wizard_Run;
               exception
                  when E : others =>
                     My_Logger.Log
                       (Conversions.To_Virtual_String
                          ("Prunt controller fatal error in setup wizard task: "
                           & Ada.Exceptions.Exception_Information (E)));
                     Exception_Occurrence_Holder.all.Set_Fatal
                       (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
                     --  Take no more runs.
                     End_Abandoned_Wizard_Run;
               end Wizard_Runner;

               task body Gcode_Processor is
               begin
                  Gcode_Processor_Is_Running := True;
                  select
                     Catch_Up_Stop.Wait_Until_Stopped;
                  then abort
                     Process_Gcode_Queue;
                  end select;
                  Gcode_Cancellation_Barrier.Finish_Line;
                  Gcode_Processor_Is_Running := False;
               exception
                  when Hardware_Communication_Error =>
                     --  The hardware adapter has already reported the failure; stop this run without promoting it
                     --  to a fatal task error.
                     Gcode_Processor_Is_Running := False;
                  when E : others =>
                     Gcode_Processor_Is_Running := False;
                     My_Logger.Log
                       (Conversions.To_Virtual_String
                          ("Prunt controller fatal error in G-code processor: "
                           & Ada.Exceptions.Exception_Information (E)));
                     Exception_Occurrence_Holder.all.Set_Fatal
                       (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
               end Gcode_Processor;

               task body Idle_Notification_Worker is
                  Completion : Idle_Activity_Completion;
               begin
                  loop
                     select
                        Catch_Up_Stop.Wait_Until_Stopped;
                        exit;
                     then abort
                        Idle_Notification_State.Wait_For_Completion (Completion);
                     end select;

                     select
                        Catch_Up_Stop.Wait_Until_Stopped;
                        exit;
                     then abort
                        Wait_Until_Idle (Completion.Last_Command_Index);
                     end select;

                     Notify_Idle_Start (Completion);
                  end loop;
               exception
                  when Hardware_Communication_Error =>
                     --  An unavailable reply must not publish a successful idle notification.
                     null;
                  when E : others =>
                     My_Logger.Log
                       (Conversions.To_Virtual_String
                          ("Prunt controller fatal error in idle notification worker: "
                           & Ada.Exceptions.Exception_Information (E)));
                     Exception_Occurrence_Holder.all.Set_Fatal
                       (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
               end Idle_Notification_Worker;

               task body Planner_State_Catch_Up is
               begin
                  loop
                     exit when Catch_Up_Stop.Stopped;
                     Catch_Up_Planner_State_Handlers (My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);
                     delay 0.1;
                  end loop;
               exception
                  when E : others =>
                     My_Logger.Log
                       (Conversions.To_Virtual_String
                          ("Prunt controller fatal error in planner-state catch-up: "
                           & Ada.Exceptions.Exception_Information (E)));
                     Exception_Occurrence_Holder.all.Set_Fatal
                       (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
               end Planner_State_Catch_Up;
            begin
               Wait_For_Reload_Or_Error (Reason);
               Shutdown_In_Progress := True;
               Catch_Up_Stop.Stop;
               Gcode_Cancellation_Barrier.Start_Cancellation;
               Gcode_Cancellation_Barrier.Wait_Until_Not_Submitting;
               Stop_Runtime_Pipeline;
            end;
            --  Leaving the task master joins the G-code planner and both per-run notification workers.
            Runtime_Workers_Stopped := True;
         else
            Wait_For_Reload_Or_Error (Reason);
            Shutdown_In_Progress := True;
            Gcode_Cancellation_Barrier.Start_Cancellation;
            Gcode_Cancellation_Barrier.Wait_Until_Not_Submitting;
         end if;
      end Wait_For_Run_End;

   begin
      Reset_Runtime_State;
      Reload_Signal.Mark_Startup_Done;

      Main : loop
         declare
            Started         : Boolean;
            Reason          : Run_End_Reason;
            Reset_Succeeded : Boolean;
            Occurrence      : Ada.Exceptions.Exception_Occurrence;
            Is_Fatal        : Boolean;
         begin
            My_Gcode_Queue.Reset_Stop_Request;
            Gcode_Cancellation_Barrier.Finish_Cancellation;
            Shutdown_In_Progress := False;
            Attempt_Start (Started);
            Wait_For_Run_End (Started, Reason);
            Safe_Shutdown (Power_Off => Reason = Power_Off_Requested, Reset_Succeeded => Reset_Succeeded);

            loop
               Exception_Occurrence_Holder.Get_Snapshot (Occurrence, Is_Fatal);
               exit Main when Is_Fatal;

               case Reason is
                  when Reload_Requested                     =>
                     if Reset_Succeeded then
                        My_Logger.Log ("Reload requested. Restarting...");
                        Exception_Occurrence_Holder.Reset;
                        Reset_Live_Config_To_Stored;
                        My_Web_Server.Reset;
                        exit;
                     else
                        My_Logger.Log ("Unable to reload because the board could not be reset.");
                     end if;

                  when Power_Off_Requested | Error_Reported =>
                     null;
               end case;

               Wait_For_Reload_Or_Error (Reason, Already_Stopped => True);
               if Reason in Reload_Requested | Power_Off_Requested then
                  Safe_Shutdown
                    (Power_Off       => Reason = Power_Off_Requested,
                     Reset_Succeeded => Reset_Succeeded,
                     Reconnect       => Reason = Reload_Requested);
               end if;
            end loop;
         end;
      end loop Main;
   end Run;

   procedure Report_External_Error (Message : String; Is_Fatal : Boolean := True) is
   begin
      begin
         raise Program_Error with Message;
      exception
         when E : others =>
            Report_External_Error (E, Is_Fatal);
      end;
   end Report_External_Error;

   procedure Report_External_Error (Occurrence : Ada.Exceptions.Exception_Occurrence; Is_Fatal : Boolean := True) is
      use type Ada.Task_Termination.Cause_Of_Termination;
   begin
      if Is_Fatal then
         Exception_Occurrence_Holder.all.Set_Fatal
           (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      else
         Exception_Occurrence_Holder.all.Set_Recoverable
           (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, Occurrence);
      end if;
   end Report_External_Error;

   procedure Report_Recoverable_Module_Error (Occurrence : Ada.Exceptions.Exception_Occurrence) is
   begin
      Report_External_Error (Occurrence, Is_Fatal => False);
   end Report_Recoverable_Module_Error;

   procedure Request_Machine_Idle_Timeout_Shutdown (Message : String) is
   begin
      begin
         raise Machine_Idle_Timeout_Error with Message;
      exception
         when E : Machine_Idle_Timeout_Error =>
            Exception_Occurrence_Holder.all.Set_Recoverable
              (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
      end;
   end Request_Machine_Idle_Timeout_Shutdown;

   function Last_Error_Message return String is
      Occurrence : Ada.Exceptions.Exception_Occurrence;
      Is_Fatal   : Boolean;
      pragma Unreferenced (Is_Fatal);
   begin
      Exception_Occurrence_Holder.all.Get_Snapshot (Occurrence, Is_Fatal);

      if Ada.Exceptions.Is_Null_Occurrence (Occurrence) then
         return "";
      end if;

      return Ada.Exceptions.Exception_Information (Occurrence);
   end Last_Error_Message;

   procedure Log (Message : String) is
   begin
      My_Logger.Log (+Message);
   end Log;

   function Recursive_Module_Initialization
     (Report_Config_Error : access procedure (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String);
      My_Config_File      : Config.Config_File;
      Log_Dependency_Tree : Boolean := False;
      Use_Scratch_Status  : Boolean) return Module_Instance_Maps.Map
   is
      use Module_Maps;
      use Module_Instance_Maps;
      use type Ada.Tags.Tag;
      use type My_Modules.Module_Instance_Shared_Pointers.Ref;

      type Dependency_Request is record
         Requester     : Virtual_String;
         Requested_Tag : Ada.Tags.Tag;
      end record;

      package Dependency_Request_Vectors is new Ada.Containers.Vectors (Positive, Dependency_Request);
      package String_Sets is new Ada.Containers.Ordered_Sets (Virtual_String);
      package String_Vectors is new Ada.Containers.Vectors (Positive, Virtual_String);

      Result               : Module_Instance_Maps.Map := [];
      Initializing         : String_Sets.Set := [];
      Initialization_Stack : String_Vectors.Vector := [];
      Dependency_Requests  : Dependency_Request_Vectors.Vector := [];

      function Find_Existing_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref;
      --  Return the initialized module instance with Tag, or Null_Ref if none has been initialized.

      function Find_Existing_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref is
      begin
         for I of Result loop
            if I.Get.Element'Tag = Tag then
               return I;
            end if;
         end loop;

         return My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
      end Find_Existing_Instance;

      function Find_Module_By_Tag (Tag : Ada.Tags.Tag) return Virtual_String;
      --  Return the configured module name for an initialized instance tag.

      function Find_Module_By_Tag (Tag : Ada.Tags.Tag) return Virtual_String is
      begin
         for I in Result.Iterate loop
            if Element (I).Get.Element'Tag = Tag then
               return Key (I);
            end if;
         end loop;

         raise Constraint_Error;
      end Find_Module_By_Tag;

      procedure Record_Dependency_Request (Requester : Virtual_String; Requested_Tag : Ada.Tags.Tag);
      --  Record a dependency request unless the same requester and requested tag have already been recorded.

      procedure Record_Dependency_Request (Requester : Virtual_String; Requested_Tag : Ada.Tags.Tag) is
      begin
         for Request of Dependency_Requests loop
            if Request.Requester = Requester and then Request.Requested_Tag = Requested_Tag then
               return;
            end if;
         end loop;

         Dependency_Requests.Append (Dependency_Request'(Requester => Requester, Requested_Tag => Requested_Tag));
      end Record_Dependency_Request;

      function Direct_Dependencies (Module_Name : Virtual_String) return String_Vectors.Vector;
      --  Return the unique module names directly requested by Module_Name during initialization.

      function Direct_Dependencies (Module_Name : Virtual_String) return String_Vectors.Vector is
         Dependencies : String_Vectors.Vector := [];
         Seen         : String_Sets.Set := [];
      begin
         for Request of Dependency_Requests loop
            if Request.Requester = Module_Name then
               declare
                  Dependency_Name : constant Virtual_String := Find_Module_By_Tag (Request.Requested_Tag);
               begin
                  if not Seen.Contains (Dependency_Name) then
                     Dependencies.Append (Dependency_Name);
                     Seen.Insert (Dependency_Name);
                  end if;
               end;
            end if;
         end loop;

         return Dependencies;
      end Direct_Dependencies;

      function Has_Incoming_Dependency (Module_Name : Virtual_String) return Boolean;
      --  Return True when another active module directly depends on Module_Name.

      function Has_Incoming_Dependency (Module_Name : Virtual_String) return Boolean is
      begin
         for C in Active_Modules.Iterate loop
            for Dependency_Name of Direct_Dependencies (Key (C)) loop
               if Dependency_Name = Module_Name then
                  return True;
               end if;
            end loop;
         end loop;

         return False;
      end Has_Incoming_Dependency;

      procedure Log_Module_Dependency_Tree;
      --  Log the module dependency tree using the dependency requests recorded during initialization.

      procedure Log_Module_Dependency_Tree is
         Expanded : Config.Discrete_String_Sets.Set := [];
         Path     : Config.Discrete_String_Sets.Set := [];

         procedure Log_Subtree (Module_Name : Virtual_String; Prefix : Virtual_String);

         procedure Log_Subtree (Module_Name : Virtual_String; Prefix : Virtual_String) is
         begin
            if Path.Contains (Module_Name) then
               My_Logger.Log (Prefix & Module_Name & " (cycle)");
               return;
            end if;

            if Expanded.Contains (Module_Name) then
               My_Logger.Log (Prefix & Module_Name & " (already shown)");
               return;
            end if;

            My_Logger.Log (Prefix & Module_Name);
            Expanded.Insert (Module_Name);
            Path.Insert (Module_Name);

            for Dependency_Name of Direct_Dependencies (Module_Name) loop
               Log_Subtree (Dependency_Name, "  " & Prefix);
            end loop;

            Path.Delete (Module_Name);
         end Log_Subtree;
      begin
         My_Logger.Log ("Module dependency tree:");

         for C in Active_Modules.Iterate loop
            if not Has_Incoming_Dependency (Key (C)) then
               Log_Subtree (Key (C), "- ");
            end if;
         end loop;

         for C in Active_Modules.Iterate loop
            if not Expanded.Contains (Key (C)) then
               Log_Subtree (Key (C), "- ");
            end if;
         end loop;
      end Log_Module_Dependency_Tree;

      function Recurse return Natural;
      --  Initialize all currently unblocked modules and return the number initialized in this pass.

      function Recurse return Natural is
         function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref;
         --  Resolve a requested module dependency, recursively initializing modules if needed.

         function Get_Other_Instance (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref is
            Requester : constant Virtual_String := Initialization_Stack.Last_Element;
            Existing  : My_Modules.Module_Instance_Shared_Pointers.Ref :=
              My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         begin
            Record_Dependency_Request (Requester, Tag);

            loop
               Existing := Find_Existing_Instance (Tag);
               exit when Existing /= My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
               exit when Recurse = 0;
            end loop;

            if Existing = My_Modules.Module_Instance_Shared_Pointers.Null_Ref then
               My_Logger.Log
                 ("Module dependency could not be resolved: "
                  & (+Ada.Tags.Expanded_Name (Tag))
                  & " requested by "
                  & Requester
                  & ". Attempted initialization chain: "
                  & (+Initialization_Stack'Image)
                  & ". If this tag belongs to one of these modules then there is a dependency loop, otherwise no "
                  & "module with the requested tag is in the initialization set.");

               raise Program_Error with "Module dependency resolution error, refer to log.";
            end if;

            return Existing;
         end Get_Other_Instance;

         Modules_Initialized : Natural := 0;
      begin
         for C in Active_Modules.Iterate loop
            if not Result.Contains (Key (C)) and then not Initializing.Contains (Key (C)) then
               declare
                  Module_Name : constant Virtual_String := Key (C);

                  function Get_Data return My_Modules.Module_Instance_Parent'Class
                  with Post => Get_Data'Result in My_Modules.Module_Instance'Class;
                  --  Initialize the module selected by the current cursor and return its instance data.

                  function Get_Data return My_Modules.Module_Instance_Parent'Class is
                     Config_Data : constant Config.Config_Data := My_Config_File.Get_Data (Module_Name);

                     procedure Report_Config_Error_With_Module (Path : Config.Config_Path; Message : Virtual_String);
                     --  Resolve and validate the typed path before prefixing it with the module location.

                     procedure Report_Config_Error_With_Module (Path : Config.Config_Path; Message : Virtual_String) is
                        use type Config.Config_Data_Paths.Vector;

                        Resolved_Path : constant Config.Config_Data_Paths.Vector :=
                          Config.Resolve_Config_Path (Config_Data, Path);
                     begin
                        Report_Config_Error (["Config", Module_Name, "Config"] & Resolved_Path, Message);
                     end Report_Config_Error_With_Module;
                  begin
                     return
                       Element (C).Initialize
                         (Config_Data,
                          Report_Config_Error_With_Module'Access,
                          (if Use_Scratch_Status
                           then Status_Manager.Get_Emitter (Scratch_Status_Data, Module_Name)
                           else Status_Manager.Get_Emitter (My_Status_Data, Module_Name)),
                          Get_Other_Instance'Access);
                  end Get_Data;

                  Ref : My_Modules.Module_Instance_Shared_Pointers.Ref :=
                    My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
               begin
                  Initializing.Insert (Module_Name);
                  Initialization_Stack.Append (Module_Name);

                  begin
                     Ref.Set (Get_Data'Access);
                  exception
                     when others =>
                        Initialization_Stack.Delete_Last;
                        Initializing.Delete (Module_Name);
                        raise;
                  end;

                  Initialization_Stack.Delete_Last;
                  Initializing.Delete (Module_Name);

                  Result.Insert (Module_Name, Ref);

                  for Other in Result.Iterate loop
                     if Key (Other) /= Module_Name
                       and then Element (Other).Get.Element'Tag = Result (Module_Name).Get.Element'Tag
                     then
                        raise Program_Error
                          with "Duplicate module tag: " & Module_Name'Image & " and " & Key (Other)'Image;
                     end if;
                  end loop;

                  Modules_Initialized := @ + 1;
               end;
            end if;
         end loop;

         return Modules_Initialized;
      end Recurse;

      Ignored : Natural := Recurse;
   begin
      if Log_Dependency_Tree then
         Log_Module_Dependency_Tree;
      end if;

      return Result;
   end Recursive_Module_Initialization;

   protected body Patch_Processor is
      procedure Apply
        (Patch    : Virtual_String;
         Result   : out Virtual_String;
         Revision : out Virtual_String;
         Errors   : out Config.Config_Error_Vectors.Vector;
         Conflict : out Boolean)
      is
         use type Config.Save_Counter;

         procedure Report_Config_Error (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String);

         procedure Report_Config_Error (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String) is
         begin
            Errors.Append (Config.Config_Error'(Path, Message));
         end Report_Config_Error;
      begin
         if Has_Cache and then Patch.Is_Empty and then Cached_Save_Counter = Active_Config_File.Last_Save then
            Result := Cached_Result;
            Revision := Cached_Revision;
            Errors := Cached_Errors;
            Conflict := False;
         else
            Active_Config_File.Apply_Untrusted_Patch (Patch, Result, Revision, Errors, Conflict);
            --  We apply the patch to the active config file so it will be used by the next reset and won't be
            --  overwritten by modules. Temporary modules validate a snapshot of stored values without acquiring
            --  another writer lease or changing the active modules' live configuration or status.
            if Errors.Is_Empty then
               --  There is no point trying to load the modules if there are errors when testing against the schema
               --  as no patch is applied in that case.
               declare
                  My_Config_File : constant Config.Config_File := Active_Config_File.Stored_Snapshot;
               begin
                  --  A module may save (M500) between the patch and the snapshot. The errors and the cache must
                  --  describe Result, so in that case return no module errors and leave the cache alone. The client
                  --  sees the save counter change and fetches the newer config with its own errors.
                  if My_Config_File.Get_Data_String = Result then
                     declare
                        Temporary_Module_Instances : Module_Instance_Maps.Map :=
                          Recursive_Module_Initialization
                            (Report_Config_Error'Access, My_Config_File, Use_Scratch_Status => True);
                     begin
                        Temporary_Module_Instances.Reverse_Clear;
                     end;

                     Cached_Result := Result;
                     Cached_Revision := Revision;
                     Cached_Errors := Errors;
                     Cached_Save_Counter := My_Config_File.Last_Save;
                     Has_Cache := True;
                  end if;
               end;
            end if;
         end if;
      end Apply;
   end Patch_Processor;

   procedure Apply_Untrusted_Config_Patch
     (Patch    : Virtual_String;
      Result   : out Virtual_String;
      Revision : out Virtual_String;
      Errors   : out Config.Config_Error_Vectors.Vector;
      Conflict : out Boolean) is
   begin
      Patch_Processor.Apply (Patch, Result, Revision, Errors, Conflict);
   end Apply_Untrusted_Config_Patch;

   procedure Apply_Untrusted_Config_Patch
     (Patch : Virtual_String; Result : out Virtual_String; Errors : out Config.Config_Error_Vectors.Vector)
   is
      Ignored_Revision : Virtual_String;
      Ignored_Conflict : Boolean;
   begin
      Patch_Processor.Apply (Patch, Result, Ignored_Revision, Errors, Ignored_Conflict);
   end Apply_Untrusted_Config_Patch;

   function Get_Config_Schema_String return Virtual_String is
   begin
      return Config_Schema_String;
   end Get_Config_Schema_String;

   procedure Reset_Live_Config_To_Stored is
   begin
      Reload_Signal.Reset_Configuration;
   end Reset_Live_Config_To_Stored;

   procedure Submit_Gcode_Command
     (Command : Virtual_String; Succeeded : out Boolean; Command_ID : out Gcode_Command_ID) is
   begin
      Command_ID := 0;
      if Shutdown_In_Progress then
         Succeeded := False;
         return;
      end if;
      select
         Gcode_Cancellation_Barrier.Start_Submission;
      else
         Succeeded := False;
         return;
      end select;

      begin
         Gcode_Command_Lifecycle.Prepare_Submission (Command_ID);
         My_Gcode_Queue.Try_Set_Command (Command, Command_ID, Succeeded);
         if not Succeeded then
            Gcode_Command_Lifecycle.Reject_Submission (Command_ID);
            Command_ID := 0;
         end if;
         Gcode_Cancellation_Barrier.Finish_Submission;
      exception
         when others =>
            if Command_ID /= 0 then
               Gcode_Command_Lifecycle.Reject_Submission (Command_ID);
               Command_ID := 0;
            end if;
            Gcode_Cancellation_Barrier.Finish_Submission;
            raise;
      end;
   end Submit_Gcode_Command;

   procedure Submit_Machine_Control
     (Request    : Machine_Control.Request;
      Result     : out Machine_Control.Submission_Result;
      Command_ID : out Gcode_Command_ID;
      Message    : out Virtual_String)
   is
      use type Machine_Control.Submission_Result;

      procedure Apply_Live_Request;
      --  Apply Request, a Machine_Control.Live_Request_Kind, and set Result and Message.

      procedure Reject (Reason : String);
      --  Refuse Request for Reason.

      procedure Reject (Reason : String) is
      begin
         Result := Machine_Control.Rejected;
         Message := +Reason;
      end Reject;

      procedure Apply_Live_Request is
         use all type Machine_Control.Request_Kind;
         use type Ada.Tags.Tag;

         package Heaters renames My_Default_Modules_Children.Heaters;
      begin
         case Request.Kind is
            when Heater_Target_Request  =>
               declare
                  Instances : Module_Instance_Vectors.Vector;
               begin
                  Live_Control_Instances.Snapshot (Instances);
                  for Instance of Instances loop
                     if Instance.Get.Element'Tag = Heaters.Module_Instance'Tag then
                        Heaters.Set_Live_Heater_Target
                          (Self_Ref => Instance, Heater => Heater_Name'Val (Request.Heater), Target => Request.Target);
                        Result := Machine_Control.Applied;
                        return;
                     end if;
                  end loop;
                  --  The controller is not running, so there is no heater to set.
               exception
                  when E : Gcode_Bad_Inputs_Error =>
                     Reject (Ada.Exceptions.Exception_Message (E));
                  when Hardware_Communication_Error =>
                     --  The hardware has been stopped, such as by an emergency stop, and has reported the error.
                     null;
               end;

            when Feedrate_Scale_Request =>
               --  Written as negated comparisons so that NaN is refused.
               if not (Request.Scale > 0.0 and then Request.Scale <= Machine_Control.Maximum_Live_Feedrate_Scale) then
                  Reject ("The live feedrate scale must be above 0 % and at most 100 %.");
               else
                  My_Step_Generator.Set_Live_Feedrate_Scale (Request.Scale);
                  Result := Machine_Control.Applied;
               end if;

            when Flow_Scale_Request     =>
               --  The extruder is only planned with room for flow up to the configured maximum.
               if not (Request.Scale > 0.0 and then Request.Scale <= Maximum_Live_Flow_Scale_Value) then
                  Reject
                    ("The live flow scale must be above 0 % and at most"
                     & Integer'Image (Integer (Maximum_Live_Flow_Scale_Value * 100.0))
                     & " %, the Kinematics module's Maximum live flow scale.");
               else
                  My_Step_Generator.Set_Live_Flow_Scale (Request.Scale);
                  Result := Machine_Control.Applied;
               end if;

            when Machine_Control.Idle_Request_Kind =>
               raise Program_Error with "Only live requests are applied directly.";
         end case;
      end Apply_Live_Request;
   begin
      Command_ID := 0;
      Message := "";
      Result := Machine_Control.Unavailable;
      --  Until the modules have started and the G-code processor runs, a queued request would wait for startup, or
      --  for good if startup fails, and a heater target could be undone by the Heaters module starting.
      if not Ready_For_Gcode then
         return;
      end if;

      if Request.Kind in Machine_Control.Live_Request_Kind then
         Apply_Live_Request;
         return;
      end if;

      --  The queue only knows about a file until its last line has been read, but its moves may run for long after
      --  that. Refuse to move or switch motors until they have, as the status page does.
      if not Get_Current_File_Name.Is_Empty then
         Result := Machine_Control.Gcode_Busy;
         return;
      end if;

      --  A request that waited for earlier G-code, such as a heater wait, or for a resume, could run long after the
      --  user asked for it, so only accept one while nothing else is queued or running and the machine is not paused.
      --  The commands that the hardware has not executed yet include those that a rejected command queued, which no
      --  command ID covers. An idle step generator only reaches its pause point some time after a pause is requested,
      --  and would then hold a request accepted meanwhile until the resume, so a requested pause counts too.
      if My_Step_Generator.Is_Pause_Requested
        or else My_Step_Generator.Is_Paused
        or else not Last_Command_Executed.Is_Idle
      then
         Result := Machine_Control.Machine_Busy;
         return;
      end if;

      select
         Gcode_Cancellation_Barrier.Start_Submission;
      else
         return;
      end select;

      begin
         --  Only while no other command or request is active, which a command submitted at the same moment either
         --  sees or waits behind.
         Gcode_Command_Lifecycle.Prepare_Idle_Submission (Command_ID);

         if Command_ID = 0 then
            Result := Machine_Control.Machine_Busy;
         else
            My_Gcode_Queue.Try_Set_Control (Request, Command_ID, Result);
         end if;
         if Result /= Machine_Control.Accepted then
            Gcode_Command_Lifecycle.Reject_Submission (Command_ID);
            Command_ID := 0;
         end if;
         Gcode_Cancellation_Barrier.Finish_Submission;
      exception
         when others =>
            if Command_ID /= 0 then
               Gcode_Command_Lifecycle.Reject_Submission (Command_ID);
               Command_ID := 0;
            end if;
            Gcode_Cancellation_Barrier.Finish_Submission;
            raise;
      end;
   end Submit_Machine_Control;

   procedure Submit_Print_Time_Estimate (Path : Virtual_String; Succeeded : out Boolean) is
      Running_Name : Virtual_String;
      Running_Line : File_Line_Count;
      Running      : Boolean;
   begin
      Succeeded := False;
      Estimates.Running_File (Running_Name, Running_Line, Running);
      --  The queue only refuses a command until it is dispatched, while its commands may run for long after that.
      if Shutdown_In_Progress or else Running or else Gcode_Command_Lifecycle.Any_Active then
         return;
      end if;
      select
         Gcode_Cancellation_Barrier.Start_Submission;
      else
         return;
      end select;

      begin
         My_Gcode_Queue.Try_Set_Estimate (Path, Succeeded);
         Gcode_Cancellation_Barrier.Finish_Submission;
      exception
         when others =>
            Gcode_Cancellation_Barrier.Finish_Submission;
            raise;
      end;
   end Submit_Print_Time_Estimate;

   procedure Forget_Replaced_File (Path : Virtual_String) is
   begin
      Estimates.Forget_File (Path);
   end Forget_Replaced_File;

   procedure Submit_Gcode_File (Path : Virtual_String; Succeeded : out Boolean) is
      function File_Running return Boolean;
      --  Return whether the hardware has not executed all of the motion of the file that started last.

      function File_Running return Boolean is
         Name    : Virtual_String;
         Line    : File_Line_Count;
         Running : Boolean;
      begin
         Estimates.Running_File (Name, Line, Running);
         return Running;
      end File_Running;
   begin
      if Shutdown_In_Progress then
         Succeeded := False;
         return;
      end if;
      select
         Gcode_Cancellation_Barrier.Start_Submission;
      else
         Succeeded := False;
         return;
      end select;

      begin
         --  The queue only knows about a file until its last line has been read, but its moves may run for long
         --  after that, as may a heater wait at its end. Refuse another file until they have, as the status page
         --  shows the first file running until then.
         My_Gcode_Queue.Try_Set_File (Path, File_Running'Access, Succeeded);
         Gcode_Cancellation_Barrier.Finish_Submission;
      exception
         when others =>
            Gcode_Cancellation_Barrier.Finish_Submission;
            raise;
      end;
   end Submit_Gcode_File;

   procedure Cancel_Gcode (Succeeded : out Boolean) is
      Executed_Corner_ID      : Planner_Corner_ID;
      Cancellation_Barrier_ID : Planner_Corner_ID;
      Stop_Known              : Boolean;
      Last_Command_Index      : Command_Index;
      Current_Position        : Position;
      Params                  : Motion_Planner.Kinematic_Parameters;
      Cancelled_Command_IDs   : Gcode_Command_ID_Vectors.Vector;
   begin
      if Shutdown_In_Progress or else not Pipeline_Is_Set_Up then
         Succeeded := False;
         return;
      end if;

      --  The estimate of a cancelled file is no longer needed.
      Estimates.Stop;

      select
         Gcode_Cancellation_Barrier.Start_Cancellation;
      else
         Succeeded := False;
         return;
      end select;

      --  A setup wizard waiting for an answer or for its motion ends now. One queuing motion leaves the barrier as the
      --  G-code processor does below.
      declare
         Run_Was_Active : Boolean;
      begin
         Wizard_Run_State.Request_Cancel (Run_Was_Active);
         if Run_Was_Active then
            Publish_Wizard_State;
         end if;
      end;

      --  The G-code processor may be waiting for space in the primary planner's queue, or for a homing move to be
      --  planned or executed, and neither happens once the step generator is paused. Its current line is being
      --  cancelled and the planner is reset below, so let it drop the rest of the line's input and finish the line.
      My_Motion_Planner.Discard_Input;

      while not My_Step_Generator.Is_Paused loop
         if Shutdown_In_Progress then
            Gcode_Cancellation_Barrier.Finish_Cancellation;
            Succeeded := False;
            return;
         end if;
         My_Step_Generator.Pause;
         delay 0.1;
      end loop;

      begin
         Gcode_Cancellation_Barrier.Wait_Until_Not_Submitting;
         My_Gcode_Queue.Cancel_All;
         loop
            if Shutdown_In_Progress then
               Gcode_Cancellation_Barrier.Finish_Cancellation;
               Succeeded := False;
               return;
            end if;
            select
               Gcode_Cancellation_Barrier.Wait_Until_Not_Processing;
               exit;
            or
               delay 0.01;
            end select;
         end loop;
         --  A line that started before the cancellation may have started an estimate or a file's progress since the
         --  call above, and no later line can.
         Estimates.Stop;
         Gcode_Command_Lifecycle.Cancel_All (Cancelled_Command_IDs);

         for Command_ID of Cancelled_Command_IDs loop
            Publish_Gcode_Command_Update (Command_ID, Cancelled);
         end loop;

         --  Being paused only means the step generator has reached its pause point. The pause plan may still be
         --  moving the machine and the hardware may still have seconds of queued commands, so stop the step generator,
         --  which slews a moving plan to a stop, and wait for the hardware to execute everything it queued before
         --  restarting from the reported position. That position also follows a position reset sent after the last
         --  command, such as the one ending a homing move.
         My_Step_Generator.Reset (Stop_Known, Last_Command_Index, Current_Position);
         if not Stop_Known then
            raise Hardware_Communication_Error with "Step generator stopped without confirming where it stopped.";
         end if;
         Wait_Until_Idle (Last_Command_Index);

         --  The stopped step generator queues no further corners, so the handlers see the final executed state.
         Executed_Corner_ID := My_Step_Generator.Get_Last_Executed_Primary_Corner_ID;
         Cancellation_Barrier_ID := My_Motion_Planner.Get_Last_Assigned_Corner_ID;
         Handle_Cancellation_Handlers (Executed_Corner_ID, Cancellation_Barrier_ID, Current_Position);

         Params := Primary_Planner_State.Get_Last_Kinematic_Parameters;

         My_Motion_Planner.Reset;
         My_Pause_Motion_Planner.Reset;

         --  The step generator keeps its command indices, so keep the executed index too. A position reset after
         --  this, with no move following it, is recorded against the last queued command, which has already run.
         Last_Command_Executed.Reset
           (Current_Position,
            Reset_Command_Index => False,
            Corner              => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);
         Idle_Notification_State.Abandon_Activities (Last_Command_Index);

         --  The planners and the step generator restart where the machine stopped, so the next move, or a pause
         --  before it, does not start from the origin.
         Setup_Planner_Runners
           (Params, Current_Kinematic_Transform, Start_Position => Current_Position, Reset_Command_Index => False);

         Primary_Planner_State.Set_Last_Position (Current_Position);
         Primary_Planner_State.Set_Next_Move_Starts_From_Stop (True);
         Pause_Planner_State.Set_Last_Position (Current_Position);
         Pause_Default_State.Set_Last_Position (Current_Position);
         Reset_Position (Transforms.To_Motor_Position (Current_Position, Current_Kinematic_Transform));

         Succeeded := True;
         Gcode_Cancellation_Barrier.Finish_Cancellation;
      exception
         when E : others =>
            --  The step generator may have stopped without being set up again, and the primary planner may still be
            --  discarding its input, so G-code accepted from now on might never run. End the run with the error, as a
            --  module that detects a hardware failure does, so that a reload sets everything up again.
            Report_External_Error (E, Is_Fatal => False);
            Gcode_Cancellation_Barrier.Finish_Cancellation;
            raise;
      end;
   end Cancel_Gcode;

   procedure Emergency_Stop (Accepted : out Boolean; Failure : out Virtual_String) is
      Power_Cut_Requested : Boolean;
   begin
      Failure := "";

      --  Before Run the hardware may still be connecting or updating its firmware, and nothing can be moving.
      Accepted := Reload_Signal.Startup_Is_Done;
      if not Accepted then
         return;
      end if;

      Stopped_Since_Reload_Request := True;
      Stopped_Since_Hardware_Restart := True;
      begin
         Stop_Hardware;
         Report_Emergency_Stop
           ("Emergency stop: the hardware stopped all motion and turned off its motors and heaters.");
      exception
         when E : others =>
            Cut_Smart_Plug_Power (Power_Cut_Requested);
            declare
               --  The plug only takes the request, so even then the power may still be on.
               Message : constant String :=
                 "The hardware did not confirm that it stopped ("
                 & Ada.Exceptions.Exception_Message (E)
                 & (if Power_Cut_Requested
                    then "), so smart plug power off was requested. Check that the machine has lost power."
                    else
                      "), and the smart plug is disabled or not ready, so it could not cut the power. Cut the "
                      & "machine's power now.");
            begin
               Report_Emergency_Stop ("Emergency stop: " & Message);
               Failure := Conversions.To_Virtual_String (Message);
            exception
               when Constraint_Error =>
                  --  The hardware's message was not UTF-8.
                  Failure :=
                    (if Power_Cut_Requested
                     then "The hardware did not confirm that it stopped, so smart plug power off was requested."
                     else "The hardware did not confirm that it stopped, and the smart plug could not cut the power.");
            end;
      end;
      --  A restart that began during Stop_Hardware may have started the hardware again after it stopped.
      Stopped_Since_Hardware_Restart := True;
   end Emergency_Stop;

   procedure Report_Emergency_Stop (Message : String) is
      Full_Message : constant String := Message & " Restart the server to continue, then home every axis again.";
   begin
      My_Logger.Log (Conversions.To_Virtual_String (Full_Message));
      begin
         raise Emergency_Stop_Error with Full_Message;
      exception
         when E : Emergency_Stop_Error =>
            Exception_Occurrence_Holder.all.Set_Recoverable
              (Ada.Task_Termination.Unhandled_Exception, Ada.Task_Identification.Current_Task, E);
      end;
   end Report_Emergency_Stop;

   procedure Pause_Stepgen is
   begin
      My_Step_Generator.Pause;
   end Pause_Stepgen;

   procedure Resume_Stepgen is
   begin
      --  Cancel_Gcode pauses the step generator before it stops it, so a resume in between would only run more of the
      --  motion being cancelled. The web server cancels on another task than the one that resumes, so one can come.
      if not Gcode_Cancellation_Barrier.Is_Cancellation_Active then
         My_Step_Generator.Resume;
      end if;
   end Resume_Stepgen;

   function Ready_For_Gcode return Boolean is
   begin
      return Gcode_Processor_Is_Running and then not Shutdown_In_Progress;
   end Ready_For_Gcode;

   procedure Reload_Server is
   begin
      Signal_Reload;
   end Reload_Server;

   overriding
   procedure Process_After_Block (This : Pause_Plan_End_Event; Context : Block_End_Context'Class) is
   begin
      pragma Unreferenced (This, Context);
      null;
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Pause_Park_Done_Event; Context : Block_End_Context'Class) is
      pragma Unreferenced (This);
   begin
      Context.Wait_For_Idle;
   end Process_After_Block;

   overriding
   function Get_Pause_Position (This : Pause_Context_Data) return Position is
   begin
      return This.Pause_Position;
   end Get_Pause_Position;

   overriding
   function Get_Last_Command_Index (This : Pause_Context_Data) return Command_Index is
   begin
      return This.Last_Command_Index;
   end Get_Last_Command_Index;

   overriding
   function Axis_Motors_Are_Enabled (This : Pause_Context_Data; Axis : Axis_Name) return Boolean is
   begin
      return This.Motors_Enabled (Axis);
   end Axis_Motors_Are_Enabled;

   overriding
   function Extrusion_Is_Allowed (This : Pause_Context_Data) return Boolean is
   begin
      return This.Extrusion_Allowed;
   end Extrusion_Is_Allowed;

   function Axis_Motors_Enabled return Axis_Motors_Enabled_Array is
      Handlers : Module_Instance_Vectors.Vector;
      Result   : Axis_Motors_Enabled_Array := [others => True];
   begin
      Motion_Preparer_Instances.Snapshot (Handlers);
      for Axis in Axis_Name loop
         declare
            Motors : constant My_Modules.Motor_Selection :=
              [for Motor in Motor_Name => Transforms.Motor_Affects_Axis (Current_Kinematic_Transform, Motor, Axis)];
         begin
            for Instance of Handlers loop
               if not My_Modules.Motion_Preparer'Class (Instance.Get.Element.all).Motors_Are_Enabled (Motors) then
                  Result (Axis) := False;
               end if;
            end loop;
         end;
      end loop;

      return Result;
   end Axis_Motors_Enabled;

   procedure Handle_Pause (Pause_Position : Position; Last_Command_Index : Command_Index) is
      use type Ada.Tags.Tag;

      Pause_Planner : constant Planner_Wrapper :=
        (Startup_Mode => False,
         Target       => Pause_Planner_Target,
         Source       => (Kind => Internal_Source),
         Live_Scales  => False);
      Context       : constant Pause_Context_Data :=
        (Pause_Position     => Pause_Position,
         Last_Command_Index => Last_Command_Index,
         Motors_Enabled     => Axis_Motors_Enabled,
         Extrusion_Allowed  => My_Default_Modules_Children.Heaters.Extrusion_Is_Allowed);
      Params        : constant Motion_Planner.Kinematic_Parameters :=
        Pause_Default_State.Get_Last_Kinematic_Parameters;
      Homed_Axes    : constant Homed_Axis_Array := Primary_Planner_State.Get_Homed_Axes;
      Handlers      : Module_Instance_Vectors.Vector;
   begin
      Pause_Plan_Motors_Enabled := Context.Motors_Enabled;
      Pause_Planner_State.Set_Homed_Axes (Homed_Axes);
      Pause_Default_State.Set_Homed_Axes (Homed_Axes);
      --  Every block tells the hardware it ends where the planner is, and the pause planner is still where the
      --  previous pause plan left it. Move it to the pause position first, so the parameter change below does not
      --  briefly give the hardware that old position, which a cancellation stopping here would keep. The machine is
      --  already at the pause position, so the bounds check is left to the reset after the parameter change.
      Pause_Planner.Flush_And_Reset_Position (Pause_Position, Ignore_Bounds => True);
      Pause_Planner.Flush_And_Change_Kinematic_Parameters (Params);
      --  Caps sent during an earlier pause must not carry over to this one.
      Pause_Planner.Change_Move_Limits (Motion_Planner.No_Motion_Limits);
      --  The machine is already at Pause_Position, so this reset does not move. An unhomed axis may be at a coordinate
      --  outside the workspace, for example before G28, and the planner's workspace check would stop the machine.
      Pause_Planner.Flush_And_Reset_Position (Pause_Position, Ignore_Bounds => True);

      Pause_Handler_Instances.Snapshot (Handlers);

      for Instance of Handlers loop
         Pause_Handler'Class (Instance.Get.Element.all).Handle_Pause (Pause_Planner, Context);

         if Instance.Get.Element'Tag = My_Default_Modules_Children.Motion.Module_Instance'Tag then
            --  The step generator runs corner data, such as a heater's pause target, as soon as it has queued the
            --  commands before it, which the hardware may still be executing. A module turning a motor off there
            --  would cut the park short.
            Pause_Planner.Flush (Pause_Park_Done_Event'(null record));
         end if;
      end loop;

      Pause_Planner.Flush (Pause_Plan_End_Event'(null record));
   end Handle_Pause;

   procedure Handle_Resume (Pause_Position : Position; Last_Command_Index : Command_Index) is
      Pause_Planner : constant Planner_Wrapper :=
        (Startup_Mode => False,
         Target       => Pause_Planner_Target,
         Source       => (Kind => Internal_Source),
         Live_Scales  => False);
      Context       : constant Pause_Context_Data :=
        (Pause_Position     => Pause_Position,
         Last_Command_Index => Last_Command_Index,
         Motors_Enabled     => Axis_Motors_Enabled,
         Extrusion_Allowed  => My_Default_Modules_Children.Heaters.Extrusion_Is_Allowed);
      Handlers      : Module_Instance_Vectors.Vector;
   begin
      Pause_Plan_Motors_Enabled := Context.Motors_Enabled;
      Pause_Handler_Instances.Snapshot (Handlers);

      for C in reverse Handlers.Iterate loop
         declare
            Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref := Module_Instance_Vectors.Element (C);
         begin
            Pause_Handler'Class (Instance.Get.Element.all).Handle_Resume (Pause_Planner, Context);
         end;
      end loop;

      for Axis in Axis_Name loop
         if Pause_Planner.Axis_Is_Homed (Axis) /= Pause_Default_State.Axis_Is_Homed (Axis) then
            raise Program_Error
              with "Pause resume handlers did not restore the homed state of axis " & Axis'Image & ".";
         end if;
      end loop;

      Pause_Planner.Flush (Pause_Plan_End_Event'(null record));
   end Handle_Resume;

   function Is_Pause_Plan_Done (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder) return Boolean is
   begin
      return not Resetting_Data.Is_Empty and then Resetting_Data.Element in Pause_Plan_End_Event;
   end Is_Pause_Plan_Done;

   procedure Setup_Loop_Move (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder; Repeated_Step : Length) is
      procedure Setup (Request : Loop_Move_Request);
      --  Configure the hardware for Request.

      procedure Setup (Request : Loop_Move_Request) is
         --  The planner may slow a homing move well below its requested feedrate to stop it within its overtravel, so
         --  the count comes from the step that is actually repeated rather than from the requested feedrate.
         Repetitions : constant Dimensionless := Module_Types.Loop_Repetitions (Request.Maximum_Travel, Repeated_Step);
      begin
         if Repetitions > Dimensionless (Loop_Move_Count'Last) then
            raise Constraint_Error
              with
                "A loop move was planned too slowly for the hardware loop-count range to cover its maximum travel of"
                & Request.Maximum_Travel'Image
                & ".";
         end if;
         Setup_For_Loop_Move
           ((Stop_Conditions => Request.Stop_Conditions, Maximum_Loop_Count => Loop_Move_Count (Repetitions)));
      end Setup;
   begin
      if Resetting_Data.Is_Empty then
         raise Program_Error with "Got a loop-move block that has no resetting data.";
      elsif Resetting_Data.Element in Gcode_Block_End_Data then
         Setup_Loop_Move (Gcode_Block_End_Data (Resetting_Data.Element).Nested_Data, Repeated_Step);
      elsif Resetting_Data.Element in Loop_Move_Block_End_Data then
         Setup (Loop_Move_Block_End_Data (Resetting_Data.Element).Request);
      elsif Resetting_Data.Element in Motor_Loop_Move_Block_End_Data then
         Setup (Motor_Loop_Move_Block_End_Data (Resetting_Data.Element).Request);
      else
         raise Program_Error with "Got a loop-move block without explicit loop parameters.";
      end if;
   end Setup_Loop_Move;

   function Pin_Motor_To_Block_Start
     (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder;
      Transform      : Transforms.Kinematic_Transform;
      Motor          : Motor_Name) return Boolean is
   begin
      if Resetting_Data.Is_Empty then
         return False;
      elsif Resetting_Data.Element in Gcode_Block_End_Data then
         return Pin_Motor_To_Block_Start (Gcode_Block_End_Data (Resetting_Data.Element).Nested_Data, Transform, Motor);
      elsif Resetting_Data.Element in Motor_Loop_Move_Block_End_Data then
         return
           not Transforms.Motor_Is_In_Selective_Move_Group
                 (Transform, Motor_Loop_Move_Block_End_Data (Resetting_Data.Element).Motor, Motor);
      elsif Resetting_Data.Element in Motor_Move_Block_End_Data then
         return
           not Transforms.Motor_Is_In_Selective_Move_Group
                 (Transform, Motor_Move_Block_End_Data (Resetting_Data.Element).Motor, Motor);
      else
         return False;
      end if;
   end Pin_Motor_To_Block_Start;

   procedure Start_Planner_Block
     (Resetting_Data : Extra_Block_Resetting_Data_Holders.Holder; Last_Command_Index : Command_Index)
   is
      pragma Unreferenced (Resetting_Data, Last_Command_Index);
   begin
      Notify_Activity_Start;
   end Start_Planner_Block;

   procedure Enqueue_Command_Internal
     (Pos             : Position;
      Motor_Pos       : Motor_Position;
      Index           : Command_Index;
      Safe_Stop_After : Boolean;
      Vel_Ratio       : Dimensionless)
   is
      pragma Unreferenced (Vel_Ratio);
      --  TODO: Vel_Ratio is for the laser module so we can modulate the output power based of the actual speed over
      --  the target speed.
   begin
      Last_Command_Executed.Record_Queued_Position
        (Index, Pos, Corner => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);
      Enqueue_Command ((Index => Index, Pos => Motor_Pos, Safe_Stop_After => Safe_Stop_After));
   end Enqueue_Command_Internal;

   procedure Start_Corner (Last_Command_Index : Command_Index; Data : Module_Types.Extra_Corner_Data'Class) is
   begin
      Data.Process (Last_Command_Index);
   end Start_Corner;

   procedure Finish_Planner_Block
     (Resetting_Data       : Extra_Block_Resetting_Data_Holders.Holder;
      Next_Block_Pos       : Position;
      Next_Block_Motor_Pos : Motor_Position;
      Last_Command_Index   : Command_Index)
   is
      function Block_Source return Gcode_Source;

      function Block_Source return Gcode_Source is
      begin
         if not Resetting_Data.Is_Empty and then Resetting_Data.Element in Gcode_Block_End_Data then
            return Gcode_Block_End_Data (Resetting_Data.Element).Source;
         end if;

         return (Kind => Internal_Source);
      end Block_Source;

      Context : constant Planner_Block_End_Context :=
        (Last_Command_Index       => Last_Command_Index,
         State_Catch_Up_Corner_ID => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID,
         Source                   => Block_Source);
   begin
      --  After a position reset or a homing move, the next block does not start at the last queued command's position.
      --  Once that command has executed, the machine is where the next block starts, even if no move follows, so a
      --  cancellation restarts there. Record it before the handlers below, which may wait for idle and then report
      --  the position.
      Last_Command_Executed.Record_Queued_Position
        (Last_Command_Index, Next_Block_Pos, Corner => My_Step_Generator.Get_Last_Executed_Primary_Corner_ID);

      if not Resetting_Data.Is_Empty then
         if Resetting_Data.Element in Gcode_Block_End_Data then
            declare
               Data    : Gcode_Block_End_Data renames Gcode_Block_End_Data (Resetting_Data.Element);
               Changed : Boolean;
            begin
               if Data.Source.Kind = Interactive_Source then
                  Gcode_Command_Lifecycle.Mark_Running (Data.Source.Command_ID, Changed);
                  if Changed then
                     Publish_Gcode_Command_Update (Data.Source.Command_ID, Running);
                  end if;
               elsif Data.Source.Kind = File_Source then
                  --  Show the line while its handlers run, such as a heater wait.
                  Estimates.Note_Block_End (Data.Source.Run, Data.Source.Line_Number, Last_Command_Index);
               end if;

               if not Data.Nested_Data.Is_Empty then
                  Data.Nested_Data.Element.Process_After_Block (Context);
               end if;

               if Data.Final then
                  Context.Wait_For_Idle;
                  --  Cancellation can have cut the command short, for example by skipping the release of M18 or the
                  --  power-off of M81, so it is left for Cancel_Gcode to report as cancelled.
                  if Shutdown_In_Progress or else not Context.Cancellation_Is_Active then
                     Gcode_Command_Lifecycle.Mark_Terminal (Data.Source.Command_ID, Changed);
                     if Changed then
                        Publish_Gcode_Command_Update (Data.Source.Command_ID, Completed);
                     end if;
                  end if;
               end if;
            end;
         else
            Resetting_Data.Element.Process_After_Block (Context);
         end if;
      end if;

      Reset_Position (Next_Block_Motor_Pos);
      Idle_Notification_State.Complete_Activity (Last_Command_Index);
   exception
      when Controller_Shutdown_Requested =>
         declare
            Source  : constant Gcode_Source := Block_Source;
            Changed : Boolean;
            Queued  : Boolean;
         begin
            Shutdown_In_Progress := True;
            if Source.Kind = Interactive_Source then
               Gcode_Command_Lifecycle.Mark_Terminal (Source.Command_ID, Changed);
               if Changed then
                  Publish_Gcode_Command_Update (Source.Command_ID, Completed);
               end if;
            end if;
            Reload_Signal.Request_Power_Off (Queued);
            pragma Assert (Queued);
         end;
         raise;
   end Finish_Planner_Block;

   procedure Report_Last_Command_Executed (Index : Command_Index) is
   begin
      Last_Command_Executed.Report (Index);
   end Report_Last_Command_Executed;

   package body Last_Command_Executed is
      function Next_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index is
      begin
         if Slot = Pending_Position_Ring_Index'Last then
            return Pending_Position_Ring_Index'First;
         else
            return Slot + 1;
         end if;
      end Next_Slot;

      function Previous_Slot (Slot : Pending_Position_Ring_Index) return Pending_Position_Ring_Index is
      begin
         if Slot = Pending_Position_Ring_Index'First then
            return Pending_Position_Ring_Index'Last;
         else
            return Slot - 1;
         end if;
      end Previous_Slot;

      function Advance_Slot (Slot : Pending_Position_Ring_Index; Count : Natural) return Pending_Position_Ring_Index is
         First_Pos : constant Natural := Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'First);
         Span      : constant Natural :=
           Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'Last) - First_Pos + 1;
      begin
         return
           Pending_Position_Ring_Index'Val
             (First_Pos + (Pending_Position_Ring_Index'Pos (Slot) - First_Pos + Count) mod Span);
      end Advance_Slot;

      function Slot_Distance (From_Slot, To_Slot : Pending_Position_Ring_Index) return Natural is
         First_Pos : constant Natural := Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'First);
         Span      : constant Natural :=
           Pending_Position_Ring_Index'Pos (Pending_Position_Ring_Index'Last) - First_Pos + 1;
         From_Pos  : constant Natural := Pending_Position_Ring_Index'Pos (From_Slot) - First_Pos;
         To_Pos    : constant Natural := Pending_Position_Ring_Index'Pos (To_Slot) - First_Pos;
      begin
         if To_Pos >= From_Pos then
            return To_Pos - From_Pos;
         else
            return Span - (From_Pos - To_Pos);
         end if;
      end Slot_Distance;

      procedure Write_Position (Target : out Atomic_Position_Array; Pos : Position) is
      begin
         for A in Axis_Name loop
            Target (A) := Atomic_Length (Pos (A));
         end loop;
      end Write_Position;

      function Read_Position (Source : Atomic_Position_Array) return Position is
      begin
         return Pos : Position do
            for A in Axis_Name loop
               Pos (A) := Length (Source (A));
            end loop;
         end return;
      end Read_Position;

      procedure Reset (Pos : Position; Reset_Command_Index : Boolean; Corner : Planner_Corner_ID) is
      begin
         if Executed_Command_Position_Ring_Capacity < 2 then
            raise Constraint_Error with "Executed_Command_Position_Ring_Capacity must be at least 2.";
         end if;

         Read_Slot_Moves := @ + 1;
         Pending_Position_Write_Slot := Pending_Position_Ring_Index'First;
         Pending_Position_Read_Slot := Pending_Position_Ring_Index'First;

         if Reset_Command_Index then
            Last_Command_Executed_Index := 0;
         end if;
         Write_Position (Current_Position_Data, Pos);
         Current_Corner_Data := Atomic_Corner_ID (Corner);
      end Reset;

      procedure Record_Queued_Position (Index : Command_Index; Pos : Position; Corner : Planner_Corner_ID) is
         Write_Slot      : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
         Next_Write_Slot : constant Pending_Position_Ring_Index := Next_Slot (Write_Slot);
         Slot            : Pending_Position_Slot renames Pending_Positions (Write_Slot);
      begin
         while Next_Write_Slot = Pending_Position_Read_Slot loop
            if Command_Index (Pending_Positions (Previous_Slot (Write_Slot)).Index)
              <= Command_Index (Last_Command_Executed_Index)
            then
               --  Every queued command has been reported executed, so the entries left were recorded after Report
               --  last looked. Report changes nothing until a later command executes, which cannot happen before this
               --  one is queued, so apply them here or the ring would never drain.
               Current_Position_Data := Pending_Positions (Previous_Slot (Write_Slot)).Pos;
               Current_Corner_Data := Pending_Positions (Previous_Slot (Write_Slot)).Corner;
               Read_Slot_Moves := @ + 1;
               Pending_Position_Read_Slot := Write_Slot;
            else
               --  We can delay here since the implementation should have a very full queue at this point.
               delay 0.01;
            end if;
         end loop;

         Slot.Index := Atomic_Command_Index (Index);
         Write_Position (Slot.Pos, Pos);
         Slot.Corner := Atomic_Corner_ID (Corner);
         Pending_Position_Write_Slot := Next_Write_Slot;
      end Record_Queued_Position;

      procedure Report (Index : Command_Index) is
         Current_Report_Index : constant Command_Index := Command_Index (Last_Command_Executed_Index);
         Write_Slot_Snapshot  : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
      begin
         if Index < Current_Report_Index then
            raise Constraint_Error with "Executed command index moved backwards.";
         end if;

         if Index = Current_Report_Index then
            return;
         end if;

         if Pending_Position_Read_Slot /= Write_Slot_Snapshot then
            --  Perform an optimistic jump to the expected position of the target indext and then move backwards or
            --  forwards for there as required.
            declare
               Initial_Read_Slot       : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
               Pending_Count           : constant Natural := Slot_Distance (Initial_Read_Slot, Write_Slot_Snapshot);
               Expected_Consumed_Count : constant Natural :=
                 (if Index - Current_Report_Index >= Command_Index (Pending_Count)
                  then Pending_Count
                  else Natural (Index - Current_Report_Index));
               Search_Read_Slot        : Pending_Position_Ring_Index :=
                 Advance_Slot (Initial_Read_Slot, Expected_Consumed_Count);
            begin
               while Search_Read_Slot /= Initial_Read_Slot
                 and then Command_Index (Pending_Positions (Previous_Slot (Search_Read_Slot)).Index) > Index
               loop
                  Search_Read_Slot := Previous_Slot (Search_Read_Slot);
               end loop;

               while Search_Read_Slot /= Write_Slot_Snapshot
                 and then Command_Index (Pending_Positions (Search_Read_Slot).Index) <= Index
               loop
                  Search_Read_Slot := Next_Slot (Search_Read_Slot);
               end loop;

               if Search_Read_Slot /= Initial_Read_Slot then
                  Current_Position_Data := Pending_Positions (Previous_Slot (Search_Read_Slot)).Pos;
                  Current_Corner_Data := Pending_Positions (Previous_Slot (Search_Read_Slot)).Corner;
                  Read_Slot_Moves := @ + 1;
               end if;

               Pending_Position_Read_Slot := Search_Read_Slot;
            end;
         end if;

         Last_Command_Executed_Index := Atomic_Command_Index (Index);
      end Report;

      function Get return Command_Index is
      begin
         return Command_Index (Last_Command_Executed_Index);
      end Get;

      function Is_Idle return Boolean is
         Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
      begin
         --  Entries recorded after their index was reported stay in the ring until a later command executes.
         return
           Pending_Position_Read_Slot = Write_Slot
           or else
             Command_Index (Pending_Positions (Previous_Slot (Write_Slot)).Index)
             <= Command_Index (Last_Command_Executed_Index);
      end Is_Idle;

      function Get_Current_Corner return Planner_Corner_ID is
         Moves      : constant Read_Slot_Move_Count := Read_Slot_Moves;
         Read_Slot  : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
         Executed   : constant Command_Index := Command_Index (Last_Command_Executed_Index);
         Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
         Slot       : Pending_Position_Ring_Index := Read_Slot;
         Result     : Planner_Corner_ID := Planner_Corner_ID (Current_Corner_Data);
      begin
         --  As in Get_Current_Position, entries recorded after Report last looked may already have executed.
         while Slot /= Write_Slot and then Command_Index (Pending_Positions (Slot).Index) <= Executed loop
            Result := Planner_Corner_ID (Pending_Positions (Slot).Corner);
            Slot := Next_Slot (Slot);
         end loop;

         if Read_Slot_Moves /= Moves then
            return Planner_Corner_ID (Current_Corner_Data);
         end if;

         return Result;
      end Get_Current_Corner;

      function Get_Current_Position return Position is
         Moves      : constant Read_Slot_Move_Count := Read_Slot_Moves;
         Read_Slot  : constant Pending_Position_Ring_Index := Pending_Position_Read_Slot;
         Executed   : constant Command_Index := Command_Index (Last_Command_Executed_Index);
         Write_Slot : constant Pending_Position_Ring_Index := Pending_Position_Write_Slot;
         Slot       : Pending_Position_Ring_Index := Read_Slot;
         Result     : Position := Read_Position (Current_Position_Data);
      begin
         --  Report ignores an index it has already reported, but a block end records where the next block starts
         --  against its last command, which may already have executed. That happens after a position reset with no
         --  move following it, so apply such entries here. An entry can only be overwritten after Read_Slot has moved
         --  past it, so the entries read here are intact if Read_Slot has not moved, as Read_Slot_Moves tells.
         while Slot /= Write_Slot and then Command_Index (Pending_Positions (Slot).Index) <= Executed loop
            Result := Read_Position (Pending_Positions (Slot).Pos);
            Slot := Next_Slot (Slot);
         end loop;

         if Read_Slot_Moves /= Moves then
            --  Report has applied entries since this started, so the committed position is the latest.
            return Read_Position (Current_Position_Data);
         end if;

         return Result;
      end Get_Current_Position;
   end Last_Command_Executed;

   protected body Reload_Signal is
      procedure Reset_Configuration is
      begin
         Active_Config_File.Reset_Live_To_Stored;
         Configure_Smart_Plug;
      end Reset_Configuration;

      entry Wait (Power_Off : out Boolean) when Reload_Requested or else Power_Off_Requested is
      begin
         Power_Off := Power_Off_Requested;
         Power_Off_Requested := False;
         --  A power-off request wins over a simultaneous reload. Require a new reload after shutdown.
         Reload_Requested := False;
      end Wait;

      procedure Request_Power_Off (Queued : out Boolean) is
      begin
         Queued := Startup_Done;
         if Queued then
            Power_Off_Requested := True;
         end if;
      end Request_Power_Off;

      procedure Signal is
      begin
         if Startup_Done then
            Reload_Requested := True;
            --  A reload requested after an emergency stop may start Prunt again.
            Stopped_Since_Reload_Request := False;
         else
            --  Apply saved configuration even while startup is waiting for the board to connect.
            Reset_Configuration;
            My_Web_Server.Reset;
         end if;
      end Signal;

      procedure Mark_Startup_Done is
      begin
         Startup_Done := True;
         My_Web_Server.Notify_Startup_Done;
      end Mark_Startup_Done;

      function Startup_Is_Done return Boolean
      is (Startup_Done);
   end Reload_Signal;

   procedure Signal_Reload is
   begin
      Reload_Signal.Signal;
   end Signal_Reload;

   function Get_Current_Position return Position is
   begin
      return Last_Command_Executed.Get_Current_Position;
   end Get_Current_Position;

   function Get_Current_File_Name return Virtual_String is
      Name    : Virtual_String;
      Line    : File_Line_Count;
      Running : Boolean;
   begin
      Estimates.Running_File (Name, Line, Running);
      return (if Running then Name else My_Gcode_Queue.Get_Current_File);
   end Get_Current_File_Name;

   function Get_Current_File_Line return File_Line_Count is
      Name    : Virtual_String;
      Line    : File_Line_Count;
      Running : Boolean;
   begin
      Estimates.Running_File (Name, Line, Running);
      return (if Running then Line else 0);
   end Get_Current_File_Line;

   function Stepgen_Paused return Boolean is
   begin
      return My_Step_Generator.Is_Paused;
   end Stepgen_Paused;

   function Live_Feedrate_Scale return Dimensionless is
   begin
      return My_Step_Generator.Live_Feedrate_Scale;
   end Live_Feedrate_Scale;

   function Live_Flow_Scale return Dimensionless is
   begin
      return My_Step_Generator.Live_Flow_Scale;
   end Live_Flow_Scale;

   function Maximum_Live_Flow_Scale return Dimensionless is
   begin
      return Maximum_Live_Flow_Scale_Value;
   end Maximum_Live_Flow_Scale;

begin
   Ada.Task_Termination.Set_Dependents_Fallback_Handler (Exception_Occurrence_Holder.all.Set_Fatal'Access);
   Configure_Smart_Plug;
end Prunt.Controller;
