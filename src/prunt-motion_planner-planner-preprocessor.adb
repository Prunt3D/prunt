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

pragma Check_Float_Overflow;

package body Prunt.Motion_Planner.Planner.Preprocessor is

   pragma Unsuppress (Overflow_Check);
   pragma Unsuppress (Range_Check);
   pragma Unsuppress (Division_Check);

   pragma Extensions_Allowed (On);

   protected body Command_Queue is
      procedure Setup (Initial_Parameters : Kinematic_Parameters; Start_Position : Position) is
      begin
         if Setup_Done then
            raise Constraint_Error with "Setup already done.";
         end if;

         Current_Params := Initial_Parameters;
         Current_Move_Limits := No_Motion_Limits;
         Queued_Position := Start_Position;
         Homing_State := No_Homing_Boundary;

         Setup_Done := True;
      end Setup;

      procedure Assign_Corner_ID (Kind : Command_Kind) is
      begin
         case Kind is
            when Move_Kind | Helix_Move_Kind                                                                       =>
               Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
               Has_Current_Corner_ID := True;

            when Corner_Extra_Data_Kind                                                                            =>
               if not Has_Current_Corner_ID then
                  Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
                  Has_Current_Corner_ID := True;
               end if;

            when Flush_Kind | Homing_Flush_Kind | Flush_And_Reset_Position_Kind | Flush_And_Change_Parameters_Kind =>
               if not Has_Current_Corner_ID then
                  Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
               end if;
               Has_Current_Corner_ID := False;
         end case;
      end Assign_Corner_ID;

      procedure Append_To_Queue (Comm : Command) is
      begin
         Elements (Next_Write) := Comm;
         if Comm.Kind in Move_Kind | Helix_Move_Kind then
            Elements (Next_Write).Move_Limits := Current_Move_Limits;
         end if;

         if Next_Write = Elements.all'Last then
            Next_Write := Elements.all'First;
         else
            Next_Write := @ + 1;
         end if;

         if Next_Write = Next_Read then
            Is_Full := True;
         end if;
      end Append_To_Queue;

      function Has_Input_Space return Boolean is
         Used : constant Count_Type :=
           (if Is_Full
            then Elements.all'Length
            elsif Next_Write >= Next_Read
            then Next_Write - Next_Read
            else Elements.all'Length - (Next_Read - Next_Write));
      begin
         return
           Homing_State = No_Homing_Boundary
           and then Elements.all'Length - Used >= Input_Queue_Wait_Threshold
           and then Extra_Data_Storage.all.Free_Storage >= Extra_Data_Storage_Wait_Threshold;
         --  The extra data store empties along with the queue, so an empty queue always has this much storage free.
      end Has_Input_Space;

      entry Wait_For_Input_Space when Discarding_Input or else not Setup_Done or else Has_Input_Space is
      begin
         null;
      end Wait_For_Input_Space;

      procedure Change_Move_Limits (Limits : Motion_Limits) is
      begin
         if Setup_Done and then not Discarding_Input then
            Current_Move_Limits := Limits;
         end if;
      end Change_Move_Limits;

      function Get_Move_Limits return Motion_Limits is
      begin
         return Current_Move_Limits;
      end Get_Move_Limits;

      procedure Discard_Input is
      begin
         Discarding_Input := True;
      end Discard_Input;

      entry Enqueue
        (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null)
        when Discarding_Input
        or else (not Is_Full and then High_Priority_Enqueue'Count = 0 and then Homing_State = No_Homing_Boundary)
      is
      begin
         if Discarding_Input then
            Dropped_Input := True;
            return;
         end if;

         if High_Priority_Enqueue'Count /= 0 then
            --  This is should never be triggered inside a protected object, but it could catch some errors if this is
            --  converted to a task and High_Priority_Enqueue is called directly for some reason.
            raise Constraint_Error with "High priority queue is not empty.";
         end if;

         if not Setup_Done then
            return;
         end if;

         case Comm.Kind is
            when Flush_Kind | Homing_Flush_Kind   =>
               Assign_Corner_ID (Comm.Kind);

            when Corner_Extra_Data_Kind           =>
               begin
                  Extra_Data_Storage.all.Enqueue (Extra.all);
               exception
                  when Corner_Extra_Data_Queues.Out_Of_Space_Error =>
                     requeue High_Priority_Enqueue;
               end;

               Assign_Corner_ID (Comm.Kind);

            when Flush_And_Reset_Position_Kind    =>
               if not Ignore_Bounds then
                  Check_Bounds (Comm.Reset_Pos, Current_Params);
               end if;
               Assign_Corner_ID (Comm.Kind);

            when Flush_And_Change_Parameters_Kind =>
               Current_Params := Comm.New_Params;
               Assign_Corner_ID (Comm.Kind);

            when Move_Kind                        =>
               if not Ignore_Bounds then
                  Check_Bounds (Comm.Pos, Current_Params);
               end if;

               --  Written as negated comparisons so NaN fails as well.
               if not (Comm.Dwell_After >= 0.0 * s) then
                  raise Constraint_Error with "Negative dwell times are not allowed.";
               end if;

               if not (Comm.Feedrate > 0.0 * mm / s) then
                  raise Constraint_Error with "Feedrate must be positive.";
               end if;

               Assign_Corner_ID (Comm.Kind);

            when Helix_Move_Kind                  =>
               if not Ignore_Bounds then
                  Check_Bounds (Comm.Pos, Current_Params);
                  Check_Helix_Bounds (Queued_Position, Comm.Pos, Comm.Center, Comm.Clockwise, Current_Params);
               end if;

               --  Written as negated comparisons so NaN fails as well.
               if not (Comm.Dwell_After >= 0.0 * s) then
                  raise Constraint_Error with "Negative dwell times are not allowed.";
               end if;

               if not (Comm.Feedrate > 0.0 * mm / s) then
                  raise Constraint_Error with "Feedrate must be positive.";
               end if;

               Assign_Corner_ID (Comm.Kind);

         end case;
         --  Checking happens here so we can provide instant feedback to the user when g-code is typed in manually.

         Append_To_Queue (Comm);

         if Comm.Kind = Homing_Flush_Kind then
            Homing_State := Waiting_For_Tail_Offset;
         end if;

         case Comm.Kind is
            when Move_Kind | Helix_Move_Kind   =>
               Queued_Position := Comm.Pos;

            when Flush_And_Reset_Position_Kind =>
               Queued_Position := Comm.Reset_Pos;

            when others                        =>
               null;
         end case;
      end Enqueue;

      entry High_Priority_Enqueue
        (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null)
        when Discarding_Input or else (not Is_Full and then Retry_High_Priority)
      is
      begin
         if Discarding_Input then
            Dropped_Input := True;
            return;
         elsif not Setup_Done then
            return;
         end if;

         Retry_High_Priority := False;

         case Comm.Kind is
            when Corner_Extra_Data_Kind =>
               begin
                  Extra_Data_Storage.all.Enqueue (Extra.all);
               exception
                  when Corner_Extra_Data_Queues.Out_Of_Space_Error =>
                     requeue High_Priority_Enqueue;
               end;

               Assign_Corner_ID (Comm.Kind);

            when others                 =>
               raise Program_Error with "Should be unreachable.";

         end case;

         Append_To_Queue (Comm);
      end High_Priority_Enqueue;

      entry Dequeue (Comm : out Command; Reset_Called : out Boolean)
        when Is_Full or else Next_Read /= Next_Write or else not Setup_Done
      is
      begin
         Reset_Called := not Setup_Done;

         if not Setup_Done then
            return;
         end if;

         if In_Dequeue then
            raise Constraint_Error with "Already in dequeue transaction.";
         end if;

         Comm := Elements (Next_Read);
         In_Dequeue := True;
      end Dequeue;

      procedure Append_Extra_Data (Target : in out Corner_Extra_Data_Vectors.Vector; Reset_Called : out Boolean) is
      begin
         Reset_Called := not Setup_Done;
         if not Reset_Called then
            Target.Append (Extra_Data_Storage.all.Peek);
         end if;
      end Append_Extra_Data;

      function Get_Last_Assigned_Corner_ID return Planner_Corner_ID is
      begin
         return Last_Assigned_Corner_ID;
      end Get_Last_Assigned_Corner_ID;

      function Get_State_Anchor_Corner_ID return Planner_Corner_ID is
      begin
         return (if Dropped_Input then Discarded_Input_Anchor_ID else Last_Assigned_Corner_ID);
      end Get_State_Anchor_Corner_ID;

      entry Wait_For_Corner_Continuation (Has_Extra_Data : out Boolean; Reset_Called : out Boolean)
        when Is_Full or else Next_Read /= Next_Write or else not Setup_Done
      is
      begin
         pragma Assert (not In_Dequeue);
         Reset_Called := not Setup_Done;
         Has_Extra_Data := Setup_Done and then Elements (Next_Read).Kind = Corner_Extra_Data_Kind;
      end Wait_For_Corner_Continuation;

      procedure Publish_Homing_Tail_Offset (Tail_Offset : Position_Offset) is
      begin
         if not Setup_Done then
            return;
         elsif Homing_State /= Waiting_For_Tail_Offset then
            raise Program_Error with "No homing boundary is waiting for a retained-tail offset.";
         end if;

         Homing_Tail_Offset := Tail_Offset;
         Homing_State := Tail_Offset_Available;
      end Publish_Homing_Tail_Offset;

      entry Wait_For_Homing_Tail_Offset (Tail_Offset : out Position_Offset; Reset_Called : out Boolean)
        when Homing_State = Tail_Offset_Available or else not Setup_Done or else Discarding_Input
      is
      begin
         --  A discarded homing flush never gets an offset, and a planned one is about to be reset.
         Reset_Called := not Setup_Done or else Discarding_Input;
         Tail_Offset := (if Reset_Called then [others => 0.0 * mm] else Homing_Tail_Offset);
      end Wait_For_Homing_Tail_Offset;

      procedure Resolve_Homing_Position (Pos : Position) is
      begin
         if not Setup_Done then
            raise Homing_Move_Cancelled_Error with "Planner reset before the homing position was resolved.";
         elsif Homing_State /= Tail_Offset_Available then
            raise Program_Error with "No planned homing boundary is waiting for its stopped position.";
         end if;

         Resolved_Homing_Position := Pos;
         Homing_State := Position_Available;
      end Resolve_Homing_Position;

      entry Wait_For_Resolved_Homing_Position (Pos : out Position; Reset_Called : out Boolean)
        when Homing_State = Position_Available or else not Setup_Done
      is
      begin
         Reset_Called := not Setup_Done;
         Pos := (if Reset_Called then Initial_Position else Resolved_Homing_Position);
         if not Reset_Called then
            Queued_Position := Pos;
            Homing_State := No_Homing_Boundary;
         end if;
      end Wait_For_Resolved_Homing_Position;

      procedure Finish_Dequeue (Reset_Called : out Boolean) is
      begin
         Reset_Called := not Setup_Done;
         if Reset_Called then
            return;
         end if;

         if not In_Dequeue then
            raise Constraint_Error with "Not in dequeue transaction.";
         end if;

         if Elements (Next_Read).Kind = Corner_Extra_Data_Kind then
            Extra_Data_Storage.all.Dequeue;
         end if;

         if Next_Read = Elements.all'Last then
            Next_Read := Elements.all'First;
         else
            Next_Read := @ + 1;
         end if;
         Is_Full := False;
         In_Dequeue := False;
         Retry_High_Priority := True;
      end Finish_Dequeue;

      procedure Cancel_Dequeue (Reset_Called : out Boolean) is
      begin
         Reset_Called := not Setup_Done;
         if Reset_Called then
            return;
         end if;

         if not In_Dequeue then
            raise Constraint_Error with "Not in dequeue transaction.";
         end if;
         In_Dequeue := False;
      end Cancel_Dequeue;

      procedure Reset is
      begin
         Setup_Done := False;
         Discarding_Input := False;
         Dropped_Input := False;
         Is_Full := False;
         In_Dequeue := False;
         Next_Read := Command_Queue_Array_Type'First;
         Next_Write := Command_Queue_Array_Type'First;
         --  Consumed flush commands also retain their callback data until their slots are overwritten.
         Elements.all := [others => (Kind => Corner_Extra_Data_Kind)];
         Extra_Data_Storage.all.Clear;
         Retry_High_Priority := True;
         Has_Current_Corner_ID := False;
         Current_Move_Limits := No_Motion_Limits;
         Queued_Position := Initial_Position;
         Homing_State := No_Homing_Boundary;
      end Reset;
   end Command_Queue;

   procedure Enqueue
     (Comm : Command; Ignore_Bounds : Boolean := False; Extra : access constant Corner_Extra_Data_Type := null) is
   begin
      Command_Queue.Enqueue (Comm, Ignore_Bounds, Extra);
   end Enqueue;

   procedure Change_Move_Limits (Limits : Motion_Limits) is
   begin
      Command_Queue.Change_Move_Limits (Limits);
   end Change_Move_Limits;

   function Get_Move_Limits return Motion_Limits
   is (Command_Queue.Get_Move_Limits);

   procedure Wait_For_Input_Space is
   begin
      Command_Queue.Wait_For_Input_Space;
   end Wait_For_Input_Space;

   procedure Discard_Input is
   begin
      Command_Queue.Discard_Input;
   end Discard_Input;

   function Get_Last_Assigned_Corner_ID return Planner_Corner_ID is
   begin
      return Command_Queue.Get_Last_Assigned_Corner_ID;
   end Get_Last_Assigned_Corner_ID;

   function Get_State_Anchor_Corner_ID return Planner_Corner_ID is
   begin
      return Command_Queue.Get_State_Anchor_Corner_ID;
   end Get_State_Anchor_Corner_ID;

   procedure Reset is
   begin
      Command_Queue.Reset;
      Runner.Reset (Command_Queue.Get_Last_Assigned_Corner_ID);
   end Reset;

   procedure Run
     (Block        : not null access Execution_Block;
      Extra_Data   : in out Corner_Extra_Data_Vectors.Vector;
      Start_Pos    : Position;
      Reset_Called : out Boolean) is
   begin
      Runner.Run (Block, Extra_Data, Start_Pos, Reset_Called);
   end Run;

   procedure Publish_Homing_Tail_Offset (Tail_Offset : Position_Offset) is
   begin
      Command_Queue.Publish_Homing_Tail_Offset (Tail_Offset);
   end Publish_Homing_Tail_Offset;

   procedure Wait_For_Homing_Tail_Offset (Tail_Offset : out Position_Offset; Reset_Called : out Boolean) is
   begin
      Command_Queue.Wait_For_Homing_Tail_Offset (Tail_Offset, Reset_Called);
   end Wait_For_Homing_Tail_Offset;

   procedure Resolve_Homing_Position (Pos : Position) is
   begin
      Command_Queue.Resolve_Homing_Position (Pos);
   end Resolve_Homing_Position;

   procedure Wait_For_Resolved_Homing_Position (Pos : out Position; Reset_Called : out Boolean) is
   begin
      Command_Queue.Wait_For_Resolved_Homing_Position (Pos, Reset_Called);
   end Wait_For_Resolved_Homing_Position;

   procedure Setup (Initial_Parameters : Kinematic_Parameters; Start_Position : Position := Initial_Position) is
   begin
      Command_Queue.Setup (Limit_Higher_Order_Params (Initial_Parameters), Start_Position);
      Runner.Setup (Limit_Higher_Order_Params (Initial_Parameters));
   end Setup;

   protected body Runner is
      procedure Setup (Initial_Parameters : Kinematic_Parameters) is
      begin
         if Setup_Done then
            raise Constraint_Error with "Setup already done.";
         end if;

         Current_Params := Initial_Parameters;

         Setup_Done := True;
      end Setup;

      procedure Run
        (Block        : not null access Execution_Block;
         Extra_Data   : in out Corner_Extra_Data_Vectors.Vector;
         Start_Pos    : Position;
         Reset_Called : out Boolean)
      is
         Corners_Extra_Data           : Corner_Extra_Data_Vectors.Vector renames Extra_Data;
         Flush_Resetting_Data         : Flush_Resetting_Data_Type := Flush_Resetting_Data_Type_Default;
         N_Corners                    : Corners_Index := 1;
         Block_N_Corners              : Corners_Index
         with Address => Block.N_Corners'Address;
         Next_Params                  : Kinematic_Parameters;
         Extra_Data_This_Corner       : Max_Corners_Extra_Data_Type'Base := 0;
         Current_Corner_ID            : Planner_Corner_ID := 0;
         Previous_Output_Corner_ID    : constant Planner_Corner_ID := Last_Assigned_Corner_ID;
         First_Corner_ID              : Planner_Corner_ID := Previous_Output_Corner_ID;
         Is_Homing_Move               : Boolean := False;
         Homing_Settle_Time           : Time := 0.0 * s;
         Is_Extra_Data_Overflow_Block : Boolean := False;
         Is_First_Command_In_Block    : Boolean := True;
         Associated_Overflow_Block    : Boolean := False;
         Blendable_End                : Boolean := True;
         Last_Pos                     : Position := Start_Pos;
         Last_Run                     : Run_Direction := No_Run;
         Last_Run_Known               : Boolean := False;
         --  When Last_Run_Known, Last_Run is the run direction of the block's last segment. Segments are only judged
         --  once the block is near capacity, so the segment accepted before that is judged when it is first needed.
         Last_Move_Limits             : Motion_Limits := No_Motion_Limits;
         Last_Segment_Limits          : Motion_Limits := Parameter_Limits (Current_Params);
         --  The limits of a segment whose move carries Last_Move_Limits: the block's parameters lowered by those caps,
         --  then limited like any parameters. Consecutive moves usually carry the same caps.

         function Near_Capacity return Boolean
         is (N_Corners >= Natural_End_Corners
             or else Corners_Extra_Data.Last_Index >= Natural_End_Extra_Data_Count
             or else Corners_Extra_Data.Storage_Used >= Natural_End_Extra_Data_Storage);
         --  Whether the block holds the last tenth of its corner, extra-data count or extra-data storage capacity.

         procedure Finish_Dequeue_And_Update_Corner_ID (Kind : Command_Kind; Corner_ID : out Planner_Corner_ID);
         --  Commit the current dequeue transaction and update the runner's mirror of command-queue corner ID state.
         --  Moves always open a new corner, extra data attaches to the current open corner or creates one, and flushes
         --  close the current open corner. Corner_ID is the ID assigned to the consumed command. If a reset discarded
         --  the transaction, set Reset_Called instead and leave the mirror for the runner's own reset.

         function Try_Append_Extra_Data return Boolean;
         --  Append the dequeued extra data and commit its dequeue transaction. Returns False, with the transaction
         --  cancelled, when the current block has no more extra-data storage and the data should be retried in a later
         --  overflow block. Also returns False, with Reset_Called set, if a reset discarded the transaction.

         procedure Finish_Dequeue_And_Update_Corner_ID (Kind : Command_Kind; Corner_ID : out Planner_Corner_ID) is
         begin
            Command_Queue.Finish_Dequeue (Reset_Called);
            if Reset_Called then
               Corner_ID := 0;
               return;
            end if;

            --  TODO: We should probably try to combine this with the enqueue logic to lower the risk of a mismatch.
            case Kind is
               when Move_Kind | Helix_Move_Kind
               =>
                  Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
                  Current_Input_Corner_ID := Last_Assigned_Corner_ID;
                  Corner_ID := Current_Input_Corner_ID;

               when Corner_Extra_Data_Kind
               =>
                  if Current_Input_Corner_ID = 0 then
                     Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
                     Current_Input_Corner_ID := Last_Assigned_Corner_ID;
                  end if;
                  Corner_ID := Current_Input_Corner_ID;

               when Flush_Kind | Homing_Flush_Kind | Flush_And_Reset_Position_Kind | Flush_And_Change_Parameters_Kind
               =>
                  if Current_Input_Corner_ID = 0 then
                     Last_Assigned_Corner_ID := Last_Assigned_Corner_ID + 1;
                     Corner_ID := Last_Assigned_Corner_ID;
                  else
                     Corner_ID := Current_Input_Corner_ID;
                  end if;
                  Current_Input_Corner_ID := 0;
            end case;
         end Finish_Dequeue_And_Update_Corner_ID;

         function Try_Append_Extra_Data return Boolean is
            Corner_ID : Planner_Corner_ID;
         begin
            Command_Queue.Append_Extra_Data (Corners_Extra_Data, Reset_Called);
            if Reset_Called then
               return False;
            end if;

            Finish_Dequeue_And_Update_Corner_ID (Corner_Extra_Data_Kind, Corner_ID);
            if Reset_Called then
               return False;
            end if;

            Current_Corner_ID := Corner_ID;
            return True;
         exception
            when Corner_Extra_Data_Vectors.Out_Of_Space_Error =>
               if Corners_Extra_Data.Is_Empty then
                  raise Constraint_Error with "Extra corner data too big.";
               end if;

               Command_Queue.Cancel_Dequeue (Reset_Called);
               return False;
         end Try_Append_Extra_Data;

      begin
         Reset_Called := not Setup_Done;
         if Reset_Called then
            --  Reset may finish after the planner acquires a ring slot but before it enters this operation.
            return;
         end if;

         Corners_Extra_Data.Clear;

         Next_Params := Current_Params;

         Corners (1) := Last_Pos;
         Corners_Extra_Data_End_Indices (1) := Corners_Extra_Data.Last_Index;
         --  All other arrays start from the second corner.

         Read_In_Commands : loop
            declare
               Next_Command       : Command;
               Accepted_Corner_ID : Planner_Corner_ID := 0;
            begin
               pragma Warnings (Off, "potentially blocking operation in protected operation");
               Command_Queue.Dequeue (Next_Command, Reset_Called);
               pragma Warnings (On, "potentially blocking operation in protected operation");

               if Reset_Called then
                  return;
               end if;

               if Is_First_Command_In_Block then
                  Is_Extra_Data_Overflow_Block :=
                    Next_Command.Kind = Corner_Extra_Data_Kind
                    and then Previous_Output_Corner_ID /= 0
                    and then Current_Input_Corner_ID = Previous_Output_Corner_ID;
                  Is_First_Command_In_Block := False;
               end if;

               if Is_Extra_Data_Overflow_Block then
                  if Next_Command.Kind /= Corner_Extra_Data_Kind
                    or else Current_Input_Corner_ID /= Previous_Output_Corner_ID
                  then
                     Command_Queue.Cancel_Dequeue (Reset_Called);
                     exit Read_In_Commands;
                  end if;

                  if not Try_Append_Extra_Data then
                     exit Read_In_Commands;
                  end if;

                  exit Read_In_Commands when Corners_Extra_Data.Last_Index = Corners_Extra_Data_Index'Last;
               else
                  case Next_Command.Kind is
                     when Flush_Kind | Homing_Flush_Kind   =>
                        Finish_Dequeue_And_Update_Corner_ID (Next_Command.Kind, Accepted_Corner_ID);
                        exit Read_In_Commands when Reset_Called;

                        if Current_Corner_ID = 0 then
                           First_Corner_ID := Accepted_Corner_ID;
                        end if;

                        Flush_Resetting_Data := Next_Command.Flush_Resetting_Data;
                        Is_Homing_Move := Next_Command.Kind = Homing_Flush_Kind;
                        Homing_Settle_Time :=
                          (if Next_Command.Kind = Homing_Flush_Kind then Next_Command.Settle_Time else 0.0 * s);
                        exit Read_In_Commands;

                     when Flush_And_Reset_Position_Kind    =>
                        Finish_Dequeue_And_Update_Corner_ID (Next_Command.Kind, Accepted_Corner_ID);
                        exit Read_In_Commands when Reset_Called;

                        if Current_Corner_ID = 0 then
                           First_Corner_ID := Accepted_Corner_ID;
                        end if;

                        Flush_Resetting_Data := Next_Command.Flush_Resetting_Data;
                        Blendable_End := False;
                        Last_Pos := Next_Command.Reset_Pos;
                        Is_Homing_Move := False;
                        exit Read_In_Commands;

                     when Flush_And_Change_Parameters_Kind =>
                        Finish_Dequeue_And_Update_Corner_ID (Next_Command.Kind, Accepted_Corner_ID);
                        exit Read_In_Commands when Reset_Called;

                        if Current_Corner_ID = 0 then
                           First_Corner_ID := Accepted_Corner_ID;
                        end if;

                        Flush_Resetting_Data := Next_Command.Flush_Resetting_Data;
                        Blendable_End := False;
                        Next_Params := Limit_Higher_Order_Params (Next_Command.New_Params);
                        Is_Homing_Move := False;
                        exit Read_In_Commands;

                     when Corner_Extra_Data_Kind           =>
                        pragma
                          Assert
                            (Current_Corner_ID = 0 or else Current_Input_Corner_ID = Current_Corner_ID,
                             "Extra data corner ID changed while assembling a block.");

                        if not Try_Append_Extra_Data then
                           exit Read_In_Commands;
                        end if;

                        if N_Corners = Corners_Index'First then
                           First_Corner_ID := Current_Corner_ID;
                        end if;

                        Corners_Extra_Data_End_Indices (N_Corners) := Corners_Extra_Data.Last_Index;
                        Extra_Data_This_Corner := Extra_Data_This_Corner + 1;
                        exit Read_In_Commands when
                          Extra_Data_This_Corner
                          = Max_Corners_Extra_Data_Type'Base (Max_Corners_Extra_Data_Per_Corner);
                        exit Read_In_Commands when Corners_Extra_Data.Last_Index = Corners_Extra_Data_Index'Last;

                     when Move_Kind | Helix_Move_Kind      =>
                        declare
                           Near_Full   : constant Boolean := N_Corners > Corners_Index'First and then Near_Capacity;
                           --  Only a block with a segment can end at a natural boundary.
                           Primitive   : Path_Primitive := Make_Line_Primitive;
                           Segment_Run : Run_Direction := No_Run;
                        begin
                           begin
                              if Next_Command.Kind = Helix_Move_Kind then
                                 Primitive :=
                                   Make_Helix_Primitive
                                     (Corners (N_Corners),
                                      Next_Command.Pos,
                                      Next_Command.Center,
                                      Next_Command.Clockwise);
                              end if;

                              if Near_Full then
                                 Segment_Run :=
                                   Primitive_Run_Direction (Primitive, Corners (N_Corners), Next_Command.Pos);
                                 if not Last_Run_Known then
                                    Last_Run :=
                                      Primitive_Run_Direction
                                        (Primitives (N_Corners), Corners (N_Corners - 1), Corners (N_Corners));
                                 end if;
                              end if;
                           exception
                              when others =>
                                 --  Close the move's dequeue transaction so the queue stays usable after the error.
                                 Command_Queue.Cancel_Dequeue (Reset_Called);
                                 raise;
                           end;

                           if Near_Full
                             and then not Continues_Run (Last_Run, Segment_Run, Corner_Dwell_Times (N_Corners))
                           then
                              --  The block's last run ends here anyway, so leave this move for the next block rather
                              --  than splitting a later run at a capacity limit.
                              Command_Queue.Cancel_Dequeue (Reset_Called);
                              exit Read_In_Commands;
                           end if;

                           Finish_Dequeue_And_Update_Corner_ID (Next_Command.Kind, Accepted_Corner_ID);
                           exit Read_In_Commands when Reset_Called;
                           N_Corners := N_Corners + 1;
                           Extra_Data_This_Corner := 0;
                           Current_Corner_ID := Accepted_Corner_ID;
                           Corners_Extra_Data_End_Indices (N_Corners) := Corners_Extra_Data.Last_Index;
                           Corners (N_Corners) := Next_Command.Pos;
                           Primitives (N_Corners) := Primitive;
                           Segment_Feedrates (N_Corners) := Next_Command.Feedrate;
                           if Next_Command.Move_Limits /= Last_Move_Limits then
                              Last_Move_Limits := Next_Command.Move_Limits;
                              Last_Segment_Limits :=
                                Parameter_Limits
                                  (Limit_Higher_Order_Params (Capped_Parameters (Current_Params, Last_Move_Limits)));
                           end if;
                           Segment_Limits (N_Corners) := Last_Segment_Limits;
                           Corner_Dwell_Times (N_Corners) := Next_Command.Dwell_After;

                           Last_Pos := Next_Command.Pos;
                           Last_Run := Segment_Run;
                           Last_Run_Known := Near_Full;

                           exit Read_In_Commands when N_Corners = Corners_Index (Max_Corners);
                        end;
                  end case;
               end if;
            end;
         end loop Read_In_Commands;

         if Reset_Called then
            --  A reset discarded the queue while this block held a dequeue transaction open.
            return;
         end if;

         if Is_Extra_Data_Overflow_Block then
            Corners_Extra_Data_End_Indices (Corners_Index'First) := Corners_Extra_Data.Last_Index;
            pragma
              Assert
                (Current_Input_Corner_ID = Previous_Output_Corner_ID,
                 "Extra data overflow block corner ID changed while assembling a block.");
         end if;

         if Current_Corner_ID /= 0 and then Current_Input_Corner_ID = Current_Corner_ID then
            --  A capacity boundary leaves the last corner open. An empty queue does not close that corner: wait for a
            --  command to determine whether its extra data continues in an overflow block. A natural end leaves its
            --  move queued, so it never waits.
            pragma Warnings (Off, "potentially blocking operation in protected operation");
            Command_Queue.Wait_For_Corner_Continuation (Associated_Overflow_Block, Reset_Called);
            pragma Warnings (On, "potentially blocking operation in protected operation");
            if Reset_Called then
               return;
            end if;
         end if;

         Block_N_Corners := N_Corners;
         --  This is hacky and not portable, but if we try to assign to the entire record as you normally would then
         --  GCC insists on creating a whole Execution_Block on the stack.

         Block.Blendable_End :=
           Blendable_End and then not Is_Homing_Move and then Flush_Resetting_Data = Flush_Resetting_Data_Type_Default;
         Block.Kind := (if Is_Extra_Data_Overflow_Block then Extra_Data_Overflow_Block_Kind else Motion_Block_Kind);
         Block.Corners := Corners (1 .. N_Corners);
         for I in Block.Corner_Transitions'Range loop
            Block.Corner_Transitions (I) := To_Evaluator (Stop_At (Block.Corners (I)));
         end loop;
         Block.Primitives := Primitives (2 .. N_Corners);
         Block.Corners_Extra_Data_End_Indices := Corners_Extra_Data_End_Indices (1 .. N_Corners);
         Block.Original_Segment_Feedrates := Segment_Feedrates (2 .. N_Corners);
         Block.Segment_Limits := Segment_Limits (2 .. N_Corners);
         Block.First_Corner_ID :=
           (if Is_Extra_Data_Overflow_Block then Previous_Output_Corner_ID else First_Corner_ID);
         Block.Associated_Overflow_Block := Associated_Overflow_Block;
         Block.Limited_Segment_Feedrates := Segment_Feedrates (2 .. N_Corners);
         Block.Corner_Dwell_Times := Corner_Dwell_Times (2 .. N_Corners);
         Block.Flush_Resetting_Data := Flush_Resetting_Data;
         Block.Params := Current_Params;
         Block.Next_Block_Pos := Last_Pos;
         Block.Is_Homing_Move := Is_Homing_Move;
         Block.Homing_Settle_Time := Homing_Settle_Time;

         --  Updating the discriminant above bypasses default initialization and changes the offsets of the
         --  variable-sized arrays. Initialize every later-stage field in the new layout before returning it.
         Clear_Planned_Fields (Block);

         if Is_Homing_Move then
            Block.Params.Axial_Shapers := [others => (Kind => Input_Shapers.No_Shaper)];
         end if;

         Reset_Called := False;

         Current_Params := Next_Params;
      end Run;

      procedure Reset (Last_Assigned_ID : Planner_Corner_ID) is
      begin
         Setup_Done := False;
         Last_Assigned_Corner_ID := Last_Assigned_ID;
         Current_Input_Corner_ID := 0;
      end Reset;

   end Runner;

   procedure Check_Bounds (Pos : Position; Params : Kinematic_Parameters) is
   begin
      if not Position_Is_In_Bounds (Pos, Params) then
         raise Out_Of_Bounds_Error with "Position is outside the configured workspace.";
      end if;
   end Check_Bounds;

   procedure Check_Helix_Bounds
     (Start_Pos, Finish_Pos, Center : Position; Clockwise : Boolean; Params : Kinematic_Parameters) is
   begin
      if not Helix_Is_In_Bounds (Start_Pos, Finish_Pos, Center, Clockwise, Params) then
         raise Out_Of_Bounds_Error with "Helix is outside the configured position limits.";
      end if;
   end Check_Helix_Bounds;

   function Limit_Higher_Order_Params (Params : Kinematic_Parameters) return Kinematic_Parameters is
      New_Params : Kinematic_Parameters := Params;
   begin
      New_Params.Tangential_Velocity_Max :=
        Velocity'Min (New_Params.Tangential_Velocity_Max, 299_792_458_000.1 * mm / s);

      for Axis in Axis_Name loop
         New_Params.Axial_Acceleration_Maxes (Axis) :=
           Acceleration'Min
             (New_Params.Axial_Acceleration_Maxes (Axis), New_Params.Axial_Velocity_Maxes (Axis) / Interpolation_Time);
         New_Params.Axial_Jerk_Maxes (Axis) :=
           Jerk'Min
             (New_Params.Axial_Jerk_Maxes (Axis), New_Params.Axial_Acceleration_Maxes (Axis) / Interpolation_Time);
         New_Params.Axial_Snap_Maxes (Axis) :=
           Snap'Min (New_Params.Axial_Snap_Maxes (Axis), New_Params.Axial_Jerk_Maxes (Axis) / Interpolation_Time);
         New_Params.Axial_Crackle_Maxes (Axis) :=
           Crackle'Min
             (New_Params.Axial_Crackle_Maxes (Axis), New_Params.Axial_Snap_Maxes (Axis) / Interpolation_Time);
      end loop;

      --  The tangential velocity limit is usually left far above the axial ones, so tangential acceleration is not
      --  tied to it.
      New_Params.Tangential_Jerk_Max :=
        Jerk'Min (New_Params.Tangential_Jerk_Max, New_Params.Tangential_Acceleration_Max / Interpolation_Time);
      New_Params.Tangential_Snap_Max :=
        Snap'Min (New_Params.Tangential_Snap_Max, New_Params.Tangential_Jerk_Max / Interpolation_Time);
      New_Params.Tangential_Crackle_Max :=
        Crackle'Min (New_Params.Tangential_Crackle_Max, New_Params.Tangential_Snap_Max / Interpolation_Time);

      return New_Params;
   end Limit_Higher_Order_Params;

end Prunt.Motion_Planner.Planner.Preprocessor;
