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

with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Real_Time;
with Prunt.Limited_Shared_Pointers;
with Prunt.Print_Time_Estimates;

separate (Prunt.Controller)
package body Estimates is

   use type Ada.Real_Time.Time_Span;
   use type Print_Time_Estimates.Event_Count;
   use all type Print_Time_Estimates.Estimate_Phase;
   use all type Print_Time_Estimates.Print_Progress;

   Rejection_Wait_Limit : constant Duration := 10.0;
   --  How long a line may stay rejected with Gcode_Temporarily_Rejected_Error without progress through the work queued
   --  before its first rejection, after which the estimate reports that the file would wait there indefinitely.

   Refine_Window : constant Time := Print_Time_Estimates.Near_Term_Horizon;
   --  While the file runs, another pass is made once merged lines could make the remaining time anywhere in the next
   --  Refine_Window of the estimate off by more than Print_Time_Estimate_Settings.Refine_Error, but not sooner than
   --  Print_Time_Estimate_Settings.Refine_Interval after the last. Small files never merge lines, so they are
   --  estimated once.

   Status_Poll_Interval : constant Duration := Duration'Min (1.0, Print_Time_Estimate_Settings.Refine_Interval);
   --  How often Producer checks whether another pass is wanted.

   Clock_Epoch : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
   --  The origin of the clock that the remaining time counts down with.

   function Seconds_Since_Epoch return Time
   is (Dimensionless (Ada.Real_Time.To_Duration (Ada.Real_Time."-" (Ada.Real_Time.Clock, Clock_Epoch))) * s);

   subtype Tracking_Generation is File_Run_ID;
   --  Numbers the files whose progress is tracked, so that an estimate is only given the progress of its own file and
   --  a block end is only counted for the run of the file that it comes from.

   type Tracking_State is (Not_Tracking, Running, Ended);
   --  Ended: the G-code processor has dispatched the last line of the file, which may not have run yet.

   type Line_Position is record
      Before, After : File_Line_Count := 0;
      Fraction      : Dimensionless := 0.0;
   end record;
   --  A position in the file. The time left there is that after line Before, less Fraction of the time of the lines
   --  after Before up to After.

   type Live_Report is record
      Generation : Tracking_Generation := 0;
      File_Name  : Virtual_String;
      State      : Tracking_State := Not_Tracking;
      Finished   : Boolean := False;
      --  Ended, and the hardware has executed the last corner of the file.
      Reached    : Planner_Corner_ID := 0;
      --  The last primary planner corner that the hardware has executed.
      Current    : Line_Position;
      --  The position of Reached in the file.
      Next       : Line_Position;
      --  The position of the corner after Reached.
      Block_End  : File_Line_Count := 0;
      --  The last line of the file whose block end, such as a dwell or heater wait, has started: the step generator
      --  has reached it and the hardware has executed every command before it.
      In_Block_End : Boolean := False;
      --  Block_End is still running: the hardware has executed no command after it.
      Paused     : Boolean := False;
      --  The step generator is paused, from the stop at its pause point until it returns to the file's motion after
      --  the resume plan, so the machine makes no progress through the file. The step generator runs a little ahead
      --  of the hardware, so this starts and ends about that much before the machine stops and moves on.
   end record;

   function Current_Line (Live : Live_Report) return File_Line_Count
   is (if Live.In_Block_End then File_Line_Count'Max (Live.Block_End, Live.Current.After)
       elsif Live.Current.Fraction >= 1.0
       then File_Line_Count'Max (Live.Block_End, File_Line_Count'Max (Live.Current.After, Live.Next.After))
       else File_Line_Count'Max (Live.Block_End, Live.Current.After));
   --  The line that the machine is running: that of a block end in progress, such as a heater wait, or else that of
   --  the motion towards the next corner. Block ends matter at the start of a file, which often waits for heaters
   --  before it moves.

   package Module_State_Maps is new Ada.Containers.Indefinite_Ordered_Maps (Virtual_String, Estimation_State'Class);

   package Config_Pointers is new Limited_Shared_Pointers (Config.Config_File);

   type Request is limited record
      Generation    : Tracking_Generation := 0;
      --  The file's number in Tracker.
      File_Name     : Virtual_String;
      Reader        : Gcode_Queues.Line_Reader;
      Start         : Position;
      Params        : Motion_Planner.Kinematic_Parameters;
      Move_Limits   : Motion_Planner.Motion_Limits;
      Homed         : Homed_Axis_Array;
      Motor_Map     : Transforms.Motor_Position_Map;
      Transform     : Transforms.Kinematic_Transform;
      States        : Module_State_Maps.Map;
      Module_Config : Config_Pointers.Ref;
   end record;
   --  Everything an estimate needs from the moment its file starts. Its estimation instances refer to Module_Config,
   --  so they must be released first. Finalizing its reader closes the file.

   package Request_Pointers is new Limited_Shared_Pointers (Request);
   --  Requests pass from the G-code processor's task to Producer through Requests, which hands back every request it
   --  lets go of, so that no file is closed inside its protected actions.

   type End_Of_Estimate is new Extra_Block_Resetting_Data with null record;
   --  Ends the last block of a pass, so that Consumer knows when it has timed everything.

   Stop_Requested : Boolean := False
   with Atomic;
   Executed       : Planner_Corner_ID := 0
   with Atomic;
   Reading_Line   : File_Line_Count := 0
   with Atomic;
   --  The line Producer is dispatching, for reports of problems that no corner places.
   Pass_Failed    : Boolean := False
   with Atomic;
   --  Consumer stopped timing the pass because planning failed or it raised.
   Run_Ended      : Boolean := False
   with Atomic;
   --  A line of the pass has queued a block end that ends the controller's run, see Note_Estimate_Flush.

   Estimate_Transform : Transforms.Kinematic_Transform;
   --  The kinematic transform of the estimate in progress. Only Producer's task uses it, see Kinematic_Transform.

   protected Config_Holder is
      procedure Set (Item : Config_Pointers.Ref);
      function Get return Config_Pointers.Ref;
   private
      Value : Config_Pointers.Ref := Config_Pointers.Null_Ref;
   end Config_Holder;
   --  The stored configuration that the live modules were initialized from. Each request keeps its own reference, so
   --  an estimate in progress keeps its configuration across a reload.

   protected body Config_Holder is
      procedure Set (Item : Config_Pointers.Ref) is
      begin
         Value := Item;
      end Set;

      function Get return Config_Pointers.Ref
      is (Value);
   end Config_Holder;

   protected Requests is
      procedure Replace (Item : in out Request_Pointers.Ref);
      --  Make Item the pending request, or drop the pending one if Item is null, and cancel the estimate in progress.
      --  Item is left with the request it replaced, if any, for the caller to release.

      procedure Begin_Handoff (File_Name : Virtual_String);
      --  Record that the G-code processor is about to take the reader of an idle estimate of File_Name from the queue.
      --  Neither the queue nor this object holds the reader until Publish makes its request pending, so until then
      --  Drop_File notes that it has dropped File_Name instead.

      procedure Publish (Item : in out Request_Pointers.Ref; Handed_Over : Boolean; Published : out Boolean);
      --  Replace the pending request with Item as Replace does, unless Handed_Over says that Item is the request of
      --  the handoff that Begin_Handoff began and Drop_File has dropped its file since then: the reader may then be of
      --  the contents that an upload replaced, so nothing changes, Published is False, and Item is left for the caller
      --  to release. Ends the handoff.

      entry Next (Item : out Request_Pointers.Ref);
      --  Wait for a request and start it. Producer calls this between estimates, with Item null.

      procedure Set_Planner_Active (Active : Boolean);
      --  Record whether My_Estimating_Motion_Planner is set up, so that it may be told to discard input.

      procedure Release_Producer;
      --  Make My_Estimating_Motion_Planner discard input, if it is set up, so that a Producer waiting for it returns.

      entry Wait_For_Stop;
      --  Wait until the estimate in progress is cancelled. Producer calls this between passes.

      procedure Drop_File
        (File_Name : Virtual_String; Keep : Tracking_Generation; Dropped : in out Request_Pointers.Ref);
      --  Drop the pending request and cancel the estimate in progress if they are of File_Name, unless they are of
      --  file Keep, and drop a handoff of File_Name, see Begin_Handoff. Dropped is left with a pending request that
      --  was dropped, for the caller to release.
   private
      Pending         : Request_Pointers.Ref;
      Planner_Active  : Boolean := False;
      Stopping        : Boolean := False;
      --  The same as Stop_Requested, which a barrier can not see.
      Current_Name    : Virtual_String;
      Current_File    : Tracking_Generation := 0;
      --  The request that Next last started.
      Handoff_Active  : Boolean := False;
      Handoff_Name    : Virtual_String;
      Handoff_Dropped : Boolean := False;
      --  The handoff that Begin_Handoff began and Publish has not ended, and whether Drop_File has dropped its file.
      --  The handoff is of an idle file, which is never the running file that Drop_File keeps.
   end Requests;

   protected body Requests is
      procedure Replace (Item : in out Request_Pointers.Ref) is
         Replaced : constant Request_Pointers.Ref := Pending;
      begin
         Pending := Item;
         Item := Replaced;
         Stop_Requested := True;
         Stopping := True;
         Release_Producer;
      end Replace;

      procedure Begin_Handoff (File_Name : Virtual_String) is
      begin
         Handoff_Active := True;
         Handoff_Name := File_Name;
         Handoff_Dropped := False;
      end Begin_Handoff;

      procedure Publish (Item : in out Request_Pointers.Ref; Handed_Over : Boolean; Published : out Boolean) is
      begin
         Published := not (Handed_Over and then Handoff_Active and then Handoff_Dropped);
         Handoff_Active := False;
         Handoff_Dropped := False;
         if Published then
            Replace (Item);
         end if;
      end Publish;

      entry Next (Item : out Request_Pointers.Ref) when not Pending.Is_Null is
      begin
         Item := Pending;
         Current_Name := Pending.Get.Element.File_Name;
         Current_File := Pending.Get.Element.Generation;
         Pending := Request_Pointers.Null_Ref;
         Stop_Requested := False;
         Stopping := False;
      end Next;

      procedure Set_Planner_Active (Active : Boolean) is
      begin
         Planner_Active := Active;
         if Active and then Stop_Requested then
            Release_Producer;
         end if;
      end Set_Planner_Active;

      procedure Release_Producer is
      begin
         if Planner_Active then
            My_Estimating_Motion_Planner.Discard_Input;
         end if;
      end Release_Producer;

      entry Wait_For_Stop when Stopping is
      begin
         null;
      end Wait_For_Stop;

      procedure Drop_File
        (File_Name : Virtual_String; Keep : Tracking_Generation; Dropped : in out Request_Pointers.Ref) is
      begin
         if Handoff_Active and then Handoff_Name = File_Name then
            Handoff_Dropped := True;
         end if;
         if not Pending.Is_Null
           and then Pending.Get.Element.File_Name = File_Name
           and then Pending.Get.Element.Generation /= Keep
         then
            Dropped := Pending;
            Pending := Request_Pointers.Null_Ref;
         end if;
         if Current_Name = File_Name and then Current_File /= Keep then
            --  Producer may have finished it, which leaves this until the next request, as Next clears it.
            Stop_Requested := True;
            Stopping := True;
            Release_Producer;
         end if;
      end Drop_File;
   end Requests;

   protected Registry is
      procedure Load (Instances : Module_Instance_Maps.Map);
      procedure Clear;
      procedure Get_Motion_Preparers (Handlers : out Module_Instance_Vectors.Vector);
      procedure Get_Extrusion_Validators (Handlers : out Module_Instance_Vectors.Vector);
   private
      Preparers  : Module_Instance_Vectors.Vector;
      Validators : Module_Instance_Vectors.Vector;
   end Registry;

   protected body Registry is
      procedure Load (Instances : Module_Instance_Maps.Map) is
      begin
         Clear;
         for Instance of Instances loop
            if Instance.Get.Element.all in My_Modules.Motion_Preparer'Class then
               Preparers.Append (Instance);
            end if;
            if Instance.Get.Element.all in Extrusion_Setpoint_Validator'Class then
               Validators.Append (Instance);
            end if;
         end loop;
      end Load;

      procedure Clear is
      begin
         --  Clear alone may keep the elements in the vector's storage, and with them the estimation instances, which
         --  refer to the configuration snapshot that the next start releases.
         for Instance of Preparers loop
            Instance := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         end loop;
         Preparers.Clear;
         for Instance of Validators loop
            Instance := My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         end loop;
         Validators.Clear;
      end Clear;

      procedure Get_Motion_Preparers (Handlers : out Module_Instance_Vectors.Vector) is
      begin
         Handlers := Preparers;
      end Get_Motion_Preparers;

      procedure Get_Extrusion_Validators (Handlers : out Module_Instance_Vectors.Vector) is
      begin
         Handlers := Validators;
      end Get_Extrusion_Validators;
   end Registry;

   package Line_Rings is

      type Corner_Line is record
         Corner : Planner_Corner_ID := 0;
         Line   : File_Line_Count := 0;
      end record;
      --  The corners after the previous entry's, up to Corner, come from Line.

      type Ring (Capacity : Positive) is private;
      --  Entries in increasing order of corner, oldest first, above a floor entry: the newest entry dropped, or the
      --  one given to Clear.

      procedure Clear (This : in out Ring; Floor : Corner_Line := (Corner => 0, Line => 0));
      --  Forget every entry and make Floor the floor.

      function Length (This : Ring) return Natural;

      function Element (This : Ring; Index : Positive) return Corner_Line
      with Pre => Index <= Length (This);
      --  Return the entry at Index, counting from the oldest.

      function Floor (This : Ring) return Corner_Line;

      function Last_Corner (This : Ring) return Planner_Corner_ID;
      --  Return the corner of the newest entry, or of the floor if there is none.

      procedure Append (This : in out Ring; Item : Corner_Line)
      with Pre => Item.Corner > Last_Corner (This);
      --  Add Item after the newest entry. If the ring is full, Item replaces the newest entry instead, so that the
      --  corners of the newest entry are taken to come from Item's line.

      procedure Drop_Before (This : in out Ring; Corner : Planner_Corner_ID);
      --  Forget the entries whose corners are below Corner. The newest of them becomes the floor.

   private

      type Corner_Line_Array is array (Positive range <>) of Corner_Line;

      type Ring (Capacity : Positive) is record
         Entries : Corner_Line_Array (1 .. Capacity);
         First   : Positive := 1;
         Count   : Natural := 0;
         Lowest  : Corner_Line;
      end record;

   end Line_Rings;
   --  Maps the corners of a planner to the file lines they come from.

   package body Line_Rings is

      procedure Clear (This : in out Ring; Floor : Corner_Line := (Corner => 0, Line => 0)) is
      begin
         This.First := 1;
         This.Count := 0;
         This.Lowest := Floor;
      end Clear;

      function Length (This : Ring) return Natural
      is (This.Count);

      function Element (This : Ring; Index : Positive) return Corner_Line
      is (This.Entries ((This.First - 1 + Index - 1) mod This.Capacity + 1));

      function Floor (This : Ring) return Corner_Line
      is (This.Lowest);

      function Last_Corner (This : Ring) return Planner_Corner_ID
      is (if This.Count = 0 then This.Lowest.Corner else Element (This, This.Count).Corner);

      procedure Append (This : in out Ring; Item : Corner_Line) is
      begin
         if This.Count < This.Capacity then
            This.Count := @ + 1;
         end if;
         This.Entries ((This.First - 1 + This.Count - 1) mod This.Capacity + 1) := Item;
      end Append;

      procedure Drop_Before (This : in out Ring; Corner : Planner_Corner_ID) is
      begin
         while This.Count > 0 and then This.Entries (This.First).Corner < Corner loop
            This.Lowest := This.Entries (This.First);
            This.First := This.First mod This.Capacity + 1;
            This.Count := @ - 1;
         end loop;
      end Drop_Before;

   end Line_Rings;

   Corner_Line_Capacity : constant Positive :=
     My_Estimating_Motion_Planner.Block_Capacity * Positive (Max_Planner_Block_Corners) + 2_000;
   --  More than the corners that can be queued but not yet timed: those of every block in the ring and of the
   --  planner's input queue, so it does not fill. If it did, a line's time would be counted under a later line.

   protected Corner_Lines is
      procedure Start_Line (Line : File_Line_Count);
      --  Record that Producer is dispatching Line, so that the corners it queues come from Line until it records them.

      procedure Record_Line (Corner : Planner_Corner_ID; Line : File_Line_Count);
      --  Record that the corners queued since the last call, up to Corner, come from Line.

      procedure Line_Of (Corner : Planner_Corner_ID; Line : out File_Line_Count);
      --  Return the line of Corner and forget the entries before it. Corners must not decrease between calls. A corner
      --  that has not been recorded comes from the line being dispatched, which is read in the same action, as
      --  Producer may otherwise record the corner and start the next line in between.

      procedure Clear;
   private
      Entries : Line_Rings.Ring (Corner_Line_Capacity);
      Reading : File_Line_Count := 0;
   end Corner_Lines;
   --  The lines of the corners of My_Estimating_Motion_Planner that Consumer has not timed.

   protected body Corner_Lines is
      procedure Start_Line (Line : File_Line_Count) is
      begin
         Reading := Line;
      end Start_Line;

      procedure Record_Line (Corner : Planner_Corner_ID; Line : File_Line_Count) is
      begin
         Line_Rings.Append (Entries, (Corner => Corner, Line => Line));
      end Record_Line;

      procedure Line_Of (Corner : Planner_Corner_ID; Line : out File_Line_Count) is
      begin
         Line_Rings.Drop_Before (Entries, Corner);
         Line := (if Line_Rings.Length (Entries) > 0 then Line_Rings.Element (Entries, 1).Line else Reading);
      end Line_Of;

      procedure Clear is
      begin
         Line_Rings.Clear (Entries);
         Reading := 0;
      end Clear;
   end Corner_Lines;

   Line_Mark_Capacity : constant Positive :=
     My_Motion_Planner.Block_Capacity * Positive (Max_Planner_Block_Corners) + 4_000;
   --  More than the lines with corners that are usually dispatched but not yet executed: at most one for each corner
   --  of the primary planner's blocks and input queue, and for each corner in the hardware's command queue. If it
   --  ever fills, the newest mark takes in the next line's corners, so a line may be shown a little early.

   protected Tracker is
      procedure Start (Base : Planner_Corner_ID; File_Name : Virtual_String; Generation : out Tracking_Generation);
      --  Track the progress of a new file, whose corners come after Base on the primary planner.

      procedure Record_Line (Line : File_Line_Count; Last_Corner : Planner_Corner_ID; File_Ended : Boolean);
      --  Record that the corners queued since the last call, up to Last_Corner, come from Line, and whether the file
      --  has ended.

      procedure Stop;
      --  Stop tracking the file.

      procedure Detach (Generation : out Tracking_Generation; Detached : out Boolean);
      --  Stop tracking the file and number an estimate whose file will not run, unless the hardware has not executed
      --  all of the file's motion, when Detached is False and the file is still tracked.

      procedure Note_Block_End (Run : File_Run_ID; Line : File_Line_Count; After_Command : Command_Index);
      --  Record that the step generator has reached the block end of Line of the file that Start numbered Run, which
      --  starts once the hardware has executed After_Command.

      procedure Locate (Report : out Live_Report);
      --  Return how far the file has got.
   private
      procedure Release;
      --  Catch up with the hardware and forget the marks of the corners before the last one it has executed.

      function Position_Of (Corner : Planner_Corner_ID) return Line_Position;
      --  Return the position in the file of a corner that has not been released.

      function Is_Finished return Boolean;
      --  Return whether the file has ended and the hardware has executed its last corner. The G-code processor ends
      --  every file with a flush, whose corner the hardware only executes once the block ends before it, such as a
      --  heater wait, are done, so a file stays running through a wait after its last move.

      Marks      : Line_Rings.Ring (Line_Mark_Capacity);
      --  The lines of the primary planner's corners. The floor is the last released mark, or Base and line 0.
      Base       : Planner_Corner_ID := 0;
      Reached    : Planner_Corner_ID := 0;
      Dispatched : File_Line_Count := 0;
      --  The last line passed to Record_Line.
      State      : Tracking_State := Not_Tracking;
      Generation : Tracking_Generation := 0;
      File       : Virtual_String;
      Block_End  : File_Line_Count := 0;
      Block_End_Command : Command_Index := 0;
      Pending_End     : File_Line_Count := 0;
      Pending_Command : Command_Index := 0;
      --  The latest block end that the step generator has reached and the command it follows, until the hardware has
      --  executed that command. An older one that has not started when a newer one arrives is skipped.
   end Tracker;

   protected body Tracker is
      procedure Release is
      begin
         if Pending_End > 0 and then Last_Command_Executed.Get >= Pending_Command then
            Block_End := File_Line_Count'Max (Block_End, Pending_End);
            Block_End_Command := Pending_Command;
            Pending_End := 0;
         end if;
         Reached := Planner_Corner_ID'Max (Reached, Last_Command_Executed.Get_Current_Corner);
         Line_Rings.Drop_Before (Marks, Reached);
      end Release;

      function Position_Of (Corner : Planner_Corner_ID) return Line_Position is
         Released : constant Line_Rings.Corner_Line := Line_Rings.Floor (Marks);
         Previous : Planner_Corner_ID := Released.Corner;
      begin
         if Corner < Base or else (Corner = Base and then Corner > Reached) then
            --  Nothing from the file has been sent, so every line may still have to run.
            return (Before => 0, After => 0, Fraction => 0.0);
         elsif Corner = Base then
            --  The hardware has executed everything before the file. The commands of the file's first segment, up to
            --  its first corner, are executed with Base as the last corner, so the machine may be running them.
            return (Before => 0, After => 0, Fraction => 1.0);
         end if;

         for Index in 1 .. Line_Rings.Length (Marks) loop
            declare
               Mark : constant Line_Rings.Corner_Line := Line_Rings.Element (Marks, Index);
            begin
               if Mark.Corner >= Corner then
                  --  Every line before the mark's has run: its corners only start once the block ends of those lines,
                  --  such as dwells and heater waits, are done. The mark of a file with no lines is on line 0.
                  return
                    (Before   => File_Line_Count'Max (Mark.Line, 1) - 1,
                     After    => Mark.Line,
                     Fraction =>
                       Dimensionless'Min
                         (1.0,
                          Dimensionless'Max
                            (0.0, Dimensionless (Corner - Previous) / Dimensionless (Mark.Corner - Previous))));
               end if;
               Previous := Mark.Corner;
            end;
         end loop;

         if Corner > Reached then
            --  The next corner comes from a line that has not been dispatched yet.
            return (Before => Dispatched, After => Dispatched, Fraction => 0.0);
         else
            --  Every mark has been released.
            return (Before => Released.Line, After => Released.Line, Fraction => 0.0);
         end if;
      end Position_Of;

      function Is_Finished return Boolean
      is (State = Ended and then (Line_Rings.Length (Marks) = 0 or else Line_Rings.Last_Corner (Marks) <= Reached));

      procedure Start (Base : Planner_Corner_ID; File_Name : Virtual_String; Generation : out Tracking_Generation) is
      begin
         File := File_Name;
         Block_End := 0;
         Pending_End := 0;
         Tracker.Generation := @ + 1;
         Generation := Tracker.Generation;
         Tracker.Base := Base;
         Reached := Last_Command_Executed.Get_Current_Corner;
         Line_Rings.Clear (Marks, Floor => (Corner => Base, Line => 0));
         Dispatched := 0;
         State := Running;
      end Start;

      procedure Record_Line (Line : File_Line_Count; Last_Corner : Planner_Corner_ID; File_Ended : Boolean) is
      begin
         if State /= Running then
            return;
         end if;

         Release;
         Dispatched := Line;
         if Last_Corner > Line_Rings.Last_Corner (Marks) then
            Line_Rings.Append (Marks, (Corner => Last_Corner, Line => Line));
         end if;
         if File_Ended then
            State := Ended;
         end if;
      end Record_Line;

      procedure Stop is
      begin
         State := Not_Tracking;
         Line_Rings.Clear (Marks);
      end Stop;

      procedure Detach (Generation : out Tracking_Generation; Detached : out Boolean) is
      begin
         Release;
         Detached := State = Not_Tracking or else Is_Finished;
         if Detached then
            Tracker.Generation := @ + 1;
            Generation := Tracker.Generation;
            State := Not_Tracking;
            Line_Rings.Clear (Marks);
         else
            Generation := Tracker.Generation;
         end if;
      end Detach;

      procedure Note_Block_End (Run : File_Run_ID; Line : File_Line_Count; After_Command : Command_Index) is
      begin
         --  A file run again as soon as its last line is dispatched starts before its last run's block ends do.
         if State /= Not_Tracking and then Run = Generation then
            Release;
            Pending_End := Line;
            Pending_Command := After_Command;
            Release;
         end if;
      end Note_Block_End;

      procedure Locate (Report : out Live_Report) is
      begin
         Release;
         Report :=
           (Generation => Generation,
            File_Name  => File,
            State      => State,
            Finished   => Is_Finished,
            Reached    => Reached,
            Current    => Position_Of (Reached),
            Next       => Position_Of (Reached + 1),
            Block_End  => Block_End,
            In_Block_End => Block_End > 0 and then Last_Command_Executed.Get <= Block_End_Command,
            Paused     => My_Step_Generator.Is_Paused);
      end Locate;
   end Tracker;

   protected Pass_Sync is
      procedure Begin_Pass;
      entry Wait_For_Pass;
      procedure Finish_Pass;
      entry Wait_For_Consumer;
   private
      Started  : Boolean := False;
      Finished : Boolean := False;
   end Pass_Sync;

   protected body Pass_Sync is
      procedure Begin_Pass is
      begin
         Started := True;
         Finished := False;
      end Begin_Pass;

      entry Wait_For_Pass when Started is
      begin
         Started := False;
      end Wait_For_Pass;

      procedure Finish_Pass is
      begin
         Finished := True;
      end Finish_Pass;

      entry Wait_For_Consumer when Finished is
      begin
         Finished := False;
      end Wait_For_Consumer;
   end Pass_Sync;

   type Timeline_Access is access Print_Time_Estimates.Timeline;

   type Pass_Outcome is (Completed, Stopped_Early, Cancelled);
   --  Completed: the pass reached the end of the file or the line at which the file would stop. Stopped_Early: it
   --  ended before that, for a reason that depends on timing, such as a planning failure or an internal error, and its
   --  file still runs. Cancelled: the estimate is no longer wanted.

   type Display_Stage is (Moving, In_Block_End, After_Block_End);
   --  Where the machine is between the corner it has reached and the next: moving towards the next, or running, or
   --  past, a block end that follows the reached corner, such as a dwell or a heater wait.

   type Change_Count is mod 2**32;

   protected Store is
      procedure Begin_Estimate
        (File_Name : Virtual_String; File_Size : Long_Long_Integer; For_File : Tracking_Generation);
      --  Start the first pass of an estimate of the file that Tracker numbers For_File.

      procedure Begin_Refinement;
      --  Start another pass, which keeps only the totals of the lines that have run.

      procedure Forget (For_File : Tracking_Generation);
      --  Drop the estimate, because For_File has started without one.

      procedure Forget_File (File_Name : Virtual_String; Keep : Tracking_Generation);
      --  Drop the estimate if it is of File_Name, unless it is the estimate of file Keep. Later calls about the
      --  dropped estimate's file do nothing.

      procedure Add_Time (Line : File_Line_Count; Amount : Time);
      procedure Add_Stop
        (Line : File_Line_Count; Reason : Virtual_String; Unknown_Duration : Boolean; Known_Duration : Time);
      procedure Set_Bytes_Read (Bytes : Long_Long_Integer);

      procedure Report_Problem (Line : File_Line_Count; Message : Virtual_String);
      --  Record that the file would not run past Line. Only the first problem of the first pass is kept.

      procedure Finish (For_File : Tracking_Generation; Outcome : Pass_Outcome);
      --  End the pass. A completed pass replaces the published one, and so does a first pass that stopped early, with
      --  the problem that stopped it. A cancelled first pass cancels the estimate, while a cancelled later pass is
      --  discarded, which happens only once its file's progress is no longer shown. A later pass that stopped early is
      --  kept and used up to the line it reached, as the published pass no longer holds the lines before that (see
      --  Print_Time_Estimates.Abandon_Pass), and no other pass follows it. Does nothing unless the estimate is of
      --  For_File.

      procedure Discard_Before (For_File : Tracking_Generation; Line : File_Line_Count);
      --  Release what only describes lines up to Line, which have run, if the estimate is of For_File.

      function Refinement_Wanted return Boolean;
      --  Return whether another pass would make the estimate of the next Refine_Window more exact.

      procedure Get_Status (Live : Live_Report; Clock : Time; Result : out Print_Time_Estimate);
      --  Return the estimate and, if Live is about its file, the file's progress at Clock.
   private
      function Waits_Text return Virtual_String;
      --  List the reasons for unknown waits with their counts.

      function Waits_Ahead_Text (Completed_Line : File_Line_Count) return Virtual_String;
      --  List the reasons for the unknown waits after Completed_Line with their counts, in the order of Waits_Text.

      Estimate       : Timeline_Access :=
        new Print_Time_Estimates.Timeline (Print_Time_Estimates.Capacity_For (Print_Time_Estimate_Settings.Memory));
      Phase          : Print_Time_Estimates.Estimate_Phase := No_Estimate;
      File           : Virtual_String;
      Generation     : Tracking_Generation := 0;
      Size           : Long_Long_Integer := 0;
      Bytes          : Long_Long_Integer := 0;
      Problem_Line   : File_Line_Count := 0;
      Problem        : Virtual_String;
      Refining       : Boolean := False;
      --  A pass other than the first is being built, or one that stopped early is kept, see Finish.
      Discarded      : File_Line_Count := 0;
      --  The last line passed to Print_Time_Estimates.Discard_Before, which every line looked up is clamped to.
      Last_Kept_From : File_Line_Count := 0;
      --  The Kept_From of the latest pass.
      Passes         : Natural := 0;
      --  Passes finished since Begin_Estimate.
      Display        : Print_Time_Estimates.Countdown;
      Display_Key    : Planner_Corner_ID := 0;
      --  The Position given to Display, which changes whenever the corner that the machine has reached or its
      --  Display_Stage does.
      Shown_Reached  : Planner_Corner_ID := 0;
      Shown_Stage    : Display_Stage := Moving;
      Changes        : Change_Count := 0;
      --  Counts the changes to the remaining time ahead of the lines that have run: refinements as they are built and
      --  published.
      Shown_Changes  : Change_Count := 0;
      --  Changes as of the last update of Display.
   end Store;

   protected body Store is
      procedure Begin_Estimate
        (File_Name : Virtual_String; File_Size : Long_Long_Integer; For_File : Tracking_Generation) is
      begin
         Print_Time_Estimates.Clear (Estimate.all);
         Print_Time_Estimates.Start_Pass (Estimate.all, 0);
         Phase := Estimating;
         File := File_Name;
         Generation := For_File;
         Size := File_Size;
         Bytes := 0;
         Problem_Line := 0;
         Problem := "";
         Refining := False;
         Discarded := 0;
         Last_Kept_From := 0;
         Passes := 0;
         Print_Time_Estimates.Reset (Display);
      end Begin_Estimate;

      procedure Forget (For_File : Tracking_Generation) is
      begin
         Phase := No_Estimate;
         Generation := For_File;
         Print_Time_Estimates.Reset (Display);
      end Forget;

      procedure Forget_File (File_Name : Virtual_String; Keep : Tracking_Generation) is
      begin
         if Phase /= No_Estimate and then File = File_Name and then Generation /= Keep then
            Phase := No_Estimate;
            --  No file has this number, as Tracker numbers them from 1.
            Generation := 0;
            Print_Time_Estimates.Reset (Display);
         end if;
      end Forget_File;

      procedure Begin_Refinement is
      begin
         Print_Time_Estimates.Start_Pass (Estimate.all, Discarded);
         Refining := True;
         Last_Kept_From := Discarded;
      end Begin_Refinement;

      procedure Add_Time (Line : File_Line_Count; Amount : Time) is
      begin
         if Refining then
            Changes := @ + 1;
         end if;
         Print_Time_Estimates.Add_Time
           (Estimate.all, File_Line_Count'Max (Line, Print_Time_Estimates.Current_Line (Estimate.all)), Amount);
      end Add_Time;

      procedure Add_Stop
        (Line : File_Line_Count; Reason : Virtual_String; Unknown_Duration : Boolean; Known_Duration : Time) is
      begin
         if Refining then
            Changes := @ + 1;
         end if;
         Print_Time_Estimates.Add_Stop
           (Estimate.all,
            File_Line_Count'Max (Line, Print_Time_Estimates.Current_Line (Estimate.all)),
            Reason,
            Unknown_Duration,
            Known_Duration);
      end Add_Stop;

      procedure Set_Bytes_Read (Bytes : Long_Long_Integer) is
      begin
         Store.Bytes := Bytes;
      end Set_Bytes_Read;

      procedure Report_Problem (Line : File_Line_Count; Message : Virtual_String) is
      begin
         --  A later pass runs the same lines from the same state, so it can only find the same problem or one that
         --  depends on timing, such as an internal error.
         if Problem.Is_Empty and then not Refining then
            Problem_Line := Line;
            Problem := Message;
         end if;
      end Report_Problem;

      procedure Finish (For_File : Tracking_Generation; Outcome : Pass_Outcome) is
      begin
         if For_File /= Generation then
            --  Forget has dropped the estimate. Begin_Estimate clears what the pass left.
            return;
         elsif Refining then
            case Outcome is
               when Completed     =>
                  Print_Time_Estimates.Finish_Pass (Estimate.all);
                  Passes := @ + 1;
                  Changes := @ + 1;
                  Refining := False;

               when Cancelled     =>
                  Print_Time_Estimates.Abandon_Pass (Estimate.all);
                  Refining := False;

               when Stopped_Early =>
                  --  Publishing it would drop the rest of the file, and abandoning it the lines it has reached. It is
                  --  as good as the published pass up to there, so it stays in use, and Refining blocks another pass.
                  null;
            end case;
            return;
         end if;

         if Outcome = Cancelled then
            Print_Time_Estimates.Abandon_Pass (Estimate.all);
            Phase := Estimate_Cancelled;
         else
            Print_Time_Estimates.Finish_Pass (Estimate.all);
            Phase := Estimated;
            Passes := 1;
         end if;
      end Finish;

      procedure Discard_Before (For_File : Tracking_Generation; Line : File_Line_Count) is
      begin
         if For_File = Generation and then Phase in Estimating | Estimated and then Line > Discarded then
            Discarded := Line;
            Print_Time_Estimates.Discard_Before (Estimate.all, Discarded);
         end if;
      end Discard_Before;

      function Refinement_Wanted return Boolean
      is (Phase = Estimated
          and then not Refining
          and then Problem.Is_Empty
          and then Discarded > Last_Kept_From
          and then Print_Time_Estimates.Error_Ahead (Estimate.all, Discarded, Refine_Window)
                   > Print_Time_Estimate_Settings.Refine_Error);

      procedure Get_Status (Live : Live_Report; Clock : Time; Result : out Print_Time_Estimate) is
         Whole : Print_Time_Estimates.Remaining_Estimate;
      begin
         if Phase = No_Estimate then
            Result := (Phase => No_Estimate, others => <>);
            return;
         elsif Phase = Estimate_Cancelled then
            Result := (Phase => Estimate_Cancelled, File_Name => File, others => <>);
            return;
         end if;

         Whole := Print_Time_Estimates.Total (Estimate.all);
         Result :=
           (Phase         => Phase,
            File_Name     => File,
            Fraction_Read =>
              (if Phase = Estimated then 1.0
               elsif Size > 0 then Dimensionless'Min (1.0, Dimensionless (Bytes) / Dimensionless (Size))
               else 0.0),
            Known_Time    => Whole.Known_Time,
            Unknown_Waits => Long_Long_Integer (Whole.Unknown_Waits),
            Waits         => Waits_Text,
            Problem_Line  => (if Problem.Is_Empty then 0 else Problem_Line),
            Problem       => Problem,
            Passes        => Passes,
            others        => <>);

         if Live.Generation /= Generation or else Live.State = Not_Tracking then
            Print_Time_Estimates.Reset (Display);
            return;
         end if;

         Discard_Before (Live.Generation, Live.Current.Before);
         if Phase /= Estimated then
            --  The estimate only covers the lines read so far, so easing it in would hold the time shown low long
            --  after the estimate completes.
            Print_Time_Estimates.Reset (Display);
         end if;
         declare
            function Left_After (Line : File_Line_Count) return Print_Time_Estimates.Remaining_Estimate
            is (Print_Time_Estimates.Remaining (Estimate.all, File_Line_Count'Max (Line, Discarded)));

            type Time_Left is record
               Known_Time, Error_Bound : Time := 0.0 * s;
            end record;

            function Left_At (Position : Line_Position) return Time_Left;
            --  Interpolate the time left, and how far merged lines can make it off, between Position's lines.

            function Left_At (Position : Line_Position) return Time_Left is
               Before : constant Print_Time_Estimates.Remaining_Estimate := Left_After (Position.Before);
               After  : constant Print_Time_Estimates.Remaining_Estimate := Left_After (Position.After);
            begin
               return
                 (Known_Time  =>
                    Time'Max
                      (0.0 * s, Before.Known_Time - (Before.Known_Time - After.Known_Time) * Position.Fraction),
                  Error_Bound =>
                    Before.Error_Bound * (1.0 - Position.Fraction) + After.Error_Bound * Position.Fraction);
            end Left_At;

            Here         : constant Time_Left := Left_At (Live.Current);
            Ahead        : constant Time_Left := Left_At (Live.Next);
            At_Block_End : constant Boolean :=
              Live.Block_End > Live.Current.After
              or else (Live.Block_End > 0
                       and then Live.Block_End = Live.Current.After
                       and then Live.Current.Fraction >= 1.0);
            --  The machine has reached the block end of a line after the corner it has reached, or of that corner's
            --  line once all of its corners have run, so the next corner only starts once that block end is done.
            Past_End     : Time_Left := Here;
            --  The time left once that block end is done, which can be no more than Here and no less than Ahead.
            At_Position  : Time_Left := Here;
            At_Next      : Time_Left := Ahead;
            Stage        : Display_Stage := Moving;
            Waits_After  : File_Line_Count := Live.Current.Before;
            --  The last line whose unknown waits have all run.
            Shown        : Time;
         begin
            if At_Block_End then
               declare
                  After_End : constant Print_Time_Estimates.Remaining_Estimate := Left_After (Live.Block_End);
               begin
                  if After_End.Known_Time <= Ahead.Known_Time then
                     Past_End := Ahead;
                  elsif After_End.Known_Time < Here.Known_Time then
                     Past_End := (Known_Time => After_End.Known_Time, Error_Bound => After_End.Error_Bound);
                  end if;
               end;

               if Live.In_Block_End then
                  --  Count down through the known time of a block end, such as a dwell, but not into the motion after
                  --  it while it waits, such as for a heater.
                  At_Next := Past_End;
                  Stage := In_Block_End;
               else
                  At_Position := Past_End;
                  Stage := After_Block_End;
                  Waits_After := File_Line_Count'Max (Waits_After, Live.Block_End);
               end if;
            end if;

            if Phase = Estimated then
               if Live.Reached /= Shown_Reached or else Stage /= Shown_Stage then
                  Display_Key := @ + 1;
                  Shown_Reached := Live.Reached;
                  Shown_Stage := Stage;
               end if;
               Print_Time_Estimates.Update
                 (Display,
                  Clock       => Clock,
                  Position    => Display_Key,
                  At_Position => At_Position.Known_Time,
                  At_Next     => At_Next.Known_Time,
                  Shown       => Shown,
                  Revised     => Changes /= Shown_Changes,
                  Paused      => Live.Paused);
               Shown_Changes := Changes;
            else
               Shown := At_Position.Known_Time;
            end if;
            Result.Unsmoothed_Remaining := At_Position.Known_Time;
            Result.Progress := (if Live.Finished then Finished else Running);
            Result.Executed_Line :=
              (if Live.Current.Fraction >= 1.0 then Live.Current.After else Live.Current.Before);
            Result.Current_Line := Current_Line (Live);
            Result.Remaining_Time := Shown;
            Result.Error_Bound := At_Position.Error_Bound;
            Result.Remaining_Unknown_Waits := Long_Long_Integer (Left_After (Waits_After).Unknown_Waits);
            if Result.Remaining_Unknown_Waits > 0 then
               Result.Remaining_Waits := Waits_Ahead_Text (File_Line_Count'Max (Waits_After, Discarded));
            end if;
         end;
      end Get_Status;

      function Waits_Ahead_Text (Completed_Line : File_Line_Count) return Virtual_String is
         use Print_Time_Estimates;

         Counts : array (Reason_Index) of Event_Count := [others => 0];
         Result : Virtual_String;

         procedure Count (Span : Wait_Span);

         procedure Count (Span : Wait_Span) is
         begin
            --  Waits of several reasons were merged into one span, so they are only known to be other than the rest.
            Counts (if Span.Single_Reason then Span.Reason else Reason_Index'Last) := @ + Span.Waits;
         end Count;
      begin
         Iterate_Unknown_Waits (Estimate.all, Completed_Line, Count'Access);
         for Index in Reason_Index loop
            if Counts (Index) > 0 then
               Result :=
                 Result
                 & Virtual_String'(if Result.Is_Empty then "" else ", ")
                 & (if Index <= Reason_Count (Estimate.all) then Reason_Text (Estimate.all, Index)
                    else Other_Reasons_Text)
                 & " ×"
                 & (+Ada.Strings.Fixed.Trim (Counts (Index)'Image, Ada.Strings.Both));
            end if;
         end loop;
         return Result;
      end Waits_Ahead_Text;

      function Waits_Text return Virtual_String is
         Result : Virtual_String;
      begin
         for Index in 1 .. Print_Time_Estimates.Reason_Count (Estimate.all) loop
            declare
               Stops : constant Print_Time_Estimates.Stop_Summary :=
                 Print_Time_Estimates.Summary (Estimate.all, Index);
            begin
               if Stops.Unknown_Stops > 0 then
                  Result :=
                    Result
                    & Virtual_String'(if Result.Is_Empty then "" else ", ")
                    & Print_Time_Estimates.Reason_Text (Estimate.all, Index)
                    & " ×"
                    & (+Ada.Strings.Fixed.Trim (Stops.Unknown_Stops'Image, Ada.Strings.Both));
               end if;
            end;
         end loop;
         return Result;
      end Waits_Text;
   end Store;

   function Line_Of_Corner (Corner : Planner_Corner_ID) return File_Line_Count;
   --  Return the line that queued Corner.

   function Line_Of_Corner (Corner : Planner_Corner_ID) return File_Line_Count is
      Line : File_Line_Count;
   begin
      Corner_Lines.Line_Of (Corner, Line);
      return Line;
   end Line_Of_Corner;

   Block_Boundary_Reason : constant Virtual_String := "Stopping between planner blocks";
   --  The reason of a full block whose successor could not be blended with it.

   procedure Record_Block_End
     (Data : Extra_Block_Resetting_Data_Holders.Holder; Last_Line : File_Line_Count; Done : out Boolean);
   --  Record the stop at the end of a block, or set Done if the block ends the pass.

   procedure Record_Block_End
     (Data : Extra_Block_Resetting_Data_Holders.Holder; Last_Line : File_Line_Count; Done : out Boolean) is
   begin
      Done := False;
      if Data.Is_Empty then
         Store.Add_Stop (Last_Line, Block_Boundary_Reason, Unknown_Duration => False, Known_Duration => 0.0 * s);
         return;
      end if;

      declare
         Element     : Extra_Block_Resetting_Data'Class renames Data.Element;
         Line        : File_Line_Count := Last_Line;
         Description : constant Block_End_Description := Element.Describe_Block_End;
      begin
         if Element in End_Of_Estimate then
            --  No line was dispatched, so the planner wrapper's source was internal and did not wrap it.
            Done := True;
            return;
         elsif Element in Gcode_Block_End_Data then
            declare
               Wrapped : Gcode_Block_End_Data renames Gcode_Block_End_Data (Element);
            begin
               if not Wrapped.Nested_Data.Is_Empty and then Wrapped.Nested_Data.Element in End_Of_Estimate then
                  Done := True;
                  return;
               end if;
               if Wrapped.Source.Kind = File_Source then
                  Line := File_Line_Count'Max (Line, Wrapped.Source.Line_Number);
               end if;
            end;
         end if;

         --  The store names an unexplained stop after its line.
         Store.Add_Stop (Line, Description.Reason, Description.Unknown_Duration, Description.Known_Duration);
      end;
   end Record_Block_End;

   procedure Time_Blocks (Block : in out My_Estimating_Motion_Planner.Block_Handle; Done : out Boolean);
   --  Time a borrowed block and the successors blended into it, releasing the chain at its stop.

   procedure Time_Blocks (Block : in out My_Estimating_Motion_Planner.Block_Handle; Done : out Boolean) is
      use My_Estimating_Motion_Planner;

      Last_Line : File_Line_Count := 0;
   begin
      Done := False;
      loop
         if Stop_Requested then
            Release (Block);
            return;
         end if;

         declare
            Count  : constant Corners_Index := Corner_Count (Block);
            Motion : constant Boolean := Block_Kind (Block) = Motion_Block_Kind;
            Homing : constant Boolean := Motion and then Is_Homing_Move (Block);
         begin
            Last_Line := File_Line_Count'Max (Last_Line, Line_Of_Corner (Corner_ID (Block, 1)));
            if Motion then
               for Corner in Finishing_Corners_Index'First .. Count loop
                  Prepare_Segment (Block, Corner);
                  Last_Line := File_Line_Count'Max (Last_Line, Line_Of_Corner (Corner_ID (Block, Corner)));
                  if not Homing then
                     Store.Add_Time (Last_Line, Segment_Time (Block, Corner));
                  end if;
               end loop;
            end if;

            if Homing then
               --  The move ends when a switch triggers, so only its stop is known.
               Store.Add_Stop (Last_Line, "Homing", Unknown_Duration => True, Known_Duration => 0.0 * s);
            elsif not Motion then
               Store.Add_Stop
                 (Last_Line, "Too much data for one corner", Unknown_Duration => False, Known_Duration => 0.0 * s);
            end if;

            Executed := Corner_ID (Block, Count);
            if Has_Next_Block (Block) then
               Advance_Block (Block);
            else
               Record_Block_End (Flush_Resetting_Data (Block), Last_Line, Done);
               Release (Block);
               return;
            end if;
         end;
      end loop;
   end Time_Blocks;

   procedure Time_Pass;
   --  Time every block of a pass until it ends, fails or is cancelled.

   procedure Time_Pass is
      Block     : My_Estimating_Motion_Planner.Block_Handle;
      Timed_Out : Boolean;
      Done      : Boolean := False;
   begin
      while not Done and then not Stop_Requested loop
         My_Estimating_Motion_Planner.Dequeue (Block, Timed_Out);
         if not Timed_Out then
            Time_Blocks (Block, Done);
         end if;
      end loop;
      My_Estimating_Motion_Planner.Release (Block);
   exception
      when E : My_Estimating_Motion_Planner.Planning_Failed_Error =>
         --  Only Dequeue raises this, once every block planned before the failure has been timed, so the machine would
         --  stop before the next corner. Producer may have read far past that corner's line.
         Store.Report_Problem
           (Line_Of_Corner (Executed + 1),
            "Planning failed, which would stop the machine: "
            & Exception_Occurrence_Holders.UTF_8_Text (Ada.Exceptions.Exception_Message (E)));
         Pass_Failed := True;
         Requests.Release_Producer;
         My_Estimating_Motion_Planner.Release (Block);
   end Time_Pass;

   task Consumer;
   --  Times the blocks of each pass.

   task body Consumer is
   begin
      Idle_Scheduling.Use_Idle_Scheduling;
      loop
         Pass_Sync.Wait_For_Pass;
         begin
            Time_Pass;
         exception
            when E : others =>
               Store.Report_Problem
                 (Reading_Line,
                  "Internal error while timing the estimate: "
                  & Exception_Occurrence_Holders.Exception_Information_Text (E));
               Pass_Failed := True;
               Requests.Release_Producer;
         end;
         Pass_Sync.Finish_Pass;
      end loop;
   end Consumer;

   procedure Dispatch_Line
     (Instances : Module_Instance_Maps.Map; Text : Virtual_String; Planner : Planner_Wrapper; Problem : out Boolean);
   --  Dispatch one line to the estimation instances as the G-code processor would, and report any reason it would
   --  end the file.

   procedure Dispatch_Line
     (Instances : Module_Instance_Maps.Map; Text : Virtual_String; Planner : Planner_Wrapper; Problem : out Boolean)
   is
      use type Ada.Real_Time.Time;

      Line         : constant File_Line_Count := Planner.Source.Line_Number;
      Wait_Started : Ada.Real_Time.Time := Ada.Real_Time.Clock;
      Progress     : Planner_Corner_ID := Executed;
      Rejected     : Boolean := False;
      Outstanding  : Planner_Corner_ID := 0;
      --  Once Rejected, the last corner queued before the line was first rejected. Executing the corners up to it is
      --  the only progress that can clear the rejection: each retry's flush queues an empty block with a fresh corner,
      --  and timing it advances Executed without changing anything that the estimation instances wait for.
   begin
      Problem := False;
      loop
         begin
            declare
               Args : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Text);
            begin
               if Line_Is_Tool_Selection (Args) then
                  Select_Tool (Args);
                  Gcode_Arguments.Validate_All_Consumed (Args);
               elsif not Line_Is_Empty (Args) then
                  declare
                     Identifier  : constant Gcode_Command_Identifier := Extract_Command_Identifier (Args);
                     Module_Name : constant Virtual_String :=
                       Find_Module_Name (Active_Module_Gcode_Dispatch_Map, Identifier, Args);
                  begin
                     if Module_Name.Is_Empty then
                        raise Gcode_Bad_Inputs_Error with "No active module can handle the requested G-code command.";
                     end if;
                     --  Element, not a reference: see Dispatch_Gcode_Command.
                     Module_Maps.Element (Active_Modules, Module_Name).Gcode_Dispatch
                       (Self_Ref           => Instances (Module_Name),
                        Args               => Args,
                        Planner            => Planner,
                        Command_Identifier => Identifier);
                  end;
                  Gcode_Arguments.Validate_All_Consumed (Args);
               end if;
            end;
            return;
         exception
            when Gcode_Temporarily_Rejected_Error =>
               --  The G-code processor flushes and retries. The estimation instances catch up as Consumer times the
               --  flushed blocks, so a rejection that outlasts the work queued before it would never clear on the
               --  machine either.
               if not Rejected then
                  Rejected := True;
                  Outstanding := My_Estimating_Motion_Planner.Get_Last_Assigned_Corner_ID;
               end if;
               Planner.Flush;
               declare
                  Reached : constant Planner_Corner_ID := Planner_Corner_ID'Min (Executed, Outstanding);
               begin
                  if Reached /= Progress then
                     Progress := Reached;
                     Wait_Started := Ada.Real_Time.Clock;
                  elsif Ada.Real_Time.Clock - Wait_Started > Ada.Real_Time.To_Time_Span (Rejection_Wait_Limit) then
                     Store.Report_Problem (Line, "A module keeps rejecting this line, so the file would wait here.");
                     Problem := True;
                     return;
                  end if;
               end;
               exit when Stop_Requested or else Pass_Failed;
               delay 0.01;

            when E : Gcode_Bad_Inputs_Error | Gcode_Arguments.Parse_Error =>
               Store.Report_Problem
                 (Line,
                  "This line would be rejected, which ends the file: "
                  & Exception_Occurrence_Holders.UTF_8_Text (Ada.Exceptions.Exception_Message (E)));
               Problem := True;
               return;

            when E : others =>
               --  Discarded planner input after cancellation can make a module raise, which says nothing about the
               --  file.
               if not (Stop_Requested or else Pass_Failed) then
                  Store.Report_Problem
                    (Line,
                     "This line would stop the machine with an error: "
                     & Exception_Occurrence_Holders.UTF_8_Text
                         (Ada.Exceptions.Exception_Name (E) & ": " & Ada.Exceptions.Exception_Message (E)));
               end if;
               Problem := True;
               return;
         end;
      end loop;
   end Dispatch_Line;

   procedure Ignore_Config_Error (Path : Config.Config_Data_Paths.Vector; Message : Virtual_String) is null;
   --  The live modules were initialized from the same configuration, so an error here only repeats theirs.

   procedure Run_Pass (Item : in out Request; Refinement : Boolean);
   --  Run Item's file through the estimating planner once, from the state captured when it started. A refinement keeps
   --  only the totals of the lines that have run.

   procedure Run_Pass (Item : in out Request; Refinement : Boolean) is
      Reader         : Gcode_Queues.Line_Reader renames Item.Reader;
      Planner        : Planner_Wrapper :=
        (Startup_Mode => False,
         Target       => Estimate_Planner_Target,
         Source       => (Kind => Internal_Source),
         Live_Scales  => True);
      Instances      : Module_Instance_Maps.Map;
      Planner_Set_Up : Boolean := False;
      Pass_Started   : Boolean := False;
      Last_Recorded  : Planner_Corner_ID;
      Text           : Virtual_String;
      Problem        : Boolean := False;
      Finished       : Boolean := False;
      --  Whether Store.Finish has ended the pass.

      procedure Record_Corners (Line : File_Line_Count);
      --  Record the line of the corners queued since the last call.

      procedure Record_Corners (Line : File_Line_Count) is
         Last : constant Planner_Corner_ID := My_Estimating_Motion_Planner.Get_Last_Assigned_Corner_ID;
      begin
         if Last > Last_Recorded then
            Corner_Lines.Record_Line (Last, Line);
            Last_Recorded := Last;
         end if;
      end Record_Corners;

      procedure Reset_Planner;
      --  Reset the planner, if it is set up.

      procedure Reset_Planner is
      begin
         if Planner_Set_Up then
            Requests.Set_Planner_Active (False);
            My_Estimating_Motion_Planner.Reset;
            Planner_Set_Up := False;
         end if;
      end Reset_Planner;

      procedure Tear_Down;
      --  Stop Consumer and the planner and release the estimation instances.

      procedure Tear_Down is
      begin
         if Pass_Started then
            if Stop_Requested or else Pass_Failed then
               --  Consumer may wait for a block or a blend decision that will not come, and Reset releases it.
               Reset_Planner;
            end if;
            Pass_Sync.Wait_For_Consumer;
            Pass_Started := False;
         end if;
         Reset_Planner;
         Registry.Clear;
         Instances.Reverse_Clear;
      end Tear_Down;
   begin
      if Refinement then
         Store.Begin_Refinement;
      end if;
      Executed := 0;
      Reading_Line := 0;
      Pass_Failed := False;
      Run_Ended := False;
      Corner_Lines.Clear;
      Estimate_Transform := Item.Transform;

      Estimate_Planner_State.Reset;
      Estimate_Planner_State.Set_Last_Position (Item.Start);
      Estimate_Planner_State.Set_Last_Kinematic_Parameters (Item.Params);
      Estimate_Planner_State.Set_Homed_Axes (Item.Homed);
      --  Plan with the primary planner's room for the live flow scale, as the primary planner does.
      My_Estimating_Motion_Planner.Runner.Setup (Item.Params, With_Flow_Headroom (Item.Motor_Map), Item.Start);
      Planner_Set_Up := True;
      Requests.Set_Planner_Active (True);
      if Motion_Planner.Motion_Limits_Are_Valid (Item.Move_Limits) then
         My_Estimating_Motion_Planner.Enqueue_Change_Move_Limits (Item.Move_Limits);
      end if;
      Executed := My_Estimating_Motion_Planner.Get_Last_Assigned_Corner_ID;
      Last_Recorded := Executed;

      Instances :=
        Recursive_Module_Initialization
          (Ignore_Config_Error'Access, Item.Module_Config.Get.Element.all, Use_Scratch_Status => True);
      for Cursor in Instances.Iterate loop
         declare
            Name     : constant Virtual_String := Module_Instance_Maps.Key (Cursor);
            Instance : My_Modules.Module_Instance_Parent'Class renames
              Module_Instance_Maps.Element (Cursor).Get.Element.all;
         begin
            if Instance in Estimation_State_Handler'Class and then Item.States.Contains (Name) then
               Estimation_State_Handler'Class (Instance).Restore_Estimation_State (Item.States (Name), Planner);
            end if;
         end;
      end loop;
      Registry.Load (Instances);

      Pass_Sync.Begin_Pass;
      Pass_Started := True;

      Gcode_Queues.Rewind (Reader);
      Read_Lines : while not (Stop_Requested or else Pass_Failed or else Problem or else Run_Ended) loop
         declare
            Failed_Line : File_Line_Count := Gcode_Queues.Line_Number (Reader) + 1;
            --  The line that could not be read, if one could not, as the G-code queue numbers it.
            At_End      : Boolean := True;
         begin
            begin
               exit Read_Lines when Gcode_Queues.End_Of_File (Reader);
               My_Estimating_Motion_Planner.Wait_For_Input_Space;
               Gcode_Queues.Read_Line (Reader, Text);
               Failed_Line := Gcode_Queues.Line_Number (Reader);
               --  The G-code queue looks ahead before it hands a line over, and drops it if the file can not be read
               --  past it.
               At_End := Gcode_Queues.End_Of_File (Reader);
            exception
               when E : Gcode_Queues.Line_Read_Error =>
                  --  The G-code processor ends the file at the same line.
                  Store.Report_Problem
                    (Failed_Line,
                     "This line could not be read, which ends the file: "
                     & Exception_Occurrence_Holders.UTF_8_Text (Ada.Exceptions.Exception_Message (E)));
                  Problem := True;
                  exit Read_Lines;
            end;
            Reading_Line := Gcode_Queues.Line_Number (Reader);
            Corner_Lines.Start_Line (Reading_Line);
            Planner.Source :=
              (Kind => File_Source, File_Name => Item.File_Name, Line_Number => Reading_Line, Run => 0);
            Dispatch_Line (Instances, Text, Planner, Problem);
            Record_Corners (Reading_Line);
            Store.Set_Bytes_Read (Gcode_Queues.Bytes_Read (Reader));
            exit Read_Lines when At_End;
         end;
      end loop Read_Lines;

      if not (Stop_Requested or else Pass_Failed) then
         --  End the last block as the G-code processor does at the end of a file, or after a line that ends it.
         Planner.Flush (End_Of_Estimate'(null record));
         Record_Corners (Reading_Line);
      end if;

      Tear_Down;
      Store.Finish
        (Item.Generation,
         (if Stop_Requested then Cancelled elsif Pass_Failed or else Problem then Stopped_Early else Completed));
      Finished := True;
      if not Refinement then
         My_Logger.Log (Summary);
      end if;
   exception
      when E : others =>
         --  The store keeps only the first problem of the first pass, so the log is the only record of an internal
         --  error in a later pass.
         My_Logger.Log
           ("Internal error while estimating "
            & Item.File_Name
            & ": "
            & Exception_Occurrence_Holders.Exception_Information_Text (E));
         if not Finished then
            --  The pass ends early with the problem, as one whose Consumer fails does, so the estimate shows it.
            Store.Report_Problem
              (Reading_Line,
               "Internal error while estimating: " & Exception_Occurrence_Holders.Exception_Information_Text (E));
            Pass_Failed := True;
            Requests.Release_Producer;
            begin
               Tear_Down;
            exception
               when Cleanup_Error : others =>
                  My_Logger.Log
                    ("Error while stopping a print-time estimate: "
                     & Exception_Occurrence_Holders.Exception_Information_Text (Cleanup_Error));
            end;
            Store.Finish (Item.Generation, (if Stop_Requested then Cancelled else Stopped_Early));
         end if;
   end Run_Pass;

   procedure Wait_For_Refinement (Item : Request; Refine : out Boolean);
   --  Wait until another pass of Item's file is wanted, and set Refine, or until none will be while the file runs.

   procedure Wait_For_Refinement (Item : Request; Refine : out Boolean) is
      use type Ada.Real_Time.Time;

      Last_Pass : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;
      Live      : Live_Report;
   begin
      Refine := False;
      loop
         exit when Stop_Requested;
         Tracker.Locate (Live);
         --  Lines run long after the G-code processor dispatches them, so refining stops only once they have.
         exit when Live.Generation /= Item.Generation or else Live.State = Not_Tracking or else Live.Finished;
         Store.Discard_Before (Item.Generation, Live.Current.Before);
         if Ada.Real_Time.Clock - Last_Pass
           >= Ada.Real_Time.To_Time_Span (Print_Time_Estimate_Settings.Refine_Interval)
           and then Store.Refinement_Wanted
         then
            Refine := True;
            exit;
         end if;

         select
            Requests.Wait_For_Stop;
            exit;
         or
            delay Status_Poll_Interval;
         end select;
      end loop;
   end Wait_For_Refinement;

   procedure Run_Estimate (Item : in out Request);
   --  Estimate one file, and refine the estimate while it runs.

   procedure Run_Estimate (Item : in out Request) is
      Refine : Boolean;
   begin
      Store.Begin_Estimate (Item.File_Name, Gcode_Queues.File_Size (Item.Reader), Item.Generation);
      Run_Pass (Item, Refinement => False);
      loop
         Wait_For_Refinement (Item, Refine);
         exit when not Refine;
         Run_Pass (Item, Refinement => True);
      end loop;
   end Run_Estimate;

   task Producer
     with Storage_Size => 16 * 1024 * 1024;
   --  Runs each requested estimate.

   task body Producer is
   begin
      Idle_Scheduling.Use_Idle_Scheduling;
      loop
         begin
            declare
               Item : Request_Pointers.Ref;
               --  Released, closing its file, when the estimate ends.
            begin
               Requests.Next (Item);
               Run_Estimate (Item.Get.Element.all);
            end;
         exception
            when E : others =>
               My_Logger.Log
                 ("Print-time estimate failed: " & Exception_Occurrence_Holders.Exception_Information_Text (E));
         end;
      end loop;
   end Producer;

   procedure Submit
     (File_Name      : Virtual_String;
      File_Reader    : in out Gcode_Queues.Line_Reader;
      Generation     : Tracking_Generation;
      Live_Instances : Module_Instance_Maps.Map;
      Handed_Over    : Boolean);
   --  Replace the estimate in progress with one of File_Name, read by File_Reader, from the live modules' state, or
   --  drop the estimate if File_Reader is closed. A started estimate takes File_Reader, see Gcode_Queues.Move.
   --  Handed_Over says that File_Reader was taken after Requests.Begin_Handoff, and drops the estimate if an upload
   --  has replaced File_Name since then, see Requests.Publish.

   procedure Submit
     (File_Name      : Virtual_String;
      File_Reader    : in out Gcode_Queues.Line_Reader;
      Generation     : Tracking_Generation;
      Live_Instances : Module_Instance_Maps.Map;
      Handed_Over    : Boolean)
   is
      function New_Request return Request
      is (Generation    => Generation,
          File_Name     => File_Name,
          Reader        => <>,
          Start         => Primary_Planner_State.Get_Last_Position,
          Params        => Primary_Planner_State.Get_Last_Kinematic_Parameters,
          Move_Limits   => My_Motion_Planner.Get_Move_Limits,
          Homed         => Primary_Planner_State.Get_Homed_Axes,
          Motor_Map     => Transforms.Transform_Linear_Map (Current_Kinematic_Transform),
          Transform     => Current_Kinematic_Transform,
          States        => Module_State_Maps.Empty_Map,
          Module_Config => Config_Holder.Get);

      Item      : Request_Pointers.Ref;
      --  The new request until Requests takes it, and then the one it replaced, which is released on return.
      Published : Boolean;
   begin
      if not Gcode_Queues.Is_Open (File_Reader) or else Config_Holder.Get.Is_Null then
         Requests.Replace (Item);
         Store.Forget (Generation);
         return;
      end if;

      Item.Set (New_Request'Access);
      Gcode_Queues.Move (Source => File_Reader, Target => Item.Get.Element.Reader);

      for Cursor in Live_Instances.Iterate loop
         declare
            Instance : My_Modules.Module_Instance_Parent'Class renames
              Module_Instance_Maps.Element (Cursor).Get.Element.all;
         begin
            if Instance in Estimation_State_Handler'Class then
               Item.Get.Element.States.Insert
                 (Module_Instance_Maps.Key (Cursor),
                  Estimation_State_Handler'Class (Instance).Capture_Estimation_State);
            end if;
         end;
      end loop;

      Requests.Publish (Item, Handed_Over, Published);
      if not Published then
         My_Logger.Log ("Did not estimate " & File_Name & ", as an upload replaced it.");
         Item := Request_Pointers.Null_Ref;
         Requests.Replace (Item);
         Store.Forget (Generation);
      end if;
   exception
      when E : others =>
         Item := Request_Pointers.Null_Ref;
         Requests.Replace (Item);
         Store.Forget (Generation);
         My_Logger.Log
           ("Could not start a print-time estimate: " & Exception_Occurrence_Holders.Exception_Information_Text (E));
   end Submit;

   procedure Start_For_File
     (File_Name : Virtual_String; Live_Instances : Module_Instance_Maps.Map; Run : out File_Run_ID)
   is
      Reader : Gcode_Queues.Line_Reader;
   begin
      --  The file's progress is tracked even if it can not be estimated, as it is what status reports show.
      Tracker.Start (My_Motion_Planner.Get_Last_Assigned_Corner_ID, File_Name, Run);
      My_Gcode_Queue.Take_Estimate_Reader (Reader);
      --  Submit either takes Reader, leaving it closed, or drops the estimate, so Reader is not read again.
      pragma Warnings (Off, "*modified by call, but value might not be referenced");
      Submit (File_Name, Reader, Run, Live_Instances, Handed_Over => False);
      pragma Warnings (On, "*modified by call, but value might not be referenced");
   end Start_For_File;

   procedure Start_For_Idle_File (File_Name : Virtual_String; Live_Instances : Module_Instance_Maps.Map) is
      Reader     : Gcode_Queues.Line_Reader;
      Generation : Tracking_Generation;
      Detached   : Boolean;
   begin
      --  Before the reader leaves the queue, so that Forget_File finds the estimate in the queue or in Requests.
      Requests.Begin_Handoff (File_Name);
      My_Gcode_Queue.Take_Pending_Estimate (Reader);
      Tracker.Detach (Generation, Detached);
      if not Detached then
         --  The request came as a file's last line left the queue, before the file was tracked, so the queue did not
         --  see the file and the controller did not see it run. Keep the file's estimate and progress, and close
         --  Reader, which drops the request.
         My_Logger.Log ("Did not estimate " & File_Name & ", as a file is running.");
         return;
      end if;
      --  Submit either takes Reader, leaving it closed, or drops the estimate, so Reader is not read again.
      pragma Warnings (Off, "*modified by call, but value might not be referenced");
      Submit (File_Name, Reader, Generation, Live_Instances, Handed_Over => True);
      pragma Warnings (On, "*modified by call, but value might not be referenced");
   end Start_For_Idle_File;

   procedure Refresh_Module_Config is
      function Snapshot return Config.Config_File
      is (Active_Config_File.Stored_Snapshot);

      Snapshot_Ref : Config_Pointers.Ref;
   begin
      Snapshot_Ref.Set (Snapshot'Access);
      Config_Holder.Set (Snapshot_Ref);
   end Refresh_Module_Config;

   procedure Track_Line (Line : File_Line_Count; File_Ended : Boolean) is
   begin
      Tracker.Record_Line (Line, My_Motion_Planner.Get_Last_Assigned_Corner_ID, File_Ended);
   end Track_Line;

   procedure Note_Block_End (Run : File_Run_ID; Line : File_Line_Count; After_Command : Command_Index) is
   begin
      Tracker.Note_Block_End (Run, Line, After_Command);
   end Note_Block_End;

   procedure Note_Estimate_Flush (Data : Extra_Block_Resetting_Data'Class) is
   begin
      if Data.Describe_Block_End.Ends_Run then
         Run_Ended := True;
      end if;
   end Note_Estimate_Flush;

   function Kinematic_Transform return Transforms.Kinematic_Transform
   is (Estimate_Transform);

   procedure Stop is
      Dropped : Request_Pointers.Ref;
   begin
      Requests.Replace (Dropped);
      Tracker.Stop;
   end Stop;

   function Stopping return Boolean
   is (Stop_Requested or else Pass_Failed);

   function Executed_Corner_ID return Planner_Corner_ID
   is (Executed);

   procedure Motion_Preparers (Handlers : out Module_Instance_Vectors.Vector) is
   begin
      Registry.Get_Motion_Preparers (Handlers);
   end Motion_Preparers;

   procedure Extrusion_Validators (Handlers : out Module_Instance_Vectors.Vector) is
   begin
      Registry.Get_Extrusion_Validators (Handlers);
   end Extrusion_Validators;

   function Status return Print_Time_Estimate is
      Live   : Live_Report;
      Result : Print_Time_Estimate;
   begin
      Tracker.Locate (Live);
      Store.Get_Status (Live, Seconds_Since_Epoch, Result);
      return Result;
   end Status;

   function Summary return Virtual_String
   is (Print_Time_Estimates.Summary (Status));

   procedure Forget_File (File_Name : Virtual_String) is
      Live    : Live_Report;
      Keep    : Tracking_Generation := 0;
      Dropped : Request_Pointers.Ref;
      --  Released, closing its file, on return.
   begin
      --  The queue before Requests: Start_For_Idle_File begins its handoff in Requests before it takes the reader
      --  from the queue, so a reader that this misses in the queue is either closed or noted by Requests.Drop_File.
      My_Gcode_Queue.Drop_Estimate (File_Name);
      Tracker.Locate (Live);
      if Live.State /= Not_Tracking and then not Live.Finished then
         --  It runs from the file that was there, which its estimate describes.
         Keep := Live.Generation;
      end if;
      Requests.Drop_File (File_Name, Keep, Dropped);
      Store.Forget_File (File_Name, Keep);
   end Forget_File;

   procedure Running_File (File_Name : out Virtual_String; Line : out File_Line_Count; Running : out Boolean) is
      Live : Live_Report;
   begin
      Tracker.Locate (Live);
      Running := Live.State /= Not_Tracking and then not Live.Finished;
      File_Name := (if Running then Live.File_Name else Virtual_String'(""));
      Line := (if Running then Current_Line (Live) else 0);
   end Running_File;

end Estimates;
