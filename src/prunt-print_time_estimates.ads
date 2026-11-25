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

package Prunt.Print_Time_Estimates is

   --  The estimated duration of a G-code file, kept as the cumulative time at the end of its lines in a fixed pool of
   --  points, so that a file of any length uses the same memory.
   --
   --  A pass records one run of the file through an estimating planner: the time of each line's motion and known
   --  waits, and the stops whose duration can not be known in advance (unknown waits). Every line that adds time or an
   --  unknown wait ends at a new point, and one that adds time after lines that added nothing also starts at one, at
   --  the end of the line before it, so that its time is not spread over those lines, such as comments and settings
   --  before a long dwell. When the pool is full, the point whose removal changes the curve least is
   --  merged into the next one: removing it costs the time error that interpolating between its neighbours makes at
   --  its line and, if it holds unknown waits, how far in time they move. Long runs of similar lines therefore cost
   --  almost nothing to merge, while points where the time per line changes, such as stops and slow layers, stay. A
   --  run of unknown waits without time between them merges for free, so a billion consecutive heater waits take one
   --  point. Errors close to the start of the pass weigh more than later ones (see Near_Term_Horizon), since a later
   --  pass, started as the file runs, refines the rest.
   --
   --  A completed pass stays published while the next one is built in the same pool. Remaining estimates use the new
   --  pass up to the line it has reached and the published one after that, and points that can no longer affect an
   --  estimate are released as the file runs and as the new pass progresses.
   --
   --  This is a plain data structure; callers that share it between tasks must lock it.

   type Estimate_Phase is (No_Estimate, Estimating, Estimated, Estimate_Cancelled);

   type Print_Progress is (Not_Running, Running, Finished);
   --  Whether an estimated file is running on the machine. Running lasts until the hardware has executed the motion
   --  of its last line, or until it is cancelled, which makes it Not_Running.

   type Print_Time_Estimate is record
      Phase         : Estimate_Phase := No_Estimate;
      File_Name     : Virtual_String;
      Fraction_Read : Dimensionless := 0.0;
      --  How much of the file the first pass has read, from 0 to 1.
      Known_Time    : Time := 0.0 * s;
      --  Estimated time of the file's motion and of the waits whose length is known: the whole file once Estimated,
      --  and the lines estimated so far while Estimating.
      Error_Bound   : Time := 0.0 * s;
      --  While the file runs, how far the estimate that Remaining_Time counts down from can be from what the planner
      --  computed, because lines were merged to bound memory. Known_Time is exact.
      Unknown_Waits : Long_Long_Integer := 0;
      --  Stops whose length can not be known in advance, such as waiting for a heater or homing.
      Waits         : Virtual_String;
      --  The reasons for the unknown waits and how many each has, such as "Waiting for heater HOTEND ×2, Homing ×1".
      Problem_Line  : File_Line_Count := 0;
      --  The line at which the file would be rejected or stop the machine, or 0 if it would run to its end.
      Problem       : Virtual_String;
      --  Why the file would stop at Problem_Line.

      Progress                : Print_Progress := Not_Running;
      Current_Line            : File_Line_Count := 0;
      --  While the file runs, the line whose motion or block end, such as a heater wait, the machine has most recently
      --  reached.
      Executed_Line           : File_Line_Count := 0;
      --  While the file runs, the last line that has run as far as the motion the hardware has executed shows.
      Remaining_Time          : Time := 0.0 * s;
      --  While the file runs, the estimated time left of its motion and known waits. It counts down between the
      --  positions that the machine reports and holds while the machine waits, and changes in the estimate are eased
      --  in over a few seconds, so a finish time computed from it does not jump. It covers the lines estimated so far
      --  while Estimating.
      Unsmoothed_Remaining    : Time := 0.0 * s;
      --  While the file runs, the estimated time left from the last position that the machine reported, without
      --  counting down from it or easing in changes.
      Remaining_Unknown_Waits : Long_Long_Integer := 0;
      --  While the file runs, the stops of unknown length still ahead.
      Remaining_Waits         : Virtual_String;
      --  While the file runs, the reasons for the stops of unknown length still ahead and how many each has, as in
      --  Waits. Waits of different reasons that were merged to bound memory are counted under Other_Reasons_Text.
      Passes                  : Natural := 0;
      --  How many times the whole file has been estimated. Passes after the first refine the lines that have not run.
   end record;
   --  A controller's estimate of the file that started last and, while it runs, its progress.

   function Summary (Estimate : Print_Time_Estimate) return Virtual_String;
   --  Describe Estimate and its file's progress for the user.

   type Estimator_Settings is record
      Memory          : Long_Long_Integer := 50_000_000;
      --  Storage for the line-to-time curve of an estimate. About 780,000 points fit in the default, which keeps every
      --  line of most files. It is allocated once, but its pages are only touched as points are used.
      Refine_Error    : Time := 1.0 * s;
      --  While a file runs, its estimate is repeated from the start of the file once merged lines could make the time
      --  left anywhere in the next Near_Term_Horizon of it off by more than this.
      Refine_Interval : Duration := 60.0;
      --  The least real time between the end of one pass over a running file and the start of the next.
   end record;
   --  How a controller estimates print times. Only tests should need anything but the defaults.

   Near_Term_Horizon : constant Time := 600.0 * s;
   --  A point this much estimated time after the start of its pass weighs half as much when choosing what to merge,
   --  and one twice as far a third as much.

   Max_Line_Reasons : constant := 8;
   --  How many lines a Timeline names stops of unknown duration after when nothing explains them (see Add_Stop).

   Max_Reasons : constant := 64 + Max_Line_Reasons + 1;
   type Reason_Index is range 1 .. Max_Reasons;
   --  Reasons are numbered in the order they are first seen. Every reason after the first Max_Reasons - 1 is counted
   --  under the last index, whose text is Other_Reasons_Text. Unexplained stops take at most Max_Line_Reasons + 2 of
   --  them (see Add_Stop), so 62 are left for the reasons that modules give, as there were when all unexplained stops
   --  shared one.

   Other_Reasons_Text : constant Virtual_String := "Other reasons";

   Other_Lines_Text : constant Virtual_String := "Stops at other lines";
   --  The reason of unexplained stops of unknown duration after the first Max_Line_Reasons lines.

   Unexplained_Text : constant Virtual_String := "Other stops";
   --  The reason of unexplained stops whose duration is known.

   type Event_Count is range 0 .. 2**63 - 1;

   type Stop_Summary is record
      Stops         : Event_Count := 0;
      --  Block ends with this reason, which all stop motion.
      Unknown_Stops : Event_Count := 0;
      --  Those whose duration is unknown.
      Known_Time    : Time := 0.0 * s;
      --  The time all of them take that is known in advance, which is included in the estimated time.
   end record;

   type Knot_Count is range 0 .. 2**29;
   subtype Storage_Capacity is Knot_Count range 8 .. Knot_Count'Last - 1;

   Bytes_Per_Knot : constant := 64;
   --  An upper bound on the storage of one point.

   function Capacity_For (Bytes : Long_Long_Integer) return Storage_Capacity;
   --  Return the number of points that fit in Bytes, but at least Storage_Capacity'First.

   type Timeline (Capacity : Storage_Capacity) is limited private;
   --  Holds at most Capacity points, shared between the pass being built and the published one. Allocate it on the
   --  heap: its storage is about Capacity * Bytes_Per_Knot.

   procedure Clear (This : in out Timeline);
   --  Remove both passes and every reason, as for a new file.

   procedure Start_Pass (This : in out Timeline; Kept_From : File_Line_Count)
   with Pre => not Pass_Active (This);
   --  Start building a new pass. Lines up to Kept_From have already run, so the pass keeps only their total time and
   --  stop counts. The published pass, if any, stays in use until Finish_Pass.

   procedure Add_Time (This : in out Timeline; Line : File_Line_Count; Amount : Time)
   with Pre => Pass_Active (This) and then Line >= Current_Line (This) and then Amount >= 0.0 * s;
   --  Add Amount of estimated time to Line. Lines must not decrease within a pass. A line counts towards estimates
   --  once a later line is added to or the pass finishes.

   procedure Add_Stop
     (This             : in out Timeline;
      Line             : File_Line_Count;
      Reason           : Virtual_String;
      Unknown_Duration : Boolean;
      Known_Duration   : Time)
   with Pre => Pass_Active (This) and then Line >= Current_Line (This) and then Known_Duration >= 0.0 * s;
   --  Record that motion stops at the end of Line for Reason, for Known_Duration and, if Unknown_Duration, for a time
   --  that can not be known. Known_Duration is added to Line's time.
   --
   --  An empty Reason is a stop that nothing explains. One of unknown duration is named after its line, as "Stop at
   --  line 120", for the first Max_Line_Reasons lines with one since Clear, and counted under Other_Lines_Text after
   --  that. One of known duration is counted under Unexplained_Text. Unexplained stops therefore take at most
   --  Max_Line_Reasons + 2 reasons, however many there are.

   procedure Finish_Pass (This : in out Timeline)
   with Pre => Pass_Active (This), Post => not Pass_Active (This) and then Has_Published_Pass (This);
   --  Publish the pass being built, replacing the published one.

   procedure Abandon_Pass (This : in out Timeline)
   with Post => not Pass_Active (This);
   --  Discard the pass being built, if any, and keep the published one. The published pass has already released its
   --  points up to the line that the discarded pass had reached, so Remaining loses the time of the lines between the
   --  last that has run and that line. Only abandon a pass once its file's remaining time is no longer needed. A pass
   --  that stops early while it still is can be left active instead, as Remaining uses it up to the line it reached.

   procedure Discard_Before (This : in out Timeline; Completed_Line : File_Line_Count);
   --  Release points that no estimate after Completed_Line needs. Completed_Line must not decrease between calls
   --  until the next Clear.

   function Pass_Active (This : Timeline) return Boolean;
   --  Return whether a pass is being built.

   function Has_Published_Pass (This : Timeline) return Boolean;
   --  Return whether a completed pass is published.

   function Current_Line (This : Timeline) return File_Line_Count
   with Pre => Pass_Active (This);
   --  Return the last line passed to Add_Time or Add_Stop in the pass being built.

   function Points_In_Use (This : Timeline) return Knot_Count;
   --  Return how many of the Capacity points are in use.

   type Remaining_Estimate is record
      Known_Time    : Time := 0.0 * s;
      --  Estimated time of the motion and known waits after Completed_Line, up to Last_Line.
      Error_Bound   : Time := 0.0 * s;
      --  How far Known_Time can be from the time the estimating planner computed, because points were merged.
      Unknown_Waits : Event_Count := 0;
      --  Stops of unknown duration after Completed_Line. Waits merged into a span of lines are assumed to be spread
      --  evenly over it.
      Complete      : Boolean := False;
      --  Whether the estimate reaches the end of the file. It does not while the first pass is being built.
      Last_Line     : File_Line_Count := 0;
      --  The last line the estimate covers.
   end record;

   function Remaining (This : Timeline; Completed_Line : File_Line_Count) return Remaining_Estimate;
   --  Estimate what remains once every line up to Completed_Line has run. Completed_Line must not be before the last
   --  line passed to Discard_Before or to Start_Pass as Kept_From.

   function Total (This : Timeline) return Remaining_Estimate;
   --  Estimate the whole file, from the published pass or, before one is published, from the pass being built, as
   --  Remaining after line 0 would before any point was released. Its Error_Bound is zero: merging points never
   --  changes the time at the end of the last one.

   function Error_Ahead (This : Timeline; Completed_Line : File_Line_Count; Window : Time) return Time;
   --  Return the largest Error_Bound of the published pass's estimates after the lines from Completed_Line up to
   --  Window of estimated time later, or zero if no pass is published. A new pass with Completed_Line as Kept_From
   --  spends every point on the lines after it, so it would bound them more tightly.

   function Reason_Count (This : Timeline) return Reason_Index'Base;
   --  Return how many reasons have been seen since Clear.

   function Reason_Text (This : Timeline; Index : Reason_Index) return Virtual_String
   with Pre => Index <= Reason_Count (This);
   --  Return the text of a reason.

   function Summary (This : Timeline; Index : Reason_Index) return Stop_Summary
   with Pre => Index <= Reason_Count (This);
   --  Return the stops with a reason in the published pass or, before one is published, in the pass being built.

   type Wait_Span is record
      First_Line, Last_Line : File_Line_Count := 0;
      --  The unknown waits are somewhere in these lines.
      Waits                 : Event_Count := 0;
      Single_Reason         : Boolean := True;
      Reason                : Reason_Index := Reason_Index'First;
      --  The reason of every wait in the span, if they share one.
      With_Motion           : Boolean := False;
      --  Whether the lines of the span also take estimated time, so that the waits are interspersed with motion.
   end record;

   procedure Iterate_Unknown_Waits
     (This : Timeline; Completed_Line : File_Line_Count; Process : not null access procedure (Span : Wait_Span));
   --  Call Process for each span of lines after Completed_Line that holds unknown waits, in line order, from the pass
   --  being built up to the line it has reached and from the published pass after that.

   Easing_Time : constant Time := 5.0 * s;
   --  How quickly a Countdown takes in a change. An update Easing_Time after the last one takes in half of what is
   --  left of it, and frequent updates take it in like exponential decay with this time constant.

   type Countdown is private;
   --  Turns the remaining time at the position the machine has reached into a remaining time for the user, which
   --  counts down between positions and does not jump when the estimate does.

   procedure Reset (This : out Countdown);
   --  Forget every earlier position, so that the next Update shows its remaining time unchanged.

   procedure Update
     (This        : in out Countdown;
      Clock       : Time;
      Position    : Planner_Corner_ID;
      At_Position : Time;
      At_Next     : Time;
      Shown       : out Time;
      Revised     : Boolean := False;
      Paused      : Boolean := False)
   with Pre => At_Position >= 0.0 * s and then At_Next >= 0.0 * s, Post => Shown >= 0.0 * s;
   --  Return the remaining time to show at Clock, which is on any clock and must not decrease between calls. Position
   --  identifies how far the machine has got: when it changes, the machine has just reached it and At_Position
   --  remains, and the time left can be no less than At_Next, which remains once it reaches the next position.
   --
   --  The time shown counts down with Clock and moves towards At_Position less the time since the machine reached
   --  Position, over about Easing_Time, but never leaves the bounds that At_Position and At_Next set, so it holds
   --  while the machine waits and follows a machine that passes several positions between calls without lagging. A
   --  change in the remaining time at an unchanged Position is a revision of the estimate, which is taken in over
   --  about Easing_Time and may briefly take the time shown outside those bounds. So is the change in those bounds
   --  when Revised says that the estimate may have changed since the last call although Position has too.
   --
   --  Paused says that the machine has made no progress since the last call, as the user has paused it. That time is
   --  then not counted at all: the time shown neither counts down nor takes in revisions, and the time since the
   --  machine reached Position leaves it out, so the countdown carries on from where it stood once Paused is False.

private

   type Countdown is record
      Started     : Boolean := False;
      Position    : Planner_Corner_ID := 0;
      Reached_At  : Time := 0.0 * s;
      --  When the machine reached Position, moved later by the time it has since been paused.
      At_Position : Time := 0.0 * s;
      --  The argument of the last call.
      Last_Clock  : Time := 0.0 * s;
      Core        : Time := 0.0 * s;
      --  The time left as of Last_Clock, within the bounds of the last call.
      Offset      : Time := 0.0 * s;
      --  What is left of revisions to the estimate, as of Last_Clock, which the time shown adds to Core.
   end record;

   subtype Knot_Index is Knot_Count;
   No_Knot : constant Knot_Index := 0;

   type Reason_Tag is range 0 .. Max_Reasons + 1 with Size => 8;
   No_Reason       : constant Reason_Tag := 0;
   Several_Reasons : constant Reason_Tag := Max_Reasons + 1;

   type Curve_Slot is range 1 .. 2 with Size => 8;

   type Line_Array is array (Knot_Index range <>) of File_Line_Count;
   type Time_Array is array (Knot_Index range <>) of Time;
   type Cost_Array is array (Knot_Index range <>) of Dimensionless;
   type Link_Array is array (Knot_Index range <>) of Knot_Index;
   type Count_Array is array (Knot_Index range <>) of Event_Count;
   type Tag_Array is array (Knot_Index range <>) of Reason_Tag with Component_Size => 8;
   type Flag_Array is array (Knot_Index range <>) of Boolean with Component_Size => 8;
   type Slot_Array is array (Knot_Index range <>) of Curve_Slot with Component_Size => 8;

   type Summary_Array is array (Reason_Index) of Stop_Summary;
   type Reason_Text_Array is array (Reason_Index) of Virtual_String;

   type Curve is record
      Head, Tail       : Knot_Index := No_Knot;
      --  The head is at the last line before the points the curve holds, and is never merged. The tail is the last
      --  point and is merged only once another follows it.
      Reference        : Time := 0.0 * s;
      --  Cumulative time at the start of the pass, from which Near_Term_Horizon is measured.
      Waits_After_Head : Event_Count := 0;
      --  Unknown waits held by every point after the head.
      Summaries        : Summary_Array;
   end record;

   type Curve_Array is array (Curve_Slot) of Curve;

   type Timeline (Capacity : Storage_Capacity) is limited record
      Heap_Size        : Knot_Count := 0;
      Free_List        : Knot_Index := No_Knot;
      Never_Used       : Knot_Index := 1;
      Used             : Knot_Count := 0;
      Curves           : Curve_Array;
      Building         : Curve_Slot := 1;
      Published        : Curve_Slot := 2;
      Building_Active  : Boolean := False;
      Published_Exists : Boolean := False;
      Kept_From        : File_Line_Count := 0;
      Line             : File_Line_Count := 0;
      --  The line being added to in the pass being built.
      Line_Time        : Time := 0.0 * s;
      --  Cumulative time including the line being added to.
      Line_Has_Time    : Boolean := False;
      Line_Waits       : Event_Count := 0;
      Line_Reason      : Reason_Tag := No_Reason;
      Reason_Texts     : Reason_Text_Array;
      Reasons_Seen     : Reason_Index'Base := 0;
      Lines_Named      : Natural := 0;
      --  Lines that unexplained stops have been named after since Clear.
      --  Every point is in the doubly linked list of one curve, in line order. A point that is neither a head nor a
      --  tail is in the min-heap ordered by Costs.
      Lines            : Line_Array (1 .. Capacity);
      Times            : Time_Array (1 .. Capacity);
      --  Cumulative time at the end of the point's line.
      Errors           : Time_Array (1 .. Capacity);
      --  How far interpolation inside the span that ends at the point can be from the recorded times.
      Costs            : Cost_Array (1 .. Capacity);
      Prev, Next       : Link_Array (1 .. Capacity);
      Heap_Positions   : Link_Array (1 .. Capacity);
      Waits            : Count_Array (1 .. Capacity);
      --  Unknown waits in the span that ends at the point.
      Reasons          : Tag_Array (1 .. Capacity);
      Spread           : Flag_Array (1 .. Capacity);
      --  Whether the waits are spread over the span rather than all at the end of its last line.
      Owners           : Slot_Array (1 .. Capacity);
      Heap             : Link_Array (1 .. Capacity);
   end record;

end Prunt.Print_Time_Estimates;
