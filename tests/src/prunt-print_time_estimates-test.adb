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

with Ada.Unchecked_Deallocation;

package body Prunt.Print_Time_Estimates.Test is

   type Timeline_Access is access Timeline;
   procedure Free is new Ada.Unchecked_Deallocation (Timeline, Timeline_Access);

   Tolerance : constant Time := 1.0E-9 * s;

   function Near (Left, Right : Time) return Boolean
   is (abs (Left - Right) <= Tolerance);

   procedure Test_Exact_Without_Merging (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (128);
      Result   : Remaining_Estimate;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in File_Line_Count range 1 .. 100 loop
         Add_Time (Estimate.all, Line, Dimensionless (Line) * s);
      end loop;

      --  Line 100 is still being added to, so the pass covers lines up to 99.
      Result := Remaining (Estimate.all, 40);
      T.Assert (not Result.Complete and then Result.Last_Line = 99, "The first pass is incomplete until finished");
      T.Assert
        (Near (Result.Known_Time, Dimensionless (4950 - 820) * s) and then Result.Error_Bound = 0.0 * s,
         "Unmerged points give the exact remaining time");

      Finish_Pass (Estimate.all);
      Result := Remaining (Estimate.all, 0);
      T.Assert (Result.Complete and then Near (Result.Known_Time, 5050.0 * s), "A finished pass covers the file");
      T.Assert (Remaining (Estimate.all, 100).Known_Time = 0.0 * s, "Nothing remains after the last line");
      T.Assert (Points_In_Use (Estimate.all) = 101, "One point per line with time plus the head");
      Free (Estimate);
   end Test_Exact_Without_Merging;

   procedure Test_Lines_Without_Time (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (128);
      Result   : Remaining_Estimate;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      Add_Time (Estimate.all, 1, 10.0 * s);
      Add_Time (Estimate.all, 101, 100.0 * s);
      Finish_Pass (Estimate.all);
      Result := Remaining (Estimate.all, 51);
      T.Assert
        (Near (Result.Known_Time, 100.0 * s) and then Result.Error_Bound = 0.0 * s,
         "Lines that take no time do not take a share of the time of the line after them");
      T.Assert
        (Near (Remaining (Estimate.all, 100).Known_Time, 100.0 * s), "All of a line's time is after the line before");
      T.Assert (Near (Remaining (Estimate.all, 0).Known_Time, 110.0 * s), "The total is unchanged");
      Free (Estimate);

      --  Comments, then a stop that takes no time, as M400 makes, and a dwell.
      Estimate := new Timeline (128);
      Start_Pass (Estimate.all, 0);
      Add_Stop (Estimate.all, 100, "", Unknown_Duration => False, Known_Duration => 0.0 * s);
      Add_Stop (Estimate.all, 101, "Dwelling", Unknown_Duration => False, Known_Duration => 60.0 * s);
      Finish_Pass (Estimate.all);
      T.Assert
        (Near (Remaining (Estimate.all, 100).Known_Time, 60.0 * s), "A dwell after lines without time is all ahead");
      Free (Estimate);
   end Test_Lines_Without_Time;

   procedure Test_Spread_Waits_Count_Exactly (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (16);
      Total    : Event_Count := 0;

      procedure Count (Span : Wait_Span) is
      begin
         Total := @ + Span.Waits;
      end Count;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in File_Line_Count range 1 .. 10 loop
         Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
      end loop;
      Finish_Pass (Estimate.all);
      --  10 * (1 - 7 / 10) rounds to just above 3.
      T.Assert (Remaining (Estimate.all, 7).Unknown_Waits = 3, "Three of ten waits spread over ten lines remain");
      Iterate_Unknown_Waits (Estimate.all, 7, Count'Access);
      T.Assert (Total = 3, "Iterating the waits counts the same");
      Free (Estimate);
   end Test_Spread_Waits_Count_Exactly;

   procedure Test_Irregular_Waits_Keep_Their_Lines (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (16);
      Total    : Event_Count := 0;

      procedure Count (Span : Wait_Span) is
      begin
         Total := @ + Span.Waits;
         T.Assert (Span.First_Line = 100 and then Span.Last_Line = 100, "The remaining wait is reported at its line");
      end Count;

      procedure Wait (Line : File_Line_Count) is
      begin
         Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
      end Wait;
   begin
      T.Register;
      --  Waits separated by comments.
      Start_Pass (Estimate.all, 0);
      Wait (1);
      Wait (100);
      Finish_Pass (Estimate.all);
      T.Assert (Remaining (Estimate.all, 0).Unknown_Waits = 2, "Both waits remain before the first");
      T.Assert (Remaining (Estimate.all, 1).Unknown_Waits = 1, "One wait remains after the first");
      T.Assert (Remaining (Estimate.all, 99).Unknown_Waits = 1, "The lines between hold no waits");
      T.Assert (Remaining (Estimate.all, 100).Unknown_Waits = 0, "No wait remains after the last");
      Iterate_Unknown_Waits (Estimate.all, 1, Count'Access);
      T.Assert (Total = 1, "Iterating the waits counts the same");
      Free (Estimate);

      --  Consecutive lines with different counts of waits.
      Estimate := new Timeline (16);
      Start_Pass (Estimate.all, 0);
      Wait (1);
      Wait (1);
      Wait (2);
      Finish_Pass (Estimate.all);
      T.Assert (Remaining (Estimate.all, 1).Unknown_Waits = 1, "Only the wait of the second line remains");
      Free (Estimate);

      --  Two waits on a line after a comment, then one on the next line.
      Estimate := new Timeline (16);
      Start_Pass (Estimate.all, 0);
      Wait (2);
      Wait (2);
      Wait (3);
      Finish_Pass (Estimate.all);
      T.Assert (Remaining (Estimate.all, 1).Unknown_Waits = 3, "The comment holds no waits");
      T.Assert (Remaining (Estimate.all, 2).Unknown_Waits = 1, "Only the wait of the last line remains");
      Free (Estimate);
   end Test_Irregular_Waits_Keep_Their_Lines;

   procedure Test_Error_Bound_Holds_When_Merged (T : in out Trendy_Test.Operation'Class) is
      Lines    : constant File_Line_Count := 20_000;
      Estimate : Timeline_Access := new Timeline (32);
      Totals   : array (0 .. Lines) of Time := [others => 0.0 * s];

      function Duration_Of (Line : File_Line_Count) return Time
      is ((1.0
           + 0.3 * Dimensionless (Line mod 7)
           + (if Line in 4_000 .. 6_000 then 5.0 else 0.0)
           + (if Line mod 1_000 = 0 then 120.0 else 0.0))
          * s);
      --  Uneven durations, with a slow section and occasional long lines.
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in 1 .. Lines loop
         Totals (Line) := Totals (Line - 1) + Duration_Of (Line);
         Add_Time (Estimate.all, Line, Duration_Of (Line));
      end loop;
      Finish_Pass (Estimate.all);

      T.Assert (Points_In_Use (Estimate.all) <= 32, "The pool never grows");
      declare
         Line : File_Line_Count := 0;
         Held : Boolean := True;
      begin
         while Line <= Lines loop
            declare
               Result : constant Remaining_Estimate := Remaining (Estimate.all, Line);
               Actual : constant Time := Totals (Lines) - Totals (Line);
            begin
               Held := Held and then abs (Result.Known_Time - Actual) <= Result.Error_Bound + Tolerance;
            end;
            Line := Line + 37;
         end loop;
         T.Assert (Held, "Every estimate is within its error bound");
      end;
      T.Assert (Near (Remaining (Estimate.all, 0).Known_Time, Totals (Lines)), "The total is exact");
      Free (Estimate);
   end Test_Error_Bound_Holds_When_Merged;

   procedure Test_Uniform_Lines_Merge_Without_Error (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (16);
      Result   : Remaining_Estimate;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in File_Line_Count range 1 .. 100_000 loop
         Add_Time (Estimate.all, Line, 0.5 * s);
      end loop;
      Finish_Pass (Estimate.all);
      Result := Remaining (Estimate.all, 25_000);
      --  Only rounding separates the merged points from a straight line.
      T.Assert
        (abs (Result.Known_Time - 37_500.0 * s) <= 1.0E-6 * s and then Result.Error_Bound <= 1.0E-6 * s,
         "Lines of equal duration merge without losing accuracy");
      Free (Estimate);
   end Test_Uniform_Lines_Merge_Without_Error;

   procedure Test_Runs_Of_Unknown_Waits (T : in out Trendy_Test.Operation'Class) is
      Waits    : constant File_Line_Count := 1_000_000;
      Estimate : Timeline_Access := new Timeline (16);
      Spans    : Natural := 0;
      Total    : Event_Count := 0;

      procedure Count (Span : Wait_Span) is
      begin
         Spans := @ + 1;
         Total := @ + Span.Waits;
         T.Assert
           (Span.Single_Reason and then not Span.With_Motion, "A run of waits keeps its reason and has no motion");
      end Count;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      Add_Time (Estimate.all, 1, 10.0 * s);
      for Line in 2 .. Waits + 1 loop
         Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
      end loop;
      Add_Time (Estimate.all, Waits + 2, 10.0 * s);
      Finish_Pass (Estimate.all);

      T.Assert (Points_In_Use (Estimate.all) <= 4, "A run of waits without motion between them takes one point");
      T.Assert
        (Remaining (Estimate.all, 0).Unknown_Waits = Event_Count (Waits)
         and then Near (Remaining (Estimate.all, 0).Known_Time, 20.0 * s),
         "Every wait is counted");
      T.Assert
        (Remaining (Estimate.all, Waits / 2 + 1).Unknown_Waits
         in Event_Count (Waits / 2) - 1 .. Event_Count (Waits / 2) + 1,
         "Waits in a run are spread over its lines");
      T.Assert (Summary (Estimate.all, 1).Unknown_Stops = Event_Count (Waits), "The summary counts every wait");
      Iterate_Unknown_Waits (Estimate.all, 0, Count'Access);
      T.Assert (Spans = 1 and then Total = Event_Count (Waits), "The run is reported as one span");
      Free (Estimate);
   end Test_Runs_Of_Unknown_Waits;

   procedure Test_Waits_Interspersed_With_Motion (T : in out Trendy_Test.Operation'Class) is
      Pairs    : constant File_Line_Count := 100_000;
      Estimate : Timeline_Access := new Timeline (64);
      Total    : Event_Count := 0;
      Moving   : Event_Count := 0;

      procedure Count (Span : Wait_Span) is
      begin
         Total := @ + Span.Waits;
         if Span.With_Motion then
            Moving := @ + Span.Waits;
         end if;
      end Count;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Pair in 1 .. Pairs loop
         Add_Time (Estimate.all, 2 * Pair - 1, 1.0 * s);
         Add_Stop (Estimate.all, 2 * Pair, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
      end loop;
      Finish_Pass (Estimate.all);

      T.Assert (Points_In_Use (Estimate.all) <= 64, "Waits between moves still fit in the pool");
      T.Assert (Remaining (Estimate.all, 0).Unknown_Waits = Event_Count (Pairs), "Every wait is counted");
      T.Assert
        (Remaining (Estimate.all, Pairs).Unknown_Waits
         in Event_Count (Pairs / 2) - Event_Count (Pairs / 100) .. Event_Count (Pairs / 2) + Event_Count (Pairs / 100),
         "About half of the waits remain halfway through");
      Iterate_Unknown_Waits (Estimate.all, 0, Count'Access);
      T.Assert (Total = Event_Count (Pairs), "Every wait is reported");
      T.Assert (Moving >= Event_Count (Pairs) * 9 / 10, "Merged spans report waits interspersed with motion");
      Free (Estimate);
   end Test_Waits_Interspersed_With_Motion;

   procedure Test_Reasons (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (16);
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      Add_Stop (Estimate.all, 1, "Homing", Unknown_Duration => False, Known_Duration => 2.0 * s);
      Add_Stop (Estimate.all, 2, "Homing", Unknown_Duration => True, Known_Duration => 0.0 * s);
      for Index in 1 .. 100 loop
         Add_Stop (Estimate.all, 3, +("Reason" & Index'Image), Unknown_Duration => False, Known_Duration => 0.0 * s);
      end loop;
      Finish_Pass (Estimate.all);

      T.Assert (Reason_Text (Estimate.all, 1) = "Homing", "Reasons are numbered in the order they are seen");
      T.Assert
        (Summary (Estimate.all, 1) = (Stops => 2, Unknown_Stops => 1, Known_Time => 2.0 * s),
         "A summary counts the stops of a reason, those of unknown duration and their known time");
      T.Assert
        (Reason_Count (Estimate.all) = Max_Reasons
         and then Reason_Text (Estimate.all, Max_Reasons) = Other_Reasons_Text
         and then Summary (Estimate.all, Max_Reasons).Stops = 100 - Event_Count (Max_Reasons - 2),
         "Reasons beyond the table are counted together");
      T.Assert (Near (Remaining (Estimate.all, 0).Known_Time, 2.0 * s), "Known stop time is estimated time");
      Free (Estimate);
   end Test_Reasons;

   procedure Test_Unexplained_Stops_Named_By_Line (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (64);

      procedure Run_Pass is
      begin
         Start_Pass (Estimate.all, 0);
         for Line in File_Line_Count range 1 .. 200 loop
            Add_Time (Estimate.all, Line, 1.0 * s);
            if Line mod 10 = 0 then
               Add_Stop (Estimate.all, Line, "", Unknown_Duration => True, Known_Duration => 0.0 * s);
            elsif Line mod 10 = 5 then
               Add_Stop (Estimate.all, Line, "", Unknown_Duration => False, Known_Duration => 0.0 * s);
            end if;
         end loop;
         Add_Stop (Estimate.all, 201, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
         Finish_Pass (Estimate.all);
      end Run_Pass;

      Count : Reason_Index'Base;
   begin
      T.Register;
      Run_Pass;
      T.Assert
        (Reason_Text (Estimate.all, 2) = "Stop at line 10" and then Reason_Text (Estimate.all, 4) = "Stop at line 30",
         "An unexplained stop of unknown duration is named after its line");
      T.Assert
        (Reason_Text (Estimate.all, 1) = Unexplained_Text and then Summary (Estimate.all, 1).Stops = 20,
         "Unexplained stops of known duration share a reason");
      Count := Reason_Count (Estimate.all);
      T.Assert (Count = Max_Line_Reasons + 3, "Unexplained stops take a bounded number of reasons");
      for Index in 1 .. Count loop
         if Reason_Text (Estimate.all, Index) = Other_Lines_Text then
            T.Assert
              (Summary (Estimate.all, Index).Unknown_Stops = Event_Count (20 - Max_Line_Reasons),
               "Unexplained stops after the named lines are counted together");
         end if;
      end loop;
      T.Assert
        (Reason_Text (Estimate.all, Count) = "Waiting for heater"
         and then Summary (Estimate.all, Count).Unknown_Stops = 1,
         "A named reason after many unexplained stops keeps its own reason");

      Run_Pass;
      T.Assert
        (Reason_Count (Estimate.all) = Count and then Summary (Estimate.all, 2).Unknown_Stops = 1,
         "A later pass names the same lines");
      Free (Estimate);
   end Test_Unexplained_Stops_Named_By_Line;

   procedure Test_Passes_Replace_Each_Other (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (4_096);
      Result   : Remaining_Estimate;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in File_Line_Count range 1 .. 1_000 loop
         Add_Time (Estimate.all, Line, 1.0 * s);
         if Line = 500 then
            Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
         end if;
      end loop;
      Finish_Pass (Estimate.all);

      --  The file has run up to line 200 when the next pass starts, and that pass reaches line 600.
      Start_Pass (Estimate.all, 200);
      for Line in File_Line_Count range 1 .. 600 loop
         Add_Time (Estimate.all, Line, 2.0 * s);
         if Line = 500 then
            Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
         end if;
      end loop;
      Add_Time (Estimate.all, 601, 2.0 * s);

      Result := Remaining (Estimate.all, 300);
      T.Assert
        (Result.Complete and then Near (Result.Known_Time, 600.0 * s + 400.0 * s) and then Result.Unknown_Waits = 1,
         "The new pass is used up to the line it has reached and the published one after that");
      Discard_Before (Estimate.all, 300);
      T.Assert
        (Near (Remaining (Estimate.all, 450).Known_Time, 300.0 * s + 400.0 * s),
         "Releasing points before the completed line keeps later estimates");

      for Line in File_Line_Count range 602 .. 1_000 loop
         Add_Time (Estimate.all, Line, 2.0 * s);
      end loop;
      Finish_Pass (Estimate.all);
      Result := Remaining (Estimate.all, 300);
      T.Assert (Near (Result.Known_Time, 1_400.0 * s), "A finished pass replaces the published one");
      T.Assert (Points_In_Use (Estimate.all) <= 801, "The replaced pass and lines before Kept_From hold no points");

      Start_Pass (Estimate.all, 0);
      Abandon_Pass (Estimate.all);
      T.Assert
        (not Pass_Active (Estimate.all) and then Near (Remaining (Estimate.all, 300).Known_Time, 1_400.0 * s),
         "Abandoning a pass keeps the published one");
      Clear (Estimate.all);
      T.Assert
        (not Has_Published_Pass (Estimate.all)
         and then Points_In_Use (Estimate.all) = 0
         and then Reason_Count (Estimate.all) = 0,
         "Clear removes everything");
      Free (Estimate);
   end Test_Passes_Replace_Each_Other;

   procedure Test_Total_Survives_Released_Points (T : in out Trendy_Test.Operation'Class) is
      Estimate : Timeline_Access := new Timeline (16);
      Result   : Remaining_Estimate;
   begin
      T.Register;
      Start_Pass (Estimate.all, 0);
      for Line in File_Line_Count range 1 .. 1_000 loop
         Add_Time (Estimate.all, Line, (if Line mod 10 = 0 then 3.0 else 1.0) * s);
         if Line mod 100 = 0 then
            Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
         end if;
      end loop;
      Add_Time (Estimate.all, 1_001, 1.0 * s);
      Result := Total (Estimate.all);
      T.Assert
        (not Result.Complete and then Result.Last_Line = 1_000 and then Near (Result.Known_Time, 1_200.0 * s),
         "Before a pass is published, the total covers the lines the pass has closed");
      Finish_Pass (Estimate.all);

      Discard_Before (Estimate.all, 600);
      Result := Total (Estimate.all);
      T.Assert
        (Result.Complete
         and then Result.Last_Line = 1_001
         and then Near (Result.Known_Time, 1_201.0 * s)
         and then Result.Unknown_Waits = 10
         and then Result.Error_Bound = 0.0 * s,
         "The total of the file does not change as points are released");

      Start_Pass (Estimate.all, 600);
      for Line in File_Line_Count range 1 .. 1_001 loop
         Add_Time (Estimate.all, Line, (if Line mod 10 = 0 then 3.0 else 1.0) * s);
         if Line mod 100 = 0 then
            Add_Stop (Estimate.all, Line, "Waiting for heater", Unknown_Duration => True, Known_Duration => 0.0 * s);
         end if;
      end loop;
      Finish_Pass (Estimate.all);
      Result := Total (Estimate.all);
      T.Assert
        (Near (Result.Known_Time, 1_201.0 * s) and then Result.Unknown_Waits = 10,
         "A pass that keeps only the totals of the lines that have run has the same total");
      Free (Estimate);
   end Test_Total_Survives_Released_Points;

   procedure Test_Refining_Passes_Shrink_Errors_Ahead (T : in out Trendy_Test.Operation'Class) is
      Lines    : constant File_Line_Count := 20_000;
      Estimate : Timeline_Access := new Timeline (64);

      function Duration_Of (Line : File_Line_Count) return Time
      is ((1.0 + 0.7 * Dimensionless (Line mod 13) + (if Line mod 500 = 0 then 60.0 else 0.0)) * s);

      procedure Run_Pass (Kept_From : File_Line_Count) is
      begin
         Start_Pass (Estimate.all, Kept_From);
         for Line in 1 .. Lines loop
            Add_Time (Estimate.all, Line, Duration_Of (Line));
         end loop;
         Finish_Pass (Estimate.all);
      end Run_Pass;

      Before, After : Time;
   begin
      T.Register;
      Run_Pass (0);
      T.Assert
        (Error_Ahead (Estimate.all, 0, 600.0 * s) <= Error_Ahead (Estimate.all, 15_000, 600.0 * s),
         "The first pass is more accurate near the start of the file");
      Before := Error_Ahead (Estimate.all, 15_000, 600.0 * s);
      T.Assert (Before > 0.0 * s, "Merging leaves errors far from the start");

      Discard_Before (Estimate.all, 15_000);
      Run_Pass (15_000);
      After := Error_Ahead (Estimate.all, 15_000, 600.0 * s);
      T.Assert (After < Before, "A pass kept from the line that has run is more accurate after it");
      T.Assert
        (Error_Ahead (Estimate.all, Lines, 600.0 * s) = 0.0 * s, "Nothing is ahead of the last line to be inexact");
      Free (Estimate);
   end Test_Refining_Passes_Shrink_Errors_Ahead;

   procedure Test_Countdown (T : in out Trendy_Test.Operation'Class) is
      Display : Countdown;
      Shown   : Time;
   begin
      T.Register;
      Reset (Display);
      Update (Display, 100.0 * s, 1, At_Position => 60.0 * s, At_Next => 50.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 60.0 * s), "The first update shows the remaining time unchanged");

      Update (Display, 104.0 * s, 1, At_Position => 60.0 * s, At_Next => 50.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 56.0 * s), "The remaining time counts down while the machine moves to the next position");
      Update (Display, 120.0 * s, 1, At_Position => 60.0 * s, At_Next => 50.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 50.0 * s), "It does not count down past the next position");
      for Second in 121 .. 300 loop
         Update (Display, Dimensionless (Second) * s, 1, At_Position => 60.0 * s, At_Next => 50.0 * s, Shown => Shown);
      end loop;
      T.Assert (Near (Shown, 50.0 * s), "A machine that waits keeps the remaining time of the next position");

      Update (Display, 301.0 * s, 2, At_Position => 50.0 * s, At_Next => 40.0 * s, Shown => Shown);
      T.Assert
        (Shown > 49.0 * s and then Shown <= 50.0 * s, "Reaching the next position continues from the time shown");

      Update (Display, 302.0 * s, 2, At_Position => 100.0 * s, At_Next => 90.0 * s, Shown => Shown);
      T.Assert (Shown > 47.0 * s and then Shown < 49.5 * s, "A revision of the estimate does not show at once");
      Update (Display, 307.0 * s, 2, At_Position => 100.0 * s, At_Next => 90.0 * s, Shown => Shown);
      T.Assert (Shown > 65.0 * s and then Shown < 75.0 * s, "It is taken in over Easing_Time");
      for Second in 308 .. 420 loop
         Update (Display, Dimensionless (Second) * s, 2, At_Position => 100.0 * s, At_Next => 0.0 * s, Shown => Shown);
      end loop;
      T.Assert (Shown < 0.01 * s, "The remaining time reaches zero but not below");

      Reset (Display);
      for Second in 500 .. 505 loop
         Update (Display, Dimensionless (Second) * s, 3, At_Position => 30.0 * s, At_Next => 20.0 * s, Shown => Shown);
         T.Assert
           (Near (Shown, Dimensionless (530 - Second) * s),
            "After Reset, the remaining time counts down from the next position unchanged");
      end loop;

      --  Held at the next position's time left, which a revision then raises.
      Reset (Display);
      Update (Display, 700.0 * s, 4, At_Position => 100.0 * s, At_Next => 90.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 100.0 * s), "After Reset, the first update shows the remaining time unchanged");
      Update (Display, 720.0 * s, 4, At_Position => 100.0 * s, At_Next => 90.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 90.0 * s), "A machine that waits holds the next position's time left");
      Update (Display, 721.0 * s, 4, At_Position => 100.0 * s, At_Next => 95.0 * s, Shown => Shown);
      T.Assert (Shown < 91.0 * s, "A revision of the next position's time left does not show at once");
      for Second in 722 .. 760 loop
         Update
           (Display, Dimensionless (Second) * s, 4, At_Position => 100.0 * s, At_Next => 95.0 * s, Shown => Shown);
      end loop;
      T.Assert (abs (Shown - 95.0 * s) < 0.01 * s, "It is taken in over Easing_Time");

      --  A revision that comes as the machine reaches the next position.
      Update
        (Display, 761.0 * s, 5, At_Position => 200.0 * s, At_Next => 190.0 * s, Shown => Shown, Revised => True);
      T.Assert (Shown < 100.0 * s, "A revision that comes with a new position does not show at once");
      Update (Display, 766.0 * s, 5, At_Position => 200.0 * s, At_Next => 190.0 * s, Shown => Shown);
      T.Assert (Shown > 120.0 * s and then Shown < 180.0 * s, "It is taken in over Easing_Time too");

      --  A machine on schedule that passes five positions between updates, each reached 0.1 s before the update.
      Reset (Display);
      for Update_Number in 0 .. 100 loop
         declare
            Left : constant Time := Dimensionless (200 - Update_Number) * s;
         begin
            Update
              (Display,
               Dimensionless (600 + Update_Number) * s,
               Planner_Corner_ID (10 + 5 * Update_Number),
               At_Position => Left + 0.1 * s,
               At_Next     => Left - 0.1 * s,
               Shown       => Shown);
            T.Assert
              (abs (Shown - Left) <= 0.11 * s,
               "Passing several positions between updates does not hold the time shown up");
         end;
      end loop;
   end Test_Countdown;

   procedure Test_Countdown_Holds_While_Paused (T : in out Trendy_Test.Operation'Class) is
      Display : Countdown;
      Shown   : Time;
      Held    : Boolean := True;
   begin
      T.Register;
      --  A long segment, paused soon after the machine reaches its start, for longer than the segment takes.
      Reset (Display);
      Update (Display, 100.0 * s, 1, At_Position => 600.0 * s, At_Next => 100.0 * s, Shown => Shown);
      Update (Display, 110.0 * s, 1, At_Position => 600.0 * s, At_Next => 100.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 590.0 * s), "The remaining time counts down before the pause");

      for Update_Number in 1 .. 2_000 loop
         Update
           (Display,
            110.0 * s + Dimensionless (Update_Number) * 0.5 * s,
            1,
            At_Position => 600.0 * s,
            At_Next     => 100.0 * s,
            Shown       => Shown,
            Paused      => True);
         Held := @ and then Near (Shown, 590.0 * s);
      end loop;
      T.Assert (Held, "The remaining time stands still while the machine is paused");

      Update (Display, 1_120.0 * s, 1, At_Position => 600.0 * s, At_Next => 100.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 580.0 * s), "Once the machine moves again, the countdown carries on from where it stood");
      Update (Display, 1_500.0 * s, 1, At_Position => 600.0 * s, At_Next => 100.0 * s, Shown => Shown);
      T.Assert
        (Near (Shown, 200.0 * s), "The pause is left out of the time since the machine reached the segment's start");
      Update (Display, 1_600.0 * s, 1, At_Position => 600.0 * s, At_Next => 100.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 100.0 * s), "It reaches the next position's time left as the segment ends");

      --  A pause from the moment the machine reaches a position.
      Update (Display, 1_601.0 * s, 2, At_Position => 100.0 * s, At_Next => 50.0 * s, Shown => Shown, Paused => True);
      Update (Display, 1_901.0 * s, 2, At_Position => 100.0 * s, At_Next => 50.0 * s, Shown => Shown, Paused => True);
      T.Assert (Near (Shown, 100.0 * s), "A position reached while paused holds its time left");
      Update (Display, 1_911.0 * s, 2, At_Position => 100.0 * s, At_Next => 50.0 * s, Shown => Shown);
      T.Assert (Near (Shown, 90.0 * s), "It counts down from the resume");

      Update
        (Display, 1_912.0 * s, 2, At_Position => 200.0 * s, At_Next => 150.0 * s, Shown => Shown, Paused => True);
      T.Assert (Near (Shown, 90.0 * s), "A revision during a pause is not taken in while it lasts");
      Update (Display, 1_917.0 * s, 2, At_Position => 200.0 * s, At_Next => 150.0 * s, Shown => Shown);
      T.Assert (Shown > 100.0 * s and then Shown < 185.0 * s, "It is taken in over Easing_Time after the resume");
   end Test_Countdown_Holds_While_Paused;

   procedure Test_Summary (T : in out Trendy_Test.Operation'Class) is
      Estimate : Print_Time_Estimate;
   begin
      T.Register;
      T.Assert (Summary (Estimate) = "No print-time estimate.", "No estimate is described as none");

      Estimate := (Phase => Estimate_Cancelled, File_Name => "a.gcode", others => <>);
      T.Assert
        (Summary (Estimate) = "The print-time estimate of a.gcode was cancelled.",
         "A cancelled estimate names its file");

      Estimate :=
        (Phase         => Estimating,
         File_Name     => "a.gcode",
         Fraction_Read => 0.426,
         Known_Time    => 3_725.4 * s,
         Waits         => "Homing ×1",
         others        => <>);
      T.Assert
        (Summary (Estimate)
         = "Estimating a.gcode: 1:02:05 so far, 42% of the file accounted for. Plus waits of unknown length: "
           & "Homing ×1.",
         "A partial estimate gives the time so far and how much of the file it covers");

      Estimate :=
        (Phase                   => Estimated,
         File_Name               => "a.gcode",
         Fraction_Read           => 1.0,
         Known_Time              => 59.6 * s,
         Problem_Line            => 7,
         Problem                 => "bad line",
         Progress                => Running,
         Executed_Line           => 3,
         Remaining_Time          => 30.0 * s,
         Error_Bound             => 2.0 * s,
         Remaining_Unknown_Waits => 1,
         others                  => <>);
      T.Assert
        (Summary (Estimate)
         = "Estimated print time of a.gcode: 0:01:00. Past line 3, 0:00:30 left (within 0:00:02) and 1 waits of "
           & "unknown length. The file would stop at line 7: bad line",
         "A running file's progress and problem follow the estimate");

      Estimate.Progress := Finished;
      Estimate.Problem := "";
      T.Assert
        (Summary (Estimate) = "Estimated print time of a.gcode: 0:01:00. The file has been sent to the machine.",
         "A finished file says so");
   end Test_Summary;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Exact_Without_Merging'Access,
        Test_Lines_Without_Time'Access,
        Test_Spread_Waits_Count_Exactly'Access,
        Test_Irregular_Waits_Keep_Their_Lines'Access,
        Test_Error_Bound_Holds_When_Merged'Access,
        Test_Uniform_Lines_Merge_Without_Error'Access,
        Test_Runs_Of_Unknown_Waits'Access,
        Test_Waits_Interspersed_With_Motion'Access,
        Test_Reasons'Access,
        Test_Unexplained_Stops_Named_By_Line'Access,
        Test_Passes_Replace_Each_Other'Access,
        Test_Total_Survives_Released_Points'Access,
        Test_Refining_Passes_Shrink_Errors_Ahead'Access,
        Test_Countdown'Access,
        Test_Countdown_Holds_While_Paused'Access,
        Test_Summary'Access]);

end Prunt.Print_Time_Estimates.Test;
