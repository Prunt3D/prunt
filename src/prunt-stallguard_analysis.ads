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

package Prunt.StallGuard_Analysis is
   --  The arithmetic of StallGuard calibration, kept apart from motion and hardware so that it can be tested alone.
   --
   --  A reading is a StallGuard result taken during a move into the end of an axis, at a position measured from the
   --  end towards it: negative while the carriage is free, positive where the motor was driven past the end and
   --  stalled.

   type Reading is record
      Position : Length;
      Value    : Natural;
      Stalled  : Boolean := False;
      --  The StallGuard flag of DRV_STATUS, which StallGuard2 sets with a result of 0.
   end record;

   type Reading_Array is array (Positive range <>) of Reading;

   type Measurement is record
      Free_Count    : Natural := 0;
      Free_Minimum  : Natural := 0;
      --  The lowest reading at full speed away from the end. A threshold must keep every one of them clear of a stall.
      Free_Median   : Natural := 0;
      Stall_Count   : Natural := 0;
      Stall_Level   : Natural := 0;
      --  The median reading while stalled against the end. A threshold must catch most of them.
      Stall_Flagged : Natural := 0;
      --  The stalled readings that are 0 or carry the StallGuard flag.
   end record;

   function Measure
     (Readings : Reading_Array; Free_From, Free_To : Length; Stall_From, Stall_To : Length) return Measurement
   with Pre => Free_From <= Free_To and then Stall_From <= Stall_To;
   --  Summarise the readings taken between Free_From and Free_To, at full speed in free travel, and between Stall_From
   --  and Stall_To, at full speed against the end.

   Minimum_Free_Readings  : constant := 20;
   Minimum_Stall_Readings : constant := 3;

   function Span_For_Readings (Count : Natural; Spacing : Length) return Length
   is (Dimensionless (Count + 1) * Spacing);
   --  Return a span that holds more than Count readings taken Spacing apart wherever they start, so that rounding at
   --  its ends cannot leave fewer than Count.

   function Minimum_Gap (Free_Minimum : Natural) return Natural
   is (Natural'Max (20, Free_Minimum / 10));
   --  The least difference between the free-running and stalled StallGuard4 readings that a threshold is placed in.

   type StallGuard4_Outcome is (Threshold_Chosen, Too_Few_Free_Readings, Too_Few_Stall_Readings, Gap_Too_Small);

   type StallGuard4_Choice is record
      Outcome   : StallGuard4_Outcome := Too_Few_Free_Readings;
      Threshold : Natural range 0 .. 255 := 0;
   end record;

   function Choose_StallGuard4_Threshold (Result : Measurement) return StallGuard4_Choice;
   --  StallGuard4 reports a stall when SG4_RESULT <= SG4_THRS, so the threshold goes midway between the stall level
   --  and the lowest free reading, capped at 255, when the gap is at least Minimum_Gap. A threshold of 255 still has
   --  to leave Minimum_Gap below the lowest free reading.

   Minimum_Free_StallGuard2_Reading : constant := 50;
   --  StallGuard2 stalls at a result of 0. Free readings at full speed should stay at least this far above it.

   type StallGuard2_Outcome is
     (Setting_Chosen, Make_More_Sensitive, Make_Less_Sensitive, StallGuard2_Too_Few_Readings, No_Setting_Works);

   function Judge_StallGuard2 (Result : Measurement) return StallGuard2_Outcome;
   --  Judge a measurement taken at one SGT. A setting works when most stalled readings are flagged or 0 and the free
   --  readings stay at least Minimum_Free_StallGuard2_Reading. Lowering SGT makes StallGuard2 more sensitive.
   --  No_Setting_Works is returned when the stalled readings are not flagged although the free ones are already low.

   type StallGuard2_Search is record
      Lowest  : Integer range -64 .. 64 := -64;
      Highest : Integer range -65 .. 63 := 63;
      Current : Integer range -64 .. 63 := 0;
   end record;
   --  The range of SGT still to try, and the setting to measure next.

   procedure Next_StallGuard2_Setting
     (Search : in out StallGuard2_Search; Outcome : StallGuard2_Outcome; Exhausted : out Boolean)
   with Pre => Outcome in Make_More_Sensitive | Make_Less_Sensitive;
   --  Narrow Search after a measurement at Search.Current and choose the next setting by bisection. Exhausted is True
   --  when no setting is left.

end Prunt.StallGuard_Analysis;
