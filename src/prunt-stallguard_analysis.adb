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

with Ada.Containers.Generic_Array_Sort;

package body Prunt.StallGuard_Analysis is

   type Value_Array is array (Positive range <>) of Natural;

   procedure Sort is new Ada.Containers.Generic_Array_Sort (Positive, Natural, Value_Array);

   function Median (Values : Value_Array) return Natural
   with Pre => Values'Length > 0;

   function Median (Values : Value_Array) return Natural is
      Sorted : Value_Array := Values;
   begin
      Sort (Sorted);
      return Sorted (Sorted'First + (Sorted'Length - 1) / 2);
   end Median;

   function Measure
     (Readings : Reading_Array; Free_From, Free_To : Length; Stall_From, Stall_To : Length) return Measurement
   is
      Free   : Value_Array (1 .. Readings'Length);
      Stall  : Value_Array (1 .. Readings'Length);
      Result : Measurement;
   begin
      for R of Readings loop
         if R.Position >= Free_From and then R.Position <= Free_To then
            Result.Free_Count := @ + 1;
            Free (Result.Free_Count) := R.Value;
         elsif R.Position >= Stall_From and then R.Position <= Stall_To then
            Result.Stall_Count := @ + 1;
            Stall (Result.Stall_Count) := R.Value;
            if R.Stalled or else R.Value = 0 then
               Result.Stall_Flagged := @ + 1;
            end if;
         end if;
      end loop;

      if Result.Free_Count > 0 then
         Result.Free_Minimum := Natural'Last;
         for V of Free (1 .. Result.Free_Count) loop
            Result.Free_Minimum := Natural'Min (@, V);
         end loop;
         Result.Free_Median := Median (Free (1 .. Result.Free_Count));
      end if;

      if Result.Stall_Count > 0 then
         Result.Stall_Level := Median (Stall (1 .. Result.Stall_Count));
      end if;

      return Result;
   end Measure;

   function Choose_StallGuard4_Threshold (Result : Measurement) return StallGuard4_Choice is
   begin
      if Result.Free_Count < Minimum_Free_Readings then
         return (Outcome => Too_Few_Free_Readings, Threshold => 0);
      elsif Result.Stall_Count < Minimum_Stall_Readings then
         return (Outcome => Too_Few_Stall_Readings, Threshold => 0);
      elsif Result.Free_Minimum < Result.Stall_Level + Minimum_Gap (Result.Free_Minimum) then
         return (Outcome => Gap_Too_Small, Threshold => 0);
      end if;

      declare
         Midway : constant Natural := (Result.Free_Minimum + Result.Stall_Level) / 2;
      begin
         if Midway > 255 then
            --  The lowest free reading is far above what SG4_THRS can reach, so the highest threshold catches more of
            --  a stall and is still clear of free running.
            if Result.Free_Minimum < 255 + Minimum_Gap (Result.Free_Minimum) / 2 or else Result.Stall_Level > 255 then
               return (Outcome => Gap_Too_Small, Threshold => 0);
            end if;
            return (Outcome => Threshold_Chosen, Threshold => 255);
         end if;
         return (Outcome => Threshold_Chosen, Threshold => Midway);
      end;
   end Choose_StallGuard4_Threshold;

   function Judge_StallGuard2 (Result : Measurement) return StallGuard2_Outcome is
      Stall_Caught : constant Boolean := 2 * Result.Stall_Flagged > Result.Stall_Count;
      Free_Clear   : constant Boolean := Result.Free_Minimum >= Minimum_Free_StallGuard2_Reading;
   begin
      if Result.Free_Count < Minimum_Free_Readings or else Result.Stall_Count < Minimum_Stall_Readings then
         return StallGuard2_Too_Few_Readings;
      elsif Stall_Caught and then Free_Clear then
         return Setting_Chosen;
      elsif not Free_Clear and then not Stall_Caught then
         --  Making it more sensitive would trip free running sooner, and less sensitive would miss the stall more.
         return No_Setting_Works;
      elsif not Free_Clear then
         return Make_Less_Sensitive;
      else
         return Make_More_Sensitive;
      end if;
   end Judge_StallGuard2;

   procedure Next_StallGuard2_Setting
     (Search : in out StallGuard2_Search; Outcome : StallGuard2_Outcome; Exhausted : out Boolean) is
   begin
      if Outcome = Make_More_Sensitive then
         Search.Highest := Search.Current - 1;
      else
         Search.Lowest := Search.Current + 1;
      end if;

      Exhausted := Search.Lowest > Search.Highest;
      if not Exhausted then
         Search.Current := (Search.Lowest + Search.Highest) / 2;
      end if;
   end Next_StallGuard2_Setting;

end Prunt.StallGuard_Analysis;
