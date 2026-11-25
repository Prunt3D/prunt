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

package body Prunt.StallGuard_Analysis.Test is

   procedure Test_Measure (T : in out Trendy_Test.Operation'Class);
   procedure Test_StallGuard4_Threshold (T : in out Trendy_Test.Operation'Class);
   procedure Test_StallGuard2_Search (T : in out Trendy_Test.Operation'Class);
   procedure Test_Span_For_Readings (T : in out Trendy_Test.Operation'Class);

   function Run_Into_End (Free_Value, Stall_Value : Natural; Free_Count : Natural := 40) return Reading_Array;
   --  Return readings of a move from -50 mm into the end: Free_Count at full speed between -40 mm and -5 mm with values
   --  around Free_Value, a few speeding up, and five driven past the end at Stall_Value.

   function Run_Into_End (Free_Value, Stall_Value : Natural; Free_Count : Natural := 40) return Reading_Array is
      Result : Reading_Array (1 .. Free_Count + 8);
   begin
      for I in 1 .. 3 loop
         Result (I) := (Position => (-50.0 + Dimensionless (I)) * mm, Value => 900, Stalled => False);
      end loop;
      for I in 1 .. Free_Count loop
         Result (3 + I) :=
           (Position => (-40.0 + 35.0 * Dimensionless (I - 1) / Dimensionless (Free_Count)) * mm,
            Value    => Free_Value + (I mod 5) * 10,
            Stalled  => False);
      end loop;
      for I in 1 .. 5 loop
         Result (3 + Free_Count + I) :=
           (Position => Dimensionless (I) * mm, Value => Stall_Value + I mod 2, Stalled => Stall_Value = 0);
      end loop;
      return Result;
   end Run_Into_End;

   procedure Test_Measure (T : in out Trendy_Test.Operation'Class) is
      Result : constant Measurement :=
        Measure (Run_Into_End (300, 20), Free_From => -45.0 * mm, Free_To => -2.0 * mm, Stall_From => 0.5 * mm,
                 Stall_To => 6.0 * mm);
   begin
      T.Register;

      T.Assert (Result.Free_Count = 40, "Only the free-running window is counted as free running");
      T.Assert (Result.Free_Minimum = 300, "The lowest free reading is kept");
      T.Assert (Result.Free_Median in 300 .. 340, "The free median lies within the free readings");
      T.Assert (Result.Stall_Count = 5 and then Result.Stall_Level in 20 .. 21, "The stall level is the median");
      T.Assert (Result.Stall_Flagged = 0, "Readings above 0 that are not flagged are not counted as caught");
   end Test_Measure;

   procedure Test_StallGuard4_Threshold (T : in out Trendy_Test.Operation'Class) is
      function Choose (Readings : Reading_Array) return StallGuard4_Choice
      is (Choose_StallGuard4_Threshold
            (Measure (Readings, Free_From => -45.0 * mm, Free_To => -2.0 * mm, Stall_From => 0.5 * mm,
                      Stall_To => 6.0 * mm)));
   begin
      T.Register;

      declare
         Choice : constant StallGuard4_Choice := Choose (Run_Into_End (300, 20));
      begin
         T.Assert
           (Choice.Outcome = Threshold_Chosen and then Choice.Threshold in 159 .. 161,
            "The threshold lies midway between the stall level and the lowest free reading");
      end;

      T.Assert
        (Choose (Run_Into_End (100, 90)).Outcome = Gap_Too_Small,
         "Readings too close together give no threshold");
      T.Assert
        (Choose (Run_Into_End (300, 20, Free_Count => 10)).Outcome = Too_Few_Free_Readings,
         "Too few free readings give no threshold");

      declare
         Choice : constant StallGuard4_Choice := Choose (Run_Into_End (500, 40));
      begin
         T.Assert
           (Choice.Outcome = Threshold_Chosen and then Choice.Threshold = 255,
            "A midway point beyond SG4_THRS's range gives its highest value when free running stays clear of it");
      end;

      T.Assert
        (Choose (Run_Into_End (500, 300)).Outcome = Gap_Too_Small,
         "A stall level above what SG4_THRS can reach gives no threshold");
   end Test_StallGuard4_Threshold;

   procedure Test_StallGuard2_Search (T : in out Trendy_Test.Operation'Class) is
      function Judge (Free_Value, Stall_Value : Natural) return StallGuard2_Outcome
      is (Judge_StallGuard2
            (Measure (Run_Into_End (Free_Value, Stall_Value), Free_From => -45.0 * mm, Free_To => -2.0 * mm,
                      Stall_From => 0.5 * mm, Stall_To => 6.0 * mm)));

      Search    : StallGuard2_Search := (Lowest => -64, Highest => 63, Current => 0);
      Exhausted : Boolean;
   begin
      T.Register;

      T.Assert (Judge (200, 0) = Setting_Chosen, "A stall read as 0 with free running well above it is chosen");
      T.Assert (Judge (200, 40) = Make_More_Sensitive, "A stall that is not read as 0 needs more sensitivity");
      T.Assert (Judge (20, 0) = Make_Less_Sensitive, "Free running close to 0 needs less sensitivity");
      T.Assert (Judge (20, 40) = No_Setting_Works, "Low free readings with an uncaught stall cannot be fixed by SGT");

      Next_StallGuard2_Setting (Search, Make_More_Sensitive, Exhausted);
      T.Assert
        (not Exhausted and then Search.Highest = -1 and then Search.Current = -32,
         "More sensitivity searches the lower settings");
      Next_StallGuard2_Setting (Search, Make_Less_Sensitive, Exhausted);
      T.Assert
        (not Exhausted and then Search.Lowest = -31 and then Search.Current = -16,
         "Less sensitivity searches the higher of the remaining settings");

      Search := (Lowest => 5, Highest => 5, Current => 5);
      Next_StallGuard2_Setting (Search, Make_Less_Sensitive, Exhausted);
      T.Assert (Exhausted and then Search.Lowest > Search.Highest, "The search ends when no setting is left");
   end Test_StallGuard2_Search;

   procedure Test_Span_For_Readings (T : in out Trendy_Test.Operation'Class) is
      function Readings_In_Span (Count : Natural; Spacing : Length; Phase : Dimensionless) return Natural;
      --  Return how many readings taken Spacing apart, offset by Phase of a spacing, fall in a free-running window of
      --  Span_For_Readings (Count, Spacing) that ends 2 mm before the end.

      function Readings_In_Span (Count : Natural; Spacing : Length; Phase : Dimensionless) return Natural is
         From     : constant Length := -Span_For_Readings (Count, Spacing) - 2.0 * mm;
         Readings : Reading_Array (1 .. Count + 5);
      begin
         for I in Readings'Range loop
            Readings (I) :=
              (Position => From + (Dimensionless (I - 2) + Phase) * Spacing, Value => 100, Stalled => False);
         end loop;
         return
           Measure (Readings, Free_From => From, Free_To => -2.0 * mm, Stall_From => 1.0E6 * mm,
                    Stall_To => 1.0E6 * mm).Free_Count;
      end Readings_In_Span;

      Spacings : constant array (1 .. 5) of Length := [0.0125 * mm, 0.2 * mm, 0.5 * mm, 2.0 * mm, 3.7 * mm];
      Phases   : constant array (1 .. 5) of Dimensionless := [0.0, 0.001, 0.25, 0.5, 0.999];
      Counts   : constant array (1 .. 2) of Natural := [Minimum_Free_Readings, Minimum_Stall_Readings];
   begin
      T.Register;

      for Count of Counts loop
         for Spacing of Spacings loop
            for Phase of Phases loop
               T.Assert
                 (Readings_In_Span (Count, Spacing, Phase) in Count .. Count + 2,
                  "A span for" & Count'Image & " readings" & Spacing'Image & " mm apart, offset by" & Phase'Image
                  & " of a spacing, holds at least that many and not many more");
            end loop;
         end loop;
      end loop;
   end Test_Span_For_Readings;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Measure'Unrestricted_Access,
          Test_StallGuard4_Threshold'Unrestricted_Access,
          Test_StallGuard2_Search'Unrestricted_Access,
          Test_Span_For_Readings'Unrestricted_Access]);

end Prunt.StallGuard_Analysis.Test;
