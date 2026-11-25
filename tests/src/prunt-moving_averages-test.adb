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

with Trendy_Test; use Trendy_Test;

package body Prunt.Moving_Averages.Test is

   pragma Extensions_Allowed (On);

   procedure Run_Test
     (CMA              : in out Cascading_Moving_Average;
      Inputs           : Number_Array;
      Expected_Outputs : Number_Array;
      T                : in out Trendy_Test.Operation'Class)
   is
      Output_Value : Number;
   begin
      for I in Inputs'Range loop
         Output_Value := Do_Step (CMA, Input => Inputs (I));
         T.Assert (abs (Output_Value - Expected_Outputs (I)) <= abs Expected_Outputs (I) * 1.0E-5, "Step " & I'Image);
      end loop;
   end Run_Test;

   procedure Test_Create (T : in out Trendy_Test.Operation'Class) is
      procedure Check_Create
        (N_Levels          : Positive;
         Max_Total_Width   : Natural;
         Expected_WPL      : Natural;
         Expected_N_Levels : Positive;
         Expected_Delay    : Natural)
      is
         CMA : constant Cascading_Moving_Average :=
           Create (N_Levels => N_Levels, Max_Total_Width => Max_Total_Width, Initial_Value => 0.0);
      begin
         T.Assert (CMA.N_Levels = Expected_N_Levels, "N_Levels");
         T.Assert (CMA.Width_Per_Level = Expected_WPL, "Width_Per_Level");
         T.Assert (Total_Delay (CMA) = Expected_Delay, "Total_Delay");
      end Check_Create;
   begin
      T.Register;

      Check_Create
        (N_Levels => 1, Max_Total_Width => 5, Expected_WPL => 5, Expected_N_Levels => 1, Expected_Delay => 2);
      Check_Create
        (N_Levels => 2, Max_Total_Width => 5, Expected_WPL => 2, Expected_N_Levels => 2, Expected_Delay => 1);
      Check_Create
        (N_Levels => 3, Max_Total_Width => 9, Expected_WPL => 3, Expected_N_Levels => 3, Expected_Delay => 3);
      Check_Create
        (N_Levels => 5, Max_Total_Width => 5, Expected_WPL => 1, Expected_N_Levels => 5, Expected_Delay => 0);
   end Test_Create;

   procedure Test_Do_Step_Multi_Level_Constant_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 3, Max_Total_Width => 9, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (1 .. 100 => 20.0);
      Expected_Outputs : constant Number_Array :=
        (1        => 20.0 / 27.0,
         2        => 80.0 / 27.0,
         3        => 200.0 / 27.0,
         4        => 340.0 / 27.0,
         5        => 460.0 / 27.0,
         6        => 520.0 / 27.0,
         7 .. 100 => 20.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Multi_Level_Constant_Input;

   procedure Test_Do_Step_Multi_Level_Impulse_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 2, Max_Total_Width => 4, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (0.0, 0.0, 1.0, 0.0, 0.0, 0.0);
      Expected_Outputs : constant Number_Array := (0.0, 0.0, 0.25, 0.5, 0.25, 0.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Multi_Level_Impulse_Input;

   procedure Test_Do_Step_Multi_Level_Step_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 2, Max_Total_Width => 4, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (1 .. 10 => 0.0, 11 .. 100 => 1.0);
      Expected_Outputs : constant Number_Array := (1 .. 10 => 0.0, 11 => 0.25, 12 => 0.75, 13 .. 100 => 1.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Multi_Level_Step_Input;

   procedure Test_Do_Step_No_Filtering (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 1, Max_Total_Width => 1, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (10.0, -5.0, 0.0);
      Expected_Outputs : constant Number_Array := (10.0, -5.0, 0.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_No_Filtering;

   procedure Test_Do_Step_Single_Level_Constant_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 1, Max_Total_Width => 5, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (1 .. 100 => 10.0);
      Expected_Outputs : constant Number_Array := (1 => 2.0, 2 => 4.0, 3 => 6.0, 4 => 8.0, 5 .. 100 => 10.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Single_Level_Constant_Input;

   procedure Test_Do_Step_Single_Level_Impulse_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 1, Max_Total_Width => 3, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (0.0, 1.0, 0.0, 0.0, 0.0);
      Expected_Outputs : constant Number_Array := (0.0, 1.0 / 3.0, 1.0 / 3.0, 1.0 / 3.0, 0.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Single_Level_Impulse_Input;

   procedure Test_Do_Step_Single_Level_Step_Input (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 1, Max_Total_Width => 5, Initial_Value => 0.0);
      Inputs           : constant Number_Array := (1 .. 5 => 0.0, 6 .. 100 => 1.0);
      Expected_Outputs : constant Number_Array :=
        (1 .. 5 => 0.0, 6 => 0.2, 7 => 0.4, 8 => 0.6, 9 => 0.8, 10 .. 100 => 1.0);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Single_Level_Step_Input;

   procedure Test_Do_Step_Large_Offset_Does_Not_Drift (T : in out Trendy_Test.Operation'Class) is
      Offset        : constant Number := 1000.0;
      Steps         : constant := 100_000;
      Offset_Filter : Cascading_Moving_Average :=
        Create (N_Levels => 2, Max_Total_Width => 100, Initial_Value => Offset);
      Plain_Filter  : Cascading_Moving_Average := Create (N_Levels => 2, Max_Total_Width => 100, Initial_Value => 0.0);
      Tolerance     : constant Number := 4.0 * Offset * Number'Epsilon;
      Largest_Error : Number := 0.0;
   begin
      T.Register;

      --  The two filters see the same inputs apart from Offset, so their outputs differ by Offset apart from the
      --  rounding of the offset inputs. A plain running sum would let its rounding errors accumulate instead.
      for I in 1 .. Steps loop
         declare
            Value         : constant Number := Number (I mod 1009) * 0.001234567;
            Offset_Output : constant Number := Do_Step (Offset_Filter, Offset + Value);
            Plain_Output  : constant Number := Do_Step (Plain_Filter, Value);
         begin
            Largest_Error := Number'Max (Largest_Error, abs ((Offset_Output - Offset) - Plain_Output));
         end;
      end loop;

      T.Assert (Largest_Error <= Tolerance, "Largest error" & Largest_Error'Image & " exceeds" & Tolerance'Image);
   end Test_Do_Step_Large_Offset_Does_Not_Drift;

   procedure Test_Do_Step_Constant_Input_Is_Exact (T : in out Trendy_Test.Operation'Class) is
      Widths : constant array (1 .. 4) of Natural := [2, 5, 10, 33];
      Values : constant Number_Array := (0.007, 123.456, -0.1, 1000.0 / 3.0);

      procedure Check (N_Levels, Width : Positive; Held : Number; After_Motion : Boolean);
      --  Hold the input at Held, at the start of a filter initialised to it or after motion, and check that the
      --  output is exactly Held once the input has been constant over every level's window.

      procedure Check (N_Levels, Width : Positive; Held : Number; After_Motion : Boolean) is
         Filter : Cascading_Moving_Average :=
           Create
             (N_Levels        => N_Levels,
              Max_Total_Width => N_Levels * Width,
              Initial_Value   => (if After_Motion then 0.0 else Held));
         Settle : constant Positive := N_Levels * (Width - 1) + 1;
         Output : Number;
      begin
         if After_Motion then
            --  Motion leaves rounding from other values in the sums.
            for I in 1 .. 3 * N_Levels * Width + 7 loop
               Output := Do_Step (Filter, Held + Number (I mod 13) * 0.123_456_7 - Number (I mod 7) * 1.1);
            end loop;
         end if;

         for I in 1 .. Settle + 2 * N_Levels * Width loop
            Output := Do_Step (Filter, Held);
            T.Assert
              (I < (if After_Motion then Settle else 1) or else Output = Held,
               "Held"
               & Held'Image
               & (if After_Motion then " after motion" else " from the start")
               & " with"
               & N_Levels'Image
               & " levels of"
               & Width'Image
               & ": step"
               & I'Image
               & " gives"
               & Output'Image);
         end loop;
      end Check;
   begin
      T.Register;

      --  The plain average of the sum gives 0.007000000000000001 in binary64 for 0.007 with two levels of 10.
      for N_Levels in 1 .. 3 loop
         for Width of Widths loop
            for Held of Values loop
               Check (N_Levels, Width, Held, After_Motion => False);
               Check (N_Levels, Width, Held, After_Motion => True);
            end loop;
         end loop;
      end loop;
   end Test_Do_Step_Constant_Input_Is_Exact;

   procedure Test_Do_Step_Cancellation_Keeps_Small_Inputs (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  1.0 is below the last place of 1.0E17, so removing 1.0E17 and then 1.0 cancels the sum to -1.0 against an
      --  error of 1.0 unless the error is folded back into the sum. Both parts would then round away the small inputs.
      Filter           : Cascading_Moving_Average :=
        Create (N_Levels => 1, Max_Total_Width => 2, Initial_Value => 0.0);
      Inputs           : constant Number_Array :=
        (1.0E17, 1.0, 0.0, 0.0, 1.0E-18, 2.0E-18, 1.0E-18, 2.0E-18, 1.0E-18, 2.0E-18, 1.0E-18, 2.0E-18);
      Expected_Outputs : constant Number_Array :=
        (1 | 2 => 5.0E16, 3 => 0.5, 4 => 0.0, 5 => 5.0E-19, 6 .. 12 => 1.5E-18);

      Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
   end Test_Do_Step_Cancellation_Keeps_Small_Inputs;

   procedure Test_Do_Step_Rebuild_Drops_Lost_Rounding (T : in out Trendy_Test.Operation'Class) is
      Filter  : Cascading_Moving_Average := Create (N_Levels => 1, Max_Total_Width => 3, Initial_Value => 0.0);
      Ignored : Number;
   begin
      T.Register;

      --  1.0E-30 is lost when it is added to 1.0E17 plus 1.0, even in twice the precision of Number, so a running sum
      --  is left at -1.0E-30 once all three have left the window. Rebuilding the sum from the window removes that.
      for Input of Number_Array'(1.0E17, 1.0, 1.0E-30, 0.0, 0.0, 0.0) loop
         Ignored := Do_Step (Filter, Input);
      end loop;

      declare
         Inputs           : constant Number_Array :=
           (1.0E-31, 2.0E-31, 3.0E-31, 1.0E-31, 2.0E-31, 3.0E-31, 1.0E-31, 2.0E-31, 3.0E-31);
         Expected_Outputs : constant Number_Array := (1 => 1.0E-31 / 3.0, 2 => 1.0E-31, 3 .. 9 => 2.0E-31);
      begin
         Run_Test (CMA => Filter, Inputs => Inputs, Expected_Outputs => Expected_Outputs, T => T);
      end;
   end Test_Do_Step_Rebuild_Drops_Lost_Rounding;

   procedure Test_Do_Step_Largest_Inputs_Do_Not_Overflow (T : in out Trendy_Test.Operation'Class) is
      Largest  : constant Number := Number'Last;
      Last_Ulp : constant Number := Largest - Number'Pred (Largest);
      Small    : constant Number := -1.5 * Last_Ulp;

      procedure Check (First, Second : Number);
      --  Feed First and then Second to a zero-initialised window of two, whose rounded sum and average are finite.

      procedure Check (First, Second : Number) is
         Filter : Cascading_Moving_Average := Create (N_Levels => 1, Max_Total_Width => 2, Initial_Value => 0.0);
      begin
         Run_Test
           (CMA              => Filter,
            Inputs           => (First, Second),
            Expected_Outputs => (First / 2.0, (First + Second) / 2.0),
            T                => T);
      end Check;
   begin
      T.Register;

      --  Small plus Largest rounds to the predecessor of Largest, but TwoSum's New_Sum minus Sum is then Largest plus
      --  half a unit in the last place, which rounds to infinity. The rounding error must come from the larger one.
      for Sign of Number_Array'(1.0, -1.0) loop
         Check (Sign * Small, Sign * Largest);
         Check (Sign * Largest, Sign * Small);
      end loop;
   end Test_Do_Step_Largest_Inputs_Do_Not_Overflow;

   procedure Test_Do_Step_Initial_Rounding_Is_Corrected (T : in out Trendy_Test.Operation'Class) is
      Widths    : constant array (1 .. 5) of Natural := [2, 3, 5, 10, 33];
      Values    : constant Number_Array := (0.1, 0.007, 123.456, -0.1, 1000.0 / 3.0);
      Tolerance : constant := 0.01;
      --  Relative to the expected output. Rounding Initial_Value times the width in one product left an error about
      --  as large as Tiny in the sum, which put the output off by up to a factor of 2000. The rounding of Sum_Errors
      --  over the drain leaves less than 0.2% in binary32 and 3E-12 in binary64.

      procedure Check (N_Levels, Width : Positive; Initial : Number);
      --  Drain a filter initialised to Initial with zeros, then feed it an input near the rounding error of the
      --  initial sums and check the output against that input divided by the width once per level.

      procedure Check (N_Levels, Width : Positive; Initial : Number) is
         Filter   : Cascading_Moving_Average :=
           Create (N_Levels => N_Levels, Max_Total_Width => N_Levels * Width, Initial_Value => Initial);
         Tiny     : constant Number := abs Initial * Number'Epsilon;
         Expected : Number := Tiny;
         Output   : Number := Initial;
         Context  : constant String :=
           "Initial" & Initial'Image & " with" & N_Levels'Image & " levels of" & Width'Image;
      begin
         --  Every window then holds only zeros, so Equal_Runs gives zero whatever the sums still hold.
         for I in 1 .. N_Levels * Width loop
            Output := Do_Step (Filter, 0.0);
         end loop;
         T.Assert (Output = 0.0, Context & ": drained to" & Output'Image);

         for Level in 1 .. N_Levels loop
            Expected := Expected / Number (Width);
         end loop;
         Output := Do_Step (Filter, Tiny);
         T.Assert
           (abs (Output - Expected) <= Tolerance * Expected,
            Context & ":" & Tiny'Image & " gives" & Output'Image & " rather than" & Expected'Image);
      end Check;
   begin
      T.Register;

      --  0.1 * 3 rounds to 0.30000000000000004 in binary64, so with one level of 3 an input of 1.0E-19 gave about
      --  9.3E-18 rather than 3.3E-20.
      for N_Levels in 1 .. 3 loop
         for Width of Widths loop
            for Initial of Values loop
               Check (N_Levels, Width, Initial);
            end loop;
         end loop;
      end loop;
   end Test_Do_Step_Initial_Rounding_Is_Corrected;

   function All_Tests return Trendy_Test.Test_Group is
   begin
      return
        [Test_Create'Unrestricted_Access,
         Test_Do_Step_Cancellation_Keeps_Small_Inputs'Unrestricted_Access,
         Test_Do_Step_Constant_Input_Is_Exact'Unrestricted_Access,
         Test_Do_Step_Initial_Rounding_Is_Corrected'Unrestricted_Access,
         Test_Do_Step_Large_Offset_Does_Not_Drift'Unrestricted_Access,
         Test_Do_Step_Largest_Inputs_Do_Not_Overflow'Unrestricted_Access,
         Test_Do_Step_Multi_Level_Constant_Input'Unrestricted_Access,
         Test_Do_Step_Multi_Level_Impulse_Input'Unrestricted_Access,
         Test_Do_Step_Multi_Level_Step_Input'Unrestricted_Access,
         Test_Do_Step_No_Filtering'Unrestricted_Access,
         Test_Do_Step_Rebuild_Drops_Lost_Rounding'Unrestricted_Access,
         Test_Do_Step_Single_Level_Constant_Input'Unrestricted_Access,
         Test_Do_Step_Single_Level_Impulse_Input'Unrestricted_Access,
         Test_Do_Step_Single_Level_Step_Input'Unrestricted_Access];
   end All_Tests;

end Prunt.Moving_Averages.Test;
