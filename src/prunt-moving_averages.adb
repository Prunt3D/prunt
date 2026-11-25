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

package body Prunt.Moving_Averages is

   pragma Extensions_Allowed (On);

   procedure Two_Sum (A, B : Number'Base; Sum, Error : out Number'Base);
   --  Set Sum to A + B and Error to the rounding error of that addition, using Dekker's Fast2Sum with the operands
   --  ordered by magnitude, which recovers the error exactly. The new sum minus the larger operand and the residual
   --  are both exact and no larger than the operands or the new sum, so nothing overflows unless the new sum does.
   --  Knuth's TwoSum avoids the comparison, but its new sum minus A can overflow when the new sum does not, for
   --  example -1.5 * 2.0 ** 971 plus the largest binary64 value.

   procedure Two_Sum (A, B : Number'Base; Sum, Error : out Number'Base) is
   begin
      Sum := A + B;
      if abs A >= abs B then
         Error := B - (Sum - A);
      else
         Error := A - (Sum - B);
      end if;
   end Two_Sum;

   procedure Add (Sum, Error : in out Number'Base; Value : Number'Base);
   --  Add Value to the total held as Sum plus Error, where Error is within half a unit in the last place of Sum, and
   --  leave Error within half a unit in the last place of the new Sum. The only rounding is in adding the two errors,
   --  which loses at most about Number'Model_Epsilon ** 2 times the larger of Sum and Value.

   procedure Add (Sum, Error : in out Number'Base; Value : Number'Base) is
      Partial_Sum, Partial_Error : Number'Base;
   begin
      Two_Sum (Sum, Value, Partial_Sum, Partial_Error);
      Two_Sum (Partial_Sum, Error + Partial_Error, Sum, Error);
   end Add;

   function Create
     (N_Levels : Positive; Max_Total_Width : Natural; Initial_Value : Number) return Cascading_Moving_Average
   is
      Width     : constant Width_Per_Level_Type := Max_Total_Width / N_Levels;
      Sum       : Number'Base := 0.0;
      Sum_Error : Number'Base := 0.0;
   begin
      --  Sum the initial window one value at a time as Do_Step would, so that Sum_Error holds the rounding of the
      --  initial sum as it does for every later update. Initial_Value * Width rounds, 0.1 * 3 to 0.30000000000000004
      --  in binary64 for example, and Equal_Runs hides that error only while the window stays constant.
      for I in 1 .. Width loop
         Add (Sum, Sum_Error, Initial_Value);
      end loop;

      return
        (N_Levels        => N_Levels,
         Width_Per_Level => Width,
         Current_Index   => 1,
         Sums            => [others => Sum],
         Sum_Errors      => [others => Sum_Error],
         Fresh_Sums      => [others => 0.0],
         Fresh_Errors    => [others => 0.0],
         Equal_Runs      => [others => Width],
         Buffers         => [others => [others => Initial_Value]]);
   end Create;

   function Do_Step (CMA : in out Cascading_Moving_Average; Input : Number) return Number is
      Result : Number := Input;
   begin
      if CMA.Width_Per_Level > 1 then
         declare
            Newest_Index : constant Width_Per_Level_Type :=
              (if CMA.Current_Index = 1 then CMA.Width_Per_Level else CMA.Current_Index - 1);
            --  The slot which the previous step wrote. This step replaces the oldest, at Current_Index.
         begin
            for Level in CMA.Buffers'Range (2) loop
               --  Compare before adding, as Width_Per_Level may be Natural'Last.
               if Result /= CMA.Buffers (Newest_Index, Level) then
                  CMA.Equal_Runs (Level) := 1;
               elsif CMA.Equal_Runs (Level) < CMA.Width_Per_Level then
                  CMA.Equal_Runs (Level) := @ + 1;
               end if;
               Add (CMA.Fresh_Sums (Level), CMA.Fresh_Errors (Level), Result);
               if CMA.Current_Index = CMA.Width_Per_Level then
                  --  Every slot now holds a value added to the fresh sum, so it replaces the running sum and drops the
                  --  rounding of the updates since the last replacement.
                  CMA.Sums (Level) := CMA.Fresh_Sums (Level);
                  CMA.Sum_Errors (Level) := CMA.Fresh_Errors (Level);
                  CMA.Fresh_Sums (Level) := 0.0;
                  CMA.Fresh_Errors (Level) := 0.0;
               else
                  Add (CMA.Sums (Level), CMA.Sum_Errors (Level), -CMA.Buffers (CMA.Current_Index, Level));
                  Add (CMA.Sums (Level), CMA.Sum_Errors (Level), Result);
               end if;
               CMA.Buffers (CMA.Current_Index, Level) := Result;
               --  A window of equal values leaves Result as it is.
               if CMA.Equal_Runs (Level) < CMA.Width_Per_Level then
                  Result :=
                    Number ((CMA.Sums (Level) + CMA.Sum_Errors (Level)) / Number'Base (CMA.Width_Per_Level));
               end if;
            end loop;
         end;

         CMA.Current_Index := @ mod CMA.Width_Per_Level + 1;
      end if;

      return Result;
   end Do_Step;

end Prunt.Moving_Averages;
