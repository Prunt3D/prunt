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

generic
   type Number is digits <>;
package Prunt.Moving_Averages is

   type Cascading_Moving_Average
     (N_Levels        : Positive;
      Width_Per_Level : Natural)
   is
     private;

   function Create
     (N_Levels : Positive; Max_Total_Width : Natural; Initial_Value : Number) return Cascading_Moving_Average;
   --  Creates a new filter with the requested parameters. Max_Total_Width is a maximum rather than an exact value as
   --  it must be split evenly between N_Levels levels.

   function Total_Delay (CMA : Cascading_Moving_Average) return Natural
   is (if CMA.Width_Per_Level > 1 then (CMA.N_Levels * (CMA.Width_Per_Level - 1)) / 2 else 0);
   --  Returns the number of cycles from when a signal enters the filter to when the effect of the signal on the output
   --  is maximised. This may not be equal to Max_Total_Width / 2 as provided to Create as that value may be
   --  reduced to suit the number of layers specified.

   function Do_Step (CMA : in out Cascading_Moving_Average; Input : Number) return Number;
   --  Feed Input through each moving-average level, update the filter state, and return the filtered value. Each
   --  level keeps its running sum to about twice the precision of Number and rebuilds it from the values in its window
   --  once every Width_Per_Level steps, so the rounding error that a level adds to its output comes only from its last
   --  2 * Width_Per_Level inputs, is at most a small multiple of Width_Per_Level * Number'Model_Epsilon ** 2 times the
   --  largest of them, and does not build up however long the filter runs. The average is then rounded to Number as
   --  usual. A window of values far smaller than ones that left it within the last 2 * Width_Per_Level steps can
   --  therefore be lost in that error. A level whose window holds a single value returns that value exactly, so once
   --  the input has been constant for N_Levels * (Width_Per_Level - 1) + 1 steps, at the start of the filter or
   --  anywhere later, the output is exactly the input.

private

   subtype N_Levels_Type is Positive;
   subtype Width_Per_Level_Type is Natural;

   type Single_Moving_Average_Sums is array (N_Levels_Type range <>) of Number'Base;
   --  Unconstrained, as a sum or rounding error need not be in the range of Number.
   type Single_Moving_Average_Runs is array (N_Levels_Type range <>) of Width_Per_Level_Type;
   type Single_Moving_Average_Buffers is array (N_Levels_Type range <>, Width_Per_Level_Type range <>) of Number;

   type Cascading_Moving_Average
     (N_Levels        : Positive;
      Width_Per_Level : Natural)
   is record
      Current_Index : Width_Per_Level_Type;
      Sums          : Single_Moving_Average_Sums (1 .. N_Levels);
      Sum_Errors    : Single_Moving_Average_Sums (1 .. N_Levels);
      --  Each level's running sum of its window is Sums plus Sum_Errors, where Sum_Errors is the rounding error of
      --  Sums and is kept within half a unit in the last place of Sums. A plain running sum of absolute positions
      --  holds about Width_Per_Level times the position, and its rounding errors never leave it, so the output would
      --  drift by an amount proportional to the position. Letting Sum_Errors grow instead would let a cancellation in
      --  Sums leave the two parts large and opposite, for example -1.0 and 1.0 after inputs of 1.0E17, 1.0, 0.0 and
      --  0.0 to a level of width two, and both parts would then round away every later input of a much smaller size.
      Fresh_Sums    : Single_Moving_Average_Sums (1 .. N_Levels);
      Fresh_Errors  : Single_Moving_Average_Sums (1 .. N_Levels);
      --  The sum, in the same two parts, of the values that each level has written in this pass over its slots, which
      --  starts at slot 1. Once the level has written its last slot, this is the sum of the values in its window,
      --  built without subtracting the values that have left it, and it replaces Sums and Sum_Errors. Twice the
      --  precision of Number can still lose a small value next to a much larger one, for example 1.0E-30 added to a
      --  sum of 1.0E17 and 1.0 in binary64, and the running sum would otherwise keep that loss forever, long after the
      --  larger values have left the window.
      Equal_Runs    : Single_Moving_Average_Runs (1 .. N_Levels);
      --  How many of the newest values in each level's window are equal, up to Width_Per_Level. Dividing the sum of a
      --  window that holds one value can round to a neighbour of that value, for example 0.007 to 0.007000000000000001
      --  in binary64 with a width of 10, so a level whose whole window is equal returns the value itself. A stationary
      --  axis then stays exactly where it is, which the cold extrusion check relies on for E.
      Buffers       : Single_Moving_Average_Buffers (1 .. Width_Per_Level, 1 .. N_Levels);
      --  RM 3.6.2(11/3) advises that row-major order should be used by default. The order of the indices here improves
      --  memory locality when there are many levels if that advice is followed.
   end record;

end Prunt.Moving_Averages;
