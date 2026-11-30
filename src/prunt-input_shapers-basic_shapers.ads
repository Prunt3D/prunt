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

--  This package provides implementations for basic input shapers such as Zero Vibration (ZV), Modified Zero Vibration
--  (MZV) and Extra Insensitive (EI) shapers, and Two_Mode shapers which combine two of them. These shapers work by
--  convolving the input signal with a sequence of impulses to cancel out system vibrations.

pragma Extensions_Allowed (On);

with Prunt.Input_Shapers.Shapers;

package Prunt.Input_Shapers.Basic_Shapers is

   type Impulse_Index is range 1 .. 25;
   --  A single-mode shaper has at most 5 impulses, and a Two_Mode shaper at most one for each pair of theirs.

   type Basic_Shaper
     (Input_Offset   : Cycle_Count;
      Extra_End_Time : Cycle_Count;
      Impulse_Count  : Impulse_Index;
      Buffer_Size    : Cycle_Count)
   is new Shapers.Shaper with private;

   Maximum_Delay : constant Cycle_Count := 2**20;
   --  The longest impulse delay, in interpolation cycles, which Create accepts. Create allocates a delay buffer of
   --  about this many samples, and Shapers.Create another of up to the same size to keep the axes in step, for every
   --  axis of every block. A very low frequency would otherwise need more memory than any host has.

   Maximum_Mode_Delay : constant Cycle_Count := Maximum_Delay / 2;
   --  The longest delay which either mode of a Two_Mode shaper may give its last impulse, so that their convolution,
   --  whose last impulse is delayed by the sum of the two, stays within Maximum_Delay. Halving the limit only matters
   --  below about 0.04 Hz, far below any printer's resonances.

   function Minimum_Frequency (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Frequency
   with
     Pre =>
       (case Parameters.Kind is
          when Zero_Vibration          => Parameters.Zero_Vibration_Damping_Ratio < 1.0,
          when Modified_Zero_Vibration => Parameters.Modified_Zero_Vibration_Damping_Ratio < 1.0,
          when Extra_Insensitive       => Parameters.Extra_Insensitive_Damping_Ratio < 1.0,
          when others                  => False);
   --  Return the lowest frequency which Create accepts with the other values of Parameters. A lower frequency would
   --  delay the last impulse by more than Maximum_Delay cycles. With a damping ratio of 1.0 Create accepts no
   --  frequency.

   function Minimum_Two_Mode_Frequency (Mode : Single_Mode_Parameters; Interpolation_Time : Time) return Frequency
   with Pre => Mode_Damping_Ratio (Mode) < 1.0;
   --  Return the lowest frequency which Create accepts for Mode, with its other values, as either mode of a Two_Mode
   --  shaper. A lower frequency would delay the last impulse of Mode by more than Maximum_Mode_Delay cycles.

   function Is_Supported (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Boolean
   with Pre => Parameters.Kind in No_Shaper | Single_Mode_Shaper_Kind | Two_Mode;
   --  Return whether Create accepts Parameters, which it does unless a damping ratio is 1.0 or a frequency is below
   --  Minimum_Frequency, or below Minimum_Two_Mode_Frequency for a mode of a Two_Mode shaper.

   function Create
     (Parameters : Shaper_Parameters; Interpolation_Time : Time; Start_Position : Length) return Basic_Shaper
   with Pre => Parameters.Kind in No_Shaper | Single_Mode_Shaper_Kind | Two_Mode;
   --  Construct an impulse shaper initialized to Start_Position for the requested sampling interval. Raises
   --  Constraint_Error if Parameters are not supported, so check Is_Supported before accepting them.

   overriding
   function Do_Step (This : in out Basic_Shaper; Step : Length) return Length;
   --  Add Step to the delay buffer and return the weighted sum selected by This's impulse sequence, or exactly Step
   --  when every step which the impulses reach is equal to it.

private

   subtype Impulse_Ratio is Dimensionless range 0.0 .. 1.0;

   type Impulse is record
      Output_Delay : Cycle_Count;
      Output_Ratio : Impulse_Ratio;
   end record;

   type Impulses_Array is array (Impulse_Index range <>) of Impulse;

   type Buffer_Array is array (Cycle_Count range <>) of Length;

   type Basic_Shaper
     (Input_Offset   : Cycle_Count;
      Extra_End_Time : Cycle_Count;
      Impulse_Count  : Impulse_Index;
      Buffer_Size    : Cycle_Count)
   is new Shapers.Shaper (Input_Offset => Input_Offset, Extra_End_Time => Extra_End_Time) with record
      Current_Buffer_Index : Cycle_Count;
      Impulses             : Impulses_Array (1 .. Impulse_Count);
      Buffer               : Buffer_Array (0 .. Buffer_Size);
      --  These buffers are technically 1 larger than Buffer_Size, but that does not matter. Starting at 0 makes the
      --  implementation simpler. We can not subtract from a value that comes from a discriminant to get the correct
      --  size while starting at 0.
   end record
   with
     Dynamic_Predicate =>
       (for all I in 1 .. Impulse_Count - 1 =>
          Basic_Shaper.Impulses (I).Output_Delay <= Basic_Shaper.Impulses (I + 1).Output_Delay)
       and then Basic_Shaper.Buffer_Size = Basic_Shaper.Impulses (Basic_Shaper.Impulses'Last).Output_Delay + 1
       and then (for all I of Basic_Shaper.Impulses => I.Output_Delay >= 0);
   --  TODO: Gnatcov can not parse 'Reduce, rewrite this without it:
   --  and abs ([for I of Basic_Shaper.Impulses => I.Output_Ratio]'Reduce ("+", Dimensionless (1.0)) - 1.0)
   --      < 0.000_000_1;

   function Compute_Impulses (Parameters : Shaper_Parameters; Interpolation_Time : Time) return Impulses_Array;
   --  Derive the normalized impulse delays and weights for Parameters at the requested sampling interval.

   function Compute_Input_Offset (Impulses : Impulses_Array) return Cycle_Count;
   --  Return the cycle offset that centers the impulse sequence around its weighted time.

end Prunt.Input_Shapers.Basic_Shapers;
