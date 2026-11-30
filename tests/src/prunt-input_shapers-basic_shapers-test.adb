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

with Ada.Numerics;
with Ada.Numerics.Generic_Elementary_Functions;

package body Prunt.Input_Shapers.Basic_Shapers.Test is

   pragma Extensions_Allowed (On);

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   Interpolation_Time : constant Time := 0.000_05 * s;
   --  The simulator's interpolation interval.

   type Parameters_Array is array (Positive range <>) of Shaper_Parameters;

   function Shapers_With_Frequency (Value : Frequency) return Parameters_Array;
   --  Return every ZV, MZV and EI shaper, each at Value, with a typical and the highest configurable damping ratio.

   function Shapers_With_Frequency (Value : Frequency) return Parameters_Array is
      Damping_Ratios : constant array (1 .. 2) of Shaper_Damping_Ratio := [0.1, 0.999];
      Result         : Parameters_Array (1 .. 16);
      Last           : Natural := 0;
   begin
      for Damping_Ratio of Damping_Ratios loop
         for Derivatives in Zero_Vibration_Deriviatives_Count loop
            Last := Last + 1;
            Result (Last) :=
              (Kind                         => Zero_Vibration,
               Zero_Vibration_Frequency     => Value,
               Zero_Vibration_Damping_Ratio => Damping_Ratio,
               Zero_Vibration_Deriviatives  => Derivatives);
         end loop;

         Last := Last + 1;
         Result (Last) :=
           (Kind                                  => Modified_Zero_Vibration,
            Modified_Zero_Vibration_Frequency     => Value,
            Modified_Zero_Vibration_Damping_Ratio => Damping_Ratio);

         for Humps in Extra_Insensitive_Humps_Count loop
            Last := Last + 1;
            Result (Last) :=
              (Kind                                 => Extra_Insensitive,
               Extra_Insensitive_Frequency          => Value,
               Extra_Insensitive_Damping_Ratio      => Damping_Ratio,
               Extra_Insensitive_Humps              => Humps,
               Extra_Insensitive_Residual_Vibration => 0.05);
         end loop;
      end loop;

      pragma Assert (Last = Result'Last);
      return Result;
   end Shapers_With_Frequency;

   function Two_Mode_Shapers_With_Frequency (Value : Frequency) return Parameters_Array;
   --  Return Two_Mode shapers whose first mode is at Value: the longest pair (3HEI and ZVDDD, 25 impulses), MZV with
   --  ZV, and two equal ZV modes, whose products share delays.

   function Two_Mode_Shapers_With_Frequency (Value : Frequency) return Parameters_Array is
   begin
      return
        [(Kind        => Two_Mode,
          First_Mode  =>
            (Kind                                 => Extra_Insensitive,
             Extra_Insensitive_Frequency          => Value,
             Extra_Insensitive_Damping_Ratio      => 0.1,
             Extra_Insensitive_Humps              => 3,
             Extra_Insensitive_Residual_Vibration => 0.05),
          Second_Mode =>
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => 1.37 * Value,
             Zero_Vibration_Damping_Ratio => 0.1,
             Zero_Vibration_Deriviatives  => 3)),
         (Kind        => Two_Mode,
          First_Mode  =>
            (Kind                                  => Modified_Zero_Vibration,
             Modified_Zero_Vibration_Frequency     => Value,
             Modified_Zero_Vibration_Damping_Ratio => 0.1),
          Second_Mode =>
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => 1.9 * Value,
             Zero_Vibration_Damping_Ratio => 0.05,
             Zero_Vibration_Deriviatives  => 0)),
         (Kind        => Two_Mode,
          First_Mode  =>
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => Value,
             Zero_Vibration_Damping_Ratio => 0.1,
             Zero_Vibration_Deriviatives  => 0),
          Second_Mode =>
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => Value,
             Zero_Vibration_Damping_Ratio => 0.1,
             Zero_Vibration_Deriviatives  => 0))];
   end Two_Mode_Shapers_With_Frequency;

   procedure Test_Lowest_Frequency_Fills_Largest_Buffer (T : in out Trendy_Test.Operation'Class);

   procedure Test_Lowest_Frequency_Fills_Largest_Buffer (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      for Parameters of Shapers_With_Frequency (1.0 * hertz) loop
         declare
            Lowest  : constant Frequency := Minimum_Frequency (Parameters, Interpolation_Time);
            Lowered : Shaper_Parameters := Parameters;
         begin
            case Lowered.Kind is
               when Zero_Vibration          =>
                  Lowered.Zero_Vibration_Frequency := Lowest;

               when Modified_Zero_Vibration =>
                  Lowered.Modified_Zero_Vibration_Frequency := Lowest;

               when Extra_Insensitive       =>
                  Lowered.Extra_Insensitive_Frequency := Lowest;

               when others                  =>
                  raise Program_Error;
            end case;

            T.Assert (Is_Supported (Lowered, Interpolation_Time), "the minimum frequency is supported");

            declare
               Shaper : constant Basic_Shaper := Create (Lowered, Interpolation_Time, 0.0 * mm);
            begin
               --  Minimum_Frequency only bounds the buffer if it uses the delays which Compute_Impulses uses.
               T.Assert
                 (Shaper.Buffer_Size in Maximum_Delay .. Maximum_Delay + 1,
                  "the minimum frequency gives the largest buffer, got" & Shaper.Buffer_Size'Image);
            end;
         end;
      end loop;
   end Test_Lowest_Frequency_Fills_Largest_Buffer;

   procedure Test_Lower_Frequencies_Are_Not_Allocated (T : in out Trendy_Test.Operation'Class);

   procedure Test_Lower_Frequencies_Are_Not_Allocated (T : in out Trendy_Test.Operation'Class) is
   begin
      T.Register;

      --  The lowest configurable frequency, which would need about 1E14 samples for ZV.
      for Parameters of
        Parameters_Array'(Shapers_With_Frequency (1.0E-10 * hertz) & Two_Mode_Shapers_With_Frequency (1.0E-10 * hertz))
      loop
         T.Assert (not Is_Supported (Parameters, Interpolation_Time), "1E-10 Hz is not supported");

         begin
            declare
               Shaper : constant Basic_Shaper := Create (Parameters, Interpolation_Time, 0.0 * mm);
            begin
               T.Fail ("Create should reject an unsupported frequency, got a buffer of" & Shaper.Buffer_Size'Image);
            end;
         exception
            when Constraint_Error =>
               null;
         end;
      end loop;
   end Test_Lower_Frequencies_Are_Not_Allocated;

   procedure Test_Critical_Damping_Is_Not_Supported (T : in out Trendy_Test.Operation'Class);

   procedure Test_Critical_Damping_Is_Not_Supported (T : in out Trendy_Test.Operation'Class) is
      Critical : constant Parameters_Array :=
        [(Kind                         => Zero_Vibration,
          Zero_Vibration_Frequency     => 40.0 * hertz,
          Zero_Vibration_Damping_Ratio => 1.0,
          Zero_Vibration_Deriviatives  => 1),
         (Kind                                  => Modified_Zero_Vibration,
          Modified_Zero_Vibration_Frequency     => 40.0 * hertz,
          Modified_Zero_Vibration_Damping_Ratio => 1.0),
         (Kind                                 => Extra_Insensitive,
          Extra_Insensitive_Frequency          => 40.0 * hertz,
          Extra_Insensitive_Damping_Ratio      => 1.0,
          Extra_Insensitive_Humps              => 1,
          Extra_Insensitive_Residual_Vibration => 0.05),
         (Kind        => Two_Mode,
          First_Mode  =>
            (Kind                                  => Modified_Zero_Vibration,
             Modified_Zero_Vibration_Frequency     => 40.0 * hertz,
             Modified_Zero_Vibration_Damping_Ratio => 0.1),
          Second_Mode =>
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => 70.0 * hertz,
             Zero_Vibration_Damping_Ratio => 1.0,
             Zero_Vibration_Deriviatives  => 0))];
   begin
      T.Register;

      for Parameters of Critical loop
         T.Assert (not Is_Supported (Parameters, Interpolation_Time), "a damping ratio of 1.0 is not supported");

         begin
            declare
               Shaper : constant Basic_Shaper := Create (Parameters, Interpolation_Time, 0.0 * mm);
            begin
               T.Fail ("Create should reject a damping ratio of 1.0, got a buffer of" & Shaper.Buffer_Size'Image);
            end;
         exception
            when Constraint_Error =>
               null;
         end;
      end loop;
   end Test_Critical_Damping_Is_Not_Supported;

   procedure Test_Constant_Input_Is_Exact (T : in out Trendy_Test.Operation'Class);

   procedure Test_Constant_Input_Is_Exact (T : in out Trendy_Test.Operation'Class) is
      Held : constant Length := 0.007 * mm;
   begin
      T.Register;

      --  The weights only sum to about 1, so the weighted sum of a constant need not round back to it. Once every
      --  step which the impulses reach is the same, from the start or after motion, the output is exactly that step.
      for Parameters of
        Parameters_Array'(Shapers_With_Frequency (40.0 * hertz) & Two_Mode_Shapers_With_Frequency (40.0 * hertz))
      loop
         declare
            Still : Basic_Shaper := Create (Parameters, Interpolation_Time, Held);
            Moved : Basic_Shaper := Create (Parameters, Interpolation_Time, 0.0 * mm);
            Label : constant String := Parameters.Kind'Image & " with a buffer of" & Moved.Buffer_Size'Image;
         begin
            for I in 1 .. 10 loop
               T.Assert (Still.Do_Step (Held) = Held, Label & ": a constant start moved");
            end loop;

            for I in 1 .. Moved.Buffer_Size loop
               declare
                  Output : constant Length := Moved.Do_Step (Dimensionless (I mod 17) * 0.123_456_7 * mm);
               begin
                  pragma Unreferenced (Output);
               end;
            end loop;

            for I in 1 .. Moved.Buffer_Size + 10 loop
               declare
                  Output : constant Length := Moved.Do_Step (Held);
               begin
                  T.Assert
                    (I < Moved.Buffer_Size or else Output = Held,
                     Label & ": held step" & I'Image & " gives" & Output'Image);
               end;
            end loop;
         end;
      end loop;
   end Test_Constant_Input_Is_Exact;

   procedure Test_Equal_Impulse_Samples_Are_Exact (T : in out Trendy_Test.Operation'Class);

   procedure Test_Equal_Impulse_Samples_Are_Exact (T : in out Trendy_Test.Operation'Class) is
      Held  : constant Length := 0.007 * mm;
      Cases : constant Parameters_Array :=
        Shapers_With_Frequency (40.0 * hertz)
        & Two_Mode_Shapers_With_Frequency (40.0 * hertz)
        & Shaper_Parameters'
            (Kind                         => Zero_Vibration,
             Zero_Vibration_Frequency     => 40.0 * hertz,
             Zero_Vibration_Damping_Ratio => 0.05,
             Zero_Vibration_Deriviatives  => 0);
      --  The last case sums two samples of 0.007 mm to 0.006999999999999999 mm.
   begin
      T.Register;

      --  One different step leaves the buffer unequal for a whole buffer length, but it only reaches an output whose
      --  impulses land on it. Every other output sees the held step at every impulse, so it is exactly the held step.
      for Parameters of Cases loop
         declare
            Shaper : Basic_Shaper := Create (Parameters, Interpolation_Time, Held);
            Label  : constant String :=
              Parameters.Kind'Image
              & " with"
              & Shaper.Impulse_Count'Image
              & " impulses and a buffer of"
              & Shaper.Buffer_Size'Image;
         begin
            declare
               Output : constant Length := Shaper.Do_Step (0.123_456_7 * mm);
            begin
               pragma Unreferenced (Output);
            end;

            for I in 1 .. Shaper.Buffer_Size + 10 loop
               declare
                  Output : constant Length := Shaper.Do_Step (Held);
               begin
                  T.Assert
                    ((for some Impulse of Shaper.Impulses => Impulse.Output_Delay = I) or else Output = Held,
                     Label & ": held step" & I'Image & " is off by" & Length'Image (Output - Held));
               end;
            end loop;
         end;
      end loop;
   end Test_Equal_Impulse_Samples_Are_Exact;

   procedure Test_Zero_Residual_Vibration_Is_Zero_Vibration (T : in out Trendy_Test.Operation'Class);

   procedure Test_Zero_Residual_Vibration_Is_Zero_Vibration (T : in out Trendy_Test.Operation'Class) is
      Damping_Ratios : constant array (1 .. 2) of Shaper_Damping_Ratio := [0.1, 0.999];
      Vibrations     : constant array (1 .. 2) of Residual_Vibration_Level := [0.0, 1.0E-200];
      --  1E-200 squared underflows to 0.
   begin
      T.Register;

      --  With no residual vibration allowed, an EI shaper with N humps is the ZV shaper with N derivatives.
      for Damping_Ratio of Damping_Ratios loop
         for Vibration of Vibrations loop
            for Humps in Extra_Insensitive_Humps_Count loop
               declare
                  Parameters : constant Shaper_Parameters :=
                    (Kind                                 => Extra_Insensitive,
                     Extra_Insensitive_Frequency          => 40.0 * hertz,
                     Extra_Insensitive_Damping_Ratio      => Damping_Ratio,
                     Extra_Insensitive_Humps              => Humps,
                     Extra_Insensitive_Residual_Vibration => Vibration);
                  Expected   : constant Impulses_Array :=
                    Compute_Impulses
                      ((Kind                         => Zero_Vibration,
                        Zero_Vibration_Frequency     => 40.0 * hertz,
                        Zero_Vibration_Damping_Ratio => Damping_Ratio,
                        Zero_Vibration_Deriviatives  => Zero_Vibration_Deriviatives_Count (Humps)),
                       Interpolation_Time);
                  Label      : constant String :=
                    Humps'Image & " humps, damping" & Damping_Ratio'Image & ", vibration" & Vibration'Image;
               begin
                  T.Assert (Is_Supported (Parameters, Interpolation_Time), Label & ": not supported");

                  declare
                     Shaper : Basic_Shaper := Create (Parameters, Interpolation_Time, 0.0 * mm);
                  begin
                     T.Assert (Shaper.Impulses'Length = Expected'Length, Label & ": wrong impulse count");

                     for I in Expected'Range loop
                        T.Assert
                          (Shaper.Impulses (I).Output_Delay = Expected (I).Output_Delay
                           and then abs (Shaper.Impulses (I).Output_Ratio - Expected (I).Output_Ratio) < 1.0E-12,
                           Label & ": impulse" & I'Image & " is" & Shaper.Impulses (I)'Image & ", expected"
                           & Expected (I)'Image);
                     end loop;

                     T.Assert (Shaper.Do_Step (1.0 * mm) in 0.0 * mm .. 1.0 * mm, Label & ": step out of range");
                  end;
               end;
            end loop;
         end loop;
      end loop;
   end Test_Zero_Residual_Vibration_Is_Zero_Vibration;

   function Residual_Vibration
     (Shaper : Basic_Shaper; Natural_Frequency : Frequency; Damping_Ratio : Shaper_Damping_Ratio) return Dimensionless;
   --  Return the amplitude of the vibration which Shaper leaves in a mode with Natural_Frequency and Damping_Ratio
   --  after its last impulse, as a fraction of the vibration which a single impulse leaves. This is the residual
   --  vibration expression of https://doi.org/10.1115/1.2894142, with each impulse decayed up to the last one rather
   --  than grown from the first so that nothing overflows.

   function Residual_Vibration
     (Shaper : Basic_Shaper; Natural_Frequency : Frequency; Damping_Ratio : Shaper_Damping_Ratio) return Dimensionless
   is
      Omega        : constant Frequency := 2.0 * Ada.Numerics.Pi * Natural_Frequency;
      Damped_Omega : constant Frequency := Omega * (1.0 - Damping_Ratio**2)**0.5;
      Last_Time    : constant Time :=
        Dimensionless (Shaper.Impulses (Shaper.Impulses'Last).Output_Delay) * Interpolation_Time;
      Cosines      : Dimensionless := 0.0;
      Sines        : Dimensionless := 0.0;
   begin
      for I of Shaper.Impulses loop
         declare
            Impulse_Time : constant Time := Dimensionless (I.Output_Delay) * Interpolation_Time;
            Decayed      : constant Dimensionless :=
              I.Output_Ratio * Dimensionless_Math.Exp (-Damping_Ratio * Omega * (Last_Time - Impulse_Time));
         begin
            Cosines := Cosines + Decayed * Dimensionless_Math.Cos (Damped_Omega * Impulse_Time);
            Sines := Sines + Decayed * Dimensionless_Math.Sin (Damped_Omega * Impulse_Time);
         end;
      end loop;

      return (Cosines**2 + Sines**2)**0.5;
   end Residual_Vibration;

   function Whole_Period_Frequency
     (Damping_Ratio : Shaper_Damping_Ratio; Period_Cycles : Dimensionless := 8_000.0) return Frequency
   is (1.0 / (Period_Cycles * Interpolation_Time * (1.0 - Damping_Ratio**2)**0.5));
   --  Return the natural frequency whose damped period is Period_Cycles interpolation cycles. With a multiple of 8,
   --  every impulse of the ZV and MZV shapers, at multiples of 1/8 of a period, falls on a whole cycle and none is
   --  moved by rounding.

   procedure Test_Zero_Vibration_At_Shaper_Frequency (T : in out Trendy_Test.Operation'Class);

   procedure Test_Zero_Vibration_At_Shaper_Frequency (T : in out Trendy_Test.Operation'Class) is
      Damping_Ratios : constant array (1 .. 4) of Shaper_Damping_Ratio := [0.0, 0.1, 0.5, 0.9];
   begin
      T.Register;

      --  ZV, its derivative forms and MZV leave no vibration at all at the frequency and damping ratio they are set
      --  to, damping included, as long as rounding does not move their impulses.
      for Damping_Ratio of Damping_Ratios loop
         declare
            Natural_Frequency : constant Frequency := Whole_Period_Frequency (Damping_Ratio);
            Cases             : Parameters_Array (1 .. 5);
         begin
            for Derivatives in Zero_Vibration_Deriviatives_Count loop
               Cases (Integer (Derivatives) + 1) :=
                 (Kind                         => Zero_Vibration,
                  Zero_Vibration_Frequency     => Natural_Frequency,
                  Zero_Vibration_Damping_Ratio => Damping_Ratio,
                  Zero_Vibration_Deriviatives  => Derivatives);
            end loop;

            Cases (5) :=
              (Kind                                  => Modified_Zero_Vibration,
               Modified_Zero_Vibration_Frequency     => Natural_Frequency,
               Modified_Zero_Vibration_Damping_Ratio => Damping_Ratio);

            for Parameters of Cases loop
               declare
                  Shaper   : constant Basic_Shaper := Create (Parameters, Interpolation_Time, 0.0 * mm);
                  Residual : constant Dimensionless := Residual_Vibration (Shaper, Natural_Frequency, Damping_Ratio);
               begin
                  T.Assert
                    (Residual < 1.0E-9,
                     Parameters.Kind'Image
                     & " with"
                     & Shaper.Impulse_Count'Image
                     & " impulses and damping"
                     & Damping_Ratio'Image
                     & " leaves a residual vibration of"
                     & Residual'Image);
               end;
            end loop;
         end;
      end loop;
   end Test_Zero_Vibration_At_Shaper_Frequency;

   procedure Test_Modified_Zero_Vibration_Impulses (T : in out Trendy_Test.Operation'Class);

   procedure Test_Modified_Zero_Vibration_Impulses (T : in out Trendy_Test.Operation'Class) is
      Shaper   : constant Basic_Shaper :=
        Create
          ((Kind                                  => Modified_Zero_Vibration,
            Modified_Zero_Vibration_Frequency     => Whole_Period_Frequency (0.0),
            Modified_Zero_Vibration_Damping_Ratio => 0.0),
           Interpolation_Time,
           0.0 * mm);
      Outer    : constant Dimensionless := 1.0 - 1.0 / 2.0**0.5;
      Expected : constant Impulses_Array :=
        [(Output_Delay => 0, Output_Ratio => Outer),
         (Output_Delay => 3_000, Output_Ratio => 2.0**0.5 - 1.0),
         (Output_Delay => 6_000, Output_Ratio => Outer)];
      --  Klipper's undamped MZV shaper: three impulses 3/8 of a period apart.
   begin
      T.Register;

      T.Assert (Shaper.Impulses'Length = Expected'Length, "MZV has three impulses");

      for I in Expected'Range loop
         T.Assert
           (Shaper.Impulses (I).Output_Delay = Expected (I).Output_Delay
            and then abs (Shaper.Impulses (I).Output_Ratio - Expected (I).Output_Ratio) < 1.0E-12,
            "impulse" & I'Image & " is" & Shaper.Impulses (I)'Image & ", expected" & Expected (I)'Image);
      end loop;
   end Test_Modified_Zero_Vibration_Impulses;

   procedure Test_Modified_Zero_Vibration_Is_Between_ZV_And_ZVD (T : in out Trendy_Test.Operation'Class);

   procedure Test_Modified_Zero_Vibration_Is_Between_ZV_And_ZVD (T : in out Trendy_Test.Operation'Class) is
      Damping_Ratios : constant array (1 .. 2) of Shaper_Damping_Ratio := [0.0, 0.1];
      Errors         : constant array (1 .. 4) of Dimensionless := [0.8, 0.9, 1.1, 1.2];
      --  Ratios of the actual natural frequency to the one the shapers are set to.
      Set_Frequency  : constant Frequency := 40.0 * hertz;
   begin
      T.Register;

      --  MZV is shorter than ZVD, so it rounds corners less, and longer than ZV, so it leaves less vibration when the
      --  frequency it is set to is wrong.
      for Damping_Ratio of Damping_Ratios loop
         declare
            ZV  : constant Basic_Shaper :=
              Create
                ((Kind                         => Zero_Vibration,
                  Zero_Vibration_Frequency     => Set_Frequency,
                  Zero_Vibration_Damping_Ratio => Damping_Ratio,
                  Zero_Vibration_Deriviatives  => 0),
                 Interpolation_Time,
                 0.0 * mm);
            MZV : constant Basic_Shaper :=
              Create
                ((Kind                                  => Modified_Zero_Vibration,
                  Modified_Zero_Vibration_Frequency     => Set_Frequency,
                  Modified_Zero_Vibration_Damping_Ratio => Damping_Ratio),
                 Interpolation_Time,
                 0.0 * mm);
            ZVD : constant Basic_Shaper :=
              Create
                ((Kind                         => Zero_Vibration,
                  Zero_Vibration_Frequency     => Set_Frequency,
                  Zero_Vibration_Damping_Ratio => Damping_Ratio,
                  Zero_Vibration_Deriviatives  => 1),
                 Interpolation_Time,
                 0.0 * mm);
         begin
            T.Assert
              (ZV.Impulses (ZV.Impulses'Last).Output_Delay < MZV.Impulses (MZV.Impulses'Last).Output_Delay
               and then MZV.Impulses (MZV.Impulses'Last).Output_Delay < ZVD.Impulses (ZVD.Impulses'Last).Output_Delay,
               "MZV is longer than ZV and shorter than ZVD");

            for Error of Errors loop
               declare
                  Actual       : constant Frequency := Error * Set_Frequency;
                  ZV_Residual  : constant Dimensionless := Residual_Vibration (ZV, Actual, Damping_Ratio);
                  MZV_Residual : constant Dimensionless := Residual_Vibration (MZV, Actual, Damping_Ratio);
                  ZVD_Residual : constant Dimensionless := Residual_Vibration (ZVD, Actual, Damping_Ratio);
               begin
                  T.Assert
                    (ZV_Residual > MZV_Residual and then MZV_Residual > ZVD_Residual,
                     "at"
                     & Error'Image
                     & " times the frequency with damping"
                     & Damping_Ratio'Image
                     & ", ZV, MZV and ZVD leave"
                     & ZV_Residual'Image
                     & ","
                     & MZV_Residual'Image
                     & " and"
                     & ZVD_Residual'Image);
               end;
            end loop;
         end;
      end loop;
   end Test_Modified_Zero_Vibration_Is_Between_ZV_And_ZVD;

   function With_Frequency (Mode : Single_Mode_Parameters; Value : Frequency) return Single_Mode_Parameters;
   --  Return Mode at Value.

   function With_Frequency (Mode : Single_Mode_Parameters; Value : Frequency) return Single_Mode_Parameters is
      Result : Single_Mode_Parameters := Mode;
   begin
      --  Assignments rather than delta aggregates, which Libadalang cannot resolve for dimension_check.
      case Result.Kind is
         when Zero_Vibration          =>
            Result.Zero_Vibration_Frequency := Value;

         when Modified_Zero_Vibration =>
            Result.Modified_Zero_Vibration_Frequency := Value;

         when Extra_Insensitive       =>
            Result.Extra_Insensitive_Frequency := Value;
      end case;

      return Result;
   end With_Frequency;

   procedure Test_Equal_Zero_Vibration_Modes_Are_ZVD (T : in out Trendy_Test.Operation'Class);

   procedure Test_Equal_Zero_Vibration_Modes_Are_ZVD (T : in out Trendy_Test.Operation'Class) is
      Damping_Ratios : constant array (1 .. 4) of Shaper_Damping_Ratio := [0.0, 0.1, 0.5, 0.9];
   begin
      T.Register;

      --  ZVD is ZV convolved with itself, so two equal ZV modes, whose middle products share a delay, give the ZVD
      --  impulses. The damped period is a whole number of cycles so that the last delay of ZVD is twice that of ZV.
      for Damping_Ratio of Damping_Ratios loop
         declare
            ZV       : constant Single_Mode_Parameters :=
              (Kind                         => Zero_Vibration,
               Zero_Vibration_Frequency     => Whole_Period_Frequency (Damping_Ratio),
               Zero_Vibration_Damping_Ratio => Damping_Ratio,
               Zero_Vibration_Deriviatives  => 0);
            ZVD      : constant Single_Mode_Parameters := (ZV with delta Zero_Vibration_Deriviatives => 1);
            Shaper   : constant Basic_Shaper :=
              Create ((Kind => Two_Mode, First_Mode => ZV, Second_Mode => ZV), Interpolation_Time, 0.0 * mm);
            Expected : constant Impulses_Array := Compute_Impulses (To_Shaper_Parameters (ZVD), Interpolation_Time);
            Label    : constant String := "damping" & Damping_Ratio'Image;
         begin
            if Shaper.Impulses'Length /= Expected'Length then
               T.Fail (Label & ": got" & Integer'Image (Shaper.Impulses'Length) & " impulses");
            else
               for I in Expected'Range loop
                  T.Assert
                    (Shaper.Impulses (I).Output_Delay = Expected (I).Output_Delay
                     and then abs (Shaper.Impulses (I).Output_Ratio - Expected (I).Output_Ratio) < 1.0E-12,
                     Label
                     & ": impulse"
                     & I'Image
                     & " is"
                     & Shaper.Impulses (I)'Image
                     & ", expected"
                     & Expected (I)'Image);
               end loop;
            end if;
         end;
      end loop;
   end Test_Equal_Zero_Vibration_Modes_Are_ZVD;

   procedure Test_Two_Mode_Cancels_Both_Modes (T : in out Trendy_Test.Operation'Class);

   procedure Test_Two_Mode_Cancels_Both_Modes (T : in out Trendy_Test.Operation'Class) is
      Damping_Ratios : constant array (1 .. 2) of Shaper_Damping_Ratio := [0.0, 0.1];
   begin
      T.Register;

      --  Each mode alone leaves no vibration at its own frequency, and so neither does their convolution. Both damped
      --  periods are multiples of 8 cycles, so that rounding moves no impulse.
      for Damping_Ratio of Damping_Ratios loop
         declare
            Low   : constant Frequency := Whole_Period_Frequency (Damping_Ratio, Period_Cycles => 8_000.0);
            High  : constant Frequency := Whole_Period_Frequency (Damping_Ratio, Period_Cycles => 6_000.0);
            Cases : constant Parameters_Array :=
              [(Kind        => Two_Mode,
                First_Mode  =>
                  (Kind                                  => Modified_Zero_Vibration,
                   Modified_Zero_Vibration_Frequency     => Low,
                   Modified_Zero_Vibration_Damping_Ratio => Damping_Ratio),
                Second_Mode =>
                  (Kind                         => Zero_Vibration,
                   Zero_Vibration_Frequency     => High,
                   Zero_Vibration_Damping_Ratio => Damping_Ratio,
                   Zero_Vibration_Deriviatives  => 0)),
               (Kind        => Two_Mode,
                First_Mode  =>
                  (Kind                         => Zero_Vibration,
                   Zero_Vibration_Frequency     => Low,
                   Zero_Vibration_Damping_Ratio => Damping_Ratio,
                   Zero_Vibration_Deriviatives  => 1),
                Second_Mode =>
                  (Kind                                  => Modified_Zero_Vibration,
                   Modified_Zero_Vibration_Frequency     => High,
                   Modified_Zero_Vibration_Damping_Ratio => Damping_Ratio)),
               (Kind        => Two_Mode,
                First_Mode  =>
                  (Kind                         => Zero_Vibration,
                   Zero_Vibration_Frequency     => High,
                   Zero_Vibration_Damping_Ratio => Damping_Ratio,
                   Zero_Vibration_Deriviatives  => 2),
                Second_Mode =>
                  (Kind                         => Zero_Vibration,
                   Zero_Vibration_Frequency     => Low,
                   Zero_Vibration_Damping_Ratio => Damping_Ratio,
                   Zero_Vibration_Deriviatives  => 0))];
         begin
            for I in Cases'Range loop
               declare
                  Shaper  : constant Basic_Shaper := Create (Cases (I), Interpolation_Time, 0.0 * mm);
                  At_Low  : constant Dimensionless := Residual_Vibration (Shaper, Low, Damping_Ratio);
                  At_High : constant Dimensionless := Residual_Vibration (Shaper, High, Damping_Ratio);
               begin
                  T.Assert
                    (At_Low < 1.0E-9 and then At_High < 1.0E-9,
                     "case"
                     & I'Image
                     & " with damping"
                     & Damping_Ratio'Image
                     & " leaves"
                     & At_Low'Image
                     & " and"
                     & At_High'Image);
               end;
            end loop;
         end;
      end loop;
   end Test_Two_Mode_Cancels_Both_Modes;

   procedure Test_Two_Mode_Residual_Is_Product (T : in out Trendy_Test.Operation'Class);

   procedure Test_Two_Mode_Residual_Is_Product (T : in out Trendy_Test.Operation'Class) is
      Cases       : constant Parameters_Array := Two_Mode_Shapers_With_Frequency (40.0 * hertz);
      Frequencies : constant array (1 .. 5) of Frequency :=
        [25.0 * hertz, 40.0 * hertz, 47.5 * hertz, 61.3 * hertz, 90.0 * hertz];
   begin
      T.Register;

      --  The residual vibration of a convolution is the product of the residual vibrations of its two shapers at
      --  every frequency, including where neither is zero and for EI, which only reduces vibration at its own.
      for I in Cases'Range loop
         declare
            Combined : constant Basic_Shaper := Create (Cases (I), Interpolation_Time, 0.0 * mm);
            First    : constant Basic_Shaper :=
              Create (To_Shaper_Parameters (Cases (I).First_Mode), Interpolation_Time, 0.0 * mm);
            Second   : constant Basic_Shaper :=
              Create (To_Shaper_Parameters (Cases (I).Second_Mode), Interpolation_Time, 0.0 * mm);
         begin
            for Natural_Frequency of Frequencies loop
               declare
                  Expected : constant Dimensionless :=
                    Residual_Vibration (First, Natural_Frequency, 0.1)
                    * Residual_Vibration (Second, Natural_Frequency, 0.1);
                  Actual   : constant Dimensionless := Residual_Vibration (Combined, Natural_Frequency, 0.1);
               begin
                  T.Assert
                    (abs (Actual - Expected) < 1.0E-12,
                     "case"
                     & I'Image
                     & " at"
                     & Dimensionless'Image (Natural_Frequency / hertz)
                     & " Hz leaves"
                     & Actual'Image
                     & ", expected"
                     & Expected'Image);
               end;
            end loop;
         end;
      end loop;
   end Test_Two_Mode_Residual_Is_Product;

   procedure Test_Two_Mode_Delay_Limit (T : in out Trendy_Test.Operation'Class);

   procedure Test_Two_Mode_Delay_Limit (T : in out Trendy_Test.Operation'Class) is
      Modes : constant array (1 .. 3) of Single_Mode_Parameters :=
        [(Kind                         => Zero_Vibration,
          Zero_Vibration_Frequency     => 1.0 * hertz,
          Zero_Vibration_Damping_Ratio => 0.1,
          Zero_Vibration_Deriviatives  => 3),
         (Kind                                  => Modified_Zero_Vibration,
          Modified_Zero_Vibration_Frequency     => 1.0 * hertz,
          Modified_Zero_Vibration_Damping_Ratio => 0.999),
         (Kind                                 => Extra_Insensitive,
          Extra_Insensitive_Frequency          => 1.0 * hertz,
          Extra_Insensitive_Damping_Ratio      => 0.1,
          Extra_Insensitive_Humps              => 3,
          Extra_Insensitive_Residual_Vibration => 0.05)];
      --  The frequencies are replaced.
   begin
      T.Register;

      --  Each mode may delay its last impulse by half of Maximum_Delay, so the convolution of two modes at their
      --  minimum frequencies fills the largest buffer. The minimum of a single shaper fits alone but not as a mode.
      for First of Modes loop
         for Second of Modes loop
            declare
               First_Lowest  : constant Single_Mode_Parameters :=
                 With_Frequency (First, Minimum_Two_Mode_Frequency (First, Interpolation_Time));
               Second_Lowest : constant Single_Mode_Parameters :=
                 With_Frequency (Second, Minimum_Two_Mode_Frequency (Second, Interpolation_Time));
               Lowest        : constant Shaper_Parameters :=
                 (Kind => Two_Mode, First_Mode => First_Lowest, Second_Mode => Second_Lowest);
               Too_Low       : constant Shaper_Parameters :=
                 (Kind        => Two_Mode,
                  First_Mode  =>
                    With_Frequency (First, Minimum_Frequency (To_Shaper_Parameters (First), Interpolation_Time)),
                  Second_Mode => Second_Lowest);
               Label         : constant String := First.Kind'Image & " and " & Second.Kind'Image;
            begin
               T.Assert (Is_Supported (Lowest, Interpolation_Time), Label & ": the minimum frequencies are supported");
               T.Assert
                 (Is_Supported (To_Shaper_Parameters (Too_Low.First_Mode), Interpolation_Time)
                  and then not Is_Supported (Too_Low, Interpolation_Time),
                  Label & ": the single-shaper minimum is supported alone but not as a mode");

               declare
                  Shaper : constant Basic_Shaper := Create (Lowest, Interpolation_Time, 0.0 * mm);
               begin
                  T.Assert
                    (Shaper.Buffer_Size in Maximum_Delay .. Maximum_Delay + 1,
                     Label & ": the minimum frequencies give the largest buffer, got" & Shaper.Buffer_Size'Image);
               end;
            end;
         end loop;
      end loop;
   end Test_Two_Mode_Delay_Limit;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Lowest_Frequency_Fills_Largest_Buffer'Unrestricted_Access,
        Test_Lower_Frequencies_Are_Not_Allocated'Unrestricted_Access,
        Test_Critical_Damping_Is_Not_Supported'Unrestricted_Access,
        Test_Constant_Input_Is_Exact'Unrestricted_Access,
        Test_Equal_Impulse_Samples_Are_Exact'Unrestricted_Access,
        Test_Zero_Residual_Vibration_Is_Zero_Vibration'Unrestricted_Access,
        Test_Zero_Vibration_At_Shaper_Frequency'Unrestricted_Access,
        Test_Modified_Zero_Vibration_Impulses'Unrestricted_Access,
        Test_Modified_Zero_Vibration_Is_Between_ZV_And_ZVD'Unrestricted_Access,
        Test_Equal_Zero_Vibration_Modes_Are_ZVD'Unrestricted_Access,
        Test_Two_Mode_Cancels_Both_Modes'Unrestricted_Access,
        Test_Two_Mode_Residual_Is_Product'Unrestricted_Access,
        Test_Two_Mode_Delay_Limit'Unrestricted_Access]);

end Prunt.Input_Shapers.Basic_Shapers.Test;
