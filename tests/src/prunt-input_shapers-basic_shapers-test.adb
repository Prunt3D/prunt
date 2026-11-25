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

package body Prunt.Input_Shapers.Basic_Shapers.Test is

   pragma Extensions_Allowed (On);

   Interpolation_Time : constant Time := 0.000_05 * s;
   --  The simulator's interpolation interval.

   type Parameters_Array is array (Positive range <>) of Shaper_Parameters;

   function Shapers_With_Frequency (Value : Frequency) return Parameters_Array;
   --  Return every ZV and EI shaper, each at Value, with a typical and the highest configurable damping ratio.

   function Shapers_With_Frequency (Value : Frequency) return Parameters_Array is
      Damping_Ratios : constant array (1 .. 2) of Shaper_Damping_Ratio := [0.1, 0.999];
      Result         : Parameters_Array (1 .. 14);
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
               when Zero_Vibration    =>
                  Lowered.Zero_Vibration_Frequency := Lowest;

               when Extra_Insensitive =>
                  Lowered.Extra_Insensitive_Frequency := Lowest;

               when others            =>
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
      for Parameters of Shapers_With_Frequency (1.0E-10 * hertz) loop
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
         (Kind                                 => Extra_Insensitive,
          Extra_Insensitive_Frequency          => 40.0 * hertz,
          Extra_Insensitive_Damping_Ratio      => 1.0,
          Extra_Insensitive_Humps              => 1,
          Extra_Insensitive_Residual_Vibration => 0.05)];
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
      for Parameters of Shapers_With_Frequency (40.0 * hertz) loop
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

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Lowest_Frequency_Fills_Largest_Buffer'Unrestricted_Access,
        Test_Lower_Frequencies_Are_Not_Allocated'Unrestricted_Access,
        Test_Critical_Damping_Is_Not_Supported'Unrestricted_Access,
        Test_Constant_Input_Is_Exact'Unrestricted_Access,
        Test_Equal_Impulse_Samples_Are_Exact'Unrestricted_Access,
        Test_Zero_Residual_Vibration_Is_Zero_Vibration'Unrestricted_Access]);

end Prunt.Input_Shapers.Basic_Shapers.Test;
