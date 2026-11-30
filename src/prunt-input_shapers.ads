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

package Prunt.Input_Shapers is

   type Cycle_Count is range -2**63 + 1 .. 2**63 - 1;

   subtype Shaper_Damping_Ratio is Dimensionless range 0.0 .. 1.0 with Annotate => (Prunt_Config, Unit, "", "×");
   subtype Residual_Vibration_Level is Dimensionless range 0.0 .. 1.0 with Annotate => (Prunt_Config, Unit, "", "×");

   type Zero_Vibration_Deriviatives_Count is range 0 .. 3 with Annotate => (Prunt_Config, User_Config);
   type Extra_Insensitive_Humps_Count is range 1 .. 3 with Annotate => (Prunt_Config, User_Config);

   type Shaper_Kind is
     (No_Shaper, Zero_Vibration, Modified_Zero_Vibration, Extra_Insensitive, Two_Mode, Pressure_Advance);

   subtype Single_Mode_Shaper_Kind is Shaper_Kind range Zero_Vibration .. Extra_Insensitive;
   --  The shapers which cancel the vibration of one mode, and which a Two_Mode shaper combines.

   type Single_Mode_Parameters (Kind : Single_Mode_Shaper_Kind := Zero_Vibration) is record
      --  The components of the Shaper_Parameters of the same kind, which cannot hold its own type for Two_Mode.
      case Kind is
         when Zero_Vibration =>
            Zero_Vibration_Frequency     : Frequency;
            Zero_Vibration_Damping_Ratio : Shaper_Damping_Ratio;
            Zero_Vibration_Deriviatives  : Zero_Vibration_Deriviatives_Count;

         when Modified_Zero_Vibration =>
            Modified_Zero_Vibration_Frequency     : Frequency;
            Modified_Zero_Vibration_Damping_Ratio : Shaper_Damping_Ratio;

         when Extra_Insensitive =>
            Extra_Insensitive_Frequency          : Frequency;
            Extra_Insensitive_Damping_Ratio      : Shaper_Damping_Ratio;
            Extra_Insensitive_Humps              : Extra_Insensitive_Humps_Count;
            Extra_Insensitive_Residual_Vibration : Residual_Vibration_Level;
      end case;
   end record;

   function Mode_Frequency (Mode : Single_Mode_Parameters) return Frequency
   is (case Mode.Kind is
         when Zero_Vibration          => Mode.Zero_Vibration_Frequency,
         when Modified_Zero_Vibration => Mode.Modified_Zero_Vibration_Frequency,
         when Extra_Insensitive       => Mode.Extra_Insensitive_Frequency);

   function Mode_Damping_Ratio (Mode : Single_Mode_Parameters) return Shaper_Damping_Ratio
   is (case Mode.Kind is
         when Zero_Vibration          => Mode.Zero_Vibration_Damping_Ratio,
         when Modified_Zero_Vibration => Mode.Modified_Zero_Vibration_Damping_Ratio,
         when Extra_Insensitive       => Mode.Extra_Insensitive_Damping_Ratio);

   type Shaper_Parameters (Kind : Shaper_Kind := No_Shaper) is record
      case Kind is
         when No_Shaper =>
            null;

         when Zero_Vibration =>
            Zero_Vibration_Frequency     : Frequency;
            Zero_Vibration_Damping_Ratio : Shaper_Damping_Ratio;
            Zero_Vibration_Deriviatives  : Zero_Vibration_Deriviatives_Count;

         when Modified_Zero_Vibration =>
            Modified_Zero_Vibration_Frequency     : Frequency;
            Modified_Zero_Vibration_Damping_Ratio : Shaper_Damping_Ratio;

         when Extra_Insensitive =>
            Extra_Insensitive_Frequency          : Frequency;
            Extra_Insensitive_Damping_Ratio      : Shaper_Damping_Ratio;
            Extra_Insensitive_Humps              : Extra_Insensitive_Humps_Count;
            Extra_Insensitive_Residual_Vibration : Residual_Vibration_Level;

         when Two_Mode =>
            First_Mode  : Single_Mode_Parameters;
            Second_Mode : Single_Mode_Parameters;
            --  The shaper which cancels both modes is the convolution of the shapers of each.

         when Pressure_Advance =>
            Pressure_Advance_Time                   : Time;
            Pressure_Advance_Smooth_Time            : Time;
            Pressure_Advance_Smooth_Added_Part_Only : Boolean;
            Pressure_Advance_Smooth_Levels          : Positive;
      end case;
   end record;

   function To_Shaper_Parameters (Mode : Single_Mode_Parameters) return Shaper_Parameters
   is (case Mode.Kind is
         when Zero_Vibration          =>
           (Kind                         => Zero_Vibration,
            Zero_Vibration_Frequency     => Mode.Zero_Vibration_Frequency,
            Zero_Vibration_Damping_Ratio => Mode.Zero_Vibration_Damping_Ratio,
            Zero_Vibration_Deriviatives  => Mode.Zero_Vibration_Deriviatives),
         when Modified_Zero_Vibration =>
           (Kind                                  => Modified_Zero_Vibration,
            Modified_Zero_Vibration_Frequency     => Mode.Modified_Zero_Vibration_Frequency,
            Modified_Zero_Vibration_Damping_Ratio => Mode.Modified_Zero_Vibration_Damping_Ratio),
         when Extra_Insensitive       =>
           (Kind                                 => Extra_Insensitive,
            Extra_Insensitive_Frequency          => Mode.Extra_Insensitive_Frequency,
            Extra_Insensitive_Damping_Ratio      => Mode.Extra_Insensitive_Damping_Ratio,
            Extra_Insensitive_Humps              => Mode.Extra_Insensitive_Humps,
            Extra_Insensitive_Residual_Vibration => Mode.Extra_Insensitive_Residual_Vibration));
   --  Return the shaper which cancels Mode alone.

   function To_Single_Mode_Parameters (Parameters : Shaper_Parameters) return Single_Mode_Parameters
   is (case Parameters.Kind is
         when Zero_Vibration          =>
           (Kind                         => Zero_Vibration,
            Zero_Vibration_Frequency     => Parameters.Zero_Vibration_Frequency,
            Zero_Vibration_Damping_Ratio => Parameters.Zero_Vibration_Damping_Ratio,
            Zero_Vibration_Deriviatives  => Parameters.Zero_Vibration_Deriviatives),
         when Modified_Zero_Vibration =>
           (Kind                                  => Modified_Zero_Vibration,
            Modified_Zero_Vibration_Frequency     => Parameters.Modified_Zero_Vibration_Frequency,
            Modified_Zero_Vibration_Damping_Ratio => Parameters.Modified_Zero_Vibration_Damping_Ratio),
         when Extra_Insensitive       =>
           (Kind                                 => Extra_Insensitive,
            Extra_Insensitive_Frequency          => Parameters.Extra_Insensitive_Frequency,
            Extra_Insensitive_Damping_Ratio      => Parameters.Extra_Insensitive_Damping_Ratio,
            Extra_Insensitive_Humps              => Parameters.Extra_Insensitive_Humps,
            Extra_Insensitive_Residual_Vibration => Parameters.Extra_Insensitive_Residual_Vibration),
         when others                  =>
           raise Constraint_Error with "Only a single-mode shaper converts to Single_Mode_Parameters.")
   with Pre => Parameters.Kind in Single_Mode_Shaper_Kind;
   --  Return the mode which the single-mode shaper Parameters cancels.

   type Axial_Shaper_Parameters is array (Axis_Name) of Shaper_Parameters;

end Prunt.Input_Shapers;
