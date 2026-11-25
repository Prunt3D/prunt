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

with Ada.Numerics;
with Ada.Numerics.Generic_Elementary_Functions;
with VSS.Strings; use VSS.Strings;
with VSS.Strings.Conversions;

package Prunt is

   pragma Preelaborate (Prunt);

   type Motor_Hardware_Kind is (Basic_Motor_Kind, TMC2240_UART_Kind);

   type Command_Index is range 0 .. 2**63 - 2;

   type Loop_Move_Count is range 0 .. 2**31 - 1;

   type Planner_Corner_ID is range 0 .. 2**63 - 2;

   type Gcode_Command_ID is range 0 .. 2**63 - 2;
   --  Identifies an interactively submitted G-code command. Zero is reserved for the absence of an interactive
   --  command.

   type Gcode_Command_Update_Kind is (Running, Output, Completed, Cancelled, Failed);
   --  Updates published to web clients for interactively submitted G-code commands.

   type Pin_State is (High_State, Low_State);

   --  The physical dimensions of the types below are declared with Dimension_Check annotations and checked by
   --  dimension_check (see dimension_check/README.md), not by the compiler. A root is written with a real exponent,
   --  as in Area_Value ** 0.5 or Volume_Value ** (1.0 / 3.0), which calls the "**" declared below; dimension_check
   --  evaluates the exponent exactly and requires it to be static when the base has dimensions.
   type Dimensioned_Float is new Long_Float
   with
     Annotate => (Dimension_Check, Dimension_System, "Millimeter", "Second", "Celsius", "Amp", "Gram"),
     Annotate => (Prunt_Config, User_Config);

   package Dimensioned_Float_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensioned_Float);

   function "**" (Left, Right : Dimensioned_Float'Base) return Dimensioned_Float'Base
   with Annotate => (Dimension_Check, Power);
   pragma Machine_Attribute ("**", "noipa");
   --  Return Left raised to the real power Right, as Dimensioned_Float_Math."**" does. dimension_check gives the
   --  result the dimensions of Left multiplied by the value of Right. GCC can neither evaluate a call of it at
   --  compile time nor vectorize it, so equal arguments give equal results wherever it is called. See
   --  docs/floating_point.md.

   subtype Length is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Millimeter", 1), Annotate => (Prunt_Config, Unit, "mm");

   subtype Time is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Second", 1), Annotate => (Prunt_Config, Unit, "s");

   subtype Temperature is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Celsius", 1), Annotate => (Prunt_Config, Unit, "celsius", "°C");

   subtype Angle is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension), Annotate => (Prunt_Config, Unit, "deg", "°");

   subtype Dimensionless is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension), Annotate => (Prunt_Config, Unit, "", "×");

   subtype Voltage is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -3, "Amp", -1),
     Annotate => (Prunt_Config, Unit, "volt", "V");

   subtype Current is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Amp", 1), Annotate => (Prunt_Config, Unit, "amp", "A");

   subtype Mass is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Gram", 1), Annotate => (Prunt_Config, Unit, "gram", "g");

   subtype Resistance is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -3, "Amp", -2),
     Annotate => (Prunt_Config, Unit, "ohm", "Ω");

   subtype Power is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -3),
     Annotate => (Prunt_Config, Unit, "watt", "W");

   subtype Frequency is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Second", -1), Annotate => (Prunt_Config, Unit, "hertz", "Hz");

   subtype Energy is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -2),
     Annotate => (Prunt_Config, Unit, "joule", "J");

   subtype Inductance is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -2, "Amp", -2),
     Annotate => (Prunt_Config, Unit, "millihenry", "mH");

   subtype PWM_Scale is Dimensionless range 0.0 .. 1.0 with Annotate => (Prunt_Config, Unit, "", "×");

   subtype Cruise_Ratio is Dimensionless range 0.03 .. 0.97;

   type Dimensionless_Ratio is record
      Numerator, Denominator : Dimensionless;
   end record;

   --  The base units. A conversion gives a literal the dimensions of its target.
   mm        : constant Length := Length (1.0);
   s         : constant Time := Time (1.0);
   celsius   : constant Temperature := Temperature (1.0);
   radian    : constant Angle := Angle (1.0);
   nanovolt  : constant Voltage := Voltage (1.0);
   amp       : constant Current := Current (1.0);
   nanoohm   : constant Resistance := Resistance (1.0);
   hertz     : constant Frequency := Frequency (1.0);
   nanowatt  : constant Power := Power (1.0);
   nanojoule : constant Energy := Energy (1.0);
   gram      : constant Mass := Mass (1.0);
   nanohenry : constant Inductance := Inductance (1.0);

   volt       : constant Voltage := 1_000_000_000.0 * nanovolt;
   ohm        : constant Resistance := 1_000_000_000.0 * nanoohm;
   watt       : constant Power := 1_000_000_000.0 * nanowatt;
   joule      : constant Energy := 1_000_000_000.0 * nanojoule;
   henry      : constant Inductance := 1_000_000_000.0 * nanohenry;
   millihenry : constant Inductance := 1_000_000.0 * nanohenry;
   ms         : constant Time := s / 1_000.0;
   min        : constant Time := s * 60.0;
   deg        : constant Angle := (Ada.Numerics.Pi / 180.0) * radian;

   subtype Velocity is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Millimeter", 1, "Second", -1),
     Annotate => (Prunt_Config, Unit, "mm/s");
   subtype Acceleration is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Millimeter", 1, "Second", -2),
     Annotate => (Prunt_Config, Unit, "mm/s**2", "mm/s²");
   subtype Jerk is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Millimeter", 1, "Second", -3),
     Annotate => (Prunt_Config, Unit, "mm/s**3", "mm/s³");
   subtype Snap is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Millimeter", 1, "Second", -4),
     Annotate => (Prunt_Config, Unit, "mm/s**4", "mm/s⁴");
   subtype Crackle is Dimensioned_Float
   with
     Annotate => (Dimension_Check, Dimension, "Millimeter", 1, "Second", -5),
     Annotate => (Prunt_Config, Unit, "mm/s**5", "mm/s⁵");

   subtype Area is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", 2);
   subtype Volume is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", 3);
   subtype Hypervolume is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", 4);

   subtype Curvature is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", -1);
   subtype Curvature_To_2 is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", -2);
   subtype Curvature_To_3 is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", -3);
   subtype Curvature_To_4 is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", -4);
   subtype Curvature_To_5 is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Millimeter", -5);

   subtype Heat_Flux is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Gram", 1, "Second", -3);

   subtype Heat_Transfer_Coefficient is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Gram", 1, "Second", -3, "Celsius", -1);

   subtype Thermal_Conductance is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -3, "Celsius", -1);

   subtype Heat_Capacity is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Gram", 1, "Millimeter", 2, "Second", -2, "Celsius", -1);

   subtype Specific_Heat_Capacity is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Millimeter", 2, "Second", -2, "Celsius", -1);

   subtype Inverse_Temperature is Dimensioned_Float with Annotate => (Dimension_Check, Dimension, "Celsius", -1);
   subtype Time_Over_Temperature is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Second", 1, "Celsius", -1);
   subtype Frequency_Over_Temperature is Dimensioned_Float
   with Annotate => (Dimension_Check, Dimension, "Second", -1, "Celsius", -1);

   type Axis_Name is (X_Axis, Y_Axis, Z_Axis, E_Axis) with Annotate => (Prunt_Config, User_Config);
   pragma Ordered (Axis_Name);  --  X_Axis .. Z_Axis selects the spatial axes.

   type Position is array (Axis_Name) of Length;
   type Position_Offset is new Position;
   type Position_Scale is array (Axis_Name) of Dimensionless;
   type Axial_Velocities is array (Axis_Name) of Velocity;
   type Axial_Accelerations is array (Axis_Name) of Acceleration;
   type Axial_Jerks is array (Axis_Name) of Jerk;
   type Axial_Snaps is array (Axis_Name) of Snap;
   type Axial_Crackles is array (Axis_Name) of Crackle;

   function "*" (Left : Position; Right : Position_Scale) return Position;
   --  Multiply each axis of Left by the corresponding scale in Right.

   function "*" (Left : Position_Offset; Right : Position_Scale) return Position_Offset;
   --  Multiply each axis offset in Left by the corresponding scale in Right.

   function "*" (Left : Position_Scale; Right : Dimensionless) return Position_Scale;
   --  Multiply every axis scale in Left by the scalar Right.

   function "*" (Left : Position_Scale; Right : Length) return Position_Offset;
   --  Scale each axis proportion in Left by the physical length Right.

   function "*" (Left : Position_Scale; Right : Velocity) return Axial_Velocities;
   --  Resolve scalar velocity Right into per-axis velocities using Left.

   function "*" (Left : Position; Right : Dimensionless) return Position;
   --  Multiply every coordinate in Left by the scalar Right.

   function "*" (Left : Position_Offset; Right : Dimensionless) return Position_Offset;
   --  Multiply every axis offset in Left by the scalar Right.

   function "+" (Left, Right : Position_Scale) return Position_Scale;
   --  Add corresponding axis scales from Left and Right.

   function "+" (Left : Position; Right : Position_Offset) return Position;
   --  Translate Left by the per-axis offset Right.

   function "-" (Left, Right : Position) return Position_Offset;
   --  Return the per-axis offset from Right to Left.

   function "-" (Left, Right : Position_Scale) return Position_Scale;
   --  Subtract corresponding axis scales in Right from Left.

   function "-" (Left, Right : Position_Offset) return Position_Offset;
   --  Subtract corresponding axis offsets in Right from Left.

   function "-" (Left : Position; Right : Position_Offset) return Position;
   --  Translate Left by the negative of the per-axis offset Right.

   function "/" (Left : Axial_Velocities; Right : Position_Scale) return Axial_Velocities;
   --  Divide each axial velocity in Left by the corresponding scale in Right.

   function "/" (Left : Position_Offset; Right : Length) return Position_Scale;
   --  Normalize each axis offset in Left by the physical length Right.

   function "/" (Left : Position_Scale; Right : Dimensionless) return Position_Scale;
   --  Divide every axis scale in Left by the scalar Right.

   function "/" (Left : Position; Right : Dimensionless) return Position;
   --  Divide every coordinate in Left by the scalar Right.

   function "/" (Left : Position; Right : Position_Scale) return Position;
   --  Divide each coordinate in Left by the corresponding scale in Right.

   function "/" (Left : Position_Offset; Right : Position_Scale) return Position_Offset;
   --  Divide each axis offset in Left by the corresponding scale in Right.

   function "abs" (Left : Position_Offset) return Length;
   --  Return the Euclidean magnitude of the four-axis physical offset Left.

   function "abs" (Left : Position_Scale) return Dimensionless;
   --  Return the Euclidean magnitude of the four-axis dimensionless vector Left.

   function Dot (Left, Right : Position_Scale) return Dimensionless;
   --  Return the Euclidean dot product of two dimensionless axis vectors.

   function Dot (Left : Position_Offset; Right : Position_Scale) return Length;
   --  Return the Euclidean dot product of a physical offset and a dimensionless axis vector.

   function Dot (Left, Right : Position_Offset) return Area;
   --  Return the Euclidean dot product of two physical axis offsets.

   TMC_UART_Error : exception;

   Controller_Shutdown_Requested : exception;
   --  A block-end handler raises this after motion stops to hand shutdown to the controller. The step generator
   --  abandons the block and waits for teardown without issuing any further hardware commands.

   Loop_Move_Rejected : exception;
   --  The step generator's loop-move check raises this after reporting with Report_External_Error that the hardware
   --  can not run a homing loop move as planned. The check runs before any of the move's commands are queued, so the
   --  step generator abandons the block at the safe stop before it and waits for teardown without issuing any further
   --  hardware commands. The controller stops the current run, and the step generator remains available for an
   --  in-process reload.

   Hardware_Communication_Error : exception;
   --  Hardware callbacks may raise this after reporting a communications failure with Report_External_Error. It
   --  cancels the current operation without treating an unavailable reply as successful completion. The controller
   --  stops the current run, and the step generator remains available for an in-process reload.

   type Update_Check_Method is (None, Github);

   type Update_Check_Details (Method : Update_Check_Method := None) is record
      case Method is
         when None =>
            null;

         when Github =>
            Repository   : Virtual_String;
            Expected_Tag : Virtual_String;
      end case;
   end record;

   type File_Line_Count is range 0 .. 2**63 - 1;

   type PID_Autotune_Cycle_Count is range 2 .. 1_000;

   type Heater_Kind is (Disabled_Kind, PID_Kind, Bang_Bang_Kind, PID_Autotune_Kind);

   type Heater_Parameters (Kind : Heater_Kind := Disabled_Kind) is record
      case Kind is
         when Disabled_Kind =>
            null;

         when others =>
            Safe_Below                 : Temperature := 70.0 * celsius;
            Check_Max_Cumulative_Error : Temperature := 120.0 * celsius;
            Check_Gain_Time            : Time := 20.0 * s;
            Check_Minimum_Gain         : Temperature := 2.0 * celsius;
            Check_Hysteresis           : Temperature := 3.0 * celsius;

            case Kind is
               when Disabled_Kind =>
                  null;

               when PID_Kind =>
                  Proportional_Scale : Dimensionless := 0.0;
                  Integral_Scale     : Dimensionless := 0.0;
                  Derivative_Scale   : Dimensionless := 0.0;

               when Bang_Bang_Kind =>
                  Bang_Bang_Hysteresis : Temperature := 0.0 * celsius;

               when PID_Autotune_Kind =>
                  Max_Cycles                 : PID_Autotune_Cycle_Count := 5;
                  Proportional_Tuning_Factor : Dimensionless := 0.6;
                  Derivative_Tuning_Factor   : Frequency := 0.125 * hertz;
                  PID_Tuning_Temperature     : Temperature := 0.0 * celsius;
            end case;
      end case;
   end record;

   type Fan_Hardware_Kind is (Fixed_Switching_Kind, Low_Or_High_Side_Switching_Kind);

   function "+" (Left : String) return Virtual_String renames Conversions.To_Virtual_String;
   --  Convert a UTF-8 String to Virtual_String.

   function Next_Test_Filename return String;
   --  Return a process-unique temporary test-file path encoded as a UTF-8 String.

   function Next_Test_Filename return Virtual_String;
   --  Return a process-unique temporary test-file path as a Virtual_String.

   protected Test_File_Name_Generator is
      procedure Get_Next (Name : out Virtual_String);
   private
      Counter : Natural := 0;
   end Test_File_Name_Generator;

end Prunt;
