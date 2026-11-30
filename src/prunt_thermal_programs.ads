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

with Interfaces;

generic
   type Thermistor_Name is (<>);
   type Fan_Name is (<>);
package Prunt_Thermal_Programs with SPARK_Mode => On, Pure is
   --  Heater control programs, which the server writes and a board runs once per heater control frame.
   --
   --  A program is a short list of arithmetic instructions without jumps, so one frame always runs every instruction
   --  once and its run time is bounded by Maximum_Instructions. The server compiles PID, bang-bang and model
   --  predictive control into programs, as well as the fixed-duty and relay patterns that tuning uses, so a board
   --  runs every kind of heater control with this one interpreter.
   --
   --  This unit depends on nothing but Interfaces, so that a board's firmware can build it unchanged, instantiated
   --  with the board's thermistor and fan names (Prunt.Controller_Generic_Types instantiates it with Prunt's). It uses
   --  neither the heap nor the secondary stack, so it also builds against runtimes that have neither, such as
   --  light-tasking runtimes with No_Secondary_Stack. It computes in 32-bit floating point, which a Cortex-M4F does in
   --  hardware, rounding every operation on its own: build it with -ffp-contract=off (or the equivalent) so that
   --  Multiply_Add is not fused. The server runs the same code on the same values, so the simulator and the server's
   --  tests compute the duties a board computes, bit for bit.
   --
   --  A board using this unit, once per control period of each enabled heater:
   --
   --    1. Reads every input that the program names (Sources) and passes their values to Run_Frame in order.
   --    2. Runs Run_Frame.
   --    3. If Fault_Code is not No_Fault, turns every heater off and reports the fault as Describe_Fault describes
   --       it, the way it reports its other heater checks. Otherwise it applies Duty until the next frame, except that
   --       it applies 0 while the heater's target is 0 or less, and it may round the duty to what its output can do.
   --
   --  The board's own safety checks (thermal runaway, maximum temperatures, watchdogs and the like) stay in force
   --  whatever a program does. A program only chooses the duty.

   subtype Value is Interfaces.IEEE_Float_32;
   use type Value;

   Value_Limit : constant := 1.0E18;
   --  Every input, constant and variable lies in -Value_Limit .. Value_Limit. A result outside is a fault.

   subtype Bounded_Value is Value range -Value_Limit .. Value_Limit;

   Smallest_Divisor : constant := 1.0E-18;
   --  Dividing by a value closer to zero than this is a fault.

   Maximum_Inputs       : constant := 16;
   Maximum_Slots        : constant := 256;
   Maximum_Instructions : constant := 256;

   Maximum_Server_Channels : constant := 4;
   --  The number of values that the server may set for a heater's program, see Server_Channel.

   type Slot_Count is range 0 .. Maximum_Slots;
   subtype Slot_Index is Slot_Count range 1 .. Maximum_Slots;
   --  A program's slots are its inputs, then its constants, then its variables. Variables keep their values from one
   --  frame to the next.

   type Input_Count is range 0 .. Maximum_Inputs;
   subtype Input_Index is Input_Count range 1 .. Maximum_Inputs;

   type Instruction_Count is range 0 .. Maximum_Instructions;
   subtype Instruction_Index is Instruction_Count range 1 .. Maximum_Instructions;

   type Input_Kind is
     (Measured_Temperature,
      --  The temperature of the heater's assigned thermistor, in °C.
      Target_Temperature,
      --  The heater's target, in °C, as last set by the server. 0 means off.
      Applied_Duty,
      --  The duty that the board applied to the heater during the frame which has just ended, 0 .. 1, after any
      --  rounding and with 0 while the heater was off. 0 before the first frame.
      Thermistor_Temperature,
      --  The temperature of another thermistor, in °C.
      Fan_Duty,
      --  The duty cycle that the server last set for a fan, 0 .. 1, as the board applies it.
      Server_Value,
      --  A value that the server sets for this heater on one of its channels, in units the program chooses, see
      --  Heater_Hardware_Parameters.Set_Program_Input. 0 until the server sets it, and kept when the program is
      --  replaced.
      Supply_Voltage);
   --  The voltage that the heater is switched from, in volts. Only on boards that report it.

   type Server_Channel is range 0 .. Maximum_Server_Channels - 1;

   type Input_Source (Kind : Input_Kind := Measured_Temperature) is record
      case Kind is
         when Measured_Temperature | Target_Temperature | Applied_Duty | Supply_Voltage =>
            null;

         when Thermistor_Temperature =>
            Thermistor : Thermistor_Name;

         when Fan_Duty =>
            Fan : Fan_Name;

         when Server_Value =>
            Channel : Server_Channel;
      end case;
   end record;

   type Operation is
     (Copy,
      --  Target := A
      Add,
      --  Target := A + B
      Subtract,
      --  Target := A - B
      Multiply,
      --  Target := A * B
      Divide,
      --  Target := A / B, a fault if abs B < Smallest_Divisor
      Multiply_Add,
      --  Target := A * B + C, with the product rounded before the sum
      Minimum,
      --  Target := the lesser of A and B
      Maximum,
      --  Target := the greater of A and B
      Clamp,
      --  Target := the lesser of C and the greater of A and B, so A limited to B .. C when B <= C
      Select_Less);
   --  Target := C if A < B, and otherwise Target keeps its value

   type Instruction is record
      Op      : Operation := Copy;
      Target  : Slot_Index := 1;
      --  Always a variable.
      A, B, C : Slot_Index := 1;
      --  Operands. Those that Op does not use are ignored.
   end record;

   type Input_Source_Array is array (Input_Index range <>) of Input_Source;

   type Value_Array is array (Slot_Index range <>) of Value;

   type Instruction_Array is array (Instruction_Index range <>) of Instruction;

   type Program
     (Inputs : Input_Count := 0;
      Slots  : Slot_Count := 1;
      Length : Instruction_Count := 0)
   is record
      Last_Constant : Slot_Count := 0;
      --  Slots 1 .. Inputs are inputs, which take the values of Sources at the start of each frame. Slots Inputs + 1
      --  .. Last_Constant are constants, holding their Initial values, and slots Last_Constant + 1 .. Slots are
      --  variables, starting at their Initial values.
      Duty          : Slot_Index := 1;
      --  The slot holding the duty after a frame. Values outside 0 .. 1 are clamped to it.
      Fault         : Slot_Count := 0;
      --  The slot holding a fault code after a frame, or 0 if the program reports no faults: a value of 0.5 or more
      --  reports the nearest whole number as the code, up to Maximum_Fault_Code.
      Sources       : Input_Source_Array (1 .. Inputs) := [others => (Kind => Measured_Temperature)];
      Initial       : Value_Array (1 .. Slots) := [others => 0.0];
      --  The inputs' entries are not used.
      Code          : Instruction_Array (1 .. Length) := [others => <>];
      --  Runs in order every frame.
   end record;
   --  The discriminants' defaults let a program be stored in a record and replaced by one of another size. The
   --  default program has one variable, which is its duty, and so always applies 0.

   function Is_Valid (P : Program) return Boolean;
   --  Return whether P is well formed: its slot layout and instructions are in range, every instruction writes a
   --  variable, and every constant and initial value lies within Value_Limit. A board should reject an invalid
   --  program.

   type Fault_Code is range 0 .. 255;

   No_Fault : constant Fault_Code := 0;

   Input_Out_Of_Range : constant Fault_Code := 1;
   --  An input was not a number within Value_Limit.

   Arithmetic_Fault : constant Fault_Code := 2;
   --  An instruction divided by a value closer to zero than Smallest_Divisor or gave a result beyond Value_Limit.

   Model_Departure : constant Fault_Code := 16;
   --  A model-based program saw the measured temperature depart from its model for too long.

   Maximum_Fault_Code : constant Fault_Code := Fault_Code'Last;

   generic
      with procedure Put (Text : String);
   procedure Describe_Fault (Code : Fault_Code);
   --  Describe Code in a short sentence, for a board to report, by passing the sentence to Put in pieces, each a
   --  string literal or the image of Code. A function returning the sentence would need the secondary stack, which
   --  some boards' runtimes do not have.

   type Machine is record
      Values : Value_Array (Slot_Index) := [others => 0.0];
   end record;
   --  The working state of a running program: the values of its inputs, constants and variables, by slot.

   function Is_Bounded (M : Machine) return Boolean
   is (for all S in Slot_Index => M.Values (S) in Bounded_Value);
   --  Return whether every slot holds a value within Value_Limit.

   procedure Load (P : Program; M : out Machine)
   with Pre => Is_Valid (P), Post => Is_Bounded (M);
   --  Start P from its initial values, as when a board receives it. Inputs read 0 until the first frame.

   type Input_Values is array (Input_Index) of Value;

   type Frame_Result is record
      Duty  : Value := 0.0;
      --  In 0 .. 1, and 0 when Fault is not No_Fault.
      Fault : Fault_Code := No_Fault;
   end record;

   procedure Run_Frame (P : Program; M : in out Machine; Inputs : Input_Values; Result : out Frame_Result)
   with Pre => Is_Valid (P) and then Is_Bounded (M), Post => Is_Bounded (M) and then Result.Duty in 0.0 .. 1.0;
   --  Run one frame of P with Inputs (1 .. P.Inputs). After an Input_Out_Of_Range or Arithmetic_Fault, M holds what
   --  the frame had computed before the fault, still within Value_Limit, and the board should not run P again
   --  without loading it.

end Prunt_Thermal_Programs;
