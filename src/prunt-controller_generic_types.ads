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

with Prunt.Gcode_Arguments;
with Prunt.Indefinite_Ordered_Maps_With_Insertion_Order;
with Prunt.TMC_Types.TMC2240;
with Prunt.Thermistors;
with Prunt.Modules;
with Prunt_Thermal_Programs;

generic
   --  'Image of each value of these types will be shown in the GUI. The names should correspond to names on the board.
   type Motor_Name is (<>);
   type Heater_Name is (<>);
   type Thermistor_Name is (<>);
   type Board_Temperature_Probe_Name is (<>);
   type Fan_Name is (<>);
   type Tachometer_Name is (<>);
   type Input_Switch_Name is (<>);
package Prunt.Controller_Generic_Types is

   use type Gcode_Arguments.Argument_Integer;

   package My_Modules is new Prunt.Modules (Motor_Name, Input_Switch_Name);

   subtype Planner_Interface is My_Modules.Loop_Move_Planner_Interface;
   subtype Stop_Condition is My_Modules.Loop_Move_Stop_Condition;
   subtype Stop_Condition_Array is My_Modules.Loop_Move_Stop_Condition_Array;

   type Motor_Position is array (Motor_Name) of Dimensionless;
   --  Position multiplied by mm/step values provided by the user. This array is using floating point types and the
   --  numbers are not rounded. An implementation is allowed to round these values if the decimal part is not useful.

   type Loop_Move_Setup is record
      Stop_Conditions    : Stop_Condition_Array := [others => <>];
      Maximum_Loop_Count : Loop_Move_Count := Loop_Move_Count'Last;
   end record;
   --  Setup for one loop command. A motor participates exactly when the loop command's position differs from its
   --  position in the preceding command. Each participating motor repeats its command offset until its assigned
   --  condition is met, then executes its copy of the retained tail and remains stationary while other motors
   --  continue. Motors that monitor the same input switch meet their conditions together and start their tails
   --  together. Motors with zero offsets remain stationary throughout the loop and tail, and their stop conditions are
   --  ignored.
   --  Maximum_Loop_Count bounds the repetitions of every participating motor.
   --
   --  A participating motor whose condition watches no input, as with No_Stop_Condition, repeats its command offset
   --  exactly Maximum_Loop_Count times and then executes its tail. Reaching the count is not an error for it.
   --
   --  The hardware must retain the complete tail until every participating motor has stopped; its length is bounded by
   --  Maximum_Loop_Move_Tail_Length in the controller generic contract. If a motor that watches an input has not met
   --  its condition after Maximum_Loop_Count repetitions, the hardware must execute that motor's tail and then call
   --  Report_External_Error.

   type Queued_Command is record
      Index           : Command_Index;
      --  Monotonically increasing identifier.
      Pos             : Motor_Position;
      --  Position to move to.
      Safe_Stop_After : Boolean;
      --  If True then the machine can stop after executing this move without violating kinematic constraints. If the
      --  implementation runs out of moves to execute before receiving a Safe_Stop_After move then an exception
      --  should be raised. It is recommended that an implementation buffers moves until a Safe_Stop_After move is
      --  received, at which point it should begin executing the buffer, if a buffer becomes full then execution should
      --  of course be started at that point instead.
   end record;

   function Return_False (Left, Right : My_Modules.Module'Class with Unreferenced) return Boolean
   is (False);
   --  Treat all module values as unequal when instantiating containers that require an equality function.

   package Module_Maps is new
     Indefinite_Ordered_Maps_With_Insertion_Order (Virtual_String, My_Modules.Module'Class, "=" => Return_False);
   --  We do not care about the insertion order here, but we do need the & function, which this type includes.
   --  Reusing this type is easier than adding an extra function.

   --  Vendor defined parameters:

   TMC2240_Capture_Capacity : constant := 4_096;
   --  At most this many samples of one capture are kept.

   type TMC2240_Capture_Sample is record
      Steps   : Integer := 0;
      --  The motor's steps since the capture started when the register was read, counted positive in the direction
      --  in which the motor's position increases.
      Result  : Natural range 0 .. 1_023 := 0;
      --  Bits 0 .. 9 of the register: SG_RESULT of DRV_STATUS, or SG4_RESULT of SG4_RESULT.
      Stalled : Boolean := False;
      --  Bit 24 of the register: the StallGuard flag of DRV_STATUS. Always False for SG4_RESULT.
   end record;

   type TMC2240_Capture_Sample_Array is array (1 .. TMC2240_Capture_Capacity) of TMC2240_Capture_Sample;

   type TMC2240_Capture is record
      Count       : Natural range 0 .. TMC2240_Capture_Capacity := 0;
      Overflowed  : Boolean := False;
      --  True when samples were dropped because the board or this record ran out of space.
      Final_Steps : Integer := 0;
      --  The motor's steps since the capture started, when it stopped. A homing loop move that stopped early stops
      --  short of its planned distance, which this shows.
      Samples     : TMC2240_Capture_Sample_Array;
      --  The first Count samples, in the order they were read.
   end record;

   type Motor_Hardware_Parameters (Kind : Motor_Hardware_Kind := Basic_Motor_Kind) is record
      Maximum_Delta_Per_Command : Dimensionless;

      case Kind is
         when Basic_Motor_Kind =>
            Enable  : access procedure (Motor : Motor_Name);
            Disable : access procedure (Motor : Motor_Name);

         when TMC2240_UART_Kind =>
            --  The Enable and Disable procedures are not used for TMC2240 motors as the TOFF register is used
            --  instead. If the enable pin is connected to a toggleable pin then it should be driven low at all times.
            --  It is also generally a good idea to reset TOFF as part of your startup and reset procedures.

            Double_Edge_Stepping : Boolean;
            --  CHOPCONF.Double_Edge will be set to this value.

            TMC2240_UART_Address : TMC_Types.TMC2240.UART_Node_Address;
            --  Hardware address of driver. Automatically built in to UART messages.

            TMC2240_Diag_0 : Input_Switch_Name;
            --  Pin to which the driver's DIAG_0 pin is attached. Get_State of this input returns True while DIAG0 is
            --  asserted, as on a stall, in either output mode: when an open-collector output conducts, like a closed
            --  switch, pulling the line low, or when a push-pull output drives the line high.

            TMC2240_Diag_0_Push_Pull : Boolean;
            --  False selects open-collector, active-low DIAG0; True selects push-pull, active-high DIAG0.

            TMC2240_UART_Write : access procedure (Message : TMC_Types.TMC2240.UART_Data_Byte_Array);
            --  Bytes sent in reverse order. Least significant bit sent first.
            --
            --  This procedure may be called from any task and may be called during step generation. Multiple calls may
            --  also run simultaneously. The server implementation should ensure that this will not cause any issues.
            --
            --  The write must be completed before the procedure returns.

            TMC2240_UART_Read :
              access procedure
                (Message        : TMC_Types.TMC2240.UART_Query_Byte_Array;
                 Receive_Failed : out Boolean;
                 Reply          : out TMC_Types.TMC2240.UART_Data_Byte_Array);
            --  Bytes sent in reverse order. Least significant bit sent first. Reply received in same way.
            --
            --  This procedure may be called from any task and may be called during step generation. Multiple calls may
            --  also run simultaneously. The server implementation should ensure that this will not cause any issues.

            TMC2240_Start_Capture :
              access procedure (Message : TMC_Types.TMC2240.UART_Query_Byte_Array; Steps_Per_Read : Positive);
            --  Optional: null when the board cannot capture, which makes StallGuard calibration unavailable. Start
            --  sending Message, a register read built as for TMC2240_UART_Read, repeatedly, and keep each good reply
            --  as a TMC2240_Capture_Sample with this motor's step count, counted from zero now, until
            --  TMC2240_Stop_Capture. The first read starts at once, and each later one once the motor has moved at
            --  least Steps_Per_Read steps, in either direction, from where the previous one started. Other UART
            --  traffic on the same bus waits until the stop. Only one capture runs at a time. Raises
            --  Hardware_Communication_Error if the board did not confirm the start. Prunt calls TMC2240_Stop_Capture
            --  only after a start that returned, so a start that raises must first end any capture it may have
            --  started, including one whose confirmation was lost, and other UART traffic must not wait for it.

            TMC2240_Stop_Capture : access procedure (Result : out TMC2240_Capture);
            --  Stop the capture that TMC2240_Start_Capture started and return its samples. Non-null exactly when
            --  TMC2240_Start_Capture is. Prunt calls it once per start that returned, so the capture must end, and
            --  other UART traffic on the bus must stop waiting for it, even when the board cannot confirm the stop.
            --  Raises Hardware_Communication_Error, after ending the capture, if the board did not confirm the stop.
      end case;
   end record;

   type Motor_Hardware_Parameters_Array_Type is array (Motor_Name) of Motor_Hardware_Parameters;

   type Fan_Hardware_Parameters (Kind : Fan_Hardware_Kind := Fixed_Switching_Kind) is record
      Set_Duty_Cycle : access procedure (Fan : Fan_Name; Duty_Cycle : PWM_Scale);
      --  Set the given fan to the given duty cycle.
      --
      --  The change should occur at approximately the point where this procedure was called in relation to movement
      --  commands.
      --
      --  It is up to the vendor to decide what best corresponds to 0% and 100%. 0% should generally correspond to the
      --  fan not spinning, however this may obviously vary with the type of fan which a user connects. The user is
      --  given the option to invert the output, which will result in this procedure being called with `Duty_Cycle =
      --  1.0 - Original_Duty_Cycle`.

      Gcode_Index : Gcode_Arguments.Argument_Integer;
      --  Used in g-code when the user needs to specify a fan using an integer index. These should align with numbers
      --  in fan name if they are present. Each fan should have a unique index.

      case Kind is
         when Fixed_Switching_Kind =>
            Reconfigure_Fixed_Switching_Fan : access procedure (Fan : Fan_Name; PWM_Freq : Frequency);
            --  Setting PWM_Freq to zero should still allow the fan to turn on and off, but there will be no PWM, it
            --  will just be on or off.

            Maximum_PWM_Frequency : Frequency;

         when Low_Or_High_Side_Switching_Kind =>
            Reconfigure_Low_Or_High_Side_Switching_Fan :
              access procedure (Fan : Fan_Name; PWM_Freq : Frequency; Use_High_Side_Switching : Boolean);
            --  Setting PWM_Freq to zero should still allow the fan to turn on and off, but there will be no PWM, it
            --  will just be on or off.

            Maximum_Low_Side_PWM_Frequency  : Frequency;
            Maximum_High_Side_PWM_Frequency : Frequency;
      end case;
   end record;

   type Fan_Hardware_Parameters_Array_Type is array (Fan_Name) of Fan_Hardware_Parameters
   with
     Dynamic_Predicate =>
       (for all I in Fan_Name =>
          (for all J in Fan_Name when I /= J =>
             Fan_Hardware_Parameters_Array_Type (I).Gcode_Index
             /= Fan_Hardware_Parameters_Array_Type (J).Gcode_Index));

   type Tachometer_Hardware_Parameters is record
      Get_Pulse_Frequency : access function (Tachometer : Tachometer_Name; Requires_Fresh : Boolean) return Frequency;
      --  Return the pulse frequency currently being measured for the tachometer input. May be called from any task.
      --
      --  This value is not converted to RPM. The tachometer module applies the configured pulses-per-revolution value.
   end record;

   type Tachometer_Hardware_Parameters_Array_Type is array (Tachometer_Name) of Tachometer_Hardware_Parameters;

   type Input_Switch_Hardware_Parameters is record
      Visible_To_User : Boolean;
      --  Controls whether the input switch is presented to the user in the configuration interface. This is primarily
      --  intended for hiding of DIAG0 pins on TMC drivers which are required for StallGuard homing but should not be
      --  directly selectable by the user.

      Get_State : access function (Switch : Input_Switch_Name) return Boolean;
      --  Return True when the switch is currently electrically closed, before applying the configured normally-open
      --  or normally-closed interpretation. For a TMC2240 DIAG0 input, return True while DIAG0 is asserted, as
      --  TMC2240_Diag_0 describes. May be called from any task.
   end record;

   type Input_Switch_Hardware_Parameters_Array_Type is array (Input_Switch_Name) of Input_Switch_Hardware_Parameters;

   package Thermal_Programs is new Prunt_Thermal_Programs (Thermistor_Name, Fan_Name);
   --  The heater control programs that boards run, see docs/thermal_control.md.

   type Heater_Kind is (Disabled_Kind, Program_Kind);

   type Heater_Parameters (Kind : Heater_Kind := Disabled_Kind) is record
      case Kind is
         when Disabled_Kind =>
            null;

         when Program_Kind =>
            Safe_Below                 : Temperature := 70.0 * celsius;
            Check_Max_Cumulative_Error : Temperature := 120.0 * celsius;
            Check_Gain_Time            : Time := 20.0 * s;
            Check_Minimum_Gain         : Temperature := 2.0 * celsius;
            Check_Hysteresis           : Temperature := 3.0 * celsius;
            --  The board's own thermal runaway checks, which apply whatever the program does.
            Program                    : Thermal_Programs.Program;
            --  The heater's control program. Always valid.
      end case;
   end record;

   type Heater_Hardware_Parameters is record
      Control_Period : Time;
      --  How often the board runs the heater's control program, once per frame. Prunt designs every program for this
      --  period, so the board should run frames at it and treat a late frame as a fault.

      Reconfigure :
        access procedure (Heater : Heater_Name; Params : Heater_Parameters; Assigned_Thermistor : Thermistor_Name);
      --  Reconfigure a heater: load Params.Program, starting it from its initial values, or disable the heater. May be
      --  called multiple times per heater with different parameters, also while the heater is hot, so the board
      --  should keep the history of its own safety checks. May be called from any task. See docs/thermal_control.md
      --  for how a board runs a program.

      Set_Temperature : access procedure (Heater : Heater_Name; Target : Temperature);
      --  Set the current target temperature for a heater, which the program reads as Target_Temperature.
      --
      --  The change should occur at approximately the point where this procedure was called in relation to movement
      --  commands.

      Set_Program_Input :
        access procedure
          (Heater       : Heater_Name;
           Channel      : Thermal_Programs.Server_Channel;
           Value        : Dimensionless;
           Applies_From : Command_Index) := null;
      --  Set the server value that the heater's program reads from Channel. It takes effect once the board has
      --  executed the movement command with index Applies_From, or at once if it already has. Applies_From is never
      --  later than the last command queued. A channel's values take effect in the order they were set, each channel
      --  on its own. Values still waiting when the board's command indices start over, as after Start_Hardware, take
      --  effect at once. Values are kept when the heater is reconfigured. Called by the step generator while moving,
      --  so it must not wait, and from other tasks. Null if the board has no server values, which rules out extrusion
      --  flow compensation and the tuning commands.

      Get_Duty_Cycle : access function (Heater : Heater_Name; Requires_Fresh : Boolean) return PWM_Scale := null;
      --  Optional: the duty that the board applies to the heater now. Null if the board can not report it, which
      --  rules out the tuning commands. May be called from any task.

      Get_Current : access function (Heater : Heater_Name; Requires_Fresh : Boolean) return Current := null;
      --  Optional measured load current, including when the heater is disabled. Null means this heater has no current
      --  sensor. May be called from any task. With Requires_Fresh = False, return the latest available measurement
      --  without waiting for hardware; it may represent a hardware averaging window.

      Reports_Supply_Voltage : Boolean := False;
      --  Whether the board gives programs the heater's supply voltage as the Supply_Voltage input.
   end record;

   type Heater_Hardware_Parameters_Array_Type is array (Heater_Name) of Heater_Hardware_Parameters;

   type Thermistor_Hardware_Parameters is record
      Reconfigure     : access procedure (Thermistor : Thermistor_Name; Params : Thermistors.Thermistor_Parameters);
      Get_Temperature : access function (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature;
   end record;

   type Thermistor_Hardware_Parameters_Array_Type is array (Thermistor_Name) of Thermistor_Hardware_Parameters;

   type Board_Temperature_Probe_Hardware_Parameters is record
      Get_Temperature :
        access function (Probe : Board_Temperature_Probe_Name; Requires_Fresh : Boolean) return Temperature;
   end record;

   type Board_Temperature_Probe_Hardware_Parameters_Array_Type is
     array (Board_Temperature_Probe_Name) of Board_Temperature_Probe_Hardware_Parameters;

   type Power_Control_Hardware_Parameters is record
      Turn_On : access procedure := null;
      --  Turn on the machine power supply.

      Turn_Off : access procedure := null;
      --  Turn off the machine power supply.

      Is_On : access function return Boolean := null;
      --  Return True when the machine power supply is on.
   end record
   with
     Dynamic_Predicate =>
       ((Power_Control_Hardware_Parameters.Turn_On = null
         and then Power_Control_Hardware_Parameters.Turn_Off = null
         and then Power_Control_Hardware_Parameters.Is_On = null)
        or else
          (Power_Control_Hardware_Parameters.Turn_On /= null
           and then Power_Control_Hardware_Parameters.Turn_Off /= null
           and then Power_Control_Hardware_Parameters.Is_On /= null));

   type Hardware_Parameters is record
      pragma Warnings (Off, "null array aggregate indexed by an enumeration type");
      --  We want this to raise an error if the user tries to default-initialize any of these fields when providing a
      --  non-empty range. The error might be quite confusing so we will put a term here that will show up in searches:
      --  "range check failed"
      Motor_Hardware                   : Motor_Hardware_Parameters_Array_Type := [];
      Fan_Hardware                     : Fan_Hardware_Parameters_Array_Type := [];
      Tachometer_Hardware              : Tachometer_Hardware_Parameters_Array_Type := [];
      Input_Switch_Hardware            : Input_Switch_Hardware_Parameters_Array_Type := [];
      Heater_Hardware                  : Heater_Hardware_Parameters_Array_Type := [];
      Thermistor_Hardware              : Thermistor_Hardware_Parameters_Array_Type := [];
      Board_Temperature_Probe_Hardware : Board_Temperature_Probe_Hardware_Parameters_Array_Type := [];
      Power_Control_Hardware           : Power_Control_Hardware_Parameters := (others => <>);
      pragma Warnings (On, "null array aggregate indexed by an enumeration type");
   end record;

end Prunt.Controller_Generic_Types;
