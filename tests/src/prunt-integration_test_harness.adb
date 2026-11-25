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
pragma Style_Checks (Off);

with Ada.Calendar;
with Ada.Containers.Vectors;
with Ada.Directories;
with Ada.Exceptions;
with Ada.Streams;
with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.UTF_Encoding.Strings;
with Ada.Text_IO;
with GNAT.OS_Lib;
with Prunt.Config;
with Prunt.Controller;
with Prunt.Controller_Generic_Types;
with Prunt.Gcode_Queues;
with Prunt.Integration_Config_Overlays;
with Prunt.Integration_Test_Catalog;
with Prunt.JSON;            use Prunt.JSON;
with Prunt.Machine_Control;
with Prunt.Mockable.Text_IO;
with Prunt.Print_Time_Estimates;
with Prunt.Thermistors;
with VSS.Strings.Conversions;

package body Prunt.Integration_Test_Harness is

   use type Ada.Containers.Count_Type;
   use type Ada.Calendar.Time;

   type Motor_Name is (X_Motor, Y_Motor, Z_Motor, E_Motor);
   type Heater_Name is (Dummy_Heater);
   type Thermistor_Name is (Dummy_Thermistor);
   type Board_Temperature_Probe_Name is (Dummy_Board_Temperature_Probe);
   type Fan_Name is (Dummy_Fan, Low_Side_Dummy_Fan, High_Side_Dummy_Fan);
   type Tachometer_Name is (Dummy_Tachometer);
   type Input_Switch_Name is (Dummy_Input_Switch);

   package Generic_Types is new
     Prunt.Controller_Generic_Types
       (Motor_Name                   => Motor_Name,
        Heater_Name                  => Heater_Name,
        Thermistor_Name              => Thermistor_Name,
        Board_Temperature_Probe_Name => Board_Temperature_Probe_Name,
        Fan_Name                     => Fan_Name,
        Tachometer_Name              => Tachometer_Name,
        Input_Switch_Name            => Input_Switch_Name);

   subtype Queued_Command is Generic_Types.Queued_Command;
   subtype Motor_Position is Generic_Types.Motor_Position;
   subtype Loop_Move_Setup is Generic_Types.Loop_Move_Setup;

   Base_Sample_Rate_Hz                    : constant Positive := 2_000;
   Sample_Rate_Hz                         : constant Positive := 10_000;
   Sample_Rate_Scale                      : constant Positive := Sample_Rate_Hz / Base_Sample_Rate_Hz;
   Sample_Period                          : constant Time := s / Dimensionless (Sample_Rate_Hz);
   Command_Queue_Capacity                 : constant Positive := 128;
   Hardware_Maximum_Loop_Move_Tail_Length : constant Positive := Command_Queue_Capacity - 1;
   Short_Empty_Wait_Limit                 : constant Natural := 50;
   Submit_Empty_Wait_Limit                : constant Natural := 200 * Sample_Rate_Scale;
   Long_Empty_Wait_Limit                  : constant Natural := 2_000 * Sample_Rate_Scale;
   Cancel_Empty_Wait_Limit                : constant Natural := 30_000 * Sample_Rate_Scale;
   Idle_Stable_Position_Count             : constant Natural := 20;
   Submit_Timeout_S                       : constant Duration := 300.0;

   Motor_Unit_Distance : constant Length := 1.0 * mm;
   --  How far a motor moves its axis per unit of Motor_Position, as the Distance_Per_Rotation override sets it.

   type Sample is record
      T            : Time := 0.0 * s;
      Position     : Prunt.Position := [others => 0.0 * mm];
      Velocity     : Axial_Velocities := [others => 0.0 * mm / s];
      Acceleration : Axial_Accelerations := [others => 0.0 * mm / s**2];
      Jerk         : Axial_Jerks := [others => 0.0 * mm / s**3];
      Snap         : Axial_Snaps := [others => 0.0 * mm / s**4];
      Crackle      : Axial_Crackles := [others => 0.0 * mm / s**5];
      Command      : Command_Index := 0;
   end record;

   package Sample_Vectors is new Ada.Containers.Vectors (Positive, Sample);

   type Event is record
      T       : Time := 0.0 * s;
      Kind    : Unbounded_String;
      Label   : Unbounded_String;
      Target  : Unbounded_String;
      Value   : Unbounded_String;
      Command : Command_Index := 0;
   end record;

   package Event_Vectors is new Ada.Containers.Vectors (Positive, Event);

   type Machine_Queue_Item_Kind is (Command_Item, Reset_Position_Item);

   type Machine_Queue_Item (Kind : Machine_Queue_Item_Kind := Command_Item) is record
      case Kind is
         when Command_Item =>
            Command      : Queued_Command := (Index => 0, Pos => [others => 0.0], Safe_Stop_After => True);
            Is_Loop_Move : Boolean := False;
            Loop_Setup   : Loop_Move_Setup := (others => <>);

         when Reset_Position_Item =>
            Reset_Pos : Motor_Position := [others => 0.0];
      end case;
   end record;

   type Machine_Queue_Array is array (Positive range <>) of Machine_Queue_Item;
   subtype Loop_Move_Tail_Index is Positive range 1 .. Hardware_Maximum_Loop_Move_Tail_Length;
   type Loop_Move_Tail_Array is array (Loop_Move_Tail_Index) of Queued_Command;

   protected Machine is
      procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup);
      entry Enqueue (Command : Queued_Command);
      entry Record_Reset_Position (Pos : Motor_Position);
      procedure Clear;
      procedure Clear_Trace;
      procedure Dequeue (Item : out Machine_Queue_Item; Found : out Boolean);
      entry Wait_Until_Started;
      procedure Record_Event
        (Kind : String; Label : String; Target : String := ""; Value : String := ""; Command : Command_Index := 0);
      procedure Record_Executed_Command (Command : Queued_Command);
      procedure Record_Executed_Loop_Command
        (Command     : Queued_Command;
         Setup       : Loop_Move_Setup;
         Tail        : Loop_Move_Tail_Array;
         Tail_Length : Loop_Move_Tail_Index;
         Timed_Out   : out Boolean);
      procedure Record_Executed_Reset_Position (Pos : Motor_Position);
      function Current_Time return Time;
      function Current_Position return Position;
      function Max_Position_Offset return Position;
      --  Largest distance, per axis, between the reported position and where the motors really are, at any executed
      --  command or now. A position reset never moves the motors, so a reset away from the current position offsets
      --  every later command until another reset undoes it. Homing that sets a new position offsets it too.
      function Current_Position_Offset return Position;
      --  Distance, per axis, between the reported position and where the motors really are now. Unlike
      --  Max_Position_Offset this tells apart a homing offset that must persist from a later reset that undoes it.
      function Last_Executed return Command_Index;
      function Sample_Count return Natural;
      function Event_Count return Natural;
      procedure Snapshot (Samples_Out : out Sample_Vectors.Vector; Events_Out : out Event_Vectors.Vector);
      procedure Hold_Loop_Moves;
      --  Keep every later loop move repeating, as if its stop condition were never met, until Stop_Hardware.
      --  Clear ends this.
      function Holds_Loop_Moves return Boolean;
      procedure Trigger_Next_Loop_Move_After (Travel : Length);
      --  Meet the stop conditions of the next loop move once its repetitions have moved its motors Travel, instead of
      --  after as many repetitions as the input switch's position plus one. Clear ends this.
      procedure Start_Held_Loop (Command : Queued_Command);
      --  Start repeating the loop move Command instead of executing it with its tail.
      function Held_Loop_Running return Boolean;
      procedure Step_Held_Loop;
      --  Execute one more repetition of the held loop move. It executes no queued command, so the executed index
      --  stays where it was.
      procedure Stop;
      --  Stop as Stop_Hardware does: drop the held loop move and every queued command, and refuse motion
      --  until Clear.
      function Is_Stopped return Boolean;
   private
      Queue                  : Machine_Queue_Array (1 .. Command_Queue_Capacity);
      Count                  : Natural := 0;
      Head                   : Positive := 1;
      Tail                   : Positive := 1;
      Started                : Boolean := False;
      Now                    : Time := 0.0 * s;
      Last_Pos               : Position := [others => 0.0 * mm];
      Last_Motor_Pos         : Motor_Position := [others => 0.0];
      Last_Vel               : Axial_Velocities := [others => 0.0 * mm / s];
      Last_Accel             : Axial_Accelerations := [others => 0.0 * mm / s**2];
      Last_Jerk              : Axial_Jerks := [others => 0.0 * mm / s**3];
      Last_Snap              : Axial_Snaps := [others => 0.0 * mm / s**4];
      Last_Command           : Command_Index := 0;
      Has_Pending_Loop_Setup : Boolean := False;
      Pending_Loop_Setup     : Loop_Move_Setup := (others => <>);
      Position_Offset        : Position := [others => 0.0 * mm];
      Max_Command_Offset     : Position := [others => 0.0 * mm];
      Samples                : Sample_Vectors.Vector;
      Events                 : Event_Vectors.Vector;
      Hold_Loops             : Boolean := False;
      Next_Loop_Travel       : Length := 0.0 * mm;
      --  Set by Trigger_Next_Loop_Move_After, zero otherwise.
      Held_Loop              : Boolean := False;
      Held_Loop_Delta        : Motor_Position := [others => 0.0];
      Stopped                : Boolean := False;
   end Machine;

   protected Controller_Task_State is
      procedure Clear;
      function Message return String;
      procedure Mark_Stopped (Why : String);
      function Stopped return Boolean;
   private
      Has_Stopped  : Boolean := False;
      Stop_Message : Unbounded_String;
   end Controller_Task_State;

   procedure Advance_By (Step : Time; Empty_Wait_Limit : Natural := Short_Empty_Wait_Limit);
   procedure Advance_To (Target : Time; Empty_Wait_Limit : Natural := Short_Empty_Wait_Limit);
   procedure Advance_Until_Idle (Timeout : Time);
   procedure Assert (Condition : Boolean; Message : String);
   function Axis_Label (Axis : Axis_Name) return String;
   function Axis_Value (Pos : Position; Name : String) return Length;
   function Build_Config_Overrides return Config.Config_Override_Vectors.Vector;
   procedure Enqueue_Command (Command : Queued_Command);
   procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup);
   function Event_Kind_Count (Kind : String) return Natural;
   function Expected_Controller_Failure_Contains (Scenario : JSON_Value) return String;
   function Find_Scenario_Path (Name : String) return String;
   function Get_Board_Specific_Documentation
     (Module_Name : Virtual_String; Path : Config.Config_Data_Paths.Vector) return Virtual_String;
   function Get_Extra_HTTP_Content (Name : Virtual_String) return access constant Ada.Streams.Stream_Element_Array;
   function Image (Value : Dimensionless) return String;
   function JSON_Length (Value : JSON_Value) return Length;
   --  A number of millimetres in a scenario.
   function JSON_Temperature (Value : JSON_Value) return Temperature;
   --  A number of degrees Celsius in a scenario.
   function JSON_Time (Value : JSON_Value) return Time;
   --  A number of seconds in a scenario.
   function Reset_Position_Value (Pos : Motor_Position) return String;
   procedure Log_Event
     (Kind : String; Label : String; Target : String := ""; Value : String := ""; Command : Command_Index := 0);
   procedure Record_Final_Trace (Scenario : JSON_Value; Name : String);
   procedure Report_Command_Executed (Index : Command_Index);
   procedure Reset_Position (Pos : Motor_Position);
   procedure Run_Action
     (Action      : JSON_Value;
      Submit      :
        access procedure (Command : Virtual_String; Succeeded : out Boolean; Command_ID : out Gcode_Command_ID);
      Submit_File : access procedure (Path : Virtual_String; Result : out Prunt.Gcode_Queues.File_Submission_Result);
      Cancel      : access procedure (Succeeded : out Boolean));
   procedure Run_Cancel_At (At_Time : Time; Cancel : access procedure (Succeeded : out Boolean));
   procedure Run_Expectations (Expect : JSON_Value);
   function To_Position (Pos : Motor_Position) return Position;
   procedure Wait_For_Event (Expected_Event : JSON_Value; Timeout : Time);
   procedure Wait_For_Gcode_Ready;
   procedure Wait_For_Motion (Minimum_New_Samples : Natural; Timeout : Time);
   procedure Wait_Until_Idle (Last_Command_Index : Command_Index);
   procedure Stop_Machine;

   Fail_Next_Stop : Boolean := False
   with Atomic;
   --  Make the next Stop_Machine stop the machine and then raise, as hardware that does not confirm the stop would.

   Unconfirmed_Stop_Message : constant String := "No reply to stop " & Character'Val (16#FF#) & ".";
   --  What that Stop_Machine raises with. A raw byte FF is never UTF-8, as a board can send in its error text.

   procedure Enable_Motor (Motor : Motor_Name);
   procedure Disable_Motor (Motor : Motor_Name);
   procedure Set_Fan_Duty_Cycle (Fan : Fan_Name; Duty_Cycle : PWM_Scale);
   procedure Reconfigure_Fan (Fan : Fan_Name; PWM_Frequency : Frequency);
   procedure Reconfigure_Low_Or_High_Side_Fan
     (Fan : Fan_Name; PWM_Frequency : Frequency; Use_High_Side_Switching : Boolean);
   function Get_Tachometer_Frequency (Tachometer : Tachometer_Name; Requires_Fresh : Boolean) return Frequency;
   function Get_Input_Switch_State (Switch : Input_Switch_Name) return Boolean;
   procedure Reconfigure_Heater
     (Heater : Heater_Name; Params : Heater_Parameters; Assigned_Thermistor : Thermistor_Name);
   procedure Set_Heater_Temperature (Heater : Heater_Name; Target : Temperature);
   procedure Autotune_Heater (Heater : Heater_Name; Params : Heater_Parameters; Assigned_Thermistor : Thermistor_Name);
   procedure Reconfigure_Thermistor (Thermistor : Thermistor_Name; Params : Thermistors.Thermistor_Parameters);
   function Get_Thermistor_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature;
   function Get_Board_Temperature (Probe : Board_Temperature_Probe_Name; Requires_Fresh : Boolean) return Temperature;
   procedure Turn_Power_Supply_On;
   procedure Turn_Power_Supply_Off;
   function Power_Supply_Is_On return Boolean;

   protected Power_Supply_State is
      procedure Set (New_Value : Boolean);
      function Get return Boolean;
   private
      Value : Boolean := True;
   end Power_Supply_State;

   protected Thermistor_State is
      procedure Set (New_Value : Temperature);
      function Get return Temperature;
   private
      Value : Temperature := 25.0 * celsius;
   end Thermistor_State;
   --  What the dummy thermistor reads. It stays at 25 C unless a "set_thermistor_temperature" action changes it.

   Hardware : constant Generic_Types.Hardware_Parameters :=
     (Motor_Hardware                   =>
        [others =>
           (Kind                      => Basic_Motor_Kind,
            Maximum_Delta_Per_Command => 1.0,
            Enable                    => Enable_Motor'Access,
            Disable                   => Disable_Motor'Access)],
      Fan_Hardware                     =>
        [Dummy_Fan           =>
           (Kind                            => Fixed_Switching_Kind,
            Set_Duty_Cycle                  => Set_Fan_Duty_Cycle'Access,
            Gcode_Index                     => 0,
            Reconfigure_Fixed_Switching_Fan => Reconfigure_Fan'Access,
            Maximum_PWM_Frequency           => 25_000.0 * hertz),
         Low_Side_Dummy_Fan  =>
           (Kind                                       => Low_Or_High_Side_Switching_Kind,
            Set_Duty_Cycle                             => Set_Fan_Duty_Cycle'Access,
            Gcode_Index                                => 1,
            Reconfigure_Low_Or_High_Side_Switching_Fan => Reconfigure_Low_Or_High_Side_Fan'Access,
            Maximum_Low_Side_PWM_Frequency             => 20_000.0 * hertz,
            Maximum_High_Side_PWM_Frequency            => 25_000.0 * hertz),
         High_Side_Dummy_Fan =>
           (Kind                                       => Low_Or_High_Side_Switching_Kind,
            Set_Duty_Cycle                             => Set_Fan_Duty_Cycle'Access,
            Gcode_Index                                => 2,
            Reconfigure_Low_Or_High_Side_Switching_Fan => Reconfigure_Low_Or_High_Side_Fan'Access,
            Maximum_Low_Side_PWM_Frequency             => 20_000.0 * hertz,
            Maximum_High_Side_PWM_Frequency            => 25_000.0 * hertz)],
      Tachometer_Hardware              => [others => (Get_Pulse_Frequency => Get_Tachometer_Frequency'Access)],
      Input_Switch_Hardware            =>
        [others => (Visible_To_User => True, Get_State => Get_Input_Switch_State'Access)],
      Heater_Hardware                  =>
        [others =>
           (Reconfigure     => Reconfigure_Heater'Access,
            Set_Temperature => Set_Heater_Temperature'Access,
            Autotune        => Autotune_Heater'Access,
            others          => <>)],
      Thermistor_Hardware              =>
        [others =>
           (Reconfigure => Reconfigure_Thermistor'Access, Get_Temperature => Get_Thermistor_Temperature'Access)],
      Board_Temperature_Probe_Hardware => [others => (Get_Temperature => Get_Board_Temperature'Access)],
      Power_Control_Hardware           =>
        (Turn_On  => Turn_Power_Supply_On'Access,
         Turn_Off => Turn_Power_Supply_Off'Access,
         Is_On    => Power_Supply_Is_On'Access));

   protected body Power_Supply_State is
      procedure Set (New_Value : Boolean) is
      begin
         Value := New_Value;
      end Set;

      function Get return Boolean is
      begin
         return Value;
      end Get;
   end Power_Supply_State;

   protected body Thermistor_State is
      procedure Set (New_Value : Temperature) is
      begin
         Value := New_Value;
      end Set;

      function Get return Temperature is
      begin
         return Value;
      end Get;
   end Thermistor_State;

   protected body Machine is
      procedure Raise_If_Stopped;

      procedure Raise_If_Stopped is
      begin
         if Stopped then
            raise Hardware_Communication_Error with "The integration machine is stopped.";
         end if;
      end Raise_If_Stopped;

      procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup) is
      begin
         Raise_If_Stopped;
         if Has_Pending_Loop_Setup then
            raise Program_Error with "Loop move setup was not consumed by the next command.";
         end if;
         Has_Pending_Loop_Setup := True;
         Pending_Loop_Setup := Setup;
      end Setup_For_Loop_Move;

      entry Enqueue (Command : Queued_Command) when Count < Command_Queue_Capacity or else Stopped is
      begin
         Raise_If_Stopped;
         Queue (Tail) :=
           (Kind         => Command_Item,
            Command      => Command,
            Is_Loop_Move => Has_Pending_Loop_Setup,
            Loop_Setup   => Pending_Loop_Setup);
         Has_Pending_Loop_Setup := False;
         Pending_Loop_Setup := (others => <>);
         Tail := (if Tail = Command_Queue_Capacity then 1 else Tail + 1);
         Count := Count + 1;
      end Enqueue;

      entry Record_Reset_Position (Pos : Motor_Position)
        when Count < Command_Queue_Capacity or else not Started or else Stopped
      is
      begin
         Raise_If_Stopped;
         if not Started and then Count = 0 then
            Last_Pos := To_Position (Pos);
            Started := True;
            Record_Event ("machine", "reset_position", Value => Reset_Position_Value (Pos), Command => Last_Command);
         else
            Queue (Tail) := (Kind => Reset_Position_Item, Reset_Pos => Pos);
            Tail := (if Tail = Command_Queue_Capacity then 1 else Tail + 1);
            Count := Count + 1;
         end if;
      end Record_Reset_Position;

      procedure Clear is
      begin
         Count := 0;
         Head := 1;
         Tail := 1;
         Started := False;
         Now := 0.0 * s;
         Last_Pos := [others => 0.0 * mm];
         Last_Motor_Pos := [others => 0.0];
         Last_Vel := [others => 0.0 * mm / s];
         Last_Accel := [others => 0.0 * mm / s**2];
         Last_Jerk := [others => 0.0 * mm / s**3];
         Last_Snap := [others => 0.0 * mm / s**4];
         Last_Command := 0;
         Has_Pending_Loop_Setup := False;
         Pending_Loop_Setup := (others => <>);
         Position_Offset := [others => 0.0 * mm];
         Max_Command_Offset := [others => 0.0 * mm];
         Samples.Clear;
         Events.Clear;
         Hold_Loops := False;
         Next_Loop_Travel := 0.0 * mm;
         Held_Loop := False;
         Stopped := False;
      end Clear;

      procedure Clear_Trace is
      begin
         Now := 0.0 * s;
         Last_Vel := [others => 0.0 * mm / s];
         Last_Accel := [others => 0.0 * mm / s**2];
         Last_Jerk := [others => 0.0 * mm / s**3];
         Last_Snap := [others => 0.0 * mm / s**4];
         Last_Command := 0;
         Samples.Clear;
         Events.Clear;
      end Clear_Trace;

      procedure Dequeue (Item : out Machine_Queue_Item; Found : out Boolean) is
      begin
         if Count = 0 then
            Item :=
              (Kind         => Command_Item,
               Command      => (Index => 0, Pos => [others => 0.0], Safe_Stop_After => True),
               Is_Loop_Move => False,
               Loop_Setup   => (others => <>));
            Found := False;
         else
            Item := Queue (Head);
            Head := (if Head = Command_Queue_Capacity then 1 else Head + 1);
            Count := Count - 1;
            Found := True;
         end if;
      end Dequeue;

      entry Wait_Until_Started when Started is
      begin
         null;
      end Wait_Until_Started;

      procedure Record_Event
        (Kind : String; Label : String; Target : String := ""; Value : String := ""; Command : Command_Index := 0) is
      begin
         Events.Append
           (Event'
              (T       => Now,
               Kind    => To_Unbounded_String (Kind),
               Label   => To_Unbounded_String (Label),
               Target  => To_Unbounded_String (Target),
               Value   => To_Unbounded_String (Value),
               Command => Command));
      end Record_Event;

      procedure Record_Executed_Command (Command : Queued_Command) is
         New_Pos     : constant Position := To_Position (Command.Pos);
         New_Vel     : Axial_Velocities;
         New_Accel   : Axial_Accelerations;
         New_Jerk    : Axial_Jerks;
         New_Snap    : Axial_Snaps;
         New_Crackle : Axial_Crackles;
      begin
         Now := Now + Sample_Period;

         for Axis in Axis_Name loop
            Max_Command_Offset (Axis) := Length'Max (Max_Command_Offset (Axis), abs Position_Offset (Axis));
            New_Vel (Axis) := (New_Pos (Axis) - Last_Pos (Axis)) / Sample_Period;
            New_Accel (Axis) := (New_Vel (Axis) - Last_Vel (Axis)) / Sample_Period;
            New_Jerk (Axis) := (New_Accel (Axis) - Last_Accel (Axis)) / Sample_Period;
            New_Snap (Axis) := (New_Jerk (Axis) - Last_Jerk (Axis)) / Sample_Period;
            New_Crackle (Axis) := (New_Snap (Axis) - Last_Snap (Axis)) / Sample_Period;
         end loop;

         Last_Pos := New_Pos;
         Last_Motor_Pos := Command.Pos;
         Last_Vel := New_Vel;
         Last_Accel := New_Accel;
         Last_Jerk := New_Jerk;
         Last_Snap := New_Snap;
         Last_Command := Command.Index;

         Samples.Append
           (Sample'
              (T            => Now,
               Position     => New_Pos,
               Velocity     => New_Vel,
               Acceleration => New_Accel,
               Jerk         => New_Jerk,
               Snap         => New_Snap,
               Crackle      => New_Crackle,
               Command      => Command.Index));
      end Record_Executed_Command;

      procedure Record_Executed_Loop_Command
        (Command     : Queued_Command;
         Setup       : Loop_Move_Setup;
         Tail        : Loop_Move_Tail_Array;
         Tail_Length : Loop_Move_Tail_Index;
         Timed_Out   : out Boolean)
      is
         Executed_Command : Queued_Command := Tail (Tail_Length);
         Any_Moving_Motor : Boolean := False;
      begin
         Timed_Out := False;

         for Motor in Motor_Name loop
            if Command.Pos (Motor) /= Last_Motor_Pos (Motor) then
               declare
                  Condition          : Generic_Types.Stop_Condition renames Setup.Stop_Conditions (Motor);
                  Trigger_Loop_Count : Loop_Move_Count;
                  Executed_Loops     : Loop_Move_Count;
               begin
                  Any_Moving_Motor := True;
                  --  A motor that watches no input runs the whole count, and is not timed out by reaching it.
                  Trigger_Loop_Count :=
                    (if not Condition.Watches_Input
                     then Setup.Maximum_Loop_Count
                     elsif Next_Loop_Travel > 0.0 * mm
                     then
                       Loop_Move_Count
                         (Dimensionless'Ceiling
                            (Next_Loop_Travel
                             / (abs (Command.Pos (Motor) - Last_Motor_Pos (Motor)) * Motor_Unit_Distance)))
                     else Loop_Move_Count (Input_Switch_Name'Pos (Condition.Input_Switch) + 1));
                  Timed_Out := @ or Trigger_Loop_Count > Setup.Maximum_Loop_Count;
                  Executed_Loops := Loop_Move_Count'Min (Trigger_Loop_Count, Setup.Maximum_Loop_Count);
                  Executed_Command.Pos (Motor) :=
                    Last_Motor_Pos (Motor)
                    + (Command.Pos (Motor) - Last_Motor_Pos (Motor)) * Dimensionless (Executed_Loops)
                    + (Tail (Tail_Length).Pos (Motor) - Command.Pos (Motor));
               end;
            else
               Executed_Command.Pos (Motor) := Last_Motor_Pos (Motor);
            end if;
         end loop;

         if not Any_Moving_Motor then
            raise Program_Error with "Loop move has no moving motor.";
         end if;
         Next_Loop_Travel := 0.0 * mm;

         Record_Executed_Command (Executed_Command);
      end Record_Executed_Loop_Command;

      procedure Record_Executed_Reset_Position (Pos : Motor_Position) is
         New_Pos : constant Position := To_Position (Pos);
      begin
         for Axis in Axis_Name loop
            Position_Offset (Axis) := @ + New_Pos (Axis) - Last_Pos (Axis);
         end loop;

         Last_Pos := New_Pos;
         Last_Motor_Pos := Pos;
         Last_Vel := [others => 0.0 * mm / s];
         Last_Accel := [others => 0.0 * mm / s**2];
         Last_Jerk := [others => 0.0 * mm / s**3];
         Last_Snap := [others => 0.0 * mm / s**4];
         Record_Event ("machine", "reset_position", Value => Reset_Position_Value (Pos), Command => Last_Command);
      end Record_Executed_Reset_Position;

      function Current_Time return Time is
      begin
         return Now;
      end Current_Time;

      function Current_Position return Position is
      begin
         return Last_Pos;
      end Current_Position;

      function Max_Position_Offset return Position is
      begin
         return [for Axis in Axis_Name => Length'Max (Max_Command_Offset (Axis), abs Position_Offset (Axis))];
      end Max_Position_Offset;

      function Current_Position_Offset return Position is
      begin
         return Position_Offset;
      end Current_Position_Offset;

      function Last_Executed return Command_Index is
      begin
         return Last_Command;
      end Last_Executed;

      function Sample_Count return Natural is
      begin
         return Natural (Samples.Length);
      end Sample_Count;

      function Event_Count return Natural is
      begin
         return Natural (Events.Length);
      end Event_Count;

      procedure Snapshot (Samples_Out : out Sample_Vectors.Vector; Events_Out : out Event_Vectors.Vector) is
      begin
         Samples_Out := Samples;
         Events_Out := Events;
      end Snapshot;

      procedure Hold_Loop_Moves is
      begin
         Hold_Loops := True;
         Record_Event ("machine", "hold_loop_moves");
      end Hold_Loop_Moves;

      function Holds_Loop_Moves return Boolean
      is (Hold_Loops);

      procedure Trigger_Next_Loop_Move_After (Travel : Length) is
      begin
         Next_Loop_Travel := Travel;
      end Trigger_Next_Loop_Move_After;

      procedure Start_Held_Loop (Command : Queued_Command) is
      begin
         Held_Loop := True;
         Held_Loop_Delta := [for Motor in Motor_Name => Command.Pos (Motor) - Last_Motor_Pos (Motor)];
         Record_Event ("machine", "loop_move_held", Command => Command.Index);
      end Start_Held_Loop;

      function Held_Loop_Running return Boolean
      is (Held_Loop);

      procedure Step_Held_Loop is
      begin
         if not Held_Loop then
            --  Stop_Hardware ended it since the caller checked.
            return;
         end if;

         Record_Executed_Command
           ((Index           => Last_Command,
             Pos             => [for Motor in Motor_Name => Last_Motor_Pos (Motor) + Held_Loop_Delta (Motor)],
             Safe_Stop_After => False));
      end Step_Held_Loop;

      procedure Stop is
      begin
         Stopped := True;
         Held_Loop := False;
         Count := 0;
         Head := 1;
         Tail := 1;
         Has_Pending_Loop_Setup := False;
         Pending_Loop_Setup := (others => <>);
         Record_Event ("machine", "stop", Command => Last_Command);
      end Stop;

      function Is_Stopped return Boolean
      is (Stopped);
   end Machine;

   protected body Controller_Task_State is
      procedure Clear is
      begin
         Has_Stopped := False;
         Stop_Message := Null_Unbounded_String;
      end Clear;

      function Message return String is
      begin
         return To_String (Stop_Message);
      end Message;

      procedure Mark_Stopped (Why : String) is
      begin
         if not Has_Stopped then
            Has_Stopped := True;
            Stop_Message := To_Unbounded_String (Why);
         end if;
      end Mark_Stopped;

      function Stopped return Boolean is
      begin
         return Has_Stopped;
      end Stopped;
   end Controller_Task_State;

   function Scenario_Count return Natural is
   begin
      return Integration_Test_Catalog.Scenario_Count;
   end Scenario_Count;

   function Scenario_Name (Index : Positive) return String is
   begin
      return Integration_Test_Catalog.Scenario_Name (Index);
   end Scenario_Name;

   function Matches_Filter (Name, Filter : String) return Boolean is
   begin
      return Integration_Test_Catalog.Matches_Filter (Name, Filter);
   end Matches_Filter;

   function Axis_Label (Axis : Axis_Name) return String is
   begin
      case Axis is
         when X_Axis =>
            return "X";

         when Y_Axis =>
            return "Y";

         when Z_Axis =>
            return "Z";

         when E_Axis =>
            return "E";
      end case;
   end Axis_Label;

   function Axis_Value (Pos : Position; Name : String) return Length is
   begin
      if Name = "X" then
         return Pos (X_Axis);
      elsif Name = "Y" then
         return Pos (Y_Axis);
      elsif Name = "Z" then
         return Pos (Z_Axis);
      elsif Name = "E" then
         return Pos (E_Axis);
      else
         raise Constraint_Error with "Unknown axis name: " & Name;
      end if;
   end Axis_Value;

   function Image (Value : Dimensionless) return String is
   begin
      return Ada.Strings.Fixed.Trim (Dimensionless'Image (Value), Ada.Strings.Both);
   end Image;

   function JSON_Length (Value : JSON_Value) return Length is (Dimensionless'(Value.Get) * mm);

   function JSON_Temperature (Value : JSON_Value) return Temperature is (Dimensionless'(Value.Get) * celsius);

   function JSON_Time (Value : JSON_Value) return Time is (Dimensionless'(Value.Get) * s);

   function Reset_Position_Value (Pos : Motor_Position) return String is
   begin
      return
        "X="
        & Image (Pos (X_Motor))
        & " Y="
        & Image (Pos (Y_Motor))
        & " Z="
        & Image (Pos (Z_Motor))
        & " E="
        & Image (Pos (E_Motor));
   end Reset_Position_Value;

   function To_Position (Pos : Motor_Position) return Position is
   begin
      return
        [X_Axis => Pos (X_Motor) * Motor_Unit_Distance,
         Y_Axis => Pos (Y_Motor) * Motor_Unit_Distance,
         Z_Axis => Pos (Z_Motor) * Motor_Unit_Distance,
         E_Axis => Pos (E_Motor) * Motor_Unit_Distance];
   end To_Position;

   procedure Assert (Condition : Boolean; Message : String) is
   begin
      if Controller_Task_State.Stopped then
         raise Program_Error with Controller_Task_State.Message;
      end if;

      if not Condition then
         raise Program_Error with Message;
      end if;
   end Assert;

   procedure Log_Event
     (Kind : String; Label : String; Target : String := ""; Value : String := ""; Command : Command_Index := 0) is
   begin
      Machine.Record_Event (Kind, Label, Target, Value, Command);
   end Log_Event;

   procedure Advance_By (Step : Time; Empty_Wait_Limit : Natural := Short_Empty_Wait_Limit) is
   begin
      Advance_To (Machine.Current_Time + Step, Empty_Wait_Limit);
   end Advance_By;

   procedure Advance_To (Target : Time; Empty_Wait_Limit : Natural := Short_Empty_Wait_Limit) is
      Item        : Machine_Queue_Item;
      Found       : Boolean;
      Empty_Waits : Natural := 0;
      Timed_Out   : Boolean;
      Loop_Tail   : Loop_Move_Tail_Array :=
        [others => (Index => Command_Index'First, Pos => [others => 0.0], Safe_Stop_After => True)];
      Tail_Length : Natural range 0 .. Hardware_Maximum_Loop_Move_Tail_Length := 0;
      Tail_Item   : Machine_Queue_Item;
      Tail_Found  : Boolean;
   begin
      while Machine.Current_Time < Target loop
         Assert (not Controller_Task_State.Stopped, Controller_Task_State.Message);
         if Machine.Held_Loop_Running then
            Found := False;
         else
            Machine.Dequeue (Item, Found);
         end if;

         if Found then
            case Item.Kind is
               when Command_Item        =>
                  if Item.Is_Loop_Move then
                     Tail_Length := 0;
                     loop
                        Machine.Dequeue (Tail_Item, Tail_Found);
                        if Tail_Found then
                           Assert (Tail_Item.Kind = Command_Item, "A loop move tail contains a position reset.");
                           Assert
                             (Tail_Length < Hardware_Maximum_Loop_Move_Tail_Length,
                              "A loop move tail exceeds the advertised hardware maximum.");
                           Tail_Length := @ + 1;
                           Loop_Tail (Tail_Length) := Tail_Item.Command;
                           exit when Tail_Item.Command.Safe_Stop_After;
                        else
                           Assert (not Controller_Task_State.Stopped, Controller_Task_State.Message);
                           --  Stop_Hardware discards the rest of the tail.
                           exit when Machine.Is_Stopped;
                           delay 0.001;
                        end if;
                     end loop;

                     if Machine.Is_Stopped then
                        null;
                     elsif Machine.Holds_Loop_Moves then
                        Machine.Start_Held_Loop (Item.Command);
                     else
                        Machine.Record_Executed_Loop_Command
                          (Item.Command, Item.Loop_Setup, Loop_Tail, Loop_Move_Tail_Index (Tail_Length), Timed_Out);
                        Assert (not Timed_Out, "A loop move exceeded its maximum loop count.");
                        Report_Command_Executed (Loop_Tail (Tail_Length).Index);
                     end if;
                  else
                     Machine.Record_Executed_Command (Item.Command);
                     Report_Command_Executed (Item.Command.Index);
                  end if;

               when Reset_Position_Item =>
                  Machine.Record_Executed_Reset_Position (Item.Reset_Pos);
            end case;
            Empty_Waits := 0;
         elsif Machine.Held_Loop_Running then
            Machine.Step_Held_Loop;
            Empty_Waits := 0;
         else
            Empty_Waits := Empty_Waits + 1;
            exit when Empty_Waits > Empty_Wait_Limit;
            delay 0.001;
         end if;
      end loop;
   end Advance_To;

   procedure Advance_Until_Idle (Timeout : Time) is
      Sim_Deadline          : constant Time := Machine.Current_Time + Timeout;
      Wall_Deadline         : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (120.0));
      Last_Pos              : Position := Machine.Current_Position;
      Start_Event_Count     : constant Natural := Machine.Event_Count;
      Start_Sample_Count    : constant Natural := Machine.Sample_Count;
      Stable_Position_Count : Natural := 0;

      function Same_Position (Left, Right : Position) return Boolean;

      function Same_Position (Left, Right : Position) return Boolean is
      begin
         for Axis in Axis_Name loop
            if abs (Left (Axis) - Right (Axis)) > 1.0E-5 * mm then
               return False;
            end if;
         end loop;

         return True;
      end Same_Position;
   begin
      loop
         Advance_By (0.01 * s);

         declare
            Current_Event_Count : constant Natural := Machine.Event_Count;
            Had_Activity        : constant Boolean :=
              Machine.Sample_Count > Start_Sample_Count or else Current_Event_Count > Start_Event_Count;
         begin
            if Had_Activity and then Same_Position (Machine.Current_Position, Last_Pos) then
               Stable_Position_Count := Stable_Position_Count + 1;
            else
               Stable_Position_Count := 0;
            end if;
         end;

         Last_Pos := Machine.Current_Position;

         exit when Stable_Position_Count >= Idle_Stable_Position_Count;
         Assert (Machine.Current_Time <= Sim_Deadline, "Timed out waiting for deterministic machine to become idle.");
         Assert (Ada.Calendar.Clock < Wall_Deadline, "Wall-clock guard expired waiting for deterministic machine.");
      end loop;
   end Advance_Until_Idle;
   procedure Enqueue_Command (Command : Queued_Command) is
   begin
      Machine.Enqueue (Command);
   end Enqueue_Command;

   procedure Setup_For_Loop_Move (Setup : Loop_Move_Setup) is
   begin
      Machine.Setup_For_Loop_Move (Setup);
   end Setup_For_Loop_Move;

   procedure Reset_Position (Pos : Motor_Position) is
   begin
      Machine.Record_Reset_Position (Pos);
   end Reset_Position;

   procedure Wait_Until_Idle (Last_Command_Index : Command_Index) is
      Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (10.0));
   begin
      while Machine.Last_Executed < Last_Command_Index loop
         if Machine.Is_Stopped then
            raise Hardware_Communication_Error with "The integration machine is stopped.";
         end if;
         Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for command" & Last_Command_Index'Image);
         delay 0.001;
      end loop;
   end Wait_Until_Idle;

   procedure Stop_Machine is
   begin
      Machine.Stop;
      if Fail_Next_Stop then
         Fail_Next_Stop := False;
         raise Hardware_Communication_Error with Unconfirmed_Stop_Message;
      end if;
   end Stop_Machine;

   function Event_Kind_Count (Kind : String) return Natural is
      Samples : Sample_Vectors.Vector;
      Events  : Event_Vectors.Vector;
      Count   : Natural := 0;
   begin
      Machine.Snapshot (Samples, Events);
      for E of Events loop
         if To_String (E.Kind) = Kind then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Event_Kind_Count;

   function Event_Match_Count
     (Kind : String; Label : String := ""; Target : String := ""; Value : String := "") return Natural
   is
      Samples : Sample_Vectors.Vector;
      Events  : Event_Vectors.Vector;
      Count   : Natural := 0;
   begin
      Machine.Snapshot (Samples, Events);
      for E of Events loop
         if To_String (E.Kind) = Kind
           and then To_String (E.Label) = Label
           and then To_String (E.Target) = Target
           and then To_String (E.Value) = Value
         then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Event_Match_Count;

   function Expected_Controller_Failure_Contains (Scenario : JSON_Value) return String is
   begin
      if Scenario.Has_Field ("expect") then
         declare
            Expect : constant JSON_Value := Scenario.Get ("expect");
         begin
            if Expect.Has_Field ("controller_failure_contains") then
               return
                 VSS.Strings.Conversions.To_UTF_8_String
                   (Virtual_String'(Expect.Get ("controller_failure_contains").Get));
            end if;
         end;
      end if;

      return "";
   end Expected_Controller_Failure_Contains;

   function Expected_Event_Field (Expected_Event : JSON_Value; Field : String) return String is
   begin
      if Expected_Event.Has_Field (+Field) then
         return VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Expected_Event.Get (+Field)));
      else
         return "";
      end if;
   end Expected_Event_Field;

   function Event_Tuple_Image (Kind, Label, Target, Value : String) return String is
   begin
      return Kind & "/" & Label & "/" & Target & "/" & Value;
   end Event_Tuple_Image;

   function Matches_Event_Tuple (Actual : Event; Expected_Event : JSON_Value) return Boolean is
   begin
      return
        To_String (Actual.Kind) = Expected_Event_Field (Expected_Event, "kind")
        and then To_String (Actual.Label) = Expected_Event_Field (Expected_Event, "label")
        and then To_String (Actual.Target) = Expected_Event_Field (Expected_Event, "target")
        and then To_String (Actual.Value) = Expected_Event_Field (Expected_Event, "value");
   end Matches_Event_Tuple;

   function Expected_Event_Tuple_Image (Expected_Event : JSON_Value) return String is
   begin
      return
        Event_Tuple_Image
          (Expected_Event_Field (Expected_Event, "kind"),
           Expected_Event_Field (Expected_Event, "label"),
           Expected_Event_Field (Expected_Event, "target"),
           Expected_Event_Field (Expected_Event, "value"));
   end Expected_Event_Tuple_Image;

   function Find_Scenario_Path (Name : String) return String is
   begin
      return Integration_Test_Catalog.Find_Scenario_Path (Name);
   end Find_Scenario_Path;

   function Get_Extra_HTTP_Content (Name : Virtual_String) return access constant Ada.Streams.Stream_Element_Array is
   begin
      pragma Unreferenced (Name);
      return null;
   end Get_Extra_HTTP_Content;

   procedure Add_Override
     (Result : in out Config.Config_Override_Vectors.Vector;
      Owner  : String;
      Path   : Config.Config_Data_Paths.Vector;
      Value  : JSON_Value) is
   begin
      Result.Append (Config.Config_Override'(Owner => +Owner, Path => Path, Value => Value));
   end Add_Override;

   function Build_Config_Overrides return Config.Config_Override_Vectors.Vector is
      use Config;
      Result : Config_Override_Vectors.Vector;
      type Virtual_String_Array is array (Positive range <>) of Virtual_String;
      Axes   : constant Virtual_String_Array := [+"X_AXIS", +"Y_AXIS", +"Z_AXIS"];
      Motors : constant Virtual_String_Array := [+"X_MOTOR", +"Y_MOTOR", +"Z_MOTOR", +"E_MOTOR"];
   begin
      Add_Override (Result, "Basic Config", ["Prunt", "Enabled"], Create (True));

      for Axis of Axes loop
         Add_Override
           (Result, "Homing", ["Homing", "Axes", Axis, "Homing_Method", "Kind", "Selected"], Create (+"Set_To_Value"));
      end loop;

      for Motor of Motors loop
         Add_Override (Result, "Motor Drivers", ["Motors", Motor, "Enabled"], Create (True));
         Add_Override
           (Result,
            "Motor Drivers",
            ["Motors",
             Motor,
             "Motion_Units",
             "Kind",
             "Children",
             "Direct_Entry",
             "Direct_Entry",
             "Distance_Per_Rotation"],
            Create (Long_Float (Motor_Unit_Distance / mm)));
      end loop;

      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Workspace_Bounds", "Kind", "Children", "Rectangular", "Upper_X"],
         Create (Long_Float'(300.0)));
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Workspace_Bounds", "Kind", "Children", "Rectangular", "Upper_Y"],
         Create (Long_Float'(300.0)));
      Add_Override (Result, "Kinematics", ["Kinematics", "Workspace_Bounds", "Upper_Z"], Create (Long_Float'(300.0)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Workspace_Bounds", "Lower_E"], Create (Long_Float'(-1.0E100)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Workspace_Bounds", "Upper_E"], Create (Long_Float'(1.0E100)));
      Add_Override (Result, "Kinematics", ["Kinematics", "Maximum_Tangential_Velocity"], Create (Long_Float'(250.0)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Axial_Velocity_Limits", "X_AXIS"], Create (Long_Float'(250.0)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Axial_Velocity_Limits", "Y_AXIS"], Create (Long_Float'(250.0)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Axial_Velocity_Limits", "Z_AXIS"], Create (Long_Float'(25.0)));
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Axial_Velocity_Limits", "E_AXIS"], Create (Long_Float'(80.0)));
      --  E reaches 80 mm/s in 0.4 s, so that changing the live flow scale over its whole range takes under 5 s, which
      --  the Kinematics module requires.
      Add_Override
        (Result, "Kinematics", ["Kinematics", "Axial_Acceleration_Limits", "E_AXIS"], Create (Long_Float'(200.0)));
      for Axis of Axes loop
         Add_Override
           (Result,
            "Kinematics",
            ["Kinematics",
             "Cornering",
             "Kind",
             "Children",
             "Stereographic",
             "Stereographic_Params",
             "Axial_Deviation_Limits",
             Axis],
            Create (Long_Float'(0.02)));
      end loop;
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics",
          "Cornering",
          "Kind",
          "Children",
          "Stereographic",
          "Stereographic_Params",
          "Maximum_Corner_Miss_Distance"],
         Create (Long_Float'(0.02)));
      for Axis of Axes loop
         Add_Override
           (Result, "Kinematics", ["Kinematics", "Axial_Acceleration_Limits", Axis], Create (Long_Float'(5_000.0)));
         Add_Override
           (Result, "Kinematics", ["Kinematics", "Axial_Jerk_Limits", Axis], Create (Long_Float'(500_000.0)));
         Add_Override
           (Result, "Kinematics", ["Kinematics", "Axial_Snap_Limits", Axis], Create (Long_Float'(500_000_000.0)));
         Add_Override
           (Result,
            "Kinematics",
            ["Kinematics", "Axial_Crackle_Limits", Axis],
            Create (Long_Float'(500_000_000_000.0)));
      end loop;
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Kinematics_Kind", "Kind", "Children", "Cartesian", "Cartesian", "X_MOTOR"],
         Create (+"X_AXIS"));
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Kinematics_Kind", "Kind", "Children", "Cartesian", "Cartesian", "Y_MOTOR"],
         Create (+"Y_AXIS"));
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Kinematics_Kind", "Kind", "Children", "Cartesian", "Cartesian", "Z_MOTOR"],
         Create (+"Z_AXIS"));
      Add_Override
        (Result,
         "Kinematics",
         ["Kinematics", "Kinematics_Kind", "Kind", "Children", "Cartesian", "Cartesian", "E_MOTOR"],
         Create (+"E_AXIS"));

      Add_Override
        (Result,
         "Thermistors",
         ["Thermistors", "DUMMY_THERMISTOR", "Minimum_Temperature"],
         Create (Long_Float'(-20.0)));
      Add_Override
        (Result,
         "Thermistors",
         ["Thermistors", "DUMMY_THERMISTOR", "Maximum_Temperature"],
         Create (Long_Float'(300.0)));

      return Result;
   end Build_Config_Overrides;

   Integration_Config_Path        : constant String := "integration_test_config.json";
   Integration_Interpolation_Time : constant Time := Sample_Period;

   Harness_Elaborated : Boolean := False;
   --  Set by this package body's statements. Get_Board_Specific_Documentation is defined after the instantiation, as a
   --  board may do, so the controller must not call it while its instance elaborates.

   Documentation_Called_While_Elaborating : Boolean := False;

   Documented_Option_Module : constant String := "Machine Name";
   Documented_Option_Path   : constant Config.Config_Data_Paths.Vector := [+"Machine_Name", +"Name"];
   Harness_Documentation    : constant String := "Integration harness documentation for the machine name.";
   --  Get_Board_Specific_Documentation documents only the option with this module name and path, so that scenarios can
   --  check that the served schema includes board-specific documentation once the controller has started.

   package Controller_Instance is new
     Prunt.Controller
       (Generic_Types                           => Generic_Types,
        Hardware                                => Hardware,
        Interpolation_Time                      => Integration_Interpolation_Time,
        Maximum_Loop_Move_Tail_Length           => Hardware_Maximum_Loop_Move_Tail_Length,
        Enqueue_Command                         => Enqueue_Command,
        Setup_For_Loop_Move                     => Setup_For_Loop_Move,
        Reset_Position                          => Reset_Position,
        Wait_Until_Idle                         => Wait_Until_Idle,
        Stop_Hardware                           => Stop_Machine,
        Start_Hardware                          => Machine.Clear,
        Config_Path                             => Integration_Config_Path,
        Config_Overrides                        => Build_Config_Overrides,
        Get_Extra_HTTP_Content                  => Get_Extra_HTTP_Content,
        Get_Board_Specific_Documentation        => Get_Board_Specific_Documentation,
        Executed_Command_Position_Ring_Capacity => 65_536,
        Print_Time_Estimate_Settings            =>
          (Memory          => 20 * Prunt.Print_Time_Estimates.Bytes_Per_Knot,
           Refine_Error    => 0.001 * s,
           Refine_Interval => 0.2));
   --  The print-time estimate keeps 20 points, so that a file of a few hundred lines merges lines and is estimated
   --  again while it runs.

   function Get_Board_Specific_Documentation
     (Module_Name : Virtual_String; Path : Config.Config_Data_Paths.Vector) return Virtual_String is
   begin
      if not Harness_Elaborated then
         Documentation_Called_While_Elaborating := True;
         return +"";
      end if;

      return
        (if VSS.Strings.Conversions.To_UTF_8_String (Module_Name) = Documented_Option_Module
           and then Config.Config_Data_Paths."=" (Path, Documented_Option_Path)
         then +Harness_Documentation
         else +"");
   end Get_Board_Specific_Documentation;

   procedure Report_Command_Executed (Index : Command_Index) is
   begin
      Controller_Instance.Report_Last_Command_Executed (Index);
   end Report_Command_Executed;

   procedure Write_Gcode_File (Action : JSON_Value; Path : Virtual_String);
   --  Write Action's "commands", then its "repeated_commands" "repeat_count" times, to Path, if it has commands. With
   --  "latin_1" set, the "commands" are written in Latin-1 rather than UTF-8, for a file that is not valid UTF-8.

   procedure Write_Gcode_File (Action : JSON_Value; Path : Virtual_String) is
   begin
      if Action.Has_Field ("commands") then
         declare
            File    : Prunt.Mockable.Text_IO.File_Type;
            Latin_1 : constant Boolean := Action.Has_Field ("latin_1") and then Boolean'(Action.Get ("latin_1").Get);
         begin
            Prunt.Mockable.Text_IO.Create
              (File, Prunt.Mockable.Text_IO.Out_File, VSS.Strings.Conversions.To_UTF_8_String (Path));
            for Command of Action.Get_Array ("commands") loop
               declare
                  Line : constant String :=
                    VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Command.Get));
               begin
                  Log_Event ("gcode", "write_gcode_file_line", Value => Line);
                  if Latin_1 then
                     Prunt.Mockable.Text_IO.Put_Line (File, Ada.Strings.UTF_Encoding.Strings.Decode (Line));
                  else
                     Prunt.Mockable.Text_IO.Put_Line (File, Line);
                  end if;
               end;
            end loop;

            --  Optional "repeated_commands" are appended "repeat_count" times after "commands", for files long
            --  enough to fill the planner's queues. They are logged once rather than per written line.
            if Action.Has_Field ("repeated_commands") then
               declare
                  Repeat_Count : constant Natural := Natural'(Action.Get ("repeat_count").Get);
               begin
                  for Command of Action.Get_Array ("repeated_commands") loop
                     Log_Event
                       ("gcode",
                        "write_repeated_gcode_file_line",
                        Target => Ada.Strings.Fixed.Trim (Repeat_Count'Image, Ada.Strings.Both),
                        Value  => VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Command.Get)));
                  end loop;

                  for Repeat in 1 .. Repeat_Count loop
                     for Command of Action.Get_Array ("repeated_commands") loop
                        Prunt.Mockable.Text_IO.Put_Line
                          (File, VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Command.Get)));
                     end loop;
                  end loop;
               end;
            end if;
            Prunt.Mockable.Text_IO.Close (File);
         end;
      end if;
   end Write_Gcode_File;

   Samples_At_File_Submit : Natural := 0;
   --  The trace length when the last G-code file was submitted, from which the "estimate" expectation measures the
   --  file's executed time.

   Manual_Estimate_Recorded : Boolean := False;
   Manual_Estimate_Time     : Time := 0.0 * s;
   --  The estimated time that the last accepted "estimate_gcode_file" action recorded.

   Progress_Recorded  : Boolean := False;
   Progress_Samples   : Natural := 0;
   Progress_Remaining : Time := 0.0 * s;
   Progress_Error     : Time := 0.0 * s;
   --  What the "record_estimate_progress" action read: the trace length, and the estimated time left of the running
   --  file and how far it may be from the planner's.

   procedure Wait_For_Gcode_Ready is
      Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (20.0));
   begin
      while not Controller_Instance.Ready_For_Gcode loop
         Advance_By (0.005 * s, 20);
         delay 0.001;
         Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for controller G-code processor.");
      end loop;
   end Wait_For_Gcode_Ready;

   procedure Wait_For_Motion (Minimum_New_Samples : Natural; Timeout : Time) is
      Start_Sample_Count : constant Natural := Machine.Sample_Count;
      Target_Samples     : constant Natural := Start_Sample_Count + Minimum_New_Samples;
      Deadline           : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
   begin
      while Machine.Sample_Count < Target_Samples loop
         Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
         delay 0.001;
         Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for deterministic motion samples.");
      end loop;
   end Wait_For_Motion;

   procedure Wait_For_Event (Expected_Event : JSON_Value; Timeout : Time) is
      Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
   begin
      while Event_Match_Count
              (Expected_Event_Field (Expected_Event, "kind"),
               Expected_Event_Field (Expected_Event, "label"),
               Expected_Event_Field (Expected_Event, "target"),
               Expected_Event_Field (Expected_Event, "value"))
        = 0
      loop
         Advance_By (0.002 * s);
         delay 0.001;
         Assert
           (Ada.Calendar.Clock < Deadline,
            "Timed out waiting for event " & Expected_Event_Tuple_Image (Expected_Event) & ".");
      end loop;
   end Wait_For_Event;

   procedure Run_Cancel_At (At_Time : Time; Cancel : access procedure (Succeeded : out Boolean)) is
   begin
      Advance_To (At_Time, Cancel_Empty_Wait_Limit);
      Assert
        (Machine.Current_Time >= At_Time,
         "Timed out waiting for motion before cancellation time " & Image (At_Time / s) & "s.");
      Log_Event ("cancel", "cancel_requested");

      declare
         protected Cancel_Result is
            procedure Set (Value : Boolean);
            function Done return Boolean;
            function Succeeded return Boolean;
         private
            Is_Done : Boolean := False;
            Success : Boolean := False;
         end Cancel_Result;

         protected body Cancel_Result is
            procedure Set (Value : Boolean) is
            begin
               Success := Value;
               Is_Done := True;
            end Set;

            function Done return Boolean is
            begin
               return Is_Done;
            end Done;

            function Succeeded return Boolean is
            begin
               return Success;
            end Succeeded;
         end Cancel_Result;

         task Canceller;

         task body Canceller is
            Success : Boolean := False;
         begin
            Cancel (Success);
            Cancel_Result.Set (Success);
         exception
            when others =>
               Cancel_Result.Set (False);
         end Canceller;

         Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (10.0));
      begin
         while not Cancel_Result.Done loop
            Advance_By (0.002 * s);
            delay 0.001;
            if Ada.Calendar.Clock >= Deadline then
               --  Leaving this block waits for Canceller, so a stuck cancellation would otherwise hang the scenario
               --  instead of failing it.
               abort Canceller;
               Assert (False, "Timed out waiting for cancellation to complete.");
            end if;
         end loop;

         Assert (Cancel_Result.Succeeded, "Controller rejected cancellation.");
      end;
      Log_Event ("cancel", "cancel_completed");
   end Run_Cancel_At;

   Config_Saves_At_Record : Config.Save_Counter := 0;
   --  The controller's count of stored config saves when the last "record_config_saves" action ran.

   procedure Run_Action
     (Action      : JSON_Value;
      Submit      :
        access procedure (Command : Virtual_String; Succeeded : out Boolean; Command_ID : out Gcode_Command_ID);
      Submit_File : access procedure (Path : Virtual_String; Result : out Prunt.Gcode_Queues.File_Submission_Result);
      Cancel      : access procedure (Succeeded : out Boolean))
   is
      Kind : constant String := VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("kind").Get));
   begin
      if Kind = "record_config_saves" then
         --  Remember how many times the stored config has been saved, for a later "check_config_saves".
         Config_Saves_At_Record := Controller_Instance.Get_Config_Save_Count;
      elsif Kind = "check_config_saves" then
         --  Check that the stored config has been saved "count" times since the last "record_config_saves".
         declare
            use type Config.Save_Counter;

            Expected : constant Config.Save_Counter := Config.Save_Counter (Natural'(Action.Get ("count").Get));
            Saves    : constant Config.Save_Counter :=
              Controller_Instance.Get_Config_Save_Count - Config_Saves_At_Record;
         begin
            Assert
              (Saves = Expected,
               "The stored config was saved" & Saves'Image & " times, expected" & Expected'Image & ".");
         end;
      elsif Kind = "submit_gcode" then
         declare
            Command    : constant Virtual_String := Action.Get ("command").Get;
            Success    : Boolean := False;
            Command_ID : Gcode_Command_ID;
            Deadline   : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Submit_Timeout_S);
         begin
            Log_Event ("gcode", "submit_gcode", Value => VSS.Strings.Conversions.To_UTF_8_String (Command));

            while not Success loop
               Submit (Command, Success, Command_ID);
               exit when Success;
               Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
               Assert (Ada.Calendar.Clock < Deadline, "Timed out submitting G-code command.");
            end loop;

            Assert
              (Success, "Controller rejected G-code command: " & VSS.Strings.Conversions.To_UTF_8_String (Command));
            Assert (Command_ID /= 0, "Controller accepted a G-code command without assigning an ID.");
            Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
         end;
      elsif Kind = "submit_control" then
         --  Parse "body", an object, as a machine control request to control/"action", as the web server does, and
         --  submit it. With "expect_result", one of "accepted", "applied", "rejected", "control_busy", "gcode_busy",
         --  "machine_busy", "queue_claimed" and "unavailable", check what the first submission returns. Otherwise
         --  submit it again while the controller is busy, until it is accepted or applied.
         declare
            use type Prunt.Machine_Control.Parse_Outcome;
            use type Prunt.Machine_Control.Submission_Result;

            Action_Name  : constant String :=
              VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("action").Get));
            Request_Body : constant String :=
              (if Action.Has_Field ("body")
               then VSS.Strings.Conversions.To_UTF_8_String (Write (Action.Get ("body")))
               else "");
            Parsed       : constant Prunt.Machine_Control.Parse_Result :=
              Controller_Instance.Parse_Machine_Control (Action_Name, Request_Body);
            Result       : Prunt.Machine_Control.Submission_Result;
            Command_ID   : Gcode_Command_ID;
            Message      : Virtual_String;
            Deadline     : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Submit_Timeout_S);
         begin
            Log_Event ("control", "submit_control", Target => Action_Name, Value => Request_Body);
            if Parsed.Outcome /= Prunt.Machine_Control.Parsed then
               Assert
                 (False,
                  "Controller refused control request "
                  & Action_Name
                  & ": "
                  & VSS.Strings.Conversions.To_UTF_8_String (Parsed.Message));
            end if;

            loop
               Controller_Instance.Submit_Machine_Control (Parsed.Parsed_Request, Result, Command_ID, Message);
               exit when
                 Result
                 in Prunt.Machine_Control.Accepted | Prunt.Machine_Control.Applied | Prunt.Machine_Control.Rejected
                 or else Action.Has_Field ("expect_result");
               Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
               Assert (Ada.Calendar.Clock < Deadline, "Timed out submitting control request " & Action_Name & ".");
            end loop;

            if Action.Has_Field ("expect_result") then
               declare
                  Expected : constant String :=
                    VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("expect_result").Get));
                  Actual   : constant String :=
                    (case Result is
                       when Prunt.Machine_Control.Accepted     => "accepted",
                       when Prunt.Machine_Control.Applied      => "applied",
                       when Prunt.Machine_Control.Rejected     => "rejected",
                       when Prunt.Machine_Control.Control_Busy => "control_busy",
                       when Prunt.Machine_Control.Gcode_Busy   => "gcode_busy",
                       when Prunt.Machine_Control.Machine_Busy => "machine_busy",
                       when Prunt.Machine_Control.Queue_Claimed => "queue_claimed",
                       when Prunt.Machine_Control.Unavailable  => "unavailable");
               begin
                  Assert
                    (Actual = Expected,
                     "Control request " & Action_Name & " returned " & Actual & ", expected " & Expected & ".");
               end;
            else
               Assert
                 (Result /= Prunt.Machine_Control.Rejected,
                  "Controller rejected control request "
                  & Action_Name
                  & ": "
                  & VSS.Strings.Conversions.To_UTF_8_String (Message));
            end if;

            Assert
              ((Result = Prunt.Machine_Control.Accepted) = (Command_ID /= 0),
               "Controller assigned an ID to a control request exactly when it accepted it.");
            Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
         end;
      elsif Kind = "submit_gcode_file" then
         declare
            use all type Prunt.Gcode_Queues.File_Submission_Result;

            Path       : Virtual_String := Prunt.Next_Test_Filename;
            Submission : Prunt.Gcode_Queues.File_Submission_Result;
         begin
            if Action.Has_Field ("path") then
               Path := Action.Get ("path").Get;
            end if;

            Write_Gcode_File (Action, Path);

            Log_Event ("gcode", "submit_gcode_file", Value => VSS.Strings.Conversions.To_UTF_8_String (Path));
            if Action.Has_Field ("expect_rejected") and then Boolean'(Action.Get ("expect_rejected").Get) then
               --  Check once, without advancing the simulated machine, that the controller refuses the file, as it
               --  does while another file is queued or running.
               Submit_File (Path, Submission);
               Assert
                 (Submission = Queue_Busy,
                  "The controller did not refuse a G-code file as busy while another was queued or running: "
                  & Submission'Image);
               return;
            end if;
            Samples_At_File_Submit := Machine.Sample_Count;
            declare
               Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Submit_Timeout_S);
            begin
               loop
                  Submit_File (Path, Submission);
                  exit when Submission /= Queue_Busy;
                  Advance_By (0.002 * s, Submit_Empty_Wait_Limit);
                  Assert (Ada.Calendar.Clock < Deadline, "Timed out submitting G-code file.");
               end loop;
            end;
            Assert
              (Submission = File_Queued,
               "Controller rejected G-code file: "
               & VSS.Strings.Conversions.To_UTF_8_String (Path)
               & ": "
               & Submission'Image);
         end;
      elsif Kind = "estimate_gcode_file" then
         --  Write "commands" to a new file, or use "path", and ask the controller to estimate it without running it.
         --  With "expect_rejected", check that it refuses, as it does while G-code is queued or running. Otherwise
         --  wait, without advancing the simulated machine, for the estimate and record its time for the "estimate"
         --  expectation's "manual_time_matches_samples_within". A later "submit_gcode_file" can run the same file by
         --  its "path".
         declare
            use all type Prunt.Print_Time_Estimates.Estimate_Phase;
            use all type Prunt.Gcode_Queues.File_Submission_Result;

            Path       : Virtual_String := Prunt.Next_Test_Filename;
            Submission : Prunt.Gcode_Queues.File_Submission_Result;
            Deadline   : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (60.0));
            Estimate   : Controller_Instance.Print_Time_Estimate;
         begin
            if Action.Has_Field ("path") then
               Path := Action.Get ("path").Get;
            end if;
            Write_Gcode_File (Action, Path);
            Log_Event ("estimate", "estimate_gcode_file", Value => VSS.Strings.Conversions.To_UTF_8_String (Path));
            Controller_Instance.Submit_Print_Time_Estimate (Path, Submission);

            if Action.Has_Field ("expect_rejected") and then Boolean'(Action.Get ("expect_rejected").Get) then
               Assert
                 (Submission = Queue_Busy,
                  "The controller did not refuse an estimate as busy while G-code was queued or running: "
                  & Submission'Image);
            else
               Assert
                 (Submission = File_Queued,
                  "The controller refused to estimate an idle file: " & Submission'Image);
               loop
                  Estimate := Controller_Instance.Get_Print_Time_Estimate;
                  exit when Estimate.File_Name = Path and then Estimate.Phase in Estimated | Estimate_Cancelled;
                  Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for the manual estimate.");
                  delay 0.02;
               end loop;
               Assert
                 (Estimate.Phase = Estimated,
                  "The manual estimate was cancelled: "
                  & VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));
               Manual_Estimate_Recorded := True;
               Manual_Estimate_Time := Estimate.Known_Time;
               Log_Event
                 ("estimate",
                  "manual",
                  Value => VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));
            end if;
         end;
      elsif Kind = "replace_gcode_file" then
         --  Write "commands" to the file at "path", as an upload that replaces it does, and tell the controller, as
         --  the web server does. With "expect_estimate_kept", check whether the latest print-time estimate is still
         --  of that path: true when a file running from it was estimated, false when the estimate is dropped.
         declare
            use all type Prunt.Print_Time_Estimates.Estimate_Phase;

            Path     : constant Virtual_String := Action.Get ("path").Get;
            Estimate : Controller_Instance.Print_Time_Estimate;
         begin
            Write_Gcode_File (Action, Path);
            Log_Event ("gcode", "replace_gcode_file", Value => VSS.Strings.Conversions.To_UTF_8_String (Path));
            Controller_Instance.Forget_Replaced_File (Path);
            if Action.Has_Field ("expect_estimate_kept") then
               Estimate := Controller_Instance.Get_Print_Time_Estimate;
               Assert
                 ((Estimate.Phase /= No_Estimate and then Estimate.File_Name = Path)
                  = Boolean'(Action.Get ("expect_estimate_kept").Get),
                  "After the file was replaced, the latest print-time estimate was: "
                  & VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));
            end if;
         end;
      elsif Kind = "real_time_delay" then
         --  Let controller tasks run without advancing the simulated machine. The step generator stops once the
         --  hardware queue is full, so the planner and G-code processor can fill their queues ahead of motion.
         delay Duration (JSON_Time (Action.Get ("duration_s")) / s);
      elsif Kind = "advance_to_s" then
         Advance_To (JSON_Time (Action.Get ("time_s")), Long_Empty_Wait_Limit);
      elsif Kind = "advance_by_s" then
         Advance_By (JSON_Time (Action.Get ("duration_s")), Long_Empty_Wait_Limit);
      elsif Kind = "wait_for_motion" then
         declare
            Sample_Count : Natural := 1;
            Timeout      : Time := 60.0 * s;
         begin
            if Action.Has_Field ("sample_count") then
               Sample_Count := Natural'(Action.Get ("sample_count").Get);
            end if;
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;

            Wait_For_Motion (Sample_Count, Timeout);
         end;
      elsif Kind = "wait_for_event" then
         declare
            Timeout : Time := 10.0 * s;
         begin
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;

            Wait_For_Event (Action.Get ("event"), Timeout);
         end;
      elsif Kind = "cancel_at_s" then
         Run_Cancel_At (JSON_Time (Action.Get ("time_s")), Cancel);
      elsif Kind = "set_thermistor_temperature" then
         Thermistor_State.Set (JSON_Temperature (Action.Get ("temperature_c")));
      elsif Kind = "trigger_next_loop_move_after" then
         --  The next loop move stops once it has moved its motors this far, as a homing switch that far away would.
         Machine.Trigger_Next_Loop_Move_After (JSON_Length (Action.Get ("travel_mm")));
      elsif Kind = "hold_loop_moves" then
         --  Keep every later loop move repeating, as a homing switch that never triggers would, until an emergency
         --  stop.
         Machine.Hold_Loop_Moves;
      elsif Kind = "emergency_stop" then
         --  With "unconfirmed", the machine stops but does not confirm it, and the emergency stop must report a
         --  failure that contains "failure_contains".
         --  With "after_reload_request", request a reload right before the stop, so that the controller task may
         --  still be about to restart the hardware for the reload as the stop arrives.
         declare
            Unconfirmed : constant Boolean :=
              Action.Has_Field ("unconfirmed") and then Boolean'(Action.Get ("unconfirmed").Get);
            Accepted    : Boolean;
            Failure     : Virtual_String;
         begin
            Log_Event ("emergency_stop", "requested");
            if Action.Has_Field ("after_reload_request")
              and then Boolean'(Action.Get ("after_reload_request").Get)
            then
               Controller_Instance.Reload_Server;
            end if;
            Fail_Next_Stop := Unconfirmed;
            Controller_Instance.Emergency_Stop (Accepted, Failure);
            Fail_Next_Stop := False;
            Assert (Accepted, "Controller refused the emergency stop.");
            if Unconfirmed then
               declare
                  Expected : constant String :=
                    VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("failure_contains").Get));
                  Reported : constant String := VSS.Strings.Conversions.To_UTF_8_String (Failure);
               begin
                  Assert
                    (Ada.Strings.Fixed.Index (Reported, Expected) > 0,
                     "The emergency stop reported """ & Reported & """, which does not contain """ & Expected & """.");
               end;
            else
               Assert
                 (Failure.Is_Empty,
                  "The integration machine confirmed the stop, but the emergency stop reported: "
                  & VSS.Strings.Conversions.To_UTF_8_String (Failure));
            end if;
         end;
      elsif Kind = "check_hardware_stopped" then
         --  Check that the hardware is stopped as Stop_Hardware leaves it, and not started again since.
         Assert (Machine.Is_Stopped, "The hardware is not stopped.");
      elsif Kind = "check_last_error" then
         --  Check that the controller's stored error contains "contains". A reload clears it.
         declare
            Expected   : constant String :=
              VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("contains").Get));
            Last_Error : constant String := Controller_Instance.Last_Error_Message;
         begin
            Assert
              (Ada.Strings.Fixed.Index (Last_Error, Expected) > 0,
               "The controller's error """ & Last_Error & """ does not contain """ & Expected & """.");
         end;
      elsif Kind = "wait_for_error" then
         --  Advance the machine until the controller's stored error contains "contains", within "timeout_s" seconds of
         --  real time (default 10). A run that ends with a recoverable error waits for a reload, which the error
         --  survives until then.
         declare
            Expected : constant String :=
              VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Action.Get ("contains").Get));
            Timeout  : Time := 10.0 * s;
         begin
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;

            declare
               Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
            begin
               while Ada.Strings.Fixed.Index (Controller_Instance.Last_Error_Message, Expected) = 0 loop
                  Advance_By (0.002 * s);
                  delay 0.001;
                  Assert
                    (Ada.Calendar.Clock < Deadline,
                     "Timed out waiting for a controller error containing """
                     & Expected
                     & """. The last error was """
                     & Controller_Instance.Last_Error_Message
                     & """.");
               end loop;
            end;
         end;
      elsif Kind = "reload" then
         --  Request a reload, as the web interface's Restart Server button does, and wait until G-code can run again.
         --  Resetting the hardware clears the trace and the events.
         declare
            Was_Ready : constant Boolean := Controller_Instance.Ready_For_Gcode;
            Deadline  : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (20.0));
         begin
            Controller_Instance.Reload_Server;
            if Was_Ready then
               while Controller_Instance.Ready_For_Gcode loop
                  Advance_By (0.005 * s, 20);
                  delay 0.001;
                  Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for the reload to stop the controller.");
               end loop;
            end if;
            Wait_For_Gcode_Ready;
            Log_Event ("reload", "completed");
         end;
      elsif Kind = "check_position" then
         --  Check the position reached so far, as the "final_position" expectation does at the end. This shows where
         --  the machine is while it waits, for example during a pause or resume.
         declare
            Pos       : constant Position := Machine.Current_Position;
            Tolerance : Length := 0.01 * mm;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Expected    : constant Length := JSON_Length (Value);
               Actual      : constant Length := Axis_Value (Pos, Name_String);
            begin
               Assert
                 (abs (Actual - Expected) <= Tolerance,
                  "Axis "
                  & Name_String
                  & " position was "
                  & Image (Actual / mm)
                  & ", expected "
                  & Image (Expected / mm));
            end Check_Axis;
         begin
            if Action.Has_Field ("tolerance") then
               Tolerance := JSON_Length (Action.Get ("tolerance"));
            end if;
            Action.Get ("position").Map_JSON_Object (Check_Axis'Access);
         end;
      elsif Kind = "pause" then
         declare
            Timeout           : Time := 20.0 * s;
            Wait_Until_Paused : Boolean := True;
         begin
            if Action.Has_Field ("wait_until_paused") then
               Wait_Until_Paused := Action.Get ("wait_until_paused").Get;
            end if;
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;

            Log_Event ("pause", "pause_requested");
            Controller_Instance.Pause_Stepgen;

            if Wait_Until_Paused then
               declare
                  Deadline : constant Ada.Calendar.Time :=
                    Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
               begin
                  --  Keep the short empty-queue limit so the state is checked again whenever the queue stays empty.
                  --  The step generator can pause with nothing left to run, for example when idle with no park move,
                  --  and Long_Empty_Wait_Limit would spend at least 10 s waiting for commands that never come.
                  while not Controller_Instance.Stepgen_Paused loop
                     Advance_By (0.01 * s);
                     delay 0.001;
                     --  With the queue empty, Advance_By can wait past the deadline after the pause, which counts.
                     Assert
                       (Controller_Instance.Stepgen_Paused or else Ada.Calendar.Clock < Deadline,
                        "Timed out waiting for pause.");
                  end loop;
               end;

               Log_Event ("pause", "paused");
            end if;
         end;
      elsif Kind = "pause_until_controller_stops" then
         declare
            Deadline : constant Ada.Calendar.Time := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (20.0));
         begin
            Log_Event ("pause", "pause_requested");
            Controller_Instance.Pause_Stepgen;

            while not Controller_Task_State.Stopped loop
               begin
                  Advance_By (0.01 * s, Long_Empty_Wait_Limit);
               exception
                  when others =>
                     if not Controller_Task_State.Stopped then
                        raise;
                     end if;
               end;
               delay 0.001;
               if Ada.Calendar.Clock >= Deadline then
                  raise Program_Error with "Timed out waiting for controller to stop.";
               end if;
            end loop;
         end;
      elsif Kind = "resume" then
         declare
            Timeout            : Time := 20.0 * s;
            Wait_Until_Resumed : Boolean := True;
         begin
            if Action.Has_Field ("wait_until_resumed") then
               Wait_Until_Resumed := Action.Get ("wait_until_resumed").Get;
            end if;
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;

            Log_Event ("pause", "resume_requested");
            Controller_Instance.Resume_Stepgen;

            if Wait_Until_Resumed then
               declare
                  Deadline : constant Ada.Calendar.Time :=
                    Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
               begin
                  --  As for pause. The step generator clears its paused state only after queueing the resume plan's
                  --  last command. When no motion follows the resume, a step can run out of commands before it
                  --  reaches its target time, and waiting for more would outlast the deadline.
                  while Controller_Instance.Stepgen_Paused loop
                     Advance_By (0.01 * s);
                     delay 0.001;
                     --  As for pause, a resume seen after the deadline counts.
                     Assert
                       (not Controller_Instance.Stepgen_Paused or else Ada.Calendar.Clock < Deadline,
                        "Timed out waiting for resume.");
                  end loop;
               end;

               Log_Event ("pause", "resumed");
            end if;
         end;
      elsif Kind = "record_estimate_progress" then
         --  Without advancing the simulated machine, wait until the running file's estimate is complete and has made
         --  at least "min_passes" passes (default 1), then record the time it gives as left for the "estimate"
         --  expectation's "progress_matches_samples_within_s". The hardware queue fills, so the step generator stops
         --  within a queue's length of the trace.
         declare
            use all type Prunt.Print_Time_Estimates.Estimate_Phase;
            use all type Prunt.Print_Time_Estimates.Print_Progress;

            Min_Passes : Natural := 1;
            Timeout    : Time := 60.0 * s;
            Deadline   : Ada.Calendar.Time;
            Estimate   : Controller_Instance.Print_Time_Estimate;
         begin
            if Action.Has_Field ("min_passes") then
               Min_Passes := Natural'(Action.Get ("min_passes").Get);
            end if;
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;
            Deadline := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
            loop
               Estimate := Controller_Instance.Get_Print_Time_Estimate;
               exit when
                 Estimate.Phase = Estimated
                 and then Estimate.Passes >= Min_Passes
                 and then Estimate.Progress = Running;
               Assert
                 (Ada.Calendar.Clock < Deadline,
                  "Timed out waiting for the running file's estimate: "
                  & VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));
               delay 0.02;
            end loop;
            Progress_Recorded := True;
            Progress_Samples := Machine.Sample_Count;
            Progress_Remaining := Estimate.Unsmoothed_Remaining;
            Progress_Error := Estimate.Error_Bound;
            Log_Event
              ("estimate",
               "progress",
               Value =>
                 "unsmoothed_remaining_s="
                 & Image (Progress_Remaining / s)
                 & " error_bound_s="
                 & Image (Progress_Error / s)
                 & " passes="
                 & Estimate.Passes'Image
                 & " executed_line="
                 & Estimate.Executed_Line'Image
                 & " "
                 & VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));
         end;
      elsif Kind = "wait_idle" then
         declare
            Timeout : Time := 10.0 * s;
         begin
            if Action.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Action.Get ("timeout_s"));
            end if;
            Advance_Until_Idle (Timeout);
         end;
      else
         raise Constraint_Error with "Unknown integration action kind: " & Kind;
      end if;
   end Run_Action;

   procedure Run_Expectations (Expect : JSON_Value) is
      Pos : constant Position := Machine.Current_Position;
   begin
      if Expect.Has_Field ("estimate") then
         --  Fields: "timeout_s" (real time to wait for the estimate, default 120), "time_matches_samples_within" (the
         --  largest allowed difference between the estimated time and the time the file's commands took since it was
         --  submitted, as a fraction of the latter), "unknown_waits", "problem_line",
         --  "progress_matches_samples_within_s" (the largest allowed difference, beyond the estimate's own error
         --  bound, between the time left that "record_estimate_progress" recorded and the time the trace grew by after
         --  it), "manual_time_matches_samples_within" (as "time_matches_samples_within", for the time that
         --  "estimate_gcode_file" recorded) and "finished" (whether the file's progress must show that the hardware
         --  has executed all of it).
         declare
            use all type Prunt.Print_Time_Estimates.Estimate_Phase;
            use all type Prunt.Print_Time_Estimates.Print_Progress;

            Estimate_Expect : constant JSON_Value := Expect.Get ("estimate");
            Timeout         : Time := 120.0 * s;
            Deadline        : Ada.Calendar.Time;
            Estimate        : Controller_Instance.Print_Time_Estimate;
         begin
            if Estimate_Expect.Has_Field ("timeout_s") then
               Timeout := JSON_Time (Estimate_Expect.Get ("timeout_s"));
            end if;
            Deadline := Ada.Calendar."+" (Ada.Calendar.Clock, Duration (Timeout / s));
            loop
               Estimate := Controller_Instance.Get_Print_Time_Estimate;
               exit when Estimate.Phase in Estimated | Estimate_Cancelled;
               Assert (Ada.Calendar.Clock < Deadline, "Timed out waiting for the print-time estimate.");
               delay 0.05;
            end loop;
            Assert
              (Estimate.Phase = Estimated,
               "The print-time estimate was cancelled: "
               & VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Print_Time_Estimate_Summary));

            if Estimate_Expect.Has_Field ("time_matches_samples_within") then
               declare
                  Fraction  : constant Dimensionless := Estimate_Expect.Get ("time_matches_samples_within").Get;
                  Executed  : constant Time :=
                    Dimensionless (Machine.Sample_Count - Samples_At_File_Submit) * Sample_Period;
                  Estimated : constant Time := Estimate.Known_Time;
               begin
                  Assert
                    (abs (Estimated - Executed) <= Fraction * Executed,
                     "The print-time estimate was"
                     & Dimensionless'Image (Estimated / s)
                     & " s, but the file's commands took"
                     & Dimensionless'Image (Executed / s)
                     & " s.");
               end;
            end if;

            if Estimate_Expect.Has_Field ("manual_time_matches_samples_within") then
               Assert (Manual_Estimate_Recorded, "No estimate_gcode_file action recorded a manual estimate.");
               declare
                  Fraction  : constant Dimensionless :=
                    Estimate_Expect.Get ("manual_time_matches_samples_within").Get;
                  Executed  : constant Time :=
                    Dimensionless (Machine.Sample_Count - Samples_At_File_Submit) * Sample_Period;
                  Estimated : constant Time := Manual_Estimate_Time;
               begin
                  Assert
                    (abs (Estimated - Executed) <= Fraction * Executed,
                     "The manual estimate was"
                     & Dimensionless'Image (Estimated / s)
                     & " s, but the file's commands took"
                     & Dimensionless'Image (Executed / s)
                     & " s.");
               end;
            end if;

            if Estimate_Expect.Has_Field ("unknown_waits") then
               Assert
                 (Estimate.Unknown_Waits = Long_Long_Integer (Integer'(Estimate_Expect.Get ("unknown_waits").Get)),
                  "The print-time estimate counted" & Estimate.Unknown_Waits'Image & " unknown waits.");
            end if;

            if Estimate_Expect.Has_Field ("problem_line") then
               Assert
                 (Estimate.Problem_Line = File_Line_Count (Integer'(Estimate_Expect.Get ("problem_line").Get)),
                  "The print-time estimate predicted a problem at line" & Estimate.Problem_Line'Image & ".");
            end if;

            if Estimate_Expect.Has_Field ("progress_matches_samples_within_s") then
               Assert (Progress_Recorded, "No record_estimate_progress action recorded the estimate's progress.");
               declare
                  Tolerance : constant Time :=
                    JSON_Time (Estimate_Expect.Get ("progress_matches_samples_within_s")) + Progress_Error;
                  Actual    : constant Time := Dimensionless (Machine.Sample_Count - Progress_Samples) * Sample_Period;
                  Estimated : constant Time := Progress_Remaining;
               begin
                  Assert
                    (abs (Estimated - Actual) <= Tolerance,
                     "The running file's estimate left"
                     & Dimensionless'Image (Estimated / s)
                     & " s, but its commands took"
                     & Dimensionless'Image (Actual / s)
                     & " s more.");
               end;
            end if;

            if Estimate_Expect.Has_Field ("finished") then
               Assert
                 ((Estimate.Progress = Finished) = Boolean'(Estimate_Expect.Get ("finished").Get),
                  "The estimated file's progress was " & Estimate.Progress'Image & ".");
            end if;
         end;
      end if;

      if Expect.Has_Field ("final_position") then
         declare
            Tolerance : Length := 0.01 * mm;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Expected    : constant Length := JSON_Length (Value);
               Actual      : constant Length := Axis_Value (Pos, Name_String);
            begin
               Assert
                 (abs (Actual - Expected) <= Tolerance,
                  "Axis "
                  & Name_String
                  & " final position was "
                  & Image (Actual / mm)
                  & ", expected "
                  & Image (Expected / mm));
            end Check_Axis;
         begin
            if Expect.Has_Field ("position_tolerance") then
               Tolerance := JSON_Length (Expect.Get ("position_tolerance"));
            end if;
            Expect.Get ("final_position").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("max_position") then
         declare
            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Max_Value   : constant Length := JSON_Length (Value);
               Actual      : constant Length := Axis_Value (Pos, Name_String);
            begin
               Assert
                 (Actual <= Max_Value,
                  "Axis "
                  & Name_String
                  & " final position exceeded "
                  & Image (Max_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Expect.Get ("max_position").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("max_sample_position") then
         declare
            Samples : Sample_Vectors.Vector;
            Events  : Event_Vectors.Vector;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Max_Value   : constant Length := JSON_Length (Value);
               Actual      : Length := Length'First;
            begin
               for S of Samples loop
                  Actual := Length'Max (Actual, Axis_Value (S.Position, Name_String));
               end loop;

               Assert
                 (Actual <= Max_Value,
                  "Axis "
                  & Name_String
                  & " sampled position exceeded "
                  & Image (Max_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Events);
            Expect.Get ("max_sample_position").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("max_position_offset") then
         declare
            Offset : constant Position := Machine.Max_Position_Offset;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Max_Value   : constant Length := JSON_Length (Value);
               Actual      : constant Length := Axis_Value (Offset, Name_String);
            begin
               Assert
                 (Actual <= Max_Value,
                  "Axis "
                  & Name_String
                  & " position resets offset the reported position from the motors by more than "
                  & Image (Max_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Expect.Get ("max_position_offset").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("final_position_offset") then
         declare
            Offset    : constant Position := Machine.Current_Position_Offset;
            Tolerance : Length := 0.01 * mm;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Expected    : constant Length := JSON_Length (Value);
               Actual      : constant Length := Axis_Value (Offset, Name_String);
            begin
               Assert
                 (abs (Actual - Expected) <= Tolerance,
                  "Axis "
                  & Name_String
                  & " reported position ended "
                  & Image (Actual / mm)
                  & " from the motors, expected "
                  & Image (Expected / mm));
            end Check_Axis;
         begin
            if Expect.Has_Field ("position_tolerance") then
               Tolerance := JSON_Length (Expect.Get ("position_tolerance"));
            end if;
            Expect.Get ("final_position_offset").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("sample_position_reaches") then
         declare
            Samples : Sample_Vectors.Vector;
            Events  : Event_Vectors.Vector;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Min_Value   : constant Length := JSON_Length (Value);
               Actual      : Length := Length'First;
            begin
               for S of Samples loop
                  Actual := Length'Max (Actual, Axis_Value (S.Position, Name_String));
               end loop;

               Assert
                 (Actual >= Min_Value,
                  "Axis "
                  & Name_String
                  & " sampled position did not reach "
                  & Image (Min_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Events);
            Expect.Get ("sample_position_reaches").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("sample_position_drops_below") then
         declare
            Samples : Sample_Vectors.Vector;
            Events  : Event_Vectors.Vector;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Max_Value   : constant Length := JSON_Length (Value);
               Actual      : Length := Length'Last;
            begin
               for S of Samples loop
                  Actual := Length'Min (Actual, Axis_Value (S.Position, Name_String));
               end loop;

               Assert
                 (Actual <= Max_Value,
                  "Axis "
                  & Name_String
                  & " sampled position did not drop below "
                  & Image (Max_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Events);
            Expect.Get ("sample_position_drops_below").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("max_sample_delta") then
         declare
            Samples : Sample_Vectors.Vector;
            Events  : Event_Vectors.Vector;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Max_Value   : constant Length := JSON_Length (Value);
               Actual      : Length := 0.0 * mm;
               Previous    : Length := 0.0 * mm;
               First       : Boolean := True;
            begin
               for S of Samples loop
                  declare
                     Current : constant Length := Axis_Value (S.Position, Name_String);
                  begin
                     if First then
                        First := False;
                     else
                        Actual := Length'Max (Actual, abs (Current - Previous));
                     end if;
                     Previous := Current;
                  end;
               end loop;

               Assert
                 (Actual <= Max_Value,
                  "Axis "
                  & Name_String
                  & " sampled delta exceeded "
                  & Image (Max_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Events);
            Expect.Get ("max_sample_delta").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("sample_delta_reaches") then
         declare
            Samples : Sample_Vectors.Vector;
            Events  : Event_Vectors.Vector;

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Axis (Name : Virtual_String; Value : JSON_Value) is
               Name_String : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Min_Value   : constant Length := JSON_Length (Value);
               Actual      : Length := 0.0 * mm;
               Previous    : Length := 0.0 * mm;
               First       : Boolean := True;
            begin
               for S of Samples loop
                  declare
                     Current : constant Length := Axis_Value (S.Position, Name_String);
                  begin
                     if First then
                        First := False;
                     else
                        Actual := Length'Max (Actual, abs (Current - Previous));
                     end if;
                     Previous := Current;
                  end;
               end loop;

               Assert
                 (Actual >= Min_Value,
                  "Axis "
                  & Name_String
                  & " sampled delta did not reach "
                  & Image (Min_Value / mm)
                  & ": "
                  & Image (Actual / mm));
            end Check_Axis;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Events);
            Expect.Get ("sample_delta_reaches").Map_JSON_Object (Check_Axis'Access);
         end;
      end if;

      if Expect.Has_Field ("min_samples") then
         Assert
           (Machine.Sample_Count >= Natural'(Expect.Get ("min_samples").Get), "Trace did not contain enough samples.");
      end if;

      if Expect.Has_Field ("min_events") then
         Assert
           (Machine.Event_Count >= Natural'(Expect.Get ("min_events").Get), "Trace did not contain enough events.");
      end if;

      if Expect.Has_Field ("event_counts") then
         declare
            procedure Check_Event_Count (Name : Virtual_String; Value : JSON_Value);

            procedure Check_Event_Count (Name : Virtual_String; Value : JSON_Value) is
               Kind     : constant String := VSS.Strings.Conversions.To_UTF_8_String (Name);
               Expected : constant Natural := Natural'(Value.Get);
               Actual   : constant Natural := Event_Kind_Count (Kind);
            begin
               Assert
                 (Actual = Expected,
                  "Event kind " & Kind & " occurred" & Actual'Image & " times, expected exactly" & Expected'Image);
            end Check_Event_Count;
         begin
            Expect.Get ("event_counts").Map_JSON_Object (Check_Event_Count'Access);
         end;
      end if;

      if Expect.Has_Field ("events") then
         for Expected_Event of Expect.Get_Array ("events") loop
            declare
               Kind       : constant String := Expected_Event_Field (Expected_Event, "kind");
               Label      : constant String := Expected_Event_Field (Expected_Event, "label");
               Target     : constant String := Expected_Event_Field (Expected_Event, "target");
               Value      : constant String := Expected_Event_Field (Expected_Event, "value");
               Expected   : constant Natural :=
                 (if Expected_Event.Has_Field ("count")
                  then Natural'(Expected_Event.Get ("count").Get)
                  elsif Expected_Event.Has_Field ("min_count")
                  then Natural'(Expected_Event.Get ("min_count").Get)
                  else 1);
               Actual     : constant Natural := Event_Match_Count (Kind, Label, Target, Value);
               Is_Minimum : constant Boolean :=
                 Expected_Event.Has_Field ("min_count") and then not Expected_Event.Has_Field ("count");
            begin
               Assert
                 ((if Is_Minimum then Actual >= Expected else Actual = Expected),
                  "Event "
                  & Event_Tuple_Image (Kind, Label, Target, Value)
                  & " occurred"
                  & Actual'Image
                  & " times, expected "
                  & (if Is_Minimum then "at least" else "exactly")
                  & Expected'Image);
            end;
         end loop;
      end if;

      if Expect.Has_Field ("event_order") then
         declare
            Samples      : Sample_Vectors.Vector;
            Events       : Event_Vectors.Vector;
            Search_Start : Natural := 1;
         begin
            Machine.Snapshot (Samples, Events);
            pragma Unreferenced (Samples);

            for Expected_Event of Expect.Get_Array ("event_order") loop
               declare
                  Found : Boolean := False;
               begin
                  while Search_Start <= Natural (Events.Length) loop
                     if Matches_Event_Tuple (Events.Element (Positive (Search_Start)), Expected_Event) then
                        Found := True;
                        Search_Start := Search_Start + 1;
                        exit;
                     end if;

                     Search_Start := Search_Start + 1;
                  end loop;

                  Assert
                    (Found,
                     "Expected event "
                     & Expected_Event_Tuple_Image (Expected_Event)
                     & " was not found in the required order.");
               end;
            end loop;
         end;
      end if;
   end Run_Expectations;

   procedure Record_Final_Trace (Scenario : JSON_Value; Name : String) is
      Samples     : Sample_Vectors.Vector;
      Events      : Event_Vectors.Vector;
      Trace       : constant JSON_Value := Create_Object;
      Axes        : JSON_Array := Empty_Array;
      T           : JSON_Array := Empty_Array;
      Commands    : JSON_Array := Empty_Array;
      Position    : JSON_Array := Empty_Array;
      Velocity    : JSON_Array := Empty_Array;
      Accel       : JSON_Array := Empty_Array;
      Jerk        : JSON_Array := Empty_Array;
      Snap        : JSON_Array := Empty_Array;
      Crackle     : JSON_Array := Empty_Array;
      Event_Array : JSON_Array := Empty_Array;
      Output_Dir  : constant String := "integration_traces";
      Output_Path : constant String := Output_Dir & "/" & Name & ".json";
      File        : Ada.Text_IO.File_Type;
   begin
      Machine.Snapshot (Samples, Events);
      Ada.Directories.Create_Path (Output_Dir);

      for Axis in Axis_Name loop
         Axes.Append (Create (+Axis_Label (Axis)));
      end loop;

      for Axis in Axis_Name loop
         declare
            Pos_Axis     : JSON_Array := Empty_Array;
            Vel_Axis     : JSON_Array := Empty_Array;
            Acc_Axis     : JSON_Array := Empty_Array;
            Jerk_Axis    : JSON_Array := Empty_Array;
            Snap_Axis    : JSON_Array := Empty_Array;
            Crackle_Axis : JSON_Array := Empty_Array;
         begin
            for Item of Samples loop
               if Axis = Axis_Name'First then
                  T.Append (Create (Long_Float (Item.T / s)));
                  Commands.Append (Create (Long_Long_Integer (Item.Command)));
               end if;
               Pos_Axis.Append (Create (Long_Float (Item.Position (Axis) / mm)));
               Vel_Axis.Append (Create (Long_Float (Item.Velocity (Axis) / (mm / s))));
               Acc_Axis.Append (Create (Long_Float (Item.Acceleration (Axis) / (mm / s**2))));
               Jerk_Axis.Append (Create (Long_Float (Item.Jerk (Axis) / (mm / s**3))));
               Snap_Axis.Append (Create (Long_Float (Item.Snap (Axis) / (mm / s**4))));
               Crackle_Axis.Append (Create (Long_Float (Item.Crackle (Axis) / (mm / s**5))));
            end loop;
            Position.Append (Create (Pos_Axis));
            Velocity.Append (Create (Vel_Axis));
            Accel.Append (Create (Acc_Axis));
            Jerk.Append (Create (Jerk_Axis));
            Snap.Append (Create (Snap_Axis));
            Crackle.Append (Create (Crackle_Axis));
         end;
      end loop;

      for E of Events loop
         declare
            Event_Object : constant JSON_Value := Create_Object;
         begin
            Event_Object.Set_Field_Long_Float ("t_s", Long_Float (E.T / s));
            Event_Object.Set_Field ("kind", +To_String (E.Kind));
            Event_Object.Set_Field ("label", +To_String (E.Label));
            Event_Object.Set_Field ("target", +To_String (E.Target));
            Event_Object.Set_Field ("value", +To_String (E.Value));
            Event_Object.Set_Field ("command_index", Create (Long_Long_Integer (E.Command)));
            Event_Array.Append (Event_Object);
         end;
      end loop;

      Trace.Set_Field ("name", +Name);
      if Scenario.Has_Field ("description") then
         declare
            Description : constant JSON_Value := Scenario.Get ("description");
         begin
            Trace.Set_Field (+"description", Description);
         end;
      end if;
      Trace.Set_Field ("axes", Axes);
      Trace.Set_Field_Long_Float ("dt_s", Long_Float (Sample_Period / s));
      Trace.Set_Field (+"samples", Create (Long_Long_Integer (Natural (Samples.Length))));
      Trace.Set_Field ("events", Event_Array);
      Trace.Set_Field ("t", T);
      Trace.Set_Field ("command_index", Commands);
      Trace.Set_Field ("position", Position);
      Trace.Set_Field ("velocity", Velocity);
      Trace.Set_Field ("acceleration", Accel);
      Trace.Set_Field ("jerk", Jerk);
      Trace.Set_Field ("snap", Snap);
      Trace.Set_Field ("crackle", Crackle);

      Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Output_Path);
      Ada.Text_IO.Put (File, VSS.Strings.Conversions.To_UTF_8_String (Write (Trace, Compact => False)));
      Ada.Text_IO.Close (File);
      pragma Unreferenced (File);
   end Record_Final_Trace;

   procedure Check_Expected_Config_Errors (Overlay : JSON_Value; Expected : JSON_Array);
   --  Apply Overlay through the controller config patch path, which also loads the modules on the result, and check
   --  that the reported errors are exactly Expected. Each entry of Expected is an object whose "path_ends_with" array
   --  is the end of the error's config path and whose "message_contains" is part of its message.

   procedure Check_Expected_Config_Errors (Overlay : JSON_Value; Expected : JSON_Array) is
      Result : Virtual_String;
      Errors : Config.Config_Error_Vectors.Vector;
   begin
      Controller_Instance.Apply_Untrusted_Config_Patch
        (Write
           (Prunt.Integration_Config_Overlays.Config_Patch_For_Overlay
              (Controller_Instance.Get_Config_Schema_String, Overlay)),
         Result,
         Errors);

      declare
         type Error_Flags is array (1 .. Natural (Errors.Length)) of Boolean;

         Matched_To : array (Error_Flags'Range) of Natural := [others => 0];
         --  The index in Expected of the expectation to which each reported error is assigned, or 0.
         Reported   : Unbounded_String;

         function Error_Image (Error : Config.Config_Error) return String;
         --  Return the path of Error, with its elements joined by "/", and its message.

         function Error_Image (Error : Config.Config_Error) return String is
            Image : Unbounded_String;
         begin
            for Element of Error.Path loop
               Append (Image, "/" & VSS.Strings.Conversions.To_UTF_8_String (Element));
            end loop;
            return To_String (Image) & ": " & VSS.Strings.Conversions.To_UTF_8_String (Error.Message);
         end Error_Image;

         procedure Fail (Message : String);
         --  Print the reported errors, which can be too long for an exception message, and raise Program_Error.

         procedure Fail (Message : String) is
         begin
            Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, "Reported config errors:" & To_String (Reported));
            raise Program_Error with Message;
         end Fail;

         function Matches (Error : Config.Config_Error; Expected_Error : JSON_Value) return Boolean;

         function Matches (Error : Config.Config_Error; Expected_Error : JSON_Value) return Boolean is
            Suffix  : constant JSON_Array := Expected_Error.Get_Array ("path_ends_with");
            Message : constant String :=
              VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Expected_Error.Get ("message_contains").Get));
            Offset  : constant Integer := Natural (Error.Path.Length) - Prunt.JSON.Length (Suffix);
         begin
            if Offset < 0 then
               return False;
            end if;

            for I in 1 .. Prunt.JSON.Length (Suffix) loop
               if VSS.Strings.Conversions.To_UTF_8_String (Error.Path (Offset + I))
                 /= VSS.Strings.Conversions.To_UTF_8_String (Virtual_String'(Get (Suffix, I).Get))
               then
                  return False;
               end if;
            end loop;

            return
              Ada.Strings.Fixed.Index (VSS.Strings.Conversions.To_UTF_8_String (Error.Message), Message) /= 0;
         end Matches;

         function Assign (Expected_Index : Positive; Visited : in out Error_Flags) return Boolean;
         --  Assign a reported error which it matches to expectation Expected_Index, if need be moving errors assigned
         --  earlier to other errors that their expectations also match, and not trying any error in Visited again.
         --  Taking the first free match instead would let an expectation with a broad pattern take the only error
         --  that a later, narrower one matches, even though every expectation could have had its own error.

         function Assign (Expected_Index : Positive; Visited : in out Error_Flags) return Boolean is
         begin
            for I in Visited'Range loop
               if not Visited (I) and then Matches (Errors (I), Get (Expected, Expected_Index)) then
                  Visited (I) := True;
                  if Matched_To (I) = 0 or else Assign (Matched_To (I), Visited) then
                     Matched_To (I) := Expected_Index;
                     return True;
                  end if;
               end if;
            end loop;
            return False;
         end Assign;
      begin
         for Error of Errors loop
            Append (Reported, ASCII.LF & "  " & Error_Image (Error));
         end loop;

         for Expected_Index in 1 .. Prunt.JSON.Length (Expected) loop
            declare
               Visited : Error_Flags := [others => False];
            begin
               if not Assign (Expected_Index, Visited) then
                  Fail
                    ("Expected config error "
                     & VSS.Strings.Conversions.To_UTF_8_String (Write (Get (Expected, Expected_Index)))
                     & " was not reported.");
               end if;
            end;
         end loop;

         if Natural (Errors.Length) /= Prunt.JSON.Length (Expected) then
            Fail ("Unexpected config errors were reported.");
         end if;
      end;
   end Check_Expected_Config_Errors;

   procedure Run_Scenario (Name : String; Xcov_Dump : Boolean) is
      Scenario                     : constant JSON_Value := Read_File (Find_Scenario_Path (Name)).Value;
      Expected_Controller_Failure  : constant String := Expected_Controller_Failure_Contains (Scenario);
      Expecting_Controller_Failure : constant Boolean := Expected_Controller_Failure /= "";
      Expecting_Config_Errors      : constant Boolean :=
        Scenario.Has_Field ("expect") and then Scenario.Get ("expect").Has_Field ("config_errors");
      --  A scenario expecting config errors only checks them. A configuration with errors cannot start the machine.
      Observed_Controller_Failure  : Boolean := False;
      task type Controller_Task_Type;

      procedure Check_Expected_Controller_Failure;

      procedure Check_Expected_Controller_Failure is
         Message : constant String := Controller_Task_State.Message;
      begin
         if not Controller_Task_State.Stopped then
            raise Program_Error with "Expected controller task failure containing: " & Expected_Controller_Failure;
         end if;

         if Ada.Strings.Fixed.Index (Message, Expected_Controller_Failure) = 0 then
            raise Program_Error
              with "Controller task failure did not contain """ & Expected_Controller_Failure & """: " & Message;
         end if;

         Observed_Controller_Failure := True;
      end Check_Expected_Controller_Failure;

      task body Controller_Task_Type is
      begin
         Controller_Instance.Run;
         declare
            Last_Error : constant String := Controller_Instance.Last_Error_Message;
         begin
            if Last_Error = "" then
               Controller_Task_State.Mark_Stopped
                 ("Controller task stopped before the integration scenario completed.");
            else
               Controller_Task_State.Mark_Stopped ("Controller task stopped after error: " & Last_Error);
            end if;
         end;
      exception
         when E : others =>
            Controller_Task_State.Mark_Stopped ("Controller task failed: " & Ada.Exceptions.Exception_Information (E));
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error, "Controller task failed: " & Ada.Exceptions.Exception_Information (E));
      end Controller_Task_Type;

      type Controller_Task_Access is access Controller_Task_Type;
      Runner : Controller_Task_Access;
      pragma Unreferenced (Runner);
   begin
      Machine.Clear;
      Controller_Task_State.Clear;
      Ada.Directories.Create_Path ("integration_traces");

      if Expecting_Config_Errors then
         Check_Expected_Config_Errors (Scenario.Get ("config"), Scenario.Get ("expect").Get_Array ("config_errors"));
      else
         if Scenario.Has_Field ("config") then
            Prunt.Integration_Config_Overlays.Apply_Config_Overlay
              (Controller_Instance.Get_Config_Schema_String,
               Scenario.Get ("config"),
               Controller_Instance.Apply_Untrusted_Config_Patch'Access);
            Controller_Instance.Reset_Live_Config_To_Stored;
         end if;

         Runner := new Controller_Task_Type;
         Machine.Wait_Until_Started;
         Wait_For_Gcode_Ready;
         if Documentation_Called_While_Elaborating then
            raise Program_Error
              with "The controller called Get_Board_Specific_Documentation while its instance elaborated.";
         elsif Ada.Strings.Fixed.Index
                 (VSS.Strings.Conversions.To_UTF_8_String (Controller_Instance.Get_Config_Schema_String),
                  Harness_Documentation)
           = 0
         then
            raise Program_Error
              with "The configuration schema lacks the board-specific documentation after the controller started.";
         end if;
         Machine.Clear_Trace;
         Log_Event ("machine", "scenario_start");

         if Scenario.Has_Field ("actions") then
            for Action of Scenario.Get_Array ("actions") loop
               begin
                  Run_Action
                    (Action,
                     Controller_Instance.Submit_Gcode_Command'Access,
                     Controller_Instance.Submit_Gcode_File'Access,
                     Controller_Instance.Cancel_Gcode'Access);
               exception
                  when others =>
                     if Expecting_Controller_Failure and then Controller_Task_State.Stopped then
                        Check_Expected_Controller_Failure;
                        exit;
                     else
                        raise;
                     end if;
               end;

               if Expecting_Controller_Failure and then Controller_Task_State.Stopped then
                  Check_Expected_Controller_Failure;
                  exit;
               end if;
            end loop;
         end if;

         if Expecting_Controller_Failure then
            if not Observed_Controller_Failure then
               Check_Expected_Controller_Failure;
            end if;
         else
            Advance_Until_Idle (10.0 * s);

            if Scenario.Has_Field ("expect") then
               Run_Expectations (Scenario.Get ("expect"));
            end if;
         end if;
      end if;

      Record_Final_Trace (Scenario, Name);

      if Xcov_Dump then
         pragma Annotate (Xcov, Dump_Buffers, "individual_test-" & Name);
         pragma Annotate (Xcov, Reset_Buffers);
      else
         pragma Annotate (Xcov, Dump_Buffers, "integration");
      end if;

      GNAT.OS_Lib.OS_Exit (0);
   exception
      when E : others =>
         begin
            Record_Final_Trace (Scenario, Name);
         exception
            when others =>
               null;
         end;
         Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, Ada.Exceptions.Exception_Information (E));
         Controller_Instance.Report_External_Error ("Integration scenario failed.", Is_Fatal => True);
         GNAT.OS_Lib.OS_Exit (1);
   end Run_Scenario;

   procedure Enable_Motor (Motor : Motor_Name) is
   begin
      Log_Event ("motor", "enable", Motor'Image);
   end Enable_Motor;

   procedure Disable_Motor (Motor : Motor_Name) is
   begin
      Log_Event ("motor", "disable", Motor'Image);
   end Disable_Motor;

   procedure Set_Fan_Duty_Cycle (Fan : Fan_Name; Duty_Cycle : PWM_Scale) is
   begin
      Log_Event ("fan", "set_duty_cycle", Fan'Image, Image (Duty_Cycle));
   end Set_Fan_Duty_Cycle;

   procedure Reconfigure_Fan (Fan : Fan_Name; PWM_Frequency : Frequency) is
   begin
      Log_Event ("fan", "reconfigure", Fan'Image, Image (PWM_Frequency / hertz));
   end Reconfigure_Fan;

   procedure Reconfigure_Low_Or_High_Side_Fan
     (Fan : Fan_Name; PWM_Frequency : Frequency; Use_High_Side_Switching : Boolean) is
   begin
      Log_Event
        ("fan",
         "reconfigure_low_or_high_side",
         Fan'Image,
         Image (PWM_Frequency / hertz) & " " & Boolean'Image (Use_High_Side_Switching));
   end Reconfigure_Low_Or_High_Side_Fan;

   function Get_Tachometer_Frequency (Tachometer : Tachometer_Name; Requires_Fresh : Boolean) return Frequency is
   begin
      Log_Event ("tachometer", "read_frequency", Tachometer'Image, Boolean'Image (Requires_Fresh));
      return 0.0 * hertz;
   end Get_Tachometer_Frequency;

   function Get_Input_Switch_State (Switch : Input_Switch_Name) return Boolean is
   begin
      Log_Event ("input_switch", "read_state", Switch'Image);
      return False;
   end Get_Input_Switch_State;

   procedure Reconfigure_Heater
     (Heater : Heater_Name; Params : Heater_Parameters; Assigned_Thermistor : Thermistor_Name) is
   begin
      pragma Unreferenced (Params);
      Log_Event ("heater", "reconfigure", Heater'Image, Assigned_Thermistor'Image);
   end Reconfigure_Heater;

   procedure Set_Heater_Temperature (Heater : Heater_Name; Target : Temperature) is
   begin
      Log_Event ("heater", "set_temperature", Heater'Image, Image (Target / celsius));
   end Set_Heater_Temperature;

   procedure Autotune_Heater (Heater : Heater_Name; Params : Heater_Parameters; Assigned_Thermistor : Thermistor_Name)
   is
   begin
      pragma Unreferenced (Params);
      Log_Event ("heater", "autotune", Heater'Image, Assigned_Thermistor'Image);
   end Autotune_Heater;

   procedure Reconfigure_Thermistor (Thermistor : Thermistor_Name; Params : Thermistors.Thermistor_Parameters) is
   begin
      pragma Unreferenced (Params);
      Log_Event ("thermistor", "reconfigure", Thermistor'Image);
   end Reconfigure_Thermistor;

   function Get_Thermistor_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature is
   begin
      Log_Event ("thermistor", "read_temperature", Thermistor'Image, Boolean'Image (Requires_Fresh));
      return Thermistor_State.Get;
   end Get_Thermistor_Temperature;

   function Get_Board_Temperature (Probe : Board_Temperature_Probe_Name; Requires_Fresh : Boolean) return Temperature
   is
   begin
      Log_Event ("board_temperature", "read_temperature", Probe'Image, Boolean'Image (Requires_Fresh));
      return 25.0 * celsius;
   end Get_Board_Temperature;

   procedure Turn_Power_Supply_On is
   begin
      Power_Supply_State.Set (True);
      Log_Event ("power_supply", "turn_on");
   end Turn_Power_Supply_On;

   procedure Turn_Power_Supply_Off is
   begin
      Power_Supply_State.Set (False);
      Log_Event ("power_supply", "turn_off");
   end Turn_Power_Supply_Off;

   function Power_Supply_Is_On return Boolean is
      Result : constant Boolean := Power_Supply_State.Get;
   begin
      Log_Event ("power_supply", "is_on", Value => Boolean'Image (Result));
      return Result;
   end Power_Supply_Is_On;

begin
   Harness_Elaborated := True;
end Prunt.Integration_Test_Harness;
