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

private with Ada.Containers.Vectors;
with Ada.Tags;
with Prunt.Config;
with Prunt.Default_Modules.Homing;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Wizards;

generic
   with package Homing_Module is new Default_Modules.Homing (<>);
package Prunt.Default_Modules.StallGuard_Calibration is
   --  The StallGuard calibration setup wizard. With the user's carriage touching the end of an axis that homes to a
   --  StallGuard2 or StallGuard4 detector, it measures the detector motor's StallGuard result while the axis runs into
   --  the end at the fast approach velocity and the homing current, chooses a threshold between free running and the
   --  stall, checks it with real single-pass homing approaches, and applies it to the homing configuration.

   use My_Controller_Generic_Types;

   Wizard_ID : constant Virtual_String := "stallguard_calibration";

   type Module is new My_Modules.Module with null record;

   type Module_Instance (<>) is synchronized
     new My_Modules.Module_Instance
     and My_Modules.Wizard_Provider with private;

   overriding
   procedure Finalize (This : in out Module_Instance) is null;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class;
   --  Create a module instance.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  This module has no G-code commands.

private

   package TMC renames Homing_Module.TMC2240_Drivers_Module;
   package Kinematics renames Homing_Module.Kinematics_Module;
   package Config_Saving renames Homing_Module.Config_Saving_Module;

   subtype Ref is My_Modules.Module_Instance_Shared_Pointers.Ref;

   type Driver_Event_Kind is (Configure_Drivers, Begin_Capture, End_Capture, Restore_Drivers);

   type Driver_Event is new Extra_Block_Resetting_Data with record
      Instance_Ref : Ref;
      TMC_Ref      : Ref;
      Kind         : Driver_Event_Kind;
      Parameters   : TMC.Homing_Driver_Parameters;
   end record;

   overriding
   procedure Process_After_Block (This : Driver_Event; Context : Block_End_Context'Class);
   --  Once the motion before it has run on the hardware, configure the homing drivers, start or end a capture, or
   --  restore the drivers. An ended capture is kept in the module instance.

   overriding
   function Describe_Block_End (This : Driver_Event with Unreferenced) return Block_End_Description
   is ((Reason => "StallGuard calibration", others => <>));

   type Step_Kind is
     (Move_By,
      Move_To,
      Reset_To,
      Driver_Step,
      Loop_Approach,
      Home_Prerequisites,
      Mark_Unhomed,
      Prepare_Axis,
      Save_Config);

   type Motion_Step is record
      Kind       : Step_Kind;
      Distance   : Length := 0.0 * mm;
      --  The axis coordinate for Move_To and Reset_To, the distance for Move_By and the approach move of
      --  Loop_Approach.
      Feedrate   : Velocity := 0.0 * mm / s;
      Event      : Driver_Event_Kind := Configure_Drivers;
      --  For Driver_Step. A Loop_Approach always ends its capture after the loop.
      Parameters : TMC.Homing_Driver_Parameters;
      Travel       : Length := 0.0 * mm;
      --  How far a Loop_Approach may travel before the hardware reports that its detector never stopped it.
      Settle_Time  : Time := 0.0 * s;
      --  How long a Loop_Approach runs at full speed before its detector is watched, as homing gives it.
      Ignore_Detector : Boolean := False;
      --  Whether a Loop_Approach has no stop condition and always covers Travel, to measure along homing's motion.
   end record;

   package Motion_Step_Vectors is new Ada.Containers.Vectors (Positive, Motion_Step);

   type Motion_Script is new Wizards.Wizard_Motion with record
      Axis              : Axis_Name;
      Instance_Ref      : Ref;
      Homing_Ref        : Ref;
      TMC_Ref           : Ref;
      Config_Saving_Ref : Ref;
      Stop_Conditions   : My_Modules.Loop_Move_Stop_Condition_Array;
      Steps             : Motion_Step_Vectors.Vector;
   end record;
   --  Moves of one axis in coordinates that ignore homing and the workspace, as homing makes them. Only
   --  Home_Prerequisites moves other axes, as G28 does before it homes the axis.

   overriding
   procedure Execute (This : Motion_Script; Planner : Planner_Interface'Class);
   --  Queue the steps in order. A Loop_Approach is planned as a homing pass is, resolves its stop as if at the end of
   --  the axis, which the next run of the wizard corrects from the capture, and keeps the loop's retained tail in the
   --  module instance.

   type StallGuard_Run is new Wizards.Wizard_Run with record
      Instance_Ref      : Ref;
      Homing_Ref        : Ref;
      Kinematics_Ref    : Ref;
      TMC_Ref           : Ref;
      Config_Saving_Ref : Ref;
      Axis              : Axis_Name;
   end record;

   overriding
   procedure Run (This : in out StallGuard_Run; Context : in out Wizards.Wizard_Context'Class);
   --  Carry out the calibration of This.Axis.

   protected type Module_Instance is new My_Modules.Module_Instance and My_Modules.Wizard_Provider with
      procedure Initialize (Homing_In, Kinematics_In, TMC_In, Config_Saving_In : Ref);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      function Wizard_Declarations return Wizards.Wizard_Declaration_Vectors.Vector;

      overriding
      function Wizard_Availability
        (Wizard : Virtual_String; Parameters : Wizards.Wizard_Parameters) return Virtual_String;

      overriding
      function Create_Wizard_Run
        (Self_Ref : Ref; Wizard : Virtual_String; Parameters : Wizards.Wizard_Parameters)
         return Wizards.Wizard_Run'Class;

      procedure Store_Capture (Capture_In : TMC2240_Capture);
      function Last_Capture return TMC2240_Capture;

      procedure Store_Tail (Tail_In : Length);
      function Last_Tail return Length;
   private
      Homing_Ref        : Ref;
      Kinematics_Ref    : Ref;
      TMC_Ref           : Ref;
      Config_Saving_Ref : Ref;
      Capture           : TMC2240_Capture;
      Tail              : Length := 0.0 * mm;
   end Module_Instance;

end Prunt.Default_Modules.StallGuard_Calibration;
