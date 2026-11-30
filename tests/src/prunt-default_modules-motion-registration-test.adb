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

with Ada.Exceptions;
with Ada.Numerics;
with Ada.Strings.Fixed;
with Prunt.JSON;

package body Prunt.Default_Modules.Motion.Registration.Test is


   use type Gcode_Arguments.Argument_Kind;

   type Command_Lines is array (Positive range <>) of Virtual_String;

   procedure Test_E_Multiplier_Changes_Keep_Logical_E (T : in out Trendy_Test.Operation'Class);
   procedure Test_E_Rebasing (T : in out Trendy_Test.Operation'Class);
   procedure Test_Estimation_State_Round_Trip (T : in out Trendy_Test.Operation'Class);
   procedure Test_Excessive_Extrusion_Arcs (T : in out Trendy_Test.Operation'Class);
   procedure Test_Excessive_Extrusion_Defaults_And_Limits (T : in out Trendy_Test.Operation'Class);
   procedure Test_Excessive_Extrusion_Linear_Moves (T : in out Trendy_Test.Operation'Class);
   procedure Test_Excessive_Extrusion_Recovery_And_Pause (T : in out Trendy_Test.Operation'Class);
   procedure Test_Failed_Save_Preparation_Keeps_Changes (T : in out Trendy_Test.Operation'Class);
   procedure Test_Feedrate_Changes_Queue_Apart (T : in out Trendy_Test.Operation'Class);
   procedure Test_G92_Offset_Keeps_Omitted_Axes (T : in out Trendy_Test.Operation'Class);
   procedure Test_Near_Tolerance_Arc_Bounds (T : in out Trendy_Test.Operation'Class);
   procedure Test_Park_Position_Keeps_Unhomed_Axes (T : in out Trendy_Test.Operation'Class);
   procedure Test_Park_Return_Extrusion_Wait (T : in out Trendy_Test.Operation'Class);
   procedure Test_Pause_Park_Moves_Ready_Groups (T : in out Trendy_Test.Operation'Class);
   procedure Test_Rejected_Moves_Keep_E_Offset (T : in out Trendy_Test.Operation'Class);
   procedure Test_Rejected_Retraction_Settings (T : in out Trendy_Test.Operation'Class);
   procedure Test_Replace_G0_With_G1 (T : in out Trendy_Test.Operation'Class);
   procedure Test_Retract_Checks_Homing (T : in out Trendy_Test.Operation'Class);
   procedure Test_Saved_Position_Restores_Logical_E (T : in out Trendy_Test.Operation'Class);
   procedure Test_Saved_Position_Z_Hop (T : in out Trendy_Test.Operation'Class);
   procedure Test_Scaled_Extrusion_Queues_No_State (T : in out Trendy_Test.Operation'Class);
   procedure Test_Stored_Position_Update_Reads_Executed_Once (T : in out Trendy_Test.Operation'Class);
   procedure Test_Unhomed_Moves_Keep_State (T : in out Trendy_Test.Operation'Class);
   procedure Test_Volumetric_Arcs_And_Guards (T : in out Trendy_Test.Operation'Class);
   procedure Test_Volumetric_Inch_Units_And_Retract (T : in out Trendy_Test.Operation'Class);
   procedure Test_Volumetric_Linear_Moves (T : in out Trendy_Test.Operation'Class);
   procedure Test_Volumetric_Settings (T : in out Trendy_Test.Operation'Class);
   procedure Test_Volumetric_State_And_Config (T : in out Trendy_Test.Operation'Class);
   procedure Test_Workspace_Bounds (T : in out Trendy_Test.Operation'Class);

   type Mock_Planner_Data is record
      Pos              : Position := [others => 0.0 * mm];
      Count            : Planner_Corner_ID := 0;
      Helices          : Natural := 0;
      Feedrate         : Velocity := 0.0 * mm / s;
      Executed         : Planner_Corner_ID := Planner_Corner_ID'Last;
      Report           : Virtual_String;
      Bounds           : Motion_Planner.Workspace_Bounds :=
        (Kind                        => Motion_Planner.Rectangular_Workspace,
         Lower_X | Lower_Y | Lower_Z => -1000.0 * mm,
         Upper_X | Upper_Y | Upper_Z => 1000.0 * mm,
         Lower_E                     => -1.0E100 * mm,
         Upper_E                     => 1.0E100 * mm);
      Starts_From_Stop : Boolean := False;
      Resets           : Natural := 0;
      Moving_Resets    : Natural := 0;
      --  The resets queued straight after a move, which share its corner.
      Largest_E        : Length := 0.0 * mm;
      --  The largest E coordinate magnitude of any queued corner.
      Swept            : Dimensionless := 0.0;
      --  The total angle that the queued helices sweep, classified as the planner classifies them.
      Homed            : Axis_Flags := [others => True];
      Extrusion_Waits  : Natural := 0;
      --  The park return extrusion waits flushed.
      Corners_At_Wait  : Planner_Corner_ID := 0;
      --  The number of corners queued when the last of them was flushed.
      Execute_After    : Natural := 0;
      --  If nonzero, the number of executed-corner reads after which every queued corner executes, as the step
      --  generator can publish a corner between two reads.
   end record;

   type Mock_Planner is new Planner_Interface with record
      Data : access Mock_Planner_Data;
   end record;

   overriding
   function Get_Last_Position (This : Mock_Planner) return Position
   is (This.Data.Pos);
   overriding
   function Next_Move_Starts_From_Stop (This : Mock_Planner) return Boolean
   is (This.Data.Starts_From_Stop);
   overriding
   function Get_Last_Kinematic_Parameters (This : Mock_Planner) return Motion_Planner.Kinematic_Parameters
   is ((Bounds => This.Data.Bounds, others => <>));
   overriding
   function Get_State_Anchor_Corner_ID (This : Mock_Planner) return Planner_Corner_ID
   is (This.Data.Count);
   overriding
   function Get_Last_Executed_Corner_ID (This : Mock_Planner) return Planner_Corner_ID;
   overriding
   procedure Mark_Axis_Homed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   procedure Mark_Axis_Unhomed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   function Axis_Is_Homed (This : Mock_Planner; Axis : Axis_Name) return Boolean
   is (This.Data.Homed (Axis));
   overriding
   function Cancellation_Is_Active (This : Mock_Planner) return Boolean
   is (False);
   overriding
   function Is_Estimate (This : Mock_Planner) return Boolean
   is (False);
   overriding
   procedure Add_Corner
     (This          : Mock_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False);
   overriding
   procedure Add_Helix
     (This          : Mock_Planner;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True);
   overriding
   procedure Add_Corner_Data (This : Mock_Planner; Corner_Data : Extra_Corner_Data'Class) is null;
   overriding
   procedure Flush
     (This        : Mock_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);
   overriding
   procedure Resolve_Homing_Move (This : Mock_Planner; Stopped_Position : Position) is null;
   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Mock_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is null;
   overriding
   procedure Change_Move_Limits (This : Mock_Planner; Limits : Motion_Planner.Motion_Limits) is null;
   overriding
   function Get_Move_Limits (This : Mock_Planner) return Motion_Planner.Motion_Limits
   is (Motion_Planner.No_Motion_Limits);
   overriding
   procedure Flush_And_Reset_Position
     (This          : Mock_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False);

   overriding
   function Get_Last_Executed_Corner_ID (This : Mock_Planner) return Planner_Corner_ID is
      Result : constant Planner_Corner_ID := Planner_Corner_ID'Min (This.Data.Count, This.Data.Executed);
   begin
      if This.Data.Execute_After > 0 then
         This.Data.Execute_After := @ - 1;
         if This.Data.Execute_After = 0 then
            This.Data.Executed := This.Data.Count;
         end if;
      end if;
      return Result;
   end Get_Last_Executed_Corner_ID;

   overriding
   procedure Flush_And_Reset_Position
     (This          : Mock_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False)
   is
      pragma Unreferenced (Extra_Data, Ignore_Bounds);
   begin
      if not This.Data.Starts_From_Stop then
         This.Data.Moving_Resets := @ + 1;
      end if;
      This.Data.Pos := New_Position;
      This.Data.Resets := @ + 1;
      This.Data.Starts_From_Stop := True;
   end Flush_And_Reset_Position;

   overriding
   procedure Add_Corner
     (This          : Mock_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is
      pragma Unreferenced (Dwell_After, Ignore_Bounds);
   begin
      --  As in the controller.
      if Require_Homed then
         for Axis in Axis_Name loop
            if Pos (Axis) /= This.Data.Pos (Axis) and then not This.Data.Homed (Axis) then
               raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
            end if;
         end loop;
      end if;

      This.Data.Pos := Pos;
      This.Data.Count := @ + 1;
      This.Data.Feedrate := Feedrate;
      This.Data.Starts_From_Stop := False;
      This.Data.Largest_E := Length'Max (@, abs Pos (E_Axis));
   end Add_Corner;

   overriding
   procedure Add_Helix
     (This          : Mock_Planner;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is
      Arc : constant Motion_Planner.Helix_Arc :=
        Motion_Planner.Executed_Helix_Arc (This.Data.Pos, Pos, Center, Clockwise);
   begin
      --  As in the controller, since a full circle moves X and Y without changing them.
      if Require_Homed then
         for Axis in Axis_Name when Axis in X_Axis | Y_Axis loop
            if not This.Data.Homed (Axis) then
               raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
            end if;
         end loop;
      end if;

      This.Data.Helices := @ + 1;
      if Arc.Is_Arc then
         This.Data.Swept := @ + abs Arc.Theta_Delta;
      end if;
      This.Add_Corner (Pos, Feedrate, Dwell_After, Require_Homed);
   end Add_Helix;

   type Mock_Pause_Context is new Pause_Context with record
      Pos               : Position := [others => 0.0 * mm];
      Motors_Enabled    : Axis_Flags := [others => True];
      Extrusion_Allowed : Boolean := True;
   end record;

   overriding
   function Get_Pause_Position (This : Mock_Pause_Context) return Position
   is (This.Pos);
   overriding
   function Get_Last_Command_Index (This : Mock_Pause_Context) return Command_Index
   is (0);
   overriding
   function Axis_Motors_Are_Enabled (This : Mock_Pause_Context; Axis : Axis_Name) return Boolean
   is (This.Motors_Enabled (Axis));
   overriding
   function Extrusion_Is_Allowed (This : Mock_Pause_Context) return Boolean
   is (This.Extrusion_Allowed);

   type Mock_Block_End_Data is record
      Denied_Checks : Natural := 0;
      --  The number of extrusion permission checks that deny extrusion before the checks allow it.
      Checks        : Natural := 0;
      Cancelling    : Boolean := False;
      Logs          : Natural := 0;
   end record;

   type Mock_Block_End_Context is new Block_End_Context with record
      Data : access Mock_Block_End_Data;
   end record;

   overriding
   function Get_Last_Command_Index (This : Mock_Block_End_Context) return Command_Index
   is (0);
   overriding
   procedure Wait_For_Idle (This : Mock_Block_End_Context) is null;
   overriding
   procedure Catch_Up_Planner_State (This : Mock_Block_End_Context) is null;
   overriding
   procedure Prepare_Config_For_Save (This : Mock_Block_End_Context) is null;
   overriding
   procedure Log (This : Mock_Block_End_Context; Message : Virtual_String);
   overriding
   procedure Log_If_Interactive (This : Mock_Block_End_Context; Message : Virtual_String) is null;
   overriding
   function Cancellation_Is_Active (This : Mock_Block_End_Context) return Boolean
   is (This.Data.Cancelling);
   overriding
   function Extrusion_Is_Allowed (This : Mock_Block_End_Context) return Boolean;

   function Create_Instance
     (Settings      : User_Config;
      Status        : Status_Manager.Status_Emitter;
      Settings_Data : access Config.Config_Data := null) return My_Modules.Module_Instance_Shared_Pointers.Ref;

   function Create_Instance
     (Settings      : User_Config;
      Status        : Status_Manager.Status_Emitter;
      Settings_Data : access Config.Config_Data := null) return My_Modules.Module_Instance_Shared_Pointers.Ref
   is
      Data : Config.Config_Data;

      function Create return My_Modules.Module_Instance_Parent'Class;

      function Create return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Module_Instance do
            Result.Initialize (Settings, (if Settings_Data = null then Data else Settings_Data.all), Status);
         end return;
      end Create;
   begin
      return Result : My_Modules.Module_Instance_Shared_Pointers.Ref do
         Result.Set (Create'Access);
      end return;
   end Create_Instance;

   procedure Dispatch_Command
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Mock_Planner; Line : Virtual_String);

   procedure Dispatch_Command
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Mock_Planner; Line : Virtual_String)
   is
      Args    : Gcode_Arguments.Arguments := Gcode_Arguments.Parse_Arguments (Line);
      Letter  : constant Gcode_Identifier_Argument_Index :=
        (if Args.Kind ('M') = Gcode_Arguments.Non_Existent_Kind then 'G' else 'M');
      Command : constant Gcode_Command_Identifier := (Letter, Args.Consume_Integer (Letter));
   begin
      Gcode_Dispatch (Module'(My_Modules.Module with null record), Instance, Args, Planner, Command);
      Args.Validate_All_Consumed;
   end Dispatch_Command;

   overriding
   function Extrusion_Is_Allowed (This : Mock_Block_End_Context) return Boolean is
   begin
      This.Data.Checks := @ + 1;
      return This.Data.Checks > This.Data.Denied_Checks;
   end Extrusion_Is_Allowed;

   overriding
   procedure Flush
     (This        : Mock_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is
   begin
      if Extra_Data in Motion_Report_Event then
         This.Data.Report := Motion_Report_Event (Extra_Data).Message;
      elsif Extra_Data in Park_Return_Extrusion_Wait_Event then
         This.Data.Extrusion_Waits := @ + 1;
         This.Data.Corners_At_Wait := This.Data.Count;
      end if;
      This.Data.Starts_From_Stop := True;
   end Flush;

   function Linear_Rejected
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Mock_Planner;
      E        : Dimensionless;
      X        : Gcode_Optional_Float := (Present => False);
      Y        : Gcode_Optional_Float := (Present => False);
      Z        : Gcode_Optional_Float := (Present => False);
      F        : Gcode_Optional_Float := (Present => False);
      Rapid    : Boolean := False) return Boolean;

   function Linear_Rejected
     (Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Mock_Planner;
      E        : Dimensionless;
      X        : Gcode_Optional_Float := (Present => False);
      Y        : Gcode_Optional_Float := (Present => False);
      Z        : Gcode_Optional_Float := (Present => False);
      F        : Gcode_Optional_Float := (Present => False);
      Rapid    : Boolean := False) return Boolean is
   begin
      Module_Instance (Instance.Get.Element.all).Execute_Linear_Move
        (Planner, X, Y, Z, (Present => True, Value => E), F, Rapid);
      return False;
   exception
      when Error : Gcode_Bad_Inputs_Error =>
         return Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), "Excessive extrusion") /= 0;
   end Linear_Rejected;

   overriding
   procedure Log (This : Mock_Block_End_Context; Message : Virtual_String) is
      pragma Unreferenced (Message);
   begin
      This.Data.Logs := @ + 1;
   end Log;

   procedure Test_E_Multiplier_Changes_Keep_Logical_E (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      function E_G92_Offset_Status return Dimensionless
      is (Prunt.JSON.Read (Status.JSON_Data).Get ("Motion").Get ("G92 offset").Get ("E_AXIS").Get);
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "G1 E10 F600");
      T.Assert (Data.Pos (E_Axis) = 10.0 * mm);

      --  At this flow the physical E divided by E_Multiplier is about 1.0E19 mm, which adding a logical E of 10 mm to
      --  does not change. Changing the flow back without a move in between still gives logical E 10 exactly, so an
      --  absolute E10 does not move the extruder.
      Dispatch_Command (Instance, Planner, "M221 S0.0000000000000001");
      Dispatch_Command (Instance, Planner, "M221 S100");
      Dispatch_Command (Instance, Planner, "G1 E10");
      T.Assert (Data.Pos (E_Axis) = 10.0 * mm, "two flow changes without a move keep the logical E exactly");
      Dispatch_Command (Instance, Planner, "G1 E11");
      T.Assert (Data.Pos (E_Axis) = 11.0 * mm, "a move after the flow changes extrudes from the kept logical E");

      --  A filament diameter this large makes the volumetric E_Multiplier as small.
      Dispatch_Command (Instance, Planner, "M200 D10000000000");
      Dispatch_Command (Instance, Planner, "M200 S0");
      Dispatch_Command (Instance, Planner, "G1 E11");
      T.Assert (Data.Pos (E_Axis) = 11.0 * mm, "two volumetric changes without a move keep the logical E exactly");

      --  The status reports the logical E at physical E zero as the E G92 offset.
      Dispatch_Command (Instance, Planner, "G92 E5");
      T.Assert (E_G92_Offset_Status = -6.0, "the E G92 offset status is the logical E at physical E zero");
      Dispatch_Command (Instance, Planner, "M221 S50");
      T.Assert (E_G92_Offset_Status = -17.0, "the E G92 offset status follows the flow scale");
      Dispatch_Command (Instance, Planner, "G1 E6");
      T.Assert (Data.Pos (E_Axis) = 11.5 * mm, "the flow scale applies from the logical E set by G92");
   end Test_E_Multiplier_Changes_Keep_Logical_E;

   procedure Test_E_Rebasing (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;

      procedure Start (Pos : Position; Starts_From_Stop : Boolean);

      procedure Run (Line : String);

      function Rejected (Line : String) return Boolean;

      procedure Tiny_Arc (X, Y, J : Dimensionless);
      --  Queue a clockwise arc to X and Y about the centre J from the start, extruding 1000 m.

      function Near (Left, Right : Length) return Boolean
      is (abs (Left - Right) <= 1.0E-6 * mm);

      procedure Start (Pos : Position; Starts_From_Stop : Boolean) is
      begin
         Data := (Pos => Pos, Starts_From_Stop => Starts_From_Stop, others => <>);
         Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      end Start;

      procedure Run (Line : String) is
      begin
         Dispatch_Command (Instance, Planner, +Line);
      end Run;

      function Rejected (Line : String) return Boolean is
      begin
         Run (Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;

      procedure Tiny_Arc (X, Y, J : Dimensionless) is
      begin
         --  Queued without parsing so that X can be given to the last bit.
         Module_Instance (Instance.Get.Element.all).Execute_Arc_Move
           (Planner,
            (True, X),
            (True, Y),
            (Present => False),
            (True, 1_000_000.0),
            (True, 600.0),
            Clockwise   => True,
            Offset_Form => True,
            I           => (Present => False),
            J           => (True, J),
            R           => 0.0);
      end Tiny_Arc;
   begin
      T.Register;

      T.Assert (Plan_E_Rebase (0.0 * mm, E_Rebase_Limit, Planner.Get_Last_Kinematic_Parameters) = (1, 0));
      T.Assert (Plan_E_Rebase (1.0 * mm, E_Rebase_Limit + 1.0 * mm, Planner.Get_Last_Kinematic_Parameters) = (1, 1));
      T.Assert (Plan_E_Rebase (0.0 * mm, -3.0 * E_Rebase_Limit, Planner.Get_Last_Kinematic_Parameters) = (3, 2));
      T.Assert (Plan_E_Rebase (1.0 * mm, 3.0 * E_Rebase_Limit, Planner.Get_Last_Kinematic_Parameters) = (3, 3));

      --  A motion command that starts from a stop resets E once it is far enough from zero. The offset takes up the
      --  removed E, so the logical E position does not change.
      Start ([E_Axis => 1500.0 * mm, others => 0.0 * mm], Starts_From_Stop => True);
      Run ("G92 E10");
      Run ("G1 E20");
      T.Assert (Data.Resets = 1, "a move from a stop resets E");
      T.Assert (Near (Data.Pos (E_Axis), 10.0 * mm), "the reset keeps the logical E position");
      Run ("G1 E20");
      T.Assert (Data.Count = 1, "the logical E position is unchanged after the reset");

      Start ([E_Axis => 999.0 * mm, others => 0.0 * mm], Starts_From_Stop => True);
      Run ("G1 E1000");
      T.Assert (Data.Resets = 0, "E below the threshold is left alone");

      Start ([E_Axis => 1500.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("G1 E1501");
      T.Assert (Data.Resets = 0 and then Near (Data.Pos (E_Axis), 1501.0 * mm), "a moving machine is not reset");

      Start ([E_Axis => 1500.0 * mm, others => 0.0 * mm], Starts_From_Stop => True);
      Data.Bounds.Lower_E := -1.0E9 * mm;
      Data.Bounds.Upper_E := 1.0E9 * mm;
      Run ("G1 E1501");
      T.Assert (Data.Resets = 0 and then Near (Data.Pos (E_Axis), 1501.0 * mm), "a bounded E is never reset");
      T.Assert (Plan_E_Rebase (0.0 * mm, 2.0 * E_Rebase_Limit, Planner.Get_Last_Kinematic_Parameters) = (1, 0));

      --  A move that would take E beyond the limit stops to reset it first.
      Start ([E_Axis => 400_000.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      Run ("G1 E200000");
      T.Assert (Data.Resets = 1 and then Data.Count = 1, "a move leaving the limit is reset first");
      T.Assert (Data.Moving_Resets = 0, "the moves before a reset are flushed so that it has a corner of its own");
      T.Assert (Near (Data.Pos (E_Axis), 200_000.0 * mm));

      --  A move that changes E by more than the limit is split, with a reset before every piece away from zero.
      Start ([others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      Run ("G1 X30 E1200000");
      T.Assert (Data.Count = 3 and then Data.Resets = 2, "a long move is split into three pieces");
      T.Assert (Data.Moving_Resets = 0, "every piece is flushed before the reset after it");
      T.Assert (Data.Largest_E <= E_Rebase_Limit, "no piece leaves the limit");
      T.Assert (Near (Data.Pos (X_Axis), 30.0 * mm) and then Near (Data.Pos (E_Axis), 400_000.0 * mm));
      Run ("M82");
      Run ("G1 E1200000");
      T.Assert (Near (Data.Pos (E_Axis), 400_000.0 * mm), "the split move keeps the logical E position");

      Start ([X_Axis => 10.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      Run ("G2 X10 Y0 I-10 E1200000");
      T.Assert (Data.Helices = 3 and then Data.Resets = 2, "a long full circle is split into three arcs");
      T.Assert (Data.Largest_E <= E_Rebase_Limit, "no arc leaves the limit");
      T.Assert (Near (Data.Pos (X_Axis), 10.0 * mm) and then Near (Data.Pos (Y_Axis), 0.0 * mm));
      T.Assert (Near (Data.Pos (E_Axis), 400_000.0 * mm));

      --  Each piece of a split arc is classified again from its endpoints, so a piece end must not round onto or past
      --  either end of the piece, or the planner sweeps nearly a whole revolution for that piece. Rotating the start
      --  about the centre keeps a sweep this tiny in order.
      Start ([Y_Axis => 1.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      Tiny_Arc (X => 1.0E-18, Y => 1.0, J => -1.0);
      T.Assert (Data.Helices = 2 and then Data.Resets = 1, "a tiny arc changing E a lot is split into two arcs");
      T.Assert (Data.Swept < 1.0E-15, "the pieces of a tiny arc sweep only the arc");
      T.Assert (Data.Pos (X_Axis) = 1.0E-18 * mm and then Data.Pos (Y_Axis) = 1.0 * mm);

      --  Here the end of the first piece rounds onto the start, as half of one unit in the last place of X ties to it.
      --  The arc is split as its chord instead of as a full circle followed by the arc.
      Start ([X_Axis => 100.0 * mm, Y_Axis => 101.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      Tiny_Arc (X => 100.0 + 2.0**(-46), Y => 101.0, J => -1.0);
      T.Assert (Data.Count = 2 and then Data.Helices = 0, "an arc whose pieces collapse is split as its chord");
      T.Assert (Data.Pos (X_Axis) = (100.0 + 2.0**(-46)) * mm and then Data.Pos (Y_Axis) = 101.0 * mm);
      T.Assert (Near (Data.Pos (E_Axis), 500_000.0 * mm));

      --  The longest split move makes room for a snapshot before every piece, and for its feedrate change in the
      --  pending feedrate queue. Empty pending queues hold all of them, even while none of the move's corners have
      --  executed, so the move is never rejected forever.
      Start ([E_Axis => 1.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Data.Executed := 0;
      Run ("M83");
      Run ("G1 F600 E7999999");
      T.Assert
        (Data.Count = Max_E_Rebase_Pieces and then Data.Resets = Max_E_Rebase_Pieces,
         "the longest split move is queued with a reset before every piece");
      T.Assert (Data.Largest_E <= E_Rebase_Limit, "no piece of the longest split move leaves the limit");

      Start ([others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M83");
      T.Assert (Rejected ("G1 E9000000"), "a move needing too many pieces is rejected");
      T.Assert (Data.Count = 0 and then Data.Resets = 0, "a rejected move queues nothing");

      --  Firmware retraction resets E on the corner that changes it, and the Z lift keeps the reset E.
      Start ([E_Axis => -499_999.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M207 S2 F600 Z1");
      Run ("G10");
      T.Assert (Data.Resets = 1, "a retraction leaving the limit is reset first");
      T.Assert (Data.Pos = Position'[Z_Axis => 1.0 * mm, E_Axis => -2.0 * mm, others => 0.0 * mm]);

      Start ([E_Axis => 499_999.0 * mm, others => 0.0 * mm], Starts_From_Stop => False);
      Run ("M207 S2 F600");
      Run ("M208 S5 F600");
      Run ("G10");
      Run ("G11");
      T.Assert (Data.Resets = 1, "a recovery leaving the limit is reset first");
      T.Assert (Near (Data.Pos (E_Axis), 7.0 * mm));
   end Test_E_Rebasing;

   procedure Test_Estimation_State_Round_Trip (T : in out Trendy_Test.Operation'Class) is
      Device           : constant Module := (My_Modules.Module with null record);
      Status           : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings         : User_Config;
      Live_Data        : aliased Mock_Planner_Data;
      Live_Planner     : constant Mock_Planner := (Data => Live_Data'Unchecked_Access);
      Live             : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Estimate_Data    : aliased Mock_Planner_Data;
      Estimate_Planner : constant Mock_Planner := (Data => Estimate_Data'Unchecked_Access);
      Estimate         : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      procedure Dispatch_To_Both (Line : Virtual_String);

      procedure Dispatch_To_Both (Line : Virtual_String) is
      begin
         Dispatch_Command (Live, Live_Planner, Line);
         Dispatch_Command (Estimate, Estimate_Planner, Line);
      end Dispatch_To_Both;
   begin
      T.Register;
      --  Nothing executes on the live planner, so the changes after the first move are planned but not committed.
      Live_Data.Executed := 0;
      Dispatch_Command (Live, Live_Planner, "G1 X5 Y5 F600");
      Dispatch_Command (Live, Live_Planner, "G60 S3");
      Dispatch_Command (Live, Live_Planner, "G91");
      Dispatch_Command (Live, Live_Planner, "G92 X100");
      Dispatch_Command (Live, Live_Planner, "M220 S50");
      Dispatch_Command (Live, Live_Planner, "M221 S80");

      Estimate_Data.Pos := Live_Data.Pos;
      declare
         State : constant Estimation_State'Class :=
           Estimation_State_Handler'Class (Live.Get.Element.all).Capture_Estimation_State;
      begin
         Estimation_State_Handler'Class (Estimate.Get.Element.all).Restore_Estimation_State (State, Estimate_Planner);
      end;

      Dispatch_To_Both ("G1 X2 E1");
      T.Assert
        (Estimate_Data.Pos = Live_Data.Pos and then Estimate_Data.Feedrate = Live_Data.Feedrate,
         "A restored instance moves with the captured positioning mode, offset, feedrate and scales");
      Dispatch_To_Both ("G61 S3 X Y F1200");
      T.Assert
        (Estimate_Data.Pos = Live_Data.Pos and then Estimate_Data.Feedrate = Live_Data.Feedrate,
         "A restored instance returns to a position saved before the capture");
      Dispatch_Command (Estimate, Estimate_Planner, "G90");
      Dispatch_To_Both ("G1 X1");
      T.Assert
        (Estimate_Data.Pos (X_Axis) /= Live_Data.Pos (X_Axis),
         "Commands dispatched to the restored instance do not change the live one");
   end Test_Estimation_State_Round_Trip;

   procedure Test_Excessive_Extrusion_Arcs (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings   : User_Config;
      Data       : aliased Mock_Planner_Data;
      Planner    : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance   : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Missing    : constant Gcode_Optional_Float := (Present => False);
      Start_Pos  : constant Position := [X_Axis => 10.0 * mm, others => 0.0 * mm];
      Finish_Pos : constant Position := [Y_Axis => 10.0 * mm, others => 0.0 * mm];
      Center     : constant Position := [others => 0.0 * mm];

      function Arc_Rejected
        (E           : Dimensionless;
         Full_Circle : Boolean := False;
         Clockwise   : Boolean := False;
         Radius_Form : Boolean := False;
         Radius      : Dimensionless := 10.0;
         Finish_X    : Dimensionless := 0.0;
         Finish_Y    : Dimensionless := 10.0) return Boolean;

      function Arc_Rejected
        (E           : Dimensionless;
         Full_Circle : Boolean := False;
         Clockwise   : Boolean := False;
         Radius_Form : Boolean := False;
         Radius      : Dimensionless := 10.0;
         Finish_X    : Dimensionless := 0.0;
         Finish_Y    : Dimensionless := 10.0) return Boolean is
      begin
         Module_Instance (Instance.Get.Element.all).Execute_Arc_Move
           (Planner,
            (True, (if Full_Circle then 10.0 else Finish_X)),
            (True, (if Full_Circle then 0.0 else Finish_Y)),
            Missing,
            (True, E),
            (True, 600.0),
            Clockwise   => Clockwise,
            Offset_Form => not Radius_Form,
            I           => (True, -10.0),
            J           => Missing,
            R           => Radius);
         return False;
      exception
         when Error : Gcode_Bad_Inputs_Error =>
            return Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), "Excessive extrusion") /= 0;
      end Arc_Rejected;
   begin
      T.Register;
      T.Assert (abs (Linear_XY_Distance (Start_Pos, Finish_Pos) - (200.0 * mm**2)**0.5) < 1.0E-10 * mm);
      T.Assert
        (abs (Helix_XY_Distance (Start_Pos, Finish_Pos, Center, False) - 5.0 * Ada.Numerics.Pi * mm) < 1.0E-10 * mm);
      T.Assert
        (abs (Helix_XY_Distance (Start_Pos, Finish_Pos, Center, True) - 15.0 * Ada.Numerics.Pi * mm) < 1.0E-10 * mm);
      Settings.Excessive_Extrusion_Prevention :=
        (Extrusion_Only        => (Kind => Enabled, Maximum_Length => 1.0 * mm),
         Extrusion_To_XY_Ratio => (Kind => Enabled, Maximum_Ratio => 0.25));
      Data.Pos := Start_Pos;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Arc_Rejected (4.0));
      T.Assert (Data.Count = 0, "rejected arcs queue no motion");
      T.Assert (not Linear_Rejected (Instance, Planner, 0.0, Z => (True, 1.0)));
      T.Assert (Data.Feedrate = Settings.Motion_Gcode.Default_G1_Feedrate, "rejected arcs preserve feedrate");
      T.Assert (not Arc_Rejected (3.8), "arc length allows extrusion that would exceed the chord ratio");
      T.Assert (Data.Helices = 1);

      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Arc_Rejected (16.0, Full_Circle => True));
      T.Assert (not Arc_Rejected (15.0, Full_Circle => True), "full circles use circumference, not zero XY travel");
      T.Assert (Data.Helices = 1);

      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (not Arc_Rejected (11.0, Clockwise => True), "clockwise major arcs use the complete sweep");
      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Arc_Rejected (4.0, Radius_Form => True));
      T.Assert (not Arc_Rejected (3.8, Radius_Form => True), "radius-form arcs use arc length");
      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (not Arc_Rejected (11.0, Radius_Form => True, Radius => -10.0), "negative radius selects a major arc");

      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Arc_Rejected (4.0, Finish_Y => 20.0), "non-extruding radial corrections cannot dilute the ratio");
      T.Assert (Data.Count = 0, "rejected corrected arcs queue neither the helix nor correction");
      T.Assert (not Arc_Rejected (3.8, Finish_Y => 20.0));
      T.Assert (Data.Count = 2 and then Data.Helices = 1);
      Data := (Pos => Start_Pos, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Arc_Rejected (2.6, Finish_X => 20.0, Finish_Y => 0.0), "zero-sweep arcs check the fallback line");
      T.Assert (not Arc_Rejected (2.5, Finish_X => 20.0, Finish_Y => 0.0));
      T.Assert (Data.Helices = 0);
   end Test_Excessive_Extrusion_Arcs;

   procedure Test_Excessive_Extrusion_Defaults_And_Limits (T : in out Trendy_Test.Operation'Class) is
      Settings    : User_Config_Excessive_Extrusion_Prevention;
      Schema      : constant Config.Config_Property_Maps.Map := My_Config_Conversions.Build_Schema;
      Guards      : constant Config.Config_Property_Parameters_Sequence :=
        Config.Config_Property_Parameters_Sequence (Schema ("Excessive_Extrusion_Prevention"));
      Only_Limit  : constant Config.Config_Property_Parameters_Sequence :=
        Config.Config_Property_Parameters_Sequence (Guards.Children ("Extrusion_Only"));
      Ratio_Limit : constant Config.Config_Property_Parameters_Sequence :=
        Config.Config_Property_Parameters_Sequence (Guards.Children ("Extrusion_To_XY_Ratio"));

      function Rejected (E, XY : Length) return Boolean;

      function Rejected (E, XY : Length) return Boolean is
      begin
         Validate_Extrusion_Limits (Settings, E, XY);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      T.Assert (Settings.Extrusion_Only.Kind = Disabled and then Settings.Extrusion_To_XY_Ratio.Kind = Disabled);
      T.Assert (Config.Config_Property_Parameters_Variant (Only_Limit.Children ("Kind")).Default = "Disabled");
      T.Assert (Config.Config_Property_Parameters_Variant (Ratio_Limit.Children ("Kind")).Default = "Disabled");
      T.Assert (not Rejected (1.0E100 * mm, 0.0 * mm), "extrusion-only guard defaults to disabled");
      T.Assert (not Rejected (1.0E100 * mm, 1.0E-100 * mm), "ratio guard defaults to disabled");

      Settings.Extrusion_Only := (Kind => Enabled, Maximum_Length => 5.0 * mm);
      T.Assert (not Rejected (5.0 * mm, 0.0 * mm), "extrusion-only threshold is inclusive");
      T.Assert (Rejected (5.001 * mm, 0.0 * mm));
      T.Assert (not Rejected (100.0 * mm, 1.0 * mm), "extrusion-only limit does not restrict XY moves");
      Settings.Extrusion_Only := (Kind => Disabled);
      Settings.Extrusion_To_XY_Ratio := (Kind => Enabled, Maximum_Ratio => 0.25);
      T.Assert (not Rejected (100.0 * mm, 0.0 * mm), "ratio guard does not enable the extrusion-only guard");
      T.Assert (not Rejected (2.5 * mm, 10.0 * mm), "ratio threshold is inclusive");
      T.Assert (Rejected (2.501 * mm, 10.0 * mm));
      T.Assert (Rejected (1.0 * mm, 1.0E-300 * mm), "tiny XY moves cannot bypass the guard");

      Settings.Extrusion_Only := (Kind => Enabled, Maximum_Length => 0.0 * mm);
      Settings.Extrusion_To_XY_Ratio := (Kind => Enabled, Maximum_Ratio => 0.0);
      T.Assert (Rejected (0.001 * mm, 0.0 * mm) and then Rejected (0.001 * mm, 10.0 * mm));
      T.Assert (not Rejected (0.0 * mm, 0.0 * mm) and then not Rejected (-100.0 * mm, 0.0 * mm));
      T.Assert (not Rejected (-100.0 * mm, 1.0 * mm), "retractions are unrestricted");
   end Test_Excessive_Extrusion_Defaults_And_Limits;

   procedure Test_Excessive_Extrusion_Linear_Moves (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
   begin
      T.Register;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (not Linear_Rejected (Instance, Planner, 100.0), "disabled extrusion-only limit permits large moves");
      T.Assert
        (not Linear_Rejected (Instance, Planner, 200.0, X => (True, 0.001)), "disabled ratio permits large moves");

      Settings.Excessive_Extrusion_Prevention :=
        (Extrusion_Only        => (Kind => Enabled, Maximum_Length => 5.0 * mm),
         Extrusion_To_XY_Ratio => (Kind => Enabled, Maximum_Ratio => 0.25));
      Data := (others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Linear_Rejected (Instance, Planner, 5.1, Z => (True, 10.0), F => (True, 600.0)));
      T.Assert (Data.Count = 0, "rejected Z/E moves queue no motion");
      T.Assert (not Linear_Rejected (Instance, Planner, 5.0));
      T.Assert (Data.Feedrate = Settings.Motion_Gcode.Default_G1_Feedrate, "rejection leaves the feedrate unchanged");
      T.Assert (Linear_Rejected (Instance, Planner, 7.501, X => (True, 6.0), Y => (True, 8.0), Z => (True, 100.0)));
      T.Assert (Data.Count = 1, "Z travel does not dilute the extrusion to XY ratio");
      T.Assert (not Linear_Rejected (Instance, Planner, 7.5, X => (True, 6.0), Y => (True, 8.0)));
      T.Assert (Linear_Rejected (Instance, Planner, 10.1, X => (True, 12.0), Y => (True, 16.0), Rapid => True));
      T.Assert (not Linear_Rejected (Instance, Planner, -100.0), "large retractions remain allowed");

      Data := (others => <>);
      Settings.Motion_Gcode.Default_G92_E_Offset := 100.0 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Linear_Rejected (Instance, Planner, 105.1), "absolute E is checked as a displacement from G92");
      T.Assert (not Linear_Rejected (Instance, Planner, 105.0));
      Module_Instance (Instance.Get.Element.all).Set_Virtual_Position_State
        (Planner, (Present => False), (Present => False), (Present => False), (True, 1000.0));
      T.Assert (Linear_Rejected (Instance, Planner, 1005.1), "changing G92 cannot bypass the guard");
      T.Assert (not Linear_Rejected (Instance, Planner, 1005.0));

      Data := (others => <>);
      Settings.Motion_Gcode.Default_Positioning := Relative_Positioning_Mode;
      Settings.Motion_Gcode.Default_E_Positioning := Relative_E_Positioning_Mode;
      Settings.Motion_Gcode.Default_Flow_Scale := 2.0;
      Settings.Motion_Gcode.Default_G92_E_Offset := 100.0 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Linear_Rejected (Instance, Planner, 3.0), "flow scaling is included in relative E-only limits");
      T.Assert (not Linear_Rejected (Instance, Planner, 2.5));
      T.Assert (Data.Pos (E_Axis) = 5.0 * mm);
      T.Assert
        (Linear_Rejected (Instance, Planner, 1.3, X => (True, 10.0)), "flow scaling is included in ratio limits");
      T.Assert (not Linear_Rejected (Instance, Planner, 1.25, X => (True, 10.0)));

      Data := (others => <>);
      Settings.Motion_Gcode.Default_Units := Inch_Units_Mode;
      Settings.Motion_Gcode.Default_Flow_Scale := 1.0;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Linear_Rejected (Instance, Planner, 0.2), "inch E inputs are converted to mm before checking");
      T.Assert (not Linear_Rejected (Instance, Planner, 0.1));
   end Test_Excessive_Extrusion_Linear_Moves;

   procedure Test_Excessive_Extrusion_Recovery_And_Pause (T : in out Trendy_Test.Operation'Class) is
      Device             : constant Module := (My_Modules.Module with null record);
      Status             : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings           : User_Config;
      Data               : aliased Mock_Planner_Data;
      Planner            : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Context            : Mock_Pause_Context;
      Rejected           : Boolean;
      At_Limit_E_Offsets : constant array (1 .. 2) of Length := [0.7 * mm, -0.7 * mm];
   begin
      T.Register;
      Settings.Excessive_Extrusion_Prevention.Extrusion_Only := (Kind => Enabled, Maximum_Length => 5.0 * mm);
      Settings.Motion_Gcode.Firmware_Retract_Length := 6.0 * mm;
      Settings.Motion_Gcode.Firmware_Retract_Z_Lift := 2.0 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Module_Instance (Instance.Get.Element.all).Execute_Retract (Planner, (Present => False));
      Rejected := False;
      begin
         Module_Instance (Instance.Get.Element.all).Execute_Recover (Planner);
      exception
         when Gcode_Bad_Inputs_Error =>
            Rejected := True;
      end;
      T.Assert
        (Rejected and then Data.Count = 2 and then Data.Pos (Z_Axis) = 2.0 * mm,
         "rejected recovery does not lower Z or queue extrusion");
      Module_Instance (Instance.Get.Element.all).Apply_Retraction_Settings
        (Planner, (Present => False), (True, 4.0), (Present => False));
      Module_Instance (Instance.Get.Element.all).Execute_Recover (Planner);
      T.Assert (Data.Count = 4 and then Data.Pos (Z_Axis) = 0.0 * mm, "rejection preserves the retracted state");

      Data := (others => <>);
      Settings.Motion_Gcode.Default_Auto_Retract_Enabled := True;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (not Linear_Rejected (Instance, Planner, -2.0));
      T.Assert
        (Linear_Rejected (Instance, Planner, 0.0, F => (True, 600.0)), "auto-recovery checks physical distance");
      T.Assert (Data.Count = 2 and then Data.Pos (Z_Axis) = 2.0 * mm, "auto-recovery rejection queues nothing");

      --  A park E offset beyond the extrusion-only limit, in either direction, is a config error, because the park or
      --  the return would extrude it while paused, where a rejection stops the machine.
      Settings.Pause_Park := (Kind => No_Park_Move);
      T.Assert (Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "no park move has no E offset");
      Settings.Pause_Park :=
        (Kind               => Relative_Park_Move,
         Relative_Park_Move => (X_Offset => 10.0 * mm, Z_Offset => 2.0 * mm, E_Offset => 6.0 * mm, others => <>));
      T.Assert (not Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "excessive park extrusion is an error");
      Settings.Pause_Park.Relative_Park_Move.E_Offset := -6.0 * mm;
      T.Assert (not Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "excessive return extrusion is an error");
      Settings.Pause_Park.Relative_Park_Move.E_Offset := -5.0 * mm;
      T.Assert (Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "an offset at the limit is allowed");
      Settings.Pause_Park := (Kind => Absolute_Park_Move, Absolute_Park_Move => (E_Offset => 6.0 * mm, others => <>));
      T.Assert (not Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "absolute parks check the offset too");
      Settings.Pause_Park.Absolute_Park_Move.E_Offset := -6.0 * mm;
      T.Assert (not Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings));
      Settings.Pause_Park.Absolute_Park_Move.E_Offset := 5.0 * mm;
      T.Assert (Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings));
      Settings.Excessive_Extrusion_Prevention.Extrusion_Only := (Kind => Disabled);
      Settings.Pause_Park.Absolute_Park_Move.E_Offset := 600.0 * mm;
      T.Assert (Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings), "a disabled limit allows any offset");

      --  Pausing and resuming do not check again. At this pause E, 123.456 + 0.7 - 123.456 and
      --  123.456 - (123.456 - 0.7) both round to more than 0.7, so a check of the moved distance would stop the
      --  machine for an offset that is at the limit.
      Settings.Excessive_Extrusion_Prevention.Extrusion_Only := (Kind => Enabled, Maximum_Length => 0.7 * mm);
      Context.Pos := [E_Axis => 123.456 * mm, others => 0.0 * mm];
      for E_Offset of At_Limit_E_Offsets loop
         Settings.Pause_Park :=
           (Kind               => Relative_Park_Move,
            Relative_Park_Move => (X_Offset => 10.0 * mm, Z_Offset => 2.0 * mm, E_Offset => E_Offset, others => <>));
         T.Assert (Park_E_Offset_Is_Within_Extrusion_Only_Limit (Settings));
         T.Assert
           (abs ((Context.Pos (E_Axis) + E_Offset) - Context.Pos (E_Axis)) > abs E_Offset,
            "the moved distance rounds to more than the offset");
         Data := (Pos => Context.Pos, others => <>);
         Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
         Module_Instance (Instance.Get.Element.all).Handle_Pause (Planner, Context);
         T.Assert
           (Data.Count = 3 and then Data.Pos (E_Axis) = Context.Pos (E_Axis) + E_Offset,
            "a park at the limit is queued");
         Module_Instance (Instance.Get.Element.all).Handle_Resume (Planner, Context);
         T.Assert (Data.Count = 6 and then Data.Pos = Context.Pos, "the return from a park at the limit is queued");
      end loop;
   end Test_Excessive_Extrusion_Recovery_And_Pause;

   procedure Test_Failed_Save_Preparation_Keeps_Changes (T : in out Trendy_Test.Operation'Class) is
      Device      : constant Module := (My_Modules.Module with null record);
      Status      : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      File        : constant Config.Config_File :=
        Config.Create (Conversions.To_UTF_8_String (Next_Test_Filename), ["Motion" => Device.Config_Schema]);
      Config_Data : aliased Config.Config_Data := File.Get_Data ("Motion");
      Settings    : User_Config := My_Config_Conversions.Config_Data_To_User_Config (Config_Data);
      Data        : aliased Mock_Planner_Data;
      Planner     : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"), Config_Data'Access);
      Failed      : Boolean := False;
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "M207 S3");
      declare
         Good : constant Motion_Estimation_State :=
           Motion_Estimation_State
             (Estimation_State_Handler'Class (Instance.Get.Element.all).Capture_Estimation_State);
         Bad  : Motion_Estimation_State := Good;
      begin
         --  G-code can not set a value that the configuration can not hold, so the restored state brings one in.
         Bad.State.Recover_Extra_Length := 1.0E101 * mm;
         Estimation_State_Handler'Class (Instance.Get.Element.all).Restore_Estimation_State (Bad, Planner);
         begin
            Module_Instance (Instance.Get.Element.all).Prepare_Config_For_Save;
         exception
            when Constraint_Error =>
               Failed := True;
         end;
         T.Assert (Failed, "a value that the configuration can not hold fails the preparation");

         Estimation_State_Handler'Class (Instance.Get.Element.all).Restore_Estimation_State (Good, Planner);
         Module_Instance (Instance.Get.Element.all).Prepare_Config_For_Save;
      end;
      Settings := My_Config_Conversions.Config_Data_To_User_Config (Config_Data);
      T.Assert
        (Settings.Motion_Gcode.Firmware_Retract_Length = 3.0 * mm,
         "a failed preparation leaves its changes for the next one to record");
   end Test_Failed_Save_Preparation_Keeps_Changes;

   procedure Test_Feedrate_Changes_Queue_Apart (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Moves    : constant Positive := Positive (Pending_Feedrate_Queue_Length);
      Rejected : Boolean := False;

      function Image (Value : Integer) return String
      is (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both));

      procedure Run (Line : String);

      function Committed (Name : Virtual_String) return Dimensionless;
      --  Return the committed value of a Feedrate status field.

      procedure Run (Line : String) is
      begin
         Dispatch_Command (Instance, Planner, +Line);
      end Run;

      function Committed (Name : Virtual_String) return Dimensionless is
         Feedrate : constant Prunt.JSON.JSON_Value :=
           Prunt.JSON.Read (Status.JSON_Data).Get ("Motion").Get ("Feedrate");
      begin
         return Feedrate.Get (Name).Get;
      end Committed;
   begin
      T.Register;

      --  Nothing executes, so every change stays pending. Moves that each change the feedrate do not use the pending
      --  state queue, so more of them than it holds are accepted. The first is committed at once, as no corner is
      --  queued before it.
      T.Assert (Moves > Pending_State_Queue_Capacity + 1);
      Data.Executed := 0;
      for Move in 1 .. Moves loop
         Run ("G1 X" & Image (Move) & " F" & Image (600 + 60 * Move));
      end loop;
      T.Assert (Data.Count = Planner_Corner_ID (Moves), "feedrate changes never fill the pending state queue");
      T.Assert (Data.Feedrate = Dimensionless (10 + Moves) * mm / s, "the last move uses the last feedrate");

      --  Feedrate changes at the same corner share an entry, so any number of them fit.
      for Line in 1 .. 3 * Moves loop
         Run ("G1 F" & Image (6000 + Line));
      end loop;

      --  A change at the last queued corner fits in the full queue, but a change at a later corner waits until the
      --  planner executes the corners of older changes.
      Run ("G1 X" & Image (Moves + 1) & " F9000");
      begin
         Run ("G1 X" & Image (Moves + 2) & " F9060");
      exception
         when Gcode_Temporarily_Rejected_Error =>
            Rejected := True;
      end;
      T.Assert
        (Rejected and then Data.Count = Planner_Corner_ID (Moves + 1),
         "a feedrate change is rejected while the pending feedrate queue is full");
      Data.Executed := Planner_Corner_ID (Moves / 2);
      Run ("G1 X" & Image (Moves + 2) & " F9060");
      T.Assert
        (Data.Count = Planner_Corner_ID (Moves + 2) and then Data.Feedrate = 151.0 * mm / s,
         "executing corners makes room for later feedrate changes");

      --  A state snapshot and a feedrate change at the same corner both apply when it executes, and a cancellation
      --  restores the feedrate of the corner the machine stopped at.
      Data := (Executed => 0, others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Run ("G1 X1 F600");
      Run ("G1 X2 F1200");
      Run ("M220 S50");
      Run ("G1 X3 F1800");
      Run ("G1 X4 F2400");
      Module_Instance (Instance.Get.Element.all).Catch_Up_Planner_State (1);
      T.Assert (Committed ("Stored feedrate") = 20.0 and then Committed ("Feedrate scale") = 1.0);
      Module_Instance (Instance.Get.Element.all).Catch_Up_Planner_State (2);
      T.Assert
        (Committed ("Stored feedrate") = 30.0 and then Committed ("Feedrate scale") = 0.5,
         "committing a state snapshot keeps the feedrate changed at its corner");
      Module_Instance (Instance.Get.Element.all).Handle_Cancel (2, 4, Data.Pos);
      Run ("G1 X5");
      T.Assert (Data.Feedrate = 15.0 * mm / s, "a cancellation restores the committed feedrate and scale");
   end Test_Feedrate_Changes_Queue_Apart;

   procedure Test_G92_Offset_Keeps_Omitted_Axes (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      --  From 0.1 mm, G92 0.4 gives an offset G for which (0.1 + G) - G is not 0.1 in Long_Float.
      Start    : constant Position := [E_Axis => 0.0 * mm, others => 0.1 * mm];

      procedure Reset (G92 : Virtual_String := "G92 X0.4 Y0.4 Z0.4");
      --  Starts each check from Start, since a check that moves to (P + G) - G can leave the axis at a value that
      --  rounds back to itself.

      function Rejected (Line : Virtual_String) return Boolean;

      procedure Reset (G92 : Virtual_String := "G92 X0.4 Y0.4 Z0.4") is
      begin
         Data := (Pos => Start, others => <>);
         Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
         Dispatch_Command (Instance, Planner, G92);
      end Reset;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      Settings.Excessive_Extrusion_Prevention :=
        (Extrusion_Only        => (Kind => Enabled, Maximum_Length => 5.0 * mm),
         Extrusion_To_XY_Ratio => (Kind => Enabled, Maximum_Ratio => 0.25));
      Reset;
      T.Assert (not Rejected ("G1 E2"), "an E-only move is not checked against the XY ratio");
      T.Assert (Data.Pos = [Start with delta E_Axis => 2.0 * mm], "an E-only move does not move XYZ");

      Settings.Excessive_Extrusion_Prevention.Extrusion_To_XY_Ratio := (Kind => Disabled);
      Reset;
      T.Assert (Rejected ("G1 E6"), "a G92 XYZ offset cannot bypass the extrusion-only limit");

      Reset;
      T.Assert (not Rejected ("G1 F1000"));
      T.Assert (Data.Count = 0, "a feedrate-only move queues no corner");

      Reset;
      Data.Homed (Y_Axis) := False;
      Data.Homed (Z_Axis) := False;
      T.Assert (not Rejected ("G1 X1"), "omitted axes do not need homing");
      T.Assert (Data.Pos (Y_Axis) = Start (Y_Axis) and then Data.Pos (Z_Axis) = Start (Z_Axis));

      Reset;
      T.Assert (not Rejected ("G91"));
      T.Assert (not Rejected ("G1 X0 Y0 Z0"));
      T.Assert (Data.Count = 0, "zero relative moves queue no corner");
      T.Assert (not Rejected ("G1 Y1 Z2"));
      T.Assert
        (Data.Pos (Y_Axis) = Start (Y_Axis) + 1.0 * mm and then Data.Pos (Z_Axis) = Start (Z_Axis) + 2.0 * mm,
         "relative moves offset the physical position");

      --  Only an X offset, so that the arc's finish is exactly on the start's Y and a moved finish is a zero sweep.
      Reset ("G92 X0.4");
      T.Assert (not Rejected ("G2 I10 E5"));
      T.Assert (Data.Helices = 1, "an arc without X or Y is a full circle");
      T.Assert (Data.Pos = [Start with delta E_Axis => 5.0 * mm]);

      Reset;
      T.Assert (not Rejected ("G91"));
      T.Assert (not Rejected ("G2 X0 Y0 Z2 I10"));
      T.Assert (Data.Helices = 1, "a relative arc back to its start is a full circle");
      T.Assert
        (Data.Pos = [Start with delta Z_Axis => Start (Z_Axis) + 2.0 * mm],
         "relative arcs offset the physical position");

      for Arc in Boolean loop
         Reset;
         T.Assert (not Rejected ("M207 S1 F600 Z1"));
         T.Assert (not Rejected ("G10"));
         T.Assert (not Rejected (if Arc then Virtual_String'("G2 Z5 I10") else Virtual_String'("G1 Z5")));
         T.Assert (Data.Helices = (if Arc then 1 else 0));
         T.Assert
           (Data.Pos (X_Axis) = Start (X_Axis)
              and then Data.Pos (Y_Axis) = Start (Y_Axis)
              and then Data.Pos (Z_Axis) = (5.0 * mm - (0.4 * mm - Start (Z_Axis))) + 1.0 * mm,
            "an absolute Z during a hop goes through the G92 offset and keeps the hop");
      end loop;
   end Test_G92_Offset_Keeps_Omitted_Axes;

   procedure Test_Near_Tolerance_Arc_Bounds (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Missing  : constant Gcode_Optional_Float := (Present => False);
      Rejected : Boolean := False;
   begin
      T.Register;
      --  The start and finish radii about the origin differ by just under the helix radius tolerance, so the endpoint
      --  is not projected and the planner executes an arc reaching Y = 92.8 mm and X = -92.8 mm.
      Data.Pos := [X_Axis => 82.78537619843344 * mm, Y_Axis => 41.93548554555017 * mm, others => 0.0 * mm];
      Data.Bounds :=
        (Kind    => Motion_Planner.Rectangular_Workspace,
         Lower_X => -83.0 * mm,
         Upper_X => 83.0 * mm,
         Lower_Y => -43.0 * mm,
         Upper_Y => 43.0 * mm,
         Lower_Z => -100.0 * mm,
         Upper_Z => 100.0 * mm,
         Lower_E => -100.0 * mm,
         Upper_E => 100.0 * mm);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      begin
         Module_Instance (Instance.Get.Element.all).Execute_Arc_Move
           (Planner,
            (True, -82.28881189318571),
            (True, -42.90169091151138),
            Missing,
            Missing,
            (True, 600.0),
            Clockwise   => False,
            Offset_Form => True,
            I           => (True, -82.78537619843344),
            J           => (True, -41.93548554555017),
            R           => 0.0);
      exception
         when Error : Gcode_Bad_Inputs_Error =>
            Rejected := Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), "Helix is outside") /= 0;
      end;
      T.Assert (Rejected, "an arc executed beyond both in-bounds endpoints is rejected");
      T.Assert (Data.Count = 0 and then Data.Helices = 0, "the rejected arc queues no motion");

      --  The start is within the helix radius tolerance of the centre and the target is on it, so the radii agree
      --  but the target has no phase. The arc runs as the line to the target.
      Data.Pos := [others => 0.0 * mm];
      Module_Instance (Instance.Get.Element.all).Execute_Arc_Move
        (Planner,
         (True, 5.0E-7),
         (True, 0.0),
         Missing,
         Missing,
         (True, 600.0),
         Clockwise   => False,
         Offset_Form => True,
         I           => (True, 5.0E-7),
         J           => (True, 0.0),
         R           => 0.0);
      T.Assert
        (Data.Count = 1 and then Data.Helices = 0 and then abs (Data.Pos (X_Axis) - 5.0E-7 * mm) < 1.0E-15 * mm,
         "an arc ending on its centre queues the line to its target");
   end Test_Near_Tolerance_Arc_Bounds;
   procedure Test_Park_Position_Keeps_Unhomed_Axes (T : in out Trendy_Test.Operation'Class) is
      Rectangular : constant Motion_Planner.Kinematic_Parameters :=
        (Bounds =>
           (Kind                        => Motion_Planner.Rectangular_Workspace,
            Lower_X | Lower_Z           => 0.0 * mm,
            Lower_Y                     => 5.0 * mm,
            Upper_X | Upper_Y | Upper_Z => 300.0 * mm,
            Lower_E                     => -1.0E100 * mm,
            Upper_E                     => 1.0E100 * mm),
         others => <>);
      Circular    : constant Motion_Planner.Kinematic_Parameters :=
        (Bounds =>
           (Kind    => Motion_Planner.Circular_Workspace,
            Radius  => 100.0 * mm,
            Lower_Z => 0.0 * mm,
            Upper_Z => 300.0 * mm,
            Lower_E => -1.0E100 * mm,
            Upper_E => 1.0E100 * mm),
         others => <>);
      Relative    : constant User_Config_Pause_Park :=
        (Kind               => Relative_Park_Move,
         Relative_Park_Move =>
           (Out_Of_Bounds_Behavior => Error_If_Out_Of_Bounds,
            X_Offset               => 20.0 * mm,
            Z_Offset               => 1.0 * mm,
            E_Offset               => -0.5 * mm,
            others                 => <>));
      Absolute    : constant User_Config_Pause_Park :=
        (Kind               => Absolute_Park_Move,
         Absolute_Park_Move =>
           (Out_Of_Bounds_Behavior => Clip_To_Bounds,
            X_Position             => 0.0 * mm,
            Y_Position             => 150.0 * mm,
            Z_Target               => (Kind => Relative_Z_Offset, Z_Offset => 1.0 * mm),
            others                 => <>));
      Pause       : constant Position := [X_Axis => 5.0 * mm, others => 0.0 * mm];
      Rejected    : Boolean := False;
      Target      : Position;
   begin
      T.Register;

      Target := Park_Position (Relative, Pause, Rectangular, [X_Axis | E_Axis => True, others => False]);
      T.Assert
        (Target = [X_Axis => 25.0 * mm, Y_Axis => 0.0 * mm, Z_Axis => 0.0 * mm, E_Axis => -0.5 * mm],
         "unhomed Y and Z keep their pause coordinates, and Y = 0 below the workspace is not an error");

      begin
         Target := Park_Position (Relative, Pause, Rectangular, [others => True]);
      exception
         when Error : others =>
            Rejected := Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), "(Y_AXIS =") /= 0;
      end;
      T.Assert (Rejected, "a homed Y at the same coordinate is still rejected");

      Target :=
        Park_Position
          (Absolute, [X_Axis => 500.0 * mm, others => 0.0 * mm], Circular, [X_Axis => False, others => True]);
      T.Assert
        (Target (X_Axis) = 500.0 * mm
         and then Target (Y_Axis) <= 100.0 * mm
         and then Target (Y_Axis) > 99.999 * mm
         and then Target (Z_Axis) = 1.0 * mm,
         "a circular clip moves only the homed axes and treats unhomed X as inside the workspace");

      --  A pause E outside the E bounds only limits a park move away from them, so the E move is never longer than
      --  the offset.
      declare
         Bounded_E : constant Motion_Planner.Kinematic_Parameters :=
           (Bounds =>
              (Kind                        => Motion_Planner.Rectangular_Workspace,
               Lower_X | Lower_Y | Lower_Z => 0.0 * mm,
               Upper_X | Upper_Y | Upper_Z => 300.0 * mm,
               Lower_E                     => 10.0 * mm,
               Upper_E                     => 100.0 * mm),
            others => <>);

         function Park_E
           (Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior; Pause_E, Offset : Length) return Length
         is (Park_Position
               ((Kind               => Relative_Park_Move,
                 Relative_Park_Move => (Out_Of_Bounds_Behavior => Behavior, E_Offset => Offset, others => <>)),
                [X_Axis | Y_Axis | Z_Axis => 5.0 * mm, E_Axis => Pause_E],
                Bounded_E,
                [others => True])
               (E_Axis));
      begin
         T.Assert (Park_E (Clip_To_Bounds, 0.0 * mm, 0.0 * mm) = 0.0 * mm, "no E offset leaves E below the bounds");
         T.Assert (Park_E (Error_If_Out_Of_Bounds, 0.0 * mm, 0.0 * mm) = 0.0 * mm, "and is not an error");
         T.Assert (Park_E (Clip_To_Bounds, 0.0 * mm, 5.0 * mm) = 5.0 * mm, "a move towards the bounds is the offset");
         T.Assert (Park_E (Clip_To_Bounds, 0.0 * mm, -5.0 * mm) = 0.0 * mm, "a move away from them is clipped");
         T.Assert (Park_E (Clip_To_Bounds, 117.0 * mm, -5.0 * mm) = 112.0 * mm, "the same holds above the bounds");
         T.Assert (Park_E (Clip_To_Bounds, 117.0 * mm, 0.0 * mm) = 117.0 * mm);
      end;
   end Test_Park_Position_Keeps_Unhomed_Axes;

   procedure Test_Park_Return_Extrusion_Wait (T : in out Trendy_Test.Operation'Class) is
      Data    : aliased Mock_Block_End_Data;
      Context : constant Mock_Block_End_Context := (Data => Data'Unchecked_Access);
      Wait    : constant Park_Return_Extrusion_Wait_Event := (null record);
   begin
      T.Register;

      Wait.Process_After_Block (Context);
      T.Assert (Data.Checks = 1 and then Data.Logs = 0, "a hot extruder must not wait or log");

      Data := (Denied_Checks => 3, others => <>);
      Wait.Process_After_Block (Context);
      T.Assert (Data.Checks = 4, "a cold extruder must be waited for until extrusion is allowed");
      T.Assert (Data.Logs = 1, "the wait must say what it waits for");

      Data := (Denied_Checks => Natural'Last, Cancelling => True, others => <>);
      Wait.Process_After_Block (Context);
      T.Assert (Data.Checks = 1, "cancellation must end the wait");
      T.Assert (Data.Logs = 2, "and say so");
   end Test_Park_Return_Extrusion_Wait;

   procedure Test_Pause_Park_Moves_Ready_Groups (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Context  : Mock_Pause_Context;
      Parked   : constant Position :=
        [X_Axis => 10.0 * mm, Y_Axis => 0.0 * mm, Z_Axis => 2.0 * mm, E_Axis => -1.0 * mm];
      Retract  : constant Position := [E_Axis => -1.0 * mm, others => 0.0 * mm];

      procedure Check (Homed, Motors_On : Axis_Flags; Expected : Position; Message : String);
      --  Pause and resume with the given state, and check the park ends at Expected and the return at the pause
      --  position. The return must wait for extrusion to be allowed, before it moves anything, exactly if the park
      --  moved E.

      procedure Check (Homed, Motors_On : Axis_Flags; Expected : Position; Message : String) is
         Parked_Corners : Planner_Corner_ID;
      begin
         Data := (Homed => Homed, others => <>);
         Context.Motors_Enabled := Motors_On;
         Module_Instance (Instance.Get.Element.all).Handle_Pause (Planner, Context);
         T.Assert (Data.Pos = Expected, Message);
         Parked_Corners := Data.Count;
         Module_Instance (Instance.Get.Element.all).Handle_Resume (Planner, Context);
         T.Assert (Data.Pos = Context.Pos, Message & ", and the return must undo exactly that");
         if Expected (E_Axis) = Context.Pos (E_Axis) then
            T.Assert (Data.Extrusion_Waits = 0, Message & ", and a return that leaves E alone must not wait");
         else
            T.Assert
              (Data.Extrusion_Waits = 1 and then Data.Corners_At_Wait = Parked_Corners,
               Message & ", and the return must wait for extrusion before it moves");
         end if;
      end Check;
   begin
      T.Register;
      Settings.Pause_Park :=
        (Kind               => Relative_Park_Move,
         Relative_Park_Move => (X_Offset => 10.0 * mm, Z_Offset => 2.0 * mm, E_Offset => -1.0 * mm, others => <>));
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      Check ([others => True], [others => True], Parked, "with every axis homed and on, the park must move them all");
      Check
        ([others => True],
         [E_Axis => False, others => True],
         [Parked with delta E_Axis => 0.0 * mm],
         "with the E motor off, the park must still move X, Y and Z but not retract");
      Context.Extrusion_Allowed := False;
      Check
        ([others => True],
         [others => True],
         [Parked with delta E_Axis => 0.0 * mm],
         "with the extruder too cold, the park must still move X, Y and Z but not retract");
      Context.Extrusion_Allowed := True;
      Check
        ([Y_Axis => False, others => True],
         [others => True],
         Retract,
         "with Y unhomed, the park must not move X or Z either, but must still retract");
      Check
        ([others => True],
         [Z_Axis => False, others => True],
         Retract,
         "with a Z motor off, the park must not move X, Y or Z, but must still retract");
      Check
        ([E_Axis => True, others => False],
         [E_Axis => False, others => True],
         [others => 0.0 * mm],
         "with neither group ready, the park must not move");
      T.Assert (Data.Count = 0, "a park that moves nothing must queue no corners");

      --  A hot park retracts. The extruder may cool before the resume, but only the wait can tell whether it is hot
      --  again, so the return still undoes the retract after it.
      Data := (others => <>);
      Context.Motors_Enabled := [others => True];
      Module_Instance (Instance.Get.Element.all).Handle_Pause (Planner, Context);
      Context.Extrusion_Allowed := False;
      Module_Instance (Instance.Get.Element.all).Handle_Resume (Planner, Context);
      Context.Extrusion_Allowed := True;
      T.Assert
        (Data.Pos = Context.Pos and then Data.Extrusion_Waits = 1,
         "a return after the extruder cooled must wait and then undo the retract");
   end Test_Pause_Park_Moves_Ready_Groups;

   procedure Test_Rejected_Moves_Keep_E_Offset (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Queued   : Planner_Corner_ID;

      function Rejected (Line : Virtual_String) return Boolean;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      --  The flow scale makes a move's E offset differ from the one it started with.
      T.Assert (not Rejected ("M221 S200"));
      T.Assert (not Rejected ("G60 S0"));
      T.Assert (not Rejected ("G1 X10 F600"));
      Data.Homed (X_Axis) := False;
      Queued := Data.Count;

      --  Add_Corner rejects these, so an E offset set before it would make the next absolute E move extrude what the
      --  rejected move would have.
      T.Assert (Rejected ("G1 X20 E10"), "a line needs X homed");
      T.Assert (Rejected ("G2 X20 I5 E10"), "an arc needs X homed");
      T.Assert (Data.Count = Queued, "rejected moves queue no motion");
      T.Assert (not Rejected ("G1 E10"));
      T.Assert (Data.Pos (E_Axis) = 20.0 * mm, "rejected moves keep the E offset");

      --  G61 restores the saved logical E through the offset and X through a corner.
      Queued := Data.Count;
      T.Assert (Rejected ("G61 S0"), "a restore needs X homed");
      T.Assert (Data.Count = Queued, "a rejected restore queues no motion");
      T.Assert (not Rejected ("G1 E15"));
      T.Assert (Data.Pos (E_Axis) = 30.0 * mm, "a rejected restore keeps the E offset");
   end Test_Rejected_Moves_Keep_E_Offset;

   procedure Test_Rejected_Retraction_Settings (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      function Rejected (Line : Virtual_String) return Boolean;

      function Report (Line : Virtual_String) return String;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;

      function Report (Line : Virtual_String) return String is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return Conversions.To_UTF_8_String (Data.Report);
      end Report;
   begin
      T.Register;
      T.Assert (not Rejected ("M207 S1 F600 Z0"));
      T.Assert (not Rejected ("M208 S0.5 F300"));
      declare
         Retraction : constant String := Report ("M207");
         Recovery   : constant String := Report ("M208");
         Huge       : constant String := "1" & [1 .. 103 => '0'];
         --  1.0E103, above the configuration's limits for lengths and, in mm/min, for feedrates. M500 could not
         --  save it.
         Tiny       : constant String := "0." & [1 .. 200 => '0'] & "1";
         --  1.0E-201, a feedrate below the configuration's limit.
      begin
         --  Each line has a valid argument that is handled before its bad one.
         for Line of
           Command_Lines'
             ["M207 F1200 S-1",
              "M207 F1200 S2 Z-1",
              "M207 S2 Z-1",
              "M207 F0 S2 Z1",
              +("M207 F1200 S" & Huge),
              +("M207 S2 Z" & Huge),
              +("M207 S2 F" & Huge),
              +("M207 S2 F" & Tiny)]
         loop
            T.Assert (Rejected (Line), "invalid M207 arguments are rejected");
            T.Assert (Report ("M207") = Retraction, "a rejected M207 changes no retraction setting");
         end loop;
         for Line of
           Command_Lines'
             ["M208 S2 F0",
              "M208 F-1 S2",
              +("M208 F600 S" & Huge),
              +("M208 F600 S-" & Huge),
              +("M208 S2 F" & Huge),
              +("M208 S2 F" & Tiny)]
         loop
            T.Assert (Rejected (Line), "invalid M208 arguments are rejected");
            T.Assert (Report ("M208") = Recovery, "a rejected M208 changes no recover setting");
         end loop;
      end;

      T.Assert (not Rejected ("G10"));
      T.Assert
        (Data.Pos = Position'[E_Axis => -1.0 * mm, others => 0.0 * mm] and then Data.Feedrate = 600.0 * mm / min,
         "a retract after rejected M207 commands uses the accepted settings");
      T.Assert (not Rejected ("G11"));
      T.Assert
        (Data.Pos = Position'[E_Axis => 0.5 * mm, others => 0.0 * mm] and then Data.Feedrate = 300.0 * mm / min,
         "a recover after rejected M208 commands uses the accepted settings");
   end Test_Rejected_Retraction_Settings;

   procedure Test_Replace_G0_With_G1 (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;

      function Last_Feedrate_Is (Feedrate : Velocity) return Boolean;

      function Last_Feedrate_Is (Feedrate : Velocity) return Boolean
      is (abs (Data.Feedrate - Feedrate) < 1.0E-10 * mm / s);
   begin
      T.Register;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Dispatch_Command (Instance, Planner, "G1 X1 F600");
      Dispatch_Command (Instance, Planner, "G0 X2");
      T.Assert (Data.Feedrate = Velocity'Last, "by default, G0 without F moves at the maximum feedrate");
      Dispatch_Command (Instance, Planner, "G0 X3 F1200");
      T.Assert (Last_Feedrate_Is (20.0 * mm / s), "G0 with F moves at that feedrate");
      Dispatch_Command (Instance, Planner, "G1 X4");
      T.Assert (Last_Feedrate_Is (10.0 * mm / s), "by default, G0 does not store F");

      Settings.Motion_Gcode.Replace_G0_With_G1 := True;
      Data := (others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Dispatch_Command (Instance, Planner, "G1 X1 F600");
      Dispatch_Command (Instance, Planner, "G0 X2");
      T.Assert (Last_Feedrate_Is (10.0 * mm / s), "a replaced G0 without F moves at the stored feedrate");
      Dispatch_Command (Instance, Planner, "G0 X3 F1200");
      T.Assert (Last_Feedrate_Is (20.0 * mm / s));
      Dispatch_Command (Instance, Planner, "G1 X4");
      T.Assert (Last_Feedrate_Is (20.0 * mm / s), "a replaced G0 stores F");
      T.Assert (Data.Pos (X_Axis) = 4.0 * mm);
   end Test_Replace_G0_With_G1;

   procedure Test_Retract_Checks_Homing (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Origin   : constant Position := [others => 0.0 * mm];
      Lifted   : constant Position := [Z_Axis => 0.5 * mm, E_Axis => -1.0 * mm, others => 0.0 * mm];
      Queued   : Planner_Corner_ID;

      function Rejected (Line : Virtual_String) return Boolean;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      Settings.Motion_Gcode.Firmware_Retract_Length := 1.0 * mm;
      Settings.Motion_Gcode.Firmware_Retract_Z_Lift := 0.5 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      --  A retract queues its E corner before its Z lift, so both are checked before either is queued.
      Data.Homed (Z_Axis) := False;
      T.Assert (Rejected ("G10"), "the retract lift needs Z homed");
      T.Assert (not Rejected ("M209 S1"));
      T.Assert (Rejected ("G1 E-1"), "the automatic retract lift needs Z homed");
      T.Assert (Data.Count = 0, "rejected retracts queue none of their corners");
      T.Assert (not Rejected ("G11"));
      T.Assert (Data.Count = 0, "rejected retracts leave the state recovered");

      Data.Homed (Z_Axis) := True;
      T.Assert (not Rejected ("G10"));
      T.Assert (Data.Pos = Lifted, "a retract after rejected ones retracts once");

      --  A recover queues its Z drop before its E corner.
      Data.Homed (E_Axis) := False;
      Queued := Data.Count;
      T.Assert (Rejected ("G11"), "the recover needs E homed");
      T.Assert (Rejected ("G1 E1"), "the automatic recover needs E homed");
      T.Assert (Data.Count = Queued and then Data.Pos = Lifted, "rejected recovers queue none of their corners");

      Data.Homed (E_Axis) := True;
      T.Assert (not Rejected ("G11"));
      T.Assert (Data.Pos = Origin, "a recover after rejected ones drops Z once");
      T.Assert (not Rejected ("G1 E2"));
      T.Assert (Data.Pos = [Origin with delta E_Axis => 2.0 * mm], "rejected retracts and recovers keep logical E");

      --  A command resets a machine E far from zero at a stop only once it has been accepted.
      Data.Pos (E_Axis) := 1500.0 * mm;
      Data.Starts_From_Stop := True;
      Data.Homed (Z_Axis) := False;
      T.Assert (Rejected ("G10"));
      T.Assert (Rejected ("G1 X2000"));
      T.Assert (Data.Resets = 0, "rejected commands do not reset E");
      Data.Homed (Z_Axis) := True;
      T.Assert (not Rejected ("G10"));
      T.Assert
        (Data.Resets = 1 and then Data.Pos = [Lifted with delta E_Axis => -1.0 * mm],
         "an accepted retract resets E before it retracts");
   end Test_Retract_Checks_Homing;

   procedure Test_Saved_Position_Restores_Logical_E (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      function Report_Ends_With_E (Value : Dimensionless; Unit : String) return Boolean;

      function Report_Ends_With_E (Value : Dimensionless; Unit : String) return Boolean is
         Report   : constant String := Conversions.To_UTF_8_String (Data.Report);
         Expected : constant String :=
           ", E:" & Ada.Strings.Fixed.Trim (Dimensionless'Image (Value), Ada.Strings.Both) & " " & Unit;
      begin
         return Report'Length >= Expected'Length and then Ada.Strings.Fixed.Tail (Report, Expected'Length) = Expected;
      end Report_Ends_With_E;
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "G92 E100");
      Dispatch_Command (Instance, Planner, "G1 X10 E110 F600");
      Dispatch_Command (Instance, Planner, "G60 S1");
      Dispatch_Command (Instance, Planner, "G60");
      T.Assert (Report_Ends_With_E (110.0, "mm"), "saved positions report the logical E");
      Dispatch_Command (Instance, Planner, "G1 X20 E115");
      Dispatch_Command (Instance, Planner, "G61 S1");
      T.Assert
        (Data.Pos = [X_Axis => 10.0 * mm, Y_Axis | Z_Axis => 0.0 * mm, E_Axis => 15.0 * mm],
         "G61 moves XYZ back without moving E");
      Dispatch_Command (Instance, Planner, "G1 E110");
      T.Assert (Data.Pos (E_Axis) = 15.0 * mm, "G61 restores the logical E saved with a G92 E offset");

      Dispatch_Command (Instance, Planner, "G92 E0");
      Dispatch_Command (Instance, Planner, "G61 S1 E5");
      Dispatch_Command (Instance, Planner, "G1 E115");
      T.Assert (Data.Pos (E_Axis) = 15.0 * mm, "G61 E offsets the saved logical E, ignoring later G92 E changes");

      Dispatch_Command (Instance, Planner, "M200 D2");
      Dispatch_Command (Instance, Planner, "M221 S50");
      Dispatch_Command (Instance, Planner, "G1 E125");
      Dispatch_Command (Instance, Planner, "G60 S2");
      Dispatch_Command (Instance, Planner, "G60");
      T.Assert (Report_Ends_With_E (125.0, "mm^3"), "saved positions report volumetric E in cubic units");
      Dispatch_Command (Instance, Planner, "G1 E135");
      Dispatch_Command (Instance, Planner, "G61 S2 E");
      Dispatch_Command (Instance, Planner, "G1 E125");
      T.Assert
        (abs (Data.Pos (E_Axis) - 15.0 * mm - 10.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "G61 restores logical volumetric E saved under a flow scale");
   end Test_Saved_Position_Restores_Logical_E;

   procedure Test_Saved_Position_Z_Hop (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Lifted   : Length;
      --  Lower_Z with the hop added, as G10 rounds it.
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "G1 X10 Z5 F600");
      Dispatch_Command (Instance, Planner, "G60 S0");
      Dispatch_Command (Instance, Planner, "M207 S1 F600 Z1");
      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G1 X20 Y5");
      T.Assert (Data.Pos (Z_Axis) = 6.0 * mm);

      --  Z at the workspace limit catches a hop added to an axis that is not restored.
      Data.Bounds.Upper_Z := 6.0 * mm;
      Dispatch_Command (Instance, Planner, "G61 E");
      Dispatch_Command (Instance, Planner, "G61 X Y");
      Dispatch_Command (Instance, Planner, "G61 X Y");
      T.Assert
        (Data.Pos = [X_Axis => 10.0 * mm, Y_Axis => 0.0 * mm, Z_Axis => 6.0 * mm, E_Axis => -1.0 * mm],
         "G61 without Z does not move Z while hopped");
      Data.Bounds.Upper_Z := 1000.0 * mm;

      Dispatch_Command (Instance, Planner, "G1 Z9");
      Dispatch_Command (Instance, Planner, "G61 Z");
      T.Assert (Data.Pos (Z_Axis) = 6.0 * mm, "G61 Z keeps the current hop on top of the saved Z");
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 5.0 * mm, "G11 after G61 lowers Z to the saved height");

      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G60 S1");
      Dispatch_Command (Instance, Planner, "G1 Z10");
      Dispatch_Command (Instance, Planner, "G61 S1");
      T.Assert (Data.Pos (Z_Axis) = 6.0 * mm, "a position saved while hopped is restored with the hop applied once");
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 5.0 * mm);

      Dispatch_Command (Instance, Planner, "G1 Z8");
      Dispatch_Command (Instance, Planner, "G61 S1 Z");
      T.Assert (Data.Pos (Z_Axis) = 5.0 * mm, "a position saved while hopped is restored without the hop after G11");

      --  G11 lowers a restored Z by the hop, so a Z which only the hop keeps inside the workspace is rejected.
      Data.Bounds.Lower_Z := 0.0 * mm;
      Dispatch_Command (Instance, Planner, "G1 Z0");
      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G60 S2");
      declare
         Rejected : Boolean := False;
      begin
         begin
            Dispatch_Command (Instance, Planner, "G61 S2 Z-0.5");
         exception
            when Gcode_Bad_Inputs_Error =>
               Rejected := True;
         end;
         T.Assert (Rejected, "G61 checks a restored Z without the hop");
      end;
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.0 * mm, "G11 recovers after the rejected restore");

      --  A Z at Lower_Z with the hop added and taken off again can round below Lower_Z. Here 0.3 + 0.4 rounds to 0.7,
      --  and 0.7 - 0.4 is 0.29999999999999993. The sums are checked on the queued Z, since static expressions are
      --  evaluated exactly.
      Data.Bounds.Lower_Z := 0.3 * mm;
      Dispatch_Command (Instance, Planner, "M207 S1 F600 Z0.4");
      Dispatch_Command (Instance, Planner, "G1 Z0.3");
      Dispatch_Command (Instance, Planner, "G10");
      Lifted := Data.Pos (Z_Axis);
      T.Assert (Lifted - 0.4 * mm < 0.3 * mm, "the hop rounds below Lower_Z when taken off");
      T.Assert
        (Z_Without_Hop (Lifted, 0.4 * mm, Planner.Get_Last_Kinematic_Parameters) = 0.3 * mm,
         "taking the hop off a Z lifted from Lower_Z gives Lower_Z");
      T.Assert
        (Z_Without_Hop (0.6 * mm, 0.4 * mm, Planner.Get_Last_Kinematic_Parameters) < 0.3 * mm,
         "a Z which only the hop keeps inside the workspace still lowers below it");
      Dispatch_Command (Instance, Planner, "G60 S3");
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G11 lowers a Z lifted from Lower_Z to Lower_Z");
      Dispatch_Command (Instance, Planner, "G1 Z1");
      Dispatch_Command (Instance, Planner, "G61 S3 Z");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "a position saved while hopped at Lower_Z restores Lower_Z");

      Dispatch_Command (Instance, Planner, "G60 S4");
      Dispatch_Command (Instance, Planner, "G1 Z1");
      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G61 S4 Z");
      T.Assert (Data.Pos (Z_Axis) = Lifted);
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G11 lowers a Z restored at Lower_Z to Lower_Z");

      Dispatch_Command (Instance, Planner, "M209 S1");
      Dispatch_Command (Instance, Planner, "G92 E0");
      Dispatch_Command (Instance, Planner, "G1 E-1");
      T.Assert (Data.Pos (Z_Axis) = Lifted);
      Dispatch_Command (Instance, Planner, "G1 E0");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "the automatic recover lowers a Z lifted from Lower_Z to Lower_Z");

      --  While Z has not moved since the hop was added, G60, G11 and the automatic recover use the Z that it was added
      --  to.
      Dispatch_Command (Instance, Planner, "M209 S0");
      Dispatch_Command (Instance, Planner, "G10");
      T.Assert (Data.Pos (Z_Axis) = Lifted);
      Dispatch_Command (Instance, Planner, "G60 S3");
      Dispatch_Command (Instance, Planner, "G1 Z1");
      Dispatch_Command (Instance, Planner, "G11");
      Dispatch_Command (Instance, Planner, "G61 S3 Z");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G60 saves the Z that G10 lifted Z from");

      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G11 lowers Z to the Z that G10 lifted it from");

      Dispatch_Command (Instance, Planner, "G1 Z1");
      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G61 S3 Z");
      T.Assert (Data.Pos (Z_Axis) = 0.7 * mm);
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G11 lowers Z to the Z that G61 restored");

      Dispatch_Command (Instance, Planner, "M83");
      Dispatch_Command (Instance, Planner, "M209 S1");
      Dispatch_Command (Instance, Planner, "G1 E-1");
      T.Assert (Data.Pos (Z_Axis) = 0.7 * mm);
      Dispatch_Command (Instance, Planner, "G1 E1");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "an automatic recover lowers Z to the Z it was lifted from");

      --  Once Z moves while hopped, the hop is taken off the new Z, which still lowers to Lower_Z.
      Dispatch_Command (Instance, Planner, "M209 S0");
      Dispatch_Command (Instance, Planner, "G1 Z1");
      Dispatch_Command (Instance, Planner, "G10");
      Dispatch_Command (Instance, Planner, "G1 Z0.3");
      T.Assert (Data.Pos (Z_Axis) = Lifted);
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (Data.Pos (Z_Axis) = 0.3 * mm, "G11 lowers a Z moved to Lower_Z while hopped to Lower_Z");
   end Test_Saved_Position_Z_Hop;

   procedure Test_Scaled_Extrusion_Queues_No_State (T : in out Trendy_Test.Operation'Class) is
      Device     : constant Module := (My_Modules.Module with null record);
      Status     : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings   : User_Config;
      Data       : aliased Mock_Planner_Data;
      Planner    : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance   : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Multiplier : constant Dimensionless := 0.95 / (Ada.Numerics.Pi * 0.875**2);
      Moves      : constant Positive := 4 * Pending_State_Queue_Capacity;
      Stop_Move  : constant Positive := Moves / 2;
      Stop_Pos   : Position := [others => 0.0 * mm];

      function Image (Value : Integer) return String
      is (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both));
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "M221 S95");
      Dispatch_Command (Instance, Planner, "M200 D1.75");

      --  Nothing executes, so every queued state stays pending. A move scaled by the flow override and volumetric
      --  extrusion leaves the state unchanged, so far more of them than the pending state queue holds are accepted.
      Data.Executed := 0;
      for Move in 1 .. Moves loop
         Dispatch_Command (Instance, Planner, +("G1 X" & Image (Move) & " E" & Image (Move) & " F600"));
         if Move = Stop_Move then
            Stop_Pos := Data.Pos;
         end if;
      end loop;
      T.Assert (Data.Count = Planner_Corner_ID (Moves), "scaled moves never fill the pending state queue");
      T.Assert
        (abs (Data.Pos (E_Axis) - Dimensionless (Moves) * Multiplier * mm) < 1.0E-9 * mm,
         "each scaled move extrudes its logical E displacement times the multiplier");

      --  A cancellation keeps the state of the corner the machine stopped at, whose logical E follows from its
      --  physical E without a snapshot per move.
      Dispatch_Command (Instance, Planner, "M221 S90");
      Data.Pos := Stop_Pos;
      Module_Instance (Instance.Get.Element.all).Handle_Cancel
        (Planner_Corner_ID (Stop_Move), Planner_Corner_ID (Moves), Stop_Pos);
      Dispatch_Command (Instance, Planner, +("G1 E" & Image (Stop_Move + 1)));
      T.Assert
        (abs (Data.Pos (E_Axis) - Stop_Pos (E_Axis) - 1.0 * mm * Multiplier) < 1.0E-9 * mm,
         "a cancellation restores the logical E and flow of the corner the machine stopped at");
   end Test_Scaled_Extrusion_Queues_No_State;

   procedure Test_Stored_Position_Update_Reads_Executed_Once (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Restored : Boolean;
   begin
      T.Register;
      Data.Executed := 0;
      Dispatch_Command (Instance, Planner, "G1 X10 F600");
      Dispatch_Command (Instance, Planner, "G60 S1");
      --  The corner that the save is anchored to executes just after the deletion first reads the executed corner, so
      --  a second read would find the deletion's anchor executed while the save is still queued.
      Data.Execute_After := 1;
      Dispatch_Command (Instance, Planner, "G60 D1");
      T.Assert (Data.Execute_After = 0 and then Data.Executed = Data.Count, "the corner executes during the deletion");

      Module_Instance (Instance.Get.Element.all).Handle_Cancel (Data.Count, Data.Count, Data.Pos);
      begin
         Dispatch_Command (Instance, Planner, "G61 S1");
         Restored := True;
      exception
         when Gcode_Bad_Inputs_Error =>
            Restored := False;
      end;
      T.Assert (not Restored, "the save is not applied again after the deletion that followed it");
   end Test_Stored_Position_Update_Reads_Executed_Once;

   procedure Test_Unhomed_Moves_Keep_State (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Queued   : Planner_Corner_ID;

      function Rejected (Line : Virtual_String) return Boolean;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      --  Add_Corner and Add_Helix reject these too, but a move changes its feedrate before queuing anything.
      Data.Homed (X_Axis) := False;
      T.Assert (Rejected ("G1 X10 F1200"), "a line needs X homed");
      T.Assert (Rejected ("G2 X10 I5 F1200"), "an arc needs X homed");
      Data.Homed (X_Axis) := True;
      Data.Homed (Y_Axis) := False;
      T.Assert (Rejected ("G2 I5 F1200"), "a full circle needs Y homed");
      T.Assert (Data.Count = 0 and then Data.Helices = 0, "rejected moves queue no motion");
      T.Assert (not Rejected ("G1 E1"));
      T.Assert (Data.Feedrate = Settings.Motion_Gcode.Default_G1_Feedrate, "rejected moves keep the old feedrate");

      --  From E1, a move to beyond E_Rebase_Limit stops the machine to reset E before its corner.
      T.Assert (Rejected ("G1 Y10 E500001"), "a move with an E reset needs Y homed");
      T.Assert (Data.Resets = 0, "a rejected move does not stop the machine to reset E");

      T.Assert (not Rejected ("G2 X10 I20"), "an arc queued as a line needs only the axes it moves");
      T.Assert (Data.Helices = 0 and then Data.Pos (X_Axis) = 10.0 * mm);

      --  These X offsets from the centre differ, but not once divided by the larger Y offset, so the planner executes
      --  the arc as a line that does not move Y.
      T.Assert (not Rejected ("G1 X5.1"));
      T.Assert
        (not Rejected ("G2 X5.1000000000000005 I-5.1 J-10 E500001"),
         "an arc split for an E reset needs only the axes that the line the planner executes moves");
      T.Assert (Data.Resets = 1 and then Data.Helices = 0 and then Data.Pos (X_Axis) > 5.1 * mm);
      T.Assert (not Rejected ("G1 X5.1"));
      T.Assert (not Rejected ("G2 X5.1000000000000005 I-5.1 J-10"), "so does one that is not split");
      T.Assert (Data.Helices = 0 and then Data.Pos (X_Axis) > 5.1 * mm);

      --  This endpoint is twice as far from the centre, so the same line is followed by a radial correction to it.
      T.Assert (not Rejected ("G1 X5.1"));
      Queued := Data.Count;
      T.Assert
        (Rejected ("G2 X10.200000000000001 Y10 I-5.1 J-10"), "an endpoint correction that moves Y needs Y homed");
      T.Assert (Data.Count = Queued, "a rejected endpoint correction does not queue the line before it");

      --  G61 also stops the machine to reset a machine E far from zero before its corner.
      T.Assert (not Rejected ("G60 S1"));
      T.Assert (not Rejected ("G1 X20"));
      Data.Homed (X_Axis) := False;
      Data.Pos (E_Axis) := 1500.0 * mm;
      Data.Starts_From_Stop := True;
      Data.Resets := 0;
      T.Assert (Rejected ("G61 S1 X"), "a restore with an E reset needs X homed");
      T.Assert (Data.Resets = 0, "a rejected restore does not stop the machine to reset E");
   end Test_Unhomed_Moves_Keep_State;

   procedure Test_Volumetric_Arcs_And_Guards (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Rejected : Boolean := False;
   begin
      T.Register;
      Settings.Motion_Gcode.Default_Volumetric_Enabled := True;
      Settings.Motion_Gcode.Default_Filament_Diameter := 2.0 * mm;
      Settings.Motion_Gcode.Default_E_Positioning := Relative_E_Positioning_Mode;
      Settings.Excessive_Extrusion_Prevention :=
        (Extrusion_Only        => (Kind => Enabled, Maximum_Length => 5.0 * mm),
         Extrusion_To_XY_Ratio => (Kind => Enabled, Maximum_Ratio => 0.25));
      Data.Pos (X_Axis) := 10.0 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Dispatch_Command (Instance, Planner, "G3 X0 Y10 I-10 E10 F600");
      T.Assert
        (Data.Helices = 1 and then abs (Data.Pos (E_Axis) - 10.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "arc extrusion is converted to filament length before checking the XY ratio");
      Dispatch_Command (Instance, Planner, "M221 S200");
      begin
         Dispatch_Command (Instance, Planner, "G2 X10 Y0 J-10 E10");
      exception
         when Gcode_Bad_Inputs_Error =>
            Rejected := True;
      end;
      T.Assert (Rejected and then Data.Count = 1, "flow-scaled volumetric arcs reject before queuing");
      Dispatch_Command (Instance, Planner, "G2 J-10 E2");
      Dispatch_Command (Instance, Planner, "G3 X10 Y0 R10 E4");
      T.Assert
        (Data.Helices = 3 and then abs (Data.Pos (E_Axis) - 22.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "full-circle and radius-form arcs use the same volumetric conversion");

      Data := (others => <>);
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Linear_Rejected (Instance, Planner, 16.0), "extrusion-only limits use physical filament length");
      T.Assert (not Linear_Rejected (Instance, Planner, 15.0));
      T.Assert (not Linear_Rejected (Instance, Planner, -100.0), "volumetric retractions remain unrestricted");
      T.Assert (Linear_Rejected (Instance, Planner, 8.0, X => (True, 10.0)), "XY limits use converted E deltas");
   end Test_Volumetric_Arcs_And_Guards;

   procedure Test_Volumetric_Inch_Units_And_Retract (T : in out Trendy_Test.Operation'Class) is
      Device         : constant Module := (My_Modules.Module with null record);
      Status         : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings       : User_Config;
      Data           : aliased Mock_Planner_Data;
      Planner        : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance       : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Before_Retract : Length;
   begin
      T.Register;
      Settings.Motion_Gcode.Default_Volumetric_Enabled := True;
      Settings.Motion_Gcode.Default_Filament_Diameter := 2.0 * mm;
      Settings.Motion_Gcode.Firmware_Retract_Length := 3.0 * mm;
      Settings.Motion_Gcode.Firmware_Recover_Extra_Length := 1.0 * mm;
      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      Dispatch_Command (Instance, Planner, "G20");
      Dispatch_Command (Instance, Planner, "M200 D0.1");
      Dispatch_Command (Instance, Planner, "G92 E0.01");
      Dispatch_Command (Instance, Planner, "G1 X1 E0.02 F60");
      T.Assert
        (abs (Data.Pos (E_Axis) - 0.01 * 25.4**3 / (Ada.Numerics.Pi * 1.27**2) * mm) < 1.0E-10 * mm,
         "G20 uses cubic inches for E and linear inches for filament diameter");
      T.Assert
        (Data.Pos (X_Axis) = 25.4 * mm and then Data.Feedrate = 25.4 * mm / s,
         "XYZ and F retain their linear unit conversion");
      Before_Retract := Data.Pos (E_Axis);
      Dispatch_Command (Instance, Planner, "G10");
      T.Assert
        (abs (Data.Pos (E_Axis) - Before_Retract + 3.0 * mm) < 1.0E-10 * mm,
         "firmware retract length remains a filament length");
      Dispatch_Command (Instance, Planner, "G11");
      T.Assert (abs (Data.Pos (E_Axis) - Before_Retract - 1.0 * mm) < 1.0E-10 * mm);
      Dispatch_Command (Instance, Planner, "G1 E0.02");
      T.Assert
        (abs (Data.Pos (E_Axis) - Before_Retract - 1.0 * mm) < 1.0E-10 * mm,
         "firmware retraction and recovery preserve logical volumetric E");
      Dispatch_Command (Instance, Planner, "G21");
      Dispatch_Command (Instance, Planner, "G92 E0");
      Dispatch_Command (Instance, Planner, "M83");
      Dispatch_Command (Instance, Planner, "M200 D2");
      Dispatch_Command (Instance, Planner, "M209 S1");
      Before_Retract := Data.Pos (E_Axis);
      Dispatch_Command (Instance, Planner, "G1 E-20");
      T.Assert
        (abs (Data.Pos (E_Axis) - Before_Retract + 3.0 * mm) < 1.0E-10 * mm,
         "auto-retract thresholds compare the equivalent filament length");
      Dispatch_Command (Instance, Planner, "G1 E20");
      T.Assert (abs (Data.Pos (E_Axis) - Before_Retract - 1.0 * mm) < 1.0E-10 * mm);
      Dispatch_Command (Instance, Planner, "G60 S0");
      Dispatch_Command (Instance, Planner, "G61 E10");
      Before_Retract := Data.Pos (E_Axis);
      Dispatch_Command (Instance, Planner, "M82");
      --  The automatic retract and recover leave logical E at 0, so G61 E10 sets it to 10 cubic mm.
      T.Assert
        (not Linear_Rejected (Instance, Planner, 10.0),
         "saved-position E offsets use volumetric coordinates without moving E");
      T.Assert (abs (Data.Pos (E_Axis) - Before_Retract) < 1.0E-10 * mm);
   end Test_Volumetric_Inch_Units_And_Retract;

   procedure Test_Volumetric_Linear_Moves (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "M200 D2");
      Dispatch_Command (Instance, Planner, "G92 E100");
      Dispatch_Command (Instance, Planner, "G1 X10 E110");
      T.Assert
        (abs (Data.Pos (E_Axis) - 10.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "absolute volumetric E is measured from G92");
      Dispatch_Command (Instance, Planner, "M221 S200");
      Dispatch_Command (Instance, Planner, "G1 E120");
      T.Assert
        (abs (Data.Pos (E_Axis) - 30.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "M221 scales filament movement without changing logical E");
      Dispatch_Command (Instance, Planner, "M200 D4");
      Dispatch_Command (Instance, Planner, "G1 E130");
      T.Assert
        (abs (Data.Pos (E_Axis) - 35.0 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "a diameter change affects only the next E displacement");
      Dispatch_Command (Instance, Planner, "M200 S0");
      Dispatch_Command (Instance, Planner, "G1 E131");
      T.Assert
        (abs (Data.Pos (E_Axis) - 35.0 / Ada.Numerics.Pi * mm - 2.0 * mm) < 1.0E-10 * mm,
         "disabling volumetric mode preserves the logical E coordinate");
      Dispatch_Command (Instance, Planner, "M200 D2");
      Dispatch_Command (Instance, Planner, "M83");
      Dispatch_Command (Instance, Planner, "G1 E-2");
      Dispatch_Command (Instance, Planner, "G0 E4");
      T.Assert
        (abs (Data.Pos (E_Axis) - 39.0 / Ada.Numerics.Pi * mm - 2.0 * mm) < 1.0E-10 * mm,
         "relative retractions and rapid extrusion use the same volume and flow scaling");
   end Test_Volumetric_Linear_Moves;

   procedure Test_Volumetric_Settings (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"));

      procedure Assert_Settings (Enabled : Boolean; Diameter : Length);

      procedure Assert_Settings (Enabled : Boolean; Diameter : Length) is
      begin
         Dispatch_Command (Instance, Planner, "M200 T0");
         T.Assert
           (Ada.Strings.Fixed.Index
              (Conversions.To_UTF_8_String (Data.Report), "M200: S = " & (if Enabled then "1" else "0"))
            = 1);
         declare
            Flow : constant Prunt.JSON.JSON_Value := Prunt.JSON.Read (Status.JSON_Data).Get ("Motion").Get ("Flow");
         begin
            T.Assert (Boolean'(Flow.Get ("Volumetric enabled").Get) = Enabled);
            T.Assert (Dimensionless'(Flow.Get ("Filament diameter").Get) * mm = Diameter);
         end;
         T.Assert (Data.Count = 0, "setting or reporting M200 never moves the extruder");
      end Assert_Settings;
   begin
      T.Register;
      Dispatch_Command (Instance, Planner, "M200");
      Assert_Settings (False, 1.75 * mm);
      Dispatch_Command (Instance, Planner, "M200 D2 T0");
      Assert_Settings (True, 2.0 * mm);
      Dispatch_Command (Instance, Planner, "M200 S0 D3");
      Assert_Settings (False, 3.0 * mm);
      Dispatch_Command (Instance, Planner, "M200 S1");
      Assert_Settings (True, 3.0 * mm);
      Dispatch_Command (Instance, Planner, "M200 D0 S1");
      Assert_Settings (False, 3.0 * mm);
      Dispatch_Command (Instance, Planner, "M200 S");
      Assert_Settings (True, 3.0 * mm);
      Dispatch_Command (Instance, Planner, "M200 D");
      Assert_Settings (False, 3.0 * mm);
      for Line of Command_Lines'["M200 D-2 S1", "M200 D2 T1", "M200 S-1", "M200 X1"] loop
         declare
            Rejected : Boolean := False;
         begin
            begin
               Dispatch_Command (Instance, Planner, Line);
            exception
               when Gcode_Bad_Inputs_Error =>
                  Rejected := True;
            end;
            T.Assert (Rejected, "invalid M200 arguments are rejected");
            Assert_Settings (False, 3.0 * mm);
         end;
      end loop;
   end Test_Volumetric_Settings;

   procedure Test_Volumetric_State_And_Config (T : in out Trendy_Test.Operation'Class) is
      Device        : constant Module := (My_Modules.Module with null record);
      Status        : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      File          : constant Config.Config_File :=
        Config.Create (Conversions.To_UTF_8_String (Next_Test_Filename), ["Motion" => Device.Config_Schema]);
      Config_Data   : aliased Config.Config_Data := File.Get_Data ("Motion");
      Settings      : User_Config := My_Config_Conversions.Config_Data_To_User_Config (Config_Data);
      Data          : aliased Mock_Planner_Data;
      Planner       : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance      : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Create_Instance (Settings, Status.Get_Emitter ("Motion"), Config_Data'Access);
      Before_Cancel : Position;
   begin
      T.Register;
      T.Assert (not Settings.Motion_Gcode.Default_Volumetric_Enabled);
      T.Assert (Settings.Motion_Gcode.Default_Filament_Diameter = 1.75 * mm);
      Dispatch_Command (Instance, Planner, "M200 D2");
      Data.Executed := 0;
      Dispatch_Command (Instance, Planner, "G1 E10");
      Before_Cancel := Data.Pos;
      Dispatch_Command (Instance, Planner, "M200 D4");
      Module_Instance (Instance.Get.Element.all).Prepare_Config_For_Save;
      Settings := My_Config_Conversions.Config_Data_To_User_Config (Config_Data);
      T.Assert
        (Settings.Motion_Gcode.Default_Volumetric_Enabled
         and then Settings.Motion_Gcode.Default_Filament_Diameter = 2.0 * mm,
         "M500 saves the committed volumetric settings");
      Module_Instance (Instance.Get.Element.all).Catch_Up_Planner_State (1);
      declare
         Flow : constant Prunt.JSON.JSON_Value := Prunt.JSON.Read (Status.JSON_Data).Get ("Motion").Get ("Flow");
      begin
         T.Assert (Flow.Get ("Volumetric enabled").Get);
         T.Assert
           (Dimensionless'(Flow.Get ("Filament diameter").Get) * mm = 4.0 * mm,
            "status catches up to the executed settings");
      end;
      Dispatch_Command (Instance, Planner, "G1 E20");
      Dispatch_Command (Instance, Planner, "M200 S0 D3");
      Data.Executed := 1;
      Data.Pos := Before_Cancel;
      Module_Instance (Instance.Get.Element.all).Handle_Cancel (1, 2, Data.Pos);
      Dispatch_Command (Instance, Planner, "M200");
      T.Assert
        (Ada.Strings.Fixed.Index (Conversions.To_UTF_8_String (Data.Report), "M200: S = 1") = 1,
         "cancellation discards unexecuted volumetric changes");
      Dispatch_Command (Instance, Planner, "G1 E20");
      T.Assert
        (abs (Data.Pos (E_Axis) - 12.5 / Ada.Numerics.Pi * mm) < 1.0E-10 * mm,
         "subsequent moves use the restored diameter and logical E");
      Module_Instance (Instance.Get.Element.all).Prepare_Config_For_Save;
      Settings := My_Config_Conversions.Config_Data_To_User_Config (Config_Data);
      T.Assert
        (Settings.Motion_Gcode.Default_Volumetric_Enabled
         and then Settings.Motion_Gcode.Default_Filament_Diameter = 4.0 * mm);

      --  M500 records only the settings that G-code has set since it last saved: a setting saved from the web
      --  interface without a reload keeps its stored value, and an override elsewhere in the module does not stop the
      --  save.
      declare
         File_Name : constant String := Next_Test_Filename;
         Overrides : constant Config.Config_Override_Vectors.Vector :=
           [(Owner => "Motion",
             Path  => ["Pause_Park", "Kind", "Selected"],
             Value => JSON.Create (Virtual_String'("No_Park_Move")))];
      begin
         declare
            File      : constant Config.Config_File :=
              Config.Create (File_Name, ["Motion" => Device.Config_Schema], Overrides);
            Live_Data : aliased Config.Config_Data := File.Get_Data ("Motion");
            Live      : constant User_Config := My_Config_Conversions.Config_Data_To_User_Config (Live_Data);
            Saving    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
              Create_Instance (Live, Status.Get_Emitter ("Motion"), Live_Data'Access);
            Output    : Virtual_String;
            Errors    : Config.Config_Error_Vectors.Vector;
         begin
            File.Apply_Untrusted_Patch
              ("{""Prunt config version"": 1, ""Config"": {""Motion"": {""Version"": 1, ""Config"":"
               & " {""Excessive_Extrusion_Prevention"": {""Extrusion_Only"":"
               & " {""Kind"": {""Selected"": ""Enabled""}}},"
               & " ""Motion_Gcode"": {""Default_Filament_Diameter"": 2.85, ""Firmware_Retract_Z_Lift"": 2.0}}}}}",
               Output,
               Errors);
            T.Assert (Errors.Is_Empty, "the first web patch is accepted");
            Data.Executed := Planner_Corner_ID'Last;
            Dispatch_Command (Saving, Planner, "M207 S3 Z0");
            Module_Instance (Saving.Get.Element.all).Prepare_Config_For_Save;
            Config.Save (Live_Data);
            Settings := My_Config_Conversions.Config_Data_To_User_Config (Live_Data);
            T.Assert (Settings.Motion_Gcode.Firmware_Retract_Length = 3.0 * mm, "M500 saves the retract length");
            T.Assert
              (Settings.Motion_Gcode.Firmware_Retract_Z_Lift = 0.0 * mm,
               "M500 saves a setting which G-code sets to the value it had before the web change");

            File.Apply_Untrusted_Patch
              ("{""Prunt config version"": 1, ""Config"": {""Motion"": {""Version"": 1, ""Config"":"
               & " {""Motion_Gcode"": {""Firmware_Retract_Length"": 5.0}}}}}",
               Output,
               Errors);
            T.Assert (Errors.Is_Empty, "the second web patch is accepted");
            Dispatch_Command (Saving, Planner, "M208 S1");
            Module_Instance (Saving.Get.Element.all).Prepare_Config_For_Save;
            Config.Save (Live_Data);
         end;

         declare
            File : constant Config.Config_File :=
              Config.Create (File_Name, ["Motion" => Device.Config_Schema], Overrides);
         begin
            Settings := My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Motion"));
         end;
         T.Assert
           (Settings.Motion_Gcode.Default_Filament_Diameter = 2.85 * mm,
            "M500 keeps a motion setting which the web interface changed and G-code did not");
         T.Assert
           (Settings.Motion_Gcode.Firmware_Retract_Length = 5.0 * mm,
            "M500 does not save a setting again until G-code sets it again");
         T.Assert (Settings.Motion_Gcode.Firmware_Recover_Extra_Length = 1.0 * mm, "M500 saves the recover length");
         T.Assert (Settings.Motion_Gcode.Firmware_Retract_Z_Lift = 0.0 * mm, "the saved Z lift stays saved");
         T.Assert
           (Settings.Excessive_Extrusion_Prevention.Extrusion_Only.Kind = Enabled,
            "M500 keeps a stored setting which it does not save");
      end;
   end Test_Volumetric_State_And_Config;

   procedure Test_Workspace_Bounds (T : in out Trendy_Test.Operation'Class) is
      Device   : constant Module := (My_Modules.Module with null record);
      Status   : constant Status_Manager.Status_Data_Collection :=
        Status_Manager.Build_Collection (["Motion" => Device.Status_Schema]);
      Settings : User_Config;
      Data     : aliased Mock_Planner_Data;
      Planner  : constant Mock_Planner := (Data => Data'Unchecked_Access);
      Instance : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Params   : Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
      Queued   : Planner_Corner_ID;
      Origin   : constant Position := [others => 0.0 * mm];

      function Position_Rejected (Pos : Position) return Boolean;

      function Rejected (Line : Virtual_String) return Boolean;

      function Position_Rejected (Pos : Position) return Boolean is
      begin
         Validate_Position (Pos, Params);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Position_Rejected;

      function Rejected (Line : Virtual_String) return Boolean is
      begin
         Dispatch_Command (Instance, Planner, Line);
         return False;
      exception
         when Gcode_Bad_Inputs_Error =>
            return True;
      end Rejected;
   begin
      T.Register;
      --  The mock workspace is -1000 .. 1000 mm on X, Y and Z.
      T.Assert (not Position_Rejected ([X_Axis | Y_Axis | Z_Axis => 1000.0 * mm, E_Axis => 0.0 * mm]));
      T.Assert (not Position_Rejected ([X_Axis | Y_Axis | Z_Axis => -1000.0 * mm, E_Axis => 0.0 * mm]));
      for Axis in X_Axis .. Z_Axis loop
         T.Assert (Position_Rejected ([Origin with delta Axis => 1000.1 * mm]), Axis'Image & " above");
         T.Assert (Position_Rejected ([Origin with delta Axis => -1000.1 * mm]), Axis'Image & " below");
      end loop;
      Params.Bounds :=
        (Kind    => Motion_Planner.Circular_Workspace,
         Radius  => 10.0 * mm,
         Lower_Z => 0.0 * mm,
         Upper_Z => 10.0 * mm,
         Lower_E => -1.0 * mm,
         Upper_E => 1.0 * mm);
      T.Assert (not Position_Rejected ([X_Axis | Y_Axis => 7.0 * mm, others => 0.0 * mm]));
      T.Assert (Position_Rejected ([X_Axis | Y_Axis => 7.1 * mm, others => 0.0 * mm]), "circular XY");
      T.Assert (Position_Rejected ([E_Axis => -1.1 * mm, others => 0.0 * mm]), "E bounds");

      Instance := Create_Instance (Settings, Status.Get_Emitter ("Motion"));
      T.Assert (Rejected ("G1 X1001 F123"));
      T.Assert (Rejected ("G0 Y-1001"));
      T.Assert (Data.Count = 0, "rejected moves queue no motion");
      T.Assert (not Rejected ("G1 X1"));
      T.Assert (Data.Feedrate = Settings.Motion_Gcode.Default_G1_Feedrate, "a rejected move keeps the old feedrate");

      --  As for an unhomed axis left outside the workspace.
      Data.Pos (Y_Axis) := -2000.0 * mm;
      T.Assert (not Rejected ("G1 F1200"), "a line that does not move is not checked");
      T.Assert (Rejected ("G1 X2"), "every axis of the target is checked");
      Data.Pos (Y_Axis) := 0.0 * mm;

      T.Assert (not Rejected ("M207 S1 F600 Z0.5"));
      T.Assert (not Rejected ("M208 S0 F300"));
      T.Assert (not Rejected ("G1 Z999.8"));
      Queued := Data.Count;
      T.Assert (Rejected ("G10"), "the retract lift is checked");
      T.Assert (not Rejected ("M209 S1"));
      T.Assert (Rejected ("G1 E-1"), "the automatic retract lift is checked");
      T.Assert (Data.Count = Queued, "rejected retracts queue none of their corners");

      T.Assert (not Rejected ("G1 Z0"));
      T.Assert (not Rejected ("G10"));
      T.Assert (Data.Pos (Z_Axis) = 0.5 * mm and then Data.Pos (E_Axis) = -1.0 * mm);
      T.Assert (Rejected ("G1 Z999.8"), "moves include the retract lift");
      T.Assert (not Rejected ("G1 Z-1000.2"));
      Queued := Data.Count;
      T.Assert (Rejected ("G11"), "the recover drop is checked");
      T.Assert (Rejected ("G1 E1"), "the automatic recover drop is checked");
      T.Assert (Data.Count = Queued, "rejected recovers queue none of their corners");
      T.Assert (not Rejected ("G1 Z0"));
      T.Assert (not Rejected ("G11"));
      T.Assert (Data.Pos = [X_Axis => 1.0 * mm, Y_Axis | Z_Axis | E_Axis => 0.0 * mm]);

      T.Assert (not Rejected ("G60 S0"));
      Queued := Data.Count;
      T.Assert (Rejected ("G61 S0 X1000 F600"), "restore offsets are checked");
      T.Assert (Data.Count = Queued);
      T.Assert (not Rejected ("G92 E2"));
      T.Assert (Rejected ("G61 S0 X1000 E"));
      T.Assert (not Rejected ("G1 E3"));
      T.Assert (Data.Pos (E_Axis) = 1.0 * mm, "a rejected restore of E leaves the E offset alone");
   end Test_Workspace_Bounds;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_E_Multiplier_Changes_Keep_Logical_E'Unrestricted_Access,
          Test_E_Rebasing'Unrestricted_Access,
          Test_Estimation_State_Round_Trip'Unrestricted_Access,
          Test_Excessive_Extrusion_Defaults_And_Limits'Unrestricted_Access,
          Test_Excessive_Extrusion_Linear_Moves'Unrestricted_Access,
          Test_Excessive_Extrusion_Arcs'Unrestricted_Access,
          Test_Excessive_Extrusion_Recovery_And_Pause'Unrestricted_Access,
          Test_Failed_Save_Preparation_Keeps_Changes'Unrestricted_Access,
          Test_Feedrate_Changes_Queue_Apart'Unrestricted_Access,
          Test_G92_Offset_Keeps_Omitted_Axes'Unrestricted_Access,
          Test_Near_Tolerance_Arc_Bounds'Unrestricted_Access,
          Test_Park_Position_Keeps_Unhomed_Axes'Unrestricted_Access,
          Test_Park_Return_Extrusion_Wait'Unrestricted_Access,
          Test_Pause_Park_Moves_Ready_Groups'Unrestricted_Access,
          Test_Rejected_Moves_Keep_E_Offset'Unrestricted_Access,
          Test_Rejected_Retraction_Settings'Unrestricted_Access,
          Test_Replace_G0_With_G1'Unrestricted_Access,
          Test_Retract_Checks_Homing'Unrestricted_Access,
          Test_Saved_Position_Restores_Logical_E'Unrestricted_Access,
          Test_Saved_Position_Z_Hop'Unrestricted_Access,
          Test_Scaled_Extrusion_Queues_No_State'Unrestricted_Access,
          Test_Stored_Position_Update_Reads_Executed_Once'Unrestricted_Access,
          Test_Unhomed_Moves_Keep_State'Unrestricted_Access,
          Test_Volumetric_Arcs_And_Guards'Unrestricted_Access,
          Test_Volumetric_Inch_Units_And_Retract'Unrestricted_Access,
          Test_Volumetric_Linear_Moves'Unrestricted_Access,
          Test_Volumetric_Settings'Unrestricted_Access,
          Test_Volumetric_State_And_Config'Unrestricted_Access,
          Test_Workspace_Bounds'Unrestricted_Access]);

end Prunt.Default_Modules.Motion.Registration.Test;
