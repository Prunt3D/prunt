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

with Ada.Tags;
with Prunt.Config;
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Kinematics;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;
with Prunt.Motion_Planner;
with Prunt.Status_Manager;
private with Prunt.Bounded_Indefinite_Queues;

generic
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   with package Kinematics_Module is new Default_Modules.Kinematics (<>);
   Pending_State_Queue_Length : Motion_Planner.Max_Corners_Type;
   --  The number of pending state snapshots held while their corners have not executed.
   Pending_Feedrate_Queue_Length : Motion_Planner.Max_Corners_Type;
   --  The number of pending feedrate changes held while their corners have not executed. Changes at the same corner
   --  share an entry, so a length of at least the planner's Max_Unexecuted_Corners means a feedrate change never waits
   --  for one.
package Prunt.Default_Modules.Motion is

   type Module_Instance (<>) is synchronized
     new My_Modules.Module_Instance
     and Pause_Handler
     and Planner_State_Handler
     and Config_Save_Preparer
     and Cancellation_Handler
     and Estimation_State_Handler with private
   with Annotate => (Prunt_Config, Module_Instance);

   procedure Jog
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Axis     : Axis_Name;
      Distance : Length;
      Feedrate : Velocity);
   --  Move Axis by Distance from where the last queued move ends, at Feedrate, as a relative G0 of that axis with an F
   --  parameter would, but without changing the modal state, such as the positioning modes, the units and the stored
   --  feedrate. The feedrate override, volumetric extrusion, the flow override and automatic retract detection do not
   --  apply, nor, as the controller runs a jog, do the live feedrate and flow scales, so an E move moves the filament
   --  by Distance. The logical position moves by Distance too: the G92 offsets do not change, except that the E offset
   --  takes up the difference when volumetric extrusion or the flow override is active. The checks that G0 makes still
   --  apply: homing, workspace bounds, cold extrusion and excessive extrusion. Self_Ref must designate a
   --  Module_Instance of this package.

private

   use type Motion_Planner.Max_Corners_Type;

   type User_Config_Pause_Park_Kind is (No_Park_Move, Relative_Park_Move, Absolute_Park_Move)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Out_Of_Bounds_Behavior is (Error_If_Out_Of_Bounds, Clip_To_Bounds)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Z_Kind is (Absolute_Z_Position, Relative_Z_Offset)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Z (Kind : User_Config_Pause_Park_Absolute_Z_Kind := Absolute_Z_Position) is
   record
      --  Choose how Z moves during an absolute pause park: either to a fixed **Absolute Z Position** or upward by a
      --  **Relative Z Offset** from the current layer height.

      case Kind is
         when Absolute_Z_Position =>
            Z_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Fixed Z height to park at while paused.

            Avoid_Lowering_Z : Boolean := True;
            --  **Keep enabled to avoid crashing into tall prints.** If the nozzle is already higher than `Z Position`
            --  when paused, leave Z where it is instead of lowering it into the part.

         when Relative_Z_Offset =>
            Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Distance to lift Z relative to the paused layer height (for example, `+10 mm` to lift the nozzle clear
            --  of the print).
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Relative_Park_Move is record
      Out_Of_Bounds_Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior := Clip_To_Bounds;
      --  What to do if adding these relative offsets would go past your configured
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds): **Clip To Bounds** stops safely at the
      --  edge of the workspace, while **Error If Out Of Bounds** fails the pause instead.

      X_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative X distance to move away from the pause point.

      Y_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative Y distance to move away from the pause point.

      Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative Z distance to lift from the pause point (typically a positive value such as `10 mm`).

      E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative filament move when pausing—use a **negative** value (such as `-2 mm`) to retract filament and
      --  prevent oozing. When resuming, E automatically moves back by the opposite amount (`+2 mm`).
      --
      --  If `Excessive Extrusion Prevention > Extrusion Only` is enabled, the magnitude of this offset cannot exceed
      --  its `Maximum Length`.

      Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Speed used when moving to the park position during a pause.

      Return_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Speed used when returning from the park position back to the print during resume.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Park_Move is record
      Out_Of_Bounds_Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior := Clip_To_Bounds;
      --  What to do if a relative Z or E offset during parking would go past
      --  [Workspace Bounds](config:Kinematics.Kinematics.Workspace_Bounds): **Clip To Bounds** stops safely at the
      --  edge, while **Error If Out Of Bounds** fails the pause instead.

      X_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Fixed X coordinate to park the toolhead at while paused (for example, near a corner of the bed).

      Y_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Fixed Y coordinate to park the toolhead at while paused.

      Z_Target : User_Config_Pause_Park_Absolute_Z := (others => <>);
      --  How Z moves while parking (fixed height or relative lift).

      E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative filament move when pausing—use a **negative** value (such as `-2 mm`) to retract filament and
      --  prevent oozing. When resuming, E automatically moves back by the opposite amount (`+2 mm`).
      --
      --  If `Excessive Extrusion Prevention > Extrusion Only` is enabled, the magnitude of this offset cannot exceed
      --  its `Maximum Length`.

      Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Speed used when moving to the park position during a pause.

      Return_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Speed used when returning from the park position back to the print during resume.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park (Kind : User_Config_Pause_Park_Kind := No_Park_Move) is record
      --  Automatically move the toolhead out of the way (and optionally retract filament) whenever a print is paused,
      --  then return to the exact pause point before resuming.
      --
      --  **Safety behaviour:** X, Y, and Z only move if all three are homed and powered on. E only moves if its motor
      --  is powered on and every heater with cold-extrusion prevention is hot enough. Any axis that cannot safely move
      --  stays where it is. If the extruder has cooled below its minimum when resuming from a park that moved E, the
      --  toolhead stays parked until the extruder is hot enough again.

      --  TODO: Add a diagram comparing Relative Park Move vs Absolute Park Move, illustrating Avoid_Lowering_Z and
      --  Clip_To_Bounds inside the workspace.

      case Kind is
         when No_Park_Move =>
            --  Stop in place without moving the toolhead or extruder when paused.
            null;

         when Relative_Park_Move =>
            --  Move by fixed distances relative to wherever the print paused (for example, lift Z by +10 mm).
            Relative_Park_Move : User_Config_Pause_Park_Relative_Park_Move := (others => <>);

         when Absolute_Park_Move =>
            --  Move to a fixed XY parking spot (such as the front-left corner) with either a fixed Z height or a
            --  relative Z lift.
            Absolute_Park_Move : User_Config_Pause_Park_Absolute_Park_Move := (others => <>);
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type Linear_Units_Mode is (Millimeter_Units_Mode, Inch_Units_Mode) with Annotate => (Prunt_Config, User_Config);

   type Positioning_Mode is (Absolute_Positioning_Mode, Relative_Positioning_Mode)
   with Annotate => (Prunt_Config, User_Config);

   type E_Positioning_Mode is (Follow_XYZ_Positioning_Mode, Absolute_E_Positioning_Mode, Relative_E_Positioning_Mode)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Limit_Kind is (Disabled, Enabled) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Only_Limit (Kind : User_Config_Extrusion_Limit_Kind := Disabled) is record
      --  Catch accidental massive purges or slicer bugs (such as forgetting `G92 E0` in absolute E mode) by capping
      --  forward extrusion on moves that have **no XY travel** (including pure-E moves, Z+E moves, and `G11`
      --  recoveries).
      --
      --  Retractions (negative E) are never blocked. Checked against actual filament length after volumetric
      --  conversion and `M221` flow scaling.

      case Kind is
         when Disabled =>
            --  Do not limit forward extrusion on stationary moves.
            null;

         when Enabled =>
            Maximum_Length : Length range 0.0 * mm .. 1.0E100 * mm := 50.0 * mm;
            --  Maximum forward filament length allowed in a single move with no XY travel (typically `50–100 mm`).
            --  Setting `0` blocks all forward stationary extrusion.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Ratio_Limit (Kind : User_Config_Extrusion_Limit_Kind := Disabled) is record
      --  Catch runaway extrusion during printing moves by capping how much forward filament can be pushed per
      --  millimetre of XY travel.
      --
      --  Retractions (negative E) are never blocked. Z movement does not count as XY travel, arcs use their XY arc
      --  length, and extrusion is checked after volumetric conversion and `M221` flow scaling.

      case Kind is
         when Disabled =>
            --  Do not limit extrusion relative to XY travel distance.
            null;

         when Enabled =>
            Maximum_Ratio : Dimensionless range 0.0 .. 1.0E100 := 1.0;
            --  Maximum millimetres of forward filament per millimetre of XY move (for example, `1.0` allows up to
            --  1 mm of 1.75 mm filament per 1 mm of travel—far above normal printing, which is typically `0.03–0.15`,
            --  so normal prints pass while corrupted commands are caught). Moves with zero XY travel use `Extrusion
            --  Only` instead.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Excessive_Extrusion_Prevention is record
      --  Safety guards that reject abnormally large forward extrusion commands before the extruder grinds filament or
      --  floods the hotend (for example, from a missing `G92 E0` or corrupted G-code).

      --  TODO: Add a diagram comparing Extrusion_Only (stationary/Z-only purge length limit) vs Extrusion_To_XY_Ratio
      --  (filament length per mm of XY path), with a quick calculator showing typical extrusion ratios for common
      --  nozzle widths and layer heights.

      Extrusion_Only : User_Config_Extrusion_Only_Limit := (others => <>);
      --  Cap forward extrusion on moves with no XY travel (also checked against your `Pause Park` E offset at
      --  startup).

      Extrusion_To_XY_Ratio : User_Config_Extrusion_Ratio_Limit := (others => <>);
      --  Cap forward extrusion per millimetre of XY travel on printing moves.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Motion_Gcode is record
      --  Startup defaults and compatibility options for motion G-code commands (`G0`–`G92`, `M82`–`M83`,
      --  `M200`–`M221`).

      Replace_G0_With_G1 : Boolean := False;
      --  Treat every [G0](gcode:Motion.Rapid_Linear_Move) command identically to [G1](gcode:Motion.Linear_Move).
      --
      --  By default, Prunt runs `G0` rapid moves at the machine's maximum speed when no `F` is given, and does not
      --  remember `G0`'s feedrate for later `G1` moves. Enable this if your slicer expects Marlin-style behaviour
      --  where `G0` and `G1` share the same feedrate.
      --
      --  This only affects movement speed; laser tools (when supported) will always stay off during `G0`.

      Default_G1_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 0.1 * mm / s;
      --  Initial feedrate used by `G1`, `G2`, and `G3` at startup before any command specifies an `F` parameter. Kept
      --  intentionally slow by default for safety.

      Default_Units : Linear_Units_Mode := Millimeter_Units_Mode;
      --  Initial linear units at startup before `G20` (inches) or `G21` (millimetres) is run. Standard 3D-printing
      --  G-code uses millimetres.

      Default_Positioning : Positioning_Mode := Absolute_Positioning_Mode;
      --  Initial XYZ coordinate mode at startup before `G90` (absolute) or `G91` (relative) is run.

      Default_E_Positioning : E_Positioning_Mode := Follow_XYZ_Positioning_Mode;
      --  Initial extruder (`E`) coordinate mode at startup before `G90`, `G91`, `M82`, or `M83` is run. `Follow XYZ`
      --  matches standard Marlin/G-code behaviour.

      Default_G92_X_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial `G92` logical X offset applied at startup before any `G92` command runs. Normally `0 mm`.

      Default_G92_Y_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial `G92` logical Y offset applied at startup before any `G92` command runs. Normally `0 mm`.

      Default_G92_Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial `G92` logical Z offset applied at startup before any `G92` command runs. Normally `0 mm`.

      Default_G92_E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial `G92` logical E offset applied at startup before any `G92` command runs (represents cubic millimetres
      --  when volumetric extrusion is enabled). Normally `0 mm`.

      Default_Auto_Retract_Enabled : Boolean := False;
      --  Automatically convert qualifying E-only retract/unretract moves into firmware retractions (`G10`/`G11`) from
      --  startup, before `M209` is run.

      Default_Feedrate_Scale : Dimensionless range 1.0E-100 .. 1.0E100 := 1.0;
      --  Initial print speed multiplier at startup before `M220` runs (`1.0` = 100%, `0.5` = 50%, `1.5` = 150%).

      Default_Flow_Scale : Dimensionless range 1.0E-100 .. 1.0E100 := 1.0;
      --  Initial extrusion flow multiplier at startup before `M221` runs (`1.0` = 100%, `0.95` = 95%).

      Default_Volumetric_Enabled : Boolean := False;
      --  Interpret `E` coordinates in G-code as filament **volumes** (mm³ in `G21`, in³ in `G20`) instead of filament
      --  lengths from startup, before `M200` runs. Firmware retract lengths remain linear lengths. Saved by
      --  [M500](gcode:Config_Saving.Save_Settings).

      Default_Filament_Diameter : Length range 1.0E-100 * mm .. 1.0E100 * mm := 1.75 * mm;
      --  Filament diameter (typically `1.75 mm` or `2.85 mm`) used to convert volumes to filament lengths when
      --  volumetric extrusion (`M200`) is enabled. Saved by [M500](gcode:Config_Saving.Save_Settings).

      Firmware_Retract_Length : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Filament retraction distance used by [G10](gcode:Motion.Retract) (changed at runtime with `M207 S` and saved
      --  by `M500`).

      Firmware_Retract_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 45.0 * mm / s;
      --  Retraction speed used by [G10](gcode:Motion.Retract) (changed at runtime with `M207 F` and saved by `M500`).

      Firmware_Retract_Z_Lift : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Optional Z-hop lift height raised during [G10](gcode:Motion.Retract) and lowered back during
      --  [G11](gcode:Motion.Recover) (changed at runtime with `M207 Z` and saved by `M500`).

      Firmware_Recover_Extra_Length : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Extra filament pushed during [G11](gcode:Motion.Recover) on top of the retracted length (changed at runtime
      --  with `M208 S` and saved by `M500`). Positive values prime extra filament; negative values recover less than
      --  retracted.

      Firmware_Recover_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 8.0 * mm / s;
      --  Deretraction speed used by [G11](gcode:Motion.Recover) (changed at runtime with `M208 F` and saved by
      --  `M500`).

      Auto_Retract_Min_Length : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Shortest E-only move length converted to firmware retract/recover when auto-retract (`M209`) is enabled
      --  (measured as equivalent filament length before flow scaling).

      Auto_Retract_Max_Length : Length range 0.0 * mm .. 1.0E100 * mm := 10.0 * mm;
      --  Longest E-only move length converted to firmware retract/recover when auto-retract (`M209`) is enabled
      --  (measured as equivalent filament length before flow scaling). Longer purges/loads are left untouched.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Motion_Gcode                   : User_Config_Motion_Gcode := (others => <>) with
        Annotate => (Prunt_Config, Category, "motion", "Motion & travel", 20);
      Pause_Park                     : User_Config_Pause_Park := (others => <>) with
        Annotate => (Prunt_Config, Category, "motion", "Motion & travel", 20);
      Excessive_Extrusion_Prevention : User_Config_Excessive_Extrusion_Prevention := (others => <>) with
        Annotate => (Prunt_Config, Category, "motion", "Motion & travel", 20);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config after reporting park settings that do not fit the workspace or the
   --  extrusion limits, and register Config_Data for saving.

   type Status_G92_Offset is array (Axis_Name) of Dimensionless;

   type Status_Modal_State is record
      Units : Virtual_String;
      --  Current G20/G21 motion input unit mode.

      Positioning : Virtual_String;
      --  Current G90/G91 XYZ positioning mode.

      E_Positioning : Virtual_String;
      --  Current E-axis positioning mode.
   end record;

   type Status_Feedrate is record
      Stored_Feedrate : Dimensionless with Annotate => (Prunt_Config, Unit, "mm/s");
      --  Feedrate used by G1 moves without an F parameter.

      Feedrate_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Scale applied to newly planned feedrates by M220.

      Backup_Feedrate_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Feedrate scale saved by M220 B.

      Effective_Feedrate : Dimensionless with Annotate => (Prunt_Config, Unit, "mm/s");
      --  Stored feedrate after applying the feedrate scale.
   end record;

   type Status_Flow is record
      Flow_Scale : Dimensionless with Annotate => (Prunt_Config, Unit, "×");
      --  Scale applied to newly planned E-axis movement by M221.

      Volumetric_Enabled : Boolean;
      --  Whether volumetric extrusion is enabled.

      Filament_Diameter : Dimensionless with Annotate => (Prunt_Config, Unit, "mm");
      --  Filament diameter used to convert E volumes to filament lengths.
   end record;

   type Status_Firmware_Retract is record
      Retract_Length : Dimensionless with Annotate => (Prunt_Config, Unit, "mm");
      --  Current G10 firmware retract length.

      Retract_Feedrate : Dimensionless with Annotate => (Prunt_Config, Unit, "mm/s");
      --  Current G10 firmware retract feedrate.

      Retract_Z_Lift : Dimensionless with Annotate => (Prunt_Config, Unit, "mm");
      --  Current G10 firmware retract Z lift.

      Recover_Extra_Length : Dimensionless with Annotate => (Prunt_Config, Unit, "mm");
      --  Current G11 firmware recover extra length.

      Recover_Feedrate : Dimensionless with Annotate => (Prunt_Config, Unit, "mm/s");
      --  Current G11 firmware recover feedrate.

      Auto_Retract_Enabled : Boolean;
      --  True if M209 automatic retract detection is enabled.

      Is_Retracted : Boolean;
      --  True if the firmware retract state is currently retracted.

      Current_Z_Hop : Dimensionless with Annotate => (Prunt_Config, Unit, "mm");
      --  Current firmware retract Z hop offset.
   end record;

   type Module_Status is record
      G92_Offset       : Status_G92_Offset with Annotate => (Prunt_Config, Unit, "mm");
      --  G92 offset of axis ?
      Modal_State      : Status_Modal_State;
      Feedrate         : Status_Feedrate;
      Flow             : Status_Flow;
      Firmware_Retract : Status_Firmware_Retract;
   end record
   with Annotate => (Prunt_Config, Root_Status);

   type Saved_Position is record
      Present : Boolean := False;
      Pos     : Position := [others => 0.0 * mm];
      --  Physical XYZ and logical E.
   end record;

   type Saved_Position_Array is array (Gcode_Arguments.Argument_Integer) of Saved_Position;

   type Saved_Motion_Setting is
     (Volumetric_Enabled_Setting,
      Filament_Diameter_Setting,
      Retract_Length_Setting,
      Retract_Feedrate_Setting,
      Retract_Z_Lift_Setting,
      Recover_Extra_Length_Setting,
      Recover_Feedrate_Setting);
   --  The settings in Motion_State that G-code can set and M500 saves.

   type Setting_Change_Number is range 0 .. 2**63 - 1;
   --  Numbers the G-code changes to saved settings in the order they are made, from 1. Zero means no change.

   type Setting_Change_Numbers is array (Saved_Motion_Setting) of Setting_Change_Number;

   type Motion_State is record
      Feedrate              : Velocity := 0.1 * mm / s;
      Units                 : Linear_Units_Mode := Millimeter_Units_Mode;
      Positioning           : Positioning_Mode := Absolute_Positioning_Mode;
      E_Positioning         : E_Positioning_Mode := Follow_XYZ_Positioning_Mode;
      G92_Offset            : Position_Offset := [others => 0.0 * mm];
      --  The logical position minus the physical position for X, Y and Z. For E it is the logical E position at the
      --  physical E E_Reference, as Logical_Position_From_Physical divides the physical E displacement from
      --  E_Reference by E_Multiplier. A move scales its logical E displacement by E_Multiplier, so it leaves both
      --  unchanged and queues no state, and changing E_Multiplier moves the reference point to where the last queued
      --  move ends to keep the logical E position. The status reports the logical E position at physical E zero as
      --  the E offset.
      E_Reference           : Length := 0.0 * mm;
      --  The physical E position whose logical E position is G92_Offset (E_Axis). Set_Logical_E sets both together,
      --  so a logical E set there is kept exactly however large or small E_Multiplier is, rather than being added to
      --  the physical E divided by E_Multiplier and rounded away when that is far larger.
      Feedrate_Scale        : Dimensionless := 1.0;
      Backup_Feedrate_Scale : Dimensionless := 1.0;
      Flow_Scale            : Dimensionless := 1.0;
      Volumetric_Enabled    : Boolean := False;
      Filament_Diameter     : Length := 1.75 * mm;
      Retract_Length        : Length := 0.0 * mm;
      Retract_Feedrate      : Velocity := 1.0 * mm / s;
      Retract_Z_Lift        : Length := 0.0 * mm;
      Recover_Extra_Length  : Length := 0.0 * mm;
      Recover_Feedrate      : Velocity := 1.0 * mm / s;
      Setting_Changes       : Setting_Change_Numbers := [others => 0];
      --  The number of the last G-code change to each saved setting, even one that sets the value it already had, so
      --  that M500 saves only what G-code has set since it last saved. A setting that G-code has not set may be older
      --  than the stored configuration, which the web interface can change without a reload.
      Auto_Retract_Enabled  : Boolean := False;
      Is_Retracted          : Boolean := False;
      Current_Z_Hop         : Length := 0.0 * mm;
      Unhopped_Z            : Length := 0.0 * mm;
      --  The physical Z that Current_Z_Hop was last added to. See Unhopped_Physical_Z.
   end record;

   type Stored_Position_Update_Event_Kind is
     (Save_Stored_Position, Delete_Stored_Position, Delete_All_Stored_Positions);

   type Stored_Position_Update_Event (Kind : Stored_Position_Update_Event_Kind := Save_Stored_Position) is record
      Anchor_ID : Planner_Corner_ID := 0;

      case Kind is
         when Save_Stored_Position =>
            Saved_Slot     : Gcode_Arguments.Argument_Integer := 0;
            Saved_Position : Position := [others => 0.0 * mm];

         when Delete_Stored_Position =>
            Deleted_Slot : Gcode_Arguments.Argument_Integer := 0;

         when Delete_All_Stored_Positions =>
            null;
      end case;
   end record;

   package Pending_Stored_Position_Update_Queues is new
     Prunt.Bounded_Indefinite_Queues
       (Element_Type     => Stored_Position_Update_Event,
        Storage_Size     => 0,
        Minimum_Capacity => 100);

   procedure Apply_Stored_Position_Update
     (Stored_Positions : in out Saved_Position_Array; Update : Stored_Position_Update_Event);
   --  Apply one queued saved-position action to the supplied planned or committed saved-position array.

   function Stored_Position_Update_Changes
     (Stored_Positions : Saved_Position_Array; Update : Stored_Position_Update_Event) return Boolean;
   --  Return True if applying Update would change Stored_Positions, so no-op actions are not queued.

   procedure Add_Corner_If_Moved
     (Planner       : Prunt.Module_Types.Planner_Interface'Class;
      Current       : in out Position;
      Target        : Position;
      Feedrate      : Velocity;
      Ignore_Bounds : Boolean := False);
   --  Add Target to Planner and update Current, but only if Target differs from Current. Ignore_Bounds is passed to
   --  Add_Corner.

   procedure Validate_Position (Pos : Position; Params : Motion_Planner.Kinematic_Parameters);
   --  Raise Gcode_Bad_Inputs_Error unless Pos is inside the Params workspace. This applies the planner's own bounds
   --  rules, whose error stops the machine, so a move checked here can be queued without reaching that error.

   procedure Validate_Corner_If_Moved (Current, Target : Position; Params : Motion_Planner.Kinematic_Parameters);
   --  Validate_Position (Target, Params) if Target differs from Current. This checks exactly the corners that
   --  Add_Corner_If_Moved queues, and leaves a current position outside the workspace, such as an unhomed axis at
   --  its startup coordinate, unchecked when nothing moves. Check every corner of a compound move before queuing any.

   function Z_Without_Hop (Hopped_Z, Z_Hop : Length; Params : Motion_Planner.Kinematic_Parameters) return Length;
   --  Return the Z that removing the firmware retraction Z_Hop from Hopped_Z lowers to. (Z + Z_Hop) - Z_Hop can round
   --  below Z, which would put a Z at Lower_Z just below the workspace once the hop is removed. Rounding is monotonic,
   --  so any Z at or above Lower_Z raises to at least Lower_Z + Z_Hop, and such a Hopped_Z lowers to Lower_Z or above.
   --  Unhopped_Physical_Z falls back to this once Z has moved since the hop was added, so that G11, the automatic
   --  recover and G60 agree on the height G11 lowers to.

   procedure Validate_Homed_If_Moved
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Current, Target : Position);
   --  Raise Gcode_Bad_Inputs_Error if an axis that Target moves away from Current is not homed. Add_Corner raises the
   --  same error, but only once the corners before it are queued, so check every corner of a compound move before
   --  queuing any, as for Validate_Corner_If_Moved.

   procedure Validate_Homed_For_Helix
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Current, Target, Center : Position; Clockwise : Boolean);
   --  Validate_Homed_If_Moved for a helix from Current to Target about Center, which also needs X and Y homed when it
   --  ends where it started, as Add_Helix does. A helix that the planner executes as a line, as Executed_Helix_Arc
   --  classifies it, is queued as that line, so it only needs the axes it moves homed.

   E_Rebase_Threshold : constant Length := 1_000.0 * mm;
   --  Once the machine's E coordinate is this far from zero, the next motion command that starts from a stop first
   --  resets it to zero. The E G92 offset takes up the removed E, so the logical E position does not change, and the
   --  machine is already stopped, so the reset adds no stop. The reset reaches the planner before the move does, so
   --  everything from the planner on works in the small coordinate, which keeps its E arithmetic precise however
   --  much filament the machine has extruded. The blend geometry and the feedrate profiles do not use E positions,
   --  but the planner's extrusion densities are differences of them, and it samples E for the shapers and the step
   --  generator as a reference position plus a density times a distance. An E origin applied only at the shapers
   --  would come too late to keep the rounding of a large E out of those samples.

   E_Rebase_Limit : constant Length := 500_000.0 * mm;
   --  No queued move takes the E coordinate further than this from zero. A move that would stops first to reset E to
   --  zero, and a move that changes E by more than this on its own is split into pieces with a stop and a reset before
   --  each. No realistic print extrudes this much between stops, so these stops should never happen in practice.

   Max_E_Rebase_Pieces : constant := 16;
   --  The most pieces a move is split into, which limits the E change of one command to 8 km. Each piece queues a
   --  move, a reset and the flush before it, and the G-code processor only reserves enough planner input for a line to
   --  queue 64 entries.

   function E_Rebasing_Allowed (Params : Motion_Planner.Kinematic_Parameters) return Boolean;
   --  Return whether the E coordinate may be reset. A reset would change which logical E positions a finite E bound
   --  allows, so this is True only when the workspace leaves E unbounded, as it does by default.

   type E_Rebase_Plan is record
      Pieces : Positive := 1;
      --  The number of equal pieces the move is split into.

      Resets : Natural := 0;
      --  The number of resets queued with the move: one before every piece that starts away from zero when the move is
      --  split, otherwise one before the move if it would leave E_Rebase_Limit.
   end record;

   function Plan_E_Rebase
     (Start_E, Target_E : Length; Params : Motion_Planner.Kinematic_Parameters) return E_Rebase_Plan;
   --  Return how a move from Start_E to Target_E is queued to keep E within E_Rebase_Limit: a single piece with no
   --  resets if E rebasing is not allowed or the target is within the limit. Raise Gcode_Bad_Inputs_Error if the move
   --  would need more than Max_E_Rebase_Pieces pieces, so call this before changing state for the move.

   type Pending_State_Snapshot is record
      Anchor_ID : Planner_Corner_ID := 0;
      State     : Motion_State;
   end record;

   Max_Pending_Snapshots_Per_Command : constant := 1 + Max_E_Rebase_Pieces;
   --  The most snapshots one command makes room for with Ensure_Can_Queue_Planned_State: a command may queue a reset
   --  before each piece of its move and its final state. A feedrate change goes to the pending feedrate queue instead.

   subtype Pending_Snapshot_Count is Positive range 1 .. Max_Pending_Snapshots_Per_Command;

   Pending_State_Queue_Capacity : constant Natural :=
     Natural'Max (Natural (Pending_State_Queue_Length), Max_Pending_Snapshots_Per_Command);
   --  The queue holds Pending_State_Queue_Length snapshots, but never fewer than one command makes room for, as a
   --  command that does not fit in an empty queue would be rejected and retried forever.

   package Pending_State_Queues is new
     Prunt.Bounded_Indefinite_Queues
       (Element_Type     => Pending_State_Snapshot,
        Storage_Size     => 0,
        Minimum_Capacity => Pending_State_Queue_Capacity);

   type Pending_Feedrate_Change is record
      Anchor_ID : Planner_Corner_ID := 0;
      Feedrate  : Velocity := 0.0 * mm / s;
   end record;

   type Pending_Feedrate_Index is
     new Motion_Planner.Max_Corners_Type'Base range 0 .. Pending_Feedrate_Queue_Length - 1;

   type Pending_Feedrate_Change_Array is array (Pending_Feedrate_Index) of Pending_Feedrate_Change;

   type Pending_Feedrate_Queue is record
      First   : Pending_Feedrate_Index := 0;
      Length  : Motion_Planner.Max_Corners_Type'Base range 0 .. Pending_Feedrate_Queue_Length := 0;
      Changes : Pending_Feedrate_Change_Array;
   end record;
   --  The feedrate changes whose corners have not executed, oldest first, in a ring of Pending_Feedrate_Queue_Length
   --  entries. Slicers set F on many moves, so a feedrate change is much more common than any other state change, and
   --  an anchored feedrate is much smaller than a whole state. This queue can therefore be sized to hold a change for
   --  every corner that the planner can hold unexecuted.

   function Is_Empty (Queue : Pending_Feedrate_Queue) return Boolean;

   function Can_Add (Queue : Pending_Feedrate_Queue; Anchor_ID : Planner_Corner_ID) return Boolean;
   --  Return True if Add can add a change anchored at Anchor_ID: the queue has a free entry, or its newest change is
   --  anchored at Anchor_ID.

   procedure Add (Queue : in out Pending_Feedrate_Queue; Change : Pending_Feedrate_Change)
   with Pre => Can_Add (Queue, Change.Anchor_ID);
   --  Add Change, replacing the newest change if it is anchored at the same corner. Both would take effect together,
   --  and the newer one wins, so the newest change at each corner is the only one kept.

   function Peek (Queue : Pending_Feedrate_Queue) return Pending_Feedrate_Change
   with Pre => not Is_Empty (Queue);
   --  Return the oldest change.

   procedure Remove_Oldest (Queue : in out Pending_Feedrate_Queue)
   with Pre => not Is_Empty (Queue);

   procedure Clear (Queue : in out Pending_Feedrate_Queue);

   function Linear_Piece_End (Start, Target : Position; Piece, Pieces : Positive) return Position
   with Pre => Piece <= Pieces;
   --  Return the end of piece Piece when the line from Start to Target is split into Pieces equal pieces. The last
   --  piece ends exactly at Target.

   function Helix_Piece_End
     (Start, Target, Center : Position; Arc : Motion_Planner.Helix_Arc; Piece, Pieces : Positive) return Position
   with Pre => Arc.Is_Arc and then Piece <= Pieces;
   --  Return the end of piece Piece when Arc, the arc the planner executes for the helix from Start to Target about
   --  Center, is split into Pieces pieces of equal sweep, with Z and E changing equally in each. The last piece ends
   --  exactly at Target.

   function Helix_Split_Keeps_Sweep
     (Start, Target, Center : Position; Clockwise : Boolean; Arc : Motion_Planner.Helix_Arc; Pieces : Positive)
      return Boolean
   with Pre => Arc.Is_Arc;
   --  Return whether the planner, classifying each piece from Helix_Piece_End again as it classifies a helix, sweeps
   --  Arc in total. Rounding can put the end of a piece that sweeps only a few units in the last place on or behind
   --  its start, and the planner then sweeps a full circle or the long way round for that piece. The arc and its chord
   --  are then the same to within rounding, so split such an arc as its chord instead.

   function Linear_XY_Distance (Start_Pos, Finish_Pos : Position) return Length;
   --  Return the XY travel distance of a linear move, ignoring Z and E.

   function Helix_XY_Distance (Start_Pos, Finish_Pos, Center : Position; Clockwise : Boolean) return Length;
   --  Return the XY travel distance of a helix, classified as the planner classifies it.

   procedure Validate_Extrusion_Limits
     (Config : User_Config_Excessive_Extrusion_Prevention; E_Delta, XY_Distance : Length);
   --  Reject excessive positive physical E movement before changing state or queuing any part of a compound move.

   function Unit_Scale (Units : Linear_Units_Mode) return Length;
   --  Return the length represented by one g-code unit in Units.

   function To_Current_Units_Length (Value : Dimensionless; Units : Linear_Units_Mode) return Length;
   --  Convert a g-code length argument in Units to an internal length.

   function To_Current_Units_Axis_Position
     (Value : Dimensionless; Axis : Axis_Name; State : Motion_State) return Length;
   --  Convert an axis coordinate to logical g-code space. Logical E uses Length storage, with its numeric value in mm
   --  representing cubic mm when volumetric extrusion is enabled; planner E always remains a length.

   function Volumetric_Multiplier (State : Motion_State) return Dimensionless;
   --  Convert the numeric value of a logical E displacement to filament length in millimeters.

   function E_Multiplier (State : Motion_State) return Dimensionless;
   --  Return the physical E a move extrudes per logical E: Volumetric_Multiplier times the flow scale. The filament
   --  diameter and flow scale limits keep it positive and finite.

   procedure Set_Logical_E (State : in out Motion_State; Logical_E, Physical_E : Length);
   --  Make Logical_E the logical E position at the physical E Physical_E. If State does not already convert
   --  Physical_E to Logical_E, move its E reference point there, which keeps Logical_E exactly. Otherwise State is
   --  left unchanged, so it queues no state.

   function Logical_E_From_Physical (Physical_E : Length; State : Motion_State) return Length;
   --  Convert a planner-space physical E position to logical g-code space, using State's E reference point and
   --  E_Multiplier.

   function E_G92_Offset (State : Motion_State) return Length;
   --  Return the logical E position at physical E zero, which the status reports as the E G92 offset.

   function To_Current_Units_Feedrate (Value : Dimensionless; Units : Linear_Units_Mode) return Velocity;
   --  Convert a g-code feedrate argument in Units per minute to an internal velocity.

   function E_Is_Relative (Positioning : Positioning_Mode; E_Positioning : E_Positioning_Mode) return Boolean;
   --  Return True if the current E-axis modal state makes E movement relative.

   function Optional_Float_Length (Value : Gcode_Optional_Float_Or_No_Value; Units : Linear_Units_Mode) return Length;
   --  Convert a present optional-or-bare g-code float to a length, treating omitted and bare values as zero.

   procedure Update_Status (Status_Emitter : Status_Manager.Status_Emitter; State : Motion_State);
   --  Publish all committed motion state values through Status_Emitter.

   type Axis_Dimensionless_Status_Setters is array (Axis_Name) of Status_Manager.Lock_Free_Dimensionless_Setter;

   type Motion_Status_Setters is record
      G92_Offset            : Axis_Dimensionless_Status_Setters;
      Stored_Feedrate       : Status_Manager.Lock_Free_Dimensionless_Setter;
      Feedrate_Scale        : Status_Manager.Lock_Free_Dimensionless_Setter;
      Backup_Feedrate_Scale : Status_Manager.Lock_Free_Dimensionless_Setter;
      Effective_Feedrate    : Status_Manager.Lock_Free_Dimensionless_Setter;
      Flow_Scale            : Status_Manager.Lock_Free_Dimensionless_Setter;
      Volumetric_Enabled    : Status_Manager.Lock_Free_Boolean_Setter;
      Filament_Diameter     : Status_Manager.Lock_Free_Dimensionless_Setter;
      Retract_Length        : Status_Manager.Lock_Free_Dimensionless_Setter;
      Retract_Feedrate      : Status_Manager.Lock_Free_Dimensionless_Setter;
      Retract_Z_Lift        : Status_Manager.Lock_Free_Dimensionless_Setter;
      Recover_Extra_Length  : Status_Manager.Lock_Free_Dimensionless_Setter;
      Recover_Feedrate      : Status_Manager.Lock_Free_Dimensionless_Setter;
      Current_Z_Hop         : Status_Manager.Lock_Free_Dimensionless_Setter;
      Auto_Retract_Enabled  : Status_Manager.Lock_Free_Boolean_Setter;
      Is_Retracted          : Status_Manager.Lock_Free_Boolean_Setter;
   end record;

   procedure Initialize_Status_Setters
     (Setters : out Motion_Status_Setters; Status_Emitter : Status_Manager.Status_Emitter);
   --  Cache direct setters for high-frequency numeric/boolean status values.

   procedure Update_Status
     (Setters : Motion_Status_Setters; Status_Emitter : Status_Manager.Status_Emitter; State : Motion_State);
   --  Publish committed motion state, using direct setters for high-frequency fields.

   function Logical_Position_From_Physical (Physical_Position : Position; State : Motion_State) return Position;
   --  Convert a planner-space physical position to logical g-code space, using State's G92 offsets, E_Multiplier and
   --  Z hop.

   function Unhopped_Physical_Z
     (Physical_Z : Length; State : Motion_State; Params : Motion_Planner.Kinematic_Parameters) return Length;
   --  Return Physical_Z without State's Z hop. Subtracting the hop can round away from the Z it was added to, as
   --  (0.3 + 0.4) - 0.4 is 0.29999999999999993, which is outside a workspace whose Lower_Z is 0.3. So while adding the
   --  hop to State.Unhopped_Z still gives Physical_Z, which holds until Z moves, State.Unhopped_Z is returned instead.
   --  Once Z has moved, the hop is removed with Z_Without_Hop, which keeps a Z hopped from Lower_Z inside the
   --  workspace.

   function Bounds_Checked_Position
     (Target             : Position;
      Behavior           : User_Config_Pause_Park_Out_Of_Bounds_Behavior;
      Target_Description : String;
      Params             : Motion_Planner.Kinematic_Parameters) return Position;
   --  Return Target clipped to Params bounds, or raise if Behavior requires an error.

   type Axis_Flags is array (Axis_Name) of Boolean;

   function Park_Movable_Axes
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) return Axis_Flags;
   --  Return the axes a pause park may move. X, Y and Z move as one group and E as another. A group moves only if
   --  every axis in it is homed and every motor moving it is on, as pause plans do not turn motors on. E also needs
   --  the extruder to be hot enough under cold extrusion prevention.

   function Park_Position
     (Config         : User_Config_Pause_Park;
      Pause_Position : Position;
      Params         : Motion_Planner.Kinematic_Parameters;
      Movable        : Axis_Flags) return Position
   with Pre => Config.Kind in Relative_Park_Move | Absolute_Park_Move;
   --  Resolve Config into the actual pause park target, including bounds handling and the Z lowering guard. An axis
   --  that is not Movable keeps its Pause_Position coordinate, which may be outside the workspace if it is unhomed,
   --  and only the movable axes are checked.

   function Park_Feedrate (Config : User_Config_Pause_Park) return Velocity
   with Pre => Config.Kind in Relative_Park_Move | Absolute_Park_Move;
   --  Return the feedrate to use while moving from the pause position to the park position.

   function Park_Return_Feedrate (Config : User_Config_Pause_Park) return Velocity
   with Pre => Config.Kind in Relative_Park_Move | Absolute_Park_Move;
   --  Return the feedrate to use while moving back from the park position to the pause position.

   function Park_E_Offset_Is_Within_Extrusion_Only_Limit (Config : User_Config) return Boolean;
   --  Return whether the E movement of the pause park move of Config, and of the return from it, is within its
   --  extrusion-only limit. The park moves E by the E offset and the return moves it back, so a positive offset
   --  extrudes when parking and a negative one when returning. These moves are only checked here, when the config is
   --  loaded: an error while pausing or resuming stops the machine.

   function Position_Report (Prefix : String; Pos : Position; State : Motion_State) return Virtual_String;
   --  Format a saved-position report in the current units, with E in logical units (cubic units in volumetric mode).

   type Motion_Report_Event is new Extra_Block_Resetting_Data with record
      Message : Virtual_String;
   end record;

   overriding
   procedure Process_After_Block (This : Motion_Report_Event; Context : Block_End_Context'Class);
   --  Log a motion report.

   overriding
   function Describe_Block_End (This : Motion_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Reporting motion settings", others => <>));

   type Motion_Wait_Event is new Extra_Block_Resetting_Data with null record;

   overriding
   procedure Process_After_Block (This : Motion_Wait_Event; Context : Block_End_Context'Class);
   --  Wait for hardware execution to finish the preceding motion block.

   overriding
   function Describe_Block_End (This : Motion_Wait_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Waiting for moves to finish", others => <>));

   type Park_Return_Extrusion_Wait_Event is new Extra_Block_Resetting_Data with null record;

   Park_Return_Extrusion_Wait_Period : constant Duration := 0.1;

   overriding
   procedure Process_After_Block (This : Park_Return_Extrusion_Wait_Event; Context : Block_End_Context'Class);
   --  Wait until cold extrusion prevention allows E to move, polling every Park_Return_Extrusion_Wait_Period, so that
   --  the return from a pause park that moved E can move it back. The extruder may have cooled during the pause, and
   --  resuming only reheats it if its heater's pause action changed its target, so the wait can last until the user
   --  heats it. Return early once G-code is cancelled.

   overriding
   function Describe_Block_End (This : Park_Return_Extrusion_Wait_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Waiting for the extruder to be hot enough", Unknown_Duration => True, others => <>));

   procedure Rapid_Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float
      --  Optional speed in current units per minute (applies to this `G0` move only unless `Replace G0 With G1` is
      --  enabled).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G0");
   --  Perform a rapid straight-line travel move (for example, `G0 X100 Y50`). Omitted axes stay where they are.
   --
   --  By default, `G0` moves at the machine's maximum speed whenever `F` is omitted, and does not change the stored
   --  feedrate used by `G1`. Enable `Replace G0 With G1` under Configuration > Motion & travel if your slicer expects
   --  `G0` to behave identically to `G1`.
   --
   --  Every moving X/Y/Z axis must be homed and the destination must lie inside `Workspace Bounds`, otherwise an error
   --  is raised before motion starts. Coordinate mode is controlled by `G90`/`G91` (and `M82`/`M83` for E), and units
   --  by `G20`/`G21`.
   --
   --  Marlin differences: `A`, `B`, `C`, `U`, `V`, `W` axes and laser `S` power are not supported.

   procedure Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float
      --  Speed in current units per minute (for example, `F3000` for 50 mm/s). Positive values become the new stored
      --  feedrate for later `G1`/`G2`/`G3` moves.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G1");
   --  Perform a controlled straight-line move (for example, `G1 X50 Y50 E1.2 F3000`). Omitted axes stay where they
   --  are, and omitting `F` reuses the last stored feedrate.
   --
   --  Every moving X/Y/Z axis must be homed and the destination must lie inside `Workspace Bounds`, otherwise an error
   --  is raised before motion starts. Coordinate mode is controlled by `G90`/`G91` (and `M82`/`M83` for E), and units
   --  by `G20`/`G21`.
   --
   --  Marlin differences: `A`, `B`, `C`, `U`, `V`, `W` axes and laser `S` power are not supported.

   procedure Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate for helical arcs (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Speed in current units per minute. Positive values update the stored feedrate when accepted.
      I        : Gcode_Optional_Float;
      --  X offset from the starting point to the arc centre, in current units (always relative; defaults to `0`).
      J        : Gcode_Optional_Float
      --  Y offset from the starting point to the arc centre, in current units (always relative; defaults to `0`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G2");
   --  Move along a clockwise circular or helical arc in the XY plane defined by centre offsets `I` and `J` (for
   --  example, `G2 X20 Y10 I10 J0`). An omitted axis ends where it started, although X and Y still travel around the
   --  arc, and omitting `F` reuses the stored feedrate.
   --
   --  At least one of `I` or `J` must be provided and the combined offset must be non-zero (`I` and `J` are always
   --  relative to the starting XY point, even in `G90` absolute mode). If the destination XY equals the starting XY
   --  (or both `X` and `Y` are omitted), Prunt traces one full 360° circle (or helix if Z/E changes).
   --
   --  If the start and end radii differ by more than `1E-6 mm`, Prunt follows a true circle at the starting radius to
   --  the target angle (completing Z and E along the arc), then finishes with a short straight radial segment to the
   --  exact endpoint. An endpoint directly at the centre or on the same radial ray as the start runs as a straight
   --  line.
   --
   --  Every moving axis must be homed, and the **entire swept arc path** (not only the endpoints) plus any radial
   --  correction must stay inside `Workspace Bounds`; otherwise an error is raised before queuing motion or changing
   --  the stored feedrate.

   --  TODO: Add an interactive G2/G3 arc diagram illustrating clockwise vs counter-clockwise arcs, I/J centre offsets
   --  relative to the start point, +R (minor arc) vs -R (major arc) vs semicircle clamping, and radial endpoint
   --  correction when start/end radii differ.

   procedure Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate for helical arcs (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Speed in current units per minute. Positive values update the stored feedrate when accepted.
      R        : Dimensionless
      --  Signed arc radius in current units (non-zero). Positive `R` selects the shorter arc (< 180°); negative `R`
      --  selects the longer arc (> 180°).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G2");
   --  Move along a clockwise circular or helical arc in the XY plane defined by radius `R` (for example,
   --  `G2 X20 Y10 R10`). An omitted axis ends where it started, although X and Y still travel around the arc, and
   --  omitting `F` reuses the stored feedrate.
   --
   --  `R` must be non-zero, at least one of `X` or `Y` must be given, and the destination XY must differ from the
   --  start (so radius form cannot draw a full 360° circle—use `I`/`J` offset form for full circles).
   --
   --  Positive `R` chooses the minor arc (< 180°) and negative `R` chooses the major arc (> 180°). If `|R|` is less
   --  than or equal to half the distance between start and end, Prunt draws an exact semicircle with radius equal to
   --  half that distance (ignoring the sign of `R`).
   --
   --  Every moving axis must be homed, and the **entire swept arc path** (not only the endpoints) must stay inside
   --  `Workspace Bounds`; otherwise an error is raised before queuing motion or changing the stored feedrate.

   procedure Counter_Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate for helical arcs (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Speed in current units per minute. Positive values update the stored feedrate when accepted.
      I        : Gcode_Optional_Float;
      --  X offset from the starting point to the arc centre, in current units (always relative; defaults to `0`).
      J        : Gcode_Optional_Float
      --  Y offset from the starting point to the arc centre, in current units (always relative; defaults to `0`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G3");
   --  Move along a counter-clockwise circular or helical arc in the XY plane defined by centre offsets `I` and `J`
   --  (for example, `G3 X20 Y10 I10 J0`). An omitted axis ends where it started, although X and Y still travel around
   --  the arc, and omitting `F` reuses the stored feedrate.
   --
   --  At least one of `I` or `J` must be provided and the combined offset must be non-zero (`I` and `J` are always
   --  relative to the starting XY point, even in `G90` absolute mode). If the destination XY equals the starting XY
   --  (or both `X` and `Y` are omitted), Prunt traces one full 360° circle (or helix if Z/E changes).
   --
   --  If the start and end radii differ by more than `1E-6 mm`, Prunt follows a true circle at the starting radius to
   --  the target angle (completing Z and E along the arc), then finishes with a short straight radial segment to the
   --  exact endpoint. An endpoint directly at the centre or on the same radial ray as the start runs as a straight
   --  line.
   --
   --  Every moving axis must be homed, and the **entire swept arc path** (not only the endpoints) plus any radial
   --  correction must stay inside `Workspace Bounds`; otherwise an error is raised before queuing motion or changing
   --  the stored feedrate.

   procedure Counter_Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Target X coordinate (absolute or relative, in current units).
      Y        : Gcode_Optional_Float;
      --  Target Y coordinate (absolute or relative, in current units).
      Z        : Gcode_Optional_Float;
      --  Target Z coordinate for helical arcs (absolute or relative, in current units).
      E        : Gcode_Optional_Float;
      --  Target E position (absolute or relative, in current units, or cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Speed in current units per minute. Positive values update the stored feedrate when accepted.
      R        : Dimensionless
      --  Signed arc radius in current units (non-zero). Positive `R` selects the shorter arc (< 180°); negative `R`
      --  selects the longer arc (> 180°).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G3");
   --  Move along a counter-clockwise circular or helical arc in the XY plane defined by radius `R` (for example,
   --  `G3 X20 Y10 R10`). An omitted axis ends where it started, although X and Y still travel around the arc, and
   --  omitting `F` reuses the stored feedrate.
   --
   --  `R` must be non-zero, at least one of `X` or `Y` must be given, and the destination XY must differ from the
   --  start (so radius form cannot draw a full 360° circle—use `I`/`J` offset form for full circles).
   --
   --  Positive `R` chooses the minor arc (< 180°) and negative `R` chooses the major arc (> 180°). If `|R|` is less
   --  than or equal to half the distance between start and end, Prunt draws an exact semicircle with radius equal to
   --  half that distance (ignoring the sign of `R`).
   --
   --  Every moving axis must be homed, and the **entire swept arc path** (not only the endpoints) must stay inside
   --  `Workspace Bounds`; otherwise an error is raised before queuing motion or changing the stored feedrate.

   procedure Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer
      --  Swap-retract flag (optional). Only omitted or `S0` is supported because Prunt currently supports a single
      --  extruder.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G10");
   --  Retract filament (and optionally Z-hop upward) using the distance, speed, and Z lift set in Configuration or by
   --  `M207`.
   --
   --  Repeated `G10` commands while already retracted are safely ignored until `G11` recovers.

   --  TODO: Add an animation/diagram showing the G10 firmware retract (E pull-back + optional Z lift) and G11 recover
   --  (Z lower + E push-forward plus extra recovery length).

   procedure Recover
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G11");
   --  Undo a previous `G10` firmware retraction by lowering any Z lift and pushing filament back forward using the
   --  speed and extra-length settings from Configuration or `M207`/`M208`.
   --
   --  Repeated `G11` commands when not currently retracted are safely ignored.

   procedure Inch_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G20");
   --  Switch motion G-code coordinates and feedrates to **inches** (and cubic inches for E in volumetric mode). Only
   --  affects motion commands; configuration values and non-motion commands remain in their own units.

   procedure Millimeter_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G21");
   --  Switch motion G-code coordinates and feedrates to **millimetres** (and cubic millimetres for E in volumetric
   --  mode). Standard mode for 3D-printing slicers.

   procedure Save_Current_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Integer_Or_No_Value
      --  Memory slot number to save into (for example, `G60 S1`). Bare `S` (`G60 S`) saves to slot `0`.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Save the current physical XYZ position and logical E position into a numbered memory slot so you can return to
   --  it later with `G61` or `G60 Q`.
   --
   --  Any active `G10` firmware-retraction Z hop is subtracted from the saved Z so restoring later brings the nozzle
   --  back to the true print height.

   procedure Delete_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Integer_Or_No_Value
      --  Memory slot number to clear (for example, `G60 D1`), or bare `D` (`G60 D`) to clear every slot.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Delete one saved position slot (`G60 D<slot>`) or clear all saved positions (`G60 D`).

   procedure Move_To_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Q        : Gcode_Integer_Or_No_Value;
      --  Memory slot number to restore (for example, `G60 Q1`). Bare `Q` (`G60 Q`) restores slot `0`.
      F        : Gcode_Optional_Float;
      --  Optional move speed in current units per minute.
      X        : Gcode_Optional_Float_Or_No_Value;
      --  Restore X with an optional offset in current units (`X` alone = `0` offset).
      Y        : Gcode_Optional_Float_Or_No_Value;
      --  Restore Y with an optional offset in current units (`Y` alone = `0` offset).
      Z        : Gcode_Optional_Float_Or_No_Value;
      --  Restore Z with an optional offset in current units (`Z` alone = `0` offset).
      E        : Gcode_Optional_Float_Or_No_Value
      --  Restore logical E with an optional offset in current units (cubic units in volumetric mode; `E` alone = `0`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Move back to a position previously saved with `G60 S` (behaves identically to `G61`).

   procedure Report_Stored_Positions
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Print all currently saved position slots to the log, in the current units (with `E` in cubic units if volumetric
   --  mode is active).

   procedure Return_To_Saved_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Optional move speed in current units per minute.
      S        : Gcode_Optional_Integer_Or_No_Value;
      --  Memory slot number to restore (for example, `G61 S1`). Omitted or bare `S` uses slot `0`.
      X        : Gcode_Optional_Float_Or_No_Value;
      --  Restore X with an optional offset in current units (`X` alone = `0` offset).
      Y        : Gcode_Optional_Float_Or_No_Value;
      --  Restore Y with an optional offset in current units (`Y` alone = `0` offset).
      Z        : Gcode_Optional_Float_Or_No_Value;
      --  Restore Z with an optional offset in current units (`Z` alone = `0` offset).
      E        : Gcode_Optional_Float_Or_No_Value
      --  Restore logical E with an optional offset in current units (cubic units in volumetric mode; `E` alone = `0`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G61");
   --  Return to a position previously saved with `G60 S` (for example, `G61 S0 X Y` to restore only X and Y).
   --
   --  If no axis letters are given, all axes are restored; if any axis letters are given, only those axes are
   --  restored. X, Y, and Z move back to their saved physical coordinates (unaffected by `G92` offsets added after
   --  `G60`), and any currently active `G10` Z hop is added to Z so a later `G11` lands on the saved height.
   --
   --  Restoring `E` updates the logical E coordinate without spinning the extruder motor, so subsequent absolute `E`
   --  moves continue cleanly from the saved E value.

   procedure Absolute_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G90");
   --  Interpret `X`, `Y`, `Z`, and `E` coordinates as **absolute** positions measured from the origin (for example,
   --  `G1 X50` always moves to `X = 50`). Also clears any `M82`/`M83` override on E.

   --  TODO: Add a concise diagram illustrating Absolute (G90) vs Relative (G91) positioning, independent E mode
   --  (M82/M83), and how G92 shifts the logical coordinate origin without moving the toolhead.

   procedure Relative_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G91");
   --  Interpret `X`, `Y`, `Z`, and `E` coordinates as **relative** distances from the current position (for example,
   --  `G1 Z10` moves Z up by 10 units from wherever it is). Also clears any `M82`/`M83` override on E.

   procedure Set_Virtual_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  New logical X coordinate for the current position, in current units.
      Y        : Gcode_Optional_Float;
      --  New logical Y coordinate for the current position, in current units.
      Z        : Gcode_Optional_Float;
      --  New logical Z coordinate for the current position, in current units.
      E        : Gcode_Optional_Float
      --  New logical E coordinate for the current position, in current units (cubic units in volumetric mode).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G92");
   --  Redefine the printer's current logical coordinates without moving any motors (most commonly `G92 E0` to zero the
   --  extruder counter between layers or after a purge line).
   --
   --  To preserve full numerical precision during very long prints, a motion command that starts while the machine is
   --  stopped first shifts the internal E counter back to `0` if it is 1 m or more from zero in either direction,
   --  absorbing the difference into the `G92` E offset, so logical E does not change. A move that would take it more
   --  than 500 m from zero stops to do the same. This only happens while `Workspace Bounds` leaves E unbounded (the
   --  default), and a shift that cannot be queued at once waits for a later stop.

   procedure E_Axis_Absolute
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M82");
   --  Set the extruder (`E`) to **absolute** positioning independently of X, Y, and Z. Stays active until `G90`,
   --  `G91`, or `M83` is run.

   procedure E_Axis_Relative
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M83");
   --  Set the extruder (`E`) to **relative** positioning independently of X, Y, and Z (common in modern slicers,
   --  paired with `G90` for XYZ). Stays active until `G90`, `G91`, or `M82` is run.

   procedure Volumetric_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Optional_Float_Or_No_Value;
      --  Filament diameter in current linear units (for example, `M200 D1.75`). Positive `D` turns volumetric mode on;
      --  `D0` or bare `D` turns volumetric mode off while keeping the stored diameter.
      S        : Gcode_Optional_Integer_Or_No_Value;
      --  Explicitly turn volumetric mode on (`S1` or bare `S`) or off (`S0`). Overrides positive `D`, while `D0`
      --  always turns volumetric mode off.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M200");
   --  Enable, disable, configure, or report **volumetric extrusion** (where `E` values represent filament volume in
   --  mm³/in³ instead of filament length).
   --
   --  Calling `M200` with neither `D` nor `S` prints the current volumetric mode and filament diameter to the log.
   --  Prunt converts E volumes to filament length using the configured diameter and `M221` flow scale. Changes can be
   --  saved with `M500`.

   procedure Retraction_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Retraction speed in current units per minute (for example, `F2700` for 45 mm/s).
      S        : Gcode_Optional_Float;
      --  Filament length to retract on `G10`, in current linear units (for example, `S0.8`).
      Z        : Gcode_Optional_Float
      --  Optional Z-hop lift height on `G10`, in current linear units (for example, `Z0.4`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M207");
   --  Configure or report firmware retraction settings used by `G10` (for example, `M207 S0.8 F2700 Z0.4`).
   --
   --  Calling `M207` with no parameters prints the current settings to the log. Only parameters you specify are
   --  changed. Changes can be saved with `M500`. A value outside the range that the configuration allows is rejected,
   --  and then no setting is changed.

   procedure Recover_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Deretraction speed in current units per minute (for example, `F1800` for 30 mm/s).
      S        : Gcode_Optional_Float
      --  Extra filament length added on top of the retracted distance during `G11`, in current linear units (can be
      --  negative to recover less).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M208");
   --  Configure or report firmware recovery (deretraction) settings used by `G11` (for example, `M208 S0 F1800`).
   --
   --  Calling `M208` with no parameters prints the current settings to the log. Only parameters you specify are
   --  changed. Changes can be saved with `M500`. A value outside the range that the configuration allows is rejected,
   --  and then no setting is changed.

   procedure Set_Auto_Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer
      --  `S1` (or `1`–`999`) to enable automatic retract detection, `S0` to disable, or omit to report current state.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M209");
   --  Enable, disable, or report **automatic firmware retraction** (converting ordinary slicer E-only retract and
   --  unretract moves between `Auto Retract Min Length` and `Auto Retract Max Length` into `G10`/`G11` firmware
   --  retractions).
   --
   --  Calling `M209` with no parameters prints the current state to the log. Not saved by `M500`.

   procedure Set_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Speed multiplier as a percentage (for example, `M220 S100` for normal speed, `S50` for half speed, `S150` for
      --  150%).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Scale the feedrate of upcoming `G0`, `G1`, `G2` and `G3` moves, and of `G61` moves without `F`, by a percentage
   --  (for example, `M220 S80` to slow down to 80%). A `G0` without `F` still moves at the maximum speed unless
   --  `Replace G0 With G1` is enabled, in which case it uses the stored feedrate scaled like `G1`. Firmware retraction
   --  (`G10`, `G11` and automatic retraction) keeps its own feedrates.
   --
   --  Machine kinematic limits are still respected. Not saved by `M500`.

   procedure Backup_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      B        : Gcode_No_Value
      --  Flag with no value (`M220 B`) that saves the current feedrate percentage into the backup slot.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Save the current feedrate percentage so you can temporarily change speed and later restore it with `M220 R`.

   procedure Restore_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Gcode_No_Value
      --  Flag with no value (`M220 R`) that restores the feedrate percentage previously saved by `M220 B`.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Restore the feedrate percentage previously saved with `M220 B`.

   procedure Report_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Print the current feedrate override percentage to the log.

   procedure Set_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  Extrusion multiplier as a percentage (for example, `M221 S100` for normal flow, `S95` for 95%).
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M221");
   --  Scale the extrusion amount of all upcoming moves by a percentage (for example, `M221 S95` to reduce flow by 5%).
   --
   --  Applies to future E displacements without shifting the logical E coordinate. Not saved by `M500`.

   procedure Report_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M221");
   --  Print the current extrusion flow override percentage to the log.

   procedure Wait_For_Motion (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M400");
   --  Wait until all queued moves have physically finished and the printer has come to a complete stop.
   --
   --  Provided mainly for compatibility with Marlin G-code (`G4 S0` has the same effect). Prunt already executes
   --  non-motion commands in strict G-code order, so `M400` is normally not needed for synchronization.

   type Motion_Estimation_State is new Estimation_State with record
      Config           : User_Config;
      State            : Motion_State;
      Stored_Positions : Saved_Position_Array;
   end record;
   --  The planned state, saved positions and configuration that later commands read. M500 can change the
   --  configuration at runtime.

   protected type Module_Instance is new My_Modules.Module_Instance
   and Pause_Handler
   and Planner_State_Handler
   and Config_Save_Preparer
   and Cancellation_Handler
   and Estimation_State_Handler with
      procedure Initialize
        (Config_In         : User_Config;
         Config_Data_In    : Prunt.Config.Config_Data;
         Status_Emitter_In : Status_Manager.Status_Emitter);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      procedure Handle_Pause (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class);

      overriding
      procedure Handle_Resume (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class);

      overriding
      procedure Catch_Up_Planner_State (Executed_Corner_ID : Planner_Corner_ID);

      overriding
      procedure Prepare_Config_For_Save;

      overriding
      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position);

      overriding
      function Capture_Estimation_State return Estimation_State'Class;

      overriding
      procedure Restore_Estimation_State (State : Estimation_State'Class; Planner : Planner_Interface'Class);

      procedure Execute_Linear_Move
        (Planner : Planner_Interface'Class;
         X       : Gcode_Optional_Float;
         Y       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float;
         E       : Gcode_Optional_Float;
         F       : Gcode_Optional_Float;
         Rapid   : Boolean);
      --  Rapid is True for G0, which moves at the maximum feedrate if F is not given and does not store F, unless
      --  Replace_G0_With_G1 is set. The move is then a G1.

      procedure Execute_Jog
        (Planner : Planner_Interface'Class; Axis : Axis_Name; Distance : Length; Feedrate : Velocity);
      --  See Jog.

      procedure Execute_Arc_Move
        (Planner     : Planner_Interface'Class;
         X           : Gcode_Optional_Float;
         Y           : Gcode_Optional_Float;
         Z           : Gcode_Optional_Float;
         E           : Gcode_Optional_Float;
         F           : Gcode_Optional_Float;
         Clockwise   : Boolean;
         Offset_Form : Boolean;
         I           : Gcode_Optional_Float := (Present => False);
         J           : Gcode_Optional_Float := (Present => False);
         R           : Dimensionless := 0.0);

      procedure Rebase_E_At_Stop (Planner : Planner_Interface'Class; Rebased : out Boolean);
      --  If E rebasing is allowed, the next move starts from a stop and the E coordinate is at least
      --  E_Rebase_Threshold from zero, reset the coordinate to zero, keeping its logical E position, and set
      --  Rebased. Motion commands call this once they have checked their arguments, before they change any state or
      --  queue anything, so a rejected command leaves E alone and the reset happens while the machine is stopped. A
      --  command that this rebases then starts again from the reset position. The reset is skipped when the pending
      --  state queue is full, since a later stop can do it instead.

      procedure Execute_Retract (Planner : Planner_Interface'Class; S : Gcode_Optional_Integer);

      procedure Execute_Recover (Planner : Planner_Interface'Class);

      procedure Set_Inch_Units (Planner : Planner_Interface'Class);

      procedure Set_Millimeter_Units (Planner : Planner_Interface'Class);

      procedure Execute_Save_Current_Position (Planner : Planner_Interface'Class; S : Gcode_Integer_Or_No_Value);

      procedure Execute_Delete_Stored_Position (Planner : Planner_Interface'Class; D : Gcode_Integer_Or_No_Value);

      procedure Execute_Return_To_Saved_Position
        (Planner : Planner_Interface'Class;
         F       : Gcode_Optional_Float;
         S       : Gcode_Optional_Integer_Or_No_Value;
         X       : Gcode_Optional_Float_Or_No_Value;
         Y       : Gcode_Optional_Float_Or_No_Value;
         Z       : Gcode_Optional_Float_Or_No_Value;
         E       : Gcode_Optional_Float_Or_No_Value);

      procedure Set_Absolute_Positioning (Planner : Planner_Interface'Class);

      procedure Set_Relative_Positioning (Planner : Planner_Interface'Class);

      procedure Set_Virtual_Position_State
        (Planner : Planner_Interface'Class;
         X       : Gcode_Optional_Float;
         Y       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float;
         E       : Gcode_Optional_Float);

      procedure Set_E_Axis_Absolute (Planner : Planner_Interface'Class);

      procedure Set_E_Axis_Relative (Planner : Planner_Interface'Class);

      procedure Apply_Volumetric_Settings
        (Planner : Planner_Interface'Class;
         D       : Gcode_Optional_Float_Or_No_Value;
         S       : Gcode_Optional_Integer_Or_No_Value);

      function Volumetric_Settings_Report return Virtual_String;

      procedure Apply_Retraction_Settings
        (Planner : Planner_Interface'Class;
         F       : Gcode_Optional_Float;
         S       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float);

      procedure Apply_Recover_Settings
        (Planner : Planner_Interface'Class; F : Gcode_Optional_Float; S : Gcode_Optional_Float);

      procedure Set_Auto_Retract_State (Planner : Planner_Interface'Class; S : Gcode_Arguments.Argument_Integer);

      procedure Apply_Set_Feedrate_Percentage (Planner : Planner_Interface'Class; S : Dimensionless);

      procedure Apply_Backup_Feedrate_Percentage (Planner : Planner_Interface'Class);

      procedure Apply_Restore_Feedrate_Percentage (Planner : Planner_Interface'Class);

      procedure Apply_Set_Flow_Percentage (Planner : Planner_Interface'Class; S : Dimensionless);

      function Stored_Positions_Report return Virtual_String;

      function Retraction_Settings_Report return Virtual_String;

      function Recover_Settings_Report return Virtual_String;

      function Auto_Retract_Report return Virtual_String;

      function Feedrate_Scale_Report return Virtual_String;

      function Flow_Scale_Report return Virtual_String;
   private
      procedure Keep_Logical_E (Planner : Planner_Interface'Class; Previous : Motion_State);
      --  Call after changing E_Multiplier (Planned_State) from E_Multiplier (Previous), where Previous is
      --  Planned_State as it was before the change. Move Planned_State's E reference point to where the last queued
      --  move ends, with the logical E that Previous gives there, so that the logical E position there does not
      --  change. The reference point is left alone if E_Multiplier did not change, or if the move ends at it.

      procedure Rebase_E (Planner : Planner_Interface'Class; Current : in out Position);
      --  Queue a reset of Current's E coordinate to zero, which stops the machine there, move Planned_State's E
      --  reference point to the reset, with the logical E of Current at physical E zero, and queue Planned_State, so
      --  the reference point changes at the reset and the logical E position does not change. Reserve a pending
      --  state for it first.

      procedure Add_E_Limited_Corner
        (Planner : Planner_Interface'Class; Current : in out Position; Target : Position; Feedrate : Velocity);
      --  Add_Corner_If_Moved, but queue the move as Plan_E_Rebase plans it, with the resets that keep E within
      --  E_Rebase_Limit. Target is in the E coordinates of Current on entry, and Current ends at Target in the
      --  coordinates after the resets. Reserve a pending state for each planned reset and plan the move before
      --  changing state for it.

      procedure Add_E_Limited_Helix
        (Planner   : Planner_Interface'Class;
         Current   : in out Position;
         Target    : Position;
         Center    : Position;
         Clockwise : Boolean;
         Feedrate  : Velocity);
      --  Add_E_Limited_Corner for a helix about Center. A split helix is queued as pieces of the arc the planner
      --  would execute, from Helix_Piece_End, or as pieces of its chord if Helix_Split_Keeps_Sweep rejects the pieces
      --  of the arc. A helix that the planner would execute as a line is queued as that line with
      --  Add_E_Limited_Corner, split or not, as Validate_Homed_For_Helix expects. Validate each piece before changing
      --  state for the move.

      procedure Ensure_Can_Queue_Planned_State
        (Planner : Planner_Interface'Class; Pending_Snapshots : Pending_Snapshot_Count := 1);
      --  Use before touching planner state or module state other than Planned_State when the command may later queue
      --  Planned_State. Pending_Snapshots counts the snapshots of state other than the feedrate, and one feedrate
      --  change is always allowed for. If either pending queue is full, this restores Planned_State to
      --  Last_Queued_State before raising Gcode_Temporarily_Rejected_Error. Empty queues always have room for the
      --  command, so it fits once the planner executes the corners that the queued changes wait for.

      procedure Maybe_Queue_Planned_State (Planner : Planner_Interface'Class);
      --  Queue the changes from Last_Queued_State to Planned_State: a new feedrate in Pending_Feedrates and any other
      --  change as a snapshot in Pending_States. If a queue that a change needs is full, this restores Planned_State
      --  to Last_Queued_State before raising Gcode_Temporarily_Rejected_Error, having queued neither. Callers relying
      --  on this rollback must only have changed Planned_State since the last successfully queued state.

      procedure Queue_Stored_Position_Update
        (Planner : Planner_Interface'Class; Update : Stored_Position_Update_Event);
      --  Apply Update to Planned_Stored_Positions and queue it for the committed array. If the pending update queue is
      --  full, Planned_Stored_Positions is left unchanged and Gcode_Temporarily_Rejected_Error is raised.

      procedure Number_Setting_Change (Setting : Saved_Motion_Setting);
      --  Give a G-code change to Setting in Planned_State the next change number.

      Last_Setting_Change             : Setting_Change_Number := 0;
      Saved_Setting_Changes           : Setting_Change_Numbers := [others => 0];
      --  Committed_State.Setting_Changes when M500 last saved each setting.
      Planned_State                   : Motion_State;
      Last_Queued_State               : Motion_State;
      Committed_State                 : Motion_State;
      Planned_Stored_Positions        : Saved_Position_Array := [others => <>];
      Committed_Stored_Positions      : Saved_Position_Array := [others => <>];
      Committed_Corner_ID             : Planner_Corner_ID := 0;
      Pending_States                  : Pending_State_Queues.Queue;
      --  Committing a snapshot keeps the committed feedrate, which only Pending_Feedrates changes, so the two queues
      --  can be caught up separately.
      Pending_Feedrates               : Pending_Feedrate_Queue;
      Pending_Stored_Position_Updates : Pending_Stored_Position_Update_Queues.Queue;
      Config                          : User_Config;
      Config_Data                     : Prunt.Config.Config_Data;
      Status_Emitter                  : Status_Manager.Status_Emitter;
      Status_Setters                  : Motion_Status_Setters;
   end Module_Instance;

end Prunt.Default_Modules.Motion;
