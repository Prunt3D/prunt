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
private with System.Storage_Elements;

generic
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   with package Kinematics_Module is new Default_Modules.Kinematics (<>);
   Pending_State_Queue_Length : Motion_Planner.Max_Corners_Type;
package Prunt.Default_Modules.Motion is

   type Module is new My_Modules.Module with null record;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class;
   --  Return the configuration schema.

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   type Module_Instance (<>) is synchronized
     new My_Modules.Module_Instance
     and Pause_Handler
     and Planner_State_Handler
     and Config_Save_Preparer
     and Cancellation_Handler
     and Estimation_State_Handler with private;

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
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map;
   --  Return the status schema.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Dispatch a G-code command.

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
   --  by Distance. The G92 offsets do not change, so the logical position moves by Distance too. The checks that G0
   --  makes still apply: homing, workspace bounds, cold extrusion and excessive extrusion. Self_Ref must designate a
   --  Module_Instance of this package.

private

   use type System.Storage_Elements.Storage_Count;

   type User_Config_Pause_Park_Kind is (No_Park_Move, Relative_Park_Move, Absolute_Park_Move)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Out_Of_Bounds_Behavior is (Error_If_Out_Of_Bounds, Clip_To_Bounds)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Z_Kind is (Absolute_Z_Position, Relative_Z_Offset)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Z (Kind : User_Config_Pause_Park_Absolute_Z_Kind := Absolute_Z_Position) is
   record
      --  Select whether absolute park mode uses an absolute Z position or a relative Z movement from the pause
      --  position.

      case Kind is
         when Absolute_Z_Position =>
            Z_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Absolute Z position to move to while paused.

            Avoid_Lowering_Z : Boolean := True;
            --  If the absolute Z target is below the pause Z position, leave Z at the pause position instead of
            --  lowering it.

         when Relative_Z_Offset =>
            Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
            --  Relative Z movement from the pause position.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Relative_Park_Move is record
      Out_Of_Bounds_Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior := Clip_To_Bounds;
      --  Select what happens if applying the relative pause offsets would place any axis outside the configured
      --  position limits.

      X_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative X movement from the pause position.

      Y_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative Y movement from the pause position.

      Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative Z movement from the pause position.

      E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative E movement from the pause position. The return to the pause position moves E back by the same
      --  amount. If the extrusion-only limit is enabled, the size of this offset must not exceed its maximum length.

      Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Feedrate used for the pause park move.

      Return_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Feedrate used to return to the pause position before resuming.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park_Absolute_Park_Move is record
      Out_Of_Bounds_Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior := Clip_To_Bounds;
      --  Select what happens if the runtime-dependent parts of the pause position would place any axis outside the
      --  configured position limits.

      X_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Absolute X position to move to while paused.

      Y_Position : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Absolute Y position to move to while paused.

      Z_Target : User_Config_Pause_Park_Absolute_Z := (others => <>);
      --  Z movement to perform while paused.

      E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Relative E movement from the pause position. The return to the pause position moves E back by the same
      --  amount. If the extrusion-only limit is enabled, the size of this offset must not exceed its maximum length.

      Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Feedrate used for the pause park move.

      Return_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 10.0 * mm / s;
      --  Feedrate used to return to the pause position before resuming.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Pause_Park (Kind : User_Config_Pause_Park_Kind := No_Park_Move) is record
      --  Configure the optional movement performed when the printer is paused. X, Y and Z only move if all three are
      --  homed and their motors are on. E only moves if its motor is on and no heater with cold extrusion prevention
      --  is below its minimum temperature. An axis that does not move stays where it is.

      case Kind is
         when No_Park_Move =>
            --  Do not move the toolhead while paused.
            null;

         when Relative_Park_Move =>
            Relative_Park_Move : User_Config_Pause_Park_Relative_Park_Move := (others => <>);
            --  Relative movement to perform while paused.

         when Absolute_Park_Move =>
            Absolute_Park_Move : User_Config_Pause_Park_Absolute_Park_Move := (others => <>);
            --  Absolute movement to perform while paused.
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
      --  Limit positive extrusion per move when there is no XY travel, including moves that only change Z and E.
      --  Retractions are unrestricted. The limit uses physical E movement after volume conversion and flow scaling.

      case Kind is
         when Disabled =>
            null;

         when Enabled =>
            Maximum_Length : Length range 0.0 * mm .. 1.0E100 * mm := 50.0 * mm;
            --  Maximum positive E movement without XY travel. Zero prevents all such extrusion.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Extrusion_Ratio_Limit (Kind : User_Config_Extrusion_Limit_Kind := Disabled) is record
      --  Limit positive extrusion relative to XY travel. Retractions are unrestricted. Z movement does not count
      --  towards XY travel. Arcs use their XY arc length, and extrusion uses physical E movement after volume
      --  conversion and flow scaling.

      case Kind is
         when Disabled =>
            null;

         when Enabled =>
            Maximum_Ratio : Dimensionless range 0.0 .. 1.0E100 := 1.0;
            --  Maximum mm of positive E movement per mm of XY travel. Moves without XY travel use the separate
            --  extrusion-only limit.
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Excessive_Extrusion_Prevention is record
      Extrusion_Only : User_Config_Extrusion_Only_Limit := (others => <>);
      --  Optional limit for extrusion without XY travel, including firmware recovery. The pause park E offset is
      --  checked against it when the configuration is loaded, since the park or the return from it extrudes the size
      --  of the offset.

      Extrusion_To_XY_Ratio : User_Config_Extrusion_Ratio_Limit := (others => <>);
      --  Optional limit for extrusion during XY travel.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Motion_Gcode is record
      --  This section contains settings which impact G-code commands contained within the motion module.

      Replace_G0_With_G1 : Boolean := False;
      --  If set, replace all `G0` commands with `G1` during execution.
      --
      --  `G0` and `G1` are both commands for linear movement. Technically, `G0` is for rapid, non-printing moves,
      --  while `G1` is for controlled, printing moves. Some 3D printer firmwares treat `G0` and `G1` identically,
      --  using the same feedrate for both. Other firmwares, including Prunt by default, use the maximum possible speed
      --  for `G0` moves.
      --
      --  If your slicer generates G-code that assumes `G0` moves will be performed at the same speed as `G1` moves,
      --  you should enable this setting.
      --
      --  Note that this setting only affects the movement speed. Laser-based tools will always be disabled during `G0`
      --  moves regardless of this setting.

      Default_G1_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 0.1 * mm / s;
      --  Sets the default feedrate to use for `G1` before a `G1` command is executed with an `F` parameter.

      Default_Units : Linear_Units_Mode := Millimeter_Units_Mode;
      --  Sets the input unit mode used before a `G20` or `G21` command is executed.

      Default_Positioning : Positioning_Mode := Absolute_Positioning_Mode;
      --  Sets the XYZ positioning mode used before a `G90` or `G91` command is executed.

      Default_E_Positioning : E_Positioning_Mode := Follow_XYZ_Positioning_Mode;
      --  Sets the E-axis positioning mode used before a `G90`, `G91`, `M82`, or `M83` command is executed.

      Default_G92_X_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial logical X offset applied before a `G92` command is executed.

      Default_G92_Y_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial logical Y offset applied before a `G92` command is executed.

      Default_G92_Z_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial logical Z offset applied before a `G92` command is executed.

      Default_G92_E_Offset : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Initial logical E offset applied before a `G92` command is executed. In volumetric mode, the numeric value
      --  represents cubic millimeters.

      Default_Auto_Retract_Enabled : Boolean := False;
      --  Sets whether automatic retract detection is enabled before an `M209` command is executed.

      Default_Feedrate_Scale : Dimensionless range 1.0E-100 .. 1.0E100 := 1.0;
      --  Sets the initial feedrate scale used before an `M220` command is executed. A value of 1.0 means 100%.

      Default_Flow_Scale : Dimensionless range 1.0E-100 .. 1.0E100 := 1.0;
      --  Sets the initial E-axis flow scale used before an `M221` command is executed. A value of 1.0 means 100%.

      Default_Volumetric_Enabled : Boolean := False;
      --  Interpret E coordinates as volumes before an `M200` command is executed. Volumes use cubic millimeters
      --  with `G21` and cubic inches with `G20`. Firmware retract settings remain lengths.

      Default_Filament_Diameter : Length range 1.0E-100 * mm .. 1.0E100 * mm := 1.75 * mm;
      --  Filament diameter used to convert E volumes to filament lengths. Saved by `M500`, together with whether
      --  volumetric extrusion is enabled.

      Firmware_Retract_Length : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Default length used by `G10` firmware retract moves.

      Firmware_Retract_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 45.0 * mm / s;
      --  Default feedrate used by `G10` firmware retract moves.

      Firmware_Retract_Z_Lift : Length range 0.0 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Default Z lift used by `G10`.

      Firmware_Recover_Extra_Length : Length range -1.0E100 * mm .. 1.0E100 * mm := 0.0 * mm;
      --  Default additional length recovered by `G11` after restoring the firmware retract length. This is added to
      --  the retract distance. A negative value will cause the recovery distance to be shorter than the retraction
      --  distance.

      Firmware_Recover_Feedrate : Velocity range 1.0E-100 * mm / s .. 1.0E100 * mm / s := 8.0 * mm / s;
      --  Default feedrate used by `G11` firmware recover moves.

      Auto_Retract_Min_Length : Length range 0.0 * mm .. 1.0E100 * mm := 0.1 * mm;
      --  Minimum E-only move length converted to firmware retract/recover when `M209` is enabled. Volumetric E moves
      --  use their equivalent filament length before flow scaling.

      Auto_Retract_Max_Length : Length range 0.0 * mm .. 1.0E100 * mm := 10.0 * mm;
      --  Maximum E-only move length converted to firmware retract/recover when `M209` is enabled. Volumetric E moves
      --  use their equivalent filament length before flow scaling.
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

   function Build_Schema return Config.Config_Property_Maps.Map;
   --  Build the configuration schema.

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config;
   --  Convert validated configuration data.

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config);
   --  Store the configuration in Data.

   type Saved_Position is record
      Present : Boolean := False;
      Pos     : Position := [others => 0.0 * mm];
      --  Physical XYZ and logical E.
   end record;

   type Saved_Position_Array is array (Gcode_Arguments.Argument_Integer) of Saved_Position;

   type Motion_State is record
      Feedrate              : Velocity := 0.1 * mm / s;
      Units                 : Linear_Units_Mode := Millimeter_Units_Mode;
      Positioning           : Positioning_Mode := Absolute_Positioning_Mode;
      E_Positioning         : E_Positioning_Mode := Follow_XYZ_Positioning_Mode;
      G92_Offset            : Position_Offset := [others => 0.0 * mm];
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
      Auto_Retract_Enabled  : Boolean := False;
      Is_Retracted          : Boolean := False;
      Current_Z_Hop         : Length := 0.0 * mm;
   end record;

   type Pending_State_Snapshot is record
      Anchor_ID : Planner_Corner_ID := 0;
      State     : Motion_State;
   end record;

   Pending_State_Queue_Storage_Size : constant System.Storage_Elements.Storage_Count :=
     System.Storage_Elements.Storage_Count (Pending_State_Queue_Length)
     * System.Storage_Elements.Storage_Count (Pending_State_Snapshot'Max_Size_In_Storage_Elements);

   package Pending_State_Queues is new
     Prunt.Bounded_Indefinite_Queues
       (Element_Type => Pending_State_Snapshot,
        Storage_Size => Pending_State_Queue_Storage_Size);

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

   Pending_Stored_Position_Update_Queue_Storage_Size : constant System.Storage_Elements.Storage_Count :=
     100 * System.Storage_Elements.Storage_Count (Stored_Position_Update_Event'Max_Size_In_Storage_Elements);

   package Pending_Stored_Position_Update_Queues is new
     Prunt.Bounded_Indefinite_Queues
       (Element_Type => Stored_Position_Update_Event,
        Storage_Size => Pending_Stored_Position_Update_Queue_Storage_Size);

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

   procedure Validate_Homed_If_Moved
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Current, Target : Position);
   --  Raise Gcode_Bad_Inputs_Error if an axis that Target moves away from Current is not homed. Add_Corner raises the
   --  same error, but only once the corners before it are queued, so check every corner of a compound move before
   --  queuing any, as for Validate_Corner_If_Moved.

   E_Rebase_Threshold : constant Length := 1_000.0 * mm;
   --  Once the machine's E coordinate is this far from zero, the next motion command that starts from a stop first
   --  resets it to zero. The E G92 offset takes up the removed E, so the logical E position does not change, and the
   --  machine is already stopped, so the reset adds no stop. Keeping the coordinate small keeps the E arithmetic of
   --  the planner, the shapers and the step generator precise however much filament the machine has extruded.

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

   function Logical_Position_From_Physical
     (Physical_Position : Position; G92_Offset : Position_Offset; Current_Z_Hop : Length) return Position;
   --  Convert a planner-space physical position to logical g-code space.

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

   procedure Rapid_Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X coordinate in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y coordinate in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z coordinate in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E coordinate in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float
      --  Feedrate in current units per minute for this rapid move only.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G0");
   --  Perform a non-print linear move. Axes which are not specified will not move. Moves at the maximum feedrate if
   --  feedrate is not specified.
   --
   --  Prunt contains a setting `Replace G0 with G1` which will replace all `G0` commands with `G1` commands if set.
   --  This emulates the behaviour seen in some other motion controllers, including Marlin. This setting is off by
   --  default.
   --
   --  All specified axes must be homed and the target position must be within the limits defined in the printer
   --  configuration or else an error will be raised.
   --
   --  The `G90`, `G91`, `M82`, and `M83` are used to switch between relative and absolute mode.
   --
   --  The `ABCUVW` parameters are not present as Prunt does not support these axes. The `S` parameter is not present
   --  as laser tools are not yet supported. These parameters are present in Marlin.

   procedure Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X coordinate in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y coordinate in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z coordinate in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E coordinate in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float
      --  Feedrate in current units per minute. Positive values update the stored feedrate immediately.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G1");
   --  Perform a linear move. Axes which are not specified will not move. Moves at the same feedrate as the last `G1`
   --  command if feedrate is not specified.
   --
   --  All specified axes must be homed and the target position must be within the limits defined in the printer
   --  configuration or else an error will be raised.
   --
   --  The `G90`, `G91`, `M82`, and `M83` are used to switch between relative and absolute mode.
   --
   --  The `ABCUVW` parameters are not present as Prunt does not support these axes. The `S` parameter is not present
   --  as laser tools are not yet supported. These parameters are present in Marlin.

   procedure Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X endpoint in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y endpoint in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z endpoint in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E endpoint in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Feedrate in current units per minute.
      I        : Gcode_Optional_Float;
      --  Optional X offset from the starting point to the arc center, in the current units.
      J        : Gcode_Optional_Float
      --  Optional Y offset from the starting point to the arc center, in the current units.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G2");
   --  Perform a clockwise circular or helical move in the XY plane. Axes whose endpoints are omitted do not move, and
   --  the stored feedrate is used when F is omitted.
   --
   --  I and J are center offsets from the starting XY position in the current units and remain relative in absolute
   --  positioning mode. An omitted component is zero. At least one must be supplied and their combined offset must be
   --  nonzero. Violating either requirement raises an error before motion is queued or the stored feedrate is changed.
   --
   --  If the resolved endpoint XY equals the starting XY, including when X and Y are both omitted, the command makes
   --  one full revolution. Any Z or E change is interpolated over that full helix.
   --
   --  A distinct endpoint at the center, or exactly on the same radial ray from the center as the start, has no
   --  angular travel and is queued as one linear move to the exact XYZE endpoint.
   --
   --  Every other endpoint selects the arc's finishing angle. A start/end radius difference of at most 1.0E-6 mm is
   --  accepted as circular. For a larger difference, Prunt first follows the starting-radius helix to the requested
   --  finishing angle, then adds a radial line to the exact endpoint. An endpoint on the opposite radial ray therefore
   --  produces a 180-degree arc, followed by a radial correction when its radius differs. Z and E reach their final
   --  values during the helix and remain fixed during the correction.
   --
   --  TODO: Document handling of out-of-bounds conditions.

   procedure Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X endpoint in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y endpoint in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z endpoint in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E endpoint in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Feedrate in current units per minute.
      R        : Dimensionless
      --  Signed radius in the current units. Positive values select the minor arc; negative values select the major
      --  arc.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G2");
   --  Perform a clockwise circular or helical move in the XY plane. Axes whose endpoints are omitted do not move, and
   --  the stored feedrate is used when F is omitted.
   --
   --  R must be nonzero, at least one of X and Y must be supplied, and the resolved XY endpoint must differ from the
   --  start. Violating any of these requirements raises an error before motion is queued or the stored feedrate is
   --  changed. The distinct-XY requirement applies even when the command contains a Z or E change, so radius form
   --  cannot produce a full circle or a pure Z/E move.
   --
   --  When the absolute value of R exceeds half the endpoint chord, positive R selects the minor arc and negative R
   --  selects the major arc. When it is no greater than half the chord, Prunt uses the chord midpoint and an effective
   --  radius of half the chord, producing a semicircle. R's sign has no effect in that case.
   --
   --  TODO: Document handling of out-of-bounds conditions.

   procedure Counter_Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X endpoint in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y endpoint in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z endpoint in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E endpoint in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Feedrate in current units per minute. A positive value updates the stored feedrate when the command is
      --  accepted.
      I        : Gcode_Optional_Float;
      --  Optional X offset from the starting point to the arc center, in the current units.
      J        : Gcode_Optional_Float
      --  Optional Y offset from the starting point to the arc center, in the current units.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G3");
   --  Perform a counter-clockwise circular or helical move in the XY plane. Axes whose endpoints are omitted do not
   --  move, and the stored feedrate is used when F is omitted.
   --
   --  I and J are center offsets from the starting XY position in the current units and remain relative in absolute
   --  positioning mode. An omitted component is zero. At least one must be supplied and their combined offset must be
   --  nonzero. Violating either requirement raises an error before motion is queued or the stored feedrate is changed.
   --
   --  If the resolved endpoint XY equals the starting XY, including when X and Y are both omitted, the command makes
   --  one full revolution. Any Z or E change is interpolated over that full helix.
   --
   --  A distinct endpoint at the center, or exactly on the same radial ray from the center as the start, has no
   --  angular travel and is queued as one linear move to the exact XYZE endpoint.
   --
   --  Every other endpoint selects the arc's finishing angle. A start/end radius difference of at most 1.0E-6 mm is
   --  accepted as circular. For a larger difference, Prunt first follows the starting-radius helix to the requested
   --  finishing angle, then adds a radial line to the exact endpoint. An endpoint on the opposite radial ray therefore
   --  produces a 180-degree arc, followed by a radial correction when its radius differs. Z and E reach their final
   --  values during the helix and remain fixed during the correction.
   --
   --  TODO: Document handling of out-of-bounds conditions.

   procedure Counter_Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  Absolute or relative X endpoint in the current units.
      Y        : Gcode_Optional_Float;
      --  Absolute or relative Y endpoint in the current units.
      Z        : Gcode_Optional_Float;
      --  Absolute or relative Z endpoint in the current units.
      E        : Gcode_Optional_Float;
      --  Absolute or relative E endpoint in the current units (cubic units in volumetric mode).
      F        : Gcode_Optional_Float;
      --  Feedrate in current units per minute. A positive value updates the stored feedrate when the command is
      --  accepted.
      R        : Dimensionless
      --  Signed radius in the current units. Positive values select the minor arc; negative values select the major
      --  arc.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G3");
   --  Perform a counter-clockwise circular or helical move in the XY plane. Axes whose endpoints are omitted do not
   --  move, and the stored feedrate is used when F is omitted.
   --
   --  R must be nonzero, at least one of X and Y must be supplied, and the resolved XY endpoint must differ from the
   --  start. Violating any of these requirements raises an error before motion is queued or the stored feedrate is
   --  changed. The distinct-XY requirement applies even when the command contains a Z or E change, so radius form
   --  cannot produce a full circle or a pure Z/E move.
   --
   --  When the absolute value of R exceeds half the endpoint chord, positive R selects the minor arc and negative R
   --  selects the major arc. When it is no greater than half the chord, Prunt uses the chord midpoint and an effective
   --  radius of half the chord, producing a semicircle. R's sign has no effect in that case.
   --
   --  TODO: Document handling of out-of-bounds conditions.

   procedure Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer)
   with Annotate => (Prunt_Config, Gcode_Command, "G10");
   --  Perform a retraction move with the values specified by the last `M207` command. Multiple `G10` commands without
   --  a `G11` command between them are ignored.
   --
   --  `S` is accepted for Marlin compatibility, but only omitted or `S0` is supported because Prunt currently has one
   --  extruder and no swap retract.

   procedure Recover
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G11");
   --  Perform a recovery move with the values specified by the last `M207` and `M208` commands. Multiple `G11`
   --  commands without a `G10` command between them are ignored.

   procedure Inch_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G20");
   --  Set motion input units to inches. Only motion-module coordinates and feedrates are affected.

   procedure Millimeter_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G21");
   --  Set motion input units to millimeters. Only motion-module coordinates and feedrates are affected.

   procedure Save_Current_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Integer_Or_No_Value
      --  Slot to save the current position to. Bare `S` uses slot zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Save the current physical `XYZ` position and logical `E` position to a stored-position slot. The saved `Z`
   --  leaves out any active firmware retraction Z hop, so it is the height that `G11` would lower the nozzle to.

   procedure Delete_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Integer_Or_No_Value
      --  Slot to delete, or bare `D` to delete all slots.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Delete one or all stored-position slots.

   procedure Move_To_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Q        : Gcode_Integer_Or_No_Value;
      --  Slot to restore using `G61` behavior. Bare `Q` uses slot zero.
      F        : Gcode_Optional_Float;
      --  Optional restore feedrate in current units per minute.
      X        : Gcode_Optional_Float_Or_No_Value;
      --  Optional X restore offset in current units. Bare `X` means zero offset.
      Y        : Gcode_Optional_Float_Or_No_Value;
      --  Optional Y restore offset in current units. Bare `Y` means zero offset.
      Z        : Gcode_Optional_Float_Or_No_Value;
      --  Optional Z restore offset in current units. Bare `Z` means zero offset.
      E        : Gcode_Optional_Float_Or_No_Value
      --  Optional E restore offset in current units (cubic units in volumetric mode). Bare `E` means zero offset.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Move to a stored position using `G61` behavior.

   procedure Report_Stored_Positions
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G60");
   --  Report all stored positions, with `E` in the current logical units (cubic units in volumetric mode).

   procedure Return_To_Saved_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Optional restore feedrate in current units per minute.
      S        : Gcode_Optional_Integer_Or_No_Value;
      --  Slot to restore. Omitted or bare `S` uses slot zero.
      X        : Gcode_Optional_Float_Or_No_Value;
      --  Optional X restore offset in current units. Bare `X` means zero offset.
      Y        : Gcode_Optional_Float_Or_No_Value;
      --  Optional Y restore offset in current units. Bare `Y` means zero offset.
      Z        : Gcode_Optional_Float_Or_No_Value;
      --  Optional Z restore offset in current units. Bare `Z` means zero offset.
      E        : Gcode_Optional_Float_Or_No_Value
      --  Optional E restore offset in current units (cubic units in volumetric mode). Bare `E` means zero offset.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G61");
   --  Restore a saved position. `XYZ` move to the saved physical position, so `G92` offsets set after `G60` do not
   --  change where they return to. `E` is set to the saved logical position without moving the extruder, so a
   --  following absolute `E` move continues from the `E` coordinate at `G60`. If no axes are specified, all axes are
   --  restored. If axes are specified, only those axes are restored and the others do not move. A restored `Z` has the
   --  firmware retraction Z hop active at `G61` added to it, so a following `G11` lowers the nozzle to the saved `Z`.

   procedure Absolute_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G90");
   --  Use absolute positioning for `XYZ` and `E`, clearing `M82`/`M83` E-axis overrides.

   procedure Relative_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "G91");
   --  Use relative positioning for `XYZ` and `E`, clearing `M82`/`M83` E-axis overrides.

   procedure Set_Virtual_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      --  New logical X coordinate in current units.
      Y        : Gcode_Optional_Float;
      --  New logical Y coordinate in current units.
      Z        : Gcode_Optional_Float;
      --  New logical Z coordinate in current units.
      E        : Gcode_Optional_Float
      --  New logical E coordinate in current units (cubic units in volumetric mode).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "G92");
   --  Set logical g-code position without physical motion.
   --
   --  Prunt also moves the machine's `E` coordinate into the `E` offset by itself: once it is 1 m from zero, the next
   --  motion command that starts from a stop resets it to zero, which leaves the logical `E` position unchanged.

   procedure E_Axis_Absolute
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M82");
   --  Override E axis to absolute positioning until `G90` or `G91`.

   procedure E_Axis_Relative
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M83");
   --  Override E axis to relative positioning until `G90` or `G91`.

   procedure Volumetric_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Optional_Float_Or_No_Value;
      --  Filament diameter in current linear units. A positive diameter enables volumetric extrusion; zero or a
      --  bare D disables it while retaining the configured diameter.
      S        : Gcode_Optional_Integer_Or_No_Value;
      --  Enable with S1 or a bare S, or disable with S0. Overrides a positive D; D0 always disables.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M200");
   --  Set or report volumetric extrusion settings. No D or S reports the current settings. In volumetric mode, E
   --  coordinates specify volumes converted to filament lengths using the diameter and M221 flow scale.
   --
   --  Saved by `M500`.

   procedure Retraction_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Retract feedrate in current units per minute.
      S        : Gcode_Optional_Float;
      --  Firmware retract length in current units.
      Z        : Gcode_Optional_Float
      --  Z lift in current units.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M207");
   --  Set or report firmware retract settings. No arguments reports the current settings.
   --
   --  Saved by `M500`.

   procedure Recover_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      --  Recover feedrate in current units per minute.
      S        : Gcode_Optional_Float
      --  Additional recover length in current units.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M208");
   --  Set or report firmware recover settings. No arguments reports the current settings.
   --
   --  Saved by `M500`.

   procedure Set_Auto_Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer)
   with Annotate => (Prunt_Config, Gcode_Command, "M209");
   --  Set or report automatic retract detection. With `S1` to `S999`, qualifying E-only moves are converted to
   --  firmware retractions. Use `S0` to disable.

   procedure Set_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  New feedrate percentage.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Set feedrate percentage.

   procedure Backup_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      B        : Gcode_No_Value)
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Backup the current feedrate percentage.

   procedure Restore_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Gcode_No_Value)
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Restore the backed-up feedrate percentage.

   procedure Report_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M220");
   --  Report feedrate percentage.

   procedure Set_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      --  New flow percentage for future E deltas.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index. Only zero is supported; omitted selects tool zero.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M221");
   --  Set flow percentage.

   procedure Report_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      T        : Gcode_Arguments.Argument_Integer := 0)
   with Annotate => (Prunt_Config, Gcode_Command, "M221");
   --  Report flow percentage. T selects the extruder; only omitted or T0 is supported.

   procedure Wait_For_Motion (Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M400");
   --  Finish the current motion block and come to a complete stop.
   --
   --  This is mostly provided for compatibility as a zero second pause command will do the same thing. Prunt already
   --  runs commands in the order they appear in files instead of running them out-of-order like other motion planners,
   --  so using this for synchronization is unnecessary.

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
      --  E_Rebase_Threshold from zero, reset the coordinate to zero, move the removed E into the E G92 offset and set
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
      procedure Rebase_E (Planner : Planner_Interface'Class; Current : in out Position);
      --  Queue a reset of Current's E coordinate to zero, which stops the machine there, move the removed E into
      --  Planned_State's E G92 offset and queue Planned_State, so the offset changes at the reset and the logical E
      --  position does not change. Reserve a pending state for it first.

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
      --  would execute, from Helix_Piece_End, or as pieces of a line if the planner would execute the helix as a
      --  line. Validate each piece before changing state for the move.

      procedure Ensure_Can_Queue_Planned_State (Planner : Planner_Interface'Class; Pending_Snapshots : Positive := 1);
      --  Use before touching planner state or module state other than Planned_State when the command may later queue
      --  Planned_State. If the pending state queue is full, this restores Planned_State to Last_Queued_State before
      --  raising Gcode_Temporarily_Rejected_Error.

      procedure Maybe_Queue_Planned_State (Planner : Planner_Interface'Class);
      --  Queue Planned_State if it differs from Last_Queued_State. If the pending state queue is full, this restores
      --  Planned_State to Last_Queued_State before raising Gcode_Temporarily_Rejected_Error. Callers relying on this
      --  rollback must only have changed Planned_State since the last successfully queued state.

      procedure Queue_Stored_Position_Update
        (Planner : Planner_Interface'Class; Update : Stored_Position_Update_Event);
      --  Apply Update to Planned_Stored_Positions and queue it for the committed array. If the pending update queue is
      --  full, Planned_Stored_Positions is left unchanged and Gcode_Temporarily_Rejected_Error is raised.

      Planned_State                   : Motion_State;
      Last_Queued_State               : Motion_State;
      Committed_State                 : Motion_State;
      Planned_Stored_Positions        : Saved_Position_Array := [others => <>];
      Committed_Stored_Positions      : Saved_Position_Array := [others => <>];
      Committed_Corner_ID             : Planner_Corner_ID := 0;
      Pending_States                  : Pending_State_Queues.Queue;
      Pending_Stored_Position_Updates : Pending_Stored_Position_Update_Queues.Queue;
      Config                          : User_Config;
      Config_Data                     : Prunt.Config.Config_Data;
      Status_Emitter                  : Status_Manager.Status_Emitter;
      Status_Setters                  : Motion_Status_Setters;
   end Module_Instance;

end Prunt.Default_Modules.Motion;
