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

with Ada.Numerics;
with Ada.Numerics.Generic_Elementary_Functions;
with Ada.Strings;
with Ada.Strings.Fixed;
with VSS.Characters.Latin;

with Prunt.Default_Modules.Motion.Config_Paths;

package body Prunt.Default_Modules.Motion is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;

   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   use type Gcode_Arguments.Argument_Integer;

   function Build_Schema return Config.Config_Property_Maps.Map is separate;

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config is separate;

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config) is separate;

   Pause_Park_Out_Of_Bounds_Error : exception;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class is
   begin
      return
        Config.Versioned_Config_Schema'
          (Version => 1, Module_Instance_Tag => Module_Instance'Tag, Top_Level_Items => Build_Schema);
   end Config_Schema;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector is separate;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      Parsed_Config                     : constant User_Config := Config_Data_To_User_Config (Config_Data);
      Kinematics_Module_Instance_Ref    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Kinematics_Module.Module_Instance'Tag);
      Kinematics_Module_Instance        : Kinematics_Module.Module_Instance_Interface'Class renames
        Kinematics_Module.Module_Instance_Interface'Class (Kinematics_Module_Instance_Ref.Get.Element.all);
      Config_Saving_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Config_Saving_Module.Module_Instance'Tag);

      procedure Report_If_Absolute_Park_Position_Out_Of_Bounds;
      procedure Report_If_Park_E_Offset_Exceeds_Extrusion_Only_Limit;

      procedure Report_If_Park_E_Offset_Exceeds_Extrusion_Only_Limit is
      begin
         if not Park_E_Offset_Is_Within_Extrusion_Only_Limit (Parsed_Config) then
            Report_Config_Error
              ((if Parsed_Config.Pause_Park.Kind = Relative_Park_Move
                then My_Config_Paths.Root.Pause_Park.Relative_Park_Move.E_Offset
                else My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.E_Offset),
               "The size of this E offset exceeds the extrusion-only maximum length. A positive offset extrudes when "
               & "parking and a negative one extrudes when returning to the pause position.");
         end if;
      end Report_If_Park_E_Offset_Exceeds_Extrusion_Only_Limit;

      procedure Report_If_Absolute_Park_Position_Out_Of_Bounds is
         Params : constant Motion_Planner.Kinematic_Parameters :=
           Kinematics_Module_Instance.Get_Default_Motion_Planner_Configuration.Parameters;

         procedure Check_Interval (Value, Lower, Upper : Length; Path : Config.Config_Path);

         procedure Check_Interval (Value, Lower, Upper : Length; Path : Config.Config_Path) is
         begin
            pragma Annotate (Xcov, Exempt_On, "Configuration validation error reporting.");
            if Value < Lower then
               Report_Config_Error (Path, "This absolute position is below the configured lower position limit.");
            end if;

            if Value > Upper then
               Report_Config_Error (Path, "This absolute position is above the configured upper position limit.");
            end if;
            pragma Annotate (Xcov, Exempt_Off);
         end Check_Interval;
      begin
         if Parsed_Config.Pause_Park.Kind = Absolute_Park_Move then
            declare
               Move : constant User_Config_Pause_Park_Absolute_Park_Move :=
                 Parsed_Config.Pause_Park.Absolute_Park_Move;
            begin
               case Params.Bounds.Kind is
                  when Motion_Planner.Rectangular_Workspace =>
                     Check_Interval
                       (Move.X_Position,
                        Params.Bounds.Lower_X,
                        Params.Bounds.Upper_X,
                        My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.X_Position);
                     Check_Interval
                       (Move.Y_Position,
                        Params.Bounds.Lower_Y,
                        Params.Bounds.Upper_Y,
                        My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.Y_Position);

                  when Motion_Planner.Circular_Workspace    =>
                     declare
                        Pos : Position := [others => 0.0 * mm];
                     begin
                        Pos (X_Axis) := Move.X_Position;
                        Pos (Y_Axis) := Move.Y_Position;
                        if not Motion_Planner.XY_Position_Is_In_Bounds (Pos, Params) then
                           Report_Config_Error
                             (My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.X_Position,
                              "The X/Y park position is outside the configured circular workspace.");
                           Report_Config_Error
                             (My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.Y_Position,
                              "The X/Y park position is outside the configured circular workspace.");
                        end if;
                     end;
               end case;

               if Move.Z_Target.Kind = Absolute_Z_Position then
                  Check_Interval
                    (Move.Z_Target.Z_Position,
                     Params.Bounds.Lower_Z,
                     Params.Bounds.Upper_Z,
                     My_Config_Paths.Root.Pause_Park.Absolute_Park_Move.Z_Target.Z_Position);
               end if;
            end;
         end if;
      end Report_If_Absolute_Park_Position_Out_Of_Bounds;
   begin
      return Result : Module_Instance do
         Report_If_Absolute_Park_Position_Out_Of_Bounds;
         Report_If_Park_E_Offset_Exceeds_Extrusion_Only_Limit;
         Config_Saving_Module.Config_Saver'Class (Config_Saving_Module_Instance_Ref.Get.Element.all)
           .Register_For_Saving (Config_Data);
         Result.Initialize (Parsed_Config, Config_Data, Status_Emitter);
      end return;
   end Initialize;

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map is
      pragma Unreferenced (This);
   begin
      return
        ["G92 offset"       =>
           [for A in Axis_Name use Conversions.To_Virtual_String (A'Image) =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "G92 offset of axis " & Conversions.To_Virtual_String (A'Image),
               Condition   => "")],
         "Modal state"      =>
           ["Units"         =>
              (Kind        => Status_Manager.String_Kind,
               Unit        => "",
               Description => "Current G20/G21 motion input unit mode.",
               Condition   => ""),
            "Positioning"   =>
              (Kind        => Status_Manager.String_Kind,
               Unit        => "",
               Description => "Current G90/G91 XYZ positioning mode.",
               Condition   => ""),
            "E positioning" =>
              (Kind        => Status_Manager.String_Kind,
               Unit        => "",
               Description => "Current E-axis positioning mode.",
               Condition   => "")],
         "Feedrate"         =>
           ["Stored feedrate"       =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm/s",
               Description => "Feedrate used by G1 moves without an F parameter.",
               Condition   => ""),
            "Feedrate scale"        =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "×",
               Description => "Scale applied to newly planned feedrates by M220.",
               Condition   => ""),
            "Backup feedrate scale" =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "×",
               Description => "Feedrate scale saved by M220 B.",
               Condition   => ""),
            "Effective feedrate"    =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm/s",
               Description => "Stored feedrate after applying the feedrate scale.",
               Condition   => "")],
         "Flow"             =>
           ["Flow scale"         =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "×",
               Description => "Scale applied to newly planned E-axis movement by M221.",
               Condition   => ""),
            "Volumetric enabled" =>
              (Kind        => Status_Manager.Boolean_Kind,
               Unit        => "",
               Description => "Whether volumetric extrusion is enabled.",
               Condition   => ""),
            "Filament diameter"  =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "Filament diameter used to convert E volumes to filament lengths.",
               Condition   => "")],
         "Firmware retract" =>
           ["Retract length"       =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "Current G10 firmware retract length.",
               Condition   => ""),
            "Retract feedrate"     =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm/s",
               Description => "Current G10 firmware retract feedrate.",
               Condition   => ""),
            "Retract Z lift"       =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "Current G10 firmware retract Z lift.",
               Condition   => ""),
            "Recover extra length" =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "Current G11 firmware recover extra length.",
               Condition   => ""),
            "Recover feedrate"     =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm/s",
               Description => "Current G11 firmware recover feedrate.",
               Condition   => ""),
            "Auto retract enabled" =>
              (Kind        => Status_Manager.Boolean_Kind,
               Unit        => "",
               Description => "True if M209 automatic retract detection is enabled.",
               Condition   => ""),
            "Is retracted"         =>
              (Kind        => Status_Manager.Boolean_Kind,
               Unit        => "",
               Description => "True if the firmware retract state is currently retracted.",
               Condition   => ""),
            "Current Z hop"        =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "mm",
               Description => "Current firmware retract Z hop offset.",
               Condition   => "")]];
   end Status_Schema;

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier) is separate;

   procedure Add_Corner_If_Moved
     (Planner       : Prunt.Module_Types.Planner_Interface'Class;
      Current       : in out Position;
      Target        : Position;
      Feedrate      : Velocity;
      Ignore_Bounds : Boolean := False) is
   begin
      if Target /= Current then
         Planner.Add_Corner (Pos => Target, Feedrate => Feedrate, Ignore_Bounds => Ignore_Bounds);
         Current := Target;
      end if;
   end Add_Corner_If_Moved;

   procedure Validate_Position (Pos : Position; Params : Motion_Planner.Kinematic_Parameters) is
      procedure Validate_Interval (Axis : Axis_Name; Lower, Upper : Length);

      procedure Validate_Interval (Axis : Axis_Name; Lower, Upper : Length) is
      begin
         --  Written as a negated comparison so NaN fails as well, as it does in the planner.
         if not (Pos (Axis) >= Lower and then Pos (Axis) <= Upper) then
            raise Gcode_Bad_Inputs_Error with "Move is out of bounds (" & Axis'Image & " = " & Pos (Axis)'Image & ").";
         end if;
      end Validate_Interval;
   begin
      Validate_Interval (Z_Axis, Params.Bounds.Lower_Z, Params.Bounds.Upper_Z);
      Validate_Interval (E_Axis, Params.Bounds.Lower_E, Params.Bounds.Upper_E);

      case Params.Bounds.Kind is
         when Motion_Planner.Rectangular_Workspace =>
            Validate_Interval (X_Axis, Params.Bounds.Lower_X, Params.Bounds.Upper_X);
            Validate_Interval (Y_Axis, Params.Bounds.Lower_Y, Params.Bounds.Upper_Y);

         when Motion_Planner.Circular_Workspace    =>
            null;
      end case;

      if not Motion_Planner.XY_Position_Is_In_Bounds (Pos, Params) then
         raise Gcode_Bad_Inputs_Error with "Move is outside the configured XY workspace.";
      end if;

      pragma Assert (Motion_Planner.Position_Is_In_Bounds (Pos, Params));
   end Validate_Position;

   procedure Validate_Corner_If_Moved (Current, Target : Position; Params : Motion_Planner.Kinematic_Parameters) is
   begin
      if Target /= Current then
         Validate_Position (Target, Params);
      end if;
   end Validate_Corner_If_Moved;

   function Z_Without_Hop (Hopped_Z, Z_Hop : Length; Params : Motion_Planner.Kinematic_Parameters) return Length is
      Lowered : constant Length := Hopped_Z - Z_Hop;
   begin
      if Lowered < Params.Bounds.Lower_Z and then Hopped_Z >= Params.Bounds.Lower_Z + Z_Hop then
         return Params.Bounds.Lower_Z;
      else
         return Lowered;
      end if;
   end Z_Without_Hop;

   procedure Validate_Homed_If_Moved (Planner : Prunt.Module_Types.Planner_Interface'Class; Current, Target : Position)
   is
   begin
      --  The same test and message as Add_Corner.
      for Axis in Axis_Name loop
         if Target (Axis) /= Current (Axis) and then not Planner.Axis_Is_Homed (Axis) then
            raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
         end if;
      end loop;
   end Validate_Homed_If_Moved;

   procedure Validate_Homed_For_Helix
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Current, Target, Center : Position; Clockwise : Boolean) is
   begin
      if not Motion_Planner.Executed_Helix_Arc (Current, Target, Center, Clockwise).Is_Arc then
         --  Add_E_Limited_Helix queues the line that the planner executes instead, with Add_Corner.
         Validate_Homed_If_Moved (Planner, Current, Target);
         return;
      end if;

      --  The same test and message as Add_Helix, since a full circle moves X and Y without changing them.
      for Axis in Axis_Name loop
         if (Axis in X_Axis | Y_Axis or else Target (Axis) /= Current (Axis)) and then not Planner.Axis_Is_Homed (Axis)
         then
            raise Gcode_Bad_Inputs_Error with "Axis " & Axis'Image & " must be homed before moving.";
         end if;
      end loop;
   end Validate_Homed_For_Helix;

   function E_Rebasing_Allowed (Params : Motion_Planner.Kinematic_Parameters) return Boolean is
   begin
      --  The kinematics configuration disables an E bound by setting it to the end of its range.
      return Params.Bounds.Lower_E <= -1.0E100 * mm and then Params.Bounds.Upper_E >= 1.0E100 * mm;
   end E_Rebasing_Allowed;

   function Plan_E_Rebase
     (Start_E, Target_E : Length; Params : Motion_Planner.Kinematic_Parameters) return E_Rebase_Plan
   is
      Plan : E_Rebase_Plan;
   begin
      if not E_Rebasing_Allowed (Params) or else abs Target_E <= E_Rebase_Limit then
         return Plan;
      end if;

      --  Written as a negated comparison so that a NaN change needs too many pieces.
      while not (abs (Target_E - Start_E) <= E_Rebase_Limit * Dimensionless (Plan.Pieces)) loop
         if Plan.Pieces = Max_E_Rebase_Pieces then
            raise Gcode_Bad_Inputs_Error
              with
                "Move changes E by more than"
                & Dimensionless'Image (E_Rebase_Limit * Dimensionless (Max_E_Rebase_Pieces) / mm)
                & " mm.";
         end if;
         Plan.Pieces := Plan.Pieces + 1;
      end loop;

      --  A single piece only needs planning here when it would leave the limit, so it always starts away from zero.
      Plan.Resets := (if Start_E = 0.0 * mm then Plan.Pieces - 1 else Plan.Pieces);
      return Plan;
   end Plan_E_Rebase;

   function Linear_Piece_End (Start, Target : Position; Piece, Pieces : Positive) return Position is
      Result : Position := Target;
   begin
      if Piece < Pieces then
         for Axis in Axis_Name loop
            Result (Axis) :=
              Start (Axis) + (Target (Axis) - Start (Axis)) * (Dimensionless (Piece) / Dimensionless (Pieces));
         end loop;
      end if;

      return Result;
   end Linear_Piece_End;

   function Helix_Piece_End
     (Start, Target, Center : Position; Arc : Motion_Planner.Helix_Arc; Piece, Pieces : Positive) return Position
   is
      Result : Position := Linear_Piece_End (Start, Target, Piece, Pieces);
   begin
      if Piece < Pieces then
         declare
            --  Rotate the start about the centre rather than evaluating the arc at an absolute phase. Rounding that
            --  phase can move the end of a piece further than a tiny piece sweeps, past the target. The start offset
            --  is rounded exactly as the planner rounds it, and its length is Arc.Radius.
            Rotation : constant Dimensionless := Arc.Theta_Delta * (Dimensionless (Piece) / Dimensionless (Pieces));
            Cos_R    : constant Dimensionless := Dimensionless_Math.Cos (Rotation);
            Sin_R    : constant Dimensionless := Dimensionless_Math.Sin (Rotation);
            DX       : constant Length := Start (X_Axis) - Center (X_Axis);
            DY       : constant Length := Start (Y_Axis) - Center (Y_Axis);
         begin
            Result (X_Axis) := Center (X_Axis) + (DX * Cos_R - DY * Sin_R);
            Result (Y_Axis) := Center (Y_Axis) + (DX * Sin_R + DY * Cos_R);
         end;
      end if;

      return Result;
   end Helix_Piece_End;

   function Helix_Split_Keeps_Sweep
     (Start, Target, Center : Position; Clockwise : Boolean; Arc : Motion_Planner.Helix_Arc; Pieces : Positive)
      return Boolean
   is
      --  Rounding changes the total by far less than this, and a piece swept the wrong way adds almost a revolution.
      Tolerance   : constant Dimensionless := Ada.Numerics.Pi;
      Piece_Start : Position := Start;
      Swept       : Dimensionless := 0.0;
   begin
      for Piece in 1 .. Pieces loop
         declare
            Piece_End : constant Position := Helix_Piece_End (Start, Target, Center, Arc, Piece, Pieces);
            Piece_Arc : constant Motion_Planner.Helix_Arc :=
              Motion_Planner.Executed_Helix_Arc (Piece_Start, Piece_End, Center, Clockwise);
         begin
            --  A piece without an arc is executed as its chord between two nearby points of the arc.
            if Piece_Arc.Is_Arc then
               Swept := Swept + abs Piece_Arc.Theta_Delta;
            end if;
            Piece_Start := Piece_End;
         end;
      end loop;

      --  Written so that NaN fails.
      return Swept <= abs Arc.Theta_Delta + Tolerance;
   end Helix_Split_Keeps_Sweep;

   function Linear_XY_Distance (Start_Pos, Finish_Pos : Position) return Length is
      DX    : constant Length := Finish_Pos (X_Axis) - Start_Pos (X_Axis);
      DY    : constant Length := Finish_Pos (Y_Axis) - Start_Pos (Y_Axis);
      Scale : constant Length := Length'Max (abs DX, abs DY);
   begin
      if Scale = 0.0 * mm then
         return 0.0 * mm;
      end if;
      return Scale * Dimensionless_Math.Sqrt ((DX / Scale)**2 + (DY / Scale)**2);
   end Linear_XY_Distance;

   function Helix_XY_Distance (Start_Pos, Finish_Pos, Center : Position; Clockwise : Boolean) return Length is
      Arc : constant Motion_Planner.Helix_Arc :=
        Motion_Planner.Executed_Helix_Arc (Start_Pos, Finish_Pos, Center, Clockwise);
   begin
      return (if Arc.Is_Arc then Arc.Radius * abs Arc.Theta_Delta else Linear_XY_Distance (Start_Pos, Finish_Pos));
   end Helix_XY_Distance;

   procedure Validate_Extrusion_Limits
     (Config : User_Config_Excessive_Extrusion_Prevention; E_Delta, XY_Distance : Length) is
   begin
      if E_Delta <= 0.0 * mm then
         return;
      end if;

      if XY_Distance = 0.0 * mm then
         if Config.Extrusion_Only.Kind = Enabled and then E_Delta > Config.Extrusion_Only.Maximum_Length then
            raise Gcode_Bad_Inputs_Error
              with
                "Excessive extrusion prevented: extrusion without XY travel is"
                & Dimensionless'Image (E_Delta / mm)
                & " mm; maximum is"
                & Dimensionless'Image (Config.Extrusion_Only.Maximum_Length / mm)
                & " mm.";
         end if;
      elsif Config.Extrusion_To_XY_Ratio.Kind = Enabled
        and then E_Delta > Config.Extrusion_To_XY_Ratio.Maximum_Ratio * XY_Distance
      then
         raise Gcode_Bad_Inputs_Error
           with
             "Excessive extrusion prevented:"
             & Dimensionless'Image (E_Delta / mm)
             & " mm of extrusion over"
             & Dimensionless'Image (XY_Distance / mm)
             & " mm of XY travel exceeds the maximum ratio of"
             & Dimensionless'Image (Config.Extrusion_To_XY_Ratio.Maximum_Ratio)
             & ".";
      end if;
   end Validate_Extrusion_Limits;

   function Trimmed_Image (Value : Dimensionless) return String
   is (Ada.Strings.Fixed.Trim (Dimensionless'Image (Value), Ada.Strings.Both));

   function Unit_Scale (Units : Linear_Units_Mode) return Length
   is (case Units is
         when Millimeter_Units_Mode => 1.0 * mm,
         when Inch_Units_Mode       => 25.4 * mm);

   function Position_Report (Prefix : String; Pos : Position; State : Motion_State) return Virtual_String is
      Scale   : constant Length := Unit_Scale (State.Units);
      Unit    : constant String :=
        (case State.Units is
           when Millimeter_Units_Mode => "mm",
           when Inch_Units_Mode       => "in");
      E_Scale : constant Length := (if State.Volumetric_Enabled then (Scale / mm)**3 * mm else Scale);
      E_Unit  : constant String := (if State.Volumetric_Enabled then Unit & "^3" else Unit);
   begin
      return
        +(Prefix
          & " X:"
          & Trimmed_Image (Pos (X_Axis) / Scale)
          & " "
          & Unit
          & ", Y:"
          & Trimmed_Image (Pos (Y_Axis) / Scale)
          & " "
          & Unit
          & ", Z:"
          & Trimmed_Image (Pos (Z_Axis) / Scale)
          & " "
          & Unit
          & ", E:"
          & Trimmed_Image (Pos (E_Axis) / E_Scale)
          & " "
          & E_Unit);
   end Position_Report;

   function To_Current_Units_Length (Value : Dimensionless; Units : Linear_Units_Mode) return Length
   is (Value * Unit_Scale (Units));

   function To_Current_Units_Axis_Position
     (Value : Dimensionless; Axis : Axis_Name; State : Motion_State) return Length
   is (if Axis = E_Axis and then State.Volumetric_Enabled
       then Value * (Unit_Scale (State.Units) / mm)**3 * mm
       else To_Current_Units_Length (Value, State.Units));

   function Volumetric_Multiplier (State : Motion_State) return Dimensionless
   is (if State.Volumetric_Enabled then 1.0 / (Ada.Numerics.Pi * (State.Filament_Diameter / (2.0 * mm))**2) else 1.0);

   function E_Multiplier (State : Motion_State) return Dimensionless
   is (Volumetric_Multiplier (State) * State.Flow_Scale);

   procedure Set_Logical_E (State : in out Motion_State; Logical_E, Physical_E : Length) is
   begin
      if Logical_E_From_Physical (Physical_E, State) /= Logical_E then
         State.G92_Offset (E_Axis) := Logical_E;
         State.E_Reference := Physical_E;
      end if;
   end Set_Logical_E;

   function Logical_E_From_Physical (Physical_E : Length; State : Motion_State) return Length
   is (State.G92_Offset (E_Axis) + (Physical_E - State.E_Reference) / E_Multiplier (State));

   function E_G92_Offset (State : Motion_State) return Length
   is (Logical_E_From_Physical (0.0 * mm, State));

   function To_Current_Units_Feedrate (Value : Dimensionless; Units : Linear_Units_Mode) return Velocity
   is (Value * Unit_Scale (Units) / min);

   function E_Is_Relative (Positioning : Positioning_Mode; E_Positioning : E_Positioning_Mode) return Boolean
   is (case E_Positioning is
         when Relative_E_Positioning_Mode => True,
         when Absolute_E_Positioning_Mode => False,
         when Follow_XYZ_Positioning_Mode => Positioning = Relative_Positioning_Mode);

   function Optional_Float_Length (Value : Gcode_Optional_Float_Or_No_Value; Units : Linear_Units_Mode) return Length
   is (case Value.Kind is
         when Gcode_Value_Not_Present | Gcode_No_Value_Present => 0.0 * mm,
         when Gcode_Value_Present                              => To_Current_Units_Length (Value.Value, Units));

   procedure Update_Status (Status_Emitter : Status_Manager.Status_Emitter; State : Motion_State) is
   begin
      for Axis in Axis_Name loop
         Status_Emitter.Set_Value
           ("G92 offset",
            +Axis'Image,
            (if Axis = E_Axis then E_G92_Offset (State) else State.G92_Offset (Axis)) / mm);
      end loop;

      Status_Emitter.Set_Value ("Modal state", "Units", +State.Units'Image);
      Status_Emitter.Set_Value ("Modal state", "Positioning", +State.Positioning'Image);
      Status_Emitter.Set_Value ("Modal state", "E positioning", +State.E_Positioning'Image);

      Status_Emitter.Set_Value ("Feedrate", "Stored feedrate", State.Feedrate / (mm / s));
      Status_Emitter.Set_Value ("Feedrate", "Feedrate scale", State.Feedrate_Scale);
      Status_Emitter.Set_Value ("Feedrate", "Backup feedrate scale", State.Backup_Feedrate_Scale);
      Status_Emitter.Set_Value ("Feedrate", "Effective feedrate", State.Feedrate * State.Feedrate_Scale / (mm / s));

      Status_Emitter.Set_Value ("Flow", "Flow scale", State.Flow_Scale);
      Status_Emitter.Set_Value ("Flow", "Volumetric enabled", State.Volumetric_Enabled);
      Status_Emitter.Set_Value ("Flow", "Filament diameter", State.Filament_Diameter / mm);

      Status_Emitter.Set_Value ("Firmware retract", "Retract length", State.Retract_Length / mm);
      Status_Emitter.Set_Value ("Firmware retract", "Retract feedrate", State.Retract_Feedrate / (mm / s));
      Status_Emitter.Set_Value ("Firmware retract", "Retract Z lift", State.Retract_Z_Lift / mm);
      Status_Emitter.Set_Value ("Firmware retract", "Recover extra length", State.Recover_Extra_Length / mm);
      Status_Emitter.Set_Value ("Firmware retract", "Recover feedrate", State.Recover_Feedrate / (mm / s));
      Status_Emitter.Set_Value ("Firmware retract", "Auto retract enabled", State.Auto_Retract_Enabled);
      Status_Emitter.Set_Value ("Firmware retract", "Is retracted", State.Is_Retracted);
      Status_Emitter.Set_Value ("Firmware retract", "Current Z hop", State.Current_Z_Hop / mm);
   end Update_Status;

   procedure Initialize_Status_Setters
     (Setters : out Motion_Status_Setters; Status_Emitter : Status_Manager.Status_Emitter) is
   begin
      for Axis in Axis_Name loop
         Setters.G92_Offset (Axis) := Status_Emitter.Get_Lock_Free_Setter ("G92 offset", +Axis'Image);
      end loop;

      Setters.Stored_Feedrate := Status_Emitter.Get_Lock_Free_Setter ("Feedrate", "Stored feedrate");
      Setters.Feedrate_Scale := Status_Emitter.Get_Lock_Free_Setter ("Feedrate", "Feedrate scale");
      Setters.Backup_Feedrate_Scale := Status_Emitter.Get_Lock_Free_Setter ("Feedrate", "Backup feedrate scale");
      Setters.Effective_Feedrate := Status_Emitter.Get_Lock_Free_Setter ("Feedrate", "Effective feedrate");
      Setters.Flow_Scale := Status_Emitter.Get_Lock_Free_Setter ("Flow", "Flow scale");
      Setters.Volumetric_Enabled := Status_Emitter.Get_Lock_Free_Setter ("Flow", "Volumetric enabled");
      Setters.Filament_Diameter := Status_Emitter.Get_Lock_Free_Setter ("Flow", "Filament diameter");
      Setters.Retract_Length := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Retract length");
      Setters.Retract_Feedrate := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Retract feedrate");
      Setters.Retract_Z_Lift := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Retract Z lift");
      Setters.Recover_Extra_Length := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Recover extra length");
      Setters.Recover_Feedrate := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Recover feedrate");
      Setters.Current_Z_Hop := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Current Z hop");
      Setters.Auto_Retract_Enabled := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Auto retract enabled");
      Setters.Is_Retracted := Status_Emitter.Get_Lock_Free_Setter ("Firmware retract", "Is retracted");
   end Initialize_Status_Setters;

   procedure Update_Status
     (Setters : Motion_Status_Setters; Status_Emitter : Status_Manager.Status_Emitter; State : Motion_State) is
   begin
      for Axis in Axis_Name loop
         Setters.G92_Offset (Axis).Set_Value
           ((if Axis = E_Axis then E_G92_Offset (State) else State.G92_Offset (Axis)) / mm);
      end loop;

      Status_Emitter.Set_Value ("Modal state", "Units", +State.Units'Image);
      Status_Emitter.Set_Value ("Modal state", "Positioning", +State.Positioning'Image);
      Status_Emitter.Set_Value ("Modal state", "E positioning", +State.E_Positioning'Image);

      Setters.Stored_Feedrate.Set_Value (State.Feedrate / (mm / s));
      Setters.Feedrate_Scale.Set_Value (State.Feedrate_Scale);
      Setters.Backup_Feedrate_Scale.Set_Value (State.Backup_Feedrate_Scale);
      Setters.Effective_Feedrate.Set_Value (State.Feedrate * State.Feedrate_Scale / (mm / s));
      Setters.Flow_Scale.Set_Value (State.Flow_Scale);
      Setters.Volumetric_Enabled.Set_Value (State.Volumetric_Enabled);
      Setters.Filament_Diameter.Set_Value (State.Filament_Diameter / mm);
      Setters.Retract_Length.Set_Value (State.Retract_Length / mm);
      Setters.Retract_Feedrate.Set_Value (State.Retract_Feedrate / (mm / s));
      Setters.Retract_Z_Lift.Set_Value (State.Retract_Z_Lift / mm);
      Setters.Recover_Extra_Length.Set_Value (State.Recover_Extra_Length / mm);
      Setters.Recover_Feedrate.Set_Value (State.Recover_Feedrate / (mm / s));
      Setters.Current_Z_Hop.Set_Value (State.Current_Z_Hop / mm);
      Setters.Auto_Retract_Enabled.Set_Value (State.Auto_Retract_Enabled);
      Setters.Is_Retracted.Set_Value (State.Is_Retracted);
   end Update_Status;

   function Logical_Position_From_Physical (Physical_Position : Position; State : Motion_State) return Position is
      Result : Position := Physical_Position + State.G92_Offset;
   begin
      Result (Z_Axis) := Result (Z_Axis) - State.Current_Z_Hop;
      Result (E_Axis) := Logical_E_From_Physical (Physical_Position (E_Axis), State);
      return Result;
   end Logical_Position_From_Physical;

   function Unhopped_Physical_Z
     (Physical_Z : Length; State : Motion_State; Params : Motion_Planner.Kinematic_Parameters) return Length is
   begin
      if State.Unhopped_Z + State.Current_Z_Hop = Physical_Z then
         return State.Unhopped_Z;
      else
         return Z_Without_Hop (Physical_Z, State.Current_Z_Hop, Params);
      end if;
   end Unhopped_Physical_Z;

   overriding
   procedure Process_After_Block (This : Motion_Report_Event; Context : Block_End_Context'Class) is
   begin
      --  This can technically trigger a bit earlier than the user might expect since we do not wait for the machine to
      --  become idle, however the queue should be short in practice and the values will still be correct, so this
      --  should not be an issue.
      Context.Log (This.Message);
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Motion_Wait_Event; Context : Block_End_Context'Class) is
      pragma Unreferenced (This);
   begin
      Context.Wait_For_Idle;
   end Process_After_Block;

   procedure Wait_For_Motion (Planner : Planner_Interface'Class) is
   begin
      Planner.Flush (Motion_Wait_Event'(null record));
   end Wait_For_Motion;

   overriding
   procedure Process_After_Block (This : Park_Return_Extrusion_Wait_Event; Context : Block_End_Context'Class) is
      pragma Unreferenced (This);
   begin
      if Context.Extrusion_Is_Allowed then
         return;
      end if;

      Context.Log
        ("Waiting at the pause park for the extruder to reach its cold extrusion minimum before moving E back.");

      loop
         --  The step generator can not pause or reset until this returns, so cancellation and shutdown would
         --  otherwise wait for good on an extruder that nobody heats.
         if Context.Cancellation_Is_Active then
            Context.Log ("Stopped waiting for the extruder because G-code was cancelled.");
            return;
         end if;

         delay Park_Return_Extrusion_Wait_Period;
         exit when Context.Extrusion_Is_Allowed;
      end loop;
   end Process_After_Block;

   function Bounds_Checked_Position
     (Target             : Position;
      Behavior           : User_Config_Pause_Park_Out_Of_Bounds_Behavior;
      Target_Description : String;
      Params             : Motion_Planner.Kinematic_Parameters) return Position
   is
      Result : Position := Target;

      procedure Check_Or_Clip_Interval (Axis : Axis_Name; Lower, Upper : Length);

      procedure Check_Or_Clip_Interval (Axis : Axis_Name; Lower, Upper : Length) is
      begin
         if Result (Axis) < Lower then
            case Behavior is
               when Error_If_Out_Of_Bounds =>
                  raise Pause_Park_Out_Of_Bounds_Error
                    with Target_Description & " is out of bounds (" & Axis'Image & " = " & Result (Axis)'Image & ").";

               when Clip_To_Bounds         =>
                  Result (Axis) := Lower;
            end case;
         elsif Result (Axis) > Upper then
            case Behavior is
               when Error_If_Out_Of_Bounds =>
                  raise Pause_Park_Out_Of_Bounds_Error
                    with Target_Description & " is out of bounds (" & Axis'Image & " = " & Result (Axis)'Image & ").";

               when Clip_To_Bounds         =>
                  Result (Axis) := Upper;
            end case;
         end if;
      end Check_Or_Clip_Interval;
   begin
      Check_Or_Clip_Interval (Z_Axis, Params.Bounds.Lower_Z, Params.Bounds.Upper_Z);
      Check_Or_Clip_Interval (E_Axis, Params.Bounds.Lower_E, Params.Bounds.Upper_E);

      case Params.Bounds.Kind is
         when Motion_Planner.Rectangular_Workspace =>
            Check_Or_Clip_Interval (X_Axis, Params.Bounds.Lower_X, Params.Bounds.Upper_X);
            Check_Or_Clip_Interval (Y_Axis, Params.Bounds.Lower_Y, Params.Bounds.Upper_Y);

         when Motion_Planner.Circular_Workspace    =>
            null;
      end case;

      if not Motion_Planner.XY_Position_Is_In_Bounds (Result, Params) then
         case Behavior is
            when Error_If_Out_Of_Bounds =>
               raise Pause_Park_Out_Of_Bounds_Error
                 with Target_Description & " is outside the configured XY workspace.";

            when Clip_To_Bounds         =>
               pragma Assert (Motion_Planner."=" (Params.Bounds.Kind, Motion_Planner.Circular_Workspace));
               declare
                  DX             : constant Dimensionless := Result (X_Axis) / mm;
                  DY             : constant Dimensionless := Result (Y_Axis) / mm;
                  Norm           : constant Dimensionless := Dimensionless_Math.Sqrt (DX**2 + DY**2);
                  Clipped_Radius : constant Length := Length'Adjacent (Params.Bounds.Radius, 0.0 * mm);
                  Ratio          : constant Dimensionless := (Clipped_Radius / mm) / Norm;
               begin
                  Result (X_Axis) := Ratio * DX * mm;
                  Result (Y_Axis) := Ratio * DY * mm;
               end;
         end case;
      end if;

      return Result;
   end Bounds_Checked_Position;

   function Park_Movable_Axes
     (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) return Axis_Flags
   is
      function Ready (Axis : Axis_Name) return Boolean
      is (Planner.Axis_Is_Homed (Axis) and then Context.Axis_Motors_Are_Enabled (Axis));

      XYZ_Ready : constant Boolean := Ready (X_Axis) and then Ready (Y_Axis) and then Ready (Z_Axis);
      --  Moving E below a cold extrusion minimum would stop the machine, so a cold extruder is left alone.
      E_Ready   : constant Boolean := Ready (E_Axis) and then Context.Extrusion_Is_Allowed;
   begin
      return [X_Axis | Y_Axis | Z_Axis => XYZ_Ready, E_Axis => E_Ready];
   end Park_Movable_Axes;

   function Park_Position
     (Config         : User_Config_Pause_Park;
      Pause_Position : Position;
      Params         : Motion_Planner.Kinematic_Parameters;
      Movable        : Axis_Flags) return Position
   is
      function Checked_Target
        (Target : Position; Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior; Target_Description : String)
         return Position;
      --  Check or clip the movable axes of Target and return it with every other axis at its pause coordinate.

      function Checked_Target
        (Target : Position; Behavior : User_Config_Pause_Park_Out_Of_Bounds_Behavior; Target_Description : String)
         return Position
      is
         use type Motion_Planner.Workspace_Bounds_Kind;

         Rectangular  : constant Boolean := Params.Bounds.Kind = Motion_Planner.Rectangular_Workspace;
         Check_Pos    : Position := Target;
         Check_Params : Motion_Planner.Kinematic_Parameters := Params;
         Result       : Position;
      begin
         --  An axis that does not move may be unhomed, at a coordinate outside the workspace, for example before G28,
         --  and that is not where the machine is. As homing does, check the movable axes as if every other axis were
         --  inside it.
         for Axis in Axis_Name when not Movable (Axis) loop
            Check_Pos (Axis) :=
              (case Axis is
                 when X_Axis => (if Rectangular then Params.Bounds.Lower_X else 0.0 * mm),
                 when Y_Axis => (if Rectangular then Params.Bounds.Lower_Y else 0.0 * mm),
                 when Z_Axis => Params.Bounds.Lower_Z,
                 when E_Axis => Params.Bounds.Lower_E);
         end loop;

         --  The pause E may be outside the E bounds: E starts at 0 without a check, and the live flow scale moves the
         --  executed E away from the planned E that the planner checked. Moving it towards them, or not at all, is
         --  always allowed, so clipping never makes the E move longer than the configured offset.
         Check_Params.Bounds.Lower_E := Length'Min (Params.Bounds.Lower_E, Pause_Position (E_Axis));
         Check_Params.Bounds.Upper_E := Length'Max (Params.Bounds.Upper_E, Pause_Position (E_Axis));
         Result := Bounds_Checked_Position (Check_Pos, Behavior, Target_Description, Check_Params);

         for Axis in Axis_Name when not Movable (Axis) loop
            Result (Axis) := Pause_Position (Axis);
         end loop;

         return Result;
      end Checked_Target;
   begin
      case Config.Kind is
         when Relative_Park_Move =>
            declare
               Move : constant User_Config_Pause_Park_Relative_Park_Move := Config.Relative_Park_Move;
            begin
               return
                 Checked_Target
                   (Target             =>
                      Pause_Position
                      + Position_Offset'
                          (X_Axis => Move.X_Offset,
                           Y_Axis => Move.Y_Offset,
                           Z_Axis => Move.Z_Offset,
                           E_Axis => Move.E_Offset),
                    Behavior           => Move.Out_Of_Bounds_Behavior,
                    Target_Description => "Relative pause park target");
            end;

         when Absolute_Park_Move =>
            declare
               Move   : constant User_Config_Pause_Park_Absolute_Park_Move := Config.Absolute_Park_Move;
               Target : Position :=
                 [X_Axis => Move.X_Position,
                  Y_Axis => Move.Y_Position,
                  Z_Axis => Pause_Position (Z_Axis),
                  E_Axis => Pause_Position (E_Axis) + Move.E_Offset];
            begin
               case Move.Z_Target.Kind is
                  when Absolute_Z_Position =>
                     Target (Z_Axis) := Move.Z_Target.Z_Position;

                     if Move.Z_Target.Avoid_Lowering_Z and then Target (Z_Axis) < Pause_Position (Z_Axis) then
                        Target (Z_Axis) := Pause_Position (Z_Axis);
                     end if;

                  when Relative_Z_Offset   =>
                     Target (Z_Axis) := Pause_Position (Z_Axis) + Move.Z_Target.Z_Offset;
               end case;

               return
                 Checked_Target
                   (Target             => Target,
                    Behavior           => Move.Out_Of_Bounds_Behavior,
                    Target_Description => "Absolute pause park target");
            end;

         when No_Park_Move       =>
            pragma Annotate (Xcov, Exempt_On, "Handled by precondition.");
            raise Program_Error with "Park_Position called without a configured park move.";
            pragma Annotate (Xcov, Exempt_Off);
      end case;
   end Park_Position;

   function Park_Feedrate (Config : User_Config_Pause_Park) return Velocity is
   begin
      case Config.Kind is
         when Relative_Park_Move =>
            return Config.Relative_Park_Move.Feedrate;

         when Absolute_Park_Move =>
            return Config.Absolute_Park_Move.Feedrate;

         when No_Park_Move       =>
            pragma Annotate (Xcov, Exempt_On, "Handled by precondition.");
            raise Program_Error with "Park_Feedrate called without a configured park move.";
            pragma Annotate (Xcov, Exempt_Off);
      end case;
   end Park_Feedrate;

   function Park_Return_Feedrate (Config : User_Config_Pause_Park) return Velocity is
   begin
      case Config.Kind is
         when Relative_Park_Move =>
            return Config.Relative_Park_Move.Return_Feedrate;

         when Absolute_Park_Move =>
            return Config.Absolute_Park_Move.Return_Feedrate;

         when No_Park_Move       =>
            pragma Annotate (Xcov, Exempt_On, "Handled by precondition.");
            raise Program_Error with "Park_Return_Feedrate called without a configured park move.";
            pragma Annotate (Xcov, Exempt_Off);
      end case;
   end Park_Return_Feedrate;

   function Park_E_Offset_Is_Within_Extrusion_Only_Limit (Config : User_Config) return Boolean is
      Limit : User_Config_Extrusion_Only_Limit renames Config.Excessive_Extrusion_Prevention.Extrusion_Only;
   begin
      if Limit.Kind = Disabled then
         return True;
      end if;

      case Config.Pause_Park.Kind is
         when No_Park_Move       =>
            return True;

         when Relative_Park_Move =>
            return abs Config.Pause_Park.Relative_Park_Move.E_Offset <= Limit.Maximum_Length;

         when Absolute_Park_Move =>
            return abs Config.Pause_Park.Absolute_Park_Move.E_Offset <= Limit.Maximum_Length;
      end case;
   end Park_E_Offset_Is_Within_Extrusion_Only_Limit;

   procedure Apply_Stored_Position_Update
     (Stored_Positions : in out Saved_Position_Array; Update : Stored_Position_Update_Event) is
   begin
      case Update.Kind is
         when Save_Stored_Position        =>
            Stored_Positions (Update.Saved_Slot) := (Present => True, Pos => Update.Saved_Position);

         when Delete_Stored_Position      =>
            Stored_Positions (Update.Deleted_Slot).Present := False;

         when Delete_All_Stored_Positions =>
            Stored_Positions := [others => <>];
      end case;
   end Apply_Stored_Position_Update;

   function Stored_Position_Update_Changes
     (Stored_Positions : Saved_Position_Array; Update : Stored_Position_Update_Event) return Boolean is
   begin
      case Update.Kind is
         when Save_Stored_Position        =>
            pragma Annotate (Xcov, Exempt_On, "Stored-position equality MC/DC is covered by branch tests.");
            return
              (not Stored_Positions (Update.Saved_Slot).Present)
              or else Stored_Positions (Update.Saved_Slot).Pos /= Update.Saved_Position;
            pragma Annotate (Xcov, Exempt_Off);

         when Delete_Stored_Position      =>
            return Stored_Positions (Update.Deleted_Slot).Present;

         when Delete_All_Stored_Positions =>
            for Slot in Stored_Positions'Range loop
               if Stored_Positions (Slot).Present then
                  return True;
               end if;
            end loop;

            return False;
      end case;
   end Stored_Position_Update_Changes;

   function Is_Empty (Queue : Pending_Feedrate_Queue) return Boolean
   is (Queue.Length = 0);

   function Newest_Index (Queue : Pending_Feedrate_Queue) return Pending_Feedrate_Index
   is (Pending_Feedrate_Index
         ((Motion_Planner.Max_Corners_Type'Base (Queue.First) + Queue.Length - 1) mod Pending_Feedrate_Queue_Length))
   with Pre => not Is_Empty (Queue);
   --  Return the index of the newest change.

   function Can_Add (Queue : Pending_Feedrate_Queue; Anchor_ID : Planner_Corner_ID) return Boolean
   is (Queue.Length < Pending_Feedrate_Queue_Length
       or else Queue.Changes (Newest_Index (Queue)).Anchor_ID = Anchor_ID);

   procedure Add (Queue : in out Pending_Feedrate_Queue; Change : Pending_Feedrate_Change) is
   begin
      if not Is_Empty (Queue) and then Queue.Changes (Newest_Index (Queue)).Anchor_ID = Change.Anchor_ID then
         Queue.Changes (Newest_Index (Queue)) := Change;
      else
         Queue.Length := @ + 1;
         Queue.Changes (Newest_Index (Queue)) := Change;
      end if;
   end Add;

   function Peek (Queue : Pending_Feedrate_Queue) return Pending_Feedrate_Change
   is (Queue.Changes (Queue.First));

   procedure Remove_Oldest (Queue : in out Pending_Feedrate_Queue) is
   begin
      Queue.First :=
        (if Queue.First = Pending_Feedrate_Index'Last then Pending_Feedrate_Index'First else Queue.First + 1);
      Queue.Length := @ - 1;
   end Remove_Oldest;

   procedure Clear (Queue : in out Pending_Feedrate_Queue) is
   begin
      Queue.First := Pending_Feedrate_Index'First;
      Queue.Length := 0;
   end Clear;

   protected body Module_Instance is
      procedure Initialize
        (Config_In         : User_Config;
         Config_Data_In    : Prunt.Config.Config_Data;
         Status_Emitter_In : Status_Manager.Status_Emitter) is
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
         Status_Emitter := Status_Emitter_In;
         Initialize_Status_Setters (Status_Setters, Status_Emitter);
         Planned_State :=
           (Feedrate              => Config.Motion_Gcode.Default_G1_Feedrate,
            Units                 => Config.Motion_Gcode.Default_Units,
            Positioning           => Config.Motion_Gcode.Default_Positioning,
            E_Positioning         => Config.Motion_Gcode.Default_E_Positioning,
            G92_Offset            =>
              [X_Axis => Config.Motion_Gcode.Default_G92_X_Offset,
               Y_Axis => Config.Motion_Gcode.Default_G92_Y_Offset,
               Z_Axis => Config.Motion_Gcode.Default_G92_Z_Offset,
               E_Axis => Config.Motion_Gcode.Default_G92_E_Offset],
            E_Reference           => 0.0 * mm,
            Feedrate_Scale        => Config.Motion_Gcode.Default_Feedrate_Scale,
            Backup_Feedrate_Scale => Config.Motion_Gcode.Default_Feedrate_Scale,
            Flow_Scale            => Config.Motion_Gcode.Default_Flow_Scale,
            Volumetric_Enabled    => Config.Motion_Gcode.Default_Volumetric_Enabled,
            Filament_Diameter     => Config.Motion_Gcode.Default_Filament_Diameter,
            Retract_Length        => Config.Motion_Gcode.Firmware_Retract_Length,
            Retract_Feedrate      => Config.Motion_Gcode.Firmware_Retract_Feedrate,
            Retract_Z_Lift        => Config.Motion_Gcode.Firmware_Retract_Z_Lift,
            Recover_Extra_Length  => Config.Motion_Gcode.Firmware_Recover_Extra_Length,
            Recover_Feedrate      => Config.Motion_Gcode.Firmware_Recover_Feedrate,
            Setting_Changes       => [others => 0],
            Auto_Retract_Enabled  => Config.Motion_Gcode.Default_Auto_Retract_Enabled,
            Is_Retracted          => False,
            Current_Z_Hop         => 0.0 * mm,
            Unhopped_Z            => 0.0 * mm);
         Last_Queued_State := Planned_State;
         Committed_State := Planned_State;
         Planned_Stored_Positions := [others => (Present => False, others => <>)];
         Committed_Stored_Positions := Planned_Stored_Positions;
         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner, Self_Ref_In);
      begin
         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Start;

      procedure Catch_Up_Planner_State (Executed_Corner_ID : Planner_Corner_ID) is
      begin
         while not Pending_States.Is_Empty and then Pending_States.Peek.Anchor_ID <= Executed_Corner_ID loop
            declare
               Snapshot : Pending_State_Snapshot;
            begin
               Pending_States.Dequeue (Snapshot);
               Committed_State := (Snapshot.State with delta Feedrate => Committed_State.Feedrate);
               Committed_Corner_ID := Planner_Corner_ID'Max (@, Snapshot.Anchor_ID);
            end;
         end loop;

         while not Is_Empty (Pending_Feedrates) and then Peek (Pending_Feedrates).Anchor_ID <= Executed_Corner_ID loop
            Committed_State.Feedrate := Peek (Pending_Feedrates).Feedrate;
            Committed_Corner_ID := Planner_Corner_ID'Max (@, Peek (Pending_Feedrates).Anchor_ID);
            Remove_Oldest (Pending_Feedrates);
         end loop;

         pragma Annotate (Xcov, Exempt_On, "Planner catch-up timing path.");
         while not Pending_Stored_Position_Updates.Is_Empty
           and then Pending_Stored_Position_Updates.Peek.Anchor_ID <= Executed_Corner_ID
         loop
            declare
               Event : Stored_Position_Update_Event;
            begin
               Pending_Stored_Position_Updates.Dequeue (Event);
               Apply_Stored_Position_Update (Committed_Stored_Positions, Event);
               Committed_Corner_ID := Planner_Corner_ID'Max (@, Event.Anchor_ID);
            end;
         end loop;

         if Executed_Corner_ID > Committed_Corner_ID
           and then Pending_States.Is_Empty
           and then Is_Empty (Pending_Feedrates)
           and then Pending_Stored_Position_Updates.Is_Empty
         then
            Committed_Corner_ID := Executed_Corner_ID;
         end if;
         pragma Annotate (Xcov, Exempt_Off);

         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Catch_Up_Planner_State;

      function Capture_Estimation_State return Estimation_State'Class is
      begin
         return
           Motion_Estimation_State'
             (Config => Config, State => Planned_State, Stored_Positions => Planned_Stored_Positions);
      end Capture_Estimation_State;

      procedure Restore_Estimation_State (State : Estimation_State'Class; Planner : Planner_Interface'Class) is
         Restored : Motion_Estimation_State renames Motion_Estimation_State (State);
      begin
         Config := Restored.Config;
         Planned_State := Restored.State;
         Last_Queued_State := Restored.State;
         Committed_State := Restored.State;
         Planned_Stored_Positions := Restored.Stored_Positions;
         Committed_Stored_Positions := Restored.Stored_Positions;
         Pending_States.Clear;
         Clear (Pending_Feedrates);
         Pending_Stored_Position_Updates.Clear;
         Committed_Corner_ID := Planner.Get_State_Anchor_Corner_ID;
         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Restore_Estimation_State;

      procedure Prepare_Config_For_Save is
         Gcode_Path   : constant My_Config_Paths.Path_Node_2 := My_Config_Paths.Root.Motion_Gcode;
         Saved_Paths  : Prunt.Config.Config_Data_Path_Vectors.Vector;
         Changed_Data : Prunt.Config.Config_Data;
      begin
         --  Record only the settings that executed G-code has set since they were last saved. The rest of Config, and
         --  the settings that G-code has not set, can be older than the stored configuration, which the web interface
         --  may have changed without a reload, and a setting fixed by an override cannot be set.
         for Setting in Saved_Motion_Setting loop
            if Committed_State.Setting_Changes (Setting) > Saved_Setting_Changes (Setting) then
               declare
                  Path : constant Prunt.Config.Config_Data_Paths.Vector :=
                    (case Setting is
                       when Volumetric_Enabled_Setting => Gcode_Path.Default_Volumetric_Enabled.Path,
                       when Filament_Diameter_Setting => Gcode_Path.Default_Filament_Diameter.Path,
                       when Retract_Length_Setting => Gcode_Path.Firmware_Retract_Length.Path,
                       when Retract_Feedrate_Setting => Gcode_Path.Firmware_Retract_Feedrate.Path,
                       when Retract_Z_Lift_Setting => Gcode_Path.Firmware_Retract_Z_Lift.Path,
                       when Recover_Extra_Length_Setting => Gcode_Path.Firmware_Recover_Extra_Length.Path,
                       when Recover_Feedrate_Setting => Gcode_Path.Firmware_Recover_Feedrate.Path);
               begin
                  if not Prunt.Config.Is_Overridden (Config_Data, Path) then
                     Saved_Paths.Append (Path);
                  end if;
               end;
               Saved_Setting_Changes (Setting) := Committed_State.Setting_Changes (Setting);
            end if;
         end loop;
         Changed_Data := Prunt.Config.Restrict_Writes (Config_Data, Saved_Paths);

         Config.Motion_Gcode.Default_Volumetric_Enabled := Committed_State.Volumetric_Enabled;
         Config.Motion_Gcode.Default_Filament_Diameter := Committed_State.Filament_Diameter;
         Config.Motion_Gcode.Firmware_Retract_Length := Committed_State.Retract_Length;
         Config.Motion_Gcode.Firmware_Retract_Feedrate := Committed_State.Retract_Feedrate;
         Config.Motion_Gcode.Firmware_Retract_Z_Lift := Committed_State.Retract_Z_Lift;
         Config.Motion_Gcode.Firmware_Recover_Extra_Length := Committed_State.Recover_Extra_Length;
         Config.Motion_Gcode.Firmware_Recover_Feedrate := Committed_State.Recover_Feedrate;

         --  Changed_Data shares its store with Config_Data, so the writes take effect although this copy is never read
         --  again.
         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         User_Config_To_Config_Data (Changed_Data, Config);
         pragma Warnings (On, "*modified by call, but value might not be referenced");
      end Prepare_Config_For_Save;

      procedure Ensure_Can_Queue_Planned_State
        (Planner : Planner_Interface'Class; Pending_Snapshots : Pending_Snapshot_Count := 1)
      is
         Anchor_ID : Planner_Corner_ID;
      begin
         Catch_Up_Planner_State (Planner.Get_Last_Executed_Corner_ID);
         Anchor_ID := Planner.Get_State_Anchor_Corner_ID;

         pragma Annotate (Xcov, Exempt_On, "Planner state queue overflow.");
         if not Pending_States.Can_Enqueue
                  (Pending_State_Snapshot'(Anchor_ID => Anchor_ID, State => Planned_State), Pending_Snapshots)
           or else not Can_Add (Pending_Feedrates, Anchor_ID)
         then
            Planned_State := Last_Queued_State;
            raise Gcode_Temporarily_Rejected_Error;
         end if;
         pragma Annotate (Xcov, Exempt_Off);
      end Ensure_Can_Queue_Planned_State;

      procedure Maybe_Queue_Planned_State (Planner : Planner_Interface'Class) is
         Feedrate_Changed : constant Boolean := Planned_State.Feedrate /= Last_Queued_State.Feedrate;
         Others_Changed   : constant Boolean :=
           (Planned_State with delta Feedrate => Last_Queued_State.Feedrate) /= Last_Queued_State;
      begin
         if not Feedrate_Changed and then not Others_Changed then
            return;
         end if;

         declare
            Anchor_ID   : constant Planner_Corner_ID := Planner.Get_State_Anchor_Corner_ID;
            Executed_ID : constant Planner_Corner_ID := Planner.Get_Last_Executed_Corner_ID;
            Snapshot    : constant Pending_State_Snapshot := (Anchor_ID => Anchor_ID, State => Planned_State);
         begin
            if Anchor_ID = Executed_ID then
               Pending_States.Clear;
               Clear (Pending_Feedrates);
               Committed_State := Planned_State;
               Committed_Corner_ID := Anchor_ID;
               Last_Queued_State := Planned_State;
               Update_Status (Status_Setters, Status_Emitter, Committed_State);
            else
               Catch_Up_Planner_State (Executed_ID);

               pragma Annotate (Xcov, Exempt_On, "Planner state queue overflow.");
               if (Others_Changed and then not Pending_States.Can_Enqueue (Snapshot))
                 or else (Feedrate_Changed and then not Can_Add (Pending_Feedrates, Anchor_ID))
               then
                  Planned_State := Last_Queued_State;
                  raise Gcode_Temporarily_Rejected_Error;
               end if;
               pragma Annotate (Xcov, Exempt_Off);

               if Others_Changed then
                  Pending_States.Enqueue (Snapshot);
               end if;
               if Feedrate_Changed then
                  Add (Pending_Feedrates, (Anchor_ID => Anchor_ID, Feedrate => Planned_State.Feedrate));
               end if;

               Last_Queued_State := Planned_State;
            end if;
         end;
      end Maybe_Queue_Planned_State;

      procedure Queue_Stored_Position_Update (Planner : Planner_Interface'Class; Update : Stored_Position_Update_Event)
      is
         Event : Stored_Position_Update_Event := Update;
      begin
         if not Stored_Position_Update_Changes (Planned_Stored_Positions, Event) then
            return;
         end if;

         Catch_Up_Planner_State (Planner.Get_Last_Executed_Corner_ID);

         Event.Anchor_ID := Planner.Get_State_Anchor_Corner_ID;

         pragma Annotate (Xcov, Exempt_On, "Queued stored-position update timing path.");
         if Event.Anchor_ID = Planner.Get_Last_Executed_Corner_ID then
            pragma Assert (Pending_Stored_Position_Updates.Is_Empty);
            Apply_Stored_Position_Update (Planned_Stored_Positions, Event);
            Committed_Stored_Positions := Planned_Stored_Positions;
            Committed_Corner_ID := Event.Anchor_ID;
         else
            begin
               Pending_Stored_Position_Updates.Enqueue (Event);
            exception
               when Pending_Stored_Position_Update_Queues.Out_Of_Space_Error =>
                  raise Gcode_Temporarily_Rejected_Error;
            end;

            Apply_Stored_Position_Update (Planned_Stored_Positions, Event);
         end if;
         pragma Annotate (Xcov, Exempt_Off);
      end Queue_Stored_Position_Update;

      procedure Number_Setting_Change (Setting : Saved_Motion_Setting) is
      begin
         Last_Setting_Change := @ + 1;
         Planned_State.Setting_Changes (Setting) := Last_Setting_Change;
      end Number_Setting_Change;

      procedure Keep_Logical_E (Planner : Planner_Interface'Class; Previous : Motion_State) is
         Physical_Position : constant Position := Planner.Get_Last_Position;
      begin
         --  Previous and Planned_State share the reference point, so this changes nothing if E_Multiplier did not
         --  change. Otherwise Planned_State converts the physical E there to the logical E that Previous gives, so two
         --  changes without a move in between give back the logical E they started from exactly, even if the
         --  physical E divided by an E_Multiplier between them dwarfs it.
         Set_Logical_E
           (Planned_State, Logical_E_From_Physical (Physical_Position (E_Axis), Previous), Physical_Position (E_Axis));
      end Keep_Logical_E;

      procedure Rebase_E (Planner : Planner_Interface'Class; Current : in out Position) is
         Logical_E : constant Length := Logical_E_From_Physical (Current (E_Axis), Planned_State);
      begin
         Current (E_Axis) := 0.0 * mm;
         if not Planner.Next_Move_Starts_From_Stop then
            --  The reset stops the machine anyway. Ending the moves first gives it a corner of its own, so its state
            --  is not committed once the last move's corner has run while the reset, which the planner can leave to a
            --  later block when that move reaches the block's corner limit, has not.
            Planner.Flush;
         end if;
         --  The machine stops where it already is. As for a pause, an unhomed axis may be outside the workspace there,
         --  and the planner's check would stop the machine.
         Planner.Flush_And_Reset_Position (Current, Ignore_Bounds => True);
         --  The state is anchored at the reset's corner, so a cancellation keeps the old reference point exactly when
         --  it stops the machine in the old coordinates.
         Set_Logical_E (Planned_State, Logical_E, 0.0 * mm);
         Maybe_Queue_Planned_State (Planner);
      end Rebase_E;

      procedure Rebase_E_At_Stop (Planner : Planner_Interface'Class; Rebased : out Boolean) is
         Current : Position := Planner.Get_Last_Position;
      begin
         Rebased := False;

         --  Written as a negated comparison so that a NaN coordinate is left alone.
         if not (abs Current (E_Axis) >= E_Rebase_Threshold)
           or else not Planner.Next_Move_Starts_From_Stop
           or else Planner.Cancellation_Is_Active
           or else not E_Rebasing_Allowed (Planner.Get_Last_Kinematic_Parameters)
         then
            return;
         end if;

         Catch_Up_Planner_State (Planner.Get_Last_Executed_Corner_ID);
         if not Pending_States.Can_Enqueue
                  (Pending_State_Snapshot'(Anchor_ID => Planner.Get_State_Anchor_Corner_ID, State => Planned_State))
         then
            return;
         end if;

         Rebase_E (Planner, Current);
         pragma Unreferenced (Current);
         Rebased := True;
      end Rebase_E_At_Stop;

      procedure Add_E_Limited_Corner
        (Planner : Planner_Interface'Class; Current : in out Position; Target : Position; Feedrate : Velocity)
      is
         Start      : constant Position := Current;
         Plan       : constant E_Rebase_Plan :=
           Plan_E_Rebase (Start (E_Axis), Target (E_Axis), Planner.Get_Last_Kinematic_Parameters);
         Previous_E : Length := Start (E_Axis);
      begin
         --  Input queued during a cancellation is discarded, so the move is not split for resets that are dropped.
         if Plan.Resets = 0 or else Planner.Cancellation_Is_Active then
            Add_Corner_If_Moved (Planner, Current, Target, Feedrate);
            return;
         end if;

         for Piece in 1 .. Plan.Pieces loop
            declare
               Piece_End : Position := Linear_Piece_End (Start, Target, Piece, Plan.Pieces);
               E_Change  : constant Length := Piece_End (E_Axis) - Previous_E;
            begin
               Previous_E := Piece_End (E_Axis);
               if Plan.Pieces = 1 or else Current (E_Axis) /= 0.0 * mm then
                  Rebase_E (Planner, Current);
               end if;
               Piece_End (E_Axis) := Current (E_Axis) + E_Change;
               Add_Corner_If_Moved (Planner, Current, Piece_End, Feedrate);
            end;
         end loop;
      end Add_E_Limited_Corner;

      procedure Add_E_Limited_Helix
        (Planner   : Planner_Interface'Class;
         Current   : in out Position;
         Target    : Position;
         Center    : Position;
         Clockwise : Boolean;
         Feedrate  : Velocity)
      is
         Start      : constant Position := Current;
         Plan       : constant E_Rebase_Plan :=
           Plan_E_Rebase (Start (E_Axis), Target (E_Axis), Planner.Get_Last_Kinematic_Parameters);
         Arc        : constant Motion_Planner.Helix_Arc :=
           Motion_Planner.Executed_Helix_Arc (Start, Target, Center, Clockwise);
         Previous_E : Length := Start (E_Axis);
      begin
         if not Arc.Is_Arc then
            --  Queue the line that the planner would execute, which needs only the axes it moves homed, as
            --  Validate_Homed_For_Helix expects. Its pieces could also be classified as arcs.
            Add_E_Limited_Corner (Planner, Current, Target, Feedrate);
            return;
         end if;

         if Plan.Resets = 0 or else Planner.Cancellation_Is_Active then
            Planner.Add_Helix (Center => Center, Pos => Target, Clockwise => Clockwise, Feedrate => Feedrate);
            Current := Target;
            return;
         end if;

         declare
            --  Execute_Arc_Move validates the same pieces.
            Split_As_Arc : constant Boolean :=
              Helix_Split_Keeps_Sweep (Start, Target, Center, Clockwise, Arc, Plan.Pieces);
         begin
            for Piece in 1 .. Plan.Pieces loop
               declare
                  Piece_End : Position :=
                    (if Split_As_Arc
                     then Helix_Piece_End (Start, Target, Center, Arc, Piece, Plan.Pieces)
                     else Linear_Piece_End (Start, Target, Piece, Plan.Pieces));
                  E_Change  : constant Length := Piece_End (E_Axis) - Previous_E;
               begin
                  Previous_E := Piece_End (E_Axis);
                  if Plan.Pieces = 1 or else Current (E_Axis) /= 0.0 * mm then
                     Rebase_E (Planner, Current);
                  end if;
                  Piece_End (E_Axis) := Current (E_Axis) + E_Change;
                  if Split_As_Arc then
                     Planner.Add_Helix
                       (Center => Center, Pos => Piece_End, Clockwise => Clockwise, Feedrate => Feedrate);
                     Current := Piece_End;
                  else
                     --  Pieces of a line could be classified as arcs, so queue the line the planner would execute.
                     Add_Corner_If_Moved (Planner, Current, Piece_End, Feedrate);
                  end if;
               end;
            end loop;
         end;
      end Add_E_Limited_Helix;

      procedure Handle_Cancel
        (Executed_Corner_ID      : Planner_Corner_ID;
         Cancellation_Barrier_ID : Planner_Corner_ID;
         Current_Position        : Position)
      is
         pragma Unreferenced (Current_Position);
      begin
         Catch_Up_Planner_State (Executed_Corner_ID);
         Pending_States.Clear;
         Clear (Pending_Feedrates);
         Pending_Stored_Position_Updates.Clear;
         pragma Annotate (Xcov, Exempt_On, "Cancel barrier may already be committed.");
         if Cancellation_Barrier_ID > Committed_Corner_ID then
            Committed_Corner_ID := Cancellation_Barrier_ID;
         end if;
         pragma Annotate (Xcov, Exempt_Off);
         Planned_State := Committed_State;
         Last_Queued_State := Planned_State;
         Planned_Stored_Positions := Committed_Stored_Positions;
         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Handle_Cancel;

      procedure Resolve_Move_Target
        (Physical_Position : Position;
         X                 : Gcode_Optional_Float;
         Y                 : Gcode_Optional_Float;
         Z                 : Gcode_Optional_Float;
         E                 : Gcode_Optional_Float;
         Target_Physical   : out Position;
         Target_Logical_E  : out Length)
      is
         --  Sets the physical target and the logical E target of a G0, G1, G2 or G3 move from Physical_Position.
         --  Linear moves and arcs share this so that they round their targets the same way.

         Logical_Position : constant Position := Logical_Position_From_Physical (Physical_Position, Planned_State);

         procedure Resolve_Axis (Axis : Axis_Name; Value : Gcode_Optional_Float);
         --  Sets the physical target of a given XYZ axis, or the logical target of a given E axis. XYZ targets are not
         --  rebuilt through the G92 offset unless they are absolute, since (P + G) - G can round away from P and an
         --  omitted axis would then move slightly.

         procedure Resolve_Axis (Axis : Axis_Name; Value : Gcode_Optional_Float) is
            Converted : Length;
            Relative  : Boolean;
         begin
            if Value.Present then
               Converted := To_Current_Units_Axis_Position (Value.Value, Axis, Planned_State);
               Relative :=
                 (if Axis = E_Axis
                  then E_Is_Relative (Planned_State.Positioning, Planned_State.E_Positioning)
                  else Planned_State.Positioning = Relative_Positioning_Mode);

               if Axis = E_Axis then
                  Target_Logical_E := (if Relative then Logical_Position (E_Axis) + Converted else Converted);
               elsif Relative then
                  Target_Physical (Axis) := Physical_Position (Axis) + Converted;
               else
                  Target_Physical (Axis) := Converted - Planned_State.G92_Offset (Axis);
                  if Axis = Z_Axis then
                     Target_Physical (Axis) := Target_Physical (Axis) + Planned_State.Current_Z_Hop;
                  end if;
               end if;
            end if;
         end Resolve_Axis;
      begin
         Target_Physical := Physical_Position;
         Target_Logical_E := Logical_Position (E_Axis);

         Resolve_Axis (X_Axis, X);
         Resolve_Axis (Y_Axis, Y);
         Resolve_Axis (Z_Axis, Z);
         Resolve_Axis (E_Axis, E);

         Target_Physical (E_Axis) :=
           Physical_Position (E_Axis)
           + (Target_Logical_E - Logical_Position (E_Axis))
             * Volumetric_Multiplier (Planned_State)
             * Planned_State.Flow_Scale;
      end Resolve_Move_Target;

      procedure Execute_Linear_Move
        (Planner : Planner_Interface'Class;
         X       : Gcode_Optional_Float;
         Y       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float;
         E       : Gcode_Optional_Float;
         F       : Gcode_Optional_Float;
         Rapid   : Boolean)
      is
         Treat_As_Rapid             : constant Boolean := Rapid and then not Config.Motion_Gcode.Replace_G0_With_G1;
         Physical_Position          : Position := Planner.Get_Last_Position;
         Logical_Position           : constant Position :=
           Logical_Position_From_Physical (Physical_Position, Planned_State);
         Target_Logical_E           : Length;
         Target_Physical            : Position;
         Command_Feedrate           : Velocity := Planned_State.Feedrate;
         Persistent_Feedrate_Change : Boolean := False;

         procedure Firmware_Retract_Corners (Retracting : Boolean; First, Second : out Position);
         --  Set First and Second to the corners of a firmware retract converted from an E-only move, in the order
         --  they are queued. A corner equal to the one before it is not queued.

         procedure Perform_Firmware_Retract (Retracting : Boolean; First, Second : Position);
         --  Performs a firmware retract converted from an E-only move, through the corners given by
         --  Firmware_Retract_Corners. This is different from G10/G11 since the logical E position needs to be updated.

         procedure Firmware_Retract_Corners (Retracting : Boolean; First, Second : out Position) is
         begin
            First := Physical_Position;

            if Retracting then
               First (E_Axis) := First (E_Axis) - Planned_State.Retract_Length * Planned_State.Flow_Scale;
               Second := First;
               if Planned_State.Retract_Z_Lift > 0.0 * mm then
                  Second (Z_Axis) := Second (Z_Axis) + Planned_State.Retract_Z_Lift;
               end if;
            else
               First (Z_Axis) :=
                 Unhopped_Physical_Z (First (Z_Axis), Planned_State, Planner.Get_Last_Kinematic_Parameters);
               Second := First;
               Second (E_Axis) :=
                 Second (E_Axis)
                 + (Planned_State.Retract_Length + Planned_State.Recover_Extra_Length) * Planned_State.Flow_Scale;
            end if;
         end Firmware_Retract_Corners;

         procedure Perform_Firmware_Retract (Retracting : Boolean; First, Second : Position) is
            Feedrate : constant Velocity :=
              (if Retracting then Planned_State.Retract_Feedrate else Planned_State.Recover_Feedrate);
         begin
            --  Only the retraction's first corner and the recovery's second corner change E, so only they can reset
            --  it.
            if Retracting then
               Add_E_Limited_Corner (Planner, Physical_Position, First, Feedrate);
               Add_Corner_If_Moved
                 (Planner, Physical_Position, [Second with delta E_Axis => Physical_Position (E_Axis)], Feedrate);
            else
               Add_Corner_If_Moved (Planner, Physical_Position, First, Feedrate);
               Add_E_Limited_Corner (Planner, Physical_Position, Second, Feedrate);
            end if;

            if not Retracting then
               Planned_State.Current_Z_Hop := 0.0 * mm;
            elsif Planned_State.Retract_Z_Lift > 0.0 * mm then
               Planned_State.Current_Z_Hop := Planned_State.Retract_Z_Lift;
               Planned_State.Unhopped_Z := First (Z_Axis);
            end if;

            Planned_State.Is_Retracted := Retracting;
         end Perform_Firmware_Retract;
      begin
         Ensure_Can_Queue_Planned_State (Planner);

         if F.Present then
            Command_Feedrate := To_Current_Units_Feedrate (F.Value, Planned_State.Units);
            if Command_Feedrate <= 0.0 * mm / min then
               raise Gcode_Bad_Inputs_Error with "F feedrate must be greater than zero.";
            end if;
            Persistent_Feedrate_Change := not Treat_As_Rapid and then Command_Feedrate /= Planned_State.Feedrate;
         end if;

         Resolve_Move_Target (Physical_Position, X, Y, Z, E, Target_Physical, Target_Logical_E);

         if Planned_State.Auto_Retract_Enabled
           and then E.Present
           and then not X.Present
           and then not Y.Present
           and then not Z.Present
         then
            declare
               E_Delta : constant Length :=
                 (Target_Logical_E - Logical_Position (E_Axis)) * Volumetric_Multiplier (Planned_State);
               First   : Position;
               Second  : Position;
            begin
               if abs E_Delta >= Config.Motion_Gcode.Auto_Retract_Min_Length
                 and then abs E_Delta <= Config.Motion_Gcode.Auto_Retract_Max_Length
                 and then
                   ((E_Delta < 0.0 * mm and then not Planned_State.Is_Retracted)
                    or else (E_Delta > 0.0 * mm and then Planned_State.Is_Retracted))
               then
                  --  The Z lift can take a retract above the workspace. A recover lowers Z by the lift, which takes it
                  --  below the workspace if a move made while retracted ended less than the lift above Lower_Z.
                  Firmware_Retract_Corners (E_Delta < 0.0 * mm, First, Second);
                  declare
                     Params : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
                  begin
                     Validate_Corner_If_Moved (Physical_Position, First, Params);
                     Validate_Corner_If_Moved (First, Second, Params);
                  end;
                  Validate_Homed_If_Moved (Planner, Physical_Position, First);
                  Validate_Homed_If_Moved (Planner, First, Second);
                  Validate_Extrusion_Limits
                    (Config.Excessive_Extrusion_Prevention,
                     (if E_Delta < 0.0 * mm
                      then -Planned_State.Retract_Length
                      else Planned_State.Retract_Length + Planned_State.Recover_Extra_Length)
                     * Planned_State.Flow_Scale,
                     0.0 * mm);
                  Planner.Validate_Extrusion
                    ((if E_Delta < 0.0 * mm
                      then -Planned_State.Retract_Length
                      else Planned_State.Retract_Length + Planned_State.Recover_Extra_Length)
                     * Planned_State.Flow_Scale);
                  declare
                     E_Target : constant Position := (if E_Delta < 0.0 * mm then First else Second);
                     Plan     : constant E_Rebase_Plan :=
                       Plan_E_Rebase
                         (Physical_Position (E_Axis), E_Target (E_Axis), Planner.Get_Last_Kinematic_Parameters);
                  begin
                     if Plan.Resets > 0 then
                        Ensure_Can_Queue_Planned_State (Planner, Pending_Snapshots => 1 + Plan.Resets);
                     end if;
                  end;
                  declare
                     Rebased : Boolean;
                  begin
                     Rebase_E_At_Stop (Planner, Rebased);
                     if Rebased then
                        Execute_Linear_Move (Planner, X, Y, Z, E, F, Rapid);
                        return;
                     end if;
                  end;
                  if Persistent_Feedrate_Change then
                     Planned_State.Feedrate := Command_Feedrate;
                     Maybe_Queue_Planned_State (Planner);
                  end if;
                  Perform_Firmware_Retract (E_Delta < 0.0 * mm, First, Second);
                  Set_Logical_E (Planned_State, Target_Logical_E, Physical_Position (E_Axis));
                  Maybe_Queue_Planned_State (Planner);
                  return;
               end if;
            end;
         end if;

         Validate_Corner_If_Moved (Physical_Position, Target_Physical, Planner.Get_Last_Kinematic_Parameters);
         --  Add_Corner checks this as well, but only after the feedrate change and any E reset.
         Validate_Homed_If_Moved (Planner, Physical_Position, Target_Physical);
         if Config.Excessive_Extrusion_Prevention.Extrusion_Only.Kind = Enabled
           or else Config.Excessive_Extrusion_Prevention.Extrusion_To_XY_Ratio.Kind = Enabled
         then
            Validate_Extrusion_Limits
              (Config.Excessive_Extrusion_Prevention,
               Target_Physical (E_Axis) - Physical_Position (E_Axis),
               Linear_XY_Distance (Physical_Position, Target_Physical));
         end if;
         Planner.Validate_Extrusion (Target_Physical (E_Axis) - Physical_Position (E_Axis));

         declare
            Params : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
            Plan   : constant E_Rebase_Plan :=
              Plan_E_Rebase (Physical_Position (E_Axis), Target_Physical (E_Axis), Params);
         begin
            for Piece in 1 .. Plan.Pieces - 1 loop
               Validate_Position (Linear_Piece_End (Physical_Position, Target_Physical, Piece, Plan.Pieces), Params);
            end loop;

            if Plan.Resets > 0 then
               Ensure_Can_Queue_Planned_State (Planner, Pending_Snapshots => Plan.Resets);
            end if;
         end;

         declare
            Rebased : Boolean;
         begin
            Rebase_E_At_Stop (Planner, Rebased);
            if Rebased then
               Execute_Linear_Move (Planner, X, Y, Z, E, F, Rapid);
               return;
            end if;
         end;

         if Persistent_Feedrate_Change then
            Planned_State.Feedrate := Command_Feedrate;
            Maybe_Queue_Planned_State (Planner);
         end if;

         Add_E_Limited_Corner
           (Planner,
            Physical_Position,
            Target_Physical,
            Velocity'
              (if Treat_As_Rapid and then not F.Present
               then Velocity'Last
               else Command_Feedrate * Planned_State.Feedrate_Scale));
         pragma Unreferenced (Physical_Position);
         --  Planned_State needs no update, so the move queues no state: it scaled its logical E displacement by
         --  E_Multiplier, so the E reference point still gives the logical E position, and Rebase_E moved the
         --  reference point to any reset.
      end Execute_Linear_Move;

      procedure Execute_Jog
        (Planner : Planner_Interface'Class; Axis : Axis_Name; Distance : Length; Feedrate : Velocity)
      is
         Physical_Position : Position := Planner.Get_Last_Position;
         Logical_Position  : constant Position := Logical_Position_From_Physical (Physical_Position, Planned_State);
         Target_Physical   : Position := Physical_Position;
         Target_Logical    : Position := Logical_Position;
         Params            : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
      begin
         Ensure_Can_Queue_Planned_State (Planner);

         --  Written as a negated comparison so that a NaN feedrate is refused.
         if not (Feedrate > 0.0 * mm / s) then
            raise Gcode_Bad_Inputs_Error with "Jog feedrate must be greater than zero.";
         end if;

         Target_Physical (Axis) := Physical_Position (Axis) + Distance;
         Target_Logical (Axis) := Logical_Position (Axis) + Distance;

         Validate_Corner_If_Moved (Physical_Position, Target_Physical, Params);
         Validate_Homed_If_Moved (Planner, Physical_Position, Target_Physical);
         if Config.Excessive_Extrusion_Prevention.Extrusion_Only.Kind = Enabled
           or else Config.Excessive_Extrusion_Prevention.Extrusion_To_XY_Ratio.Kind = Enabled
         then
            Validate_Extrusion_Limits
              (Config.Excessive_Extrusion_Prevention,
               Target_Physical (E_Axis) - Physical_Position (E_Axis),
               Linear_XY_Distance (Physical_Position, Target_Physical));
         end if;
         Planner.Validate_Extrusion (Target_Physical (E_Axis) - Physical_Position (E_Axis));

         declare
            Plan : constant E_Rebase_Plan :=
              Plan_E_Rebase (Physical_Position (E_Axis), Target_Physical (E_Axis), Params);
         begin
            for Piece in 1 .. Plan.Pieces - 1 loop
               Validate_Position (Linear_Piece_End (Physical_Position, Target_Physical, Piece, Plan.Pieces), Params);
            end loop;

            if Plan.Resets > 0 then
               Ensure_Can_Queue_Planned_State (Planner, Pending_Snapshots => 1 + Plan.Resets);
            end if;
         end;

         declare
            Rebased : Boolean;
         begin
            Rebase_E_At_Stop (Planner, Rebased);
            if Rebased then
               Execute_Jog (Planner, Axis, Distance, Feedrate);
               return;
            end if;
         end;

         Add_E_Limited_Corner (Planner, Physical_Position, Target_Physical, Feedrate);
         --  Physical_Position is now Target_Physical in the coordinates after any E reset, which moved the E
         --  reference point to the reset. The jog does not scale E, so the reference point also moves to the jog's end
         --  when E_Multiplier is not one, to take up the difference between the physical and logical E displacements.
         Set_Logical_E (Planned_State, Target_Logical (E_Axis), Physical_Position (E_Axis));
         Maybe_Queue_Planned_State (Planner);
      end Execute_Jog;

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
         R           : Dimensionless := 0.0)
      is
         Physical_Position          : constant Position := Planner.Get_Last_Position;
         Target_Physical            : Position;
         Arc_Target_Physical        : Position;
         Center_Physical            : Position := Physical_Position;
         Command_Feedrate           : Velocity := Planned_State.Feedrate;
         Persistent_Feedrate_Change : Boolean := False;
         Needs_Endpoint_Correction  : Boolean := False;
         Use_Linear_Fallback        : Boolean := False;
         function Hypot (DX, DY : Length) return Length;

         procedure Validate_Helix_Travel
           (Start_Pos, Finish_Pos, Center : Position;
            Clockwise                     : Boolean;
            Params                        : Motion_Planner.Kinematic_Parameters);

         function Hypot (DX, DY : Length) return Length is
         begin
            return Dimensionless_Math.Sqrt ((DX / mm)**2 + (DY / mm)**2) * mm;
         end Hypot;

         procedure Validate_Helix_Travel
           (Start_Pos, Finish_Pos, Center : Position;
            Clockwise                     : Boolean;
            Params                        : Motion_Planner.Kinematic_Parameters) is
         begin
            if not Motion_Planner.Helix_Is_In_Bounds (Start_Pos, Finish_Pos, Center, Clockwise, Params) then
               raise Gcode_Bad_Inputs_Error with "Helix is outside the configured position limits.";
            end if;
         end Validate_Helix_Travel;

         procedure Commit_Persistent_Feedrate_Change;

         procedure Commit_Persistent_Feedrate_Change is
         begin
            if Persistent_Feedrate_Change then
               Planned_State.Feedrate := Command_Feedrate;
               Maybe_Queue_Planned_State (Planner);
            end if;
         end Commit_Persistent_Feedrate_Change;
      begin
         Ensure_Can_Queue_Planned_State (Planner);

         if F.Present then
            Command_Feedrate := To_Current_Units_Feedrate (F.Value, Planned_State.Units);
            if Command_Feedrate <= 0.0 * mm / min then
               raise Gcode_Bad_Inputs_Error with "F feedrate must be greater than zero.";
            end if;
            Persistent_Feedrate_Change := Command_Feedrate /= Planned_State.Feedrate;
         end if;

         declare
            Target_Logical_E : Length;
         begin
            Resolve_Move_Target (Physical_Position, X, Y, Z, E, Target_Physical, Target_Logical_E);
            pragma Unreferenced (Target_Logical_E);
         end;
         Arc_Target_Physical := Target_Physical;

         if Offset_Form then
            if not I.Present and then not J.Present then
               raise Gcode_Bad_Inputs_Error with "G2/G3 offset form requires I or J.";
            end if;

            Center_Physical (X_Axis) :=
              Physical_Position (X_Axis)
              + To_Current_Units_Length ((if I.Present then I.Value else 0.0), Planned_State.Units);
            Center_Physical (Y_Axis) :=
              Physical_Position (Y_Axis)
              + To_Current_Units_Length ((if J.Present then J.Value else 0.0), Planned_State.Units);
         else
            declare
               Radius     : constant Length := abs To_Current_Units_Length (R, Planned_State.Units);
               DX         : constant Length := Target_Physical (X_Axis) - Physical_Position (X_Axis);
               DY         : constant Length := Target_Physical (Y_Axis) - Physical_Position (Y_Axis);
               Chord      : constant Length := Hypot (DX, DY);
               Half_Chord : constant Length := 0.5 * Chord;
               Major      : constant Boolean := R < 0.0;
               Side       : constant Dimensionless := (if Clockwise = Major then 1.0 else -1.0);
               H          : constant Length :=
                 (if Radius > Half_Chord
                  then Dimensionless_Math.Sqrt (((Radius - Half_Chord) * (Radius + Half_Chord)) / mm**2) * mm
                  else 0.0 * mm);
            begin
               if not X.Present and then not Y.Present then
                  raise Gcode_Bad_Inputs_Error with "G2/G3 radius form requires an X or Y endpoint.";
               elsif Radius <= 0.0 * mm then
                  raise Gcode_Bad_Inputs_Error with "G2/G3 radius must be non-zero.";
               elsif Chord <= 0.0 * mm then
                  raise Gcode_Bad_Inputs_Error with "G2/G3 radius-form XY endpoint must differ from the start.";
               end if;

               Center_Physical (X_Axis) :=
                 0.5 * (Physical_Position (X_Axis) + Target_Physical (X_Axis)) - Side * H * DY / Chord;
               Center_Physical (Y_Axis) :=
                 0.5 * (Physical_Position (Y_Axis) + Target_Physical (Y_Axis)) + Side * H * DX / Chord;
            end;
         end if;

         declare
            Start_DX      : constant Length := Physical_Position (X_Axis) - Center_Physical (X_Axis);
            Start_DY      : constant Length := Physical_Position (Y_Axis) - Center_Physical (Y_Axis);
            Finish_DX     : constant Length := Target_Physical (X_Axis) - Center_Physical (X_Axis);
            Finish_DY     : constant Length := Target_Physical (Y_Axis) - Center_Physical (Y_Axis);
            Start_Radius  : constant Length := Motion_Planner.Helix_Radius (Physical_Position, Center_Physical);
            Finish_Radius : constant Length := Motion_Planner.Helix_Radius (Target_Physical, Center_Physical);
            XY_Chord      : constant Length :=
              Hypot
                (Target_Physical (X_Axis) - Physical_Position (X_Axis),
                 Target_Physical (Y_Axis) - Physical_Position (Y_Axis));
            Cross         : constant Area := Start_DX * Finish_DY - Start_DY * Finish_DX;
            Dot           : constant Area := Start_DX * Finish_DX + Start_DY * Finish_DY;
         begin
            Use_Linear_Fallback :=
              XY_Chord > 0.0 * mm
              and then (Finish_Radius <= 0.0 * mm or else (Cross = 0.0 * mm**2 and then Dot > 0.0 * mm**2));

            if Start_Radius <= 0.0 * mm then
               raise Gcode_Bad_Inputs_Error with "G2/G3 radius must be non-zero.";
            elsif not Use_Linear_Fallback
              and then abs (Start_Radius - Finish_Radius) > Motion_Planner.Helix_Radius_Tolerance
            then
               --  Marlin derives the arc angle from the destination without requiring it to lie on the starting
               --  circle, then makes its final segment reach the requested destination. Keep Prunt's true-helix
               --  primitive circular by projecting the endpoint to that angle, followed by a radial correction.
               declare
                  Radius_Scale : constant Dimensionless := Start_Radius / Finish_Radius;
               begin
                  Arc_Target_Physical (X_Axis) := Center_Physical (X_Axis) + Finish_DX * Radius_Scale;
                  Arc_Target_Physical (Y_Axis) := Center_Physical (Y_Axis) + Finish_DY * Radius_Scale;
                  Needs_Endpoint_Correction := True;
               end;
            end if;
         end;

         declare
            Params : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
         begin
            --  Add_Corner and Add_Helix check homing as well, but only after the feedrate change and any E reset.
            if Use_Linear_Fallback then
               Validate_Position (Target_Physical, Params);
               Validate_Homed_If_Moved (Planner, Physical_Position, Target_Physical);
            else
               Validate_Helix_Travel (Physical_Position, Arc_Target_Physical, Center_Physical, Clockwise, Params);
               Validate_Homed_For_Helix (Planner, Physical_Position, Arc_Target_Physical, Center_Physical, Clockwise);

               if Needs_Endpoint_Correction then
                  --  The correction moves X and Y, which a helix that the planner executes as a line need not move.
                  Validate_Position (Target_Physical, Params);
                  Validate_Homed_If_Moved (Planner, Arc_Target_Physical, Target_Physical);
               end if;
            end if;
         end;

         if Config.Excessive_Extrusion_Prevention.Extrusion_Only.Kind = Enabled
           or else Config.Excessive_Extrusion_Prevention.Extrusion_To_XY_Ratio.Kind = Enabled
         then
            Validate_Extrusion_Limits
              (Config.Excessive_Extrusion_Prevention,
               Target_Physical (E_Axis) - Physical_Position (E_Axis),
               (if Use_Linear_Fallback
                then Linear_XY_Distance (Physical_Position, Target_Physical)
                else Helix_XY_Distance (Physical_Position, Arc_Target_Physical, Center_Physical, Clockwise)));
         end if;
         Planner.Validate_Extrusion (Target_Physical (E_Axis) - Physical_Position (E_Axis));

         declare
            Params : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
            Plan   : constant E_Rebase_Plan :=
              Plan_E_Rebase (Physical_Position (E_Axis), Target_Physical (E_Axis), Params);
            Arc    : constant Motion_Planner.Helix_Arc :=
              Motion_Planner.Executed_Helix_Arc (Physical_Position, Arc_Target_Physical, Center_Physical, Clockwise);
         begin
            --  A split move's pieces are rounded, so check each one as the planner will, since its own check stops the
            --  machine. A helix that the planner executes as a line is split as that line, and so is an arc whose
            --  pieces Helix_Split_Keeps_Sweep rejects, as in Add_E_Limited_Helix.
            if Plan.Pieces > 1 then
               declare
                  Split_As_Arc : constant Boolean :=
                    not Use_Linear_Fallback
                    and then Arc.Is_Arc
                    and then
                      Helix_Split_Keeps_Sweep
                        (Physical_Position, Arc_Target_Physical, Center_Physical, Clockwise, Arc, Plan.Pieces);
               begin
                  for Piece in 1 .. Plan.Pieces loop
                     if not Split_As_Arc then
                        Validate_Position
                          (Linear_Piece_End
                             (Physical_Position,
                              (if Use_Linear_Fallback then Target_Physical else Arc_Target_Physical),
                              Piece,
                              Plan.Pieces),
                           Params);
                     else
                        Validate_Helix_Travel
                          ((if Piece = 1
                            then Physical_Position
                            else
                              Helix_Piece_End
                                (Physical_Position,
                                 Arc_Target_Physical,
                                 Center_Physical,
                                 Arc,
                                 Piece - 1,
                                 Plan.Pieces)),
                           Helix_Piece_End
                             (Physical_Position, Arc_Target_Physical, Center_Physical, Arc, Piece, Plan.Pieces),
                           Center_Physical,
                           Clockwise,
                           Params);
                     end if;
                  end loop;
               end;
            end if;

            if Plan.Resets > 0 then
               Ensure_Can_Queue_Planned_State (Planner, Pending_Snapshots => Plan.Resets);
            end if;
         end;

         declare
            Rebased : Boolean;
         begin
            Rebase_E_At_Stop (Planner, Rebased);
            if Rebased then
               Execute_Arc_Move (Planner, X, Y, Z, E, F, Clockwise, Offset_Form, I, J, R);
               return;
            end if;
         end;

         Commit_Persistent_Feedrate_Change;

         declare
            Current : Position := Physical_Position;
         begin
            if Use_Linear_Fallback then
               --  Queue an explicit line rather than relying on the helix radius tolerance, which could turn a tiny
               --  radial displacement into an unintended full circle.
               Add_E_Limited_Corner
                 (Planner, Current, Target_Physical, Command_Feedrate * Planned_State.Feedrate_Scale);
            else
               Add_E_Limited_Helix
                 (Planner,
                  Current,
                  Arc_Target_Physical,
                  Center_Physical,
                  Clockwise,
                  Command_Feedrate * Planned_State.Feedrate_Scale);

               if Needs_Endpoint_Correction then
                  --  The correction is radial, so it keeps the E that the helix ended at.
                  Current := [Target_Physical with delta E_Axis => Current (E_Axis)];
                  Planner.Add_Corner (Pos => Current, Feedrate => Command_Feedrate * Planned_State.Feedrate_Scale);
               end if;
            end if;
         end;
         --  As for a linear move, the arc leaves Planned_State unchanged.
      end Execute_Arc_Move;

      procedure Execute_Retract (Planner : Planner_Interface'Class; S : Gcode_Optional_Integer) is
      begin
         if S.Present and then S.Value /= 0 then
            raise Gcode_Bad_Inputs_Error with "Swap retract is not supported because Prunt has one E axis.";
         end if;

         if Planned_State.Is_Retracted then
            return;
         end if;

         declare
            Physical_Position : Position := Planner.Get_Last_Position;
            Logical_Position  : constant Position := Logical_Position_From_Physical (Physical_Position, Planned_State);
            Target            : Position := Physical_Position;
            Lift_Target       : Position;
         begin
            Target (E_Axis) := Target (E_Axis) - Planned_State.Retract_Length * Planned_State.Flow_Scale;
            Lift_Target := Target;
            if Planned_State.Retract_Z_Lift > 0.0 * mm then
               Lift_Target (Z_Axis) := Lift_Target (Z_Axis) + Planned_State.Retract_Z_Lift;
            end if;

            declare
               Params : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
            begin
               Validate_Corner_If_Moved (Physical_Position, Target, Params);
               Validate_Corner_If_Moved (Target, Lift_Target, Params);
               Validate_Homed_If_Moved (Planner, Physical_Position, Target);
               Validate_Homed_If_Moved (Planner, Target, Lift_Target);
               Planner.Validate_Extrusion (Target (E_Axis) - Physical_Position (E_Axis));
               if Target /= Physical_Position or else Planned_State.Retract_Z_Lift > 0.0 * mm then
                  Ensure_Can_Queue_Planned_State
                    (Planner,
                     Pending_Snapshots =>
                       1 + Plan_E_Rebase (Physical_Position (E_Axis), Target (E_Axis), Params).Resets);
               end if;
            end;

            declare
               Rebased : Boolean;
            begin
               Rebase_E_At_Stop (Planner, Rebased);
               if Rebased then
                  Execute_Retract (Planner, S);
                  return;
               end if;
            end;

            Add_E_Limited_Corner (Planner, Physical_Position, Target, Planned_State.Retract_Feedrate);

            if Planned_State.Retract_Z_Lift > 0.0 * mm then
               --  The lift keeps the E that the retraction ended at, which an E reset may have moved.
               Add_Corner_If_Moved
                 (Planner,
                  Physical_Position,
                  [Lift_Target with delta E_Axis => Physical_Position (E_Axis)],
                  Velocity'Last);
               Planned_State.Current_Z_Hop := Planned_State.Retract_Z_Lift;
               Planned_State.Unhopped_Z := Target (Z_Axis);
            end if;

            Planned_State.Is_Retracted := True;
            Set_Logical_E (Planned_State, Logical_Position (E_Axis), Physical_Position (E_Axis));
            Maybe_Queue_Planned_State (Planner);
         end;
      end Execute_Retract;

      procedure Execute_Recover (Planner : Planner_Interface'Class) is
      begin
         if not Planned_State.Is_Retracted then
            return;
         end if;

         declare
            Params            : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
            Physical_Position : Position := Planner.Get_Last_Position;
            Logical_Position  : constant Position := Logical_Position_From_Physical (Physical_Position, Planned_State);
            Z_Target          : Position := Physical_Position;
            Target            : Position;
            E_Delta           : constant Length :=
              (Planned_State.Retract_Length + Planned_State.Recover_Extra_Length) * Planned_State.Flow_Scale;
         begin
            Z_Target (Z_Axis) := Unhopped_Physical_Z (Z_Target (Z_Axis), Planned_State, Params);
            Target := Z_Target;
            Target (E_Axis) := Target (E_Axis) + E_Delta;

            --  Lowering Z by the lift takes it below the workspace if a move made while retracted ended less than the
            --  lift above Lower_Z.
            Validate_Corner_If_Moved (Physical_Position, Z_Target, Params);
            Validate_Corner_If_Moved (Z_Target, Target, Params);
            Validate_Homed_If_Moved (Planner, Physical_Position, Z_Target);
            Validate_Homed_If_Moved (Planner, Z_Target, Target);
            Validate_Extrusion_Limits (Config.Excessive_Extrusion_Prevention, E_Delta, 0.0 * mm);
            Planner.Validate_Extrusion (E_Delta);
            if Planned_State.Current_Z_Hop /= 0.0 * mm or else E_Delta /= 0.0 * mm then
               Ensure_Can_Queue_Planned_State
                 (Planner, Pending_Snapshots => 1 + Plan_E_Rebase (Z_Target (E_Axis), Target (E_Axis), Params).Resets);
            end if;

            declare
               Rebased : Boolean;
            begin
               Rebase_E_At_Stop (Planner, Rebased);
               if Rebased then
                  Execute_Recover (Planner);
                  return;
               end if;
            end;

            if Planned_State.Current_Z_Hop /= 0.0 * mm then
               Add_Corner_If_Moved (Planner, Physical_Position, Z_Target, Velocity'Last);
               Planned_State.Current_Z_Hop := 0.0 * mm;
            end if;

            Add_E_Limited_Corner (Planner, Physical_Position, Target, Planned_State.Recover_Feedrate);

            Planned_State.Is_Retracted := False;
            Set_Logical_E (Planned_State, Logical_Position (E_Axis), Physical_Position (E_Axis));
            Maybe_Queue_Planned_State (Planner);
         end;
      end Execute_Recover;

      procedure Set_Inch_Units (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Units := Inch_Units_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_Inch_Units;

      procedure Set_Millimeter_Units (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Units := Millimeter_Units_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_Millimeter_Units;

      procedure Execute_Save_Current_Position (Planner : Planner_Interface'Class; S : Gcode_Integer_Or_No_Value) is
         Slot : constant Gcode_Arguments.Argument_Integer :=
           (case S.Kind is
              when Gcode_No_Value_Present => 0,
              when Gcode_Value_Present    => S.Value);
         Saved : Position := Planner.Get_Last_Position;
      begin
         --  G61 restores E logically without moving the extruder, so E is saved as the logical position, which differs
         --  from the physical E after G92 E, flow scaling or volumetric moves.
         Saved (E_Axis) := Logical_Position_From_Physical (Saved, Planned_State) (E_Axis);
         --  The Z hop belongs to the retraction state rather than the position, so it is left out of the saved Z. G61
         --  adds the hop active when it runs, which keeps G11 lowering Z to the saved height.
         Saved (Z_Axis) := Unhopped_Physical_Z (Saved (Z_Axis), Planned_State, Planner.Get_Last_Kinematic_Parameters);
         Queue_Stored_Position_Update
           (Planner,
            (Kind           => Save_Stored_Position,
             Anchor_ID      => 0,
             Saved_Slot     => Slot,
             Saved_Position => Saved));
      end Execute_Save_Current_Position;

      procedure Execute_Delete_Stored_Position (Planner : Planner_Interface'Class; D : Gcode_Integer_Or_No_Value) is
      begin
         if D.Kind = Gcode_No_Value_Present then
            Queue_Stored_Position_Update (Planner, (Kind => Delete_All_Stored_Positions, Anchor_ID => 0));
         else
            declare
               Slot : constant Gcode_Arguments.Argument_Integer := D.Value;
            begin
               Queue_Stored_Position_Update
                 (Planner, (Kind => Delete_Stored_Position, Anchor_ID => 0, Deleted_Slot => Slot));
            end;
         end if;
      end Execute_Delete_Stored_Position;

      procedure Execute_Return_To_Saved_Position
        (Planner : Planner_Interface'Class;
         F       : Gcode_Optional_Float;
         S       : Gcode_Optional_Integer_Or_No_Value;
         X       : Gcode_Optional_Float_Or_No_Value;
         Y       : Gcode_Optional_Float_Or_No_Value;
         Z       : Gcode_Optional_Float_Or_No_Value;
         E       : Gcode_Optional_Float_Or_No_Value)
      is
         Slot              : constant Gcode_Arguments.Argument_Integer :=
           (case S.Kind is
              when Gcode_Value_Not_Present | Gcode_No_Value_Present => 0,
              when Gcode_Value_Present                              => S.Value);
         Any_Axis          : constant Boolean :=
           X.Kind /= Gcode_Value_Not_Present
           or else Y.Kind /= Gcode_Value_Not_Present
           or else Z.Kind /= Gcode_Value_Not_Present
           or else E.Kind /= Gcode_Value_Not_Present;
         Physical_Position : Position := Planner.Get_Last_Position;
         Logical_Position  : Position := Logical_Position_From_Physical (Physical_Position, Planned_State);
         Target_Physical   : Position;
         Restore_Feedrate  : Velocity := Planned_State.Feedrate * Planned_State.Feedrate_Scale;
         Restores_Z        : Boolean := False;
         Restored_Z        : Length := 0.0 * mm;
         --  The restored Z without the Z hop, where G11 lowers it to.

         procedure Restore_Axis (Axis : Axis_Name; Arg : Gcode_Optional_Float_Or_No_Value);

         procedure Restore_Axis (Axis : Axis_Name; Arg : Gcode_Optional_Float_Or_No_Value) is
            Offset : constant Length :=
              (if Arg.Kind = Gcode_Value_Present
               then To_Current_Units_Axis_Position (Arg.Value, Axis, Planned_State)
               else 0.0 * mm);
         begin
            if Axis = E_Axis then
               --  The logical E is set once the move is queued, so a rejected restore leaves it alone.
               Logical_Position (E_Axis) := Planned_Stored_Positions (Slot).Pos (E_Axis) + Offset;
            elsif Axis = Z_Axis then
               --  The saved Z leaves out the Z hop. An axis that is not restored keeps its current position, which
               --  already includes the hop.
               Restores_Z := True;
               Restored_Z := Planned_Stored_Positions (Slot).Pos (Axis) + Offset;
               Target_Physical (Axis) := Restored_Z + Planned_State.Current_Z_Hop;
            else
               Target_Physical (Axis) := Planned_Stored_Positions (Slot).Pos (Axis) + Offset;
            end if;
         end Restore_Axis;
      begin
         if not Planned_Stored_Positions (Slot).Present then
            raise Gcode_Bad_Inputs_Error with "Saved position slot " & Slot'Image & " does not contain a position.";
         end if;

         if F.Present then
            Restore_Feedrate := To_Current_Units_Feedrate (F.Value, Planned_State.Units);
            if Restore_Feedrate <= 0.0 * mm / min then
               raise Gcode_Bad_Inputs_Error with "F feedrate must be greater than zero.";
            end if;
         end if;

         Target_Physical := Physical_Position;

         if Any_Axis then
            if X.Kind /= Gcode_Value_Not_Present then
               Restore_Axis (X_Axis, X);
            end if;
            if Y.Kind /= Gcode_Value_Not_Present then
               Restore_Axis (Y_Axis, Y);
            end if;
            if Z.Kind /= Gcode_Value_Not_Present then
               Restore_Axis (Z_Axis, Z);
            end if;
            if E.Kind /= Gcode_Value_Not_Present then
               Restore_Axis (E_Axis, E);
            end if;
         else
            Restore_Axis (X_Axis, (Kind => Gcode_No_Value_Present));
            Restore_Axis (Y_Axis, (Kind => Gcode_No_Value_Present));
            Restore_Axis (Z_Axis, (Kind => Gcode_No_Value_Present));
            Restore_Axis (E_Axis, (Kind => Gcode_No_Value_Present));
         end if;

         --  Offsets and the Z hop can move a restored axis outside the workspace.
         Validate_Corner_If_Moved (Physical_Position, Target_Physical, Planner.Get_Last_Kinematic_Parameters);
         --  G11 lowers a restored Z by the hop, so it must be inside the workspace without the hop as well, or G11
         --  could not finish the restore.
         if Restores_Z and then Planned_State.Current_Z_Hop /= 0.0 * mm and then Target_Physical /= Physical_Position
         then
            Validate_Position
              ([Target_Physical with delta Z_Axis => Restored_Z], Planner.Get_Last_Kinematic_Parameters);
         end if;
         Validate_Homed_If_Moved (Planner, Physical_Position, Target_Physical);
         Planner.Validate_Extrusion (Target_Physical (E_Axis) - Physical_Position (E_Axis));

         Ensure_Can_Queue_Planned_State (Planner);

         declare
            Rebased : Boolean;
         begin
            Rebase_E_At_Stop (Planner, Rebased);
            if Rebased then
               Execute_Return_To_Saved_Position (Planner, F, S, X, Y, Z, E);
               return;
            end if;
         end;

         Add_Corner_If_Moved (Planner, Physical_Position, Target_Physical, Restore_Feedrate);

         if Restores_Z and then Planned_State.Current_Z_Hop /= 0.0 * mm then
            --  G11 then lowers Z to the restored Z that was checked above.
            Planned_State.Unhopped_Z := Restored_Z;
         end if;
         Set_Logical_E (Planned_State, Logical_Position (E_Axis), Physical_Position (E_Axis));
         Maybe_Queue_Planned_State (Planner);
      end Execute_Return_To_Saved_Position;

      procedure Set_Absolute_Positioning (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Positioning := Absolute_Positioning_Mode;
         Planned_State.E_Positioning := Follow_XYZ_Positioning_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_Absolute_Positioning;

      procedure Set_Relative_Positioning (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Positioning := Relative_Positioning_Mode;
         Planned_State.E_Positioning := Follow_XYZ_Positioning_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_Relative_Positioning;

      procedure Set_Virtual_Position_State
        (Planner : Planner_Interface'Class;
         X       : Gcode_Optional_Float;
         Y       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float;
         E       : Gcode_Optional_Float)
      is
         Physical_Position : constant Position := Planner.Get_Last_Position;

         procedure Set_Axis (Axis : Axis_Name; Arg : Gcode_Optional_Float);

         procedure Set_Axis (Axis : Axis_Name; Arg : Gcode_Optional_Float) is
         begin
            if Arg.Present then
               if Axis = E_Axis then
                  Set_Logical_E
                    (Planned_State,
                     To_Current_Units_Axis_Position (Arg.Value, Axis, Planned_State),
                     Physical_Position (Axis));
               else
                  Planned_State.G92_Offset (Axis) :=
                    To_Current_Units_Axis_Position (Arg.Value, Axis, Planned_State) - Physical_Position (Axis);
               end if;
               if Axis = Z_Axis then
                  Planned_State.G92_Offset (Axis) := Planned_State.G92_Offset (Axis) + Planned_State.Current_Z_Hop;
               end if;
            end if;
         end Set_Axis;
      begin
         Set_Axis (X_Axis, X);
         Set_Axis (Y_Axis, Y);
         Set_Axis (Z_Axis, Z);
         Set_Axis (E_Axis, E);
         Maybe_Queue_Planned_State (Planner);
      end Set_Virtual_Position_State;

      procedure Set_E_Axis_Absolute (Planner : Planner_Interface'Class) is
      begin
         Planned_State.E_Positioning := Absolute_E_Positioning_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_E_Axis_Absolute;

      procedure Set_E_Axis_Relative (Planner : Planner_Interface'Class) is
      begin
         Planned_State.E_Positioning := Relative_E_Positioning_Mode;
         Maybe_Queue_Planned_State (Planner);
      end Set_E_Axis_Relative;

      procedure Apply_Volumetric_Settings
        (Planner : Planner_Interface'Class;
         D       : Gcode_Optional_Float_Or_No_Value;
         S       : Gcode_Optional_Integer_Or_No_Value)
      is
         Diameter : constant Length := Optional_Float_Length (D, Planned_State.Units);
         Enabled  : Boolean := Planned_State.Volumetric_Enabled;
         Previous : constant Motion_State := Planned_State;
      begin
         if D.Kind /= Gcode_Value_Not_Present then
            if Diameter < 0.0 * mm
              or else Diameter > 1.0E100 * mm
              or else (Diameter > 0.0 * mm and then Diameter < 1.0E-100 * mm)
            then
               raise Gcode_Bad_Inputs_Error with "Filament diameter must be zero or between 1.0E-100 and 1.0E100 mm.";
            end if;
            Enabled := Diameter > 0.0 * mm;
         end if;

         if S.Kind /= Gcode_Value_Not_Present then
            Enabled := S.Kind = Gcode_No_Value_Present or else S.Value /= 0;
         end if;
         if D.Kind /= Gcode_Value_Not_Present and then Diameter = 0.0 * mm then
            Enabled := False;
         end if;

         if D.Kind /= Gcode_Value_Not_Present and then Diameter > 0.0 * mm then
            Planned_State.Filament_Diameter := Diameter;
            Number_Setting_Change (Filament_Diameter_Setting);
         end if;
         Planned_State.Volumetric_Enabled := Enabled;
         Number_Setting_Change (Volumetric_Enabled_Setting);
         Keep_Logical_E (Planner, Previous);
         Maybe_Queue_Planned_State (Planner);
      end Apply_Volumetric_Settings;

      function Volumetric_Settings_Report return Virtual_String is
         Unit : constant String := (if Planned_State.Units = Inch_Units_Mode then "in" else "mm");
      begin
         return
           +("M200: S = "
             & (if Planned_State.Volumetric_Enabled then "1" else "0")
             & ", D = "
             & Trimmed_Image (Planned_State.Filament_Diameter / Unit_Scale (Planned_State.Units))
             & " "
             & Unit);
      end Volumetric_Settings_Report;

      procedure Apply_Retraction_Settings
        (Planner : Planner_Interface'Class;
         F       : Gcode_Optional_Float;
         S       : Gcode_Optional_Float;
         Z       : Gcode_Optional_Float)
      is
         New_Retract_Feedrate : constant Velocity :=
           (if F.Present then To_Current_Units_Feedrate (F.Value, Planned_State.Units) else 0.0 * mm / min);
         New_Retract_Length   : constant Length :=
           (if S.Present then To_Current_Units_Length (S.Value, Planned_State.Units) else 0.0 * mm);
         New_Retract_Z_Lift   : constant Length :=
           (if Z.Present then To_Current_Units_Length (Z.Value, Planned_State.Units) else 0.0 * mm);
      begin
         --  Nothing restores Planned_State when a command is rejected, so every argument is checked before any is set.
         if F.Present and then New_Retract_Feedrate <= 0.0 * mm / min then
            raise Gcode_Bad_Inputs_Error with "F retract feedrate must be greater than zero.";
         end if;
         if S.Present and then New_Retract_Length < 0.0 * mm then
            raise Gcode_Bad_Inputs_Error with "S retract length must be greater than or equal to zero.";
         end if;
         if Z.Present and then New_Retract_Z_Lift < 0.0 * mm then
            raise Gcode_Bad_Inputs_Error with "Z lift must be greater than or equal to zero.";
         end if;

         if F.Present then
            Planned_State.Retract_Feedrate := New_Retract_Feedrate;
            Number_Setting_Change (Retract_Feedrate_Setting);
         end if;
         if S.Present then
            Planned_State.Retract_Length := New_Retract_Length;
            Number_Setting_Change (Retract_Length_Setting);
         end if;
         if Z.Present then
            Planned_State.Retract_Z_Lift := New_Retract_Z_Lift;
            Number_Setting_Change (Retract_Z_Lift_Setting);
         end if;
         Maybe_Queue_Planned_State (Planner);
      end Apply_Retraction_Settings;

      procedure Apply_Recover_Settings
        (Planner : Planner_Interface'Class; F : Gcode_Optional_Float; S : Gcode_Optional_Float) is
      begin
         if F.Present then
            declare
               New_Recover_Feedrate : constant Velocity := To_Current_Units_Feedrate (F.Value, Planned_State.Units);
            begin
               if New_Recover_Feedrate <= 0.0 * mm / min then
                  raise Gcode_Bad_Inputs_Error with "F recover feedrate must be greater than zero.";
               end if;
               Planned_State.Recover_Feedrate := New_Recover_Feedrate;
               Number_Setting_Change (Recover_Feedrate_Setting);
            end;
         end if;
         if S.Present then
            Planned_State.Recover_Extra_Length := To_Current_Units_Length (S.Value, Planned_State.Units);
            Number_Setting_Change (Recover_Extra_Length_Setting);
         end if;
         Maybe_Queue_Planned_State (Planner);
      end Apply_Recover_Settings;

      procedure Set_Auto_Retract_State (Planner : Planner_Interface'Class; S : Gcode_Arguments.Argument_Integer) is
      begin
         Planned_State.Auto_Retract_Enabled := S /= 0;
         Maybe_Queue_Planned_State (Planner);
      end Set_Auto_Retract_State;

      procedure Apply_Set_Feedrate_Percentage (Planner : Planner_Interface'Class; S : Dimensionless) is
      begin
         if S <= 0.0 then
            raise Gcode_Bad_Inputs_Error with "S feedrate percentage must be greater than zero.";
         end if;
         Planned_State.Feedrate_Scale := S / 100.0;
         Maybe_Queue_Planned_State (Planner);
      end Apply_Set_Feedrate_Percentage;

      procedure Apply_Backup_Feedrate_Percentage (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Backup_Feedrate_Scale := Planned_State.Feedrate_Scale;
         Maybe_Queue_Planned_State (Planner);
      end Apply_Backup_Feedrate_Percentage;

      procedure Apply_Restore_Feedrate_Percentage (Planner : Planner_Interface'Class) is
      begin
         Planned_State.Feedrate_Scale := Planned_State.Backup_Feedrate_Scale;
         Maybe_Queue_Planned_State (Planner);
      end Apply_Restore_Feedrate_Percentage;

      procedure Apply_Set_Flow_Percentage (Planner : Planner_Interface'Class; S : Dimensionless) is
         Previous : constant Motion_State := Planned_State;
      begin
         if S <= 0.0 then
            raise Gcode_Bad_Inputs_Error with "Flow percentage must be greater than zero.";
         end if;
         --  The same range as Default_Flow_Scale, which keeps E_Multiplier positive and finite. Written as a negated
         --  comparison so that a NaN percentage is refused.
         if not (S >= 1.0E-98 and then S <= 1.0E102) then
            raise Gcode_Bad_Inputs_Error with "Flow percentage must be between 1.0E-98 and 1.0E102.";
         end if;
         Planned_State.Flow_Scale := S / 100.0;
         Keep_Logical_E (Planner, Previous);
         Maybe_Queue_Planned_State (Planner);
      end Apply_Set_Flow_Percentage;

      function Stored_Positions_Report return Virtual_String is
         Result : Virtual_String := "";
         Any    : Boolean := False;
      begin
         for Slot in Gcode_Arguments.Argument_Integer loop
            if Planned_Stored_Positions (Slot).Present then
               if Any then
                  Result.Append (VSS.Characters.Latin.Line_Feed);
               end if;
               Result.Append
                 (Position_Report
                    ("Slot " & Slot'Image & ": ", Planned_Stored_Positions (Slot).Pos, Planned_State));
               Any := True;
            end if;
         end loop;

         if Any then
            return Result;
         else
            return "No saved positions.";
         end if;
      end Stored_Positions_Report;

      function Retraction_Settings_Report return Virtual_String is
         Scale : constant Length := Unit_Scale (Planned_State.Units);
         Unit  : constant String :=
           (case Planned_State.Units is
              when Millimeter_Units_Mode => "mm",
              when Inch_Units_Mode       => "in");
      begin
         return
           +("M207: S = "
             & Trimmed_Image (Planned_State.Retract_Length / Scale)
             & " "
             & Unit
             & ", F = "
             & Trimmed_Image (Planned_State.Retract_Feedrate / (Scale / min))
             & " "
             & Unit
             & "/min, Z = "
             & Trimmed_Image (Planned_State.Retract_Z_Lift / Scale)
             & " "
             & Unit);
      end Retraction_Settings_Report;

      function Recover_Settings_Report return Virtual_String is
         Scale : constant Length := Unit_Scale (Planned_State.Units);
         Unit  : constant String :=
           (case Planned_State.Units is
              when Millimeter_Units_Mode => "mm",
              when Inch_Units_Mode       => "in");
      begin
         return
           +("M208: S = "
             & Trimmed_Image (Planned_State.Recover_Extra_Length / Scale)
             & " "
             & Unit
             & ", F = "
             & Trimmed_Image (Planned_State.Recover_Feedrate / (Scale / min))
             & " "
             & Unit
             & "/min");
      end Recover_Settings_Report;

      function Auto_Retract_Report return Virtual_String is
      begin
         return +("M209: S = " & (if Planned_State.Auto_Retract_Enabled then "1" else "0"));
      end Auto_Retract_Report;

      function Feedrate_Scale_Report return Virtual_String is
      begin
         return +("M220: S = " & Trimmed_Image (Planned_State.Feedrate_Scale * 100.0) & "%");
      end Feedrate_Scale_Report;

      function Flow_Scale_Report return Virtual_String is
      begin
         return +("M221: S = " & Trimmed_Image (Planned_State.Flow_Scale * 100.0) & "%");
      end Flow_Scale_Report;

      procedure Handle_Pause (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) is
         Pause_Position : constant Position := Context.Get_Pause_Position;
      begin
         if Config.Pause_Park.Kind in Relative_Park_Move | Absolute_Park_Move then
            declare
               Params        : constant Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
               Target        : constant Position :=
                 Park_Position
                   (Config.Pause_Park, Pause_Position, Params, Movable => Park_Movable_Axes (Planner, Context));
               --  An axis the park does not move stays at its pause coordinate, which may be outside the workspace if
               --  it is unhomed. Every park corner is then outside it too, and the planner's check would stop the
               --  machine, so skip that check. The corners combine pause coordinates, where the machine already is,
               --  with the target's, which Park_Position checked.
               Ignore_Bounds : constant Boolean := not Motion_Planner.Position_Is_In_Bounds (Pause_Position, Params);
               Feed          : constant Velocity := Park_Feedrate (Config.Pause_Park);
               Current       : Position := Pause_Position;
               Next          : Position := Current;
            begin
               --  Initialize rejects an E offset beyond the extrusion-only limit, and this E move is the offset, or
               --  less once clipped, so neither it nor the return is checked again. A rejection here would stop the
               --  machine, and rounding can put the moved distance just over the limit when the offset is at it.
               Next (E_Axis) := Target (E_Axis);
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);

               Next := Current;
               Next (Z_Axis) := Target (Z_Axis);
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);

               Next := Target;
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);
            end;
         end if;
      end Handle_Pause;

      procedure Handle_Resume (Planner : Prunt.Module_Types.Planner_Interface'Class; Context : Pause_Context'Class) is
         Pause_Position : constant Position := Context.Get_Pause_Position;
      begin
         if Config.Pause_Park.Kind in Relative_Park_Move | Absolute_Park_Move then
            declare
               --  As for the park, an axis it did not move is still at its pause coordinate, which may be outside the
               --  workspace. Returning moves only the axes the park moved, so it needs no homing or motor check of its
               --  own.
               Ignore_Bounds : constant Boolean :=
                 not Motion_Planner.Position_Is_In_Bounds (Pause_Position, Planner.Get_Last_Kinematic_Parameters);
               Feed          : constant Velocity := Park_Return_Feedrate (Config.Pause_Park);
               Current       : Position := Planner.Get_Last_Position;
               Next          : Position := Current;
            begin
               --  The extruder may have cooled below its cold extrusion minimum since the park moved E, and the step
               --  generator would stop the machine at the E return. Context.Extrusion_Is_Allowed predates the other
               --  modules' resume work, such as a reheat, so wait on the measured temperature after that work instead.
               --  Waiting before any return move keeps the toolhead at the park rather than over the print.
               if Current (E_Axis) /= Pause_Position (E_Axis) then
                  Planner.Flush (Park_Return_Extrusion_Wait_Event'(null record));
               end if;

               --  The E return undoes the park's E move, which Initialize keeps within the extrusion-only limit, as
               --  Handle_Pause describes.
               Next (X_Axis) := Pause_Position (X_Axis);
               Next (Y_Axis) := Pause_Position (Y_Axis);
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);

               Next := Current;
               Next (Z_Axis) := Pause_Position (Z_Axis);
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);

               Next := Current;
               Next (E_Axis) := Pause_Position (E_Axis);
               Add_Corner_If_Moved (Planner, Current, Next, Feed, Ignore_Bounds);
            end;
         end if;

         Update_Status (Status_Setters, Status_Emitter, Committed_State);
      end Handle_Resume;

   end Module_Instance;

   procedure Rapid_Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Linear_Move
        (Planner => Planner, X => X, Y => Y, Z => Z, E => E, F => F, Rapid => True);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Rapid_Linear_Move;

   procedure Jog
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Axis     : Axis_Name;
      Distance : Length;
      Feedrate : Velocity) is
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Jog
        (Planner => Planner, Axis => Axis, Distance => Distance, Feedrate => Feedrate);
   end Jog;

   procedure Linear_Move
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Linear_Move
        (Planner => Planner, X => X, Y => Y, Z => Z, E => E, F => F, Rapid => False);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Linear_Move;

   procedure Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float;
      I        : Gcode_Optional_Float;
      J        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Arc_Move
        (Planner     => Planner,
         X           => X,
         Y           => Y,
         Z           => Z,
         E           => E,
         F           => F,
         Clockwise   => True,
         Offset_Form => True,
         I           => I,
         J           => J,
         R           => 0.0);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Clockwise_Arc_Move_Offset_Form;

   procedure Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float;
      R        : Dimensionless)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Arc_Move
        (Planner     => Planner,
         X           => X,
         Y           => Y,
         Z           => Z,
         E           => E,
         F           => F,
         Clockwise   => True,
         Offset_Form => False,
         I           => (Present => False),
         J           => (Present => False),
         R           => R);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Clockwise_Arc_Move_Radius_Form;

   procedure Counter_Clockwise_Arc_Move_Offset_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float;
      I        : Gcode_Optional_Float;
      J        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Arc_Move
        (Planner     => Planner,
         X           => X,
         Y           => Y,
         Z           => Z,
         E           => E,
         F           => F,
         Clockwise   => False,
         Offset_Form => True,
         I           => I,
         J           => J,
         R           => 0.0);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Counter_Clockwise_Arc_Move_Offset_Form;

   procedure Counter_Clockwise_Arc_Move_Radius_Form
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      F        : Gcode_Optional_Float;
      R        : Dimensionless)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Arc_Move
        (Planner     => Planner,
         X           => X,
         Y           => Y,
         Z           => Z,
         E           => E,
         F           => F,
         Clockwise   => False,
         Offset_Form => False,
         I           => (Present => False),
         J           => (Present => False),
         R           => R);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Counter_Clockwise_Arc_Move_Radius_Form;

   procedure Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Retract (Planner => Planner, S => S);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Retract;

   procedure Recover
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Recover (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Recover;

   procedure Inch_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_Inch_Units (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Inch_Units;

   procedure Millimeter_Units
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_Millimeter_Units (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Millimeter_Units;

   procedure Save_Current_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Integer_Or_No_Value)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Save_Current_Position (Planner => Planner, S => S);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Save_Current_Position;

   procedure Delete_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Integer_Or_No_Value)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Delete_Stored_Position (Planner => Planner, D => D);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Delete_Stored_Position;

   procedure Move_To_Stored_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      Q        : Gcode_Integer_Or_No_Value;
      F        : Gcode_Optional_Float;
      X        : Gcode_Optional_Float_Or_No_Value;
      Y        : Gcode_Optional_Float_Or_No_Value;
      Z        : Gcode_Optional_Float_Or_No_Value;
      E        : Gcode_Optional_Float_Or_No_Value)
   is
      S : Gcode_Optional_Integer_Or_No_Value := (Kind => Gcode_Value_Present, Value => 0);
   begin
      if Q.Kind = Gcode_Value_Present then
         S.Value := Q.Value;
      end if;

      Return_To_Saved_Position
        (This => This, Self_Ref => Self_Ref, Planner => Planner, F => F, S => S, X => X, Y => Y, Z => Z, E => E);
   end Move_To_Stored_Position;

   procedure Report_Stored_Positions
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Planner.Flush
        (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Stored_Positions_Report));
   end Report_Stored_Positions;

   procedure Return_To_Saved_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      S        : Gcode_Optional_Integer_Or_No_Value;
      X        : Gcode_Optional_Float_Or_No_Value;
      Y        : Gcode_Optional_Float_Or_No_Value;
      Z        : Gcode_Optional_Float_Or_No_Value;
      E        : Gcode_Optional_Float_Or_No_Value)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Execute_Return_To_Saved_Position
        (Planner => Planner, F => F, S => S, X => X, Y => Y, Z => Z, E => E);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Return_To_Saved_Position;

   procedure Absolute_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_Absolute_Positioning (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Absolute_Positioning;

   procedure Relative_Positioning
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_Relative_Positioning (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Relative_Positioning;

   procedure Set_Virtual_Position
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_Virtual_Position_State
        (Planner => Planner, X => X, Y => Y, Z => Z, E => E);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Set_Virtual_Position;

   procedure E_Axis_Absolute
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_E_Axis_Absolute (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end E_Axis_Absolute;

   procedure E_Axis_Relative
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Set_E_Axis_Relative (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end E_Axis_Relative;

   procedure Volumetric_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      D        : Gcode_Optional_Float_Or_No_Value;
      S        : Gcode_Optional_Integer_Or_No_Value;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      pragma Unreferenced (This);
   begin
      Validate_Tool_Zero (T);
      if D.Kind = Gcode_Value_Not_Present and then S.Kind = Gcode_Value_Not_Present then
         Planner.Flush
           (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Volumetric_Settings_Report));
      else
         Module_Instance (Self_Ref.Get.Element.all).Apply_Volumetric_Settings (Planner, D, S);
      end if;
   end Volumetric_Settings;

   procedure Retraction_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      S        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      if not F.Present and then not S.Present and then not Z.Present then
         Planner.Flush
           (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Retraction_Settings_Report));
      else
         Module_Instance (Self_Ref.Get.Element.all).Apply_Retraction_Settings
           (Planner => Planner, F => F, S => S, Z => Z);
         --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
         --  planner. Other modules should normally not do this.
      end if;
   end Retraction_Settings;

   procedure Recover_Settings
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      F        : Gcode_Optional_Float;
      S        : Gcode_Optional_Float)
   is
      pragma Unreferenced (This);
   begin
      if not F.Present and then not S.Present then
         Planner.Flush
           (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Recover_Settings_Report));
      else
         Module_Instance (Self_Ref.Get.Element.all).Apply_Recover_Settings (Planner => Planner, F => F, S => S);
         --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
         --  planner. Other modules should normally not do this.
      end if;
   end Recover_Settings;

   procedure Set_Auto_Retract
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Gcode_Optional_Integer)
   is
      pragma Unreferenced (This);
   begin
      if S.Present then
         Module_Instance (Self_Ref.Get.Element.all).Set_Auto_Retract_State (Planner => Planner, S => S.Value);
      else
         Planner.Flush
           (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Auto_Retract_Report));
      end if;
   end Set_Auto_Retract;

   procedure Set_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless)
   is
      pragma Unreferenced (This);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Apply_Set_Feedrate_Percentage (Planner => Planner, S => S);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Set_Feedrate_Percentage;

   procedure Backup_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      B        : Gcode_No_Value)
   is
      pragma Unreferenced (This, B);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Apply_Backup_Feedrate_Percentage (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Backup_Feedrate_Percentage;

   procedure Restore_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      R        : Gcode_No_Value)
   is
      pragma Unreferenced (This, R);
   begin
      Module_Instance (Self_Ref.Get.Element.all).Apply_Restore_Feedrate_Percentage (Planner);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Restore_Feedrate_Percentage;

   procedure Report_Feedrate_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class)
   is
      pragma Unreferenced (This);
   begin
      Planner.Flush
        (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Feedrate_Scale_Report));
   end Report_Feedrate_Percentage;

   procedure Set_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      pragma Unreferenced (This);
   begin
      Validate_Tool_Zero (T);
      Module_Instance (Self_Ref.Get.Element.all).Apply_Set_Flow_Percentage (Planner => Planner, S => S);
      --  We need to bypass the usual enqueue/execute separation since we have state that needs to be fed into the
      --  planner. Other modules should normally not do this.
   end Set_Flow_Percentage;

   procedure Report_Flow_Percentage
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      pragma Unreferenced (This);
   begin
      Validate_Tool_Zero (T);
      Planner.Flush (Motion_Report_Event'(Message => Module_Instance (Self_Ref.Get.Element.all).Flow_Scale_Report));
   end Report_Flow_Percentage;

end Prunt.Default_Modules.Motion;
