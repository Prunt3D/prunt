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

with Ada.Numerics.Generic_Elementary_Functions;
with Prunt.JSON;
with Prunt.Default_Modules.Kinematics.Config_Conversions;
with Prunt.Default_Modules.Kinematics.Config_Paths;

package body Prunt.Default_Modules.Kinematics is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;
   package My_Config_Conversions is new Config_Conversions;
   package Angle_Math is new Ada.Numerics.Generic_Elementary_Functions (Angle);
   package Dimensionless_Math is new Ada.Numerics.Generic_Elementary_Functions (Dimensionless);

   function Kinematics_Kind_Config_Path return Config.Config_Path
   is (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Kind);

   function Tower_Angle_Config_Path (Tower : Delta_Tower_Name) return Config.Config_Path
   is (case Tower is
         when Transforms.Tower_A => My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Tower_A.Angle,
         when Transforms.Tower_B => My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Tower_B.Angle,
         when Transforms.Tower_C => My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Tower_C.Angle);

   function Tower_Letter (Tower : Delta_Tower_Name) return String
   is (case Tower is
         when Transforms.Tower_A => "A",
         when Transforms.Tower_B => "B",
         when Transforms.Tower_C => "C");

   type Limit_Kind is (Velocity_Limit, Acceleration_Limit, Jerk_Limit, Snap_Limit, Crackle_Limit);
   --  The axial limits which M203 and M205 change at runtime.

   function Is_Changed (Updates : Runtime_Kinematics_Updates; Kind : Limit_Kind; Axis : Axis_Name) return Boolean
   is (case Kind is
         when Velocity_Limit     => Updates.Has_Axial_Velocity_Limit (Axis),
         when Acceleration_Limit => Updates.Has_Axial_Acceleration_Limit (Axis),
         when Jerk_Limit         => Updates.Has_Axial_Jerk_Limit (Axis),
         when Snap_Limit         => Updates.Has_Axial_Snap_Limit (Axis),
         when Crackle_Limit      => Updates.Has_Axial_Crackle_Limit (Axis));
   --  Return whether Updates changes the given limit.

   function Limit_Config_Path (Kind : Limit_Kind; Axis : Axis_Name) return Config.Config_Data_Paths.Vector
   is (case Kind is
         when Velocity_Limit     => My_Config_Paths.Root.Kinematics.Axial_Velocity_Limits (Axis).Path,
         when Acceleration_Limit => My_Config_Paths.Root.Kinematics.Axial_Acceleration_Limits (Axis).Path,
         when Jerk_Limit         => My_Config_Paths.Root.Kinematics.Axial_Jerk_Limits (Axis).Path,
         when Snap_Limit         => My_Config_Paths.Root.Kinematics.Axial_Snap_Limits (Axis).Path,
         when Crackle_Limit      => My_Config_Paths.Root.Kinematics.Axial_Crackle_Limits (Axis).Path);
   --  Return the configuration path of the given limit.

   function Limit_Name (Kind : Limit_Kind) return String
   is (case Kind is
         when Velocity_Limit     => "velocity",
         when Acceleration_Limit => "acceleration",
         when Jerk_Limit         => "jerk",
         when Snap_Limit         => "snap",
         when Crackle_Limit      => "crackle");
   --  Return the name of the given limit for error messages.

   function Changed_Limit_Paths (Updates : Runtime_Kinematics_Updates) return Config.Config_Data_Path_Vectors.Vector;
   --  Return the configuration path of each limit which Updates changes.

   function Changed_Limit_Paths (Updates : Runtime_Kinematics_Updates) return Config.Config_Data_Path_Vectors.Vector is
   begin
      return Result : Config.Config_Data_Path_Vectors.Vector do
         for Kind in Limit_Kind loop
            for Axis in Axis_Name loop
               if Is_Changed (Updates, Kind, Axis) then
                  Result.Append (Limit_Config_Path (Kind, Axis));
               end if;
            end loop;
         end loop;
      end return;
   end Changed_Limit_Paths;

   procedure Reject_Overridden_Limits (This : Module_Instance; Updates : Runtime_Kinematics_Updates);
   --  Raise Gcode_Bad_Inputs_Error if Updates changes a limit which a configuration override fixes. Applying such a
   --  change at the end of the block would raise outside of g-code handling.

   procedure Reject_Overridden_Limits (This : Module_Instance; Updates : Runtime_Kinematics_Updates) is
   begin
      for Kind in Limit_Kind loop
         for Axis in Axis_Name loop
            if Is_Changed (Updates, Kind, Axis) and then This.Is_Overridden (Limit_Config_Path (Kind, Axis)) then
               raise Gcode_Bad_Inputs_Error
                 with
                   "The "
                   & Axis'Image
                   & " "
                   & Limit_Name (Kind)
                   & " limit is fixed by a configuration override and cannot be changed.";
            end if;
         end loop;
      end loop;
   end Reject_Overridden_Limits;

   overriding
   procedure Process_After_Block (This : Kinematics_Config_Update; Context : Block_End_Context'Class) is
      pragma Unreferenced (Context);

      Instance : Module_Instance renames Module_Instance (This.Module_Instance_Ref.Get.Element.all);
   begin
      Instance.Apply_Runtime_Config (This.Updates);
   end Process_After_Block;

   Largest_Limits : constant Motion_Planner.Motion_Limits :=
     (Tangential_Acceleration_Max => Derivative_Limit_Max * mm / s**2,
      Tangential_Jerk_Max         => Derivative_Limit_Max * mm / s**3,
      Tangential_Snap_Max         => Derivative_Limit_Max * mm / s**4,
      Tangential_Crackle_Max      => Derivative_Limit_Max * mm / s**5,
      Axial_Acceleration_Maxes    => [others => Derivative_Limit_Max * mm / s**2],
      Axial_Jerk_Maxes            => [others => Derivative_Limit_Max * mm / s**3],
      Axial_Snap_Maxes            => [others => Derivative_Limit_Max * mm / s**4],
      Axial_Crackle_Maxes         => [others => Derivative_Limit_Max * mm / s**5],
      others                      => <>);
   --  Caps which lower nothing but a derivative limit above Derivative_Limit_Max. The velocity caps are the defaults,
   --  the largest representable speed.

   function Bounded_Limits (Params : Motion_Planner.Kinematic_Parameters) return Motion_Planner.Kinematic_Parameters
   is (Motion_Planner.Capped_Parameters (Params, Largest_Limits));
   --  The planner's own capping, which takes the lower of each limit and its cap and so returns a limit which is not
   --  above its cap as it is.

   procedure Find_Slow_Limits
     (Params : Motion_Planner.Kinematic_Parameters; Report : not null access procedure (Problem : Slow_Limit))
   is
      B : constant Dimensionless := Reach_Time / s;

      Factors : constant array (Limited_Derivative) of Dimensionless :=
        [Acceleration_Limit => B, Jerk_Limit => B**2, Snap_Limit => 2.0 * B**3, Crackle_Limit => 8.0 * B**4];
      --  How many times its limit a speed may be.

      Tangential_Speed : constant Dimensionless := Params.Tangential_Velocity_Max / (mm / s);

      Largest_Axial_Speed : Dimensionless := 0.0;
      Squares             : Dimensionless := 0.0;
      Diagonal_Speed      : Dimensionless := 0.0;
      --  The fastest speed along any direction which the axial velocity limits allow together: every axis at its
      --  limit at once. With Ignore_E_In_XYZE, a move with XYZ travel is measured in XYZ alone and an E-only move in
      --  E, so it is the faster of XYZ at their limits together and E at its own.

      function In_Diagonal (Axis : Axis_Name) return Boolean
      is (Axis /= E_Axis or else not Params.Ignore_E_In_XYZE);

      procedure Check (Problem : Slow_Limit);
      --  Report Problem, with its minimum filled in, if its limit is slow for its top speed.

      procedure Check (Problem : Slow_Limit) is
         Minimum : constant Dimensionless := (Problem.Top_Speed / (mm / s)) / Factors (Problem.Derivative);
      begin
         --  Written as a negated comparison so that NaN fails as well.
         if not (Minimum <= Problem.Limit) then
            Report ((Problem with delta Minimum => Minimum));
         end if;
      end Check;
   begin
      for Axis in Axis_Name when In_Diagonal (Axis) loop
         Largest_Axial_Speed := Dimensionless'Max (Largest_Axial_Speed, Params.Axial_Velocity_Maxes (Axis) / (mm / s));
      end loop;
      if Largest_Axial_Speed > 0.0 then
         --  Scaled before squaring so that limits near the largest representable value cannot overflow.
         for Axis in Axis_Name when In_Diagonal (Axis) loop
            Squares := @ + ((Params.Axial_Velocity_Maxes (Axis) / (mm / s)) / Largest_Axial_Speed)**2;
         end loop;
         Diagonal_Speed := Largest_Axial_Speed * Dimensionless_Math.Sqrt (Squares);
      end if;
      if not In_Diagonal (E_Axis) then
         Diagonal_Speed := Dimensionless'Max (Diagonal_Speed, Params.Axial_Velocity_Maxes (E_Axis) / (mm / s));
      end if;

      for Axis in Axis_Name loop
         declare
            Axial_Speed : constant Dimensionless := Params.Axial_Velocity_Maxes (Axis) / (mm / s);
            Top_Speed   : constant Velocity :=
              (if Axis = E_Axis and then Params.Ignore_E_In_XYZE
               then Axial_Speed
               else Dimensionless'Min (Axial_Speed, Tangential_Speed))
              * mm
              / s;
         begin
            Check
              ((Derivative => Acceleration_Limit,
                Tangential => False,
                Axis       => Axis,
                Limit      => Params.Axial_Acceleration_Maxes (Axis) / (mm / s**2),
                Top_Speed  => Top_Speed,
                Minimum    => 0.0));
            Check
              ((Derivative => Jerk_Limit,
                Tangential => False,
                Axis       => Axis,
                Limit      => Params.Axial_Jerk_Maxes (Axis) / (mm / s**3),
                Top_Speed  => Top_Speed,
                Minimum    => 0.0));
            Check
              ((Derivative => Snap_Limit,
                Tangential => False,
                Axis       => Axis,
                Limit      => Params.Axial_Snap_Maxes (Axis) / (mm / s**4),
                Top_Speed  => Top_Speed,
                Minimum    => 0.0));
            Check
              ((Derivative => Crackle_Limit,
                Tangential => False,
                Axis       => Axis,
                Limit      => Params.Axial_Crackle_Maxes (Axis) / (mm / s**5),
                Top_Speed  => Top_Speed,
                Minimum    => 0.0));
         end;
      end loop;

      declare
         Top_Speed : constant Velocity := Dimensionless'Min (Tangential_Speed, Diagonal_Speed) * mm / s;
      begin
         Check
           ((Derivative => Acceleration_Limit,
             Tangential => True,
             Axis       => <>,
             Limit      => Params.Tangential_Acceleration_Max / (mm / s**2),
             Top_Speed  => Top_Speed,
             Minimum    => 0.0));
         Check
           ((Derivative => Jerk_Limit,
             Tangential => True,
             Axis       => <>,
             Limit      => Params.Tangential_Jerk_Max / (mm / s**3),
             Top_Speed  => Top_Speed,
             Minimum    => 0.0));
         Check
           ((Derivative => Snap_Limit,
             Tangential => True,
             Axis       => <>,
             Limit      => Params.Tangential_Snap_Max / (mm / s**4),
             Top_Speed  => Top_Speed,
             Minimum    => 0.0));
         Check
           ((Derivative => Crackle_Limit,
             Tangential => True,
             Axis       => <>,
             Limit      => Params.Tangential_Crackle_Max / (mm / s**5),
             Top_Speed  => Top_Speed,
             Minimum    => 0.0));
      end;
   end Find_Slow_Limits;

   function Slow_Limit_Message (Problem : Slow_Limit) return String is
      Seconds : constant Dimensionless :=
        (Reach_Time / s)
        * (case Problem.Derivative is
             when Acceleration_Limit => 1.0,
             when Jerk_Limit         => 2.0,
             when Snap_Limit         => 4.0,
             when Crackle_Limit      => 8.0);
      --  How long the fastest ramp which a limit of Problem.Minimum alone allows takes to reach the top speed.

      Name : constant String :=
        (case Problem.Derivative is
           when Acceleration_Limit => "acceleration",
           when Jerk_Limit         => "jerk",
           when Snap_Limit         => "snap",
           when Crackle_Limit      => "crackle");

      Unit : constant String :=
        (case Problem.Derivative is
           when Acceleration_Limit => " mm/s^2",
           when Jerk_Limit         => " mm/s^3",
           when Snap_Limit         => " mm/s^4",
           when Crackle_Limit      => " mm/s^5");

      Axis : constant String :=
        (case Problem.Axis is
           when X_Axis => "X",
           when Y_Axis => "Y",
           when Z_Axis => "Z",
           when E_Axis => "E");

      Limiting_Setting : constant String := (if Problem.Tangential then "tangential" else Axis & " axis");
   begin
      return
        "The "
        & Limiting_Setting
        & " "
        & Name
        & " limit of "
        & Number_Image (Problem.Limit)
        & Unit
        & " is too low: the "
        & (if Problem.Tangential then "toolhead" else "axis")
        & " would need more than "
        & Number_Image (Seconds)
        & " seconds to reach its top speed of "
        & Number_Image (Problem.Top_Speed / (mm / s))
        & " mm/s."
        & (if Problem.Minimum <= Derivative_Limit_Max
           then " It must be at least " & Number_Image (Problem.Minimum, Round_Up => True) & Unit & " for that speed."
           else
             --  No limit the planner is given can be high enough, so only a lower top speed helps. The top speed is
             --  never above this velocity limit, so lowering it always does.
             " A limit above "
             & Number_Image (Derivative_Limit_Max)
             & Unit
             & " is treated as "
             & Number_Image (Derivative_Limit_Max)
             & Unit
             & ", so lower the "
             & Limiting_Setting
             & " velocity limit to at most "
             & Number_Image (Derivative_Limit_Max * ((Problem.Top_Speed / (mm / s)) / Problem.Minimum))
             & " mm/s instead.");
   end Slow_Limit_Message;

   function Slow_Slew_Message
     (Kind     : Live_Scale_Slews.Scale_Kind;
      Seconds  : Time;
      Cause    : Live_Scale_Slews.Slew_Cause;
      Settings : Live_Scale_Settings) return String
   is
      use type Live_Scale_Slews.Coordinate_Kind;

      Path_Limit : constant Boolean := Cause.Coordinate.Kind = Live_Scale_Slews.Path_Coordinate;

      Whose : constant String :=
        (if Path_Limit
         then "The tangential"
         else
           "The "
           & (case Cause.Coordinate.Axis is
                when X_Axis => "X",
                when Y_Axis => "Y",
                when Z_Axis => "Z",
                when E_Axis => "E")
           & " axis");

      Name : constant String :=
        (case Cause.Order is
           when Live_Scale_Slews.Acceleration_Order => "acceleration",
           when Live_Scale_Slews.Jerk_Order         => "jerk",
           when Live_Scale_Slews.Snap_Order         => "snap",
           when Live_Scale_Slews.Crackle_Order      => "crackle");

      Below : constant String :=
        (case Cause.Order is
           when Live_Scale_Slews.Acceleration_Order => "velocity",
           when Live_Scale_Slews.Jerk_Order         => "acceleration or velocity",
           when Live_Scale_Slews.Snap_Order         => "jerk, acceleration or velocity",
           when Live_Scale_Slews.Crackle_Order      => "snap, jerk, acceleration or velocity");
   begin
      return
        (case Kind is
           when Live_Scale_Slews.Speed_Scale => "Pausing from full speed",
           when Live_Scale_Slews.Flow_Scale  => "Changing the live flow scale over its whole range")
        & " would take "
        & Number_Image (Seconds / s, Round_Up => True)
        & " seconds within these limits and a Maximum Pause Overshoot of "
        & Number_Image (Settings.Overshoot * 100.0)
        & " %, more than the Maximum Pause Time of "
        & Number_Image (Settings.Maximum_Time / s)
        & " seconds, as Prunt changes the speed and the flow only as fast as keeps within them. "
        & Whose
        & " "
        & Name
        & " limit is what makes it slow: raise it, lower the "
        & (if Path_Limit then "tangential " else "same axis's ")
        & Below
        & " limit, or raise Maximum Pause Overshoot or Maximum Pause Time.";
   end Slow_Slew_Message;

   procedure Find_Slow_Slews
     (Params   : Motion_Planner.Kinematic_Parameters;
      Settings : Live_Scale_Settings;
      Report   :
        not null access procedure
          (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause))
   is
      Limits : constant Live_Scale_Slews.Slew_Limits :=
        Live_Scale_Slews.Planned_Slew_Limits (Params, Settings.Maximum_Flow_Scale, Settings.Overshoot);
   begin
      for Kind in Live_Scale_Slews.Scale_Kind loop
         declare
            Seconds : constant Time := Live_Scale_Slews.Full_Slew_Time (Live_Scale_Slews.Timing (Limits, Kind));
         begin
            --  Written as a negated comparison so that NaN fails as well.
            if not (Seconds <= Settings.Maximum_Time) then
               Report (Kind, Seconds, Live_Scale_Slews.Slowest_Limit (Limits, Kind));
            end if;
         end;
      end loop;
   end Find_Slow_Slews;

   procedure Report_Slow_Limits
     (Params              : Motion_Planner.Kinematic_Parameters;
      Settings            : Live_Scale_Settings;
      Report_Config_Error : not null access procedure (Path : Config.Config_Path; Message : Virtual_String))
   is
      Any_Slow : Boolean := False;

      procedure Report (Problem : Slow_Limit);
      --  Report Problem at the setting of its limit.

      procedure Report_Slew (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause);
      --  Report a scale that would move too slowly at the setting of the limit that makes it slow.

      procedure Report (Problem : Slow_Limit) is
         Kinematics_Path : constant My_Config_Paths.Path_Node_2 := My_Config_Paths.Root.Kinematics;
      begin
         Any_Slow := True;
         Report_Config_Error
           ((case Problem.Derivative is
               when Acceleration_Limit =>
                 (if Problem.Tangential
                  then Kinematics_Path.Maximum_Tangential_Acceleration
                  else Kinematics_Path.Axial_Acceleration_Limits (Problem.Axis)),
               when Jerk_Limit         =>
                 (if Problem.Tangential
                  then Kinematics_Path.Maximum_Tangential_Jerk
                  else Kinematics_Path.Axial_Jerk_Limits (Problem.Axis)),
               when Snap_Limit         =>
                 (if Problem.Tangential
                  then Kinematics_Path.Maximum_Tangential_Snap
                  else Kinematics_Path.Axial_Snap_Limits (Problem.Axis)),
               when Crackle_Limit      =>
                 (if Problem.Tangential
                  then Kinematics_Path.Maximum_Tangential_Crackle
                  else Kinematics_Path.Axial_Crackle_Limits (Problem.Axis))),
            +Slow_Limit_Message (Problem));
      end Report;

      procedure Report_Slew (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause)
      is
         use type Live_Scale_Slews.Coordinate_Kind;

         K : constant My_Config_Paths.Path_Node_2 := My_Config_Paths.Root.Kinematics;
      begin
         if Cause.Coordinate.Kind = Live_Scale_Slews.Path_Coordinate then
            Report_Config_Error
              ((case Cause.Order is
                  when Live_Scale_Slews.Acceleration_Order => K.Maximum_Tangential_Acceleration,
                  when Live_Scale_Slews.Jerk_Order         => K.Maximum_Tangential_Jerk,
                  when Live_Scale_Slews.Snap_Order         => K.Maximum_Tangential_Snap,
                  when Live_Scale_Slews.Crackle_Order      => K.Maximum_Tangential_Crackle),
               +Slow_Slew_Message (Kind, Seconds, Cause, Settings));
         else
            Report_Config_Error
              ((case Cause.Order is
                  when Live_Scale_Slews.Acceleration_Order => K.Axial_Acceleration_Limits (Cause.Coordinate.Axis),
                  when Live_Scale_Slews.Jerk_Order         => K.Axial_Jerk_Limits (Cause.Coordinate.Axis),
                  when Live_Scale_Slews.Snap_Order         => K.Axial_Snap_Limits (Cause.Coordinate.Axis),
                  when Live_Scale_Slews.Crackle_Order      => K.Axial_Crackle_Limits (Cause.Coordinate.Axis)),
               +Slow_Slew_Message (Kind, Seconds, Cause, Settings));
         end if;
      end Report_Slew;
   begin
      Find_Slow_Limits (Params, Report'Access);
      --  A slow limit also makes the scales move slowly, so its own message says enough.
      if not Any_Slow then
         Find_Slow_Slews (Params, Settings, Report_Slew'Access);
      end if;
   end Report_Slow_Limits;

   procedure Check_No_Slow_Limits
     (Params                         : Motion_Planner.Kinematic_Parameters;
      Caps                           : Motion_Planner.Motion_Limits;
      Configured_Tangential_Velocity : Velocity;
      Settings                       : Live_Scale_Settings)
   is
      procedure Reject (Problem : Slow_Limit);

      procedure Reject_Slew (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause);

      procedure Reject (Problem : Slow_Limit) is
      begin
         raise Gcode_Bad_Inputs_Error with Slow_Limit_Message (Problem);
      end Reject;

      procedure Reject_Slew (Kind : Live_Scale_Slews.Scale_Kind; Seconds : Time; Cause : Live_Scale_Slews.Slew_Cause)
      is
      begin
         raise Gcode_Bad_Inputs_Error with Slow_Slew_Message (Kind, Seconds, Cause, Settings);
      end Reject_Slew;
   begin
      Find_Slow_Limits
        ((Params
          with delta Tangential_Velocity_Max =>
            Velocity'Max (Params.Tangential_Velocity_Max, Configured_Tangential_Velocity)),
         Reject'Access);
      Find_Slow_Limits (Motion_Planner.Capped_Parameters (Params, Caps), Reject'Access);
      Find_Slow_Slews (Params, Settings, Reject_Slew'Access);
   end Check_No_Slow_Limits;

   procedure Change_Planner_Parameters
     (Planner                        : Planner_Interface'Class;
      Self_Ref                       : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Params                         : Motion_Planner.Kinematic_Parameters;
      Updates                        : Runtime_Kinematics_Updates;
      Configured_Tangential_Velocity : Velocity;
      Settings                       : Live_Scale_Settings)
   is
      Bounded : constant Motion_Planner.Kinematic_Parameters := Bounded_Limits (Params);
   begin
      Check_No_Slow_Limits (Bounded, Planner.Get_Move_Limits, Configured_Tangential_Velocity, Settings);
      Planner.Flush_And_Change_Kinematic_Parameters
        (Params     => Bounded,
         Extra_Data => Kinematics_Config_Update'(Module_Instance_Ref => Self_Ref, Updates => Updates));
   end Change_Planner_Parameters;

   function Build_Cornering_Parameters (Cornering : User_Config_Cornering) return Motion_Planner.Cornering_Parameters
   is
   begin
      case Cornering.Kind is
         when Stereographic =>
            return
              (Kind                 => Motion_Planner.Stereographic,
               Stereographic_Params =>
                 (Axial_Deviation_Maxes    => [for X of Cornering.Stereographic_Params.Axial_Deviation_Limits => X],
                  Corner_Miss_Distance_Max => Cornering.Stereographic_Params.Maximum_Corner_Miss_Distance,
                  Shape_Bias               => Cornering.Stereographic_Params.Shape_Bias,
                  Circularity              => Cornering.Stereographic_Params.Circularity));

         when Circular      =>
            return
              (Kind            => Motion_Planner.Circular,
               Circular_Params =>
                 (Axial_Deviation_Maxes    => [for X of Cornering.Circular_Params.Axial_Deviation_Limits => X],
                  Corner_Miss_Distance_Max => Cornering.Circular_Params.Maximum_Corner_Miss_Distance,
                  Radius_Max               => Cornering.Circular_Params.Maximum_Radius));

         when Biarc         =>
            return
              (Kind         => Motion_Planner.Biarc,
               Biarc_Params =>
                 (Axial_Deviation_Maxes    => [for X of Cornering.Biarc_Params.Axial_Deviation_Limits => X],
                  Corner_Miss_Distance_Max => Cornering.Biarc_Params.Maximum_Corner_Miss_Distance,
                  Shape_Bias               => Cornering.Biarc_Params.Shape_Bias,
                  Trim_Max                 => Cornering.Biarc_Params.Maximum_Trim));

         when Sharp_SCV     =>
            return
              (Kind             => Motion_Planner.Sharp_SCV,
               Sharp_SCV_Params => (Square_Corner_Velocity => Cornering.Sharp_SCV_Params.Square_Corner_Velocity));
      end case;
   end Build_Cornering_Parameters;

   function Build_Extrusion_Cornering_Parameters
     (Cornering : User_Config_Extrusion_Cornering) return Motion_Planner.Extrusion_Cornering_Parameters is
   begin
      case Cornering.Kind is
         when Smooth_Deviation              =>
            return
              (Kind                        => Motion_Planner.Smooth_Deviation,
               Velocity_Change_Max         => Cornering.Maximum_Velocity_Change,
               Transition_Distance_Max     => Cornering.Maximum_Transition_Distance,
               Smoothed_Decrease_Ratio_Min => Cornering.Minimum_Smoothed_Decrease_Ratio,
               Smoothed_Increase_Ratio_Min => Cornering.Minimum_Smoothed_Increase_Ratio);

         when Instantaneous_Velocity_Change =>
            return
              (Kind                => Motion_Planner.Instantaneous_Velocity_Change,
               Velocity_Change_Max => Cornering.Maximum_Velocity_Change);
      end case;
   end Build_Extrusion_Cornering_Parameters;

   function Planner_Workspace_Bounds (Config : User_Config_Workspace_Bounds) return Motion_Planner.Workspace_Bounds is
   begin
      case Config.Kind is
         when Rectangular =>
            return
              (Kind    => Motion_Planner.Rectangular_Workspace,
               Lower_Z => Config.Lower_Z,
               Upper_Z => Config.Upper_Z,
               Lower_E => Config.Lower_E,
               Upper_E => Config.Upper_E,
               Lower_X => Config.Lower_X,
               Upper_X => Config.Upper_X,
               Lower_Y => Config.Lower_Y,
               Upper_Y => Config.Upper_Y);

         when Circular    =>
            return
              (Kind    => Motion_Planner.Circular_Workspace,
               Lower_Z => Config.Lower_Z,
               Upper_Z => Config.Upper_Z,
               Lower_E => Config.Lower_E,
               Upper_E => Config.Upper_E,
               Radius  => Config.Radius);
      end case;
   end Planner_Workspace_Bounds;

   function Hypot (X, Y : Length) return Length is
      DX    : constant Dimensionless := X / mm;
      DY    : constant Dimensionless := Y / mm;
      Scale : constant Dimensionless := Dimensionless'Max (abs DX, abs DY);
   begin
      if Scale = 0.0 then
         return 0.0 * mm;
      end if;
      return Scale * Dimensionless_Math.Sqrt ((DX / Scale)**2 + (DY / Scale)**2) * mm;
   end Hypot;

   procedure Workspace_Tower_Extents
     (Workspace      : User_Config_Workspace_Bounds;
      Tower_X        : Length;
      Tower_Y        : Length;
      Maximum_DX     : out Length;
      Maximum_DY     : out Length;
      Maximum_Radius : out Length) is
   begin
      case Workspace.Kind is
         when Rectangular =>
            Maximum_DX := Length'Max (abs (Workspace.Lower_X - Tower_X), abs (Workspace.Upper_X - Tower_X));
            Maximum_DY := Length'Max (abs (Workspace.Lower_Y - Tower_Y), abs (Workspace.Upper_Y - Tower_Y));
            Maximum_Radius := Hypot (Maximum_DX, Maximum_DY);

         when Circular    =>
            Maximum_DX := abs Tower_X + Workspace.Radius;
            Maximum_DY := abs Tower_Y + Workspace.Radius;
            Maximum_Radius := Hypot (Tower_X, Tower_Y) + Workspace.Radius;
      end case;
   end Workspace_Tower_Extents;

   function Delta_Towers_Coincide (First, Second : Delta_Tower_Parameters; Delta_Radius : Length) return Boolean
   is (Hypot (First.X - Second.X, First.Y - Second.Y) <= 1.0E-6 * Delta_Radius);

   function Build_Motion_Planner_Configuration
     (Config : User_Config; Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class)
      return Motion_Planner_Configuration
   is
      Result : Motion_Planner_Configuration :=
        (Parameters              =>
           Motion_Planner.Kinematic_Parameters'
             (Bounds                      => Planner_Workspace_Bounds (Config.Kinematics.Workspace_Bounds),
              Ignore_E_In_XYZE            => Config.Kinematics.Ignore_E_In_XYZE,
              Tangential_Velocity_Max     => Config.Kinematics.Maximum_Tangential_Velocity,
              Tangential_Acceleration_Max => Config.Kinematics.Maximum_Tangential_Acceleration,
              Tangential_Jerk_Max         => Config.Kinematics.Maximum_Tangential_Jerk,
              Tangential_Snap_Max         => Config.Kinematics.Maximum_Tangential_Snap,
              Tangential_Crackle_Max      => Config.Kinematics.Maximum_Tangential_Crackle,
              Axial_Velocity_Maxes        => [for X of Config.Kinematics.Axial_Velocity_Limits => X],
              Axial_Acceleration_Maxes    => [for X of Config.Kinematics.Axial_Acceleration_Limits => X],
              Axial_Jerk_Maxes            => [for X of Config.Kinematics.Axial_Jerk_Limits => X],
              Axial_Snap_Maxes            => [for X of Config.Kinematics.Axial_Snap_Limits => X],
              Axial_Crackle_Maxes         => [for X of Config.Kinematics.Axial_Crackle_Limits => X],
              Cornering                   => Build_Cornering_Parameters (Config.Kinematics.Cornering),
              Extrusion_Cornering         =>
                Build_Extrusion_Cornering_Parameters (Config.Kinematics.Extrusion_Cornering),
              Extrusion_Normalization     =>
                (Relative_Adjustment_Max => Config.Kinematics.Extrusion_Normalization.Maximum_Relative_Adjustment,
                 E_Resolution            => Config.Kinematics.Extrusion_Normalization.E_Resolution,
                 XYZ_Resolution          => Config.Kinematics.Extrusion_Normalization.XYZ_Resolution),
              Axial_Shapers               => <>,
              Continuous_Timing           => <>),
         Transform               => (Kind => Linear_Transform, others => <>),
         Maximum_Live_Flow_Scale => Config.Kinematics.Maximum_Live_Flow_Scale,
         Maximum_Pause_Overshoot => Config.Kinematics.Maximum_Pause_Overshoot);
   begin
      Result.Parameters := Bounded_Limits (Result.Parameters);

      for M in Motor_Name loop
         declare
            Distance_Per_Unit  : constant Length := Motor_Drivers_Module_Instance.Distance_Per_Unit (M);
            Units_Per_Distance : constant Curvature := 1.0 / Distance_Per_Unit;
         begin
            case Config.Kinematics.Kinematics_Kind.Kind is
               when Cartesian    =>
                  case Config.Kinematics.Kinematics_Kind.Cartesian (M) is
                     when None   =>
                        null;

                     when X_Axis =>
                        Result.Transform.Linear_Map (X_Axis, M) := Units_Per_Distance;

                     when Y_Axis =>
                        Result.Transform.Linear_Map (Y_Axis, M) := Units_Per_Distance;

                     when Z_Axis =>
                        Result.Transform.Linear_Map (Z_Axis, M) := Units_Per_Distance;

                     when E_Axis =>
                        Result.Transform.Linear_Map (E_Axis, M) := Units_Per_Distance;
                  end case;

               when Core_XY      =>
                  case Config.Kinematics.Kinematics_Kind.Core_XY (M) is
                     when None   =>
                        null;

                     when A_Axis =>
                        Result.Transform.Linear_Map (X_Axis, M) := Units_Per_Distance;
                        Result.Transform.Linear_Map (Y_Axis, M) := Units_Per_Distance;

                     when B_Axis =>
                        Result.Transform.Linear_Map (X_Axis, M) := Units_Per_Distance;
                        Result.Transform.Linear_Map (Y_Axis, M) := -Units_Per_Distance;

                     when Z_Axis =>
                        Result.Transform.Linear_Map (Z_Axis, M) := Units_Per_Distance;

                     when E_Axis =>
                        Result.Transform.Linear_Map (E_Axis, M) := Units_Per_Distance;
                  end case;

               when Linear_Delta =>
                  null;
            end case;
         end;
      end loop;

      if Config.Kinematics.Kinematics_Kind.Kind = Linear_Delta then
         declare
            Delta_Config : User_Config_Kinematics_Delta renames Config.Kinematics.Kinematics_Kind.Linear_Delta;

            function Tower_Config (Tower : Delta_Tower_Name) return User_Config_Kinematics_Delta_Tower
            is (case Tower is
                  when Transforms.Tower_A => Delta_Config.Tower_A,
                  when Transforms.Tower_B => Delta_Config.Tower_B,
                  when Transforms.Tower_C => Delta_Config.Tower_C);

            Delta_Params : Delta_Parameters := (others => <>);
         begin
            for Tower in Delta_Tower_Name loop
               declare
                  Parameters : constant User_Config_Kinematics_Delta_Tower := Tower_Config (Tower);
               begin
                  Delta_Params.Towers (Tower) :=
                    (X          => Delta_Config.Delta_Radius * Angle_Math.Cos (Parameters.Angle),
                     Y          => Delta_Config.Delta_Radius * Angle_Math.Sin (Parameters.Angle),
                     Arm_Length => Parameters.Arm_Length);
               end;
            end loop;

            for Motor in Motor_Name loop
               case Delta_Config.Motors (Motor) is
                  when Tower_A | Tower_B | Tower_C =>
                     Delta_Params.Motors (Motor) :=
                       (Kind               => Delta_Tower_Motor,
                        Tower              =>
                          (case Delta_Config.Motors (Motor) is
                             when Tower_A => Transforms.Tower_A,
                             when Tower_B => Transforms.Tower_B,
                             when Tower_C => Transforms.Tower_C,
                             when others  => raise Program_Error),
                        Units_Per_Distance => 1.0 / Motor_Drivers_Module_Instance.Distance_Per_Unit (Motor));

                  when E_Axis                      =>
                     Delta_Params.Motors (Motor) :=
                       (Kind               => Delta_Extruder_Motor,
                        Units_Per_Distance => 1.0 / Motor_Drivers_Module_Instance.Distance_Per_Unit (Motor));

                  when None                        =>
                     null;
               end case;
            end loop;

            for Motor in Motor_Name loop
               declare
                  Motor_Params : Delta_Motor_Parameters renames Delta_Params.Motors (Motor);
               begin
                  case Motor_Params.Kind is
                     when Unused_Delta_Motor   =>
                        null;

                     when Delta_Extruder_Motor =>
                        Delta_Params.Jacobian_Bounds (Motor, E_Axis) := abs Motor_Params.Units_Per_Distance;

                     when Delta_Tower_Motor    =>
                        declare
                           Params       : Delta_Tower_Parameters renames Delta_Params.Towers (Motor_Params.Tower);
                           Max_DX       : Length;
                           Max_DY       : Length;
                           Max_Radius   : Length;
                           Min_Radicand : Area;
                           Min_Height   : Length;
                        begin
                           Workspace_Tower_Extents
                             (Config.Kinematics.Workspace_Bounds, Params.X, Params.Y, Max_DX, Max_DY, Max_Radius);
                           Min_Radicand := Params.Arm_Length**2 - Max_Radius**2;
                           if Min_Radicand <= 0.0 * mm**2 then
                              Min_Height := Length'Small;
                           else
                              Min_Height := Min_Radicand**0.5;
                           end if;

                           Delta_Params.Jacobian_Bounds (Motor, X_Axis) :=
                             abs Motor_Params.Units_Per_Distance * Max_DX / Min_Height;
                           Delta_Params.Jacobian_Bounds (Motor, Y_Axis) :=
                             abs Motor_Params.Units_Per_Distance * Max_DY / Min_Height;
                           Delta_Params.Jacobian_Bounds (Motor, Z_Axis) := abs Motor_Params.Units_Per_Distance;
                        end;
                  end case;
               end;
            end loop;

            Result.Transform := (Kind => Delta_Transform, Delta_Params => Delta_Params);
         end;
      end if;

      return Result;
   end Build_Motion_Planner_Configuration;

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      Config_Saving_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Config_Saving_Module.Module_Instance'Tag);
      Motor_Drivers_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Motor_Drivers_Module.Module_Instance'Tag);

      --  Basic Motor Drivers and TMC2240 Drivers give Motor Drivers each motor's configuration while they initialize,
      --  and Build_Motion_Planner_Configuration needs it, so they are requested only to make them initialize first.
      --  The controller leaves out the driver module of a motor kind the hardware does not have.
      Basic_Motor_Drivers_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        (if (for some M in Motor_Name => Basic_Motor_Drivers_Module.Motor_Hardware (M).Kind = Basic_Motor_Kind)
         then Get_Other_Instance (Basic_Motor_Drivers_Module.Module_Instance'Tag)
         else My_Modules.Module_Instance_Shared_Pointers.Null_Ref)
      with Unreferenced;
      TMC2240_Drivers_Module_Instance_Ref     : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        (if (for some M in Motor_Name => TMC2240_Drivers_Module.Motor_Hardware (M).Kind = TMC2240_UART_Kind)
         then Get_Other_Instance (TMC2240_Drivers_Module.Module_Instance'Tag)
         else My_Modules.Module_Instance_Shared_Pointers.Null_Ref)
      with Unreferenced;
   begin
      return Result : Module_Instance do
         declare
            Config_Saver                  : Config_Saving_Module.Config_Saver'Class renames
              Config_Saving_Module.Config_Saver'Class (Config_Saving_Module_Instance_Ref.Get.Element.all);
            Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class renames
              Motor_Drivers_Module.Module_Instance_Interface'Class (Motor_Drivers_Module_Instance_Ref.Get.Element.all);
         begin
            Config_Saver.Register_For_Saving (Config_Data);
            Result.Initialize
              (Config_In                            => Parsed_Config,
               Config_Data_In                       => Config_Data,
               Motor_Drivers_Module_Instance_Ref_In => Motor_Drivers_Module_Instance_Ref);

            declare
               Planner_Config : constant Motion_Planner_Configuration :=
                 Build_Motion_Planner_Configuration (Parsed_Config, Motor_Drivers_Module_Instance);
            begin
               Motor_Drivers_Module_Instance.Set_Motor_Axis_Map
                 ([for Axis in Axis_Name =>
                     [for Motor in Motor_Name => Motor_Affects_Axis (Planner_Config.Transform, Motor, Axis)]]);
               Report_Slow_Limits
                 (Planner_Config.Parameters,
                  Live_Scale_Settings_Of (Parsed_Config.Kinematics),
                  Report_Config_Error);
            end;

            case Parsed_Config.Kinematics.Workspace_Bounds.Kind is
               when Rectangular =>
                  if Parsed_Config.Kinematics.Workspace_Bounds.Lower_X
                    > Parsed_Config.Kinematics.Workspace_Bounds.Upper_X
                  then
                     Report_Config_Error
                       (My_Config_Paths.Root.Kinematics.Workspace_Bounds.Lower_X,
                        "The lower X limit must not be greater than the upper X limit.");
                  end if;
                  if Parsed_Config.Kinematics.Workspace_Bounds.Lower_Y
                    > Parsed_Config.Kinematics.Workspace_Bounds.Upper_Y
                  then
                     Report_Config_Error
                       (My_Config_Paths.Root.Kinematics.Workspace_Bounds.Lower_Y,
                        "The lower Y limit must not be greater than the upper Y limit.");
                  end if;

               when Circular    =>
                  if Parsed_Config.Kinematics.Workspace_Bounds.Radius <= 0.0 * mm then
                     Report_Config_Error
                       (My_Config_Paths.Root.Kinematics.Workspace_Bounds.Radius,
                        "The circular XY workspace radius must be greater than zero.");
                  end if;
            end case;

            if Parsed_Config.Kinematics.Workspace_Bounds.Lower_Z > Parsed_Config.Kinematics.Workspace_Bounds.Upper_Z
            then
               Report_Config_Error
                 (My_Config_Paths.Root.Kinematics.Workspace_Bounds.Lower_Z,
                  "The lower Z limit must not be greater than the upper Z limit.");
            end if;
            if Parsed_Config.Kinematics.Workspace_Bounds.Lower_E > Parsed_Config.Kinematics.Workspace_Bounds.Upper_E
            then
               Report_Config_Error
                 (My_Config_Paths.Root.Kinematics.Workspace_Bounds.Lower_E,
                  "The lower E limit must not be greater than the upper E limit.");
            end if;

            case Parsed_Config.Kinematics.Kinematics_Kind.Kind is
               when Cartesian    =>
                  for M in Motor_Name loop
                     if Parsed_Config.Kinematics.Kinematics_Kind.Cartesian (M) /= None
                       and then not Motor_Drivers_Module_Instance.Motor_Is_Enabled_In_Config (M)
                     then
                        Report_Config_Error
                          (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Cartesian (M),
                           "This motor is assigned to an axis but the motor is disabled in its motor configuration.");
                     end if;
                  end loop;

               when Core_XY      =>
                  for M in Motor_Name loop
                     if Parsed_Config.Kinematics.Kinematics_Kind.Core_XY (M) /= None
                       and then not Motor_Drivers_Module_Instance.Motor_Is_Enabled_In_Config (M)
                     then
                        Report_Config_Error
                          (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Core_XY (M),
                           "This motor is assigned to an axis but the motor is disabled in its motor configuration.");
                     end if;
                  end loop;

               when Linear_Delta =>
                  declare
                     Delta_Config      : User_Config_Kinematics_Delta renames
                       Parsed_Config.Kinematics.Kinematics_Kind.Linear_Delta;
                     Assignment_Counts : array (User_Config_Delta_Axis_Name) of Natural := [others => 0];
                  begin
                     for Motor in Motor_Name loop
                        Assignment_Counts (Delta_Config.Motors (Motor)) := @ + 1;
                        if Delta_Config.Motors (Motor) /= None
                          and then not Motor_Drivers_Module_Instance.Motor_Is_Enabled_In_Config (Motor)
                        then
                           Report_Config_Error
                             (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Motors (Motor),
                              "This motor is assigned to delta kinematics but is disabled in its motor "
                              & "configuration.");
                        end if;
                     end loop;

                     for Assignment in User_Config_Delta_Axis_Name range Tower_A .. Tower_C loop
                        if Assignment_Counts (Assignment) = 0 then
                           Report_Config_Error
                             (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Motors (Motor_Name'First),
                              "Each of Tower_A, Tower_B, and Tower_C must be assigned to at least one motor.");
                        end if;
                     end loop;

                     declare
                        Delta_Transform_Config : constant Motion_Planner_Configuration :=
                          Build_Motion_Planner_Configuration (Parsed_Config, Motor_Drivers_Module_Instance);
                     begin
                        for Tower in Delta_Tower_Name loop
                           declare
                              Params                     : Delta_Tower_Parameters renames
                                Delta_Transform_Config.Transform.Delta_Params.Towers (Tower);
                              Max_DX, Max_DY, Max_Radius : Length;
                           begin
                              Workspace_Tower_Extents
                                (Parsed_Config.Kinematics.Workspace_Bounds,
                                 Params.X,
                                 Params.Y,
                                 Max_DX,
                                 Max_DY,
                                 Max_Radius);
                              if Max_Radius >= Params.Arm_Length then
                                 case Tower is
                                    when Transforms.Tower_A =>
                                       Report_Config_Error
                                         (My_Config_Paths
                                            .Root
                                            .Kinematics
                                            .Kinematics_Kind
                                            .Linear_Delta
                                            .Tower_A
                                            .Arm_Length,
                                          "The configured XY workspace is not reachable by tower A.");

                                    when Transforms.Tower_B =>
                                       Report_Config_Error
                                         (My_Config_Paths
                                            .Root
                                            .Kinematics
                                            .Kinematics_Kind
                                            .Linear_Delta
                                            .Tower_B
                                            .Arm_Length,
                                          "The configured XY workspace is not reachable by tower B.");

                                    when Transforms.Tower_C =>
                                       Report_Config_Error
                                         (My_Config_Paths
                                            .Root
                                            .Kinematics
                                            .Kinematics_Kind
                                            .Linear_Delta
                                            .Tower_C
                                            .Arm_Length,
                                          "The configured XY workspace is not reachable by tower C.");
                                 end case;
                              end if;
                           end;
                        end loop;

                        if Delta_Config.Delta_Radius = 0.0 * mm then
                           Report_Config_Error
                             (My_Config_Paths.Root.Kinematics.Kinematics_Kind.Linear_Delta.Delta_Radius,
                              "The delta radius must be greater than zero, as all three towers are otherwise in "
                              & "the same place.");
                        else
                           for Second in Delta_Tower_Name loop
                              for First in Delta_Tower_Name loop
                                 exit when First = Second;
                                 --  Compare each tower with the towers before it, so a pair is reported once.

                                 if Delta_Towers_Coincide
                                      (Delta_Transform_Config.Transform.Delta_Params.Towers (First),
                                       Delta_Transform_Config.Transform.Delta_Params.Towers (Second),
                                       Delta_Config.Delta_Radius)
                                 then
                                    Report_Config_Error
                                      (Tower_Angle_Config_Path (Second),
                                       +("Tower "
                                         & Tower_Letter (Second)
                                         & " is at the same angle as tower "
                                         & Tower_Letter (First)
                                         & ". Each tower needs an angle of its own."));
                                    exit;
                                 end if;
                              end loop;
                           end loop;
                        end if;
                     end;
                  end;
            end case;
         end;
      end return;
   end Create;

   protected body Module_Instance is
      procedure Initialize
        (Config_In                            : User_Config;
         Config_Data_In                       : Prunt.Config.Config_Data;
         Motor_Drivers_Module_Instance_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Ref) is
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
         Motor_Drivers_Module_Instance_Ref := Motor_Drivers_Module_Instance_Ref_In;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class) is
      begin
         null;
      end Start;

      procedure Apply_Runtime_Config (Updates : Runtime_Kinematics_Updates) is
         Changed_Data : Prunt.Config.Config_Data :=
           Prunt.Config.Restrict_Writes (Config_Data, Changed_Limit_Paths (Updates));
      begin
         for Axis in Axis_Name loop
            if Updates.Has_Axial_Velocity_Limit (Axis) then
               Config.Kinematics.Axial_Velocity_Limits (Axis) := Updates.Axial_Velocity_Limits (Axis);
            end if;

            if Updates.Has_Axial_Acceleration_Limit (Axis) then
               Config.Kinematics.Axial_Acceleration_Limits (Axis) := Updates.Axial_Acceleration_Limits (Axis);
            end if;

            if Updates.Has_Axial_Jerk_Limit (Axis) then
               Config.Kinematics.Axial_Jerk_Limits (Axis) := Updates.Axial_Jerk_Limits (Axis);
            end if;

            if Updates.Has_Axial_Snap_Limit (Axis) then
               Config.Kinematics.Axial_Snap_Limits (Axis) := Updates.Axial_Snap_Limits (Axis);
            end if;

            if Updates.Has_Axial_Crackle_Limit (Axis) then
               Config.Kinematics.Axial_Crackle_Limits (Axis) := Updates.Axial_Crackle_Limits (Axis);
            end if;
         end loop;

         --  Changed_Data shares its store with Config_Data, so the writes take effect although this copy is never read
         --  again.
         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         My_Config_Conversions.User_Config_To_Config_Data (Changed_Data, Config);
         pragma Warnings (On, "*modified by call, but value might not be referenced");
      end Apply_Runtime_Config;

      function Is_Overridden (Path : Prunt.Config.Config_Data_Paths.Vector) return Boolean is
      begin
         return Prunt.Config.Is_Overridden (Config_Data, Path);
      end Is_Overridden;

      function Get_Default_Motion_Planner_Configuration return Motion_Planner_Configuration is
         Motor_Drivers_Module_Instance : Motor_Drivers_Module.Module_Instance_Interface'Class renames
           Motor_Drivers_Module.Module_Instance_Interface'Class (Motor_Drivers_Module_Instance_Ref.Get.Element.all);
      begin
         return Build_Motion_Planner_Configuration (Config, Motor_Drivers_Module_Instance);
      end Get_Default_Motion_Planner_Configuration;

      function Axis_Is_Motor_Separable (Axis : Axis_Name) return Boolean is
      begin
         return Transforms.Axis_Is_Motor_Separable (Get_Default_Motion_Planner_Configuration.Transform, Axis);
      end Axis_Is_Motor_Separable;

      function Motor_Affects_Axis (Motor : Motor_Name; Axis : Axis_Name) return Boolean is
      begin
         return Transforms.Motor_Affects_Axis (Get_Default_Motion_Planner_Configuration.Transform, Motor, Axis);
      end Motor_Affects_Axis;

      function Get_Homing_Configuration return Kinematics_Homing_Configuration is
      begin
         case Config.Kinematics.Kinematics_Kind.Kind is
            when Cartesian | Core_XY =>
               return (Kind => Non_Delta_Kinematics);

            when Linear_Delta        =>
               return
                 (Kind           => Linear_Delta_Kinematics,
                  Tower_Motors   =>
                    [Transforms.Tower_A =>
                       [for Motor in Motor_Name =>
                          Config.Kinematics.Kinematics_Kind.Linear_Delta.Motors (Motor) = Tower_A],
                     Transforms.Tower_B =>
                       [for Motor in Motor_Name =>
                          Config.Kinematics.Kinematics_Kind.Linear_Delta.Motors (Motor) = Tower_B],
                     Transforms.Tower_C =>
                       [for Motor in Motor_Name =>
                          Config.Kinematics.Kinematics_Kind.Linear_Delta.Motors (Motor) = Tower_C]],
                  Planner_Config => Get_Default_Motion_Planner_Configuration);
         end case;
      end Get_Homing_Configuration;

      function Get_Config return User_Config is
      begin
         return Config;
      end Get_Config;
   end Module_Instance;

   procedure Set_Max_Feedrate
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      X        : Gcode_Optional_Float;
      Y        : Gcode_Optional_Float;
      Z        : Gcode_Optional_Float;
      E        : Gcode_Optional_Float;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      Updates    : Runtime_Kinematics_Updates;
      New_Params : Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
      Updated    : Boolean := False;

      procedure Handle_Axis (Axis : Axis_Name; Value : Gcode_Optional_Float);

      procedure Handle_Axis (Axis : Axis_Name; Value : Gcode_Optional_Float) is
         Limit : Velocity;
      begin
         if Value.Present then
            --  Written as a negated membership so NaN fails as well.
            if not (Value.Value in 1.0E-6 .. 1.0E100) then
               raise Gcode_Bad_Inputs_Error with Axis'Image & " feedrate must be between 1.0E-6 and 1.0E100 mm/s.";
            end if;
            Limit := Value.Value * mm / s;
            Updates.Has_Axial_Velocity_Limit (Axis) := True;
            Updates.Axial_Velocity_Limits (Axis) := Limit;
            New_Params.Axial_Velocity_Maxes (Axis) := Limit;
            Updated := True;
         end if;
      end Handle_Axis;
   begin
      Validate_Tool_Zero (T);
      Handle_Axis (X_Axis, X);
      Handle_Axis (Y_Axis, Y);
      Handle_Axis (Z_Axis, Z);
      Handle_Axis (E_Axis, E);

      if not Updated then
         raise Gcode_Bad_Inputs_Error with "Provide at least one axis feedrate.";
      end if;

      Reject_Overridden_Limits (This, Updates);

      Change_Planner_Parameters
        (Planner,
         Self_Ref,
         New_Params,
         Updates,
         This.Get_Config.Kinematics.Maximum_Tangential_Velocity,
         Live_Scale_Settings_Of (This.Get_Config.Kinematics));
   end Set_Max_Feedrate;

   procedure Set_Dynamic_Kinematic_Limits
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String;
      A        : Gcode_Optional_Float;
      J        : Gcode_Optional_Float;
      S        : Gcode_Optional_Float;
      C        : Gcode_Optional_Float)
   is
      Updates    : Runtime_Kinematics_Updates;
      New_Params : Motion_Planner.Kinematic_Parameters := Planner.Get_Last_Kinematic_Parameters;
      Updated    : Boolean := False;

      procedure Check_Range (Value : Dimensionless; Name, Unit : String);
      --  Reject a limit outside the range of its setting.

      procedure Check_Range (Value : Dimensionless; Name, Unit : String) is
      begin
         --  Written as a negated membership so NaN fails as well.
         if not (Value in 1.0E-6 .. 1.0E100) then
            raise Gcode_Bad_Inputs_Error with Name & " must be between 1.0E-6 and 1.0E100 " & Unit & ".";
         end if;
      end Check_Range;
   begin
      if P /= "Prunt" then
         raise Gcode_Bad_Inputs_Error with "The P parameter must be set to ""Prunt"".";
      end if;

      if A.Present then
         Check_Range (A.Value, "Acceleration limit", "mm/s^2");
         Updates.Axial_Acceleration_Limits := [others => A.Value * mm / Prunt.s**2];
         Updates.Has_Axial_Acceleration_Limit := [others => True];
         New_Params.Axial_Acceleration_Maxes := Updates.Axial_Acceleration_Limits;
         Updated := True;
      end if;

      if J.Present then
         Check_Range (J.Value, "Jerk limit", "mm/s^3");
         Updates.Axial_Jerk_Limits := [others => J.Value * mm / Prunt.s**3];
         Updates.Has_Axial_Jerk_Limit := [others => True];
         New_Params.Axial_Jerk_Maxes := Updates.Axial_Jerk_Limits;
         Updated := True;
      end if;

      if S.Present then
         Check_Range (S.Value, "Snap limit", "mm/s^4");
         Updates.Axial_Snap_Limits := [others => S.Value * mm / Prunt.s**4];
         Updates.Has_Axial_Snap_Limit := [others => True];
         New_Params.Axial_Snap_Maxes := Updates.Axial_Snap_Limits;
         Updated := True;
      end if;

      if C.Present then
         Check_Range (C.Value, "Crackle limit", "mm/s^5");
         Updates.Axial_Crackle_Limits := [others => C.Value * mm / Prunt.s**5];
         Updates.Has_Axial_Crackle_Limit := [others => True];
         New_Params.Axial_Crackle_Maxes := Updates.Axial_Crackle_Limits;
         Updated := True;
      end if;

      if not Updated then
         raise Gcode_Bad_Inputs_Error with "Provide at least one dynamic kinematic limit.";
      end if;

      Reject_Overridden_Limits (This, Updates);

      Change_Planner_Parameters
        (Planner,
         Self_Ref,
         New_Params,
         Updates,
         This.Get_Config.Kinematics.Maximum_Tangential_Velocity,
         Live_Scale_Settings_Of (This.Get_Config.Kinematics));
   end Set_Dynamic_Kinematic_Limits;

   function Updated_Move_Limits
     (Current : Motion_Planner.Motion_Limits; A, J, S, C : Gcode_Optional_Float; X, Y, Z, E : Gcode_Optional_String)
      return Motion_Planner.Motion_Limits
   is
      use type JSON.JSON_Value_Type;

      Result  : Motion_Planner.Motion_Limits := Current;
      Updated : Boolean := False;

      function Cap (Value : Dimensionless; Name : String) return Dimensionless;
      --  The cap for a given Value: itself, or the largest representable value, which removes the cap, for zero.

      procedure Update_Axis (Axis : Axis_Name; Value : Gcode_Optional_String);
      --  Apply the caps in the axis's JSON object, if it was given.

      function Cap (Value : Dimensionless; Name : String) return Dimensionless is
      begin
         if Value = 0.0 then
            return Dimensionless'Last;
         elsif not (Value in 1.0E-6 .. 1.0E100) then
            --  Written as a negated membership so NaN fails as well.
            raise Gcode_Bad_Inputs_Error with Name & " cap must be zero or between 1.0E-6 and 1.0E100.";
         end if;
         return Value;
      end Cap;

      procedure Update_Axis (Axis : Axis_Name; Value : Gcode_Optional_String) is
         JSON_Result : JSON.Read_Result;
         Payload     : JSON.JSON_Value;

         procedure Check_Field (Name : Virtual_String; Field_Value : JSON.JSON_Value);
         --  Apply one field of Payload.

         procedure Check_Field (Name : Virtual_String; Field_Value : JSON.JSON_Value) is
            Label : constant String := Axis'Image & " " & Conversions.To_UTF_8_String (Name);
            Raw   : Dimensionless;
         begin
            if Field_Value.Kind not in JSON.JSON_Int_Type | JSON.JSON_Float_Type then
               raise Gcode_Bad_Inputs_Error with Label & " must be a number.";
            end if;
            Raw := Cap (Field_Value.Get, Label);
            if Name = "Velocity" then
               Result.Axial_Velocity_Maxes (Axis) := Raw * mm / Prunt.s;
            elsif Name = "Acceleration" then
               Result.Axial_Acceleration_Maxes (Axis) := Raw * mm / Prunt.s**2;
            elsif Name = "Jerk" then
               Result.Axial_Jerk_Maxes (Axis) := Raw * mm / Prunt.s**3;
            elsif Name = "Snap" then
               Result.Axial_Snap_Maxes (Axis) := Raw * mm / Prunt.s**4;
            elsif Name = "Crackle" then
               Result.Axial_Crackle_Maxes (Axis) := Raw * mm / Prunt.s**5;
            else
               raise Gcode_Bad_Inputs_Error
                 with
                   "JSON for "
                   & Axis'Image
                   & " contains unknown field """
                   & Conversions.To_UTF_8_String (Name)
                   & """.";
            end if;
            Updated := True;
         end Check_Field;
      begin
         if not Value.Present then
            return;
         end if;

         JSON_Result := JSON.Read (Value.Value);
         if not JSON_Result.Success then
            raise Gcode_Bad_Inputs_Error
              with
                "Invalid JSON for "
                & Axis'Image
                & " at"
                & JSON_Result.Error.Line'Image
                & ":"
                & JSON_Result.Error.Column'Image
                & ": "
                & Conversions.To_UTF_8_String (JSON_Result.Error.Message);
         end if;

         Payload := JSON_Result.Value;
         if Payload.Kind /= JSON.JSON_Object_Type then
            raise Gcode_Bad_Inputs_Error with "JSON for " & Axis'Image & " must be an object.";
         end if;
         --  Check_Field sets Updated, so an empty object alone is reported as supplying no cap.
         Payload.Map_JSON_Object (Check_Field'Access);
      end Update_Axis;
   begin
      if A.Present then
         Result.Tangential_Acceleration_Max := Cap (A.Value, "Tangential acceleration") * mm / Prunt.s**2;
         Updated := True;
      end if;
      if J.Present then
         Result.Tangential_Jerk_Max := Cap (J.Value, "Tangential jerk") * mm / Prunt.s**3;
         Updated := True;
      end if;
      if S.Present then
         Result.Tangential_Snap_Max := Cap (S.Value, "Tangential snap") * mm / Prunt.s**4;
         Updated := True;
      end if;
      if C.Present then
         Result.Tangential_Crackle_Max := Cap (C.Value, "Tangential crackle") * mm / Prunt.s**5;
         Updated := True;
      end if;
      Update_Axis (X_Axis, X);
      Update_Axis (Y_Axis, Y);
      Update_Axis (Z_Axis, Z);
      Update_Axis (E_Axis, E);

      if not Updated then
         raise Gcode_Bad_Inputs_Error with "Provide at least one cap.";
      end if;
      return Result;
   end Updated_Move_Limits;

   procedure Set_Move_Limits
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Virtual_String;
      A       : Gcode_Optional_Float;
      J       : Gcode_Optional_Float;
      S       : Gcode_Optional_Float;
      C       : Gcode_Optional_Float;
      X       : Gcode_Optional_String;
      Y       : Gcode_Optional_String;
      Z       : Gcode_Optional_String;
      E       : Gcode_Optional_String)
   is
   begin
      if P /= "Prunt" then
         raise Gcode_Bad_Inputs_Error with "The P parameter must be set to ""Prunt"".";
      end if;

      declare
         Limits : constant Motion_Planner.Motion_Limits :=
           Updated_Move_Limits (Planner.Get_Move_Limits, A, J, S, C, X, Y, Z, E);
      begin
         Check_No_Slow_Limits
           (Planner.Get_Last_Kinematic_Parameters,
            Limits,
            This.Get_Config.Kinematics.Maximum_Tangential_Velocity,
            Live_Scale_Settings_Of (This.Get_Config.Kinematics));
         Planner.Change_Move_Limits (Limits);
      end;
   end Set_Move_Limits;

end Prunt.Default_Modules.Kinematics;
