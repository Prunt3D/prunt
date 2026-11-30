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
with Ada.Strings.Fixed;
with Trendy_Test; use Trendy_Test;
with Prunt.JSON;
with Prunt.Motion_Planner;
with Prunt.Worker_Release_Test_Support;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Kinematics.Registration.Test is


   use type Motion_Planner.Motion_Limits;

   None : constant Gcode_Optional_Float := (Present => False);
   No_JSON : constant Gcode_Optional_String := (Present => False);

   function Given (Value : Dimensionless) return Gcode_Optional_Float
   is ((Present => True, Value => Value));

   function Update
     (Current    : Motion_Planner.Motion_Limits;
      A, J, S, C : Gcode_Optional_Float := None;
      X, Y, Z, E : Gcode_Optional_String := No_JSON) return Motion_Planner.Motion_Limits
   is (Updated_Move_Limits (Current, A, J, S, C, X, Y, Z, E));

   procedure Test_Updated_Move_Limits (T : in out Trendy_Test.Operation'Class);

   procedure Test_Updated_Move_Limits (T : in out Trendy_Test.Operation'Class) is
      function UTF_8 (Item : String) return Virtual_String
      renames VSS.Strings.Conversions.To_Virtual_String;

      --  Each argument is built in place. A Virtual_String in the variant part of a record returned by a function
      --  can come back with a stale pointer to its in-place text.
      X_Caps         : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Acceleration"": 1500, ""Velocity"": 60.5}"));
      X_No_Accel     : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Acceleration"": 0}"));
      X_No_Velocity  : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Velocity"": 0}"));
      E_No_Caps      : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Jerk"": 0, ""Crackle"": 0}"));
      Unknown_Field  : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Accel"": 1}"));
      Not_A_Number   : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Acceleration"": ""fast""}"));
      Not_An_Object  : constant Gcode_Optional_String := (Present => True, Value => UTF_8 ("5"));
      Empty_Object   : constant Gcode_Optional_String := (Present => True, Value => UTF_8 ("{}"));
      Invalid_JSON   : constant Gcode_Optional_String :=
        (Present => True, Value => UTF_8 ("{""Acceleration"": "));
      Limits         : Motion_Planner.Motion_Limits := Motion_Planner.No_Motion_Limits;

      procedure Expect_Rejection
        (Name : String; A : Gcode_Optional_Float := None; X : Gcode_Optional_String := No_JSON);
      --  Check that these arguments are rejected.

      procedure Expect_Rejection
        (Name : String; A : Gcode_Optional_Float := None; X : Gcode_Optional_String := No_JSON) is
      begin
         Limits := Update (Limits, A => A, X => X);
         T.Assert (False, Name & " should be rejected");
      exception
         when Gcode_Bad_Inputs_Error =>
            null;
      end Expect_Rejection;
   begin
      T.Register;

      Limits := Update (Limits, A => Given (2_000.0), J => Given (100_000.0));
      T.Assert
        (Limits.Tangential_Acceleration_Max = 2_000.0 * mm / s**2
         and then Limits.Tangential_Jerk_Max = 100_000.0 * mm / s**3
         and then Limits.Tangential_Snap_Max = Motion_Planner.No_Motion_Limits.Tangential_Snap_Max
         and then Limits.Axial_Acceleration_Maxes = Motion_Planner.No_Motion_Limits.Axial_Acceleration_Maxes,
         "A and J cap the tangential acceleration and jerk, and nothing else");

      Limits := Update (Limits, X => X_Caps);
      T.Assert
        (Limits.Axial_Acceleration_Maxes (X_Axis) = 1_500.0 * mm / s**2
         and then Limits.Axial_Velocity_Maxes (X_Axis) = 60.5 * mm / s
         and then Limits.Axial_Acceleration_Maxes (Y_Axis)
                  = Motion_Planner.No_Motion_Limits.Axial_Acceleration_Maxes (Y_Axis)
         and then Limits.Tangential_Acceleration_Max = 2_000.0 * mm / s**2,
         "An axis object caps that axis, and caps that are not given keep their values");

      Limits := Update (Limits, J => Given (0.0), X => X_No_Accel);
      T.Assert
        (Limits.Tangential_Jerk_Max = Motion_Planner.No_Motion_Limits.Tangential_Jerk_Max
         and then Limits.Axial_Acceleration_Maxes (X_Axis)
                  = Motion_Planner.No_Motion_Limits.Axial_Acceleration_Maxes (X_Axis)
         and then Limits.Tangential_Acceleration_Max = 2_000.0 * mm / s**2
         and then Limits.Axial_Velocity_Maxes (X_Axis) = 60.5 * mm / s,
         "Zero removes a cap and leaves the others");

      Limits := Update (Limits, A => Given (0.0), X => X_No_Velocity, E => E_No_Caps);
      T.Assert (Limits = Motion_Planner.No_Motion_Limits, "Removing every cap gives no caps at all");

      Expect_Rejection ("No caps at all");
      Expect_Rejection ("A negative cap", A => Given (-1.0));
      Expect_Rejection ("A cap below 1E-6", A => Given (1.0E-7));
      Expect_Rejection ("An unknown field", X => Unknown_Field);
      Expect_Rejection ("A non-numeric cap", X => Not_A_Number);
      Expect_Rejection ("A JSON value that is not an object", X => Not_An_Object);
      Expect_Rejection ("An empty axis object and no other caps", X => Empty_Object);
      Expect_Rejection ("Invalid JSON", X => Invalid_JSON);
      T.Assert (Limits = Motion_Planner.No_Motion_Limits, "Rejected arguments change nothing");
   end Test_Updated_Move_Limits;

   ------------------------------------------------------------------------------------------------------------------
   --  Limits which are too low for the speed they apply to, and limits above what the planner is given
   ------------------------------------------------------------------------------------------------------------------

   function Fast_Parameters return Motion_Planner.Kinematic_Parameters
   is ((Tangential_Velocity_Max     => 300.0 * mm / s,
        Tangential_Acceleration_Max => 1.0E24 * mm / s**2,
        Tangential_Jerk_Max         => 1.0E24 * mm / s**3,
        Tangential_Snap_Max         => 1.0E24 * mm / s**4,
        Tangential_Crackle_Max      => 1.0E24 * mm / s**5,
        Axial_Velocity_Maxes        => [others => 300.0 * mm / s],
        Axial_Acceleration_Maxes    => [others => 3_000.0 * mm / s**2],
        Axial_Jerk_Maxes            => [others => 3.0E5 * mm / s**3],
        Axial_Snap_Maxes            => [others => 3.0E8 * mm / s**4],
        Axial_Crackle_Maxes         => [others => 3.0E11 * mm / s**5],
        others                      => <>));
   --  Parameters in which every limit is far from slow.

   Problems      : array (1 .. 40) of Slow_Limit;
   Problem_Count : Natural := 0;
   --  The slow limits which the last call of Find reported.

   procedure Collect (Problem : Slow_Limit);

   procedure Collect (Problem : Slow_Limit) is
   begin
      Problem_Count := Problem_Count + 1;
      Problems (Problem_Count) := Problem;
   end Collect;

   procedure Find (Params : Motion_Planner.Kinematic_Parameters);

   procedure Find (Params : Motion_Planner.Kinematic_Parameters) is
   begin
      Problem_Count := 0;
      Find_Slow_Limits (Params, Collect'Access);
   end Find;

   function Only_Problem_Is
     (Derivative : Limited_Derivative; Tangential : Boolean; Axis : Axis_Name; Top_Speed : Velocity) return Boolean
   is (Problem_Count = 1
       and then Problems (1).Derivative = Derivative
       and then Problems (1).Tangential = Tangential
       and then (Tangential or else Problems (1).Axis = Axis)
       and then Problems (1).Top_Speed = Top_Speed);

   procedure Test_Find_Slow_Limits (T : in out Trendy_Test.Operation'Class);

   procedure Test_Find_Slow_Limits (T : in out Trendy_Test.Operation'Class) is
      Params : Motion_Planner.Kinematic_Parameters := Fast_Parameters;
   begin
      T.Register (Parallelize => False);

      Find (Params);
      T.Assert (Problem_Count = 0, "Ordinary limits are not slow");

      --  Acceleration: the speed may be 30 times the limit.
      Params.Axial_Acceleration_Maxes (X_Axis) := 10.0 * mm / s**2;
      Find (Params);
      T.Assert (Problem_Count = 0, "300 mm/s is reached in exactly 30 s at 10 mm/s^2, which is accepted");
      Params.Axial_Acceleration_Maxes (X_Axis) := 9.99 * mm / s**2;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Acceleration_Limit, False, X_Axis, 300.0 * mm / s)
         and then Problems (1).Minimum = 10.0
         and then Problems (1).Limit = 9.99,
         "An acceleration limit below a thirtieth of the axis's speed is slow, and nothing else is reported");

      --  Jerk: 30**2 times.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 900.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 900.0 * mm / s];
      Params.Axial_Jerk_Maxes (Y_Axis) := 1.0 * mm / s**3;
      Find (Params);
      T.Assert (Problem_Count = 0, "A jerk limit of the speed over 900 is accepted");
      Params.Axial_Jerk_Maxes (Y_Axis) := 0.999 * mm / s**3;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Jerk_Limit, False, Y_Axis, 900.0 * mm / s) and then Problems (1).Minimum = 1.0,
         "A jerk limit below the speed over 900 is slow");

      --  Snap: 2 * 30**3 times.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 54_000.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 54_000.0 * mm / s];
      Params.Axial_Snap_Maxes (Z_Axis) := 1.0 * mm / s**4;
      Find (Params);
      T.Assert (Problem_Count = 0, "A snap limit of the speed over 54000 is accepted");
      Params.Axial_Snap_Maxes (Z_Axis) := 0.999 * mm / s**4;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Snap_Limit, False, Z_Axis, 54_000.0 * mm / s) and then Problems (1).Minimum = 1.0,
         "A snap limit below the speed over 54000 is slow");

      --  Crackle: 8 * 30**4 times.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 6_480_000.0 * mm / s;
      Params.Axial_Velocity_Maxes := [others => 6_480_000.0 * mm / s];
      Params.Axial_Acceleration_Maxes := [others => 1.0E6 * mm / s**2];
      Params.Axial_Crackle_Maxes (E_Axis) := 1.0 * mm / s**5;
      Find (Params);
      T.Assert (Problem_Count = 0, "A crackle limit of the speed over 6480000 is accepted");
      Params.Axial_Crackle_Maxes (E_Axis) := 0.999 * mm / s**5;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Crackle_Limit, False, E_Axis, 6_480_000.0 * mm / s) and then Problems (1).Minimum = 1.0,
         "A crackle limit below the speed over 6480000 is slow");

      --  The tangential limits, against the tangential velocity limit.
      Params := Fast_Parameters;
      Params.Tangential_Acceleration_Max := 10.0 * mm / s**2;
      Find (Params);
      T.Assert (Problem_Count = 0, "A tangential acceleration limit of a thirtieth of the top speed is accepted");
      Params.Tangential_Acceleration_Max := 9.99 * mm / s**2;
      Params.Tangential_Jerk_Max := 0.3 * mm / s**3;
      Params.Tangential_Snap_Max := 0.005 * mm / s**4;
      Params.Tangential_Crackle_Max := 0.000_04 * mm / s**5;
      Find (Params);
      T.Assert
        (Problem_Count = 4
         and then (for all I in 1 .. 4 => Problems (I).Tangential and then Problems (I).Top_Speed = 300.0 * mm / s)
         and then Problems (1).Derivative = Acceleration_Limit
         and then Problems (2).Derivative = Jerk_Limit
         and then Problems (3).Derivative = Snap_Limit
         and then Problems (4).Derivative = Crackle_Limit,
         "Each tangential limit is slow below its own share of the tangential top speed");

      --  With the tangential velocity limit disabled the toolhead is as fast as the axes allow together.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Params.Axial_Velocity_Maxes :=
        [X_Axis => 300.0 * mm / s, Y_Axis => 400.0 * mm / s, Z_Axis => 1.0E-6 * mm / s, E_Axis => 1.0E-6 * mm / s];
      Params.Tangential_Acceleration_Max := 17.0 * mm / s**2;
      Find (Params);
      T.Assert (Problem_Count = 0, "500 mm/s along the diagonal is reached within 30 s at 17 mm/s^2");
      Params.Tangential_Acceleration_Max := 16.0 * mm / s**2;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Acceleration_Limit, True, X_Axis, 500.0 * mm / s),
         "The tangential limits are compared with the fastest speed which the axial velocity limits allow");

      --  An axis is no faster than the tangential velocity limit lets it be.
      Params := Fast_Parameters;
      Params.Axial_Velocity_Maxes (X_Axis) := 1.0E100 * mm / s;
      Params.Axial_Acceleration_Maxes (X_Axis) := 10.0 * mm / s**2;
      Find (Params);
      T.Assert (Problem_Count = 0, "A disabled axial velocity limit leaves the tangential one as the top speed");
      Params.Axial_Acceleration_Maxes (X_Axis) := 9.99 * mm / s**2;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Acceleration_Limit, False, X_Axis, 300.0 * mm / s),
         "An axis's limits are compared with the tangential velocity limit where that is the lower");

      --  Except E when the tangential velocity is measured in XYZ only.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 10.0 * mm / s;
      Params.Axial_Acceleration_Maxes (E_Axis) := 9.99 * mm / s**2;
      Params.Ignore_E_In_XYZE := False;
      Find (Params);
      T.Assert (Problem_Count = 0, "The tangential velocity limit bounds E when it is measured in XYZE");
      Params.Ignore_E_In_XYZE := True;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Acceleration_Limit, False, E_Axis, 300.0 * mm / s),
         "The tangential velocity limit does not bound E when it is measured in XYZ");

      --  The toolhead is then as fast as XYZ together, 17.3 mm/s here, or E alone, whichever is faster.
      Params := Fast_Parameters;
      Params.Tangential_Velocity_Max := 200.0 * mm / s;
      Params.Axial_Velocity_Maxes := [X_Axis | Y_Axis | Z_Axis => 10.0 * mm / s, E_Axis => 100.0 * mm / s];
      Params.Tangential_Acceleration_Max := 3.34 * mm / s**2;
      Find (Params);
      T.Assert (Problem_Count = 0, "E-only moves at 100 mm/s are reached within 30 s at 3.34 mm/s^2");
      Params.Tangential_Acceleration_Max := 3.33 * mm / s**2;
      Find (Params);
      T.Assert
        (Only_Problem_Is (Acceleration_Limit, True, X_Axis, 100.0 * mm / s),
         "The tangential limits are compared with the faster of XYZ together and E when E is measured on its own");
   end Test_Find_Slow_Limits;

   procedure Test_Slow_Limit_Messages (T : in out Trendy_Test.Operation'Class);

   procedure Test_Slow_Limit_Messages (T : in out Trendy_Test.Operation'Class) is
      Axial      : constant String :=
        Slow_Limit_Message
          ((Derivative => Acceleration_Limit,
            Tangential => False,
            Axis       => X_Axis,
            Limit      => 9.99,
            Top_Speed  => 500.0 * mm / s,
            Minimum    => 500.0 / 30.0));
      Tangential : constant String :=
        Slow_Limit_Message
          ((Derivative => Crackle_Limit,
            Tangential => True,
            Axis       => X_Axis,
            Limit      => 0.5,
            Top_Speed  => 6_480_000.0 * mm / s,
            Minimum    => 1.0));
      High       : constant String :=
        Slow_Limit_Message
          ((Derivative => Jerk_Limit,
            Tangential => False,
            Axis       => E_Axis,
            Limit      => 0.000_012_5,
            Top_Speed  => 1.0E100 * mm / s,
            Minimum    => 1.0E100 / 900.0));
   begin
      T.Register;

      T.Assert
        (Axial
         = "The X axis acceleration limit of 9.99 mm/s^2 is too low: the axis would need more than 30 seconds to "
           & "reach its top speed of 500 mm/s. It must be at least 16.67 mm/s^2 for that speed.",
         "An axial limit's message names the axis, the time, the speed and the lowest limit, rounded up: " & Axial);
      T.Assert
        (Tangential
         = "The tangential crackle limit of 0.5 mm/s^5 is too low: the toolhead would need more than 240 seconds to "
           & "reach its top speed of 6480000 mm/s. It must be at least 1 mm/s^5 for that speed.",
         "A tangential limit's message speaks of the toolhead: " & Tangential);
      T.Assert
        (High
         = "The E axis jerk limit of 1.25E-5 mm/s^3 is too low: the axis would need more than 60 seconds to "
           & "reach its top speed of 1E100 mm/s. A limit above 1E24 mm/s^3 is treated as 1E24 mm/s^3, so lower the "
           & "E axis velocity limit to at most 9E26 mm/s instead.",
         "Very large and very small numbers are written with an exponent, and a limit which would have to be above "
         & "what the planner is given asks for a lower speed: " & High);
   end Test_Slow_Limit_Messages;

   Reported_Count   : Natural := 0;
   Reported_Path    : Config.Config_Path;
   Reported_Message : Virtual_String;
   --  How many configuration errors Report_Slow_Limits reported last, and the last of them.

   procedure Collect_Config_Error (Path : Config.Config_Path; Message : Virtual_String);

   procedure Collect_Config_Error (Path : Config.Config_Path; Message : Virtual_String) is
   begin
      Reported_Count := Reported_Count + 1;
      Reported_Path := Path;
      Reported_Message := Message;
   end Collect_Config_Error;

   procedure Test_Report_Slow_Limits (T : in out Trendy_Test.Operation'Class);

   procedure Test_Report_Slow_Limits (T : in out Trendy_Test.Operation'Class) is
      use type Config.Config_Data_Paths.Vector;

      Settings : constant Live_Scale_Settings := (Maximum_Flow_Scale => 1.3, others => <>);
      --  The defaults of the configuration: an overshoot of 1 % and at most 5 s.
      Params   : Motion_Planner.Kinematic_Parameters := Fast_Parameters;
   begin
      T.Register (Parallelize => False);

      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert (Reported_Count = 0, "A configuration without slow limits has no such error");

      Params.Axial_Snap_Maxes (Z_Axis) := 0.001 * mm / s**4;
      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert
        (Reported_Count = 1
         and then Reported_Path.Path = Config.Config_Data_Paths.Vector'["Kinematics", "Axial_Snap_Limits", "Z_AXIS"]
         and then Reported_Message
                  = "The Z axis snap limit of 0.001 mm/s^4 is too low: the axis would need more than 120 seconds "
                    & "to reach its top speed of 300 mm/s. It must be at least 0.005556 mm/s^4 for that speed.",
         "A slow axial limit is reported at that axis's setting: "
         & VSS.Strings.Conversions.To_UTF_8_String (Reported_Message));

      Params := Fast_Parameters;
      Params.Tangential_Jerk_Max := 0.1 * mm / s**3;
      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert
        (Reported_Count = 1
         and then Reported_Path.Path = Config.Config_Data_Paths.Vector'["Kinematics", "Maximum_Tangential_Jerk"],
         "A slow tangential limit is reported at the tangential setting");

      --  Y takes 10 s to reach 300 mm/s at 30 mm/s^2, which is not slow, but pausing from full speed then takes about
      --  30 s.
      Params := Fast_Parameters;
      Params.Axial_Acceleration_Maxes (Y_Axis) := 30.0 * mm / s**2;
      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert
        (Reported_Count = 1
         and then Reported_Path.Path
                  = Config.Config_Data_Paths.Vector'["Kinematics", "Axial_Acceleration_Limits", "Y_AXIS"]
         and then VSS.Strings.Conversions.To_UTF_8_String (Reported_Message) (1 .. 23) = "Pausing from full speed",
         "Limits that make pausing take more than 5 s are reported at the slowest axis's acceleration limit: "
         & VSS.Strings.Conversions.To_UTF_8_String (Reported_Message));
      T.Assert
        (Ada.Strings.Fixed.Index
           (VSS.Strings.Conversions.To_UTF_8_String (Reported_Message),
            "a Maximum Pause Overshoot of 1 %, more than the Maximum Pause Time of 5 seconds")
         /= 0,
         "The message gives the overshoot and the time that the limits are checked with: "
         & VSS.Strings.Conversions.To_UTF_8_String (Reported_Message));

      --  E takes 0.6 s to reach its top speed: with its half share of the overshoot, a pause takes about 3.6 s, but a
      --  change of the flow scale over its whole range about 5.6 s.
      Params := Fast_Parameters;
      Params.Axial_Acceleration_Maxes (E_Axis) := 500.0 * mm / s**2;
      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert
        (Reported_Count = 1
         and then Reported_Path.Path
                  = Config.Config_Data_Paths.Vector'["Kinematics", "Axial_Acceleration_Limits", "E_AXIS"]
         and then VSS.Strings.Conversions.To_UTF_8_String (Reported_Message) (1 .. 31)
                  = "Changing the live flow scale ov",
         "Limits that make a flow change take more than 5 s are reported at E's acceleration limit: "
         & VSS.Strings.Conversions.To_UTF_8_String (Reported_Message));

      --  The same limits pass with more time or more overshoot, the flow change then taking about 2.9 s.
      Reported_Count := 0;
      Report_Slow_Limits (Params, (Settings with delta Maximum_Time => 6.0 * s), Collect_Config_Error'Access);
      T.Assert (Reported_Count = 0, "A longer Maximum_Pause_Time allows a slower flow change");
      Reported_Count := 0;
      Report_Slow_Limits (Params, (Settings with delta Overshoot => 0.1), Collect_Config_Error'Access);
      T.Assert (Reported_Count = 0, "A larger Maximum_Pause_Overshoot makes the flow change faster");

      --  Less overshoot and a shorter time reject limits that the defaults allow: X and Y take 0.3 s to reach their
      --  top speed at 1000 mm/s^2, so pausing takes about 0.9 s, and 1.3 s with the least overshoot. E takes 0.01 s,
      --  so that its flow changes stay quick.
      Params := Fast_Parameters;
      Params.Axial_Acceleration_Maxes (X_Axis) := 1_000.0 * mm / s**2;
      Params.Axial_Acceleration_Maxes (Y_Axis) := 1_000.0 * mm / s**2;
      Params.Axial_Velocity_Maxes (E_Axis) := 30.0 * mm / s;
      Reported_Count := 0;
      Report_Slow_Limits (Params, Settings, Collect_Config_Error'Access);
      T.Assert (Reported_Count = 0, "Pausing in under a second is allowed by default");
      Reported_Count := 0;
      Report_Slow_Limits
        (Params, (Settings with delta Maximum_Time => 1.0 * s, Overshoot => 0.001), Collect_Config_Error'Access);
      T.Assert
        (Reported_Count = 1
         and then VSS.Strings.Conversions.To_UTF_8_String (Reported_Message) (1 .. 23) = "Pausing from full speed",
         "The least overshoot and the shortest time reject pausing in 1.3 s: "
         & VSS.Strings.Conversions.To_UTF_8_String (Reported_Message));
   end Test_Report_Slow_Limits;

   --  A planner which holds parameters and caps, and counts the changes which the commands make to them.

   Planner_Params    : Motion_Planner.Kinematic_Parameters;
   Planner_Caps      : Motion_Planner.Motion_Limits;
   Parameter_Changes : Natural := 0;
   Cap_Changes       : Natural := 0;
   Queued_Updates    : Runtime_Kinematics_Updates;
   --  What the last change of parameters will store in the configuration once the planner has changed over.

   type Mock_Planner is new Planner_Interface with null record;

   overriding
   function Get_Last_Position (This : Mock_Planner) return Position
   is ([others => 0.0 * mm]);
   overriding
   function Next_Move_Starts_From_Stop (This : Mock_Planner) return Boolean
   is (True);
   overriding
   function Is_Estimate (This : Mock_Planner) return Boolean
   is (False);
   overriding
   function Get_Last_Kinematic_Parameters (This : Mock_Planner) return Motion_Planner.Kinematic_Parameters
   is (Planner_Params);
   overriding
   function Get_State_Anchor_Corner_ID (This : Mock_Planner) return Planner_Corner_ID
   is (0);
   overriding
   function Get_Last_Executed_Corner_ID (This : Mock_Planner) return Planner_Corner_ID
   is (0);
   overriding
   procedure Mark_Axis_Homed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   procedure Mark_Axis_Unhomed (This : Mock_Planner; Axis : Axis_Name) is null;
   overriding
   function Axis_Is_Homed (This : Mock_Planner; Axis : Axis_Name) return Boolean
   is (True);
   overriding
   function Cancellation_Is_Active (This : Mock_Planner) return Boolean
   is (False);
   overriding
   procedure Add_Corner
     (This          : Mock_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is null;
   overriding
   procedure Add_Helix
     (This          : Mock_Planner;
      Center        : Position;
      Pos           : Position;
      Clockwise     : Boolean;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True)
   is null;
   overriding
   procedure Add_Corner_Data (This : Mock_Planner; Corner_Data : Extra_Corner_Data'Class) is null;
   overriding
   procedure Flush
     (This        : Mock_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is null;
   overriding
   procedure Resolve_Homing_Move (This : Mock_Planner; Stopped_Position : Position) is null;
   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Mock_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record));
   overriding
   procedure Change_Move_Limits (This : Mock_Planner; Limits : Motion_Planner.Motion_Limits);
   overriding
   function Get_Move_Limits (This : Mock_Planner) return Motion_Planner.Motion_Limits
   is (Planner_Caps);
   overriding
   procedure Flush_And_Reset_Position
     (This          : Mock_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False)
   is null;

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Mock_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is
      pragma Unreferenced (This);
   begin
      Planner_Params := Params;
      Parameter_Changes := Parameter_Changes + 1;
      Queued_Updates := Kinematics_Config_Update (Extra_Data).Updates;
   end Flush_And_Change_Kinematic_Parameters;

   overriding
   procedure Change_Move_Limits (This : Mock_Planner; Limits : Motion_Planner.Motion_Limits) is
      pragma Unreferenced (This);
   begin
      Planner_Caps := Limits;
      Cap_Changes := Cap_Changes + 1;
   end Change_Move_Limits;

   procedure Test_Limit_Commands (T : in out Trendy_Test.Operation'Class);

   procedure Test_Limit_Commands (T : in out Trendy_Test.Operation'Class) is
      Planner  : constant Mock_Planner := (null record);
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Device   : constant Module := (My_Modules.Module with null record);
      File     : constant Config.Config_File :=
        Config.Create (Next_Test_Filename, ["Kinematics" => Device.Config_Schema]);
      Instance : Module_Instance;
      --  The commands take the instance which they are dispatched to. M203 and M205 read its configuration to reject
      --  changes to overridden limits, so it is initialized without overrides. It is declared after File so that it
      --  releases its configuration first.

      X_Slow_Acceleration : constant Gcode_Optional_String :=
        (Present => True, Value => VSS.Strings.Conversions.To_Virtual_String ("{""Acceleration"": 9.99}"));
      X_Low_Velocity      : constant Gcode_Optional_String :=
        (Present => True, Value => VSS.Strings.Conversions.To_Virtual_String ("{""Velocity"": 100}"));
      X_No_Velocity_Cap   : constant Gcode_Optional_String :=
        (Present => True, Value => VSS.Strings.Conversions.To_Virtual_String ("{""Velocity"": 0}"));
      X_Tiny_Acceleration : constant Gcode_Optional_String :=
        (Present => True, Value => VSS.Strings.Conversions.To_Virtual_String ("{""Acceleration"": 0.05}"));

      procedure Expect_Rejection (Name : String; Run : not null access procedure; Diagnostic : String := "");
      --  Check that Run raises Gcode_Bad_Inputs_Error, with a message which contains Diagnostic, and changes neither
      --  the parameters nor the caps.

      procedure Expect_Rejection (Name : String; Run : not null access procedure; Diagnostic : String := "") is
         Parameter_Changes_Before : constant Natural := Parameter_Changes;
         Cap_Changes_Before       : constant Natural := Cap_Changes;
      begin
         Run.all;
         T.Assert (False, Name & " should be rejected");
      exception
         when Error : Gcode_Bad_Inputs_Error =>
            T.Assert
              (Parameter_Changes = Parameter_Changes_Before and then Cap_Changes = Cap_Changes_Before,
               Name & " should change nothing");
            T.Assert
              (Diagnostic = ""
               or else Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), Diagnostic) /= 0,
               Name & " should be rejected with """ & Diagnostic & """: " & Ada.Exceptions.Exception_Message (Error));
      end Expect_Rejection;

      procedure Feedrate_Too_High;
      procedure Feedrate_Too_Low;
      procedure Feedrate_Too_High_For_Cap;
      procedure Feedrate_Too_High_For_Configuration;
      procedure Feedrate_Pause_Too_Slow;
      procedure Acceleration_Pause_Too_Slow;
      procedure Acceleration_Too_Low;
      procedure Jerk_Too_Low;
      procedure Snap_Too_Low;
      procedure Crackle_Too_Low;
      procedure Acceleration_Above_Range;
      procedure Jerk_Below_Range;
      procedure Acceleration_Cap_Too_Low;
      procedure Tangential_Cap_Too_Low;
      procedure Velocity_Cap_Removed;
      procedure Tangential_Cap_Too_Low_For_Motors;

      type Value_List is array (Positive range <>) of Dimensionless;

      Out_Of_Range_Values : constant Value_List := [0.0, -1.0, 1.01E100];
      --  Values outside 1E-6 .. 1E100, the range of every limit in the configuration.

      Bad_Name  : Character := 'X';
      Bad_Value : Dimensionless := 0.0;
      --  The one parameter which Bad_Feedrate or Bad_Dynamic_Limit gives, and its value.

      function Bad_Parameter (Name : Character) return Gcode_Optional_Float
      is (if Name = Bad_Name then Given (Bad_Value) else None);

      procedure Bad_Feedrate;
      procedure Bad_Dynamic_Limit;

      procedure Bad_Feedrate is
      begin
         Set_Max_Feedrate
           (Instance,
            Self_Ref,
            Planner,
            X => Bad_Parameter ('X'),
            Y => Bad_Parameter ('Y'),
            Z => Bad_Parameter ('Z'),
            E => Bad_Parameter ('E'));
      end Bad_Feedrate;

      procedure Bad_Dynamic_Limit is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance,
            Self_Ref,
            Planner,
            "Prunt",
            A => Bad_Parameter ('A'),
            J => Bad_Parameter ('J'),
            S => Bad_Parameter ('S'),
            C => Bad_Parameter ('C'));
      end Bad_Dynamic_Limit;

      procedure Feedrate_Too_High is
      begin
         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => Given (90_001.0), Y => None, Z => None, E => None);
      end Feedrate_Too_High;

      procedure Feedrate_Too_Low is
      begin
         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => None, Y => Given (1.0E-7), Z => None, E => None);
      end Feedrate_Too_Low;

      procedure Feedrate_Too_High_For_Cap is
      begin
         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => None, Y => None, Z => Given (301.0), E => None);
      end Feedrate_Too_High_For_Cap;

      procedure Feedrate_Too_High_For_Configuration is
      begin
         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => Given (10.0), Y => None, Z => None, E => None);
      end Feedrate_Too_High_For_Configuration;

      procedure Feedrate_Pause_Too_Slow is
      begin
         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => Given (20_000.0), Y => None, Z => None, E => None);
      end Feedrate_Pause_Too_Slow;

      procedure Acceleration_Pause_Too_Slow is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => Given (30.0), J => None, S => None, C => None);
      end Acceleration_Pause_Too_Slow;

      procedure Acceleration_Too_Low is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => Given (9.99), J => None, S => None, C => None);
      end Acceleration_Too_Low;

      procedure Jerk_Too_Low is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => None, J => Given (0.33), S => None, C => None);
      end Jerk_Too_Low;

      procedure Snap_Too_Low is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => None, J => None, S => Given (0.005), C => None);
      end Snap_Too_Low;

      procedure Crackle_Too_Low is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => None, J => None, S => None, C => Given (0.000_04));
      end Crackle_Too_Low;

      procedure Acceleration_Above_Range is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => Given (1.01E100), J => None, S => None, C => None);
      end Acceleration_Above_Range;

      procedure Jerk_Below_Range is
      begin
         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => None, J => Given (1.0E-7), S => None, C => None);
      end Jerk_Below_Range;

      procedure Acceleration_Cap_Too_Low is
      begin
         Set_Move_Limits
           (Instance,
            Planner,
            "Prunt",
            A => None,
            J => None,
            S => None,
            C => None,
            X => X_Slow_Acceleration,
            Y => No_JSON,
            Z => No_JSON,
            E => No_JSON);
      end Acceleration_Cap_Too_Low;

      procedure Tangential_Cap_Too_Low is
      begin
         Set_Move_Limits
           (Instance,
            Planner,
            "Prunt",
            A => Given (9.99),
            J => None,
            S => None,
            C => None,
            X => No_JSON,
            Y => No_JSON,
            Z => No_JSON,
            E => No_JSON);
      end Tangential_Cap_Too_Low;

      procedure Velocity_Cap_Removed is
      begin
         Set_Move_Limits
           (Instance,
            Planner,
            "Prunt",
            A => None,
            J => None,
            S => None,
            C => None,
            X => X_No_Velocity_Cap,
            Y => No_JSON,
            Z => No_JSON,
            E => No_JSON);
      end Velocity_Cap_Removed;

      procedure Tangential_Cap_Too_Low_For_Motors is
      begin
         Set_Move_Limits
           (Instance,
            Planner,
            "Prunt",
            A => Given (0.03),
            J => None,
            S => None,
            C => None,
            X => No_JSON,
            Y => No_JSON,
            Z => No_JSON,
            E => No_JSON);
      end Tangential_Cap_Too_Low_For_Motors;
   begin
      T.Register (Parallelize => False);

      declare
         Data : constant Config.Config_Data := File.Get_Data ("Kinematics");
      begin
         Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, Self_Ref);
      end;

      Parameter_Changes := 0;
      Cap_Changes := 0;
      Planner_Caps := Motion_Planner.No_Motion_Limits;

      --  M203: 3000 mm/s^2 reaches 2000 mm/s in 0.67 s, so pausing from full speed takes about 2 s. The tangential
      --  velocity limit is disabled so that the axis's own limit is its top speed.
      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Set_Max_Feedrate (Instance, Self_Ref, Planner, X => Given (2_000.0), Y => None, Z => None, E => None);
      T.Assert
        (Parameter_Changes = 1 and then Planner_Params.Axial_Velocity_Maxes (X_Axis) = 2_000.0 * mm / s,
         "M203 accepts a feedrate which the axis can pause from in under 5 s");

      --  20000 mm/s takes 6.7 s to reach, which is not slow, but pausing from it would take about 20 s.
      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Expect_Rejection
        ("M203 with a feedrate which pausing from takes more than 5 s",
         Feedrate_Pause_Too_Slow'Access,
         Diagnostic => "Pausing from full speed");

      --  On a linear delta the controller lowers the planner's tangential velocity limit to what the motors allow,
      --  but loading the configuration checks the configured one, 10 mm/s here, so M203 does as well. Otherwise M500
      --  could save a limit which the next start rejects.
      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0 * mm / s;
      Planner_Params.Axial_Acceleration_Maxes (X_Axis) := 0.1 * mm / s**2;
      Expect_Rejection
        ("M203 with a feedrate which is slow for the configured tangential velocity limit",
         Feedrate_Too_High_For_Configuration'Access);

      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Expect_Rejection
        ("M203 with a feedrate which the axis's acceleration cannot reach in 30 s", Feedrate_Too_High'Access);
      Expect_Rejection
        ("M203 with a feedrate below 1E-6", Feedrate_Too_Low'Access, Diagnostic => "Y_AXIS feedrate must be between");

      --  A limit which the configuration cannot hold is rejected before the planner gets it. Otherwise storing it at
      --  the end of the block fails, and a zero or negative limit leaves the planner no profile for that axis.
      for Name of String'("XYZE") loop
         for Value of Out_Of_Range_Values loop
            Bad_Name := Name;
            Bad_Value := Value;
            Expect_Rejection
              ("M203 " & Name & Value'Image,
               Bad_Feedrate'Access,
               Diagnostic => Name & "_AXIS feedrate must be between 1.0E-6 and 1.0E100 mm/s.");
         end loop;
      end loop;

      --  M205 sets the limit of every axis. At 1000 mm/s^2 the axes reach 300 mm/s in 0.3 s, so pausing from full
      --  speed, and changing the live flow over its whole range, take under 3 s.
      Planner_Params := Fast_Parameters;
      Set_Dynamic_Kinematic_Limits
        (Instance, Self_Ref, Planner, "Prunt", A => Given (1_000.0), J => Given (1.0E24), S => None, C => None);
      T.Assert
        (Parameter_Changes = 2
         and then Planner_Params.Axial_Acceleration_Maxes (Z_Axis) = 1_000.0 * mm / s**2
         and then Planner_Params.Axial_Jerk_Maxes (E_Axis) = 1.0E24 * mm / s**3,
         "M205 accepts a limit which leaves pausing quick enough, and gives the planner a limit of 1E24 as it is");

      --  A limit above 1E24 behaves as 1E24: that is what the planner gets, while the configuration keeps the value
      --  as it was given.
      Planner_Params := Fast_Parameters;
      Set_Dynamic_Kinematic_Limits
        (Instance,
         Self_Ref,
         Planner,
         "Prunt",
         A => Given (1.0E100),
         J => Given (1.0E24),
         S => Given (123_456_789.0),
         C => Given (1.0E25));
      T.Assert
        (Parameter_Changes = 3
         and then (for all Axis in Axis_Name =>
                     Planner_Params.Axial_Acceleration_Maxes (Axis) = 1.0E24 * mm / s**2
                     and then Planner_Params.Axial_Jerk_Maxes (Axis) = 1.0E24 * mm / s**3
                     and then Planner_Params.Axial_Snap_Maxes (Axis) = 123_456_789.0 * mm / s**4
                     and then Planner_Params.Axial_Crackle_Maxes (Axis) = 1.0E24 * mm / s**5),
         "M205 gives the planner 1E24 for a limit above it and every other limit unchanged");
      T.Assert
        (Queued_Updates.Has_Axial_Acceleration_Limit (X_Axis)
         and then Queued_Updates.Axial_Acceleration_Limits (X_Axis) = 1.0E100 * mm / s**2
         and then Queued_Updates.Axial_Snap_Limits (Y_Axis) = 123_456_789.0 * mm / s**4
         and then Queued_Updates.Axial_Crackle_Limits (E_Axis) = 1.0E25 * mm / s**5,
         "M205 leaves the limit as it was given for the configuration to store");
      Planner_Params := Fast_Parameters;
      Expect_Rejection ("M205 with a slow acceleration limit", Acceleration_Too_Low'Access);
      Expect_Rejection
        ("M205 with an acceleration limit which makes pausing take more than 5 s",
         Acceleration_Pause_Too_Slow'Access,
         Diagnostic => "Pausing from full speed");
      Expect_Rejection ("M205 with a slow jerk limit", Jerk_Too_Low'Access);
      Expect_Rejection ("M205 with a slow snap limit", Snap_Too_Low'Access);
      Expect_Rejection ("M205 with a slow crackle limit", Crackle_Too_Low'Access);
      Expect_Rejection
        ("M205 with an acceleration limit above 1E100",
         Acceleration_Above_Range'Access,
         Diagnostic => "Acceleration limit must be between");
      Expect_Rejection
        ("M205 with a jerk limit below 1E-6", Jerk_Below_Range'Access, Diagnostic => "Jerk limit must be between");
      for Name of String'("AJSC") loop
         for Value of Out_Of_Range_Values loop
            Bad_Name := Name;
            Bad_Value := Value;
            Expect_Rejection
              ("M205 " & Name & Value'Image,
               Bad_Dynamic_Limit'Access,
               Diagnostic =>
                 (case Name is
                    when 'A'    => "Acceleration",
                    when 'J'    => "Jerk",
                    when 'S'    => "Snap",
                    when others => "Crackle")
                 & " limit must be between 1.0E-6 and 1.0E100 mm/s^");
         end loop;
      end loop;

      --  M204 lowers limits, so a cap can make one slow.
      Planner_Params := Fast_Parameters;
      Expect_Rejection ("M204 with an axial acceleration cap which is slow", Acceleration_Cap_Too_Low'Access);
      Expect_Rejection ("M204 with a tangential acceleration cap which is slow", Tangential_Cap_Too_Low'Access);
      Set_Move_Limits
        (Instance,
         Planner,
         "Prunt",
         A => Given (10.0),
         J => None,
         S => None,
         C => None,
         X => X_Low_Velocity,
         Y => No_JSON,
         Z => No_JSON,
         E => No_JSON);
      T.Assert
        (Cap_Changes = 1
         and then Planner_Caps.Tangential_Acceleration_Max = 10.0 * mm / s**2
         and then Planner_Caps.Axial_Velocity_Maxes (X_Axis) = 100.0 * mm / s,
         "M204 accepts caps which leave no limit slow");

      --  With X capped at 100 mm/s an acceleration cap of 9.99 mm/s^2 is not slow for it.
      Set_Move_Limits
        (Instance,
         Planner,
         "Prunt",
         A => Given (0.0),
         J => None,
         S => None,
         C => None,
         X => X_Slow_Acceleration,
         Y => No_JSON,
         Z => No_JSON,
         E => No_JSON);
      T.Assert
        (Cap_Changes = 2 and then Planner_Caps.Axial_Acceleration_Maxes (X_Axis) = 9.99 * mm / s**2,
         "A velocity cap lets a lower acceleration cap through");
      Expect_Rejection
        ("M204 removing the velocity cap which kept an acceleration cap from being slow", Velocity_Cap_Removed'Access);

      --  A cap above the limit which the planner holds lowers nothing, and neither does no cap at all: the planner
      --  takes the lower of the two, and the limits it holds are bounded.
      Planner_Params := Bounded_Limits ((Fast_Parameters with delta Tangential_Jerk_Max => 1.0E100 * mm / s**3));
      Planner_Caps := Motion_Planner.No_Motion_Limits;
      Set_Move_Limits
        (Instance,
         Planner,
         "Prunt",
         A => None,
         J => Given (1.0E50),
         S => None,
         C => None,
         X => No_JSON,
         Y => No_JSON,
         Z => No_JSON,
         E => No_JSON);
      T.Assert
        (Planner_Caps.Tangential_Jerk_Max = 1.0E50 * mm / s**3
         and then Motion_Planner.Capped_Parameters (Planner_Params, Planner_Caps).Tangential_Jerk_Max
                  = 1.0E24 * mm / s**3
         and then Motion_Planner.Capped_Parameters (Planner_Params, Motion_Planner.No_Motion_Limits)
                    .Tangential_Jerk_Max
                  = 1.0E24 * mm / s**3,
         "With a cap above 1E24, or with none, the limit in force is the bounded one");

      --  The caps apply to the parameters which M203 and M205 set, and cancellation removes them.
      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Planner_Caps := Motion_Planner.No_Motion_Limits;
      Planner_Caps.Axial_Acceleration_Maxes (Z_Axis) := 10.0 * mm / s**2;
      Expect_Rejection
        ("M203 with a feedrate which a capped acceleration cannot reach", Feedrate_Too_High_For_Cap'Access);
      Planner_Params := Fast_Parameters;
      Planner_Caps := Motion_Planner.No_Motion_Limits;
      Planner_Caps.Axial_Velocity_Maxes := [others => 1.0 * mm / s];
      Planner_Caps.Tangential_Velocity_Max := 1.0 * mm / s;
      Expect_Rejection
        ("M205 with a limit which only the velocity caps keep from being slow", Acceleration_Too_Low'Access);

      --  The caps are never saved, so they are checked with the speed which the planner can reach, not with the
      --  configured tangential velocity limit. Here the motors of a linear delta hold the planner to 1 mm/s while the
      --  configuration allows 10 mm/s. Caps of 0.05 mm/s^2 on the tangential and X accelerations reach 1 mm/s in
      --  20 s, though they would need 200 s for 10 mm/s, so M204 accepts them. They must then not stop M203 or M205
      --  from setting limits which are not slow themselves, here the limits which the planner already holds.
      Planner_Params := Fast_Parameters;
      Planner_Params.Tangential_Velocity_Max := 1.0 * mm / s;
      Planner_Caps := Motion_Planner.No_Motion_Limits;
      declare
         Parameter_Changes_Before : constant Natural := Parameter_Changes;
         Cap_Changes_Before       : constant Natural := Cap_Changes;
      begin
         Set_Move_Limits
           (Instance,
            Planner,
            "Prunt",
            A => Given (0.05),
            J => None,
            S => None,
            C => None,
            X => X_Tiny_Acceleration,
            Y => No_JSON,
            Z => No_JSON,
            E => No_JSON);
         T.Assert
           (Cap_Changes = Cap_Changes_Before + 1
            and then Planner_Caps.Tangential_Acceleration_Max = 0.05 * mm / s**2
            and then Planner_Caps.Axial_Acceleration_Maxes (X_Axis) = 0.05 * mm / s**2,
            "M204 accepts caps which are not slow for the speed which the motors allow");

         Set_Max_Feedrate (Instance, Self_Ref, Planner, X => Given (300.0), Y => None, Z => None, E => None);
         T.Assert
           (Parameter_Changes = Parameter_Changes_Before + 1
            and then Planner_Params.Axial_Velocity_Maxes (X_Axis) = 300.0 * mm / s,
            "M203 is not stopped by caps which are only slow for the configured tangential velocity limit");

         Set_Dynamic_Kinematic_Limits
           (Instance, Self_Ref, Planner, "Prunt", A => Given (3_000.0), J => None, S => None, C => None);
         T.Assert
           (Parameter_Changes = Parameter_Changes_Before + 2
            and then Planner_Params.Axial_Acceleration_Maxes (X_Axis) = 3_000.0 * mm / s**2,
            "M205 is not stopped by caps which are only slow for the configured tangential velocity limit");
      end;
      Expect_Rejection
        ("M204 with a tangential acceleration cap which is slow for the speed which the motors allow",
         Tangential_Cap_Too_Low_For_Motors'Access,
         Diagnostic =>
           "tangential acceleration limit of 0.03 mm/s^2 is too low: the toolhead would need more than 30 seconds to "
           & "reach its top speed of 1 mm/s.");

      --  The limits which M203 and M205 set are still checked with the configured speed while caps are in force.
      Planner_Params.Axial_Acceleration_Maxes (X_Axis) := 0.1 * mm / s**2;
      Expect_Rejection
        ("M203 with a feedrate which is slow for the configured tangential velocity limit while capped",
         Feedrate_Too_High_For_Configuration'Access);
   end Test_Limit_Commands;

   procedure Test_Bounded_Limits (T : in out Trendy_Test.Operation'Class);

   procedure Test_Bounded_Limits (T : in out Trendy_Test.Operation'Class) is
      Params  : Motion_Planner.Kinematic_Parameters := Fast_Parameters;
      Bounded : Motion_Planner.Kinematic_Parameters;
   begin
      T.Register;

      Params.Tangential_Velocity_Max := 1.0E100 * mm / s;
      Params.Axial_Velocity_Maxes (Y_Axis) := 1.0E100 * mm / s;
      Params.Tangential_Acceleration_Max := 1.0E100 * mm / s**2;
      Params.Tangential_Jerk_Max := 1.0E24 * mm / s**3;
      Params.Tangential_Snap_Max := 1.000_000_000_000_001E24 * mm / s**4;
      Params.Tangential_Crackle_Max := 123.456 * mm / s**5;
      Params.Axial_Acceleration_Maxes (X_Axis) := Acceleration'Last;
      Params.Axial_Jerk_Maxes (Y_Axis) := 9.999_999_999_999_999E23 * mm / s**3;
      Params.Axial_Snap_Maxes (Z_Axis) := 1.0E-6 * mm / s**4;
      Params.Axial_Crackle_Maxes (E_Axis) := 1.0E100 * mm / s**5;
      Bounded := Bounded_Limits (Params);

      T.Assert
        (Bounded.Tangential_Acceleration_Max = 1.0E24 * mm / s**2
         and then Bounded.Tangential_Snap_Max = 1.0E24 * mm / s**4
         and then Bounded.Axial_Acceleration_Maxes (X_Axis) = 1.0E24 * mm / s**2
         and then Bounded.Axial_Crackle_Maxes (E_Axis) = 1.0E24 * mm / s**5,
         "A limit above 1E24, up to the largest number, becomes 1E24");
      T.Assert
        (Bounded.Tangential_Jerk_Max = Params.Tangential_Jerk_Max
         and then Bounded.Tangential_Crackle_Max = Params.Tangential_Crackle_Max
         and then Bounded.Axial_Jerk_Maxes = Params.Axial_Jerk_Maxes
         and then Bounded.Axial_Snap_Maxes = Params.Axial_Snap_Maxes
         and then (for all Axis in Axis_Name range Y_Axis .. E_Axis =>
                     Bounded.Axial_Acceleration_Maxes (Axis) = Params.Axial_Acceleration_Maxes (Axis))
         and then (for all Axis in Axis_Name range X_Axis .. Z_Axis =>
                     Bounded.Axial_Crackle_Maxes (Axis) = Params.Axial_Crackle_Maxes (Axis)),
         "A limit of 1E24 or less is left exactly as it is");
      T.Assert
        (Bounded.Tangential_Velocity_Max = Params.Tangential_Velocity_Max
         and then Bounded.Axial_Velocity_Maxes = Params.Axial_Velocity_Maxes
         and then Bounded.Ignore_E_In_XYZE = Params.Ignore_E_In_XYZE,
         "Velocity limits are not bounded");
   end Test_Bounded_Limits;

   protected type Mock_Motor_Drivers is new Motor_Drivers_Module.Module_Instance_Interface with
      overriding
      procedure Provide_Motor_Configuration
        (Motor         : Motor_Name;
         Configuration : Motor_Drivers_Module.Motor_Configuration;
         Handler       : Motor_Drivers_Module.Motor_Handler'Class);
      overriding
      function Motor_Is_Enabled_In_Config (Motor : Motor_Name) return Boolean;
      overriding
      function Distance_Per_Rotation (Motor : Motor_Name) return Length;
      overriding
      function Distance_Per_Unit (Motor : Motor_Name) return Length;
      overriding
      function Distance_Per_Unit (Motor : Motor_Name; Microsteps : Dimensionless) return Length;
      overriding
      procedure Set_Motor_Axis_Map (Map : Motor_Drivers_Module.Motor_Axis_Map);
      overriding
      procedure Record_Motor_Power (Motor : Motor_Name; On : Boolean);
   end Mock_Motor_Drivers;
   --  Motor drivers in which every motor moves a millimetre per unit, for building the planner's configuration.

   protected body Mock_Motor_Drivers is
      procedure Provide_Motor_Configuration
        (Motor         : Motor_Name;
         Configuration : Motor_Drivers_Module.Motor_Configuration;
         Handler       : Motor_Drivers_Module.Motor_Handler'Class) is null;

      function Motor_Is_Enabled_In_Config (Motor : Motor_Name) return Boolean
      is (True);

      function Distance_Per_Rotation (Motor : Motor_Name) return Length
      is (1.0 * mm);

      function Distance_Per_Unit (Motor : Motor_Name) return Length
      is (1.0 * mm);

      function Distance_Per_Unit (Motor : Motor_Name; Microsteps : Dimensionless) return Length
      is (1.0 * mm);

      procedure Set_Motor_Axis_Map (Map : Motor_Drivers_Module.Motor_Axis_Map) is null;

      procedure Record_Motor_Power (Motor : Motor_Name; On : Boolean) is null;
   end Mock_Motor_Drivers;

   procedure Test_Configured_Limits (T : in out Trendy_Test.Operation'Class);

   procedure Test_Configured_Limits (T : in out Trendy_Test.Operation'Class) is
      use type Config.Config_Schema_Version;

      This_Module : Module;
      Schemas     : constant Config.Config_Schema_Maps.Map := ["Kinematics" => This_Module.Config_Schema];
      Defaults    : constant User_Config := (others => <>);
      Drivers     : Mock_Motor_Drivers;

      Stored_File_Name : constant String := Next_Test_Filename;
   begin
      T.Register (Parallelize => False);

      T.Assert
        (This_Module.Config_Schema.Version = 1,
         "The schema is still version 1, so that configuration files stay readable by other builds");

      --  A configuration file which does not exist yet is created with the defaults.
      declare
         File    : constant Config.Config_File := Config.Create (Next_Test_Filename, Schemas);
         Parsed  : constant User_Config :=
           My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Kinematics"));
         Planned : constant Motion_Planner.Kinematic_Parameters :=
           Build_Motion_Planner_Configuration (Parsed, Drivers).Parameters;
      begin
         T.Assert
           (Parsed.Kinematics.Maximum_Tangential_Acceleration = 1.0E100 * mm / s**2
            and then Parsed.Kinematics.Maximum_Tangential_Jerk = 1.0E100 * mm / s**3
            and then Parsed.Kinematics.Maximum_Tangential_Snap = 1.0E100 * mm / s**4
            and then Parsed.Kinematics.Maximum_Tangential_Crackle = 1.0E100 * mm / s**5
            and then Parsed.Kinematics.Maximum_Tangential_Velocity = Defaults.Kinematics.Maximum_Tangential_Velocity
            and then Parsed.Kinematics.Axial_Velocity_Limits = Defaults.Kinematics.Axial_Velocity_Limits
            and then Parsed.Kinematics.Axial_Acceleration_Limits = Defaults.Kinematics.Axial_Acceleration_Limits
            and then Parsed.Kinematics.Axial_Jerk_Limits = Defaults.Kinematics.Axial_Jerk_Limits
            and then Parsed.Kinematics.Axial_Snap_Limits = Defaults.Kinematics.Axial_Snap_Limits
            and then Parsed.Kinematics.Axial_Crackle_Limits = Defaults.Kinematics.Axial_Crackle_Limits,
            "The defaults load, with the tangential limits disabled by 1E100 as before");
         T.Assert
           (Planned.Tangential_Acceleration_Max = 1.0E24 * mm / s**2
            and then Planned.Tangential_Jerk_Max = 1.0E24 * mm / s**3
            and then Planned.Tangential_Snap_Max = 1.0E24 * mm / s**4
            and then Planned.Tangential_Crackle_Max = 1.0E24 * mm / s**5,
            "The planner is given 1E24 for the default tangential limits of 1E100");
         T.Assert
           (Planned.Tangential_Velocity_Max = Defaults.Kinematics.Maximum_Tangential_Velocity
            and then (for all Axis in Axis_Name =>
                        Planned.Axial_Velocity_Maxes (Axis) = Defaults.Kinematics.Axial_Velocity_Limits (Axis)
                        and then Planned.Axial_Acceleration_Maxes (Axis)
                                 = Defaults.Kinematics.Axial_Acceleration_Limits (Axis)
                        and then Planned.Axial_Jerk_Maxes (Axis) = Defaults.Kinematics.Axial_Jerk_Limits (Axis)
                        and then Planned.Axial_Snap_Maxes (Axis) = Defaults.Kinematics.Axial_Snap_Limits (Axis)
                        and then Planned.Axial_Crackle_Maxes (Axis)
                                 = Defaults.Kinematics.Axial_Crackle_Limits (Axis)),
            "The planner is given every other default limit unchanged");
         Find (Planned);
         T.Assert (Problem_Count = 0, "The default configuration has no slow limit");
      end;

      --  A stored configuration with limits at, above and below 1E24. Every other field keeps its default, as a
      --  configuration file must contain every field.
      declare
         File   : constant Config.Config_File := Config.Create (Stored_File_Name, Schemas);
         Output : Virtual_String;
         Errors : Config.Config_Error_Vectors.Vector;
      begin
         File.Apply_Untrusted_Patch
           ("{""Prunt config version"": 1, ""Config"": {""Kinematics"": {""Version"": 1, ""Config"": {"
            & """Kinematics"": {""Maximum_Tangential_Acceleration"": 2500.0, "
            & """Maximum_Tangential_Crackle"": 1.0E25, "
            & """Axial_Acceleration_Limits"": {""X_AXIS"": 1.0E100, ""Y_AXIS"": 4000.0, ""Z_AXIS"": 100, "
            & """E_AXIS"": 1.0E24}, "
            & """Axial_Crackle_Limits"": {""X_AXIS"": 1.0E30, ""Y_AXIS"": 1.0E30, ""Z_AXIS"": 1.0E30, "
            & """E_AXIS"": 1.0E30}}}}}}",
            Output,
            Errors);
         T.Assert (Errors.Is_Empty, "The stored limits are accepted");
      end;
      declare
         File    : constant Config.Config_File := Config.Create (Stored_File_Name, Schemas);
         Parsed  : constant User_Config :=
           My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Kinematics"));
         Planned : constant Motion_Planner.Kinematic_Parameters :=
           Build_Motion_Planner_Configuration (Parsed, Drivers).Parameters;
      begin
         T.Assert
           (Parsed.Kinematics.Maximum_Tangential_Crackle = 1.0E25 * mm / s**5
            and then Parsed.Kinematics.Axial_Acceleration_Limits (X_Axis) = 1.0E100 * mm / s**2
            and then (for all Axis in Axis_Name =>
                        Parsed.Kinematics.Axial_Crackle_Limits (Axis) = 1.0E30 * mm / s**5),
            "A stored limit above 1E24 loads as it is");
         T.Assert
           (Planned.Tangential_Crackle_Max = 1.0E24 * mm / s**5
            and then Planned.Tangential_Jerk_Max = 1.0E24 * mm / s**3
            and then Planned.Axial_Acceleration_Maxes (X_Axis) = 1.0E24 * mm / s**2
            and then (for all Axis in Axis_Name => Planned.Axial_Crackle_Maxes (Axis) = 1.0E24 * mm / s**5),
            "The planner is given 1E24 for a configured limit above it");
         T.Assert
           (Planned.Tangential_Acceleration_Max = 2_500.0 * mm / s**2
            and then Planned.Axial_Acceleration_Maxes (Y_Axis) = 4_000.0 * mm / s**2
            and then Planned.Axial_Acceleration_Maxes (Z_Axis) = 100.0 * mm / s**2
            and then Planned.Axial_Acceleration_Maxes (E_Axis) = 1.0E24 * mm / s**2
            and then (for all Axis in Axis_Name =>
                        Planned.Axial_Jerk_Maxes (Axis) = Defaults.Kinematics.Axial_Jerk_Limits (Axis)),
            "The planner is given a configured limit of 1E24 or less unchanged");
      end;
   end Test_Configured_Limits;

   type Recorded_Update is record
      Present : Boolean := False;
      Updates : Runtime_Kinematics_Updates;
   end record;

   type Recording_Planner is new Worker_Release_Test_Support.Unused_Planner with record
      Recorded : access Recorded_Update;
   end record;
   --  A planner which records the configuration update that M203 and M205 queue for the end of the block.

   overriding
   function Get_Last_Kinematic_Parameters (This : Recording_Planner) return Motion_Planner.Kinematic_Parameters
   is (Fast_Parameters);
   --  Limits which no change in these tests makes slow, even against the configured tangential velocity limit.

   overriding
   function Get_Move_Limits (This : Recording_Planner) return Motion_Planner.Motion_Limits
   is (Motion_Planner.No_Motion_Limits);

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Recording_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record));

   procedure Flush_And_Change_Kinematic_Parameters
     (This       : Recording_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
   is
      pragma Unreferenced (Params);
   begin
      This.Recorded.all := (Present => True, Updates => Kinematics_Config_Update (Extra_Data).Updates);
   end Flush_And_Change_Kinematic_Parameters;

   procedure Test_Runtime_Limits_With_Overrides (T : in out Trendy_Test.Operation'Class);

   procedure Test_Runtime_Limits_With_Overrides (T : in out Trendy_Test.Operation'Class) is
      Device    : constant Module := (My_Modules.Module with null record);
      File_Name : constant String := Next_Test_Filename;
      Overrides : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Kinematics",
          Path  => ["Kinematics", "Workspace_Bounds", "Upper_Z"],
          Value => JSON.Create (Long_Float'(300.0))),
         (Owner => "Kinematics",
          Path  => ["Kinematics", "Axial_Velocity_Limits", "Y_AXIS"],
          Value => JSON.Create (Long_Float'(250.0))),
         (Owner => "Kinematics",
          Path  => ["Kinematics", "Axial_Jerk_Limits", "Z_AXIS"],
          Value => JSON.Create (Long_Float'(500_000.0)))];
      No_Ref    : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Recorded  : aliased Recorded_Update;
      Planner   : constant Recording_Planner := (Recorded => Recorded'Unchecked_Access);

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      function Saved_Config return User_Config is
         File : constant Config.Config_File :=
           Config.Create (File_Name, ["Kinematics" => Device.Config_Schema], Overrides);
      begin
         declare
            Data : constant Config.Config_Data := File.Get_Data ("Kinematics");
         begin
            return My_Config_Conversions.Config_Data_To_User_Config (Data);
         end;
      end Saved_Config;

      Saved : User_Config;
   begin
      T.Register;

      declare
         File   : constant Config.Config_File :=
           Config.Create (File_Name, ["Kinematics" => Device.Config_Schema], Overrides);
         Output : Virtual_String;
         Errors : Config.Config_Error_Vectors.Vector;
      begin
         --  Saved from the web interface without a reload, so only the stored configuration changes.
         File.Apply_Untrusted_Patch
           ("{""Prunt config version"": 1, ""Config"": {""Kinematics"": {""Version"": 1, ""Config"": {""Kinematics"":"
            & " {""Workspace_Bounds"": {""Kind"": {""Children"": {""Rectangular"": {""Upper_X"": 123.0}}}}}}}}}",
            Output,
            Errors);
         T.Assert (Errors.Is_Empty, "the workspace patch is accepted");

         declare
            Data     : Config.Config_Data := File.Get_Data ("Kinematics");
            Instance : Module_Instance;
         begin
            Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, No_Ref);

            begin
               Set_Max_Feedrate (Instance, No_Ref, Planner, X => None, Y => Given (100.0), Z => None, E => None);
               T.Assert (False, "M203 should reject a change to an overridden feedrate");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;

            begin
               Set_Dynamic_Kinematic_Limits
                 (Instance, No_Ref, Planner, P => "Prunt", A => None, J => Given (1.0E6), S => None, C => None);
               T.Assert (False, "M205 should reject a change to an overridden limit");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;

            T.Assert (not Recorded.Present, "rejected changes are not queued");

            --  The other overrides and the patched value must not stop these from being applied and saved.
            Set_Max_Feedrate (Instance, No_Ref, Planner, X => Given (100.0), Y => None, Z => None, E => None);
            T.Assert (Recorded.Present, "M203 queues a change to a feedrate which is not overridden");
            Instance.Apply_Runtime_Config (Recorded.Updates);

            Recorded.Present := False;
            Set_Dynamic_Kinematic_Limits
              (Instance, No_Ref, Planner, P => "Prunt", A => Given (1_000.0), J => None, S => None, C => None);
            T.Assert (Recorded.Present, "M205 queues a change to limits which are not overridden");
            Instance.Apply_Runtime_Config (Recorded.Updates);

            T.Assert
              (My_Config_Conversions.Config_Data_To_User_Config (Data).Kinematics.Axial_Velocity_Limits (X_Axis)
               = 100.0 * mm / s,
               "the live configuration holds the new feedrate");
            Config.Save (Data);
         end;
      end;

      Saved := Saved_Config;
      T.Assert (Saved.Kinematics.Axial_Velocity_Limits (X_Axis) = 100.0 * mm / s, "a saved M203 change survives");
      T.Assert
        (Saved.Kinematics.Axial_Acceleration_Limits
         = User_Config_Axial_Acceleration_Limits_Array'[others => 1_000.0 * mm / s**2],
         "a saved M205 change survives");
      T.Assert
        (Saved.Kinematics.Workspace_Bounds.Upper_X = 123.0 * mm,
         "saving runtime limits keeps a value patched into the stored configuration");
      T.Assert
        (Saved.Kinematics.Axial_Velocity_Limits (Y_Axis) = 250.0 * mm / s
         and then Saved.Kinematics.Axial_Jerk_Limits (Z_Axis) = 500_000.0 * mm / s**3
         and then Saved.Kinematics.Workspace_Bounds.Upper_Z = 300.0 * mm,
         "overrides keep their values");
   end Test_Runtime_Limits_With_Overrides;

   procedure Test_Delta_Tower_Geometry (T : in out Trendy_Test.Operation'Class);

   procedure Test_Delta_Tower_Geometry (T : in out Trendy_Test.Operation'Class) is
      This_Module : Module;
      Schemas     : constant Config.Config_Schema_Maps.Map := ["Kinematics" => This_Module.Config_Schema];
      Drivers     : Mock_Motor_Drivers;
      File_Name   : constant String := Next_Test_Filename;

      function Towers_For (A, B, C : Angle; Radius : Length := 100.0 * mm) return Delta_Tower_Parameter_Array;
      --  The tower positions of a delta with the given tower angles and radius.

      function Towers_For (A, B, C : Angle; Radius : Length := 100.0 * mm) return Delta_Tower_Parameter_Array is
         Configured : User_Config := (others => <>);
      begin
         Configured.Kinematics.Kinematics_Kind :=
           (Kind         => Linear_Delta,
            Linear_Delta =>
              (Delta_Radius => Radius,
               Tower_A      => (Angle => A, others => <>),
               Tower_B      => (Angle => B, others => <>),
               Tower_C      => (Angle => C, others => <>),
               others       => <>));
         return Build_Motion_Planner_Configuration (Configured, Drivers).Transform.Delta_Params.Towers;
      end Towers_For;

      function Any_Coincide (Towers : Delta_Tower_Parameter_Array; Radius : Length := 100.0 * mm) return Boolean
      is (for some First in Delta_Tower_Name =>
            (for some Second in Delta_Tower_Name =>
               First /= Second and then Delta_Towers_Coincide (Towers (First), Towers (Second), Radius)));

      function Near (Value, Expected : Length) return Boolean
      is (abs (Value - Expected) <= 1.0E-9 * mm);
   begin
      T.Register (Parallelize => False);

      T.Assert
        (Default_Delta_Tower_A = (Arm_Length => 250.0 * mm, Angle => 210.0 * deg)
         and then Default_Delta_Tower_B = (Arm_Length => 250.0 * mm, Angle => 330.0 * deg)
         and then Default_Delta_Tower_C = (Arm_Length => 250.0 * mm, Angle => 90.0 * deg),
         "The default towers are front left, front right and rear, with 250 mm arms");

      --  A configuration file which selects a delta and leaves its geometry at the defaults.
      declare
         File   : constant Config.Config_File := Config.Create (File_Name, Schemas);
         Output : Virtual_String;
         Errors : Config.Config_Error_Vectors.Vector;
      begin
         File.Apply_Untrusted_Patch
           ("{""Prunt config version"": 1, ""Config"": {""Kinematics"": {""Version"": 1, ""Config"": {"
            & """Kinematics"": {""Kinematics_Kind"": {""Kind"": {""Selected"": ""Linear_Delta""}}}}}}}",
            Output,
            Errors);
         T.Assert (Errors.Is_Empty, "Selecting a delta is accepted");
      end;
      declare
         File   : constant Config.Config_File := Config.Create (File_Name, Schemas);
         Parsed : constant User_Config :=
           My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Kinematics"));
      begin
         T.Assert (Parsed.Kinematics.Kinematics_Kind.Kind = Linear_Delta, "The stored configuration selects a delta");
         T.Assert
           (Parsed.Kinematics.Kinematics_Kind.Linear_Delta.Tower_A = Default_Delta_Tower_A
            and then Parsed.Kinematics.Kinematics_Kind.Linear_Delta.Tower_B = Default_Delta_Tower_B
            and then Parsed.Kinematics.Kinematics_Kind.Linear_Delta.Tower_C = Default_Delta_Tower_C,
            "The schema gives each tower the default of its own component, not the 0 degrees of the tower type");

         declare
            Towers : constant Delta_Tower_Parameter_Array :=
              Build_Motion_Planner_Configuration (Parsed, Drivers).Transform.Delta_Params.Towers;
         begin
            T.Assert
              (Near (Towers (Transforms.Tower_A).X, -86.602_540_378_443_86 * mm)
               and then Near (Towers (Transforms.Tower_A).Y, -50.0 * mm)
               and then Near (Towers (Transforms.Tower_B).X, 86.602_540_378_443_86 * mm)
               and then Near (Towers (Transforms.Tower_B).Y, -50.0 * mm)
               and then Near (Towers (Transforms.Tower_C).X, 0.0 * mm)
               and then Near (Towers (Transforms.Tower_C).Y, 100.0 * mm),
               "The default towers stand at the front left, front right and rear of a 100 mm radius");
            T.Assert (not Any_Coincide (Towers), "No two default towers coincide");
         end;
      end;

      T.Assert
        (Any_Coincide (Towers_For (0.0 * deg, 360.0 * deg, 90.0 * deg)),
         "Towers a whole turn apart coincide, despite the rounding of their positions");
      T.Assert
        (Any_Coincide (Towers_For (210.0 * deg, -150.0 * deg, 90.0 * deg)),
         "A negative angle and its positive equivalent coincide");
      T.Assert
        (Any_Coincide (Towers_For (90.0 * deg, 330.0 * deg, 90.0 * deg)), "Towers A and C at one angle coincide");
      T.Assert
        (not Any_Coincide (Towers_For (0.0 * deg, 0.001 * deg, 90.0 * deg)),
         "Towers a thousandth of a degree apart do not coincide");
      T.Assert
        (Any_Coincide (Towers_For (210.0 * deg, 330.0 * deg, 90.0 * deg, Radius => 0.0 * mm), Radius => 0.0 * mm),
         "Every tower of a delta with no radius coincides");
   end Test_Delta_Tower_Geometry;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Updated_Move_Limits'Unrestricted_Access,
        Test_Find_Slow_Limits'Unrestricted_Access,
        Test_Slow_Limit_Messages'Unrestricted_Access,
        Test_Report_Slow_Limits'Unrestricted_Access,
        Test_Limit_Commands'Unrestricted_Access,
        Test_Bounded_Limits'Unrestricted_Access,
        Test_Configured_Limits'Unrestricted_Access,
        Test_Runtime_Limits_With_Overrides'Unrestricted_Access,
        Test_Delta_Tower_Geometry'Unrestricted_Access]);

end Prunt.Default_Modules.Kinematics.Registration.Test;
