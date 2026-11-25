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

with Ada.Long_Float_Text_IO;
with Ada.Strings;
with Ada.Strings.Fixed;
with Prunt.Motion_Planner;
with Prunt.StallGuard_Analysis;

package body Prunt.Default_Modules.StallGuard_Calibration is

   package Analysis renames Prunt.StallGuard_Analysis;

   use type Kinematics.Kinematics_Homing_Kind;
   use type TMC.Homing_Detector_Kind;

   Calibration_Error : exception;
   --  Ends a run as failed, with a message that says why and what to change.

   Calibrated_Axes : constant array (1 .. 3) of Axis_Name := [X_Axis, Y_Axis, Z_Axis];

   function Format (Value : Long_Float; Decimals : Natural := 1) return Virtual_String;
   --  Return Value with Decimals digits after the point.

   function Format (Value : Long_Float; Decimals : Natural := 1) return Virtual_String is
      Buffer : String (1 .. 60);
   begin
      Ada.Long_Float_Text_IO.Put (Buffer, Value, Aft => Decimals, Exp => 0);
      return Conversions.To_Virtual_String (Ada.Strings.Fixed.Trim (Buffer, Ada.Strings.Both));
   exception
      when others =>
         return "?";
   end Format;

   function Image (Value : Integer) return Virtual_String
   is (Conversions.To_Virtual_String (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Both)));

   function Millimetres (Value : Length) return Virtual_String
   is (Format (Long_Float (Value / mm)) & " mm");

   function Axis_Image (Axis : Axis_Name) return Virtual_String
   is (Conversions.To_Virtual_String (Axis'Image));

   function Threshold_Of (Parameters : TMC.Homing_Driver_Parameters) return Integer
   is (case Parameters.Kind is
         when TMC.StallGuard4_Homing_Detector => Parameters.SG4_Threshold,
         when TMC.StallGuard2_Homing_Detector => Parameters.SG2_Threshold,
         when TMC.No_Homing_Detector          => 0);

   function With_Threshold
     (Parameters : TMC.Homing_Driver_Parameters; Threshold : Integer) return TMC.Homing_Driver_Parameters
   is (case Parameters.Kind is
         when TMC.StallGuard4_Homing_Detector =>
           (Kind          => TMC.StallGuard4_Homing_Detector,
            Motor         => Parameters.Motor,
            Enable_Filter => Parameters.Enable_Filter,
            SG4_Threshold => Threshold),
         when TMC.StallGuard2_Homing_Detector =>
           (Kind          => TMC.StallGuard2_Homing_Detector,
            Motor         => Parameters.Motor,
            Enable_Filter => Parameters.Enable_Filter,
            SG2_Threshold => Threshold),
         when TMC.No_Homing_Detector          => Parameters);

   overriding
   procedure Process_After_Block (This : Driver_Event; Context : Block_End_Context'Class) is
      Drivers : TMC.Module_Instance_Interface'Class renames
        TMC.Module_Instance_Interface'Class (This.TMC_Ref.Get.Element.all);
   begin
      --  The block is planned, but the hardware may still be running it. Registers and captures must change only once
      --  the carriage has stopped.
      Context.Wait_For_Idle;

      case This.Kind is
         when Configure_Drivers =>
            Drivers.Configure_Homing (This.Parameters);

         when Begin_Capture     =>
            Drivers.Begin_StallGuard_Capture (This.Parameters);

         when End_Capture       =>
            declare
               Capture : TMC2240_Capture;
            begin
               Drivers.End_StallGuard_Capture (This.Parameters.Motor, Capture);
               Module_Instance (This.Instance_Ref.Get.Element.all).Store_Capture (Capture);
            end;

         when Restore_Drivers   =>
            Drivers.Restore_After_Homing (This.Parameters);
      end case;
   end Process_After_Block;

   overriding
   procedure Execute (This : Motion_Script; Planner : Planner_Interface'Class) is
      Loop_Planner : My_Modules.Loop_Move_Planner_Interface'Class renames
        My_Modules.Loop_Move_Planner_Interface'Class (Planner);

      function At_Axis (Coordinate : Length) return Position
      is ([Planner.Get_Last_Position with delta This.Axis => Coordinate]);
   begin
      for Step of This.Steps loop
         case Step.Kind is
            when Move_By       =>
               Planner.Add_Corner
                 (At_Axis (Planner.Get_Last_Position (This.Axis) + Step.Distance),
                  Feedrate      => Step.Feedrate,
                  Require_Homed => False,
                  Ignore_Bounds => True);

            when Move_To       =>
               Planner.Add_Corner
                 (At_Axis (Step.Distance), Feedrate => Step.Feedrate, Require_Homed => False, Ignore_Bounds => True);

            when Reset_To      =>
               Planner.Flush_And_Reset_Position (At_Axis (Step.Distance), Ignore_Bounds => True);

            when Driver_Step   =>
               Planner.Flush
                 (Driver_Event'
                    (Instance_Ref => This.Instance_Ref,
                     TMC_Ref      => This.TMC_Ref,
                     Kind         => Step.Event,
                     Parameters   => Step.Parameters));

            when Loop_Approach =>
               declare
                  Target : constant Length := Planner.Get_Last_Position (This.Axis) + Step.Distance;
               begin
                  --  As a homing pass: the loop repeats the approach until the detector stops it, or for its whole
                  --  travel when it ignores the detector.
                  Planner.Add_Corner
                    (At_Axis (Target), Feedrate => Step.Feedrate, Require_Homed => False, Ignore_Bounds => True);
                  declare
                     Tail : constant Position_Offset :=
                       Loop_Planner.Flush_Loop_Move
                         (Stop_Conditions =>
                            (if Step.Ignore_Detector then [others => My_Modules.No_Stop_Condition]
                             else This.Stop_Conditions),
                          Maximum_Travel  => Step.Travel,
                          Extra_Data      =>
                            Driver_Event'
                              (Instance_Ref => This.Instance_Ref,
                               TMC_Ref      => This.TMC_Ref,
                               Kind         => End_Capture,
                               Parameters   => Step.Parameters),
                          Settle_Time     => Step.Settle_Time);
                  begin
                     Module_Instance (This.Instance_Ref.Get.Element.all).Store_Tail (Tail (This.Axis));
                     --  Where the loop stopped is only known from the capture, so the run resets the position
                     --  after it.
                     Planner.Resolve_Homing_Move (At_Axis (Target + Tail (This.Axis)));
                  end;
               end;

            when Home_Prerequisites =>
               Homing_Module.Home_Prerequisites (This.Homing_Ref, Planner, This.Axis);

            when Mark_Unhomed       =>
               Planner.Mark_Axis_Unhomed (This.Axis);

            when Prepare_Axis       =>
               Planner.Prepare_Axis_For_Motion (This.Axis);

            when Save_Config        =>
               Config_Saving.Queue_Save_All (This.Config_Saving_Ref, Planner);
         end case;
      end loop;
   end Execute;

   overriding
   procedure Run (This : in out StallGuard_Run; Context : in out Wizards.Wizard_Context'Class) is
      Homing_Instance     : Homing_Module.Module_Instance_Interface'Class renames
        Homing_Module.Module_Instance_Interface'Class (This.Homing_Ref.Get.Element.all);
      Kinematics_Instance : Kinematics.Module_Instance_Interface'Class renames
        Kinematics.Module_Instance_Interface'Class (This.Kinematics_Ref.Get.Element.all);
      Instance            : Module_Instance renames Module_Instance (This.Instance_Ref.Get.Element.all);

      Setup  : constant Homing_Module.StallGuard_Axis_Setup := Homing_Instance.StallGuard_Setup (This.Axis);
      Motor  : constant Motor_Name := Setup.Driver_Parameters.Motor;
      Is_SG4 : constant Boolean := Setup.Driver_Parameters.Kind = TMC.StallGuard4_Homing_Detector;
      Toward : constant Dimensionless := (if Setup.Towards_Negative_Infinity then -1.0 else 1.0);
      --  Positions are measured from the end of the axis, negative away from it. The axis coordinate is Toward times
      --  that.

      Planner_Config : constant Kinematics.Motion_Planner_Configuration :=
        Kinematics_Instance.Get_Default_Motion_Planner_Configuration;
      Params         : Motion_Planner.Kinematic_Parameters renames Planner_Config.Parameters;

      function Steps_Per_Millimetre return Dimensionless;
      --  Return the detector motor's steps for each millimetre the axis moves towards its end.

      function Steps_Per_Millimetre return Dimensionless is
         Origin : constant Position := [others => 0.0 * mm];
         Moved  : constant Position := [Origin with delta This.Axis => 1.0 * mm];
      begin
         return
           Toward
           * (Kinematics.Transforms.To_Motor_Position (Moved, Planner_Config.Transform) (Motor)
              - Kinematics.Transforms.To_Motor_Position (Origin, Planner_Config.Transform) (Motor));
      end Steps_Per_Millimetre;

      Steps_Per_mm : constant Dimensionless := Steps_Per_Millimetre;

      Speed : constant Velocity :=
        Velocity'Min
          (Setup.Fast_Approach_Velocity,
           Velocity'Min
             (Velocity'Max (Params.Axial_Velocity_Maxes (This.Axis), 0.001 * mm / s),
              Velocity'Max (Params.Tangential_Velocity_Max, 0.001 * mm / s)));
      --  The fastest that homing approaches. The planner slows an approach further when its acceleration, settle time
      --  and deceleration do not fit in Maximum_Overtravel, and the wizard's approaches are planned as homing's are,
      --  so they run at whatever speed homing does.

      Reading_Spacing : constant Length :=
        Dimensionless
          (TMC.Module_Instance_Interface'Class (This.TMC_Ref.Get.Element.all).StallGuard_Capture_Steps_Per_Read
             (Setup.Driver_Parameters))
        / Dimensionless'Max (abs Steps_Per_mm, 1.0E-9)
        * mm;
      --  How far the axis moves between the readings of a capture. A detector motor that does not move the axis is
      --  rejected before any motion.

      Stall_Run : constant Length :=
        Length'Max
          (Length'Max (Setup.Maximum_Overtravel, 4.0 * mm),
           0.5 * mm + Analysis.Span_For_Readings (Analysis.Minimum_Stall_Readings, Reading_Spacing));
      --  How far a measuring move drives the motor at full speed past the end, stalled. On a coarse axis, where
      --  readings are far apart, it is longer, so that the readings past 0.5 mm are more than the measurement needs.
      Guard     : constant Length := 2.0 * mm;
      --  Readings this close to the end are not counted as free running.
      Tolerance : constant Length := 1.0 * mm;
      --  A check that stops more than this before the end has tripped on free running.
      Late_Tolerance : constant Length := 2.0 * mm;
      --  A check that stops more than this past the end has driven the motor against the end before it tripped. The
      --  end is only known to a few full steps, and the drive gives a little before the motor stalls, so this is
      --  wider than Tolerance.

      Free_Run : constant Length :=
        Length'Max (10.0 * mm, Analysis.Span_For_Readings (Analysis.Minimum_Free_Readings, Reading_Spacing));
      --  How far a measuring move runs freely at full speed, at least, before Guard. On a coarse axis it is longer, so
      --  that the readings in it are more than the measurement needs.
      Coarse   : constant Boolean := Free_Run > 10.0 * mm;
      --  Whether the spacing of the readings, rather than the 10 mm floor, sets Free_Run.

      Minimum_Distance : constant Length :=
        Dimensionless'Ceiling ((Setup.Maximum_Overtravel + Guard + Free_Run) / mm * 10.0) / 10.0 * mm;
      --  An approach speeds up, settles and slows down within Maximum_Overtravel, as homing does, so this leaves at
      --  least Free_Run of free running at full speed, watched as homing watches it, before Guard. It is rounded up
      --  to a tenth of a millimetre so that the value shown in the wizard's text can be entered.
      Maximum_Distance : constant Length := 1000.0 * mm;
      Distance         : Length := Length'Max (Minimum_Distance, Length'Min (50.0 * mm, Setup.Fast_Maximum_Travel));

      Spacing_Text : constant Virtual_String :=
        "the detector gives a reading only every "
        & Format (Long_Float (Reading_Spacing / mm), Decimals => 2)
        & " mm of travel, and a measurement needs "
        & Image (Analysis.Minimum_Free_Readings)
        & " of them at full speed";
      --  Why the approach is long on a coarse axis.

      Result_Name : constant Virtual_String := (if Is_SG4 then "SG4_RESULT" else "SG_RESULT");
      Plot_Series : constant Wizards.String_Vectors.Vector :=
        ["Free running", "Driven against the end", "Speeding up, settling or slowing down"];

      function Build_Stops return My_Modules.Loop_Move_Stop_Condition_Array;
      --  Stop every motor of the axis when the detector motor's DIAG0 shows a stall, as homing does.

      function Build_Stops return My_Modules.Loop_Move_Stop_Condition_Array is
         Result : My_Modules.Loop_Move_Stop_Condition_Array := [others => <>];
      begin
         for M in Motor_Name loop
            if Kinematics_Instance.Motor_Affects_Axis (M, This.Axis) then
               Result (M) :=
                 (Watches_Input => True,
                  Input_Switch  => TMC.Motor_Hardware (Motor).TMC2240_Diag_0,
                  Stop_State    => TMC.Motor_Hardware (Motor).TMC2240_Diag_0_Push_Pull);
            end if;
         end loop;
         return Result;
      end Build_Stops;

      Stops : constant My_Modules.Loop_Move_Stop_Condition_Array := Build_Stops;

      function New_Script return Motion_Script
      is ((Axis              => This.Axis,
           Instance_Ref      => This.Instance_Ref,
           Homing_Ref        => This.Homing_Ref,
           TMC_Ref           => This.TMC_Ref,
           Config_Saving_Ref => This.Config_Saving_Ref,
           Stop_Conditions   => Stops,
           Steps             => []));

      function Driver_Action (Event : Driver_Event_Kind; Parameters : TMC.Homing_Driver_Parameters) return Motion_Step
      is ((Kind => Driver_Step, Event => Event, Parameters => Parameters, others => <>));

      function Step
        (ID, Title, Text : Virtual_String; Actions : Wizards.Wizard_Action_Vectors.Vector := [])
         return Wizards.Wizard_Step
      is ((ID => ID, Title => Title, Text => Text, Widgets => [], Actions => Actions));

      function Action
        (ID, Label : Virtual_String; Style : Wizards.Action_Style := Wizards.Secondary_Action)
         return Wizards.Wizard_Action
      is ((ID => ID, Label => Label, Style => Style));

      function Readings_Plot (Lines : Wizards.Plot_Line_Vectors.Vector := []) return Wizards.Wizard_Widget
      is ((Kind    => Wizards.Plot_Widget,
           ID      => "readings",
           Label   => "StallGuard readings",
           X_Label => "Position from the end",
           X_Unit  => "mm",
           Y_Label => Result_Name,
           Y_Unit  => "",
           Series  => Plot_Series,
           Lines   => Lines));

      function Distance_Input return Wizards.Wizard_Widget
      is ((Kind    => Wizards.Number_Input_Widget,
           ID      => "distance",
           Label   => "Approach distance",
           Unit    => "mm",
           Minimum => Long_Float (Minimum_Distance / mm),
           Maximum => Long_Float (Maximum_Distance / mm),
           Default => Long_Float (Distance / mm)));
      --  The approach distance, starting at the current one.

      procedure Run_Script (Script : Motion_Script);
      --  Run Script on the planner.

      procedure Run_Script (Script : Motion_Script) is
      begin
         Context.Run_Motion (Script);
      end Run_Script;

      procedure Restore_Drivers;
      --  Put the drivers' normal settings back.

      procedure Restore_Drivers is
         Script : Motion_Script := New_Script;
      begin
         Script.Steps.Append (Driver_Action (Restore_Drivers, Setup.Driver_Parameters));
         Run_Script (Script);
      end Restore_Drivers;

      function Position_Of (Steps : Integer) return Length
      is (-Distance + (Dimensionless (Steps) / Steps_Per_mm) * mm);
      --  The position, from the end, of a sample taken this many steps after a run started at -Distance.

      function Approach
        (Parameters : TMC.Homing_Driver_Parameters; Ignore_Detector : Boolean := False) return Motion_Step
      is ((Kind            => Loop_Approach,
           Distance        => Toward * Setup.Maximum_Overtravel,
           Feedrate        => Setup.Fast_Approach_Velocity,
           Event           => Configure_Drivers,
           Parameters      => Parameters,
           Travel          => Distance + Stall_Run,
           Settle_Time     => Setup.Settle_Time,
           Ignore_Detector => Ignore_Detector));
      --  A single-pass homing approach from Distance away, planned exactly as G28 plans one, with its feedrate, safe
      --  move and settle time. With Ignore_Detector, its loop has no stop condition and carries the axis Stall_Run
      --  past the end.

      procedure Measure (Parameters : TMC.Homing_Driver_Parameters; Result : out Analysis.Measurement);
      --  Run into the end along a homing approach from Distance away, Stall_Run past it with the detector ignored, and
      --  summarise the readings.

      procedure Measure (Parameters : TMC.Homing_Driver_Parameters; Result : out Analysis.Measurement) is
         Script : Motion_Script := New_Script;
      begin
         Context.Show_Progress
           (Step
              ("measuring",
               "Measuring",
               "The carriage backs off by "
               & Millimetres (Distance)
               & " and runs into the end as G28 does, at up to "
               & Format (Long_Float (Speed / (mm / s)))
               & " mm/s, but keeps going after the stall. The motor stalls against the end for a moment."));

         Script.Steps.Append
           (Motion_Step'
              (Kind     => Move_To,
               Distance => Toward * (-Distance),
               Feedrate => Setup.Slow_Approach_Velocity,
               others   => <>));
         Script.Steps.Append (Driver_Action (Begin_Capture, Parameters));
         Script.Steps.Append (Approach (Parameters, Ignore_Detector => True));
         --  The motor stalled against the end and skipped the rest of the move, so the carriage is at the end.
         Script.Steps.Append (Motion_Step'(Kind => Reset_To, Distance => 0.0 * mm, others => <>));
         Run_Script (Script);

         declare
            Armed_From : constant Length :=
              -Distance + Setup.Maximum_Overtravel - Toward * Instance.Last_Tail;
            --  Where the loop command, which in G28 arms the detector, may start at the earliest: the end of the safe
            --  move that begins at -Distance, less the retained tail that the planner publishes from there. That is
            --  after the ramp and the settle time, and the loop command follows it within one interpolation period.
            Capture    : constant TMC2240_Capture := Instance.Last_Capture;
            Readings   : Analysis.Reading_Array (1 .. Capture.Count);
            Free       : Wizards.Plot_Point_Vectors.Vector;
            Stalled    : Wizards.Plot_Point_Vectors.Vector;
            Other      : Wizards.Plot_Point_Vectors.Vector;
         begin
            for I in Readings'Range loop
               Readings (I) :=
                 (Position => Position_Of (Capture.Samples (I).Steps),
                  Value    => Capture.Samples (I).Result,
                  Stalled  => Capture.Samples (I).Stalled);

               declare
                  Point : constant Wizards.Plot_Point :=
                    (X => Long_Float (Readings (I).Position / mm), Y => Long_Float (Readings (I).Value));
               begin
                  if Readings (I).Position >= Armed_From and then Readings (I).Position <= -Guard then
                     Free.Append (Point);
                  elsif Readings (I).Position >= 0.5 * mm and then Readings (I).Position <= Stall_Run then
                     Stalled.Append (Point);
                  else
                     Other.Append (Point);
                  end if;
               end;
            end loop;

            Context.Set_Plot_Series ("readings", 1, Free);
            Context.Set_Plot_Series ("readings", 2, Stalled);
            Context.Set_Plot_Series ("readings", 3, Other);

            Result :=
              Analysis.Measure
                (Readings,
                 Free_From  => Armed_From,
                 Free_To    => -Guard,
                 Stall_From => 0.5 * mm,
                 Stall_To   => Stall_Run);

            if Capture.Overflowed then
               Context.Log ("Some StallGuard readings were dropped during the measurement.");
            end if;
         end;
      end Measure;

      function Measurement_Text (Result : Analysis.Measurement) return Virtual_String
      is ("Free running: "
          & Image (Result.Free_Count)
          & " readings, lowest "
          & Image (Result.Free_Minimum)
          & ", median "
          & Image (Result.Free_Median)
          & ". Against the end: "
          & Image (Result.Stall_Count)
          & " readings, median "
          & Image (Result.Stall_Level)
          & ".");

      procedure Ask_To_Measure_Again (Title, Reason : Virtual_String);
      --  Show why a measurement gave no threshold, let the approach distance change and wait for the user to retry.

      procedure Ask_To_Measure_Again (Title, Reason : Virtual_String) is
         Again  : Wizards.Wizard_Step :=
           Step ("measure_again", Title, Reason, [Action ("again", "Measure again", Wizards.Primary_Action)]);
         Answer : Wizards.Wizard_Answer;
      begin
         Again.Widgets.Append (Readings_Plot);
         Again.Widgets.Append (Distance_Input);
         Answer := Context.Ask (Again);
         --  An empty or invalid distance keeps the last one.
         if Answer.Numbers.Contains ("distance") and then Wizards.Number_Value (Answer, "distance")'Valid then
            Distance :=
              Length'Max
                (Minimum_Distance,
                 Length'Min (Maximum_Distance, Dimensionless (Wizards.Number_Value (Answer, "distance")) * mm));
         end if;
      end Ask_To_Measure_Again;

      procedure Fail (Message : Virtual_String);
      --  Restore the drivers and end the run as failed with Message.

      procedure Fail (Message : Virtual_String) is
      begin
         Restore_Drivers;
         raise Calibration_Error with Conversions.To_UTF_8_String (Message);
      end Fail;

      type Check_Outcome is (At_End, Early, Late);

      type Check is record
         Threshold : Integer;
         Trigger   : Length;
         --  Where the detector stopped the approach, from the end.
         Outcome   : Check_Outcome;
      end record;

      package Check_Vectors is new Ada.Containers.Vectors (Positive, Check);

      procedure Check_Threshold (Threshold : Integer; Result : out Check);
      --  Make one single-pass homing approach from Distance away with Threshold, as G28 would.

      procedure Check_Threshold (Threshold : Integer; Result : out Check) is
         Parameters : constant TMC.Homing_Driver_Parameters := With_Threshold (Setup.Driver_Parameters, Threshold);
         Script     : Motion_Script := New_Script;
      begin
         Script.Steps.Append
           (Motion_Step'
              (Kind     => Move_To,
               Distance => Toward * (-Distance),
               Feedrate => Setup.Slow_Approach_Velocity,
               others   => <>));
         Script.Steps.Append (Driver_Action (Begin_Capture, Parameters));
         Script.Steps.Append (Approach (Parameters));
         Run_Script (Script);

         declare
            Stopped : constant Length := Position_Of (Instance.Last_Capture.Final_Steps);
            Tail    : constant Length := Toward * Instance.Last_Tail;
            Reset   : Motion_Script := New_Script;
         begin
            Result :=
              (Threshold => Threshold,
               Trigger   => Stopped - Tail,
               Outcome   =>
                 (if Stopped - Tail < -Tolerance
                  then Early
                  elsif Stopped - Tail > Late_Tolerance
                  then Late
                  else At_End));

            --  The carriage is where the motor stopped, or at the end if the motor was driven past it.
            Reset.Steps.Append
              (Motion_Step'(Kind => Reset_To, Distance => Toward * Length'Min (Stopped, 0.0 * mm), others => <>));
            Run_Script (Reset);
         end;
      end Check_Threshold;

      Answer        : Wizards.Wizard_Answer;
      Old_Threshold : constant Integer := Threshold_Of (Setup.Driver_Parameters);
      Threshold     : Integer := Old_Threshold;
      Jogged        : Length := 0.0 * mm;
      Result        : Analysis.Measurement;
      Checks        : Check_Vectors.Vector;
      Last_Failure  : Check_Outcome := At_End;
      --  How the check before the last change of threshold failed, or At_End before any change.
      Margin        : Check;
      Margin_Value  : Integer;
      Has_Margin    : Boolean;
      --  Whether Margin holds a check, which it does not when the threshold is already the most sensitive.
   begin
      if not Setup.Uses_StallGuard then
         raise Calibration_Error with "The axis no longer homes to a StallGuard detector.";
      elsif abs Steps_Per_mm < 1.0E-9 then
         raise Calibration_Error with "The detector motor does not drive this axis.";
      elsif Minimum_Distance > Maximum_Distance then
         --  No approach distance could be entered.
         raise Calibration_Error
           with
             Conversions.To_UTF_8_String
               ("With a maximum overtravel of "
                & Millimetres (Setup.Maximum_Overtravel)
                & ", the axis needs an approach of at least "
                & Millimetres (Minimum_Distance)
                & ", more than the "
                & Millimetres (Maximum_Distance)
                & " that the wizard allows. It needs room to speed up and settle within the axis' maximum overtravel"
                & Virtual_String'(if Coarse then ", and then a long free run, as " & Spacing_Text else "")
                & ". Lower the axis' maximum overtravel"
                & Virtual_String'
                    (if Coarse and then not Is_SG4 and then Setup.Driver_Parameters.Enable_Filter
                     then
                       ", or turn off Enable_Filter in the axis' StallGuard2 homing settings, which makes the "
                       & "detector read only every four full steps"
                     else "")
                & ", and run the wizard again.");
      end if;

      --  1. What will happen, and how much room the axis needs.
      loop
         declare
            Intro : Wizards.Wizard_Step :=
              Step
                ("intro",
                 "Before you start",
                 "The wizard drives the carriage of the "
                 & Axis_Image (This.Axis)
                 & " into the end that it homes to, several times, with the same approach as G28 and at the homing "
                 & "current. Each time, the motor stalls against the end as it does during sensorless homing. "
                 & "First, as G28 does, it homes and positions any other axes that the homing prerequisites of the "
                 & Axis_Image (This.Axis)
                 & " require. The axis needs the approach distance below free of obstacles, away from that end. The "
                 & "approach must be at least "
                 & Millimetres (Minimum_Distance)
                 & Virtual_String'
                     (if Coarse then ", as " & Spacing_Text else ", to reach full speed and take enough readings")
                 & ". If a check misses the stall, Prunt stops with a homing error, as a failed G28 does.",
                 [Action ("start", "Continue", Wizards.Primary_Action)]);
         begin
            Intro.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind   => Wizards.Readout_Widget,
                  Label  => "Detector",
                  Value  =>
                    Virtual_String'(if Is_SG4 then "StallGuard4" else "StallGuard2")
                    & " on "
                    & Conversions.To_Virtual_String (Motor'Image),
                  others => <>));
            Intro.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind => Wizards.Readout_Widget, Label => "Current threshold", Value => Image (Old_Threshold),
                  others => <>));
            Intro.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind   => Wizards.Readout_Widget,
                  Label  => "Approach velocity",
                  Unit   => "mm/s",
                  Value  => Format (Long_Float (Speed / (mm / s))),
                  others => <>));
            Intro.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind   => Wizards.Readout_Widget,
                  Label  => "Settle time",
                  Unit   => "ms",
                  Value  => Format (Long_Float (Setup.Settle_Time / ms)),
                  others => <>));
            Intro.Widgets.Append (Distance_Input);
            Answer := Context.Ask (Intro);
         end;

         if Answer.Numbers.Contains ("distance") then
            declare
               Requested : constant Long_Float := Wizards.Number_Value (Answer, "distance");
            begin
               exit when
                 Requested'Valid
                 and then Dimensionless (Requested) * mm >= Minimum_Distance
                 and then Dimensionless (Requested) * mm <= Maximum_Distance;
            end;
         end if;
      end loop;
      Distance := Dimensionless (Wizards.Number_Value (Answer, "distance")) * mm;

      begin
         --  2. The homing prerequisites, which make the axis safe to drive into its end, and the homing settings from
         --  now on, so that jogs run at the homing current. The axis' coordinates will be the wizard's own, so it is
         --  no longer homed.
         declare
            Script : Motion_Script := New_Script;
         begin
            Script.Steps.Append (Motion_Step'(Kind => Home_Prerequisites, others => <>));
            Script.Steps.Append (Motion_Step'(Kind => Mark_Unhomed, others => <>));
            Script.Steps.Append (Motion_Step'(Kind => Prepare_Axis, others => <>));
            Script.Steps.Append (Driver_Action (Configure_Drivers, Setup.Driver_Parameters));
            Run_Script (Script);
         end;

         --  3. The user brings the carriage to the end.
         loop
            declare
               Positioning : Wizards.Wizard_Step :=
                 Step
                   ("position",
                    "Touch the end",
                    "Jog the carriage towards the end of the axis that it homes to, "
                    & Virtual_String'
                        (if Toward < 0.0 then "in the negative direction" else "in the positive direction")
                    & ", until it just touches the hard stop. Use small steps near the end.",
                    [Action ("touching", "It is touching the end", Wizards.Primary_Action)]);
            begin
               Positioning.Widgets.Append
                 (Wizards.Wizard_Widget'
                    (Kind => Wizards.Readout_Widget, Label => "Moved so far", Value => Millimetres (Jogged),
                     others => <>));
               Positioning.Widgets.Append
                 (Wizards.Wizard_Widget'
                    (Kind  => Wizards.Jog_Widget,
                     ID    => "jog",
                     Label => "Jog " & Axis_Image (This.Axis),
                     Unit  => "mm",
                     Steps => [0.1, 1.0, 5.0, 10.0]));
               Answer := Context.Ask (Positioning);
            end;

            exit when Answer.Action = "touching";

            declare
               Requested : constant Long_Float :=
                 (if Answer.Numbers.Contains ("Distance") then Wizards.Number_Value (Answer, "Distance") else 0.0);
               Move      : constant Length :=
                 (if Requested'Valid
                  then Length'Max (-10.0 * mm, Length'Min (10.0 * mm, Dimensionless (Requested) * mm))
                  else 0.0 * mm);
               Script    : Motion_Script := New_Script;
            begin
               if Requested'Valid then
                  Script.Steps.Append
                    (Motion_Step'
                       (Kind => Move_By, Distance => Move, Feedrate => Setup.Slow_Approach_Velocity, others => <>));
                  Run_Script (Script);
                  Jogged := Jogged + Move;
               end if;
            end;
         end loop;

         declare
            Script : Motion_Script := New_Script;
         begin
            Script.Steps.Append (Motion_Step'(Kind => Reset_To, Distance => 0.0 * mm, others => <>));
            Run_Script (Script);
         end;

         --  4. Measure, and choose a threshold between free running and the stall.
         if Is_SG4 then
            loop
               Measure (Setup.Driver_Parameters, Result);
               declare
                  Choice : constant Analysis.StallGuard4_Choice := Analysis.Choose_StallGuard4_Threshold (Result);
               begin
                  case Choice.Outcome is
                     when Analysis.Threshold_Chosen       =>
                        Threshold := Choice.Threshold;
                        exit;

                     when Analysis.Too_Few_Free_Readings  =>
                        Ask_To_Measure_Again
                          ("Too few readings",
                           "Too few readings were taken at full speed. Increase the approach distance. "
                           & Measurement_Text (Result));

                     when Analysis.Too_Few_Stall_Readings =>
                        Ask_To_Measure_Again
                          ("No stall measured",
                           "Too few readings were taken against the end. Check that the carriage was touching the end "
                           & "when you continued. "
                           & Measurement_Text (Result));

                     when Analysis.Gap_Too_Small          =>
                        Fail
                          ("The StallGuard4 readings when free running and when stalled are too close for a reliable "
                           & "threshold. "
                           & Measurement_Text (Result)
                           & " Lower IRUN_During_Homing in the motor's driver settings, or raise the fast approach "
                           & "velocity, and run the wizard again.");
                  end case;
               end;
            end loop;
         else
            declare
               Search : Analysis.StallGuard2_Search :=
                 (Lowest => -64, Highest => 63, Current => Threshold_Of (Setup.Driver_Parameters));
               Rounds : Natural := 0;
            begin
               loop
                  Measure (With_Threshold (Setup.Driver_Parameters, Search.Current), Result);
                  Rounds := Rounds + 1;
                  declare
                     Outcome   : constant Analysis.StallGuard2_Outcome := Analysis.Judge_StallGuard2 (Result);
                     Exhausted : Boolean := False;
                  begin
                     case Outcome is
                        when Analysis.Setting_Chosen                                     =>
                           Threshold := Search.Current;
                           exit;

                        when Analysis.StallGuard2_Too_Few_Readings                       =>
                           Ask_To_Measure_Again
                             ("Too few readings",
                              "Too few readings were taken at full speed or against the end. Check that the carriage "
                              & "was touching the end, and increase the approach distance if it is short. "
                              & Measurement_Text (Result));

                        when Analysis.No_Setting_Works                                   =>
                           Fail
                             ("No StallGuard2 threshold separates free running from the stall. "
                              & Measurement_Text (Result)
                              & " Lower IRUN_During_Homing in the motor's driver settings, or raise the fast "
                              & "approach velocity, and run the wizard again.");

                        when Analysis.Make_More_Sensitive | Analysis.Make_Less_Sensitive =>
                           --  Every such measurement narrows the search, so it ends within eight of them. Retries
                           --  that took too few readings do not narrow it, but the user asks for each.
                           Analysis.Next_StallGuard2_Setting (Search, Outcome, Exhausted);
                           if Exhausted then
                              Fail
                                ("No StallGuard2 threshold was found in"
                                 & Image (Rounds)
                                 & " measurements. "
                                 & Measurement_Text (Result)
                                 & " Lower IRUN_During_Homing in the motor's driver settings, or raise the fast "
                                 & "approach velocity, and run the wizard again.");
                           end if;
                     end case;
                  end;
               end loop;
            end;
         end if;

         --  5. Check the threshold with real homing approaches, then one step more sensitive for the margin. A check
         --  that stops early moves to a less sensitive threshold and one that stops late to a more sensitive one, but
         --  never back to a threshold that failed the other way.
         loop
            Checks.Clear;
            for N in 1 .. 3 loop
               Context.Show_Progress
                 (Step
                    ("checking",
                     "Checking",
                     "Homing approach " & Image (N) & " of 3 with threshold " & Image (Threshold) & "."));
               declare
                  Result : Check;
               begin
                  Check_Threshold (Threshold, Result);
                  Checks.Append (Result);
                  exit when Result.Outcome /= At_End;
               end;
            end loop;

            exit when Checks.Last_Element.Outcome = At_End;

            declare
               Failed : constant Check := Checks.Last_Element;
               Next   : constant Integer :=
                 (if (Failed.Outcome = Early) = Is_SG4 then Threshold - 1 else Threshold + 1);
               --  One step less sensitive after an early stop, or more sensitive after a late one.
            begin
               if Last_Failure /= At_End and then Last_Failure /= Failed.Outcome then
                  Fail
                    ("Threshold "
                     & Image (Threshold)
                     & " stopped "
                     & Virtual_String'(if Failed.Outcome = Early then "early" else "late")
                     & " and threshold "
                     & Image (Next)
                     & " stopped "
                     & Virtual_String'(if Failed.Outcome = Early then "late" else "early")
                     & ", so no threshold stops every homing approach at the end. Lower IRUN_During_Homing in the "
                     & "motor's driver settings, or raise the fast approach velocity, and run the wizard again.");
               elsif Next not in (if Is_SG4 then 0 else -64) .. (if Is_SG4 then 255 else 63) then
                  Fail
                    (Virtual_String'
                       (if Failed.Outcome = Early
                        then "Homing stopped early even with the least sensitive threshold."
                        else "Homing stopped late even with the most sensitive threshold."));
               end if;

               Answer :=
                 Context.Ask
                   (Step
                      (Virtual_String'(if Failed.Outcome = Early then "stopped_early" else "stopped_late"),
                       Virtual_String'(if Failed.Outcome = Early then "Stopped early" else "Stopped late"),
                       "Homing approach "
                       & Image (Natural (Checks.Length))
                       & " with threshold "
                       & Image (Threshold)
                       & " stopped "
                       & Millimetres (abs Failed.Trigger)
                       & Virtual_String'
                           (if Failed.Outcome = Early
                            then " before the end, so free running tripped the detector. The next try uses "
                            else
                              " past the end, so the motor was driven against the end before the detector "
                              & "tripped. The next try uses ")
                       & Image (Next)
                       & Virtual_String'
                           (if Failed.Outcome = Early
                            then ", one step less sensitive."
                            else ", one step more sensitive."),
                       [Action
                          (Virtual_String'(if Failed.Outcome = Early then "less_sensitive" else "more_sensitive"),
                           "Try " & Image (Next),
                           Wizards.Primary_Action)]));
               Last_Failure := Failed.Outcome;
               Threshold := Next;
            end;
         end loop;

         Margin_Value := (if Is_SG4 then Threshold + 1 else Threshold - 1);
         Has_Margin := Margin_Value in (if Is_SG4 then 0 else -64) .. (if Is_SG4 then 255 else 63);
         if Has_Margin then
            Context.Show_Progress
              (Step
                 ("checking",
                  "Checking",
                  "Homing approach with threshold " & Image (Margin_Value) & ", one step more sensitive."));
            Check_Threshold (Margin_Value, Margin);
         end if;

         Restore_Drivers;

         --  6. The result, and whether to keep it.
         declare
            Rows   : Wizards.Path_Vectors.Vector;
            Lines  : Wizards.Plot_Line_Vectors.Vector;
            Result : Wizards.Wizard_Step :=
              Step
                ("result",
                 "Result",
                 "Threshold "
                 & Image (Threshold)
                 & " stopped every homing approach at the end. "
                 & (if not Has_Margin
                    then "It is already the most sensitive threshold, so the margin could not be checked."
                    else
                      (case Margin.Outcome is
                         when At_End =>
                           "One step more sensitive, " & Image (Margin_Value) & ", did too, so there is some margin.",
                         when Early  =>
                           "One step more sensitive tripped early, so free running comes close to the threshold. It "
                           & "works now, but may trip early if the axis gets stiffer.",
                         when Late   =>
                           "One step more sensitive, "
                           & Image (Margin_Value)
                           & ", stopped late, so the margin could not be checked.")),
                 [Action ("apply_save", "Apply and save", Wizards.Primary_Action),
                  Action ("apply", "Apply until restart"),
                  Action ("discard", "Discard", Wizards.Danger_Action)]);
         begin
            for C of Checks loop
               Rows.Append
                 (Wizards.String_Vectors.Vector'[Image (C.Threshold), Millimetres (C.Trigger), "Stopped at the end"]);
            end loop;
            if Has_Margin then
               Rows.Append
                 (Wizards.String_Vectors.Vector'
                    [Image (Margin.Threshold),
                     Millimetres (Margin.Trigger),
                     (case Margin.Outcome is
                        when At_End => "Stopped at the end (margin)",
                        when Early  => "Tripped early (margin only)",
                        when Late   => "Stopped late (margin only)")]);
            else
               Rows.Append
                 (Wizards.String_Vectors.Vector'["-", "-", "Margin unavailable (no more sensitive threshold)"]);
            end if;

            if Is_SG4 then
               Lines.Append
                 (Wizards.Plot_Line'(Label => "New threshold " & Image (Threshold), Value => Long_Float (Threshold)));
               if Old_Threshold /= Threshold then
                  Lines.Append
                    (Wizards.Plot_Line'
                       (Label => "Old threshold " & Image (Old_Threshold), Value => Long_Float (Old_Threshold)));
               end if;
            end if;

            Result.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind => Wizards.Readout_Widget, Label => "Old threshold", Value => Image (Old_Threshold),
                  others => <>));
            Result.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind => Wizards.Readout_Widget, Label => "New threshold", Value => Image (Threshold),
                  others => <>));
            Result.Widgets.Append (Readings_Plot (Lines));
            Result.Widgets.Append
              (Wizards.Wizard_Widget'
                 (Kind    => Wizards.Table_Widget,
                  ID      => "checks",
                  Label   => "",
                  Columns => ["Threshold", "Detector stopped at (from the end)", "Outcome"],
                  Rows    => Rows));
            Answer := Context.Ask (Result);
         end;

         if Answer.Action = "apply" or else Answer.Action = "apply_save" then
            Homing_Instance.Set_StallGuard_Threshold (This.Axis, Threshold);

            if Answer.Action = "apply_save" then
               declare
                  Script : Motion_Script := New_Script;
               begin
                  Script.Steps.Append (Motion_Step'(Kind => Save_Config, others => <>));
                  Run_Script (Script);
               end;
            end if;
         end if;

         Answer :=
           Context.Ask
             (Step
                ("done",
                 "Done",
                 Virtual_String'
                   (if Answer.Action = "apply_save"
                    then "The threshold is saved and G28 uses it from now on. "
                    elsif Answer.Action = "apply"
                    then "G28 uses the threshold until Prunt restarts. Save the configuration to keep it. "
                    else "The threshold is unchanged. ")
                 & "The "
                 & Axis_Image (This.Axis)
                 & " is no longer homed. Home it before moving it.",
                 [Action ("close", "Close", Wizards.Primary_Action)]));
      exception
         when Wizards.Wizard_Cancelled | Calibration_Error =>
            --  Cancelling restores the drivers itself, and Fail has.
            raise;
         when others =>
            begin
               Restore_Drivers;
            exception
               when others =>
                  null;
            end;
            raise;
      end;
   end Run;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      pragma Unreferenced (This, Config_Data, Report_Config_Error, Status_Emitter);
      Homing_Ref        : constant Ref := Get_Other_Instance (Homing_Module.Module_Instance'Tag);
      Kinematics_Ref    : constant Ref := Get_Other_Instance (Kinematics.Module_Instance'Tag);
      TMC_Ref           : constant Ref := Get_Other_Instance (TMC.Module_Instance'Tag);
      Config_Saving_Ref : constant Ref := Get_Other_Instance (Config_Saving.Module_Instance'Tag);
   begin
      return Result : Module_Instance do
         Result.Initialize (Homing_Ref, Kinematics_Ref, TMC_Ref, Config_Saving_Ref);
      end return;
   end Initialize;

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier)
   is
      pragma Unreferenced (This, Self_Ref, Args, Planner, Command_Identifier);
   begin
      raise Program_Error with "The StallGuard calibration module has no G-code commands.";
   end Gcode_Dispatch;

   protected body Module_Instance is
      procedure Initialize (Homing_In, Kinematics_In, TMC_In, Config_Saving_In : Ref) is
      begin
         Homing_Ref := Homing_In;
         Kinematics_Ref := Kinematics_In;
         TMC_Ref := TMC_In;
         Config_Saving_Ref := Config_Saving_In;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Self_Ref_In, Planner);
      begin
         null;
      end Start;

      function Setup_Of (Axis : Axis_Name) return Homing_Module.StallGuard_Axis_Setup
      is (Homing_Module.Module_Instance_Interface'Class (Homing_Ref.Get.Element.all).StallGuard_Setup (Axis));

      function Is_Delta return Boolean
      is (Kinematics.Module_Instance_Interface'Class (Kinematics_Ref.Get.Element.all).Get_Homing_Configuration.Kind
          = Kinematics.Linear_Delta_Kinematics);

      function Wizard_Declarations return Wizards.Wizard_Declaration_Vectors.Vector is
         Axes   : Wizards.String_Vectors.Vector;
         Links  : Wizards.Path_Vectors.Vector;
         Result : Wizards.Wizard_Declaration_Vectors.Vector;
      begin
         if not Is_Delta then
            for Axis of Calibrated_Axes loop
               if Setup_Of (Axis).Uses_StallGuard then
                  Axes.Append (Axis_Image (Axis));
               end if;
            end loop;
         end if;

         if Axes.Is_Empty then
            for Axis of Calibrated_Axes loop
               Axes.Append (Axis_Image (Axis));
            end loop;
         end if;

         for Detector in 2 .. 3 loop
            Links.Append
              (Wizards.String_Vectors.Vector'
                 ["Homing",
                  "Homing",
                  "Axes",
                  "{Axis}",
                  "Homing_Method",
                  "Home_To_Detector",
                  "Home_To_Detector",
                  "Detector",
                  (if Detector = 2 then "StallGuard2" else "StallGuard4"),
                  (if Detector = 2 then "StallGuard2_Parameters" else "StallGuard4_Parameters"),
                  "Threshold"]);
         end loop;

         Result.Append
           (Wizards.Wizard_Declaration'
              (ID           => Wizard_ID,
               Title        => "StallGuard calibration",
               Description  =>
                 "Find the StallGuard threshold for homing an axis. The wizard measures the StallGuard readings while "
                 & "the axis runs into its end at the fast approach velocity and the homing current, chooses a "
                 & "threshold between free running and the stall, and checks it with real homing approaches.",
               Parameters   => [Wizards.Wizard_Parameter'(Name => "Axis", Label => "Axis", Options => Axes)],
               Config_Links => Links));
         return Result;
      end Wizard_Declarations;

      function Wizard_Availability
        (Wizard : Virtual_String; Parameters : Wizards.Wizard_Parameters) return Virtual_String
      is
         Axis : Axis_Name := X_Axis;
      begin
         if Wizard /= Wizard_ID then
            return "This module offers no such wizard.";
         elsif Is_Delta then
            return "StallGuard calibration does not support linear delta kinematics yet.";
         elsif not Parameters.Contains ("Axis") then
            if (for all A of Calibrated_Axes => not Setup_Of (A).Uses_StallGuard) then
               return
                 "No axis homes to a StallGuard detector. Choose StallGuard2 or StallGuard4 as an axis' homing "
                 & "detector first.";
            end if;
            return "";
         end if;

         begin
            Axis := Axis_Name'Value (Conversions.To_UTF_8_String (Parameters ("Axis")));
         exception
            when Constraint_Error =>
               return "Choose the X, Y or Z axis.";
         end;

         if Axis = E_Axis then
            return "Choose the X, Y or Z axis.";
         end if;

         declare
            Setup  : constant Homing_Module.StallGuard_Axis_Setup := Setup_Of (Axis);
            Homing : Homing_Module.Module_Instance_Interface'Class renames
              Homing_Module.Module_Instance_Interface'Class (Homing_Ref.Get.Element.all);
         begin
            if not Setup.Uses_StallGuard then
               return
                 Axis_Image (Axis)
                 & " does not home to a StallGuard detector. Choose StallGuard2 or StallGuard4 as its homing "
                 & "detector first.";
            elsif not TMC.StallGuard_Capture_Is_Supported (Setup.Driver_Parameters.Motor) then
               return "This board cannot stream StallGuard results, which the calibration needs.";
            elsif Homing.StallGuard_Threshold_Is_Overridden (Axis) then
               return "A configuration override fixes the StallGuard threshold of " & Axis_Image (Axis) & ".";
            elsif Setup.Driver_Parameters.Kind = TMC.StallGuard4_Homing_Detector
              and then
                not TMC.Module_Instance_Interface'Class (TMC_Ref.Get.Element.all).StealthChop2_Is_Enabled_In_Config
                      (Setup.Driver_Parameters.Motor)
            then
               return "StallGuard4 only works in StealthChop2, which is disabled for the detector motor.";
            elsif Setup.Driver_Parameters.Kind = TMC.StallGuard2_Homing_Detector
              and then
                not TMC.Module_Instance_Interface'Class (TMC_Ref.Get.Element.all).SpreadCycle_Is_Selected_In_Config
                      (Setup.Driver_Parameters.Motor)
            then
               return "StallGuard2 only works in SpreadCycle, which the chopper mode of the detector motor does not "
                 & "select.";
            end if;
         end;
         return "";
      end Wizard_Availability;

      function Create_Wizard_Run
        (Self_Ref : Ref; Wizard : Virtual_String; Parameters : Wizards.Wizard_Parameters)
         return Wizards.Wizard_Run'Class
      is
         pragma Unreferenced (Wizard);
      begin
         return
           StallGuard_Run'
             (Instance_Ref      => Self_Ref,
              Homing_Ref        => Homing_Ref,
              Kinematics_Ref    => Kinematics_Ref,
              TMC_Ref           => TMC_Ref,
              Config_Saving_Ref => Config_Saving_Ref,
              Axis              => Axis_Name'Value (Conversions.To_UTF_8_String (Parameters ("Axis"))));
      end Create_Wizard_Run;

      procedure Store_Capture (Capture_In : TMC2240_Capture) is
      begin
         Capture := Capture_In;
      end Store_Capture;

      function Last_Capture return TMC2240_Capture is
      begin
         return Capture;
      end Last_Capture;

      procedure Store_Tail (Tail_In : Length) is
      begin
         Tail := Tail_In;
      end Store_Tail;

      function Last_Tail return Length is
      begin
         return Tail;
      end Last_Tail;
   end Module_Instance;

end Prunt.Default_Modules.StallGuard_Calibration;
