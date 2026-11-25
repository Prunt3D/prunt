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

with Ada.Containers.Vectors;
with Prunt.Worker_Release_Test_Support;

package body Prunt.Default_Modules.Homing.Test is

   procedure Test_StallGuard_Single_Pass (T : in out Trendy_Test.Operation'Class);
   procedure Test_StallGuard_Initially_Active (T : in out Trendy_Test.Operation'Class);
   procedure Test_Input_Switch_Two_Passes (T : in out Trendy_Test.Operation'Class);
   procedure Test_Live_StallGuard_Threshold (T : in out Trendy_Test.Operation'Class);

   type Operation_Kind is (Reset_Operation, Corner_Operation, Flush_Operation, Loop_Operation, Resolve_Operation);

   type Event_Kind is (No_Event, Start_Event, Loop_Move_Event, Finish_Event, Released_Event, Other_Event);

   type Operation is record
      Kind               : Operation_Kind;
      Pos                : Position := [others => 0.0 * mm];
      Feedrate           : Velocity := 0.0 * mm / s;
      Event              : Event_Kind := No_Event;
      Maximum_Loop_Count : Loop_Move_Count := 0;
      Live_Scales        : Boolean := True;
      --  For a flush, whether it lets the live feedrate and flow scales apply to its block.
   end record;

   package Operation_Vectors is new Ada.Containers.Vectors (Positive, Operation);

   type Recording is record
      Pos        : Position := [others => 0.0 * mm];
      Operations : Operation_Vectors.Vector;
   end record;

   type Recording_Planner is new Worker_Release_Test_Support.Unused_Planner
     and My_Modules.Loop_Move_Planner_Interface
   with record
      Data : access Recording;
   end record;
   --  A planner which records what the detector passes queue. Loop moves stop with no retained tail.

   overriding
   function Get_Last_Position (This : Recording_Planner) return Position
   is (This.Data.Pos);

   overriding
   procedure Add_Corner
     (This          : Recording_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False);

   overriding
   procedure Flush
     (This        : Recording_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);

   overriding
   procedure Flush_And_Reset_Position
     (This          : Recording_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False);

   overriding
   procedure Resolve_Homing_Move (This : Recording_Planner; Stopped_Position : Position);

   overriding
   function Flush_Loop_Move
     (This               : Recording_Planner;
      Stop_Conditions    : My_Modules.Loop_Move_Stop_Condition_Array;
      Maximum_Loop_Count : Loop_Move_Count;
      Extra_Data         : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
      return Position_Offset;

   overriding
   function Flush_Motor_Loop_Move
     (This               : Recording_Planner;
      Motor              : Motor_Name;
      Stop_Condition     : My_Modules.Loop_Move_Stop_Condition;
      Maximum_Loop_Count : Loop_Move_Count;
      Extra_Data         : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
      return Position_Offset
   is (raise Program_Error with "Single-axis homing does not queue motor loop moves.");

   overriding
   procedure Flush_Motor_Move
     (This        : Recording_Planner;
      Motor       : Motor_Name;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);

   function Event_Of (Extra_Data : Extra_Block_Resetting_Data'Class) return Event_Kind
   is (if Extra_Data in Axis_Start_Event
       then Start_Event
       elsif Extra_Data in Axis_Loop_Move_Event
       then Loop_Move_Event
       elsif Extra_Data in Axis_Finish_Event
       then Finish_Event
       elsif Extra_Data in Check_Released_Event
       then Released_Event
       elsif Extra_Data in Extra_Block_Resetting_Data
       then No_Event
       else Other_Event);

   overriding
   procedure Add_Corner
     (This          : Recording_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is
      pragma Unreferenced (Dwell_After);
   begin
      if Require_Homed or else not Ignore_Bounds then
         raise Program_Error with "Homing moves must allow unhomed axes and ignore the workspace.";
      end if;
      This.Data.Operations.Append
        (Operation'(Kind => Corner_Operation, Pos => Pos, Feedrate => Feedrate, others => <>));
      This.Data.Pos := Pos;
   end Add_Corner;

   overriding
   procedure Flush
     (This        : Recording_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True) is
   begin
      This.Data.Operations.Append
        (Operation'
           (Kind        => Flush_Operation,
            Pos         => This.Data.Pos,
            Event       => Event_Of (Extra_Data),
            Live_Scales => Live_Scales,
            others      => <>));
   end Flush;

   overriding
   procedure Flush_And_Reset_Position
     (This          : Recording_Planner;
      New_Position  : Position;
      Extra_Data    : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Ignore_Bounds : Boolean := False) is
   begin
      if not Ignore_Bounds then
         raise Program_Error with "Homing coordinates must ignore the workspace.";
      end if;
      This.Data.Operations.Append
        (Operation'(Kind => Reset_Operation, Pos => New_Position, Event => Event_Of (Extra_Data), others => <>));
      This.Data.Pos := New_Position;
   end Flush_And_Reset_Position;

   overriding
   procedure Resolve_Homing_Move (This : Recording_Planner; Stopped_Position : Position) is
   begin
      This.Data.Operations.Append (Operation'(Kind => Resolve_Operation, Pos => Stopped_Position, others => <>));
      This.Data.Pos := Stopped_Position;
   end Resolve_Homing_Move;

   overriding
   function Flush_Loop_Move
     (This               : Recording_Planner;
      Stop_Conditions    : My_Modules.Loop_Move_Stop_Condition_Array;
      Maximum_Loop_Count : Loop_Move_Count;
      Extra_Data         : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record))
      return Position_Offset
   is
      pragma Unreferenced (Stop_Conditions);
   begin
      This.Data.Operations.Append
        (Operation'(Kind               => Loop_Operation,
          Pos                => This.Data.Pos,
          Event              => Event_Of (Extra_Data),
          Maximum_Loop_Count => Maximum_Loop_Count,
          others             => <>));
      return [others => 0.0 * mm];
   end Flush_Loop_Move;

   overriding
   procedure Flush_Motor_Move
     (This        : Recording_Planner;
      Motor       : Motor_Name;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True)
   is
      pragma Unreferenced (This, Motor, Extra_Data);
   begin
      raise Program_Error with "Homing does not queue motor moves.";
   end Flush_Motor_Move;

   Fast_Loop_Count : constant Loop_Move_Count := 111;
   Slow_Loop_Count : constant Loop_Move_Count := 222;

   procedure Queue_Passes
     (Data : in out Recording; Method : User_Config_Homing_To_Detector; Initially_Active : Boolean);
   --  Queue the X passes of Method with the default motion settings, a fast setup of Fast_Loop_Count loops and a slow
   --  setup of Slow_Loop_Count loops, recording them in Data.

   procedure Queue_Passes
     (Data : in out Recording; Method : User_Config_Homing_To_Detector; Initially_Active : Boolean)
   is
      Stored  : aliased Recording := Data;
      Planner : constant Recording_Planner := (Data => Stored'Unchecked_Access);
   begin
      Queue_Detector_Passes
        (Planner              => Planner,
         Self_Ref             => My_Modules.Module_Instance_Shared_Pointers.Null_Ref,
         Axis                 => X_Axis,
         Method               => Method,
         Motion               => (others => <>),
         Fast_Setup           => (Stop_Conditions => [others => <>], Maximum_Loop_Count => Fast_Loop_Count),
         Slow_Setup           => (Stop_Conditions => [others => <>], Maximum_Loop_Count => Slow_Loop_Count),
         Any_Initially_Active => Initially_Active);
      Data := Stored;
   end Queue_Passes;

   function Is_Operation
     (Data     : Recording;
      Index    : Positive;
      Kind     : Operation_Kind;
      X        : Length;
      Event    : Event_Kind := No_Event;
      Feedrate : Velocity := 0.0 * mm / s;
      Loops    : Loop_Move_Count := 0) return Boolean
   is (Index <= Natural (Data.Operations.Length)
       and then Data.Operations (Index).Kind = Kind
       and then abs (Data.Operations (Index).Pos (X_Axis) - X) < 1.0E-9 * mm
       and then Data.Operations (Index).Event = Event
       and then (Kind /= Corner_Operation or else Data.Operations (Index).Feedrate = Feedrate)
       and then (Kind /= Loop_Operation or else Data.Operations (Index).Maximum_Loop_Count = Loops));
   --  Return whether operation Index of Data is a Kind operation at X with Event, and for a corner at Feedrate, and for
   --  a loop move with a maximum of Loops loops.

   Defaults : constant User_Config_Homing_Motion := (others => <>);

   procedure Test_StallGuard_Single_Pass (T : in out Trendy_Test.Operation'Class) is
      Data : Recording;
   begin
      T.Register;

      T.Assert
        (not Uses_Slow_Approach ((Kind => StallGuard2, StallGuard2_Parameters => (others => <>)))
         and then not Uses_Slow_Approach ((Kind => StallGuard4, StallGuard4_Parameters => (others => <>)))
         and then Uses_Slow_Approach ((Kind => Input_Switch, Switch => Input_Switch_Name'First)),
         "Only StallGuard detectors skip the slow approach");

      Data.Pos := [others => 7.0 * mm];
      Queue_Passes
        (Data,
         (Detector                       => (Kind => StallGuard4, StallGuard4_Parameters => (others => <>)),
          Move_Towards_Negative_Infinity => True,
          Home_Position                  => 3.0 * mm),
         Initially_Active => False);

      T.Assert (Natural (Data.Operations.Length) = 4, "A StallGuard home queues one pass only");
      T.Assert
        (Is_Operation (Data, 1, Reset_Operation, 0.0 * mm, Start_Event),
         "The passes start from homing coordinate 0 with the start event");
      T.Assert
        (Data.Operations (1).Pos (Y_Axis) = 7.0 * mm,
         "The other axes keep their positions");
      T.Assert
        (Is_Operation (Data, 2, Corner_Operation, -1.0 * mm, Feedrate => Defaults.Fast_Approach_Velocity),
         "The pass moves towards the detector at the fast approach velocity");
      T.Assert
        (Is_Operation (Data, 3, Loop_Operation, -1.0 * mm, Finish_Event, Loops => Fast_Loop_Count),
         "The fast pass is the last pass, so it finishes homing the axis");
      T.Assert
        (Is_Operation (Data, 4, Resolve_Operation, 3.0 * mm), "The stop of the pass is the home position");
   end Test_StallGuard_Single_Pass;

   procedure Test_StallGuard_Initially_Active (T : in out Trendy_Test.Operation'Class) is
      Data : Recording;
   begin
      T.Register;

      Queue_Passes
        (Data,
         (Detector                       => (Kind => StallGuard2, StallGuard2_Parameters => (others => <>)),
          Move_Towards_Negative_Infinity => True,
          Home_Position                  => 0.0 * mm),
         Initially_Active => True);

      T.Assert (Natural (Data.Operations.Length) = 6, "An active StallGuard detector adds only a backoff");
      T.Assert (Is_Operation (Data, 1, Reset_Operation, 0.0 * mm, Start_Event), "The passes start at 0");
      T.Assert
        (Is_Operation (Data, 2, Corner_Operation, 2.0 * mm, Feedrate => Defaults.Slow_Approach_Velocity),
         "An active detector is first released by backing off at the slow velocity");
      T.Assert
        (Is_Operation (Data, 3, Flush_Operation, 2.0 * mm, Released_Event),
         "The backoff is checked to have released the detector");
      T.Assert (not Data.Operations (3).Live_Scales, "The live scales do not apply to the backoff");
      T.Assert
        (Is_Operation (Data, 4, Corner_Operation, 1.0 * mm, Feedrate => Defaults.Fast_Approach_Velocity),
         "The single pass then approaches at the fast velocity");
      T.Assert
        (Is_Operation (Data, 5, Loop_Operation, 1.0 * mm, Finish_Event, Loops => Fast_Loop_Count),
         "The fast pass finishes homing the axis");
      T.Assert (Is_Operation (Data, 6, Resolve_Operation, 0.0 * mm), "The stop of the pass is the home position");
   end Test_StallGuard_Initially_Active;

   procedure Test_Input_Switch_Two_Passes (T : in out Trendy_Test.Operation'Class) is
      Data : Recording;
   begin
      T.Register;

      Queue_Passes
        (Data,
         (Detector                       => (Kind => Input_Switch, Switch => Input_Switch_Name'First),
          Move_Towards_Negative_Infinity => False,
          Home_Position                  => 200.0 * mm),
         Initially_Active => False);

      T.Assert (Natural (Data.Operations.Length) = 9, "An input switch home queues two passes");
      T.Assert (Is_Operation (Data, 1, Reset_Operation, 0.0 * mm, Start_Event), "The passes start at 0");
      T.Assert
        (Is_Operation (Data, 2, Corner_Operation, 1.0 * mm, Feedrate => Defaults.Fast_Approach_Velocity),
         "The fast pass moves towards positive infinity");
      T.Assert
        (Is_Operation (Data, 3, Loop_Operation, 1.0 * mm, Loop_Move_Event, Loops => Fast_Loop_Count),
         "The fast pass does not finish homing");
      T.Assert (Is_Operation (Data, 4, Resolve_Operation, 200.0 * mm), "The fast pass stops at the home position");
      T.Assert
        (Is_Operation (Data, 5, Corner_Operation, 198.0 * mm, Feedrate => Defaults.Slow_Approach_Velocity),
         "The backoff is measured from the home position");
      T.Assert
        (Is_Operation (Data, 6, Flush_Operation, 198.0 * mm, Released_Event),
         "The backoff is checked to have released the switch");
      T.Assert (not Data.Operations (6).Live_Scales, "The live scales do not apply to the backoff");
      T.Assert
        (Is_Operation (Data, 7, Corner_Operation, 199.0 * mm, Feedrate => Defaults.Slow_Approach_Velocity),
         "The second pass approaches at the slow velocity");
      T.Assert
        (Is_Operation (Data, 8, Loop_Operation, 199.0 * mm, Finish_Event, Loops => Slow_Loop_Count),
         "The slow pass uses the slow setup and finishes homing the axis");
      T.Assert (Is_Operation (Data, 9, Resolve_Operation, 200.0 * mm), "The slow pass stops at the home position");
   end Test_Input_Switch_Two_Passes;

   procedure Test_Live_StallGuard_Threshold (T : in out Trendy_Test.Operation'Class) is
      Device    : constant Module := (My_Modules.Module with null record);
      Schemas   : constant Config.Config_Schema_Maps.Map :=
        ["Homing"     => Device.Config_Schema,
         "Kinematics" => Kinematics_Module.Module'(My_Modules.Module with null record).Config_Schema];
      --  The homing settings shown depend on the kinematics settings.
      File_Name : constant String := Next_Test_Filename;
      Stored    : User_Config := (others => <>);
      Live      : User_Config;

      function StallGuard_Method (Kind : User_Config_Homing_Detector_Kind) return User_Config_Homing_Method
      is (case Kind is
            when StallGuard2 =>
              (Kind             => Home_To_Detector,
               Home_To_Detector =>
                 (Detector => (Kind => StallGuard2, StallGuard2_Parameters => (others => <>)), others => <>)),
            when StallGuard4 =>
              (Kind             => Home_To_Detector,
               Home_To_Detector =>
                 (Detector => (Kind => StallGuard4, StallGuard4_Parameters => (others => <>)), others => <>)),
            when others      => raise Program_Error);

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      function Saved_Config return User_Config is
         File : constant Config.Config_File := Config.Create (File_Name, Schemas);
      begin
         return Config_Data_To_User_Config (File.Get_Data ("Homing"));
      end Saved_Config;
   begin
      T.Register (Parallelize => False);

      Stored.Homing.Axes (X_Axis).Homing_Method := StallGuard_Method (StallGuard4);
      Stored.Homing.Axes (Y_Axis).Homing_Method := StallGuard_Method (StallGuard2);

      declare
         File     : constant Config.Config_File := Config.Create (File_Name, Schemas);
         Data     : Config.Config_Data := File.Get_Data ("Homing");
         Instance : Module_Instance;
         On_Delta : Module_Instance;
         Null_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         Raised   : Boolean;
      begin
         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         User_Config_To_Config_Data (Data, Stored);
         pragma Warnings (On, "*modified by call, but value might not be referenced");

         --  The live configuration differs from the stored one in a value that only the configuration page could
         --  have changed. Setting a threshold must not write it.
         Live := Stored;
         Live.Homing.Axes (X_Axis).Move_To_After := 5.0 * mm;
         Instance.Initialize (Live, Data, Null_Ref, Null_Ref, Null_Ref, Linear_Delta_In => False);

         T.Assert
           (not Instance.StallGuard_Threshold_Is_Overridden (X_Axis), "No override fixes the X threshold");

         Instance.Set_StallGuard_Threshold (X_Axis, 100);
         Instance.Set_StallGuard_Threshold (Y_Axis, -10);
         T.Assert
           (Instance.Get_Config.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard4_Parameters
              .Threshold
            = 100,
            "A StallGuard4 threshold is applied to the live configuration");
         T.Assert
           (Instance.Get_Config.Homing.Axes (Y_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard2_Parameters
              .Threshold
            = -10,
            "A StallGuard2 threshold is applied to the live configuration");

         Raised := False;
         begin
            Instance.Set_StallGuard_Threshold (X_Axis, 256);
         exception
            when Constraint_Error =>
               Raised := True;
         end;
         T.Assert
           (Raised
            and then Instance.Get_Config.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector
                       .StallGuard4_Parameters
                       .Threshold
                     = 100,
            "An out-of-range threshold is rejected and changes nothing");

         Raised := False;
         begin
            Instance.Set_StallGuard_Threshold (Z_Axis, 10);
         exception
            when Constraint_Error =>
               Raised := True;
         end;
         T.Assert (Raised, "An axis without a StallGuard detector has no threshold to set");

         --  Linear delta homing uses the towers' detectors, so the axes' StallGuard settings above are unused there.
         On_Delta.Initialize (Live, Data, Null_Ref, Null_Ref, Null_Ref, Linear_Delta_In => True);
         Raised := False;
         begin
            On_Delta.Set_StallGuard_Threshold (X_Axis, 50);
         exception
            when Constraint_Error =>
               Raised := True;
         end;
         T.Assert
           (Raised
            and then On_Delta.Get_Config.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector
                       .StallGuard4_Parameters
                       .Threshold
                     = 255,
            "On linear delta an axis has no threshold to set");

         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         Config.Save (Data);
         pragma Warnings (On, "*modified by call, but value might not be referenced");
      end;

      Stored := Saved_Config;
      T.Assert
        (Stored.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard4_Parameters.Threshold = 100
         and then Stored.Homing.Axes (Y_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard2_Parameters.Threshold
                  = -10,
         "Saving keeps the live thresholds");
      T.Assert
        (Stored.Homing.Axes (X_Axis).Move_To_After = 0.0 * mm, "Saving a threshold writes no other live value");
   end Test_Live_StallGuard_Threshold;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_StallGuard_Single_Pass'Unrestricted_Access,
          Test_StallGuard_Initially_Active'Unrestricted_Access,
          Test_Input_Switch_Two_Passes'Unrestricted_Access,
          Test_Live_StallGuard_Threshold'Unrestricted_Access]);

end Prunt.Default_Modules.Homing.Test;
