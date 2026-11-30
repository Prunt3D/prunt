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
with Prunt.Motion_Planner;
with Prunt.Worker_Release_Test_Support;

package body Prunt.Default_Modules.Homing.Registration.Test is


   procedure Test_StallGuard_Single_Pass (T : in out Trendy_Test.Operation'Class);
   procedure Test_StallGuard_Initially_Active (T : in out Trendy_Test.Operation'Class);
   procedure Test_StallGuard_Stop_State (T : in out Trendy_Test.Operation'Class);
   procedure Test_Input_Switch_Two_Passes (T : in out Trendy_Test.Operation'Class);
   procedure Test_Live_StallGuard_Threshold (T : in out Trendy_Test.Operation'Class);
   procedure Test_Prerequisites_Only (T : in out Trendy_Test.Operation'Class);
   procedure Test_Prerequisite_Positions_Kept (T : in out Trendy_Test.Operation'Class);
   procedure Test_Estimate_Queues_No_Passes (T : in out Trendy_Test.Operation'Class);

   type Operation_Kind is (Reset_Operation, Corner_Operation, Flush_Operation, Loop_Operation, Resolve_Operation);

   type Event_Kind is
     (No_Event, Start_Event, Loop_Move_Event, Finish_Event, Released_Event, Estimate_Event, Other_Event);

   type Operation is record
      Kind               : Operation_Kind;
      Pos                : Position := [others => 0.0 * mm];
      Feedrate           : Velocity := 0.0 * mm / s;
      Event              : Event_Kind := No_Event;
      Maximum_Travel     : Length := 0.0 * mm;
      Settle_Time        : Time := 0.0 * s;
      --  For a loop move, how long it runs at full speed before its detector is watched.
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
     (This            : Recording_Planner;
      Stop_Conditions : My_Modules.Loop_Move_Stop_Condition_Array;
      Maximum_Travel  : Length;
      Extra_Data      : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time     : Time := 0.0 * s)
      return Position_Offset;

   overriding
   function Flush_Motor_Loop_Move
     (This           : Recording_Planner;
      Motor          : Motor_Name;
      Stop_Condition : My_Modules.Loop_Move_Stop_Condition;
      Maximum_Travel : Length;
      Extra_Data     : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time    : Time := 0.0 * s)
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
       elsif Extra_Data in Homing_Estimate_Event
       then Estimate_Event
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
     (This            : Recording_Planner;
      Stop_Conditions : My_Modules.Loop_Move_Stop_Condition_Array;
      Maximum_Travel  : Length;
      Extra_Data      : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Settle_Time     : Time := 0.0 * s)
      return Position_Offset
   is
   begin
      if (for some Condition of Stop_Conditions => not Condition.Watches_Input) then
         raise Program_Error with "Homing always watches a detector.";
      end if;
      This.Data.Operations.Append
        (Operation'(Kind               => Loop_Operation,
          Pos                => This.Data.Pos,
          Event              => Event_Of (Extra_Data),
          Maximum_Travel     => Maximum_Travel,
          Settle_Time        => Settle_Time,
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

   Fast_Travel : constant Length := 111.0 * mm;
   Slow_Travel : constant Length := 222.0 * mm;
   Fast_Settle : constant Time := 13.0 * ms;
   Slow_Settle : constant Time := 17.0 * ms;

   procedure Queue_Passes
     (Data : in out Recording; Method : User_Config_Homing_To_Detector; Initially_Active : Boolean);
   --  Queue the X passes of Method with the default motion settings, a fast setup that may travel Fast_Travel and a
   --  slow setup that may travel Slow_Travel, recording them in Data.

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
         Fast_Setup           =>
           (Stop_Conditions => [others => <>], Maximum_Travel => Fast_Travel, Settle_Time => Fast_Settle),
         Slow_Setup           =>
           (Stop_Conditions => [others => <>], Maximum_Travel => Slow_Travel, Settle_Time => Slow_Settle),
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
      Travel   : Length := 0.0 * mm) return Boolean
   is (Index <= Natural (Data.Operations.Length)
       and then Data.Operations (Index).Kind = Kind
       and then abs (Data.Operations (Index).Pos (X_Axis) - X) < 1.0E-9 * mm
       and then Data.Operations (Index).Event = Event
       and then (Kind /= Corner_Operation or else Data.Operations (Index).Feedrate = Feedrate)
       and then (Kind /= Loop_Operation or else Data.Operations (Index).Maximum_Travel = Travel));
   --  Return whether operation Index of Data is a Kind operation at X with Event, and for a corner at Feedrate, and for
   --  a loop move that may travel Travel.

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
      T.Assert
        (Detector_Settle_Time ((Kind => StallGuard2, StallGuard2_Parameters => (others => <>))) = 20.0 * ms
         and then
           Detector_Settle_Time ((Kind => StallGuard4, StallGuard4_Parameters => (others => <>))) = 20.0 * ms
         and then
           Detector_Settle_Time
             ((Kind => StallGuard4, StallGuard4_Parameters => (Settle_Time => 5.0 * ms, others => <>)))
           = 5.0 * ms
         and then Detector_Settle_Time ((Kind => Input_Switch, Switch => Input_Switch_Name'First)) = 0.0 * s,
         "StallGuard detectors settle for their settle time, 20 ms by default, and input switches not at all");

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
        (Is_Operation (Data, 3, Loop_Operation, -1.0 * mm, Finish_Event, Travel => Fast_Travel),
         "The fast pass is the last pass, so it finishes homing the axis");
      T.Assert (Data.Operations (3).Settle_Time = Fast_Settle, "The pass waits for its detector to settle");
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
        (Is_Operation (Data, 5, Loop_Operation, 1.0 * mm, Finish_Event, Travel => Fast_Travel),
         "The fast pass finishes homing the axis");
      T.Assert (Is_Operation (Data, 6, Resolve_Operation, 0.0 * mm), "The stop of the pass is the home position");
   end Test_StallGuard_Initially_Active;

   procedure Test_StallGuard_Stop_State (T : in out Trendy_Test.Operation'Class) is
      Instance : Module_Instance;
      --  Unused by the StallGuard detectors, which need no configuration to know their stop state.
   begin
      T.Register;

      T.Assert
        (not TMC2240_Drivers_Module.Motor_Hardware (Motor_Name'First).TMC2240_Diag_0_Push_Pull,
         "The test drivers have open-collector, active-low DIAG0 outputs");
      T.Assert
        (Detector_Stop_State (Instance, (Kind => StallGuard2, StallGuard2_Parameters => (others => <>)))
         and then Detector_Stop_State (Instance, (Kind => StallGuard4, StallGuard4_Parameters => (others => <>))),
         "A StallGuard detector stops on True, which the board reports for an asserted DIAG0 in either output mode");
   end Test_StallGuard_Stop_State;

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
        (Is_Operation (Data, 3, Loop_Operation, 1.0 * mm, Loop_Move_Event, Travel => Fast_Travel),
         "The fast pass does not finish homing");
      T.Assert (Data.Operations (3).Settle_Time = Fast_Settle, "The fast pass settles as its setup says");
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
        (Is_Operation (Data, 8, Loop_Operation, 199.0 * mm, Finish_Event, Travel => Slow_Travel),
         "The slow pass uses the slow setup and finishes homing the axis");
      T.Assert (Data.Operations (8).Settle_Time = Slow_Settle, "The slow pass settles as the slow setup says");
      T.Assert (Is_Operation (Data, 9, Resolve_Operation, 200.0 * mm), "The slow pass stops at the home position");
   end Test_Input_Switch_Two_Passes;

   procedure Test_Live_StallGuard_Threshold (T : in out Trendy_Test.Operation'Class) is
      Device    : constant Module := (My_Modules.Module with null record);
      Schemas   : constant Config.Config_Schema_Maps.Map :=
        ["Homing"     => Device.Config_Schema,
         "Kinematics" => Kinematics_Registration.Module'(My_Modules.Module with null record).Config_Schema];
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
         return My_Config_Conversions.Config_Data_To_User_Config (File.Get_Data ("Homing"));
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
         Changed  : User_Config;
      begin
         pragma Warnings (Off, "*modified by call, but value might not be referenced");
         My_Config_Conversions.User_Config_To_Config_Data (Data, Stored);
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

         --  Release builds do not check the threshold's range when it is assigned, which suppressing the check
         --  reproduces here, so the generated writer must reject the value itself. X, which it writes before Y, has a
         --  valid new threshold that must not be written either.
         Changed := Instance.Get_Config;
         Changed.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard4_Parameters.Threshold := 7;
         declare
            pragma Suppress (Range_Check);
         begin
            Changed.Homing.Axes (Y_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard2_Parameters.Threshold :=
              User_Config_Integer'Value ("64");
         end;
         Raised := False;
         begin
            My_Config_Conversions.User_Config_To_Config_Data (Data, Changed);
         exception
            when Constraint_Error =>
               Raised := True;
         end;
         declare
            Written : constant User_Config := My_Config_Conversions.Config_Data_To_User_Config (Data);
         begin
            T.Assert
              (Raised
               and then Written.Homing.Axes (X_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard4_Parameters
                          .Threshold
                        = 100
               and then Written.Homing.Axes (Y_Axis).Homing_Method.Home_To_Detector.Detector.StallGuard2_Parameters
                          .Threshold
                        = -10,
               "The configuration writer rejects a value outside its bounds before it writes any value");
         end;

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
         T.Assert
           (Instance.StallGuard_Setup (X_Axis).Uses_StallGuard
            and then not On_Delta.StallGuard_Setup (X_Axis).Uses_StallGuard,
            "On linear delta no axis homes to a StallGuard detector of its own");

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

   type Axis_Flags is array (Axis_Name) of Boolean;

   type Homing_Planner is new Recording_Planner with record
      Homed    : access Axis_Flags;
      Estimate : Boolean := False;
   end record;
   --  A recording planner which also keeps which axes are homed, for homing beyond the detector passes. Its moves may
   --  require homed axes, and its workspace contains every position used here. It plans an estimate if Estimate.

   overriding
   procedure Add_Corner
     (This          : Homing_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False);

   overriding
   function Axis_Is_Homed (This : Homing_Planner; Axis : Axis_Name) return Boolean
   is (This.Homed (Axis));

   overriding
   procedure Mark_Axis_Homed (This : Homing_Planner; Axis : Axis_Name);

   overriding
   procedure Mark_Axis_Unhomed (This : Homing_Planner; Axis : Axis_Name);

   overriding
   function Get_Last_Kinematic_Parameters (This : Homing_Planner) return Motion_Planner.Kinematic_Parameters
   is ((Bounds =>
          (Kind    => Motion_Planner.Rectangular_Workspace,
           Lower_X => -1000.0 * mm,
           Upper_X => 1000.0 * mm,
           Lower_Y => -1000.0 * mm,
           Upper_Y => 1000.0 * mm,
           Lower_Z => -1000.0 * mm,
           Upper_Z => 1000.0 * mm,
           Lower_E => -1000.0 * mm,
           Upper_E => 1000.0 * mm),
        others => <>));

   overriding
   function Is_Estimate (This : Homing_Planner) return Boolean
   is (This.Estimate);

   overriding
   procedure Add_Corner
     (This          : Homing_Planner;
      Pos           : Position;
      Feedrate      : Velocity;
      Dwell_After   : Time := 0.0 * s;
      Require_Homed : Boolean := True;
      Ignore_Bounds : Boolean := False)
   is
      pragma Unreferenced (Dwell_After, Require_Homed, Ignore_Bounds);
   begin
      This.Data.Operations.Append
        (Operation'(Kind => Corner_Operation, Pos => Pos, Feedrate => Feedrate, others => <>));
      This.Data.Pos := Pos;
   end Add_Corner;

   overriding
   procedure Mark_Axis_Homed (This : Homing_Planner; Axis : Axis_Name) is
   begin
      This.Homed (Axis) := True;
   end Mark_Axis_Homed;

   overriding
   procedure Mark_Axis_Unhomed (This : Homing_Planner; Axis : Axis_Name) is
   begin
      This.Homed (Axis) := False;
   end Mark_Axis_Unhomed;

   protected body Cartesian_Kinematics is
      procedure Start
        (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class) is null;

      function Get_Default_Motion_Planner_Configuration return Kinematics_Module.Motion_Planner_Configuration
      is ((others => <>));

      function Axis_Is_Motor_Separable (Axis : Axis_Name with Unreferenced) return Boolean
      is (True);

      function Motor_Affects_Axis (Motor : Motor_Name; Axis : Axis_Name) return Boolean
      is (Drives_X and then Motor = Motor_Name'First and then Axis = X_Axis);

      function Get_Homing_Configuration return Kinematics_Module.Kinematics_Homing_Configuration
      is ((Kind => Kinematics_Module.Non_Delta_Kinematics));
   end Cartesian_Kinematics;

   procedure Test_Prerequisites_Only (T : in out Trendy_Test.Operation'Class) is
      Stored         : aliased Recording;
      Homed          : aliased Axis_Flags := [X_Axis | Y_Axis | E_Axis => True, Z_Axis => False];
      Planner        : constant Homing_Planner :=
        (Data => Stored'Unchecked_Access, Homed => Homed'Unchecked_Access, Estimate => False);
      Homing_Config  : User_Config := (others => <>);
      Kinematics_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Homing_Ref     : My_Modules.Module_Instance_Shared_Pointers.Ref;

      function New_Homing return My_Modules.Module_Instance_Parent'Class;
      --  Return a homing instance with Homing_Config and the kinematics of Kinematics_Ref.

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class;

      function New_Homing return My_Modules.Module_Instance_Parent'Class is
         Null_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         Data     : Config.Config_Data;
      begin
         return Result : Module_Instance do
            Result.Initialize (Homing_Config, Data, Null_Ref, Kinematics_Ref, Null_Ref, Linear_Delta_In => False);
         end return;
      end New_Homing;

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Cartesian_Kinematics;
      end New_Kinematics;
   begin
      T.Register;

      --  X homes to a detector once Y is homed and Z is at 10 mm. Y is homed already, and Z homes by setting 5 mm.
      Homing_Config.Homing.Axes (X_Axis).Homing_Method :=
        (Kind             => Home_To_Detector,
         Home_To_Detector =>
           (Detector => (Kind => StallGuard2, StallGuard2_Parameters => (others => <>)), others => <>));
      Homing_Config.Homing.Axes (X_Axis).Prerequisites (Y_Axis) := (Kind => Must_Be_Homed);
      Homing_Config.Homing.Axes (X_Axis).Prerequisites (Z_Axis) :=
        (Kind => Must_Be_At_Position, Must_Be_At_Position => (Position => 10.0 * mm));
      Homing_Config.Homing.Axes (Y_Axis).Homing_Method := (Kind => Set_To_Value, Set_To_Value => (others => <>));
      Homing_Config.Homing.Axes (Z_Axis).Homing_Method :=
        (Kind => Set_To_Value, Set_To_Value => (Position => 5.0 * mm));
      Homing_Config.Homing.Axes (Z_Axis).Move_To_After := 5.0 * mm;

      Kinematics_Ref.Set (New_Kinematics'Access);
      Homing_Ref.Set (New_Homing'Access);

      Stored.Pos := [X_Axis => 20.0 * mm, Y_Axis => 7.0 * mm, others => 0.0 * mm];
      Home_Prerequisites (Homing_Ref, Planner, X_Axis);

      T.Assert (Natural (Stored.Operations.Length) = 3, "Only the prerequisites are homed and positioned");
      T.Assert
        (Stored.Operations (1).Kind = Reset_Operation
         and then Stored.Operations (1).Pos (Z_Axis) = 5.0 * mm
         and then Stored.Operations (1).Event = Finish_Event,
         "The unhomed Z prerequisite is homed first");
      T.Assert
        (Stored.Operations (2).Kind = Corner_Operation
         and then Stored.Operations (2).Pos (Z_Axis) = 10.0 * mm
         and then Stored.Operations (2).Pos (X_Axis) = 20.0 * mm
         and then Stored.Operations (2).Feedrate = Defaults.Slow_Approach_Velocity,
         "Z then moves to its prerequisite position at its slow approach velocity");
      T.Assert (Stored.Operations (3).Kind = Flush_Operation, "The prerequisite move is flushed");
      T.Assert
        (Homed = [X_Axis | Y_Axis | Z_Axis | E_Axis => True] and then Stored.Pos (X_Axis) = 20.0 * mm,
         "X itself is neither homed again nor moved");
   end Test_Prerequisites_Only;

   procedure Test_Prerequisite_Positions_Kept (T : in out Trendy_Test.Operation'Class) is
      Stored         : aliased Recording;
      Homed          : aliased Axis_Flags := [E_Axis => True, others => False];
      Planner        : constant Homing_Planner :=
        (Data => Stored'Unchecked_Access, Homed => Homed'Unchecked_Access, Estimate => False);
      Homing_Config  : User_Config := (others => <>);
      Kinematics_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Homing_Ref     : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Resets         : Operation_Vectors.Vector;

      function New_Homing return My_Modules.Module_Instance_Parent'Class;
      --  Return a homing instance with Homing_Config and the kinematics of Kinematics_Ref.

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class;

      function New_Homing return My_Modules.Module_Instance_Parent'Class is
         Null_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         Data     : Config.Config_Data;
      begin
         return Result : Module_Instance do
            Result.Initialize (Homing_Config, Data, Null_Ref, Kinematics_Ref, Null_Ref, Linear_Delta_In => False);
         end return;
      end New_Homing;

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Cartesian_Kinematics;
      end New_Kinematics;
   begin
      T.Register;

      --  Z homes with X and Y at 100 mm, but Y, which is homed after X, homes with X at 0 mm. Every axis homes by
      --  setting a value, and X then moves to 50 mm.
      Homing_Config.Homing.Axes (X_Axis).Homing_Method := (Kind => Set_To_Value, Set_To_Value => (others => <>));
      Homing_Config.Homing.Axes (X_Axis).Move_To_After := 50.0 * mm;
      Homing_Config.Homing.Axes (Y_Axis).Homing_Method := (Kind => Set_To_Value, Set_To_Value => (others => <>));
      Homing_Config.Homing.Axes (Y_Axis).Prerequisites (X_Axis) :=
        (Kind => Must_Be_At_Position, Must_Be_At_Position => (Position => 0.0 * mm));
      Homing_Config.Homing.Axes (Z_Axis).Homing_Method :=
        (Kind => Set_To_Value, Set_To_Value => (Position => 5.0 * mm));
      Homing_Config.Homing.Axes (Z_Axis).Move_To_After := 5.0 * mm;
      Homing_Config.Homing.Axes (Z_Axis).Prerequisites (X_Axis) :=
        (Kind => Must_Be_At_Position, Must_Be_At_Position => (Position => 100.0 * mm));
      Homing_Config.Homing.Axes (Z_Axis).Prerequisites (Y_Axis) :=
        (Kind => Must_Be_At_Position, Must_Be_At_Position => (Position => 100.0 * mm));

      Kinematics_Ref.Set (New_Kinematics'Access);
      Homing_Ref.Set (New_Homing'Access);

      Stored.Pos := [X_Axis => 20.0 * mm, Y_Axis => 7.0 * mm, others => 0.0 * mm];
      Home_Axes (Homing_Ref, Planner, X => False, Y => False, Z => True);

      for Op of Stored.Operations loop
         if Op.Kind = Reset_Operation then
            Resets.Append (Op);
         end if;
      end loop;

      T.Assert (Natural (Resets.Length) = 3, "X, Y and Z are each homed once");
      T.Assert
        (Resets (1).Pos (X_Axis) = 0.0 * mm and then Resets (1).Event = Finish_Event, "X is homed first");
      T.Assert
        (Resets (2).Pos (Y_Axis) = 0.0 * mm
         and then Resets (2).Pos (X_Axis) = 0.0 * mm
         and then Resets (2).Event = Finish_Event,
         "Y is homed next, with X at the position that Y requires");
      T.Assert
        (Resets (3).Pos (Z_Axis) = 5.0 * mm
         and then Resets (3).Pos (X_Axis) = 100.0 * mm
         and then Resets (3).Pos (Y_Axis) = 100.0 * mm
         and then Resets (3).Event = Finish_Event,
         "Z is homed last, with X and Y at the positions that Z requires, although Y required X elsewhere");
      T.Assert (Homed = Axis_Flags'[others => True], "Every axis is homed");
   end Test_Prerequisite_Positions_Kept;

   procedure Test_Estimate_Queues_No_Passes (T : in out Trendy_Test.Operation'Class) is
      Stored         : aliased Recording;
      Homed          : aliased Axis_Flags := [others => True];
      Planner        : constant Homing_Planner :=
        (Data => Stored'Unchecked_Access, Homed => Homed'Unchecked_Access, Estimate => True);
      Homing_Config  : User_Config := (others => <>);
      Kinematics_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Homing_Ref     : My_Modules.Module_Instance_Shared_Pointers.Ref;

      function New_Homing return My_Modules.Module_Instance_Parent'Class;
      --  Return a homing instance with Homing_Config and the kinematics of Kinematics_Ref.

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class;

      function New_Homing return My_Modules.Module_Instance_Parent'Class is
         Null_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
           My_Modules.Module_Instance_Shared_Pointers.Null_Ref;
         Data     : Config.Config_Data;
      begin
         return Result : Module_Instance do
            Result.Initialize (Homing_Config, Data, Null_Ref, Kinematics_Ref, Null_Ref, Linear_Delta_In => False);
         end return;
      end New_Homing;

      function New_Kinematics return My_Modules.Module_Instance_Parent'Class is
      begin
         return Result : Cartesian_Kinematics (Drives_X => True);
      end New_Kinematics;
   begin
      T.Register;

      Homing_Config.Homing.Axes (X_Axis).Homing_Method :=
        (Kind             => Home_To_Detector,
         Home_To_Detector =>
           (Detector                       =>
              (Kind => StallGuard2, StallGuard2_Parameters => (Motor => Motor_Name'First, others => <>)),
            Move_Towards_Negative_Infinity => True,
            Home_Position                  => 3.0 * mm));
      Homing_Config.Homing.Axes (X_Axis).Move_To_After := 5.0 * mm;

      Kinematics_Ref.Set (New_Kinematics'Access);
      Homing_Ref.Set (New_Homing'Access);

      Stored.Pos := [X_Axis => 20.0 * mm, others => 0.0 * mm];
      Home_Axes (Homing_Ref, Planner, X => True, Y => False, Z => False);

      T.Assert (Natural (Stored.Operations.Length) = 3, "An estimate queues no detector passes");
      T.Assert
        (Is_Operation (Stored, 1, Reset_Operation, 3.0 * mm, Estimate_Event),
         "The axis is taken straight to its home position at the estimate's homing block end");
      T.Assert
        (Is_Operation (Stored, 2, Corner_Operation, 5.0 * mm, Feedrate => Defaults.Slow_Approach_Velocity)
         and then Stored.Operations (3).Kind = Flush_Operation,
         "The axis then moves to its position after homing as on the machine");
      T.Assert (Homed (X_Axis), "The axis is homed");
      T.Assert
        (Describe_Block_End (Homing_Estimate_Event'(null record))
         = (Reason => "Homing", Unknown_Duration => True, others => <>),
         "The estimate's homing block end takes an unknown time");
   end Test_Estimate_Queues_No_Passes;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_StallGuard_Single_Pass'Unrestricted_Access,
          Test_StallGuard_Initially_Active'Unrestricted_Access,
          Test_StallGuard_Stop_State'Unrestricted_Access,
          Test_Input_Switch_Two_Passes'Unrestricted_Access,
          Test_Live_StallGuard_Threshold'Unrestricted_Access,
          Test_Prerequisites_Only'Unrestricted_Access,
          Test_Prerequisite_Positions_Kept'Unrestricted_Access,
          Test_Estimate_Queues_No_Passes'Unrestricted_Access]);

end Prunt.Default_Modules.Homing.Registration.Test;
