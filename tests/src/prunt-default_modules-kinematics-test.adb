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

with Trendy_Test; use Trendy_Test;
with Prunt.JSON;
with Prunt.Motion_Planner;
with Prunt.Worker_Release_Test_Support;
with VSS.Strings.Conversions;

package body Prunt.Default_Modules.Kinematics.Test is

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
      Expect_Rejection ("Invalid JSON", X => Invalid_JSON);
      T.Assert (Limits = Motion_Planner.No_Motion_Limits, "Rejected arguments change nothing");
   end Test_Updated_Move_Limits;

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
   is ((others => <>));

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
            return Config_Data_To_User_Config (Data);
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
            Instance.Initialize (Config_Data_To_User_Config (Data), Data, No_Ref);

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
              (Config_Data_To_User_Config (Data).Kinematics.Axial_Velocity_Limits (X_Axis) = 100.0 * mm / s,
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

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Updated_Move_Limits'Unrestricted_Access, Test_Runtime_Limits_With_Overrides'Unrestricted_Access]);

end Prunt.Default_Modules.Kinematics.Test;
