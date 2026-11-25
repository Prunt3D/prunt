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
with Prunt.JSON;
with Prunt.Motion_Planner;
with Prunt.Worker_Release_Test_Support;

package body Prunt.Default_Modules.Input_Shapers.Test is

   use type Prunt.Input_Shapers.Zero_Vibration_Deriviatives_Count;

   procedure Test_Runtime_Kind_Change_Persists (T : in out Trendy_Test.Operation'Class);

   procedure Test_Runtime_Kind_Change_Persists (T : in out Trendy_Test.Operation'Class) is
      Device    : constant Module := (My_Modules.Module with null record);
      File_Name : constant String := Next_Test_Filename;

      procedure Apply_And_Save (Updates : Input_Shaping_Update_Maps.Map);
      --  Apply Updates as M493 does, then save as M500 does.

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      procedure Apply_And_Save (Updates : Input_Shaping_Update_Maps.Map) is
         File : constant Config.Config_File := Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema]);
      begin
         declare
            Data     : Config.Config_Data := File.Get_Data ("Input_Shapers");
            Instance : Module_Instance;
         begin
            Instance.Initialize (Config_Data_To_User_Config (Data), Data, [others => True]);
            Instance.Apply_Runtime_Config (Updates);

            for Update in Updates.Iterate loop
               T.Assert
                 (Config_Data_To_User_Config (Data).Input_Shaping (Input_Shaping_Update_Maps.Key (Update)).Kind
                  = Input_Shaping_Update_Maps.Element (Update).Kind,
                  "the live configuration selects the new kind");
            end loop;

            Config.Save (Data);
         end;
      end Apply_And_Save;

      function Saved_Config return User_Config is
         File : constant Config.Config_File := Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema]);
      begin
         declare
            Data : constant Config.Config_Data := File.Get_Data ("Input_Shapers");
         begin
            return Config_Data_To_User_Config (Data);
         end;
      end Saved_Config;

      Saved : User_Config;
   begin
      T.Register;

      Saved := Saved_Config;
      T.Assert (Saved.Input_Shaping (X_Axis).Kind = No_Shaper and then Saved.Input_Shaping (E_Axis).Kind = No_Shaper);

      Apply_And_Save
        ([X_Axis =>
            Parse_Axial_Shaper_Config
              ("{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
               & " ""Number_Of_Derivatives"": 1}"),
          E_Axis =>
            Parse_Axial_Shaper_Config
              ("{""Kind"": ""Pressure_Advance"", ""Pressure_Advance_Time"": 0.03125,"
               & " ""Pressure_Advance_Smooth_Time"": 0.0625, ""Smooth_Added_Part_Only"": false,"
               & " ""Smoothing_Levels"": 3}")]);

      Saved := Saved_Config;
      T.Assert (Saved.Input_Shaping (X_Axis).Kind = ZV, "a saved switch to a shaper survives a restart");
      T.Assert
        (Saved.Input_Shaping (X_Axis).ZV.Shaper_Frequency = 40.0 * hertz
         and then Saved.Input_Shaping (X_Axis).ZV.Number_Of_Derivatives = 1);
      T.Assert
        (Saved.Input_Shaping (E_Axis).Kind = Pressure_Advance,
         "a saved switch to pressure advance survives a restart");
      T.Assert
        (Saved.Input_Shaping (E_Axis).Pressure_Advance.Pressure_Advance_Time = 0.03125 * s
         and then Saved.Input_Shaping (E_Axis).Pressure_Advance.Pressure_Advance_Smooth_Time = 0.0625 * s
         and then Saved.Input_Shaping (E_Axis).Pressure_Advance.Smoothing_Levels = 3);
      T.Assert (Saved.Input_Shaping (Y_Axis).Kind = No_Shaper, "axes without updates keep their saved kind");

      Apply_And_Save ([X_Axis => Parse_Axial_Shaper_Config ("{""Kind"": ""No_Shaper""}")]);

      Saved := Saved_Config;
      T.Assert (Saved.Input_Shaping (X_Axis).Kind = No_Shaper, "a saved switch to No_Shaper survives a restart");
      T.Assert (Saved.Input_Shaping (E_Axis).Kind = Pressure_Advance);
   end Test_Runtime_Kind_Change_Persists;

   type Shaper_Planner is new Worker_Release_Test_Support.Unused_Planner with null record;
   --  A planner whose kinematic parameters have the default shapers. It discards the updates which M493 queues.

   overriding
   function Get_Last_Kinematic_Parameters (This : Shaper_Planner) return Motion_Planner.Kinematic_Parameters
   is ((others => <>));

   procedure Test_Runtime_Changes_With_Overrides (T : in out Trendy_Test.Operation'Class);

   procedure Test_Runtime_Changes_With_Overrides (T : in out Trendy_Test.Operation'Class) is
      Device    : constant Module := (My_Modules.Module with null record);
      File_Name : constant String := Next_Test_Filename;
      Overrides : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Input_Shapers",
          Path  => ["Input_Shaping", "E_AXIS", "Kind", "Selected"],
          Value => JSON.Create (Virtual_String'("No_Shaper"))),
         (Owner => "Input_Shapers",
          Path  => ["Input_Shaping", "Z_AXIS", "Kind", "Children", "ZV", "ZV", "Shaper_Frequency"],
          Value => JSON.Create (Long_Float'(50.0)))];
      Planner   : constant Shaper_Planner := (null record);
      Unshaped  : constant Gcode_Optional_String := (Present => True, Value => "{""Kind"": ""No_Shaper""}");
      Shaped    : constant Gcode_Optional_String :=
        (Present => True,
         Value   =>
           "{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
           & " ""Number_Of_Derivatives"": 1}");
      Absent    : constant Gcode_Optional_String := (Present => False);

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      function Saved_Config return User_Config is
         File : constant Config.Config_File :=
           Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema], Overrides);
      begin
         declare
            Data : constant Config.Config_Data := File.Get_Data ("Input_Shapers");
         begin
            return Config_Data_To_User_Config (Data);
         end;
      end Saved_Config;

      Saved : User_Config;
   begin
      T.Register;

      declare
         File   : constant Config.Config_File :=
           Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema], Overrides);
         Output : Virtual_String;
         Errors : Config.Config_Error_Vectors.Vector;
      begin
         --  Saved from the web interface without a reload, so only the stored configuration changes.
         File.Apply_Untrusted_Patch
           ("{""Prunt config version"": 1, ""Config"": {""Input_Shapers"": {""Version"": 1, ""Config"":"
            & " {""Input_Shaping"": {""Y_AXIS"": {""Kind"": {""Selected"": ""ZV""}}}}}}}",
            Output,
            Errors);
         T.Assert (Errors.Is_Empty, "the Y shaper patch is accepted");

         declare
            Data : Config.Config_Data := File.Get_Data ("Input_Shapers");

            function Create_Instance return My_Modules.Module_Instance_Parent'Class;

            function Create_Instance return My_Modules.Module_Instance_Parent'Class is
            begin
               return Instance : Module_Instance do
                  Instance.Initialize (Config_Data_To_User_Config (Data), Data, [others => True]);
               end return;
            end Create_Instance;

            Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
         begin
            Instance_Ref.Set (Create_Instance'Access);

            begin
               Configure_Input_Shaping (Instance_Ref, Planner, "Prunt", Absent, Absent, Absent, Unshaped);
               T.Assert (False, "M493 should reject a change to an overridden shaper");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;

            --  The Z override fixes only the ZV frequency, so M493 may select another kind but not ZV.
            Configure_Input_Shaping (Instance_Ref, Planner, "Prunt", Absent, Absent, Unshaped, Absent);
            begin
               Configure_Input_Shaping (Instance_Ref, Planner, "Prunt", Absent, Absent, Shaped, Absent);
               T.Assert (False, "M493 should reject a change which stores an overridden setting");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;

            --  The E override and the patched Y shaper must not stop an X change from being applied and saved.
            Module_Instance (Instance_Ref.Get.Element.all).Apply_Runtime_Config
              ([X_Axis =>
                  Parse_Axial_Shaper_Config
                    ("{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
                     & " ""Number_Of_Derivatives"": 1}")]);
            Config.Save (Data);
         end;
      end;

      Saved := Saved_Config;
      T.Assert (Saved.Input_Shaping (X_Axis).Kind = ZV, "a saved runtime change survives a restart");
      T.Assert
        (Saved.Input_Shaping (Y_Axis).Kind = ZV,
         "saving a runtime change keeps a shaper patched into the stored configuration");
      T.Assert (Saved.Input_Shaping (E_Axis).Kind = No_Shaper, "the override keeps its value");
   end Test_Runtime_Changes_With_Overrides;

   procedure Test_Non_Object_Payloads_Are_Rejected (T : in out Trendy_Test.Operation'Class);

   procedure Test_Non_Object_Payloads_Are_Rejected (T : in out Trendy_Test.Operation'Class) is
      type Payload_Array is array (Positive range <>) of Virtual_String;

      Device   : constant Module := (My_Modules.Module with null record);
      Planner  : constant Shaper_Planner := (null record);
      Absent   : constant Gcode_Optional_String := (Present => False);
      Payloads : constant Payload_Array :=
        ["[]", "[{""Kind"": ""No_Shaper""}]", "5", "0.02", "null", "true", """No_Shaper"""];
      --  Read accepts each of these, but none is an object.
   begin
      T.Register;

      declare
         File : constant Config.Config_File :=
           Config.Create (Next_Test_Filename, ["Input_Shapers" => Device.Config_Schema]);
         Data : constant Config.Config_Data := File.Get_Data ("Input_Shapers");

         function Create_Instance return My_Modules.Module_Instance_Parent'Class;

         function Create_Instance return My_Modules.Module_Instance_Parent'Class is
         begin
            return Instance : Module_Instance do
               Instance.Initialize (Config_Data_To_User_Config (Data), Data, [others => True]);
            end return;
         end Create_Instance;

         Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      begin
         Instance_Ref.Set (Create_Instance'Access);

         for Payload of Payloads loop
            for Axis in Axis_Name loop
               declare
                  Value : constant Gcode_Optional_String := (Present => True, Value => Payload);
               begin
                  Configure_Input_Shaping
                    (Instance_Ref,
                     Planner,
                     "Prunt",
                     (if Axis = X_Axis then Value else Absent),
                     (if Axis = Y_Axis then Value else Absent),
                     (if Axis = Z_Axis then Value else Absent),
                     (if Axis = E_Axis then Value else Absent));
                  T.Assert (False, "M493 should reject a non-object payload");
               exception
                  when Error : Gcode_Bad_Inputs_Error =>
                     T.Assert
                       (Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), "must be an object") > 0,
                        "the error says that the payload must be an object");
               end;
            end loop;
         end loop;
      end;
   end Test_Non_Object_Payloads_Are_Rejected;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Runtime_Kind_Change_Persists'Unrestricted_Access,
          Test_Runtime_Changes_With_Overrides'Unrestricted_Access,
          Test_Non_Object_Payloads_Are_Rejected'Unrestricted_Access]);

end Prunt.Default_Modules.Input_Shapers.Test;
