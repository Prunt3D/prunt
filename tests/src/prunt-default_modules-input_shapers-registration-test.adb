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

with Ada.Containers.Indefinite_Holders;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Prunt.JSON;
with Prunt.Motion_Planner;
with Prunt.Worker_Release_Test_Support;

with Prunt.Default_Modules.Input_Shapers.Config_Paths;

package body Prunt.Default_Modules.Input_Shapers.Registration.Test is


   use type Prunt.Input_Shapers.Zero_Vibration_Deriviatives_Count;
   use type Prunt.Input_Shapers.Extra_Insensitive_Humps_Count;

   package Test_Config_Paths is new Config_Paths;

   function Whole_Axes (Updates : Input_Shaping_Update_Maps.Map) return Config.Config_Data_Path_Vectors.Vector;
   --  Return the configuration path of each axis which Updates changes, which M493 records.

   function Whole_Axes (Updates : Input_Shaping_Update_Maps.Map) return Config.Config_Data_Path_Vectors.Vector is
   begin
      return Result : Config.Config_Data_Path_Vectors.Vector do
         for Update in Updates.Iterate loop
            Result.Append (Test_Config_Paths.Root.Input_Shaping (Input_Shaping_Update_Maps.Key (Update)).Path.Path);
         end loop;
      end return;
   end Whole_Axes;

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
            Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, [others => True]);
            Instance.Apply_Runtime_Config (Updates, Whole_Axes (Updates));

            for Update in Updates.Iterate loop
               T.Assert
                 (My_Config_Conversions.Config_Data_To_User_Config (Data)
                    .Input_Shaping (Input_Shaping_Update_Maps.Key (Update))
                    .Kind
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
            return My_Config_Conversions.Config_Data_To_User_Config (Data);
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
          Y_Axis =>
            Parse_Axial_Shaper_Config
              ("{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 52.5, ""Damping_Ratio"": 0.125}"),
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
      T.Assert (Saved.Input_Shaping (Y_Axis).Kind = MZV, "a saved switch to MZV survives a restart");
      T.Assert
        (Saved.Input_Shaping (Y_Axis).MZV.Shaper_Frequency = 52.5 * hertz
         and then Saved.Input_Shaping (Y_Axis).MZV.Damping_Ratio = 0.125);
      T.Assert
        (Saved.Input_Shaping (E_Axis).Kind = Pressure_Advance,
         "a saved switch to pressure advance survives a restart");
      T.Assert
        (Saved.Input_Shaping (E_Axis).Pressure_Advance.Pressure_Advance_Time = 0.03125 * s
         and then Saved.Input_Shaping (E_Axis).Pressure_Advance.Pressure_Advance_Smooth_Time = 0.0625 * s
         and then Saved.Input_Shaping (E_Axis).Pressure_Advance.Smoothing_Levels = 3);
      T.Assert (Saved.Input_Shaping (Z_Axis).Kind = No_Shaper, "axes without updates keep their saved kind");

      Apply_And_Save
        ([X_Axis => Parse_Axial_Shaper_Config ("{""Kind"": ""No_Shaper""}"),
          Y_Axis =>
            Parse_Axial_Shaper_Config
              ("{""Kind"": ""Two_Mode"", ""First_Mode"": {""Kind"": ""Modified_Zero_Vibration"","
               & " ""Shaper_Frequency"": 42.5, ""Damping_Ratio"": 0.125}, ""Second_Mode"": {""Kind"":"
               & " ""Extra_Insensitive"", ""Shaper_Frequency"": 77.5, ""Damping_Ratio"": 0.0625,"
               & " ""Residual_Vibration_Level"": 0.25, ""Number_Of_Humps"": 2}}")]);

      Saved := Saved_Config;
      T.Assert (Saved.Input_Shaping (X_Axis).Kind = No_Shaper, "a saved switch to No_Shaper survives a restart");
      T.Assert (Saved.Input_Shaping (Y_Axis).Kind = Two_Mode, "a saved switch to two modes survives a restart");
      T.Assert
        (Saved.Input_Shaping (Y_Axis).Two_Mode.First_Mode.Kind = MZV
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.First_Mode.MZV.Shaper_Frequency = 42.5 * hertz
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.First_Mode.MZV.Damping_Ratio = 0.125,
         "the first mode survives a restart");
      T.Assert
        (Saved.Input_Shaping (Y_Axis).Two_Mode.Second_Mode.Kind = EI
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.Second_Mode.EI.Shaper_Frequency = 77.5 * hertz
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.Second_Mode.EI.Damping_Ratio = 0.0625
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.Second_Mode.EI.Residual_Vibration_Level = 0.25
         and then Saved.Input_Shaping (Y_Axis).Two_Mode.Second_Mode.EI.Number_Of_Humps = 2,
         "the second mode survives a restart");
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
          Value => JSON.Create (Long_Float'(50.0))),
         (Owner => "Input_Shapers",
          Path  =>
            ["Input_Shaping",
             "Z_AXIS",
             "Kind",
             "Children",
             "Two_Mode",
             "Two_Mode",
             "First_Mode",
             "Kind",
             "Children",
             "MZV",
             "MZV",
             "Shaper_Frequency"],
          Value => JSON.Create (Long_Float'(60.0)))];
      Planner   : constant Shaper_Planner := (null record);
      Unshaped  : constant Gcode_Optional_String := (Present => True, Value => "{""Kind"": ""No_Shaper""}");
      Shaped    : constant Gcode_Optional_String :=
        (Present => True,
         Value   =>
           "{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
           & " ""Number_Of_Derivatives"": 1}");
      Absent    : constant Gcode_Optional_String := (Present => False);

      function Two_Mode_Payload (First_Kind : String; Second_Kind : String) return Gcode_Optional_String;
      --  Return a two-mode payload with modes of First_Kind and Second_Kind, each "Zero_Vibration" or
      --  "Modified_Zero_Vibration".

      function Two_Mode_Payload (First_Kind : String; Second_Kind : String) return Gcode_Optional_String is
         function Mode (Kind : String) return String
         is ("{""Kind"": """
             & Kind
             & """, ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1"
             & (if Kind = "Zero_Vibration" then ", ""Number_Of_Derivatives"": 0}" else "}"));
      begin
         return
           (Present => True,
            Value   =>
              +("{""Kind"": ""Two_Mode"", ""First_Mode"": "
                & Mode (First_Kind)
                & ", ""Second_Mode"": "
                & Mode (Second_Kind)
                & "}"));
      end Two_Mode_Payload;

      function Saved_Config return User_Config;
      --  Reopen the configuration file and read it back, as a restart does.

      function Saved_Config return User_Config is
         File : constant Config.Config_File :=
           Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema], Overrides);
      begin
         declare
            Data : constant Config.Config_Data := File.Get_Data ("Input_Shapers");
         begin
            return My_Config_Conversions.Config_Data_To_User_Config (Data);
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
                  Instance.Initialize
                    (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, [others => True]);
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

            --  The other Z override fixes the frequency of an MZV first mode, which neither a ZV first mode, the ZV
            --  frequency of a single shaper nor an MZV second mode stores.
            Configure_Input_Shaping
              (Instance_Ref,
               Planner,
               "Prunt",
               Absent,
               Absent,
               Two_Mode_Payload ("Zero_Vibration", "Zero_Vibration"),
               Absent);
            Configure_Input_Shaping
              (Instance_Ref,
               Planner,
               "Prunt",
               Absent,
               Absent,
               Two_Mode_Payload ("Zero_Vibration", "Modified_Zero_Vibration"),
               Absent);
            begin
               Configure_Input_Shaping
                 (Instance_Ref,
                  Planner,
                  "Prunt",
                  Absent,
                  Absent,
                  Two_Mode_Payload ("Modified_Zero_Vibration", "Zero_Vibration"),
                  Absent);
               T.Assert (False, "M493 should reject a two-mode change which stores an overridden setting");
            exception
               when Gcode_Bad_Inputs_Error =>
                  null;
            end;

            --  The E override and the patched Y shaper must not stop an X change from being applied and saved.
            declare
               Updates : constant Input_Shaping_Update_Maps.Map :=
                 [X_Axis =>
                    Parse_Axial_Shaper_Config
                      ("{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
                       & " ""Number_Of_Derivatives"": 1}")];
            begin
               Module_Instance (Instance_Ref.Get.Element.all).Apply_Runtime_Config (Updates, Whole_Axes (Updates));
            end;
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
               Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, [others => True]);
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

   procedure Test_Low_Frequencies_Are_Rejected (T : in out Trendy_Test.Operation'Class);

   procedure Test_Low_Frequencies_Are_Rejected (T : in out Trendy_Test.Operation'Class) is
      --  With the 50 us interpolation interval which tests.adb gives this module, a ZV shaper with a damping ratio of
      --  0.1 needs more than 2**20 samples of delay below 0.009584788 Hz, an MZV shaper below 0.01437718 Hz, and a
      --  3HEI shaper below 0.03833915 Hz.

      use type Config.Config_Path;

      Device      : constant Module := (My_Modules.Module with null record);
      Planner     : constant Shaper_Planner := (null record);
      Absent      : constant Gcode_Optional_String := (Present => False);
      EI_Payload  : constant Virtual_String :=
        "{""Kind"": ""Extra_Insensitive"", ""Shaper_Frequency"": 1.0E-10, ""Damping_Ratio"": 0.1,"
        & " ""Residual_Vibration_Level"": 0.05, ""Number_Of_Humps"": 3}";
      MZV_Payload : constant Virtual_String :=
        "{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 0.01437, ""Damping_Ratio"": 0.1}";

      function ZV_Payload (Frequency_Image : String; Damping_Image : String := "0.1") return Virtual_String
      is (+("{""Kind"": ""Zero_Vibration"", ""Shaper_Frequency"": "
            & Frequency_Image
            & ", ""Damping_Ratio"": "
            & Damping_Image
            & ", ""Number_Of_Derivatives"": 0}"));

      Config_Errors : Natural := 0;

      procedure Check_Config_Error (Path : Config.Config_Path; Message : Virtual_String);
      --  Check an error which Report_Config_Errors reports.

      procedure Check_Config_Error (Path : Config.Config_Path; Message : Virtual_String) is
      begin
         Config_Errors := Config_Errors + 1;
         T.Assert
           (Path = Test_Config_Paths.Root.Input_Shaping (X_Axis).ZV.Shaper_Frequency
            or else Path = Test_Config_Paths.Root.Input_Shaping (Y_Axis).EI.Shaper_Frequency
            or else Path = Test_Config_Paths.Root.Input_Shaping (Z_Axis).MZV.Shaper_Frequency
            or else Path = Test_Config_Paths.Root.Input_Shaping (E_Axis).Two_Mode.First_Mode.ZV.Shaper_Frequency
            or else Path = Test_Config_Paths.Root.Input_Shaping (E_Axis).Two_Mode.Second_Mode.EI.Shaper_Frequency,
            "the error is reported at a frequency which is too low");
         T.Assert
           (Ada.Strings.Fixed.Index (Conversions.To_UTF_8_String (Message), "must be at least") > 0,
            "the error states the minimum frequency");
      end Check_Config_Error;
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
               Instance.Initialize (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, [others => True]);
            end return;
         end Create_Instance;

         Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;

         procedure Check_M493 (Payload : Virtual_String; Expected_Error : String);
         --  Check that M493 accepts Payload as the X shaper if Expected_Error is empty, and otherwise that it rejects
         --  it with a message containing Expected_Error.

         function M493_Error (Payload : Virtual_String) return String;
         --  Return the message with which M493 rejects Payload as the X shaper, or "" if it accepts it.

         function M493_Error (Payload : Virtual_String) return String is
         begin
            Configure_Input_Shaping
              (Instance_Ref, Planner, "Prunt", (Present => True, Value => Payload), Absent, Absent, Absent);
            return "";
         exception
            when Error : Gcode_Bad_Inputs_Error =>
               return Ada.Exceptions.Exception_Message (Error);
         end M493_Error;

         procedure Check_M493 (Payload : Virtual_String; Expected_Error : String) is
         begin
            Configure_Input_Shaping
              (Instance_Ref, Planner, "Prunt", (Present => True, Value => Payload), Absent, Absent, Absent);
            T.Assert (Expected_Error = "", "M493 should reject " & Conversions.To_UTF_8_String (Payload));
         exception
            when Error : Gcode_Bad_Inputs_Error =>
               --  The error comes before the payload, as long failure messages are cut short.
               T.Assert
                 (Expected_Error /= ""
                  and then Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), Expected_Error) > 0,
                  "unexpected error """
                  & Ada.Exceptions.Exception_Message (Error)
                  & """ for "
                  & Conversions.To_UTF_8_String (Payload));
         end Check_M493;
      begin
         Instance_Ref.Set (Create_Instance'Access);

         Check_M493
           (ZV_Payload ("1.0E-10"), "must be at least 0.009585 Hz with this damping ratio and number of derivatives");
         Check_M493 (EI_Payload, "must be at least 0.03834 Hz with this damping ratio and number of humps");
         Check_M493 (MZV_Payload, "must be at least 0.01438 Hz with this damping ratio, as a lower frequency");
         Check_M493
           ("{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 0.01438, ""Damping_Ratio"": 0.1}", "");

         --  Each mode of a two-mode shaper gets half of the delay buffer, so its minimum frequency doubles.
         Check_M493
           (+("{""Kind"": ""Two_Mode"", ""First_Mode"": "
              & Conversions.To_UTF_8_String (ZV_Payload ("0.009585"))
              & ", ""Second_Mode"": "
              & Conversions.To_UTF_8_String (ZV_Payload ("40.0"))
              & "}"),
            "First_Mode: The shaper frequency must be at least 0.01917 Hz with this damping ratio and number of"
            & " derivatives, as each mode may delay by at most 524288 samples.");
         Check_M493
           (+("{""Kind"": ""Two_Mode"", ""First_Mode"": "
              & Conversions.To_UTF_8_String (ZV_Payload ("40.0"))
              & ", ""Second_Mode"": "
              & Conversions.To_UTF_8_String (MZV_Payload)
              & "}"),
            "Second_Mode: The shaper frequency must be at least 0.02876 Hz with this damping ratio, as each mode");
         Check_M493
           (+("{""Kind"": ""Two_Mode"", ""First_Mode"": "
              & Conversions.To_UTF_8_String (ZV_Payload ("0.01917"))
              & ", ""Second_Mode"": "
              & Conversions.To_UTF_8_String (ZV_Payload ("0.01917"))
              & "}"),
            "");
         Check_M493 (ZV_Payload ("0.009584"), "must be at least 0.009585 Hz");
         Check_M493 (ZV_Payload ("0.009585"), "");
         --  The stated minimum is rounded up, so it is accepted.

         --  With this damping ratio the minimum is the binary value just above 0.01066, which scaling to four digits
         --  rounds down onto 1066. The stated minimum must still be accepted.
         declare
            Damping : constant String := "0.4468101207625135";
            Message : constant String := M493_Error (ZV_Payload ("0.01", Damping));
            First   : constant Natural := Ada.Strings.Fixed.Index (Message, "at least ") + 9;
            Last    : constant Integer := Ada.Strings.Fixed.Index (Message, " Hz") - 1;
         begin
            T.Assert (First > 9 and then Last >= First, "the error states the minimum frequency: " & Message);
            T.Assert (Message (First .. Last) = "0.01067", "the minimum is rounded up past 0.01066: " & Message);
            Check_M493 (ZV_Payload (Message (First .. Last), Damping), "");
         end;
      end;

      Report_Config_Errors
        ((Input_Shaping =>
            [X_Axis => (Kind => ZV, ZV => (Shaper_Frequency => 1.0E-10 * hertz, others => <>)),
             Y_Axis => (Kind => EI, EI => (Shaper_Frequency => 1.0E-10 * hertz, Number_Of_Humps => 3, others => <>)),
             Z_Axis => (Kind => MZV, MZV => (Shaper_Frequency => 1.0E-10 * hertz, others => <>)),
             E_Axis =>
               (Kind     => Two_Mode,
                Two_Mode =>
                  (First_Mode  => (Kind => ZV, ZV => (Shaper_Frequency => 1.0E-10 * hertz, others => <>)),
                   Second_Mode => (Kind => EI, EI => (Shaper_Frequency => 1.0E-10 * hertz, others => <>))))]),
         [others => True],
         Check_Config_Error'Access);
      T.Assert (Config_Errors = 5, "the five low frequencies are reported, got" & Config_Errors'Image);
   end Test_Low_Frequencies_Are_Rejected;

   procedure Test_Two_Mode_Payloads (T : in out Trendy_Test.Operation'Class);

   procedure Test_Two_Mode_Payloads (T : in out Trendy_Test.Operation'Class) is
      MZV_Mode : constant String :=
        "{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1}";

      function Two_Mode_JSON (First_Mode : String; Second_Mode : String) return Virtual_String
      is (+("{""Kind"": ""Two_Mode"", ""First_Mode"": " & First_Mode & ", ""Second_Mode"": " & Second_Mode & "}"));

      procedure Check_Rejected (Payload : Virtual_String; Expected_Error : String);
      --  Check that Payload is rejected with a message containing Expected_Error.

      procedure Check_Rejected (Payload : Virtual_String; Expected_Error : String) is
         Parsed : User_Config_Input_Shaping_Method;
      begin
         Parsed := Parse_Axial_Shaper_Config (Payload);
         T.Fail ("should reject " & Conversions.To_UTF_8_String (Payload) & ", got kind " & Parsed.Kind'Image);
      exception
         when Error : Gcode_Bad_Inputs_Error =>
            T.Assert
              (Ada.Strings.Fixed.Index (Ada.Exceptions.Exception_Message (Error), Expected_Error) > 0,
               "unexpected error """
               & Ada.Exceptions.Exception_Message (Error)
               & """ for "
               & Conversions.To_UTF_8_String (Payload));
      end Check_Rejected;

      Parsed : User_Config_Input_Shaping_Method;
   begin
      T.Register;

      Parsed :=
        Parse_Axial_Shaper_Config
          (Two_Mode_JSON
             (MZV_Mode,
              "{""Kind"": ""Extra_Insensitive"", ""Shaper_Frequency"": 75.0, ""Damping_Ratio"": 0.05,"
              & " ""Residual_Vibration_Level"": 0.1, ""Number_Of_Humps"": 2}"));
      T.Assert
        (Parsed.Kind = Two_Mode
         and then Parsed.Two_Mode.First_Mode.Kind = MZV
         and then Parsed.Two_Mode.First_Mode.MZV.Shaper_Frequency = 40.0 * hertz
         and then Parsed.Two_Mode.Second_Mode.Kind = EI
         and then Parsed.Two_Mode.Second_Mode.EI.Shaper_Frequency = 75.0 * hertz
         and then Parsed.Two_Mode.Second_Mode.EI.Number_Of_Humps = 2,
         "a two-mode payload is parsed");

      Check_Rejected
        (+("{""Kind"": ""Two_Mode"", ""First_Mode"": " & MZV_Mode & "}"),
         "JSON is missing required field ""Second_Mode"".");
      Check_Rejected (Two_Mode_JSON ("5", MZV_Mode), "First_Mode must be an object.");
      Check_Rejected (Two_Mode_JSON (MZV_Mode, "{}"), "Kind field is missing from Second_Mode.");
      Check_Rejected (Two_Mode_JSON ("{""Kind"": 5}", MZV_Mode), "Kind field is not string in First_Mode.");
      Check_Rejected
        (Two_Mode_JSON ("{""Kind"": ""No_Shaper""}", MZV_Mode),
         "First_Mode: Kind must be Zero_Vibration, Modified_Zero_Vibration or Extra_Insensitive.");
      Check_Rejected
        (Two_Mode_JSON (MZV_Mode, Conversions.To_UTF_8_String (Two_Mode_JSON (MZV_Mode, MZV_Mode))),
         "Second_Mode: Kind must be Zero_Vibration, Modified_Zero_Vibration or Extra_Insensitive.");
      Check_Rejected
        (Two_Mode_JSON
           ("{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 0.1,"
            & " ""Number_Of_Humps"": 2}",
            MZV_Mode),
         "First_Mode: JSON contains unknown field ""Number_Of_Humps"".");
      Check_Rejected
        (Two_Mode_JSON
           (MZV_Mode, "{""Kind"": ""Modified_Zero_Vibration"", ""Shaper_Frequency"": 40.0, ""Damping_Ratio"": 1.5}"),
         "Second_Mode: Damping_Ratio is outside the allowed range.");
      Check_Rejected
        (+("{""Kind"": ""Two_Mode"", ""First_Mode"": "
           & MZV_Mode
           & ", ""Second_Mode"": "
           & MZV_Mode
           & ", ""Third_Mode"": "
           & MZV_Mode
           & "}"),
         "JSON contains unknown field ""Third_Mode"".");
   end Test_Two_Mode_Payloads;

   package Flushed_Events is new Ada.Containers.Indefinite_Holders (Extra_Block_Resetting_Data'Class);

   type M900_Planner_State is record
      Shapers : Prunt.Input_Shapers.Axial_Shaper_Parameters := [others => (Kind => Prunt.Input_Shapers.No_Shaper)];
      Flushes : Natural := 0;
      Event   : Flushed_Events.Holder;
   end record;

   type M900_Planner is new Worker_Release_Test_Support.Unused_Planner with record
      State : not null access M900_Planner_State;
   end record;
   --  A planner whose last kinematic parameters have the shapers in State, and which counts flushes and keeps the
   --  block-end event of the last one in State. A change of the kinematic parameters replaces the shapers in State, as
   --  queuing it does in the planner.

   overriding
   function Get_Last_Kinematic_Parameters (This : M900_Planner) return Motion_Planner.Kinematic_Parameters;

   overriding
   procedure Flush
     (This        : M900_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True);

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : M900_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record));

   overriding
   function Get_Last_Kinematic_Parameters (This : M900_Planner) return Motion_Planner.Kinematic_Parameters is
   begin
      return Result : Motion_Planner.Kinematic_Parameters do
         Result.Axial_Shapers := This.State.Shapers;
      end return;
   end Get_Last_Kinematic_Parameters;

   overriding
   procedure Flush
     (This        : M900_Planner;
      Extra_Data  : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record);
      Live_Scales : Boolean := True) is
   begin
      This.State.Flushes := This.State.Flushes + 1;
      This.State.Event.Replace_Element (Extra_Data);
   end Flush;

   overriding
   procedure Flush_And_Change_Kinematic_Parameters
     (This       : M900_Planner;
      Params     : Motion_Planner.Kinematic_Parameters;
      Extra_Data : Extra_Block_Resetting_Data'Class := Extra_Block_Resetting_Data'(null record)) is
   begin
      This.State.Shapers := Params.Axial_Shapers;
      This.Flush (Extra_Data);
   end Flush_And_Change_Kinematic_Parameters;

   use type Prunt.Input_Shapers.Shaper_Kind;
   use type Prunt.Input_Shapers.Shaper_Parameters;

   function Current_Shapers
     (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref) return Prunt.Input_Shapers.Axial_Shaper_Parameters
   is (Module_Instance_Interface'Class (Instance_Ref.Get.Element.all).Get_Current_Axial_Shapers);
   --  Return the shapers which the instance at Instance_Ref applies.

   No_K : constant Gcode_Optional_Float := (Present => False);

   function Given (Value : Dimensionless) return Gcode_Optional_Float
   is ((Present => True, Value => Value));

   function PA_Parameters
     (Advance : Time; Smooth : Time; Added_Part_Only : Boolean; Levels : Positive)
      return Prunt.Input_Shapers.Shaper_Parameters
   is ((Kind                                    => Prunt.Input_Shapers.Pressure_Advance,
        Pressure_Advance_Time                   => Advance,
        Pressure_Advance_Smooth_Time            => Smooth,
        Pressure_Advance_Smooth_Added_Part_Only => Added_Part_Only,
        Pressure_Advance_Smooth_Levels          => Levels));

   function Reply (State : M900_Planner_State) return String
   is (if not State.Event.Is_Empty and then State.Event.Element in Gcode_Message_Event
       then Conversions.To_UTF_8_String (Gcode_Message_Event (State.Event.Element).Message)
       else "(no reply)");
   --  Return the reply which the last flush in State logs.

   function Write_Scope_Count (State : M900_Planner_State) return Natural
   is (if not State.Event.Is_Empty and then State.Event.Element in Input_Shaping_Config_Update
       then Natural (Input_Shaping_Config_Update (State.Event.Element).Write_Scopes.Length)
       else 0);
   --  Return how many configuration paths the shaper change queued by the last flush in State records.

   procedure Run_With_Instance
     (File_Name : String;
      Overrides : Config.Config_Override_Vectors.Vector;
      Separable : Boolean;
      Action    :
        not null access procedure
          (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data));
   --  Open File_Name with Overrides, create an instance from it which allows pressure advance on every axis if
   --  Separable and on none otherwise, and call Action with the instance and its configuration.

   procedure Run_With_Instance
     (File_Name : String;
      Overrides : Config.Config_Override_Vectors.Vector;
      Separable : Boolean;
      Action    :
        not null access procedure
          (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data))
   is
      Device : constant Module := (My_Modules.Module with null record);
      File   : constant Config.Config_File :=
        Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema], Overrides);
   begin
      declare
         Data : Config.Config_Data := File.Get_Data ("Input_Shapers");

         function Create_Instance return My_Modules.Module_Instance_Parent'Class;

         function Create_Instance return My_Modules.Module_Instance_Parent'Class is
         begin
            return Instance : Module_Instance do
               Instance.Initialize
                 (My_Config_Conversions.Config_Data_To_User_Config (Data), Data, [others => Separable]);
            end return;
         end Create_Instance;

         Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      begin
         Instance_Ref.Set (Create_Instance'Access);
         Action (Instance_Ref, Data);
      end;
   end Run_With_Instance;

   function Saved_E_Shaper
     (File_Name : String; Overrides : Config.Config_Override_Vectors.Vector := [])
      return User_Config_Input_Shaping_Method;
   --  Reopen File_Name with Overrides and return its E axis shaper, as a restart does.

   function Saved_E_Shaper
     (File_Name : String; Overrides : Config.Config_Override_Vectors.Vector := [])
      return User_Config_Input_Shaping_Method
   is
      Device : constant Module := (My_Modules.Module with null record);
      File   : constant Config.Config_File :=
        Config.Create (File_Name, ["Input_Shapers" => Device.Config_Schema], Overrides);
   begin
      declare
         Data : constant Config.Config_Data := File.Get_Data ("Input_Shapers");
      begin
         return My_Config_Conversions.Config_Data_To_User_Config (Data).Input_Shaping (E_Axis);
      end;
   end Saved_E_Shaper;

   procedure Test_M900_Turns_On_And_Reports (T : in out Trendy_Test.Operation'Class);

   procedure Test_M900_Turns_On_And_Reports (T : in out Trendy_Test.Operation'Class) is
      File_Name : constant String := Next_Test_Filename;

      procedure Check
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data);

      procedure Check (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data)
      is
         State   : aliased M900_Planner_State;
         Planner : constant M900_Planner := (State => State'Unchecked_Access);
         Context : constant Worker_Release_Test_Support.Idle_Block_End := (null record);
      begin
         State.Shapers := Current_Shapers (Instance_Ref);

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.0));
         T.Assert (State.Flushes = 0, "K0 without pressure advance must not stop motion");

         Pressure_Advance_Settings (Instance_Ref, Planner, No_K);
         T.Assert
           (State.Flushes = 1 and then Reply (State) = "M900: K = 0 s (the E axis has no pressure advance shaper)",
            "M900 reports that there is no pressure advance, got " & Reply (State));

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
         T.Assert (State.Flushes = 2, "a nonzero K queues a change");
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.03125 * s, 0.0 * s, False, 2),
            "a nonzero K turns pressure advance on with the default smoothing");
         T.Assert
           (State.Shapers (X_Axis).Kind = Prunt.Input_Shapers.No_Shaper, "M900 must leave the other axes alone");
         T.Assert (Write_Scope_Count (State) = 2, "turning pressure advance on records the kind and the time");

         State.Event.Element.Process_After_Block (Context);
         T.Assert
           (Current_Shapers (Instance_Ref) (E_Axis) = State.Shapers (E_Axis),
            "the end of the block applies the change");
         Config.Save (Data);

         Pressure_Advance_Settings (Instance_Ref, Planner, No_K);
         T.Assert (Reply (State) = "M900: K = 0.03125 s", "M900 reports the new time, got " & Reply (State));

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.0625), T => 1);
            T.Assert (False, "M900 should reject T1");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (1.0E101));
            T.Assert (False, "M900 should reject a K outside the configuration's range");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         T.Assert (State.Flushes = 3, "rejected M900 commands must not queue anything");
      end Check;

      Saved : User_Config_Input_Shaping_Method;
   begin
      T.Register;

      Run_With_Instance (File_Name, [], True, Check'Access);

      Saved := Saved_E_Shaper (File_Name);
      T.Assert
        (Saved.Kind = Pressure_Advance and then Saved.Pressure_Advance.Pressure_Advance_Time = 0.03125 * s,
         "a saved M900 survives a restart");
   end Test_M900_Turns_On_And_Reports;

   procedure Test_M900_Keeps_Smoothing (T : in out Trendy_Test.Operation'Class);

   procedure Test_M900_Keeps_Smoothing (T : in out Trendy_Test.Operation'Class) is
      File_Name : constant String := Next_Test_Filename;

      procedure Check
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data);

      procedure Check (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data)
      is
         Instance : Module_Instance renames Module_Instance (Instance_Ref.Get.Element.all);
         State    : aliased M900_Planner_State;
         Planner  : constant M900_Planner := (State => State'Unchecked_Access);
         Context  : constant Worker_Release_Test_Support.Idle_Block_End := (null record);
         Smoothed : constant Input_Shaping_Update_Maps.Map :=
           [E_Axis =>
              Parse_Axial_Shaper_Config
                ("{""Kind"": ""Pressure_Advance"", ""Pressure_Advance_Time"": 0.015625,"
                 & " ""Pressure_Advance_Smooth_Time"": 0.0625, ""Smooth_Added_Part_Only"": true,"
                 & " ""Smoothing_Levels"": 3}")];
         Unshaped : constant Input_Shaping_Update_Maps.Map :=
           [E_Axis => Parse_Axial_Shaper_Config ("{""Kind"": ""No_Shaper""}")];
         Flushes  : Natural;
      begin
         --  Switching E to pressure advance and back off, as M493 does, leaves the smoothing stored.
         Instance.Apply_Runtime_Config (Smoothed, Whole_Axes (Smoothed));
         Instance.Apply_Runtime_Config (Unshaped, Whole_Axes (Unshaped));
         State.Shapers := Current_Shapers (Instance_Ref);

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.03125 * s, 0.0625 * s, True, 3),
            "turning pressure advance on uses the stored smoothing");
         State.Event.Element.Process_After_Block (Context);

         Flushes := State.Flushes;
         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
         T.Assert (State.Flushes = Flushes, "setting the time in use must not stop motion");

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.046875));
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.046875 * s, 0.0625 * s, True, 3),
            "changing the time keeps the smoothing");
         T.Assert (Write_Scope_Count (State) = 1, "changing the time records only the time");
         State.Event.Element.Process_After_Block (Context);
         Config.Save (Data);

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.0));
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.0 * s, 0.0625 * s, True, 3),
            "K0 stops advancing and keeps pressure advance selected");
      end Check;

      Saved : User_Config_Input_Shaping_Method;
   begin
      T.Register;

      Run_With_Instance (File_Name, [], True, Check'Access);

      Saved := Saved_E_Shaper (File_Name);
      T.Assert
        (Saved.Kind = Pressure_Advance
         and then Saved.Pressure_Advance.Pressure_Advance_Time = 0.046875 * s
         and then Saved.Pressure_Advance.Pressure_Advance_Smooth_Time = 0.0625 * s
         and then Saved.Pressure_Advance.Smooth_Added_Part_Only
         and then Saved.Pressure_Advance.Smoothing_Levels = 3,
         "a saved time change keeps the stored smoothing");
   end Test_M900_Keeps_Smoothing;

   procedure Test_M900_Rejects_Unsupported_Axes (T : in out Trendy_Test.Operation'Class);

   procedure Test_M900_Rejects_Unsupported_Axes (T : in out Trendy_Test.Operation'Class) is
      procedure Check
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data);

      procedure Check (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data)
      is
         pragma Unreferenced (Data);
         State   : aliased M900_Planner_State;
         Planner : constant M900_Planner := (State => State'Unchecked_Access);
      begin
         State.Shapers := Current_Shapers (Instance_Ref);

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
            T.Assert (False, "M900 should reject pressure advance on an E axis which shares a motor");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         State.Shapers (E_Axis) :=
           (Kind                         => Prunt.Input_Shapers.Zero_Vibration,
            Zero_Vibration_Frequency     => 40.0 * hertz,
            Zero_Vibration_Damping_Ratio => 0.1,
            Zero_Vibration_Deriviatives  => 0);

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
            T.Assert (False, "M900 should reject a nonzero K while E uses an input shaper");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.0));
         T.Assert (State.Flushes = 0, "K0 while E uses an input shaper must not stop motion");

         Pressure_Advance_Settings (Instance_Ref, Planner, No_K);
         T.Assert
           (Reply (State) = "M900: K = 0 s (the E axis uses an input shaper)",
            "M900 reports the input shaper, got " & Reply (State));
         T.Assert (State.Shapers (E_Axis).Kind = Prunt.Input_Shapers.Zero_Vibration, "M900 must keep the E shaper");

         State.Shapers (E_Axis) :=
           (Kind        => Prunt.Input_Shapers.Two_Mode,
            First_Mode  =>
              (Kind                                  => Prunt.Input_Shapers.Modified_Zero_Vibration,
               Modified_Zero_Vibration_Frequency     => 40.0 * hertz,
               Modified_Zero_Vibration_Damping_Ratio => 0.1),
            Second_Mode =>
              (Kind                         => Prunt.Input_Shapers.Zero_Vibration,
               Zero_Vibration_Frequency     => 75.0 * hertz,
               Zero_Vibration_Damping_Ratio => 0.1,
               Zero_Vibration_Deriviatives  => 0));

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
            T.Assert (False, "M900 should reject a nonzero K while E uses two-mode shaping");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         Pressure_Advance_Settings (Instance_Ref, Planner, No_K);
         T.Assert
           (Reply (State) = "M900: K = 0 s (the E axis uses an input shaper)",
            "M900 reports the two-mode shaper, got " & Reply (State));
      end Check;
   begin
      T.Register;

      Run_With_Instance (Next_Test_Filename, [], False, Check'Access);
   end Test_M900_Rejects_Unsupported_Axes;

   procedure Test_M900_With_Overrides (T : in out Trendy_Test.Operation'Class);

   procedure Test_M900_With_Overrides (T : in out Trendy_Test.Operation'Class) is
      Pressure_Advance_Path : constant Config.Config_Data_Paths.Vector :=
        ["Input_Shaping", "E_AXIS", "Kind", "Children", "Pressure_Advance", "Pressure_Advance"];
      Kind_Path             : constant Config.Config_Data_Paths.Vector :=
        ["Input_Shaping", "E_AXIS", "Kind", "Selected"];

      function With_Field (Field : Virtual_String) return Config.Config_Data_Paths.Vector;

      function With_Field (Field : Virtual_String) return Config.Config_Data_Paths.Vector is
      begin
         return Result : Config.Config_Data_Paths.Vector := Pressure_Advance_Path do
            Result.Append (Field);
         end return;
      end With_Field;

      Fixed_Smoothing : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Input_Shapers",
          Path  => With_Field ("Smoothing_Levels"),
          Value => JSON.Create (Long_Long_Integer'(4)))];
      Fixed_Kind      : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Input_Shapers", Path => Kind_Path, Value => JSON.Create (Virtual_String'("Pressure_Advance")))];
      --  Fixing the kind fixes the settings of every kind of shaper for the axis as well.
      Fixed_Time      : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Input_Shapers",
          Path  => With_Field ("Pressure_Advance_Time"),
          Value => JSON.Create (Long_Float'(0.0625)))];
      Fixed_Off       : constant Config.Config_Override_Vectors.Vector :=
        [(Owner => "Input_Shapers", Path => Kind_Path, Value => JSON.Create (Virtual_String'("No_Shaper")))];

      Smoothing_File : constant String := Next_Test_Filename;

      procedure Check_Fixed_Smoothing
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data);

      procedure Check_Fixed_Smoothing
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data)
      is
         State   : aliased M900_Planner_State;
         Planner : constant M900_Planner := (State => State'Unchecked_Access);
         Context : constant Worker_Release_Test_Support.Idle_Block_End := (null record);
      begin
         State.Shapers := Current_Shapers (Instance_Ref);

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.03125 * s, 0.0 * s, False, 4),
            "an override of the smoothing must not stop M900 from turning pressure advance on");
         State.Event.Element.Process_After_Block (Context);

         Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.046875));
         T.Assert
           (State.Shapers (E_Axis) = PA_Parameters (0.046875 * s, 0.0 * s, False, 4),
            "an override of the smoothing must not stop M900 from changing the time");
         State.Event.Element.Process_After_Block (Context);
         Config.Save (Data);
      end Check_Fixed_Smoothing;

      procedure Check_Rejected
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data);

      procedure Check_Rejected
        (Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Data : in out Config.Config_Data)
      is
         pragma Unreferenced (Data);
         State   : aliased M900_Planner_State;
         Planner : constant M900_Planner := (State => State'Unchecked_Access);
      begin
         State.Shapers := Current_Shapers (Instance_Ref);

         begin
            Pressure_Advance_Settings (Instance_Ref, Planner, Given (0.03125));
            T.Assert (False, "M900 should reject a change to an overridden value");
         exception
            when Gcode_Bad_Inputs_Error =>
               null;
         end;

         T.Assert (State.Flushes = 0, "a rejected M900 must not queue anything");
      end Check_Rejected;

      Saved : User_Config_Input_Shaping_Method;
   begin
      T.Register;

      Run_With_Instance (Smoothing_File, Fixed_Smoothing, True, Check_Fixed_Smoothing'Access);
      Saved := Saved_E_Shaper (Smoothing_File, Fixed_Smoothing);
      T.Assert
        (Saved.Kind = Pressure_Advance
         and then Saved.Pressure_Advance.Pressure_Advance_Time = 0.046875 * s
         and then Saved.Pressure_Advance.Smoothing_Levels = 4,
         "the time saved beside an overridden smoothing survives a restart");

      Run_With_Instance (Next_Test_Filename, Fixed_Time, True, Check_Rejected'Access);
      Run_With_Instance (Next_Test_Filename, Fixed_Off, True, Check_Rejected'Access);
      Run_With_Instance (Next_Test_Filename, Fixed_Kind, True, Check_Rejected'Access);
   end Test_M900_With_Overrides;

   function All_Tests return Trendy_Test.Test_Group
   is (Trendy_Test.Test_Group'
         [Test_Runtime_Kind_Change_Persists'Unrestricted_Access,
          Test_Runtime_Changes_With_Overrides'Unrestricted_Access,
          Test_Non_Object_Payloads_Are_Rejected'Unrestricted_Access,
          Test_Low_Frequencies_Are_Rejected'Unrestricted_Access,
          Test_Two_Mode_Payloads'Unrestricted_Access,
          Test_M900_Turns_On_And_Reports'Unrestricted_Access,
          Test_M900_Keeps_Smoothing'Unrestricted_Access,
          Test_M900_Rejects_Unsupported_Axes'Unrestricted_Access,
          Test_M900_With_Overrides'Unrestricted_Access]);

end Prunt.Default_Modules.Input_Shapers.Registration.Test;
