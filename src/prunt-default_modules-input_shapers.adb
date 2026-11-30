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
with Prunt.Input_Shapers.Basic_Shapers;
with Prunt.JSON;

with Prunt.Default_Modules.Input_Shapers.Config_Conversions;
with Prunt.Default_Modules.Input_Shapers.Config_Paths;

package body Prunt.Default_Modules.Input_Shapers is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;
   package My_Config_Conversions is new Config_Conversions;

   use type JSON.JSON_Value_Type;

   function ZV_Parameters (Settings : User_Config_Input_Shaping_ZV) return Prunt.Input_Shapers.Single_Mode_Parameters
   is ((Kind                         => Prunt.Input_Shapers.Zero_Vibration,
        Zero_Vibration_Frequency     => Settings.Shaper_Frequency,
        Zero_Vibration_Damping_Ratio => Settings.Damping_Ratio,
        Zero_Vibration_Deriviatives  => Settings.Number_Of_Derivatives));
   --  Convert ZV settings.

   function MZV_Parameters (Settings : User_Config_Input_Shaping_MZV) return Prunt.Input_Shapers.Single_Mode_Parameters
   is ((Kind                                  => Prunt.Input_Shapers.Modified_Zero_Vibration,
        Modified_Zero_Vibration_Frequency     => Settings.Shaper_Frequency,
        Modified_Zero_Vibration_Damping_Ratio => Settings.Damping_Ratio));
   --  Convert MZV settings.

   function EI_Parameters (Settings : User_Config_Input_Shaping_EI) return Prunt.Input_Shapers.Single_Mode_Parameters
   is ((Kind                                 => Prunt.Input_Shapers.Extra_Insensitive,
        Extra_Insensitive_Frequency          => Settings.Shaper_Frequency,
        Extra_Insensitive_Damping_Ratio      => Settings.Damping_Ratio,
        Extra_Insensitive_Humps              => Settings.Number_Of_Humps,
        Extra_Insensitive_Residual_Vibration => Settings.Residual_Vibration_Level));
   --  Convert EI settings.

   function Build_Mode_Parameters
     (Mode : User_Config_Input_Shaping_Mode) return Prunt.Input_Shapers.Single_Mode_Parameters
   is (case Mode.Kind is
         when ZV  => ZV_Parameters (Mode.ZV),
         when MZV => MZV_Parameters (Mode.MZV),
         when EI  => EI_Parameters (Mode.EI));
   --  Convert the settings of one mode of a two-mode shaper.

   function Build_Shaper_Parameters
     (Method : User_Config_Input_Shaping_Method) return Prunt.Input_Shapers.Shaper_Parameters is
   begin
      case Method.Kind is
         when No_Shaper        =>
            return (Kind => Prunt.Input_Shapers.No_Shaper);

         when ZV               =>
            return Prunt.Input_Shapers.To_Shaper_Parameters (ZV_Parameters (Method.ZV));

         when MZV              =>
            return Prunt.Input_Shapers.To_Shaper_Parameters (MZV_Parameters (Method.MZV));

         when EI               =>
            return Prunt.Input_Shapers.To_Shaper_Parameters (EI_Parameters (Method.EI));

         when Two_Mode         =>
            return
              (Kind        => Prunt.Input_Shapers.Two_Mode,
               First_Mode  => Build_Mode_Parameters (Method.Two_Mode.First_Mode),
               Second_Mode => Build_Mode_Parameters (Method.Two_Mode.Second_Mode));

         when Pressure_Advance =>
            return
              (Kind                                    => Prunt.Input_Shapers.Pressure_Advance,
               Pressure_Advance_Time                   => Method.Pressure_Advance.Pressure_Advance_Time,
               Pressure_Advance_Smooth_Time            => Method.Pressure_Advance.Pressure_Advance_Smooth_Time,
               Pressure_Advance_Smooth_Added_Part_Only => Method.Pressure_Advance.Smooth_Added_Part_Only,
               Pressure_Advance_Smooth_Levels          => Positive (Method.Pressure_Advance.Smoothing_Levels));
      end case;
   end Build_Shaper_Parameters;

   function Mode_Frequency_Error
     (Mode : Prunt.Input_Shapers.Single_Mode_Parameters; In_Two_Mode : Boolean) return String;
   --  Return why the frequency of Mode is too low for its delay buffer to be allocated, as a shaper of its own or, if
   --  In_Two_Mode, as a mode of a two-mode shaper, or "" if it is not.

   function Mode_Frequency_Error
     (Mode : Prunt.Input_Shapers.Single_Mode_Parameters; In_Two_Mode : Boolean) return String
   is
      package Basic_Shapers renames Prunt.Input_Shapers.Basic_Shapers;

      Minimum : constant Frequency :=
        (if In_Two_Mode
         then Basic_Shapers.Minimum_Two_Mode_Frequency (Mode, Interpolation_Time)
         else Basic_Shapers.Minimum_Frequency (Prunt.Input_Shapers.To_Shaper_Parameters (Mode), Interpolation_Time));
   begin
      --  Written as a comparison that is True when supported, as in Basic_Shapers.Is_Supported, so that a NaN
      --  frequency is not supported. GNAT cuts exception messages to 200 characters, and M493 adds the axis and mode
      --  to this one, so it is kept short.
      if Prunt.Input_Shapers.Mode_Frequency (Mode) >= Minimum then
         return "";
      end if;

      return
        "The shaper frequency must be at least "
        & Number_Image (Minimum / hertz, Round_Up => True)
        & " Hz with this damping ratio"
        & (case Mode.Kind is
             when Prunt.Input_Shapers.Zero_Vibration          => " and number of derivatives",
             when Prunt.Input_Shapers.Modified_Zero_Vibration => "",
             when Prunt.Input_Shapers.Extra_Insensitive       => " and number of humps")
        & (if In_Two_Mode
           then ", as each mode may delay by at most" & Basic_Shapers.Maximum_Mode_Delay'Image & " samples."
           else
             ", as a lower frequency needs a delay buffer of more than"
             & Basic_Shapers.Maximum_Delay'Image
             & " samples.");
   end Mode_Frequency_Error;

   function Frequency_Error (Method : User_Config_Input_Shaping_Method) return String;
   --  Return why a frequency of Method is too low for its delay buffer to be allocated, naming the mode for a two-mode
   --  shaper, or "" if none is.

   function Frequency_Error (Method : User_Config_Input_Shaping_Method) return String is
   begin
      case Method.Kind is
         when ZV | MZV | EI                =>
            return
              Mode_Frequency_Error
                (Prunt.Input_Shapers.To_Single_Mode_Parameters (Build_Shaper_Parameters (Method)),
                 In_Two_Mode => False);

         when Two_Mode                     =>
            declare
               First_Error  : constant String :=
                 Mode_Frequency_Error (Build_Mode_Parameters (Method.Two_Mode.First_Mode), In_Two_Mode => True);
               Second_Error : constant String :=
                 Mode_Frequency_Error (Build_Mode_Parameters (Method.Two_Mode.Second_Mode), In_Two_Mode => True);
            begin
               if First_Error /= "" then
                  return "First_Mode: " & First_Error;
               elsif Second_Error /= "" then
                  return "Second_Mode: " & Second_Error;
               else
                  return "";
               end if;
            end;

         when No_Shaper | Pressure_Advance =>
            return "";
      end case;
   end Frequency_Error;

   function Axis_Config_Path (Axis : Axis_Name) return Config.Config_Data_Paths.Vector
   is (My_Config_Paths.Root.Input_Shaping (Axis).Path.Path);
   --  Return the configuration path of the shaper for Axis.

   function Kind_Selection_Path (Axis : Axis_Name) return Config.Config_Data_Paths.Vector;
   --  Return the configuration path of the kind of shaper selected for Axis.

   function Kind_Selection_Path (Axis : Axis_Name) return Config.Config_Data_Paths.Vector is
      use type Config.Config_Data_Paths.Vector;
   begin
      return My_Config_Paths.Root.Input_Shaping (Axis).Kind.Path & "Selected";
   end Kind_Selection_Path;

   type Pressure_Advance_Field is (Advance_Time, Smooth_Time, Added_Part_Only, Levels);

   function Pressure_Advance_Field_Path
     (Axis : Axis_Name; Field : Pressure_Advance_Field) return Config.Config_Data_Paths.Vector;
   --  Return the configuration path of Field of the pressure advance settings of Axis.

   function Pressure_Advance_Field_Path
     (Axis : Axis_Name; Field : Pressure_Advance_Field) return Config.Config_Data_Paths.Vector
   is (case Field is
         when Advance_Time    => My_Config_Paths.Root.Input_Shaping (Axis).Pressure_Advance.Pressure_Advance_Time.Path,
         when Smooth_Time     =>
           My_Config_Paths.Root.Input_Shaping (Axis).Pressure_Advance.Pressure_Advance_Smooth_Time.Path,
         when Added_Part_Only =>
           My_Config_Paths.Root.Input_Shaping (Axis).Pressure_Advance.Smooth_Added_Part_Only.Path,
         when Levels          => My_Config_Paths.Root.Input_Shaping (Axis).Pressure_Advance.Smoothing_Levels.Path);

   function Changed_Axis_Paths (Updates : Input_Shaping_Update_Maps.Map) return Config.Config_Data_Path_Vectors.Vector;
   --  Return the configuration path of each axis which Updates changes.

   function Changed_Axis_Paths (Updates : Input_Shaping_Update_Maps.Map) return Config.Config_Data_Path_Vectors.Vector
   is
   begin
      return Result : Config.Config_Data_Path_Vectors.Vector do
         for Update in Updates.Iterate loop
            Result.Append (Axis_Config_Path (Input_Shaping_Update_Maps.Key (Update)));
         end loop;
      end return;
   end Changed_Axis_Paths;

   function Method_Config_Paths
     (Axis : Axis_Name; Method : User_Config_Input_Shaping_Method) return Config.Config_Data_Path_Vectors.Vector;
   --  Return the configuration paths which storing Method for Axis writes: the selected kind and the settings of that
   --  kind. The settings of the other kinds are left as they are.

   function Method_Config_Paths
     (Axis : Axis_Name; Method : User_Config_Input_Shaping_Method) return Config.Config_Data_Path_Vectors.Vector
   is
      use type Config.Config_Data_Paths.Vector;
   begin
      return
         Result : Config.Config_Data_Path_Vectors.Vector := [Kind_Selection_Path (Axis)]
      do
         case Method.Kind is
            when No_Shaper        =>
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).No_Shaper.Path.Path);

            when ZV               =>
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).ZV.Path.Path);

            when MZV              =>
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).MZV.Path.Path);

            when EI               =>
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).EI.Path.Path);

            when Two_Mode         =>
               --  Each mode writes its selected kind and the settings of that kind, as an axis does.
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.Kind.Path & "Selected");
               Result.Append
                 ((case Method.Two_Mode.First_Mode.Kind is
                     when ZV  => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.ZV.Path.Path,
                     when MZV => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.MZV.Path.Path,
                     when EI  => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.EI.Path.Path));
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.Kind.Path & "Selected");
               Result.Append
                 ((case Method.Two_Mode.Second_Mode.Kind is
                     when ZV  => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.ZV.Path.Path,
                     when MZV => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.MZV.Path.Path,
                     when EI  => My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.EI.Path.Path));

            when Pressure_Advance =>
               Result.Append (My_Config_Paths.Root.Input_Shaping (Axis).Pressure_Advance.Path.Path);
         end case;
      end return;
   end Method_Config_Paths;

   overriding
   procedure Process_After_Block (This : Input_Shaping_Config_Update; Context : Block_End_Context'Class) is
      pragma Unreferenced (Context);
   begin
      Module_Instance (This.Module_Instance_Ref.Get.Element.all).Apply_Runtime_Config
        (This.Updated_Configs, This.Write_Scopes);
   end Process_After_Block;

   function Parse_Axial_Shaper_Config (Value : Virtual_String) return User_Config_Input_Shaping_Method is
      pragma Unsuppress (All_Checks);
      --  We use this to make sure that components are within range in the returned value.

      type Field_Name_Array is array (Positive range <>) of Virtual_String;

      procedure Validate_Object_Fields (Value : JSON.JSON_Value; Allowed : Field_Name_Array);

      function Get_Dimensionless
        (Value : JSON.JSON_Value; Name : Virtual_String; Minimum : Dimensionless; Maximum : Dimensionless)
         return Dimensionless;

      function Get_Integer
        (Value : JSON.JSON_Value; Name : Virtual_String; Minimum : Long_Long_Integer; Maximum : Long_Long_Integer)
         return Long_Long_Integer;

      function Get_Boolean (Value : JSON.JSON_Value; Name : Virtual_String) return Boolean;

      procedure Validate_Object_Fields (Value : JSON.JSON_Value; Allowed : Field_Name_Array) is
         procedure Check_Field (Name : Virtual_String; Field_Value : JSON.JSON_Value);

         procedure Check_Field (Name : Virtual_String; Field_Value : JSON.JSON_Value) is
            pragma Unreferenced (Field_Value);
         begin
            for Allowed_Name of Allowed loop
               if Name = Allowed_Name then
                  return;
               end if;
            end loop;

            raise Gcode_Bad_Inputs_Error
              with "JSON contains unknown field """ & Conversions.To_UTF_8_String (Name) & """.";
         end Check_Field;
      begin
         Value.Map_JSON_Object (Check_Field'Access);
      end Validate_Object_Fields;

      function Get_Dimensionless
        (Value : JSON.JSON_Value; Name : Virtual_String; Minimum : Dimensionless; Maximum : Dimensionless)
         return Dimensionless
      is
         Result : Dimensionless;
      begin
         if not Value.Has_Field (Name) then
            raise Gcode_Bad_Inputs_Error
              with "JSON is missing required field """ & Conversions.To_UTF_8_String (Name) & """.";
         elsif Value.Get (Name).Kind not in JSON.JSON_Int_Type | JSON.JSON_Float_Type then
            raise Gcode_Bad_Inputs_Error with Conversions.To_UTF_8_String (Name) & " must be a number.";
         end if;

         Result := Value.Get (Name);

         if Result not in Minimum .. Maximum then
            raise Gcode_Bad_Inputs_Error with Conversions.To_UTF_8_String (Name) & " is outside the allowed range.";
         end if;

         return Result;
      end Get_Dimensionless;

      function Get_Integer
        (Value : JSON.JSON_Value; Name : Virtual_String; Minimum : Long_Long_Integer; Maximum : Long_Long_Integer)
         return Long_Long_Integer
      is
         Result : Long_Long_Integer;
      begin
         if not Value.Has_Field (Name) then
            raise Gcode_Bad_Inputs_Error
              with "JSON is missing required field """ & Conversions.To_UTF_8_String (Name) & """.";
         elsif Value.Get (Name).Kind /= JSON.JSON_Int_Type then
            raise Gcode_Bad_Inputs_Error with Conversions.To_UTF_8_String (Name) & " must be an integer.";
         end if;

         Result := Long_Long_Integer'(Value.Get (Name).Get);

         if Result not in Minimum .. Maximum then
            raise Gcode_Bad_Inputs_Error with Conversions.To_UTF_8_String (Name) & " is outside the allowed range.";
         end if;

         return Result;
      end Get_Integer;

      function Get_Boolean (Value : JSON.JSON_Value; Name : Virtual_String) return Boolean is
      begin
         if not Value.Has_Field (Name) then
            raise Gcode_Bad_Inputs_Error
              with "JSON is missing required field """ & Conversions.To_UTF_8_String (Name) & """.";
         elsif Value.Get (Name).Kind /= JSON.JSON_Boolean_Type then
            raise Gcode_Bad_Inputs_Error with Conversions.To_UTF_8_String (Name) & " must be a boolean.";
         end if;

         return Value.Get (Name);
      end Get_Boolean;

      function Parse_Mode (Value : JSON.JSON_Value) return User_Config_Input_Shaping_Mode;
      --  Parse a Zero_Vibration, Modified_Zero_Vibration or Extra_Insensitive shaper whose Kind is a string.

      function Get_Mode (Value : JSON.JSON_Value; Name : Virtual_String) return User_Config_Input_Shaping_Mode;
      --  Parse the mode of a two-mode shaper in the field Name of Value.

      function Parse_Mode (Value : JSON.JSON_Value) return User_Config_Input_Shaping_Mode is
      begin
         if Value.Get ("Kind") = "Zero_Vibration" then
            Validate_Object_Fields
              (Value, ["Kind", "Selected", "Shaper_Frequency", "Damping_Ratio", "Number_Of_Derivatives"]);

            return
              (Kind => ZV,
               ZV   =>
                 (Shaper_Frequency      => Get_Dimensionless (Value, "Shaper_Frequency", 1.0E-10, 1.0E100) * hertz,
                  Damping_Ratio         =>
                    Prunt.Input_Shapers.Shaper_Damping_Ratio
                      (Get_Dimensionless (Value, "Damping_Ratio", 0.001, 0.999)),
                  Number_Of_Derivatives =>
                    Prunt.Input_Shapers.Zero_Vibration_Deriviatives_Count
                      (Get_Integer (Value, "Number_Of_Derivatives", 0, 3))));
         elsif Value.Get ("Kind") = "Modified_Zero_Vibration" then
            Validate_Object_Fields (Value, ["Kind", "Selected", "Shaper_Frequency", "Damping_Ratio"]);

            return
              (Kind => MZV,
               MZV  =>
                 (Shaper_Frequency => Get_Dimensionless (Value, "Shaper_Frequency", 1.0E-10, 1.0E100) * hertz,
                  Damping_Ratio    =>
                    Prunt.Input_Shapers.Shaper_Damping_Ratio
                      (Get_Dimensionless (Value, "Damping_Ratio", 0.001, 0.999))));
         elsif Value.Get ("Kind") = "Extra_Insensitive" then
            Validate_Object_Fields
              (Value,
               ["Kind",
                "Selected",
                "Shaper_Frequency",
                "Damping_Ratio",
                "Residual_Vibration_Level",
                "Number_Of_Humps"]);

            return
              (Kind => EI,
               EI   =>
                 (Shaper_Frequency         => Get_Dimensionless (Value, "Shaper_Frequency", 1.0E-10, 1.0E100) * hertz,
                  Damping_Ratio            =>
                    Prunt.Input_Shapers.Shaper_Damping_Ratio
                      (Get_Dimensionless (Value, "Damping_Ratio", 0.001, 0.999)),
                  Residual_Vibration_Level =>
                    Prunt.Input_Shapers.Residual_Vibration_Level
                      (Get_Dimensionless (Value, "Residual_Vibration_Level", 0.001, 0.999)),
                  Number_Of_Humps          =>
                    Prunt.Input_Shapers.Extra_Insensitive_Humps_Count (Get_Integer (Value, "Number_Of_Humps", 1, 3))));
         else
            raise Gcode_Bad_Inputs_Error
              with "Kind must be Zero_Vibration, Modified_Zero_Vibration or Extra_Insensitive.";
         end if;
      end Parse_Mode;

      function Get_Mode (Value : JSON.JSON_Value; Name : Virtual_String) return User_Config_Input_Shaping_Mode is
         Name_Image : constant String := Conversions.To_UTF_8_String (Name);
      begin
         if not Value.Has_Field (Name) then
            raise Gcode_Bad_Inputs_Error with "JSON is missing required field """ & Name_Image & """.";
         elsif Value.Get (Name).Kind /= JSON.JSON_Object_Type then
            raise Gcode_Bad_Inputs_Error with Name_Image & " must be an object.";
         elsif not Value.Get (Name).Has_Field ("Kind") then
            raise Gcode_Bad_Inputs_Error with "Kind field is missing from " & Name_Image & ".";
         elsif Value.Get (Name).Get ("Kind").Kind /= JSON.JSON_String_Type then
            raise Gcode_Bad_Inputs_Error with "Kind field is not string in " & Name_Image & ".";
         end if;

         begin
            return Parse_Mode (Value.Get (Name));
         exception
            when Error : Gcode_Bad_Inputs_Error =>
               raise Gcode_Bad_Inputs_Error with Name_Image & ": " & Ada.Exceptions.Exception_Message (Error);
         end;
      end Get_Mode;

      JSON_Result : constant JSON.Read_Result := JSON.Read (Value);
      Payload     : JSON.JSON_Value;
   begin
      if not JSON_Result.Success then
         raise Gcode_Bad_Inputs_Error
           with
             "Invalid JSON stream at "
             & JSON_Result.Error.Line'Image
             & ":"
             & JSON_Result.Error.Column'Image
             & ": "
             & Conversions.To_UTF_8_String (JSON_Result.Error.Message);
      end if;

      Payload := JSON_Result.Value;

      --  Read accepts any JSON value, but the object accessors below require an object.
      if Payload.Kind /= JSON.JSON_Object_Type then
         raise Gcode_Bad_Inputs_Error with "JSON must be an object.";
      end if;

      if not Payload.Has_Field ("Kind") then
         raise Gcode_Bad_Inputs_Error with "Kind field is missing from JSON.";
      end if;

      if Payload.Get ("Kind").Kind /= JSON.JSON_String_Type then
         raise Gcode_Bad_Inputs_Error with "Kind field is not string in JSON.";
      end if;

      --  TODO: Does Ada provide some way to get the range of an anonymous component subtype instead of hardcoding
      --  constants below?

      if Payload.Get ("Kind") = "No_Shaper" then
         Validate_Object_Fields (Payload, ["Kind"]);
         return (Kind => No_Shaper, No_Shaper => (null record));
      elsif Payload.Get ("Kind") = "Zero_Vibration"
        or else Payload.Get ("Kind") = "Modified_Zero_Vibration"
        or else Payload.Get ("Kind") = "Extra_Insensitive"
      then
         declare
            Mode : constant User_Config_Input_Shaping_Mode := Parse_Mode (Payload);
         begin
            case Mode.Kind is
               when ZV  =>
                  return (Kind => ZV, ZV => Mode.ZV);

               when MZV =>
                  return (Kind => MZV, MZV => Mode.MZV);

               when EI  =>
                  return (Kind => EI, EI => Mode.EI);
            end case;
         end;
      elsif Payload.Get ("Kind") = "Two_Mode" then
         Validate_Object_Fields (Payload, ["Kind", "Selected", "First_Mode", "Second_Mode"]);

         return
           (Kind     => Two_Mode,
            Two_Mode =>
              (First_Mode => Get_Mode (Payload, "First_Mode"), Second_Mode => Get_Mode (Payload, "Second_Mode")));
      elsif Payload.Get ("Kind") = "Pressure_Advance" then
         Validate_Object_Fields
           (Payload,
            ["Kind",
             "Selected",
             "Pressure_Advance_Time",
             "Pressure_Advance_Smooth_Time",
             "Smooth_Added_Part_Only",
             "Smoothing_Levels"]);

         return
           (Kind             => Pressure_Advance,
            Pressure_Advance =>
              (Pressure_Advance_Time        =>
                 Get_Dimensionless (Payload, "Pressure_Advance_Time", -1.0E100, 1.0E100) * s,
               Pressure_Advance_Smooth_Time =>
                 Get_Dimensionless (Payload, "Pressure_Advance_Smooth_Time", 0.0, 0.2) * s,
               Smooth_Added_Part_Only       => Get_Boolean (Payload, "Smooth_Added_Part_Only"),
               Smoothing_Levels             =>
                 User_Config_Integer (Get_Integer (Payload, "Smoothing_Levels", 1, 10))));
      else
         raise Gcode_Bad_Inputs_Error with "Unknown shaper kind in JSON.";
      end if;
   exception
      when Constraint_Error =>
         raise Gcode_Bad_Inputs_Error
           with
             "JSON contains a value outside the allowed range, this is a bug in Prunt, the out of range value should"
             & " have been caught earlier.";
   end Parse_Axial_Shaper_Config;

   procedure Report_Config_Errors
     (Shaping_Config                : User_Config;
      Pressure_Advance_Allowed_Axes : Pressure_Advance_Axis_Set;
      Report_Config_Error           : access procedure (Path : Config.Config_Path; Message : Virtual_String)) is
   begin
      for Axis in Axis_Name loop
         declare
            Method : User_Config_Input_Shaping_Method renames Shaping_Config.Input_Shaping (Axis);
         begin
            if Method.Kind = Pressure_Advance and then not Pressure_Advance_Allowed_Axes (Axis) then
               Report_Config_Error
                 (My_Config_Paths.Root.Input_Shaping (Axis).Kind,
                  "Pressure advance is not supported on an axis that shares a motor with another axis.");
            end if;

            case Method.Kind is
               when ZV | MZV | EI                =>
                  declare
                     Message : constant String := Frequency_Error (Method);
                  begin
                     if Message /= "" then
                        Report_Config_Error
                          ((case Method.Kind is
                              when ZV                                      =>
                                My_Config_Paths.Root.Input_Shaping (Axis).ZV.Shaper_Frequency,
                              when MZV                                     =>
                                My_Config_Paths.Root.Input_Shaping (Axis).MZV.Shaper_Frequency,
                              when EI                                      =>
                                My_Config_Paths.Root.Input_Shaping (Axis).EI.Shaper_Frequency,
                              when No_Shaper | Two_Mode | Pressure_Advance =>
                                raise Program_Error with "A shaper without one frequency."),
                           +Message);
                     end if;
                  end;

               when Two_Mode                     =>
                  declare
                     First_Message  : constant String :=
                       Mode_Frequency_Error (Build_Mode_Parameters (Method.Two_Mode.First_Mode), In_Two_Mode => True);
                     Second_Message : constant String :=
                       Mode_Frequency_Error (Build_Mode_Parameters (Method.Two_Mode.Second_Mode), In_Two_Mode => True);
                  begin
                     if First_Message /= "" then
                        Report_Config_Error
                          ((case Method.Two_Mode.First_Mode.Kind is
                              when ZV  =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.ZV.Shaper_Frequency,
                              when MZV =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.MZV.Shaper_Frequency,
                              when EI  =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.First_Mode.EI.Shaper_Frequency),
                           +First_Message);
                     end if;

                     if Second_Message /= "" then
                        Report_Config_Error
                          ((case Method.Two_Mode.Second_Mode.Kind is
                              when ZV  =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.ZV.Shaper_Frequency,
                              when MZV =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.MZV.Shaper_Frequency,
                              when EI  =>
                                My_Config_Paths.Root.Input_Shaping (Axis).Two_Mode.Second_Mode.EI.Shaper_Frequency),
                           +Second_Message);
                     end if;
                  end;

               when No_Shaper | Pressure_Advance =>
                  null;
            end case;
         end;
      end loop;
   end Report_Config_Errors;

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      Config_Saving_Module_Instance_Ref : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Config_Saving_Module.Module_Instance'Tag);
      Config_Saver                      : Config_Saving_Module.Config_Saver'Class renames
        Config_Saving_Module.Config_Saver'Class (Config_Saving_Module_Instance_Ref.Get.Element.all);
      Kinematics_Module_Instance_Ref    : constant My_Modules.Module_Instance_Shared_Pointers.Ref :=
        Get_Other_Instance (Kinematics_Module.Module_Instance'Tag);
      Kinematics_Module_Instance        : Kinematics_Module.Module_Instance_Interface'Class renames
        Kinematics_Module.Module_Instance_Interface'Class (Kinematics_Module_Instance_Ref.Get.Element.all);
      Pressure_Advance_Allowed_Axes     : Pressure_Advance_Axis_Set;
   begin
      for Axis in Axis_Name loop
         Pressure_Advance_Allowed_Axes (Axis) := Kinematics_Module_Instance.Axis_Is_Motor_Separable (Axis);
      end loop;

      Report_Config_Errors (Parsed_Config, Pressure_Advance_Allowed_Axes, Report_Config_Error);

      return Result : Module_Instance do
         Config_Saver.Register_For_Saving (Config_Data);
         Result.Initialize (Parsed_Config, Config_Data, Pressure_Advance_Allowed_Axes);
      end return;
   end Create;

   protected body Module_Instance is
      procedure Initialize
        (Config_In                        : User_Config;
         Config_Data_In                   : Prunt.Config.Config_Data;
         Pressure_Advance_Allowed_Axes_In : Pressure_Advance_Axis_Set) is
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
         Pressure_Advance_Allowed_Axes := Pressure_Advance_Allowed_Axes_In;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Self_Ref := Self_Ref_In;
      end Start;

      procedure Apply_Runtime_Config
        (Updates : Input_Shaping_Update_Maps.Map; Write_Scopes : Prunt.Config.Config_Data_Path_Vectors.Vector)
      is
         Changed_Data : Prunt.Config.Config_Data := Prunt.Config.Restrict_Writes (Config_Data, Write_Scopes);
      begin
         for Update in Updates.Iterate loop
            Config.Input_Shaping (Update.Key) := Update.Element;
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

      function Stored_Pressure_Advance (Axis : Axis_Name) return User_Config_Input_Shaping_Pressure_Advance is
         Advance     : constant Dimensionless :=
           Prunt.Config.Get (Config_Data, Pressure_Advance_Field_Path (Axis, Advance_Time));
         Smooth      : constant Dimensionless :=
           Prunt.Config.Get (Config_Data, Pressure_Advance_Field_Path (Axis, Smooth_Time));
         Added_Only  : constant Boolean :=
           Prunt.Config.Get (Config_Data, Pressure_Advance_Field_Path (Axis, Added_Part_Only));
         Level_Count : constant Long_Long_Integer :=
           Prunt.Config.Get (Config_Data, Pressure_Advance_Field_Path (Axis, Levels));
      begin
         --  The settings of every kind of shaper are stored whichever kind is selected, so these can be read while
         --  another kind is. They are clamped to the ranges of the components, as when the configuration is converted.
         return
           (Pressure_Advance_Time        => Time'Min (1.0E100 * s, Time'Max (-1.0E100 * s, Advance * s)),
            Pressure_Advance_Smooth_Time => Time'Min (0.2 * s, Time'Max (0.0 * s, Smooth * s)),
            Smooth_Added_Part_Only       => Added_Only,
            Smoothing_Levels             =>
              User_Config_Integer (Long_Long_Integer'Min (10, Long_Long_Integer'Max (1, Level_Count))));
      end Stored_Pressure_Advance;

      function Get_Current_Axial_Shapers return Prunt.Input_Shapers.Axial_Shaper_Parameters is
      begin
         return [for Axis in Axis_Name => Build_Shaper_Parameters (Config.Input_Shaping (Axis))];
      end Get_Current_Axial_Shapers;

      function Pressure_Advance_Is_Allowed (Axis : Axis_Name) return Boolean is
      begin
         return Pressure_Advance_Allowed_Axes (Axis);
      end Pressure_Advance_Is_Allowed;
   end Module_Instance;

   procedure Configure_Input_Shaping
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String;
      X        : Gcode_Optional_String;
      Y        : Gcode_Optional_String;
      Z        : Gcode_Optional_String;
      E        : Gcode_Optional_String)
   is
      Updated_Configs : Input_Shaping_Update_Maps.Map := [];
      Updated         : Boolean := False;
      New_Shapers     : Prunt.Input_Shapers.Axial_Shaper_Parameters :=
        Planner.Get_Last_Kinematic_Parameters.Axial_Shapers;
      Instance        : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);

      procedure Handle_Axis (Axis : Axis_Name; Value : Gcode_Optional_String);

      procedure Handle_Axis (Axis : Axis_Name; Value : Gcode_Optional_String) is
         Method : User_Config_Input_Shaping_Method;
      begin
         if Value.Present then
            Method := Parse_Axial_Shaper_Config (Value.Value);
            if Method.Kind = Pressure_Advance and then not Instance.Pressure_Advance_Is_Allowed (Axis) then
               raise Gcode_Bad_Inputs_Error
                 with "Pressure advance is not supported on an axis that shares a motor with another axis.";
            end if;
            declare
               Message : constant String := Frequency_Error (Method);
            begin
               if Message /= "" then
                  raise Gcode_Bad_Inputs_Error with Message;
               end if;
            end;
            Updated_Configs.Insert (Axis, Method);
            New_Shapers (Axis) := Build_Shaper_Parameters (Method);
            Updated := True;
         end if;
      exception
         when Error : Gcode_Bad_Inputs_Error =>
            raise Gcode_Bad_Inputs_Error
              with "Invalid " & Axis'Image & " payload: " & Ada.Exceptions.Exception_Message (Error);
      end Handle_Axis;
   begin
      if P /= "Prunt" then
         raise Gcode_Bad_Inputs_Error with "The P parameter must be set to ""Prunt"".";
      end if;

      Handle_Axis (X_Axis, X);
      Handle_Axis (Y_Axis, Y);
      Handle_Axis (Z_Axis, Z);
      Handle_Axis (E_Axis, E);

      --  Applying a change to an overridden field at the end of the block would raise outside of g-code handling. Only
      --  the fields which the change writes matter, so an override of the settings of another kind of shaper is left
      --  intact.
      for Update in Updated_Configs.Iterate loop
         for Path of
           Method_Config_Paths (Input_Shaping_Update_Maps.Key (Update), Input_Shaping_Update_Maps.Element (Update))
         loop
            if Instance.Is_Overridden (Path) then
               raise Gcode_Bad_Inputs_Error
                 with
                   "The "
                   & Input_Shaping_Update_Maps.Key (Update)'Image
                   & " input shaper is fixed by a configuration override and cannot be changed.";
            end if;
         end loop;
      end loop;

      if Updated then
         Planner.Flush_And_Change_Kinematic_Parameters
           (Params     => (Planner.Get_Last_Kinematic_Parameters with delta Axial_Shapers => New_Shapers),
            Extra_Data =>
              Input_Shaping_Config_Update'
                (Module_Instance_Ref => Self_Ref,
                 Updated_Configs     => Updated_Configs,
                 Write_Scopes        => Changed_Axis_Paths (Updated_Configs)));
      end if;
   end Configure_Input_Shaping;

   function Pressure_Advance_Report (E_Shaper : Prunt.Input_Shapers.Shaper_Parameters) return Virtual_String is
   begin
      case E_Shaper.Kind is
         when Prunt.Input_Shapers.Pressure_Advance                                       =>
            declare
               Value : constant Dimensionless := E_Shaper.Pressure_Advance_Time / s;
               Image : constant String := (if Value < 0.0 then "-" & Number_Image (-Value) else Number_Image (Value));
               --  Number_Image only shows positive values in full.
            begin
               return +("M900: K = " & Image & " s");
            end;

         when Prunt.Input_Shapers.No_Shaper                                              =>
            return "M900: K = 0 s (the E axis has no pressure advance shaper)";

         when Prunt.Input_Shapers.Single_Mode_Shaper_Kind | Prunt.Input_Shapers.Two_Mode =>
            return "M900: K = 0 s (the E axis uses an input shaper)";
      end case;
   end Pressure_Advance_Report;

   procedure Pressure_Advance_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      K        : Gcode_Optional_Float;
      T        : Gcode_Arguments.Argument_Integer := 0)
   is
      Instance    : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
      New_Shapers : Prunt.Input_Shapers.Axial_Shaper_Parameters := Planner.Get_Last_Kinematic_Parameters.Axial_Shapers;
      Current     : constant Prunt.Input_Shapers.Shaper_Parameters := New_Shapers (E_Axis);
      --  The planner's shapers include changes which are queued but not yet applied to the configuration.
      Settings    : User_Config_Input_Shaping_Pressure_Advance;
      Scopes      : Config.Config_Data_Path_Vectors.Vector := [Pressure_Advance_Field_Path (E_Axis, Advance_Time)];
      --  Only the time is recorded, so that an override of the smoothing settings does not stop M900.
   begin
      Validate_Tool_Zero (T);

      if not K.Present then
         Planner.Flush (Gcode_Message_Event'(Message => Pressure_Advance_Report (Current)));
         return;
      end if;

      --  Written as a negated membership so that NaN is refused.
      if not (K.Value in -1.0E100 .. 1.0E100) then
         raise Gcode_Bad_Inputs_Error with "K is outside the allowed range.";
      end if;

      case Current.Kind is
         when Prunt.Input_Shapers.Pressure_Advance                                       =>
            if Current.Pressure_Advance_Time = K.Value * s then
               return;
            end if;
            Settings :=
              (Pressure_Advance_Time        => K.Value * s,
               Pressure_Advance_Smooth_Time => Current.Pressure_Advance_Smooth_Time,
               Smooth_Added_Part_Only       => Current.Pressure_Advance_Smooth_Added_Part_Only,
               Smoothing_Levels             => User_Config_Integer (Current.Pressure_Advance_Smooth_Levels));

         when Prunt.Input_Shapers.No_Shaper                                              =>
            if K.Value = 0.0 then
               return;
            elsif not Instance.Pressure_Advance_Is_Allowed (E_Axis) then
               raise Gcode_Bad_Inputs_Error
                 with "Pressure advance is not supported on an axis that shares a motor with another axis.";
            end if;
            Settings := (Instance.Stored_Pressure_Advance (E_Axis) with delta Pressure_Advance_Time => K.Value * s);
            Scopes.Append (Kind_Selection_Path (E_Axis));

         when Prunt.Input_Shapers.Single_Mode_Shaper_Kind | Prunt.Input_Shapers.Two_Mode =>
            if K.Value = 0.0 then
               return;
            end if;
            raise Gcode_Bad_Inputs_Error
              with "The E axis uses an input shaper, so M900 cannot set pressure advance. Use M493 to change it.";
      end case;

      --  Applying a change to an overridden field at the end of the block would raise outside of g-code handling.
      for Path of Scopes loop
         if Instance.Is_Overridden (Path) then
            raise Gcode_Bad_Inputs_Error
              with "E axis pressure advance is fixed by a configuration override and cannot be changed.";
         end if;
      end loop;

      declare
         Method : constant User_Config_Input_Shaping_Method :=
           (Kind => Pressure_Advance, Pressure_Advance => Settings);
      begin
         New_Shapers (E_Axis) := Build_Shaper_Parameters (Method);
         Planner.Flush_And_Change_Kinematic_Parameters
           (Params     => (Planner.Get_Last_Kinematic_Parameters with delta Axial_Shapers => New_Shapers),
            Extra_Data =>
              Input_Shaping_Config_Update'
                (Module_Instance_Ref => Self_Ref, Updated_Configs => [E_Axis => Method], Write_Scopes => Scopes));
      end;
   end Pressure_Advance_Settings;

end Prunt.Default_Modules.Input_Shapers;
