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

with Ada.Real_Time;
with Ada.Strings;
with Ada.Strings.Fixed;
with Prunt.Default_Modules.Thermistors.Config_Paths;

package body Prunt.Default_Modules.Thermistors is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;

   use type Ada.Real_Time.Time;
   use type Prunt.Thermistors.Thermistor_Kind;

   function Build_Schema return Config.Config_Property_Maps.Map is separate;

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config is separate;

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config) is separate;

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector is separate;

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map is
      pragma Unreferenced (This);
   begin
      return
        ["Temperature" =>
           [for T in Thermistor_Name use+T'Image =>
              (Kind        => Status_Manager.Real_Kind,
               Unit        => "°C",
               Description => "Measured temperature of thermistor " & (+T'Image),
               Condition   => "")]];
   end Status_Schema;

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier) is separate;

   function To_Thermistor_Parameters (Config : User_Config_Thermistor) return Prunt.Thermistors.Thermistor_Parameters
   is
   begin
      case Config.Sensor_Model.Kind is
         when Disabled                      =>
            return
              (Kind                => Prunt.Thermistors.Disabled_Kind,
               Minimum_Temperature => Config.Minimum_Temperature,
               Maximum_Temperature => Config.Maximum_Temperature);

         when ATC_Semitec_104GT_2           =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 8.0965E-4,
               SH_B                    => 2.1163E-4,
               SH_C                    => 7.0742E-8,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when ATC_Semitec_104NT_4_R025H42G  =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 7.9582E-4,
               SH_B                    => 2.1360E-4,
               SH_C                    => 6.4830E-8,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when EPCOS_100K_B57560G104F        =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 7.2213E-4,
               SH_B                    => 2.1676E-4,
               SH_C                    => 8.9293E-8,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when Generic_3950                  =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 7.9347E-4,
               SH_B                    => 2.0076E-4,
               SH_C                    => 1.6328E-7,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when Slice_Engineering_450         =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 3.0553E-4,
               SH_B                    => 2.1171E-4,
               SH_C                    => 1.1962E-7,
               SH_Reference_Resistance => 500_000.0 * ohm);

         when TDK_NTCG104LH104JT1           =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 9.7639E-4,
               SH_B                    => 1.9688E-4,
               SH_C                    => 7.2671E-8,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when Honeywell_100K_135_104LAG_J01 =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 4.5695E-4,
               SH_B                    => 2.5163E-4,
               SH_C                    => 0.0,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when NTC_100K_MGB18_104F39050L32   =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => 5.4598E-4,
               SH_B                    => 2.4390E-4,
               SH_C                    => 0.0,
               SH_Reference_Resistance => 100_000.0 * ohm);

         when PT_1000_PT_385                =>
            return
              (Kind                => Prunt.Thermistors.Callendar_Van_Dusen_Kind,
               Minimum_Temperature => Config.Minimum_Temperature,
               Maximum_Temperature => Config.Maximum_Temperature,
               CVD_R0              => 1000.0 * ohm,
               CVD_A               => 3.9083E-3,
               CVD_B               => -5.775E-7);

         when PT_1000_PT_392                =>
            return
              (Kind                => Prunt.Thermistors.Callendar_Van_Dusen_Kind,
               Minimum_Temperature => Config.Minimum_Temperature,
               Maximum_Temperature => Config.Maximum_Temperature,
               CVD_R0              => 1000.0 * ohm,
               CVD_A               => 3.9827E-3,
               CVD_B               => -5.875E-7);

         when Custom_Steinhart_Hart         =>
            return
              (Kind                    => Prunt.Thermistors.Steinhart_Hart_Kind,
               Minimum_Temperature     => Config.Minimum_Temperature,
               Maximum_Temperature     => Config.Maximum_Temperature,
               SH_A                    => Config.Sensor_Model.Custom_Steinhart_Hart.A,
               SH_B                    => Config.Sensor_Model.Custom_Steinhart_Hart.B,
               SH_C                    => Config.Sensor_Model.Custom_Steinhart_Hart.C,
               SH_Reference_Resistance => Config.Sensor_Model.Custom_Steinhart_Hart.Reference_Resistance);

         when Custom_Callendar_Van_Dusen    =>
            return
              (Kind                => Prunt.Thermistors.Callendar_Van_Dusen_Kind,
               Minimum_Temperature => Config.Minimum_Temperature,
               Maximum_Temperature => Config.Maximum_Temperature,
               CVD_R0              => Config.Sensor_Model.Custom_Callendar_Van_Dusen.R0,
               CVD_A               => Config.Sensor_Model.Custom_Callendar_Van_Dusen.A,
               CVD_B               => Config.Sensor_Model.Custom_Callendar_Van_Dusen.B);
      end case;
   end To_Thermistor_Parameters;

   procedure Log_Temperatures (Enabled_Thermistors : Thermistor_Enabled_Array; Requires_Fresh : Boolean) is
      use Ada.Strings;
      use Ada.Strings.Fixed;

      Found_Enabled_Thermistor : Boolean := False;
   begin
      My_Logger.Log ("Temperatures:");

      for T in Thermistor_Name loop
         if Enabled_Thermistors (T) then
            Found_Enabled_Thermistor := True;
            My_Logger.Log
              ((+T'Image)
               & ": "
               & (+Trim
                     (Dimensionless'Image (Thermistor_Hardware (T).Get_Temperature (T, Requires_Fresh) / celsius),
                      Both))
               & " °C");
         end if;
      end loop;

      if not Found_Enabled_Thermistor then
         My_Logger.Log ("No thermistors are enabled.");
      end if;
   end Log_Temperatures;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class is
   begin
      return
        Config.Versioned_Config_Schema'
          (Version => 1, Module_Instance_Tag => Module_Instance'Tag, Top_Level_Items => Build_Schema);
   end Config_Schema;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   is
      pragma Unreferenced (This, Get_Other_Instance);

      Parsed_Config : constant User_Config := Config_Data_To_User_Config (Config_Data);
   begin
      return Result : Module_Instance do
         Result.Initialize (Parsed_Config, Status_Emitter);

         for T in Thermistor_Name loop
            if Parsed_Config.Thermistors (T).Sensor_Model.Kind /= Disabled then
               if Parsed_Config.Thermistors (T).Minimum_Temperature
                 >= Parsed_Config.Thermistors (T).Maximum_Temperature
               then
                  Report_Config_Error
                    (My_Config_Paths.Root.Thermistors (T).Maximum_Temperature,
                     "Maximum temperature must be greater than minimum temperature.");
               elsif Parsed_Config.Thermistors (T).Minimum_Temperature <= Prunt.Thermistors.Absolute_Zero then
                  Report_Config_Error
                    (My_Config_Paths.Root.Thermistors (T).Minimum_Temperature,
                     "Minimum temperature must be above absolute zero.");
               else
                  declare
                     Params : constant Prunt.Thermistors.Thermistor_Parameters :=
                       To_Thermistor_Parameters (Parsed_Config.Thermistors (T));
                  begin
                     if Params.Kind = Prunt.Thermistors.Steinhart_Hart_Kind
                       and then not Prunt.Thermistors.Steinhart_Hart_Model_Is_Valid (Params)
                     then
                        Report_Config_Error
                          (My_Config_Paths.Root.Thermistors (T).Sensor_Model.Path,
                           "The Steinhart-Hart model must be monotonic and produce resistance between 1.0E-100 and "
                           & "1.0E100 ohm throughout the configured temperature range, on the part of the curve that "
                           & "holds the reference resistance if B and C have opposite signs.");
                     elsif Params.Kind = Prunt.Thermistors.Callendar_Van_Dusen_Kind
                       and then not Prunt.Thermistors.Callendar_Van_Dusen_Model_Is_Valid (Params)
                     then
                        Report_Config_Error
                          (My_Config_Paths.Root.Thermistors (T).Sensor_Model.Path,
                           "The Callendar-Van Dusen model must be monotonic and produce resistance between 1.0E-100 "
                           & "and 1.0E100 ohm throughout the configured temperature range.");
                     end if;
                  end;
               end if;
            end if;
         end loop;
      end return;
   end Initialize;

   overriding
   procedure Process_After_Block (This : Temperature_Report_Event; Context : Block_End_Context'Class) is
      use Ada.Strings;
      use Ada.Strings.Fixed;

      Found_Enabled_Thermistor : Boolean := False;
   begin
      Context.Wait_For_Idle;
      Context.Log ("Temperatures:");

      for T in Thermistor_Name loop
         if This.Enabled_Thermistors (T) then
            Found_Enabled_Thermistor := True;
            Context.Log
              ((+T'Image)
               & ": "
               & (+Trim
                     (Dimensionless'Image
                        (Thermistor_Hardware (T).Get_Temperature (T, Requires_Fresh => True) / celsius),
                      Both))
               & " °C");
         end if;
      end loop;

      if not Found_Enabled_Thermistor then
         Context.Log ("No thermistors are enabled.");
      end if;
   end Process_After_Block;

   overriding
   procedure Process_After_Block (This : Temperature_Auto_Report_Event; Context : Block_End_Context'Class) is
      use Ada.Strings;
      use Ada.Strings.Fixed;
   begin
      Context.Wait_For_Idle;

      Module_Instance (This.Module_Instance_Ref.Get.Element.all).Set_Auto_Report_Interval (This.Interval);

      if This.Interval = 0.0 then
         Context.Log_If_Interactive ("Temperature logging stopped.");
      else
         --  Report the interval the reporter uses, which caps longer ones.
         Context.Log_If_Interactive
           (+("Temperature auto-reporting every "
              & Trim (Duration'Image (Duration'Min (This.Interval, Longest_Auto_Report_Interval)), Both)
              & " seconds started; reports will appear in the log."));
      end if;
   end Process_After_Block;

   task body Temperature_Reporter is
      Enabled_Thermistors_Ref        : Thermistor_Enabled_Array;
      Temperature_Status_Setters_Ref : Thermistor_Temperature_Status_Setters;
      Stop_Received                  : Boolean := False;
      Current_Auto_Report_Interval   : Duration := 0.0;
      Next_Status_Report             : Ada.Real_Time.Time := Ada.Real_Time.Time_First;
      Next_Auto_Report               : Ada.Real_Time.Time := Ada.Real_Time.Time_First;
   begin
      select
         accept Stop;
         Stop_Received := True;
      or
         accept Start
           (Enabled_Thermistors        : Thermistor_Enabled_Array;
            Temperature_Status_Setters : Thermistor_Temperature_Status_Setters)
         do
            Enabled_Thermistors_Ref := Enabled_Thermistors;
            Temperature_Status_Setters_Ref := Temperature_Status_Setters;
            Next_Status_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Status_Report_Period);
         end Start;
      end select;

      while not Stop_Received loop
         select
            accept Stop;
            Stop_Received := True;
         or
            accept Set_Auto_Report_Interval (Value : Duration) do
               Current_Auto_Report_Interval := Duration'Min (Value, Longest_Auto_Report_Interval);

               if Current_Auto_Report_Interval > 0.0 then
                  Next_Auto_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               end if;
            end Set_Auto_Report_Interval;
         or
            delay until Next_Status_Report;

            for T in Thermistor_Name loop
               if Enabled_Thermistors_Ref (T) then
                  Temperature_Status_Setters_Ref (T).Set_Value
                    (Thermistor_Hardware (T).Get_Temperature (T, Requires_Fresh => False) / celsius);
               else
                  Temperature_Status_Setters_Ref (T).Set_Value (0.0);
               end if;
            end loop;

            Next_Status_Report := Next_Status_Report + Ada.Real_Time.To_Time_Span (Status_Report_Period);
            if Ada.Real_Time.Clock > Next_Status_Report then
               Next_Status_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Status_Report_Period);
            end if;
         or
            when Current_Auto_Report_Interval > 0.0 =>
               delay until Next_Auto_Report;

               Log_Temperatures (Enabled_Thermistors_Ref, Requires_Fresh => False);

               Next_Auto_Report := Next_Auto_Report + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               if Ada.Real_Time.Clock > Next_Auto_Report then
                  Next_Auto_Report := Ada.Real_Time.Clock + Ada.Real_Time.To_Time_Span (Current_Auto_Report_Interval);
               end if;
         end select;
      end loop;
   end Temperature_Reporter;

   overriding
   procedure Finalize (Object : in out Temperature_Reporter_Wrapper) is
   begin
      select
         Object.Reporter.Stop;
      or
         delay Worker_Stop_Timeout;
         Abandon_Worker ("The thermistor temperature reporter");
      end select;
   exception
      when Tasking_Error =>
         --  A failed temperature read, such as a Hardware_Communication_Error, has already terminated the reporter and
         --  was reported by the task termination handler. Release must still succeed so the controller can reset the
         --  hardware.
         null;
   end Finalize;

   protected body Module_Instance is
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter) is
         function Make_Reporter_Task return Temperature_Reporter_Wrapper;

         function Make_Reporter_Task return Temperature_Reporter_Wrapper is
         begin
            return Result : Temperature_Reporter_Wrapper;
         end Make_Reporter_Task;
      begin
         Config := Config_In;

         for T in Thermistor_Name loop
            Temperature_Status_Setters (T) := Status_Emitter_In.Get_Lock_Free_Setter ("Temperature", +T'Image);
         end loop;

         Reporter.Set (Make_Reporter_Task'Access);
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Self_Ref := Self_Ref_In;

         for T in Thermistor_Name loop
            Thermistor_Hardware (T).Reconfigure (T, To_Thermistor_Parameters (Config.Thermistors (T)));
         end loop;

         Reporter.Get.Reporter.Start
           ([for T in Thermistor_Name => Config.Thermistors (T).Sensor_Model.Kind /= Disabled],
            Temperature_Status_Setters);
      end Start;

      function Thermistor_Is_Enabled_In_Config (Thermistor : Thermistor_Name) return Boolean is
      begin
         return Config.Thermistors (Thermistor).Sensor_Model.Kind /= Disabled;
      end Thermistor_Is_Enabled_In_Config;

      function Get_Thermistor_Parameters (Thermistor : Thermistor_Name) return Prunt.Thermistors.Thermistor_Parameters
      is
      begin
         return To_Thermistor_Parameters (Config.Thermistors (Thermistor));
      end Get_Thermistor_Parameters;

      function Get_Temperature (Thermistor : Thermistor_Name; Requires_Fresh : Boolean) return Temperature is
      begin
         return Thermistor_Hardware (Thermistor).Get_Temperature (Thermistor, Requires_Fresh);
      end Get_Temperature;

      procedure Set_Auto_Report_Interval (Value : Duration) is
      begin
         Reporter.Get.Reporter.Set_Auto_Report_Interval (Value);
      end Set_Auto_Report_Interval;

      function Get_Enabled_Thermistors return Thermistor_Enabled_Array is
      begin
         return [for T in Thermistor_Name => Config.Thermistors (T).Sensor_Model.Kind /= Disabled];
      end Get_Enabled_Thermistors;
   end Module_Instance;

   procedure Report_Temperatures
     (This : Module_Instance; Planner : Planner_Interface'Class; T : Gcode_Arguments.Argument_Integer := 0) is
   begin
      Validate_Tool_Zero (T);
      Planner.Flush (Temperature_Report_Event'(Enabled_Thermistors => This.Get_Enabled_Thermistors));
   end Report_Temperatures;

   procedure Set_Temperature_Auto_Report
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Planner : Planner_Interface'Class; S : Dimensionless)
   is
   begin
      if S = 0.0 then
         Planner.Flush (Temperature_Auto_Report_Event'(Module_Instance_Ref => Self_Ref, Interval => 0.0));
         return;
      end if;

      if S < 0.1 then
         raise Gcode_Bad_Inputs_Error with "Temperature auto-report interval must be 0.1 or higher.";
      end if;

      --  Release builds do not range check the conversion below. Dimensionless (Duration'Last) rounds up to the
      --  nearest Dimensionless above Duration'Last, hence >= rather than >.
      if S >= Dimensionless (Duration'Last) then
         raise Gcode_Bad_Inputs_Error
           with "Temperature auto-report interval must be less than" & Duration'Last'Image & ".";
      end if;

      Planner.Flush (Temperature_Auto_Report_Event'(Module_Instance_Ref => Self_Ref, Interval => Duration (S)));
   end Set_Temperature_Auto_Report;

end Prunt.Default_Modules.Thermistors;
