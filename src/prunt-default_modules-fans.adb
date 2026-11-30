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

with Ada.Strings;       use Ada.Strings;
with Ada.Strings.Fixed; use Ada.Strings.Fixed;
with Prunt.Default_Modules.Fans.Status_Keys;

package body Prunt.Default_Modules.Fans is

   pragma Extensions_Allowed (On);

   package My_Status_Keys is new Status_Keys;

   use type Gcode_Arguments.Argument_Integer;

   function Valid_Fan_Indices return Virtual_String is
   begin
      return Result : Virtual_String := "" do
         for F in Fan_Name loop
            if Result /= "" then
               Result.Append (", ");
            end if;

            Result.Append (+Trim (Fan_Hardware (F).Gcode_Index'Image, Both));
            Result.Append (" (");
            Result.Append (+F'Image);
            Result.Append (")");
         end loop;
      end return;
   end Valid_Fan_Indices;

   function Valid_Fan_Names return Virtual_String is
   begin
      return Result : Virtual_String := "" do
         for F in Fan_Name loop
            if Result /= "" then
               Result.Append (", ");
            end if;

            Result.Append (+F'Image);
         end loop;
      end return;
   end Valid_Fan_Names;

   function PWM_Frequency (Config : User_Config_Fan) return Frequency is
   begin
      case Config.Fixed_Kind is
         when Fixed_Switching_Kind            =>
            return Config.Fixed_Switching.PWM_Frequency;

         when Low_Or_High_Side_Switching_Kind =>
            case Config.Low_Or_High_Side_Switching.Kind is
               when Low_Side_Switching  =>
                  return Config.Low_Or_High_Side_Switching.Low_Side_Switching.PWM_Frequency;

               when High_Side_Switching =>
                  return Config.Low_Or_High_Side_Switching.High_Side_Switching.PWM_Frequency;
            end case;
      end case;
   end PWM_Frequency;

   function Create
     (Parsed_Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter)
      return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Parsed_Config, Status_Emitter);
      end return;
   end Create;

   overriding
   procedure Process (This : Fan_Speed_Change; Last_Command_Index : Command_Index) is
      pragma Unreferenced (Last_Command_Index);
   begin
      Fan_Hardware (This.Fan).Set_Duty_Cycle
        (This.Fan, (if This.Invert then 1.0 - This.Duty_Cycle else This.Duty_Cycle));
      This.Speed_Status.Set_Value (This.Duty_Cycle);
   end Process;

   protected body Module_Instance is
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter) is
      begin
         Config := Config_In;

         for F in Fan_Name loop
            Speed_Status_Setters (F) := Status_Emitter_In.Get_Lock_Free_Setter (My_Status_Keys.Speed (F));
         end loop;
      end Initialize;

      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Self_Ref := Self_Ref_In;

         for F in Fan_Name loop
            case Fan_Hardware (F).Kind is
               when Fixed_Switching_Kind            =>
                  Fan_Hardware (F).Reconfigure_Fixed_Switching_Fan (F, PWM_Frequency (Config.Fans (F)));

               when Low_Or_High_Side_Switching_Kind =>
                  Fan_Hardware (F).Reconfigure_Low_Or_High_Side_Switching_Fan
                    (F,
                     PWM_Frequency (Config.Fans (F)),
                     Config.Fans (F).Low_Or_High_Side_Switching.Kind = High_Side_Switching);
            end case;

            if Config.Fans (F).Control_Method.Kind = Always_On then
               declare
                  Duty_Cycle : constant PWM_Scale := Config.Fans (F).Control_Method.Always_On.Duty_Cycle;
               begin
                  Fan_Hardware (F).Set_Duty_Cycle
                    (F, (if Config.Fans (F).Invert_PWM_Output then 1.0 - Duty_Cycle else Duty_Cycle));
                  Speed_Status_Setters (F).Set_Value (Duty_Cycle);
               end;
            else
               Fan_Hardware (F).Set_Duty_Cycle (F, (if Config.Fans (F).Invert_PWM_Output then 1.0 else 0.0));
               Speed_Status_Setters (F).Set_Value (0.0);
            end if;
         end loop;
      end Start;

      function Prepare_Fan_Speed_Change (Fan : Fan_Name; Speed : Dimensionless) return Fan_Speed_Change is
      begin
         if Config.Fans (Fan).Control_Method.Kind /= Dynamic_Duty_Cycle then
            raise Gcode_Bad_Inputs_Error
              with "Fan " & Fan'Image & " is not configured for dynamic duty cycle operation.";
         end if;

         if Speed < 0.0 then
            raise Gcode_Bad_Inputs_Error with "Speed must not be less than 0.";
         end if;

         if Speed > 255.0 then
            raise Gcode_Bad_Inputs_Error with "Speed must not be greater than 255.";
         end if;

         declare
            Duty_Cycle : PWM_Scale :=
              Speed / 255.0 * Config.Fans (Fan).Control_Method.Dynamic_Duty_Cycle.Maximum_Duty_Cycle;
         begin
            if Duty_Cycle < Config.Fans (Fan).Control_Method.Dynamic_Duty_Cycle.Disable_Below then
               Duty_Cycle := 0.0;
            end if;

            return
              Fan_Speed_Change'
                (Fan          => Fan,
                 Invert       => Config.Fans (Fan).Invert_PWM_Output,
                 Duty_Cycle   => Duty_Cycle,
                 Speed_Status => Speed_Status_Setters (Fan));
         end;
      end Prepare_Fan_Speed_Change;

      function Default_Fan return Fan_Name is
      begin
         return Config.Gcode_Defaults.Default_Fan;
      end Default_Fan;

      function Fan_Has_Dynamic_Duty_Cycle (Fan : Fan_Name) return Boolean is
      begin
         return Config.Fans (Fan).Control_Method.Kind = Dynamic_Duty_Cycle;
      end Fan_Has_Dynamic_Duty_Cycle;

      function Fan_Is_Inverted (Fan : Fan_Name) return Boolean is
      begin
         return Config.Fans (Fan).Invert_PWM_Output;
      end Fan_Is_Inverted;

      function Prepare_Duty_Cycle_Change (Fan : Fan_Name; Duty_Cycle : PWM_Scale) return Fan_Speed_Change is
      begin
         if Config.Fans (Fan).Control_Method.Kind /= Dynamic_Duty_Cycle then
            raise Constraint_Error with "Fan " & Fan'Image & " is not configured for dynamic duty cycle operation.";
         end if;

         return
           Fan_Speed_Change'
             (Fan          => Fan,
              Invert       => Config.Fans (Fan).Invert_PWM_Output,
              Duty_Cycle   => Duty_Cycle,
              Speed_Status => Speed_Status_Setters (Fan));
      end Prepare_Duty_Cycle_Change;
   end Module_Instance;

   procedure Set_Fan_Duty_Cycle_Now
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Fan : Fan_Name; Duty_Cycle : PWM_Scale)
   is
      This : Module_Instance renames Module_Instance (Self_Ref.Get.Element.all);
   begin
      --  Applied outside the module's lock, as queued fan changes are.
      This.Prepare_Duty_Cycle_Change (Fan, Duty_Cycle).Process (Last_Command_Index => 0);
   end Set_Fan_Duty_Cycle_Now;

   procedure Set_Fan_Speed_For_Default_Fan
     (This : Module_Instance; Planner : Planner_Interface'Class; S : Dimensionless := 255.0) is
   begin
      Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (This.Default_Fan, S));
   end Set_Fan_Speed_For_Default_Fan;

   procedure Set_Fan_Speed
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Gcode_Arguments.Argument_Integer;
      S       : Dimensionless := 255.0) is
   begin
      for F in Fan_Name when Fan_Hardware (F).Gcode_Index = P loop
         --  There is a predicate on the Fan_Hardware type to avoid duplicate indices. A vendor could bypass this but
         --  it's not our problem at that point.
         Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (F, S));
         return;
      end loop;

      raise Gcode_Bad_Inputs_Error
        with Conversions.To_UTF_8_String ("Fan index not known. Valid fan indices: " & Valid_Fan_Indices);
   end Set_Fan_Speed;

   procedure Set_Fan_Speed
     (This : Module_Instance; Planner : Planner_Interface'Class; P : Virtual_String; S : Dimensionless := 255.0)
   is
      Fan : Fan_Name;
   begin
      begin
         Fan := Fan_Name'Value (Conversions.To_UTF_8_String (P));
      exception
         when Constraint_Error =>
            raise Gcode_Bad_Inputs_Error
              with Conversions.To_UTF_8_String ("Fan name not known. Valid fan names: " & Valid_Fan_Names);
      end;

      Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (Fan, S));
   end Set_Fan_Speed;

   procedure Turn_Off_Default_Fan (This : Module_Instance; Planner : Planner_Interface'Class) is
   begin
      Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (This.Default_Fan, 0.0));
   end Turn_Off_Default_Fan;

   procedure Turn_Off_Fan
     (This : Module_Instance; Planner : Planner_Interface'Class; P : Gcode_Arguments.Argument_Integer) is
   begin
      for F in Fan_Name when Fan_Hardware (F).Gcode_Index = P loop
         --  There is a predicate on the Fan_Hardware type to avoid duplicate indices. A vendor could bypass this but
         --  it's not our problem at that point.
         Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (F, 0.0));
         return;
      end loop;

      raise Gcode_Bad_Inputs_Error
        with Conversions.To_UTF_8_String ("Fan index not known. Valid fan indices: " & Valid_Fan_Indices);
   end Turn_Off_Fan;

   procedure Turn_Off_Fan (This : Module_Instance; Planner : Planner_Interface'Class; P : Virtual_String) is
      Fan : Fan_Name;
   begin
      begin
         Fan := Fan_Name'Value (Conversions.To_UTF_8_String (P));
      exception
         when Constraint_Error =>
            raise Gcode_Bad_Inputs_Error
              with Conversions.To_UTF_8_String ("Fan name not known. Valid fan names: " & Valid_Fan_Names);
      end;

      Planner.Add_Corner_Data (This.Prepare_Fan_Speed_Change (Fan, 0.0));
   end Turn_Off_Fan;

end Prunt.Default_Modules.Fans;
