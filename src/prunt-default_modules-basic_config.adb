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

with Prunt.Default_Modules.Basic_Config.Config_Conversions;
with Prunt.Default_Modules.Basic_Config.Config_Paths;

package body Prunt.Default_Modules.Basic_Config is

   pragma Extensions_Allowed (On);

   package My_Config_Paths is new Config_Paths;
   package My_Config_Conversions is new Config_Conversions;

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String))
      return My_Modules.Module_Instance'Class is
   begin
      return Result : Module_Instance do
         Result.Initialize (Parsed_Config, Config_Data);
         if Module_Instance_Interface'Class (Result).Prunt_Is_Disabled then
            --  TODO: GCC bug above? Cast should not be required?
            Report_Config_Error
              (My_Config_Paths.Root.Prunt.Enabled,
               "Prunt is currently disabled. Enable after configuring all other settings.");
         end if;
      end return;
   end Create;

   protected body Module_Instance is
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class)
      is
         pragma Unreferenced (Planner);
      begin
         Self_Ref := Self_Ref_In;
      end Start;

      procedure Initialize (Config_In : User_Config; Config_Data_In : Prunt.Config.Config_Data) is
      begin
         Config := Config_In;
         Config_Data := Config_Data_In;
      end Initialize;

      procedure Disable_Prunt is
      begin
         Config.Prunt.Enabled := False;
         My_Config_Conversions.User_Config_To_Config_Data (Config_Data, Config);
         Config_Data.Save;
      end Disable_Prunt;

      function Prunt_Is_Disabled return Boolean is
      begin
         return not Config.Prunt.Enabled;
      end Prunt_Is_Disabled;
   end Module_Instance;

end Prunt.Default_Modules.Basic_Config;
