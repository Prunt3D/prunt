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

pragma Extensions_Allowed (On);

with Prunt.Config;
with Prunt.Module_Types; use Prunt.Module_Types;

generic
package Prunt.Default_Modules.Basic_Config is

   type Module_Instance_Interface is synchronized interface;

   procedure Disable_Prunt (This : in out Module_Instance_Interface) is abstract;
   --  Persistently disable machine operation by saving Prunt.Enabled as False.

   function Prunt_Is_Disabled (This : Module_Instance_Interface) return Boolean is abstract;
   --  Return True when machine operation has been disabled.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   type User_Config_Prunt is record
      --  General settings for Prunt.

      Enabled : Boolean := False;
      --  Master switch for your printer. Leave this off while you set up your motors, heaters, thermistors, and
      --  kinematics, then turn it on once everything is configured and double-checked.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Prunt : User_Config_Prunt := (others => <>) with Annotate => (Prunt_Config, Category, "machine", "Machine", 10);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String))
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config and Config_Data, and report a configuration error while Prunt is disabled.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      procedure Initialize (Config_In : User_Config; Config_Data_In : Prunt.Config.Config_Data);

      overriding
      procedure Disable_Prunt;

      overriding
      function Prunt_Is_Disabled return Boolean;
   private
      Self_Ref    : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Config      : User_Config;
      Config_Data : Prunt.Config.Config_Data;
   end Module_Instance;

end Prunt.Default_Modules.Basic_Config;
