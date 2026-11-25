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

with Ada.Tags;
with Prunt.Config;
with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Finalization;
private with Prunt.Limited_Shared_Pointers;

generic
   Tachometer_Hardware : My_Controller_Generic_Types.Tachometer_Hardware_Parameters_Array_Type;
package Prunt.Default_Modules.Tachometers is

   use My_Controller_Generic_Types;

   type Module is new My_Modules.Module with null record;

   overriding
   function Config_Schema (This : Module) return Config.Versioned_Config_Schema'Class;
   --  Return the configuration schema.

   overriding
   function Gcode_Commands (This : Module) return Gcode_Command_Vectors.Vector;
   --  Return the supported G-code commands.

   overriding
   function Status_Schema (This : Module) return Status_Manager.Status_Group_Maps.Map;
   --  Return the status schema.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance with private;

   overriding
   procedure Finalize (This : in out Module_Instance) is null;

   overriding
   function Initialize
     (This                : Module;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Status_Emitter      : Status_Manager.Status_Emitter;
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class;
   --  Create a module instance.

   overriding
   procedure Gcode_Dispatch
     (This               : Module_Instance;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier);
   --  Dispatch a G-code command.

private

   Status_Report_Period : constant Duration := 0.5;

   type User_Config_Tachometer is record
      Enabled : Boolean := False;
      --  Enable RPM measurement on this tachometer input. When disabled, the input always reports `0 RPM`.

      Pulses_Per_Revolution : Dimensionless range 1.0E-100 .. 1.0E100 := 1.0;
      --  Number of electrical pulses the fan's tachometer wire outputs per full rotation.
      --
      --  Most standard 3-wire and 4-wire PC/3D-printer fans produce `2` pulses per revolution, so if your reported RPM
      --  reads twice as high as expected, set this to `2`.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Tachometer_Array is array (Tachometer_Name) of User_Config_Tachometer
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Tachometers : User_Config_Tachometer_Array := [others => <>] with
        Annotate => (Prunt_Config, Category, "fans", "Fans", 60);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Current_Speed
     (Config : User_Config; Tachometer : Tachometer_Name; Requires_Fresh : Boolean) return Dimensionless;
   --  Return Tachometer's speed.

   procedure Log_Tachometers (Config : User_Config; Requires_Fresh : Boolean);
   --  Log enabled tachometer speeds.

   type Tachometer_Report_Event is new Extra_Block_Resetting_Data with record
      Config : User_Config;
   end record;

   overriding
   procedure Process_After_Block (This : Tachometer_Report_Event; Context : Block_End_Context'Class);
   --  Log a tachometer report.

   overriding
   function Describe_Block_End (This : Tachometer_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Reporting tachometer speeds", others => <>));

   type Tachometer_Auto_Report_Event is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Interval            : Duration;
   end record;

   overriding
   procedure Process_After_Block (This : Tachometer_Auto_Report_Event; Context : Block_End_Context'Class);
   --  Update periodic tachometer reporting.

   overriding
   function Describe_Block_End (This : Tachometer_Auto_Report_Event with Unreferenced) return Block_End_Description
   is ((Reason => "Changing tachometer reporting", others => <>));

   function Build_Schema return Config.Config_Property_Maps.Map;
   --  Build the configuration schema.

   function Config_Data_To_User_Config (Data : Config.Config_Data) return User_Config;
   --  Convert validated configuration data.

   procedure User_Config_To_Config_Data (Data : in out Config.Config_Data; Config : User_Config);
   --  Store the configuration in Data.

   type Tachometer_Speed_Status_Setters is array (Tachometer_Name) of Status_Manager.Lock_Free_Dimensionless_Setter;

   procedure Report_Tachometers (This : Module_Instance; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M123");
   --  Print the current RPM reading of every enabled tachometer to the log after queued motion finishes.
   --
   --  Does not interrupt or change any periodic reporting configured with `M123 S`.

   procedure Set_Tachometer_Auto_Report
     (This     : Module_Instance;
      Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      S        : Dimensionless
      --  Time between tachometer reports in seconds (for example, `M123 S2`). Use `S0` to turn off auto-reporting.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M123");
   --  Automatically print enabled tachometer RPM readings to the log at a regular interval.
   --
   --  Calling this command again replaces the previous interval. Use `M123 S0` to stop periodic reports.
   --
   --  Marlin differences: `S` accepts decimal numbers as well as integers.

   task type Status_Updater is
      entry Start (Config : User_Config; Speed_Status_Setters_In : Tachometer_Speed_Status_Setters);
      entry Stop;
      entry Set_Auto_Report_Interval (Value : Duration);
   end Status_Updater;

   type Status_Updater_Wrapper is new Ada.Finalization.Limited_Controlled with record
      Updater : Status_Updater;
   end record;

   overriding
   procedure Finalize (Object : in out Status_Updater_Wrapper);
   --  Stop the status updater.

   package Status_Updater_Wrapper_Pointers is new Limited_Shared_Pointers (Status_Updater_Wrapper);

   protected type Module_Instance is new My_Modules.Module_Instance with
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      procedure Set_Auto_Report_Interval (Value : Duration);

      function Get_Config return User_Config;
   private
      Config               : User_Config;
      Speed_Status_Setters : Tachometer_Speed_Status_Setters;
      Self_Ref             : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Updater              : Status_Updater_Wrapper_Pointers.Ref;
   end Module_Instance;

end Prunt.Default_Modules.Tachometers;
