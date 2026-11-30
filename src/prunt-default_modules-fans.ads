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

with Prunt.Gcode_Arguments;
with Prunt.Module_Types; use Prunt.Module_Types;

generic
   Fan_Hardware : My_Controller_Generic_Types.Fan_Hardware_Parameters_Array_Type;
package Prunt.Default_Modules.Fans is

   use My_Controller_Generic_Types;

   type Module_Instance_Interface is synchronized interface;

   function Fan_Has_Dynamic_Duty_Cycle (This : Module_Instance_Interface; Fan : Fan_Name) return Boolean is abstract;
   --  Return whether Fan's speed is set by G-code, rather than always on.

   function Fan_Is_Inverted (This : Module_Instance_Interface; Fan : Fan_Name) return Boolean is abstract;
   --  Return whether the duty cycle that the hardware gets for Fan is 1 minus its speed.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

   procedure Set_Fan_Duty_Cycle_Now
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref; Fan : Fan_Name; Duty_Cycle : PWM_Scale);
   --  Set Fan to Duty_Cycle on the hardware at once, without the G-code queue, scaling or cut-off, and show it as the
   --  fan's speed, for heater tuning. Fan must have a dynamic duty cycle. Self_Ref must designate a Module_Instance of
   --  this package.

private

   type User_Config_Fan_Dynamic_Duty_Cycle is record
      --  Control this fan's speed from G-code using [M106](gcode:Fans.Set_Fan_Speed_For_Default_Fan) and
      --  [M107](gcode:Fans.Turn_Off_Default_Fan) (typically used for part-cooling or auxiliary fans).

      Disable_Below : PWM_Scale := 0.0;
      --  Minimum duty cycle (`0.0` to `1.0`) needed to keep the fan spinning. If a requested speed scales to a duty
      --  cycle below this value, Prunt turns the fan completely off (`0.0`) instead so the motor doesn't stall or
      --  buzz.

      Maximum_Duty_Cycle : PWM_Scale := 1.0;
      --  Actual duty cycle (`0.0` to `1.0`) sent to the fan when G-code requests 100% speed (`M106 S255`). All
      --  requested speeds scale proportionally from `0` up to this cap.
      --
      --  For example, setting this to `0.8` limits a noisy or oversized fan to 80% power at `S255`, and 40% at `S128`.

      --  TODO: Add an interactive graph/widget mapping M106 S (0..255) to the resulting PWM duty cycle, showing the
      --  linear ramp up to Maximum_Duty_Cycle and the zero cutoff below Disable_Below.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Always_On is record
      --  Run this fan continuously at a fixed speed whenever Prunt is connected (typically used for hotend heatsink
      --  or electronics cooling fans). Trying to control an always-on fan with `M106` or `M107` raises an error.

      Duty_Cycle : PWM_Scale := 1.0;
      --  Fixed speed for the fan, from `0.0` (off) to `1.0` (full speed).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Control_Method_Kind is (Dynamic_Duty_Cycle, Always_On)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Control_Method (Kind : User_Config_Fan_Control_Method_Kind := Always_On) is record
      --  Choose whether this fan's speed is controlled by G-code (`Dynamic Duty Cycle`) or stays on continuously
      --  (`Always On`).

      case Kind is
         when Dynamic_Duty_Cycle =>
            Dynamic_Duty_Cycle : User_Config_Fan_Dynamic_Duty_Cycle;

         when Always_On =>
            Always_On : User_Config_Fan_Always_On;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Fixed_Switching is record
      PWM_Frequency : Frequency range 0.0 * hertz .. 1.0E100 * hertz := 30.0 * hertz with
        Annotate => (Prunt_Config, Max, "Fan_Hardware (Index_?).Maximum_PWM_Frequency");
      --  How fast the fan output switches on and off to regulate speed.
      --
      --  **Typical values:** `30 Hz` works well for most 2-wire and 3-wire fans (higher frequencies often make them
      --  whine or stall at low speeds). 4-wire PWM fans usually expect `25000 Hz` (25 kHz) on their PWM pin.
      --
      --  Setting this to `0 Hz` disables PWM dimming and switches the fan strictly on or off.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Low_Side_Switching is record
      PWM_Frequency : Frequency range 0.0 * hertz .. 1.0E100 * hertz := 30.0 * hertz with
        Annotate => (Prunt_Config, Max, "Fan_Hardware (Index_?).Maximum_Low_Side_PWM_Frequency");
      --  How fast the fan output switches on and off to regulate speed.
      --
      --  **Typical values:** `30 Hz` works well for most 2-wire and 3-wire fans (higher frequencies often make them
      --  whine or stall at low speeds). 4-wire PWM fans usually expect `25000 Hz` (25 kHz) on their PWM pin.
      --
      --  Setting this to `0 Hz` disables PWM dimming and switches the fan strictly on or off.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_High_Side_Switching is record
      PWM_Frequency : Frequency range 0.0 * hertz .. 1.0E100 * hertz := 30.0 * hertz with
        Annotate => (Prunt_Config, Max, "Fan_Hardware (Index_?).Maximum_High_Side_PWM_Frequency");
      --  How fast the fan output switches on and off to regulate speed.
      --
      --  **Typical values:** `30 Hz` works well for most 2-wire and 3-wire fans (higher frequencies often make them
      --  whine or stall at low speeds). 4-wire PWM fans usually expect `25000 Hz` (25 kHz) on their PWM pin.
      --
      --  Setting this to `0 Hz` disables PWM dimming and switches the fan strictly on or off.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Low_Or_High_Side_Switching_Kind is (Low_Side_Switching, High_Side_Switching)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan_Low_Or_High_Side_Switching
     (Kind : User_Config_Fan_Low_Or_High_Side_Switching_Kind := Low_Side_Switching)
   is record
      --  Choose whether the board switches the fan's negative wire (**Low Side**) or positive wire (**High Side**).
      --
      --  **Low Side Switching** is standard for most 2-wire fans. **High Side Switching** keeps the fan's ground
      --  connected continuously, which is often needed for 3-wire fans with a tachometer signal.

      --  TODO: Add a wiring diagram comparing low-side switching (MOSFET on ground), high-side switching (switch on
      --  +V keeping ground solid for a tachometer), and 4-wire PWM fan wiring.

      case Kind is
         when Low_Side_Switching =>
            Low_Side_Switching : User_Config_Fan_Low_Side_Switching;

         when High_Side_Switching =>
            High_Side_Switching : User_Config_Fan_High_Side_Switching;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Fan (Fixed_Kind : Fan_Hardware_Kind := Fixed_Switching_Kind) is record
      --  Settings for a single fan output.

      Invert_PWM_Output : Boolean := False;
      --  Flip the PWM signal so higher requested speeds produce a lower duty cycle on the pin. Enable this if your
      --  fan runs at full speed when commanded off and stops when commanded to 100%.

      Control_Method : User_Config_Fan_Control_Method := (others => <>);
      --  Choose whether this fan is controlled by G-code or runs continuously.

      case Fixed_Kind is
         when Fixed_Switching_Kind =>
            Fixed_Switching : User_Config_Fan_Fixed_Switching;

         when Low_Or_High_Side_Switching_Kind =>
            Low_Or_High_Side_Switching : User_Config_Fan_Low_Or_High_Side_Switching := (others => <>);
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   function PWM_Frequency (Config : User_Config_Fan) return Frequency;
   --  Return Config's PWM frequency.

   type User_Config_Fan_Array is array (Fan_Name) of User_Config_Fan
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config_Gcode_Defaults is record
      Default_Fan : Fan_Name := Fan_Name'First;
      --  Fan controlled by [M106](gcode:Fans.Set_Fan_Speed_For_Default_Fan) and
      --  [M107](gcode:Fans.Turn_Off_Default_Fan) when no `P` parameter is given (normally your main part-cooling
      --  fan).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Fans           : User_Config_Fan_Array := [others => <>] with
        Annotate => (Prunt_Config, Fixed_Kind, "Fan_Hardware (Index_?).Kind"),
        Annotate => (Prunt_Config, Category, "fans", "Fans", 60);
      Gcode_Defaults : User_Config_Gcode_Defaults with Annotate => (Prunt_Config, Category, "fans", "Fans", 60);
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config : User_Config; Status_Emitter : Status_Manager.Status_Emitter)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config that reports fan speeds through Status_Emitter.

   type Status_Speed is array (Fan_Name) of Dimensionless;

   type Module_Status is record
      Speed : Status_Speed with Annotate => (Prunt_Config, Unit, "×");
      --  Requested speed of fan ?
   end record
   with Annotate => (Prunt_Config, Root_Status);

   type Fan_Speed_Status_Setters is array (Fan_Name) of Status_Manager.Lock_Free_Dimensionless_Setter;

   type Fan_Speed_Change is new Extra_Corner_Data with record
      Fan          : Fan_Name;
      Invert       : Boolean;
      Duty_Cycle   : PWM_Scale;
      Speed_Status : Status_Manager.Lock_Free_Dimensionless_Setter;
   end record;

   overriding
   procedure Process (This : Fan_Speed_Change; Last_Command_Index : Command_Index);
   --  Apply a fan-speed change.

   function Valid_Fan_Indices return Virtual_String;
   --  List valid fan indices.

   function Valid_Fan_Names return Virtual_String;
   --  List valid fan names.

   procedure Set_Fan_Speed_For_Default_Fan
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      S       : Dimensionless := 255.0
      --  Fan speed from `0` (off) to `255` (full speed), including decimal values (for example, `M106 S127.5`).
      --  Defaults to `255` if omitted.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M106");
   --  Set the speed of the default fan (configured under Fans > Gcode Defaults).
   --
   --  The speed is scaled by the fan's configured `Maximum Duty Cycle`, and turns off completely if the result falls
   --  below `Disable Below`. Attempting to control a fan configured as `Always On` raises an error.
   --
   --  Marlin differences: The `I` and `T` parameters are not supported, and `S` accepts decimal numbers as well as
   --  integers.

   procedure Set_Fan_Speed
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Gcode_Arguments.Argument_Integer;
      --  Numeric fan index defined by the board (for example, `M106 P0 S200`).
      S       : Dimensionless := 255.0
      --  Fan speed from `0` (off) to `255` (full speed), including decimal values. Defaults to `255` if omitted.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M106");
   --  Set the speed of a specific fan by its numeric index.
   --
   --  The speed is scaled by the fan's configured `Maximum Duty Cycle`, and turns off completely if the result falls
   --  below `Disable Below`. Attempting to control a fan configured as `Always On` raises an error.
   --
   --  Marlin differences: The `I` and `T` parameters are not supported, and `S` accepts decimal numbers as well as
   --  integers.

   procedure Set_Fan_Speed
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Virtual_String;
      --  Fan name wrapped in quotes (for example, `M106 P"FAN_1" S200`).
      S       : Dimensionless := 255.0
      --  Fan speed from `0` (off) to `255` (full speed), including decimal values. Defaults to `255` if omitted.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M106");
   --  Set the speed of a specific fan by its configured name.
   --
   --  The speed is scaled by the fan's configured `Maximum Duty Cycle`, and turns off completely if the result falls
   --  below `Disable Below`. Attempting to control a fan configured as `Always On` raises an error.
   --
   --  Marlin differences: Selecting a fan by quoted name is specific to Prunt and is not present in Marlin.

   procedure Turn_Off_Default_Fan (This : Module_Instance; Planner : Planner_Interface'Class)
   with Annotate => (Prunt_Config, Gcode_Command, "M107");
   --  Turn off the default fan (configured under Fans > Gcode Defaults).
   --
   --  Raises an error if the default fan is configured as `Always On`.

   procedure Turn_Off_Fan
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Gcode_Arguments.Argument_Integer
      --  Numeric fan index defined by the board (for example, `M107 P0`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M107");
   --  Turn off a specific fan by its numeric index.
   --
   --  Raises an error if the selected fan is configured as `Always On`.

   procedure Turn_Off_Fan
     (This    : Module_Instance;
      Planner : Planner_Interface'Class;
      P       : Virtual_String
      --  Fan name wrapped in quotes (for example, `M107 P"FAN_1"`).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M107");
   --  Turn off a specific fan by its configured name.
   --
   --  Raises an error if the selected fan is configured as `Always On`.
   --
   --  Marlin differences: Selecting a fan by quoted name is specific to Prunt and is not present in Marlin.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize (Config_In : User_Config; Status_Emitter_In : Status_Manager.Status_Emitter);

      overriding
      function Fan_Has_Dynamic_Duty_Cycle (Fan : Fan_Name) return Boolean;

      overriding
      function Fan_Is_Inverted (Fan : Fan_Name) return Boolean;

      function Prepare_Duty_Cycle_Change (Fan : Fan_Name; Duty_Cycle : PWM_Scale) return Fan_Speed_Change;
      --  A change to exactly Duty_Cycle, for Set_Fan_Duty_Cycle_Now.

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      function Prepare_Fan_Speed_Change (Fan : Fan_Name; Speed : Dimensionless) return Fan_Speed_Change;
      --  There are no constraints on the values provided to this procedure so the calling g-code does not need to
      --  check that the fan is a PWM kind or if the speed is in range.

      function Default_Fan return Fan_Name;

   private
      Config               : User_Config;
      Self_Ref             : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
      Speed_Status_Setters : Fan_Speed_Status_Setters;
   end Module_Instance;

end Prunt.Default_Modules.Fans;
