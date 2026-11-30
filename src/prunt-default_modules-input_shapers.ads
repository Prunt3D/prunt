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
with Prunt.Default_Modules.Config_Saving;
with Prunt.Default_Modules.Kinematics;
with Prunt.Gcode_Arguments;
with Prunt.Input_Shapers;
with Prunt.Module_Types; use Prunt.Module_Types;

private with Ada.Containers.Ordered_Maps;

generic
   with package Config_Saving_Module is new Default_Modules.Config_Saving;
   with package Kinematics_Module is new Default_Modules.Kinematics (others => <>);
   Interpolation_Time : Time;
   --  The step generator's interpolation interval, which sets how many samples the delay buffer of a shaper needs.
package Prunt.Default_Modules.Input_Shapers is

   type Module_Instance_Interface is synchronized interface;

   function Get_Current_Axial_Shapers
     (This : Module_Instance_Interface) return Prunt.Input_Shapers.Axial_Shaper_Parameters
   is abstract;
   --  Return the active shaper parameters.

   type Module_Instance (<>) is synchronized new My_Modules.Module_Instance and Module_Instance_Interface with private
   with Annotate => (Prunt_Config, Module_Instance);

private

   type User_Config_Input_Shaping_No_Shaper is record
      --  Do not apply input shaping or pressure advance to this axis.
      null;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_ZV is record
      --  Cancel ringing (ghosting) on this axis with a **Zero Vibration (ZV)** input shaper. ZV introduces very little
      --  corner smoothing, and increasing `Number Of Derivatives` (to ZVD, ZVDD, or ZVDDD) widens the frequency range
      --  it cancels at the cost of slightly more smoothing.

      --  TODO: Add an interactive residual-vibration-vs-frequency plot widget comparing ZV, ZVD, ZVDD, and ZVDDD
      --  curves for the entered Shaper_Frequency and Damping_Ratio.

      Shaper_Frequency : Frequency range 1.0E-10 * hertz .. 1.0E100 * hertz := 1.0 * hertz;
      --  Resonant frequency of this axis (in Hz), typically found from a ringing test print or accelerometer
      --  measurement. Stored separately for each shaper type (not copied when switching to `MZV` or `EI`).

      Damping_Ratio : Prunt.Input_Shapers.Shaper_Damping_Ratio range 0.001 .. 0.999 := 0.1;
      --  Estimated mechanical damping ratio of the axis (`0.1` is a standard default for most 3D printers). Stored
      --  separately for each shaper type.

      Number_Of_Derivatives : Prunt.Input_Shapers.Zero_Vibration_Deriviatives_Count := 0;
      --  Robustness against frequency error: `0` = **ZV** (sharpest corners, narrowest frequency band), `1` = **ZVD**
      --  (good general balance), `2` = **ZVDD**, `3` = **ZVDDD** (widest band, most smoothing).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_MZV is record
      --  Cancel ringing (ghosting) on this axis with a **Modified Zero Vibration (MZV)** input shaper, the same shaper
      --  as Klipper's `mzv`. MZV sits between ZV and ZVD: it lasts 3/4 of the ringing period, against 1/2 for ZV and
      --  a whole period for ZVD, and with a damping ratio of `0.1` it keeps ringing below 5% over a band of
      --  frequencies about 13% wide, against about 8% for ZV and 34% for ZVD.

      Shaper_Frequency : Frequency range 1.0E-10 * hertz .. 1.0E100 * hertz := 1.0 * hertz;
      --  Resonant frequency of this axis (in Hz), typically found from a ringing test print or accelerometer
      --  measurement. A frequency measured for Klipper's `mzv` shaper can be used as is. Stored separately for each
      --  shaper type (not copied when switching to `ZV` or `EI`).

      Damping_Ratio : Prunt.Input_Shapers.Shaper_Damping_Ratio range 0.001 .. 0.999 := 0.1;
      --  Estimated mechanical damping ratio of the axis (`0.1` is a standard default for most 3D printers). Stored
      --  separately for each shaper type.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_EI is record
      --  Cancel ringing (ghosting) with an **Extra Insensitive (EI)** input shaper. By allowing a tiny residual
      --  vibration right at the target frequency, EI suppresses ringing over a much wider band of frequencies than
      --  ZV—helpful when resonance shifts with print weight or bed position.

      --  TODO: Add an interactive residual-vibration-vs-frequency plot widget comparing EI, 2HEI, and 3HEI curves for
      --  the entered Shaper_Frequency, Damping_Ratio, and Residual_Vibration_Level.

      Shaper_Frequency : Frequency range 1.0E-10 * hertz .. 1.0E100 * hertz := 1.0 * hertz;
      --  Resonant frequency of this axis (in Hz). Stored separately for each shaper type (not copied when switching to
      --  `ZV` or `MZV`).

      Damping_Ratio : Prunt.Input_Shapers.Shaper_Damping_Ratio range 0.001 .. 0.999 := 0.1;
      --  Estimated mechanical damping ratio of the axis (`0.1` is a standard default for most 3D printers). Stored
      --  separately for each shaper type.

      Residual_Vibration_Level : Prunt.Input_Shapers.Residual_Vibration_Level range 0.001 .. 0.999 := 0.05;
      --  Fraction of residual vibration allowed at the target frequency (`0.05` = 5%, which matches the hard-coded
      --  value used by Klipper and most other controllers). Higher values widen the frequency tolerance slightly.

      Number_Of_Humps : Prunt.Input_Shapers.Extra_Insensitive_Humps_Count := 1;
      --  Broadness of vibration suppression: `1` = **EI** (recommended starting point), `2` = **2HEI**, `3` = **3HEI**
      --  (widest suppression band, most corner smoothing).
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Mode_Kind is (ZV, MZV, EI) with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Mode (Kind : User_Config_Input_Shaping_Mode_Kind := ZV) is record
      --  Choose the input shaper which cancels this resonance. Each is set up as when it is the only shaper on the
      --  axis.

      case Kind is
         when ZV =>
            ZV : User_Config_Input_Shaping_ZV;

         when MZV =>
            MZV : User_Config_Input_Shaping_MZV;

         when EI =>
            EI : User_Config_Input_Shaping_EI;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Two_Mode is record
      --  Cancel ringing at two separate resonant frequencies on this axis, such as a belt resonance and a frame
      --  resonance, by applying one input shaper for each, one after the other. Use this only when a resonance
      --  measurement shows two distinct peaks which one shaper does not cover: the combined shaper lasts as long as
      --  both shapers together, so it rounds corners more than either alone.

      First_Mode : User_Config_Input_Shaping_Mode;
      --  Shaper for one of the two resonances. The order of the two modes does not matter.

      Second_Mode : User_Config_Input_Shaping_Mode;
      --  Shaper for the other resonance.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Pressure_Advance is record
      --  Compensate for filament compression and nozzle pressure lag (typically used on the **E** axis) to produce
      --  crisp corners and cleaner seams without blobs or gaps.
      --
      --  Because pressure advance uses a catch-up mechanism when a motor hits its speed limit instead of slowing down
      --  other axes, it is only supported on axes with independent motors (so it cannot be enabled on CoreXY X or Y).

      --  TODO: Add an interactive diagram/animation showing commanded vs actual extruder position and velocity during
      --  acceleration and deceleration, demonstrating Pressure_Advance_Time, Pressure_Advance_Smooth_Time,
      --  Smooth_Added_Part_Only, and Smoothing_Levels.

      Pressure_Advance_Time : Time range -1.0E100 * s .. 1.0E100 * s := 0.0 * s;
      --  Amount of extra filament pushed (in seconds of current extrusion speed) to build nozzle pressure while
      --  accelerating, and pulled back while decelerating. Typical values are `0.02–0.06 s` for direct-drive extruders
      --  and `0.2–0.8 s` for Bowden extruders. Set to `0` to disable pressure advance. This is the same value as
      --  Marlin's linear advance `K`, and slicers can set it with
      --  [M900](gcode:Input_Shapers.Pressure_Advance_Settings).

      Pressure_Advance_Smooth_Time : Time range 0.0 * s .. 0.2 * s := 0.0 * s;
      --  Duration of the smoothing filter applied to pressure-advance extruder moves (typically `0.02–0.04 s`).
      --  Smoothing softens sudden extruder speed spikes at corners so the extruder doesn't skip steps or grind
      --  filament. Set to `0` to disable smoothing.

      Smooth_Added_Part_Only : Boolean := False;
      --  When enabled, smooth only the extra pressure-advance offset while leaving the base extrusion unsmoothed. When
      --  disabled (default), smooth the entire extruder trajectory (matching Klipper's behaviour).

      Smoothing_Levels : User_Config_Integer range 1 .. 10 := 2;
      --  Number of cascaded moving-average filter stages applied over `Pressure Advance Smooth Time`. `1` is a simple
      --  boxcar filter; `2` is a triangular window (matching Klipper); higher values produce even smoother motion.
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Method_Kind is (No_Shaper, ZV, MZV, EI, Two_Mode, Pressure_Advance)
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Method (Kind : User_Config_Input_Shaping_Method_Kind := No_Shaper) is record
      --  Choose an input shaper (`ZV`, `MZV` or `EI` to reduce ringing on motion axes, or `Two Mode` to combine two of
      --  them for an axis with two resonances) or `Pressure Advance` (to compensate for nozzle pressure lag on the
      --  extruder). Can also be changed at runtime with
      --  [M493](gcode:Input_Shapers.Configure_Input_Shaping).

      case Kind is
         when No_Shaper =>
            No_Shaper : User_Config_Input_Shaping_No_Shaper;

         when ZV =>
            ZV : User_Config_Input_Shaping_ZV;

         when MZV =>
            MZV : User_Config_Input_Shaping_MZV;

         when EI =>
            EI : User_Config_Input_Shaping_EI;

         when Two_Mode =>
            Two_Mode : User_Config_Input_Shaping_Two_Mode;

         when Pressure_Advance =>
            Pressure_Advance : User_Config_Input_Shaping_Pressure_Advance;
      end case;
   end record
   with Annotate => (Prunt_Config, User_Config);

   type User_Config_Input_Shaping_Array is array (Axis_Name) of User_Config_Input_Shaping_Method
   with Annotate => (Prunt_Config, Tabbed), Annotate => (Prunt_Config, User_Config);

   type User_Config is record
      Input_Shaping : User_Config_Input_Shaping_Array := [others => <>] with
        Annotate => (Prunt_Config, Category, "shaping", "Input shaping", 80);
      --  Configure vibration-cancelling input shapers (for X, Y, Z) and pressure advance (for E).
   end record
   with Annotate => (Prunt_Config, Root_User_Config);

   function Create
     (Parsed_Config       : User_Config;
      Config_Data         : Config.Config_Data;
      Report_Config_Error : access procedure (Path : Config.Config_Path; Message : Virtual_String);
      Get_Other_Instance  : access function (Tag : Ada.Tags.Tag) return My_Modules.Module_Instance_Shared_Pointers.Ref)
      return My_Modules.Module_Instance'Class
   with Annotate => (Prunt_Config, Module_Constructor);
   --  Create an instance with Parsed_Config, checked against the kinematics, and register Config_Data for saving.

   type Pressure_Advance_Axis_Set is array (Axis_Name) of Boolean;

   procedure Report_Config_Errors
     (Shaping_Config                : User_Config;
      Pressure_Advance_Allowed_Axes : Pressure_Advance_Axis_Set;
      Report_Config_Error           : access procedure (Path : Config.Config_Path; Message : Virtual_String));
   --  Report each shaper in Shaping_Config which cannot be used: pressure advance on an axis outside
   --  Pressure_Advance_Allowed_Axes, or a frequency too low for the delay buffer of the shaper to be allocated.

   package Input_Shaping_Update_Maps is new Ada.Containers.Ordered_Maps (Axis_Name, User_Config_Input_Shaping_Method);

   type Input_Shaping_Config_Update is new Extra_Block_Resetting_Data with record
      Module_Instance_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Updated_Configs     : Input_Shaping_Update_Maps.Map;
      Write_Scopes        : Config.Config_Data_Path_Vectors.Vector;
      --  The configuration paths which applying Updated_Configs records, see Apply_Runtime_Config.
   end record;

   overriding
   procedure Process_After_Block (This : Input_Shaping_Config_Update; Context : Block_End_Context'Class);
   --  Apply shaper changes.

   overriding
   function Describe_Block_End (This : Input_Shaping_Config_Update with Unreferenced) return Block_End_Description
   is ((Reason => "Changing input shaping", others => <>));

   function Build_Shaper_Parameters
     (Method : User_Config_Input_Shaping_Method) return Prunt.Input_Shapers.Shaper_Parameters;
   --  Convert a shaping configuration.

   function Parse_Axial_Shaper_Config (Value : Virtual_String) return User_Config_Input_Shaping_Method;
   --  Parse an axis configuration.

   procedure Configure_Input_Shaping
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      P        : Virtual_String;
      --  Must be set to `"Prunt"` (for example, `M493 P"Prunt" ...`) to prevent accidental conflicts with Marlin
      --  G-code.
      X        : Gcode_Optional_String;
      --  Single-quoted JSON object configuring the X-axis shaper (optional).
      Y        : Gcode_Optional_String;
      --  Single-quoted JSON object configuring the Y-axis shaper (optional).
      Z        : Gcode_Optional_String;
      --  Single-quoted JSON object configuring the Z-axis shaper (optional).
      E        : Gcode_Optional_String
      --  Single-quoted JSON object configuring the E-axis shaper, such as pressure advance (optional).
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M493");
   --  Change input shaping or pressure advance for one or more axes at runtime.
   --
   --  Wrap each axis's JSON object in single quotes so normal double quotes can be used inside. Frequencies are in Hz
   --  and times are in seconds. Only the axes you include are changed.
   --
   --  Disable shaping: `M493 P"Prunt" X'{"Kind": "No_Shaper"}'`
   --
   --  Zero Vibration (ZV/ZVD/ZVDD/ZVDDD): `M493 P"Prunt" X'{"Kind": "Zero_Vibration", "Shaper_Frequency": 40.0,
   --  "Damping_Ratio": 0.1, "Number_Of_Derivatives": 1}'`
   --
   --  Modified Zero Vibration (MZV): `M493 P"Prunt" X'{"Kind": "Modified_Zero_Vibration", "Shaper_Frequency": 40.0,
   --  "Damping_Ratio": 0.1}'`
   --
   --  Extra Insensitive (EI/2HEI/3HEI): `M493 P"Prunt" Y'{"Kind": "Extra_Insensitive", "Shaper_Frequency": 40.0,
   --  "Damping_Ratio": 0.1, "Residual_Vibration_Level": 0.05, "Number_Of_Humps": 1}'`
   --
   --  Two modes, each given as one of the shapers above: `M493 P"Prunt" Y'{"Kind": "Two_Mode", "First_Mode": {"Kind":
   --  "Modified_Zero_Vibration", "Shaper_Frequency": 40.0, "Damping_Ratio": 0.1}, "Second_Mode": {"Kind":
   --  "Zero_Vibration", "Shaper_Frequency": 75.0, "Damping_Ratio": 0.1, "Number_Of_Derivatives": 0}}'`
   --
   --  Pressure Advance: `M493 P"Prunt" E'{"Kind": "Pressure_Advance", "Pressure_Advance_Time": 0.03,
   --  "Pressure_Advance_Smooth_Time": 0.02, "Smooth_Added_Part_Only": false, "Smoothing_Levels": 2}'`
   --
   --  Changes wait for queued motion to stop, can be saved with `M500`, and cannot overwrite axes locked by a
   --  configuration override.
   --
   --  Marlin differences: Uses Prunt's JSON syntax rather than Marlin's `M493` parameters, so `P"Prunt"` is required.

   --  TODO: Add a live M493 command builder widget in the G-Code Explorer so users can pick a shaper type and values
   --  and copy a ready-to-paste M493 line without hand-typing JSON.

   procedure Pressure_Advance_Settings
     (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Planner  : Planner_Interface'Class;
      K        : Gcode_Optional_Float;
      --  Pressure advance time in seconds, the same value as Marlin's linear advance `K` (millimetres of filament per
      --  mm/s of extrusion speed), for example `K0.04`. `K0` stops advancing.
      T        : Gcode_Arguments.Argument_Integer := 0
      --  Tool index (optional). Only omitted or `T0` is supported.
      )
   with Annotate => (Prunt_Config, Gcode_Command, "M900");
   --  Set or report the pressure advance time of the **E** axis, as slicers do for each filament (for example,
   --  `M900 K0.04`).
   --
   --  Only `Pressure Advance Time` changes, and the smoothing settings stay as they are. If the E axis has no shaper,
   --  a nonzero `K` turns pressure advance on with the smoothing settings stored for it. `K0` leaves an E axis without
   --  pressure advance as it is. While the E axis uses an input shaper, a nonzero `K` is rejected, and
   --  [M493](gcode:Input_Shapers.Configure_Input_Shaping) changes the E shaper instead.
   --
   --  Calling `M900` with no parameters prints the current value to the log. A change waits for queued motion to stop,
   --  can be saved with `M500`, and cannot change values fixed by a configuration override. Setting the value that is
   --  already in use does nothing, so motion does not stop for it.
   --
   --  Marlin differences: Marlin's `L`, `S` and `U` parameters are not supported. `K0` leaves any configured smoothing
   --  of the whole extruder motion in place.

   function Pressure_Advance_Report (E_Shaper : Prunt.Input_Shapers.Shaper_Parameters) return Virtual_String;
   --  Return the line which M900 without parameters prints for the E axis shaper E_Shaper.

   protected type Module_Instance is new My_Modules.Module_Instance and Module_Instance_Interface with
      procedure Initialize
        (Config_In                        : User_Config;
         Config_Data_In                   : Prunt.Config.Config_Data;
         Pressure_Advance_Allowed_Axes_In : Pressure_Advance_Axis_Set);

      overriding
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      procedure Apply_Runtime_Config
        (Updates : Input_Shaping_Update_Maps.Map; Write_Scopes : Prunt.Config.Config_Data_Path_Vectors.Vector);
      --  Apply the shapers in Updates and record in the configuration only the values inside Write_Scopes, so that
      --  saving does not write the other live values over values patched into the stored configuration. M493 records
      --  whole axes, and M900 only the values that it changes. Raises Constraint_Error if a recorded value is
      --  overridden.

      function Stored_Pressure_Advance (Axis : Axis_Name) return User_Config_Input_Shaping_Pressure_Advance;
      --  Return the pressure advance settings stored for Axis, which are kept while another kind of shaper is
      --  selected.

      function Is_Overridden (Path : Prunt.Config.Config_Data_Paths.Vector) return Boolean;
      --  Return whether a configuration override fixes the value at Path.

      overriding
      function Get_Current_Axial_Shapers return Prunt.Input_Shapers.Axial_Shaper_Parameters;

      function Pressure_Advance_Is_Allowed (Axis : Axis_Name) return Boolean;
   private
      Config                        : User_Config;
      Config_Data                   : Prunt.Config.Config_Data;
      Pressure_Advance_Allowed_Axes : Pressure_Advance_Axis_Set := [others => False];
      Self_Ref                      : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref;
   end Module_Instance;

end Prunt.Default_Modules.Input_Shapers;
