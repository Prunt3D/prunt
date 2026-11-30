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

with Interfaces;

package Prunt.Thermal_Plants is
   --  A simulated hotend, for the simulator and the tests of heater control and tuning. It is deliberately richer
   --  than the model that MPC uses, so that tests see a controller cope with a model that is not exact: the heater
   --  cartridge is a thermal mass of its own, heat loss to the room grows with temperature, a fan's cooling grows
   --  less than linearly with its duty, and the sensor reading is noisy.

   type Plant_Parameters is record
      Heater_Power            : Power := 40.0 * watt;
      --  At 100 % duty and full supply.
      Cartridge_Heat_Capacity : Heat_Capacity := 2.0 * joule / celsius;
      Cartridge_To_Block      : Thermal_Conductance := 1.5 * watt / celsius;
      Block_Heat_Capacity     : Heat_Capacity := 16.0 * joule / celsius;
      Block_To_Ambient        : Thermal_Conductance := 0.07 * watt / celsius;
      --  At the ambient temperature.
      Block_To_Ambient_Growth : Inverse_Temperature := 0.001 / celsius;
      --  How much the transfer to the room grows per kelvin above ambient, for convection and radiation.
      Fan_Transfer_At_Full    : Thermal_Conductance := 0.04 * watt / celsius;
      Fan_Exponent            : Dimensionless := 0.6;
      --  A fan at duty D adds Fan_Transfer_At_Full * D ** Fan_Exponent.
      Filament_Heat_Capacity  : Linear_Heat_Capacity := 0.0054 * joule / (celsius * mm);
      Sensor_Responsiveness   : Frequency := 0.25 * hertz;
      Ambient                 : Temperature := 25.0 * celsius;
      Sensor_Noise            : Temperature := 0.05 * celsius;
      --  Readings are off by up to this either way.
   end record;

   type Plant_State is record
      Cartridge, Block, Sensor : Temperature := 25.0 * celsius;
      Noise                    : Interfaces.Unsigned_64 := 16#9E37_79B9_7F4A_7C15#;
   end record;

   function At_Rest (Parameters : Plant_Parameters) return Plant_State;
   --  Every part at the ambient temperature.

   procedure Advance
     (Parameters    : Plant_Parameters;
      State         : in out Plant_State;
      Duty          : Dimensionless;
      Fan_Duty      : Dimensionless;
      Filament_Flow : Velocity;
      Interval      : Time;
      Supply_Ratio  : Dimensionless := 1.0);
   --  Run the plant for Interval with the heater at Duty, the fan at Fan_Duty and filament flowing at Filament_Flow.
   --  Supply_Ratio is the supply voltage over the voltage that Heater_Power is given for.

   procedure Read (Parameters : Plant_Parameters; State : in out Plant_State; Reading : out Temperature);
   --  A noisy reading of the sensor. The noise is a fixed pseudo-random sequence, so runs repeat exactly.

end Prunt.Thermal_Plants;
