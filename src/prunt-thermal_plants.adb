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

package body Prunt.Thermal_Plants is

   use type Interfaces.Unsigned_64;

   Step_Limit : constant Time := 0.005 * s;
   --  The longest step of the integration.

   function At_Rest (Parameters : Plant_Parameters) return Plant_State is
   begin
      return (Cartridge => Parameters.Ambient, Block => Parameters.Ambient, Sensor => Parameters.Ambient, Noise => <>);
   end At_Rest;

   procedure Advance
     (Parameters    : Plant_Parameters;
      State         : in out Plant_State;
      Duty          : Dimensionless;
      Fan_Duty      : Dimensionless;
      Filament_Flow : Velocity;
      Interval      : Time;
      Supply_Ratio  : Dimensionless := 1.0)
   is
      Steps     : constant Positive := Positive'Max (1, Integer (Dimensionless'Ceiling (Interval / Step_Limit)));
      Step      : constant Time := Interval / Dimensionless (Steps);
      Heat      : constant Power :=
        Parameters.Heater_Power * Supply_Ratio * Supply_Ratio * Dimensionless'Max (0.0, Dimensionless'Min (1.0, Duty));
      Fan_Speed : constant Dimensionless := Dimensionless'Max (0.0, Dimensionless'Min (1.0, Fan_Duty));
      Fan       : constant Thermal_Conductance :=
        (if Fan_Speed > 0.0
         then Parameters.Fan_Transfer_At_Full * Fan_Speed**Parameters.Fan_Exponent
         else 0.0 * watt / celsius);
      Filament  : constant Thermal_Conductance :=
        Parameters.Filament_Heat_Capacity * Velocity'Max (0.0 * mm / s, Filament_Flow);
   begin
      for I in 1 .. Steps loop
         declare
            Above     : constant Temperature := State.Block - Parameters.Ambient;
            To_Room   : constant Thermal_Conductance :=
              Parameters.Block_To_Ambient * (1.0 + Parameters.Block_To_Ambient_Growth * abs Above) + Fan + Filament;
            Into      : constant Power := Parameters.Cartridge_To_Block * (State.Cartridge - State.Block);
            Cartridge : constant Temperature :=
              State.Cartridge + (Heat - Into) * Step / Parameters.Cartridge_Heat_Capacity;
            Block     : constant Temperature :=
              State.Block + (Into - To_Room * Above) * Step / Parameters.Block_Heat_Capacity;
            Follow    : constant Dimensionless :=
              1.0 - Dimensioned_Float_Math.Exp (-Parameters.Sensor_Responsiveness * Step);
            Sensor    : constant Temperature := State.Sensor + (State.Block - State.Sensor) * Follow;
         begin
            State.Cartridge := Cartridge;
            State.Block := Block;
            State.Sensor := Sensor;
         end;
      end loop;
   end Advance;

   procedure Read (Parameters : Plant_Parameters; State : in out Plant_State; Reading : out Temperature) is
   begin
      --  xorshift64*
      State.Noise := State.Noise xor Interfaces.Shift_Right (State.Noise, 12);
      State.Noise := State.Noise xor Interfaces.Shift_Left (State.Noise, 25);
      State.Noise := State.Noise xor Interfaces.Shift_Right (State.Noise, 27);
      declare
         Bits : constant Interfaces.Unsigned_64 := Interfaces.Shift_Right (State.Noise * 16#2545_F491_4F6C_DD1D#, 11);
         Unit : constant Dimensionless := Dimensionless (Bits) / Dimensionless (2.0**53);
      begin
         Reading := State.Sensor + Parameters.Sensor_Noise * (2.0 * Unit - 1.0);
      end;
   end Read;

end Prunt.Thermal_Plants;
