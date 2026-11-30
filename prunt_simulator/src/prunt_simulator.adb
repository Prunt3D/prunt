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

with Prunt_Simulator_Controller;
with Prunt_Simulator_Hardware;
with Prunt_Simulator_Telemetry_Server;

procedure Prunt_Simulator is
begin
   Prunt_Simulator_Telemetry_Server.Start;
   begin
      Prunt_Simulator_Controller.Run;
   exception
      when others =>
         Prunt_Simulator_Telemetry_Server.Stop;
         Prunt_Simulator_Hardware.Stop_Thermal_Model;
         raise;
   end;
   Prunt_Simulator_Telemetry_Server.Stop;
   Prunt_Simulator_Hardware.Stop_Thermal_Model;
end Prunt_Simulator;
