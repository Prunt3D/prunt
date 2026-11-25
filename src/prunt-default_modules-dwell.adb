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

package body Prunt.Default_Modules.Dwell is

   pragma Extensions_Allowed (On);

   protected body Module_Instance is
      procedure Start
        (Self_Ref_In : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class) is
      begin
         null;
      end Start;

   end Module_Instance;

   procedure No_Operation (Planner : Planner_Interface'Class) is
      pragma Unreferenced (Planner);
   begin
      null;
   end No_Operation;

   procedure Dwell_Seconds (Planner : Planner_Interface'Class; S : Dimensionless) is
   begin
      if S < 0.0 then
         raise Gcode_Bad_Inputs_Error with "Negative dwell times are not allowed.";
      end if;

      --  A dwell does not move, so it is not checked against the workspace. An unhomed axis can still be outside it,
      --  and the planner's bounds error would stop the machine.
      Planner.Add_Corner
        (Pos           => Planner.Get_Last_Position,
         Feedrate      => 1.0 * mm / Prunt.s,
         Dwell_After   => S * Prunt.s,
         Ignore_Bounds => True);
   end Dwell_Seconds;

   procedure Dwell_Milliseconds (Planner : Planner_Interface'Class; P : Dimensionless) is
   begin
      Dwell_Seconds (Planner, S => P * ms / s);
   end Dwell_Milliseconds;

end Prunt.Default_Modules.Dwell;
