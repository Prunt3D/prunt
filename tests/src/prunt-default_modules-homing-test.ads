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

with Trendy_Test;

generic
package Prunt.Default_Modules.Homing.Test is

   function All_Tests return Trendy_Test.Test_Group;
   --  Return the tests of the detector pass sequences that Home_To_Detector homing queues.

private

   protected type Cartesian_Kinematics (Drives_X : Boolean := False) is
     new My_Modules.Module_Instance and Kinematics_Module.Module_Instance_Interface
   with
      overriding
      procedure Start
        (Self_Ref : My_Modules.Module_Instance_Shared_Pointers.Weak_Ref; Planner : Planner_Interface'Class);

      overriding
      function Get_Default_Motion_Planner_Configuration return Kinematics_Module.Motion_Planner_Configuration;

      overriding
      function Axis_Is_Motor_Separable (Axis : Axis_Name) return Boolean;

      overriding
      function Motor_Affects_Axis (Motor : Motor_Name; Axis : Axis_Name) return Boolean;

      overriding
      function Get_Homing_Configuration return Kinematics_Module.Kinematics_Homing_Configuration;
   end Cartesian_Kinematics;
   --  Kinematics that are not linear delta, in which only the first motor drives anything: X, if Drives_X. Without it,
   --  they suit homing that drives no motor, such as Set_To_Value homing.

   overriding
   procedure Gcode_Dispatch
     (This               : Cartesian_Kinematics;
      Self_Ref           : My_Modules.Module_Instance_Shared_Pointers.Ref;
      Args               : in out Gcode_Arguments.Arguments;
      Planner            : Planner_Interface'Class;
      Command_Identifier : Gcode_Command_Identifier)
   is null;

end Prunt.Default_Modules.Homing.Test;
