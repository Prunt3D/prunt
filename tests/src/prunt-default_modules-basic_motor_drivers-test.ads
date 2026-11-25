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
   Power_Trace : in out Virtual_String;
   --  Motor_Hardware's Enable and Disable append "enable;" or "disable;" here.
   Fail_Power_Change : in out Boolean;
   --  Makes Motor_Hardware's Enable and Disable raise Hardware_Communication_Error after tracing.
   with function Create_Motor_Drivers_Instance (Enabled : Boolean) return My_Modules.Module_Instance_Shared_Pointers.Ref;
   --  Create a Motor Drivers instance where every motor has the given Enabled setting and no motor configuration has
   --  been provided.
package Prunt.Default_Modules.Basic_Motor_Drivers.Test is

   function All_Tests return Trendy_Test.Test_Group;
   --  Return startup and shutdown power tests. Motor_Hardware must use the basic motor kind for every motor, and there
   --  must be more than one motor for the tests to see that a failure does not stop the next motor's power change.

end Prunt.Default_Modules.Basic_Motor_Drivers.Test;
