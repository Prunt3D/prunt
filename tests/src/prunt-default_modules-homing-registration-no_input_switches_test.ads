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

with Prunt.Default_Modules.Config_Saving.Registration;
with Prunt.Default_Modules.Motor_Drivers.Registration;
with Prunt.Default_Modules.Basic_Motor_Drivers.Registration;
with Prunt.Default_Modules.Kinematics.Registration;
with Trendy_Test;

generic
   with package Config_Saving_Registration is new Config_Saving_Module.Registration (<>);
   with package Motor_Drivers_Registration is new Kinematics_Module.Motor_Drivers_Module.Registration (<>);
   with package Basic_Motor_Drivers_Registration is new Kinematics_Module.Basic_Motor_Drivers_Module.Registration (<>);
   with package Kinematics_Registration is new Kinematics_Module.Registration (<>);
   --  The generated Module types of the other modules this test initializes.
package Prunt.Default_Modules.Homing.Registration.No_Input_Switches_Test is

   function All_Tests return Trendy_Test.Test_Group;
   --  Return the tests of homing on hardware without input switches. The instance must have no input switches and no
   --  TMC2240 motors, so that the controller activates neither the Input Switches nor the TMC2240 Drivers module.

end Prunt.Default_Modules.Homing.Registration.No_Input_Switches_Test;
