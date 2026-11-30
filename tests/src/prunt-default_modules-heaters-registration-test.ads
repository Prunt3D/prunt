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

with Prunt.Default_Modules.Blocking_Tracker.Registration;
with Trendy_Test;
with Prunt.Worker_Release_Test_Support;

generic
   Heater_Disable_Count : in out Natural;
   Fail_Heater_Start : in out Boolean;
   Current_Reads : in out Prunt.Worker_Release_Test_Support.Read_Fault;
   --  Counts the heater current reads and can make them fail or stall, which ends or stalls the current reporter.
   type Write_Hook is access procedure;
   Hardware_Target : in out Temperature;
   --  The last target set on any heater's hardware.
   On_Hardware_Write : in out Write_Hook;
   --  Called once, and then cleared, after the next target is set on the hardware.
   Program_Input_Count : in out Natural;
   Last_Program_Input_Value : in out Dimensionless;
   Last_Program_Input_Applies_From : in out Command_Index;
   --  How many server values the heater hardware has been sent, and the last.
   with package Blocking_Tracker_Registration is new Blocking_Tracker_Module.Registration (<>);
   --  The generated Module types of the other modules this test initializes.
package Prunt.Default_Modules.Heaters.Registration.Test is
   function All_Tests return Trendy_Test.Test_Group;
end Prunt.Default_Modules.Heaters.Registration.Test;
