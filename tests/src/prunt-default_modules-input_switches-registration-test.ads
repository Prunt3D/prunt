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
with Prunt.Worker_Release_Test_Support;

generic
   State_Reads : in out Prunt.Worker_Release_Test_Support.Read_Fault;
   --  Counts the switch state reads made through Input_Switch_Hardware and can make them fail.
package Prunt.Default_Modules.Input_Switches.Registration.Test is

   function All_Tests return Trendy_Test.Test_Group;
   --  Return input switch module tests.

   function Visibility_Tests return Trendy_Test.Test_Group;
   --  Return the tests of which switches the configuration presents. They read no switch states, so they also suit
   --  hardware whose switches are all hidden.

end Prunt.Default_Modules.Input_Switches.Registration.Test;
