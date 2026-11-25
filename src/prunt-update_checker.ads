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

with Prunt.Logger;

generic
   with package My_Logger is new Prunt.Logger (<>);
   Details : Update_Check_Details;
package Prunt.Update_Checker is

   type Check_State is (Pending, Checked, Failed);
   --  Pending is before the first check ends, Checked is after a check succeeds, and Failed is after a check fails
   --  while none has succeeded.

   type Check_Result (State : Check_State := Pending) is record
      case State is
         when Pending =>
            null;

         when Checked =>
            Update_Available : Boolean;
            --  True when the latest release is not Details.Expected_Tag.
            Update_URL       : Virtual_String;
            --  The address of the latest release's page.

         when Failed =>
            Failure : Virtual_String;
            --  The exception that ended the latest check.
      end case;
   end record;

   function Latest_Result return Check_Result;
   --  Return the outcome of the latest check without waiting for Checker. A failed check does not replace the result
   --  of an earlier successful one, which stays the newest known release while Checker waits to retry. Details.Method
   --  = None gives Checked with no update.

   task Checker;
   --  Check for a new release once a day, or an hour after a failed check, and publish each outcome for Latest_Result.

end Prunt.Update_Checker;
