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

with Interfaces.C;

package body Prunt.Float_Environment is

   function C_Is_IEEE return Interfaces.C.int
   with Import, Convention => C, External_Name => "prunt_float_environment_is_ieee";
   --  Nonzero where the environment is the assumed one. See prunt_float_environment.c.

   function Is_IEEE return Boolean is
      use type Interfaces.C.int;
   begin
      return C_Is_IEEE /= 0;
   end Is_IEEE;

   procedure Check is
   begin
      if not Is_IEEE then
         raise Program_Error
           with
             "The floating-point environment of this thread does not round to nearest or flushes denormal numbers to "
             & "zero, so the proved planner code would not compute what was proved.";
      end if;
   end Check;

begin
   Check;
end Prunt.Float_Environment;
