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

--  A check that the calling thread's floating-point environment is the one GNATprove's proofs of Prunt assume.

package Prunt.Float_Environment is

   function Is_IEEE return Boolean;
   --  Whether the calling thread rounds every floating-point operation to nearest, ties to even, and keeps denormal
   --  operands and results rather than flushing them to zero.

   procedure Check;
   --  Raise Program_Error unless Is_IEEE. That environment is the default on x86-64 and AArch64, but each thread has
   --  its own and code linked into the program can change it. Every task which runs proved code calls this before
   --  running any. The environment task, which runs proved code to compute the tables that some units of the planner
   --  initialise when they are elaborated, calls it when this package is elaborated, which Prunt.Motion_Planner, the
   --  parent of those units, makes happen first (pragma Elaborate_All). See docs/floating_point.md.

end Prunt.Float_Environment;
