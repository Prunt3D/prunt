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

package body Prunt.Idle_Scheduling is

   use type Interfaces.C.int;

   function C_Use_Idle_Scheduling return Interfaces.C.int
   with Import, Convention => C, External_Name => "prunt_use_idle_scheduling";
   --  Both C functions return 1 for the CPU policy plus 2 for the I/O class.

   function C_Idle_Scheduling_State return Interfaces.C.int
   with Import, Convention => C, External_Name => "prunt_idle_scheduling_state";

   procedure Use_Idle_Scheduling is
      Changed : constant Interfaces.C.int := C_Use_Idle_Scheduling;
      pragma Unreferenced (Changed);
   begin
      null;
   end Use_Idle_Scheduling;

   procedure Get_Calling_Thread_Scheduling (CPU_Idle, IO_Idle : out Boolean) is
      State : constant Interfaces.C.int := C_Idle_Scheduling_State;
   begin
      CPU_Idle := State mod 2 = 1;
      IO_Idle := (State / 2) mod 2 = 1;
   end Get_Calling_Thread_Scheduling;

end Prunt.Idle_Scheduling;
