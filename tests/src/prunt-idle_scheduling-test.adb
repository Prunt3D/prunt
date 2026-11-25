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

package body Prunt.Idle_Scheduling.Test is

   use type Interfaces.C.int;

   function C_Use_Idle_Scheduling return Interfaces.C.int
   with Import, Convention => C, External_Name => "prunt_use_idle_scheduling";
   --  As Use_Idle_Scheduling, but return 1 if it changed the CPU policy plus 2 if it changed the I/O class.

   procedure Test_Idle_Scheduling_Applies_To_Calling_Thread (T : in out Trendy_Test.Operation'Class) is
      Main_CPU_Before, Main_IO_Before : Boolean;
      Main_CPU_After, Main_IO_After   : Boolean;
      Worker_CPU, Worker_IO           : Boolean := False;
      CPU_Allowed, IO_Allowed         : Boolean := False;
   begin
      T.Register;

      Get_Calling_Thread_Scheduling (Main_CPU_Before, Main_IO_Before);

      --  The system may refuse either change, which Use_Idle_Scheduling then skips. A new thread is refused as the
      --  worker would be, so a probe finds out which changes the worker can expect.
      declare
         task Probe;

         task body Probe is
            Changed : constant Interfaces.C.int := C_Use_Idle_Scheduling;
         begin
            CPU_Allowed := Changed mod 2 = 1;
            IO_Allowed := (Changed / 2) mod 2 = 1;
         end Probe;
      begin
         null;
      end;

      declare
         task Worker;

         task body Worker is
         begin
            Use_Idle_Scheduling;
            Get_Calling_Thread_Scheduling (Worker_CPU, Worker_IO);
         end Worker;
      begin
         null;
      end;

      T.Assert (Worker_CPU = CPU_Allowed, "The calling thread moves to the SCHED_IDLE CPU policy where allowed");
      T.Assert (Worker_IO = IO_Allowed, "The calling thread moves to the idle I/O class where allowed");

      Get_Calling_Thread_Scheduling (Main_CPU_After, Main_IO_After);
      T.Assert
        (Main_CPU_After = Main_CPU_Before and then Main_IO_After = Main_IO_Before,
         "Other threads keep their scheduling");
   end Test_Idle_Scheduling_Applies_To_Calling_Thread;

   function All_Tests return Trendy_Test.Test_Group
   is ([Test_Idle_Scheduling_Applies_To_Calling_Thread'Access]);

end Prunt.Idle_Scheduling.Test;
