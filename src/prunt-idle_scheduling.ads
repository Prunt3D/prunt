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

package Prunt.Idle_Scheduling is

   --  Lowers background threads, such as a print-time estimator's, below everything else on Linux, so that starving
   --  them is the only effect they can have on motion. Ada task priorities are not used for this: Prunt does not run
   --  with a real-time dispatching policy, so they would have no effect.

   procedure Use_Idle_Scheduling;
   --  Move the calling thread, and no other, to the SCHED_IDLE CPU policy and the idle I/O class. It then runs only on
   --  a CPU that nothing else wants and reads only from a disk that nothing else is reading. This is best effort: a
   --  change the system refuses is skipped, as the thread then only runs as it otherwise would.

   procedure Get_Calling_Thread_Scheduling (CPU_Idle, IO_Idle : out Boolean);
   --  Report whether the calling thread is in the SCHED_IDLE CPU policy and in the idle I/O class.

end Prunt.Idle_Scheduling;
