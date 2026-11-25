/*
 * Part of the Prunt Motion Controller
 * 
 * Copyright (C) 2026 Liam Powell (liam@prunt3d.com)
 * 
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
 * documentation files (the "Software"), to deal in the Software without restriction, including without limitation the
 * rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and to
 * permit persons to whom the Software is furnished to do so, subject to the following conditions:
 * 
 * The above copyright notice and this permission notice (including the next paragraph) shall be included in all
 * copies or substantial portions of the Software.
 * 
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
 * THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
 * TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
 * SOFTWARE.
 */

#define _GNU_SOURCE
#include <sched.h>
#include <sys/syscall.h>
#include <unistd.h>

/* Values from linux/ioprio.h, which is not installed everywhere. */
#define PRUNT_IOPRIO_WHO_PROCESS 1
#define PRUNT_IOPRIO_CLASS_SHIFT 13
#define PRUNT_IOPRIO_CLASS_IDLE 3

/* Results are 1 for the CPU policy plus 2 for the I/O class. With a zero ID, Linux applies both calls to the calling
 * thread only, not to the rest of the process. */

int prunt_use_idle_scheduling(void)
{
    int result = 0;
#ifdef SCHED_IDLE
    struct sched_param param = {0};
    if (sched_setscheduler(0, SCHED_IDLE, &param) == 0)
        result |= 1;
#endif
#ifdef SYS_ioprio_set
    if (syscall(SYS_ioprio_set, PRUNT_IOPRIO_WHO_PROCESS, 0, PRUNT_IOPRIO_CLASS_IDLE << PRUNT_IOPRIO_CLASS_SHIFT) == 0)
        result |= 2;
#endif
    return result;
}

int prunt_idle_scheduling_state(void)
{
    int result = 0;
#ifdef SCHED_IDLE
    if (sched_getscheduler(0) == SCHED_IDLE)
        result |= 1;
#endif
#ifdef SYS_ioprio_get
    long priority = syscall(SYS_ioprio_get, PRUNT_IOPRIO_WHO_PROCESS, 0);
    if (priority >= 0 && (priority >> PRUNT_IOPRIO_CLASS_SHIFT) == PRUNT_IOPRIO_CLASS_IDLE)
        result |= 2;
#endif
    return result;
}
