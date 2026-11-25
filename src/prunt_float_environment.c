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
 *
 */

#include <stdint.h>

/* Whether the calling thread's floating-point environment is the one GNATprove's proofs of Prunt assume: every
 * operation rounded to nearest, ties to even, and denormal operands and results kept rather than flushed to zero.
 * Each thread has its own environment, so each thread which runs proved code asks. See docs/floating_point.md. */
int prunt_float_environment_is_ieee(void)
{
#if defined(__x86_64__)
    /* MXCSR: bits 13 and 14 select the rounding, zero being to nearest, bit 15 flushes results which underflow to
     * zero, and bit 6 treats denormal operands as zero. */
    unsigned int mxcsr = __builtin_ia32_stmxcsr();
    return (mxcsr & 0xE040u) == 0;
#elif defined(__aarch64__)
    /* FPCR: bits 22 and 23 select the rounding, zero being to nearest, and bit 24 flushes denormal operands and
     * results to zero. Where FEAT_AFP is implemented, bit 0 flushes denormal inputs to zero and bit 1 selects an
     * alternate handling of flushing and of the minimum and maximum; both read as zero where it is not. */
    uint64_t fpcr;
    __asm__ __volatile__("mrs %0, fpcr" : "=r"(fpcr));
    return (fpcr & ((UINT64_C(3) << 22) | (UINT64_C(1) << 24) | UINT64_C(3))) == 0;
#else
#error "prunt_float_environment_is_ieee: check the floating-point environment of this architecture"
#endif
}
