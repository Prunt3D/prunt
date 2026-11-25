# Floating-point semantics

GNATprove's proofs of Prunt's planner code ([the profile generator](spark_trajectory.md), [the corner
blender](spark_blender.md) and [the eigenvalue solver](spark_lapack.md)) are about a model of floating-point
arithmetic. They hold for the compiled program only where it computes what the model says. The SPARK User's Guide
lists what the model assumes ([Semantics of Floating Point
Operations](https://docs.adacore.com/spark2014-docs/html/ug/en/appendix/semantics_of_floating_point_operations.html)
and section 8.2.8.3 of [Applying SPARK in
Practice](https://docs.adacore.com/spark2014-docs/html/ug/en/usage_scenarios.html)). This page says how Prunt keeps
each assumption on x86-64 and AArch64, and what checks it.

| Assumption | How Prunt keeps it | What checks it |
|---|---|---|
| IEEE 754 binary64 operations | Long_Float is binary64 and both targets compute it with their vector units (SSE2 on x86-64) | Nothing; it is the ABI of both targets |
| Each product and sum rounded on its own | `-ffp-contract=off` in `prunt.gpr` and in every project which links Prunt | `check_binary_float_semantics.sh` |
| Rounding to nearest, ties to even, no flushing of denormal numbers | The default environment of both targets | `Prunt.Float_Environment.Check` on every thread which runs proved code |
| An elementary function gives equal results for equal arguments | `Opaque_Math` for every elementary function but the square root | `prebuild` and `check_binary_float_semantics.sh` |

## Fused multiply-adds

A fused multiply-add computes `A * B + C` with one rounding instead of two. GCC forms them wherever the target has
the instruction unless `-ffp-contract=off` is given: AArch64 always has it, and x86-64 has it with `-mfma` or an
`-march` which implies it. The proofs bound the rounding of each operation, and the compensated arithmetic of the
profile generator computes rounding errors exactly ([the monotonicity proof](spark_trajectory_monotonicity.md),
section 0), so a fused operation makes a proved result wrong.

`prunt.gpr` passes the switch, but that is not enough. GCC decides whether to fuse by the switches of the function
which code ends up in after inlining, not those of the unit it came from, and it inlines across units (`-gnatn2`
and link-time optimization). A program's own units instantiate Prunt's generics, the planner among them, and have
Prunt's proved functions inlined into them, so they fuse the proved code unless they too are compiled with the
switch. A two-unit test showed it: a function compiled with `-ffp-contract=off`, inlined into a caller compiled
without it, computed `0.1 * 0.3 - 0.03` fused, as 1.7e-18 instead of 0. `tests/tests.gpr` and
`prunt_simulator/prunt_simulator.gpr` pass the switch for this reason. Any other program which links Prunt must as
well.

`check_binary_float_semantics.sh BINARY [FUNCTION_REGEX]` lists every fused multiply-add in the functions of a linked
program whose names match `FUNCTION_REGEX` (default `^prunt`, which takes in Prunt's units and the units of a program
named `prunt_*`), and fails if there is one. It needs the binary's symbols to tell its functions apart, so it fails on
a stripped binary too. The simulator's Alire manifest runs it after every build.

## The floating-point environment

The rounding mode and the flushing of denormal numbers are set per thread, in MXCSR on x86-64 and FPCR on AArch64.
Both default to rounding to nearest without flushing, and nothing in Prunt changes them, but code linked into a
program can: a library built with `-ffast-math` sets flushing when it is loaded. `Prunt.Float_Environment.Check`
raises `Program_Error` unless the calling thread rounds to nearest and flushes nothing. The planner's task calls it
when it is set up, and so does the step generator's, which evaluates the planned profiles and blends. The environment
task runs proved code too, when it elaborates units which compute tables, such as
`Prunt.Motion_Planner.Stereographic_Kernel.Sample_Nodes.Table`, which builds and certifies the blender's sample nodes.
It checks its environment when it elaborates `Prunt.Float_Environment`, which `Prunt.Motion_Planner`, the parent of
all of them, elaborates first.

## Elementary functions

GNATprove takes `Sin`, `Cos`, `Exp`, `Log`, `Arctan` and `"**"` of `Ada.Numerics.Generic_Elementary_Functions` to be
mathematical functions: two calls with equal arguments give equal results, wherever they are. A proof may rest on
that, for example by taking the value which one function's postcondition states to be the one which its caller
computes again. GCC does not keep to it, in two ways:

- **Evaluation at compile time.** Where GCC knows the argument, it computes the result itself, correctly rounded.
  glibc's functions are not correctly rounded for every argument: for random arguments, `sin`, `cos`, `exp` and
  `pow` differed from the correctly rounded result about once in a thousand (`log` not in 200,000). A call which
  GCC evaluates and one which it leaves to glibc can then disagree.
- **Vectorization.** On x86-64 Linux the GNAT runtime (since GCC 13) declares the C library's `sin`, `cos`, `exp`,
  `log` and `pow` with the `simd` attribute, so GCC vectorizes a loop of calls with glibc's vector functions
  (`_ZGVbN2v_sin` and the like). These differ from the scalar functions in the last place for most arguments. This
  happened to the start of the root iteration of `Stereographic_Curves` as soon as its overflow checks were
  removed, and changed the planned motion.

A program which GNATprove proves entirely, an assertion that `Sines (X) (1) = Sin (X (1))` where `Sines` builds an
array of `Sin (X (I))`, fails when compiled with `-O2` for this reason. The SPARK User's Guide states the
assumption only for portability to other compilers (section 8.2.8.3), and says GNAT keeps it.

The proved units therefore call every elementary function but the square root through `Opaque_Math`, an instance of
`Prunt.Motion_Planner.Opaque_Elementary_Functions` in `Stereographic_Kernel.Elementary` and in
`Trajectory.Elementary`. Each of its functions has GCC's `noipa` attribute, so GCC can neither inline it, nor
specialize it for a known argument, nor vectorize a loop of calls of it, and every call runs glibc's scalar function
on its argument. The square root needs no such care: IEEE 754 requires it to be correctly rounded, so the instruction,
the library, a vector instruction and GCC's own evaluation all give the same result. `Prunt."**"`, the power with a
real exponent which `X ** 0.5` calls, has the attribute too.

`prebuild`, which runs before every build, rejects a line of a proved unit (one which `prove.sh` proves) which names
an instance of the elementary functions other than to call its square root, or which names a package of elementary
functions other than where the two `Elementary` units instantiate them. It reads the text, so it catches a call, a
use clause or a renaming written in the usual way, not every way the language allows. `check_binary_float_semantics.sh`
fails if a program calls any of glibc's vector functions at all.

## Not covered

- Elementary functions in code which is not proved, such as the planner itself, are still evaluated at compile time
  where GCC knows the argument. That cannot make a proof wrong. Their vectorization would change planned motion, and
  the binary check finds it.
- glibc chooses among implementations of some functions by the processor it runs on, so two machines can compute
  different results. Within one run of the program a function is one implementation.
- On x86-64, `-mfpmath=387` would compute in x87 registers with excess precision. Nothing passes it, and nothing
  checks for it.
