#!/bin/bash
# Check that a linked program keeps the floating-point semantics which GNATprove's proofs of Prunt assume, in the two
# ways a compiler setting or a code change can silently break them. See docs/floating_point.md.
#
#   ./check_binary_float_semantics.sh BINARY [FUNCTION_REGEX]
#
# 1. Nothing calls glibc's vector elementary functions (symbols starting _ZGV). GCC uses them when it vectorizes a
#    loop of calls of an elementary function, and they do not give the bits which the scalar functions give, so two
#    calls with equal arguments can then disagree, which GNATprove assumes they cannot.
#
# 2. No function whose name matches FUNCTION_REGEX (default ^prunt, which covers Prunt's units and the instances of
#    its generics in a program whose units are named prunt_*) contains a fused multiply-add. The proofs assume that
#    every product and sum is rounded on its own. GCC fuses them unless told not to with -ffp-contract=off, and the
#    switch applies to the function in which code ends up, not to the unit it came from: proved code inlined into a
#    unit compiled without the switch is fused there. Every project which links Prunt therefore needs the switch,
#    and this check finds one which lacks it. A plain x86-64 build has no fused instruction to use; AArch64 always
#    has one.
#
# Exits with status 1 and lists what it found if either check fails, and with status 2 if it cannot check, as for a
# binary without the symbols which name its functions (a stripped one) or with no function matching FUNCTION_REGEX.
# Needs objdump for the binary's architecture.
set -euo pipefail
# The output of objdump is parsed below, which its translations would break.
export LC_ALL=C

if [ $# -lt 1 ] || [ $# -gt 2 ]; then
   echo "usage: $0 BINARY [FUNCTION_REGEX]" >&2
   exit 2
fi
binary=$1
functions=${2:-^prunt}

case "$(objdump -f "$binary" | sed -n 's/^architecture: \([^,]*\).*/\1/p')" in
   i386:x86-64)
      # FMA3 (vfmadd132sd, vfnmsub231pd, vfmaddsub213ps, ...) and FMA4 (vfmaddsd, ...).
      fused='[[:space:]]vfn?m(add|sub)[a-z0-9]*[[:space:]]'
      ;;
   aarch64)
      # Scalar and Advanced SIMD (fmadd, fmla, ...) and SVE (fmad, fnmla, ...).
      fused='[[:space:]](fn?madd|fn?msub|fn?mla|fn?mls|fn?mad|fn?msb)[[:space:]]'
      ;;
   *)
      echo "$0: $binary: unknown architecture; add its fused multiply-add instructions to this script" >&2
      exit 2
      ;;
esac

failed=0

vector_calls=$(objdump -d --no-show-raw-insn "$binary" | grep -oE '<_ZGV[^>@]*' | sort -u | tr -d '<' || true)
if [ -n "$vector_calls" ]; then
   echo "$binary calls glibc's vector elementary functions:" >&2
   echo "$vector_calls" | sed 's/^/   /' >&2
   failed=1
fi

# The instructions are attributed to the function under whose label objdump lists them. A stripped binary has no
# labels for its functions, so its code would seem to be in none of them, and the check would pass without looking.
fused_report=$(objdump -d --no-show-raw-insn "$binary" | awk -v names="$functions" -v fused="$fused" '
   /^[0-9a-f]+ <.*>:$/ { name = substr($2, 2, length($2) - 3); if (name ~ names) labels++; next }
   name ~ names && $0 ~ fused { count[name]++ }
   END { print "labels " labels + 0; for (n in count) print count[n] " " n }')
if [ "$(printf '%s\n' "$fused_report" | sed -n 's/^labels //p')" = 0 ]; then
   echo "$0: $binary: no function matches $functions, so it cannot be checked for fused multiply-adds;" \
        "check a binary which is not stripped" >&2
   exit 2
fi
fused_functions=$(printf '%s\n' "$fused_report" | grep -v '^labels ' | sort -rn || true)
if [ -n "$fused_functions" ]; then
   echo "$binary has fused multiply-adds in functions matching $functions (count, function):" >&2
   echo "$fused_functions" | head -20 | sed 's/^/   /' >&2
   echo "Compile every unit of the program with -ffp-contract=off." >&2
   failed=1
fi

exit $failed
