#!/usr/bin/env sh

set -e

# Exercise the same checks and optimization as production when requested.
PRUNT_TEST_PROFILE=${PRUNT_TEST_PROFILE:-development}
case "$PRUNT_TEST_PROFILE" in
   development|release) ;;
   *) printf '%s\n' 'PRUNT_TEST_PROFILE must be development or release' >&2; exit 1 ;;
esac

build_tests() {
   if [ -n "${PRUNT_TEST_RUNTIME:-}" ]; then
      alr build --"$PRUNT_TEST_PROFILE" --profiles=prunt="$PRUNT_TEST_PROFILE" -- --RTS="$PRUNT_TEST_RUNTIME" "$@"
   else
      alr build --"$PRUNT_TEST_PROFILE" --profiles=prunt="$PRUNT_TEST_PROFILE" -- "$@"
   fi
}

# Build everything the tests need, starting in the repository root and ending in tests/, then write the tests crate's
# Alire environment to the file named by $1. The test programs then run with that environment instead of through
# `alr exec`: every alr command first syncs its workspace, which can redeploy dependencies in Alire's shared cache, and
# Alire does not lock that cache against other alr processes, so an `alr exec` per integration scenario could break
# builds running in other checkouts.
build() {
   # Build the project using the validation build profile to enforce static analysis and coding style.
   [ "$PRUNT_SKIP_VALIDATION" = true ] || alr build --validation

   cd tests

   [ "$PRUNT_DO_GNATCOV" = true ] && alr exec -- gnatcov setup --prefix=./gnatcov_rts

   # The test suite needs a lot of cleaning up before validation works
   # [ "$PRUNT_SKIP_VALIDATION" = true ] || alr build --validation

   # Instrument the project code for coverage analysis.
   [ "$PRUNT_DO_GNATCOV" = true ] && GPR_PROJECT_PATH="$GPR_PROJECT_PATH:./gnatcov_rts/share/gpr" alr exec -P2 -- gnatcov instrument --level=stmt+mcdc+gexpr --dump-trigger=manual --projects=prunt.gpr --projects=tests.gpr --no-subprojects --ada=2022

   # Build testsuite with instrumented code.
   [ "$PRUNT_DO_GNATCOV" = true ] && GPR_PROJECT_PATH="$GPR_PROJECT_PATH:./gnatcov_rts/share/gpr" build_tests --src-subdirs=gnatcov-instr --implicit-with=gnatcov_rts.gpr
   [ "$PRUNT_DO_GNATCOV" = true ] || build_tests

   # Quiet, as alr can print progress to standard output, which would then be run as commands below.
   alr -n -q printenv --unix > "$1"
   . "$1"

   # Prunt's pre-build step checks the physical dimensions of Prunt's own sources, which the compiler does not check.
   # Check the tests' sources here, after building them has configured Prunt with the mocked sources they need. The
   # cache keeps the results of unchanged sources, so only changed ones and those depending on them are checked again.
   ../dimension_check/bin/dimension_check -P tests.gpr --cache .dimension_check_cache
}

# Running again through alr-hold below: build only.
if [ -n "${_PRUNT_RUN_TESTS_ENV_FILE:-}" ]; then
   build "$_PRUNT_RUN_TESTS_ENV_FILE"
   exit 0
fi

env_file=$(mktemp)
# With a relative TMPDIR the name is relative, and would name another file once the steps below change into tests.
case $env_file in
   /*) ;;
   *) env_file=$PWD/$env_file ;;
esac
trap 'rm -f "$env_file"' EXIT

if command -v alr-hold > /dev/null 2>&1; then
   # Some machines wrap alr so that only one build runs at a time, with alr-hold holding that lock across several
   # commands. Hold it for the whole build so that no other build runs between the steps, but not while the tests run.
   _PRUNT_RUN_TESTS_ENV_FILE=$env_file alr-hold sh "$0"
else
   (build "$env_file")
fi

cd tests
. "$env_file"

rm -f gnatcov_out/*.xcov
rm -f gnatcov_out/*.html
rm -f gnatcov_out/*.css
rm -f *.srctrace

# Run the instrumented testsuite. This will produce at least one .srctrace file for the coverage analysis.
[ "$PRUNT_XCOV_DUMP" = true ] && ./bin/tests xcov_dump "$@"
[ "$PRUNT_XCOV_DUMP" = true ] || ./bin/tests "$@"

if [ "$PRUNT_SKIP_INTEGRATION" != true ]; then
   PRUNT_INTEGRATION_JOBS=${PRUNT_INTEGRATION_JOBS:-$(getconf _NPROCESSORS_ONLN 2>/dev/null || printf '1')}
   case "$PRUNT_INTEGRATION_JOBS" in
      ''|*[!0-9]*|0) PRUNT_INTEGRATION_JOBS=1 ;;
   esac
   export PRUNT_XCOV_DUMP

   integration_scenarios=$(./bin/integration_tests --list "$@")
   if [ -n "$integration_scenarios" ]; then
      printf '%s\n' "$integration_scenarios" |
         xargs -n 1 -P "$PRUNT_INTEGRATION_JOBS" sh -c '
            scenario=$1

            if [ "$PRUNT_XCOV_DUMP" = true ]; then
               ./bin/integration_scenario_runner xcov_dump --scenario="$scenario" --prunt-web-server-port=0
            else
               ./bin/integration_scenario_runner --scenario="$scenario" --prunt-web-server-port=0
            fi
         ' sh
   fi
fi

# Run the GNATcov code coverage analysis on the trace files.
# tests.gpr can be added below to check that all tests are being run.
[ "$PRUNT_DO_GNATCOV" = true ] && gnatcov coverage -P tests.gpr --annotate=report --output-dir=gnatcov_out --level=stmt+mcdc+gexpr --projects=prunt.gpr --no-subprojects *.srctrace
[ "$PRUNT_DO_GNATCOV" = true ] && gnatcov coverage -P tests.gpr --annotate=shtml+ --output-dir=gnatcov_out --level=stmt+mcdc+gexpr --projects=prunt.gpr --no-subprojects *.srctrace
[ "$PRUNT_DO_GNATCOV" = true ] && gnatcov coverage -P tests.gpr --annotate=xcov+ --output-dir=gnatcov_out --level=stmt+mcdc+gexpr --projects=prunt.gpr --no-subprojects *.srctrace
# gnatcov coverage -P tests.gpr --annotate=sarif --output-dir=gnatcov_out --level=stmt+mcdc+gexpr --projects=prunt.gpr --no-subprojects *.srctrace
# gnatcov coverage -P tests.gpr --annotate=cobertura --output-dir=gnatcov_out --level=stmt+mcdc+gexpr --projects=prunt.gpr --no-subprojects *.srctrace

[ "$PRUNT_XCOV_DUMP" = true ] && python3 generate_coverage.py -P tests.gpr

exit 0
