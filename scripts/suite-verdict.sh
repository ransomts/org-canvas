#!/usr/bin/env bash
# suite-verdict.sh LABEL LOG STATUS
#
# Decide whether a test run passed, for .githooks/pre-push.  LOG holds the
# run's stdout and stderr and STATUS its exit status.  Exits 0 only when
# buttercup's tally says 0 failed and STATUS is 0; anything else, a log
# with no tally included, prints BLOCKED and exits 1.
#
# grep needs -a here: a spec can print null bytes, and without it grep
# calls the log binary and prints no count, which once let 249 failures
# through as none.
set -uo pipefail

label=$1 log=$2 status=${3:-}

failed=$(LC_ALL=C grep -a -oP '^Ran \d+ .*specs?, \K\d+(?= failed)' "$log" | tail -n 1)

if [ -z "$failed" ]; then
  echo "BLOCKED: the $label run printed no test tally (exit ${status:-unknown}); see the log above."
  exit 1
fi
if [ "$failed" -gt 0 ]; then
  echo "BLOCKED: $failed test(s) failed on $label."
  LC_ALL=C grep -a -E '^FAILED|^Ran ' "$log" | cut -c1-300 | tail -n 20
  exit 1
fi
if [ "$status" != 0 ]; then
  echo "BLOCKED: the $label run exited ${status:-without a status} although no test failed; see the log above."
  exit 1
fi
