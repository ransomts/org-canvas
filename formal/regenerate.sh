#!/bin/sh
# Rebuild the proofs and the scenario fixture the test suite reads.
#   formal/regenerate.sh          write test/push-model/scenarios.eld
#   formal/regenerate.sh --check  fail when the committed file is stale
set -eu
cd "$(dirname "$0")"
fixture=../test/push-model/scenarios.eld

lake build

# `sorry' is only a warning to Lean, and would show here as sorryAx.
axioms=$(lake env lean Axioms.lean)
echo "$axioms"
if echo "$axioms" | sed 's/.*axioms//; s/propext//; s/Classical\.choice//; s/Quot\.sound//' |
        grep -q '[A-Za-z]'; then
    echo "A theorem leans on something beyond Lean's three standard axioms." >&2
    exit 1
fi

new=$(mktemp)
trap 'rm -f "$new"' EXIT
.lake/build/bin/scenarios > "$new"
if [ "${1:-}" = --check ]; then
    if cmp -s "$new" "$fixture"; then
        echo "The fixture is current."
    else
        echo "test/push-model/scenarios.eld is stale: run formal/regenerate.sh" >&2
        exit 1
    fi
else
    mkdir -p "$(dirname "$fixture")"
    cat "$new" > "$fixture"
    echo "Wrote test/push-model/scenarios.eld"
fi
