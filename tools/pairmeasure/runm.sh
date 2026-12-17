#!/bin/bash
# runm.sh BUILD TEST SCRIPT OUT [extra ctil args...]: run SCRIPT (an m-*.lisp here) with TEST's inputs
# (its own test file replaced) in the xspe build tree BUILD; OUT gets stdout, OUT.err the rest.
# Measurement only (one run per pair): a hand pair's plans against AUTO-PAIR-PLANS, per variant with its price.
set -u
B=$1; test=$2; script=$3; out=$4; shift 4
inputs=$(cd "$B" && ctest -N -V -R "^${test}\$" 2>/dev/null | grep -o '"-DINPUT=[^"]*"' | head -1 | sed 's/^"-DINPUT=//; s/"$//')
[ -n "$inputs" ] || { echo "no inputs for $test in $B"; exit 2; }
rsp=$(mktemp)
echo "$inputs" | tr ';' '\n' | sed '$d' > "$rsp"
echo "$(cd "$(dirname "$script")" && pwd)/$(basename "$script")" >> "$rsp"
start=$(date +%s)
"$B/tools/ctil/ctil" @"$B/tests/ctilopts/${test}.rsp" "$@" --eval @"$rsp" > "$out" 2> "$out.err"
rc=$?
echo "[exit $rc] $(( $(date +%s) - start )) s" >> "$out"
rm -f "$rsp"
