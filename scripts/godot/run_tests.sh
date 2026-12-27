#!/usr/bin/env bash
# The Godot world's tests: the world's rules (no brain), and the running game with real q brains, side by side.
# Exits 1 on a failure. Run from anywhere: scripts/godot/run_tests.sh   (TEST_TIMEOUT_S=90 is the limit for each)
set -u
cd "$(dirname "$0")/../.." || exit 2
logs=$(mktemp -d)
trap 'rm -r "$logs"' EXIT
tests=(run_tests run_worlds_tests run_sim_tests)
pids=()
for t in "${tests[@]}"; do
  timeout "${TEST_TIMEOUT_S:-90}" godot --headless --path godot --script "res://tests/$t.gd" > "$logs/$t" 2>&1 &
  pids+=($!)
done
status=0
for i in "${!tests[@]}"; do
  if wait "${pids[$i]}"; then verdict=ok; else verdict=FAILED; status=1; fi
  # an error in the script ends that test where it stands, and the rest still exits 0
  if grep -q 'SCRIPT ERROR' "$logs/${tests[$i]}"; then verdict="FAILED (script error)"; status=1; fi
  echo "${tests[$i]}: $verdict"
  grep -vE '^Godot Engine|^$' "$logs/${tests[$i]}"
done
exit $status
