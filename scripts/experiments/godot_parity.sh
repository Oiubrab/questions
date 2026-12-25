#!/usr/bin/env bash
# Viewer plan G3 (§10.4): does the same brain learn the same in the Godot world as in the q world it was ported from?
# The Godot world is set to the q world's grain and waits for every move, so only the port differs. Paired by seed.
#
# Usage: [BARS=10000] [JOBS=8] [WORLDS="open pillars rooms blink"] scripts/experiments/godot_parity.sh ["SEEDS"] [TAG]
#   SEEDS: default "81 .. 96"; TAG: label suffix (default today's date). About 6 minutes. Report: results/g3_report_<TAG>.txt
set -u
cd "$(dirname "$0")/../.." || exit 2
IDS=${1:-$(seq -s ' ' 81 96)}; TAG=${2:-$(date +%Y%m%d)}; BARS=${BARS:-10000}; JOBS=${JOBS:-8}
declare -A FLAGS=([open]="" [pillars]="--world pillars" [rooms]="--world rooms" [blink]="--blink 20:20")
AS_Q="--tick-rate 10 --even-steps false --mouse-moves jumps --lockstep --speed 0"
REPORT="results/g3_report_${TAG}.txt"; : > "$REPORT"
for w in ${WORLDS:-open pillars rooms blink}; do
  # shellcheck disable=SC2086  # flag lists are deliberately word-split
  { scripts/run_trials.sh -l "g3_${w}_q_$TAG" -i "$IDS" -j "$JOBS" -- --bars "$BARS" --internal-world ${FLAGS[$w]} &&
    scripts/run_trials.sh -l "g3_${w}_godot_$TAG" -i "$IDS" -j "$JOBS" -- --bars "$BARS" $AS_Q ${FLAGS[$w]}; } || exit 1
  arms=("results/g3_${w}_q_$TAG" "results/g3_${w}_godot_$TAG")
  { echo "################ $w ################"
    q q/programs/analysis/compare.q "${arms[@]}" < /dev/null 2>&1
    q q/programs/analysis/target_report.q "${arms[@]}" < /dev/null 2>&1
    [ "$w" = open ] || q q/programs/analysis/world_report.q "${arms[@]}" < /dev/null 2>&1; } >> "$REPORT"
done
cat "$REPORT"
