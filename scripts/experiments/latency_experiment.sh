#!/usr/bin/env bash
# TIME LIMIT (user, 2026-12-28): a test takes 5 minutes at most, and this script's full settings take longer. Cut them to fit, or
# run it in full only with the user's yes (CLAUDE.md, "The 5-minute limit on tests").
# Viewer plan G7 (§10.5): how fast can the world go before the brain hunts worse? The same brain, paired by seed, in
# lockstep (the world waits: no latency) and in real time at several speeds; also in pillars, and with bigger brains.
#
# Usage: [SECONDS_EACH=300] [JOBS=6] [ARMS="open:5:1 ..."] scripts/experiments/latency_experiment.sh [K] [TAG]
#   K: seeds 1..K (default 16); TAG: label suffix (default today's date)
#   ARMS: WORLD:CENTRAL_ROWS:SPEED, speed 0 = lockstep (default: §10.5's). An arm that is complete is kept.
#   SECONDS_EACH: world time per run. About 45 minutes in all, most of it at speeds 1 and 4. Leave the machine alone
#   meanwhile: in real time, other work on it changes the result. Report: results/latency_<TAG>/report.txt
set -u
cd "$(dirname "$0")/../.." || exit 2
K=${1:-16}; TAG=${2:-$(date +%Y%m%d)}; EACH=${SECONDS_EACH:-300}
JOBS=${JOBS:-6}   # runs at a time: each has a brain and a world, and must not wait for a core (6 of 8 cores, §10.5)
ARMS=${ARMS:-"open:5:0 open:5:64 open:5:32 open:5:16 open:5:8 open:5:4 pillars:5:0 pillars:5:64 pillars:5:16 pillars:5:4 open:6:0 open:6:64 open:6:16 open:6:4 open:9:0 open:9:64 open:9:16 open:9:4 open:5:1"}
IDS=$(seq -s ' ' 1 "$K"); OUT="results/latency_$TAG"; mkdir -p "$OUT"
for arm in $ARMS; do
  IFS=: read -r world rows speed <<< "$arm"
  label="${world}_rows${rows}_speed${speed}"
  [ "$(ls "$OUT/$label"/s*/summary.csv 2>/dev/null | wc -l)" -ge "$K" ] && continue
  flags=(--bars $((EACH * 10)) --central-rows "$rows")
  [ "$world" = open ] || flags+=(--world "$world")
  if [ "$speed" = 0 ]; then flags+=(--lockstep --speed 0); else flags+=(--speed "$speed"); fi
  scripts/run_trials.sh -l "latency_$TAG/$label" -i "$IDS" -j "$JOBS" -- "${flags[@]}" || exit 1
done
q q/programs/analysis/latency_report.q "$OUT" < /dev/null | tee "$OUT/report.txt"
