#!/usr/bin/env bash
# Is the Godot world the q world? (viewer plan G2, acceptance.) The scripted cats need no brain, so any difference in how
# often they catch the mouse is a difference between the worlds. Every world is played by every script in both, with the
# Godot world set to the q world's grain (10 ticks a second, 5-unit steps, jumping mice), and
# q/programs/analysis/world_parity.q compares the catch rates, seed groups against seed groups.
#
# Usage: [BARS=2000] [JOBS=8] [FIRST=1] [ONLY="open:planner rooms:persist"] scripts/experiments/world_parity.sh [K] [TAG]
#   K: seeds (default 16), from FIRST on; TAG: label suffix (default today's date); ONLY: these world:script pairs (default
#   all 50). Results: results/parity_<TAG>/. All 50 with 16 seeds take about 9 minutes with 11 jobs on 16 threads.
set -u
cd "$(dirname "$0")/../.." || exit 2
K=${1:-16}; TAG=${2:-$(date +%Y%m%d)}; BARS=${BARS:-2000}; JOBS=${JOBS:-8}; FIRST=${FIRST:-1}; ONLY=${ONLY:-}
OUT="results/parity_$TAG"; mkdir -p "$OUT"
AS_Q="--tick-rate 10 --even-steps false --mouse-moves jumps --lockstep --speed 0"
WORLDS=("open=" "blink=--blink 20:20" "seethru=--world pillars --see-through" "pillars=--world pillars" "wall=--world wall"
  "rooms=--world rooms" "random=--world random --layout-every 500" "mice=--world rooms --mice 3" "evasive=--evasive" "dog=--distractor")
for w in "${WORLDS[@]}"; do
  for p in random greedy reactive persist planner; do
    if [ -n "$ONLY" ] && [[ " $ONLY " != *" ${w%%=*}:$p "* ]]; then continue; fi
    for s in $(seq "$FIRST" $((FIRST + K - 1))); do
      common="q/programs/cat_mouse.q --seed $s --bars $BARS --policy $p ${w#*=}"
      echo "$common --internal-world --output-dir $OUT/q_${w%%=*}_$p/s$s/"
      echo "$common $AS_Q --output-dir $OUT/godot_${w%%=*}_$p/s$s/"
    done
  done
done | xargs -P "$JOBS" -I{} sh -c 'q {} < /dev/null > /dev/null 2>&1 || echo "FAILED: {}" >&2'
q q/programs/analysis/world_parity.q "$OUT" < /dev/null | tee "$OUT/report.txt"
