#!/usr/bin/env bash
# plans/completed/CATCH_RATE_PLAN.md task D.4: learning that scales from the output (Phase D) against the Phase R
# default (--depth-scaling off) at three brain sizes, fresh seeds 49-64. One catch_rate_experiment.sh run per size,
# each paired against its own off arm (the first arm):
#   central rows 3: off, g1 (the default)                        open + re-learning + guard worlds
#   central rows 6: off, g1                                      open + re-learning
#   central rows 9: off, g1, g0, g05, steps4                     open (DEEP_BARS, scored at 10k and at the end) + re-learning
# Usage: [IDS="49 ... 64"] [SIZES="3 6 9"] [BARS=10000] [DEEP_BARS=20000] scripts/experiments/depth_experiment.sh [TAG]
# Reports: results/cr_report_<TAG>_c<rows>/. RL_SCHED and GUARD_BARS pass through (shrink them for a smoke test).
set -u
cd "$(dirname "$0")/../.." || exit 2
TAG=${1:-$(date +%Y%m%d)}
export IDS=${IDS:-$(seq -s ' ' 49 64)}
SIZES=${SIZES:-"3 6 9"}
BARS=${BARS:-10000}
DEEP_BARS=${DEEP_BARS:-20000}
OFF="--depth-scaling off"
for r in $SIZES; do
  C="--central-rows $r"
  case $r in
  3) ARMS="c3_off=$C $OFF;c3_g1=$C" STAGES="open relearn guard" GUARD_ARMS="c3_off c3_g1" BARS=$BARS \
       scripts/experiments/catch_rate_experiment.sh "${TAG}_c3" || exit 1 ;;
  9) ARMS="c9_off=$C $OFF;c9_g1=$C;c9_g0=$C --depth-gamma 0;c9_g05=$C --depth-gamma 0.5;c9_steps4=$C $OFF --punish-calls 4" \
       STAGES="open relearn" BARS=$DEEP_BARS scripts/experiments/catch_rate_experiment.sh "${TAG}_c9" || exit 1
     # also scored at 10,000 bars (epoch 5), like the shallower brains
     q q/programs/analysis/target_report.q results/cr_open_c9_{off,g1,g0,g05,steps4}_"${TAG}_c9" --epoch 5 < /dev/null \
       > "results/cr_report_${TAG}_c9/open_target_e5.txt" 2>&1 ;;
  *) ARMS="c${r}_off=$C $OFF;c${r}_g1=$C" STAGES="open relearn" BARS=$BARS \
       scripts/experiments/catch_rate_experiment.sh "${TAG}_c$r" || exit 1 ;;
  esac
done
