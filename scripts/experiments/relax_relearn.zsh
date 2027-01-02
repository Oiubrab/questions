#!/usr/bin/env zsh
# Does a cat relearn when its world changes, with this relaxation and this use? All arms at once, the same seeds in each (balance plan A.1).
#   scripts/experiments/relax_relearn.zsh TAG          -> results/TAG/<arm>/s<seed>/; then: python3 scripts/probes/relearn_curve.py results/TAG
# CONDITIONS: instead of LIFE, worlds that change (--conditions, b: walls, m: mice, d: dogs, and for how many moves: "b0m1d0:1500,b6m3d1:1500")
# WORLD: flags of the world beside LIFE, to turn the legs somewhere else than in the open field ("--world random --blocks 6 --mice 3 --dogs 2")
# ARMS "name=flags;..."; SEEDS; LIFE: the schedule (--relearn-schedule, in moves); BRAIN: which brain; LIMIT: seconds until all is stopped (the 5-minute limit)
set -u
cd ${0:A:h}/../..
TAG=${1:?usage: relax_relearn.zsh TAG}
ARMS=${ARMS:-"x1=;x4=--relax-mult 2.2 --hebb 111;x16=--relax-mult 7.7 --hebb 111;x40=--relax-mult 18 --hebb 111"}
SEEDS=${SEEDS:-"1201 1202 1203 1204"}
LIFE=${LIFE:-"A:2000,L180:4000"}
BRAIN=${BRAIN:-"--central-rows 32 --receptors 16 --cone-columns 1"}
LIMIT=${LIMIT:-290}
CONDITIONS=${CONDITIONS:-}
WORLD=${WORLD:-}
change=(--relearn-schedule $LIFE); [[ -n $CONDITIONS ]] && { LIFE=$CONDITIONS; change=(--conditions $CONDITIONS) }
bars=0; for part in ${(s:,:)LIFE}; do (( bars += ${part#*:} )); done
t0=$SECONDS
for arm in ${(s:;:)ARMS}; do
  for s in ${=SEEDS}; do
    out=results/$TAG/${arm%%=*}/s$s; mkdir -p $out
    { timeout $(( LIMIT - (SECONDS - t0) )) env q q/programs/cat_mouse.q --seed $s --bars $bars $change --lockstep --speed 0 --tick-rate 10 \
      ${=WORLD} ${=BRAIN} ${=arm#*=} --output-dir $out < /dev/null > $out/run.txt 2>&1 || print "stopped or failed: $out" } &      # ("a || b &" puts only b in the background)
  done
done
wait
print "$(( SECONDS - t0 )) s"
