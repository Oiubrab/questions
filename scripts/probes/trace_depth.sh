#!/usr/bin/env bash
# researchNotes/CREDIT_ASSIGNMENT.md: energy-lineage probe (q/programs/analysis/trace.q) at central rows 3, 6, 9, on
# trained brains (D.4 runs, Phase D off and on) and untrained ones (bar-0 brains, results/depth_untrained_c*), 8 seeds each.
# Vision slices are replayed from the matching D.4 off run's log. Output: results/trace_<TAG>/trace.csv (one row per brain).
# Usage: [BARS=400] [WARM=100] scripts/probes/trace_depth.sh [TAG]
set -u
cd "$(dirname "$0")/../.." || exit 2
TAG=${1:-depth}; BARS=${BARS:-400}; WARM=${WARM:-100}
OUT="results/trace_${TAG}"; mkdir -p "$OUT"; : > "$OUT/jobs.txt"
declare -A STEPS=([3]=12 [6]=21 [9]=29)
for c in 3 6 9; do
  for i in 0 1 2 3 4 5 6 7; do
    s=$((49+i)); u=$((33+i)); VL="results/cr_open_c${c}_off_d4_c${c}/s$s/simulation_log.csv"
    for arm in off g1; do
      echo "results/cr_open_c${c}_${arm}_d4_c${c}/s$s/weights_seed$s.bin $VL $c ${STEPS[$c]} c${c}_${arm}_s$s" >> "$OUT/jobs.txt"
    done
    echo "results/depth_untrained_c${c}/s$u/weights_seed$u.bin $VL $c ${STEPS[$c]} c${c}_untrained_s$u" >> "$OUT/jobs.txt"
  done
done
rm -f "$OUT"/part_*.csv
n=0
while read -r W V C S L; do
  n=$((n+1)); echo "q q/programs/analysis/trace.q $W $V $C $S $BARS $WARM $n $OUT/part_$n.csv $L < /dev/null > /dev/null 2>&1"
done < "$OUT/jobs.txt" | xargs -P "$(nproc)" -I{} sh -c '{}'
head -1 "$(ls "$OUT"/part_*.csv | head -1)" > "$OUT/trace.csv"
for f in "$OUT"/part_*.csv; do tail -n +2 "$f" >> "$OUT/trace.csv"; done
rm -f "$OUT"/part_*.csv
wc -l < "$OUT/trace.csv"
