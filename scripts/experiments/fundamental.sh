#!/usr/bin/env zsh
# TIME LIMIT (user, 2026-12-28): a test takes 5 minutes at most, and this script's full settings take longer. Cut them to fit, or
# run it in full only with the user's yes (CLAUDE.md, "The 5-minute limit on tests").
# The two fundamental experiments, for every plan and every change to the brain (researchNotes/FUNDAMENTAL_EXPERIMENTS.md):
#   levels   new cats raised at each level of complexity (more walls, more mice, more dogs), for a whole life.
#            Also the unchanged cats, and the cats raised in the second world, that the changes are compared with
#   climb    one cat lives through every level in turn, STEP bars each
#   change   half a life under one level, half under another, then BACK bars of the first again
#   body     its own body changes: halfway through a life its legs are turned (every move goes another way), then turned back
#            for BACK bars; and cats born with such legs. The test of relearning: what it knew is now wrong and has to go
#   scripts  the scripted cats (random, reactive, planner) at each level: the marks 0 and 1 to measure a brain against
#   dark     does activity live in the brain? The cats raised at each level, learning stopped, are shown LIT moves of that world and
#            then nothing for DARK more: what their brains still hold is their own (the reward brain's energy is kept out)
# then q/programs/analysis/fundamental_report.q over all arms, the first being the reference.
#
# Usage: [ARMS="name=brain flags;..."] [IDS="65 ... 80"] [STAGES="levels climb change body scripts dark"] scripts/experiments/fundamental.sh TAG
#   ARMS: default "today=" (the default brain).  IDS: brain ids = seeds, the same worlds for every arm.
#   HALF, BACK, STEP, SCRIPT_BARS: lengths in bars. With walls the default brain goes on improving for about 8,000 bars.
#    JOBS: runs at once (default: all processors).  OUT: another folder for the output.
#   STRATEGIES=yes: the report also says how varied, settled and planned its moves are (it is judged by catches, bites and walls).
#   AFTER, SETTLED: the bars the report calls "just after" a change and "settled" (a stretch of life).
#   WORLD: how the world runs. The default waits for the brain (reproducible) and cuts time as finely as the brain's
#   constants were found with; WORLD="--speed 4" is the game in real time (then JOBS=6 at most, LATENCY_RESULTS.md).
# Output: results/fe_TAG/<arm>/<run>/s<id>/ and results/fe_TAG/report.txt. A run that has finished is not run again, so an
# interrupted experiment goes on where it stopped, and an arm can be added later.
set -u
cd "${0:A:h}/../.." || exit 2
[[ $# -eq 1 ]] || { print -u2 "usage: [ARMS=...] [IDS=...] $0 TAG"; exit 2 }
OUT=${OUT:-results/fe_$1}
ARMS=${ARMS:-"today="}
IDS=${IDS:-"$(print {65..80})"}
STAGES=${STAGES:-"levels climb change body scripts dark"}
HALF=${HALF:-8000} BACK=${BACK:-4000} STEP=${STEP:-4000} SCRIPT_BARS=${SCRIPT_BARS:-6000}
LIT=${LIT:-200} DARK=${DARK:-60}
AFTER=${AFTER:-1000} SETTLED=${SETTLED:-2000}
JOBS=${JOBS:-$(nproc)}
WORLD=${WORLD:-"--lockstep --tick-rate 10"}
SCRIPTS=${SCRIPTS:-"random reactive planner"}

# The levels, each one thing more than the one before: b blocks of wall, m mice, d dogs
LEVELS=(${=LEVELS:-b0m1d0 b3m1d0 b6m1d0 b6m3d0 b6m3d1 b6m3d2 b10m3d2})
# The changes: name, first world, second world (w1: another layout)
CHANGES=(${=CHANGES-walls_come:b0m1d0:b6m1d0 walls_move:b6m1d0:b6m1d0w1 dog_comes:b6m3d0:b6m3d1 dog_goes:b6m3d1:b6m3d0 mice_few:b6m3d0:b6m1d0})
# The changes of its body, in the open field: name, re-learning world (world.gd RELEARN: L90 legs a quarter turn, L180 reversed)
BODIES=(${=BODIES-legs_quarter:L90 legs_reversed:L180})
LIFE=$((2 * HALF + BACK))
CLIMB=${(j:,:)${(@)LEVELS/%/:$STEP}}      # each level for STEP bars, in turn

names=(); for arm in "${(@s:;:)ARMS}"; do names+=(${arm%%=*}); done
mkdir -p $OUT
print -l "levels ${LEVELS[*]}" "changes ${CHANGES[*]}" "bodies ${BODIES[*]}" "half $HALF" "back $BACK" "step $STEP" "lit $LIT" "after $AFTER" "settled $SETTLED" "scripts $SCRIPTS" "arms ${names[*]}" > $OUT/plan.txt
todo=$OUT/todo.txt; : > $todo
job() {    # directory, flags: a line for the runner, unless it is done
  [[ -f $1/summary.csv ]] || print -r -- "$1 $2" >> $todo
}
for id in ${=IDS}; do
  for arm in "${(@s:;:)ARMS}"; do
    name=${arm%%=*} flags="$WORLD --seed $id ${arm#*=}"
    if [[ " $STAGES " == *" levels "* ]]; then
      for l in $LEVELS; do job $OUT/$name/$l/s$id "$flags --conditions $l:$LIFE"; done
      # cats raised from the start in a second world that isn't a level
      for c in $CHANGES; do
        to=${c##*:}; (( ${LEVELS[(Ie)$to]} )) || job $OUT/$name/$to/s$id "$flags --conditions $to:$HALF"
      done
    fi
    [[ " $STAGES " == *" climb "* ]] && job $OUT/$name/climb/s$id "$flags --conditions $CLIMB"
    if [[ " $STAGES " == *" change "* ]]; then
      for c in $CHANGES; do
        p=(${(s.:.)c}); job $OUT/$name/$p[1]/s$id "$flags --conditions $p[2]:$HALF,$p[3]:$HALF$( (( BACK )) && print ",$p[2]:$BACK")"      # BACK=0: no return
      done
    fi
    if [[ " $STAGES " == *" body "* ]]; then
      for b in $BODIES; do
        turned=${b##*:}
        job $OUT/$name/${b%%:*}/s$id "$flags --relearn-schedule A:$HALF,$turned:$HALF$( (( BACK )) && print ",A:$BACK")"
        job $OUT/$name/born_$turned/s$id "$flags --relearn-schedule $turned:$HALF"
      done
    fi
  done
  if [[ " $STAGES " == *" scripts "* ]]; then
    for s in ${=SCRIPTS}; do
      for l in $LEVELS; do job $OUT/script_$s/$l/s$id "$WORLD --seed $id --policy $s --conditions $l:$SCRIPT_BARS"; done
    done
  fi
done
sort -u -o $todo $todo
n=$(wc -l < $todo); start=$SECONDS
print "$n runs, $JOBS at once"
one='d=$1; shift; mkdir -p $d; q q/programs/cat_mouse.q "$@" --output-dir $d/ < /dev/null > $d/stdout.txt 2>&1 || print -u2 "FAILED: $d (see its stdout.txt)"'
# the longest lives first, so that none is left running alone at the end
sort -t: -k2 -rn $todo | xargs -r -P $JOBS -L 1 zsh -c $one one
print "done in $((SECONDS - start)) s"
missing=0; while read -r d rest; do [[ -f $d/summary.csv ]] || missing=$((missing + 1)); done < $todo
(( missing == 0 )) || { print -u2 "$missing runs failed"; exit 1 }
if [[ " $STAGES " == *" dark "* ]]; then
  : > $todo; tapes=$OUT/dark/tapes; mkdir -p $tapes
  # a brain can only live through senses like its own: a tape for each kind of eyes and whiskers among the arms (default ones: no suffix)
  sensesOf() { senses=(); local w=(${=1}) i; for ((i = 1; i <= $#w; i++)); do [[ $w[i] == (--eyes|--receptors|--whiskers) ]] && senses+=($w[i] $w[i+1]); done; kind=${${(j::)senses}//--/_} }
  for arm in "${(@s:;:)ARMS}"; do sensesOf "${arm#*=}"; for l in $LEVELS; do
    t=$tapes/$l$kind; [[ -f $t.dark ]] && continue
    q q/programs/cat_mouse.q --lockstep --tick-rate 10 --seed ${${=IDS}[1]} --conditions $l:$((LIT + DARK)) $senses --record-senses $t.tape --output-dir $t/ < /dev/null > $t.txt 2>&1 &&
      q q/programs/analysis/dark_tape.q $t.tape $t.dark $LIT < /dev/null || { print -u2 "no tape of $l$kind"; exit 1 }
  done; done
  for arm in "${(@s:;:)ARMS}"; do sensesOf "${arm#*=}"; for l in $LEVELS; do for id in ${=IDS}; do
    d=$OUT/dark/${arm%%=*}/$l/s$id w=$OUT/${arm%%=*}/$l/s$id/weights_seed$id.bin
    [[ -f $w && ! -f $d/brain_log.csv ]] && print -r -- "$d ${arm#*=} --seed $id --senses-from $tapes/$l$kind.dark --load-weights $w --no-learning --meta-entry none" >> $todo
  done; done; done
  xargs -r -P $JOBS -L 1 zsh -c $one one < $todo || { print -u2 "some of the lives in the dark failed"; exit 1 }
fi
[[ ${REPORT:-yes} == yes ]] || exit 0
q q/programs/analysis/fundamental_report.q $OUT ${${STRATEGIES:-no}:/yes/strategies} -s 4 < /dev/null > $OUT/report.txt 2>&1 || { tail -5 $OUT/report.txt; exit 1 }
cat $OUT/report.txt
