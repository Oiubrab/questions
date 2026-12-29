#!/usr/bin/env zsh
# TIME LIMIT (user, 2026-12-28): a test takes 5 minutes at most, and this script's full settings take longer. Cut them to fit, or
# run it in full only with the user's yes (CLAUDE.md, "The 5-minute limit on tests").
# Does driving the cat teach it? (mind-control plan S.7) A scripted cat presses the keys for the first LESSON moves of a life,
# then the brain hunts alone for ALONE more. Measured only while it is alone, on the same seeds for every arm.
#   alone, reactive, random, planner      the brain with all its built-in lessons, untaught or taught by that script
#   bare_...                              the same with the built-in lesson for each move's direction off for the whole life
#                                         (--move-reward off): the game's case, where the teacher takes that lesson's place
#   rules_reactive                        a steered move is marked by the built-in lessons too (--steer-lesson rules)
# Usage: [IDS="601 ... 616"] [LEVELS="b0m1d0 b6m1d0"] [ARMS="alone ..."] [LESSON=2000] [ALONE=2000] scripts/experiments/teaching_experiment.sh TAG
#   JOBS: runs at once (default: all processors but two).
# Output: results/teach_TAG/<arm>/<level>/s<id>/ and results/teach_TAG/report.txt. A finished run is not run again.
set -u
cd "${0:A:h}/../.." || exit 2
[[ $# -eq 1 ]] || { print -u2 "usage: [IDS=...] $0 TAG"; exit 2 }
OUT=results/teach_$1
IDS=${IDS:-"$(print {601..616})"} LEVELS=${LEVELS:-"b0m1d0 b6m1d0"}
ARMS=${ARMS:-"alone reactive random planner rules_reactive bare_alone bare_reactive bare_random bare_planner"}
LESSON=${LESSON:-2000} ALONE=${ALONE:-2000} JOBS=${JOBS:-$(($(nproc) - 2))}
RATE=10      # ticks a second in lockstep: one move a tick
mkdir -p $OUT; todo=$OUT/todo.txt; : > $todo
for id in ${=IDS}; do for l in ${=LEVELS}; do for arm in ${=ARMS}; do
  d=$OUT/$arm/$l/s$id; [[ -f $d/summary.csv ]] && continue
  flags="--lockstep --tick-rate $RATE --seed $id --conditions $l:$((LESSON + ALONE))"
  [[ $arm == bare_* ]] && flags+=" --move-reward off"
  [[ $arm == rules_* ]] && flags+=" --steer-lesson rules"
  teacher=${arm##*_}
  [[ $teacher == alone ]] || flags+=" --teacher $teacher --teach-for-s $((LESSON / RATE))"
  print -r -- "$d $flags" >> $todo
done; done; done
print "$(wc -l < $todo) runs, $JOBS at once"; start=$SECONDS
one='d=$1; shift; mkdir -p $d; q q/programs/cat_mouse.q "$@" --output-dir $d/ < /dev/null > $d/stdout.txt 2>&1 || print -u2 "FAILED: $d"'
xargs -r -P $JOBS -L 1 zsh -c $one one < $todo
print "done in $((SECONDS - start)) s"
python3 -I scripts/experiments/teaching_report.py $OUT $LESSON | tee $OUT/report.txt
