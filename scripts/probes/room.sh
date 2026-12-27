#!/usr/bin/env zsh
# Is the brain's room used (brain-sizes plan S.10)? Cats that have been raised live BARS bars more, learning as ever, and which routes of the
# central brain they use is logged; then q/programs/analysis/room_report.q
#
# Usage: [ARMS="name=brain flags;..."] [FROM=b6m1d0] [IN=b6m1d0] [BARS=3000] [JOBS=4] scripts/probes/room.sh results/fe_TAG OUT
#   ARMS   arms of results/fe_TAG with the flags they were raised with.  FROM: the level they were raised in.  IN: the world they are watched in
# Output: OUT/<arm>/s<id>/ and OUT/report.txt
set -u
cd "${0:A:h}/../.." || exit 2
[[ $# -eq 2 ]] || { print -u2 "usage: [ARMS=...] $0 results/fe_TAG OUT"; exit 2 }
ARMS=${ARMS:-"today="} FROM=${FROM:-b6m1d0} IN=${IN:-b6m1d0} BARS=${BARS:-3000} JOBS=${JOBS:-4}
WORLD=${WORLD:-"--lockstep --tick-rate 10"}
todo=() dirs=()
for arm in "${(@s:;:)ARMS}"; do
  name=${arm%%=*}; dirs+=($2/$name)
  for d in $1/$name/$FROM/s*(-/N); do
    id=${${d:t}#s}; [[ -f $2/$name/s$id/use_log.bin ]] && continue
    mkdir -p $2/$name/s$id
    todo+=("q q/programs/cat_mouse.q $WORLD --seed $id --load-weights ${d:A}/weights_seed$id.bin --conditions $IN:$BARS --log-use $BARS ${arm#*=} --output-dir $2/$name/s$id/ < /dev/null > $2/$name/s$id/stdout.txt 2>&1")
  done
done
(( $#todo )) && print -rl -- $todo | xargs -d '\n' -P $JOBS -I{} zsh -c '{}'
q q/programs/analysis/room_report.q $dirs < /dev/null | tee $2/report.txt
