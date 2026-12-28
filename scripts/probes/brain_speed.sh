#!/usr/bin/env zsh
# How long does a whole move take at each size of the brain (brain-sizes plan S.7)? Thinking and all that the move teaches, from --timing-log,
# on recorded senses, so no world runs beside it. The game's step is 20 ms at 50 moves a second.
#
# Usage: [SIZES="rows:eye outputs ..."] [CARDS="auto none ..."] [BARS=400] [AT_ONCE=1] scripts/probes/brain_speed.sh TAPE [more brain flags]
#   TAPE     senses recorded by a cat whose eyes have at least so many receptors (--record-senses, --receptors)
#   SIZES    central rows : outputs of each eye (16: 44 columns, 48: 108, 96: 204); with fewer than 6 a receptor give --cone-columns 1 as well
#   AT_ONCE  so many of the same life side by side: how many big brains can run at the same time?
# Output: results/brain_speed/<size>_<card>/, and a line for each size: milliseconds, without the first 20 moves
set -u
cd "${0:A:h}/../.." || exit 2
[[ $# -ge 1 ]] || { print -u2 "usage: [SIZES=...] [CARDS=...] $0 TAPE [flags]"; exit 2 }
TAPE=$1; shift
SIZES=${SIZES:-"5:16 16:16 32:16 100:16 5:96 16:96 32:96 100:96"} CARDS=${CARDS:-auto} BARS=${BARS:-400} AT_ONCE=${AT_ONCE:-1}
for size in ${=SIZES}; do for card in ${=CARDS}; do
  dirs=()
  for n in {1..$AT_ONCE}; do
    d=results/brain_speed/${size/:/x}_${card}_$n; dirs+=($d); mkdir -p $d
    q q/programs/cat_mouse.q --senses-from $TAPE --bars $BARS --central-rows ${size%%:*} --eye-outputs ${size##*:} --card $card --timing-log --output-dir $d $@ < /dev/null > $d/stdout.txt 2>&1 &
  done; wait
  python3 -I - "$size $card" $dirs <<'PY'
import sys
t=[]
for d in sys.argv[2:]:
    try: t+=[sum(map(float,l.split(',')[1:]))/1000 for l in open(d+'/timing_log.csv').read().split()[21:]]
    except OSError: print(sys.argv[1],'FAILED: see',d+'/stdout.txt')
t.sort(); n=len(t)
if n: print('%-14s median %6.2f  90%% %6.2f  99%% %6.2f  longest %6.1f  over 20 ms %.2f%%'%(sys.argv[1],t[n//2],t[int(.9*n)],t[int(.99*n)],t[-1],100*sum(x>20 for x in t)/n))
PY
done; done
