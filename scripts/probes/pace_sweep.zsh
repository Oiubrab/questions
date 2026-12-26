#!/usr/bin/env zsh
# Lives of a scripted cat at given paces, spread over processes (cat-speed plan S.1; pace.gd says what a line holds).
# Usage: [JOBS=14] scripts/probes/pace_sweep.zsh OUT.csv SCRIPT BARS "LEVEL ..." "SEED ..." "PACES ..."
set -u
cd "${0:A:h}/../.." || exit 2
[[ $# -eq 6 ]] || { print -u2 "usage: $0 OUT.csv SCRIPT BARS LEVELS SEEDS PACES"; exit 2 }
tmp=$(mktemp -d); trap 'rm -rf $tmp' EXIT
for l in ${=4}; do for s in ${=5}; do for p in ${=6}; do print -r -- "$l $s $p"; done; done; done |
  xargs -P ${JOBS:-14} -L 4 zsh -c 'out=$1/$$ script=$2 bars=$3; shift 3; i=0
    while (( $# )); do godot --headless --path godot -s $PWD/scripts/probes/pace.gd -- $out.$((i++)) $script $bars $1 $2 $3 > /dev/null 2>$out.err || cat $out.err >&2; shift 3; done' one $tmp $2 $3
{ print "script,level,seed,paces,bars,catches,bites,hits,squares"; cat $tmp/*.<-> } > $1
print "$(($(wc -l < $1) - 1)) lives"
