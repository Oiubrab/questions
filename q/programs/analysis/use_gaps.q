/ How often is a crossing used, in each brain (balance plan A.4)? A crossing is a cell and the side a unit comes in by; it remembers which way out was right,
/ and between two uses relaxation takes some of that away. From runs with --log-use N --log-use-of all.
/ Usage (repo root): q q/programs/analysis/use_gaps.q ARM [FROM TO] < /dev/null      ARM holds s<id>/use_all.bin; FROM, TO: bars looked at (all)
/ For each brain, over all cats: crossings used in a move; crossings ever used; of all uses, how long ago that crossing was last used: the median, the 75th,
/ 90th and 95th in a hundred, and how many uses come after more than 550 moves, by when half of a lead's height is gone today. A crossing's first use in the
/ window counts as at least as long ago as the window began: the larger numbers are lower bounds
\l q/load.q
if[0=count .z.x; -2 "usage: q q/programs/analysis/use_gaps.q ARM [FROM TO]"; exit 1]
ARM: first .z.x; win: $[3=count .z.x; "J"$1_.z.x; 0 0W]
HALF: 550
gaps: {[used] s: {distinct x div 8} each `long$used; t: raze (count each s)#'til count s; u: raze s; g: group u; raze {[t;i] v: t i; (1+v 0),1_deltas v}[t] each value g}
one: {[f] u: get f; k: where u[`bar] within win; used: u[`used] k; w: 64*u`cols;
  {[u;used;w;b] r: {[lo;hi;x] x where (x>=lo)&x<hi}[w*u[`tops] b;w*u[`tops] b+1] each used; s: {distinct x div 8} each `long$r;
    `moves`uses`ever`gaps!(count r;sum count each s;count distinct raze s;gaps r)}[u;used;w] each til count u`names}
fs: {x where not ()~/:key each x} hsym each `$(ARM,"/"),/:(string key hsym `$ARM),\:"/use_all.bin"
if[0=count fs; -2 "no use_all.bin under ",ARM; exit 1]
r: one each fs; names: (get first fs)`names
pct: {[g;p] (asc g) `long$p*-1+count g}
t: {[r;names;b] x: r[;b]; g: raze x`gaps; `brain`crossings_a_move`ever_used`median`p75`p90`p95`over_550!(names b;avg x[`uses]%x`moves;avg x`ever;pct[g;0.5];pct[g;0.75];pct[g;0.9];pct[g;0.95];avg g>HALF)}[r;names] each til count names
-1 ARM,": ",(string count fs)," cats, ",(string first r[0;`moves])," moves"; show t
exit 0
