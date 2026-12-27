/ How much a choice in each row matters (.signal; brain-sizes plan S.4): the measure of .scale.netSignal (CONSTANT_SCALING.md §10), worked out so
/ that q and the graphics card do exactly the same sums, and so that the card can share them out over many moves.
/ A unit in a cell, come in by some way, is a state (8 for each cell). h: for each state, the chance that its energy leaves the central brain in
/ each of 8 directions in the end. x: how often a unit put into each sense passes the state, which says how much its cell counts. Both are
/ corrected sweep after sweep, one step of the energy each, until nothing changes any more. A choice matters as much as the ends of its ways differ.
/ A measurement begins with the answer of the one before: the weights have changed little since, so a life's measurements get more exact as it goes on
/ netSignal does the brains one after the other and stops earlier; carried on far enough, both give the same (test_signal.q)

\d .signal

KINDS: 8                     / directions told apart: outputs of neighbouring directions count together when there are more
STILL: 1e-6                  / a sweep that changes nothing by this much (or by this share of a number above 1) was the last
LOOK: 8                      / sweeps between two looks whether that is so
BIRTH: 4                     / a life's first measurement, which has no answer to begin with, may take this many times as many sweeps

/ g: .sync.shape's network; blocks: (top row;rows;columns;..) of its senses and the central brain; per: output cells for each of the 8 kinds; ins: each sense's input columns
/   go: for each way out of each cell, the state it leads to; behind the states of all cells come the 8 ends, then one for nowhere
/   on: does it lead anywhere?; from: for each place and way, the cell that leads there that way (N: none); to, out: the states where units
/   enter the central brain, and the places they come from; in0, x0: the states the senses' units start in, and how much; rows: the cells of each row
plan:{[g;blocks;per;ins]
  N: g`n; T: g`T; Z: 8*N; way: Z#til 8; who: raze 8#/:g`G; o: 0|T-N+1; k: g[`G2] o; C: g[`C] o; none: Z+KINDS;
  go: ?[T<N; (8*T)+7-way; ?[T=N; none; ?[k=1; Z+(KINDS-1)&(o mod g`nC) div per; ?[(k=0)&C>=0; ((8*C)+g[`L][o]-1); none]]]];
  i: where T<>N; from: @[(8*N+1+g[`nb]*g`nC)#N;way[i]+8*T i;:;i div 8];
  e: where (g[`C]>=0)&0=g`G2; blocks: `long$blocks; ins: `long$ins; nC: g`nC;
  `N`go`on`from`to`out`in0`x0`rows`bias!(N;go;(T<>N)&who<2;from;(8*g[`C] e)+g[`L][e]-1;N+1+e;
    raze {[nC;b;c] 6+8*(nC*b 0)+c}[nC]'[-1_blocks;ins];raze {(count x)#`real$1f%count x} each ins;
    raze {[nC;b] (nC*b[0]+til b 1)+\:til b 2}[nC] each blocks;g`bias)}

/ the sums, in q. w: all weights, flat; most: no more sweeps than this; from: (h;x) of the measurement before, or an empty list
/ Gives (how much the choice in each cell matters; how often it is passed; sweeps; h and x, for the next one)
/ The order of every sum is the card's, so that not even the last bit differs. Single precision (e): graphics cards for games are slow at double
work:{[pl;w;most;from]
  N: pl`N; Z: 8*N; ways: 8 cut til Z;
  p: {[w;b;on;j] b[j]*w[j+8*til count[w] div 8]*raze 8#/:on j+8*til count[on] div 8}[`long$w;pl`bias;pl`on] each til 8; p: `real$p%\:1|sum p;
  go: {[go;N;j] raze 8#/:go j+8*til N}[pl`go;N] each til 8; own: flip (0N;8)#til Z;
  h: {[Z;k] @[(Z+KINDS+1)#0e;Z+k;:;1e]}[Z] each til KINDS; x0: @[Z#0e;pl`in0;:;pl`x0]; x: x0; if[count from; h: from 0; x: from 1];
  src: raze flip pl[`from]@/:(reverse til 8)+\:8*til N;                           / for each state, the cell its units come from
  gate: {[f;o;j] f j+8*o}[pl`from;pl`out] each til 8;
  i: 0; more: 1b;
  while[more&i<most; i+:1; look: 0=i mod LOOK;
    g: {[p;go;Z;hk] sum[p*hk go],Z _ hk}[p;go;Z] each h;
    lv: {[own;x;p] sum[(p*x) own],0e}[own;x] each p;
    y: raze[flip reverse lv][(8*src)+Z#til 8]; y: x0+@[y;pl`to;+;sum lv@'gate];
    if[look; more: (any raze (`real$STILL)<=abs g-h)|any ((`real$STILL)*1e|y)<=abs y-x];
    h: g; x: y];
  at: pl[`go] j: (til 8)+\:8*til N; ok: pl[`on] j; pr: raze (til 8),/:'(1+til 8)_\:til 8;
  hx: h@\:at; b: pl`bias;
  w: {[b;ok;q] b[q 0]*b[q 1]*ok[q 0]&ok q 1}[b;ok] each pr;
  d: {[hx;q] 0.5e*sum abs hx[;q 0]-hx[;q 1]}[hx] each pr;
  (`real$sum[(`real$w)*d]%`real$1|sum w;sum x own;i;(h;x))}

/ what it comes to: each row's mean, every cell counting as often as it is passed, relative to the last row of the central brain, and no more than 1
rows:{[pl;r] a: {[s;v;c] v@:c; s@:c; $[0f<sum v; (sum v*s)%sum v; avg s]}[`float$r 0;`float$r 1] each pl`rows; 1f&a%last a}
\d .
