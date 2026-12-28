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

/ g: .sync.shape's network; blocks: (top row;rows;columns;..) of its senses and the central brain; per: output cells for each of the 8 kinds, or for each column of the central brain the kind of the output below it (-1: no kind); ins: each sense's input columns
/ Cells are counted without the padding beside narrow brains, and state (cell i, way in d) is number i + n x d, so that one lookup serves the 8 ways in
/   cells: the cells' numbers in the network; go: for each way out, then each cell, the state it leads to; behind the states of all cells come
/   the 8 ends, then one for nowhere; on: does it lead anywhere?; src: for each state, the way out and the cell its units come from (n: none); gate: the
/   same for the 8 ways into each output that feeds the central brain, and `to` the state they enter; x0: how much starts in each state; rows: the cells of each row
plan:{[g;blocks;per;ins]
  cells: asc raze g`groups; n: count cells; N: g`n; at: @[(N+1)#n;cells;:;til n]; m: 8*n; none: m+KINDS; nC: g`nC; blocks: `long$blocks; ins: `long$ins;
  j: raze n#/:til 8; T: g[`T] raze (til 8)+\:8*cells; who: (8*n)#g[`G] cells; o: 0|T-N+1; k: g[`G2] o; C: g[`C] o; kind: ($[0>type per; (KINDS-1)&(til nC) div per; per]) o mod nC;
  go: ?[T<N; at[N&T]+n*7-j; ?[T=N; none; ?[k=1; ?[kind<0;none;m+kind]; ?[(k=0)&C>=0; at[C|0]+n*g[`L][o]-1; none]]]];
  i: where T<>N; P: N+1+g[`nb]*nC; from: @[(8*P)#n;T[i]+P*j i;:;i mod n];                / for each way, then each place: the cell that leads there
  e: where (g[`C]>=0)&0=g`G2; in0: raze {[nC;b;c] (nC*b 0)+c}[nC]'[-1_blocks;ins];
  `n`cells`go`on`src`gate`to`x0`rows`bias!(n;cells;go;(T<>N)&who<2;raze {[n;P;from;cells;d] (from cells+P*7-d)+(n+1)*7-d}[n;P;from;cells] each til 8;
    {[n;P;from;p;j] (from p+P*j)+(n+1)*j}[n;P;from;N+1+e] each til 8;at[g[`C] e]+n*g[`L][e]-1;
    @[m#0e;at[in0]+n*6;:;raze {(count x)#`real$1f%count x} each ins];
    raze {[nC;at;b] at (nC*b[0]+til b 1)+\:til b 2}[nC;at] each blocks;g`bias)}

/ the sums, in q. w: all weights, flat; most: no more sweeps than this; from: (h;x) of the measurement before, or an empty list
/ Gives (how much the choice in each cell matters; how often it is passed; sweeps; h and x, for the next one), by .signal.plan's cells
/ The order of every sum is the card's, so that not even the last bit differs. Single precision (e): graphics cards for games are slow at double
/ In three parts, so that it can be shared out over many moves: `begin` takes the weights of the moment, `carry` does so many sweeps more, `end` adds up
work:{[pl;w;most;from] end[pl] carry[pl;begin[pl;w;from];most]}
begin:{[pl;w;from]
  n: pl`n; m: 8*n; ok: n cut pl`on; cells: 64*pl`cells;
  p: {[w;b;ok;cells;j] b*raze {[w;ok;c] ok*`long$w c}[w;ok] each cells+/:j+8*til 8}[w]'[pl`bias;ok;count[ok]#enlist cells;til 8]; p: `real$p%\:1|sum p;
  $[count from; h: from 0; h: {[m;k] @[(m+KINDS+1)#0e;m+k;:;1e]}[m] each til KINDS];
  `p`h`x`i`more!(p;h;$[count from; from 1; pl`x0];0;1b)}
carry:{[pl;s;n0]
  n: pl`n; m: 8*n; go: n cut pl`go; x0: pl`x0; p: s`p; h: s`h; x: s`x; i: s`i; more: s`more; most: i+n0;
  while[more&i<most; i+:1; look: 0=i mod LOOK;
    g: {[p;go;m;hk] sum[p*m#/:hk go],m _ hk}[p;go;m] each h;                              / (m#: the same places for all 8 ways in)
    lv: raze {[n;x;p] sum[n cut p*x],0e}[n;x] each p;                                     / what leaves by each way, from each cell
    y: lv pl`src; y: x0+@[y;pl`to;+;sum lv pl`gate];
    if[look; more: (any raze (`real$STILL)<=abs g-h)|any ((`real$STILL)*1e|y)<=abs y-x];
    h: g; x: y];
  `p`h`x`i`more!(p;h;x;i;more)}
end:{[pl;s]
  n: pl`n; h: s`h; x: s`x; ok: n cut pl`on; b: pl`bias; hx: h@\:n cut pl`go; pr: raze (til 8),/:'(1+til 8)_\:til 8;
  w: {[b;ok;q] b[q 0]*b[q 1]*ok[q 0]&ok q 1}[b;ok] each pr;
  d: {[hx;q] 0.5e*sum abs hx[;q 0]-hx[;q 1]}[hx] each pr;
  (`real$sum[(`real$w)*d]%`real$1|sum w;sum n cut x;s`i;(h;x))}

/ what it comes to: each row's mean, every cell counting as often as it is passed, relative to the last row of the central brain, and no more than 1
rows:{[pl;r] a: {[s;v;c] v@:c; s@:c; $[0f<sum v; (sum v*s)%sum v; avg s]}[`float$r 0;`float$r 1] each pl`rows; 1f&a%last a}
\d .
