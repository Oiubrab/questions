/ Scaling module (.scale): constants derived from the brain's configuration at start-up
/ (researchNotes/CONSTANT_SCALING.md; revival plan §2 point 10: "if I request a larger brain, some of these
/ constants ... should scale based on the mathematics automatically").
/ Requires .dirs, .syn and .mod. Used by q/programs/cat_mouse/params.q; tested by q/tests/test_scaling.q.

\d .scale

/ Bias-only routing on one brain's cells: an untrained brain's weights are equal on average, so a unit's next
/ cell follows the direction bias, masked to targets inside the grid or to the outputter (bottom row, columns
/ outOff..outOff+outLen-1) and renormalised, as in .brain.stepNeuron and .theory.chainG. With equal weights
/ the incoming direction doesn't matter, so cells are the states.
/ Returns (M;E): M[k;k'] cell to cell, E[k;j] cell to outputter slot j.
grid:{[nR;nC;outOff;outLen;bias]
  n:nR*nC; M:(n;n)#0f; E:(n;outLen)#0f; k:0;
  while[k<n;
    r:k div nC; c:k mod nC; tr:r+`long$.dirs.dr; tc:c+`long$.dirs.dc;
    inG:(tr>=0)&(tr<nR)&(tc>=0)&tc<nC;
    ex:(r=nR-1)&(tr=nR)&(tc>=outOff)&tc<outOff+outLen;
    w:bias*`float$inG|ex; p:w%sum w;
    gi:where inG; M[k;(nC*tr gi)+tc gi]:p gi;
    ei:where ex; E[k;(tc ei)-outOff]:p ei;
    k+:1];
  (M;E)}

/ F(t), t = 1..T: share of a vision unit's energy that has reached the outputter within t steps, averaged over the
/ input columns. g is the geometry, a dict `modular`senseRows`centRows`nC`inOff`inLen`outOff`outLen`centCols`senses (nC: a sense brain's
/ width; centCols: the central brain's, into which `senses` brains each enter by cells of their own, .mod.entry). Modular: the
/ sight brain (senseRows) steps first and what leaves it enters the central brain's top row (at sight's own column for the slot) and
/ moves again in the same step, as in the bar loop. Single brain: senseRows is ignored; the brain has centRows rows.
exitCdf:{[g;bias;T]
  C:grid[g`centRows;g`centCols;g`outOff;g[`outLen]*g`senses;bias];
  x0:@[(g[`nC]*$[g`modular;g`senseRows;g`centRows])#0f;g[`inOff]+til g`inLen;:;1f%g`inLen];
  if[not g`modular; e:(); x:x0; do[T; e,:sum x mmu C 1; x:x mmu C 0]; :sums e];
  G:grid[g`senseRows;g`nC;g`outOff;g`outLen;bias];
  e:(); xs:x0; xc:(g[`centCols]*g`centRows)#0f; en:.mod.entry[g`inOff;g`outLen;g`senses;0];
  do[T; o:xs mmu G 1; xs:xs mmu G 0; xc:@[xc;en;+;o]; e,:sum xc mmu C 1; xc:xc mmu C 0];
  sums e}
/ The reference: the brain the constants were tested on (CATCH_RATE_PLAN.md §6): modular, sight and central 3x12,
/ vision and outputs at columns 2-9, 12 steps per bar (sight and touch then still entered the central brain by the same cells:
/ one set of entrances, senses 1). S is chosen so any brain passes the share REF passes per bar.
REF: `modular`senseRows`centRows`nC`inOff`inLen`outOff`outLen`centCols`senses!(1b;3;3;12;2;8;2;8;12;1)
REF_STEPS: 12
HORIZON: 400                   / steps searched for S (a brain needing more is rejected)

/ Steps per bar: the fewest steps that let a bar pass at least the reference share of the input's energy
steps:{[F;Fref] i:first where F>=Fref; if[null i; '"steps: the brain passes too little energy within the horizon"]; `int$1+i}

/ How large a lesson is, in steps: REINF_MULT/STEP_MULT^N up, PUNISH_MULT*STEP_MULT^N down. The Fortran brain took N from the bar, which was
/ always 12 steps there; a brain 100 rows deep takes 231, and lessons that grew with them cost it half its aim (0.43 against 0.86 at 44 columns).
/ So a lesson is as large at every depth as in the brain it was found with, which takes this many (brain-sizes plan S.9)
LESSON_STEPS: 15i

/ Log-step of one punish call per route use at S steps per bar and reward scale lam (synapses.q's rule)
punishStep:{[S;lam] lam*neg log .syn.PUNISH_MULT*.syn.STEP_MULT xexp S}

/ Undirected (common-mode) gain per route use a wrong route can collect without the meta-brain raising it:
/ strategic at its floor scope and magnitude, plus the catch boost at the best memoryless catch rate cRef
commonMode:{[lam;scopeMin;magMin;stratMult;catchWin;cRef;catchBoost]
  lam*(scopeMin*magMin*log stratMult)+catchWin*cRef*log catchBoost}

/ Punish calls: the fewest calls n with n*P >= margin*C (separation, CATCH_RATE_ANALYSIS.md §3.1)
punishCalls:{[P;C;margin] `int$1|ceiling (margin*C)%P}

/ Hebb: re-learning needs ln(1+h/floor) > n*P (CATCH_RATE_ANALYSIS.md §3.2); keep it by factor margin
hebb:{[fl;nP;margin] `int$fl*(exp margin*nP)-1}

/ ---- Phase D: each row's live signal strength (CONSTANT_SCALING.md §10; CATCH_RATE_PLAN.md D.1) ----
/ A route choice only gets a learning signal if it changes where the unit exits. Below an undecided row a unit's path
/ is scrambled again, so the difference fades with the rows below a choice (§9.2). a_r measures it from the current
/ weights: rows near the output get a = 1, rows far from it less, and they learn in proportion (brain_side.q).

/ One brain's exact single-unit chain on directed states k = 8*cell+d (cell = r*nC+c, d = incoming label - 1),
/ routing as in .brain.stepNeuron at temperature 1 (bias x weight, masked to the grid or the outputter, renormalised).
/ Returns `A`R`T`X`nb`b: A = I-Q (Q state to state); R[k;j] share of state k's routes exiting at outputter slot j;
/ T[cell;o] the state route o leads to (-1 if none), X[cell;o] its exit slot (-1 if none); nb blocks (rows) of b states.
/ The targets of a route don't depend on the incoming label, so T and X are per cell.
chainW:{[syns;bias;outOff;outLen]
  nR:count syns; nC:count first syns; ncl:nR*nC; ns:8*ncl; outOff:`long$outOff; outLen:`long$outLen;
  r:(til ncl) div nC; c:(til ncl) mod nC;
  tr:r+\:`long$.dirs.dr; tc:c+\:`long$.dirs.dc;
  inG:(tr>=0)&(tr<nR)&(tc>=0)&tc<nC;
  ex:(r=nR-1)&(tr=nR)&(tc>=outOff)&tc<outOff+outLen;
  T:(inG*1+(8*(nC*tr)+tc)+\:7-til 8)-1;                       / target label = opposite of the move
  X:(ex*1+tc-outOff)-1;
  cs:(til ns) div 8;                                           / cell of each state
  w:((`float$raze raze syns)*\:bias)*`float$(inG|ex) cs;
  P:w%sum each w;
  ki:raze 8#'til ns; tk:raze T cs; xk:raze X cs; pk:raze P;
  m:where tk>=0; Q:(ns;ns)#@[(ns*ns)#0f;(ns*ki m)+tk m;+;pk m];
  e:where xk>=0; R:(ns;outLen)#@[(ns*outLen)#0f;(outLen*ki e)+xk e;+;pk e];
  `A`R`T`X`nb`b!((`float${x=/:x} til ns)-Q;R;T;X;nR;8*nC)}

/ Solve A X = B (B: states x m) for a chain's A = I-Q, by elimination over its row blocks. A unit only moves to its
/ own row or a neighbouring one, so A is block-tridiagonal and the block Thomas algorithm is exact: the same answer as
/ inv A, but at 9 central rows about 50x faster (inv of the 864x864 matrix took 0.73 s). A is an M-matrix (I minus a
/ substochastic matrix), so the elimination needs no pivoting.
btSolve:{[A;B;nb;b]
  ix:{[b;i] (b*i)+til b}[b] each til nb;
  Dg:{[A;ix;i] A[ix i;ix i]}[A;ix] each til nb;
  Bb:B ix;
  if[nb=1; :inv[first Dg] mmu first Bb];
  Lw:{[A;ix;i] A[ix i;ix i-1]}[A;ix] each 1+til nb-1;          / Lw[i-1]: block (i;i-1)
  Up:{[A;ix;i] A[ix i;ix i+1]}[A;ix] each til nb-1;            / Up[i]: block (i;i+1)
  Mi:inv first Dg; Cp:enlist Mi mmu first Up; Bp:enlist Mi mmu first Bb;
  i:1;
  while[i<nb;
    Mi:inv Dg[i]-Lw[i-1] mmu Cp i-1;
    if[i<nb-1; Cp,:enlist Mi mmu Up i];
    Bp,:enlist Mi mmu Bb[i]-Lw[i-1] mmu Bp i-1;
    i+:1];
  X:enlist last Bp; i:nb-2;
  while[i>=0; X:(enlist Bp[i]-Cp[i] mmu first X),X; i-:1];
  raze X}
/ Exit distribution of every state, H = (I-Q)^-1 B (B: what leaving at each slot leads to, e.g. R or R mmu E)
hitting:{[C;B] btSolve[C`A;B;C`nb;C`b]}
/ Expected visits to every state from start distribution x0: x0 (I-Q)^-1, solved as A' v = x0
visits:{[C;x0] first flip btSolve[flip C`A;flip enlist x0;C`nb;C`b]}

/ Sensitivity of each cell: the bias-weighted mean total-variation distance between the exit distributions of two
/ different route choices (§10.2). H[k] is state k's final exit distribution; E[j] is that of a unit leaving this brain
/ at its slot j (a point mass for the central brain; the central brain's H at the entry state for sight and touch).
/ It depends on the rows below, not on how decided the cell itself is (bias, not weights). Null if fewer than 2 routes.
cellSens:{[H;E;T;X;bias]
  ns:count H;
  Hx:H,E;                                                      / rows ns+j: leave at slot j
  dI:(T*T>=0)+(X>=0)*ns+X;
  ok:(T>=0)|X>=0;
  off:not {x=/:x} til 8;
  {[Hx;bias;off;d;v] D:Hx d; bv:bias*v; W2:off*bv*/:bv; sw:sum sum W2;
    $[sw>0f; (sum sum W2*{0.5*sum abs x-y}/:\:[D;D])%sw; 0n]}[Hx;bias;off]'[dI;ok]}

/ Traffic-weighted mean of the cells' sensitivity in each row of one brain (traffic: expected visits per state;
/ cells without traffic or choice don't count; a row with no traffic at all is weighted evenly)
rowMean:{[sig;vis;nC]
  tw:(sum each 8 cut vis)*not null sig; s:0f^sig;
  tw:{$[0f<sum x; x; `float$not null y]}'[nC cut tw;nC cut sig];
  {[t;s] (sum t*s)%sum t}'[tw;nC cut s]}

/ Signal strength a_r of every row of the primary state, top to bottom, relative to the bottom central row and capped
/ at 1. g: the geometry (as exitCdf). lab: incoming labels `vision`sight`touch (vision enters the top row from above;
/ sight and touch outputs enter the central brain's top row each at columns of its own, .mod.entry). Modular: one joint chain for
/ sight then central, weighted by the traffic of a vision unit spread evenly over the input columns; touch from the
/ touch-to-central chain, weighted evenly over its states. Single brain: one chain, traffic from vision.
rowSignal:{[g;syns;bias;lab]
  nC:g`nC; oo:g`outOff; ol:g`outLen;
  inS:(8*g[`inOff]+til g`inLen)+lab[`vision]-1;                / vision entry states (top row)
  if[not g`modular;
    C:chainW[syns;bias;oo;ol]; H:hitting[C;C`R];
    x0:@[(count H)#0f;inS;:;1f%g`inLen];
    a:rowMean[cellSens[H;`float${x=/:x} til ol;C`T;C`X;bias];visits[C;x0];nC];
    :1f&a%last a];
  sr:g`senseRows; cW:g`centCols; n:g`senses; own:{[nC;x] nC#/:x}[nC];   / own: a sense brain's columns of the stack, without the padding
  D:`float$((til ol*n) div n)=\:til ol;                         / output cell -> the direction it moves the cat
  Cc:chainW[sr _ sr _ syns;bias;oo;ol*n]; Hc:hitting[Cc;Cc[`R] mmu D];
  entS:(8*.mod.entry[g`inOff;ol;n;0])+lab[`sight]-1; entT:(8*.mod.entry[g`inOff;ol;n;n-1])+lab[`touch]-1;
  Cs:chainW[own sr#syns;bias;oo;ol]; Hs:hitting[Cs;Cs[`R] mmu Hc entS];
  Ct:chainW[own sr#sr _ syns;bias;oo;ol]; Ht:hitting[Ct;Ct[`R] mmu Hc entT];
  vS:visits[Cs;@[(count Hs)#0f;inS;:;1f%g`inLen]];
  vC:visits[Cc;@[(count Hc)#0f;entS;:;vS mmu Cs`R]];
  a:rowMean[cellSens[Hs;Hc entS;Cs`T;Cs`X;bias];vS;nC],
    rowMean[cellSens[Ht;Hc entT;Ct`T;Ct`X;bias];(count Ht)#1f;nC],
    rowMean[cellSens[Hc;D;Cc`T;Cc`X;bias];vC;cW];
  1f&a%last a}

/ ---- the same two measures for a network of any brains (.mod.shape; vision plan V.B1), worked out by letting the energy run ----
/ A sight brain 100 columns wide is too big for the matrix solutions above, and each state has only 8 ways on.

/ g: .mod.shape's network; per: output cells a direction; ins: each sense's input columns. For each brain: where each of the
/ 8 routes of each directed state leads: a state of the same brain, ns + an output, or ns + nC for nowhere
net:{[g;per;ins]
  nC: g`nC; b: 4 cut g`b; o: nC cut g`o;
  one:{[nC;b;o]
    n: b[1]*b 2; r: (til n) div b 2; c: (til n) mod b 2;
    to: {[nC;b;o;n;r;c;d] tr: r+.dirs.dr d; tc: c+.dirs.dc d; s: o 0|tc&nC-1;
      ?[(tr>=0)&(tr<b 1)&(tc>=0)&tc<b 2; (8*(tr*b 2)+tc)+7-d; ?[(tr=b 1)&(tc>=0)&(tc<b 2)&s>=0; (8*n)+s; (8*n)+nC]]}[nC;b;o;n;r;c] each til 8;
    `ns`cells`to!(8*n;b 1 2;to[;(til 8*n) div 8])}[nC]'[b;o];
  `nC`per`b`parts`e`ins`into!(nC;per;b;one;nC cut g`e;`long$ins;g`into)}
/ each route's share of its state's energy: bias x weight over the routes that lead somewhere. ws: 8 vectors, one a route
shares:{[nC;part;bias;ws] w: bias*ws*part[`to]<nC+part`ns; w%\:0.0000000001|sum w}
/ energy x one step on: (inside; what left, by output)
onward:{[nC;part;p;x] y: @[(1+nC+part`ns)#0f;raze part`to;+;raze x*/:p]; (part[`ns]#y;nC#part[`ns]_y)}
/ F(t): share of the eyes' energy that has left the network (its last brain, or a way that leads nowhere) within t steps, untrained (as exitCdf)
netCdf:{[n;bias;T] netUntil[n;bias;T;0w]}
/ ... no further than the step at which it reaches F. An untrained unit goes the same ways whichever way it came in, so a cell counts as one state here,
/ not eight
netUntil:{[n;bias;T;F]
  nC: n`nC; parts: {[q] s: q`ns; m: s div 8; to: q[`to]@\:8*til m; q[`ns`to]: (m;{[s;m;to] ?[to<s;to div 8;m+to-s]}[s;m] each to); q} each n`parts;
  p: {[nC;bias;q] shares[nC;q;bias;8#enlist q[`ns]#1f]}[nC;bias] each parts; nb: count p; eyes: -1+count n`ins;
  x: {[n;parts;eyes;k] a: parts[k;`ns]#0f; $[k<eyes; @[a;n[`ins] k;:;1f%eyes*count n[`ins] k]; a]}[n;parts;eyes] each til nb; e: (); gone: 0f;
  while[(T>count e)&gone<F;
    / brain after brain, the way the energy goes: what leaves one enters the next in the same step
    left: 0f; k: 0; while[k<nb; if[0f<sum x k; r: onward[nC;parts k;p k;x k]; x[k]: r 0; en: n[`e] k; m: where (0<r 1)&en>=0;
      left+: sum r[1] where en<0; if[count m; d: nC#n[`into] k; x: {[x;t;c;v] .[x;(t;c);+;v]}/[x;d m;en m;r[1] m]]]; k+:1];
    e,: left; gone: sum e];
  sums e}

SETTLED: 1e-4; LONGEST: 600      / the energy still inside when a measurement stops, and the most steps it follows it
/ a_r of every row, as rowSignal: how much a choice in that row changes the direction its energy leaves by in the end
netSignal:{[n;syns;bias]
  nC: n`nC; nb: count n`b; dirs: 8; cells: nC cut 64 cut .syn.flat syns;
  p: {[n;cells;bias;k] b: n[`b;k]; w: `float$8 cut raze raze (b 2)#/:cells b[0]+til b 1; shares[n`nC;n[`parts;k];bias;flip w]}[n;cells;bias] each til nb;
  / where each state's energy leaves in the end. ends: for each output, the share for each direction
  hit:{[nC;part;p;ends]
    h: 8 0N#(8*part`ns)#0f; i: 0; more: 1f;
    while[(i<LONGEST)&more>SETTLED;
      g: {[to;p;hx] sum p*hx to}[part`to;p] each h,'(flip ends),\:0f; more: max abs raze g-h; h: g; i+:1];
    h}[nC];
  run:{[nC;part;p;x] seen: x; left: nC#0f; i: 0;
    while[(i<LONGEST)&SETTLED<sum x; r: onward[nC;part;p;x]; x: r 0; seen+: x; left+: r 1; i+:1]; (seen;left)}[nC];
  own: `float$((til nC) div n`per)=\:til dirs;
  hc: hit[n[`parts;nb-1];p nb-1;own];
  into: {[n;hc;k] (n[`e;k]>=0)*flip hc[;0|(8*n[`e] k)+n[`b;k;3]-1]}[n;hc] each til nb-1;
  hs: {[n;hit;p;into;k] hit[n[`parts;k];p k;into k]}[n;hit;p;into] each til nb-1;
  flow: {[n;run;p;k] run[n[`parts;k];p k;@[n[`parts;k;`ns]#0f;6+8*n[`ins] k;:;1f%count n[`ins] k]]}[n;run;p] each til nb-1;
  x: {[n;flow;x;k] m: where n[`e;k]>=0; @[x;(8*n[`e;k] m)+n[`b;k;3]-1;+;flow[k;1] m]}[n;flow]/[n[`parts;nb-1;`ns]#0f;til nb-1];
  vc: first run[n[`parts;nb-1];p nb-1;x];
  / mean difference between two routes of a state, over the pairs of routes it has, as cellSens. By cell: it doesn't depend on the way in
  sens:{[part;h;ends;bias]
    hx: h,'(flip ends),\:0f; to: part[`to;;8*til (part`ns) div 8]; ok: to<(part`ns)+count ends;
    pr: raze (til 8),/:'(1+til 8)_\:til 8;
    d: {[hx;to;p] 0.5*sum abs hx[;to p 0]-hx[;to p 1]}[hx;to] each pr;
    w: {[ok;bias;p] bias[p 0]*bias[p 1]*ok[p 0]&ok p 1}[ok;bias] each pr;
    (sum w*d)%0.0000000001|sum w};
  mean:{[part;s;v] rw: part[`cells;1]; t: rw cut sum each 8 cut v; s: rw cut s; {[t;s] $[0f<sum t; (sum t*s)%sum t; avg s]}'[t;s]};
  a: raze {[n;sens;mean;hs;flow;into;bias;k] q: n[`parts;k]; mean[q;sens[q;hs k;into k;bias];flow[k;0]]}[n;sens;mean;hs;flow;into;bias] each til nb-1;
  a,: mean[n[`parts;nb-1];sens[n[`parts;nb-1];hc;own;bias];vc];
  1f&a%last a}

\d .
