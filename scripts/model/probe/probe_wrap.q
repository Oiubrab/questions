/ Ledger wrappers: no RNG use, so a run must reproduce the plain run exactly.
.p.NF: ROWS*COLS*64
.p.L: `dpos`dneg`strat`catch`decay`hebb!6#enlist .p.NF#0f
.p.flat:{raze raze raze x}
/ the primary brain only: the meta-brain's smaller weights pass through some of the same functions
.p.add:{[k;old;new] if[.p.NF=count n: .p.flat new; .p.L[k]: .p.L[k]+(log `float$n)-log `float$.p.flat old];}
.p.c: `rein`pun`strat`catch!0 0 0 0
/ the primary brain's reward functions, as brain_side.q calls them: the plain ones and Phase D's per-row ones (..R)
.p.orig: `rein`reinR`pun`punR`look`lookR`scale`scaleR`decay!(.syn.applySparseReinforceNL;.syn.applySparseReinforceNR;
  .syn.applySparsePunishNL;.syn.applySparsePunishNR;.syn.applySparseLookbackScale;.syn.applySparseLookbackScaleR;
  .syn.applySparseScale;.syn.applySparseScaleR;.syn.applyDecayBy)
.p.rein:{[f;s;u;n;c;l] r:.p.orig[f][s;u;n;c;l]; .p.add[`dpos;s;r]; .p.c[`rein]:c; r}
.p.pun:{[f;s;u;n;c;l] r:.p.orig[f][s;u;n;c;l]; .p.add[`dneg;s;r]; .p.c[`pun]:c; r}
.syn.applySparseReinforceNL: .p.rein[`rein]; .syn.applySparseReinforceNR: .p.rein[`reinR]
.syn.applySparsePunishNL: .p.pun[`pun]; .syn.applySparsePunishNR: .p.pun[`punR]
/ a strategic boost may call the catch boost's function inside, so what that adds to the ledger meanwhile is put back
.p.scale:{[f;a] r:.p.orig[f] . a; .p.add[`catch;a 0;r]; r}
.syn.applySparseScale:{[s;u;m] .p.scale[`scale;(s;u;m)]}
.syn.applySparseScaleR:{[s;u;m;e] .p.scale[`scaleR;(s;u;m;e)]}
.p.look:{[f;a] o: .p.L; r:.p.orig[f] . a; .p.L: o; .p.add[`strat;a 0;r]; .p.c[`strat]:count a 1; r}
.syn.applySparseLookbackScale:{[s;us;m] .p.look[`look;(s;us;m)]}
.syn.applySparseLookbackScaleR:{[s;us;m;e] .p.look[`lookR;(s;us;m;e)]}
.syn.applyDecayBy:{[s;lo;sp] r:.p.orig[`decay][s;lo;sp]; .p.add[`decay;s;r]; r}
.p.U: 8 cut (8*.p.NF)#0f            / uses by slice (row 8 = meta-only / no vision is dropped)
.p.U: 8#enlist .p.NF#0f
.p.C: .p.NF#0f; .p.N: .p.NF#0f     / sum of move cosine over uses, and uses (bars with a move)
.p.W0: ()
.p.B: ()
.p.snaps: ()
.p.phase: ()
.p.barStart:{.p.W0: prim`syns; .p.cos: 0n; .p.c: `rein`pun`strat`catch!0 0 0 0}
.p.afterProp:{.p.add[`hebb;.p.W0;prim`syns]}
.p.cos: 0n                          / the judged cosine of this bar's move (null: no move)
/ called once the world's word on bar bNow is in: when the next bar starts, and after the last one
.p.barEnd:{
  idx: `long$(prim`su) 1;
  if[(bVision>=0)&0<count idx; .p.U[bVision]: @[.p.U bVision;idx;+;1f]];
  if[not null .p.cos; .p.N: @[.p.N;idx;+;1f]; .p.C: @[.p.C;idx;+;.p.cos]];
  .p.B,: enlist (bNow;adaptThresh;temporalScope;magnitude;rateCounter;.p.c`rein;.p.c`pun;.p.c`strat;satCell;bVision;.p.cos;count idx);
  if[0=bNow mod 500; .p.snaps,: enlist .p.flat prim`syns];
  if[bNow=1000; .p.phase: enlist .p.L];
  }
/ the hooks: before the brain's bar, after its propagation, and when a move is judged
.p.bar0: brainBar; brainBar:{[b;s] if[bNow>0i; .p.barEnd[]]; .p.barStart[]; .p.bar0[b;s]}
.p.think0: brainThink; brainThink:{[b] .p.think0 b; .p.afterProp[]}
.p.judged0: brainOnJudged; brainOnJudged:{[m] .p.cos: m`cos; .p.judged0 m}
