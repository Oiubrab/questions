/ Modular brain (.mod) — OBSTACLES_PLAN.md W.4 / §7 decision 4. User, 2026-11-02: "touch should be
/ an entirely new brain. There should be a reward brain, a sight brain and a touch brain, that all
/ feeds into a central brain, before its output is actually translated into action."
/ Sight, touch and central brains are separate grids of the same kind, each propagated on its own.
/ Between bars they are kept stacked top to bottom (sight; touch; central) in one primary state, so
/ every reward, history, relaxation and save rule works on all three unchanged: a usage index for row r
/ of a brain whose first stacked row is r0 is the index for row r0+r of the stack.
/ Loaded by cat_mouse.q and the tests.

\d .mod

/ The brains needn't be equally wide: the stack is as wide as the widest (the central brain, whose top edge has a site of
/ its own for each sense), and a narrower brain fills its first columns. The rest of its rows is padding no energy reaches.

/ The central brain gives each direction j a place `senses` columns wide. entry: the columns of sense s's own entry cells,
/ one a direction, len directions from column off; fold: the units that left by each direction's outputs
entry:{[off;len;senses;s] `int$off+s+senses*til len}
fold:{[senses;out] `int$sum each senses cut out}

/ Rows r0 .. r0+n-1 and the first nC columns of a stacked primary state p, as an engine system for one brain (fresh
/ usage, empty outputter and inputter)
sub:{[p;r0;n;nC;inOff;inLen;outOff;outLen]
  p[`br`syns`inc0`inc1]: {[r;nC;x] nC#/:x r}[r0+til n;nC] each p`br`syns`inc0`inc1;
  `br`syns`su`inc0`inc1`out`inp`rows`cols`inOff`inLen`outOff`outLen!
    (p`br; p`syns; .syn.emptySparseUsage[]; p`inc0; p`inc1;
     `int$outLen#0i; `int$inLen#0i; `int$n; `int$nC; inOff; inLen; outOff; outLen)}

/ Rows of a grid x filled up with cells v to W columns
pad:{[W;v;x] x,\:(W-count first x)#enlist v}

/ One grid (`br, `inc0, `inc1) of brains bs, stacked W columns wide
grids:{[W;bs;k] raze pad[W;0i] each bs@\:k}

/ Stack brains bs (top to bottom) back into one primary state, as wide as the widest. A usage index counts cells (64
/ synapses each) row after row, so each is moved to its cell's place in the stack; the result keeps the last brain's outputter.
stack:{[bs]
  W: `int$max bs@\:`cols;
  offs: `int$0,-1_sums {count x`br} each bs;
  p: last bs;
  p[`br`inc0`inc1]: grids[W;bs] each `br`inc0`inc1;
  p[`syns]: raze pad[W;8 8#.syn.MIN_STRENGTH] each bs@\:`syns;
  p[`su]: (1b; `int$raze {[W;b;o] i: b[`su] 1; k: i div 64i; (i mod 64i)+64i*(k mod b`cols)+W*o+k div b`cols}[W]'[bs;offs]);
  p[`rows`cols]: (`int$count p`br;W);
  p}

/ Move units from an upstream outputter v into this brain's top row: v[j] units arrive at column
/ c0+j (or c0 j, when c0 lists the columns) with incoming label d. Bookkeeping as in .brain.stepNeuron: the first unit in a cell sets
/ inc0, the second inc1. A cell holds at most HIGH; units that don't fit are lost (they had already
/ left the upstream brain, like any output). Returns (br;inc0;inc1;lost).
transferIn:{[br;inc0;inc1;c0;v;d]
  cs: $[0>type c0; c0+; c0] where 0i|v;
  r: {[d;s;c] x: s[0;0;c]; if[x>=.trinary.HIGH; s[3]+:1i; :s];
       s[0;0;c]: x+1i; $[x=0i; s[1;0;c]: d; s[2;0;c]: d]; s}[d]/[(br;inc0;inc1;0i); cs];
  r}

/ Which brain each output of each brain enters: a list for each brain, empty for one whose energy leaves the animal. mid: the central brain's number, when
/ everything runs in one line (the senses into it, each later brain into the one after it); or those lists already
into:{[nb;mid] $[0>type mid; {[nb;mid;k] $[k=nb-1; `long$(); enlist `long$mid|k+1]}[nb;mid] each til nb; mid]}
/ How many brains energy has crossed before it gets to each: 0 for the senses. Brains of one depth think side by side
depth:{[into] {[into;d] d|@[d;raze into;|;1+raze (count each into)#'d]}[into]/[(count into)#0]}

/ A network: nC the stack's width; blocks: (first row; rows; columns; label) of each brain, senses first, then the central one,
/ and at most one it feeds (the speed brain); outs: the columns above each brain's outputs; entry: for each brain but the last, the
/ column of the next brain each of its outputs enters by (outputs beyond those let their energy go); mid: which one is central
/ into: .mod.into's lists
shape:{[nC;blocks;outs;entry;mid]
  slots: {[nC;cs] @[nC#-1i;cs;:;`int$til count cs]}[nC] each outs;
  enter: {[nC;cs] nC#(`int$cs),nC#-1i}[nC] each entry,enlist `int$();
  `nC`b`o`e`mid`into!(`long$nC;`long$raze blocks;raze slots;raze enter;mid;into[count blocks;mid])}

\d .
