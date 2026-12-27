/ How much a choice in each row matters (.signal; brain-sizes plan S.4): against the measure it follows (.scale.netSignal), and q against the card
/ Run from the repo root: q q/tests/test_signal.q. Without a card the second half is skipped, and it says so

\l q/load.q
\l q/tests/harness.q
-1 "test_signal";
nC: 14; blocks: (0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0); outs: (`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14); entry: (`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);
net: .sync.shape[nC;blocks;outs;entry;2]; ins: (2 5 8 11;3 4 5);
pl: .signal.plan[net;3#blocks;1;ins]; old: .scale.net[.mod.shape[nC;3#blocks;3#outs;2#entry;2];1;ins];
brains: {system "S ",string x; `int$25+exp (64*12*nC)?$[x mod 2;14f;3f]} each 1+til 8;       / from nearly even weights to very decided ones

/ ---- against the old measure, both followed to the end ----
now: .scale.SETTLED,.scale.LONGEST,.signal.STILL; .scale.SETTLED: 1e-12; .scale.LONGEST: 6000; .signal.STILL: 1e-13;
gap: {max abs .scale.netSignal[old;(64*9*nC)#x;.dirs.vBias]-.signal.rows[pl;.signal.work[pl;x;6000;()]]} each brains;
.t.ok["eight brains: every row's strength is .scale.netSignal's, to 1e-5";all gap<1e-5];
exact: {.signal.rows[pl;.signal.work[pl;x;6000;()]]} each brains;
.scale.SETTLED: now 0; .scale.LONGEST: `long$now 1; .signal.STILL: now 2;
r: {.signal.work[pl;x;1200;()]} each brains;
.t.ok["... and stopping where a run stops costs less than 0.001";all 0.001>raze abs exact-.signal.rows[pl] each r];
.t.ok["(it did stop, and not at once)";all r[;2] within 9 1199];
a: .signal.rows[pl;r 0]; .t.eq["a number for each row of the senses and the central brain, the last one 1";(count a;last a);(9;1f)];
.t.ok["the speed brain is no part of it";r[0]~.signal.work[pl;@[brains 0;(64*9*nC)+til 64*3*nC;:;2000000i];1200;()]];
.t.eq["shared out over a hundred moves, q finds the same as at once";{.signal.end[pl] 100 .signal.carry[pl;;12]/.signal.begin[pl;x;()]} each brains;r];

/ ---- the card: the same, to the last bit ----
why: @[{.card.start[]; ""};0;{x}];
if[count why; -1 "  SKIPPED (the card): ",why; .t.done[]];
there:{[w;shares] b: .card.put[net;w;0 1 2]; .card.ready[b;pl]; .card.weigh[b;pl]; .card.replace[b;(count w)#100i]; .card.sweep[b] each shares; x: .card.weighed[b;pl]; .card.drop b; x};
same: {[x;y] (3#x)~'3#y};
.t.eq["the card, 1,200 sweeps at once: importance, passing and sweeps of all eight brains, bit for bit";all raze same'[there[;enlist 1200] each brains;r];1b];
.t.eq["... shared out over a hundred moves, while the weights go on changing";all raze same'[there[;100#12] each brains;r];1b];
.t.eq["... cut off early, after an odd and an even number";all raze {same[there[brains 1;x];.signal.work[pl;brains 1;sum x;()]]} each (1 2 4;3 5);1b];
/ one after another in the same brain: each begins with the last one's answer, in both places
b: .card.put[net;brains 0;0 1 2]; .card.ready[b;pl]; f: {.card.replace[b;x 0]; .card.weigh[b;pl]; .card.sweep[b;x 1]; .card.weighed[b;pl]} each turns: {(x;y)}'[brains 0 1 1 0 0;7 1200 30 1200 1200]; .card.drop b;
q1: {[r;x] .signal.work[pl;x 0;x 1;$[count r; r 3; ()]]}\[();turns];
.t.eq["five measurements, one after another, each from the last one's answer";all raze same'[f;q1];1b];
.t.ok["(the same brain again takes fewer sweeps than the first time)";(q1[2] 2)<(q1[1] 2)];
.t.done[];
