/ Synapse update vectorization must preserve nested outputs and RNG consumption.
/ Run from repo root: q q/tests/test_synapses.q

\l q/modules/brain/trinary.q
\l q/modules/brain/directions.q
\l q/modules/brain/synapses.q
\l q/modules/brain/together.q
\l q/tests/harness.q

-1 "test_synapses";
syns: 2#enlist 3#enlist 8 8#100i;
/ relaxation, one 8x8 cell at a time
oldRelax:{[weights] {{.syn.MIN_STRENGTH | `int$(`float$x)*8 8#0.98+0.015*64?1.0} each x} each weights};

system "S 1618";
expected:oldRelax[syns];
expectedNext:rand 1.0;
system "S 1618";
got:.syn.relax[syns];
gotNext:rand 1.0;
.t.ok["relaxation values and shape match nested reference";expected~got];
.t.eq["relaxation preserves RNG stream";gotNext;expectedNext];

/ A bite scales weights down (multiplier below 1), over up to 100 bars in a row: they stop at the floor (until 2026-12-27 they went through it)
low:.syn.sparseUsage 3 5i;
.t.eq["scaling down stops at the floor";(.syn.applySparseScale[;low;0.5]/)[10;1000 1000 1000 1000 1000 1000i] 3 5;2#.syn.MIN_STRENGTH];
.syn.COLS: 1i;
.t.eq["... per row too (Phase D)";(.syn.applySparseScaleR[;low;0.5;enlist 1f]/)[10;64#1000i] 3 5;2#.syn.MIN_STRENGTH];
.syn.COLS: 0Ni;

/ Catch-rate plan: relax is relaxBy with the default constants; --relax-mult D gives lo = 1-D*(1-0.98),
/ span = D*0.015, which scales the mean loss (1.25% per period) by D; the floor holds
system "S 77";
Wd: (2;2;8;8)#`int$100000+900000*256?1f;
system "S 5"; d1: .syn.relax[Wd];
system "S 5"; d1b: .syn.relaxBy[Wd;.syn.RELAX_LO;.syn.RELAX_SPAN];
.t.ok["relax = relaxBy with RELAX_LO, RELAX_SPAN";d1~d1b];
loss:{[W;W2] avg 1-(`float$raze raze raze W2)%`float$raze raze raze W};
system "S 5"; dh: .syn.relaxBy[Wd;1f-0.5*1f-.syn.RELAX_LO;0.5*.syn.RELAX_SPAN];
.t.near["default mean loss is 1.25% per period";loss[Wd;d1];0.0125;0.0005];
.t.near["relax-mult 0.5 halves the mean loss";loss[Wd;dh];0.00625;0.0003];
oldFloor: .syn.MIN_STRENGTH; .syn.MIN_STRENGTH: 100i;
Wl: (2;2;8;8)#100i;
.t.ok["relaxation never takes a weight below a raised floor";all 100=raze raze raze .syn.relaxBy[Wl;.syn.RELAX_LO;.syn.RELAX_SPAN]];
.syn.MIN_STRENGTH: oldFloor;

/ G.R5 two-timescale weights
system "S 9";
W: (2;2;8;8)#`int$25+10000*256?1f;              / a 2x2 brain, weights 25..10025
Mw: log `float$raze raze raze W;
.t.ok["towardsMemory towards M = ln W leaves W (almost) unchanged";all 1>=abs (raze raze raze .syn.towardsMemory[W;Mw;80f])-raze raze raze W];
M0: (count Mw)#log 25f;
Wr: .syn.towardsMemory[W;M0;80f];
gap: (`float$raze raze raze W)-25f;
ratio: avg (((`float$raze raze raze Wr)-25f)%gap) where gap>1000;
.t.near["towardsMemory towards the floor keeps ~98.75% of the gap at tauF 80 (today's mean relaxation)";ratio;0.9875;0.002];
Wf: .syn.towardsMemory[W;M0;20f];
ratioF: avg (((`float$raze raze raze Wf)-25f)%gap) where gap>1000;
.t.near["tauF 20 relaxes 4x faster (keeps ~95%)";ratioF;0.95;0.004];
.t.ok["towardsMemory keeps weights within [floor, cap]";all (raze raze raze Wr) within (.syn.MIN_STRENGTH;.syn.MAX_STRENGTH)];
.t.eq["towardsMemory keeps the shape";count each (Wr;first Wr);2 2];
Mc: .syn.consolidate[W;M0;50f];
.t.near["consolidate moves M 1/tauS of the way to ln W";avg (Mc-M0)%(log `float$raze raze raze W)-M0;0.02;1e-9];
.t.near["consolidate: ln W is the fixed point";max abs .syn.consolidate[W;Mw;50f]-Mw;0f;1e-12];

/ History buffer indexing
.t.eq["lookbackBars recent first";.syn.lookbackBars[500i;5i;100i];499 498 497 496 495i];
.t.eq["lookbackBars stops at bar 1";.syn.lookbackBars[3i;5i;100i];2 1i];
.t.eq["lookbackBars limited by history depth";count .syn.lookbackBars[500i;120i;100i];99];
.t.eq["histSlot previous bar is head-1";.syn.histSlot[10i;500i;499i;100i];9i];
.t.eq["histSlot wraps below 0";.syn.histSlot[0i;500i;499i;100i];99i];
.t.eq["histSlot oldest kept bar";.syn.histSlot[10i;500i;401i;100i];11i];
/ ---- the shape of relaxation (--relax-bend; the user, 2027-01-02) ----
/ classes: every weight is in one, and none is wider than a sixteenth of its weights
.t.ok["448 classes, rising, each at most a sixteenth wide";(448=count .sync.CLASSES)&(all 0<1_deltas `long$.sync.CLASSES)&all (1%16)>=(1_deltas `long$.sync.CLASSES)[16+til 431]%.sync.CLASSES 16+til 431];
gr: .sync.grain[3000] til 192000; lostOf:{[w;p;at] .sync.BENT: .sync.bent[p;at]; r: avg 1-(.sync.relaxed[192000#`int$w;gr;99;0.99;0.0075])%w; .sync.BENT: `long$(); r};
.t.eq["no bend, no table: the same share for all";.sync.bent[0f;10000f];`long$()];
.t.near["at --relax-at a weight loses what it lost before";lostOf[10000;0.5;10000f];0.00625;0.0002];
.t.near["bend 0.5: a hundred times the weight loses ten times the share";lostOf[1000000;0.5;10000f];0.0625;0.002];
.t.near["... and a small one, rounded by chance, its small share on average";lostOf[400;0.5;10000f];0.00125;0.0002];
.t.near["bend 1: in proportion";lostOf[50000;1f;10000f];0.03125;0.001];
.t.ok["nobody loses more than nine tenths at once";0.9>=lostOf[2000000;3f;100f]];
/ a brain left alone goes back to rest, the strong first: leads shrink all the way
.sync.BENT: .sync.bent[0.5;10000f]; fall: {[w;s] .sync.relaxed[w;gr til 3000;s;0.9;0.05]}/[3000#200000 20000 2000i;1000+til 300]; .sync.BENT: `long$();
.t.ok["left alone, everything comes down, and leads shrink";(all fall<2000)&3>(%/) avg each fall (0;1)+\:3*til 1000];
.t.done[];
