/ Phase R (researchNotes/CONSTANT_SCALING.md): constants derived from the brain's configuration.
/ The geometry must match .theory's exact chain; the rules must give today's tested constants on today's brain.
/ Run from repo root: q q/tests/test_scaling.q

\l q/tests/harness.q
\l q/load.q
\l q/modules/analysis/theory.q

-1 "test_scaling";
R: .scale.REF
F3: .scale.exitCdf[R;.dirs.vBias;60]
/ the same quantity from .theory's directed-state chain (sight then central; one step saved by the same-step hand-off)
flat:{[nR] nR#enlist 12#enlist 8 8#1f}
QR: .theory.chainMod[flat 3;flat 3;.dirs.vBias]
x: avg {[Q;s] @[(count Q)#0f;(8*2+s)+6;:;1f]}[QR 0] each til 8
e: (); do[61; e,:sum x mmu QR 1; x: x mmu QR 0]
.t.near["exit share by step matches the .theory chain (modular, central rows 3)";F3;60#1_sums e;1e-12];
Fs: .scale.exitCdf[@[R;`modular`centRows;:;(0b;6)];.dirs.vBias;30]
QR2: .theory.chainG[flat 6;.dirs.vBias]
x: avg {[Q;s] @[(count Q)#0f;(8*2+s)+6;:;1f]}[QR2 0] each til 8
e: (); do[30; e,:sum x mmu QR2 1; x: x mmu QR2 0]
.t.near["exit share by step matches the .theory chain (single 6x12 brain)";Fs;sums e;1e-12];
.t.near["today's brain passes 0.599 of an untrained input per 12-step bar";F3 11;0.5993827;1e-6];

/ today's brain: 20 central columns, an entry cell and an output cell a direction for each of two senses
N: @[R;`centCols`senses;:;20 2]
QN: .theory.chainMod[flat 3;3#enlist 20#enlist 8 8#1f;.dirs.vBias]
x: avg {[Q;s] @[(count Q)#0f;(8*2+s)+6;:;1f]}[QN 0] each til 8
e: (); do[61; e,:sum x mmu QN 1; x: x mmu QN 0]
.t.near["exit share by step matches the .theory chain (an entry cell for each sense)";.scale.exitCdf[N;.dirs.vBias;60];60#1_sums e;1e-12];

Fref: F3 11
st:{[c] .scale.steps[.scale.exitCdf[@[R;`centRows;:;c];.dirs.vBias;400];Fref]}
.t.eq["steps per bar: today's brain keeps 12";st 3;12i];
.t.eq["steps per bar for central rows 2, 4, 6, 9 (CONSTANT_SCALING §2)";st each 2 4 6 9;10 15 21 29i];
.t.eq["steps per bar for the single 6x12 brain";.scale.steps[.scale.exitCdf[@[R;`modular`centRows;:;(0b;6)];.dirs.vBias;400];Fref];15i];

P: .scale.punishStep[12;0.25]
.t.near["one punish call at 12 steps, reward scale 0.25: 0.25 x ln(1/(0.8 x 0.95^12))";P;0.2096658;1e-6];
C: .scale.commonMode[0.25;20;1;1.1;20;0.1265;1.5]
.t.near["common mode: 0.25 x (20 ln 1.1 + 20 x 0.1265 ln 1.5)";C;0.7330076;1e-6];
.t.eq["punish calls for today's brain: 4";.scale.punishCalls[P;C;1.1];4i];
.t.eq["punish calls at central rows 6 (S 21) and 9 (S 29): 3 and 2";{.scale.punishCalls[.scale.punishStep[x;0.25];C;1.1]} each 21 29;3 2i];
.t.eq["the reward scale cancels: same calls at reward scale 1";.scale.punishCalls[.scale.punishStep[12;1f];.scale.commonMode[1f;20;1;1.1;20;0.1265;1.5];1.1];4i];
.t.eq["at least one call even with no common mode";.scale.punishCalls[P;0f;1.1];1i];
.t.eq["hebb for today's brain: 252";.scale.hebb[100;4*P;1.5];252i];
.t.ok["hebb meets the re-learning limit with the margin";(log 1+252%100)>=1.5*4*P];
.t.eq["hebb at central rows 6 and 9: 332 and 261";(.scale.hebb[100;3*.scale.punishStep[21;0.25];1.5];.scale.hebb[100;2*.scale.punishStep[29;0.25];1.5]);332 261i];

/ ---- Phase D: each row's signal strength (.scale.rowSignal; CONSTANT_SCALING.md §10) ----
/ A fixed, uneven brain (weights 25..985 from a formula of r, c, d, o). The reference values come from
/ row_signal in scripts/model/depth.py (removed on 2026-12-27; last in commit 9c1eb62), independent code (Python, numpy), on the same weights.
fw:{[nR] i:til nR*768; (nR;12;8;8)#`int$25+10*((7*i div 768)+(3*(i div 64) mod 12)+(5*(i div 8) mod 8)+11*i mod 8) mod 97}
LAB: `vision`sight`touch!7 7 6i
G3: R
A9: .scale.rowSignal[G3;fw 9;.dirs.vBias;LAB]
.t.near["signal strength per row matches the Python reference (fixed brain, central rows 3)";A9;0.189114574859 0.167400959671 0.247270447315 0.137712021224 0.162242273477 0.250840660572 0.375644559153 0.473354594596 1;1e-9];
uni:{[nR] nR#enlist 12#enlist 8 8#500i}
prof:{[c] .scale.rowSignal[@[R;`centRows;:;c];uni 6+c;.dirs.vBias;LAB]}
AN: .scale.rowSignal[N;.mod.pad[20;8 8#500i] uni 9;.dirs.vBias;LAB]
.t.ok["today's wider central brain: 9 rows, bottom 1, all in (0,1]";(9=count AN)&(1f=last AN)&all (AN>0f)&AN<=1f];
.t.eq["... and what the padding beside the senses holds doesn't matter";AN;.scale.rowSignal[N;(.mod.pad[20;8 8#7i] uni 6),.mod.pad[20;8 8#500i] uni 3;.dirs.vBias;LAB]];
P369: prof each 3 6 9
.t.ok["bottom central row is 1, every row in (0,1] (central rows 3, 6, 9)";all {(1f=last x)&all (x>0f)&x<=1f} each P369];
/ (the top central row sits slightly above the one below it: vision traffic is concentrated where it enters)
.t.ok["untrained (equal weights): from the second central row down, rows strengthen towards the output";all {all 0<1_deltas 7_x} each P369];
.t.ok["untrained: the top central row is weaker the deeper the brain";(>/) {x 6} each P369];
AS: .scale.rowSignal[@[R;`modular`centRows;:;(0b;6)];uni 6;.dirs.vBias;LAB]
.t.ok["single 6x12 brain: 6 rows, bottom 1, all in (0,1]";(6=count AS)&(1f=last AS)&all (AS>0f)&AS<=1f];

/ Per-row reward updates (.syn ...NR / ...R): with the same scale in every row they equal the uniform versions,
/ drawing the same random numbers
W9: fw 9; U: .syn.sparseUsage 3 77 700 1500 3000 5000 6911
system "S 11"; a: .syn.applySparseReinforceNL[W9;U;12;3i;0.25]
system "S 11"; b: .syn.applySparseReinforceNR[W9;U;12;3i;9#0.25]
.t.ok["reinforce: equal row scales give the uniform update";a~b];
system "S 11"; a: .syn.applySparsePunishNL[W9;U;12;4i;0.25]
system "S 11"; b: .syn.applySparsePunishNR[W9;U;12;4i;9#0.25]
.t.ok["punish: equal row scales give the uniform update";a~b];
.t.ok["catch boost: exponent 1 in every row gives the uniform update";.syn.applySparseScale[W9;U;1.5]~.syn.applySparseScaleR[W9;U;1.5;9#1f]];
HU: (U;.syn.sparseUsage 3 900;U)
.t.ok["strategic: exponent 1 in every row gives the uniform update";.syn.applySparseLookbackScale[W9;HU;1.1]~.syn.applySparseLookbackScaleR[W9;HU;1.1;9#1f]];
eR: 0.5+til[9]%16
Sc: .syn.applySparseLookbackScaleR[W9;HU;1.1;eR]
.t.eq["strategic: a synapse used k times in row r moves by 1.1^(k x eR[r])";Sc[0;0;0;3];`int$W9[0;0;0;3]*1.1 xexp 3*eR 0];
.t.eq["strategic: the last row (index 6911: row 8, col 11) uses its own exponent";Sc[8;11;7;7];`int$W9[8;11;7;7]*1.1 xexp 2*eR 8];
/ networks of any brains (whole eyes): the energy let run gives what the matrices give, on the brain of one named mouse
W: 20; tops: (0 3 12 7;3 3 12 6;6 5 20 0)
NW: .scale.net[.mod.shape[W;tops;(`int$2+til 8;`int$2+til 8;`int$2+til 16);.mod.entry[2i;8i;2i] each 0 1;2];2;(2+til 8;2+til 8)]
GM: `modular`senseRows`centRows`nC`inOff`inLen`outOff`outLen`centCols`senses!(1b;3;5;12;2;8;2;8;20;2)
.t.near["network: exit share by step";.scale.netCdf[NW;.dirs.vBias;60];.scale.exitCdf[GM;.dirs.vBias;60];1e-9];
system "S 11"; ws: .syn.init[11;W]; ws: `int$(`float$ws) xexp 1.5     / uneven, like a brain that has learned
sN: .scale.netSignal[NW;ws;.dirs.vBias]; sO: .scale.rowSignal[GM;ws;.dirs.vBias;`vision`sight`touch!7 7 6]
/ (relative to one of its own rows: the bottom row, 1 by definition, is weighted by all energy here, and by sight's alone there)
.t.near["network: signal strength of the sight rows";(3#sN)%sN 2;(3#sO)%sO 2;1e-3];
.t.ok["... of the central rows";all 0.01>abs (sN-sO) 6+til 5];
.t.ok["... and roughly of touch's, weighted now by where its energy goes";all 0.1>abs (sN-sO) 3 4 5];

/ the start-up search (netUntil) counts a cell's eight untrained states as one and stops when it knows; the longhand of before, state by state:
longhand: {[n;bias;T]
  nC: n`nC; p: {[nC;bias;q] .scale.shares[nC;q;bias;8#enlist q[`ns]#1f]}[nC;bias] each n`parts; nb: count p; eyes: nb-2;
  xs: {[n;eyes;k] @[(n[`parts;k;`ns])#0f;6+8*n[`ins] k;:;1f%eyes*count n[`ins] k]}[n;eyes] each til eyes; xc: n[`parts;nb-1;`ns]#0f; e: ();
  do[T;
    r: .scale.onward[nC]'[eyes#n`parts;eyes#p;xs]; xs: r[;0]; away: sum {[n;r;k] sum r[k;1] where n[`e;k]<0}[n;r] each til eyes;
    k: 0; while[k<eyes; m: where (0<r[k;1])&n[`e;k]>=0; xc: @[xc;(8*n[`e;k] m)+n[`b;k;3]-1;+;r[k;1] m]; k+:1];
    q: .scale.onward[nC;last n`parts;last p;xc]; xc: q 0; e,: away+sum q 1];
  sums e}
.t.near["exit share by step, a cell as one state: as state by state";.scale.netCdf[NW;.dirs.vBias;80];longhand[NW;.dirs.vBias;80];1e-12];
.t.ok["it stops at the step that reaches the share asked for";{[F] a: .scale.netUntil[NW;.dirs.vBias;400;F]; b: .scale.netCdf[NW;.dirs.vBias;400]; (count[a]=.scale.steps[b;F])&(a~count[a]#b)&.scale.steps[a;F]=count a} each 0.1 0.5993827 0.9];
.t.done[];
