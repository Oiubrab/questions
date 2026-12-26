/ The C kernel (q/kernel/think.c) against its reference in q: the same brains, bit for bit, from the same random numbers
/ Run from the repo root: q q/tests/test_kernel.q

\l q/load.q
\l q/tests/harness.q
-1 "test_kernel";
.kernel.start[];

/ a small animal: two senses of different widths, the first with outputs under some of its columns only, and a central brain
nC: 14; blocks: (0 3 14 7;3 2 8 6;5 4 12 0); outs: (`int$3 6 9 12;`int$2+til 4;`int$2+til 8); entry: (`int$2 4 6 8;`int$3 5 7 9);
net: .kernel.shape[nC;blocks;outs;entry;2];

/ the same bar in q: every step the senses, then what left them into the central brain, then that
reference:{[syns;s;steps]
  b: {[syns;s;k] r: blocks[k;0]+til blocks[k;1]; w: blocks[k;2]; `syns`br`inc0`inc1`su!enlist[w#/:syns r],(w#/:/:s[;r]),enlist .syn.emptySparseUsage[]}[syns;s] each til 3;
  acc: 8#0i; lost: gone: 0i;
  do[steps;
    o: ();
    k: 0; while[k<3;
      if[k=2; j: 0; while[j<2; m: count entry j; t: .mod.transferIn[b[2;`br];b[2;`inc0];b[2;`inc1];entry j;m#o j;`int$blocks[j;3]]; b[2;`br`inc0`inc1]: 3#t; lost+: t 3; gone+: sum m _ o j; j+:1]];
      r: .brain.propagate[(blocks[k;1];blocks[k;2];0;0;outs k;count outs k);b[k;`br];b[k;`syns];b[k;`su];b[k;`inc0];b[k;`inc1];(count outs k)#0i];
      b[k;`br`syns`su`inc0`inc1]: 5#r; o,: enlist r 5; k+:1];
    acc+: o 2];
  flat: {[W;v;x] raze (W#/:x,\:W#enlist v)}[nC];
  used: asc raze {[b;k] i: b[k;`su] 1; c: i div 64i; (i mod 64i)+64i*(c mod blocks[k;2])+nC*blocks[k;0]+c div blocks[k;2]}[b] each til 3;
  (raze b@\:`syns; raze flat[0i] each b@\:`br; raze flat[0i] each b@\:`inc0; raze flat[0i] each b@\:`inc1; `int$used; acc; lost; gone)}

trial:{[seed;steps;full]
  system "S ",string seed;
  syns: .syn.init[9;nC];
  live: raze {[b] (b[1];nC)#(b[1]*nC)#((b 2)#1b),(nC-b 2)#0b} each blocks;
  br: `int$live*(9;nC)#(9*nC)?full; i0: `int$(br>0)*(9;nC)#1+(9*nC)?8; i1: `int$(br=2)*(9;nC)#(9*nC)?9;
  st: system "S"; system "S ",string seed+1000;
  a: .kernel.bar[net;syns;(br;i0;i1);steps;0];
  system "S ",string seed+1000;
  z: reference[syns;(br;i0;i1);steps];
  same: raze {[syns;b;k] (b 2)#/:syns b[0]+til b 1}[a 0]'[blocks;til 3];      / (the padding beside a narrow brain is not a brain)
  (z[0]~same;(raze each a 1 2 3)~`int$z 1 2 3;a[4]~z 4;(8#a[5] 2)~`int$z 5;a[6]~z 6;(sum raze br)=(sum raze a 1)+(sum a[5] 2)+a[6]+a 8;a[8]~`int$z 7)}
.brain.HEBB: 51i;
r: trial[;25;]'[1+til 12;12#2 3 3];
{[r;i;what] .t.ok[what," (12 brains, 25 steps)";all r[;i]]}[r]'[til 6;("the same weights";"the same energy and ways in";"the same routes used";"the same output";"the same units lost";"every unit is inside, out or counted as lost")];
/ outputs of a sense that enter nowhere (--let-go): the first one gets four more, between the others
outs[0]: `int$3 6 9 12 2 5 8 11; plain: net; net: .kernel.shape[nC;blocks;outs;entry;2];
r: trial[;25;]'[101+til 12;12#2 3 3]; .t.ok["energy let go: the same brains, and as many units let go (12 brains, 25 steps)";all all r];
.t.ok["(and some was)";0<(.kernel.bar[net;.syn.init[9;nC];(9 14#1i;9 14#7i;9 14#0i);9;0]) 8];
outs[0]: `int$3 6 9 12; net: plain;
/ a brain that the central one feeds (the speed brain): the others don't notice it, and it passes on what it is given
four: .kernel.shape[nC;(-1_blocks),(enlist 5 4 12 7),enlist 9 3 14 0;outs,enlist `int$til 14;entry,enlist `int$3+til 8;2];
fed:{[seed] system "S ",string seed; w: .syn.init[12;nC]; br: (9 14#126?3i),3 14#0i; i0: `int$(br>0)*12 14#1+168?8; i1: 12 14#0i; u: (25*168)?1f;
  z: .kernel.think[`long$(nC;25;.brain.HEBB;.syn.MAX_STRENGTH;0;2);.dirs.vBias;net`b;net`o;net`e;.syn.flat 9#w;raze each 9#/:(br;i0;i1);u];
  a: .kernel.think[`long$(nC;25;.brain.HEBB;.syn.MAX_STRENGTH;0;2);.dirs.vBias;four`b;four`o;four`e;.syn.flat w;raze each (br;i0;i1);u];
  k: 9*nC; o: nC cut a 5;
  (all {[k;m;x;y] (m#x)~m#y}[k]'[k*64 1 1 1;a 0 1 2 3;z 0 1 2 3]; (o 2)~last nC cut z 5; (sum br:raze br)=(sum a 1)+(sum o 3)+(a 6)+a 8; 0<sum o 3)};
r: fed each 201+til 8;
{[r;i;what] .t.ok[what," (8 brains)";all r[;i]]}[r]'[til 4;("a brain fed by the central one changes nothing above it";"nor what leaves the central brain";"every unit goes on through it, is inside, or is counted";"and some came out")];
.brain.hebbEnabled: 0b; b: trial[77;25;3]; .t.ok["without learning, too";all b];
f: .kernel.bar[net;.syn.init[9;nC];(9 14#1i;9 14#7i;9 14#0i);5;1];
.t.eq["watched, it keeps every step";count f 7;5]; .t.ok["the last of which is where it ended";(f[7;4;0])~raze f 1];
.t.done[];
