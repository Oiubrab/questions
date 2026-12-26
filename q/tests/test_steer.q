/ The move is the average of every output (credit-trace plan §2d): the heading of several outputs, and a whole brain's moves
/ Run from repo root: q q/tests/test_steer.q
\l q/tests/harness.q
\l q/modules/brain/directions.q
-1 "test_steer";
way: til 8
h:{[units] .dirs.heading[`int$units;way]}
one:{[slots;units] @[8#0;slots;:;units]}
.t.eq["one output: its own direction, exactly";h each one[;1] each way;`float$way];
.t.eq["and just so with 2 units";h each one[;2] each way;`float$way];
.t.eq["two neighbours: halfway";h one[2 3;1 1];2.5];
.t.eq["across the seam between 7 and 0";h one[7 0;1 1];7.5];
.t.eq["two a right angle apart: the diagonal between them";h one[4 6;1 1];5f];
.t.near["2 units against 1: nearer the 2";h one[0 2;2 1];atan[0.5]%0.25*acos -1;0.001];
.t.ok["the same for every direction: no slot number counts for more";all 0.0011>abs {(x-x 0)-til 8} {[k] h[one[(k;(k+1) mod 8);2 1]]+8*0>h[one[(k;(k+1) mod 8);2 1]]-k} each way];
.t.eq["opposites cancel";h each {one[(x;(x+4) mod 8);1 1]} each way;8#0n];
.t.eq["2 against 1 opposite: the 2 has it";h one[1 5;1 2];5f];
.t.eq["all eight alike cancel, and nothing out is no heading";(h 8#1;h 8#0);2#0n];
.t.eq["a third output pulls too: E, S and W go S";h one[0 2 4;1 1 1];2f];
.t.eq["the wiring says where a slot points";.dirs.heading[one[0 1;1 1];4 6,2_way];5f];
r: 500 cut 4000?3
.t.ok["always from 0 up to 8, or none";all {null[x]|(x>=0)&x<8} h each 8 cut raze r];

/ a brain on recorded senses: what it sends is the average of what came out
dir: "results/_test_steer/";
.t.run "--seed 5 --senses-from ",.t.ROOMS," --output-dir ",dir,"a";
L: ("IIIIIIIIIFIF*";enlist ",") 0: hsym `$dir,"a/brain_log.csv";
u: "J"$/:'L`outs; hs: h each u;
.t.eq["every bar's heading is the average of its outputs";L`heading;0f^hs];
.t.eq["as far as the fullest slot says, and nowhere when they cancel";`long$L`moveDist;?[null hs;0;2&max each u]];
.t.ok["some of them lie between two directions";20<sum (L`heading)<>floor L`heading];
.t.eq["the slot it is logged under is the nearest";`long$L`outAction;(floor 0.5+L`heading) mod 8];
.t.eq["the units that came out are all there";`long$L`outEnergy;sum each u];
/ the old rules follow the fullest slot alone
.t.run "--seed 5 --senses-from ",.t.ROOMS," --steer lowest --output-dir ",dir,"low";
K: ("IIIIIIIIIFIF*";enlist ",") 0: hsym `$dir,"low/brain_log.csv";
.t.eq["--steer lowest: the first of the fullest slots";`long$K`outAction;{x?max x} each "J"$/:'K`outs];
.t.ok["an unknown rule is refused";`failed~@[.t.run;"--seed 5 --steer sideways --senses-from ",.t.ROOMS," --output-dir ",dir,"bad";{`failed}]];
.t.ok["and so are two rules at once";`failed~@[.t.run;"--seed 5 --steer lowest --random-tie --senses-from ",.t.ROOMS," --output-dir ",dir,"bad";{`failed}]];
/ --meta-when idle: the reward brain's energy enters only when the cat senses nothing
log1:{[n;tape;f] .t.run "--seed 5 --senses-from ",tape," ",f," --output-dir ",dir,n; read1 hsym `$dir,n,"/brain_log.csv"};
.t.ok["a mouse always in sight: idle is the same as none";log1["o1";.t.OPEN;"--meta-when idle"]~log1["o2";.t.OPEN;"--meta-entry none"]];
rI: log1["r1";.t.ROOMS;"--meta-when idle"];
.t.ok["a mouse that hides: it isn't";not rI~log1["r2";.t.ROOMS;"--meta-entry none"]];
.t.ok["nor is it the same as always";not rI~log1["r3";.t.ROOMS;"--meta-when always"]];
.t.ok["an unknown time is refused";`failed~@[.t.run;"--seed 5 --meta-when often --senses-from ",.t.ROOMS," --output-dir ",dir,"bad";{`failed}]];
system "rm -rf ",dir;
.t.done[];
