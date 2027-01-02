/ Re-learning test machinery (REVIVAL_PLAN.md G.4): schedule parsing, switch metrics (the worlds themselves: godot/tests/)
/ Run from repo root: q q/tests/test_relearn.q

\l q/load.q
\l q/modules/analysis/relearn.q
\l q/tests/harness.q

-1 "test_relearn";
/ Schedule parsing
.t.eq["parse a schedule";.relearn.parseSchedule "A:100,L180:50,FLEE:25";(`A`L180`FLEE;100 50 25i)];
bad:{@[.relearn.parseSchedule;x;{`bad}]};
.t.eq["unknown world is rejected";bad "A:100,XYZ:5";`bad];
.t.eq["missing length is rejected";bad "A:100,L180";`bad];
.t.eq["non-positive length is rejected";bad "A:0";`bad];

/ One cat through a change: 1,000 bars with a catch every 10; then 1,000 with none, and a bite and two pushed walls every 20; then 2,000 as before
every:{[n;k;on] `int$on&0=(til n) mod k}
bars:{[n;c;b] ([] bar:1+til n; caught:every[n;10;c]; bitten:every[n;20;b]; blocked:2i*every[n;20;b])}
r: bars[1000;1b;0b],bars[1000;0b;1b],bars[2000;1b;0b];
m: .relearn.blockMetrics[5;r;1001;4000;1;1000];
.t.near["catches before, in 1,000 bars";m`before;100f;1e-9];
.t.near["just after the change";m`hit;0f;1e-9];
.t.near["once settled, and the share of its catches that came back";m`settled`wonBack;100 1f;1e-9];
.t.eq["half its catches are back with the 25th in 500 bars, nine tenths with the 45th";m`half`most;1241 1441i];
m2: .relearn.blockMetrics[5;2000#r;1001;2000;1;1000];
.t.ok["nothing came back: null";(null m2`half)&(null m2`most)&0f=m2`wonBack];
.t.near["bites in 1,000 bars, and the % of moves, 5 a bar, that a wall stopped";m2`bites`walls;50 2f;1e-9];
m3: .relearn.blockMetrics[5;bars[3000;1b;0b];1001;3000;1;1000];
.t.eq["a change that took nothing away: as soon as can be told";m3`half;500i];
st: .relearn.switchTable[5;r;(`A`L180;1000 3000i)];
.t.eq["switch table has one row per block";count st;2];
.t.ok["block 0 row: no from-world, nothing before";(null first st`fromWorld)&(null first st`before)&null first st`half];
.t.eq["block 1 row records the change";(st[1]`fromWorld;st[1]`toWorld;st[1]`bar);(`A;`L180;1001i)];

/ What a cat is judged by, on a made-up walk: a dog to the east, 10 away; a move west, one into a wall, one east, one across it, one west with the dog far off
w: ([] tick:1+til 6; catX:50 49 49 51 51 50f; catY:50 50 50 50 49 49f; dist:1 1 1 2 1 1f; blocked:001000b; caught:000010b; bitten:000100b; dogGap:10 10 10 10 10 40f; dogWay:6#0f);
k: .tally.of[1] .tally.judge[100f;w];
.t.eq["with a dog near, only the move away from it counts as one";sum each (.tally.judge[100f;w])`near`away;4 1i];
.t.near["catches, bites, walls, away, still";value k;((1000%6);(1000%6);(100%6);25f;0f);1e-9];
.t.eq["over the edge of the world is a short way";(.tally.judge[100f;([] tick:1 2; catX:0.5 99.5; catY:2#50f; dist:1 1f; blocked:00b; caught:00b; bitten:00b; dogGap:5 5f; dogWay:0 0f)])`away;01b];

.t.done[];
