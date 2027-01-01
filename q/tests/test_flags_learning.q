/ CLI flags of learning: satiety edges, catch-rate rules, derived constants, Phase D, the meta latch
/ Run from repo root: q q/tests/test_flags_learning.q

part: "flags_learning";
\l q/tests/flags_common.q

-1 "test_flags_learning";
run "--seed 5 --bars 300 --sat-edges 1,4,10,20 --output-dir ",dir,"sat";
.t.eq["summary records satiety edges (default and --sat-edges)";(sumOf["a";`satEdges];sumOf["sat";`satEdges]);`$("0.5|2|5|10";"1|4|10|20")];
.t.ok["--sat-edges 3,2,1,4 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --sat-edges 3,2,1,4 --output-dir ",dir,"sat0";{`failed}]];

/ Catch-rate plan flags (plans/completed/CATCH_RATE_PLAN.md): recorded, change the run, keep their bounds, validated.
/ Their defaults reproducing the original run exactly is test_golden.q's job.
.t.eq["summary records the catch-rate defaults (1 call, gate 3, floor 100, relaxation x0.5)";sumOf["a"] each `punishCalls`strategicGate`floor`relaxMult;(1i;3i;100i;0.5)];
run "--seed 5 --bars 300 --punish-calls legacy --floor 25 --relax-mult 1 --output-dir ",dir,"legacy";
.t.eq["legacy flags recorded (original punish rule, floor 25, relaxation x1), cap kept at 2,000,000";sumOf["legacy"] each `punishCalls`floor`relaxMult`weightRatio;(0Ni;25i;1f;80000f)];
.t.ok["legacy flags change learning vs the new default";not (wa 0)~(get hsym `$dir,"legacy/weights_seed5.bin") 0];
run "--seed 5 --bars 300 --punish-calls 4 --output-dir ",dir,"p4";
.t.ok["--punish-calls 4 changes learning (neutral moves punished from bar 1)";not (wa 0)~(get hsym `$dir,"p4/weights_seed5.bin") 0];
run "--seed 5 --bars 300 --punish-calls 4 --catch-reward legacy --strategic-gate 20 --floor 100 --weight-ratio 20000 --relax-mult 0.5 --output-dir ",dir,"cr";
.t.eq["summary records --punish-calls, --strategic-gate, --floor, --relax-mult";sumOf["cr"] each `punishCalls`strategicGate`floor`relaxMult;(4i;20i;100i;0.5)];
wcr: get hsym `$dir,"cr/weights_seed5.bin";
.t.ok["--floor 100 --weight-ratio 20000 keeps primary weights within [100, 2,000,000]";all (raze raze/[wcr 0]) within 100 2000000];
.t.ok["--floor 100 lifts the floor (some primary weights sit at 100)";any 100=raze raze/[wcr 0]];
run "--seed 5 --bars 0 --floor 100 --output-dir ",dir,"fl0";
.t.ok["--floor leaves the initial weights unchanged (25-1000)";wi~get hsym `$dir,"fl0/weights_seed5.bin"];
run "--seed 5 --bars 300 --catch-reward legacy --output-dir ",dir,"sg0";
run "--seed 5 --bars 300 --catch-reward legacy --strategic-gate 1000 --output-dir ",dir,"sg";
.t.ok["--strategic-gate 1000 (strategic never on) changes learning";not ((get hsym `$dir,"sg0/weights_seed5.bin") 0)~(get hsym `$dir,"sg/weights_seed5.bin") 0];
run "--seed 5 --bars 300 --relax-mult 0.5 --output-dir ",dir,"dm";
.t.ok["--relax-mult 0.5 changes learning";not (wa 0)~(get hsym `$dir,"dm/weights_seed5.bin") 0];
bad:("--punish-calls 0";"--punish-calls x";"--catch-reward legacy --strategic-gate 0";"--strategic-gate 3";"--floor 0";"--floor 1000";"--floor 100 --weight-ratio 5";"--relax-mult -1";"--relax-mult 51";"--relax-mult 0.5 --two-timescale";"--decay-mult 0.5");
{[b] .t.ok[b," exits non-zero";`failed~@[run;"--seed 5 --bars 1 ",b," --output-dir ",dir,"crbad";{`failed}]]} each bad;

/ Phase R: constants derived from the brain's configuration (q/tests/test_scaling.q checks the rules themselves)
.t.eq["today's brain: 18 steps, 1 call, relaxation x0.5 derived, hebb 600 set";sumOf["a"] each `stepsPerBar`punishCalls`hebb`relaxMult;(18i;1i;600i;0.5)];
run "--seed 5 --bars 1 --hebb derived --output-dir ",dir,"hd";
.t.eq["--hebb derived: 111 for today's brain";sumOf["hd";`hebb];111i];
run "--seed 5 --bars 50 --central-rows 6 --hebb derived --output-dir ",dir,"c6";
.t.eq["central rows 6 derives 19 steps, 1 call, hebb 111";sumOf["c6"] each `stepsPerBar`punishCalls`hebb;(19i;1i;111i)];
run "--seed 5 --bars 50 --central-rows 6 --steps-per-bar 12 --punish-calls 4 --hebb 250 --output-dir ",dir,"c6f";
/ a lesson is as large at every depth (brain-sizes plan S.9)
run "--seed 5 --bars 60 --central-rows 12 --output-dir ",dir,"ls12"; run "--seed 5 --bars 60 --central-rows 12 --lesson-steps bar --output-dir ",dir,"lsb"; {run "--seed 5 --bars 200 --output-brains series ",x," --output-dir ",dir,y}'[("--lesson-steps bar";"");("ls5";"ls5s")];
.t.eq["a brain of 12 rows takes more steps a bar, but its lessons are as large as today's";sumOf["ls12";`lessonSteps];sumOf["a";`lessonSteps]];
.t.ok["... with --lesson-steps bar they grow with its steps";(sumOf["lsb";`lessonSteps]=sumOf["lsb";`stepsPerBar])&15i<sumOf["lsb";`stepsPerBar]];
.t.ok["a brain of 15 steps is the same with either";(~/)get each hsym `$dir,/:("ls5";"ls5s"),\:"/weights_seed5.bin"];
.t.eq["explicit flags override every derived constant";sumOf["c6f"] each `stepsPerBar`punishCalls`hebb;(12i;4i;250i)];
run "--seed 5 --bars 1 --punish-calls legacy --hebb derived --output-dir ",dir,"lh";
.t.eq["legacy punishment with hebb derived: 250";sumOf["lh";`hebb];250i];
run "--seed 5 --bars 50 --separation-margin 6 --output-dir ",dir,"sm2";
.t.eq["--separation-margin 6 needs 3 calls (3 x 0.2738 >= 6 x 0.1014)";sumOf["sm2";`punishCalls];3i];
bad2:("--steps-per-bar 0";"--separation-margin 0";"--hebb-margin -1";"--catch-ref -0.1");
{[b] .t.ok[b," exits non-zero";`failed~@[run;"--seed 5 --bars 1 ",b," --output-dir ",dir,"prbad";{`failed}]]} each bad2;

/ Phase D: learning that scales from the output (on by default; CONSTANT_SCALING.md §10)
.t.eq["Phase D is on by default with gamma 1";sumOf["a"] each `depthScaling`depthGamma;(1b;1f)];
.t.ok["depth_log.csv is written by default";not ()~key hsym `$dir,"a/depth_log.csv"];
run "--seed 5 --bars 250 --depth-gamma 0.5 --depth-update 50 --output-dir ",dir,"dg";
dl: ("I",17#"F";enlist ",") 0: hsym `$dir,"dg/depth_log.csv";
.t.eq["--depth-update 50: measured at bars 1, 51, ... 201";dl`bar;1 51 101 151 201i];
.t.ok["every logged a_r is in (0,1], the bottom central row 1";(all 1f=dl`a13)&all raze {(x>0f)&x<=1f} each dl `$"a",/:string til 17];
.t.eq["--depth-gamma 0.5 is recorded";sumOf["dg";`depthGamma];0.5];
run "--seed 5 --bars 50 --depth-scaling off --output-dir ",dir,"doff";
.t.ok["--depth-scaling off: recorded off, no depth log";(not sumOf["doff";`depthScaling])&()~key hsym `$dir,"doff/depth_log.csv"];
bad3:("--depth-scaling maybe";"--depth-gamma -1";"--depth-update 0");
{[b] .t.ok[b," exits non-zero";`failed~@[run;"--seed 5 --bars 1 ",b," --output-dir ",dir,"dbad";{`failed}]]} each bad3;

/ Meta latch (fixed 2026-12-13, CREDIT_ASSIGNMENT.md §2): at 29 steps a bar (central rows 9) the first step runs no meta
/ cycle; merging the meta output there latched every slot that ever fired on, so five extra units entered the central
/ brain every bar and the output energy rose to about 3.4 a bar. Without the latch it is about 1.8.
run "--seed 3 --bars 300 --central-rows 9 --no-learning --output-dir ",dir,"c9latch";
oe: exec avg outEnergy from logOf "c9latch";
.t.ok["central rows 9: the meta output doesn't latch (mean output energy below 2.5 a bar)";oe<2.5];

/ A misspelt flag must abort, not silently run the control condition
.t.ok["unknown flag exits non-zero";`failed~@[run;"--seed 5 --bars 1 --output-dir ",dir,"c --ablate_meta";{`failed}]];

system "rm -rf ",dir;
.t.done[];
