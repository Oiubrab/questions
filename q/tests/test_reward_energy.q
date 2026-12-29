/ The reward brain's energy reaches the cat, and walls hurt (both 2026-12-25). Until then the reward brain's outputs were read
/ only after every second of its cycles, and three of its five had no row to enter in the 3-row central brain, so a cat
/ that saw nothing mostly stood still; and pushing into a wall cost nothing.
/ Run from repo root: q q/tests/test_reward_energy.q

\l q/tests/harness.q
/ the brain's parts read their flags from the command line, so the test runs itself again with some
if[0=count .z.x;
  said: system "env q q/tests/test_reward_energy.q ",.t.SMALL,"--senses-from ",.t.OPEN," --output-dir results/_test_reward/ --credit shared --meta-when idle --pull-away 0 --let-go-gain 0 --speed-gain 0 --relief 0 < /dev/null 2>&1; echo $?";
  -1 (-1_said); exit "I"$last said];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");

-1 "test_reward_energy";
/ ---- where the reward brain's outputs enter ----
rowsIn:{[nR] .brain.metaRows[nR;.brain.metaOff[nR;5];5]}
.t.eq["5 rows, as many as the outputs: one each, from the top";rowsIn 5;0 1 2 3 4i];
.t.eq["6 rows: the five outputs enter rows 1-5, as in the original brain";rowsIn 6;1 2 3 4 5i];
.t.eq["9 rows: rows 1-5 too";rowsIn 9;1 2 3 4 5i];
.t.ok["4 rows: too few for five outputs, an error, never a shared cell";`no~@[rowsIn;4;{`no}]];
.t.eq["today's central brain has a row for every output of the reward brain";(`long$CENTRAL_ROWS;count distinct .brain.metaRows[CENTRAL_ROWS;META_INPUT_OFFSET;META_OUT_LEN]);5 5];
.t.ok["... and a top cell for every output of the senses";(OUT_LEN*SENSES)=count distinct raze ENTRY];
enter:{[nR;v] r: .brain.applyThrottledMetaInput[`int$v;.brain.metaOff[nR;5];0f;(nR;12)#0i;(nR;12)#0i]; (last each r 0;last each r 1)}
.t.eq["each output alone enters its own row";{first where 0<enter[5;@[5#0;x;:;1]] 0} each til 5;til 5];
.t.eq["all of them at once, at full strength: each arrives whole, with label 8";enter[5;5#2];(5#2i;5#8i)];
.t.eq["different amounts stay apart";enter[5;2 0 1 0 2] 0;2 0 1 0 2i];
.t.eq["nothing sent, nothing enters";enter[5;5#0] 0;5#0i];

/ ---- 500 bars with nothing in sight: what enters the reward brain leaves it, and moves the cat ----
blank: .t.blank;
moves: {[b] m: brainBar[b;blank]; (m`dist;sum metaBr`out;sum raze metaBr`br)} each `int$1+til 500;
/ (an output carries two units a bar, no more: once in a while a third one is lost)
.t.ok["the reward brain passes on the units it is given";((sum moves[;1])+last moves[;2]) within 495 500];
/ its one unit a bar says either which way or how fast (--output-brains own): most often which way
.t.ok["the cat moves in more than half of the bars without seeing anything";250<sum 0<moves[;0]];

/ ---- a wall hurts ---- (with the whole bar sharing the lesson; which routes it reaches by default: test_trace.q)
flat:{x}; used: prim`su;
b0: 500i; w0: .syn.flat prim`syns; s0: .syn.flat prim`syns;
judge:{[c;bl] system "S 9"; prim[`syns]: s0; recVisible:: HISTORY_SIZE#1b; brainOnJudged .t.judged[b0;`cos`dot`sin`blocked!(c;c;0f;bl)]; r: flat prim`syns; prim[`syns]: s0; (r;w0)}
up:{sum x[0]>x 1}; down:{sum x[0]<x 1};
.t.ok["a free move straight at the mouse is rewarded";(0<up judge[1f;0b])&0=down judge[1f;0b]];
.t.ok["the same move stopped by a wall is punished, not rewarded";(0=up judge[1f;1b])&0<down judge[1f;1b]];
.t.eq["as much as a wrong move";first judge[1f;1b];first judge[-1f;0b]];
.t.ok["also with nothing in sight, where a free move teaches nothing";
  (0<down {recVisible:: HISTORY_SIZE#0b; prim[`syns]: s0; brainOnJudged .t.judged[b0;`cos`dot`sin`blocked!(1f;1f;0f;x)]; r: flat prim`syns; prim[`syns]: s0; (r;w0)} 1b)
  &w0~first {recVisible:: HISTORY_SIZE#0b; prim[`syns]: s0; brainOnJudged .t.judged[b0;`cos`dot`sin`blocked!(1f;1f;0f;x)]; r: flat prim`syns; prim[`syns]: s0; (r;w0)} 0b];
WALL_PUNISH: 0i;
.t.ok["--wall-punish 0: walls cost nothing";0=down judge[1f;1b]];
.t.done[];
