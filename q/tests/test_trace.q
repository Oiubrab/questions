/ Where the energy went (credit-trace plan C.1): the routes of each pull, and pain that reaches only the pulls into the wall
/ Run from repo root: q q/tests/test_trace.q

\l q/tests/harness.q
/ the brain's parts read their flags from the command line, so the test runs itself again
if[0=count .z.x;
  go: {[f] said: system "env q q/tests/test_trace.q ",.t.SMALL,"--senses-from ",.t.OPEN," --output-dir results/_test_trace/ --depth-scaling off --credit own --pull-cost off --pull-away 0 --let-go off --let-go-gain 0 --reward-scale 0.25 --hebb 51 --relief 0 ",f," < /dev/null 2>&1; echo $?";
    -1 (-1_said); "I"$last said};
  exit max go each enlist ""];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_trace";

blank: .t.blank;
/ one bar from an empty brain: (what came out by each slot; the routes used)
empty: {[]
  prim[`br]: 0i*prim`br; prim[`inc0]: 0i*prim`inc0; prim[`inc1]: 0i*prim`inc1;
  metaBr[`br]: 0i*metaBr`br; sideMetaInp:: 0i*sideMetaInp;}
bar:{[b;s] empty[]; brainBar[b;s]; (prim`out;.trace.within0[TRACE_SHAPE;0;SPEED_TOP;.syn.usageIndices hist first boostSlots b])}

pullsOf: {[idx] p: .trace.pulls[TRACE_SHAPE;idx]; k!p k: (key p) where (key p)<.trace.GONE}      / (without what was let go or went aside, to the speed brain)
/ ---- one unit alone: all of its routes belong to the slot it left by ----
one: {[b] r: bar[b;@[blank;`left;:;.t.lit[b mod 8;0]]]; (where 0<r 0;r 1;pullsOf r 1)} each `int$1+til 300;
left: one where 1=count each one[;0];
/ (about one in five leaves by a cell for the pace: it says how fast, and pulls nothing)
.t.ok["many single units leave as a pull within their bar (",(string count left)," of 300)";90<count left];
.t.ok["one unit alone: one pull, by the slot it left by";all {(x 0)~`long$key x 2} each left];
.t.ok["... and every route it used belongs to it";all {(asc `long$x 1)~asc first value x 2} each left];
.t.eq["a bar in which nothing moved has no pulls";count .trace.pulls[TRACE_SHAPE;`int$()];0];
.t.ok["a unit still inside pulls nothing";all 0={count x 2} each one where 0=count each one[;0]];

/ ---- several units: the pulls are the slots energy left by, and each is a set of routes that lead there ----
busy: {[b] r: bar[b;@[blank;`left`right`whiskers;:;(.t.lit[b mod 8;0];.t.lit[(b+3) mod 8;1];`int$8#b mod 2)]]; (where 0<r 0;r 1;pullsOf r 1)} each `int$301+til 200;
.t.ok["several units: a pull for each slot they left by";all {(x 0)~`long$key x 2} each busy];
.t.ok["every route of a pull was used in the bar";all {all (raze value x 2) in x 1} each busy];
/ followed forwards, one route at a time, every route of a pull reaches its slot, and no other route does
fwd:{[g;idx] to: .trace.leads[g;idx]; st: idx div 8;
  reach: {[to;st;t] {[to;st;s] distinct s,to where st in s}[to;st]/[enlist t]}[to;st] each to; {neg 1+x where x<0} each {x where not null x} each reach}
same:{[x] f: fwd[TRACE_SHAPE;`long$x 1]; p: x 2; all {[f;idx;k;v] (asc v)~asc idx where k in/: f}[f;`long$x 1]'[key p;value p]}
.t.ok["followed forwards instead of back, the same routes";all same each busy];

/ ---- who is hurt ----
flat:{x}
/ a bar with a pull more than 90 degrees off the first one, and the cat sent the first one's way (a late bar: the history
/ holds the last 100)
apart: {any -0.001>cosTurn (key x)-first key x: (wiringAngle key x)!value x};
/ ... and in which the speed brain sent out slow units and fast ones
paces: {[b] lv: (key .trace.pulls[SPEED_TRACE;`long$.trace.within0[SPEED_TRACE;SPEED_TOP;ROWS;.syn.usageIndices hist first boostSlots b]]) mod SPEED_STEPS; $[count lv; ((min lv)<3)&(max lv)>4; 0b]};
b0: last where ({$[2<=count x 2; apart x 2; 0b]} each busy)&@[count[busy]#0b;j;:;paces each `int$301+j: count[busy]-reverse 1+til 90]; r: busy b0; bn: `int$301+b0; i: first boostSlots bn; 
s0: (count .syn.flat prim`syns)#1000i;
/ (what the speed brain learns is its own lesson, below)
speedOnly: 64*COLS*SPEED_TOP; speedOnly: speedOnly+til (count .syn.flat prim`syns)-speedOnly;
judge:{[j] prim[`syns]: s0; recVisible:: HISTORY_SIZE#1b; brainOnJudged .t.judged[bn;`cos`dot`sin!1 1 0f],j; g: @[flat[prim`syns]%flat s0;speedOnly;:;1f]; prim[`syns]: s0; g}
recHeading[i]: `float$first wiringAngle key r 2;
g: judge[`blocked`wall!(1b;first wiringAngle key r 2)]; ps: jPulls[];
off: cosTurn (key ps)-first key ps;
into: distinct raze value ((key ps) where off>0.001)#ps; away: (distinct raze value ps) except into;
/ (a route that led both into the wall and away from it is judged by the balance: below)
only: into except raze value ((key ps) where off<-0.001)#ps;
.t.ok["a wall hurts the pulls that went into it";(0<count only)&all 1f>g only];
.t.ok["... and nothing else, whatever pulled off it included";all 1f=g (til count g) except into];
/ along it or off it: a wall two or more slots (90 degrees) from every pull hurts none
flatWall: first where {all 0.001>cosTurn (key ps)-x} each `float$til 8;
if[not null flatWall; .t.ok["a wall that every pull went along or off hurts nothing";all 1f=judge[`blocked`wall!(1b;`float$flatWall)]]];
recHeading[i]: `float$first key ps;
.t.eq["a world that doesn't say where the wall is: it lies the way the cat was sent";{(all only in x;all x in into)} where 1f>judge[(enlist `blocked)!enlist 1b];11b];
.t.ok["there was something to spare in this bar";0<count (`long$r 1) except into];
/ own: straight at the mouse, the pull that lies along the move is rewarded and one that lies away from it is punished
recHeading[i]: `float$first key ps; g: judge[`cos`sin!1 0f];
.t.ok["a pull straight at the mouse is rewarded, whatever the others did";all 1f<g (first value ps) except raze 1_value ps];
g: judge[`cos`sin!-1 0f];
.t.ok["... and punished when the mouse is behind it";all 1f>g (first value ps) except raze 1_value ps];
/ the side: the mouse two slots (90 degrees) on from the move in angle order, so sin is -1, and the pull that lies there is right
recHeading[i]: -2f+first key ps; g: judge[`cos`sin!0 -1f];
.t.ok["a pull is judged by its own way: right where the move was sideways";all 1f<g (first value ps) except raze 1_value ps];
/ ---- how much a wall hurts, and relief when the pain ends (vision plan V.W1) ----
recHeading[i]: `float$first wiringAngle key r 2; hit: `blocked`wall!(1b;first wiringAngle key r 2);
/ (the weights here are 1,000 before the lesson; .brain.HEBB of it is what the hit's own use would have added)
less:{[how] WALL_PAIN:: how; g: judge hit; WALL_PAIN:: `rows; avg g into};
.t.ok["net pain takes back what the use added, and hurts on top";(less`net)<(less`full)-0.5*.brain.HEBB%1000];
.t.near["... by exactly the use: the rest is the full pain";less`net;(less`full)*1-.brain.HEBB%1000;0.02];
.t.ok["net pain too reaches only what went into the wall";{WALL_PAIN:: `net; g: judge hit; WALL_PAIN:: `rows; all 1f=g (til count g) except into}[]];
/ ---- a route whose energy went both into the wall and away from it is judged by the balance (2026-12-27: it was hurt once, then strengthened four times) ----
/ by hand: three routes; pull 0 went into the wall, pull 1 away from it, pull 2 along it. Route 0 led only into it, 1 only away, 2 to both
jOn: (0 1 2;0 1 2;(101b;011b;111b)); jTraced: enlist ()!(); recPulls[i]: MOVE_DIRS#0i; recPulls[i;0 1 2]: 3 1 9i;
.t.near["a route's lean: -1 only into the wall, 1 only away, between them by the units of each";lean[i;-1 1 0f];-1 1 -0.5;1e-9];
recPulls[i;0 1 2]: 2 2 9i; .t.near["as many each way: no lesson";last lean[i;-1 1 0f];0f;1e-9];
.t.near["... whatever the angle, a pull half off the wall counts half";last lean[i;-1 0.5 0f];-1%3;1e-9];
/ ---- energy that went to say how fast costs as much as a pull at right angles to the mouse (brain-sizes plan S.6c) ----
/ by hand: route 0 led straight at the mouse, 1 sideways, 2 aside, 3 was let go
v: `long$4#r 1; jOn: (v;0 2,.trace.GONE,.trace.ASIDE;(1000b;0100b;0001b;0010b)); jTraced: enlist (0 2f)!v 0 1; recPulls[i]: MOVE_DIRS#1i; recAside[i]: 5i; prim[`syns]: s0; bJudged: bn;
gain:{[how] PULL_CREDIT:: how; PULL_COST:: 0.25; prim[`syns]: s0; system "S 3"; brainOwn[(enlist `mice)!enlist enlist 0f;i]; g: (.syn.flat[prim`syns]%.syn.flat s0) v; prim[`syns]: s0; PULL_CREDIT:: `sum; PULL_COST:: 0n; g};
{[how] g: gain how; .t.ok["--pull-credit ",(string how),": straight at the mouse gains, sideways and aside lose, what was let go is left alone";(g[0]>1)&(1f=g 3)&all g[1 2]<1];
  .t.near["... sideways and aside about as much";log g 1;log g 2;0.25]} each `sum`lean;
/ and in a whole lesson, with what pulls away rewarded too: a route that led mostly into the wall ends weaker
u: `long$2#r 1; both: {[w;a] jOn:: (u;0 1;(11b;01b)); recPulls[i;0 1]:: (w;a); prim[`syns]: s0; c: lean[i;-1 1f]; teach[u;c*?[c<0f;WALL_PUNISH;4i];0b]; g: (.syn.flat[prim`syns]%.syn.flat s0) u; prim[`syns]: s0; g};
.t.ok["a route used by three units into the wall and one away from it ends weaker";1f>last both[3i;1i]];
.t.ok["... and stronger the other way round";1f<last both[1i;3i]];
/ a hit in the bar before, then a free move of the same pulls: those along the wall or off it are strengthened, the others not
relieved:{[n;before] RELIEF:: n; hurtBar:: bn-before; hurtWall:: `float$first key ps; recHeading[i]:: `float$first key ps; g: judge `cos`dot!0n 0n; RELIEF:: 0i; hurtBar:: 0Wi; g};
offIt: distinct raze value ((key ps) where not off>0.001)#ps;
.t.ok["relief: the first free move after a hit strengthens what pulled off the wall";all 1f<relieved[2i;1] offIt];
.t.ok["... and nothing that still pulled into it";all 1f=relieved[2i;1] (til count flat s0) except offIt];
.t.ok["no relief a while after the hit";all 1f=relieved[2i;1+TIME_STRETCH]];
.t.ok["none without the flag";all 1f=relieved[0i;1]];
.t.ok["relief is given once";{RELIEF:: 2i; hurtBar:: bn-1; hurtWall:: `float$first key ps; a: judge `cos`dot!0n 0n; b: judge `cos`dot!0n 0n; RELIEF:: 0i; (any 1f<a)&all 1f=b}[]];
/ ---- several mice in sight: a pull is judged by the one it points to best, and none comes before another ----
recHeading[i]: `float$first key ps; k0: `float$first key ps; alone: (first value ps) except raze 1_value ps;
.t.ok["going for a mouse is right, whichever other mice there are and in whatever order";all {all 1f<judge[`cos`sin`mice!(-1f;0f;x)] alone} each ((k0;4f+k0);(4f+k0;k0);(2f+k0;k0;4f+k0))];
.t.ok["going for none of them is wrong";all 1f>judge[`cos`sin`mice!(1f;0f;(3f+k0;4f+k0))] alone];
/ ---- the speed brain (cat-speed plan §4) ----
sp: `long$raze {.trace.within0[SPEED_TRACE;SPEED_TOP;ROWS;.syn.usageIndices hist x]} i; byPace: .trace.pulls[SPEED_TRACE;sp]; lv: (key byPace) mod SPEED_STEPS;
fast: distinct raze (value byPace) where lv=max lv; slow: distinct raze (value byPace) where lv=min lv;
.t.ok["the speed brain sent out slow units and fast ones in this bar";((min lv)<3)&(max lv)>4];
pg:{[j] prim[`syns]: s0; recVisible:: HISTORY_SIZE#1b; brainOnJudged .t.judged[bn;`cos`dot`sin!1 1 0f],j; g: flat[prim`syns]%flat s0; prim[`syns]: s0; g};
g: pg enlist[`mice]!enlist enlist k0;
.t.ok["towards a mouse: what made it go fast is strengthened";all 1f<g fast except slow];
.t.ok["... and what slowed it is weakened";all 1f>g slow except fast];
g: pg enlist[`mice]!enlist enlist 4f+k0;
.t.ok["away from every mouse: the other way round";(all 1f>g fast except slow)&all 1f<g slow except fast];
g: pg `blocked`wall`mice!(1b;k0;enlist k0);
.t.ok["into a wall: it should have been slower, mouse or not";(all 1f>g fast except slow)&all 1f<g slow except fast];
.t.ok["a pace teaches the way nothing: with no lesson for the way, nothing above the speed brain changes";{MOVE_REWARD:: `off; g: pg enlist[`mice]!enlist enlist k0; MOVE_REWARD:: `on; all 1f=g til first speedOnly}[]];
/ ---- dogs: only the bite teaches (V.B3) ----
.t.ok["bites never take a weight below the floor";{prim[`syns]: s0; do[20; brainOnBitten `t`v`bar!(`bitten;1i;bn)]; g: min flat prim`syns; prim[`syns]: s0; g=.syn.MIN_STRENGTH}[]];
.t.ok["... each once for every bar that used it, as far as its row may learn";{prim[`syns]: s0; h0: hist; u: .syn.usageIndices hist first boostSlots bn; hist:: @[hist;boostSlots bn;:;count[boostSlots bn]#enlist .syn.emptySparseUsage[]];
  hist[3#boostSlots bn]:: 3#enlist .syn.sparseUsage u; brainOnBitten `t`v`bar!(`bitten;1i;bn); w: flat s0; g: flat prim`syns; prim[`syns]: s0; hist:: h0; e: $[DEPTH_ACTIVE; depthER .syn.rowOf[s0;u]; 1f];
  (0<count u)&(g u)~`int$.syn.MIN_STRENGTH|w[u]*CATCH_MULT xexp -3*e}[]];
.t.ok["a bite weakens the routes that led to it";{prim[`syns]: s0; brainOnBitten `t`v`bar!(`bitten;1i;bn); g: flat[prim`syns]%flat s0; prim[`syns]: s0; (any 1f>g)&not any 1f<g}[]];
.t.done[];
