/ The brain with two whole eyes (vision plan V.B1): what they report enters, and what its lessons do: pulls that earn their keep,
/ pulls away from a wall, and energy let go
/ Run from repo root: q q/tests/test_eyes.q

\l q/tests/harness.q
\l q/modules/brain/trinary.q
\l q/modules/brain/wire.q
/ a tape of two eyes seeing scattered things: the brain takes its shape from it. Then the test runs itself again, as a brain
n: 96;
look: {[k] `int$(n?1f)<0.12}
senses: {[t] `t`v`tick`visible`whiskers`blocked`satiety`goal`dist`left`right!(`senses;1i;t;1b;8#0i;-1i;1f;1f;20f;look 0;look 1)}
if[0=count .z.x;
  system "mkdir -p results/_test_eyes"; system "S 3";
  (hsym `$"results/_test_eyes/two.tape") 0: (enlist .j.j `t`v`seed`flags!("tape";1;5;"")),{.wire.encode senses `int$x} each 1+til 3;
  said: system "env q q/tests/test_eyes.q ",.t.SMALL,"--senses-from results/_test_eyes/two.tape --seed 4 --output-dir results/_test_eyes/ --let-go on --pull-cost 0.25 --pull-away 4 --let-go-gain 4 < /dev/null 2>&1; echo $?";
  -1 (-1_said); exit "I"$last said];
{system "l q/modules/brain/",x,".q"} each ("directions";"synapses";"modular";"scaling";"brain";"brain_engine";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_eyes";

.t.eq["the brain takes its eyes from what they send";(EYES;RECEPTORS;SIGHT_LEN);2 16 96i];
s: senses 1i; brainBar[1i;s];
.t.ok["every unit, the stomach's one included, is inside, came out, was let go or found no room";(1+sum raze[s`left],raze s`right)=(sum raze prim`br)+(sum speedOut)+($[OWN_OUTPUTS; sum prim`out; 0])+unitsLost+unitsGone];
.t.eq["what was let go is kept for the bar's lesson";recGone first boostSlots 1i;unitsGone];
b: 1i; do[60; b+:1i; brainBar[b;senses b]];

/ bars with energy that pulled two ways, and some that was let go. Weights all alike, so that what a lesson did can be read off
i: first boostSlots b; jSu:: hist i;
s0: (count .syn.flat prim`syns)#1000i;
judge:{[j] prim[`syns]: s0; brainOnJudged .t.judged[b;j]; prim[`syns]%s0};
ps: jPulls[]; gone: jGone;
.t.ok["there are pulls, and routes that led to letting go";(2<=count ps)&0<count gone];
.t.ok["letting go is no pull";all (key ps) in `long$til 8];
/ one pull alone, by the routes that only it used
only:{[k] ps[k] except raze (enlist k)_ps};
k: first (key ps) where 0<count each only each key ps; recHeading[i]: `float$k; recForce[i]: 2i;
.t.ok["a pull straight at the mouse is strengthened";all 1f<judge[`cos`sin!1 0f] only k];
.t.ok["one at a right angle to it doesn't earn its keep";all 1f>judge[`cos`sin!0 1f] only k];
w: judge[`cos`sin!0 1f] only k; .t.ok["and one away from it loses more";(avg judge[`cos`sin!-1 0f] only k)<avg w];
pure: gone except raze value ps;
.t.ok["a whole move: what was let go was let go rightly";all 1f=judge[`cos`sin!1 0f] pure];
recForce[i]: 0i; recGone[i]: 2i; a: avg judge[()!()] pure;
.t.ok["nothing came out with the mouse in sight: letting go is weakened";1f>a];
recGone[i]: 30i; .t.ok["the blame is shared: far less when much was let go";(1f>c)&a<c: avg judge[()!()] pure];
recVisible[i]: 0b; .t.ok["with the mouse hidden, letting go isn't judged";all 1f=judge[()!()] pure]; recVisible[i]: 1b; recForce[i]: 2i;
/ a wall opposite to a pull: it pulled away
g: judge[`blocked`wall!(1b;`float$(k+4) mod 8)] only k;
.t.ok["in a move that a wall stopped, what pulled away from it is strengthened";all 1f<g];
.t.ok["and what pulled into it is weakened";all 1f>judge[`blocked`wall!(1b;`float$k)] only k];

/ an eye that adapts (--eye-adapt): a view full of one thing isn't louder than any other
EYE_ADAPT: 2i; eye: {[a;b] raze RECEPTORS#'(enlist a),enlist b};
wall: raze RECEPTORS#enlist 0 0 0 0 0 2i; mouse: @[SIGHT_LEN#0i;6*5;:;2i];
.t.eq["a wall all round sends no more than the limit";distinct {sum adaptEye[x;wall]} each til 50;enlist 2i];
w: (sum {adaptEye[x;wall]} each til 1600) where 0<wall;
.t.ok["and each of its receptors has its turn, as often as the others";(0<min w)&1.1>(max w)%min w];
.t.eq["a mouse in front of it is seen as clearly as without it";{adaptEye[x;wall+mouse]6*5} each til 20;20#2i];
.t.eq["what is under the limit is sent as it is";adaptEye[3;mouse];mouse];
r: {SIGHT_LEN?0 0 1 2i} each til 50; a: {adaptEye[x;r x]} each til 50;
.t.ok["no cone ever sends more than it sees, or anything it doesn't";all raze (a<=r)&a>=0i];
.t.eq["each kind of cone by itself";{sum 6 cut x} each a;{2i&sum 6 cut x} each r];
.t.eq["and that is what enters the brain";[brainSense @[senses 61i;`left`right;:;(wall;wall)]; {sum prim[`br;SENSE_TOPS x] IN_COLS x} each til EYES];2 2i];
.t.done[];
