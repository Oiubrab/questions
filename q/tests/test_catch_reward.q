/ One reward for a catch (credit-trace plan §2c): a meal strengthens every route used on the hunt that led to it
/ Run from repo root: q q/tests/test_catch_reward.q

\l q/tests/harness.q
/ the brain's parts read their flags from the command line, so the test runs itself again with some
if[0=count .z.x;
  said: system "env q q/tests/test_catch_reward.q ",.t.SMALL,"--senses-from ",.t.OPEN," --output-dir results/_test_catch/ --depth-scaling off --reward-scale 0.25 < /dev/null 2>&1; echo $?";
  -1 (-1_said); exit "I"$last said];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_catch_reward";

/ a hunt made by hand: bar k used the routes R k; the meal comes at bar b with the reward brain's outputs (reach; strength)
flat:{x}
s0: (count .syn.flat prim`syns)#1000i;
gain:{[R;b;reach;strength]
  prim[`syns]: s0; hunt:: `int$R; huntAt:: bNow:: `int$count R; histIdx:: `int$(count R) mod HISTORY_SIZE;
  i: first boostSlots `int$b; recReach[i]: `int$reach; recMag[i]: `int$strength;
  brainFeast `int$b; g: flat[prim`syns]%1000f; g}
one: CATCH_MULT; close:{[a;b] all 0.002>abs a-b}

R: enlist each 10*1+til 9;      / nine bars, a route each
g: gain[R;9;2;1];
.t.ok["the whole hunt: every bar's route gains the same, the first as the last";close[g raze R;one]];
.t.eq["and nothing else changes";sum g<>1f;9i];
.t.eq["then a new hunt begins";count hunt;0];
.t.eq["the reward brain's first output sets the reach: a third, two thirds, all";{sum 1f<gain[R;9;x;1]} each 0 1 2;3 6 9i];
.t.ok["a third is the last third";all 1f<gain[R;9;0;1] raze -3#R];
.t.ok["its second output sets the strength";close[gain[R;9;2;2] raze R;one*one]];
/ stillness, circling energy, moves away: only being used counts, so a bar with several routes or none is like any other
S: (10 20;`int$();20 30;enlist 40);
g: gain[S;4;2;1];
.t.ok["a bar in which nothing moved costs nothing, one with several routes strengthens them all";close[g 10 30 40;one]];
.t.ok["a route used twice gains twice";close[g 20;one*one]];
g: gain[(3*HUNT_USES)#enlist enlist 77;3*HUNT_USES;2;1];
.t.ok["a route used all through a long hunt gains at most as if used ",(string HUNT_USES)," times";close[g 77;one xexp HUNT_USES]|g[77]<=one xexp HUNT_USES];
.t.ok["... and it does gain that much";g[77]>0.99*one xexp HUNT_USES];
/ a catch heard late: the bars after it belong to the next hunt
g: gain[R;6;2;1];
.t.ok["a catch heard 3 bars late: the 6 bars up to it gain";close[g raze 6#R;one]];
.t.ok["the 3 after it don't";all 1f=g raze -3#R];
.t.eq["they begin the next hunt";hunt;`int$-3#R];

/ a catch heard so late that the history no longer holds its bar: it was eaten, and there is nothing left to credit (until 2026-12-27: an error)
prim[`syns]: s0; hunt: (n: HISTORY_SIZE+20)#enlist enlist 77i; huntAt: bNow: `int$n; brainFeast 5i; g: flat[prim`syns]%1000f;
.t.ok["a catch heard after its bar has left the history changes nothing";all 1f=g];
.t.eq["... and the next hunt begins after it";count hunt;HISTORY_SIZE+15];

/ the brain as it lives: no catch, no gain, however many there were before
blank: .t.blank,`visible`satiety!(1b;5f);
prim[`syns]: s0; hunt:: (); histIdx:: 0i; catchTs[til 5]: 0i; catchCount:: 5i;
.watch.on: 1b; .watch.lessons: ();
brainBar[;blank] each `int$1+til 12;
.t.ok["five catches in the last 200 bars and none now: nothing is strengthened";not any (first each .watch.lessons) in `strategic`catch];
.t.eq["the hunt holds the routes of all 12 bars";(count hunt;huntAt);(12;12i)];
.t.eq["the same as the history's";last hunt;.syn.usageIndices hist 11];
.watch.lessons: ();
brainHear `t`v`bar!(`ate;1i;12i);
.t.eq["a catch is one lesson";first each .watch.lessons;enlist `catch];
hunt: enlist 1 2i; huntAt: bNow; noLearning: 1b; before: .syn.flat prim`syns; brainFeast bNow;
.t.ok["without learning nothing changes";before~.syn.flat prim`syns];
/ counting in blocks: over a long hunt that also loses its oldest bars, and meals of any reach heard on time or late, as counting one by one
noLearning: 0b; hunt: (); huntSums: (`long$())!(); huntNow: 0i*huntNow; huntNew: (); max0: HUNT_MAX; HUNT_MAX: 500; most: 0;
ok: {[b] hunt,: enlist `int$neg[rand 40]?300; huntAt:: b; if[HUNT_MAX<count hunt; hunt:: 1_hunt]; huntSum b; most:: most|count huntSums;
  $[0<b mod 7; 1b; [late: rand 5&count hunt; led: neg[late]_hunt; far: 1+rand count led; u: count each group raze neg[far]#led; c: huntUses[led;b-late;far]; (sum[u]=sum c)&all u=c key u]]} each `int$1+til 1500;
.t.ok["a hunt's routes counted in blocks are the same as one by one (1,500 bars, 214 meals)";all ok]; .t.ok["(blocks were used, and old ones let go)";most within 5 9]; HUNT_MAX: max0;
system "rm -rf results/_test_catch";
.t.done[];
