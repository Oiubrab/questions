/ What a hurt teaches (pain plan, Stage A): weakening and scrambling, and who gets the blame, on made-up routes whose answer is known
/ Run from repo root: q q/tests/test_pain.q

\l q/tests/harness.q
/ the brain's parts read their flags from the command line, so the test runs itself again
if[0=count .z.x;
  no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.WALLS," ",.t.SMALL,"--bars 1 --output-dir results/_test_pain/ ",f," < /dev/null 2>&1; echo $?)"; .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
  no'[("--pain hurt";"--pain-reach 20";"--pain weaken --pain-reach 101";"--pain weaken --pain-strength 0";"--pain weaken --pain-blame dog";"--pain weaken --pain-blame whole";"--pain weaken --pain-blame unusual --pain-usual 1");
    ("today, none, weaken or scramble";"need --pain weaken";"from 1 to 100";"positive number";"all, unusual or whole";"needs --pain scramble";"at least 2")];
  said: system "(env q q/tests/test_pain.q --senses-from ",.t.WALLS," ",.t.SMALL,"--pain weaken --pain-blame unusual --output-dir results/_test_pain/ < /dev/null 2>&1; echo $?)";
  -1 (-1_said); exit max (.t.fails>0i;"I"$last said)];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_pain";

/ a life of 1,200 bars that uses made-up routes, each at a place of its own. ways: bar -> the routes it used
real: asc raze SYNC_NET`groups; route: {[i;out] out+64*real i};
A: route[0;0]; B: route[20;1]; C: route[40;2]; D: route[60;3]        / every bar; only the last 10; every other bar; only long ago
live:{[bars;routes] histIdx:: 0i; usualSum:: 0f*usualSum; usualAll:: 0f; usualNow:: 1f; hist:: .syn.initSparseHist HISTORY_SIZE;
  {[routes;b] bNow:: b; hist[histIdx]:: .syn.sparseUsage u: routes b; usualBar u; histIdx:: (histIdx+1i) mod HISTORY_SIZE}[routes] each `int$1+til bars;}
usual: {[b] (enlist A),$[b>1190;enlist B;()],$[0=b mod 2;enlist C;()],$[b<900;enlist D;()]}
live[1200;usual]; blame: {[how] PAIN_BLAME:: how; r: blameOf 1200i; {0f^x y}[(r 0)!r 1] each A,B,C,D};
.t.eq["all: every use in the last 30 bars counts, and no other";blame `all;30 10 15 0f];
u: blame `unusual;
.t.ok["unusual: a route used all day has under a tenth of the blame of one used only before the hurt (",(.Q.s1 u),")";(u[0]<0.1*u 1)&u[1]>9];
.t.ok["... and so has one used every other bar all day";u[2]<0.1*u 1];
.t.eq["... and one that wasn't used has none";u 3;0f];
PAIN_REACH: 5i; .t.eq["--pain-reach 5";blame `all;5 5 3f,0f]; PAIN_REACH: 30i;
PAIN_BLAME: `all; .t.ok["a hurt heard late: the bars up to the one that hurt";30 5f~{(x[0]!x 1) A,B} blameOf 1195i];
live[60;{[b] enlist A}]; PAIN_BLAME: `unusual; .t.ok["what a newborn has always done isn't unusual";all 1e-6>last blameOf 60i];
s: USUAL_MOST; live[1200;usual]; a: blame `unusual; USUAL_MOST: 1.5; live[1200;usual]; b: blame `unusual; USUAL_MOST: s;
.t.ok["starting the numbers again, smaller, changes nothing";all 1e-9>abs a-b];

/ ---- what it does to the weights ----
n: count .syn.flat prim`syns; er: depthER; s0: n#50000i; ways8: {[r] (8*r div 8)+til 8};
after: {[pain;how;w] PAIN:: pain; PAIN_BLAME:: how; prim[`syns]: w; brainOnBitten `t`v`bar!(`bitten;1i;1200i); .syn.flat prim`syns}
live[1200;usual]; e: {depthER .syn.rowOf[s0;x]};
g: after[`weaken;`all;s0];
.t.eq["weaken: each use takes away what a meal gives one";g A,B,C;`int$50000*(1%CATCH_MULT) xexp 30 10 15f*e A,B,C];
.t.eq["... and nothing else changes";(til n) except where g=s0;asc `long$A,B,C];
.t.ok["... never below the floor";all .syn.MIN_STRENGTH=after[`weaken;`all;n#.syn.MIN_STRENGTH]];
g: after[`scramble;`all;s0]; f: (1%CATCH_MULT) xexp 30 10 15f*e A,B,C;
.t.ok["scramble: a strong route loses as much, but for a part of a newborn's strength";all (g[A,B,C]-50000*f) within' (`long$.syn.MIN_STRENGTH*1-f),'1+.syn.MAX_INIT*1-f];
.t.eq["... and so do the 7 other ways on from there, and nothing else";asc where not g=s0;asc `long$raze ways8 each A,B,C];
g: after[`scramble;`all;n#.syn.MIN_STRENGTH];
.t.ok["... weak ways rise towards a newborn's";(all .syn.MIN_STRENGTH<=g)&(.syn.MIN_STRENGTH<avg g ways8 A)&.syn.MAX_INIT>=max g];
PAIN_STRENGTH: 0.5; g: after[`scramble;`whole;s0]; PAIN_STRENGTH: 1f; rr: raze (64*real)+\:til 64;
.t.ok["whole: every way of every brain, by about a tenth";(asc[`long$rr]~where not g=s0)&all (g rr) within `int$50000*0.9 0.906];
g: after[`today;`all;s0]; .t.eq["today: the last 20 bars, as before";g A,B,C;`int$50000*(1%CATCH_MULT) xexp 20 10 10f*e A,B,C];
.t.eq["none: a bite teaches nothing";after[`none;`all;s0];s0];
noLearning: 1b; .t.eq["a brain that doesn't learn isn't hurt";after[`weaken;`all;s0];s0];
.t.done[];
