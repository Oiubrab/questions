/ Pain and pleasure (pain plan, Stage B): what the third eye reports, what is felt, and whom a feeling teaches, on scenes whose answer is known
/ Run from repo root: q q/tests/test_feeling.q

\l q/tests/harness.q
if[0=count .z.x;
  no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.WALLS," ",.t.SMALL,"--bars 1 --output-dir results/_test_feeling/no/ ",f," < /dev/null 2>&1; echo $?)"; .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
  no'[("--feeling yes";"--feeling-reach 3";"--feeling told --pain weaken";"--feeling told --feeling-reach 0";"--feeling told --bite-hurts much";"--feeling told --danger-full 0");
    ("off or told";"need --feeling told";"takes its place";"from 1 to 99";"0 or positive";"positive number")];
  go: {[f] said: system "(env q q/tests/test_feeling.q --senses-from ",.t.WALLS," ",.t.SMALL,"--feeling told --output-dir results/_test_feeling/ ",f," < /dev/null 2>&1; echo $?)"; -1 (-1_said); "I"$last said};
  r: go each ("";"--time-stretch 5"); exit max (`int$.t.fails>0i),r];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_feeling, time cut ",(string TIME_STRETCH)," times as fine";

/ a scene: so many green, red and blue units in view, in both eyes together
scene: {[g;r;b] c: (til 2*SIGHT_LEN) mod 3; lit: raze (g;r;b) sublist' where each c=/:1 0 2; .t.blank,`left`right!SIGHT_LEN cut `int$@[(2*SIGHT_LEN)#0;lit;:;1]};
fresh: {[] looks:: (); danger:: 0n; hurtSince:: 0f; feelings:: `float$(); feelLog:: (); histIdx:: 0i; hist:: .syn.initSparseHist HISTORY_SIZE};
.t.eq["the third eye: red, green, blue, touch, all round";thirdEye @[scene[7;3;5];`whiskers;:;1 0 0 1 0 0 0 0i];3 7 5 2f];
.t.eq["... a wall that stopped the cat is felt fully, as by touch";last thirdEye scene[0;0;0],enlist[`blocked]!enlist 2i;2f];
/ green grows by 2 units each 0.1 s, however finely time is cut
fresh[]; g: {(growth thirdEye scene[2*x div TIME_STRETCH;0;0]) 1} each til 10*TIME_STRETCH;
.t.eq["growth over 0.3 s, of a thing that grows by 2 every 0.1 s";last g;2f*GROWTH_BARS];
.t.eq["... and nothing is said to grow in the first look";first g;0f];

/ ---- a trip into danger and back: every bar uses a route of its own ----
real: asc raze SYNC_NET`groups; route: {64*real x};
teach0: teach; taught: (); teach: {[idx;c;rows] taught,: enlist (first idx;first c); teach0[idx;c;rows]};
/ ds: green in view, hurts: what hurt after each bar. Gives the calls each bar's route got
live: {[ds;hurts] fresh[]; taught:: (); prim[`syns]:: START;
  {[d;h;b] bNow:: b; brainFeel[b;scene[d;0;0]]; hist[histIdx]:: .syn.sparseUsage enlist route b; histIdx:: (histIdx+1i) mod HISTORY_SIZE; hurtSince+: h}'[ds;hurts;`int$1+til count ds];
  0f^((taught[;0])!taught[;1]) route 1+til count ds}
START: (count .syn.flat prim`syns)#100000i;
n: TIME_STRETCH*FEEL_REACH; still: n+2; trip: (still#0),(2*til 12),(still#24),(reverse 2*til 12),(2*still)#0; none: (count trip)#0f;
c: live[trip;none]; felt: feelLog[;2]; change: log (.syn.flat[prim`syns] route 1+til count trip)%100000;
.t.near["into danger and out again: all that is felt adds up to nothing";sum felt;0f;1e-9];
.t.near["... and all that it teaches, too";sum c;0f;1e-6];
up: still+til 11; down: (2*still)+13+til 9;
.t.ok["going in weakens what was used, getting out strengthens it";(all 0f>change up)&all 0f<change down];
.t.ok["no change teaches nothing";all 0f=change til still-n];
k: still+20; bitten: live[trip;@[none;k;:;BITE_HURTS]];
.t.near["a bite is pain on top: the whole trip then sums to it";sum feelLog[;2];neg BITE_HURTS;1e-9];
.t.eq["... it reaches the moves up to the one that was bitten, --feeling-reach of them, and no other";where 1e-9<abs bitten-c;asc k-til n];
.t.near["... each in full";(bitten-c) k-til n;n#neg FEEL_GAIN*BITE_HURTS;1e-6];
fresh[]; {brainFeel[`int$1+x;scene[24+10*x;0;0]]} each til 3; .t.ok["danger has a most: more than --danger-full is no worse";all 0f=feelLog[;2]];
/ ---- the events ----
hurtSince: 0f; s0: .syn.flat prim`syns; brainOnBitten `t`v`bar!(`bitten;1i;bNow); .t.ok["a bite is felt, and its old rule is silent";(hurtSince=BITE_HURTS)&s0~.syn.flat prim`syns];
noLearning: 1b; c: live[trip;none]; .t.ok["a brain that doesn't learn feels, and learns nothing";(0=count taught)&0<count feelLog];
.t.done[];
