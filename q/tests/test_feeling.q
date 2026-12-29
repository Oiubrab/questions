/ Pain and pleasure (pain plan, Stage B): what the third eye and the touch beside it report, what is felt, and whom a feeling teaches, on scenes whose answer is known
/ Run from repo root: q q/tests/test_feeling.q

\l q/tests/harness.q
if[0=count .z.x;
  no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.WALLS," ",.t.SMALL,"--bars 1 --output-dir results/_test_feeling/no/ ",f," < /dev/null 2>&1; echo $?)"; .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
  no'[("--feeling yes";"--feeling-reach 3";"--feeling told --pain weaken";"--feeling told --feeling-reach 0";"--feeling told --bite-hurts much";"--feeling told --danger-range 0";"--feeling told --feeling-brain maybe";"--feeling told --feeling-brain on --feeling-blame way");
    ("off, learned or told";"need --feeling learned";"takes its place";"from 1 to 99";"0 or positive";"positive number";"on or off";"leaves alone")];
  go: {[f] said: system "(env q q/tests/test_feeling.q --senses-from ",.t.WALLS," ",.t.SMALL,"--feeling told --output-dir results/_test_feeling/ ",f," < /dev/null 2>&1; echo $?)"; -1 (-1_said); "I"$last said};
  r: go each ("";"--time-stretch 5";"--feeling-brain on"); exit max (`int$.t.fails>0i),r];
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
-1 "test_feeling, time cut ",(string TIME_STRETCH)," times as fine";

/ how far off what can hurt is, for so much danger
away: {[d] enlist[`gap]!enlist DANGER_RANGE*1f-d}
/ ---- its own brain (--feeling-brain on) ----
if[FEEL_BRAIN;
  south: .t.blank,`left`right!2#enlist `int$@[(RECEPTORS*6)#0;raze (6*3 4)+\:4;:;2];       / green, looking wide, over the two receptors around the south
  .t.eq["its eye tells the side and the colour";eyeRound south;@[24#0i;8+2;:;8i]];
  roundInput eyeRound .t.blank; inp: roundInput eyeRound south;
  .t.eq["what comes in is how much more there is than usual, two units at most";inp;@[24#0i;8+2;:;2i]];
  .t.eq["... and nothing once that is usual";last {[x] roundInput eyeRound x} each (3*TIME_STRETCH*FEEL_USUAL)#enlist south;24#0i];
  fear: 0f; feelThink inp; .t.eq["it is silent when nothing is near";sum feelOut;0];
  fear: 1f; feelThink inp; .t.eq["all energy that came in leaves again";`long$(sum feelOut;sum raze feelBr`br);2 0];
  aim: {[] o: FEEL_COLS#0; do[200; feelThink inp; o+: feelOut]; sum[o*cosTurn FEEL_WAYS-6]%sum o};       / 1: all of it north, -1: all of it south
  was: aim[]; w0: .syn.flat prim`syns;
  do[300; feelThink inp; w: .dirs.heading[`float$feelOut;FEEL_WAYS]; if[not null w; feelTeach[2f*cosTurn w-6;feelLed w]]];
  now: aim[]; .t.ok["danger in the south, and north pays: it learns to pull the other way (aim ",(.Q.f[2] was)," before, ",(.Q.f[2] now)," after)";(was<0.2)&now>0.5];
  .t.ok["... and the big brain isn't touched";w0~.syn.flat prim`syns];
  / a teacher's key instead of a feeling: whatever the brain would have done, its routes are marked by the way of the key
  do[60; feelThink inp; feelMark feelLed 2f]; then: aim[];
  .t.ok["a teacher that goes south in the same danger turns it round (aim ",(.Q.f[2] now)," before, ",(.Q.f[2] then)," after)";then<now-0.5];
  .t.done[]];

/ a scene: so many green, red and blue units in view, in both eyes together
scene: {[g;r;b] c: (til 2*SIGHT_LEN) mod 3; lit: raze (g;r;b) sublist' where each c=/:1 0 2; .t.blank,`left`right!SIGHT_LEN cut `int$@[(2*SIGHT_LEN)#0;lit;:;1]};
fresh: {[] looks:: (); danger:: 0n; hurtSince:: 0f; ache:: 0f; feelings:: `float$(); feelLog:: (); histIdx:: 0i; hist:: .syn.initSparseHist HISTORY_SIZE};
touching: @[scene[7;3;5];`whiskers;:;1 0 0 1 0 0 0 0i];
.t.eq["the third eye: red, green, blue, all round, and nothing of touch";thirdEye each (scene[7;3;5];touching);2#enlist 3 7 5f];
.t.eq["touch: how much the whiskers feel, and nothing of sight";feltTouch each (touching;scene[7;3;5]);2 0f];
.t.eq["... a wall that stopped the cat is felt fully";feltTouch scene[0;0;0],enlist[`blocked]!enlist 2i;2f];
.t.eq["danger, told: none from --danger-range off or with nothing there, all of it at touching";toldDanger each {enlist[`gap]!enlist x} each DANGER_RANGE*0n 3 1 0.5 0;0 0 0 0.5 1f];
/ green grows by 2 units each 0.1 s, however finely time is cut
fresh[]; g: {(growth thirdEye scene[2*x div TIME_STRETCH;0;0]) 1} each til 10*TIME_STRETCH;
.t.eq["growth over 0.3 s, of a thing that grows by 2 every 0.1 s";last g;2f*GROWTH_BARS];
.t.eq["... and nothing is said to grow in the first look";first g;0f];

/ ---- a trip into danger and back: every bar uses a route of its own ----
real: asc raze SYNC_NET`groups; route: {64*real x};
teach0: teach; taught: (); teach: {[idx;c;rows] taught,: enlist (first idx;first c); teach0[idx;c;rows]};
/ ds: danger, hurts: what hurt after each bar. Gives the calls each bar's route got
live: {[ds;hurts] fresh[]; taught:: (); prim[`syns]:: START;
  {[d;h;b] bNow:: b; brainFeel[b;scene[0;0;0],away d]; hist[histIdx]:: .syn.sparseUsage enlist route b; histIdx:: (histIdx+1i) mod HISTORY_SIZE; hurtSince+: h}'[ds;hurts;`int$1+til count ds];
  0f^((taught[;0])!taught[;1]) route 1+til count ds}
FEEL_BLAME: `all;       / (first the feeling itself, each move taught whole; whom it teaches: below)
START: (count .syn.flat prim`syns)#100000i;
n: TIME_STRETCH*FEEL_REACH; still: n+2; trip: ((still#0),(2*til 12),(still#24),(reverse 2*til 12),(2*still)#0)%24; none: (count trip)#0f;
c: live[trip;none]; felt: feelLog[;3]; change: log (.syn.flat[prim`syns] route 1+til count trip)%100000;
.t.near["into danger and out again: all that is felt adds up to nothing";sum felt;0f;1e-9];
.t.near["... and all that it teaches, too";sum c;0f;1e-6];
up: still+til 11; down: (2*still)+13+til 9;
.t.ok["going in weakens what was used, getting out strengthens it";(all 0f>change up)&all 0f<change down];
.t.ok["no change teaches nothing";all 0f=change til still-n];
k: still+20; bitten: live[trip;@[none;k;:;BITE_HURTS]];
lasts: `long$TIME_STRETCH*ACHE_FADES*BITE_HURTS;
.t.near["a bite hurts, and once it has stopped aching all that was felt adds up to nothing again";(sum feelLog[;3];min feelLog[;2]);0 0f;1e-9];
.t.ok["... the moves that led to it are weakened";all -1e-9>(bitten-c) k-til n-1];
.t.ok["... those that followed, while it eased, are strengthened, and no other";(all 1e-9<(bitten-c) k+1+til lasts-1)&all 1e-9>abs (bitten-c) (til count trip) except k+(neg n)+til 1+n+lasts];
push: live[long#0f;@[(long: still+7*n)#0f;at: still+til 4*n;:;HIT_HURTS]];
.t.near["pushing on against a wall is no news: only the first push hurts";feelLog[;3] at+1;(neg HIT_HURTS),(-1+4*n)#0f;1e-9];
.t.ok["... so it teaches the moves that led there, and those that got away";(all 0f>push at[0]-til n-1)&(all 0f=push at[1]+til -1+3*n)&0f<push last[at]+1];
fresh[]; {brainFeel[`int$1+x;scene[8*x;x;0],away 0f]} each til 4; .t.ok["what is seen makes no feeling while nothing dangerous comes nearer";all 0f=feelLog[;3]];
/ ---- whom it teaches: route 5 pulled the way the cat went, 6 against it, 7 square to it; danger came nearer ----
FEEL_BLAME: `way; fresh[]; prim[`syns]: START; w: route 5 6 7;
{[w;b] bNow:: `int$b; brainFeel[bNow;scene[0;0;0],away 0f|1f&(b-3)%n]; hist[histIdx]:: .syn.sparseUsage w; recBig[histIdx]: (w;1 -1 0f); histIdx:: (histIdx+1i) mod HISTORY_SIZE}[w] each 1+til 3+2*n;
change: log (.syn.flat[prim`syns] w)%100000;
.t.ok["pain weakens what took the cat there, strengthens what pulled against it, and leaves the rest";(change[0]<0f)&(change[1]>0f)&change[2]=0f];
FEEL_BLAME: `all;
/ ---- the events ----
hurtSince: 0f; s0: .syn.flat prim`syns; brainOnBitten `t`v`bar!(`bitten;1i;bNow); .t.ok["a bite is felt, and its old rule is silent";(hurtSince=BITE_HURTS)&s0~.syn.flat prim`syns];
noLearning: 1b; c: live[trip;none]; .t.ok["a brain that doesn't learn feels, and learns nothing";(0=count taught)&0<count feelLog];
.t.done[];
