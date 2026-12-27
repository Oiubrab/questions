/ What each sense does to the cat, worked out from the weights (analysis/pull_map.q), is what the brain's own neurons do with it: single units are sent
/ through the real brain thousands of times, and leave by each way as often as the map says. And the two settings the map led to (brain-sizes plan, Stage F)
/ Run from the repo root: q q/tests/test_pull_map.q
\l q/tests/harness.q
SMALL_FLAGS: "--external-world --seed 5 --receptors 16 --central-rows 5 "
/ this file runs itself again as a brain
if[count .z.x;
  {system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"steer");
  {system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
  / the baseline: three mice; what a pull is worth is less by what a random one is
  -1 "@base ",.j.j {[ways] avg best[ways;ROUND]} each (enlist 1.3;0 4f;0 2 4 6f);
  -1 "@cols ",.j.j `int$(IN_COLS 0;OUTS 0);
  / one unit by one cell, N times, each time in an empty brain
  .brain.hebbEnabled: 0b; N: 3000;
  way: {[s;k] br: (COLS*ROWS)#0i; c: (COLS*SENSE_TOPS s)+(IN_COLS s) k; r: .home.think[(@[br;c;:;1i];@[br;c;:;7i];br);STEPS_PER_BAR;0b;`long$()]; o: COLS cut r 5;
    (.mod.fold[MOVE_LEN div 8i;MOVE_LEN#o WAY_BRAIN]),(sum o PACE_BRAIN;r 8)};
  {[s;k] -1 "@way ",.j.j (s;k),sum way'[N#s;N#k]}'[0 1 2;(0;50;3)];
  exit 0];
-1 "test_pull_map"; dir: "results/_test_pull_map/"; system "mkdir -p ",dir;
brain: {[f] s: system "env q q/tests/test_pull_map.q ",f," --output-dir ",dir," < /dev/null 2>&1"; if[not any s like "@way*"; -1 -15 sublist s]; {x where x like "@*"} s};
mapOf: {[f;n] system "env q q/programs/analysis/pull_map.q ",dir,n,".csv ",f," --output-dir ",dir," < /dev/null > ",dir,n,".txt 2>&1"; ("SII",13#"F";enlist ",") 0: hsym `$dir,n,".csv"};
both: {[what;f;n] said: brain f; m: mapOf[f;n]; per: exec count i from m where sense=`left;
  {[what;m;per;l] a: .j.k 5_l; c: `long$2#a; got: (2_a)%3000; want: value (`d0`d1`d2`d3`d4`d5`d6`d7`pace`gone)#m c[1]+per*c 0;
    .t.ok[what,": units from sense ",(string c 0),", cell ",(string c 1)," leave as the map says";all 0.035>abs got-want]}[what;m;per] each said where said like "@way*";
  .t.near[what,": every way in has a chance of 1 in all";exec (d0+d1+d2+d3+d4+d5+d6+d7+pace+gone+stays) from m;(count m)#1f;1e-6];
  said};
s: both["a newborn";SMALL_FLAGS;"a"];
b: .j.k 6_first s where s like "@base*";
.t.near["a random pull is worth nothing with one mouse, 2/pi with two on opposite sides, and more with four all round";b;0 0.6366 0.9003;0.002];
c: .j.k 6_first s where s like "@cols*"; .t.eq["cones side by side; an output under the middle of each receptor, a way to let go under its first cone";(`long$8#c 0;`long$(3#c 1),3#16_c 1);(2+til 8;5 11 17 2 8 14)];
s: both["an output for every cone, two columns each";SMALL_FLAGS,"--cone-columns 2 --eye-outputs 96 ";"b"];
c: .j.k 6_first s where s like "@cols*"; .t.eq["... each cone above its own output, and beside that its own way to let go";(`long$4#c 0;`long$(4#c 1),4#96_c 1);(3 5 7 9;3 5 7 9 2 4 6 8)];
no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.ROOMS," --bars 1 ",.t.SMALL,f," --output-dir ",dir,"no < /dev/null 2>&1; echo $?)"; .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
no'[("--eye-outputs 96";"--eye-outputs 24";"--cone-columns 0";"--pull-baseline 1");("cone-columns 2";"as many for each receptor";"at least 1";"on or off")];
system "rm -rf ",dir;
.t.done[];
