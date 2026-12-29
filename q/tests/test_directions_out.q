/ More ways out of the central brain than 8 (--move-directions; brain-sizes plan S.6b): each output cell pulls its own way, and its routes learn from that way
/ Run from the repo root: q q/tests/test_directions_out.q

\l q/tests/harness.q
/ ---- the whole brain with a way for each output: this file runs itself again as that brain ----
if[count .z.x;
  {system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel";"steer");
  {system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side";"common");
  -1 "@angles ",.j.j moveAngle;
  / energy that leaves by one cell alone
  one: {[k] moveOut:: `int$k=til MOVE_DIRS; prim[`out]: .mod.fold[MOVE_LEN div 8i;moveOut]; bSteer:: -1i; brainAct[1i]`dir} each til MOVE_DIRS;
  -1 "@one ",string all 1e-6>abs one-moveAngle mod 8;
  / a judged move: each output's routes learn by its own way. The mouse lies between two outputs of one eighth
  sen: tapeMsgs where `senses=tapeMsgs@\:`t; bar: 0i; r: ();
  do[60; bar+:1i; takeSenses[bar;sen bar]; jSu:: hist (histIdx-1) mod HISTORY_SIZE; jTraced:: (); ps: jPulls[]; r,: count ps; if[count ps; k: key ps]];
  -1 "@pulls ",string max r; -1 "@ways ",string all k in `float$moveAngle;
  / a route that leads to all five outputs of an eighth learns as much as one that leads to one of them, when all are to learn the same
  jOn:: (64 65 66;til 6;(100b;100b;101b;100b;100b;010b)); prim[`syns]: (count .syn.flat prim`syns)#1000i; DEPTH_ACTIVE:: 0b;
  bJudged:: bar;
  share:{[how] PULL_CREDIT:: how; g: avg {[x] prim[`syns]: (count prim`syns)#1000i; pullLessons 6#4i; log 0.001*prim[`syns] 64 65 66} each til 400;
    (all g>0)&all 0.03>abs -1+g%avg g};
  -1 "@share ",string all share each `sum`lean; prim[`syns]: `home;
  bSteer:: 3i; -1 "@steer ",string {moveOut:: `int$0b,1b,(MOVE_DIRS-2)#0b; brainAct[1i]`dir}[];
  exit 0];
-1 "test_directions_out";
\l q/modules/brain/trinary.q
\l q/modules/brain/directions.q
dir: "results/_test_directions/";
run:{[name;flags] d: dir,name,"/"; .t.run flags," --output-dir ",d; (get hsym `$d,"weights_seed7.bin";read1 hsym `$d,"brain_log.csv")};
f: "--senses-from ",.t.WALLS," --bars 150 --direction-outputs 40 ";
.t.ok["40 ways: another life than with 8";not run["eight";f,"--move-directions 8"]~a: run["all";f,"--move-directions all"]];
.t.ok["... and a way for each output is the default";a~{d: dir,"none/"; system "env q q/programs/cat_mouse.q ",.t.small["--move-directions"],f,"--output-dir ",d," < /dev/null > /dev/null 2>&1"; (get hsym `$d,"weights_seed7.bin";read1 hsym `$d,"brain_log.csv")}[]];
.t.ok["... and the same one under --move-directions 40";a~run["forty";f,"--move-directions 40"]];
.t.ok["a number that doesn't share out is refused";any (system "env sh -c 'q q/programs/cat_mouse.q ",.t.small["--move-directions"],f,"--move-directions 12 --output-dir ",dir,"no/ < /dev/null 2>&1 || true'") like "*must be 8 times*"];
{[rule] said: system "env q q/tests/test_directions_out.q ",.t.small["--move-directions"],"--direction-outputs 40 --move-directions all ",rule," --senses-from ",.t.WALLS," --seed 5 --output-dir ",dir,"in/ < /dev/null 2>&1";
  if[0=count said where said like "@steer*"; -1 -20 sublist said]; ans: (`$1_'first each " " vs/: s)!(1+count each first each " " vs/: s)_'s: said where said like "@*";
  a: .j.k ans`angles; n: rule,": ";
  .t.ok[n,"40 ways, evenly round the circle";(40=count a)&all 1e-6>abs 0.2-1_deltas asc a mod 8];
  .t.ok[n,"the middle of each eighth is where it was";all 1e-6>abs (til 8)-avg each 5 cut a];
  .t.eq[n,"energy that leaves by one cell alone moves the cat that cell's way";ans`one;enlist "1"];
  .t.ok[n,"the trace keeps the outputs' pulls apart, each with its own way";(8<"J"$ans`pulls)&"1"~first ans`ways];
  .t.eq[n,"a route above several outputs of one eighth learns no faster than one above a single output";ans`share;enlist "1"];
  .t.eq[n,"a person's way is taken exactly";"F"$ans`steer;3f]} each ("--card none";"--card all");
system "rm -rf ",dir;
.t.done[];
