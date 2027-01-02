/ Every brain's size is a setting (brain-sizes plan S.13): each one gives a brain of that shape that lives, and a size too small for what enters
/ and leaves is refused in plain words. That today's brain is the same as before is test_golden.q's
/ Run from the repo root: q q/tests/test_sizes.q
part: "sizes"
\l q/tests/flags_common.q
-1 "test_sizes";
ROW: `sightRows`sightCols`touchRows`touchCols`centralRows`centralCols`speedRows`speedCols`paceCells`directionRows`directionCols`directionOutputs`rewardRows`rewardCols`whiskers`touchOutputs`rewardInputs`rewardOutputs`centralOutputs`speedOutputs;
TODAY: ROW!3 100 3 12 5 44 3 25 1 3 36 32 3 5 8 8 5 5 40 25i;
/ whiskers come with the senses: the recording again, with each list of them twice over
TWICE: dir,"twice.tape"; system "(sed 's/\"whiskers\":\\[\\([0-9,]*\\)\\]/\"whiskers\":[\\1,\\1]/' ",.t.ROOMS," > ",TWICE,")";
/ what is asked for, and what is different from today's brain then
cases: (
  ("--sight-rows 6";enlist[`sightRows]!enlist 6i);
  ("--sight-cols 120";enlist[`sightCols]!enlist 120i);
  ("--touch-rows 5";enlist[`touchRows]!enlist 5i);
  ("--touch-cols 17";enlist[`touchCols]!enlist 17i);
  ("--central-rows 9";enlist[`centralRows]!enlist 9i);
  ("--central-cols 51";enlist[`centralCols]!enlist 51i);
  ("--speed-rows 6";enlist[`speedRows]!enlist 6i);
  ("--speed-cols 70";`speedCols`speedOutputs!70 70i);
  ("--reward-rows 6";enlist[`rewardRows]!enlist 6i);
  ("--reward-cols 9 --central-rows 9";`rewardCols`rewardInputs`rewardOutputs`centralRows`speedCols`speedOutputs!9 9 9 9 29 29i);
  ("--pace-cells 2";`paceCells`speedCols`speedOutputs`directionCols`directionOutputs!2 33 33 28 24i);
  ("--direction-rows 5";enlist[`directionRows]!enlist 5i);
  ("--direction-outputs 64";`directionCols`directionOutputs!68 64i);
  ("--direction-outputs 16";enlist[`directionOutputs]!enlist 16i);
  ("--direction-cols 50";enlist[`directionCols]!enlist 50i);
  ("--sight-rows 2 --sight-cols 111 --touch-rows 4 --touch-cols 14 --central-rows 11 --central-cols 60 --speed-rows 5 --speed-cols 90 --pace-cells 3 --direction-rows 4 --direction-cols 40 --direction-outputs 24 --reward-rows 4 --reward-cols 7";
    ROW!2 111 4 14 11 60 5 90 3 4 40 24 4 7 8 8 7 7 40 90i);
  / how many enter and leave: more out than in, and fewer
  ("--touch-outputs 16";`touchOutputs`touchCols`centralCols`centralOutputs`directionCols`directionOutputs!16 20 52 48 44 40i);
  ("--central-outputs 80";`centralOutputs`centralCols`directionCols`directionOutputs!80 84 76 72i);
  ("--central-outputs 24";`centralOutputs`directionCols`directionOutputs!24 20 16i);
  ("--output-brains series --central-outputs 24";`centralOutputs`paceCells`directionRows`directionCols`directionOutputs`speedCols`speedOutputs!24 3 0 0 0 41 41i);
  ("--reward-inputs 9";`rewardInputs`rewardCols`speedCols`speedOutputs!9 9 29 29i);
  ("--reward-outputs 8 --central-rows 8";`rewardOutputs`rewardCols`centralRows!8 8 8i);
  ("--reward-outputs 2 --central-rows 2";`rewardOutputs`centralRows!2 2i);
  ("--speed-outputs 16";enlist[`speedOutputs]!enlist 16i);
  ("--whiskers 16";`whiskers`touchCols`speedCols`speedOutputs!16 20 33 33i));
tapeOf: {[f] $[f like "*--whiskers*"; TWICE; .t.ROOMS]}
/ all lives at once: (what its weights file and its summary say)
names: "c",/:string til count cases;
system raze[{[n;f] "env q q/programs/cat_mouse.q --senses-from ",tapeOf[f]," --bars 150 ",.t.small[f],f," --output-dir ",dir,n," > /dev/null 2>&1 < /dev/null & "}'[names;cases[;0]]],"wait";
{[n;f;want] want: TODAY,want; got: @[{x!sumOf[y] each x}[ROW];n;{x}];
  .t.eq[f,": the sizes in the summary";got;want];
  w: get hsym `$dir,n,"/weights_seed34.bin"; rows: sum want `sightRows`sightRows`touchRows`centralRows`directionRows`speedRows;
  .t.eq["  its brains one below the other, and the reward brain";(count w 0;count w 1;count first w 1);`long$(rows;want`rewardRows;want`rewardCols)];
  l: (("I I I I";enlist ",") 0: hsym `$dir,n,"/brain_log.csv");
  .t.ok["  it moves, and energy leaves it";(150=count l)&0<sum "J"$last each "," vs/: enlist "0,",string sum (l cols l)[2]];
  .t.ok["  it has learned";any 1000<raze raze raze w 0]}'[names;cases[;0];cases[;1]];

/ today's brain, with nothing said of it, and the same with 5 rows (the user, 2026-12-28): a column for each output of each sense, an output for each cone
{[f;rows] system "env q q/programs/cat_mouse.q --senses-from ",.t.ROOMS," --bars 2 ",f," --output-dir ",dir,"own > /dev/null 2>&1 < /dev/null";
  .t.eq["the default brain, ",f;{x!sumOf[y] each x}[`sightRows`sightCols`receptors`eyeOutputs`coneColumns`pullBaseline`centralRows`centralCols`centralOutputs;"own"];`sightRows`sightCols`receptors`eyeOutputs`coneColumns`pullBaseline`centralRows`centralCols`centralOutputs!(3i;388i;16i;96i;4i;1b;rows;204i;200i)]}'[("";"--central-rows 5");100 5i];

/ refused, with the reason
no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.ROOMS," --bars 1 ",.t.small[f],f," --output-dir ",dir,"no < /dev/null 2>&1; echo $?)";
  .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
no'[("--sight-rows 1";"--sight-cols 99";"--touch-rows 0";"--speed-rows x";"--reward-rows 1";"--touch-cols 11";"--central-cols 43";"--speed-cols 24";"--pace-cells 5";"--direction-rows 1";"--direction-outputs 12";"--direction-cols 35";"--output-brains series --direction-rows 3";"--reward-cols 2";"--reward-cols 9 --central-rows 8";"--reward-cols 9 --sat-edges 1,2,3,4";
    "--touch-outputs 12";"--central-outputs 30";"--central-outputs 8";"--reward-inputs 2";"--reward-outputs 1";"--reward-cols 5 --reward-inputs 9";"--speed-outputs 7";"--speed-outputs 26";"--whiskers 16");
  ("least 2";"96 cells of its eye";"least 2";"whole number";"least 2";"8 whiskers";"a column for each of the 40 outputs";"a column for each output of the central brain";"at least one";"least 2";"8 or a multiple";"a column for each cell";"own";"starving";"9 outputs";"8 increasing";
   "8 or a multiple";"8 or a multiple";"at least one";"starving";"how strongly";"at least 9";"8 paces";"at most 25";"recorded with 8")];

/ the levels between starving and full follow the reward brain's width
\l q/load.q
.t.near["the edges for 5 columns are those that were tested";.brain.edgesFor 5;0.5 2 5 10f;1e-9];
.t.eq["9 columns: 8 edges, rising, from the same lowest to the same highest";(count e;all 0<1_deltas e;`long$1000*(first;last)@\:e: .brain.edgesFor 9);(8;1b;500 10000)];
/ ---- many small maps in the central brain (--central-maps; cell-network plan §1) ----
wired:{[flags] f: dir,"maps",(string count flags),".q"; system "mkdir -p ",dir;
  (hsym `$f) 0: ("{system \"l q/modules/brain/\",x,\".q\"} each (\"trinary\";\"directions\";\"synapses\";\"modular\";\"scaling\";\"brain\";\"brain_engine\";\"wire\";\"watch\";\"together\";\"signal\";\"card\";\"trace\";\"home\";\"feel\";\"steer\");";
    "{system \"l q/programs/cat_mouse/\",x,\".q\"} each (\"config\";\"params\");";
    "way: (CENTRAL_LEN#CENTRAL_OUTS)!CENTRAL_EIGHTH; seen: raze {(til count x) div count[x] div 8} each ENTRY; c: raze ENTRY;";
    "-1 \"CHECK \",raze string (CENTRAL_LEN=count distinct CENTRAL_OUTS;(count c)=count distinct c;all seen=way c;8>max {min abs y-where x=way} ./: (til 8) cross c;all (count each group CENTRAL_EIGHTH WAY_LEN _til CENTRAL_LEN)=PACE_CELLS); exit 0");
  first r where (r: system "env q ",f," --seed 1 ",flags," < /dev/null 2>&1") like "CHECK*"};
.t.eq["many maps, the big brain: every cell its own, under its own direction, and an output for every direction less than 8 cells from every entrance";wired["--central-maps many --central-rows 5"] 6 7 8 9 10;"11111"];
.t.eq["... and the small one";wired["--central-maps many --central-rows 5 --receptors 16 --cone-columns 1"] 6 7 8 9 10;"11111"];
.t.done[];
