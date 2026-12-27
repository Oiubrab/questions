/ Every brain's size is a setting (brain-sizes plan S.13): each one gives a brain of that shape that lives, and a size too small for what enters
/ and leaves is refused in plain words. That today's brain is the same as before is test_golden.q's
/ Run from the repo root: q q/tests/test_sizes.q
part: "sizes"
\l q/tests/flags_common.q
-1 "test_sizes";
ROW: `sightRows`touchRows`touchCols`centralRows`centralCols`speedRows`speedCols`rewardRows`rewardCols;
TODAY: ROW!3 3 12 5 44 3 57 3 5i;
/ what is asked for -> what is different from today's brain then
cases: ("--sight-rows 6";"--touch-rows 5";"--touch-cols 17";"--central-rows 9";"--central-cols 51";"--speed-rows 6";"--speed-cols 70";"--reward-rows 6";"--reward-cols 9";
  "--sight-rows 2 --touch-rows 4 --touch-cols 14 --central-rows 11 --central-cols 60 --speed-rows 5 --speed-cols 90 --reward-rows 4 --reward-cols 7")!
  (enlist[`sightRows]!enlist 6i;enlist[`touchRows]!enlist 5i;enlist[`touchCols]!enlist 17i;enlist[`centralRows]!enlist 9i;enlist[`centralCols]!enlist 51i;enlist[`speedRows]!enlist 6i;
   enlist[`speedCols]!enlist 70i;enlist[`rewardRows]!enlist 6i;`rewardCols`centralRows`speedCols!9 9 61i;ROW!2 4 14 11 60 5 90 4 7i);
/ all lives at once: (what its weights file and its summary say)
names: "c",/:string til count cases;
system raze[{[n;f] "env q q/programs/cat_mouse.q --senses-from ",.t.ROOMS," --bars 150 ",f," --output-dir ",dir,n," > /dev/null 2>&1 < /dev/null & "}'[names;key cases]],"wait";
{[n;f;want] want: TODAY,want; got: @[{x!sumOf[y] each x}[ROW];n;{x}];
  .t.eq[f,": the sizes in the summary";got;want];
  w: get hsym `$dir,n,"/weights_seed34.bin"; rows: sum want `sightRows`sightRows`touchRows`centralRows`speedRows;
  .t.eq["  its brains one below the other, and the reward brain";(count w 0;count w 1;count first w 1);`long$(rows;want`rewardRows;want`rewardCols)];
  l: (("I I I I";enlist ",") 0: hsym `$dir,n,"/brain_log.csv");
  .t.ok["  it moves, and energy leaves it";(150=count l)&0<sum "J"$last each "," vs/: enlist "0,",string sum (l cols l)[2]];
  .t.ok["  it has learned";any 1000<raze raze raze w 0]}'[names;key cases;value cases];

/ refused, with the reason
no: {[f;why] r: system "(env q q/programs/cat_mouse.q --senses-from ",.t.ROOMS," --bars 1 ",f," --output-dir ",dir,"no < /dev/null 2>&1; echo $?)";
  .t.ok[f," is refused, and says why";("1"~first last r)&any r like "*",why,"*"]};
no'[("--sight-rows 1";"--touch-rows 0";"--speed-rows x";"--reward-rows 1";"--touch-cols 11";"--central-cols 43";"--speed-cols 56";"--reward-cols 2";"--reward-cols 9 --central-rows 8";"--reward-cols 9 --sat-edges 1,2,3,4");
  ("least 2";"least 2";"whole number";"least 2";"8 whiskers";"a column for each of the 40 outputs";"a column for each output of the central brain";"starving";"9 outputs";"8 increasing")];

/ the levels between starving and full follow the reward brain's width
\l q/load.q
.t.near["the edges for 5 columns are those that were tested";.brain.edgesFor 5;0.5 2 5 10f;1e-9];
.t.eq["9 columns: 8 edges, rising, from the same lowest to the same highest";(count e;all 0<1_deltas e;`long$1000*(first;last)@\:e: .brain.edgesFor 9);(8;1b;500 10000)];
.t.done[];
