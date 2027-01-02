/ The analysis programs on runs of today's brain. Each reads the columns and shapes that a run leaves, so a change to the brain or the
/ game can break one without an error: on 2026-12-27 one said that a hunting cat stood still, and two printed zeros or nothing
/ Run from repo root: q q/tests/test_analysis.q
\l q/tests/harness.q
-1 "test_analysis";
D: "results/_test_analysis/"
system "rm -rf ",D
/ two cats among walls and two in the open, side by side: (arm; seed; flags)
jobs: ("rooms";"open") cross "12"
start:{[a;s] d: D,a,"/s",s; "mkdir -p ",d,"; env q q/programs/cat_mouse.q --seed ",s," --bars 300 --lockstep --tick-rate 10 --log-state ",$[a~"rooms";"--world rooms";""]," --output-dir ",d,"/ < /dev/null > ",d,"/stdout.txt 2>&1 & "}
system raze[{start[-1_x;enlist last x]} each jobs],"wait";
says:{[p;arms] r: system "(env q q/programs/analysis/",p,".q ",(" " sv D,/:arms)," < /dev/null 2>&1; echo $?)"; ("I"$last r;-1_r)}
/ the number under heading h in the table row that starts with arm a
words:{[l] (" " vs @[l;where l="|";:;" "]) except enlist ""}
under:{[ls;h;a] i: first where ls like "*",h,"*"; r: first where (i<til count ls)&ls like a,"*"; w: words ls r; "F"$w (words ls i)?h}
ticks:{[a;s] f: hsym `$D,a,"/s",s,"/world_ticks.csv"; h: `$"," vs first read0 f; ((`tick`dist`caught`vision!"IFBI") h;enlist ",") 0: f}

r: says["world_report";("open";"rooms")];
.t.eq["world_report ends well";r 0;0i];
moved: avg {avg 0f<(ticks["open";x])`dist} each enlist each "12";
.t.near["it says how often the cat stood still, at any pace";under[r 1;"still";"open"];100*1-moved;0.01];
/ the measures themselves (.tally), in q and in Python, on a cat among walls with two dogs
\l q/modules/analysis/tally.q
g: D,"dogs/s1"; system "mkdir -p ",g,"; env q q/programs/cat_mouse.q --seed 5 --bars 300 --lockstep --tick-rate 10 --conditions b6m3d2:300 ",.t.SMALL," --output-dir ",g,"/ < /dev/null > ",g,"/stdout.txt 2>&1";
k: .tally.of[1] .tally.read g; y: " " vs first system "python3 scripts/experiments/tally.py ",g;
.t.eq["q and Python measure the same things";`$y 2*til 5;key k];
.t.near["... and find the same";"F"$y 1+2*til 5;value k;0.001];
.t.ok["... with a dog near often enough to tell";0<sum (.tally.read g)`near];
sg: {[f] h: `$"," vs first f; h!"," vs last f} read0 hsym `$g,"/summary.csv"; ds: .tally.read g;
.t.eq["... as does the run's own summary";"J"$sg `catches`bites`walls`still`dogNear`dogAway;"j"$sum each ds `caught`bitten`blocked`still`near`away];
sm: {[a;s] f: hsym `$D,a,"/s",s,"/summary.csv"; "F"$("," vs last l) (`$"," vs first l: read0 f)?`catchTimeMed}
gap: {t: exec tick from ticks[x;y] where caught; $[count t; `float$med t-0,-1_t; 0n]}
.t.eq["the median time between catches is that of the gaps alone";sm["open"] each enlist each "12";gap["open"] each enlist each "12"];
r: says["decode";enlist "rooms"];
.t.eq["decode ends well";r 0;0i];
.t.ok["it finds bars with a mouse in sight, and says how well they read";0<first {x[;2]} "F"$words each enlist first (r 1) where (r 1) like "0 *"];
{[p] .t.eq[p," ends well";first says[p;("open";"rooms")];0i]} each enlist "compare";
{[p] .t.eq[p," refuses a brain it can't read";first says[p;enlist "open"];1i]} each enlist "structure";
/ who gets the blame for a bite: the recorded life is lived again to the same brain, and its bites are counted
B: "--senses-from ",.t.WALLS," ",.t.SMALL; b: {system "(env q q/programs/",x," < /dev/null 2>&1; echo $?)"}
r: b "analysis/blame.q ",D,"blame.csv ",B,"--pain weaken --pain-blame unusual --output-dir ",D,"blame/"; b "cat_mouse.q ",B,"--output-dir ",D,"lived/";
.t.eq["blame ends well";last r;enlist "0"];
.t.ok["... and only looks: the brain ends the same as without it";(get hsym `$D,"blame/weights_seed7.bin")~get hsym `$D,"lived/weights_seed7.bin"];
bl: ("ISFFFFF";enlist ",") 0: hsym `$D,"blame.csv";
.t.eq["... two rows for each bite on the recording";count bl;2*sum (read0 hsym `$.t.WALLS) like "*\"bitten\"*"];
.t.ok["... shares are shares, and nothing but the dog's light is part of the dog's light";all exec (dog within 0 1.000001)&(only<=dog+1e-9)&eyes within 0 1 from bl];
.t.eq["... and its report ends well";last b "analysis/blame.q report ",D,"blame.csv";enlist "0"];
/ how long since a crossing was last used, in every brain: all routes of every bar are kept, and the life is the same as without
L: "--senses-from ",.t.WALLS," --bars 60 "; b "cat_mouse.q ",L,"--output-dir ",D,"use/s7/ --log-use 60 --log-use-of all"; b "cat_mouse.q ",L,"--output-dir ",D,"plain/";
.t.ok["--log-use-of all only looks";(~/) get each hsym each `$D,/:("use/s7";"plain"),\:"/weights_seed7.bin"];
u: get hsym `$D,"use/s7/use_all.bin"; .t.eq["... it keeps a bar's routes for each bar";count u`used;60];
.t.ok["... in rows that belong to a brain";all (raze u`used) within 0,-1+64*u[`cols]*last u`tops];
r: says["use_gaps";enlist "use"]; .t.eq["use_gaps ends well";r 0;0i]; .t.ok["... with a row for each brain";all {[l;n] any l like "*",n,"*"}[r 1] each string u`names];
/ what each route is taught: kept for as many lessons as asked, and the life is the same as without
b "cat_mouse.q ",L,"--output-dir ",D,"les/s7/ --log-lessons 20"; .t.ok["--log-lessons only looks";(~/) get each hsym each `$D,/:("les/s7";"plain"),\:"/weights_seed7.bin"];
u: get hsym `$D,"les/s7/lessons.bin"; .t.ok["... and keeps at most so many lessons, one number for each route";(count[u`bar] within 1 20)&(count each u`routes)~count each u`calls];
r: system "(env q q/programs/analysis/lessons.q ",D,"les 1 60 2 < /dev/null 2>&1; echo $?)"; .t.eq["lessons ends well";last r;enlist "0"];
/ bites, catches, walls and stillness by quarter of life: the four quarters make the whole life
r: says["pain_report";("open";"rooms")]; .t.eq["pain_report ends well";r 0;0i];
q4: {[w] "F"$-4#words first l where (l: (r 1) where (r 1) like w,"*") like "*open*"} each ("catches";"still"); whole: {[f] avg {[f;s] 1000*avg f ticks["open";s]}[f] each enlist each "12"} each ({x`caught};{0f=x`dist});
.t.ok["... and counts what the world logged";all 0.06>abs whole-avg each q4];
.t.ok["a run leaves no empty file";not any 0=hcount each hsym `$(D,"open/s1/"),/:string key hsym `$D,"open/s1"];
system "rm -rf ",D;
.t.done[];
