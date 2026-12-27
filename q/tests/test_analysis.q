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
.t.near["it says how often the cat moved, at any pace";under[r 1;"moveRateVisible";"open"];moved;0.01];
sm: {[a;s] f: hsym `$D,a,"/s",s,"/summary.csv"; "F"$("," vs last l) (`$"," vs first l: read0 f)?`catchTimeMed}
gap: {t: exec tick from ticks[x;y] where caught; $[count t; `float$med t-0,-1_t; 0n]}
.t.eq["the median time between catches is that of the gaps alone";sm["open"] each enlist each "12";gap["open"] each enlist each "12"];
r: says["decode";enlist "rooms"];
.t.eq["decode ends well";r 0;0i];
.t.ok["it finds bars with a mouse in sight, and says how well they read";0<first {x[;2]} "F"$words each enlist first (r 1) where (r 1) like "0 *"];
{[p] .t.eq[p," ends well";first says[p;("open";"rooms")];0i]} each ("compare";"target_report");
{[p] .t.eq[p," refuses a brain it can't read";first says[p;enlist "open"];1i]} each ("policy_ceiling";"structure");
.t.ok["a run leaves no empty file";not any 0=hcount each hsym `$(D,"open/s1/"),/:string key hsym `$D,"open/s1"];
system "rm -rf ",D;
.t.done[];
