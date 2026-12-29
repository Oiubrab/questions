/ The default run: cat_mouse.q hands its command line to the Godot world (viewer plan G2.6; godot_run.q)
/ The world's own tests are in godot/tests/ (scripts/godot/run_tests.sh). Needs Godot (GODOT names it if it isn't in the PATH).
/ Run from repo root: q q/tests/test_godot_run.q

\l q/tests/harness.q
-1 "test_godot_run";
dir: "results/_test_godot_run/";
out:{[env;flags] system "(env ",env," q q/programs/cat_mouse.q ",flags," < /dev/null 2>&1; echo \"exit $?\")"}

/ the translation: echo stands in for Godot, so that only the command is made
turned:{[flags] l: out["GODOT=echo";flags]; l: first l where l like "The Godot world: *"; last " -- " vs l}
.t.eq["bars become ticks of the same length of time, 5 a bar";turned "--seed 3 --bars 500 --output-dir x/";"'--seed' '3' '--run-for' '2500' '--out-dir' 'x/' '--speed' '1' '--bites-to-die' '0'"];
.t.eq["and follow the tick rate";turned "--seed 3 --bars 500 --output-dir x/ --tick-rate 10";"'--seed' '3' '--run-for' '500' '--out-dir' 'x/' '--tick-rate' '10' '--speed' '1' '--bites-to-die' '0'"];
.t.eq["the world's flags become its settings, in seconds; the rest go to the brain";
  turned "--seed 3 --bars 10 --output-dir x/ --world rooms --blink 20:30 --policy reactive --see-through --hebb 250 --no-touch";
  "'--seed' '3' '--run-for' '50' '--out-dir' 'x/' '--world' 'rooms' '--blink' '2:3' '--controller' 'reactive' '--see-through' '--brain-flags' '--hebb 250 --no-touch' '--speed' '0' '--bites-to-die' '0'"];
.t.eq["a brain's size is the game's to hand on, by the same name; its receptors belong to the eyes";turned "--seed 3 --bars 10 --output-dir x/ --central-rows 9 --receptors 48 --eye-outputs 48 --lockstep";
  "'--seed' '3' '--run-for' '50' '--out-dir' 'x/' '--central-rows' '9' '--eye-receptors' '48' '--eye-outputs' '48' '--lockstep' '--speed' '0' '--bites-to-die' '0'"];
.t.eq["a schedule sets the length";turned "--seed 3 --output-dir x/ --relearn-schedule A:100,FLEE:50";"'--seed' '3' '--out-dir' 'x/' '--relearn' 'A:10,FLEE:5' '--run-for' '750' '--speed' '1' '--bites-to-die' '0'"];
.t.ok["in a test the cat dies only when asked to";(turned "--seed 3 --bars 10 --bites-to-die 5 --output-dir x/") like "*--bites-to-die' '5'*"];
.t.eq["so does one of conditions";turned "--seed 3 --output-dir x/ --conditions b0m1d0:100,b6m3d1w1:50";"'--seed' '3' '--out-dir' 'x/' '--conditions' 'b0m1d0:10,b6m3d1w1:5' '--run-for' '750' '--speed' '1' '--bites-to-die' '0'"];
.t.ok["without --bars: 20,000";(turned "--seed 3") like "*'--run-for' '100000'*"];

speedOf:{[flags] w: " " vs turned flags; w 1+w?"'--speed'"}
.t.eq["speed: 1 in real time, as given, or as fast as it goes when nothing waits";speedOf each ("--seed 3";"--seed 3 --speed 2";"--seed 3 --lockstep";"--seed 3 --lockstep false";"--seed 3 --policy random");("'1'";"'2'";"'0'";"'1'";"'0'")];
fails:{[flags] not "exit 0"~last out["";flags]}
.t.ok["flags of the removed q world are refused, with what to use instead";(fails "--walled-world") & any out["";"--internal-world --bars 10"] like "*--lockstep*"];
.t.ok["a bad number of bars is refused";fails "--bars x"];
l: out["";"--bars 10 --hebbb 3 --output-dir ",dir,"bad"];
.t.ok["a misspelt flag is refused, by the brain";(not "exit 0"~last l) & any (l like "*Unknown flag*")&l like "*--hebbb*"];

l: out["";"--seed 3 --bars 100 --lockstep --speed 0 --world pillars --output-dir ",dir,"run/s3"];
.t.eq["a real run ends well";last l;"exit 0"];
have: key hsym `$dir,"run/s3";
.t.ok["and leaves the logs the analysis programs read";all (`$("simulation_log.csv";"world_log.csv";"summary.csv";"epoch_summary.csv";"timing.csv";"weights_seed3.bin")) in have];
/ the analysis programs read runs of different grain side by side: here 10 moves a second, one a bar
.t.eq["a run at the old grain ends well";last out["";"--seed 3 --bars 100 --lockstep --tick-rate 10 --even-steps false --mouse-moves jumps --world pillars --output-dir ",dir,"inner/s3"];"exit 0"];
reads:{[prog] l: system "(env q q/programs/analysis/",prog," ",dir,"inner ",dir,"run < /dev/null 2>&1; echo \"exit $?\")"; ("exit 0"~last l) & all {any x like "*",y,"*"}[l] each ("inner";"run")}
.t.ok["world_report, compare and target_report read runs of two grains together";all reads each ("world_report.q";"compare.q";"target_report.q")];
/ a bar is 0.1 s in every report, however finely the game cuts it: this run's 500 ticks are 100 bars
\l q/modules/analysis/arms.q
.t.eq["a run logs 5 rows a bar, one at the old grain 1";.arm.stretch[;"s3"] each dir,/:("run";"inner");5 1i];
caught: sum ((@[18#" ";13;:;"B"];enlist ",") 0: hsym `$dir,"run/s3/world_ticks.csv")`caught;
/ a program's figure for the run: the row that starts with its name, under the heading `col`
figure:{[prog;col]
  l: system "(env q q/programs/analysis/",prog," ",dir,"run < /dev/null 2>&1)";
  h: first where l like "*",col,"*"; r: h+first where (h _ l) like "run*";
  i: first (l h) ss col; {(x?" ")#x} i _ l r}   / read below the heading: a blank cell must not shift the count
.t.eq["catches per 1,000 bars, in compare and target_report";"F"$figure'[("compare.q";"target_report.q");("per1kBars";"catches1k")];2#10f*caught];
.t.done[];
