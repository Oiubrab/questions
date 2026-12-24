/ CLI flags of the brain: internal input, tie-breaking, two timescales, the modular brain
/ Run from repo root: q q/tests/test_flags_brain.q

part: "flags_brain";
\l q/tests/flags_common.q

-1 "test_flags_brain";
/ W.1b internal input: recorded, changes the run, adds energy; bad values abort
run "--seed 5 --bars 300 --efference --output-dir ",dir,"intl";
.t.eq["summary records the efference default";sumOf["a";`efference];0b];
.t.eq["summary records --efference";sumOf["intl";`efference];1b];
.t.ok["summary records the mean satiety cell (0 starving .. 4 full)";sumOf["a";`meanSatietyCell] within 0 4];
.t.ok["internal input changes learning vs default";not (wa 0)~(get hsym `$dir,"intl/weights_seed5.bin") 0];
/ --spontaneous was removed (2026-11-03): an old command line must fail loudly, not run without it
.t.ok["--spontaneous (removed) exits non-zero";`failed~@[run;"--seed 5 --bars 1 --spontaneous 0.05 --output-dir ",dir,"sp2";{`failed}]];

/ G.3(c) random tie-break, G.5 mouse step and field size: recorded, change the run, validated
run "--seed 5 --bars 300 --random-tie --output-dir ",dir,"tie";
run "--seed 5 --bars 300 --mouse-step 4 --field-size 140 --output-dir ",dir,"g5";
.t.eq["summary records tie, mouse step and field size defaults";(sumOf["a";`randomTie];sumOf["a";`mouseStep];sumOf["a";`fieldSize]);(0b;2f;100f)];
.t.eq["summary records --random-tie --mouse-step 4 --field-size 140";(sumOf["tie";`randomTie];sumOf["g5";`mouseStep];sumOf["g5";`fieldSize]);(1b;4f;140f)];
.t.ok["--random-tie changes the run";not (logOf "a")~logOf "tie"];
g5: ("IIIII";enlist ",") 0: hsym `$dir,"g5/simulation_log.csv";
.t.ok["--field-size 140: positions stay in the field and use it";(all (raze g5`mouseX`mouseY`catX`catY) within 0 140)&any (raze g5`catX`catY)>100];
.t.ok["--field-size 10 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --field-size 10 --output-dir ",dir,"fs";{`failed}]];

/ G.R5 two-timescale weights: an 11th component (the slow memory) is saved and restored
run "--seed 5 --bars 300 --two-timescale --tau-fast 20 --tau-slow 50 --output-dir ",dir,"tts";
wt: get hsym `$dir,"tts/weights_seed5.bin";
.t.eq["--two-timescale saves 11 components";count wt;11];
.t.eq["slow memory has one value per primary synapse (9 stacked rows)";count wt 10;9*12*64];
.t.eq["summary records two-timescale settings";(sumOf["tts";`twoTimescale];sumOf["tts";`tauFast];sumOf["tts";`tauSlow]);(1b;20f;50f)];
.t.ok["--two-timescale changes learning vs default";not (get hsym `$dir,"a/weights_seed5.bin")~10#wt];
run "--seed 5 --bars 0 --two-timescale --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts2";
.t.ok["11-component round trip reproduces the state, slow memory included";wt~get hsym `$dir,"tts2/weights_seed5.bin"];
run "--seed 5 --bars 0 --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts3";
.t.eq["an 11-component file loads without --two-timescale (memory ignored)";count get hsym `$dir,"tts3/weights_seed5.bin";10];
.t.ok["--tau-slow without --two-timescale exits non-zero";`failed~@[run;"--seed 5 --bars 1 --tau-slow 50 --output-dir ",dir,"ts0";{`failed}]];

/ Modular brain (default since 2026-11-02): sight 3 + touch 3 + central rows, stacked in the weights file
.t.eq["summary records the modular default";(sumOf["a";`architecture];sumOf["a";`centralRows];sumOf["a";`touch];sumOf["a";`metaEntry]);(`modular;3i;1b;`right)];
.t.eq["default weights stack 3+3+3 = 9 rows of 12 cells";count each (wa 0;wa 2;first wa 0);9 9 12];
run "--seed 5 --bars 100 --single-brain --output-dir ",dir,"single";
run "--seed 5 --bars 100 --central-rows 6 --output-dir ",dir,"c6";
.t.eq["--single-brain: one 6-row brain, recorded";(count (get hsym `$dir,"single/weights_seed5.bin") 0;sumOf["single";`architecture];sumOf["single";`touch]);(6;`single;0b)];
.t.eq["--central-rows 6: 12 stacked rows";count (get hsym `$dir,"c6/weights_seed5.bin") 0;12];
run "--seed 5 --bars 400 --world rooms --output-dir ",dir,"touchOn";
run "--seed 5 --bars 400 --world rooms --no-touch --output-dir ",dir,"touchOff";
wOn: (get hsym `$dir,"touchOn/weights_seed5.bin") 0; wOff: (get hsym `$dir,"touchOff/weights_seed5.bin") 0;
.t.ok["touch brain learns when it touches walls (its rows change from --no-touch)";not (3#3_wOn)~3#3_wOff];
.t.eq["--no-touch recorded";sumOf["touchOff";`touch];0b];
run "--seed 5 --bars 200 --meta-entry top --output-dir ",dir,"mtop";
run "--seed 5 --bars 200 --meta-entry none --output-dir ",dir,"mnone";
.t.eq["--meta-entry recorded";(sumOf["mtop";`metaEntry];sumOf["mnone";`metaEntry]);`top`none];
.t.ok["--meta-entry top and none change the run";(not (logOf "a")~logOf "mtop")&not (logOf "a")~logOf "mnone"];
.t.ok["--meta-entry xyz exits non-zero";`failed~@[run;"--seed 5 --bars 1 --meta-entry xyz --output-dir ",dir,"me0";{`failed}]];
.t.ok["--central-rows with --single-brain exits non-zero";`failed~@[run;"--seed 5 --bars 1 --single-brain --central-rows 5 --output-dir ",dir,"me1";{`failed}]];

system "rm -rf ",dir;
.t.done[];
