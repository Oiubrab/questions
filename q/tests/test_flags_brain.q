/ CLI flags of the brain: internal input, tie-breaking, two timescales, the modular brain, probes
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

/ G.3(c) random tie-break: recorded, changes the run
run "--seed 5 --bars 300 --random-tie --output-dir ",dir,"tie";
.t.eq["summary records --random-tie, off by default";(sumOf["a";`randomTie];sumOf["tie";`randomTie]);01b];
.t.ok["--random-tie changes the run";not logOf["a"]~200#logOf "tie"];
.t.ok["a flag of the world's is refused by a brain without one";`failed~@[run;"--seed 5 --bars 1 --field-size 100 --output-dir ",dir,"fs";{`failed}]];

/ G.R5 two-timescale weights: an 11th component (the slow memory) is saved and restored
run "--seed 5 --bars 300 --two-timescale --tau-fast 20 --tau-slow 50 --output-dir ",dir,"tts";
wt: get hsym `$dir,"tts/weights_seed5.bin";
.t.eq["--two-timescale saves 11 components";count wt;11];
.t.eq["slow memory has one value per primary synapse (11 stacked rows of 20)";count wt 10;11*20*64];
.t.eq["summary records two-timescale settings";(sumOf["tts";`twoTimescale];sumOf["tts";`tauFast];sumOf["tts";`tauSlow]);(1b;20f;50f)];
.t.ok["--two-timescale changes learning vs default";not (get hsym `$dir,"a/weights_seed5.bin")~10#wt];
run "--seed 5 --bars 0 --two-timescale --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts2";
.t.ok["11-component round trip reproduces the state, slow memory included";wt~get hsym `$dir,"tts2/weights_seed5.bin"];
run "--seed 5 --bars 0 --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts3";
.t.eq["an 11-component file loads without --two-timescale (memory ignored)";count get hsym `$dir,"tts3/weights_seed5.bin";10];
.t.ok["--tau-slow without --two-timescale exits non-zero";`failed~@[run;"--seed 5 --bars 1 --tau-slow 50 --output-dir ",dir,"ts0";{`failed}]];

/ Modular brain (default since 2026-11-02): sight 3 + touch 3 + central rows, stacked in the weights file
.t.eq["summary records the modular default";(sumOf["a";`architecture];sumOf["a";`centralRows];sumOf["a";`touch];sumOf["a";`metaEntry]);(`modular;5i;1b;`right)];
.t.eq["default weights stack 3+3+5 = 11 rows of 20 cells (the central brain's width)";count each (wa 0;wa 2;first wa 0);11 11 20];
run "--seed 5 --bars 100 --single-brain --output-dir ",dir,"single";
run "--seed 5 --bars 100 --central-rows 6 --output-dir ",dir,"c6";
.t.eq["--single-brain: one 6-row brain, recorded";(count (get hsym `$dir,"single/weights_seed5.bin") 0;sumOf["single";`architecture];sumOf["single";`touch]);(6;`single;0b)];
.t.eq["--central-rows 6: 12 stacked rows";count (get hsym `$dir,"c6/weights_seed5.bin") 0;12];
run "--senses-from ",.t.ROOMS," --seed 5 --output-dir ",dir,"touchOn";
run "--senses-from ",.t.ROOMS," --seed 5 --no-touch --output-dir ",dir,"touchOff";
wOn: (get hsym `$dir,"touchOn/weights_seed5.bin") 0; wOff: (get hsym `$dir,"touchOff/weights_seed5.bin") 0;
.t.ok["touch brain learns when it touches walls (its rows change from --no-touch)";not (3#3_wOn)~3#3_wOff];
.t.eq["--no-touch recorded";sumOf["touchOff";`touch];0b];
run "--seed 5 --bars 200 --meta-when always --output-dir ",dir,"mright";
run "--seed 5 --bars 200 --meta-when always --meta-entry top --output-dir ",dir,"mtop";
run "--seed 5 --bars 200 --meta-when always --meta-entry none --output-dir ",dir,"mnone";
.t.eq["--meta-entry recorded";(sumOf["mtop";`metaEntry];sumOf["mnone";`metaEntry]);`top`none];
.t.ok["--meta-entry top and none change the run";(not (logOf "mright")~logOf "mtop")&not (logOf "mright")~logOf "mnone"];
.t.ok["--meta-entry xyz exits non-zero";`failed~@[run;"--seed 5 --bars 1 --meta-entry xyz --output-dir ",dir,"me0";{`failed}]];
.t.ok["--central-rows 4: too few rows for the reward brain's 5 outputs, refused";`failed~@[run;"--seed 5 --bars 1 --central-rows 4 --output-dir ",dir,"cr4";{`failed}]];
run "--seed 5 --bars 1 --central-rows 4 --meta-entry none --output-dir ",dir,"cr4n";
.t.eq["... but enough when nothing enters at the side";count (get hsym `$dir,"cr4n/weights_seed5.bin") 0;10];
.t.eq["--meta-entry top: 16 sense cells and 5 for the reward brain make it 21 wide";count first (get hsym `$dir,"mtop/weights_seed5.bin") 0;21];
.t.ok["--central-rows with --single-brain exits non-zero";`failed~@[run;"--seed 5 --bars 1 --single-brain --central-rows 5 --output-dir ",dir,"me1";{`failed}]];

/ I.2 state log, I.4 lesions, compute times (viewer plan §4.1)
run "--seed 5 --bars 200 --timing-log --output-dir ",dir,"tim";
tl: ("IF";enlist ",") 0: hsym `$dir,"tim/timing_log.csv";
.t.eq["--timing-log: one positive time per bar";(count tl;all 0<tl`micros);(200;1b)];
.t.ok["--timing-log reads the clock only: the run is unchanged";(get hsym `$dir,"tim/weights_seed5.bin")~get hsym `$dir,"a/weights_seed5.bin"];
run "--senses-from ",.t.ROOMS," --seed 5 --bars 300 --log-state --output-dir ",dir,"st";
sl: get hsym `$dir,"st/state_log.bin";
.t.eq["--log-state: one brain state (11 rows x 20) per bar";(count sl`br;count first sl`br);300 220];
seen: 1b in/: (1+til 300)#\:sl`visible;
.t.ok["--log-state: last-seen slice is held through hidden bars (there are some)";(any h)&all (sl[`lastSeen] where h: seen & not sl`visible) within 0 7];
run "--seed 5 --bars 50 --no-learning --lesion 7:5 --load-weights ",dir,"a/weights_seed5.bin --output-dir ",dir,"les";
wl: (get hsym `$dir,"les/weights_seed5.bin") 0;
.t.eq["--lesion 7:5: every route into the cell is zero";{[w;d] w[7-.dirs.dr d;5-.dirs.dc d;;d]}[wl] each 1 6;2#enlist 8#0i];
.t.ok["--lesion 7:5: routes into the cell from the brain above (sight/touch) are untouched";all 0<raze wl[5;4 5 6;;]];
.t.ok["--lesion without --no-learning exits non-zero";`failed~@[run;"--seed 5 --bars 1 --lesion 7:5 --output-dir ",dir,"les0";{`failed}]];

system "rm -rf ",dir;
.t.done[];
