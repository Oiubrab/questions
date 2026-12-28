/ CLI flags of the brain: two timescales, the modular brain, probes
/ Run from repo root: q q/tests/test_flags_brain.q

part: "flags_brain";
\l q/tests/flags_common.q

-1 "test_flags_brain";
.t.ok["summary records the mean satiety cell (0 starving .. 4 full)";sumOf["a";`meanSatietyCell] within 0 4];
/ the input in which the world named a mouse and a dog for the brain is gone (2026-12-26), and what lived on it: an old command line must fail
{[f] .t.ok[f," (removed) exits non-zero";`failed~@[run;"--seed 5 --bars 1 ",f," --output-dir ",dir,"gone";{`failed}]]} each ("--single-brain";"--eyes 0";"--steer lowest";"--random-tie";"--efference";"--lesion 7:5 --no-learning";"--dog-lesson near";"--meta-entry top");
/ --spontaneous was removed (2026-11-03): an old command line must fail loudly, not run without it
.t.ok["--spontaneous (removed) exits non-zero";`failed~@[run;"--seed 5 --bars 1 --spontaneous 0.05 --output-dir ",dir,"sp2";{`failed}]];

.t.ok["a flag of the world's is refused by a brain without one";`failed~@[run;"--seed 5 --bars 1 --field-size 100 --output-dir ",dir,"fs";{`failed}]];

/ G.R5 two-timescale weights: an 11th component (the slow memory) is saved and restored
run "--seed 5 --bars 300 --two-timescale --tau-fast 20 --tau-slow 50 --output-dir ",dir,"tts";
wt: get hsym `$dir,"tts/weights_seed5.bin";
.t.eq["--two-timescale saves 11 components";count wt;11];
.t.eq["slow memory has one value per primary synapse (20 stacked rows of 100: two eyes, touch, centre, speed)";count wt 10;20*100*64];
.t.eq["summary records two-timescale settings";(sumOf["tts";`twoTimescale];sumOf["tts";`tauFast];sumOf["tts";`tauSlow]);(1b;20f;50f)];
.t.ok["--two-timescale changes learning vs default";not (get hsym `$dir,"a/weights_seed5.bin")~10#wt];
run "--seed 5 --bars 0 --two-timescale --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts2";
.t.ok["11-component round trip reproduces the state, slow memory included";wt~get hsym `$dir,"tts2/weights_seed5.bin"];
run "--seed 5 --bars 0 --load-weights ",dir,"tts/weights_seed5.bin --output-dir ",dir,"tts3";
.t.eq["an 11-component file loads without --two-timescale (memory ignored)";count get hsym `$dir,"tts3/weights_seed5.bin";10];
.t.ok["--tau-slow without --two-timescale exits non-zero";`failed~@[run;"--seed 5 --bars 1 --tau-slow 50 --output-dir ",dir,"ts0";{`failed}]];

/ Modular brain (default since 2026-11-02): sight 3 for each eye + touch 3 + central rows + speed 3, stacked in the weights file
.t.eq["summary records the modular default";(sumOf["a";`architecture];sumOf["a";`centralRows];sumOf["a";`touch];sumOf["a";`metaEntry]);(`modular;5i;1b;`right)];
.t.eq["default weights stack 3+3+3+5+3+3 = 20 rows of 100 cells (a sight brain's width)";count each (wa 0;wa 2;first wa 0);20 20 100];
run "--seed 5 --bars 100 --central-rows 6 --output-dir ",dir,"c6";
.t.eq["--central-rows 6: 21 stacked rows";count (get hsym `$dir,"c6/weights_seed5.bin") 0;21];
run "--senses-from ",.t.ROOMS," --seed 5 --output-dir ",dir,"touchOn";
run "--senses-from ",.t.ROOMS," --seed 5 --no-touch --output-dir ",dir,"touchOff";
wOn: (get hsym `$dir,"touchOn/weights_seed5.bin") 0; wOff: (get hsym `$dir,"touchOff/weights_seed5.bin") 0;
.t.ok["touch brain learns when it touches walls (its rows change from --no-touch)";not (3#6_wOn)~3#6_wOff];
.t.eq["--no-touch recorded";sumOf["touchOff";`touch];0b];
run "--seed 5 --bars 200 --meta-when always --output-dir ",dir,"mright";
run "--seed 5 --bars 200 --meta-when always --meta-entry none --output-dir ",dir,"mnone";
.t.eq["--meta-entry recorded";sumOf["mnone";`metaEntry];`none];
.t.ok["--meta-entry none changes the run";not (logOf "mright")~logOf "mnone"];
.t.ok["--meta-entry xyz exits non-zero";`failed~@[run;"--seed 5 --bars 1 --meta-entry xyz --output-dir ",dir,"me0";{`failed}]];
.t.ok["--central-rows 4: too few rows for the reward brain's 5 outputs, refused";`failed~@[run;"--seed 5 --bars 1 --central-rows 4 --output-dir ",dir,"cr4";{`failed}]];
run "--seed 5 --bars 1 --central-rows 4 --meta-entry none --output-dir ",dir,"cr4n";
.t.eq["... but enough when nothing enters at the side";count (get hsym `$dir,"cr4n/weights_seed5.bin") 0;19];

/ The speed brain (cat-speed plan): unheard, it thinks the same, and only the pace is another
run "--seed 5 --bars 200 --no-learning --speed-brain off --output-dir ",dir,"sb0";
run "--seed 5 --bars 200 --no-learning --output-dir ",dir,"sb1";
cols9: {[d] (`bar`tick`satCell`rate`energy`out`slot`dist`pressure`heading xcol ("IIIIIIIFFF";enlist ",") 0: hsym `$dir,d,"/brain_log.csv")};
.t.eq["--speed-brain off: the same ways, bar for bar";cols9["sb0"]`heading;cols9["sb1"]`heading];
.t.eq["... at pace 1, or not at all";asc distinct cols9["sb0"]`dist;`s#0 1f];
.t.ok["with it every pace is between a quarter and twice, and many differ";(5<count distinct p)&all (p where 0<p: cols9["sb1"]`dist) within 0.25 2];
bad: ("--speed-brain maybe";"--speed-gain -1"); {[b] .t.ok[b," exits non-zero";`failed~@[run;"--seed 5 --bars 1 ",b," --output-dir ",dir,"sbx";{`failed}]]} each bad;

/ I.2 state log, compute times (viewer plan §4.1)
run "--seed 5 --bars 200 --timing-log --output-dir ",dir,"tim";
tl: ("IF";enlist ",") 0: hsym `$dir,"tim/timing_log.csv";
.t.eq["--timing-log: one positive time per bar";(count tl;all 0<tl`micros);(200;1b)];
.t.ok["--timing-log reads the clock only: the run is unchanged";(get hsym `$dir,"tim/weights_seed5.bin")~get hsym `$dir,"a/weights_seed5.bin"];
run "--senses-from ",.t.ROOMS," --seed 5 --bars 300 --log-state --output-dir ",dir,"st";
sl: get hsym `$dir,"st/state_log.bin";
.t.eq["--log-state: one brain state (20 rows x 100) per bar";(count sl`br;count first sl`br);300 2000];
.t.ok["--log-state: whether a mouse was in sight, and since when not";(any sl`visible)&(any 0<sl`sinceSeen)&all 0=(sl`sinceSeen) where sl`visible];

system "rm -rf ",dir;
.t.done[];
