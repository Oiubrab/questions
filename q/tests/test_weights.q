/ Weight persistence and CLI behaviour (runs the simulation as a subprocess)
/ save -> --load-weights -> save (0 bars) must reproduce the saved state exactly.
/ Run from repo root: q q/tests/test_weights.q

part: "weights";
\l q/tests/flags_common.q

-1 "test_weights";
run "--seed 5 --bars 0 --load-weights ",dir,"a/weights_seed5.bin --output-dir ",dir,"b";
run "--seed 5 --bars 200 --no-learning --output-dir ",dir,"frozen";
wb: get hsym `$dir,"b/weights_seed5.bin";
wf: get hsym `$dir,"frozen/weights_seed5.bin";
.t.eq["weights file has 10 components";count wa;10];
.t.ok["round trip reproduces saved state";wa~wb];
.t.ok["no-learning preserves primary synapses";(wi 0)~(wf 0)];
.t.ok["no-learning preserves meta synapses";(wi 1)~(wf 1)];
.t.ok["normal run changes primary synapses";not (wi 0)~(wa 0)];
.t.ok["summary.csv written";`summary.csv in key hsym `$dir,"a"];
.t.ok["epoch_summary.csv written";`epoch_summary.csv in key hsym `$dir,"a"];

/ Defaults since 2026-10-29: cosine reward, reward scale 0.25, hebb 250, wrapped world, angle wiring.
/ Each restore flag is recorded and changes learning (same seed, same bars).
run "--seed 5 --bars 200 --raw-dot-reward --output-dir ",dir,"cos";
.t.eq["summary records cosReward=1 by default";sumOf["a";`cosReward];1b];
.t.eq["summary records cosReward=0 with --raw-dot-reward";sumOf["cos";`cosReward];0b];
.t.ok["--raw-dot-reward changes primary synapses vs default";not (wa 0)~(get hsym `$dir,"cos/weights_seed5.bin") 0];
.t.ok["--cos-reward with --raw-dot-reward exits non-zero";`failed~@[run;"--seed 5 --bars 1 --cos-reward --raw-dot-reward --output-dir ",dir,"cc";{`failed}]];

/ --reward-scale is recorded; 1 is the default; a non-positive value aborts
.t.eq["summary records rewardScale=0.25 by default";sumOf["a";`rewardScale];0.25];
run "--seed 5 --bars 200 --reward-scale 1 --output-dir ",dir,"rs";
.t.eq["summary records --reward-scale 1";sumOf["rs";`rewardScale];1f];
.t.ok["--reward-scale 1 changes primary synapses vs default";not (wa 0)~(get hsym `$dir,"rs/weights_seed5.bin") 0];
.t.ok["--reward-scale 0 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --reward-scale 0 --output-dir ",dir,"rs0";{`failed}]];

/ --pg-update / --rpe (G.R1/G.R2) are recorded, change learning, and validate their arguments
run "--seed 5 --bars 200 --pg-update --pg-eta 0.2 --rpe --rpe-rate 0.05 --output-dir ",dir,"pg";
.t.eq["summary records pgUpdate=0 by default";sumOf["a";`pgUpdate];0b];
.t.eq["summary records --pg-update";sumOf["pg";`pgUpdate];1b];
.t.eq["summary records --pg-eta";sumOf["pg";`pgEta];0.2];
.t.eq["summary records --rpe and its rate";(sumOf["pg";`rpe];sumOf["pg";`rpeRate]);(1b;0.05)];
.t.ok["--pg-update changes primary synapses vs default";not (wa 0)~(get hsym `$dir,"pg/weights_seed5.bin") 0];
.t.ok["--rpe without --pg-update exits non-zero";`failed~@[run;"--seed 5 --bars 1 --rpe --output-dir ",dir,"rpe0";{`failed}]];

/ --hebb (G.R3) is recorded and changes learning; it can't be zero (unconditional reinforcement stays)
run "--seed 5 --bars 200 --hebb 1000 --output-dir ",dir,"hebb";
.t.eq["summary records the derived hebb 252 by default (Phase R)";sumOf["a";`hebb];252i];
.t.eq["summary records --hebb 1000";sumOf["hebb";`hebb];1000i];
.t.ok["--hebb 1000 changes primary synapses vs default";not (wa 0)~(get hsym `$dir,"hebb/weights_seed5.bin") 0];
.t.ok["--seed 0 exits non-zero";`failed~@[run;"--seed 0 --bars 1 --output-dir ",dir,"s0";{`failed}]];
.t.ok["--hebb 0 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --hebb 0 --output-dir ",dir,"h0";{`failed}]];

/ --relearn-schedule (G.4) sets the run length, writes its outputs, and validates the schedule
run "--seed 5 --relearn-schedule A:150,L180:100 --output-dir ",dir,"rl";
.t.eq["schedule sets the run length";sumOf["rl";`bars];250i];
.t.ok["switches.csv and relearn_log.csv written";all `switches.csv`relearn_log.csv in key hsym `$dir,"rl"];
.t.eq["switches.csv has one row per block";count read0 hsym `$dir,"rl/switches.csv";3];
.t.eq["relearn_log.csv has one row per bar";count read0 hsym `$dir,"rl/relearn_log.csv";251];
.t.ok["unknown world exits non-zero";`failed~@[run;"--seed 5 --relearn-schedule A:10,XYZ:10 --output-dir ",dir,"rlb";{`failed}]];
.t.ok["--bars disagreeing with the schedule exits non-zero";`failed~@[run;"--seed 5 --bars 99 --relearn-schedule A:10 --output-dir ",dir,"rlc";{`failed}]];

/ --wrap-world: recorded, cat stays inside the field and actually crosses an edge
run "--seed 5 --bars 2000 --wrap-world --output-dir ",dir,"wrap";
.t.eq["summary records wrapWorld=1 by default";sumOf["a";`wrapWorld];1b];
run "--seed 5 --bars 300 --walled-world --output-dir ",dir,"walled";
.t.eq["summary records --walled-world";sumOf["walled";`wrapWorld];0b];
.t.ok["--walled-world keeps the cat in the box";all (raze (("IIIII";enlist ",") 0: hsym `$dir,"walled/simulation_log.csv")`catX`catY) within 0 100];
.t.eq["summary records --wrap-world";sumOf["wrap";`wrapWorld];1b];
wl: ("IIIII";enlist ",") 0: hsym `$dir,"wrap/simulation_log.csv";
.t.ok["wrapped cat stays within the field";all (raze wl`catX`catY) within 0 100];
.t.ok["wrapped cat crosses an edge at least once";any 50<abs 1_deltas wl`catX];

/ --weight-ratio (G.R4): recorded, caps every weight at ratio x floor (floor 100 by default since 2026-11-08), rejects ratio x floor below 1000
run "--seed 5 --bars 300 --weight-ratio 100 --output-dir ",dir,"wr";
.t.eq["summary records weightRatio 20000 by default (cap 2,000,000 / floor 100)";sumOf["a";`weightRatio];20000f];
.t.eq["summary records --weight-ratio 100";sumOf["wr";`weightRatio];100f];
wwr: get hsym `$dir,"wr/weights_seed5.bin";
.t.ok["--weight-ratio 100 keeps primary weights within [100, 10000] (meta: [25 floor at init, 10000])";(all (raze raze/[wwr 0]) within 100 10000)&all (raze raze/[wwr 1]) within 25 10000];
.t.ok["--weight-ratio 9 (cap 900 at floor 100) exits non-zero";`failed~@[run;"--seed 5 --bars 1 --weight-ratio 9 --output-dir ",dir,"wr0";{`failed}]];
.t.ok["--floor 25 --weight-ratio 39 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --floor 25 --weight-ratio 39 --output-dir ",dir,"wr0";{`failed}]];

/ --wiring (§7 decision 6): recorded; random is a per-seed permutation that leaves the initial weights
/ paired with the grid run; angle changes behaviour; an unknown wiring aborts
run "--seed 5 --bars 0 --wiring random --output-dir ",dir,"wrnd";
run "--seed 5 --bars 200 --wiring grid --output-dir ",dir,"wang";
.t.eq["summary records angle wiring (in angle order) by default";(sumOf["a";`wiring];sumOf["a";`wiringPerm]);(`angle;`47653012)];
.t.eq["summary records grid wiring";(sumOf["wang";`wiring];sumOf["wang";`wiringPerm]);(`grid;`01234567)];
.t.ok["random wiring is a permutation of the 8 slots";(til 8)~asc -48+"i"$string sumOf["wrnd";`wiringPerm]];
.t.ok["random wiring leaves the initial weights paired with grid";wi~get hsym `$dir,"wrnd/weights_seed5.bin"];
.t.ok["grid wiring changes learning vs angle";not (wa 0)~(get hsym `$dir,"wang/weights_seed5.bin") 0];
.t.ok["--wiring xyz exits non-zero";`failed~@[run;"--seed 5 --bars 1 --wiring xyz --output-dir ",dir,"wx";{`failed}]];

system "rm -rf ",dir;
.t.done[];
