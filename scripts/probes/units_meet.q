/ Does a lit group of cells leave the sight brain differently from the sum of its cells lit alone?
/ (Vision plan, section 8.2.) Units interact in two ways: two that meet in a cell choose with the average
/ of their weight rows, and a full cell or output turns others away (brain.q stepNeuron). No learning.
/   WF=results/RUN/weights_seedN.bin TRIALS=8000 SEED=1 q scripts/probes/units_meet.q < /dev/null    (WF=init: fresh weights)
/ meet: share of trials where two units that came in separately shared a cell. moved: share of the units
/ that leave elsewhere (or not in time) than they would alone; pattern "one" gives its sampling noise.
\l q/load.q
f: getenv `WF; n: "J"$getenv `TRIALS; system "S ",getenv `SEED;
.brain.hebbEnabled: 0b;
W: $[f~"init"; {25i+rand each 8#976i}''' [3 12 8#0]; 3#(get hsym `$f) 0];
W: `int$W;
shape: 3 12 2 8 2 8i;
/ one trial: 12 steps from the pattern; returns (did two units meet from different sides or cells; exits by slot)
trial:{[inp;z]
  b: .brain.initBrain[3i;12i]; ci: .brain.copyInputToTopRow[inp;2i;b 0;b 1];
  s: (ci 0;W;.syn.emptySparseUsage[];ci 1;b 2;8#0i); m: 0b;
  do[12; s: .brain.propagate[shape] . s; m|: any raze 0<s 4];
  (m; s 5)}
run:{[inp;n] r: trial[inp] each til n; (avg r[;0]; avg r[;1])}
P: `one`two`near`twoHigh`dogNear!(0 0 0 1 0 0 0 0i; 0 0 0 1 1 0 0 0i; 0 0 1 2 1 0 0 0i; 0 0 0 2 2 0 0 0i; 0 1 2 2 2 1 0 0i);
alone: {[c] (run[@[8#0i;c;:;1i];n]) 1} each til 8;
{[k] r: run[P k;n]; e: sum P[k]*alone; -1 " " sv (last "/" vs f; string k; "meet"; string r 0; "units"; string sum P k; "out"; string sum r 1; "alone"; string sum e; "moved"; string (0.5*sum abs r[1]-e)%sum e)} each key P;
exit 0
