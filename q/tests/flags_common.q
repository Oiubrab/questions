/ Shared by test_weights.q and the test_flags_*.q files: runs the simulation as a subprocess and reads what it wrote.
/ Each file sets part (its own output directory, so the files can run at the same time) before loading this.
/ It starts the two runs most checks compare against: a (seed 5, 200 bars, the defaults) and init (0 bars: the initial
/ weights), and reads their weights as wa and wi.

\l q/tests/harness.q
\l q/load.q
\l q/modules/world/world.q

dir: "results/_test_",part,"/";
/ "env q", not "q": system "q ..." can be taken as the q command \q and silently do nothing
run:.t.run
SUM_TYPES:`seed`bars`directRewards`metaRewards`ablateMeta`noLearning`weightFile`catches`totalMoves`towards`away`perp`meanPressure`meanAlignment`acquisitionTime`cosReward`rewardScale`pgUpdate`pgEta`rpe`rpeRate`hebb`relearnSchedule`wrapWorld`weightRatio`wiring`wiringPerm`world`blink`policy`hiddenReward`seeThrough`visibleFrac`alignVisible`alignHidden`blockedFrac`catchTimeMed`efference`spontaneous`meanSatietyCell`randomTie`mouseStep`fieldSize`twoTimescale`tauFast`tauSlow`architecture`centralRows`touch`metaEntry`mice`evasive`distractor`dogContacts`layoutEvery`satEdges`punishCalls`strategicGate`floor`decayMult`stepsPerBar`depthScaling`depthGamma!"IIBBBBSIIIIIFFIBFBFBFISBFSSSSSSBFFFFFBFFBFFBFFSIBSIBBIISIIIFIBF"
logOf:{[d] read0 hsym `$dir,d,"/simulation_log.csv"}
sumOf:{[d;c] f:hsym `$dir,d,"/summary.csv"; first ((SUM_TYPES `$"," vs first read0 f;enlist ",") 0: f) c}

run "--seed 5 --bars 200 --output-dir ",dir,"a";
run "--seed 5 --bars 0 --output-dir ",dir,"init";
wa: get hsym `$dir,"a/weights_seed5.bin";
wi: get hsym `$dir,"init/weights_seed5.bin";
