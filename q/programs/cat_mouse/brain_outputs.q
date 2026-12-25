/ cat_mouse.q part: end of run, the brain's side: final states, weights file, its logs
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ SAVE FINAL EPOCH
/ ================================================================
/ Always save (previously skipped when the last epoch had 0 catches, losing its move counts)
epochCatches,: catchesThisEpoch; epochTowards,: towardsEpoch; epochAway,: awayEpoch; epochPerp,: perpEpoch;
barsRun: `int$count satCells

/ ================================================================
/ SAVE RESULTS (kdb-x tables → CSV)
/ ================================================================
/ Helper: write table t to file dir/name.csv
saveCsv:{[dir;name;t] (hsym `$":",dir,name) 0: csv 0: t}

/ Brain state (row-major order matching raze prim`br)
brState: flip `row`col`state!
  (`int$raze {COLS # x} each `int$til ROWS;
   `int$raze ROWS # enlist `int$til COLS;
   raze prim`br)
saveCsv[outputDir;"brain_state.csv";brState]

/ Synapse state (max strength across incoming directions for each connection)
synRows: raze {[r]
  raze {[r;c]
    {[r;c;d]
      nr:r+`int$.dirs.dr[d]; nc:c+`int$.dirs.dc[d];
      sc: (prim`syns)[r;c];
      valid: ((nr>=0i)&(nr<ROWS)&(nc>=0i)&(nc<COLS)) | (r=ROWS-1i)&(nr=ROWS);
      if[valid;
        maxStr: max sc[;d];                        / max over incoming directions
        domInDir: `int$ 1+first where sc[;d]=maxStr;
        enlist `from_row`from_col`to_row`to_col`strength`dom_in_dir!(r;c;nr;nc;maxStr;domInDir)]
    } each til 8i}[r;] each til COLS
  } each til ROWS
/ Filter out :: (null) entries from invalid directions, build table from row-dicts
synRows: synRows where 99h = type each synRows;
synState: flip (flip synRows)
saveCsv[outputDir;"synapse_state.csv";synState]

/ Meta-brain state (row-major order matching raze metaBr`br)
metaBrState: flip `row`col`state!
  (`int$raze {META_COLS # x} each `int$til META_ROWS;
   `int$raze META_ROWS # enlist `int$til META_COLS;
   raze metaBr`br)
saveCsv[outputDir;"meta_brain_state.csv";metaBrState]

/ ================================================================
/ SAVE BINARY WEIGHTS (kdb-x serialization — loads with get)
/ ================================================================
weightPath: hsym `$":",outputDir,"weights_seed",(string userSeed),".bin"
histDisk: .syn.sparseHistToDense[hist;ROWS;COLS];
weightPath set (prim`syns; metaBr`syns; prim`br; prim`inc0; prim`inc1;
                metaBr`br; metaBr`inc0; metaBr`inc1; histDisk; histIdx),$[twoTS; enlist slowM; ()]
show "Binary weights saved to: ",string weightPath

/ The brain's settings and the one thing it measures itself, for summary.csv, and the order of all of summary.csv's
/ columns (the world's half is in outputs.q, or logs.q for the Godot world)
SUMMARY_COLS: `seed`bars`directRewards`metaRewards`ablateMeta`noLearning`weightFile`catches`totalMoves`towards`away`perp`meanPressure`meanAlignment`acquisitionTime`cosReward`rewardScale`pgUpdate`pgEta`rpe`rpeRate`hebb`relearnSchedule`wrapWorld`weightRatio`wiring`wiringPerm`world`blink`policy`hiddenReward`seeThrough`visibleFrac`alignVisible`alignHidden`blockedFrac`catchTimeMed`efference`meanSatietyCell`randomTie`mouseStep`fieldSize`twoTimescale`tauFast`tauSlow`architecture`centralRows`touch`metaEntry`mice`evasive`distractor`dogContacts`layoutEvery`satEdges`punishCalls`strategicGate`floor`decayMult`stepsPerBar`depthScaling`depthGamma
brainSummary: `directRewards`metaRewards`ablateMeta`noLearning`weightFile`cosReward`rewardScale`pgUpdate`pgEta`rpe`rpeRate`hebb`weightRatio`wiring`wiringPerm`hiddenReward`efference`meanSatietyCell`randomTie`twoTimescale`tauFast`tauSlow`architecture`centralRows`touch`metaEntry`satEdges`punishCalls`strategicGate`floor`decayMult`stepsPerBar`depthScaling`depthGamma!
  ((not noDirectRewards)&(not noLearning); (not noMetaRewards)&(not noLearning); ablateMeta; noLearning; `$weightFile;
  cosReward; REWARD_SCALE; pgUpdate; PG_ETA; rpe; RPE_RATE; .brain.HEBB; WEIGHT_RATIO; WIRING; `$raze string wiringPerm;
  HIDDEN_REWARD; efference; avg `float$satCells; randomTie; twoTS; TAU_FAST; TAU_SLOW; $[MODULAR; `modular; `single]; $[MODULAR; CENTRAL_ROWS; 0Ni]; MODULAR & not noTouch; $[MODULAR; META_ENTRY; `right];
  `$"|" sv string .brain.SAT_EDGES; PUNISH_CALLS; STRAT_GATE; FLOOR; DECAY_MULT; STEPS_PER_BAR; DEPTH_ACTIVE; DEPTH_GAMMA)
if[not internalWorld; saveCsv[outputDir;"brain_summary.csv";enlist brainSummary]]

/ Phase D: each primary row's signal strength a_r (top row first) at every measurement (CONSTANT_SCALING.md §10)
if[DEPTH_ACTIVE & count depthLog;
  depthT: flip (`bar,`$"a",/:string til ROWS)!flip depthLog;
  depthT: update `int$bar from depthT;
  saveCsv[outputDir;"depth_log.csv";depthT]]

/ Viewer plan §4.1: per-bar compute time (the whole bar in this process: today's internal world, the brain and learning)
if[timingLog; saveCsv[outputDir;"timing_log.csv";([] bar:1i+til barsRun; micros:barMicros)]]

/ I.2: the state log (bars since the mouse was last seen follow from the visible flags)
if[logState;
  (hsym `$outputDir,"state_log.bin") set `bar`visible`sinceSeen`lastSeen`br`inc0!(1i+til barsRun;stVis;{$[y;0i;x+1i]}\[0i;stVis];stSeen;stBr;stInc)]

/ The brain's own per-bar log (recorded runs, and runs whose world is elsewhere)
if[recording; hclose neg tapeH; show "Sense tape written to: ",recordFile]
if[brainLogOn; saveCsv[outputDir;"brain_log.csv";brainLog]]
if[not internalWorld;
  show "=== BRAIN RUN COMPLETE ===";
  show "Bars: ",(string barsRun),"; judged moves: ",(string totalMoves),", towards the mouse: ",string movesTowards;
  show "Longest delay of an event: ",(string eventLate)," bars; events too old to credit: ",string eventsLost]
