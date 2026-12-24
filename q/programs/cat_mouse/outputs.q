/ cat_mouse.q part: end of run, with the internal world: simulation log, summary, world logs
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ SAVE RESULTS (kdb-x tables → CSV)
/ ================================================================
/ Simulation log (bar-by-bar timeseries — kdb-x native table)
saveCsv[outputDir;"simulation_log.csv";simLog]

/ ================================================================
/ SUMMARY OUTPUT
/ ================================================================
show "=== SIMULATION COMPLETE ==="
show "Total catches: ",string catchesCount
show "Catch rate per bar: ",string `float$catchesCount % MAX_BARS

/ Epoch breakdown (using kdb-x query!)
/ numEpochs+1 slots: full epochs 0..numEpochs-1, plus partial final epoch at slot numEpochs.
/ Keep only epochs that actually ran; `bars` is the epoch length (the last may be partial).
nRun: (MAX_BARS+EPOCH_SIZE-1i) div EPOCH_SIZE
perEpoch:{(numEpochs+1i)#x,(numEpochs+1i)#0i}
epochSummary: nRun#([] epoch:1i+til numEpochs+1i;
               bars:`int$EPOCH_SIZE & MAX_BARS-EPOCH_SIZE*til numEpochs+1i;
               catches:perEpoch epochCatches; towards:perEpoch epochTowards; away:perEpoch epochAway; perp:perEpoch epochPerp;
               meanAlignment:epochAlignSum%epochAlignCount)
show "=== TEMPORAL LEARNING (EPOCH BREAKDOWN) ==="
show epochSummary
saveCsv[outputDir;"epoch_summary.csv";epochSummary]

/ Learning trend: early third vs late third of the full epochs (needs >= 3 full epochs)
third: numEpochs div 3i
earlyAvg: 0n; lateAvg: 0n
if[third>0i;
  earlyAvg: avg epochCatches til third;
  lateAvg:  avg epochCatches (2i*third)+til numEpochs-2i*third;
  show "Early third avg: ",string earlyAvg;
  show "Late third avg:  ",string lateAvg;
  show $[lateAvg>earlyAvg*1.2; "TEMPORAL IMPROVEMENT DETECTED";
         lateAvg>earlyAvg;      "Slight improvement";
                                 "No temporal improvement"]]

show ""
show "=== MOVEMENT DIRECTIONALITY ==="
show "Total moves:   ",string totalMoves
show "Towards mouse: ",string movesTowards
show "Away:          ",string movesAway
show "Perpendicular: ",string movesPerp
if[totalMoves>0i;
  show "% towards: ",string `float$100i*movesTowards%totalMoves]

/ kdb-x analytics bonus: in-session queries on the log
show ""
show "=== kdb-x ANALYTICS (live on simulation_log table) ==="
/ Catches per epoch: `catches` is cumulative, so sum its per-bar deltas within each epoch
/ (epoch numbering matches epochSummary: bars 1..EPOCH_SIZE are epoch 1)
catchPerEpoch: select catches:sum d by epoch:1i+(bar-1i) div EPOCH_SIZE from update d:deltas catches from simLog
show "Catches per epoch (from simLog):"
show catchPerEpoch
/ Average pressure
show "Average brain pressure: ",string avg simLog`pressure

/ One-row machine-readable run summary, read by q/programs/analysis/compare.q
summary: enlist `seed`bars`directRewards`metaRewards`ablateMeta`noLearning`weightFile`catches`totalMoves`towards`away`perp`meanPressure`meanAlignment`acquisitionTime`cosReward`rewardScale`pgUpdate`pgEta`rpe`rpeRate`hebb`relearnSchedule`wrapWorld`weightRatio`wiring`wiringPerm`world`blink`policy`hiddenReward`seeThrough`visibleFrac`alignVisible`alignHidden`blockedFrac`catchTimeMed`efference`meanSatietyCell`randomTie`mouseStep`fieldSize`twoTimescale`tauFast`tauSlow`architecture`centralRows`touch`metaEntry`mice`evasive`distractor`dogContacts`layoutEvery`satEdges`punishCalls`strategicGate`floor`decayMult`stepsPerBar`depthScaling`depthGamma!
  (userSeed; MAX_BARS; (not noDirectRewards)&(not noLearning); (not noMetaRewards)&(not noLearning); ablateMeta; noLearning; `$weightFile;
  catchesCount; totalMoves; movesTowards; movesAway; movesPerp; avg simLog`pressure; avg simLog`alignment; acquisitionTime; cosReward; REWARD_SCALE; pgUpdate; PG_ETA; rpe; RPE_RATE; .brain.HEBB; `$relearnSpec; wrapWorld; WEIGHT_RATIO; WIRING; `$raze string wiringPerm;
  WORLD; `$blinkSpec; POLICY; HIDDEN_REWARD; seeThrough; avg wVis; avg (simLog`alignment) where wVis; avg (simLog`alignment) where not wVis;
  avg wBlocked where 0i<simLog`moveDist; $[any wCaught; `float$med deltas 0,1+where wCaught; 0n];
  efference; avg `float$satCells; randomTie; MOUSE_STEP; FIELD_SIZE; twoTS; TAU_FAST; TAU_SLOW; $[MODULAR; `modular; `single]; $[MODULAR; CENTRAL_ROWS; 0Ni]; MODULAR & not noTouch; $[MODULAR; META_ENTRY; `right]; NMICE; evasive; distractor; dogContacts; LAYOUT_EVERY; `$"|" sv string .brain.SAT_EDGES; PUNISH_CALLS; STRAT_GATE; FLOOR; DECAY_MULT; STEPS_PER_BAR; DEPTH_ACTIVE; DEPTH_GAMMA)
saveCsv[outputDir;"summary.csv";summary]
/ G.4 re-learning outputs: the per-bar goal-alignment log and one metrics row per block
/ (row 0 = learning the first world from scratch; later rows = each switch)
if[relearn;
  relearnLog: ([] bar:1i+til MAX_BARS; world:(relearnSched 0) relearnEnds binr 1i+til MAX_BARS; goalAlignment:relearnGA);
  saveCsv[outputDir;"relearn_log.csv";relearnLog];
  switchesT: .relearn.switchTable[relearnGA;relearnSched];
  saveCsv[outputDir;"switches.csv";switchesT];
  -1 "=== RE-LEARNING SWITCHES (G.4) ===";
  show switchesT]
/ Phase W per-bar record: visibility, bars since the mouse was last seen, blocked moves, catches
if[wActive;
  worldLog: ([] bar:1i+til MAX_BARS; visible:wVis; sinceSeen:wSince; moved:0i<simLog`moveDist;
    blocked:wBlocked; alignment:simLog`alignment; caught:wCaught);
  saveCsv[outputDir;"world_log.csv";worldLog]]
show "Summary written to: ",outputDir,"summary.csv"

