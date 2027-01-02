/ cat_mouse.q part: end of run, the brain's side: weights file (its final state is in it), its logs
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

prim[`syns]: .syn.nested[prim`syns;ROWS;COLS]
/ ================================================================
/ SAVE BINARY WEIGHTS (kdb-x serialization — loads with get)
/ ================================================================
weightPath: hsym `$":",outputDir,"weights_seed",(string userSeed),".bin"
histDisk: {asc .syn.usageIndices x} each hist;     / the routes used in each bar (.syn.indexOf); written out as masks they took 560 MB for a brain of 108 x 100
weightPath set (prim`syns; metaBr`syns; prim`br; prim`inc0; prim`inc1;
                metaBr`br; metaBr`inc0; metaBr`inc1; histDisk; histIdx),$[twoTS; enlist slowM; ()],$[FEELING=`off; (); enlist feelKept[]]
show "Binary weights saved to: ",string weightPath

/ The brain's settings and the one thing it measures itself (brain_summary.csv). q/programs/godot/logs.q puts them into a
/ Godot run's summary.csv, beside what the world measured
brainSummary: `directRewards`metaRewards`ablateMeta`noLearning`weightFile`cosReward`rewardScale`pgUpdate`pgEta`rpe`rpeRate`hebb`weightRatio`wiring`wiringPerm`hiddenReward`meanSatietyCell`twoTimescale`tauFast`tauSlow`architecture`centralRows`touch`metaEntry`satEdges`punishCalls`strategicGate`floor`relaxMult`stepsPerBar`lessonSteps`sightRows`sightCols`touchRows`touchCols`centralCols`speedRows`speedCols`outputBrains`paceCells`directionRows`directionCols`directionOutputs`whiskers`touchOutputs`rewardInputs`rewardOutputs`centralOutputs`speedOutputs`rewardRows`rewardCols`depthScaling`depthGamma`wallPunish`metaWhen`catchReward`huntMemory`moveReward`credit`wallPain`relief`pullAway`lacking`pullCost`pullGain`letGo`letGoGain`eyes`receptors`eyeOutputs`drain`unitsLost`unitsGone`speedBrain`speedGain`meanPace`coneColumns`pullBaseline`eyeAdapt`sightRelaxMult`relaxBend`relaxAt`centralRing`centralMaps`pain`painReach`painStrength`painBlame`painUsual`feeling`feelingReach`feelingGain`biteHurts`hitHurts`acheFades`feelingBlame`feelingBrain`feelingRows`feelingPull`feelingHebb`feelingQuiet`feelingUsual`feelingCost`thirdEyeUnit`dangerRange`growthBars`feelingHalf`dangerFrom`dangerRows`dangerLooks`dangerGain`dangerHebb`dangerUsual`dangerAhead`dangerFollows`dangerEvidence`flinch`flinchSteep`flinchAt`fearRise`fearFade`turns`turnRows`turnGain`turnOpen`turnLooks`turnHebb`turnSure`turnOver`mood`moodRows`moodCols`moodHebb`moodEntry`moodGain`moodFar`moodStrong`moodUsual`moodPain!
  ((not noDirectRewards)&(not noLearning); (not noMetaRewards)&(not noLearning); ablateMeta; noLearning; `$weightFile;
  cosReward; REWARD_SCALE; pgUpdate; PG_ETA; rpe; RPE_RATE; .brain.HEBB; WEIGHT_RATIO; WIRING; `$raze string wiringPerm;
  HIDDEN_REWARD; avg `float$satCells; twoTS; TAU_FAST; TAU_SLOW; `modular; CENTRAL_ROWS; not noTouch; META_ENTRY;
  `$"|" sv string .brain.SAT_EDGES; PUNISH_CALLS; STRAT_GATE; FLOOR; RELAX_MULT; STEPS_PER_BAR; LESSON_STEPS; SIGHT_ROWS; SIGHT_WIDTH; TOUCH_ROWS; SENSE_COLS; CENTRAL_COLS; SPEED_ROWS; SPEED_COLS; `series`own OWN_OUTPUTS; PACE_LEN div 8i; DIR_ROWS; DIR_COLS; DIR_OUTS; IN_LEN; TOUCH_OUTS; META_IN_LEN; META_OUT_LEN; CENTRAL_LEN; SPEED_LEN; META_ROWS; META_COLS; DEPTH_ACTIVE; DEPTH_GAMMA; WALL_PUNISH; META_WHEN; CATCH_REWARD; HUNT_MEMORY; MOVE_REWARD; CREDIT; WALL_PAIN; RELIEF; PULL_AWAY; LACKING; PULL_COST; PULL_GAIN; LET_GO; LET_GO_GAIN; EYES; RECEPTORS; EYE_OUTPUTS; DRAIN; unitsLost; unitsGone; SPEED_ON; SPEED_GAIN; avg brainLog`moveDist; CONE_COLS; PULL_BASELINE; EYE_ADAPT; SIGHT_RELAX; RELAX_BEND; RELAX_AT; CENTRAL_RING; CENTRAL_MAPS;
  PAIN; PAIN_REACH; PAIN_STRENGTH; PAIN_BLAME; PAIN_USUAL; FEELING; FEEL_REACH; FEEL_GAIN; BITE_HURTS; HIT_HURTS; ACHE_FADES; FEEL_BLAME; FEEL_BRAIN; FEEL_ROWS; FEEL_PULL; FEEL_HEBB; FEEL_QUIET; FEEL_USUAL; FEEL_COST; EYE3_UNIT; DANGER_RANGE; GROWTH_BARS;
  FEEL_HALF; DANGER_FROM; DANGER_ROWS; DANGER_LOOKS; DANGER_GAIN; DANGER_HEBB; DANGER_USUAL; DANGER_AHEAD; DANGER_FOLLOWS; DANGER_EVIDENCE; FLINCH; FLINCH_STEEP; FLINCH_AT; FEAR_RISE; FEAR_FADE; TURNS; TURN_ROWS; TURN_GAIN; TURN_OPEN; TURN_LOOKS; TURN_HEBB; TURN_SURE; TURN_OVER; MOOD_ON; MOOD_ROWS; MOOD_COLS; MOOD_HEBB; MOOD_ENTRY; MOOD_GAIN; MOOD_FAR; MOOD_STRONG; MOOD_USUAL; MOOD_PAIN)
saveCsv[outputDir;"brain_summary.csv";enlist brainSummary]

/ Phase D: each primary row's signal strength a_r (top row first) at every measurement (CONSTANT_SCALING.md §10)
if[DEPTH_ACTIVE & count depthLog;
  depthT: flip (`bar,`$"a",/:string til ROWS)!flip depthLog;
  depthT: update `int$bar from depthT;
  saveCsv[outputDir;"depth_log.csv";depthT]]

/ Viewer plan §4.1: per-bar compute time (the brain's thinking and learning)
if[timingLog; saveCsv[outputDir;"timing_log.csv";([] bar:1i+til barsRun; micros:barMicros;hearMicros:barsRun#hearMicros)]]

/ I.2: the state log (bars since the mouse was last seen follow from the visible flags)
if[logState;
  (hsym `$outputDir,"state_log.bin") set `bar`visible`sinceSeen`br`inc0!(1i+til barsRun;stVis;{$[y;0i;x+1i]}\[0i;stVis];stBr;stInc)]

/ --log-use: routes numbered within the central brain (.syn.indexOf with its own columns)
if[LESSON_BARS>0; (hsym `$outputDir,"lessons.bin") set `cols`tops`names`bar`routes`calls!(COLS;(`long$SENSE_TOPS),CENTRAL_TOP,DIR_TOP,SPEED_TOP,ROWS;((EYES#`$("left eye";"right eye")),`touch`central`direction`speed);`long$lessonLog[;0];lessonLog[;1];lessonLog[;2])]
if[(USE_BARS>0)&USE_OF=`all; (hsym `$outputDir,"use_all.bin") set `bar`cols`tops`names`used!((1+barsRun-count useLog)+til count useLog;COLS;(`long$SENSE_TOPS),CENTRAL_TOP,DIR_TOP,SPEED_TOP,ROWS;((EYES#`$("left eye";"right eye")),`touch`central`direction`speed);`int$/:useLog)]
if[(USE_BARS>0)&USE_OF=`central;
  (hsym `$outputDir,"use_log.bin") set `bar`rows`cols`used!((1+barsRun-count useLog)+til count useLog;CENTRAL_ROWS;CENTRAL_COLS;
    {[u] c: u div 64; r: c div COLS; `int$(u mod 64)+64*(c mod COLS)+CENTRAL_COLS*r-CENTRAL_TOP} each `long$useLog)]

/ --feeling: danger, the feeling, and what the third eye saw and the touch beside it felt, bar by bar
if[count feelLog; saveCsv[outputDir;"feeling_log.csv";update `int$bar from flip (`bar`danger`ache`feeling`red`green`blue`touch`redGrows`greenGrows`blueGrows`touchGrows,(`$raze ($[count turning; ("way";"turn"); enlist "way"]),/:\:string til 8))!flip feelLog]]

/ --mood: what was felt, the column it entered by, the reach and strength its brain chose, and what left it by each column
if[count moodLog; saveCsv[outputDir;"mood_log.csv";update `int$bar, `int$entry from flip (`bar`feeling`entry`reach`strength,`$"out",/:string til MOOD_COLS)!flip moodLog]]

if[recording; hclose neg tapeH; show "Sense tape written to: ",recordFile]
saveCsv[outputDir;"brain_log.csv";brainLog]
show "=== BRAIN RUN COMPLETE ==="
show "Bars: ",(string barsRun),"; judged moves: ",(string totalMoves),", towards the mouse: ",string movesTowards
show "Longest delay of an event: ",(string eventLate)," bars; events too old to credit: ",string eventsLost
