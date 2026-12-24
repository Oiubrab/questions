/ cat_mouse.q part: the bar loop: the world ticks, the brain thinks, the world moves (world_side.q, brain_side.q); logs
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ MAIN SIMULATION LOOP
/ ================================================================
show "=== CAT & MOUSE CONTINUOUS HUNTING SIMULATION (q/kdb-x) ==="
show "Max bars: ",string MAX_BARS
show "Steps per bar: ",string STEPS_PER_BAR
show "Seed: ",string userSeed
show "Learning enabled: ",string not noLearning
show "Direct rewards: ",string (not noDirectRewards)&(not noLearning)
show "Strategic (meta) rewards: ",string (not noMetaRewards)&(not noLearning)
show "Meta-brain ablated: ",string ablateMeta
show "Cosine direction reward: ",string cosReward
show "Reward scale (log-step multiplier): ",string REWARD_SCALE
show "Unconditional usage reinforcement (hebb): ",string .brain.HEBB
show "Re-learning schedule: ",$[relearn; relearnSpec; "none"]
show "Wrapped (toroidal) world for the cat: ",string wrapWorld
show "World: ",(string WORLD),$[seeThrough; " (see-through)"; ""],"; blink: ",$[blink; blinkSpec; "off"],"; policy: ",(string POLICY),"; hidden reward: ",string HIDDEN_REWARD
show "Brain: ",$[MODULAR; "modular (sight 3x12, touch 3x12",$[noTouch; ", no input"; ""],", central ",(string CENTRAL_ROWS),"x12; reward brain enters ",(string META_ENTRY),")"; "single 6x12"]
show "Output wiring: ",(string WIRING)," (slot -> direction ",(" " sv string wiringPerm),")"
show "Weight cap (ratio x floor): ",(string .syn.MAX_STRENGTH)," (ratio ",(string WEIGHT_RATIO),")"
show "Policy-gradient direct reward: ",(string pgUpdate),$[pgUpdate; " (eta ",(string PG_ETA),"; rpe ",(string rpe),$[rpe; ", rate ",string RPE_RATE; ""],")"; ""]
show "Weights: ",$[loadWeights; weightFile; "fresh"]
show "Output dir: ",outputDir
show ""

/ The internal world's channel to the brain: the world's events, handed to the brain as they happen.
/ G1.3 puts a socket in its place (BRAIN_WORLD_INTERFACE.md §2).
toBrain:{[m] $[m[`t]=`ate; brainOnAte m; m[`t]=`bitten; brainOnBitten m; m[`t]=`judged; brainOnJudged m; '"toBrain: ",string m`t]}

/ Each bar: the world ticks and answers the brain's request with its senses, the brain runs its bar and sends a move,
/ and the world applies it (world_side.q, brain_side.q). This loop is the glue: it passes the messages, times
/ the bar and writes the logs, which take columns from both sides.
bar: 1i
while[bar<=MAX_BARS;
  barT0: .z.p;   / --timing-log (viewer plan §4.1)
  senses: worldTick bar;
  move: brainBar[bar;senses];
  worldApply[bar;move];

  if[timingLog; barMicros[bar-1]: 1e-3*`long$.z.p-barT0];   / everything above: world, brain, learning

  / ---- APPEND TO LOG TABLE ----
  alignSlot: (bar-1i) mod 500i;
  if[not null alignmentWindow[alignSlot];
    alignmentWindowSum-:alignmentWindow[alignSlot];
    alignmentWindowCount-:1i];
  alignmentWindow[alignSlot]:moveAlignment;
  if[not null moveAlignment;
    alignmentWindowSum+:moveAlignment;
    alignmentWindowCount+:1i];
  / Record only the first crossing (acquisitionTime starts null)
  if[(bar>=500i)&(null acquisitionTime)&(alignmentWindowCount>0i)&((alignmentWindowSum%alignmentWindowCount)>0.6);
    acquisitionTime:bar];

  simLog,:flip `bar`mouseX`mouseY`catX`catY`visionSlice`brainEnergy`outEnergy`outAction`moveDist`alignment`catches`pressure`overflow!
    (enlist bar; enlist `int$mousePos[0]; enlist `int$mousePos[1];
     enlist `int$catPos[0]; enlist `int$catPos[1];
     enlist visionSlice;
     enlist brainEnergy; enlist outEnergy;
     enlist outAction; enlist wMoveDist;
     enlist moveAlignment;
     enlist catchesCount;
     enlist `float$brainPressure;
     enlist `int$sum overflow);

  if[.viz.enabled;
    .viz.pubBar[bar;mousePos;catPos;(visionSlice;brainEnergy;outAction;catchesCount;moveAlignment;`float$brainPressure)]];

  / ---- PERIODIC SNAPSHOT ----
  if[0i=bar mod SNAPSHOT_INTERVAL;
    show "========================================";
    show "SNAPSHOT AT BAR ",string bar;
    show "========================================";
    show "Mouse: ",", " sv string `int$mousePos;
    show "Cat:   ",", " sv string `int$catPos;
    show "Brain state (6x12):";
    show prim`br;
    show "Outputter: ",", " sv string prim`out;
    show "Brain energy: ",string brainEnergy;
    show "Catches: ",string catchesCount;
    show "Rate: ",string rateCounter;
    show "Meta output: ",", " sv string metaBr`out;
    show "Pressure: ",string brainPressure];

  if[0i=bar mod 1000i; show "Progress: ",(string bar),"/",(string MAX_BARS)];

  bar+:1i];

.viz.close[]
