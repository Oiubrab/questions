/ cat_mouse.q part: prints the run's settings, and the parts every kind of run shares: the tape, one bar of the brain
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

show "=== CAT & MOUSE CONTINUOUS HUNTING SIMULATION (q/kdb-x) ==="
show "Max bars: ",$[external & null MAX_BARS_ARG; "until the world stops"; string MAX_BARS]
show "Steps per bar: ",string STEPS_PER_BAR
show "Seed: ",string userSeed
if[TIME_STRETCH>1i; show "Time stretch: ",(string TIME_STRETCH)," moves per reference move"]
show "Learning enabled: ",string not noLearning
show "Direct rewards: ",string (not noDirectRewards)&(not noLearning)
show "Strategic (meta) rewards: ",string (not noMetaRewards)&(not noLearning)
show "Meta-brain ablated: ",string ablateMeta
show "Cosine direction reward: ",string cosReward
show "Reward scale (log-step multiplier): ",string REWARD_SCALE
show "Unconditional usage reinforcement (hebb): ",string .brain.HEBB
show "Re-learning schedule: ",$[relearn; relearnSpec; "none"]
if[fromTape; show "World: none; the senses come from ",tapeFile," (recorded with: ",(tapeHead`flags),")"]
if[external; show "World: external, over WebSocket on port ",$[PORT=0i; "(any free one)"; string PORT]]
if[internalWorld; show "Wrapped (toroidal) world for the cat: ",string wrapWorld;
  show "World: ",(string WORLD),$[seeThrough; " (see-through)"; ""],"; blink: ",$[blink; blinkSpec; "off"],"; policy: ",(string POLICY),"; hidden reward: ",string HIDDEN_REWARD]
show "Brain: ",$[MODULAR; "modular (sight 3x12, touch 3x12",$[noTouch; ", no input"; ""],", central ",(string CENTRAL_ROWS),"x12; reward brain enters ",(string META_ENTRY),")"; "single 6x12"]
show "Output wiring: ",(string WIRING)," (slot -> direction ",(" " sv string wiringPerm),")"
show "Weight cap (ratio x floor): ",(string .syn.MAX_STRENGTH)," (ratio ",(string WEIGHT_RATIO),")"
show "Policy-gradient direct reward: ",(string pgUpdate),$[pgUpdate; " (eta ",(string PG_ETA),"; rpe ",(string rpe),$[rpe; ", rate ",string RPE_RATE; ""],")"; ""]
show "Weights: ",$[loadWeights; weightFile; "fresh"]
show "Output dir: ",outputDir
show ""

/ --record-senses: a header, then every message at the moment the brain takes it (the wire's own format, .wire)
if[recording;
  (hsym `$recordFile) 0: enlist .wire.encode `t`v`seed`flags!(`tape;.wire.VERSION;userSeed;" " sv args);
  tapeH: neg hopen hsym `$recordFile]
/ Everything the world says reaches the brain through these two: senses (a bar follows) and events
takeSenses:{[bar;s]
  if[recording; tapeH .wire.encode s];
  m: brainBar[bar;s];
  if[brainLogOn;
    brainLog,: (bar;s`tick;s`vision;satCell;rateCounter;brainEnergy;outEnergy;outAction;moveDist;`float$brainPressure;`int$sum overflow)];
  m}
hear:{[m] if[recording; tapeH .wire.encode m]; brainHear m}
