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
show "Reward for a catch: ",(string CATCH_REWARD),"; for the direction of a move: ",(string MOVE_REWARD),"; lessons go to: ",string CREDIT
show "Meta-brain ablated: ",string ablateMeta
show "Cosine direction reward: ",string cosReward
show "Reward scale (log-step multiplier): ",string REWARD_SCALE
show "Unconditional usage reinforcement (hebb): ",string .brain.HEBB
if[fromTape; show "World: none; the senses come from ",tapeFile," (recorded with: ",(tapeHead`flags),")"]
if[external; show "World: external, over WebSocket on port ",$[PORT=0i; "(any free one)"; string PORT]]
show "Hidden reward: ",string HIDDEN_REWARD
show "Brain: ",(string EYES)," eyes of ",(string RECEPTORS)," receptors, a sight brain of ",(string SIGHT_ROWS),"x",(string SIGHT_WIDTH)," each, touch ",(string TOUCH_ROWS),"x",(string SENSE_COLS),$[noTouch; ", no input"; ""],", central ",(string CENTRAL_ROWS),"x",(string CENTRAL_COLS),", speed ",(string SPEED_ROWS),"x",(string SPEED_COLS),$[SPEED_ON; ""; " (not listened to: pace 1)"],$[OWN_OUTPUTS; ", direction ",(string DIR_ROWS),"x",(string DIR_COLS)," (",(string WAY_LEN)," cells in, ",(string DIR_OUTS)," out; ",(string PACE_LEN)," into the speed brain)"; ", no direction brain"],"; reward brain enters ",string META_ENTRY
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
  hearMicros,: 0f; m: brainBar[bar;s];
  brainLog,: (bar;s`tick;satCell;rateCounter;brainEnergy;outEnergy;outAction;moveDist;`float$brainPressure;heading;" " sv string prim`out;" " sv string speedOut);
  m}
/ (--timing-log: what it learns from an event counts towards the bar it was heard in)
hear:{[m] t0: .z.p; if[recording; tapeH .wire.encode m]; brainHear m; if[timingLog&0<count hearMicros; hearMicros[-1+count hearMicros]+: 1e-3*`long$.z.p-t0];}
