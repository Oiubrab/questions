/ cat_mouse.q part: the brain side of the bar (viewer plan G1.1)
/ Loaded by q/programs/cat_mouse.q before the loop (socket_loop.q or tape_loop.q); defines functions only. The brain owns the sight, touch,
/ central and reward brains, propagation, every learning rule and their state. It knows the world only from
/ messages (researchNotes/BRAIN_WORLD_INTERFACE.md §2): brainBar takes a `senses` message and returns a `move`;
/ brainOnAte, brainOnBitten and brainOnJudged take the world's events as they happen. The reward rules are
/ unchanged; where they read world truth (the move's cosine to the mouse, distances), the world measures it and
/ sends it. test_split.q checks that every global these functions name is on the brain's list below.
/ State is global (as in the single script); assignments to it inside these functions use :: or an amend.

/ ---- one bar: senses in, a move out ----
brainBar:{[bar;s]
  / the goal comes with the senses (+1 chase, -1 flee in a re-learning world)
  bNow:: bar;
  bGoal:: `float$s`goal; fleeNow:: bGoal<0f;
  bVisible:: s`visible; bVision:: s`vision; bDogVision:: s`dogVision;
  if[null bestDist; bestDist:: s`dist];     / the adaptive threshold starts from the first distance

  / ---- epoch boundary (reporting) ----
  if[(bar>1i)&0i=(`int$bar-1i) mod EPOCH_SIZE;
    epochCatches,: catchesThisEpoch; epochTowards,: towardsEpoch; epochAway,: awayEpoch; epochPerp,: perpEpoch;
    show "Epoch ",(string currentEpoch+1i)," complete: ",(string catchesThisEpoch)," catches";
    currentEpoch+:1i;
    catchesThisEpoch:: 0i; towardsEpoch:: 0i; awayEpoch:: 0i; perpEpoch:: 0i];

  / ---- rate counter (catches in the last RATE_WINDOW bars, from the ate events) ----
  rateCounter:: `int$sum (bar - catchTs[til catchCount]) <= RATE_WINDOW;

  / ---- satiety into the meta inputter: starving enters on the left, full on the right ----
  satCell:: .brain.satietyCell s`satiety; satCells,: satCell;
  metaBr[`inp]: .brain.satietyInput[s`satiety;META_IN_LEN];

  / ---- PHASE D: each row's signal strength from the current weights (CONSTANT_SCALING.md §10) ----
  / A choice far from the output barely changes where a unit exits, so its learning signal is weak (§9.2). Rows learn
  / in proportion: directed rewards x a^gamma, strategic and catch boost x a^(1+gamma); Hebb unchanged. As the rows
  / below a row become decisive its a rises, so learning climbs from the output upwards.
  if[DEPTH_ACTIVE & 0i=(bar-1i) mod DEPTH_UPDATE;
    depthA:: $[EYES>0; .scale.netSignal[SCALE_NET;prim`syns;.dirs.vBias]; .scale.rowSignal[SCALE_GEOM;prim`syns;.dirs.vBias;DEPTH_LAB]];
    depthLamR:: REWARD_SCALE*depthA xexp DEPTH_GAMMA;
    depthER:: depthA xexp 1f+DEPTH_GAMMA;
    depthLog,: enlist (`float$bar),depthA];

  / ---- reset synapse usage ----
  prim[`su]: .syn.emptySparseUsage[];
  / Modular brain: split the stacked state into the sight, touch and central brains for this bar;
  / until they are stacked again after propagation, prim is the central brain
  / (with whole eyes they stay stacked: the C kernel works on the stack)
  if[MODULAR&EYES=0;
    sightB:: .mod.sub[prim;0;SENSE_ROWS;SENSE_COLS;IN_OFF;IN_LEN;OUT_OFF;OUT_LEN];
    touchB:: .mod.sub[prim;SENSE_ROWS;SENSE_ROWS;SENSE_COLS;IN_OFF;IN_LEN;OUT_OFF;OUT_LEN];
    prim:: .mod.sub[prim;2i*SENSE_ROWS;CENTRAL_ROWS;COLS;IN_OFF;IN_LEN;OUT_OFF;MOVE_LEN]];
  metaBr[`su]: .syn.emptySparseUsage[];

  $[EYES>0; [brainLook s; brainThinkFast bar]; [brainSense s; brainThink bar]];
  brainLearn bar;
  brainAct bar}

/ ---- the senses enter the brains' inputs ----
brainSense:{[s]
  / vision: the lit column (the world has applied its eyes), MEDIUM
  inp: `int$IN_LEN#0i;
  if[s[`vision]>=0i; inp[s`vision]: 1i];   / MEDIUM = 1i
  $[MODULAR; sightB[`inp]: inp; prim[`inp]: inp];
  / W.5 dog: its column enters the same vision input with its own label (6)
  if[s[`dogVision]>=0i;
    dv: @[`int$IN_LEN#0i;s`dogVision;:;1i];
    $[MODULAR; [r0: .mod.transferIn[sightB`br;sightB`inc0;sightB`inc1;IN_OFF;dv;DOG_LABEL]; sightB[`br`inc0`inc1]: 3#r0];
      [r0: .mod.transferIn[prim`br;prim`inc0;prim`inc1;IN_OFF;dv;DOG_LABEL]; prim[`br`inc0`inc1]: 3#r0]]];
  / touch (modular brain): whiskers light MEDIUM, last bar's blocked direction HIGH
  if[MODULAR;
    tin: `int$8#0i;
    if[not noTouch;
      tin: s`whiskers;
      if[s[`blocked]>=0i; tin[s`blocked]: .trinary.HIGH]];
    touchB[`inp]: tin];

  / ---- META-BRAIN CROSS-FLOW: apply previous bar's metaBr output ----
  / right (default): overwrite the right column, each output in a row of its own (.brain.metaRows).
  / top (modular test): add into top-row cells that no sense enters (FREE_TOP), one for each output. none: no energy; the reward brain then acts only
  / through the strategic scope and magnitude.
  / --meta-when idle: only when the cat senses nothing (no mouse, no dog, no whisker, not stopped)
  idle: (s[`vision]<0i)&(s[`dogVision]<0i)&(s[`blocked]<0i)&not any 0<s`whiskers;
  $[(META_WHEN=`idle)&not idle; 0;
    META_ENTRY=`right;
    [r0: .brain.applyThrottledMetaInput[sideMetaInp;META_INPUT_OFFSET;brainPressure;prim`br;prim`inc0];
     prim[`br]: r0 0; prim[`inc0]: r0 1];
    META_ENTRY=`top;
    [r0: .mod.transferIn[prim`br;prim`inc0;prim`inc1;FREE_TOP;sideMetaInp;META_LABEL];
     prim[`br`inc0`inc1]: 3#r0];
    0];

  / ---- INTERNAL INPUT (W.1b; each channel opt-in) ----
  / Efference copy: the slot that moved the cat last bar, entering from above (label 7, as vision)
  if[efference & not null lastMoveSlot;
    r0: .brain.injectAdd[prim`br;prim`inc0;enlist 1i;enlist SIGHT_COLS lastMoveSlot;.trinary.MEDIUM;7i];
    prim[`br]: r0 0; prim[`inc0]: r0 1];
  if[.watch.on; .watch.start (inp;$[MODULAR;tin;`int$()];metaBr`inp)];
  lastMoveSlot:: 0Ni;     / set again by brainOnJudged if the body moves this bar
  }

/ ---- whole eyes (--eyes 1 or 2): what every sense reports enters the top row of its own brain in the stack ----
/ Each cell of an eye reports how strongly one kind of cone sees whatever is in front of it. Nothing says what the thing is
brainLook:{[s]
  tin: `int$8#0i;
  if[not noTouch; tin: s`whiskers; if[s[`blocked]>=0i; tin[s`blocked]: .trinary.HIGH]];
  inps: (EYES#s`left`right),enlist tin;
  if[not (`int$count each inps)~(EYES#SIGHT_LEN),8i; '"brainLook: this brain has ",(string EYES)," eyes of ",(string SIGHT_LEN)," cells; the world sent ",", " sv string count each inps];
  k: 0; while[k<SENSE_BRAINS;
    r: SENSE_TOPS k; r0: .brain.copyInputToTopRow[inps k;IN_OFF;enlist prim[`br] r;enlist prim[`inc0] r];
    prim[`br;r]: first r0 0; prim[`inc0;r]: first r0 1; k+:1];
  / the reward brain pushes the cat when nothing else moved it (--meta-when still), or as with one named mouse (brainSense)
  idle: not any 0<raze inps;
  if[(META_ENTRY=`right) & $[META_WHEN=`always; 1b; META_WHEN=`idle; idle; moveDist=0i];
    rs: (SENSE_BRAINS*SENSE_ROWS)+til CENTRAL_ROWS;
    r0: .brain.applyThrottledMetaInput[sideMetaInp;META_INPUT_OFFSET;brainPressure;CENTRAL_COLS#/:prim[`br] rs;CENTRAL_COLS#/:prim[`inc0] rs];
    prim[`br;rs]: .mod.pad[COLS;0i;r0 0]; prim[`inc0;rs]: .mod.pad[COLS;0i;r0 1]];
  if[.watch.on; .watch.start (raze -1_inps;tin;metaBr`inp)];
  lastMoveSlot:: 0Ni}

/ the same thinking as brainThink, in C. The reward brain runs beside it, in q: what it says is heard in the next bar anyway
brainThinkFast:{[bar]
  accMetaOut: `int$META_OUT_LEN#0i; metaFrames: (); step: 0i;
  while[step<STEPS_PER_BAR;
    metaStep: `int$META_OUT_LEN#0i;
    do[META_SCHED step; metaBr:: .engine.runCycleSimple[metaBr]; metaStep: metaStep | metaBr`out];
    accMetaOut: accMetaOut | metaStep;
    if[.watch.on; metaFrames,: enlist (metaBr`br;metaBr`inc0;metaStep)];
    step+:1i];
  r: .kernel.bar[NET;prim`syns;prim`br`inc0`inc1;STEPS_PER_BAR;.watch.on];
  prim[`syns`br`inc0`inc1]: 4#r; prim[`su]: (1b;r 4); prim[`out]: .mod.fold[SENSES;MOVE_LEN#r 5];
  unitsLost+: r 6; unitsGone+: barGone:: r 8;
  if[.watch.on; {[f;m] o: COLS cut f 2; .watch.lost: f 3;
    .watch.step[f 0;f 1;m 0;m 1;(raze EYE_OUTPUTS#/:EYES#o;OUT_LEN#o EYES;.mod.fold[SENSES;MOVE_LEN#last o];m 2)]}'[r 7;metaFrames]];
  metaBr[`out]: accMetaOut;
  sideMetaInp:: $[ablateMeta; `int$META_INPUT_MAP_LEN#0i; accMetaOut];
  / pressure: energy in what the brains can hold (the padding beside the narrower ones holds nothing)
  brainPressure:: (sum raze prim`br)%2*sum prd each BLOCKS[;1 2];
  overflow:: `int$OVERFLOW_MAP_LEN#0i;
  if[DRAIN & brainPressure>0.1; prim[`br`inc0`inc1]: .brain.drain[0.15 & brainPressure*0.3;prim`br;prim`inc0;prim`inc1]];
  if[0i=bar mod 1000i; show "BAR ",(string bar)," | ENERGY INSIDE: ",(string sum raze prim`br)," (",(string `int$100*brainPressure),"% full), units lost so far: ",(string unitsLost)," | reward brain ",(string sum raze metaBr`br)," | rate=",string rateCounter];
  }

/ ---- propagation: STEPS_PER_BAR steps; pressure and drain; the three brains stacked again ----
brainThink:{[bar]
  accOut: `int$OUT_LEN#0i;
  accMetaOut: `int$META_OUT_LEN#0i;
  step: 0i;
  while[step<STEPS_PER_BAR;
    / Modular: sight and touch step first, and what leaves their bottom rows enters the central
    / brain's top row this step, each sense by cells of its own (params.q)
    if[MODULAR;
      sightB:: .engine.runCycle[sightB]; touchB:: .engine.runCycle[touchB];
      r0: .mod.transferIn[prim`br;prim`inc0;prim`inc1;SIGHT_COLS;sightB`out;SIGHT_LABEL]; if[.watch.on; .watch.lost+: r0 3];
      r0: .mod.transferIn[r0 0;r0 1;r0 2;TOUCH_COLS;touchB`out;TOUCH_LABEL]; if[.watch.on; .watch.lost+: r0 3];
      prim[`br`inc0`inc1]: 3#r0];
    / Primary (single) or central (modular) brain step
    prim:: .engine.runCycle[prim];
    stepOut: .mod.fold[SENSES;prim`out];         / the units that left by each direction's outputs in this step
    / every unit that comes out counts (the old rules counted two that left by one slot in different steps as one)
    accOut: $[STEER=`average; accOut + stepOut; accOut | .trinary.HIGH & stepOut];

    / Meta-brain: its own clock, META_STEPS_PER_BAR cycles a bar spread over the primary steps (2 per step at 12)
    / Every cycle clears the outputs, so they are merged after each one. (Until 2026-12-25 only the last cycle of a step was
    / read: whatever left on the first of two, about 70% of the reward brain's energy, was lost, and the cat stood still
    / when it saw nothing.) A step without a cycle (above 24 steps a bar) merges nothing: metaBr`out then still holds
    / last bar's outputs, which used to latch on for good (fixed 2026-12-13; researchNotes/CREDIT_ASSIGNMENT.md §2)
    metaStep: `int$META_OUT_LEN#0i;
    do[META_SCHED step; metaBr:: .engine.runCycleSimple[metaBr]; metaStep: metaStep | metaBr`out];
    accMetaOut: accMetaOut | metaStep;
    / the game's brain view shows the whole primary side: sight, touch and central stacked (modular brain)
    if[.watch.on; $[MODULAR;
      .watch.step[.mod.grids[COLS;(sightB;touchB;prim);`br];.mod.grids[COLS;(sightB;touchB;prim);`inc0];metaBr`br;metaBr`inc0;(sightB`out;touchB`out;stepOut;metaStep)];
      .watch.step[prim`br;prim`inc0;metaBr`br;metaBr`inc0;(`int$();`int$();stepOut;metaStep)]]];
    step+:1i];

  / Copy accumulated outputs back
  prim[`out]: accOut;
  metaBr[`out]: accMetaOut;
  / Save metaBr output as side input for next bar's cross-flow
  sideMetaInp:: $[ablateMeta; `int$META_INPUT_MAP_LEN#0i; accMetaOut];

  / ---- PRESSURE & DRAIN ----
  brainPressure:: .brain.pressure[prim`br];
  overflow:: .brain.captureOverflow[prim`br;OVERFLOW_OFFSET;OVERFLOW_MAP_LEN];
  if[brainPressure>0.1;
    drainProb: 0.15 & brainPressure*0.3;
    r1: .brain.drain[drainProb;prim`br;prim`inc0;prim`inc1];
    prim[`br]: r1 0; prim[`inc0]: r1 1; prim[`inc1]: r1 2];

  / Modular: stack the three brains again, so rewards, history and decay reach all of them
  if[MODULAR; prim:: .mod.stack (sightB;touchB;prim)];

  / ---- META-BRAIN DIAGNOSTIC (every 1000 bars) ----
  if[0i=bar mod 1000i;
    show "BAR ",(string bar)," | META ENERGY: brain=",(string sum raze metaBr`br),
         " rate=",string rateCounter];
  }

/ ---- the bar's own learning: strategic reinforcement, the reward brain's reward, decay, history ----
brainLearn:{[bar]
  / temporal scope: output[0]*40 clamped to [20,120]
  / magnitude:      output[1] clamped to [1,2]
  temporalScope:: `int$ STRAT_SCOPE_MIN | STRAT_SCOPE_MAX & (metaBr`out)[0] * STRAT_SCOPE_PER_OUT;
  magnitude::     `int$ STRAT_MAG_MIN | (metaBr`out)[1];
  / --ablate-meta: behave as if meta output were all-zero (the clamps above give 20 and 1)
  if[ablateMeta; temporalScope:: STRAT_SCOPE_MIN; magnitude:: STRAT_MAG_MIN];
  / One reward for a catch: the first output says how much of the hunt a meal would strengthen, the second how strongly
  if[CATCH_REWARD=`one;
    quietMeta: ablateMeta|noMetaRewards;
    recReach[histIdx]: $[quietMeta; 0i; (metaBr`out) 0];
    recMag[histIdx]: magnitude:: $[quietMeta; STRAT_MAG_MIN; magnitude];
    / for the brain view: how many bars that is, in reference bars
    temporalScope:: `int$ceiling (HUNT_SHARE[recReach histIdx]*1+count hunt)%TIME_STRETCH];

  / Strategic reinforcement rewards catching, so it is off in a FLEE world (G.4). It needs STRAT_GATE catches in the
  / last 200 bars (--strategic-gate; default 3); a high gate keeps it from cancelling punishment while hunting is poor
  / With --time-stretch F the lookback covers F times as many bars and is applied every F-th bar, so each use of a
  / route is still reinforced once per reference bar of the scope
  if[(CATCH_REWARD=`legacy)&(0i=bar mod TIME_STRETCH)&(not noLearning)&(not fleeNow)&((noDirectRewards & rateCounter>=1i) | rateCounter>=STRAT_GATE);
    / Reinforce primary brain synapses active during lookback window
    / lookback: bars bar-1, bar-2, ..., bar-temporalScope (clamped to history buffer depth)
    lookback: $[noMetaRewards; `int$(); .syn.lookbackBars[bar;TIME_STRETCH*temporalScope;HISTORY_SIZE]];
    / Fortran applied x1.1 `magnitude` times (x1.1 or x1.21); the original q port
    / used magnitude*1.1 (x2.2) — restored to Fortran (REVIVAL_PLAN.md F17)
    mag: STRAT_MULT xexp magnitude;
    if[count lookback; .watch.lesson[`strategic;count lookback]];
    lookbackSlots: .syn.histSlot[histIdx;bar;lookback;HISTORY_SIZE];
    prim[`syns]: $[DEPTH_ACTIVE;
      .syn.applySparseLookbackScaleR[prim`syns;hist[lookbackSlots];.syn.scaleMult[mag;REWARD_SCALE];depthER];
      .syn.applySparseLookbackScale[prim`syns;hist[lookbackSlots];.syn.scaleMult[mag;REWARD_SCALE]]]];

  / ---- META-BRAIN REWARD (every bar): be full, not starving ----
  / User, 2026-10-29: "the motivation should be to ... change the system so that energy comes in on
  / the right and avoid energy coming in on the left." The meta-brain's routes used this bar are
  / reinforced when its input enters on the full side and punished on the starving side, graded:
  / full x2 reinforce, cell 3 reinforce, cell 2 neutral, cell 1 punish, starving x2 punish. Its output
  / reaches the primary brain (cross-flow, strategic scope and magnitude), so routes that help the
  / cat eat are the ones that survive. This is the meta-brain's only reward.
  if[not noLearning;
    $[satCell=4i; [metaBr[`syns]: .syn.applySparseReinforceN[metaBr`syns;metaBr`su;META_REWARD_STEPS;2i]];
      satCell=3i; [metaBr[`syns]: .syn.applySparseReinforce[metaBr`syns;metaBr`su;META_REWARD_STEPS]];
      satCell=1i; [metaBr[`syns]: .syn.applySparsePunish[metaBr`syns;metaBr`su;META_REWARD_STEPS]];
      satCell=0i; [metaBr[`syns]: .syn.applySparsePunishN[metaBr`syns;metaBr`su;META_REWARD_STEPS;2i]];
      0]];

  / ---- DECAY (every 5 bars) ----
  / G.R5 (--two-timescale): the primary brain's weights relax towards the slow memory e^M instead of
  / decaying towards the floor, then M moves a 1/TAU_SLOW step towards ln W (consolidation). After a
  / world switch, rewards move W quickly while M still holds the old world, so returning is faster.
  if[(not noLearning)&(0i=bar mod 5i);
    $[twoTS;
      [prim[`syns]: .syn.relaxDecay[prim`syns;slowM;TAU_FAST]; slowM:: .syn.consolidate[prim`syns;slowM;TAU_SLOW]];
      prim[`syns]: .syn.applyDecayBy[prim`syns;PRIM_DECAY 0;PRIM_DECAY 1]];   / --decay-mult scales the loss
    metaBr[`syns]: .syn.applyDecay[metaBr`syns]];

  / ---- STORE SYNAPSE USAGE IN HISTORY BUFFER ----
  hist[histIdx]: $[watching; .syn.emptySparseUsage[]; prim`su];
  if[CATCH_REWARD=`one; hunt,: enlist .syn.usageIndices hist histIdx; huntAt:: bar; if[HUNT_MAX<count hunt; hunt:: 1_hunt]];
  histIdx+:1i;
  if[histIdx>=HISTORY_SIZE; histIdx:: 0i];
  }

/ ---- the output: which way and how far, as a move message ----
brainAct:{[bar]
  / All energy that reached the output makes the move: each slot pulls its way by its units, and the cat goes where they
  / pull together, as far as the fullest slot says and at most 2 (--steer average). Pulls that cancel leave it where it is.
  / outAction: the slot nearest to that heading, for what is remembered and logged by slot
  $[STEER=`average;
    [heading:: .dirs.heading[prim`out;wiringAngle];
     moveDist:: $[null heading; 0i; .trinary.HIGH & max prim`out];
     heading:: 0f^heading;
     outAction:: `int$wiringAngle?`int$(floor 0.5+heading) mod 8];
    [outAction:: `int$ $[STEER=`random; {x rand count x}; first] where (prim`out) = max prim`out;
     moveDist:: (prim`out)[outAction];
     heading:: `float$wiringAngle outAction]];
  brainEnergy:: `int$sum raze prim`br;
  outEnergy::   `int$sum prim`out;
  / I.2: brain state at the end of the bar, with what was last seen (the input column)
  if[logState;
    if[bVisible; lastSeenSlice:: bVision];
    stBr,: enlist raze prim`br; stInc,: enlist raze prim`inc0; stSeen,: lastSeenSlice; stVis,: bVisible];
  / what this bar did and saw, kept beside its routes in the history buffer: the world may judge the move bars later
  recAction[i: .syn.histSlot[histIdx;bar+1i;bar;HISTORY_SIZE]]: outAction; recHeading[i]: heading; recDist[i]: moveDist; recGone[i]: barGone;
  recVisible[i]: bVisible; recGoal[i]: bGoal; recDog[i]: bDogVision;
  / dir is in angle order, after the output wiring (the identity for --wiring angle)
  `t`v`bar`dir`dist!(`move;1i;bar;heading;moveDist)}

/ ---- the world's events, as they happen ----
/ Every event names the bar whose move caused it. In lockstep it comes before the next bar; in real time it can
/ arrive bars later, and then it still belongs to that bar's routes, which the history buffer holds for HISTORY_SIZE
/ bars. An event older than that has nothing left to credit: it is counted and dropped (a catch still counts as eaten).
brainHear:{[m]
  if[m[`t]=`learning; :brainOnLearning m];
  late: bNow-m`bar;
  if[late<0i; '"brainHear: ",(string m`t)," for bar ",(string m`bar),", which hasn't happened (now ",(string bNow),")"];
  eventLate:: eventLate|late;
  if[late>=HISTORY_SIZE; eventsLost+:1i; if[m[`t]<>`ate; :()]];
  $[m[`t]=`ate; brainOnAte m; m[`t]=`bitten; brainOnBitten m; m[`t]=`judged; brainOnJudged m; '"brainHear: ",string m`t]}

/ Someone else drives the body (a person took the cat; viewer plan D11, --takeover watching): the brain goes on sensing
/ and thinking, and nothing it does is learned from until learning is switched on again. Off is exactly --no-learning,
/ and the bars leave no routes in the history buffer (brainLearn), so a later catch can't reward moves nobody made.
/ A run started with --no-learning stays that way
brainOnLearning:{[m] watching:: not m`on; noLearning:: watching|neverLearns; .brain.hebbEnabled: not noLearning;}

/ A catch: the rate counter's record and the success pathway boost (the last CATCH_WINDOW bars' routes)
brainOnAte:{[m]
  catchesThisEpoch+:1i;
  bAte:: 1b;
  catchTs[catchHead]: m`bar;
  catchHead:: `int$(catchHead+1i) mod MAX_CATCHES_IN_WINDOW;
  if[catchCount<MAX_CATCHES_IN_WINDOW; catchCount+:1i];
  / SUCCESS PATHWAY BOOST: reinforce the catching bar and the 19 before it in history (fold to accumulate)
  / History was already written for this bar, so slot histIdx-1 holds the current bar and boostSlots counts back
  / from the bar that made the catch. Off with --no-learning (F21: it used to
  / run anyway) and in a FLEE world, where catching is the opposite of the goal (G.4).
  if[CATCH_REWARD=`one; brainFeast m`bar];
  if[(CATCH_REWARD=`legacy)&(not noLearning)&not fleeNow;
    .watch.lesson[`catch;TIME_STRETCH*CATCH_WINDOW];
    prim[`syns]: ({[histBuf;syns;i]
      $[DEPTH_ACTIVE; .syn.applySparseScaleR[syns;histBuf[i];CATCH_MULT;depthER]; .syn.applySparseScale[syns;histBuf[i];CATCH_MULT]]
      }[hist]/)[prim`syns;boostSlots m`bar]];
  }

/ ONE REWARD FOR A CATCH (credit-trace plan §2c). The user, 2026-12-26: "Everything should be strengthened when it comes from
/ the point of view of the cat having a full stomach ... it will remember whatever actions or inaction it needed to execute."
/ The meal of bar b strengthens every route used on the hunt that led to it, as far back as the reward brain said in that
/ bar, and as strongly. Each use counts the same: towards the mouse, away from it, with the mouse hidden, in a bar without a
/ move, whether its energy came out or stayed inside. Then a new hunt begins, with the bars after b (a catch can be heard late)
brainFeast:{[b]
  n: 0|(count hunt)-huntAt-b;                  / the hunt up to bar b
  led: n#hunt; hunt:: n _ hunt;
  if[(0=n)|noLearning|fleeNow; :()];
  i: first boostSlots b;
  far: `long$ceiling n*HUNT_SHARE recReach i;
  .watch.lesson[`catch;far];
  uses: HUNT_USES&count each group raze neg[far]#led;
  if[0=count uses; :()];
  flat: .syn.flat prim`syns; idx: key uses;
  scale: CATCH_MULT xexp (value uses)*(recMag i)*$[DEPTH_ACTIVE; depthER .syn.rowOf[prim`syns;idx]; 1f];
  flat[idx]: .syn.MAX_STRENGTH & `int$(`float$.syn.MAX_STRENGTH) & flat[idx]*scale;
  prim[`syns]: .syn.asWas[prim`syns;flat];
  }

/ history slots of bar b and the bars before it, TIME_STRETCH*CATCH_WINDOW in all (fewer when b is so old that they are overwritten).
/ j is slots back from the write head (1 = current bar); q's mod is floored
boostSlots:{[b] j: (bNow-b)+1i+til TIME_STRETCH*CATCH_WINDOW; `int$(histIdx-j where j<=HISTORY_SIZE) mod HISTORY_SIZE}

/ W.5 dog: touching it punishes the last 20 bars' routes (inverse of the catch boost)
brainOnBitten:{[m]
  if[not noLearning;
    prim[`syns]: ({[histBuf;syns;i] u: histBuf[i];
      $[DEPTH_ACTIVE; .syn.applySparseScaleR[syns;u;1f%CATCH_MULT;depthER]; .syn.applySparseScale[syns;u;1f%CATCH_MULT]]}[hist]/)[prim`syns;boostSlots m`bar]];
  }

/ The body moved: the move judged by the world. cos: its cosine to the mouse it was aimed at (null when the cat was on
/ it); dot: the unnormalised move on that direction; dist: the distance after the move; dogCos, dogDist: the move's
/ cosine to the dog and the dog's distance before it (null without a dog); blocked: a wall stopped it
brainOnJudged:{[j]
  / the judged bar: its routes, action, and what it saw (the current bar's when the world answers before the next bar)
  i: first boostSlots j`bar;
  jSu:: hist i; jAction:: recAction i; jVisible:: recVisible i; jGoal:: recGoal i; jDog:: recDog i;
  lastMoveSlot:: jAction;   / --efference: what the brain commanded, now that it moved the body
  / a catch restarts the adaptive threshold's progress clock from the new mouse's distance
  if[bAte; bestDist:: j`dist; barsSinceProgress:: 0i; bAte:: 0b];
  / W.5 dog, with --dog-lesson near: moving towards it while it is within DOG_NEAR is punished like a wrong move
  if[(DOG_LESSON=`near) & (not noLearning) & (not null j`dogDist) & (j[`dogDist]<DOG_NEAR) & (j[`dogDist]>0.001) & jDog>=0i;
    if[0.5<j`dogCos;
      prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;jSu;STEPS_PER_BAR;1i;depthLamR];
        .syn.applySparsePunishNL[prim`syns;jSu;STEPS_PER_BAR;1i;REWARD_SCALE]]]];
  / A wall hurts (user, 2026-12-25: "moving into the wall should be ... like a punishment, a pain element"): a move that a
  / wall stopped is punished like a wrong one, whether or not the mouse is in sight, and is never rewarded for its
  / direction. Brushing a wall costs nothing. Without this a push into a wall trains the next one: every used route
  / gains a little (Hebb), and the blocked whisker lights the input above that same direction.
  hurts: j[`blocked] & WALL_PUNISH>0i;
  if[hurts & (not noLearning) & not noDirectRewards;
    .watch.lesson[`wall;WALL_PUNISH];
    / the pulls that went into the wall are hurt; one that pulled along it or off it is spared. A world that doesn't say where
    / the wall is (tapes from before 2026-12-26): it lies the way the cat was sent
    pain: $[CREDIT=`shared; jSu; .syn.sparseUsage raze value ((key ps) where 0.001<cosTurn (key ps)-recHeading[i]^j`wall)#ps: jPulls[]];
    hurtRoutes[pain;WALL_PUNISH];
    if[(PULL_AWAY>0i)&CREDIT=`own; away: raze value ((key ps) where -0.001>cosTurn (key ps)-recHeading[i]^j`wall)#ps: jPulls[];
      if[count away; .watch.lesson[`reinforce;PULL_AWAY]; reinforceRoutes[.syn.sparseUsage away;PULL_AWAY]]];
    hurtBar:: j`bar; hurtWall:: recHeading[i]^j`wall];
  if[hurts & (not noLearning) & not noDirectRewards;
    lastRewDir:: NO_DIR; momStreak:: 0i];
  if[(RELIEF>0i) & (not hurts) & (not noLearning) & (j[`bar]-hurtBar) within 1,TIME_STRETCH;
    hurtBar:: 0Wi;
    ps: jPulls[]; free: raze value ((key ps) where 0.001>=cosTurn (key ps)-hurtWall)#ps;
    if[count free; .watch.lesson[`reinforce;RELIEF]; reinforceRoutes[.syn.sparseUsage free;RELIEF]]];
  if[not null j`cos; brainDirect[j;hurts]];
  if[(LET_GO_GAIN>0f)&LET_GO&(not noLearning)&(not noDirectRewards)&jVisible&MOVE_REWARD=`on;
    / the units a whole move lacked, shared out over the units let go: among walls each of 30 is hardly to blame, in the open one of 2 is
    blame: 1f&(.trinary.HIGH-recDist i)%1|recGone i;
    if[(blame>0f)&0<recGone i; jPulls[];
      if[count jGone; .watch.lesson[`punish;1i];
        prim[`syns]: .syn.applySparsePunishNR[prim`syns;.syn.sparseUsage jGone;STEPS_PER_BAR;1i;LET_GO_GAIN*blame*$[DEPTH_ACTIVE; depthLamR; (count prim`br)#REWARD_SCALE]]]]];
  }

/ The cosine of a turn of x slots (45 degrees each)
cosTurn:{[x] cos x*0.25*acos -1}
/ The judged bar's pulls: direction (in slots, after the wiring) -> the routes whose energy pulled that way
jPulls:{[] p: .trace.pulls[TRACE_SHAPE;.syn.usageIndices jSu]; jGone:: p .trace.GONE; p: (enlist .trace.GONE) _ p; (wiringAngle key p)!value p}
punishRoutes:{[su;n] prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;su;STEPS_PER_BAR;n;depthLamR];
  .syn.applySparsePunishNL[prim`syns;su;STEPS_PER_BAR;n;REWARD_SCALE]];}
/ What a wall does to the routes that went into it (--wall-pain)
hurtRoutes:{[su;n]
  if[WALL_PAIN=`rows; :punishRoutes[su;n]];
  if[WALL_PAIN=`net;
    flat: .syn.flat prim`syns; idx: .syn.usageIndices su;
    flat[idx]: .syn.MIN_STRENGTH | flat[idx]-.brain.HEBB;       / what this use has just added
    prim[`syns]: .syn.asWas[prim`syns;flat]];
  prim[`syns]: .syn.applySparsePunishNL[prim`syns;su;STEPS_PER_BAR;n;REWARD_SCALE];}
reinforceRoutes:{[su;n] prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparseReinforceNR[prim`syns;su;STEPS_PER_BAR;n;depthLamR];
  .syn.applySparseReinforceNL[prim`syns;su;STEPS_PER_BAR;n;REWARD_SCALE]];}
/ --credit own: each pull learns from its own direction to the mouse. The world says which way the move went (cos, sin);
/ a pull lies as many degrees from the move as its slot does
brainOwn:{[j;i]
  ps: jPulls[]; turn: cosTurn (key ps)-recHeading i; side: sin (0.25*acos -1)*(key ps)-recHeading i;
  g: jGoal*(j[`cos]*turn)-j[`sin]*side;
  g-: LACKING*turn;
  if[not null PULL_COST;
    n: `int$PULL_GAIN*g-PULL_COST;
    :{[su;n] su: .syn.sparseUsage su; $[n>0i; [.watch.lesson[`reinforce;n]; reinforceRoutes[su;n]]; n<0i; [.watch.lesson[`punish;neg n]; punishRoutes[su;neg n]]; 0]}'[value ps;n]];
  {[su;g] su: .syn.sparseUsage su;
    if[(LACKING>0f)&LACK_MIN>abs g; :()];
    $[g>$[LACKING>0f; 0f; adaptThresh]; [n: `int$1+3*1f&g; .watch.lesson[`reinforce;n]; reinforceRoutes[su;n]];
      [n: 1i^PUNISH_CALLS; .watch.lesson[`punish;n]; punishRoutes[su;n]]]}'[value ps;g];
  }

/ ---- DIRECTION-BASED REWARD ----
brainDirect:{[j;hurts]
  currDist: j`dist;
  / Default: the move vector is not normalised (length 5-14), so dotP is not a cosine,
  / adaptThresh (0.6-0.85) is not a real cone, and one good move fires ~15 reinforce calls
  / (F10). --cos-reward normalises the move, so dotP is the cosine of the angle to the mouse:
  / adaptThresh becomes a true cone and round(1+3*dotP) gives 1-4 calls.
  dotP: $[cosReward; j`cos; j`dot];

  / Track directionality
  totalMoves+:1i;
  $[dotP>0.01;  [movesTowards+:1i; towardsEpoch+:1i];
    dotP<-0.01; [movesAway+:1i;    awayEpoch+:1i];
                [movesPerp+:1i;    perpEpoch+:1i]];

  / Adaptive threshold update
  barsSinceProgress+:1i;
  if[barsSinceProgress>=PROGRESS_INTERVAL;
    $[currDist<bestDist*0.9;
      [adaptThresh:: THRESH_MAX & adaptThresh+0.03;
       bestDist:: currDist; barsSinceProgress:: 0i];
      barsSinceProgress>=2i*PROGRESS_INTERVAL;
      [adaptThresh:: THRESH_MIN | adaptThresh-0.02;
       barsSinceProgress:: PROGRESS_INTERVAL];
      0]];

  / Momentum tracking
  $[jAction=lastRewDir; [momStreak+:1i]; [momStreak:: 0i]];
  momBonus: `int$ 4i & 1i+momStreak div TIME_STRETCH;

  / Direction multiplier
  / Goal-relative direction score: equals dotP when chasing; negated in a FLEE world (G.4)
  goalDot: jGoal*dotP;
  dirMult: $[goalDot>adaptThresh; 0.5+1.5*goalDot; 1.0];

  / Progressive punishment epoch scaling
  epochProg: `float$currentEpoch % numEpochs;

  / Phase W: with --hidden-reward none there is no direct reward while the mouse is hidden
  / A move that hurt has had its lesson
  dirReward: (not hurts)&(MOVE_REWARD=`on)&(not noLearning)&(not noDirectRewards)&jVisible|HIDDEN_REWARD=`cos;

  / G.R2 policy-gradient direct reward (replaces the threshold/count rule below when on)
  if[dirReward&pgUpdate;
    pgR: jGoal*j`cos;                                 / the move cosine x the goal (G.4)
    pgDelta: $[rpe; pgR-rBar; pgR];
    prim[`syns]: .syn.applySparsePG[prim`syns;jSu;.dirs.vBias;PG_ETA;pgDelta];
    if[rpe; rBar+: RPE_RATE*pgR-rBar]];

  own: (CREDIT=`own)&not null j`sin;     / (tapes from before 2026-12-26 do not say on which side of the mouse the move went)
  if[dirReward&(not pgUpdate)&own; brainOwn[j;first boostSlots j`bar]];
  if[dirReward&(not pgUpdate)&not own;
    / Reward: accurate direction; Punish: wrong/perpendicular direction
    $[goalDot>adaptThresh;
      [reinforceCalls:`int$`float$dirMult*2.0;
       reinforceCalls+:momBonus-1i;
       .watch.lesson[`reinforce;reinforceCalls];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparseReinforceNR[prim`syns;jSu;STEPS_PER_BAR;reinforceCalls;depthLamR];
         .syn.applySparseReinforceNL[prim`syns;jSu;STEPS_PER_BAR;reinforceCalls;REWARD_SCALE]];
       lastRewDir:: jAction];
      / Bad move. --punish-calls N (catch-rate plan): N calls from bar 1, so a wrong route's punishment
      / can beat the reinforcement every used route gets (nP > C, CATCH_RATE_ANALYSIS.md §3.1)
      goalDot<-0.01;
      [punishCalls:$[null PUNISH_CALLS; `int$1.0+epochProg*2.0; PUNISH_CALLS];
       .watch.lesson[`punish;punishCalls];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;jSu;STEPS_PER_BAR;punishCalls;depthLamR];
         .syn.applySparsePunishNL[prim`syns;jSu;STEPS_PER_BAR;punishCalls;REWARD_SCALE]];
       lastRewDir:: NO_DIR; momStreak:: 0i];
      / Neutral move: 1 call from bar 2,001 by default; with --punish-calls, N calls from bar 1
      (currentEpoch>0i)|not null PUNISH_CALLS;
      [.watch.lesson[`punish;$[null PUNISH_CALLS;1i;PUNISH_CALLS]];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;jSu;STEPS_PER_BAR;$[null PUNISH_CALLS;1i;PUNISH_CALLS];depthLamR];
         .syn.applySparsePunishNL[prim`syns;jSu;STEPS_PER_BAR;$[null PUNISH_CALLS;1i;PUNISH_CALLS];REWARD_SCALE]];
       lastRewDir:: NO_DIR; momStreak:: 0i];
      0]];
  }

/ Every name the brain side owns (state and settings; test_split.q)
BRAIN_NAMES: `TIME_STRETCH`bGoal`fleeNow`bVisible`bVision`bDogVision`bestDist`epochCatches`epochTowards`epochAway`epochPerp`currentEpoch,
  `EYES`EYE_OUTPUTS`SIGHT_LEN`SENSE_BRAINS`SENSE_TOPS`CENTRAL_COLS`NET`SCALE_NET`BLOCKS`unitsLost`DRAIN`catchesThisEpoch`towardsEpoch`awayEpoch`perpEpoch`rateCounter`catchTs`catchCount`RATE_WINDOW`satCell`satCells,
  `metaBr`META_IN_LEN`DEPTH_ACTIVE`DEPTH_UPDATE`depthA`SCALE_GEOM`prim`DEPTH_LAB`depthLamR`REWARD_SCALE`DEPTH_GAMMA,
  `depthER`depthLog`MODULAR`sightB`SENSE_ROWS`SENSE_COLS`COLS`SENSES`SIGHT_COLS`TOUCH_COLS`MOVE_LEN`FREE_TOP`IN_OFF`OUT_OFF`OUT_LEN`touchB`CENTRAL_ROWS`DOG_LABEL`noTouch,
  `META_ENTRY`META_WHEN`sideMetaInp`META_INPUT_OFFSET`brainPressure`META_LABEL`efference`lastMoveSlot`STEPS_PER_BAR,
  `SIGHT_LABEL`TOUCH_LABEL`META_OUT_LEN`META_SCHED`ablateMeta`META_INPUT_MAP_LEN`overflow`OVERFLOW_OFFSET,
  `OVERFLOW_MAP_LEN`temporalScope`magnitude`CATCH_REWARD`HUNT_SHARE`HUNT_USES`HUNT_MAX`hunt`huntAt`recReach`recMag`recHeading`CREDIT`TRACE_SHAPE`MOVE_REWARD`STRAT_SCOPE_MIN`STRAT_SCOPE_MAX`STRAT_SCOPE_PER_OUT`STRAT_MAG_MIN,
  `noLearning`noDirectRewards`STRAT_GATE`noMetaRewards`HISTORY_SIZE`STRAT_MULT`histIdx`hist`META_REWARD_STEPS,
  `twoTS`slowM`TAU_FAST`TAU_SLOW`PRIM_DECAY`outAction`heading`STEER`NO_DIR`moveDist`brainEnergy`outEnergy`logState,
  `lastSeenSlice`stBr`stInc`stSeen`stVis`wiringAngle`bAte`catchHead`MAX_CATCHES_IN_WINDOW`CATCH_MULT`CATCH_WINDOW,
  `watching`neverLearns`bNow`recAction`recVisible`recGoal`recDog`eventLate`eventsLost`jSu`jAction`jVisible`jGoal`jDog,
  `DOG_NEAR`barsSinceProgress`cosReward`totalMoves`movesTowards`movesAway`movesPerp`PROGRESS_INTERVAL`adaptThresh,
  `THRESH_MAX`THRESH_MIN`lastRewDir`momStreak`numEpochs`HIDDEN_REWARD`pgUpdate`rpe`rBar`PG_ETA`RPE_RATE`PUNISH_CALLS`WALL_PUNISH`WALL_PAIN`RELIEF`PULL_AWAY`LACKING`LACK_MIN`PULL_COST`PULL_GAIN`unitsGone`LET_GO`LET_GO_GAIN`recGone`barGone`recDist`jGone`DOG_LESSON`hurtBar`hurtWall
