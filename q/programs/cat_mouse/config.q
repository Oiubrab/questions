/ cat_mouse.q part: command-line flags: parse, validate, defaults
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ PARSE COMMAND LINE ARGUMENTS (flags documented at top of file)
/ ================================================================
args: .z.x
KNOWN_FLAGS: ("--seed";"--bars";"--output-dir";"--load-weights";
              "--meta-only";"--no-direct-rewards";"--no-meta-rewards";"--ablate-meta";"--no-learning";"--cos-reward";"--reward-scale";"--pg-update";"--pg-eta";"--rpe";"--rpe-rate";"--hebb";"--weight-ratio";"--wiring";"--hidden-reward";"--efference";
              "--raw-dot-reward";"--steer";"--random-tie";"--sat-edges";"--lesion";"--log-state";"--single-brain";"--central-rows";"--no-touch";"--meta-entry";"--meta-when";
              "--two-timescale";"--tau-fast";"--tau-slow";
              "--catch-reward";"--hunt-memory";"--move-reward";"--credit";
              "--punish-calls";"--wall-punish";"--wall-pain";"--relief";"--dog-lesson";"--strategic-gate";"--floor";"--decay-mult";"--steps-per-bar";"--separation-margin";"--hebb-margin";"--catch-ref";
              "--depth-scaling";"--depth-gamma";"--depth-update";"--timing-log";
              "--record-senses";"--senses-from";"--external-world";"--port";"--connect-timeout-s";"--time-stretch")
/ Fail on typos: a misspelt ablation flag would otherwise silently run the control arm
badFlags: (args where args like "--*") except KNOWN_FLAGS
if[count badFlags; -2 "Unknown flag(s): ",", " sv badFlags; exit 1]
flagVal:{[f] i: first where args like f; $[null i; ""; args i+1]}
hasFlag:{[f] any args like f}
/ Where the brain's senses come from (viewer plan G1.2, G1.3): a world in another process that connects to this one
/ (Godot), or a tape of an earlier run (no world at all)
recordFile: flagVal "--record-senses"; recording: hasFlag "--record-senses"
tapeFile: flagVal "--senses-from"; fromTape: hasFlag "--senses-from"
if[recording & 0=count recordFile; -2 "--record-senses needs a file"; exit 1]
if[fromTape & 0=count tapeFile; -2 "--senses-from needs a file"; exit 1]
if[recording & fromTape; -2 "--record-senses with --senses-from would only copy the tape"; exit 1]
external: hasFlag "--external-world"
if[external & fromTape; -2 "--external-world and --senses-from are two sources of senses: choose one"; exit 1]
if[(hasFlag "--port") & not external; -2 "--port needs --external-world"; exit 1]
PORT: $[count flagVal "--port"; "I"$flagVal "--port"; 5100i]
if[(null PORT)|not PORT within 0 65535i; -2 "--port must be a port number (1-65535), or 0 for any free one"; exit 1]
/ a brain nobody connects to leaves, so a world that dies while starting doesn't leave one behind
CONNECT_TIMEOUT_S: $[count flagVal "--connect-timeout-s"; "I"$flagVal "--connect-timeout-s"; 120i]
if[(null CONNECT_TIMEOUT_S)|CONNECT_TIMEOUT_S<0i; -2 "--connect-timeout-s must be 0 (wait for ever) or a number of seconds"; exit 1]
/ --time-stretch F: the world asks for F times as many moves in the same time as the brain's constants were found with
/ (10 a second). Every window counted in moves grows by F, so it spans the same time; nothing else changes (viewer plan §10.3)
TIME_STRETCH: $[hasFlag "--time-stretch"; "I"$flagVal "--time-stretch"; 1i]
if[(null TIME_STRETCH)|TIME_STRETCH<1i; -2 "--time-stretch must be a positive integer"; exit 1]
/ The tape: a header line (the recorded run's seed and flags), then every message the brain took, in order
if[fromTape;
  tapeLines: @[read0;hsym `$tapeFile;{-2 "--senses-from: cannot read ",tapeFile," (",x,")"; exit 1}];
  tapeHead: @[.wire.parse0;first tapeLines;{-2 "--senses-from: ",tapeFile," is not a sense tape: ",x; exit 1}];
  if[not "tape"~tapeHead`t; -2 "--senses-from: ",tapeFile," is not a sense tape"; exit 1];
  tapeMsgs: @[.wire.decode';1_tapeLines;{-2 "--senses-from: ",x; exit 1}];
  tapeBars: `int$sum `senses=tapeMsgs@\:`t]
/ Seed: --seed N (preferred) or first positional arg that is not a flag; from a tape, the recorded run's unless given
userSeed: $[count flagVal "--seed"; "I"$flagVal "--seed";
  fromTape; `int$tapeHead`seed;
  (0<count args) & not (first args) like "--*"; "I"$first args;
  1i|`int$.z.t]
if[(null userSeed)|userSeed=0i; -2 "--seed must be a whole number other than 0 (q's random generator has no seed 0)"; exit 1]
/ Bars override
MAX_BARS_ARG: $[count flagVal "--bars"; "I"$flagVal "--bars"; 0Ni]
if[fromTape;
  if[MAX_BARS_ARG>tapeBars; -2 "--bars ",(string MAX_BARS_ARG),": the tape holds ",(string tapeBars)," bars"; exit 1];
  if[null MAX_BARS_ARG; MAX_BARS_ARG: tapeBars]]
loadWeights: hasFlag "--load-weights"
weightFile: flagVal "--load-weights"
noDirectRewards: (hasFlag "--no-direct-rewards") | hasFlag "--meta-only"
noMetaRewards: hasFlag "--no-meta-rewards"
ablateMeta: hasFlag "--ablate-meta"
noLearning: hasFlag "--no-learning"
/ G.3(a) cosine reward: the default since 2026-10-29 (user-approved defaults milestone)
if[(hasFlag "--cos-reward") & hasFlag "--raw-dot-reward"; -2 "--cos-reward and --raw-dot-reward conflict"; exit 1]
cosReward: not hasFlag "--raw-dot-reward"
/ Output wiring (§7 decision 6). The grid order sends an untrained brain's vision slices 0/1 the
/ most wrong way, which the wrapped world exposes (REVIVAL_PLAN.md §6).
WIRING: $[count flagVal "--wiring"; `$flagVal "--wiring"; `angle]
if[not WIRING in `grid`angle`random; -2 "--wiring must be grid, angle or random"; exit 1]
/ Reward while the mouse is hidden: none (user, 2026-11-02, obstacles plan §7 decision 1)
HIDDEN_REWARD: $[count flagVal "--hidden-reward"; `$flagVal "--hidden-reward"; `none]
if[not HIDDEN_REWARD in `cos`none; -2 "--hidden-reward must be cos or none"; exit 1]
/ W.1b internal input (user, 2026-10-29): "a real organic brain is always receiving input ... not
/ just from the outside world, but from itself internally." Without it, a cat that can't see the
/ mouse and has no recent catch gets no input at all and stops (F22). Each channel is opt-in so it
/ can be measured and ablated on its own.
efference: hasFlag "--efference"
/ --spontaneous (random resting activity) was removed on 2026-11-03 at the user's request: at P = 0.05 it
/ swamped vision (researchNotes/OBSTACLES_RESULTS.md). Its replacement, a sparse clock-like input at a
/ fixed spot, is METRONOME_PLAN.md (branch metronome). An old --spontaneous now aborts as an unknown flag.
/ How the outputs make the move (credit-trace plan §2d; the user, 2026-12-26: "we respect any energy that gets to the
/ output"). average: every output pulls its way, by its units, and the cat goes where they pull together, in any direction.
/ The old rules follow the fullest slot alone; when several are as full, lowest took the lowest slot number (until
/ 2026-12-26; it decided three moves in four) and random takes any of them (G.3c; --random-tie)
STEER: $[count flagVal "--steer"; `$flagVal "--steer"; hasFlag "--random-tie"; `random; `average]
if[not STEER in `average`lowest`random; -2 "--steer must be average, lowest or random"; exit 1]
if[(hasFlag "--random-tie") & not STEER=`random; -2 "--random-tie is --steer random: give one of them"; exit 1]
randomTie: STEER=`random
/ W.5 the dog: the label its light enters sight with, and how near it must be for a move towards it to be punished
DOG_LABEL: 6i; DOG_NEAR: 25f
/ I.2, I.4 probes
lesionSpec: flagVal "--lesion"
logState: hasFlag "--log-state"
/ Viewer plan §4.1: each bar's compute time (wall clock, microseconds) to timing_log.csv; reads the clock only
timingLog: hasFlag "--timing-log"
/ O.4: satiety scale edges between the 5 meta input cells (starving .. full)
if[count flagVal "--sat-edges";
  .brain.SAT_EDGES: "F"$"," vs flagVal "--sat-edges";
  if[(4<>count .brain.SAT_EDGES)|(any null .brain.SAT_EDGES)|(any .brain.SAT_EDGES<=0f)|any 0>=1_deltas .brain.SAT_EDGES;
    -2 "--sat-edges must be 4 increasing positive numbers"; exit 1]]
/ Modular brain (obstacles plan W.4, user 2026-11-02): sight, touch and reward brains feed a central brain
MODULAR: not hasFlag "--single-brain"
SENSE_ROWS: 3i
/ Null unless given: params.q then makes it as tall as what enters at its side needs
CENTRAL_ROWS: $[count flagVal "--central-rows"; "I"$flagVal "--central-rows"; 0Ni]
if[(hasFlag "--central-rows") & null CENTRAL_ROWS; -2 "--central-rows must be a whole number"; exit 1]
noTouch: hasFlag "--no-touch"
META_ENTRY: $[count flagVal "--meta-entry"; `$flagVal "--meta-entry"; `right]
if[not META_ENTRY in `right`top`none; -2 "--meta-entry must be right, top or none"; exit 1]
/ When it enters (credit-trace plan §2d): idle (default since 2026-12-26): only in a bar in which the cat senses no mouse, dog
/ or wall, so that it makes the cat roam and doesn't bend a chase; or always, as before
META_WHEN: $[count flagVal "--meta-when"; `$flagVal "--meta-when"; `idle]
if[not META_WHEN in `always`idle; -2 "--meta-when must be always or idle"; exit 1]
if[(count lesionSpec) & not noLearning; -2 "--lesion needs --no-learning (learning would restore the routes)"; exit 1]
if[(not MODULAR) & any hasFlag each ("--central-rows";"--no-touch";"--meta-entry"); -2 "--central-rows, --no-touch and --meta-entry need the modular brain (not --single-brain)"; exit 1]
SIGHT_LABEL: 7i; TOUCH_LABEL: 6i; META_LABEL: 8i   / incoming-direction labels into the central brain
VISION_LABEL: 7i                              / label of vision entering the top row (.brain.copyInputToTopRow)
/ G.R5 two-timescale weights (synaptic consolidation): see .syn.relaxDecay / .syn.consolidate
twoTS: hasFlag "--two-timescale"
TAU_FAST: $[count flagVal "--tau-fast"; "F"$flagVal "--tau-fast"; 80f]
TAU_SLOW: $[count flagVal "--tau-slow"; "F"$flagVal "--tau-slow"; 200f]
if[(null TAU_FAST)|TAU_FAST<2f; -2 "--tau-fast must be at least 2 decay periods"; exit 1]
if[(null TAU_SLOW)|TAU_SLOW<1f; -2 "--tau-slow must be at least 1 decay period"; exit 1]
if[((hasFlag "--tau-fast")|hasFlag "--tau-slow") & not twoTS; -2 "--tau-fast/--tau-slow need --two-timescale"; exit 1]
/ G.R4 bounded weights (MAX-MIN Ant System): cap/floor ratio. With the default 80,000:1 a floor route
/ next to a capped one is chosen ~0.001% of the time, so old habits are slow to un-learn. Lowering R
/ guarantees every route a minimum chance. Initial weights are 25-1000, so R must be >= 40.
/ Catch-rate plan (plans/completed/CATCH_RATE_PLAN.md; default since 2026-11-08): the weight floor, 100 (original 25).
/ A higher floor keeps punished routes more available (spontaneity), but re-learning needs
/ ln(1 + hebb/floor) > punish log-step per bar (CATCH_RATE_ANALYSIS.md §3.2): 100 is about half that limit at hebb 250
/ and 4 punish calls. Initial weights stay 25-1000 (.syn.INIT_MIN); the floor applies from the first decay.
FLOOR: $[count flagVal "--floor"; "I"$flagVal "--floor"; 100i]
if[(null FLOOR)|(FLOOR<1i)|FLOOR>=.syn.MAX_INIT; -2 "--floor must be an integer from 1 to ",(string .syn.MAX_INIT-1i); exit 1]
.syn.MIN_STRENGTH: FLOOR
/ G.R4 bounded weights: the cap stays at .syn.MAX_STRENGTH (2,000,000) whatever the floor, unless --weight-ratio R sets
/ it to R x floor. WEIGHT_RATIO records cap/floor (20,000 by default; 80,000 at the original floor 25).
if[hasFlag "--weight-ratio";
  WR_ARG: "F"$flagVal "--weight-ratio";
  if[(null WR_ARG)|.syn.MAX_INIT>WR_ARG*FLOOR; -2 "--weight-ratio x floor must be >= ",(string .syn.MAX_INIT)," (initial weights go up to it): ratio >= 40 at floor 25"; exit 1];
  .syn.MAX_STRENGTH: `int$WR_ARG*.syn.MIN_STRENGTH]
WEIGHT_RATIO: (`float$.syn.MAX_STRENGTH)%.syn.MIN_STRENGTH
/ Catch-rate plan (default 0.5 since 2026-11-08; original 1): decay strength of the primary brain. Each decay period (5 bars) multiplies a weight by
/ 1 - D*(1-u), u = DECAY_LO + DECAY_SPAN*U(0,1), so D scales the loss (D = 0.5 halves it). The meta-brain's decay is
/ unchanged (the plan's model has no meta-brain; plan §7 decision 3). D = 1 uses the original constants exactly.
/ Unless given, it is derived in params.q (0.5 per slice visit: 0.5 x 8 / vision slices; CONSTANT_SCALING.md §5).
DECAY_MULT: $[count flagVal "--decay-mult"; "F"$flagVal "--decay-mult"; 0n]
if[(hasFlag "--decay-mult") & (null DECAY_MULT)|(DECAY_MULT<0f)|DECAY_MULT>1f%1f-.syn.DECAY_LO; -2 "--decay-mult must be from 0 to ",string 1f%1f-.syn.DECAY_LO; exit 1]
if[twoTS & hasFlag "--decay-mult"; -2 "--decay-mult doesn't apply with --two-timescale (it relaxes towards the slow memory instead)"; exit 1]
/ Catch-rate plan: punishment and the strategic gate (CATCH_RATE_ANALYSIS.md §3.1: a wrong route only falls if its
/ punishment beats the reinforcement every used route gets, nP > C).
/ --punish-calls N: neutral and bad moves both get N punish calls, from bar 1 (default 4 since 2026-11-08: 4 x 0.21 beats
/ the common-mode gain of about 0.64-0.72). --punish-calls legacy (PUNISH_CALLS null) restores the original rule: bad
/ moves 1 + 2*epoch/numEpochs calls, neutral moves 1 call from bar 2,001.
/ Unless given, derived in params.q from the separation condition (CONSTANT_SCALING.md §3): 4 for today's brain.
PUNISH_RULE: $[not count flagVal "--punish-calls"; `derived; "legacy"~flagVal "--punish-calls"; `legacy; `fixed]
PUNISH_CALLS: $[PUNISH_RULE=`fixed; "I"$flagVal "--punish-calls"; 0Ni]
if[external & (PUNISH_RULE=`legacy) & null MAX_BARS_ARG; -2 "--punish-calls legacy grows with the share of the run done, so with --external-world it needs --bars"; exit 1]
if[(hasFlag "--punish-calls") & (not "legacy"~flagVal "--punish-calls") & (null PUNISH_CALLS)|PUNISH_CALLS<1i; -2 "--punish-calls must be a positive integer or legacy"; exit 1]
/ --wall-punish N: a move that a wall stopped gets N punish calls (0: walls cost nothing, as before 2026-12-25). Unless given,
/ as many as a wrong move (params.q)
WALL_PUNISH: $[hasFlag "--wall-punish"; "I"$flagVal "--wall-punish"; 0Ni]
if[(hasFlag "--wall-punish") & (null WALL_PUNISH)|WALL_PUNISH<0i; -2 "--wall-punish must be 0 or a positive integer"; exit 1]
/ --wall-pain: how that punishment is measured out (vision plan V.W1). rows: as a wrong move's, less where a row's choices don't
/ matter yet (Phase D). full: the same in every row. net: full, and on top of what the same use has just added, so that a
/ painful use always leaves a route weaker than it was. Use itself is rewarded as ever
WALL_PAIN: $[count flagVal "--wall-pain"; `$flagVal "--wall-pain"; `rows]
if[not WALL_PAIN in `rows`full`net; -2 "--wall-pain must be rows, full or net"; exit 1]
/ --relief N: the end of pain is good. The first free move after a hit strengthens what pulled along the wall or off it, by N
/ reinforce calls (0: none). Pain says only what not to do; without this nothing taught the cat what to do at a wall instead, and
/ its whiskers kept sending it there for life. Default 4 since 2026-12-26: whiskers point away from walls in 15 of 16 cats, where
/ 2 is too weak once there is a dog (vision plan §8.7)
RELIEF: $[count flagVal "--relief"; "I"$flagVal "--relief"; 4i]
if[(null RELIEF)|RELIEF<0i; -2 "--relief must be 0 or a positive integer"; exit 1]
/ --dog-lesson bite (default; the user, 2026-12-26: "the bite alone is fine") | near: what teaches the cat about dogs. near: also a
/ punishment for each move towards one within DOG_NEAR, which the world measures for it, as before
DOG_LESSON: $[count flagVal "--dog-lesson"; `$flagVal "--dog-lesson"; `bite]
if[not DOG_LESSON in `bite`near; -2 "--dog-lesson must be bite or near"; exit 1]
/ --strategic-gate N: strategic reinforcement needs at least N catches in the last RATE_WINDOW (200) bars (default 3)
STRAT_GATE: $[count flagVal "--strategic-gate"; "I"$flagVal "--strategic-gate"; 3i]
if[(null STRAT_GATE)|STRAT_GATE<1i; -2 "--strategic-gate must be a positive integer"; exit 1]
/ G.3(b): rewards multiply weights, so they are steps in log space (reinforce +0.80, punish -0.84,
/ catch boost +0.41 per bar, strategic +0.095*m per lookback bar). REWARD_SCALE multiplies every
/ primary-brain step by L, keeping the same RNG draws; 1 is the original behaviour exactly.
REWARD_SCALE: $[count flagVal "--reward-scale"; "F"$flagVal "--reward-scale"; 0.25]
if[(null REWARD_SCALE)|REWARD_SCALE<=0f; -2 "--reward-scale must be a positive number"; exit 1]
CATCH_BOOST: 1.5                               / catch boost multiplier per history bar, before the reward scale
CATCH_MULT: .syn.scaleMult[CATCH_BOOST;REWARD_SCALE]
/ The reward for a catch (credit-trace plan §2c; the user, 2026-12-26). one: a meal strengthens every route the cat used on
/ the hunt that led to it, moves away and stillness included; the reward brain sets how much of the hunt and how strongly
/ (brainFeast in brain_side.q). legacy: the two rewards of before, a fixed boost over the last 20 bars at a catch and a
/ strategic one every bar once there were 3 catches in 200
CATCH_REWARD: $[count flagVal "--catch-reward"; `$flagVal "--catch-reward"; `one]
if[not CATCH_REWARD in `one`legacy; -2 "--catch-reward must be one or legacy"; exit 1]
if[(CATCH_REWARD=`one) & hasFlag "--strategic-gate"; -2 "--strategic-gate belongs to --catch-reward legacy: with one reward for a catch only a catch sets it off"; exit 1]
/ --hunt-memory N: the longest hunt remembered, in reference bars of 0.1 s (default 600: a minute). A longer one keeps its end
HUNT_MEMORY: $[count flagVal "--hunt-memory"; "I"$flagVal "--hunt-memory"; 600i]
if[(null HUNT_MEMORY)|HUNT_MEMORY<1i; -2 "--hunt-memory must be a positive number of bars"; exit 1]
/ --move-reward off: no reward or punishment for the direction of a move; catches, bites and walls still teach
MOVE_REWARD: $[count flagVal "--move-reward"; `$flagVal "--move-reward"; `on]
if[not MOVE_REWARD in `on`off; -2 "--move-reward must be on or off"; exit 1]
/ --credit: which routes a move's lesson goes to (credit-trace plan C.3). shared: every route used in the bar, as before.
/ wall: a wall hurts only the pulls that went into it; along it or off it is fine (user, 2026-12-26). own (default): that, and
/ each pull is rewarded or punished for its own direction to the mouse, not for where the cat went in the end
CREDIT: $[count flagVal "--credit"; `$flagVal "--credit"; cosReward; `own; `wall]
if[not CREDIT in `shared`wall`own; -2 "--credit must be shared, wall or own"; exit 1]
if[(CREDIT=`own)&not cosReward; -2 "--credit own judges by the cosine: not with --raw-dot-reward"; exit 1]
/ G.R1/G.R2: the route choice is a softmax over ln W, so REINFORCE gives the principled update:
/ every used (cell, inDir) moves its 8 routes by PG_ETA*delta*(used - p). delta is the move's
/ cosine to the mouse (R), or with --rpe, R minus its running average rBar (better than expected).
pgUpdate: hasFlag "--pg-update"
PG_ETA: $[count flagVal "--pg-eta"; "F"$flagVal "--pg-eta"; 0.3]
rpe: hasFlag "--rpe"
RPE_RATE: $[count flagVal "--rpe-rate"; "F"$flagVal "--rpe-rate"; 0.01]
if[rpe & not pgUpdate; -2 "--rpe needs --pg-update (the baseline only applies to the policy-gradient update)"; exit 1]
if[(null PG_ETA)|PG_ETA<=0f; -2 "--pg-eta must be a positive number"; exit 1]
if[(null RPE_RATE)|(RPE_RATE<=0f)|RPE_RATE>1f; -2 "--rpe-rate must be in (0,1]"; exit 1]
rBar: 0f                                      / running average of the move cosine (--rpe)
/ G.R3: unconditional usage reinforcement per route use. It must stay > 0 (REVIVAL_PLAN.md §2
/ point 7); the tunable is its ratio to the directed reward reinforcement (--reward-scale).
/ Unless given, derived in params.q from the re-learning limit (CONSTANT_SCALING.md §4): 252 for today's brain.
.brain.HEBB: $[count flagVal "--hebb"; "I"$flagVal "--hebb"; 0Ni]
if[(hasFlag "--hebb") & (null .brain.HEBB)|.brain.HEBB<=0i; -2 "--hebb must be a positive integer (unconditional reinforcement is never removed)"; exit 1]
/ Phase R margins and references (CONSTANT_SCALING.md §8). --steps-per-bar overrides the derived steps per bar.
STEPS_ARG: $[count flagVal "--steps-per-bar"; "I"$flagVal "--steps-per-bar"; 0Ni]
if[(hasFlag "--steps-per-bar") & (null STEPS_ARG)|STEPS_ARG<1i; -2 "--steps-per-bar must be a positive integer"; exit 1]
SEP_MARGIN: $[count flagVal "--separation-margin"; "F"$flagVal "--separation-margin"; 1.1]     / punishment >= margin x common mode
HEBB_MARGIN: $[count flagVal "--hebb-margin"; "F"$flagVal "--hebb-margin"; 1.5]              / ln(1+h/floor) = margin x n P
CATCH_REF: $[count flagVal "--catch-ref"; "F"$flagVal "--catch-ref"; 0.1265]   / catches per bar of the scripted reactive cat, open world
if[(null SEP_MARGIN)|SEP_MARGIN<=0f; -2 "--separation-margin must be a positive number"; exit 1]
if[(null HEBB_MARGIN)|HEBB_MARGIN<=0f; -2 "--hebb-margin must be a positive number"; exit 1]
if[(null CATCH_REF)|CATCH_REF<0f; -2 "--catch-ref must be a non-negative number (catches per bar)"; exit 1]
/ Phase D (CATCH_RATE_PLAN.md; CONSTANT_SCALING.md §10): learning scales from the output. Every DEPTH_UPDATE bars
/ each primary row's signal strength a_r in (0,1] is measured from the current weights (.scale.rowSignal); directed
/ rewards in row r use reward scale x a_r^gamma, the strategic term and catch boost their log-steps x a_r^(1+gamma).
/ User, 2026-12-04: "Learning from the bottom up ... output is most important. And learning should scale from there."
/ A principle the user stated, so on by default; --depth-scaling off restores the Phase R behaviour exactly.
DEPTH_ON: $[count flagVal "--depth-scaling"; flagVal "--depth-scaling"; "on"]
if[not any DEPTH_ON~/:("on";"off"); -2 "--depth-scaling must be on or off"; exit 1]
DEPTH_ON: DEPTH_ON~"on"
/ gamma 1: the largest step a row can take before noise beats its signal scales with a_r (drift against diffusion, §10.1)
DEPTH_GAMMA: $[count flagVal "--depth-gamma"; "F"$flagVal "--depth-gamma"; 1f]
if[(null DEPTH_GAMMA)|DEPTH_GAMMA<0f; -2 "--depth-gamma must be a non-negative number"; exit 1]
/ 100 bars: weights change little in 100 bars; a measurement costs about 0.03 s at 9 central rows (6% of the run)
DEPTH_UPDATE: $[count flagVal "--depth-update"; "I"$flagVal "--depth-update"; 100i*TIME_STRETCH]
if[(null DEPTH_UPDATE)|DEPTH_UPDATE<1i; -2 "--depth-update must be a positive integer (bars)"; exit 1]
.brain.hebbEnabled: not noLearning
outputDir: flagVal "--output-dir"
if[0=count outputDir; outputDir: "results/seed",string userSeed]
if[not last[outputDir]="/"; outputDir,:"/"]
