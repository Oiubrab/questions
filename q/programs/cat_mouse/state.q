/ cat_mouse.q part: the brain's state: brains, history, warm start, lesions, counters
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ INITIALIZE BRAIN SYSTEMS
/ ================================================================
/ Primary brain (6x12)
prim: .engine.initSystem[ROWS;COLS;IN_LEN;MOVE_LEN;IN_OFF;OUT_OFF]
prim[`su]: .syn.emptySparseUsage[]
/ the columns beside the narrower senses are padding, at the floor from the start as .mod.stack keeps them
if[MODULAR&EYES=0; prim[`syns]: .mod.pad[COLS;8 8#.syn.MIN_STRENGTH;SENSE_COLS#/:(2*SENSE_ROWS)#prim`syns],(2*SENSE_ROWS)_prim`syns]
if[EYES>0; prim[`syns]: raze {[syns;b] .mod.pad[COLS;8 8#.syn.MIN_STRENGTH;b[2]#/:syns b[0]+til b 1]}[prim`syns] each BLOCKS]

/ Meta-brain (3x5)
metaBr: .engine.initSystem[META_ROWS;META_COLS;META_IN_LEN;META_OUT_LEN;META_IN_OFF;META_OUT_OFF]
metaBr[`su]: .syn.emptySparseUsage[]

/ Sparse synapse history: one tagged flat-index set per bar
hist: .syn.initSparseHist HISTORY_SIZE
histIdx: 0i    / write pointer into circular buffer (0-indexed)

/ Side I/O: metaBr-brain output will be stored here between bars
sideMetaInp: `int$META_INPUT_MAP_LEN#0i    / metaBr output → right col of primary brain
overflow: `int$OVERFLOW_MAP_LEN#0i        / left col of primary brain
unitsLost: 0i; unitsGone: 0i; jGone: `long$();                              / units that found their cell in the central brain full (whole eyes)

/ ================================================================
/ CATCH RATE SLIDING WINDOW (proper windowed counter)
/ ================================================================
catchTs: RATE_WINDOW#-999999i    / circular buffer of bar numbers when catches occurred
catchHead: 0i                    / write pointer
catchCount: 0i                   / number of valid entries in buffer

/ ================================================================
/ LOAD WEIGHTS (if --load-weights provided)
/ ================================================================
/ Format (written by SAVE BINARY WEIGHTS at the end of a run):
/   (prim syns; meta syns; prim br; prim inc0; prim inc1; meta br; meta inc0; meta inc1; hist; histIdx)
/ Old Fortran .bin files are a different format and are not supported.
/ Not restored: catch timestamps, so rateCounter starts at 0 on a warm start.
/ dims: shape of a nested list, following first elements (atom -> empty)
dims:{$[0>type x; `long$(); (count x),.z.s first x]}
if[loadWeights;
  show "Loading weights from: ",weightFile;
  w: get hsym `$weightFile;
  denseHistShape: .syn.initHist[HISTORY_SIZE;ROWS;COLS];
  expect: (prim`syns; metaBr`syns; prim`br; prim`inc0; prim`inc1;
           metaBr`br; metaBr`inc0; metaBr`inc1; denseHistShape; histIdx);
  / 11 components: the 11th is the G.R5 slow memory M (only written with --two-timescale)
  if[not (count w) in 10 11; -2 "Weight file must have 10 or 11 components"; exit 1];
  / a brain saved at another --time-stretch: its history covers another number of bars, so it starts with an empty one
  if[(1_dims w 8)~1_dims denseHistShape; if[not count[w 8]=HISTORY_SIZE;
    show "Note: the saved history has ",(string count w 8)," bars, this run keeps ",(string HISTORY_SIZE),": starting with an empty one";
    w[8]: denseHistShape; w[9]: 0i]];
  if[not (dims each 10#w)~dims each expect;
    -2 "Weight file shape mismatch: got ",(.Q.s1 dims each w),", want ",.Q.s1 dims each expect;
    exit 1];
  prim[`syns`br`inc0`inc1]: w 0 2 3 4;
  metaBr[`syns`br`inc0`inc1]: w 1 5 6 7;
  hist: .syn.denseHistToSparse w 8; histIdx: w 9;
  if[(11=count w) & not twoTS; show "Note: the weights file holds a slow memory (G.R5); ignored without --two-timescale"];
  show "Loaded warm state; primary brain energy: ",string sum raze prim`br]
/ G.R5 slow memory: log-weights, flat in the order of raze raze raze syns. Starts at the initial (or
/ loaded) weights, or at the saved memory when the weights file has one.
/ I.4 lesion: zero every route that leads into each listed stacked cell (.mod.lesion)
if[count lesionSpec;
  prim[`syns]: .mod.lesion[MODULAR;SENSE_ROWS;ROWS;COLS;prim`syns;lesionSpec];
  show "Lesioned cells: ",lesionSpec]
if[twoTS; slowM: $[loadWeights; $[11=count w; w 10; log `float$raze raze raze prim`syns]; log `float$raze raze raze prim`syns]]
/ With whole eyes the weights are kept flat from here on (.syn.flat); the files and the brain view get them nested
if[EYES>0; .syn.COLS: COLS; prim[`syns]: .syn.flat prim`syns]
/ ================================================================
/ ANTI-OSCILLATION STATE
/ ================================================================
adaptThresh: 0.7; THRESH_MIN: 0.6; THRESH_MAX: 0.85
bestDist: 0n     / set from the first senses message's distance (brainBar)
/ The momentum bonus: the direction last rewarded, and for how many moves in a row. NO_DIR: none, after a punished move.
/ It was 0 until 2026-12-26, which is a direction too, so moves that way got a bonus they hadn't earned (kept with the old rule)
NO_DIR: $[STEER=`average; 0Ni; 0i]
lastRewDir: NO_DIR; momStreak: 0i
barsSinceProgress: 0i; PROGRESS_INTERVAL: 50i*TIME_STRETCH

/ ================================================================
/ TRACKING COUNTERS
/ ================================================================
/ Per-bar records are appended to, not sized from the run's length: with an external world the run may have no set length
barMicros: `float$()   / --timing-log: each bar's wall-clock time
lastMoveSlot: 0Ni                             / for --efference
/ The brain's copy of what this bar's senses said (brain_side.q), and whether a catch is waiting for the judged move
moveDist: 0i                                  / how far the last move was to go; 0: nowhere
bGoal: 1f; bVisible: 1b; bVision: -1i; bDogVision: -1i; bAte: 0b
satCells: `int$()
/ --log-state: the brain state at the end of every bar, with what was last seen (I.2)
if[logState; stBr: (); stInc: (); stSeen: `int$(); stVis: `boolean$(); lastSeenSlice: -1i]
movesTowards: 0i; movesAway: 0i; movesPerp: 0i; totalMoves: 0i
numEpochs: MAX_BARS div EPOCH_SIZE
/ one entry per epoch, appended when it ends (the last, possibly partial, one at the end of the run)
epochCatches: epochTowards: epochAway: epochPerp: `int$()
catchesThisEpoch: 0i; towardsEpoch: 0i; awayEpoch: 0i; perpEpoch: 0i
currentEpoch: 0i    / 0-indexed

/ The last HISTORY_SIZE bars, slot for slot with hist: what each did and saw, for a move judged later (brain_side.q)
bNow: 0i
watching: 0b; neverLearns: noLearning   / a person has the cat (brainOnLearning); --no-learning was given
recAction: HISTORY_SIZE#0i; recVisible: HISTORY_SIZE#0b; recGoal: HISTORY_SIZE#1f; recDog: HISTORY_SIZE#-1i
recHeading: HISTORY_SIZE#0f                           / where the cat was sent, in slots ...
recDist: HISTORY_SIZE#0i                              / ... and how far (0 to 2)
recGone: HISTORY_SIZE#0i; barGone: 0i                 / units the eyes let go in that bar (--let-go)
recReach: HISTORY_SIZE#0i; recMag: HISTORY_SIZE#0i   / the reward brain's first two outputs: how far back, how strongly
/ The hunt: the routes used in every bar since the last meal (synapse indices, a list a bar), the latest huntAt last.
/ Not saved with the weights: a cat that is loaded starts a new hunt
hunt: (); huntAt: 0i
eventLate: 0i; eventsLost: 0i   / the longest delay (bars) of any event, and events too old to credit

brainPressure: 0.0

/ Phase D (CONSTANT_SCALING.md §10): each primary row's signal strength a_r and the scales it gives, measured in the
/ bar loop every DEPTH_UPDATE bars from bar 1. depthLamR: directed reward scale per row (REWARD_SCALE x a^gamma);
/ depthER: exponent on the strategic and catch-boost multipliers per row (a^(1+gamma)). depthLog: bar, a_r per row.
DEPTH_ACTIVE: DEPTH_ON & not noLearning
DEPTH_LAB: `vision`sight`touch!(VISION_LABEL;SIGHT_LABEL;TOUCH_LABEL)
depthA: ROWS#1f; depthLamR: ROWS#REWARD_SCALE; depthER: ROWS#1f
depthLog: ()

/ The brain's own per-bar log (brain_log.csv). heading: where it sent the cat, in slots; outs: the units in each output slot
brainLog: flip `bar`tick`vision`satCell`rateCounter`brainEnergy`outEnergy`outAction`moveDist`pressure`overflow`heading`outs!
  (`int$();`int$();`int$();`int$();`int$();`int$();`int$();`int$();`int$();`float$();`int$();`float$();())
hurtBar: 0Wi; hurtWall: 0n      / the last move that a wall stopped, and which way the wall lay (--relief)
