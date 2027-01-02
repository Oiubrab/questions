/ cat_mouse.q part: the brain's state: brains, history, warm start, lesions, counters
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ INITIALIZE BRAIN SYSTEMS
/ ================================================================
/ Primary side: the stacked brains (params.q). The columns beside the narrower ones are padding, at the floor from the start
prim: .engine.initSystem[ROWS;COLS;IN_LEN;MOVE_LEN;IN_OFF;CENTRAL_OFF]
prim[`su]: .syn.emptySparseUsage[]
prim[`syns]: raze {[syns;b] .mod.pad[COLS;8 8#.syn.MIN_STRENGTH;b[2]#/:syns b[0]+til b 1]}[prim`syns] each ALL_BLOCKS

/ Meta-brain (3x5)
metaBr: .engine.initSystem[META_ROWS;META_COLS;META_IN_LEN;META_OUT_LEN;META_IN_OFF;META_OUT_OFF]
metaBr[`su]: .syn.emptySparseUsage[]

/ Sparse synapse history: one tagged flat-index set per bar
hist: .syn.initSparseHist HISTORY_SIZE
histIdx: 0i    / write pointer into circular buffer (0-indexed)

/ Side I/O: metaBr-brain output will be stored here between bars
sideMetaInp: `int$META_INPUT_MAP_LEN#0i    / metaBr output → right col of primary brain
unitsLost: 0i; unitsGone: 0i; jGone: `long$();                              / units that found the cell they were to enter full, and units the eyes let go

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
/ hist: for each bar the numbers of the routes used (.syn.indexOf); until 2026-12-27 a mask of rows x columns x 8 x 8, which still loads
/ Old Fortran .bin files are a different format and are not supported.
/ Not restored: catch timestamps, so rateCounter starts at 0 on a warm start.
/ dims: shape of a nested list, following first elements (atom -> empty)
dims:{$[0>type x; `long$(); (count x),.z.s first x]}
if[loadWeights;
  show "Loading weights from: ",weightFile;
  w: get hsym `$weightFile;
  expect: (prim`syns; metaBr`syns; prim`br; prim`inc0; prim`inc1;
           metaBr`br; metaBr`inc0; metaBr`inc1);
  / a dictionary at the end: the feeling's brains (--feeling; below). Files from before it have none
  if[99h=type last w; w: -1_w];
  / 11 components: the 11th is the G.R5 slow memory M (only written with --two-timescale)
  if[not (count w) in 10 11; -2 "Weight file must have 10 or 11 components, and the feeling's brains"; exit 1];
  shapes: (dims each 8#w)~dims each expect;
  if[0h=type first w 8; shapes: shapes & (1_dims w 8)~(`long$ROWS;`long$COLS;8;8); w[8]: .syn.usageIndices each .syn.denseHistToSparse w 8];
  if[not shapes & (64*ROWS*COLS)>max -1,raze w 8;
    -2 "Weight file shape mismatch: got ",(.Q.s1 dims each 8#w),", want ",.Q.s1 dims each expect;
    exit 1];
  / a brain saved at another --time-stretch: its history covers another number of bars, so it starts with an empty one
  if[not count[w 8]=HISTORY_SIZE;
    show "Note: the saved history has ",(string count w 8)," bars, this run keeps ",(string HISTORY_SIZE),": starting with an empty one";
    w[8]: HISTORY_SIZE#enlist `int$(); w[9]: 0i];
  prim[`syns`br`inc0`inc1]: w 0 2 3 4;
  metaBr[`syns`br`inc0`inc1]: w 1 5 6 7;
  hist: .syn.sparseUsage each w 8; histIdx: w 9;
  if[(11=count w) & not twoTS; show "Note: the weights file holds a slow memory (G.R5); ignored without --two-timescale"];
  show "Loaded warm state; primary brain energy: ",string sum raze prim`br]
/ G.R5 slow memory: log-weights, flat in the order of raze raze raze syns. Starts at the initial (or
/ loaded) weights, or at the saved memory when the weights file has one.
if[twoTS; slowM: $[loadWeights; $[11=count w; w 10; log `float$raze raze raze prim`syns]; log `float$raze raze raze prim`syns]]
/ The weights are kept flat from here on (.syn.flat); the files and the brain view get them nested
.syn.COLS: COLS; prim[`syns]: .syn.flat prim`syns
/ ... and they move to where each brain lives (.home); prim`syns only stands for them
if[ON_CARD=`auto; ON_CARD: $[CARD_FROM<=count raze SYNC_NET`groups; `all; `none]];
if[not ON_CARD=`none; why: @[{.card.start[]; ""};0;{x}]; if[count why; -1 "The brain thinks in q, on the processor (slow for a big one): ",why; ON_CARD: `none]];
if[(ON_CARD=`all)&not null SIGHT_RELAX; -2 "--sight-relax-mult works for sight brains in q: add --card central or --card none"; exit 1]
prim[`syns]: @[.home.start[SYNC_NET;;(`none`central`all!(`long$();enlist 1;0 1 2)) ON_CARD];prim`syns;{-2 x; exit 1}];
-1 "The brain's home: ",(`none`central`all!("q, on the processor";"the central brain on the graphics card, the others in q";"the graphics card")) ON_CARD;
/ How much of all that the brain view gets to see (--watch-cells, --watch-pictures)
.watch.plan[ROWS*COLS;STEPS_PER_BAR];
/ ================================================================
/ ANTI-OSCILLATION STATE
/ ================================================================
adaptThresh: 0.7; THRESH_MIN: 0.6; THRESH_MAX: 0.85
bestDist: 0n     / set from the first senses message's distance (brainBar)
/ The momentum bonus: the direction last rewarded, and for how many moves in a row. NO_DIR: none, after a punished move.
NO_DIR: 0Ni
lastRewDir: NO_DIR; momStreak: 0i
barsSinceProgress: 0i; PROGRESS_INTERVAL: 50i*TIME_STRETCH

/ ================================================================
/ TRACKING COUNTERS
/ ================================================================
/ Per-bar records are appended to, not sized from the run's length: with an external world the run may have no set length
barMicros: hearMicros: `float$()   / --timing-log: each bar's wall-clock time, from the senses to the move; and what it learned from the events after it
/ The brain's copy of what this bar's senses said (brain_side.q), and whether a catch is waiting for the judged move
moveDist: 0f                                  / the pace of the last move; 0: it went nowhere
moveOut: `int$MOVE_DIRS#0i                      / the units that left the central brain by each of its ways in this bar (prim`out: by eighths)
speedOut: `int$SPEED_STEPS#0i                   / the units that left the speed brain by each pace in this bar
pace: 1f                                      / what the speed brain last said
bGoal: 1f; bVisible: 1b; bAte: 0b
satCells: `int$()
lessonLog: ()     / --log-lessons: (bar; routes; calls) of the last LESSON_BARS lessons
useLog: ()        / --log-use: the routes of the last USE_BARS bars, one list a bar
/ --log-state: the brain state at the end of every bar (I.2)
if[logState; stBr: (); stInc: (); stVis: `boolean$()]
movesTowards: 0i; movesAway: 0i; movesPerp: 0i; totalMoves: 0i
numEpochs: 1i|MAX_BARS div EPOCH_SIZE      / at least one: a run shorter than an epoch divided by 0 here, and --punish-calls legacy punished nothing
/ one entry per epoch, appended when it ends (the last, possibly partial, one at the end of the run)
epochCatches: epochTowards: epochAway: epochPerp: `int$()
catchesThisEpoch: 0i; towardsEpoch: 0i; awayEpoch: 0i; perpEpoch: 0i
currentEpoch: 0i    / 0-indexed

/ The last HISTORY_SIZE bars, slot for slot with hist: what each did and saw, for a move judged later (brain_side.q)
bNow: 0i
watching: 0b; neverLearns: noLearning   / a person has the cat (brainOnLearning); --no-learning was given
recAction: HISTORY_SIZE#0i; recVisible: HISTORY_SIZE#0b; recGoal: HISTORY_SIZE#1f
recHeading: HISTORY_SIZE#0f                           / where the cat was sent, in slots ...
recForce: HISTORY_SIZE#0i                             / ... and the units in the fullest output slot (0 to 2)
recPulls: HISTORY_SIZE#enlist MOVE_DIRS#0i               / ... and all of them, by the direction they pulled in
recSteer: HISTORY_SIZE#-1i; bSteer: -1i; bPace: 1f; jTaught: 0b; jMarked: 0b; recFaster: HISTORY_SIZE#0f      / the direction a person held in that bar (-1: nobody steered), and their pace
recGone: HISTORY_SIZE#0i; barGone: 0i                 / units the eyes let go in that bar (--let-go)
recAside: HISTORY_SIZE#0i; barAside: 0i               / units that left the central brain for the speed brain, by cells of their own (--output-brains own)
recReach: HISTORY_SIZE#0i; recMag: HISTORY_SIZE#0i   / the reward brain's first two outputs: how far back, how strongly
/ The hunt: the routes used in every bar since the last meal (synapse indices, a list a bar), the latest huntAt last.
/ Not saved with the weights: a cat that is loaded starts a new hunt
hunt: (); huntAt: 0i
HUNT_BLOCK: 64                          / bars counted together (brain_side.q, huntSum): any size gives the same; this one costs about the least
huntSums: (`long$())!()
huntNow: (64*ROWS*COLS)#0i               / how often each route was used so far in the block that is running
huntNew: ()                             / ... and those routes, each bar's new ones
/ How often each route is usually used (--pain-blame unusual): a sum over all bars in which a bar counts USUAL_GROW times as much as the one before
/ it, so that nothing has to be faded; usualAll: the same sum for a route used in every bar. USUAL_MOST: from there the numbers start again, smaller
USUAL_ON: (not PAIN in `today`none)&PAIN_BLAME=`unusual
usualSum: ($[USUAL_ON; 64*ROWS*COLS; 0])#0f; usualNow: 1f; usualAll: 0f
USUAL_GROW: 1%1-1%PAIN_USUAL*TIME_STRETCH; USUAL_MOST: 1e100
/ The feeling (--feeling): what its eye saw and its touch felt in the last bars, latest first; danger a bar ago; hurts since then, and how much still aches; the feelings of the last FEEL_REACH bars, latest first
FEEL_LESSON: REWARD_SCALE*(log .syn.REINF_MULT%.syn.STEP_MULT xexp LESSON_STEPS;neg log .syn.PUNISH_MULT*.syn.STEP_MULT xexp LESSON_STEPS)         / one call to strengthen, one to weaken: as in the big brain
looks: (); danger: 0n; hurtSince: 0f; ache: 0f; feelings: `float$(); feelLog: ()
/ Its own brain (--feeling-brain): a strip for each thing its eye can tell it (3 colours x 8 directions), which enters in the middle; below each strip all 8 ways out, so that
/ what comes from one side can go any way without crossing what comes from another: lessons about one were lost on the other when they shared 8 columns.
/ The column below says which way it pulls (0n: nowhere). feltUsual: how such moments usually end
FEEL_STEPS: 40; FEEL_USUAL_RATE: 0.05                                    / steps a bar at most (it is empty before), and how fast "usually" follows
FEEL_IN: 8*3; FEEL_STRIP: 8*1+FEEL_QUIET; FEEL_COLS: FEEL_IN*FEEL_STRIP; FEEL_ENTRY: (FEEL_STRIP div 2)+FEEL_STRIP*til FEEL_IN
FEEL_WAYS: FEEL_COLS#raze {x,FEEL_QUIET#0n} each `float$til 8; FEEL_PULLS: where not null FEEL_WAYS             / each column's way (0n: nowhere); those with one
feelBr: $[FEEL_BRAIN; .engine.initSystem[FEEL_ROWS;`int$FEEL_COLS;`int$FEEL_IN;`int$FEEL_COLS;`int$FEEL_ENTRY;0i]; ()]
FEEL_SHAPE: $[FEEL_BRAIN; .trace.shapeInto[FEEL_COLS;enlist `long$0,FEEL_ROWS;enlist til FEEL_COLS;1;enlist til FEEL_COLS;enlist 7;enlist 0]; ()]
usualRound: FEEL_IN#0f; usualFrom: 0; feelOut: FEEL_COLS#0; feltUsual: 0f
fear: 0f                                  / how much it pulls: danger itself when told, what danger is above calm when learned
/ The front part (--feeling learned): it looks one way after another (.feel.round). What it was shown in the last beats of 0.1 s, latest first; for each thing seen how much of it there usually
/ is in one way, and how big a change; its answers that wait for what came of them; how often a hurt comes; how dangerous each of the 8 ways is
if[(FEELING=`learned)&(DANGER_FROM in `sight`both)&not EYE_OUTPUTS=SIGHT_LEN; -2 "--danger-from ",(string DANGER_FROM)," needs an output for each cone of an eye (--eye-outputs ",(string SIGHT_LEN),"), to know what colour it was about"; exit 1]
if[(not hasFlag "--mood-entry")&CENTRAL_ROWS<MOOD_COLS; MOOD_ENTRY: `none]
if[MOOD_ON&(MOOD_ENTRY=`left)&CENTRAL_ROWS<MOOD_COLS; -2 "--central-rows must be at least ",(string MOOD_COLS),": each output of the feeling's lower part enters a row of its own (--mood-entry none: they don't enter)"; exit 1]
DANGER_KINDS: (7*DANGER_FROM in `eye`both)+6*DANGER_FROM in `sight`both; DANGER_IN: .feel.DANGER_CELLS*DANGER_KINDS; DANGER_COLS: DANGER_IN+4
dangerBr: $[FEELING=`learned; .feel.new[DANGER_ROWS;DANGER_COLS;2+til DANGER_IN;DANGER_HEBB;FEEL_LESSON]; ()]
dangerSaw: (); dangerUsual: dangerMoves: DANGER_KINDS#0.25; dangerSaid: (); dangerBase: 0.1; dangerHurts: `float$(); dangerWays: fearWays: 8#0f
dangerCells: (); dangerRound: (();`float$())       / the look round it is in the middle of: what each way looked like when it began, and what it has said so far
turning: $[(FEELING=`learned)&TURNS=`learned; .feel.turnNew[TURN_ROWS;TURN_HEBB;FEEL_LESSON]; ()]      / which way to turn from it (--turns learned)
sightSays: (8;6)#0f                       / what the sight brains said in the last bar, of each way and kind of cone
/ The lower part (--mood): ways out that say how far back and how strongly in turn, each from most on the left, the side of pleasure, to least on the right (pain that reached far and spoke loudly cost catches, pleasure did not: pain plan 10), in even steps of its logarithm; the size a feeling usually has;
/ its last routes; what left it, on its way into the central brain; and for the last bars, latest first: (the feeling x its strength; how far back it reaches)
moodBr: $[MOOD_ON; .feel.new[MOOD_ROWS;MOOD_COLS;til MOOD_COLS;MOOD_HEBB;FEEL_LESSON]; ()]
MOOD_ASK: (til MOOD_COLS) mod 2; MOOD_SAYS: {[ask] n: sum ask=MOOD_ASK; k: (sums ask=MOOD_ASK)-1; ?[ask=MOOD_ASK;1-k%1|n-1;0n]} each 0 1
moodUsual: 0.05; moodRoutes: `long$(); moodOut: MOOD_COLS#0i; moodFelt: (); moodChose: 0 0f; moodLog: ()
hurtBeat: 0f                               / the worst hurt since the front part last looked
FEEL_RELAX: 0.99 0.0075                     / what its two parts keep every fifth beat, and how much their routes lose beside (as danger_school.q)
recBig: HISTORY_SIZE#enlist (`long$();`float$())      / ... and of the big brain's routes, when the small brain has recLed
recLed: HISTORY_SIZE#enlist (`long$();`float$())       / ... and of each bar in the history: (its routes; how far each pulled the way the cat went, -1 to 1)
/ What the feeling's brains have learned, as it is saved with the weights and given to a newborn (--born-with): the routes of each, what is usual for it, how often a hurt comes
FEEL_KEEPS: `danger`usual`moves`base`mood`moodUsual`pull`pullUsual`pullFrom`felt
feelKept: {[] d: FEEL_KEEPS!($[count dangerBr; dangerBr[`sys;`syns]; ()];dangerUsual;dangerMoves;dangerBase;$[count moodBr; moodBr[`sys;`syns]; ()];moodUsual;$[count feelBr; feelBr`syns; ()];usualRound;usualFrom;feltUsual);
  $[count turning; d,`turn`turnUsual`turnSaid!(turning[`brain;`sys;`syns];turning`usual;turning`v); d]}
/ d: such a dictionary, or a part of it. What it lacks, or this brain has no place for, stays as in a newborn; another size is refused
feelTake: {[file;d]
  fit: {[file;what;new;old] if[not dims[new]~dims old; -2 file,": its brain for ",what," has the size ",(.Q.s1 dims new),", this one ",.Q.s1 dims old; exit 1]; new}[file];
  has: {[d;k] $[k in key d; 0<count d k; 0b]}[d];
  if[has[`danger]&count dangerBr; dangerBr[`sys;`syns]:: fit["danger";d`danger;dangerBr[`sys;`syns]]; dangerUsual:: d`usual; dangerMoves:: d`moves; dangerBase:: d`base];
  if[has[`mood]&count moodBr; moodBr[`sys;`syns]:: fit["what to make of a feeling";d`mood;moodBr[`sys;`syns]]; moodUsual:: d`moodUsual];
  if[has[`pull]&count feelBr; feelBr[`syns]:: fit["getting away";d`pull;feelBr`syns]; usualRound:: d`pullUsual; usualFrom:: d`pullFrom; feltUsual:: d`felt];
  if[has[`turn]&count turning; turning[`brain;`sys;`syns]:: fit["which way to turn";d`turn;turning[`brain;`sys;`syns]]; turning[`usual]:: d`turnUsual; turning[`v]:: d`turnSaid];}
/ born with instincts; weights that are loaded come after them
if[instinctive; i0: get hsym `$INSTINCTS; $[dims[i0`danger]~dims dangerBr[`sys;`syns]; feelTake[INSTINCTS;i0]; -1 "Note: the instincts (",INSTINCTS,") are of a fear brain of another size: this one has to learn everything itself"]; i0: ()]
if[loadWeights&not FEELING=`off; if[99h=type last w0: get hsym `$weightFile; feelTake[weightFile;last w0]]; w0: ()]
if[count bornWith; b0: @[get;hsym `$bornWith;{-2 "--born-with ",bornWith,": can't be read (",x,")"; exit 1}]; b0: $[99h=type b0; b0; last b0];
  if[not 99h=type b0; -2 "--born-with ",bornWith,": this file has no brains for a feeling in it (a run with --feeling saves them)"; exit 1]; feelTake[bornWith;b0]; b0: ()]
eventLate: 0i; eventsLost: 0i   / the longest delay (bars) of any event, and events too old to credit

brainPressure: 0.0

/ Phase D (CONSTANT_SCALING.md §10): each primary row's signal strength a_r and the scales it gives, measured in the
/ bar loop every DEPTH_UPDATE bars from bar 1. depthLamR: directed reward scale per row (REWARD_SCALE x a^gamma);
/ depthER: exponent on the strategic and catch-boost multipliers per row (a^(1+gamma)). depthLog: bar, a_r per row.
DEPTH_ACTIVE: DEPTH_ON & not noLearning
depthA: ROWS#1f; depthLamR: ROWS#REWARD_SCALE; depthER: ROWS#1f
depthLog: ()
if[DEPTH_ACTIVE;
  .home.measure[.signal.plan[SYNC_NET;BLOCKS;SCALE_NET`per;SCALE_NET`ins];$[DEPTH_SWEEPS=0; 1200|20*STEPS_PER_BAR; DEPTH_SWEEPS];DEPTH_UPDATE]]

/ The brain's own per-bar log (brain_log.csv). heading: where it sent the cat, in slots; outs: the units in each output slot; moveDist: the pace; paces: the units the speed brain sent to each pace, slow to fast
brainLog: flip `bar`tick`satCell`rateCounter`brainEnergy`outEnergy`outAction`moveDist`pressure`heading`outs`paces!
  (`int$();`int$();`int$();`int$();`int$();`int$();`int$();`float$();`float$();`float$();();())
jOn: ()                         / ... as (routes; slots; for each slot, a flag for each route)
jTraced: ()                     / the judged move's pulls, once they have been traced
hurtBar: 0Wi; hurtWall: 0n      / the last move that a wall stopped, and which way the wall lay (--relief)
