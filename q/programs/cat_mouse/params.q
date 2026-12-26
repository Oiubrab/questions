/ cat_mouse.q part: constants, RNG seed, output wiring
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ SIMULATION PARAMETERS (match Fortran exactly)
/ ================================================================
/ ROWS is the stacked primary state: sight, touch and central brains (modular) or the single brain
/ (as wide as the central brain; the senses, SENSE_COLS wide, fill its first columns: .mod)
IN_OFF: 2i; IN_LEN: 8i      / inputter offset (0-indexed) and length
OUT_OFF: 2i; OUT_LEN: 8i    / outputter offset and length
SENSE_COLS: 12i
/ With whole eyes (--eyes 1 or 2): a sight brain for each, as wide as its receptors need (left, right, then touch)
SIGHT_LEN: $[EYES>0; RECEPTORS*RECEPTOR_CELLS; IN_LEN]
/ Every brain that feeds the central brain enters it by cells of its own (user, 2026-12-26: "touch and sight need to enter the
/ central brain in two distinct vectors ... many different subbrains can input into the central brain at different sites").
/ Until then sight and touch entered the same 8 cells, so a mouse in the east and a wall in the east were the same input, but
/ for a label that lasted one move. Now each of the 8 directions has a place across the central brain, with one entry cell
/ for each sense, side by side, and as many outputs below it. Another sense is one more here: the brain grows 8 columns wider
SENSES: $[EYES>0; 1i+EYES*EYE_OUTPUTS div 8i; MODULAR; 2i; 1i]     / entry cells a direction has across the top of the central brain
SENSE_BRAINS: $[EYES>0; 1i+EYES; MODULAR; 2i; 0i]
META_ROWS: 3i; META_COLS: 5i
META_IN_LEN: 5i; META_OUT_LEN: 5i
META_IN_OFF: 0i; META_OUT_OFF: 0i
/ A brain is at least as big as what feeds it: every output that enters it has a cell of its own on the edge it enters by, 1 to 1
/ (user, 2026-12-26: "for a downstream brain ... the surface can't be smaller than all inputs facing it. So if it has a reward
/ that's coming on the side that's 5 outputs, then it has to be at least 5 rows"). Top edge: the senses, and the reward brain
/ with --meta-entry top. Right edge: the reward brain (--meta-entry right). Two rows are the least a brain can have at all
CENTRAL_COLS: (SENSE_COLS+OUT_LEN*SENSES-1i)|(OUT_LEN*SENSES)+META_OUT_LEN*`int$META_ENTRY=`top
SIGHT_WIDTH: $[EYES>0; SIGHT_LEN+2i*IN_OFF; SENSE_COLS]
COLS: CENTRAL_COLS|SIGHT_WIDTH                               / of the stack: its widest brain's
MIN_CENTRAL_ROWS: 2i|META_OUT_LEN*`int$META_ENTRY=`right
if[MODULAR;
  if[null CENTRAL_ROWS; CENTRAL_ROWS: 2i|META_OUT_LEN];       / the same for every --meta-entry, so that they compare
  if[CENTRAL_ROWS<MIN_CENTRAL_ROWS;
    -2 "--central-rows must be at least ",(string MIN_CENTRAL_ROWS),$[META_ENTRY=`right; ": the reward brain's ",(string META_OUT_LEN)," outputs each enter a row of their own"; ""]; exit 1]]
ROWS: $[MODULAR; (SENSE_BRAINS*SENSE_ROWS)+CENTRAL_ROWS; 6i]
SENSE_TOPS: SENSE_ROWS*`int$til SENSE_BRAINS                 / each sense brain's first row in the stack
/ each sense's columns of the central top row, an output each. An eye with 16 outputs has two cells a direction, one for each half
ENTRY: $[EYES>0; ({[e] j: til EYE_OUTPUTS; q: EYE_OUTPUTS div 8; `int$IN_OFF+(SENSES*j div q)+(EYES*j mod q)+e} each til EYES),enlist .mod.entry[IN_OFF;OUT_LEN;SENSES;SENSES-1];
  .mod.entry[IN_OFF;OUT_LEN;SENSES] each til SENSES]
SIGHT_COLS: first ENTRY; TOUCH_COLS: last ENTRY
MOVE_LEN: OUT_LEN*SENSES                                     / output cells of the brain that moves the cat, from column OUT_OFF
FREE_TOP: `int$(til CENTRAL_COLS) except raze ENTRY                  / cells of its top row that no sense enters
/ With eyes: the columns above each brain's outputs (a sight brain has one below the middle of its share of the receptors), and the
/ whole primary side as the C kernel wants it (.kernel, .scale)
if[EYES>0;
  EYE_SHARE: SIGHT_LEN div EYE_OUTPUTS;
  SENSE_WIDTHS: (EYES#SIGHT_WIDTH),SENSE_COLS;
  OUTS: (EYES#enlist `int$IN_OFF+((EYE_SHARE div 2)+EYE_SHARE*til EYE_OUTPUTS),$[LET_GO; EYE_SHARE*til EYE_OUTPUTS; ()]),(`int$OUT_OFF+til OUT_LEN;`int$OUT_OFF+til MOVE_LEN);
  LABELS: (EYES#SIGHT_LABEL),TOUCH_LABEL;
  BLOCKS: flip (SENSE_TOPS,SENSE_BRAINS*SENSE_ROWS;(SENSE_BRAINS#SENSE_ROWS),CENTRAL_ROWS;SENSE_WIDTHS,CENTRAL_COLS;LABELS,0i);
  NET: .kernel.shape[COLS;BLOCKS;OUTS;ENTRY];
  .kernel.start[]]
TRACE_SHAPE: $[EYES>0; .trace.shape[COLS;BLOCKS[;0 1];OUTS;SENSES;ENTRY;LABELS]; .trace.shape[COLS;$[MODULAR; ((0;SENSE_ROWS);(SENSE_ROWS;SENSE_ROWS);(2*SENSE_ROWS;CENTRAL_ROWS)); enlist (0;ROWS)];OUT_OFF;SENSES;ENTRY;SIGHT_LABEL,TOUCH_LABEL]]
MAX_BARS: $[not null MAX_BARS_ARG; MAX_BARS_ARG; 20000i]
EPOCH_SIZE: 2000i
fleeNow: 0b                    / re-learning worlds (G.4): the goal is to flee, as the senses say each bar

/ Meta cross-flow: each metaBr output enters a row of its own in the right column, from this row down (0-indexed)
META_INPUT_OFFSET: .brain.metaOff[$[MODULAR; CENTRAL_ROWS; ROWS];META_OUT_LEN]
META_INPUT_MAP_LEN: META_OUT_LEN
OVERFLOW_OFFSET: 1i            / row offset into primary brain (0-indexed)
OVERFLOW_MAP_LEN: 4i

/ Strategic reinforcement (meta-brain outputs -> scope and magnitude) and the catch boost window, in reference bars:
/ with --time-stretch F each spans F times as many (brain_side.q)
STRAT_SCOPE_MIN: 20i; STRAT_SCOPE_MAX: 120i; STRAT_SCOPE_PER_OUT: 40i   / scope = MIN | MAX & out[0] * PER_OUT
STRAT_MAG_MIN: 1i              / magnitude = MIN | out[1]
STRAT_MULT: 1.1                / strategic multiplier per lookback bar, per magnitude step, before the reward scale
CATCH_WINDOW: 20i              / bars of history the catch boost reaches back
/ One reward for a catch: the share of the hunt it reaches back over, by the reward brain's first output (0, 1 or 2 units)
HUNT_SHARE: 1 2 3%3
/ A route used more often than this in one hunt gains as if used this often: without a limit one long hunt would lift its
/ busiest routes by e^15 or more, straight to the cap. It is what the catch boost could give at most
HUNT_USES: CATCH_WINDOW*TIME_STRETCH
HUNT_MAX: HUNT_MEMORY*TIME_STRETCH
/ The meta-brain keeps its own clock whatever the primary brain's steps per bar: 24 cycles a bar, spread evenly over
/ the primary steps (2 per step at 12 steps), and its rewards use the step count 12, as when both were tied to 12.
META_STEPS_PER_BAR: 24i
META_REWARD_STEPS: 12i
RATE_WINDOW: 200i*TIME_STRETCH
MAX_CATCHES_IN_WINDOW: 200i
HISTORY_SIZE: 100i*TIME_STRETCH   / synapse history circular buffer depth

/ ================================================================
/ CONSTANTS FROM THE EQUATIONS (Phase R; researchNotes/CONSTANT_SCALING.md; revival plan §2 point 10)
/ Each is derived from this brain's configuration unless its own flag was given. Today's brain gives
/ 17 steps per bar, 1 punish call, hebb 51, primary decay x0.5 (3 and 243 with --catch-reward legacy; 12 steps, 4 and 252
/ until 2026-12-26, with 3 central rows).
/ ================================================================
/ Steps per bar: a bar passes the same share of an untrained vision unit's energy as the tested brain does in 12 steps
SCALE_GEOM: `modular`senseRows`centRows`nC`inOff`inLen`outOff`outLen`centCols`senses!(MODULAR;SENSE_ROWS;$[MODULAR;CENTRAL_ROWS;ROWS];SENSE_COLS;IN_OFF;IN_LEN;OUT_OFF;OUT_LEN;CENTRAL_COLS;SENSES)
SCALE_FREF: (.scale.exitCdf[.scale.REF;.dirs.vBias;.scale.REF_STEPS]) .scale.REF_STEPS-1
SCALE_NET: $[EYES>0; .scale.net[NET;SENSES;(EYES#enlist `int$IN_OFF+til SIGHT_LEN),enlist `int$IN_OFF+til IN_LEN]; ()]
exitCdf: $[EYES>0; .scale.netCdf[SCALE_NET;.dirs.vBias]; .scale.exitCdf[SCALE_GEOM;.dirs.vBias]]
STEPS_PER_BAR: $[null STEPS_ARG; .scale.steps[exitCdf .scale.HORIZON;SCALE_FREF]; STEPS_ARG]
SCALE_FBAR: last exitCdf STEPS_PER_BAR   / share this brain passes per bar (recorded)
/ Punish calls: punishment per wrong move beats the undirected gain every used route gets (nP >= margin x C)
PUNISH_STEP: .scale.punishStep[STEPS_PER_BAR;REWARD_SCALE]
/ with one reward for a catch the undirected gain is that reward alone, once a catch; with the legacy rules, theirs together
COMMON_MODE: $[CATCH_REWARD=`one; REWARD_SCALE*STRAT_MAG_MIN*log CATCH_BOOST; .scale.commonMode[REWARD_SCALE;STRAT_SCOPE_MIN;STRAT_MAG_MIN;STRAT_MULT;CATCH_WINDOW;CATCH_REF;CATCH_BOOST]]
if[PUNISH_RULE=`derived; PUNISH_CALLS: .scale.punishCalls[PUNISH_STEP;COMMON_MODE;SEP_MARGIN]]
/ A wall hurts as much as a wrong move (one call with the legacy rule, whose wrong moves start at one)
LACK_MIN: 0.1                    / --lacking: a pull that made less difference than this (a cosine) learns nothing
if[null WALL_PUNISH; WALL_PUNISH: 1i^PUNISH_CALLS]
/ Hebb: lifts a punished route off the floor by HEBB_MARGIN x its punishment (re-learning limit); 250 with the legacy rule
if[null .brain.HEBB; .brain.HEBB: $[PUNISH_RULE=`legacy; 250i; .scale.hebb[.syn.MIN_STRENGTH;PUNISH_CALLS*PUNISH_STEP;HEBB_MARGIN]]]
/ Primary decay: 0.5 of the original loss per slice visit, so 0.5 x 8 / vision slices per bar
if[null DECAY_MULT; DECAY_MULT: 0.5*8f%IN_LEN]
PRIM_DECAY: $[DECAY_MULT=1f; (.syn.DECAY_LO;.syn.DECAY_SPAN); (1f-DECAY_MULT*1f-.syn.DECAY_LO;DECAY_MULT*.syn.DECAY_SPAN)]
/ Meta cycles in each primary step: 24 spread evenly over the steps (2 each at 12 steps)
META_SCHED: `int$deltas floor (META_STEPS_PER_BAR*1+til STEPS_PER_BAR)%STEPS_PER_BAR
-1 "Derived constants: steps per bar ",(string STEPS_PER_BAR)," (passes ",(string SCALE_FBAR)," of input per bar; reference ",(string SCALE_FREF),
  "), punish calls ",$[null PUNISH_CALLS;"legacy rule";string PUNISH_CALLS]," (nP ",(string PUNISH_CALLS*PUNISH_STEP)," vs common mode ",(string COMMON_MODE),
  "), hebb ",(string .brain.HEBB),", decay x",string DECAY_MULT;

/ ================================================================
/ SEED RANDOM NUMBER GENERATOR
/ ================================================================
system "S ",string userSeed
/ Output wiring: slot -> .dirs move direction. random draws its permutation from a seed of its own and
/ then restores the run seed, so the initial weights stay paired with the other wirings' runs.
wiringPerm: $[WIRING=`angle; .dirs.ANGLE_ORDER;
  WIRING=`random; [system "S ",string 7919+userSeed; p: `int$neg[8]?8; system "S ",string userSeed; p];
  `int$til 8]
/ the same directions in angle order (0 E, 1 SE .. 7 NE), as the move message sends them: --wiring angle is the identity
wiringAngle: `int$.dirs.ANGLE_ORDER?wiringPerm
