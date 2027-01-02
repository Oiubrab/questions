/ cat_mouse.q part: constants, RNG seed, output wiring
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ SIMULATION PARAMETERS (match Fortran exactly)
/ ================================================================
/ ROWS is the stacked primary state: each eye's sight brain, touch, the central brain, the speed brain, one below the other
/ (as wide as the widest; .mod)
IN_OFF: 2i                  / inputter offset (0-indexed); how many enter: IN_LEN, the whiskers (config.q)
OUT_OFF: 2i; OUT_LEN: 8i    / outputter offset, and the directions
spread:{[n;W;off] `int$off+floor (0.5+til n)*W%n}              / n cells spread evenly over W columns, from column off on
/ Touch: a column for each whisker or output, whichever are more, and two either side of them, or more (--touch-cols), as many either side
TOUCH_LEN: IN_LEN|TOUCH_OUTS
SENSE_COLS: sizeOf["--touch-cols";TOUCH_LEN+2i*IN_OFF;TOUCH_LEN+2i*IN_OFF;"a column for each of the ",(string IN_LEN)," whiskers or for each output, whichever are more, and two either side of them"]
TOUCH_OFF: (SENSE_COLS-TOUCH_LEN) div 2i
/ A sight brain for each eye, as wide as its receptors need or wider (--sight-cols; left, right, then touch)
SIGHT_LEN: RECEPTORS*RECEPTOR_CELLS; SIGHT_SPAN: CONE_COLS*SIGHT_LEN             / its cones, and the columns they take up (--cone-columns)
/ Every brain that feeds the central brain enters it by cells of its own (user, 2026-12-26: "touch and sight need to enter the
/ central brain in two distinct vectors ... many different subbrains can input into the central brain at different sites").
/ Until then sight and touch entered the same 8 cells, so a mouse in the east and a wall in the east were the same input, but
/ for a label that lasted one move. Now each of the 8 directions has a place across the central brain, with one entry cell
/ for each sense, side by side, and as many outputs below it. Another sense is one more here: the brain grows 8 columns wider
TOUCH_PER: TOUCH_OUTS div 8i; EYE_PER: EYE_OUTPUTS div 8i
SENSES: TOUCH_PER+EYES*EYE_PER     / entry cells a direction has across the top of the central brain
/ ... and outputs along its bottom edge: as many, or more or fewer (--central-outputs)
CENTRAL_LEN: eightsOf["--central-outputs";OUT_LEN*SENSES;8i;"one for each of 8 directions"]; CENTRAL_PER: CENTRAL_LEN div 8i
SENSE_BRAINS: 1i+EYES
META_IN_OFF: (META_COLS-META_IN_LEN) div 2i; META_OUT_OFF: (META_COLS-META_OUT_LEN) div 2i         / (how many enter and leave the reward brain: config.q)
/ A brain is at least as big as what feeds it: every output that enters it has a cell of its own on the edge it enters by, 1 to 1
/ (user, 2026-12-26: "for a downstream brain ... the surface can't be smaller than all inputs facing it. So if it has a reward
/ that's coming on the side that's 5 outputs, then it has to be at least 5 rows"). Top edge: the senses. Right edge: the reward brain (--meta-entry right). Two rows are the least a brain can have at all
CENTRAL_W: CENTRAL_LEN|OUT_LEN*SENSES                         / cells on its longer edge
CENTRAL_COLS: sizeOf["--central-cols";CENTRAL_W+2i*IN_OFF;CENTRAL_W+2i*IN_OFF;$[CENTRAL_LEN>OUT_LEN*SENSES; "a column for each of its ",(string CENTRAL_LEN)," outputs, and two either side"; "a column for each of the ",(string OUT_LEN*SENSES)," outputs of the senses that enter it, and two either side"]]
CENTRAL_OFF: (CENTRAL_COLS-CENTRAL_W) div 2i            / its first column with an entrance and an output: more columns are shared out to both sides
SIGHT_WIDTH: sizeOf["--sight-cols";SIGHT_SPAN+2i*IN_OFF;SIGHT_SPAN+2i*IN_OFF;(string CONE_COLS),$[CONE_COLS=1i;" column";" columns"]," for each of the ",(string SIGHT_LEN)," cells of its eye (--receptors), and two either side"]
SIGHT_OFF: (SIGHT_WIDTH-SIGHT_SPAN) div 2i                    / its first column with an entrance: more columns are shared out to both sides
MIN_CENTRAL_ROWS: 2i|META_OUT_LEN*`int$META_ENTRY=`right
if[null CENTRAL_ROWS; CENTRAL_ROWS: DEFAULT_CENTRAL_ROWS|META_OUT_LEN];         / the same for every --meta-entry, so that they compare
if[CENTRAL_ROWS<MIN_CENTRAL_ROWS;
  -2 "--central-rows must be at least ",(string MIN_CENTRAL_ROWS),$[META_ENTRY=`right; ": the reward brain's ",(string META_OUT_LEN)," outputs each enter a row of their own"; ""]; exit 1]
/ The brains it feeds (config.q, --output-brains). Its outputs are numbered direction after direction: first those that enter the direction brain (WAY_LEN),
/ then those that enter the speed brain (PACE_LEN). In a direction's place along the bottom edge the cells for the pace are in the middle: at an end, those of the
/ last direction would be the nearest way out for all that enters by the right side, the reward brain's energy, and a cat that sees nothing would stand still
if[OWN_OUTPUTS&PACE_CELLS>=CENTRAL_PER; -2 "--pace-cells must leave a direction at least one of its ",(string CENTRAL_PER)," output cells of the central brain for the way (--central-outputs)"; exit 1]
WAY_CELLS: $[OWN_OUTPUTS; CENTRAL_PER-PACE_CELLS; CENTRAL_PER]; WAY_LEN: OUT_LEN*WAY_CELLS
PACE_LEN: $[OWN_OUTPUTS; OUT_LEN*PACE_CELLS; CENTRAL_LEN]
PACE_AT: (WAY_CELLS div 2)+til PACE_LEN div OUT_LEN; cellsOf:{[at] raze (CENTRAL_PER*til OUT_LEN)+\:at}
/ With many maps (--central-maps) the cells for the pace are scattered: each direction gives up one in another map, so that no map (no cone) is left without a say in the way
paceOf: $[CENTRAL_MAPS=`many; {(til[PACE_LEN div OUT_LEN]+3*x) mod CENTRAL_PER}; {[d] PACE_AT}]
centralCells: $[not OWN_OUTPUTS; til CENTRAL_LEN; CENTRAL_MAPS=`one; cellsOf[(til CENTRAL_PER) except PACE_AT],cellsOf PACE_AT;
  (raze {(CENTRAL_PER*x)+(til CENTRAL_PER) except paceOf x} each til OUT_LEN),raze {(CENTRAL_PER*x)+paceOf x} each til OUT_LEN]
/ the place along the edge of cell p (numbered direction after direction, per of them each): there, or in its map
placeOf: {[per;p] $[CENTRAL_MAPS=`many; (OUT_LEN*p mod per)+p div per; p]}
CENTRAL_OUTS: spread[CENTRAL_LEN;CENTRAL_W;CENTRAL_OFF] placeOf[CENTRAL_PER] centralCells
CENTRAL_EIGHTH: `int$centralCells div CENTRAL_PER         / the direction each of them belongs to
/ The direction brain: an output for each cell that enters it, or more or fewer (--direction-outputs). The user, 2026-12-27: "you'd have a larger output vector
/ coming out than the input vector coming in ... or maybe not". The fewer of the two are spread out evenly among the more
DIR_OUTS: $[OWN_OUTPUTS; eightsOf["--direction-outputs";WAY_LEN;8i;"one for each of 8 directions"]; 0i]
DIR_NEEDS: (2i*IN_OFF)+WAY_LEN|DIR_OUTS
DIR_COLS: $[OWN_OUTPUTS; sizeOf["--direction-cols";DIR_NEEDS;DIR_NEEDS;"a column for each cell that enters it or for each output, whichever are more, and two either side"]; 0i]
DIR_ENTRY: spread[WAY_LEN;WAY_LEN|DIR_OUTS;(DIR_COLS-WAY_LEN|DIR_OUTS) div 2i]
DIR_COLUMNS: spread[DIR_OUTS;WAY_LEN|DIR_OUTS;(DIR_COLS-WAY_LEN|DIR_OUTS) div 2i]
MOVE_LEN: $[OWN_OUTPUTS; DIR_OUTS; CENTRAL_LEN]               / the outputs that move the cat, those of each of the 8 directions side by side ...
WAY_BRAIN: SENSE_BRAINS+`int$OWN_OUTPUTS; PACE_BRAIN: 1i+WAY_BRAIN       / ... the brain they are below, and the one that says how fast
if[MOVE_DIRS=0i; MOVE_DIRS: MOVE_LEN]                        / the ways they pull (--move-directions), and how many cells share one
if[(null MOVE_DIRS)|(MOVE_DIRS<8i)|(0<>MOVE_DIRS mod 8i)|0<>MOVE_LEN mod MOVE_DIRS;
  -2 "--move-directions must be 8 times a number that goes into the ",(string MOVE_LEN div 8i)," output cells of an eighth, or all"; exit 1]
MOVE_SHARE: MOVE_LEN div MOVE_DIRS
/ The speed brain (cat-speed plan §3): what leaves the central brain by the outputs for the pace enters its top row, an output a cell, in the same
/ step; beside them the whiskers and the levels of the stomach. Below every column is an output (or fewer, --speed-outputs, spread out evenly), and going along them the paces run
/ from slow to fast over and over, so that energy from anywhere in it can come to any pace
SPEED_STEPS: 8i                                              / paces told apart
SPEED_NEEDS: (2i*IN_OFF)+PACE_LEN+IN_LEN+META_IN_LEN
SPEED_COLS: sizeOf["--speed-cols";SPEED_NEEDS;SPEED_NEEDS;"a column for each output of the central brain that enters it, each whisker and each level of the stomach, and two either side"]
PACE_MIN: 0.25; PACE_MAX: 2f                                 / slowest (it can't choose to stand still) and fastest; 1 is the game's --cat-speed
COLS: CENTRAL_COLS|SIGHT_WIDTH|SPEED_COLS|DIR_COLS                    / of the stack: its widest brain's
CENTRAL_TOP: `int$sum SENSE_ROWS                             / the central brain's first row in the stack ...
DIR_TOP: CENTRAL_TOP+CENTRAL_ROWS              / the direction brain's, if there is one
SPEED_TOP: DIR_TOP+DIR_ROWS                    / the speed brain's first row in the stack
ROWS: SPEED_TOP+SPEED_ROWS
SENSE_TOPS: `int$0,-1_sums SENSE_ROWS                        / each sense brain's first row in the stack
/ each sense's columns of the central top row, an output each. An eye with 16 outputs has two cells a direction, one for each half; then come those of touch
ENTRY: spread[OUT_LEN*SENSES;CENTRAL_W;CENTRAL_OFF] each placeOf[SENSES] each ({[e] j: til EYE_OUTPUTS; (SENSES*j div EYE_PER)+(EYES*j mod EYE_PER)+e} each til EYES),enlist {[j] (SENSES*j div TOUCH_PER)+(EYES*EYE_PER)+j mod TOUCH_PER} til TOUCH_OUTS
SIGHT_COLS: first ENTRY; TOUCH_COLS: last ENTRY
SPEED_ENTRY: `int$IN_OFF+til PACE_LEN
/ The columns above each brain's outputs (a sight brain has one below the middle of its share of the receptors), and the
/ whole primary side as .steer and .scale want it (.mod.shape)
EYE_SHARE: SIGHT_SPAN div EYE_OUTPUTS
SENSE_WIDTHS: (EYES#SIGHT_WIDTH),SENSE_COLS
OUTS: (EYES#enlist `int$SIGHT_OFF+((EYE_SHARE div 2)+EYE_SHARE*til EYE_OUTPUTS),$[LET_GO; EYE_SHARE*til EYE_OUTPUTS; ()]),(spread[TOUCH_OUTS;TOUCH_LEN;TOUCH_OFF];CENTRAL_OUTS)
SPEED_LEN: sizeOf["--speed-outputs";SPEED_COLS;SPEED_STEPS;"one for each of ",(string SPEED_STEPS)," paces"]
if[SPEED_LEN>SPEED_COLS; -2 "--speed-outputs must be at most ",(string SPEED_COLS),", its columns (--speed-cols)"; exit 1]
SPEED_OUTS: spread[SPEED_LEN;SPEED_COLS;0i]
SPEED_LEVELS: `int$(til SPEED_LEN) value group (til SPEED_LEN) mod SPEED_STEPS       / the outputs of each pace, slow to fast ...
PACES: PACE_MIN+(PACE_MAX-PACE_MIN)*(til SPEED_STEPS)%SPEED_STEPS-1               / ... and that pace
LABELS: (EYES#SIGHT_LABEL),TOUCH_LABEL
IN_COLS: (EYES#enlist `int$SIGHT_OFF+(CONE_COLS div 2i)+CONE_COLS*til SIGHT_LEN),enlist spread[IN_LEN;TOUCH_LEN;TOUCH_OFF]       / the columns each sense's input enters by
BLOCKS: flip (SENSE_TOPS,CENTRAL_TOP;SENSE_ROWS,CENTRAL_ROWS;SENSE_WIDTHS,CENTRAL_COLS;LABELS,SPEED_LABEL)
SPEED_BLOCK: (SPEED_TOP;SPEED_ROWS;SPEED_COLS;0i)
DIR_BLOCK: (DIR_TOP;DIR_ROWS;DIR_COLS;0i)
/ MOVE_NET: the brains that decide which way, whose clock and learning scales are worked out from it. NET: all but the reward brain. ALL_*: what makes one
/ up (.mod.shape): each brain's place and label, the columns of its outputs, where they enter the next brain (-1: not in this network), and which that is (.mod.into)
ALL_BLOCKS: BLOCKS,$[OWN_OUTPUTS; (DIR_BLOCK;SPEED_BLOCK); enlist SPEED_BLOCK]
ALL_OUTS: OUTS,$[OWN_OUTPUTS; (DIR_COLUMNS;SPEED_OUTS); enlist SPEED_OUTS]
ALL_ENTRY: ENTRY,enlist $[OWN_OUTPUTS; DIR_ENTRY,SPEED_ENTRY; SPEED_ENTRY]
ALL_INTO: $[OWN_OUTPUTS; (SENSE_BRAINS#enlist enlist `long$SENSE_BRAINS),(enlist `long$(WAY_LEN#WAY_BRAIN),PACE_LEN#PACE_BRAIN),2#enlist `long$(); SENSE_BRAINS]
WAY_BLOCKS: (1+WAY_BRAIN)#ALL_BLOCKS
WAY_ENTRY: ENTRY,$[OWN_OUTPUTS; enlist DIR_ENTRY,PACE_LEN#-1i; ()]
.dirs.RING: $[CENTRAL_RING=`on; `long$(CENTRAL_TOP;CENTRAL_ROWS;CENTRAL_COLS); `long$()]
MOVE_NET: .mod.shape[COLS;WAY_BLOCKS;(1+WAY_BRAIN)#ALL_OUTS;WAY_ENTRY;$[OWN_OUTPUTS; (SENSE_BRAINS#ALL_INTO),(enlist WAY_LEN#ALL_INTO SENSE_BRAINS),enlist `long$(); SENSE_BRAINS]]
NET: .mod.shape[COLS;ALL_BLOCKS;ALL_OUTS;ALL_ENTRY;ALL_INTO]
SYNC_NET: .sync.shape[COLS;ALL_BLOCKS;ALL_OUTS;ALL_ENTRY;ALL_INTO]     / ... and as the brains think with it (.sync)
/ A steered unit in the central brain goes for the way: the pace is the nearer exit from most places, and all would leave there. What is in the speed brain goes for the pace
if[OWN_OUTPUTS; SYNC_NET[`shut]: @[SYNC_NET`shut;(COLS*SENSE_BRAINS)+WAY_LEN+til PACE_LEN;:;1b]]
NET_SIZES: ALL_BLOCKS[;1 2]
TRACE_SHAPE: .trace.shapeInto[COLS;WAY_BLOCKS[;0 1];(1+WAY_BRAIN)#ALL_OUTS;MOVE_SHARE;WAY_ENTRY;WAY_BRAIN#WAY_BLOCKS[;3];(SENSE_BRAINS#SENSE_BRAINS),$[OWN_OUTPUTS; WAY_BRAIN; ()]]
SPEED_TRACE: .trace.shape[COLS;enlist SPEED_BLOCK 0 1;enlist SPEED_OUTS;1;enlist `int$();enlist 0i]
MAX_BARS: $[not null MAX_BARS_ARG; MAX_BARS_ARG; 20000i]
EPOCH_SIZE: 2000i
fleeNow: 0b                    / re-learning worlds (G.4): the goal is to flee, as the senses say each bar

/ Meta cross-flow: each metaBr output enters a row of its own in the right column, from this row down (0-indexed)
META_INPUT_OFFSET: .brain.metaOff[CENTRAL_ROWS;META_OUT_LEN]
META_INPUT_MAP_LEN: META_OUT_LEN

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
/ Each is derived from this brain's configuration unless its own flag was given; the run says what they came to.
/ ================================================================
/ Steps per bar: a bar passes the same share of an untrained vision unit's energy as the tested brain does in 12 steps
SCALE_FREF: (.scale.exitCdf[.scale.REF;.dirs.vBias;.scale.REF_STEPS]) .scale.REF_STEPS-1
/ (how the central brain's outputs are shared out among the directions: so many each, or the direction of each, -1 for those that say how fast)
SCALE_NET: .scale.net[MOVE_NET;$[OWN_OUTPUTS; ((WAY_LEN#CENTRAL_EIGHTH),PACE_LEN#-1),(COLS-CENTRAL_LEN)#-1; CENTRAL_PER];IN_COLS]
exitCdf: .scale.netUntil[SCALE_NET;.dirs.vBias;$[null STEPS_ARG; .scale.HORIZON; STEPS_ARG];$[null STEPS_ARG; SCALE_FREF; 0w]]
STEPS_PER_BAR: $[null STEPS_ARG; .scale.steps[exitCdf;SCALE_FREF]; STEPS_ARG]
SCALE_FBAR: last exitCdf   / share this brain passes per bar (recorded)
/ A lesson's size, in steps (.scale.LESSON_STEPS): the same whatever the depth, unless --lesson-steps says otherwise
LESSON_STEPS: $[LESSON_ARG=0i; STEPS_PER_BAR; LESSON_ARG]
/ Punish calls: punishment per wrong move beats the undirected gain every used route gets (nP >= margin x C)
PUNISH_STEP: .scale.punishStep[LESSON_STEPS;REWARD_SCALE]
/ with one reward for a catch the undirected gain is that reward alone, once a catch; with the legacy rules, theirs together
COMMON_MODE: $[CATCH_REWARD=`one; REWARD_SCALE*STRAT_MAG_MIN*log CATCH_BOOST; .scale.commonMode[REWARD_SCALE;STRAT_SCOPE_MIN;STRAT_MAG_MIN;STRAT_MULT;CATCH_WINDOW;CATCH_REF;CATCH_BOOST]]
if[PUNISH_RULE=`derived; PUNISH_CALLS: .scale.punishCalls[PUNISH_STEP;COMMON_MODE;SEP_MARGIN]]
LACK_MIN: 0.1                    / --lacking: a pull that made less difference than this (a cosine) learns nothing
/ A wall hurts as much as a wrong move (one call with the legacy rule, whose wrong moves start at one)
if[null WALL_PUNISH; WALL_PUNISH: 1i^PUNISH_CALLS]
/ Hebb: lifts a punished route off the floor by HEBB_MARGIN x its punishment (re-learning limit); 250 with the legacy rule
if[null .brain.HEBB; .brain.HEBB: $[PUNISH_RULE=`legacy; 250i; .scale.hebb[.syn.MIN_STRENGTH;PUNISH_CALLS*PUNISH_STEP;HEBB_MARGIN]]]
/ Primary relaxation: 0.5 of the original loss
if[null RELAX_MULT; RELAX_MULT: 0.5]
relaxOf: {[d] $[d=1f; (.syn.RELAX_LO;.syn.RELAX_SPAN); (1f-d*1f-.syn.RELAX_LO;d*.syn.RELAX_SPAN)]}
PRIM_RELAX: relaxOf RELAX_MULT
.sync.BENT: .sync.bent[RELAX_BEND;RELAX_AT]
/ with a relaxation of their own for the sight brains: a number for each cell of the stack
if[not null SIGHT_RELAX; PRIM_RELAX: {[s;p] @[(ROWS*COLS)#p;til COLS*sum EYES#SENSE_ROWS;:;s]}'[relaxOf SIGHT_RELAX;PRIM_RELAX]]
/ Meta cycles in each primary step: 24 spread evenly over the steps (2 each at 12 steps)
META_SCHED: `int$deltas floor (META_STEPS_PER_BAR*1+til STEPS_PER_BAR)%STEPS_PER_BAR
-1 "Derived constants: steps per bar ",(string STEPS_PER_BAR)," (passes ",(string SCALE_FBAR)," of input per bar; reference ",(string SCALE_FREF),
  "), punish calls ",$[null PUNISH_CALLS;"legacy rule";string PUNISH_CALLS]," (nP ",(string PUNISH_CALLS*PUNISH_STEP)," vs common mode ",(string COMMON_MODE),
  "), hebb ",(string .brain.HEBB),", relaxation x",(string RELAX_MULT),$[0f<RELAX_BEND;", bent ",(string RELAX_BEND)," at ",string RELAX_AT;""];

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
/ the way each output pulls, in slots (45 degrees): those of one eighth lie evenly around its middle, in the order of the cells
moveAngle: {[q;a] $[q=1i; a; raze a+\:((til q)-0.5*q-1)%q]}[MOVE_DIRS div 8i;wiringAngle]
