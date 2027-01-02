/ cat_mouse.q part: command-line flags: parse, validate, defaults
/ Loaded by q/programs/cat_mouse.q (run from the repo root); not a standalone program. The run's state is global,
/ so the parts share variables exactly as the single script did.

/ ================================================================
/ PARSE COMMAND LINE ARGUMENTS (flags documented at top of file)
/ ================================================================
args: .z.x
KNOWN_FLAGS: ("--seed";"--bars";"--output-dir";"--load-weights";
              "--meta-only";"--no-direct-rewards";"--no-meta-rewards";"--ablate-meta";"--no-learning";"--cos-reward";"--reward-scale";"--pg-update";"--pg-eta";"--rpe";"--rpe-rate";"--hebb";"--weight-ratio";"--wiring";"--hidden-reward";
              "--raw-dot-reward";"--sat-edges";"--log-state";"--log-use";"--log-use-of";"--log-lessons";"--wall-credit";"--pull-credit";"--pull-baseline";"--cone-columns";"--eye-adapt";"--watch-cells";"--watch-pictures";"--central-rows";"--central-cols";"--sight-rows";"--sight-cols";"--touch-rows";"--touch-cols";"--speed-rows";"--speed-cols";"--output-brains";"--pace-cells";"--direction-rows";"--direction-cols";"--direction-outputs";"--whiskers";"--touch-outputs";"--reward-inputs";"--reward-outputs";"--central-outputs";"--speed-outputs";"--reward-rows";"--reward-cols";"--no-touch";"--meta-entry";"--meta-when";"--eyes";"--receptors";"--eye-outputs";"--let-go";"--drain";
              "--two-timescale";"--tau-fast";"--tau-slow";
              "--catch-reward";"--hunt-memory";"--move-reward";"--credit";
              "--punish-calls";"--wall-punish";"--wall-pain";"--relief";"--pain";"--pain-reach";"--pain-strength";"--pain-blame";"--pain-usual";"--born-with";"--feeling";"--feeling-half";"--mood";"--mood-rows";"--mood-cols";"--mood-entry";"--mood-hebb";"--mood-gain";"--mood-far";"--mood-strong";"--mood-usual";"--mood-pain";"--danger-from";"--danger-rows";"--danger-looks";"--danger-gain";"--danger-hebb";"--danger-usual";"--danger-ahead";"--danger-follows";"--danger-evidence";"--flinch";"--flinch-steep";"--flinch-at";"--fear-rise";"--fear-fade";"--turns";"--turn-rows";"--turn-gain";"--turn-open";"--turn-looks";"--turn-hebb";"--turn-sure";"--turn-over";"--feeling-reach";"--feeling-gain";"--bite-hurts";"--hit-hurts";"--ache-fades";"--feeling-blame";"--feeling-brain";"--feeling-rows";"--feeling-pull";"--feeling-hebb";"--feeling-quiet";"--feeling-usual";"--feeling-cost";"--third-eye-unit";"--danger-range";"--growth-bars";"--pull-away";"--lacking";"--pull-cost";"--pull-gain";"--let-go-gain";"--steer-lesson";"--strategic-gate";"--floor";"--relax-mult";"--sight-relax-mult";"--central-ring";"--central-maps";"--relax-bend";"--relax-at";"--steps-per-bar";"--speed-brain";"--speed-gain";"--separation-margin";"--hebb-margin";"--catch-ref";
              "--depth-scaling";"--depth-gamma";"--depth-update";"--depth-sweeps";"--lesson-steps";"--timing-log";
              "--record-senses";"--senses-from";"--external-world";"--port";"--connect-timeout-s";"--goodbye-s";"--time-stretch";
              "--card";"--card-from";"--move-directions")
/ Removed on 2026-12-26 with the input in which the world named one mouse and one dog for the brain, and tagged the dog
GONE_FLAGS: ("--single-brain";"--efference";"--lesion";"--steer";"--random-tie";"--dog-lesson")
if[count g: args inter GONE_FLAGS; -2 "Removed on 2026-12-26 with the named input (--eyes 0): ",", " sv g; exit 1]
/ Renamed on 2027-01-02: the brain's pull back to equilibrium is called relaxation (the user), decay before
RENAMED: ("--decay-mult";"--sight-decay-mult")!("--relax-mult";"--sight-relax-mult")
if[count g: args inter key RENAMED; -2 "Renamed on 2027-01-02: ",", " sv {x," is now ",RENAMED x} each g; exit 1]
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
GOODBYE_S: $[count flagVal "--goodbye-s"; "I"$flagVal "--goodbye-s"; 10i]
if[(null GOODBYE_S)|GOODBYE_S<0i; -2 "--goodbye-s must be a number of seconds, 0 or more"; exit 1]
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
/ How the outputs make the move (credit-trace plan §2d; the user, 2026-12-26: "we respect any energy that gets to the
/ output"): every output pulls its way, by its units, and the cat goes where they pull together, in any direction.
/ How fast it goes is what the speed brain says (cat-speed plan; the user, 2026-12-26: "an ability to change its speed"): all that
/ leaves the central brain goes on into it, and the pace is the average of its outputs, slow to fast. Whiskers and stomach enter it too.
/ --speed-brain on (default) | off: off, it thinks the same and nobody listens: the cat always goes at pace 1
if[not any flagVal["--speed-brain"]~/:("";"on";"off"); -2 "--speed-brain must be on or off"; exit 1]
SPEED_ON: not "off"~flagVal "--speed-brain"
/ --speed-gain G: how strongly a move teaches its pace: G calls for a pace at either end when the move went straight to a mouse, or into a wall
SPEED_GAIN: $[count flagVal "--speed-gain"; "F"$flagVal "--speed-gain"; 4f]
if[(null SPEED_GAIN)|SPEED_GAIN<0f; -2 "--speed-gain must be 0 or a positive number"; exit 1]
/ I.2 probe
logState: hasFlag "--log-state"
/ --log-lessons N: what the last N moves with a mouse in sight taught each route by the pulls it led to: how many calls, above 0 to strengthen (lessons.bin; balance plan A.3; q/programs/analysis/lessons.q)
LESSON_BARS: $[count flagVal "--log-lessons"; "J"$flagVal "--log-lessons"; 0]
if[(hasFlag "--log-lessons")&(null LESSON_BARS)|LESSON_BARS<1; -2 "--log-lessons must be a positive number of moves"; exit 1]
/ --log-use-of central|all: of the central brain's routes, or of every brain's (use_all.bin; balance plan A.4; q/programs/analysis/use_gaps.q)
USE_OF: $[count flagVal "--log-use-of"; `$flagVal "--log-use-of"; `central]
if[not USE_OF in `central`all; -2 "--log-use-of must be central or all"; exit 1]
/ --log-use N: which of the central brain's routes each of the last N bars used (use_log.bin; brain-sizes plan S.10; q/modules/analysis/room.q)
USE_BARS: $[count flagVal "--log-use"; "J"$flagVal "--log-use"; 0]
if[(hasFlag "--log-use")&(null USE_BARS)|USE_BARS<1; -2 "--log-use must be a positive number of bars"; exit 1]
/ --watch-cells N, --watch-pictures N: how much of a large brain the brain view is sent (.watch.plan)
if[hasFlag "--watch-cells"; .watch.MOST: "J"$flagVal "--watch-cells"]
if[hasFlag "--watch-pictures"; .watch.LEAST: "J"$flagVal "--watch-pictures"]
if[any {(null x)|x<1} each .watch.MOST,.watch.LEAST; -2 "--watch-cells and --watch-pictures must be positive whole numbers"; exit 1]
/ Viewer plan §4.1: each bar's compute time (wall clock, microseconds) to timing_log.csv; reads the clock only
timingLog: hasFlag "--timing-log"
/ Every brain's size (brain-sizes plan S.13). Rows as given here; the columns that a brain needs for what enters and leaves it are worked out in
/ params.q, and more can be given, never fewer. least: a brain needs two rows, one to
/ come in by and one to leave by
sizeOf:{[flag;default;least;why] v: $[count s: flagVal flag; "I"$s; default];
  if[(hasFlag flag)&(null v)|v<least; -2 flag," must be a whole number, at least ",(string least),": ",why; exit 1]; v}
TWO: "energy comes in by the first row and leaves by the last"
SIGHT_ROWS: sizeOf["--sight-rows";3i;2i;TWO]; TOUCH_ROWS: sizeOf["--touch-rows";3i;2i;TWO]; SPEED_ROWS: sizeOf["--speed-rows";3i;2i;TWO]
META_ROWS: sizeOf["--reward-rows";3i;2i;TWO]
/ A brain for every output (brain-sizes plan S.6c; user, 2026-12-27: "They should get brains of their own", because "the decision to do a thing can be
/ smaller than figuring out how to execute that thing"). --output-brains own (default) | series. own: the central brain has output cells for each
/ thing the cat decides, side by side in each of its 8 directions: --pace-cells N of them (default 1) enter the speed brain, the others a direction brain,
/ whose outputs say which way. series: the central brain's outputs say which way themselves, and all of them then enter the speed brain (as until 2026-12-27)
if[not any flagVal["--output-brains"]~/:("";"own";"series"); -2 "--output-brains must be own or series"; exit 1]
OWN_OUTPUTS: not "series"~flagVal "--output-brains"
if[(not OWN_OUTPUTS)&any hasFlag each ("--pace-cells";"--direction-rows";"--direction-cols";"--direction-outputs");
  -2 "--pace-cells and the direction brain's sizes need --output-brains own"; exit 1]
PACE_CELLS: sizeOf["--pace-cells";1i;1i;"something has to say how fast"]
DIR_ROWS: $[OWN_OUTPUTS; sizeOf["--direction-rows";3i;2i;TWO]; 0i]
/ How many cells enter a brain and how many leave it can be chosen too (user, 2026-12-27: "I want to be able to choose how big your input vector is and your
/ output vector is for each of the brains"). What leaves one brain enters the next, so those are one number: --eye-outputs, --touch-outputs and --reward-outputs
/ make up what enters the central brain, --central-outputs what enters the direction brain and, with --pace-cells, the speed brain. What comes from
/ outside: --receptors, --whiskers, --reward-inputs. A brain has a column for each cell on its longer edge; the shorter edge's are spread out evenly among them
META_COLS: sizeOf["--reward-cols";5i;3i;"a level for starving, one for full and one between"]
META_IN_LEN: sizeOf["--reward-inputs";META_COLS;3i;"a level for starving, one for full and one between"]
META_OUT_LEN: sizeOf["--reward-outputs";META_COLS;2i;"the first says how far back a meal teaches, the second how strongly"]
if[(hasFlag "--reward-cols")&META_COLS<META_IN_LEN|META_OUT_LEN; -2 "--reward-cols must be at least ",(string META_IN_LEN|META_OUT_LEN),": a column for each level of hunger or for each output, whichever are more"; exit 1]
if[not hasFlag "--reward-cols"; META_COLS: META_IN_LEN|META_OUT_LEN]
/ O.4: satiety scale edges between the reward brain's input cells (starving .. full), one level a cell. For other than 5 levels
/ they are read off the same curve (.brain.edgesFor)
if[not META_IN_LEN=5i; .brain.SAT_EDGES: .brain.edgesFor META_IN_LEN]
if[count flagVal "--sat-edges";
  .brain.SAT_EDGES: "F"$"," vs flagVal "--sat-edges";
  if[((META_IN_LEN-1)<>count .brain.SAT_EDGES)|(any null .brain.SAT_EDGES)|(any .brain.SAT_EDGES<=0f)|any 0>=1_deltas .brain.SAT_EDGES;
    -2 "--sat-edges must be ",(string META_IN_LEN-1)," increasing positive numbers, one fewer than the levels of hunger that enter the reward brain"; exit 1]]
/ Eyes (vision plan E.2, V.B1; the user, 2026-12-26: "it should have 2 vision inputs and outputs and brains that then come into the
/ central brain", and they "report what they're seeing"). --eyes N: 2 (default) or 1, each with a sight brain of its own. They
/ report everything in view by one rule. Nothing names a mouse or a dog, tags it or picks one out: "categorization of objects
/ outside of the perception of the brain shouldn't exist hard-coded into the system" (user, 2026-12-26). A tape's eyes are its own.
/ --receptors N: directions an eye tells apart, all round. Each has RECEPTOR_CELLS cells: red, green and blue cones, for narrow
/ things and for wide ones. --eye-outputs N: outputs of each sight brain, 8 or a multiple (default: one for each cone, or for each receptor if a cone has only one
/ column, --cone-columns 1). The game says how many eyes and receptors it has
RECEPTOR_CELLS: 6i
/ Today's sizes (the user, 2026-12-28: "make the default ... whatever the most effective brain configuration was"; researchNotes/BRAIN_SIZES.md): 100 central
/ rows, 16 directions an eye, and a place of its own for every colour all the way into the central brain (researchNotes/WHY_THESE_RESULTS.md §3). The brains before:
/ --receptors 48 --cone-columns 1 --pull-baseline off (for some hours that day), and --central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off (until then)
DEFAULT_RECEPTORS: 16i; DEFAULT_CENTRAL_ROWS: 100i; DEFAULT_CONE_COLS: 4i
/ --let-go on (default) | off: beside each output of a sight brain one that leads nowhere, so that the cat can see a thing without being
/ pushed by it. Which energy goes that way is learned, like every other route (vision plan)
if[not any flagVal["--let-go"]~/:("";"on";"off"); -2 "--let-go must be on or off"; exit 1]
LET_GO: not "off"~flagVal "--let-go"
/ --drain on (default) | off: above a tenth full, the brain loses a little energy after each bar (.brain.drain), as it always
/ has
if[not any flagVal["--drain"]~/:("";"on";"off"); -2 "--drain must be on or off"; exit 1]
DRAIN: not "off"~flagVal "--drain"
eyesOf:{[m] `int$sum 0<count each m`left`right}
seen0: $[fromTape; first tapeMsgs where `senses=tapeMsgs@\:`t; ()]
EYES: $[count flagVal "--eyes"; "I"$flagVal "--eyes"; fromTape; eyesOf seen0; 2i]
if[not EYES in 1 2i; -2 "The brain needs one or two eyes (--eyes 1 or 2)",$[fromTape; ": tapes from before 2026-12-26 have a named mouse and dog instead"; ""]; exit 1]
if[fromTape; if[not EYES=eyesOf seen0; -2 "--eyes ",(string EYES),": the tape was recorded with ",string eyesOf seen0; exit 1]]
RECEPTORS: $[count flagVal "--receptors"; "I"$flagVal "--receptors"; fromTape; `int$(count seen0`left) div RECEPTOR_CELLS; DEFAULT_RECEPTORS]
/ --cone-columns N: columns of its eye's brain that each cone has to itself (default 4). Light spreads some 2 columns on its way down 3 rows, so that the
/ light of neighbouring cones takes the same routes, and what is learned of one is done to the other (researchNotes/THEORY.md §13.3)
/ --eye-adapt N: an eye that adapts (brain-sizes plan F.9; the user, 2026-12-28: walking near a wall "it's not going to overload your senses any more than it
/ would standing away from a wall"). Each kind of cone in an eye sends at most N units a move, all its receptors together: when more is lit, the N are
/ spread evenly over all of it, by turns. One rule for everything in view; nothing says what a thing is. 0 (default): every receptor sends all it sees
EYE_ADAPT: sizeOf["--eye-adapt";0i;0i;"0 is an eye that doesn't adapt"]
CONE_COLS: sizeOf["--cone-columns";DEFAULT_CONE_COLS;1i;"a cone has to enter somewhere"]
EYE_OUTPUTS: $[count flagVal "--eye-outputs"; "I"$flagVal "--eye-outputs"; RECEPTORS*$[CONE_COLS>1; RECEPTOR_CELLS; 1i]]       / (with one column a cone has no room beside it to let go)
if[(null EYE_OUTPUTS)|(EYE_OUTPUTS<8i)|0<>EYE_OUTPUTS mod 8i; -2 "--eye-outputs must be 8 or a multiple of it"; exit 1]
/ More outputs than receptors: --eye-outputs may go up to one for each cone, 6 a receptor, so that a colour still has a place of its own when it enters the central brain
if[(null RECEPTORS)|0<>(RECEPTORS*RECEPTOR_CELLS) mod EYE_OUTPUTS; -2 "--receptors must be --eye-outputs or a multiple of it; or --eye-outputs a multiple of --receptors, up to 6 for each"; exit 1]
if[(EYE_OUTPUTS>RECEPTORS)&0<>EYE_OUTPUTS mod RECEPTORS; -2 "--eye-outputs must be as many for each receptor"; exit 1]
if[LET_GO&2>(CONE_COLS*RECEPTORS*RECEPTOR_CELLS) div EYE_OUTPUTS; -2 "so many --eye-outputs leave no column for letting go: --cone-columns 2 or more, or --let-go off"; exit 1]
/ --whiskers N: ways the cat feels for walls, evenly all round (the game says how many it has; a tape's are its own). --touch-outputs N: of the touch brain
IN_LEN: $[count flagVal "--whiskers"; "I"$flagVal "--whiskers"; fromTape; `int$count seen0`whiskers; 8i]
if[(null IN_LEN)|(IN_LEN<8i)|0<>IN_LEN mod 8i; -2 "--whiskers must be 8 or a multiple of it"; exit 1]
if[fromTape; if[not IN_LEN=count seen0`whiskers; -2 "--whiskers ",(string IN_LEN),": the tape was recorded with ",string count seen0`whiskers; exit 1]]
/ outputs: so many for each of the 8 directions
eightsOf:{[flag;default;least;why] v: sizeOf[flag;default;least;why]; if[0<>v mod 8i; -2 flag," must be 8 or a multiple of it: as many for each of the 8 directions"; exit 1]; v}
TOUCH_OUTS: eightsOf["--touch-outputs";8i;8i;"one for each of 8 directions"]
/ Modular brain (obstacles plan W.4, user 2026-11-02): sight, touch and reward brains feed a central brain
SENSE_ROWS: (EYES#SIGHT_ROWS),TOUCH_ROWS       / of each sense's brain: the eyes, then touch
/ Null unless given: params.q then makes it as tall as what enters at its side needs
/ --card auto|none|central|all: which brains live on the graphics card (.card); the others live in q (.home); auto: all or none, by size
ON_CARD: $[count flagVal "--card"; `$flagVal "--card"; `auto]
if[not ON_CARD in `auto`none`central`all; -2 "--card must be auto, none, central or all"; exit 1]
/ --card auto: brains of this many cells or more think on the card. Below, q is about as fast, and many small brains can run side by side
CARD_FROM: $[count flagVal "--card-from"; "J"$flagVal "--card-from"; 2000]
if[(null CARD_FROM)|CARD_FROM<0; -2 "--card-from must be a whole number of cells"; exit 1]
/ --move-directions N|all (brain-sizes plan S.6b; user, 2026-12-27: "we can add more than 8 directional output cells"): how many ways the central brain's
/ output cells pull the cat, evenly round the circle. all (default, the user's decision of 2026-12-28): each cell has a way of
/ its own; 8: the cells of one eighth all pull the same way (the default until then)
MOVE_DIRS: $[count flagVal "--move-directions"; $["all"~flagVal "--move-directions"; 0i; "I"$flagVal "--move-directions"]; 0i]
/ --central-ring on|off: the left and right sides of the central brain meet, as the directions of the world do (balance plan, A.5)
CENTRAL_RING: $[count flagVal "--central-ring"; `$flagVal "--central-ring"; `off]
if[not CENTRAL_RING in `on`off; -2 "--central-ring must be on or off"; exit 1]
/ --central-maps one|many: the order of the cells along the top and bottom of the central brain. one: all cells of a direction side by side, one map of the
/ world across the whole brain. many: eight neighbours are a whole map, a cell for each direction, and there are as many maps as a direction has cells
/ (one for each cone of each eye, and touch): every direction is within 4 cells of every other, however wide the brain (cell-network plan §1; THEORY.md §13.2)
CENTRAL_MAPS: $[count flagVal "--central-maps"; `$flagVal "--central-maps"; `one]
if[not CENTRAL_MAPS in `one`many; -2 "--central-maps must be one or many"; exit 1]
CENTRAL_ROWS: $[count flagVal "--central-rows"; "I"$flagVal "--central-rows"; 0Ni]
if[(hasFlag "--central-rows") & null CENTRAL_ROWS; -2 "--central-rows must be a whole number"; exit 1]
noTouch: hasFlag "--no-touch"
META_ENTRY: $[count flagVal "--meta-entry"; `$flagVal "--meta-entry"; `right]
if[not META_ENTRY in `right`none; -2 "--meta-entry must be right or none"; exit 1]
/ When it enters: still (default): after a move that went nowhere, so that it makes the cat roam and doesn't bend a chase; idle:
/ only in a bar in which no sense reports anything; or always
META_WHEN: $[count flagVal "--meta-when"; `$flagVal "--meta-when"; `still]
if[not META_WHEN in `always`idle`still; -2 "--meta-when must be always, idle or still"; exit 1]
SIGHT_LABEL: 7i; TOUCH_LABEL: 6i; SPEED_LABEL: 7i   / incoming-direction labels into the central brain, and into the speed brain
/ G.R5 two-timescale weights (synaptic consolidation): see .syn.towardsMemory / .syn.consolidate
twoTS: hasFlag "--two-timescale"
TAU_FAST: $[count flagVal "--tau-fast"; "F"$flagVal "--tau-fast"; 80f]
TAU_SLOW: $[count flagVal "--tau-slow"; "F"$flagVal "--tau-slow"; 200f]
if[(null TAU_FAST)|TAU_FAST<2f; -2 "--tau-fast must be at least 2 relaxation periods"; exit 1]
if[(null TAU_SLOW)|TAU_SLOW<1f; -2 "--tau-slow must be at least 1 relaxation period"; exit 1]
if[((hasFlag "--tau-fast")|hasFlag "--tau-slow") & not twoTS; -2 "--tau-fast/--tau-slow need --two-timescale"; exit 1]
/ G.R4 bounded weights (MAX-MIN Ant System): cap/floor ratio. With the default 80,000:1 a floor route
/ next to a capped one is chosen ~0.001% of the time, so old habits are slow to un-learn. Lowering R
/ guarantees every route a minimum chance. Initial weights are 25-1000, so R must be >= 40.
/ Catch-rate plan (plans/completed/CATCH_RATE_PLAN.md; default since 2026-11-08): the weight floor, 100 (original 25).
/ A higher floor keeps punished routes more available (spontaneity), but re-learning needs
/ ln(1 + hebb/floor) > punish log-step per bar (CATCH_RATE_ANALYSIS.md §3.2): 100 is about half that limit at hebb 250
/ and 4 punish calls. Initial weights stay 25-1000 (.syn.INIT_MIN); the floor applies from the first relaxation.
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
/ Catch-rate plan (default 0.5 since 2026-11-08; original 1): relaxation strength of the primary brain. Each relaxation period (5 bars) multiplies a weight by
/ 1 - D*(1-u), u = RELAX_LO + RELAX_SPAN*U(0,1), so D scales the loss (D = 0.5 halves it). The meta-brain's relaxation is
/ unchanged (the plan's model has no meta-brain; plan §7 decision 3). D = 1 uses the original constants exactly.
/ Unless given, it is derived in params.q (0.5 per slice visit: 0.5 x 8 / vision slices; CONSTANT_SCALING.md §5).
RELAX_MULT: $[count flagVal "--relax-mult"; "F"$flagVal "--relax-mult"; 0n]
if[(hasFlag "--relax-mult") & (null RELAX_MULT)|(RELAX_MULT<0f)|RELAX_MULT>1f%1f-.syn.RELAX_LO; -2 "--relax-mult must be from 0 to ",string 1f%1f-.syn.RELAX_LO; exit 1]
if[twoTS & hasFlag "--relax-mult"; -2 "--relax-mult doesn't apply with --two-timescale (it relaxes towards the slow memory instead)"; exit 1]
/ --relax-bend P: the shape of it, in the big brain (the user, 2027-01-02: an acceleration, not just a rate; balance plan §1.7). The share a weight
/ loses is times (weight / --relax-at)^P: 0: the same share for all; above 0 the strong lose a larger share, so every lead shrinks by itself
RELAX_BEND: $[count flagVal "--relax-bend"; "F"$flagVal "--relax-bend"; 0f]
if[(null RELAX_BEND)|(RELAX_BEND<0f)|RELAX_BEND>3f; -2 "--relax-bend must be from 0 to 3"; exit 1]
RELAX_AT: $[count flagVal "--relax-at"; "F"$flagVal "--relax-at"; 10000f]
if[(null RELAX_AT)|RELAX_AT<1f; -2 "--relax-at must be a weight, at least 1"; exit 1]
if[twoTS & 0f<RELAX_BEND; -2 "--relax-bend doesn't apply with --two-timescale"; exit 1]
/ --sight-relax-mult D: the same for the sight brains alone (brain-sizes plan F.10; the user, 2026-12-28: "a bit slower in that site brain ... it's more about
/ developing a long-term understanding of patterns within its input"). Default: --relax-mult, like every other brain
SIGHT_RELAX: $[count flagVal "--sight-relax-mult"; "F"$flagVal "--sight-relax-mult"; 0n]
if[(hasFlag "--sight-relax-mult") & (null SIGHT_RELAX)|(SIGHT_RELAX<0f)|SIGHT_RELAX>1f%1f-.syn.RELAX_LO; -2 "--sight-relax-mult must be from 0 to ",string 1f%1f-.syn.RELAX_LO; exit 1]
if[twoTS & hasFlag "--sight-relax-mult"; -2 "--sight-relax-mult doesn't apply with --two-timescale (it relaxes towards the slow memory instead)"; exit 1]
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
/ --pull-away N: in the very move that a wall stopped, what pulled away from the wall is strengthened, by N reinforce calls. Relief
/ needs a free move first, and a cat whose every move goes into the wall never makes one (vision plan)
PULL_AWAY: $[count flagVal "--pull-away"; "I"$flagVal "--pull-away"; 4i]
if[(null PULL_AWAY)|PULL_AWAY<0i; -2 "--pull-away must be 0 or a positive integer"; exit 1]
/ --wall-credit: whose fault a hit is, when a route's energy went several ways. lean (default since 2026-12-27): what counts is where it went on
/ balance, unit by unit: a route that led only into the wall gets the whole pain, one that led only away all of --pull-away, one that led both
/ ways as much of either as it leaned that way. union: one unit into the wall is enough for the whole pain and one away for all of --pull-away.
/ In a brain 100 rows deep two routes in three near the top led both ways, so pushing against a wall strengthened what had caused it
WALL_CREDIT: $[count flagVal "--wall-credit"; `$flagVal "--wall-credit"; `lean]
if[not WALL_CREDIT in `lean`union; -2 "--wall-credit must be lean or union"; exit 1]
/ --pull-credit: the same question for what a move teaches with a mouse in sight. sum: a route gets what each of its pulls says, added up.
/ lean (default): their mean, by the units each carried. Deep in a big brain most routes serve several pulls, and a sum let them learn faster than the rest
PULL_CREDIT: $[count flagVal "--pull-credit"; `$flagVal "--pull-credit"; `lean]
if[not PULL_CREDIT in `lean`sum; -2 "--pull-credit must be lean or sum"; exit 1]
/ --pull-baseline on (default since 2026-12-28) | off: what a pull is worth is how much better it points than a pull in any direction would on average. A pull is judged by the
/ mouse it points to best; with one mouse a random pull is worth 0 so, with three 0.61, and then nearly every pull is praised (researchNotes/THEORY.md §13.4)
if[not any flagVal["--pull-baseline"]~/:("";"on";"off"); -2 "--pull-baseline must be on or off"; exit 1]
PULL_BASELINE: not "off"~flagVal "--pull-baseline"
/ --lacking L: how far a pull is judged by what the move still lacked (vision plan). 0: only by its own direction to the mouse. 1: by
/ how much more it pointed towards the mouse than the whole move did, so a pull that is always there and says nothing about the
/ mouse is unlearned instead of drowning the ones that do, and a move that was right teaches nothing
LACKING: $[count flagVal "--lacking"; "F"$flagVal "--lacking"; 0f]
if[(null LACKING)|not LACKING within 0 1f; -2 "--lacking must be a number from 0 to 1"; exit 1]
/ --pull-cost C: a pull has to earn its keep (vision plan). It is judged by its cosine to the mouse less C, strengthened above that and
/ weakened below, in proportion (--pull-gain G calls for a whole 1), so one that is right as often as wrong fades. Default 0.25;
/ off: the old rule, strengthened inside the adaptive cone and one punishment outside it
PULL_COST: $["off"~flagVal "--pull-cost"; 0n; count flagVal "--pull-cost"; "F"$flagVal "--pull-cost"; 0.25]
if[(count flagVal "--pull-cost") & (not "off"~flagVal "--pull-cost") & not PULL_COST within 0 1f; -2 "--pull-cost must be a number from 0 to 1"; exit 1]
PULL_GAIN: $[count flagVal "--pull-gain"; "F"$flagVal "--pull-gain"; 4f]
if[(null PULL_GAIN)|PULL_GAIN<=0f; -2 "--pull-gain must be a positive number"; exit 1]
/ --let-go-gain G: letting go was a mistake when too little was left to move with. A move of the brain's own that came out short of a whole
/ one, with the mouse in sight, weakens what was let go, each unit by its share of what was missing: G calls when as much was missing as was let go. Without
/ it cats that had learned to let walls go kept letting the mouse go too when the walls were gone, and crept (vision plan)
LET_GO_GAIN: $[count flagVal "--let-go-gain"; "F"$flagVal "--let-go-gain"; 8f]
if[(null LET_GO_GAIN)|LET_GO_GAIN<0f; -2 "--let-go-gain must be 0 or a positive number"; exit 1]
/ --steer-lesson: who marks a move that a person steered (mind-control plan, decision 2). mark: the key moves the body, the brain's energy goes
/ its own way, and each of its pulls is marked by how far it agreed with the key, as it is with the way to a mouse otherwise
STEER_LESSON: $[count flagVal "--steer-lesson"; `$flagVal "--steer-lesson"; `person]
if[not STEER_LESSON in `person`rules`mark; -2 "--steer-lesson must be person, rules or mark"; exit 1]
/ --strategic-gate N: strategic reinforcement needs at least N catches in the last RATE_WINDOW (200) bars (default 3)
STRAT_GATE: $[count flagVal "--strategic-gate"; "I"$flagVal "--strategic-gate"; 3i]
if[(null STRAT_GATE)|STRAT_GATE<1i; -2 "--strategic-gate must be a positive integer"; exit 1]
/ G.3(b): rewards multiply weights, so they are steps in log space (reinforce +0.80, punish -0.84,
/ catch boost +0.41 per bar, strategic +0.095*m per lookback bar). REWARD_SCALE multiplies every
/ primary-brain step by L, keeping the same RNG draws; 1 is the original behaviour exactly.
REWARD_SCALE: $[count flagVal "--reward-scale"; "F"$flagVal "--reward-scale"; 0.5]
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
/ --pain: what a hurt does to the routes that led to it (pain plan, Stage A; the user, 2026-12-28: it "either directly reduces the weights for the last 30
/ bars that got it to that position, or ... just scrambles everything, so you're back to square one"). Only bites hurt this way so far; walls have their own lesson
/ today (default): a bite weakens every route used in the last CATCH_WINDOW (20) bars, once for each use, by what a meal gives a use
/ none: a bite teaches nothing (short tests of 2026-12-29: twice the catches among walls and 4 dogs, perhaps a few more bites; plan §10)
/ weaken: the same for the bars and by the blame that the flags below say
/ scramble: at every place the energy passed, all 8 ways on are drawn part of the way back to fresh random strengths, a newborn's
PAIN: $[count flagVal "--pain"; `$flagVal "--pain"; `today]
if[not PAIN in `today`none`weaken`scramble; -2 "--pain must be today, none, weaken or scramble"; exit 1]
if[(PAIN in `today`none)&any hasFlag each ("--pain-reach";"--pain-strength";"--pain-blame";"--pain-usual"); -2 "--pain-reach, --pain-strength, --pain-blame and --pain-usual need --pain weaken or scramble"; exit 1]
/ --pain-reach N: how many bars back a hurt reaches, in reference bars of 0.1 s, the one that hurt included. The history holds 100
PAIN_REACH: $[count flagVal "--pain-reach"; "I"$flagVal "--pain-reach"; 30i]
if[(null PAIN_REACH)|not PAIN_REACH within 1 100i; -2 "--pain-reach must be from 1 to 100 bars"; exit 1]
/ --pain-strength S: a use to blame takes from a route what S meals give a use (weaken: weight / CATCH_MULT^S; scramble: the part 1 - 1/CATCH_MULT^S of
/ the way back, so that both take as much from a strong route)
PAIN_STRENGTH: $[count flagVal "--pain-strength"; "F"$flagVal "--pain-strength"; 1f]
if[(null PAIN_STRENGTH)|PAIN_STRENGTH<=0f; -2 "--pain-strength must be a positive number"; exit 1]
/ --pain-blame: who is to blame. all: every route, by how often it was used in those bars. unusual: by how much more often than it usually is, so that what the
/ cat does all day gets nearly none, and what only happens before a hurt all of it. whole (scramble only): every way in the whole brain, as if used once
PAIN_BLAME: $[count flagVal "--pain-blame"; `$flagVal "--pain-blame"; `all]
if[not PAIN_BLAME in `all`unusual`whole; -2 "--pain-blame must be all, unusual or whole"; exit 1]
if[(PAIN_BLAME=`whole)&not PAIN=`scramble; -2 "--pain-blame whole needs --pain scramble"; exit 1]
/ --pain-usual N: "usually" is a route's average use over about the last N reference bars, the latest counting most
PAIN_USUAL: $[count flagVal "--pain-usual"; "I"$flagVal "--pain-usual"; 1000i]
if[(null PAIN_USUAL)|PAIN_USUAL<2i; -2 "--pain-usual must be at least 2 bars"; exit 1]
/ --feeling (pain plan, Stage B; the user, 2026-12-28: "there's pain and there's pleasure", and "a system that rewards escape from danger ... as much as there is something
/ that punishes getting into trouble"): how things are going teaches the routes of the last moves. Danger falling is pleasure and strengthens them, danger rising and
/ hurts are pain and weaken them; what goes into danger and out again adds up to nothing. It takes the place of a bite's own rule (--pain)
/ learned (default since 2026-12-29, the user's design): danger is what the front part of the feeling's brain has learned to expect: it sees how much of each colour is in view and how that changes, says how
/ dangerous that is, and learns from nothing but whether a hurt followed (.feel, --danger-...)
/ off: no such brain, and a bite has its own rule (--pain; also when --pain is given), as before 2026-12-29. told: FOR TESTS ONLY, never a default: danger is how close the nearest thing is that can hurt, a dog in sight or a wall, which the world measures.
/ What is dangerous, and how near it is, only the brain may find out
FEELING: $[count flagVal "--feeling"; `$flagVal "--feeling"; hasFlag "--pain"; `off; `learned]
if[(FEELING=`learned)&0<>RECEPTORS mod 8i; if[hasFlag "--feeling"; -2 "--feeling learned looks 8 ways: --receptors must be a multiple of 8"; exit 1]; -1 "Note: no feeling with ",(string RECEPTORS)," receptors: it looks 8 ways, so they would have to be a multiple of 8"; FEELING: `off]
if[not FEELING in `off`told`learned; -2 "--feeling must be off, learned or told"; exit 1]
FEELING_FLAGS: "--",/:" " vs "feeling-reach feeling-gain bite-hurts hit-hurts ache-fades feeling-blame feeling-brain feeling-rows feeling-pull feeling-hebb feeling-quiet feeling-usual feeling-cost third-eye-unit growth-bars feeling-half mood mood-rows mood-cols mood-entry mood-hebb mood-gain mood-far mood-strong mood-usual"
DANGER_FLAGS: "--",/:" " vs "danger-from danger-rows danger-looks danger-gain danger-hebb danger-usual danger-ahead danger-follows danger-evidence flinch flinch-steep flinch-at fear-rise fear-fade turns turn-rows turn-gain turn-open turn-looks turn-hebb turn-sure turn-over"
if[(FEELING=`off)&any hasFlag each FEELING_FLAGS; -2 (", " sv FEELING_FLAGS where hasFlag each FEELING_FLAGS)," need --feeling learned (or told)"; exit 1]
if[(not FEELING=`learned)&any hasFlag each DANGER_FLAGS; -2 (", " sv DANGER_FLAGS where hasFlag each DANGER_FLAGS)," need --feeling learned"; exit 1]
if[(not FEELING=`told)&hasFlag "--danger-range"; -2 "--danger-range needs --feeling told"; exit 1]
if[(not FEELING=`off)&hasFlag "--pain"; -2 "--pain is the bite's own rule: --feeling takes its place"; exit 1]
/ --feeling-reach N: a feeling teaches the routes of the last N reference bars (0.1 s)
FEEL_REACH: $[count flagVal "--feeling-reach"; "I"$flagVal "--feeling-reach"; 5i]
if[(null FEEL_REACH)|not FEEL_REACH within 1 99i; -2 "--feeling-reach must be from 1 to 99 bars"; exit 1]
/ --feeling-gain G: calls (as many as a move straight to a mouse gets with --pull-gain G) for danger that goes from none to all, or the reverse
FEEL_GAIN: $[count flagVal "--feeling-gain"; "F"$flagVal "--feeling-gain"; 4f]
if[(null FEEL_GAIN)|FEEL_GAIN<0f; -2 "--feeling-gain must be 0 or a positive number"; exit 1]
/ --bite-hurts H, --hit-hurts H: how much a bite hurts, and a move that a wall stopped at pace 1 (faster: more), where danger from none to all is 1
BITE_HURTS: $[count flagVal "--bite-hurts"; "F"$flagVal "--bite-hurts"; 0.5]
HIT_HURTS: $[count flagVal "--hit-hurts"; "F"$flagVal "--hit-hurts"; 0.125]
if[any {(null x)|x<0f} each BITE_HURTS,HIT_HURTS; -2 "--bite-hurts and --hit-hurts must be 0 or positive numbers"; exit 1]
/ --ache-fades N: a hurt goes on aching, and an ache of 1 is gone in N reference bars: a bite's in half of that, a small knock's at once. Hurting on in the same way, as
/ in pushing against a wall, is then no news and teaches nothing, and its end is relief: what got the cat out of it is rewarded
ACHE_FADES: $[count flagVal "--ache-fades"; "F"$flagVal "--ache-fades"; 10f]
if[(null ACHE_FADES)|ACHE_FADES<=0f; -2 "--ache-fades must be a positive number of bars"; exit 1]
/ --feeling-blame way|all: whom a feeling teaches. way (default): a route by how far its energy pulled the way the cat then went: with it in full, square to it nothing,
/ against it the reverse, so pain weakens what took the cat there and strengthens what held it back. all: every route of the move alike
FEEL_BLAME: $[count flagVal "--feeling-blame"; `$flagVal "--feeling-blame"; `way]
if[not FEEL_BLAME in `way`all; -2 "--feeling-blame must be way or all"; exit 1]
/ --feeling-brain on (off): the feeling has a small brain of its own that pulls the cat beside the big one, and teaches that one only: the big brain's hunting is left alone.
/ The third eye feeds it, direction by direction (--feeling-usual). It pulls in danger alone, the harder the greater the danger
FEEL_BRAIN: $[count flagVal "--feeling-brain"; `$flagVal "--feeling-brain"; `off]
if[not FEEL_BRAIN in `on`off; -2 "--feeling-brain must be on or off"; exit 1]
FEEL_BRAIN: FEEL_BRAIN=`on
/ --feeling-usual N: the third eye tells this brain what is more than usual, usual being an average over about the last N reference bars. A wall that is always there then says
/ nothing and a dog stands out (pain plan 10: simple lessons on that point away from a dog in recorded lives at 0.7, on how much there is at 0.3, 1 being straight away)
FEEL_USUAL: $[count flagVal "--feeling-usual"; "I"$flagVal "--feeling-usual"; 100i]
if[(null FEEL_USUAL)|FEEL_USUAL<1i; -2 "--feeling-usual must be a positive number of bars"; exit 1]
/ --feeling-quiet N: exits beside each way's that pull nowhere, so that it can learn what to be silent about (0: every unit pulls some way)
FEEL_QUIET: $[count flagVal "--feeling-quiet"; "I"$flagVal "--feeling-quiet"; 0i]
if[(null FEEL_QUIET)|FEEL_QUIET<0i; -2 "--feeling-quiet must be 0 or a positive number"; exit 1]
/ --feeling-cost C: every pull costs C calls, whatever came of it, so that one that says nothing fades and its energy leaves in silence
FEEL_COST: $[count flagVal "--feeling-cost"; "F"$flagVal "--feeling-cost"; 0f]
if[(null FEEL_COST)|FEEL_COST<0f; -2 "--feeling-cost must be 0 or a positive number"; exit 1]
/ --feeling-rows N: its depth. What comes in from one side has to reach every way out, 4 columns on at most (8 with quiet exits): energy spreads 1.35 x sqrt N columns (THEORY.md 13.2)
FEEL_ROWS: $[count flagVal "--feeling-rows"; "I"$flagVal "--feeling-rows"; 6i]
if[(null FEEL_ROWS)|FEEL_ROWS<1i; -2 "--feeling-rows must be a positive number"; exit 1]
/ --feeling-pull P: a unit that leaves it counts as much as P x danger units of the big brain's
FEEL_PULL: $[count flagVal "--feeling-pull"; "F"$flagVal "--feeling-pull"; 4f]
if[(null FEEL_PULL)|FEEL_PULL<0f; -2 "--feeling-pull must be 0 or a positive number"; exit 1]
/ --feeling-hebb N: what a use alone adds to one of its routes (the big brain's: --hebb). It has few lessons, so habit has to weigh little beside them
FEEL_HEBB: $[count flagVal "--feeling-hebb"; "I"$flagVal "--feeling-hebb"; 100i]
if[(null FEEL_HEBB)|FEEL_HEBB<1i; -2 "--feeling-hebb must be a positive number"; exit 1]
/ --third-eye-unit N: so much light of one colour in one direction, of both eyes together, is a unit for it; two units at most
EYE3_UNIT: $[count flagVal "--third-eye-unit"; "I"$flagVal "--third-eye-unit"; 2i]
if[(null EYE3_UNIT)|EYE3_UNIT<1i; -2 "--third-eye-unit must be a positive number"; exit 1]
/ --danger-range R (told): danger is 0 from R units off, edge to edge, and 1 at touching. 5 is one move at pace 1 (the user: "very, very close")
DANGER_RANGE: $[count flagVal "--danger-range"; "F"$flagVal "--danger-range"; 5f]
if[(null DANGER_RANGE)|DANGER_RANGE<=0f; -2 "--danger-range must be a positive number"; exit 1]
/ --growth-bars N: the third eye and the feeling's touch report how much more there is of each than N reference bars ago
GROWTH_BARS: $[count flagVal "--growth-bars"; "I"$flagVal "--growth-bars"; 3i]
if[(null GROWTH_BARS)|GROWTH_BARS<1i; -2 "--growth-bars must be a positive number of bars"; exit 1]
/ ---- the front part (--feeling learned): what is danger? Its numbers were chosen on recorded lives (danger_school.q; pain plan 10, B.3). It works once every 0.1 s, however finely time is cut
/ a number from a flag, or its default; refused below least
numberOf:{[flag;default;least] v: $[count s: flagVal flag; "F"$s; `float$default]; if[(null v)|v<least; -2 flag," must be a number from ",(string least)," up"; exit 1]; v}
/ --danger-from eye|sight|both: what it sees: the third eye and the touch beside it, what leaves the two sight brains (of each kind of cone), or both
DANGER_FROM: $[count flagVal "--danger-from"; `$flagVal "--danger-from"; `eye]
if[not DANGER_FROM in `eye`sight`both; -2 "--danger-from must be eye, sight or both"; exit 1]
/ --danger-rows N: its depth. --danger-looks N: how often it is shown a moment. --danger-gain G: calls for being wholly wrong about a way. --danger-hebb N: what a use adds to a route
/ --danger-usual N: "usual" is an average over about the last N reference bars. --danger-ahead N: a hurt within N reference bars is what it has to foresee
/ --danger-follows F: how fast it follows how often a hurt comes, a part of the difference each time. --danger-evidence E: what one cell that speaks for danger with all its units adds to the log of the odds
DANGER_ROWS: `int$numberOf["--danger-rows";3;1]; DANGER_LOOKS: `long$numberOf["--danger-looks";1;1]; DANGER_GAIN: numberOf["--danger-gain";1;0]; DANGER_HEBB: `int$numberOf["--danger-hebb";20;1]
DANGER_USUAL: numberOf["--danger-usual";300;1]; DANGER_AHEAD: `long$numberOf["--danger-ahead";5;1]; DANGER_FOLLOWS: numberOf["--danger-follows";0.01;0]; DANGER_EVIDENCE: numberOf["--danger-evidence";0.5;0]
/ --flinch P: born, not learned: danger on one side pushes the cat to the other, as hard as P x (how much more dangerous that side is) units of the big brain's. What is dangerous is learned; 0: no such push
FLINCH: numberOf["--flinch";60;0]
/ --flinch-steep S, --flinch-at D: the shape of that push. It grows as the S-th power of how much more dangerous a way is, and is P units for each whole danger at a difference of D: above 1 it is
/ weak where danger is small (far off) and strong where it is great (near). 1: in proportion (balance plan C.1)
FLINCH_STEEP: numberOf["--flinch-steep";1;0]; FLINCH_AT: numberOf["--flinch-at";0.2;0]
if[0f=FLINCH_AT; -2 "--flinch-at must be above 0"; exit 1]
/ --fear-rise R, --fear-fade R: how fast the fear that pushes follows how dangerous each way is found: the part of the difference it makes up in a tenth of a second, where there is more danger than
/ before and where there is less. 1 and 1: at once, so that it jumps about as the small brain's answers do; 1 and 0.3: it starts at once and lasts a few moves (balance plan C.2). What is learned hears the answers themselves
FEAR_RISE: numberOf["--fear-rise";1;0]; FEAR_FADE: numberOf["--fear-fade";1;0]; FEAR_LASTS: not all 1f=FEAR_RISE,FEAR_FADE
if[any {(x<=0f)|x>1f} FEAR_RISE,FEAR_FADE; -2 "--fear-rise and --fear-fade must be above 0, and 1 at most"; exit 1]
/ --turns learned|born: which way it pushes from what is dangerous. learned: a small brain says of each turn whether going there eases the danger, and is taught by whether it did (.feel.turnTold), so
/ that a cat whose legs go another way can find out; born: always straight away
/ --turn-rows N: its depth. --turn-gain G: calls for danger whose odds fell to a third (by 1 in their logarithm). --turn-open P: the part of a lesson that is left where it is wholly sure (0: then it never changes its mind). --turn-looks N: how often it is asked about each turn. --turn-hebb N: what a use adds to a route
TURNS: $[count flagVal "--turns"; `$flagVal "--turns"; `learned]
if[not TURNS in `learned`born; -2 "--turns must be learned or born"; exit 1]
TURN_ROWS: `int$numberOf["--turn-rows";3;1]; TURN_GAIN: numberOf["--turn-gain";3;0]; TURN_OPEN: numberOf["--turn-open";0.3;0]; TURN_LOOKS: `long$numberOf["--turn-looks";2;1]; TURN_HEBB: `int$numberOf["--turn-hebb";20;1]
/ --turn-sure S: so sure (0 to 1) is sure enough to push with all of --flinch; less sure, it pushes less
TURN_SURE: numberOf["--turn-sure";0.2;0.001]
/ --turn-over N: the push follows what it said over about the last N reference bars
TURN_OVER: numberOf["--turn-over";20;1]
/ --feeling-half both|pain|pleasure: which feelings teach (pain plan B.5)
FEEL_HALF: $[count flagVal "--feeling-half"; `$flagVal "--feeling-half"; `both]
if[not FEEL_HALF in `both`pain`pleasure; -2 "--feeling-half must be both, pain or pleasure"; exit 1]
/ --born-with FILE: a newborn cat whose second meta-brain is another's: what the feeling's brains had learned when FILE was written (the weights of a run with --feeling, or
/ round_school.q --save). One life is too short to learn what is dangerous (pain plan 10): it takes the hurts of several
/ Without the flag: the instincts in q/instincts/fear, what one such brain learned in 8 recorded lives. none: it has everything to learn itself. A brain of another size starts without them
INSTINCTS: "q/instincts/fear"
bornWith: flagVal "--born-with"; instinctive: (0=count bornWith)&(FEELING=`learned)&(DANGER_FROM=`eye)&not ()~key hsym `$INSTINCTS
if[bornWith~"none"; bornWith: ""]
if[(hasFlag "--born-with")&FEELING=`off; -2 "--born-with needs --feeling learned (or told)"; exit 1]
/ ---- the lower part (--mood on, the default with --feeling learned; pain plan, Stage C; the user: "that metabrain controls the larger reward system of the general brain, and that metabrain is also plugged into the general brain as well") ----
/ A feeling enters it, pleasure on the left, nothing much in the middle, pain on the right. What leaves says how far back this feeling teaches the big brain's routes and how strongly
MOOD_ON: $[count flagVal "--mood"; `$flagVal "--mood"; `off`on FEELING=`learned]
if[not MOOD_ON in `on`off; -2 "--mood must be on or off"; exit 1]
MOOD_ON: MOOD_ON=`on
if[FEEL_BRAIN&(not MOOD_ON)&hasFlag "--feeling-blame"; -2 "--feeling-blame is about the big brain, which --feeling-brain on leaves alone"; exit 1]
/ --mood-rows, --mood-cols: its size. --mood-hebb N: what a use adds to a route
MOOD_ROWS: sizeOf["--mood-rows";3i;2i;TWO]; MOOD_COLS: sizeOf["--mood-cols";5i;4i;"two that say how far back and two that say how strongly"]; MOOD_HEBB: `int$numberOf["--mood-hebb";20;1]
/ --mood-entry left|none: all that leaves it enters the central brain too, by the left edge, a row for each output, when it feels something
MOOD_ENTRY: $[count flagVal "--mood-entry"; `$flagVal "--mood-entry"; `left]
if[not MOOD_ENTRY in `left`none; -2 "--mood-entry must be left or none"; exit 1]
/ --mood-pain weaken|scramble: what pain does to the big brain's routes: takes from those used, or draws all 8 ways on at every place the energy passed that part of the way back to a newborn's
MOOD_PAIN: $[count flagVal "--mood-pain"; `$flagVal "--mood-pain"; `weaken]
if[not MOOD_PAIN in `weaken`scramble; -2 "--mood-pain must be weaken or scramble"; exit 1]
/ --mood-gain G: calls of the big brain's routes for a feeling of 1. --mood-far N: the farthest back it can choose, in reference bars (the nearest: 1)
/ --mood-strong S: the strongest it can choose, times --mood-gain (the weakest: 1/S). --mood-usual N: how big a feeling usually is, over about the last N reference bars
MOOD_GAIN: numberOf["--mood-gain";4;0]; MOOD_FAR: numberOf["--mood-far";10;1]; MOOD_STRONG: numberOf["--mood-strong";2;1]; MOOD_USUAL: numberOf["--mood-usual";100;1]
if[MOOD_FAR>99f; -2 "--mood-far must be 99 bars at most"; exit 1]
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
/ 600 since 2026-12-26, found for whole eyes, whose many units each earn little (vision plan §8.11); --hebb derived: from the
/ re-learning limit (CONSTANT_SCALING.md §4), in params.q
.brain.HEBB: $["derived"~flagVal "--hebb"; 0Ni; count flagVal "--hebb"; "I"$flagVal "--hebb"; 600i]
if[(not "derived"~flagVal "--hebb") & (null .brain.HEBB)|.brain.HEBB<=0i; -2 "--hebb must be a positive integer (unconditional reinforcement is never removed)"; exit 1]
/ Phase R margins and references (CONSTANT_SCALING.md §8). --steps-per-bar overrides the derived steps per bar.
STEPS_ARG: $[count flagVal "--steps-per-bar"; "I"$flagVal "--steps-per-bar"; 0Ni]
if[(hasFlag "--steps-per-bar") & (null STEPS_ARG)|STEPS_ARG<1i; -2 "--steps-per-bar must be a positive integer"; exit 1]
/ --lesson-steps N|bar: how large a lesson is, as in a brain of N steps a bar (default .scale.LESSON_STEPS, whatever the depth); bar: of this
/ brain's own steps, as until 2026-12-27
LESSON_ARG: $["bar"~flagVal "--lesson-steps"; 0i; hasFlag "--lesson-steps"; "I"$flagVal "--lesson-steps"; .scale.LESSON_STEPS]
if[(null LESSON_ARG)|(LESSON_ARG<1i)&not "bar"~flagVal "--lesson-steps"; -2 "--lesson-steps must be a positive integer, or bar"; exit 1]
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
/ --depth-sweeps: the most steps of the energy that a measurement follows (.signal). 0: 1,200, or 20 moves' worth of steps when that is more
DEPTH_SWEEPS: $[count flagVal "--depth-sweeps"; "J"$flagVal "--depth-sweeps"; 0]
if[(null DEPTH_SWEEPS)|DEPTH_SWEEPS<0; -2 "--depth-sweeps must be a positive whole number"; exit 1]
.brain.hebbEnabled: not noLearning
outputDir: flagVal "--output-dir"
if[0=count outputDir; outputDir: "results/seed",string userSeed]
if[not last[outputDir]="/"; outputDir,:"/"]
