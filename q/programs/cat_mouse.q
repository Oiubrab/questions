/ Cat-Mouse Learning Simulation
/ The world is the Godot game (godot/), run here without a window; q is the cat's brain (viewer plan G2.6). They meet only
/ in messages: senses in, moves out. (The original world, written in q, was removed on 2026-12-25; it is in the git
/ history up to commit be8e563.)

/ Usage (run from repo root):
/   q q/programs/cat_mouse.q --seed 42 --bars 20000 [flags]
/ Flags:
/   --seed N              RNG seed (or first positional arg); default: time of day
/   --bars N              how long to run, in bars of 0.1 s of the world's time (default 20000)
/   --speed S             seconds of the world a second (default 4 here, 1 in the game's window; as fast as it goes with
/                         --lockstep or a scripted --policy). Up to 8 the brain keeps up (researchNotes/LATENCY_RESULTS.md)
/   --lockstep            the world waits for the brain: nothing is missed, and a seed gives the same run every time. With
/                         --tick-rate 10 --even-steps false --mouse-moves jumps too, it is the old q world's grain, and fast
/   (and any other setting of the game by its own name: godot/game/settings.gd)
/   --output-dir DIR      where CSVs and weights go (default results/seed<N>/)
/   --load-weights FILE   warm start from a weights_seed<N>.bin written by an earlier run
/   --meta-only           same as --no-direct-rewards (no tactical per-bar rewards)
/   --no-direct-rewards
/   --no-meta-rewards     disable strategic (meta-controlled) reinforcement of the primary brain
/   --ablate-meta         treat meta-brain output as all-zero: no cross-flow, minimum scope/magnitude
/   --no-learning        disable Hebbian updates, rewards, and relaxation
/ Defaults: cosine direction reward, reward scale 0.5, hebb 600, angle wiring (the two eyes' settings, 2026-12-26).
/   --raw-dot-reward      direction reward uses the raw (unnormalised) move . direction product, as
/                         before G.3a (not with --credit own). --cos-reward (the default) is still accepted
/   --reward-scale L      multiply every primary-brain reward's log-step by L (default 0.5; 1 = original; G.3b)
/   --pg-update           direct reward becomes a policy-gradient update in log space (G.R2)
/   --pg-eta E            step size for --pg-update (default 0.3)
/   --rpe                 with --pg-update: reward = cosine minus its running average (G.R1)
/   --rpe-rate B          running-average rate for --rpe (default 0.01, ~100 moves)
/   --hebb N              unconditional per-use reinforcement of a route (default 600; derived: from the re-learning limit,
/                         111 for today's brain; original 1000; G.R3)
/   --weight-ratio R      synapse cap = R x floor (G.R4). Without it the cap is 2,000,000 whatever the floor
/                         (ratio 20,000 at the default floor 100; 80,000 at the original 25). Lower R keeps
/                         every route explorable (MAX-MIN Ant System); R x floor >= 1000 so initial weights fit
/ Catch-rate defaults (since 2026-11-08, plans/completed/CATCH_RATE_PLAN.md §6): punishment from bar 1, floor 100, primary relaxation x0.5.
/   --punish-calls N      neutral and bad moves both get N punish calls, from bar 1 (derived; 1 for today's brain). legacy: the
/                         original rule (bad moves 1 + 2 x epoch/numEpochs calls, neutral 1 call from bar 2,001); it needs the
/                         run's length, so it works on a tape (--senses-from), not in the game
/   --wall-punish N       a move that a wall stopped gets N punish calls (derived: as many as a wrong move; 0: none, as
/                         before 2026-12-25)
/ Rewards that follow the energy (credit-trace plan, since 2026-12-26):
/   --wall-pain rows|full|net   how that is measured out: less in rows whose choices don't matter yet, the same in every row,
/                         or that on top of what the same use has just added (config.q)
/   --wall-credit lean|union   a route whose energy went both into the wall and away from it is judged by the balance, unit by unit (default),
/                         or gets the whole pain and the whole of --pull-away (until 2026-12-27)
/   --pull-credit lean|sum     with a mouse in sight, a route learns the mean of what its pulls say, by the units each carried (default), or their
/                         sum (until 2026-12-27)
/   --pull-away N         in a move that a wall stopped, what pulled away from it is strengthened by N reinforce calls (default 4)
/   --lacking L           0 to 1: judge each pull by how much more it pointed to the mouse than the whole move did (0: only by its own direction)
/   --pull-cost C         0 to 1: judge each pull by its cosine to the mouse less C, in proportion, so that one that is right by chance fades
/                         (default 0.25; off: the old rule, a cone and one punishment outside it)
/   --pull-gain G         with --pull-cost: calls for a pull a whole 1 above or below what it costs (default 4)
/   --let-go on|off       outputs of the sight brains that lead nowhere: energy can be seen and let go without pushing the cat (default on)
/   --steer-lesson L      what a move teaches that a person steered: person (default: they chose it, so neither its direction nor its pace is
/                         marked; use, meals, walls and bites teach), rules (every lesson, as for a move of the brain's own) or mark (the key
/                         moves the body, and each of the brain's own pulls is marked by how far it agreed with the key)
/   --let-go-gain G       a move that came out short with the mouse in sight weakens what was let go, each unit by its share of what was missing
/                         (default 8; 0: not judged)
/   --relief N            the first free move after a hit strengthens what pulled along the wall or off it, by N reinforce calls
/                         (4; 0: none, as before 2026-12-26)
/   --pain today|none|weaken|scramble  what a bite does to the routes that led to it (pain plan): weaken those of the last 2 seconds (today, the default with --feeling off), nothing (none), or those of
/                         --pain-reach; or draw every way on from the places they passed part of the way back to a newborn's strengths
/   --pain-reach N        with weaken and scramble: tenths of a second a hurt reaches back (default 30, most 100)
/   --pain-strength S     ... how much a use takes away, in what a meal gives one (default 1)
/   --pain-blame all|unusual|whole   ... which routes: every one used, by how often (default); by how much more often than usual; or scramble the whole
/                         brain, every way as if used once
/   --pain-usual N        ... with unusual: what is usual is the average over about N tenths of a second (default 1000)
/   --feeling learned|off|told   pain and pleasure (pain plan; learned since 2026-12-29, the default): a small brain learns from hurts alone how dangerous each way is. Danger that grows,
/                         and hurts, are pain; danger that falls is pleasure. In place of --pain. off: the brain of before (as when --pain is given). told: a yardstick FOR
/                         TESTS ONLY, in which the world says how near the nearest dog in sight or wall is
/   --born-with FILE|none ... what a newborn's fear, turning and feeling brains know already: those saved in FILE, a run's weights or a school's (default q/instincts/fear); none: nothing
/   --danger-from eye|sight|both   ... what the fear brain sees: the third eye and the whiskers (default), what the two sight brains say, or both
/   --danger-rows N --danger-looks N --danger-gain G --danger-hebb N --danger-evidence E   ... its rows (3), how often it is shown a moment (1), calls for being wholly wrong (1), what a use
/                         adds (20), what one cell says for or against danger, in log odds (0.5)
/   --danger-usual N --danger-ahead N --danger-follows F   ... "usual" is over N tenths of a second (300); a hurt within N is to be foreseen (5); how fast it follows how often one comes (0.01)
/   --flinch P            ... danger on one side pushes the cat, by P units for danger from none to all (60; 0: no push)
/   --flinch-steep S --flinch-at D   ... grows as the S-th power of the danger, and is as strong as with 1 where a way is D more dangerous than the safest (1; 0.2)
/   --fear-rise R --fear-fade R   ... the fear that pushes makes up this part of a rise and of a fall in danger each tenth of a second (1, 1: at once)
/   --turns learned|born  ... which way it pushes: what a small brain found to ease the danger (default), or always straight away
/   --turn-rows N --turn-gain G --turn-open P --turn-looks N --turn-hebb N --turn-sure S --turn-over N   ... its rows (3), how strongly it is taught (3), how much of a lesson is left when it is
/                         wholly sure (0.3), how often it is asked (2), what a use adds (20), how sure is sure enough for a full push (0.2), over how many tenths its answers are averaged (20)
/   --feeling-half both|pain|pleasure   ... which feelings teach (both)
/   --mood on|off         ... the feeling brain decides how far back and how strongly a feeling teaches the big one (on); --mood-rows (3), --mood-cols (5), --mood-hebb (20)
/   --mood-entry left|none --mood-gain G --mood-far N --mood-strong S --mood-usual N --mood-pain weaken|scramble   ... its energy enters the central brain's left edge (left); calls for a feeling
/                         of 1 (4); the farthest it can reach, in tenths of a second (10); the strongest it can choose, x gain (2); how big a feeling usually is, over N (100); what pain does
/   With --mood off or --feeling told:
/   --feeling-reach N     ... how many tenths of a second a feeling reaches back (default 5)      --feeling-gain G   how strongly it teaches (default 4)
/   --bite-hurts H --hit-hurts H   ... how much a bite hurts (0.5) and running into a wall at pace 1 (0.125); danger from none to all is 1
/   --ache-fades N        ... an ache of 1 is gone in so many tenths of a second (default 10); while it eases, that is pleasure
/   --feeling-blame way|all   ... teaches a route by how far it pulled the way the cat then went (default), or every route alike
/   --feeling-brain on    ... teaches a small brain of its own, fed by the third eye, that pulls the cat beside the big one in danger; the big one isn't taught (default off; superseded by --flinch)
/   --feeling-usual N --feeling-quiet N --feeling-cost C   ... its eye tells how much more of each colour there is than usual, over N bars (100); exits beside each way's that pull
/                         nowhere (0); calls every pull costs (0), so that it learns what to be silent about
/   --feeling-rows N --feeling-pull P --third-eye-unit N   ... its rows (6), how hard a unit of it pulls in full danger (4), --feeling-hebb N what a use adds (100), light that makes a unit for it (2)
/   --danger-range R      ... with told: danger is 0 from R units off and 1 at touching (default 5)     --growth-bars N   the third eye's and touch's "a moment ago" (default 3)
/   --credit own|wall|shared  who learns from a move: each output from its own direction to the mouse, and from a wall only
/                         what went into it (own, default); only the second (wall); every route used in the bar (shared)
/   --catch-reward one|legacy  one reward for every route of the hunt, its reach and strength set by the reward brain
/                         (default); or the old catch boost and strategic reward
/   --pull-baseline on|off  judge a pull by how much better it points than a random one would; matters with several mice (default on since 2026-12-28; THEORY.md §13.4)
/   --hunt-memory N       how far back the hunt is remembered, in tenths of a second (default 600)
/   --move-reward on|off  the lesson for each move's direction (default on; off: the catch and walls teach alone)
/   --meta-when still|idle|always  when the reward brain's energy enters the central brain: after a move that went nowhere (still, default),
/                         when the cat senses nothing (idle), or in every bar
/   --speed-brain on|off  how fast the cat goes is what the speed brain says (default on); off: it thinks the same and every move is at pace 1
/   --speed-gain G        how strongly a move teaches its pace, in calls for a pace at either end (default 4; 0: not at all)
/   --strategic-gate N    (--catch-reward legacy) strategic reinforcement needs >= N catches in the last 200 bars (default 3)
/   --floor F             weight floor (default 100; original 25; 1-999). Initial weights stay 25-1000
/   --central-ring on|off  the central brain's left and right sides meet (off), as the directions of the world do
/   --central-maps one|many  the order of its cells: all of a direction side by side (one), or many small maps of all 8 directions
/   --relax-bend P --relax-at W  its shape in the big brain: the share a weight loses is times (weight/W)^P (0, 10,000): above 0 the strong lose a
/                         larger share (balance plan §1.7)
/   --sight-relax-mult D  the same for the sight brains alone (default: as the others; in q only: --card central or none)
/   --relax-mult D        scale the primary brain's relaxation loss by D (derived; 0.5 for today's brain; original 1; not with
/                         --two-timescale). The meta-brain's relaxation is unchanged
/ Phase R (since 2026-11-08; researchNotes/CONSTANT_SCALING.md): steps per bar, punish calls and the relaxation multiplier (and hebb,
/ with --hebb derived) are DERIVED from the brain's configuration at start-up (q/modules/brain/scaling.q) unless their own flag
/ is given. Today's brain gives 236 / 1 / x0.5 (hebb 111), one of 5 rows (--central-rows 5) 17 / 1, with 6 rows 19 / 1. They're printed and recorded.
/   --steps-per-bar S     propagation steps per bar (derived: a bar passes the share of an untrained input's energy
/                         that the tested brain passes in 12 steps)
/   --separation-margin M punish calls: the fewest with n x P >= M x common mode (default 1.1)
/   --hebb-margin M       hebb = floor x (exp(M x n x P) - 1), the re-learning limit kept by factor M (default 1.5)
/   --catch-ref C         catch rate (per bar) behind the common mode's catch-boost term (default 0.1265, reactive cat)
/ Phase D (since 2026-12-13; CONSTANT_SCALING.md §10, CATCH_RATE_PLAN.md): learning scales from the output. Every
/ --depth-update bars each primary row's signal strength a_r (how much its route choices change where a unit exits,
/ relative to the bottom central row) is measured from the current weights; directed rewards in row r use reward
/ scale x a_r^gamma, the strategic term and catch boost their log-steps x a_r^(1+gamma). Hebb is unchanged.
/ a_r per row is written to depth_log.csv.
/   --depth-scaling on|off  on (default); off restores the Phase R behaviour exactly
/   --depth-gamma G       gamma (default 1, derived: drift against diffusion; 0 scales only the undirected boosts)
/   --depth-update N      bars between measurements (default 100)
/   --lesson-steps N|bar  a lesson is as large as in a brain of N steps a bar (default 15, at every depth); bar: grows with this brain's own
/   --depth-sweeps N      a measurement follows the energy for at most N steps, shared out over the moves until the next one
/                         (.signal; default 0: 1,200, or 20 moves' worth of steps when that is more)
/   --move-directions N|all  the ways the central brain's output cells pull the cat, evenly round the circle: all, one for each (default), or 8 or a multiple of it
/                         output cell (brain-sizes plan S.6b)
/   --card auto|none|central|all  where the brain thinks. all: on the graphics card; central: only the central brain; none:
/                         in q; auto (default): on the card from --card-from cells on. The same life gives the same brain anywhere. Without a
/                         card or nvfortran the run says so and goes on in q
/   --card-from N         (default 2000 cells; today's brain has about 13,000, the small one 1,000)
/   --wiring W            output slot -> move direction: angle (default; slot s -> direction at 45s degrees,
/                         the vision slices' order), grid (the original NW N NE W E SW S SE)
/                         or random (a fixed permutation per seed). REVIVAL_PLAN.md §7 decision 6
/ Brain architecture (default since 2026-11-02, the user's design): separate sight, touch and reward
/ brains feed a central brain, whose output moves the cat (q/modules/brain/modular.q).
/   Every brain's size (brain-sizes plan S.13). Rows and columns are at least what enters and leaves the brain needs, or the run says why not:
/   --sight-rows N --touch-rows N --speed-rows N --reward-rows N   (default 3 each, least 2)
/   --sight-cols N          of each eye's brain (default and least: 6 x --cone-columns for each of --receptors, and 4 more)
/   --touch-cols N          (default and least 12)   --speed-cols N   (default and least: what enters it from the central brain, 8 whiskers, the stomach, 4 more)
/   --output-brains own|series   own (default): a direction brain says which way and a speed brain how fast, each fed by output cells of its own along the
/                         central brain's bottom edge. series: the central brain says which way itself, and all of it then enters the speed brain (until 2026-12-27)
/   --pace-cells N        of each direction's output cells, how many enter the speed brain (default 1); the others enter the direction brain
/   --direction-rows N    (default 3, least 2)   --direction-outputs N   (default: as many as enter it; a multiple of 8)   --direction-cols N   (default and least:
/                         the more of the two, and 4)
/   --central-cols N        (default and least: a column for each output of the senses or for each of its own, whichever are more, and 4 more); the spare ones are
/                         shared out to both sides
/   How many cells enter a brain and how many leave it (each a multiple of 8, but for the reward and the speed brain's). What leaves one brain enters the next:
/   --receptors N (6 cells each) and --eye-outputs N   of each sight brain        --whiskers N (default 8) and --touch-outputs N (default 8)   of touch
/   --central-outputs N     of the central brain (default: as many as enter it from the senses, eye and touch outputs together); all but the pace cells enter the direction brain
/   --reward-inputs N (levels of hunger, default 5, least 3) and --reward-outputs N (default 5, least 2; the central brain needs a row for each)
/   --speed-outputs N       of the speed brain (default and most: its columns; least 8)
/   --reward-cols N         (default and least: the more of --reward-inputs and --reward-outputs). Given alone, it has so many levels of hunger and outputs too
/   --central-rows N      rows of the central brain (default 100; least 5, one for each output of the reward brain,
/                         or 2 with --meta-entry none). It is as wide as all that enters it: a cell for each output of each sense
/   --eyes N              2 (default) or 1: each reports all it sees, by receptors all round, and has a sight brain of its own. From a tape: its own
/   --receptors N         directions an eye tells apart (default 16), each with 6 cells: 3 kinds of cone, for narrow and for wide things
/   --eye-outputs N       outputs of each sight brain: 8 or a multiple (default and most: one for each cone, 6 a receptor; one a receptor with --cone-columns 1), each with an entry cell of its own in the centre
/   --eye-adapt N         each kind of cone in an eye sends at most N units a move, spread over all it sees, by turns (default 0: no limit)
/   --cone-columns N      columns each cone has to itself in its eye's brain (default 4): more of them keep colours apart (THEORY.md §13.3). The brain of before 2026-12-28:
/                         --central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off
/   --drain on|off        above a tenth full, the brain loses a little energy each bar (default on)
/   --no-touch            the touch brain gets no input (ablation; it is silent anyway without walls)
/   --meta-entry E        where the reward brain's output enters: right (the central brain's right
/                         column, a row for each output; default) or none (it only sets how a catch is rewarded)
/ Structure probe (obstacles plan I.2):
/   --log-state           save each bar's brain state, and whether a mouse was in sight (state_log.bin; I.2)
/   --log-lessons N       save what the last N moves with a mouse in sight taught each route (lessons.bin; analysis/lessons.q)
/   --log-use-of central|all  ... of every brain (use_all.bin; analysis/use_gaps.q)
/   --log-use N           save which of the central brain's routes each of the last N bars used (use_log.bin; analysis/room_report.q)
/   --watch-cells N       brain view: the most cells a bar's pictures show together (default 40000: every step of a small brain, a few of a large one)
/   --watch-pictures N    ... but at least so many pictures of a bar (default 4); if that is too much, only some bars are shown
/   --timing-log          write each bar's wall-clock compute time in microseconds to timing_log.csv (viewer plan §4.1): from the senses to the
/                         move (micros), and learning from the events that followed, the judged move above all (hearMicros);
/                         reads the clock only, so the run is unchanged
/ World and brain (viewer plan; researchNotes/BRAIN_WORLD_INTERFACE.md):
/   --record-senses FILE  write every message the brain takes from the world to FILE (the sense tape: JSON, one a line),
/                         and the brain's per-bar log to brain_log.csv. The run itself is unchanged
/   --senses-from FILE    run the brain from such a tape, with no world. With the recorded run's flags (its learning and
/                         brain flags; a scripted policy's run also needs --no-learning) it does exactly what it did then.
/                         Seed and bars come from the tape unless given. Writes the brain's files only
/   --external-world      the world is another process (Godot), which connects over a WebSocket and drives the run
/                         (q/programs/cat_mouse/socket_loop.q). Without --bars the run lasts until the world stops it.
/                         Works with --record-senses. Writes the brain's files only
/   --port N              the port it connects to, on this machine only (default 5100; 0: any free one, which it prints)
/   --connect-timeout-s N leave if no world has connected after N seconds (default 120; 0 waits for ever)
/   --goodbye-s N         at the end, with its files saved, wait up to N seconds for the world to read the last messages and hang up (default 10)
/   --time-stretch F      the world outside asks for F times as many moves a second as the brain's constants were found
/                         with (10): windows counted in moves (rate, history, lookback, catch boost) grow by F, so they
/                         span the same time. The Godot game sets it from its tick rate (default 1; viewer plan §10.3)
/   --sat-edges a,b,c,d   satiety scale edges (default 0.5,2,5,10; obstacles plan O.4)
/   --two-timescale       G.R5: fast weights relax towards a slow memory M instead of relaxing to the floor,
/                         and M follows ln W slowly. Saves M as an 11th weights-file component
/   --tau-fast N          fast relaxation time constant in relaxation periods (5 bars; default 80, today's relaxation)
/   --tau-slow N          slow memory time constant in relaxation periods (default 200)
/   --hidden-reward R     direct reward while the mouse is hidden: none (default since 2026-11-02, the
/                         user's decision: usage reinforcement and the catch boost still apply) or cos
/                         (the true direction, through walls)
/ Removed on 2026-12-26 with the input in which the world named one mouse and one dog, and refused: --single-brain, --efference,
/ --lesion, --steer, --random-tie, --dog-lesson, --eyes 0 and --meta-entry top (last in commit 2d69ca2).
/ The world's flags (godot_run.q turns them into the game's settings; a brain on a tape takes none of them):
/   --world LAYOUT        walls that block the cat, the mouse and sight: none (default), pillars, wall, rooms or random
/   --see-through         walls block movement but not sight (W.2)
/   --blink V:B           the mouse is visible for V bars, then hidden for B bars, repeating (W.1)
/   --mice N              N mice; the cat sees every one in sight, and going for any of them is right
/   --evasive             a mouse near the cat steps away from it
/   --distractor          a dog, which hunts the cat (--dog-sees 0: it only wanders). The eyes report it as they report anything,
/                         by its colour and width; only its bite teaches: it hurts (--feeling)
/   --dogs N              N dogs instead of one
/   --bites-to-die N      the cat dies of N bites and the run ends there (0: it never dies, the default for runs from here; 30 in the game itself); run.json says so (died, ticks)
/   --conditions S        conditions that change during a life: "b0m1d0:8000,b6m3d1:8000" is 8,000 bars with no walls and
/                         one mouse, then 8,000 with 6 random blocks, 3 mice and a dog (w1 at the end: another layout).
/                         Sets the run length; instead of --world, --mice, --dogs, --distractor and --relearn-schedule
/                         (researchNotes/FUNDAMENTAL_EXPERIMENTS.md)
/   --layout-every N      with --world random: draw a new random layout every N bars (training on many)
/   --mouse-step S        the jumping mouse's random step, every second (default 2.0; G.5)
/   --field-size F        side of the (square, wrapped) field (default 100; wall layouts scale with it; G.5)
/   --policy P            who moves the cat: brain (default) or a scripted baseline (W.0): random, greedy (true direction,
/                         through walls), reactive (best memoryless: the seen slice, random while hidden), persist
/                         (reactive, but keeps its last seen heading) or planner (shortest path around walls)
/   --relearn-schedule S  re-learning test (G.4): flick between worlds, e.g. "A:10000,L180:5000,A:5000"
/                         (A normal, L180/L90 legs rotated, E180 eyes rotated, FLEE goal flipped).
/                         Sets the run length; writes relearn_log.csv and switches.csv
/ Headless: append < /dev/null so q exits when the run ends instead of staying in the REPL.

/ ================================================================
/ The world is the Godot game's: this command line is handed on to it (godot_run.q), and it starts the brain below in a
/ process of its own. The rest of this file is for that brain (--external-world), or one on a tape (--senses-from).
/ ================================================================
part:{system "l q/programs/cat_mouse/",x,".q"}
inGodot: not any .z.x in ("--external-world";"--senses-from")
if[inGodot; part "godot_run"];

/ Otherwise, load all modules first
MODULES: "brain/",/:("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel";"steer")
if[not inGodot; {system "l q/modules/",x,".q"} each MODULES];

/ ================================================================
/ The run, in parts (q/programs/cat_mouse/). All state is global, so loading them in order is the
/ same as one script; a runtime error stops the whole load with the failing part and line in the trace.
/ ================================================================
if[not inGodot;
  part each ("config";"params";"state";"brain_side";"common");
  part $[external; "socket_loop"; "tape_loop"];
  if[fromTape; part "brain_outputs"]];     / (socket_loop.q loads it when the world stops)
