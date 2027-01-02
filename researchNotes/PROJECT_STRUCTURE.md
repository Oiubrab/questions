# Project Structure

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

```
.
├── q/
│   ├── load.q                   # Loads the core modules (for interactive use: \l q/load.q)
│   ├── modules/                 # Libraries. Each opens its own \d .namespace
│   │   ├── brain/               # The brain and its learning rules
│   │   │   ├── trinary.q        # .trinary — LOW/MEDIUM/HIGH constants, shift, initGrid
│   │   │   ├── directions.q     # .dirs — direction deltas dr/dc, opposites, vBias
│   │   │   ├── synapses.q       # .syn — synapse init, relaxation, reinforce/punish, history helpers
│   │   │   ├── scaling.q        # .scale — steps per bar, punish calls and Hebb derived from the brain's geometry (Phase R)
│   │   │   │                    #        (histSlot, lookbackBars), two-timescale relax/consolidate (G.R5)
│   │   │   ├── brain.q          # .brain — stepNeuron/propagate fold, input copy, meta cross-flow,
│   │   │   │                    #          satiety (meta input), additive internal input,
│   │   │   │                    #          drain
│   │   │   ├── brain_engine.q   # .engine — initSystem (state dict), runCycle
│   │   │   ├── together.q       # .sync — all neurons at once : the reference in q
│   │   │   ├── card.q           # .card — brains on the graphics card; builds and calls q/card/card.cuf (CUDA Fortran)
│   │   │   ├── home.q           # .home — where each brain lives, q or the card; lessons, relaxation and thinking go through it
│   │   │   ├── signal.q         # .signal — how much a choice in each row matters, in q and on the card alike
│   │   │   ├── steer.q          # .steer — which outputs a person's key asks for (the routes to them: .sync.lead)
│   │   │   ├── feel.q           # .feel — the small brains of pain and pleasure: looking round for danger, which way to turn from it (--feeling)
│   │   │   ├── wire.q           # .wire — the messages between world and brain as JSON (sense tape, WebSocket)
│   │   │   ├── watch.q          # .watch — copies what the brain holds, as much as the screen can show, for the game's brain view
│   │   │   └── modular.q        # .mod — modular brain: split/stack the sight, touch and central brains, transfers
│   │   ├── analysis/            # Used by the analysis programs only; the brain doesn't load them
│   │   │   ├── theory.q         # .theory — absorbing-chain maths (chain, policy, stats)
│   │   │   ├── arms.q           # .arm — an experiment arm's run directories (s<id>/ holding a given file), rows of a log per bar
│   │   │   ├── relearn.q        # .relearn — re-learning schedules: parsing, switch metrics (G.4)
│   │   │   ├── room.q           # .room — how much of the central brain is used, and how far apart its ways are (--log-use)
│   │   │   └── strategy.q       # .strat — measures of strategy from what a cat sensed and did: plan, variety, habits and how far apart they are
│   │   └── lab/
│   │       └── substrate.q      # .sub — lab-only configurable copy of propagation (wrap, bias,
│   │                            #        temperature, order, hebb, sink); not in load.q
│   ├── instincts/fear           # What a newborn's fear and turning brains know: learned in recorded lives (round_school.q, turn_school.q)
│   ├── card/
│   │   └── card.cuf             # The graphics card's part of the brain, in CUDA Fortran; card.q builds card.so from it on first use (gitignored)
│   ├── programs/                # Things you run: q q/programs/<path>.q [args] < /dev/null
│   │   ├── cat_mouse.q          # The entry point: flag documentation; hands the run to the Godot world, or loads the brain
│   │   ├── cat_mouse/           # The parts, loaded in this order (all run state is global, so they share variables)
│   │   │   ├── godot_run.q      #   the default: turns the flags into the game's settings and runs it without a window
│   │   │   ├── config.q         #   (the rest: the brain) command-line flags: parse, validate, defaults
│   │   │   ├── params.q         #   constants, RNG seed, output wiring
│   │   │   ├── state.q          #   the brain's state: brains, history, warm start, counters
│   │   │   ├── brain_side.q     #   the brain's part: senses in, propagation, learning, move out; the world's events
│   │   │   ├── common.q         #   prints the settings; the sense tape; one bar of the brain (every kind of run)
│   │   │   ├── tape_loop.q      #   the brain lives through a sense tape, with no world (--senses-from)
│   │   │   ├── socket_loop.q    #   … or for a world in another process, over a WebSocket (--external-world)
│   │   │   └── brain_outputs.q  #   end of run, the brain's files: weights (its final state included), its logs
│   │   ├── analysis/            # Read finished runs in results/ (arguments are arm directories)
│   │   │   ├── blame.q          # Who gets the blame for a bite: lives a recorded life again and follows the dog's light (pain plan A.2)
│   │   │   ├── pain_report.q    # Bites, catches, walls and stillness by quarter of life, and each arm against the first
│   │   │   ├── compare.q        # Paired multi-seed comparison of experiment arms
│   │   │   ├── fundamental_report.q # The two fundamental experiments: levels, strategies, climb, changes (world and body), arms compared, activity (fundamental.sh)
│   │   │   ├── dark_tape.q      # A tape of senses that go silent: what a brain still holds then (fundamental.sh, stage dark)
│   │   │   ├── latency_report.q # How fast can the world go before the brain hunts worse? (latency_experiment.sh)
│   │   │   ├── target_report.q  # §0 target: last-epoch alignment per seed, seeds ≥ 0.7, paired CIs (catch-rate plan)
│   │   │   ├── world_report.q   # Obstacle-world report: catches, visibility, behaviour while the mouse is hidden
│   │   │   ├── relearn_report.q # Re-learning speed report: every switch metric, ratios, savings (G.4)
│   │   │   ├── lessons.q        # How clear the lessons of each route are: signal against luck (--log-lessons N)
│   │   │   ├── use_gaps.q       # How long since each crossing was last used, in each brain (--log-use N --log-use-of all)
│   │   │   ├── room_report.q    # Is a brain's room used? Traffic, carry, ways apart (scripts/probes/room.sh)
│   │   │   ├── policy_ceiling.q # Weights-only predicted alignment vs measured, per arm (G.R0; brains from before the two eyes)
│   │   │   ├── structure.q      # I.1/I.3: carry-over and dominant-route loops from saved weights (brains from before the two eyes)
│   │   │   ├── decode.q         # I.2: decode the last-seen slice from logged brain states (--log-state)
│   │   │   ├── trace.q          # Energy-lineage probe: replays a brain, follows every unit to its exit slot (CREDIT_ASSIGNMENT.md; brains from before the two eyes)
│   │   │   └── theory_checks.q  # Reproduces every verified number in THEORY.md
│   │   ├── godot/
│   │   │   ├── logs.q           # A finished game's logs in the formats the analysis programs read (the game runs it)
│   │   │   └── tape_client.q    # Plays a sense tape to the brain over its socket (stands in for the Godot world)
│   │   └── lab/
│   │       ├── school.q         # Can the brain's lessons find the mouse? A fresh scene every bar (tape: scripts/probes/school.py)
│   │       ├── recognise.q      # What a brain does with one thing alone in view (tape and report: scripts/probes/recognise.py)
│   │       ├── substrate_lab.q  # Substrate lab: the energy rule alone, with dynamics metrics
│   │       ├── feel_bench.q     # The feeling's small brain on recorded close calls with a dog, without cats (pain plan B.2)
│   │       ├── round_school.q   # The fear brain lives through recorded lives; --save makes the instinct (pain plan B.3)
│   │       ├── turn_school.q    # ... and the turning brain, which way to turn from danger; --save adds it to the instinct
│   │       ├── danger_school.q  # The first version, danger as a share and without directions
│   │       └── lab_report.q     # Averages a lab sweep's runs per configuration
│   └── tests/                   # test_<topic>.q, one flat folder so run_all.sh finds them
│       ├── run_all.sh           # Runs every test_*.q, several at a time (JOBS); exit 1 on any failure
│       ├── flags_common.q       # Shared by test_weights.q and test_flags_*.q: the reference runs and readers
│       ├── harness.q            # Shared assertions (.t.eq / .t.near / .t.ok / .t.done) and .t.run (a brain on a recording)
│       ├── test_analysis.q      # The analysis programs on runs of today's brain: right numbers, or a refusal
│       ├── test_trinary.q       # Constants and shift
│       ├── test_conservation.q  # Energy conservation and direction bookkeeping in propagation
│       ├── test_godot_run.q     # The default run: flags become the game's settings; a real run leaves every log
│       ├── test_golden.q        # Golden states: MD5 of what nine brains become on recorded senses
│       ├── test_relearn.q       # Schedule parsing, switch metrics on synthetic series
│       ├── test_synapses.q      # Relaxation matches the nested reference, incl. RNG stream; weights stop at the floor; history indexing
│       ├── test_sparse_synapses.q  # Sparse usage/history, lookback batching, batched reward loops
│       ├── test_substrate.q     # .sub matches .brain bit for bit by default; conserves under all settings
│       ├── test_scaling.q       # .scale: exit-share chain matches .theory; the rules give today's constants
│       ├── test_reward_energy.q # The reward brain's energy reaches the cat; walls hurt
│       ├── fixtures/            # Recorded senses (open field, walls and dog, switching worlds): the brain's tests need no world
│       ├── test_mind_control.q  # A held key sends the energy to its output, by the likeliest route; only the routes used learn
│       ├── test_wire.q          # The message format (exact round trip, refusals)
│       ├── test_tape.q          # A run replayed from its sense tape is the same brain; late events credit their own bar
│       ├── test_socket.q        # The brain over its WebSocket equals the tape replay; how runs end
│       ├── test_flags_brain.q   # Flags of the brain: internal input, ties, two timescales, modular brain, probes
│       ├── test_flags_learning.q # Flags of learning: catch-rate rules, derived constants, Phase D
│       ├── test_together.q      # All neurons at once: nobody above 2, energy kept, fair places; the pictures for the brain view
│       ├── test_card.q          # The graphics card against q, bit for bit
│       ├── test_home.q          # The same life wherever the brains live, and without a card
│       ├── test_signal.q        # How much a choice in each row matters
│       ├── test_directions_out.q # More than 8 ways out of the central brain
│       ├── test_sizes.q         # Every brain's rows and columns as settings, and every refusal
│       ├── test_room.q          # .room on traffic whose answer is known
│       ├── test_pain.q          # What a bite does with --pain weaken or scramble, and who gets the blame
│       ├── test_feel.q          # The small brains by themselves (.feel): evidence, what hurts is learned, turning is learned and unlearned
│       ├── test_feeling.q       # Pain and pleasure: the third eye, what is felt, and whom it teaches (--feeling)
│       └── test_weights.q       # Save/load round trip, output files, reward flags
├── scripts/                     # Shell drivers. All cd to the repo root themselves
│   ├── run_trials.sh            # Run many brain ids in parallel → results/<label>/s<id>/ (the building block)
│   ├── experiments/             # Multi-arm experiments built on run_trials.sh, each ending in a report
│   │   ├── fundamental.sh          # The two fundamental experiments, for every plan (FUNDAMENTAL_EXPERIMENTS.md)
│   │   ├── teaching_experiment.sh  # Does driving the cat teach it? A scripted teacher, then the cat alone (teaching_report.py)
│   │   ├── relearn_experiment.sh   # G.4 re-learning experiment (schedule + fresh controls + report)
│   │   ├── world_experiment.sh     # Obstacle worlds: brain arms vs scripted baselines, per world
│   │   ├── latency_experiment.sh   # The brain at world speeds 1 to 64 against lockstep (viewer plan G7)
│   │   ├── change_report.py        # Catches, hits and aim in each quarter after a change (over fundamental.sh's runs)
│   │   └── META_EXPERIMENT_README.md
│   ├── probes/
│   │   ├── walls.py, corners.py # What the cat does at walls and beside corners, from finished runs
│   │   ├── danger.py            # Can a very coarse look learn, from hurts alone, that one is near? On recorded lives (pain plan §1.4)
│   │   ├── dog_lessons.py, dog_in_eye.py # Does the cat run from the dog, how clear is a lesson, does the third eye point at it? (pain plan B.2)
│   │   ├── close_calls.py       # The close calls of recorded lives, for feel_bench.q
│   │   ├── ways_across.py       # How far round what an eye sees can turn the cat, from pull_map.q's files
│   │   ├── pace.gd, pace_sweep.zsh # What choosing a pace is worth: scripted cats without a brain
│   │   ├── brain_speed.sh       # How long a move takes at each size, and whether that keeps up with the game
│   │   ├── room.sh              # Raises cats, then lives with --log-use and room_report.q: is the room used?
│   │   ├── school.py, recognise.py # Scenes for q/programs/lab/school.q and recognise.q, and the report of the second
│   │   ├── ideal_reader.py, read_shapes.c # What two eyes could tell apart at best, without a brain or with the best one of this kind
│   │   └── trace_depth.sh       # Energy-lineage probe at depths 3, 6, 9 (CREDIT_ASSIGNMENT.md; brains from before the two eyes)
│   ├── godot/
│   │   └── run_tests.sh         # The Godot tests, side by side; exit 1 on any failure
│   └── lab/
│       └── lab_sweep.sh         # Named substrate-lab sweeps → results/lab/<sweep>/
├── godot/                       # The Godot 4.8 project: the world (and viewer); the brain is the q process
│   ├── game/                    # The live game (viewer plan G2.1, G2.7)
│   │   ├── game.tscn, game.gd   # Start panel, keys, headless runs and their exit status
│   │   ├── settings.gd          # Every setting with its default (command line and start panel)
│   │   ├── sim.gd               # The run, on its own thread: clock, brain process, controllers, take-over, logs, replay
│   │   ├── world.gd             # The world: mice, dogs, conditions that change, moves, catches, bites, respawns, senses, satiety, re-learning worlds
│   │   ├── walls.gd             # Walls: layouts, blocked moves, line of sight, whiskers, the way around them
│   │   ├── policies.gd          # The scripted cats: random, greedy, reactive, persist, planner
│   │   ├── mouse_gait.gd        # How the mouse runs: bell-curve turns, sway, faster when the cat is near
│   │   ├── geometry.gd          # Wrapped distances, vision slices, directions (64-bit)
│   │   ├── key.gd               # The on-screen key (H): what every mark and button means
│   │   ├── hud.gd               # The panels, header buttons and focus view
│   │   ├── brain_view.gd        # The brain beside the game: matrices, input and output vectors, slow motion
│   │   ├── timeline.gd          # A replay's timeline: go anywhere, jump to the next catch, hidden mouse, blocked move …
│   │   ├── changer.gd           # The panel (E) that changes mice, dogs and walls while a run goes on
│   │   ├── field_camera.gd      # Zoom, look around, follow the cat across the wrapped edges
│   │   └── field_view.gd        # The field: animated animals, walls, trails, sight, whiskers, where a hidden mouse was last seen
│   └── tests/                   # run_tests.gd (rules), run_worlds_tests.gd (walls, dog, scripts ...), run_sim_tests.gd (real brains, replay), play_window.gd (real window)
├── results/                     # Run outputs (gitignored)
├── plans/
│   ├── current/                 # The one plan this branch is for (absent on main; the branches are listed in CLAUDE.md)
│   └── completed/
│       ├── OBSTACLES_PLAN.md    # Harder worlds, the hidden mouse, internal-structure probes (2026-10-29 to 11-03)
│       ├── REVIVAL_PLAN.md      # The 2026-10 revival: design intent, findings F1–F22, results, log
│       ├── KX_DASHBOARDS_PLAN.md  # The first live viewer, in KX Dashboards (removed 2026-12-25; the game replaced it)
│       ├── CATCH_RATE_PLAN.md   # Catch rate, derived constants, learning scaled from the output
│       └── VIEWER_UPLIFT_PLAN.md  # The world moved into the Godot game, which is also the viewer
├── researchNotes/
│   ├── GLOSSARY.md              # What every word means, in plain language; start here if you're new
│   ├── OBSTACLES_RESULTS.md     # The obstacles plan's results and verdicts: what to keep, what to do next
│   ├── THEORY.md                # Mathematical model, verified results, predictions
│   ├── BAR_STRUCTURE.md         # One decision cycle step by step
│   ├── BRAIN_WORLD_INTERFACE.md # What crosses between world and brain, and the message schema (viewer plan G0.1)
│   ├── LATENCY_RESULTS.md       # What the brain can do per second, and what haste costs the hunt (viewer plan G7)
│   ├── CROSS_FLOW_ARCHITECTURE.md  # Brain edges and pressure mechanisms
│   ├── OPTIMIZATION_NOTES.md    # Runtimes and implementation notes
│   └── PROJECT_STRUCTURE.md     # This file
├── README.md
├── CLAUDE.md                    # Instructions for AI coding assistants
├── LICENSE                      # Apache 2.0
└── NOTICE                       # Copyright, and the software this runs on but does not include
```

## Module load order

`load.q` and `cat_mouse.q` both load, from `q/modules/brain/`: `trinary → directions → synapses → scaling → brain → brain_engine`; what else each loads is listed at the end of `cat_mouse.q` (`MODULES`) and in `load.q`. The analysis programs load `analysis/arms` (and `analysis/theory` where needed); the lab loads `lab/substrate`. Every module uses the `\d .namespace` … `\d .` pattern. Paths are relative, so **run everything from the repository root.**

## Results layout

A single run writes to `results/seed<N>/` by default, or to `--output-dir`:

```
summary.csv  epoch_summary.csv  simulation_log.csv
weights_seed<N>.bin  weights_seed<N>.bin#      # full state for --load-weights (11th component with --two-timescale)
relearn_log.csv  switches.csv                   # with --relearn-schedule
world_log.csv                                   # with --world, --blink, --policy, --mice, --evasive, --distractor, --dogs or --conditions
state_log.bin                                   # with --log-state (I.2)
run.json  moves.csv                             # Godot world: settings, machine and what was changed by hand (E), every move made (the world tape, for --replay)
world_ticks.csv  timing.csv  brain_log.csv      # Godot world: the world at every tick; how fast the brain answered; its per-move log
brain_frames.jsonl                              # Godot world with --record-brain: what every brain held at every step
```

`scripts/run_trials.sh -l LABEL` writes `results/LABEL/s<id>/` (the same files plus `stdout.txt`).

## What isn't here

- **Tools that only worked on brains or flags that are gone** were removed on 2026-12-27 and are in git history up to commit `9c1eb62`: `scripts/model/` (the model behind CATCH_RATE_ANALYSIS.md), the lesion map, the experiment scripts of the finished plans (`phase3`, `catch_rate`, `scaling`, `depth`, `obstacles_closeout`), the vision plan's probes of the earlier brain (`tell_apart.py`, `units_meet.q`, `mouse_and_dog.py`, `export_weights.q`), and the viewer plan's prototypes (`godot/spike/`, `godot/mock/`, `spike_brain.q`, `spike.sh`). Notes and completed plans still name them.
- **The q world** (the original world, in q: `--internal-world`), its parity experiments, and the KX Dashboards viewer were removed on 2026-12-25 (viewer plan G6.1). They're in git history up to commit `be8e563`.
- **Fortran source, the Makefile, Python visualisation tools and the old shell experiment scripts** were removed in the q port (`aab6bff`). They're still in git history.
- **Old Fortran weight files** (`.bin` from the Fortran build) are a different format and can't be loaded by the q version.
