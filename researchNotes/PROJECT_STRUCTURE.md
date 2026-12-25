# Project Structure

```
.
├── q/
│   ├── load.q                   # Loads the core modules (for interactive use: \l q/load.q)
│   ├── modules/                 # Libraries. Each opens its own \d .namespace
│   │   ├── brain/               # The brain and its learning rules
│   │   │   ├── trinary.q        # .trinary — LOW/MEDIUM/HIGH constants, shift, initGrid
│   │   │   ├── directions.q     # .dirs — direction deltas dr/dc, opposites, vBias
│   │   │   ├── synapses.q       # .syn — synapse init, decay, reinforce/punish, history helpers
│   │   │   ├── scaling.q        # .scale — steps per bar, punish calls and Hebb derived from the brain's geometry (Phase R)
│   │   │   │                    #        (histSlot, lookbackBars), two-timescale relax/consolidate (G.R5)
│   │   │   ├── brain.q          # .brain — stepNeuron/propagate fold, input copy, meta cross-flow,
│   │   │   │                    #          satiety (meta input), additive internal input,
│   │   │   │                    #          overflow capture, pressure, drain
│   │   │   ├── brain_engine.q   # .engine — initSystem (state dict), runCycle
│   │   │   │                    #           (runCycleSimple, used for the meta-brain, is identical)
│   │   │   ├── rng.q            # .rng — separate random streams for the world and the brain
│   │   │   ├── wire.q           # .wire — the messages between world and brain as JSON (sense tape, WebSocket)
│   │   │   ├── watch.q          # .watch — copies what the brain holds at every step, for the game's brain view
│   │   │   └── modular.q        # .mod — modular brain: split/stack the sight, touch and central brains, transfers, lesions
│   │   ├── world/               # The environment the cat lives in
│   │   │   ├── vision.q         # .vision — norm/dot helpers, vision slice, toroidal distance,
│   │   │   │                    #           path-to-point distance (catch test), mouse walk
│   │   │   ├── world.q          # .world — obstacle worlds: layouts, line of sight, blocked moves, clear spawns,
│   │   │   │                    #          whiskers (touch), scripted policies, planner (geodesic distance field)
│   │   │   └── relearn.q        # .relearn — re-learning worlds, schedule parsing, switch metrics (G.4)
│   │   ├── analysis/            # Used by the analysis programs only; the simulation doesn't load them
│   │   │   ├── theory.q         # .theory — absorbing-chain maths (chain, policy, stats)
│   │   │   └── arms.q           # .arm — an experiment arm's run directories (s<id>/ holding a given file), rows of a log per bar
│   │   ├── lab/
│   │   │   └── substrate.q      # .sub — lab-only configurable copy of propagation (wrap, bias,
│   │   │                        #        temperature, order, hebb, sink); not in load.q
│   │   └── viz/
│   │       └── viz.q            # .viz — opt-in async publisher for the live viewer (--viz-port)
│   ├── programs/                # Things you run: q q/programs/<path>.q [args] < /dev/null
│   │   ├── cat_mouse.q          # The entry point: flag documentation; hands the run to the Godot world, or loads the parts
│   │   ├── cat_mouse/           # The parts, loaded in this order (all run state is global, so they share variables)
│   │   │   ├── godot_run.q      #   the default: turns the flags into the game's settings and runs it without a window
│   │   │   ├── config.q         #   (the rest: the brain, and the q world of --internal-world) command-line flags: parse, validate, defaults
│   │   │   ├── params.q         #   constants, RNG seed, output wiring, walls, viewer
│   │   │   ├── state.q          #   the brain's state: brains, history, warm start, lesions, counters
│   │   │   ├── world_state.q    #   the internal world's state: positions, satiety, per-bar record, simulation log, helpers
│   │   │   ├── world_side.q     #   the world's part of a bar: tick (senses out), apply a move (catch, respawn, judged)
│   │   │   ├── brain_side.q     #   the brain's part: senses in, propagation, learning, move out; the world's events
│   │   │   ├── common.q         #   prints the settings; the sense tape; one bar of the brain (every kind of run)
│   │   │   ├── bar_loop.q       #   the bar loop with the internal world: passes the messages between the two sides, logs
│   │   │   ├── tape_loop.q      #   … or from a sense tape, with no world (--senses-from)
│   │   │   ├── socket_loop.q    #   … or for a world in another process, over a WebSocket (--external-world)
│   │   │   ├── brain_outputs.q  #   end of run, the brain's files: weights, final states, its logs
│   │   │   └── outputs.q        #   end of run, with the internal world: simulation log, summary, world logs
│   │   ├── analysis/            # Read finished runs in results/ (arguments are arm directories)
│   │   │   ├── compare.q        # Paired multi-seed comparison of experiment arms
│   │   │   ├── world_parity.q   # Do scripted cats hunt alike in the q world and the Godot world? (world_parity.sh)
│   │   │   ├── latency_report.q # How fast can the world go before the brain hunts worse? (latency_experiment.sh)
│   │   │   ├── target_report.q  # §0 target: last-epoch alignment per seed, seeds ≥ 0.7, paired CIs (catch-rate plan)
│   │   │   ├── world_report.q   # Obstacle-world report: catches, visibility, behaviour while the mouse is hidden
│   │   │   ├── relearn_report.q # Re-learning speed report: every switch metric, ratios, savings (G.4)
│   │   │   ├── policy_ceiling.q # Weights-only predicted alignment vs measured, per arm (G.R0)
│   │   │   ├── structure.q      # I.1/I.3: carry-over and dominant-route loops from saved weights
│   │   │   ├── decode.q         # I.2: decode the last-seen slice from logged brain states (--log-state)
│   │   │   ├── lesion_report.q  # I.4: lesion maps (written by scripts/probes/lesion_map.sh)
│   │   │   ├── trace.q          # Energy-lineage probe: replays a brain, follows every unit to its exit slot (CREDIT_ASSIGNMENT.md)
│   │   │   └── theory_checks.q  # Reproduces every verified number in THEORY.md
│   │   ├── godot/
│   │   │   ├── logs.q           # A finished game's logs in the formats the analysis programs read (the game runs it)
│   │   │   ├── tape_client.q    # Plays a sense tape to the brain over its socket (stands in for the Godot world)
│   │   │   └── spike_brain.q    # Viewer plan G0.2: a stand-in brain for the Godot world (WebSocket, JSON)
│   │   ├── lab/
│   │   │   ├── substrate_lab.q  # Substrate lab: the energy rule alone, with dynamics metrics
│   │   │   └── lab_report.q     # Averages a lab sweep's runs per configuration
│   │   └── viz/
│   │       ├── viz_server.q     # Viewer process: latest frame, ring buffers, replay of one or two runs,
│   │       │                    #   route maps from saved weights (KX Dashboards)
│   │       └── viz_spike.q      # Dashboards feasibility spike (synthetic data)
│   └── tests/                   # test_<topic>.q, one flat folder so run_all.sh finds them
│       ├── run_all.sh           # Runs every test_*.q, several at a time (JOBS); exit 1 on any failure
│       ├── flags_common.q       # Shared by test_weights.q and test_flags_*.q: the reference runs and readers
│       ├── harness.q            # Shared assertions (.t.eq / .t.near / .t.ok / .t.done) and .t.run (run cat_mouse.q)
│       ├── test_trinary.q       # Constants and shift
│       ├── test_geometry.q      # Distances, vision slices, dot sign, history indexing
│       ├── test_conservation.q  # Energy conservation and direction bookkeeping in propagation
│       ├── test_godot_run.q     # The default run: flags become the game's settings; a real run leaves every log
│       ├── test_golden.q        # P.0 golden run: seed 42 x 300 bars, MD5 of the serialised final state
│       ├── test_relearn.q       # Re-learning worlds, schedule parsing, switch metrics on synthetic series
│       ├── test_world.q         # Walls: hits, blocked moves, line of sight, wrapped copies, clear spawns
│       ├── test_synapses.q      # Flat synapse updates match the nested reference, incl. RNG stream
│       ├── test_sparse_synapses.q  # Sparse usage/history, lookback batching, batched reward loops
│       ├── test_substrate.q     # .sub matches .brain bit for bit by default; conserves under all settings
│       ├── test_scaling.q       # .scale: exit-share chain matches .theory; the rules give today's constants
│       ├── fixtures/            # golden_seed42.tape: a recorded sense tape, for test_golden.q
│       ├── test_viz.q           # Viewer off = identical run; dead viewer tolerated; ring buffer wraps
│       ├── test_wire.q          # The message format (exact round trip, refusals) and the two random streams
│       ├── test_tape.q          # A run replayed from its sense tape is the same brain; late events credit their own bar
│       ├── test_socket.q        # The brain over its WebSocket equals the tape replay; how runs end
│       ├── test_flags_world.q   # Flags of the world: obstacle worlds, blink, policies, harder goals, probes
│       ├── test_flags_brain.q   # Flags of the brain: internal input, ties, two timescales, modular brain
│       ├── test_flags_learning.q # Flags of learning: catch-rate rules, derived constants, Phase D
│       └── test_weights.q       # Save/load round trip, output files, reward and world-wrapping flags
├── scripts/                     # Shell drivers. All cd to the repo root themselves
│   ├── run_trials.sh            # Run many brain ids in parallel → results/<label>/s<id>/ (the building block)
│   ├── experiments/             # Multi-arm experiments built on run_trials.sh, each ending in a report
│   │   ├── phase3_experiment.sh    # The controlled re-test (train 16 brains, 4 arms, report)
│   │   ├── relearn_experiment.sh   # G.4 re-learning experiment (schedule + fresh controls + report)
│   │   ├── catch_rate_experiment.sh # Catch-rate plan: open world, re-learning and guard worlds on seeds 17-32
│   │   ├── scaling_experiment.sh    # Phase R.5: derived vs fixed constants at central rows 3, 6, 9 (seeds 33-48)
│   │   ├── depth_experiment.sh      # Phase D.4: learning scaled from the output vs off, central rows 3, 6, 9 (seeds 49-64)
│   │   ├── world_experiment.sh     # Obstacle worlds: brain arms vs scripted baselines, per world
│   │   ├── world_parity.sh         # Scripted cats in the q world and the Godot world, ten worlds (viewer plan G2)
│   │   ├── godot_parity.sh         # The brain in the q world and the Godot world, four worlds (viewer plan G3)
│   │   ├── latency_experiment.sh   # The brain at world speeds 1 to 64 against lockstep (viewer plan G7)
│   │   ├── obstacles_closeout.sh   # Obstacles plan close-out batch (resumable; skips finished arms)
│   │   └── META_EXPERIMENT_README.md
│   ├── probes/
│   │   ├── lesion_map.sh        # I.4: freeze each trained brain of an arm, lesion one cell at a time
│   │   └── trace_depth.sh       # Energy-lineage probe on trained and untrained brains, depths 3, 6, 9 (CREDIT_ASSIGNMENT.md)
│   ├── model/                   # Python mean-field and kinematic models behind CATCH_RATE_ANALYSIS.md, the
│   │                            #   weight export, the spontaneity measure and the reward ledger (see its README)
│   ├── godot/
│   │   ├── run_tests.sh         # The Godot tests, side by side; exit 1 on any failure
│   │   └── spike.sh             # Viewer plan G0.2: start the stand-in brain and the headless world; timing summary
│   └── lab/
│       └── lab_sweep.sh         # Named substrate-lab sweeps → results/lab/<sweep>/
├── godot/                       # The Godot 4.8 project: the world (and viewer); the brain is the q process
│   ├── game/                    # The live game (viewer plan G2.1, G2.7)
│   │   ├── game.tscn, game.gd   # Start panel, keys, headless runs and their exit status
│   │   ├── settings.gd          # Every setting with its default (command line and start panel)
│   │   ├── sim.gd               # The run, on its own thread: clock, brain process, controllers, take-over, logs, replay
│   │   ├── world.gd             # The world: mice, dog, moves, catches, bites, respawns, senses, satiety, re-learning worlds
│   │   ├── walls.gd             # Walls: layouts, blocked moves, line of sight, whiskers, the way around them
│   │   ├── policies.gd          # The scripted cats: random, greedy, reactive, persist, planner
│   │   ├── mouse_gait.gd        # How the mouse runs: bell-curve turns, sway, faster when the cat is near
│   │   ├── geometry.gd          # Wrapped distances, vision slices, directions (64-bit)
│   │   ├── key.gd               # The on-screen key (H): what every mark and button means
│   │   ├── hud.gd               # The panels, header buttons and focus view
│   │   ├── brain_view.gd        # The brain beside the game: matrices, input and output vectors, slow motion
│   │   ├── timeline.gd          # A replay's timeline: go anywhere, jump to the next catch, hidden mouse, blocked move …
│   │   ├── field_camera.gd      # Zoom, look around, follow the cat across the wrapped edges
│   │   └── field_view.gd        # The field: animated animals, walls, trails, sight, whiskers, where a hidden mouse was last seen
│   ├── tests/                   # run_tests.gd (rules), run_worlds_tests.gd (walls, dog, scripts ...), run_sim_tests.gd (real brains, replay), play_window.gd (real window)
│   └── spike/                   # G0.2 spike: a headless world that ticks in real time and applies the brain's moves
├── dashboards/                  # KX Dashboards definitions (Cat Brain live, Cat Brain Compare), connection,
│   │                            #   builder and install script
│   ├── start.sh                 # Start the viewer, the Dashboards server and (live) a simulation; prints the address
│   └── e2e/                     # Firefox end-to-end tests; run_e2e.sh starts everything (live, or `compare`)
├── results/                     # Run outputs (gitignored)
├── plans/
│   ├── current/                 # The one plan this branch is for (absent on main; the branches are listed in CLAUDE.md)
│   └── completed/
│       ├── OBSTACLES_PLAN.md    # Harder worlds, the hidden mouse, internal-structure probes (2026-10-29 to 11-03)
│       ├── REVIVAL_PLAN.md      # The 2026-10 revival: design intent, findings F1–F22, results, log
│       └── KX_DASHBOARDS_PLAN.md  # Live viewer and side-by-side comparison (V0–V3)
├── researchNotes/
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
└── LICENSE                      # GNU GPLv3
```

## Module load order

`load.q` and `cat_mouse.q` both load, from `q/modules/`: `brain/trinary → brain/directions → brain/synapses → brain/brain → world/vision → brain/brain_engine → viz/viz`; `cat_mouse.q` also loads `world/relearn`, `world/world` and `brain/modular`. The analysis programs load `analysis/arms` (and `analysis/theory` where needed); the lab loads `lab/substrate`. Every module uses the `\d .namespace` … `\d .` pattern. Paths are relative, so **run everything from the repository root.**

## Results layout

A single run writes to `results/seed<N>/` by default, or to `--output-dir`:

```
summary.csv  epoch_summary.csv  simulation_log.csv
brain_state.csv  meta_brain_state.csv  synapse_state.csv
weights_seed<N>.bin  weights_seed<N>.bin#      # full state for --load-weights (11th component with --two-timescale)
relearn_log.csv  switches.csv                   # with --relearn-schedule
world_log.csv                                   # with --world, --blink, --policy, --mice, --evasive or --distractor
state_log.bin                                   # with --log-state (I.2)
run.json  moves.csv                             # Godot world: settings and machine, every move made (the world tape, for --replay)
world_ticks.csv  timing.csv  brain_log.csv      # Godot world: the world at every tick; how fast the brain answered; its per-move log
brain_frames.jsonl                              # Godot world with --record-brain: what every brain held at every step
```

`scripts/run_trials.sh -l LABEL` writes `results/LABEL/s<id>/` (the same files plus `stdout.txt`). `scripts/experiments/phase3_experiment.sh` writes `results/p3_train/`, `results/p3_{A,B,C,D}/` and `results/p3_report.txt`.

## What isn't here

- **Fortran source, the Makefile, Python visualisation tools and the old shell experiment scripts** were removed in the q port (`aab6bff`). They're still in git history.
- **Old Fortran weight files** (`.bin` from the Fortran build) are a different format and can't be loaded by the q version.
