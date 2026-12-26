# Plan: the world in Godot, the brain in q (viewer uplift)

**Status (2026-12-25): completed.** The world is a live 2D game in Godot and the default; the q process is only a brain that meets it through senses and moves; the viewer is that game, and the user reads the brain in it (G4.3). Rewards didn't change (D1). The same brain learns the same in both worlds (G3, §10.4), and it keeps up until the world runs about 8 times faster than normal (G7, §10.6; measured on one machine only, G7.4). The original q world and the KX Dashboards are removed (G6.1); commit `be8e563` is the last that has them. 16 directions moved to `VISION_PLAN.md` (branch `vision`; G2.9).

**Why it exists.**
- The user (2026-11-03) on today's dashboards: "way too simplistic. It needs a massive uplift. … the cat and the mouse and everything else is just a dot. … I can't even see input or output factors here."
- The user (2026-12-13), on dropping Dashboards: "KX dashboards is not the place for this viewing system … the best way to do this is to build a video game." Dashboards polls about 4 times a second, can't animate, and needed every drawing shoehorned into chart widgets.
- The user (2026-12-13), on who owns the world: "Godot owns the world. The system that we build in KDB is a brain … in the same way a brain only interacts with the world through inputs and outputs. That's the same division here … the division between the two tech stacks is also the division between the two realms, i.e. the reality, the physical world, here represented by this 2D world we're going to build, and the mental world of the brain as represented by Q processes."

That last point is a **design principle**, not a viewer feature. Following CLAUDE.md ("What to do"), it goes into the default **as soon as the Godot world runs** (user, 2026-12-13, resolving the conflict flagged that day), and is then measured against the old q world (G3), not held back until it passes.

**An exception to the catch-rate-first rule** (user, 2026-12-13): this plan goes ahead before the catch rate improves, because "it's not really touching the essence of the functionality of the brain, just how its activity is influenced and interpreted".

The obstacles plan's I.5 ("watch it") and the vision plan's checks by eye wait on this plan.

**How to use this document:** the same rules as the other plans. Tasks are checkboxes (`[ ]` not started, `[~]` partly done, `[x]` done and verified). Tick a task only after its acceptance check passes, with the date. Every session appends to the Progress Log (§11). The decisions in §9 belong to the user.

---

## 0. Goal

Two goals, in this order:

1. **The split.** The world (field, walls, mouse, dog, movement, collisions, line of sight, catches) lives in Godot. The brain (sight, touch, central and reward brains, propagation, every learning rule) lives in q. They meet only at an interface: senses in, moves out (§2). The cat must learn at least as well in the Godot world as in today's q world (§6 G3), because the north star is measured in that world.
2. **The viewer.** Watching a run answers, by eye, the questions the experiments ask:

| Question | What has to be on screen |
|---|---|
| Does the cat head for the mouse, and why does it sometimes not? | The lit vision slice, the energy it injects, where that energy goes, which output slot wins, the move against the true direction |
| What does the brain do when the mouse disappears? | Visible or hidden, where the mouse really is and where it was last seen, the brain's activity in the hidden bars |
| Why does it get trapped against walls? | Walls, whiskers, the blocked sense lighting up, the repeated blocked moves |
| What is the reward brain doing? | Satiety (starving … full), the reward brain's energy, its outputs (scope, magnitude) and where its energy enters the central brain |
| What is learning changing? | Which routes were used this bar, which rewards were applied (reinforce / punish / strategic / catch boost / decay), how the route map evolves |

And it should be good to look at and to use: a dark-themed game with drawn animals, walls and flows, smooth animation, camera control, and the ability to pause, step and inspect.

**Hard constraints:**
- **It is a live game** (the user, 2026-12-13: "open up the godot project, start and stop the sim and live activity would happen … the game should work like a game and everything should be live"). Open the Godot project and press Start. Godot launches the q brain itself, and the world, the brain and the screen all run live; Stop ends both. The cat and the mouse are sprites. Replay (§5.3) is an extra, never the way the screen is fed.
- **A person can take the cat** (the user, 2026-12-13). One key disengages the brain and the arrow keys move the cat; the same key hands it back. Meanwhile the brain is paused or watching, as the `--takeover` setting says (D11); it never learns from the person's moves here (that is IMITATION_PLAN.md).
- **The same game runs as a test** (the user, 2026-12-13: "a testing mode for you to just run the whole system for a set amount of time"). `godot --headless --path godot -- --run-for B` (bars, or `--run-for-s` seconds) starts the brain, runs the identical game for that long, writes the logs and exits with a status. There is one game, not a game plus a separate test harness.
- **The world never waits for the brain** (the user, 2026-12-13). It keeps happening in real time; if no output has arrived, the cat does nothing. How fast the brain thinks is therefore part of how well it hunts, and it is measured (§4.1, phase G7).
- **Replayable.** A real-time run depends on the machine's timing, so it isn't re-runnable from its seeds alone; instead it records its timing (§4.2) and replays exactly. The lockstep baseline (§4) is reproducible from its seeds. Watching never changes a result: a windowed run and a headless run at the same speed are the same run.
- **Viewer cost is opt-in.** With the brain-state stream off, the brain's computation is byte-identical to a run with it on (`test_viz.q`'s rule, carried over).
- **No hard-coded values** on either side. World constants (field size, mouse step, catch radius, respawn ring, whisker range …) become named settings with documented defaults, in Godot as well as in q.

## 1. The split

```
           GODOT: the world ("reality")                          q: the brain ("mind")
  ┌────────────────────────────────────────────┐        ┌──────────────────────────────────────┐
  │ field, wrap, walls, layouts, redraws       │        │ sight 3×12, touch 3×12, central 3×12 │
  │ mouse (random step, evasive), dog, mice    │ senses │ reward brain 3×5, satiety store      │
  │ blink, visibility, line of sight           │ ─────► │ propagation, Hebb, rewards, decay,   │
  │ the cat's body: legs, eyes, whiskers       │        │ strategic reinforcement, history     │
  │ movement, collisions, blocked moves        │ ◄───── │ outputter → chosen slot → move       │
  │ catches, bites, respawns                   │  move  │                                      │
  │ world truth: alignment, distance, logs     │        │ brain logs, weights files            │
  │ other controllers: scripted, keyboard      │        │                                      │
  │ the viewer: drawing, HUD, controls, replay │ ◄───── │ brain state for the HUD (opt-in)     │
  └────────────────────────────────────────────┘        └──────────────────────────────────────┘
```

**Where things go:**
- **The world goes to Godot:** everything now in `q/modules/world/` (walls, line of sight, whiskers, blocked moves, clear spawns, layouts, planner, scripted policies), the geometry in `.vision` (slices, toroidal deltas, path distance, catch test), the mouse, the dog, extra mice, blink, respawns, and the world side of `--relearn-schedule` (legs and eyes rotated, goal flipped). Logged world truth (positions, alignment, catches, `world_log.csv`) is measured there.
- **The body goes to Godot as well:** sensors (eyes, whiskers) and effectors (legs) are physical. The eye and leg permutations of the re-learning worlds are body changes, so the world applies them.
- **The brain stays in q:** propagation, all synapse rules and every reward rule, unchanged (D1), history, the rate counter, the strategic gate, the derived constants (`.scale`), weights files.
- **Satiety belongs to the body** (D9: it decays on world time, because hunger is the body's): the world keeps the leaky food store (+1 per catch, a 200-tick decay at the default speed) and sends its level as an interoceptive sense, which the brain turns into the reward brain's input cell as today.
- **Scripted baselines become controllers in Godot** (`random greedy reactive persist planner`, plus a **keyboard controller** so a person can play the cat or the mouse). They are other "brains" for the same body; the q brain is one controller among them.

**Rewards don't change in this plan (decision D1, settled 2026-12-13).** The user: "this plan should have nothing to do with touching rewards. The rewards, as they currently stand, should not change with this plan. Godot should only be reporting metrics that the brain needs and uses already. Any modification to the reward system should be made in the credit trace plan." Several of today's learning rules read world truth (the cosine of the move to the mouse, the distance to it, the vector to the dog, the goal sign). The world reports exactly those values, and the brain applies its rules unchanged. Deriving rewards from the brain's own senses, and the user's reward from closing in and being close, are in CREDIT_TRACE_PLAN.md §2a (main).

## 2. The interface (the nervous system)

Two streams that don't wait for each other (§4): the world sends a snapshot of the senses every tick; the brain, whenever it finishes a bar, sends a move stamped with the snapshot it used.

```
world → brain   senses(tick)            vision, touch, events, reward signals for earlier moves
brain → world   move(bar, from tick)    direction, distance [, brain state for the HUD]
```

**World → brain, in each snapshot and as events** (the full list and the schema are in BRAIN_WORLD_INTERFACE.md; since G1.1, `ate`, `bitten` and `judged` are messages of their own, sent the moment they happen):

| Field | Today in q | Notes |
|---|---|---|
| `vision` | `visionSlice` (0–7, or −1 when hidden or out of sight), after the eye permutation | The world applies eye rotations |
| `dogVision` | `dogSlice` (label 6) | Only with a dog |
| `whiskers` | `.world.whiskers` (8, MEDIUM within range) | |
| `blocked` | `lastBlockedDir` (HIGH next bar) | The direction the last move was blocked in |
| `ate` | a catch this tick | q runs the catch boost; the rate counter and strategic gate count these |
| `satiety` | `satiety` (the leaky food store) | Kept by the body in the world (D9); the brain maps it to the reward brain's input cell |
| `bitten` | a dog contact this bar | q runs the inverse catch boost |
| `judged` | `dotP` (the move's cosine to the mouse it was aimed at), `currDist` (for the adaptive threshold), `dogCos` and `dogDist` (the dog-approach test), all for the move applied this tick | The values today's reward rules read, measured by the world when it applies a move, tagged with that move's bar. The brain applies its rules unchanged to that bar's routes (through the history buffer when it arrives late, as the catch boost already does). `visible` says whether the direct reward applies (`--hidden-reward none`, the default) |
| `goal` | `goalSign` (re-learning worlds) | +1 chase, −1 flee; gates the catch boost and strategic reinforcement and signs the direct reward, as today |
| `reset` | a world switch or layout redraw | For the brain's logs; the brain is not told the world changed in the re-learning tests (today it isn't either) |

**Brain → world, at the end of every bar:** the bar number, the tick of the snapshot it used, the move direction (0–7, after the output wiring, which belongs to the brain's configuration) and its distance (today: the winning slot's output count; ×5 units per count, a world setting). Zero distance means no move. Ticks in which no new move arrives: the cat doesn't move.

**Optional streams (the viewer):**
- Brain → world: the brain-state frames in §5.2 (per step and per bar). Off by default; requested by the game.
- Request / response: the game asks the brain for detail on demand, e.g. one cell's 8×8 synapse matrix when you click it, or the route map. Answered between bars; it costs the brain time, so the viewer's timing log marks it (§4.2).
- World → brain: nothing beyond the senses. The brain never receives coordinates, even for the HUD.

**The sense tape.** The brain side can record every `senses` message, and replay a run from a tape without Godot. This is what keeps brain-only tests (golden digest, conservation, weights) fast and independent of the game.

## 3. What moves, and what keeps working

**Moves out of q** (retired from q after G3; decision D3): `q/modules/world/`, the world geometry in `.vision`, the world half of `.relearn`, the scripted policies, the planner, the mouse, dog and respawn code in `bar_loop.q`, `--world --see-through --blink --mice --evasive --distractor --layout-every --mouse-step --field-size --walled-world --wrap-world --policy` (these become Godot settings), and the world half of `test_world.q` / `test_geometry.q` (ported to Godot tests).

**Keeps working, with the same file formats**, so the analysis programs don't change: `simulation_log.csv` and `world_log.csv` (now written by the world; the brain's per-bar columns merged by bar), the weights files, `relearn` metrics, `compare.q`, `world_report.q`, `relearn_report.q`, `policy_ceiling.q`. `scripts/run_trials.sh` and the experiment scripts start a headless Godot and a q brain per seed.

**The golden digest changes once**, when the world leaves q (the RNG streams split). After that the golden test runs the brain from a recorded sense tape.

## 4. Running: real time, transport, replay

**The world keeps happening** (the user, 2026-12-13: "the world shouldn't wait for every move … if there's no output from the brain to make the cat do anything, then the cat shouldn't do anything").

- **Two clocks.** The world advances in **ticks**: a fixed timestep at a set rate (ticks per second) and a speed factor tying world time to wall-clock time. The brain advances in **bars**: one decision each, as fast as the machine runs it. Neither waits for the other.
- **Each tick** the world moves the mouse, the dog and anything else that moves, applies a move if one has arrived since the last tick, checks catches and bites, and sends a snapshot of the senses.
- **Each bar** the brain takes the **newest** snapshot (older ones it never got to are dropped, as a retina doesn't queue frames), runs its steps and learning, and sends a move stamped with the bar number and the snapshot's tick. **The brain asks:** its move (or `ready`, at the start) is the request for senses, and the world answers with its newest snapshot at once, or at the next tick if it has already sent this one. (Found in G0.2: pushing a snapshot every tick let them queue behind a busy brain, and q handed them over oldest first, so a slow brain fell further and further behind.)
- **No output, no movement.** A tick with no new move leaves the cat where it is. One move covers one bar's distance (today 5 units per output count) and is applied once.
- **Rewards are tagged.** Signals that judge a move (`goalCos`, `goalDist`, `ate` …) arrive in a later snapshot, stamped with the bar of the move they judge, and the brain applies them to that bar's routes from its history buffer. Today they land in the same bar; under real time they land a few bars late, and that delay is itself something to measure.
- **Headless is real time too.** `godot --headless --path godot/ -- --seed S --speed F ...` runs the same clocks without a window. An experiment is a world speed on a machine; the machine is always recorded.
- **Lockstep is a baseline, not the default.** `--lockstep` (a flag for the baseline, per CLAUDE.md) makes the world wait for each move, one tick per bar: zero latency, reproducible from seeds. It is the arm that matches today's q world (the parity gate, G3) and the control arm of the latency experiments (G7).
- **Transport (decision D2): WebSocket, JSON.** q serves (`.z.ws`) on a port given by a flag; Godot connects with `WebSocketPeer`. Both are built in, no dependencies. Message time counts against the brain's reaction time, so G0.2 measures it; if it matters, a compact binary message.
- **Seeds.** The world uses Godot's `RandomNumberGenerator` with a seed setting and never Godot's physics engine for the simulation (collisions are the ported, deterministic code from `.world`). The brain keeps its own seed.
- **Failure.** If either side disconnects, the other stops cleanly and says so; a run is never silently half-done.

### 4.1 Time resolution and latency: what the system can do per second

The user (2026-12-13): "can the whole brain system react quick enough and produce an output to respond to what is happening? … this will be machine dependent", and then: "this is kind of important because one of the things this will help with is really understanding the limitations of this system computationally and in a time per information perspective."

With a world that doesn't wait, the brain's speed stops being an engineering detail and becomes a property of the animal. The plan treats it as a measurement:

**Per run, logged every bar and summarised** (recorded with the machine: CPU, cores, q and Godot versions, other load):
- **Reaction time:** from the tick of the snapshot a move used to the tick it was applied, in ticks and milliseconds (median, 99th percentile, maximum: spikes matter, not just the average). Split into brain compute time and message time.
- **Decision rate:** brain bars per world second, and its ratio to the world's tick rate (**ticks per bar**, the machine-free way to compare runs).
- **Idle ticks:** the share of ticks in which the cat stood still because no move had arrived.
- **Dropped snapshots:** the share of the world's sense snapshots the brain never saw; **staleness:** how old the snapshot was when its move landed.
- **Reward delay:** bars between a move and the arrival of the signals that judge it.
- **Time per information:** decisions per world second, sense snapshots used per world second, and (an analysis, G7.3) how much information about the mouse's direction gets from the vision input to the move per second.

**How it scales:** compute time per bar for the default brain, `--central-rows 6` (21 steps per bar) and 9, the brain-state stream on and off, and later the cell network and 3D brains. Steps per bar and the other derived constants never adapt to the machine (they come from the brain's configuration, `.scale`): a slow machine gets a slower animal, not a different brain.

**Today's reference point:** about **1.2 ms per bar** for the brain alone on this machine (i9-9900K, revival plan P.7, 2026-10-29), from before the modular brain and the derived constants and without a socket; G0.2 measures it again. As a scale: if a world tick were 50 ms, the brain could make about 40 decisions per tick, so it would be limited by the world, not by thought; the latency experiments (G7) push the world's speed up until that flips.

**The world's own timers move to world time** (decision D9): today the mouse steps every 10 bars, blink is V:B bars, layouts redraw every N bars, the re-learning schedule is in bars, and satiety decays with a 200-bar time constant. Once bars and ticks separate, each needs a home: world timers in ticks (seconds), the brain's memory (history, lookback, weight decay, the rate window) in bars.

### 4.2 Replay: recording the timing

A real-time run can't be re-run identically, because the machine's timing varies. It can be replayed exactly:
- the **world tape**: the world's seed and settings, plus for every move the bar, the snapshot tick it used and the tick it was applied;
- the **sense tape** (§2): every snapshot the brain actually took.

The world replays from the world tape without a brain; the brain replays from the sense tape without a world (brain-only tests stay fast). G1.2 builds the sense tape, G2.6 the world tape.

## 5. The viewer

### 5.1 The screen (starting layout; the mock-up in G0.3 is where it gets cut)

```
┌──────────────────────────── header: run, seeds, bar / step, speed, mode (live / replay / compare), controller ─────────────────┐
│ ┌───────────── WORLD ──────────────┐ ┌──────────────────────────── BRAIN ────────────────────────────────┐ ┌── SENSES & MOTOR ─┐ │
│ │ walls, cat sprite with heading,   │ │  sight 3×12        touch 3×12           reward 3×5               │ │ sight: 8-slice    │ │
│ │ mouse (solid; ghost when hidden), │ │  ┌──────────┐      ┌──────────┐         ┌─────┐  satiety         │ │  compass, lit one │ │
│ │ last-seen marker, dog, mice,      │ │  │ ● →  ●   │      │   ●      │         │ ●   │  starving→full    │ │ touch: whiskers,  │ │
│ │ vision wedge, line of sight,      │ │  └────┬─────┘      └────┬─────┘         └──┬──┘  [■■■□□]          │ │  blocked flash    │ │
│ │ whiskers, fading trails,          │ │       └──── label 7 ────┼──── label 6 ──    │ scope / magnitude │ │ satiety gauge     │ │
│ │ catch / bite flash, blocked bump; │ │                    ┌────▼─────┐◄────────────┘ (right column)    │ │ outputter: 8 bars │ │
│ │ camera pan / zoom, follow cat     │ │                    │ central  │  units lost at full cells ✕      │ │  winner = move vs │ │
│ │                                   │ │                    └────┬─────┘  click a cell: its synapses    │ │  true direction   │ │
│ └───────────────────────────────────┘ └──────────────────────────────────────────────────────────────────┘ └───────────────────┘ │
│ ┌──────────────────────────────────── LEARNING ─────────────────────────────────────┐ ┌──────────── NUMBERS ─────────────────┐ │
│ │ routes used this bar (overlay on the brain) · rewards this bar: reinforce ×n /     │ │ catches, catch rate, alignment,      │ │
│ │ punish ×n / strategic (scope × magnitude) / catch boost / decay · live route map   │ │ visible %, blocked %, satiety,      │ │
│ │ (sharpness, dominant route) · change in log-weight per cell over the last K bars   │ │ energy, units lost                   │ │
│ └────────────────────────────────────────────────────────────────────────────────────┘ └──────────────────────────────────────┘ │
│ timeline: catch rate · alignment · satiety · energy, hidden bars shaded, event ticks (catch, blocked, bitten, layout, switch); │
│ play / pause / one step / one bar / speed / scrub / next hidden episode / next catch                                          │
└──────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────┘
```

**Brain drawing:** each brain is its own labelled module with its input row and output row marked, and arrows that follow the real wiring (sight and touch outputs into the central top row with labels 7 and 6; the reward brain into the central right column, with the outputs that have no row to land in shown as dropped). A cell shows its energy (0 / 1 / 2) as fill, its incoming direction (`inc0`, and `inc1` for HIGH) as an arrow, and a fading glow of the last few steps. Each step is a frame and the game interpolates between frames. Units passed between brains travel along the arrows; units lost at full cells flash ✕. `--single-brain` draws one 6×12 module; `--central-rows N` draws the taller central brain.

**World drawing:** walls as filled shapes; the wrapped field with ghosts near the edges, so crossing an edge doesn't jump; drawn vector sprites (the cat faces its last move); a translucent 8-slice vision wedge with the lit slice, the line of sight cut where a wall hides the mouse; the hidden mouse as a ghost at its true position with a last-seen marker (the world knows both, so the viewer gets them without asking the brain).

**Two views (G0.3, the user):** the **full view** gives the world the whole left column (about 700 pixels of field on a 1080p screen) with the brain, senses, a row of number tiles, learning and the timeline beside and below it. The **focus view** (key F, both ways) is the game: the field as large as the screen allows (about 900 pixels), the cat's card on the left (who drives it, catches, rate, alignment, satiety, timing) and the move at a glance on the right (outputter, move against the mouse). The header always has stop, pause, step, bar, speed, K (take the cat) and F.

**What a game adds** (after the first release unless the user moves them up): camera pan, zoom and follow; clicking a cell to see its synapse matrix; the keyboard for the mouse (the keyboard for the cat is in the first release, G2.7); editing the world while it runs (drop a mouse, move a wall), marked in the logs as an intervention; picture-in-picture compare.

### 5.2 Brain state the q side publishes (opt-in)

All copied from values the brain already computes, after they are computed. Nothing new is calculated inside the learning path.

| When | Fields |
|---|---|
| Run start | Schema version, brain flags and seed, brain layout (rows per brain, input and output offsets, wiring permutation), derived constants |
| Every step (12 per bar today) | Stacked energy and `inc0`/`inc1`, reward-brain energy, the step's central output, units transferred and lost |
| Every bar | Sight, touch and satiety inputs as the brain received them, reward-brain outputs, scope, magnitude, outputter, chosen slot, reward events (type and count: reinforce n / punish n / PG δ / strategic scope × magnitude / catch boost / decay), routes used (`su`, sparse) |
| Every N bars (setting) | Route-map summary (sharpness and dominant route per cell) |
| On request | One cell's synapses; the full route map |

### 5.3 Recording and replay

A **recording** is the world's own record of a run (positions, walls, events) plus the brain-state frames. Replay and compare play recordings in Godot without q or a live world, at any speed and with scrubbing. A recording can be limited to a bar range or every k-th bar (settings): at full fidelity, 108 cells × 2 arrays × 12 steps × 20,000 bars is about 52 MB before compression.

## 6. Tasks

### G0 — Spec, spike, mock-up
- [x] **G0.1** Interface note (`researchNotes/BRAIN_WORLD_INTERFACE.md`): every value that crosses between world and brain today, from `bar_loop.q` and BAR_STRUCTURE.md, which side owns it, and the message schema (versioned), with the values today's reward rules read reported by the world unchanged. Analysis only, no new runs. *Accept:* every read of a world variable in the brain and reward code is listed and has a field in the schema. *(2026-12-13: done. [researchNotes/BRAIN_WORLD_INTERFACE.md](../../researchNotes/BRAIN_WORLD_INTERFACE.md): 24 rows of the bar loop, each with its owner and its field in schema v1 (`senses`, `move`, `hello`); the values today's rewards read are reported by the world as `judged`, `goal`, `dist`, `visible`. Checked row by row against the schema)*
- [x] **G0.2** Spike: a Godot 4.7 project in `godot/` and a q WebSocket server exchange dummy senses and moves, headless. The world runs on its own ticks and never waits; the brain takes the newest snapshot. *Accept:* brain compute time and message time per bar (median, 99th percentile, maximum) recorded here with the machine, against today's q-only bar rate, for the default brain and `--central-rows 6` and 9; with a dummy brain that sleeps longer than a tick, the cat stands still on idle ticks and the idle and dropped-snapshot counts are right; a disconnect on either side stops both cleanly. *(2026-12-13: done. `godot/` (project, `spike/spike.gd`), `q/programs/godot/spike_brain.q`, `scripts/godot/spike.sh`, and `--timing-log` in the simulator. Results in §10.1)*
- [x] **G0.3** Static mock-up of the screen (§5.1) in Godot, drawn from one recorded bar's real data, for the user to react to. It is a still picture for agreeing the layout and look only; the real screen is live (§0). *Accept:* the user's comments recorded in §11. *(2026-12-13: done. `godot/mock/` (`mock.gd`, `mock.tscn`, a recorded frame), drawn from `q/programs/godot/record_bars.q` and `export_frame.q`; two views, full and focus (key F). The user's comments are in §11)*

### G1 — q becomes a brain
- [x] **G1.1** Split `bar_loop.q` into a brain part and a world part that talk only through the §2 messages, still all in q (an "internal world"). *Accept:* the golden digest is unchanged and all tests pass; no brain or reward code reads a world variable directly. *(2026-12-13: done. `world_side.q` (`worldTick`, `worldApply`), `brain_side.q` (`brainBar`, `brainOnAte`, `brainOnBitten`, `brainOnJudged`), `bar_loop.q` the glue; `test_split.q` checks that no function on either side names the other side's globals. Golden unchanged; byte-identical on 22 configurations; see §11)*
- [x] **G1.2** Sense tape: `--record-senses FILE` writes every `senses` message; `--senses-from FILE` runs the brain from a tape with no world. *Accept:* a run replayed from its own tape gives identical weights and brain logs. *(2026-12-24: done. `.wire`, `.rng`, `tape_loop.q`; five kinds of run in `test_tape.q`, every brain file byte-identical)*
- [x] **G1.3** External world: the brain serves WebSocket and takes its senses from outside instead of the internal world (the port a flag with a documented default). Until G2.1 runs, the internal world is still the default; from G2.1 on it is the baseline `--internal-world`. *Accept:* a q test client that plays back a tape over the socket gives the same result as G1.2. *(2026-12-24: done. `socket_loop.q` (`--external-world --port N`, default 5100), `q/programs/godot/tape_client.q`, `test_socket.q`: byte-identical to the tape replay and to the original run)*

### G2 — The world in Godot
- [x] **G2.1** *(2026-12-24)* Open world: wrapped field, the cat's body, the mouse's random step, catch test, respawn ring, seeded RNG, settings for every constant. Godot tests for geometry (ported from `test_geometry.q`). **When it runs, the Godot world becomes the default** for the open world (decision of 2026-12-13): `cat_mouse.q` and the run scripts start Godot, the internal q world becomes the baseline `--internal-world`, the golden test moves to a sense tape, and the revival plan's §2 records the principle. The obstacle worlds follow as each of G2.2–G2.5 runs.
- [x] **G2.2** *(2026-12-24; scripted cats hunt equally well in both worlds, §10.4)* Obstacle worlds: walls and layouts (`pillars wall rooms random`), line of sight, see-through, whiskers, blocked moves, clear spawns, layout redraws. Godot tests ported from `test_world.q`.
- [x] **G2.3** *(2026-12-24; §10.4)* Blink and hidden mouse, the dog, several mice, the evasive mouse.
- [x] **G2.4** *(2026-12-24; §10.4)* Controllers: the q brain, the scripted policies (`random greedy reactive persist planner`) and the keyboard.
- [x] **G2.5** *(2026-12-24; per-switch metrics in the old bars, whatever the tick rate)* Re-learning worlds: the schedule, eye and leg rotations, the FLEE goal; per-switch metrics.
- [x] **G2.7** *(2026-12-24)* The game shell (§0): open the project (`godot --path godot`, or F5 in the editor), and Start launches the q brain (`env q …`, its flags from a settings panel and from the command line) and connects; Stop and closing the window end both cleanly. Cat and mouse sprites, live. The take-over key and arrow keys (G2.4's keyboard controller), with the brain paused or watching as `--takeover` says (D11). `--headless --run-for B|--run-for-s T` runs the same scene for a set time and exits 0 on a clean run, 1 otherwise. *Accept:* from a fresh checkout, opening the project and pressing Start shows the cat hunting live with no other command; the take-over key gives the cat to the arrow keys and back, marked in the logs as an intervention; `--run-for 2000` headless writes the logs of G2.6 and exits 0; a brain that fails to start is reported on screen and in the exit status.
- [x] **G2.8** *(2026-12-24)* Fine steps (user, 2026-12-24; D12): the cat moves 1 unit 50 times a second instead of 5 units 10 times, at the same speed, and a diagonal is as long as a straight move. World settings are in seconds, so the tick rate alone sets the grain. The brain's formulas don't change; its time axis is stretched (`--time-stretch F`, moves per reference move, here 5). Design and predictions: §10.3. *Accept:* at F = 1 the brain is byte-identical, and the old world comes back with settings; the arms of §10.3 are run and reported against the predictions; at speed 1 in real time the cat stands still in under 5% of ticks.
- [~] **G2.9** *(2026-12-25: moved to `VISION_PLAN.md`, V.16 and decision 13, by the user's choice; not done here)* More directions (user, 2026-12-24; D13): 16 outputs, which need 16 vision slices to be worth having, and so a wider brain. Measured by itself, after G2.8.
- [x] **G2.10** *(2026-12-25)* The dog hunts (user, 2026-12-25: "it should chase after the cat"). It wanders until it sees the cat within 30 units (walls hide the cat from it too), runs at it at 30 units a second, bites it even if it stands still, and then rests where it bit for 3 seconds. Settings `--dog-sees`, `--dog-chase-speed`, `--dog-rest-s`; `--dog-sees 0` is the old dog, and a jumping dog (`--mouse-moves jumps`, the q world's rules) is unchanged. A bite is now seen: the dog leaps, the cat turns red and is shaken, and the panel counts bites. What a bite does to the brain is unchanged (D1); that part is in the vision plan (§5.1, branch `vision`). *Accept:* tests of the chase, the bite, the rest and a wall in the way; a run from before replays tick for tick.
- [x] **G2.6** *(2026-12-25; command-line runs default to speed 4, see §10.6)* Headless runner and logs: `simulation_log.csv`, `world_log.csv` and the relearn metrics in today's formats, plus a timing log (§4.1) and the world tape (§4.2); `--lockstep` for the baseline; `run_trials.sh`, `world_experiment.sh` and `relearn_experiment.sh` start Godot + q per seed and record the machine. *Accept (tapes):* a real-time run replayed from its world tape and sense tape gives identical logs on both sides. *Accept (G2):* the ported tests pass; for each scripted policy, which needs no brain, Godot and the q internal world give matching catch rates within noise over 16 seeds in every world; the analysis programs run unchanged on Godot runs.

### G3 — Parity: measured, not a gate
- [x] **G3.1** *(2026-12-24, §10.4; D4 is still the user's to confirm, so results are read against its recommendation)* Predictions written here before any run: arms, measures, seeds (fresh, the next unused block at the time) and the pass criterion (decision D4).
- [x] **G3.2** *(2026-12-25, §10.4: D4's recommendation is met in all four worlds)* Paired experiment: default brain, the Godot world (the default) against the baseline `--internal-world`, **in lockstep** (so the port is measured apart from latency), in the open world (alignment, catches, seeds ≥ 0.7) and in pillars, rooms and blink (`world_report.q` measures). *Accept:* the criterion of D4 is met; results in §10 and a note in OBSTACLES_RESULTS or a new results note.
- [x] **G3.3** *(2026-12-25, §10.4: no difference left to explain)* If the worlds differ beyond D4's margin, find why (G0.1's inventory is the checklist) and fix the Godot world; the Godot world stays the default throughout. Real time becomes the default as soon as G2.6 runs (its effect against lockstep is G7's first result).

### G4 — The viewer (first release)
- [x] **G4.1** *(2026-12-24; the test is in `test_socket.q`, since the stream goes over the socket)* Brain-state stream (§5.2) from q, opt-in, versioned. *Accept:* `test_viz.q`: stream off and on give byte-identical brain results; a dead viewer is tolerated.
- [x] **G4.2** *(2026-12-24)* World view (§5.1): sprites, trails, wrap ghosts, vision wedge, line of sight, whiskers, hidden ghost and last-seen marker, event flashes, camera.
- [x] **G4.3** *(2026-12-25: built and tested on 2026-12-24; the user, on the live game: "I can visually interpret this very well")* Brain view: modules, wiring arrows, cells with fill, flow arrows and glow, step animation, transfers and losses, single-brain and taller central layouts. *Accept:* the energy drawn per brain equals the frame's sums every step, and units are conserved on screen as `test_conservation.q` asserts in code; the user judges the brain drawing and the step filmstrip readable on a live run (G0.3 could only show a still).
- [x] **G4.4** *(2026-12-24)* Senses and motor panel: sight compass, whiskers and blocked direction, satiety gauge, reward-brain outputs and their entry, outputter bars, the move against the true direction.
- [x] **G4.5** *(2026-12-25: at normal speed the cat stands still 0.28% of the time with the brain view on, 0.24% with it off)* Numbers, timeline and controls: play, pause, one step, one bar, speed; the full and focus views (key F, §5.1). World speed control, and the timing measures of §4.1 live on screen (reaction time, ticks per bar, idle ticks, dropped snapshots). *Accept:* the on-screen timing measures equal the timing log; at the default speed on this machine, with the brain-state stream on and off, the idle-tick share recorded here. *Accept (G4):* on a `rooms --blink 20:20` run, an automated Godot test checks the drawn values against the logs and frames for a set of bars.

### G5 — Learning view, recording, compare
- [x] **G5.1** *(2026-12-24; checked in `test_socket.q` and `run_sim_tests.gd`)* Routes used, reward events, live route map, change in log-weight; click a cell for its synapses. *Accept:* the live route map equals `.viz.routesFrom` on the saved weights at the end.
- [x] **G5.2** *(2026-12-24; `going_back` in `run_sim_tests.gd`)* Recording, replay with scrubbing and jumps (next hidden episode, catch, blocked run, switch). *Accept:* scrubbing to bar b shows exactly recorded frame b.
- [x] **G5.3** *(2026-12-24)* Compare: two recordings side by side, synchronised by bar.

### G7 — Latency: what the brain can do per second
- [x] **G7.1** *(2026-12-24, §10.5)* Predictions written here before any run: arms, measures (§4.1 and the usual alignment and catches), seeds, and what counts as a real effect.
- [x] **G7.2** *(2026-12-25, researchNotes/LATENCY_RESULTS.md: hunting is within 10% of lockstep up to speed 8 and halves at 16)* Speed sweep: the default brain at several world speeds (ticks per bar from well above 1 to below 1), with lockstep as the control, 16 seeds each, open world and one obstacle world. *Accept:* alignment, catches, idle ticks and reward delay as a curve against ticks per bar, with confidence intervals; the speed at which hunting degrades named; results in §10.
- [x] **G7.3** *(2026-12-25, researchNotes/LATENCY_RESULTS.md)* Time per information: decisions per second and the information carried from the vision input to the move per second, against world speed and brain size (`--central-rows` 3, 6, 9). *Accept:* a results note with the curves and the machine.
- [~] **G7.4** *(2026-12-25: skipped, by the user's choice; the limit in LATENCY_RESULTS.md is one machine's)* The same sweep on a second machine, if one is available, to check that ticks per bar, not the machine, explains the curve.

### G6 — Retire and document
- [x] **G6.1** *(2026-12-25; the progress log has the checks)* Retire the q world code (D3) and the KX Dashboards viewer (`dashboards/`, `q/modules/viz/viz.q`'s old frames, `viz_server.q`), once the Godot viewer covers what they showed.
- [x] **G6.2** *(2026-12-25, and again after G6.1)* README, CLAUDE.md (commands, flags, architecture, layout), PROJECT_STRUCTURE and BAR_STRUCTURE updated; the obstacles plan's I.5 marked ready to watch.
- [x] **G6.3** *(2026-12-24)* Visual design pass: palette (legible, colour-blind safe), typography, legends, an on-screen key.

## 7. Order and size

G0 first: the interface note, the spike and the mock-up, so the user can say yes to the boundary and the look before the build. Then G1 (q becomes a brain while still in q, so nothing breaks), G2 (the world in Godot, checked with scripted controllers before any brain is attached, and the default as soon as it runs), G3 (parity measured, in lockstep), then G7 (latency, which decides whether real time can be the default as it stands) alongside G4 (the viewer the user asked for), then G5 and G6. G1 and G2 are the bulk of the work. The q world is kept as the baseline `--internal-world` until G3 is measured; D3 decides its fate after that.

G4 can start in parallel with G2 against the internal world (via G1.3 and a pass-through mode), if the user wants to watch sooner. That is decision D5.

The game shell (G2.7) is built with G2.1, so the open world is playable live (with the keyboard first, then with the brain once G1.3 runs) from the start of G2, and every later task is seen live on screen as it lands.

## 8. Risks

- **The world port changes behaviour by accident,** and with the Godot world the default from G2.1, any such change reaches every run at once. Small differences (catch radius, respawn rule, wrap, order of mouse step and catch test) change learning. Mitigation: the G0.1 checklist, ported tests, scripted controllers compared before the brain (G2), the parity measurement (G3) against `--internal-world`, and no other plan's experiments compared across the switch.
- **The round trip slows experiments.** Each bar waits for a socket exchange. Measured in G0.2; if too slow, a binary message, batching of the brain-state stream, or both.
- **Results depend on the machine.** In real time a slower machine (or a busy one) hunts worse. That is the point of G7, but it means every result records its machine and world speed, comparisons are made on one machine, and the lockstep baseline stays as the machine-free reference.
- **Learning may suffer from late rewards.** Rewards arriving bars after the move they judge could weaken credit assignment, and so the north star. G7.2 measures it against lockstep; if real time costs learning, the user decides whether that is a finding or a problem to fix.
- **The brain can't keep up** on a smaller machine, with the brain-state stream on, or once the brain grows (cell network, 3D). The cat then stands still more often. §4.1 says how much brain fits a given machine at a given speed.
- **Two stacks to maintain** (GDScript and q). Mitigation: the interface is small and versioned, and the brain is testable alone from sense tapes.
- **Reward timing in real time.** The rules are unchanged, but in real time a move's judged values arrive a few bars after the bar that made it, and are applied to that bar's routes from the history buffer. In lockstep (one tick per bar) this is exactly today's timing; G7 measures what the delay does.
- **Too much on one screen.** §5.1 is dense; G0.3's mock-up is where to cut, and panels can be toggled.
- **Looks like evidence.** The viewer builds intuition; claims still need paired multi-seed experiments.
- **Recordings are large** at full fidelity; ranges and sampling settings (§5.3).

## 9. Decisions for the user

**Answered (2026-12-25):**
- **D3 — The q world after parity: removed.** Shown that it is also the fast one, and that keeping it was an option, the user chose to remove it. `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps` is the fast, reproducible setting that takes its place, and the brain's tests use sense tapes.
- **The old dashboards: deleted** (G6.1).
- **D13 — 16 directions: moved to the vision plan,** since 16 moves need 16 slices of sight.
- **A second machine (G7.4): skipped.**

**Never answered, and no longer open:**
- **D4 — The parity criterion.** The results were read against the recommendation: on fresh seeds, the paired difference (Godot − q world, same brain and rewards) has a 95% CI that includes 0 and a point estimate within ±10%, and the open world keeps its share of seeds ≥ 0.7. All four worlds meet it (§10.4).
- **D5 — Watch early?** Overtaken: the user asked for the brain view before parity was measured.

**Answered (2026-12-24):**
- **D12 — Fine steps, and what happens to the brain's time windows.** The user: the cat's movements "are very robotic … we need to really decrease the step size". Shown that the learning windows count moves: "the rewards aren't changing here. It's just the time delta … like in mathematics where you expand or squeeze your Cartesian plane. The formula itself isn't changing." So the windows stretch with the step, the formulas stay, and D1 stands. This supersedes D6 (one tick per old bar).

**Answered (2026-12-13):**
- **D11 — The brain while a person has the cat: (a) and (b) both,** as a setting (`--takeover paused|watching`, default `watching`, which is what the plan recommended). Paused: no senses, no learning. Watching: senses and thinking go on, the brain's move is drawn as a ghost arrow and not applied, learning off for those bars. Either way a person's play never changes the weights. **(c), learning from the person's moves, is its own plan** (`IMITATION_PLAN.md` (branch `imitation`)): the user isn't sure how a person's control could be given to the brain as something to learn from, and suspects that is why imitation came late in the evolution of brains.
- **Conflict with CLAUDE.md resolved: (b).** The Godot world becomes the default as soon as it runs; parity is measured against the q world kept as a baseline, not a gate. The plan is an exception to the catch-rate-first rule.
- **D1 — Reward at the boundary: rewards don't change in this plan.** First answered (b), the brain derives its rewards from its senses; then the user took every reward change out of this plan: the world reports the values today's rules read, the rules stay as they are, and reward changes (sense-derived rewards, the proximity-and-approach reward) go to CREDIT_TRACE_PLAN.md §2a. D10 (which sense-derived rewards) moved there as its decisions 7–10.
- **D2 — Transport: WebSocket with JSON** (q `.z.ws`, Godot `WebSocketPeer`); binary only if G0.2 shows JSON costs reaction time.
- **D6 — The world's tick: one tick per today's bar** at the default speed; finer ticks later only if G7 shows it matters.
- **D7 — `godot/` at the repo root, Godot 4.7, GDScript,** on branch `godot-world` (the user: do all the work on a branch).
- **D9 — Timers:** world time for the mouse step, blink, layout redraws, the re-learning schedule and satiety decay (hunger belongs to the body); brain bars for history, lookback, weight decay and the rate window.
- **D8 — Latency in real time.** The world never waits; with no output, the cat does nothing; latency is studied, not hidden (the user: "this is kind of important … understanding the limitations of this system computationally and in a time per information perspective"). Lockstep stays only as a baseline (§4, G3, G7).

**Carried from the 2026-11-03 version (answered then; say if any no longer holds):**
- **Dark theme** ("dark theme is cool"); details on the G0.3 mock-up.
- **Recording at full per-step fidelity**, opt-in, with range and sampling settings.
- **Retire today's KX Dashboards views** once the new viewer covers them (G6.1).
- **First release** is the world, activity, inputs and outputs (now G4), with learning, recording and compare after it.

## 10. Results

### 10.1 G0.2 spike: timing (2026-12-13)

Machine: Intel i9-9900K, 3.6 GHz, 16 threads, load ≈ 1.5; kdb-x 5 (`.z.K` 5), Godot 4.7.2 headless. Message: JSON over a local WebSocket.

**The brain alone** (`--timing-log`, seed 1, 5,000 bars, statistics over bars 1,001–5,000; the whole bar in the simulator, so today's internal world is included):

| Central rows | Steps per bar | Median ms | p99 ms | Max ms | Mean ms |
|---|---|---|---|---|---|
| 3 (default) | 12 | 1.02 | 23.4 | 26.1 | 1.39 |
| 6 | 21 | 1.64 | 35.3 | 39.4 | 2.13 |
| 9 | 29 | 1.98 | 50.1 | 54.5 | 2.64 |

**The p99 is one periodic bar, not noise:** every slow bar (> 10 ms) is bar ≡ 1 (mod 100), Phase D recomputing each row's signal strength from all the weights (`--depth-update`, default 100). Without it the 98th percentile at depth 3 is 2.35 ms. In real time it is a hiccup of one to three ticks every 100 bars.

**World and brain together** (the stand-in brain replays the real per-bar times above; the world at 40 ticks a second, a 25 ms budget, 2,000 ticks):

| Central rows | Round trip median / p99 / max ms | Brain median / p99 / max ms | Idle ticks | Snapshots never used | Reaction ticks median / max |
|---|---|---|---|---|---|
| 3 | 1.54 / 23.7 / 32.3 | 1.06 / 23.4 / 31.9 | 0.5% | 0.1% | 1 / 2 |
| 6 | 2.28 / 35.8 / 42.0 | 1.75 / 35.3 / 41.7 | 1.1% | 0.1% | 1 / 2 |
| 9 | 2.68 / 51.5 / 55.3 | 2.08 / 51.1 / 55.0 | 2.0% | 1.1% | 1 / 3 |

- **Message time** (round trip minus brain): about **0.5 ms** a bar, with an instant stand-in brain 0.54 ms median, 0.81 max.
- **Headroom** at 40 ticks a second (25 ms): about 16× at the median for depth 3, 9× for depth 9; Phase D's recompute is the only thing that misses the budget.
- **A brain slower than a tick** (120 ms bars against 50 ms ticks, 400 ticks): idle ticks 58.8% (165 moves; expected about 59%), counted the same from the per-move log; reaction time steady at 3–4 ticks.
- **Disconnects:** killing the brain stops the world with an error (exit 1); killing the world stops the brain (exit 0).
- **Found and fixed during the spike:** (1) headless Godot sleeps 6.9 ms between frames, which added up to a frame to every round trip; the world sets the sleep (`--frame-sleep-us`, default 250 µs, about 4,000 frames a second). (2) Pushing a snapshot every tick let them queue behind a busy brain (reaction time grew to 234 ticks in 400); the brain now asks for senses (§4).

### 10.2 G1.3: the real brain in real time is slower than in a batch run (2026-12-24)

Same machine as §10.1, CPU governor `powersave`, one run each, bars 201 on; the brain's own time per bar, default brain, seed 1.

| How the bars arrive | Bars | Median ms per bar |
|---|---|---|
| Internal world (world and brain together): code before today / after | 2,000 | 0.97 / 1.08 |
| From the sense tape | 2,000 | 0.89 |
| Over the socket, back to back | 2,000 | 0.89 |
| Over the socket, 20 ms rest between bars | 800 | 5.60 |
| The same, with a low-priority loop keeping that CPU core awake | 600 | 1.80 |

- **The cause is the CPU's power saving, not the socket or the code:** a core that rests between bars slows down, and each bar then starts on a slow core. §10.1's stand-in brain replayed batch times by busy-waiting, so it couldn't show this.
- **With a real Godot process** (the spike world, dummy senses, 40 ticks a second, 1,200 ticks): brain median 4.5 ms, p99 28 ms, idle ticks 1.9%, reaction 1 tick (maximum 3); at 9 central rows 9.0 ms, p99 53 ms, idle ticks 2.1%. So the 25 ms tick is still met at the median, with about 5× headroom rather than §10.1's 16×.
- **For G7:** record the CPU governor with the machine, and compare world speeds knowing that a busier brain runs on a faster core.

### 10.3 G2.8: fine steps — design and predictions (2026-12-24, written before any run)

**Measured first** (saved runs: 16 seeds, organic mouse, ticks 3,001–6,000): 98% of moves are one unit of output, and in 97% exactly one slot fires, so the cat has 8 moves of one size: 5 units straight, 7.07 diagonally, ten a second. Between moves it goes straight on in 45%, turns 45° in 17%, 90° in 30%, and more in 8%.

**The stretch.** With F times as many moves in the same world time, every quantity must keep its meaning per second or per route use:

| Quantity | Now | Stretched by F | Why |
|---|---|---|---|
| Direct reward, punishment, Hebb, weight decay, the reward brain's reward | per move | unchanged | they balance one another per use of a route, and that balance stays |
| Rate window (strategic gate: 3 catches in it) | 200 moves | × F | the same seconds |
| Strategic lookback; how often it is applied | 20–100 moves; every move | × F; every F-th move | each use of a route is reinforced exactly as many times as before |
| History buffer | 100 moves | × F | it holds the lookback |
| Catch boost's reach | 20 moves | × F | the same path to the mouse; there are F times fewer catches per move, so the boost per use is the same |
| Adaptive threshold's progress interval; momentum streak; Phase D's re-measurement | 50; 1–4; 100 moves | × F | the same seconds |
| Derived constants (steps per bar, punish calls, Hebb, decay) | from the brain and 0.1265 catches per move | unchanged | their formulas use catches × window, where F cancels |
| Satiety, the mouse, the cat's speed | world | in seconds | D9 |

So learning per move is the same, and learning per second is F times faster. What does change: neighbouring moves see nearly the same thing, so five lessons in a row are almost one lesson five times over (noisier weights); a catch needs a finer approach, because a 5-unit stride swept over mice that a 1-unit stride must reach; diagonals lose their 41% speed bonus.

**Arms** (lockstep, seeds 1–16, 600 s of world time each, measured over the last 300 s): **A** today's steps (10 a second, long diagonals); **A′** the same with even diagonals; **B** fine steps, stretched; **C** fine steps, windows not stretched. Greedy (no brain) in A, A′ and B as the ceiling.

**Predictions.**
1. Alignment in B is at least 0.80, and within 0.05 of A′. All but at most one seed reach 0.7.
2. Catches per minute fall from A to B by 10–30%, mostly in the greedy ceiling too; B's share of its ceiling is within 10 points of A's.
3. C aims worse than B, and more of its seeds fail, because the strategic gate rarely opens early on.
4. The path is smoother: its sideways swing (root mean square distance from the straight line across each second of travel without a catch) falls by at least 40% from A to B.
5. The brain's median time per move stays under 3 ms, and the F-th moves with strategic reinforcement under 10 ms.

**Results** (2026-12-24; 16 seeds an arm, last 300 of 600 s; mean over seeds):

| Arm | Alignment (seeds ≥ 0.7) | Catches a minute: first / last 300 s | Greedy ceiling, last 300 s | Swing over a second, units (greedy) |
|---|---|---|---|---|
| A: today's steps, long diagonals | 0.874 (16/16) | 46.7 / 62.2 | 81.5 | 4.75 (2.19) |
| A′: today's steps, even diagonals | 0.865 (16/16) | 31.9 / 43.7 | 67.4 | 3.83 (2.50) |
| **B: fine steps, stretched** | **0.871 (16/16)** | **42.7 / 44.5** | 66.6 | 3.77 (2.29) |
| C: fine steps, windows not stretched | 0.773 (15/16) | 26.5 / 34.7 | as B | 3.45 |

1. **Held.** Alignment 0.871; B − A′ = +0.005 (95% CI −0.005 to +0.016); 16/16.
2. **Held, narrowly.** Catches fall 28% from A to B, and B's share of its ceiling is 67% against A's 76%. The cause is the even diagonals, which take away the cat's 41% extra diagonal speed (A′ − A = −18.5 a minute, CI −22.5 to −14.5), not the fine steps (B − A′ = +0.8, CI −2.3 to +4.0).
3. **Held.** Without the stretch the brain aims worse: B − C = +0.098 (CI +0.063 to +0.133), and +9.8 catches a minute (CI +4.8 to +14.9).
4. **Failed.** The swing across a second falls by 21% from A to B, not 40%, and the fine steps add nothing to what even diagonals give (B − A′ = −0.06, CI −0.28 to +0.16). The strides are five times finer, which is what the eye sees, but over a second the cat still wanders about 3.8 units off its line, against 2.3 for the greedy cat. What remains is wrong picks and the 45° grain of sight and moves: evidence for D13.
5. **Held.** 0.8 ms a move at the median, 1.0 ms on every fifth. In real time, one run each: at speed 1 the cat stands still in 1.4% of ticks, at speed 4 in 5.2%.

Not predicted: B learns faster in world time (42.7 against 31.9 catches a minute in the first 300 s), as five times more lessons a second should give.

### 10.4 G3: is the Godot world the q world? — design and predictions (2026-12-24, written before any run)

**Question.** Does the same brain with the same rewards learn the same in the Godot world as in the q world it was ported from? Only the port is tested here. Latency is G7's subject, and the finer steps and organic mouse were measured in §10.3 and §11, so all three are switched off.

**Arms**, paired by seed (the same seed gives the same starting weights; the worlds' own random numbers differ):
- *q:* `--internal-world`.
- *Godot:* `--tick-rate 10 --even-steps false --mouse-moves jumps --lockstep --speed 0`.

**Worlds:** open, `--world pillars`, `--world rooms`, `--blink 20:20`. **Seeds** 81–96 (fresh; 65–80 are kept for the credit-trace plan), 10,000 bars, the default brain. Script: `scripts/experiments/godot_parity.sh`.

**Measures:** mean alignment, catches, and in the open world the seeds whose last 2,000 bars reach alignment 0.7; `world_report.q` for the hidden-mouse measures.

**Criterion:** D4 is still open. The results are reported against its recommendation (95% CI of the paired difference includes 0, point estimate within ±10%, no fewer seeds at 0.7).

**Predictions:**
1. *Open world:* alignment differs by less than 0.03 and catches by less than 8%, both CIs include 0, and the two worlds have the same number of seeds at 0.7, give or take one.
2. *Pillars, rooms, blink:* the CIs include 0. Runs there differ from seed to seed by about half their mean, so with 16 seeds the CI on catches will be some ±25% wide, and at least one of the three point estimates may well fall outside ±10% by chance alone.
3. *Scripted cats* (G2's acceptance, no brain, ten worlds): differences scatter like noise, with a standard deviation of about 1 standard error.

**Result for prediction 3** (2026-12-24, `world_parity.sh 16`, 1,500 bars, seeds 1–16, all 50 pairs of world and script). Catches: 3 of 50 differences are beyond 2 standard errors (about 2.5 expected), the largest 2.9. Over all measures (catches, alignment, time in sight, blocked moves, bites) the 165 z scores have mean 0.03 and standard deviation 1.17, with 14 beyond 2 (7.5 expected). They aren't 165 independent ones: a script that ignores the dog gives the same run with and without it, for instance.

**Follow-up, fixed before running it:** the pairs with an outlier, on 32 fresh seeds (17–48): open and pillars with `planner`, open, blink and mice with `reactive`, rooms with `persist`, mice and wall with `random`. A difference is real if the same measure comes back with the same sign and |z| > 2. For no real difference, the expected number is about 0.2.

**Follow-up result:** no difference in catches came back (all eight |z| < 1.4). One other measure did, so by the rule above it counted as real: in `wall` with `random`, the mouse was in sight more often in Godot (z +2.8, then +2.6). Looking into it:
- A random cat catches about 2 mice in such a run and the jumping mouse stays near where it started, so a run is close to one draw of a starting place, and 48 runs are few.
- Measured again on many more starts, all fresh (2,000 in Godot, 320 in q): in sight 77.5% ± 0.3 and 77.2% ± 0.7 of the time, 1.92 ± 0.03 and 1.93 ± 0.08 catches a run. **The difference was chance.**
- The search found one true difference, which is left as it is: where the centre of the field is inside a wall (`wall`, and some `random` layouts), q moves the mouse out but leaves the cat 30–45 units from the *centre*; Godot starts it 30–45 units from the *mouse*, as the rule says. It matters for the first moves of a run only.

**Conclusion:** the scripted cats hunt equally well in both worlds, in all ten. G2's acceptance for the worlds is met.

**Results, the brain in both worlds** (2026-12-24, seeds 81–96, 10,000 bars; paired differences Godot − q with 95% CIs):

| World | Catches a run: q / Godot | Difference in catches | Alignment: q / Godot | Difference in alignment |
|---|---|---|---|---|
| Open | 1,110 / 1,101 | −9 (−78 to +54), −0.8% | 0.838 / 0.830 | −0.008 (−0.030 to +0.011) |
| Pillars | 156 / 121 | **−35 (−65 to −6), −23%** | 0.447 / 0.398 | −0.049 (−0.120 to +0.019) |
| Rooms | 30.1 / 36.5 | +6 (−1 to +15), +21% | 0.128 / 0.132 | +0.004 (−0.020 to +0.031) |
| Blink | 546 / 524 | **−23 (−43 to −2), −4%** | 0.769 / 0.759 | −0.010 (−0.050 to +0.030) |

- *Prediction 1 held:* the open world is the same in both, with 16 of 16 seeds at 0.7 in each.
- *Prediction 2 failed for two of the three:* the CIs on catches in pillars and blink exclude 0.
- **The senses were checked directly.** On four Godot runs (pillars twice, rooms, blink; 16,000 bars) every value sent to the brain was worked out again from the logged positions with the q world's own functions: sight, visibility, whiskers, blocked moves, satiety, and where each move led. All agree, except 3 whisker readings at a pillar's corner, where the log's 4 decimals decide.

**Follow-up, fixed before running it:** pillars and blink again on 32 fresh seeds (97–128). If the CI on catches excludes 0 again in the same direction, the difference is real and G3.3 goes on looking for it; if not, it was chance.

**Follow-up result** (seeds 97–128): pillars was chance (catches +3%, −27 to +36; alignment +0.004). **Blink came back:** catches −26 (−47 to −5), −4.9%; alignment −0.034 (−0.071 to +0.004). Over all 48 pairs the gap is in how fast the brain learns: alignment is 0.10 lower in bars 500–1,500 (z about −3) and equal from bar 4,000. The open world, pillars and rooms show no such gap.

What was checked and is the same: the hidden part of the cycle and the phase of the mouse's steps in it, where the mouse respawns (distance and direction), and the brain itself (a Godot blink run's messages, played to the brain in the plain q loop, give the same weights to the last bit).

**Second follow-up, fixed before running it:** blink again, 128 fresh seeds spread out (1,007 to 1,896, every 7th, because neighbouring seeds may not give independent luck), 2,000 bars, where the gap was. Measures: mean alignment over bars 501–1,500, and catches in the run. The difference is real if either has |z| > 2.5 with the sign it had. If neither has, the first two were chance, and the pooled numbers are reported.

**Second follow-up result: chance.** Alignment over bars 501–1,500 is 0.506 in Godot and 0.474 in q (+0.032, z +1.5), and catches are 59.0 and 56.2 (+5%, z +1.2): no difference, and the other sign. Over all 176 pairs, catches in the first 2,000 bars differ by −1.5 ± 2.0 (z −0.75) and alignment by −0.006 ± 0.019.

*About seeds:* q's generator is linear, so one given draw (the first, say, which places the cat) moves by the same amount from each seed to the next. Whole streams of neighbouring seeds are uncorrelated (mean −0.01 over 2,000 seeds), so a result that rests on many draws isn't affected. It does mean that 16 seeds in a row are not 16 independent starting places.

**Third follow-up, fixed before running it:** the rooms estimate (+21% on 16 seeds, CI −1 to +15 catches) and pillars' (−6% over 48 pairs) are too wide to hold against D4's ±10%. Both worlds again, 10,000 bars, 96 fresh seeds (2,007 to 2,672, every 7th). D4's criterion is read from all pairs pooled: the 95% CI of the difference in catches includes 0 and the estimate is within ±10%.

**Third follow-up result** (paired differences in catches, Godot − q, all pairs pooled):

| World | Pairs | q / Godot | Difference | Meets D4's recommendation |
|---|---|---|---|---|
| Open | 16 | 1,110 / 1,101 | −0.8% (−79 to +54 catches) | yes |
| Rooms | 112 | 30.4 / 29.7 | −2.2% (−4.0 to +2.7) | yes |
| Pillars | 144 | 144 / 152 | +5.4% (−7.5 to +22.2) | yes |
| Blink | 48 | 539 / 514 | **−4.6% (−40 to −9)** | within ±10%, but the CI excludes 0 |

**Correction on blink.** The second follow-up was too narrow to settle it. It tested the first 2,000 bars, where the gap looked largest, and there it was chance. The 48 full-length pairs also differ after bar 2,000 (about −12 catches), which that test never looked at.

**Fourth follow-up, fixed before running it:** blink, 10,000 bars, the same 96 seeds as the third. These 96 pairs are read by themselves, because the earlier 48 are what raised the question: if their CI on catches includes 0, the earlier gap was chance; if it excludes 0 with the same sign, the gap is real, and G3.3 stays open until its cause is found.

**Fourth follow-up result: chance.** Catches 521.1 in Godot and 522.2 in q: −0.2% (−12.8 to +11.2 catches, z −0.2); alignment +0.001 (−0.021 to +0.024). No epoch differs by more than 1.4 standard errors. Pooled with the earlier 48 pairs: −1.7% (−18.9 to +1.1).

**G3's conclusion:** the same brain learns and hunts the same in both worlds. All four worlds meet D4's recommendation: every pooled interval for catches includes 0, and the estimates are −0.8% (open), −2.2% (rooms), +5.4% (pillars) and −1.7% (blink). With these samples a true difference of up to about 4% in blink, 7% in the open field, and 13 to 15% in rooms and pillars could still go unseen. The lesson from the two detours: 16 or even 48 pairs gave "significant" differences here that 96 fresh pairs didn't confirm.

### 10.5 G7: what the brain can do per second — design and predictions (2026-12-24, written before any run)

**Question.** The world doesn't wait. How fast can it go before the brain hunts worse, and why does it: old senses, late rewards, or simply fewer moves?

**Arms**, paired by seed (1–16), 300 s of world time each (15,000 ticks), the game's defaults (fine steps, organic mouse):
- *Open world:* lockstep (the control: no latency), then real time at speeds 1, 4, 8, 16, 32 and 64.
- *Pillars:* lockstep, 4, 16 and 64.
- *Bigger brains* (G7.3), open world: `--central-rows 6` and `9`, lockstep, 4, 16 and 64.

At most 6 runs at a time on this machine (8 cores), so that they don't slow each other; the load is recorded with each run. Script: `scripts/experiments/latency_experiment.sh`.

**Measures.** Ticks per move, share of ticks the cat stood still, ticks from seeing to moving, how late the reward comes, senses never seen. Alignment (of the moves made) and catches per minute of world time, over the last 150 s. **Information:** the mutual information between the slice the brain saw and the way it moved, in bits a move (corrected for the number of samples), times moves a second.

**Fewer moves or worse moves?** At speed S a brain that needs k ticks for a move has had 1/k of the lessons in the same world time. So each arm is also compared with the lockstep run of the same seed *at the same number of moves*. What is left after that is the cost of latency itself.

**A real effect:** the 95% CI of the paired difference from lockstep excludes 0, and the difference is at least 0.05 in alignment or 10% in catches.

**Predictions:**
1. *Ticks per move* stay below 1.1 up to speed 4, and reach 1.1–1.4 at speed 8, 1.5–2.5 at 16, 3–4.5 at 32 and 6–9 at 64 (a move takes about 1–2 ms with its messages; a tick at speed 16 lasts 1.25 ms).
2. *Aim barely suffers.* A picture a few ticks old is a few units old, and at 30 units that turns the direction to the mouse by a few degrees. At the same number of moves, alignment stays within 0.03 of lockstep at every speed up to 16, and within 0.10 at 64.
3. *Catches fall with the moves.* A cat that moves every k-th tick runs at 1/k of its speed, so catches a minute fall at least in proportion to 1/k. They are 10% below lockstep at about speed 8, which is where hunting starts to degrade.
4. *Late rewards cost nothing measurable,* because they are applied to the routes of the move they judge (part of prediction 2: no real effect at the same number of moves up to speed 16).
5. *Pillars:* the same order, with wider intervals; the loss of catches at 16 and 64 is at least as large as in the open world.
6. *Bigger brains* reach the same ticks per move at a speed about 1.6 times (6 rows) and 2.2 times (9 rows) lower.
7. *Information:* about 1.2–1.8 of the 3 bits a move could carry, for the default brain in lockstep; less at 9 rows, which aims worse. Bits per second of world time rise with nothing but moves per tick, so they are flat up to speed 4. Per second of real time they level off once the brain is always busy, at roughly 500–1,000 moves a second.

### 10.6 G7: results (2026-12-25)

In [LATENCY_RESULTS.md](../../researchNotes/LATENCY_RESULTS.md), prediction by prediction. The default brain keeps up to about speed 8. Aim doesn't suffer from delay up to speed 16. Catches halve at 16, most likely because a cat that misses a fifth of its moves is slower than a frightened mouse. A loss of 6 to 10% in catches at speeds 1 to 8 is just below the size fixed as real, and its cause is open.

**The default speed of command-line runs is 4** (G2.6): the fastest at which all three brain sizes still answered nearly every tick (1.01 to 1.04 ticks a move). 20,000 bars take 8.3 minutes. The game itself starts at 1, for watching. Runs that have nothing to wait for (lockstep, scripted cats) go as fast as they can. `run_trials.sh` runs 3/8 of the machine's threads at once in real time (6 here, as in the experiment), and all of them otherwise.

## 11. Progress Log

### 2026-11-03 — first version (KX Dashboards with Vega)
- From the user's review of the dashboards: too simplistic, everything a dot, no inputs or outputs, not pleasing to look at. Two root causes found: the simulation publishes very little, and everything is drawn with one scatter-chart widget.
- The user chose Dashboards with its Vega component after a spike, a purpose-built web page as the fallback; dark theme, recording, retiring the old views at parity, first release = world, activity, inputs and outputs. Nothing built.

### 2026-12-13 — rewritten: the world in Godot, the brain in q
- The user dropped KX Dashboards ("not built to support" this) for a 2D game in Godot (4.7.2 installed), and set the boundary: Godot owns the world, q is only the brain, meeting through inputs and outputs, so the split between the stacks is the split between the physical and the mental.
- Plan rewritten from scratch: the split (§1), the interface (§2), what moves (§3), lockstep and determinism (§4), the viewer (§5, the screen and brain-state schema carried over from the first version), tasks G0–G6 with a parity gate (G3) before anything is retired, open decisions D1–D7.
- Nothing built.

### 2026-12-13 — time resolution and latency added
- The user asked whether the brain can react fast enough to each input in real time, which depends on the machine. Added §4.1: lockstep makes latency irrelevant to results; real time gives the brain a budget per bar; reaction time is proposed as a world setting with stalls logged instead of missed moves (D8), so results never depend on the machine. G0.2 and G4.5 now measure compute and round-trip latency (median, 99th percentile, maximum), headroom, and how they grow with brain size, recorded with the machine. Reference: ≈1.2 ms per bar on this machine (P.7, 2026-10-29), to be measured again.

### 2026-12-13 — the world doesn't wait (D8 answered)
- The user: the world keeps happening; if there's no output, the cat does nothing; latency becomes a measurement of the system's limits "in a time per information perspective".
- Rewrote §4 (two clocks: world ticks, brain bars; newest snapshot; no output, no movement; rewards tagged by bar), §4.1 (the timing measures), new §4.2 (world and sense tapes, so real-time runs replay exactly). Lockstep kept only as the baseline (`--lockstep`) for the parity gate and the latency control arm. New phase G7 (speed sweep, time per information, a second machine); new decision D9 (which timers run on world time); D6 reworded to the world's tick.

### 2026-12-13 — started; decisions D1, D2, D6, D7, D9 answered
- The user committed the plan and asked to start, on a branch: `godot-world` created, the plan moved to `plans/inProgress/`.
- Answers: D1 (b), the brain derives its rewards from its senses (my recommendation was (a)); D2 WebSocket + JSON; D6 one tick per today's bar; D7 `godot/`, GDScript; D9 as recommended.
- D9 moves the satiety store to the body (the world), sending its level as a sense. D1 (b) changes the structure: G0.1 now includes the reward analysis (sense-derived candidates for each world-truth rule), new decision D10 picks the candidates, and new task G1.4 builds and measures the brain-derived reward in q's internal world before the port, so the parity gate (G3) compares worlds with the same brain rules. Fixed seeds in G3/D4 changed to "fresh at the time" (49–64 were used by Phase D).

### 2026-12-13 — bug found and fixed during G0.1: catch bars' direction reward
- Reading the bar loop for the interface inventory: on a catch bar the mouse respawns (bar_loop.q, catch block) before the direction reward is computed, so the catching move was judged against the respawned mouse, in a random direction. Catches are ≈ 0.13 per bar, so about one direct reward in eight was a random reward or punishment (the PG update had the same fault). Shown with the greedy policy (seed 5, 400 bars): 22 of 400 straight-at-the-mouse moves counted as "away" before, 0 after.
- Fixed (CLAUDE.md: fix bugs when found): the reward now uses `targetPos`, the mouse the move was aimed at. Test added to `test_weights.q` (greedy: every move counts as towards, catch bars included). With direct rewards off (`--meta-only`, seed 42, 2000 bars) weights and log are byte-identical before and after; the three golden digests changed and were updated. All tests pass.
- Affected results: every arm with direct rewards in the revival, obstacles and catch-rate plans and OBSTACLES_RESULTS (a note added to each results section, and to CLAUDE.md's status). Not re-measured: arms were always compared under the same bug, but absolute numbers may move.

### 2026-12-13 — G0.1 written; main merged; plan/CLAUDE.md conflicts flagged
- G0.1 note written (`researchNotes/BRAIN_WORLD_INTERFACE.md`). Main finding: today's direction reward can be recovered exactly from two senses (distance to what is seen just before and after a move, and how far the body moved) by the law of cosines (candidate R-B), which keeps re-learning working; the no-new-sense candidates either build the answer into the reward (R-A, breaks re-learning) or can't tell towards from away (R-D); consumption only (R-C) is the known −49.5%. FLEE needs the world to change (§3.5). Waiting on D10.
- Merged main (fast-forward to `11dcf2e`, CLAUDE.md's "What to do" with the new rule to flag plan/CLAUDE.md conflicts). Tests pass. CLAUDE.md docs layout, README and PROJECT_STRUCTURE updated for the plan's move to `inProgress/` and the new note.
- Checked the plan against CLAUDE.md as the new rule asks. Conflict found and flagged to the user, work stopped: CLAUDE.md says a user-stated design principle goes into the default first and is then measured against the old behaviour, but this plan holds two of the user's principles (the world/brain split; the world never waits) behind opt-in modes (`--world-port`, the internal world as default) until the parity gate G3, and G3.3 keeps the old default if parity fails.

### 2026-12-13 — conflict resolved: the Godot world is the default as soon as it runs
- The user chose (b): following CLAUDE.md, the Godot world becomes the default when it runs (G2.1 for the open world), the internal q world becomes the baseline `--internal-world`, and G3 measures parity rather than gating the switch. Edited the top of the plan, G1.3, G2.1, G3, §7 and §8.
- The user also made this plan an exception to the catch-rate-first rule ("not really touching the essence of the functionality of the brain, just how its activity is influenced and interpreted").
- Still waiting on D10 (the brain-derived rewards).

### 2026-12-13 — rewards taken out of this plan
- The user: this plan must not touch rewards; Godot reports only what the brain already uses; every reward change belongs to CREDIT_TRACE_PLAN.md. The user's reward idea (dR/dt = −dS/dt + g(S): the meta-brain spiking on closing in and being close, eating the big reward) and the sense-derived reward analysis were added to that plan on main (§2a, C.8–C.10, decisions 7–10; commit `fedfee3`, pushed) and merged here.
- Here: D1 settled as "rules unchanged, the world reports the values they read" (`judged`, `goal` in §2); G1.4 and D10 removed; the parity measure compares worlds with today's rules; a risk entry on reward timing in real time. The interface note's reward section replaced by a pointer.

### 2026-12-13 — G0.1 and G0.2 done
- G0.1 ticked: the interface note's 24 inventory rows each have a field in schema v1.
- G0.2: the Godot project (`godot/`, a headless spike world), a stand-in q brain (`q/programs/godot/spike_brain.q`), `scripts/godot/spike.sh`, and `--timing-log` in the simulator (per-bar compute time; reads the clock only, test in `test_weights.q`, golden unchanged). Results in §10.1: message time ≈ 0.5 ms; brain 1–2 ms median at depths 3–9; Phase D's recompute every 100 bars (22–55 ms) is the only thing that misses a 25 ms tick. Two design fixes from the spike: the world's frame sleep, and the brain asking for senses instead of the world pushing them (§4).
- Next: G0.3 (the mock-up), or G1.1 (split the bar loop into brain and world parts in q).

### 2026-12-13 — the user: it must be a live game
- The user checked that the G0.3 mock-up isn't the design for a replay viewer: the plan's system is a live game. You open the Godot project and start and stop the sim; world and brain exchange live activity; the cat and the mouse are sprites; a person can disengage the brain and drive the cat with the arrow keys; and a testing mode runs the whole system for a set time, as the same game.
- Added to §0 as hard constraints (live game, take-over, the same game as the test). New task G2.7, the game shell, built with G2.1 so the open world is playable live from the start of G2. The keyboard for the cat moved into the first release (§5.1). New decision D11 (the brain while a person has the cat). G0.3 is noted as a still for agreeing the layout only.

### 2026-12-13 — G0.3 done: the user's comments on the mock-up
- The user: the design "looks pretty good"; the game itself should take more of the screen; there should be a way to toggle focus on the game and drop some of the data; the brain drawing and the filmstrip look readable, "but it's hard to tell without a visual live run".
- Done in the mock-up: the full view gives the world the whole left column (field 560 → 700 pixels), with brain and senses scaled beside it and the numbers as one row of tiles; a focus view (key F; `--view focus`) with the field at about 900 pixels, the cat's card and the move at a glance; sprites scale with the field; the header shows the live controls (stop, pause, step, bar, speed, K, F) instead of replay controls. Recorded in §5.1.
- Readability of the brain drawing and filmstrip moves to G4.3's acceptance: the user judges it on a live run.
- G0.3 ticked. Next: G1.1 (split the bar loop into brain and world parts in q).
- D11 answered: (a) and (b) both, as the setting `--takeover paused|watching` (default watching); (c) split off as `IMITATION_PLAN.md` (branch `imitation`) at the user's request.

### 2026-12-13 — G1.1 done: the bar split into a world side and a brain side
- `q/programs/cat_mouse/world_side.q`: `worldTick[bar]` (re-learning body, satiety decay, layouts, the mouse, the dog, vision, touch) returns a `senses` message; `worldApply[bar;move]` (scripted controllers, legs, the move, walls, catch and respawn, the dog, the measurements) sends the brain `ate`, `bitten` and `judged`. `q/programs/cat_mouse/brain_side.q`: `brainBar[bar;senses]` (inputs, propagation, strategic, reward brain, decay, history, action) returns a `move`; `brainOnAte`, `brainOnBitten`, `brainOnJudged` apply the catch boost, the inverse boost, the dog-approach punishment and the direct reward. `bar_loop.q` is now the glue: it passes the messages and writes the logs. Reward rules unchanged.
- **Schema change (BRAIN_WORLD_INTERFACE.md §2, §3):** `ate`, `bitten` and `judged` are messages of their own, sent the moment each happens, instead of fields of the next `senses`. The reward rules draw random numbers and so do the respawns, interleaved; sending the events in order keeps the internal world byte-identical to the single loop. `judged` gained `dot` (the unnormalised move, for the `--raw-dot-reward` baseline).
- Small changes on the way: the brain's adaptive threshold now starts from the first `senses` distance (it read the world's starting distance, the same number); `movHist` removed (written, never read); with `--log-state` the last-seen record is the input column (the same as the slice except in re-learning worlds with rotated eyes); the efference copy is set when the world reports the move (as before: when the body moved).
- **Checks:** all tests pass; golden digest unchanged; byte-identical outputs (weights, simulation, world, depth, relearn and state logs, summaries, and the printed output) on 22 configurations covering the default, every obstacle world, blink, see-through, layout redraws, the dog, several and evasive mice, all five scripted policies, a re-learning schedule through every world, single brain, PG with RPE, raw dot, efference with random ties, two timescales with top meta entry, the legacy flags with no touch, meta-only with ablation, 9 central rows and no learning. A mutation (the brain reading the cat's position) fails `test_split.q`. Speed: 4000 bars in 5.46 s against 5.81 s before (functions instead of top-level code).
- Next: G1.2 (the sense tape) or, if the user prefers to see something live sooner, the game shell (G2.7) with the open world (G2.1).


### 2026-12-24 — one branch per plan
- At the user's request every unfinished plan now has its own branch with that one plan in `plans/current/`; `main` keeps only `plans/completed/`. This plan moved from `plans/inProgress/` to `plans/current/`, the G0.3 and G1.1 work was committed, and `main` was merged in. No code changed in the merge apart from a comment in `config.q`. Next is unchanged: G1.2, or G2.7 with G2.1.

### 2026-12-24 — G1.2 and G1.3 done: q runs as a brain alone
- Picked up from the 2026-12-13 session in the plan's order.
- **Separate random streams (new default).** World and brain shared one stream, so a brain without its world would have drawn different numbers. Each now has its own (`q/modules/brain/rng.q`), as §3 and §4 expected; the golden digest changed for this, now rather than at G2.1. `--shared-rng` restores the old stream: with it, every output file on 24 configurations (247 files) is byte-identical to the code before, and the three older golden digests still hold. Hunting is unchanged: seeds 1–16, 6,000 bars, from bar 3,001: alignment 0.865 against 0.863 (difference +0.002, 95% CI −0.026 to +0.030), catches per bar 0.117 in both.
- **G1.2:** `--record-senses FILE` and `--senses-from FILE`. The tape is the wire's own JSON, one message a line, floats exact. State and outputs split by side (`world_state.q`, `brain_outputs.q`), so a replay loads no world code; world flags abort in a run without the internal world. The brain has its own per-bar log (`brain_log.csv`).
- **G1.3:** `--external-world --port N`. Without `--bars` the run lasts until the world stops it, so per-bar records grow instead of being sized up front. The port accepts only the world, from this machine only. A world that vanishes without a stop: the brain saves what it learned and exits 1.
- **Late events:** in real time a move can be judged bars after it was made. Events now credit the routes, action, visibility and goal of the bar they name (100 bars back at most). On time, this is exactly the old behaviour (the byte-identity check above was repeated after it).
- **Found:** the brain is about 5× slower per bar in real time than in batch runs, from the CPU's power saving (§10.2).
- **Fixed on the way:** `scripts/model/probe/` (the reward ledger) had been broken by G1.1, and before that missed Phase D's per-row reward functions. It now wraps the functions instead of patching source lines; a probed run equals the plain run, and the ledger's terms add up to the weight change (within 3e-14), with today's defaults and the legacy rules. `make_probe.sh` is gone.
- **Noticed, not changed:** with `--punish-calls legacy` in a run under 2,000 bars, the punishment is zero calls (the epoch share is 0/0). Only the legacy baseline is affected, and its golden digest reproduces that behaviour.
- **Tests:** `test_weights.q` split into four files and `run_all.sh` runs files in parallel: 27 s down to 11 s, every old check kept. New: `test_wire.q`, `test_tape.q`, `test_socket.q`.
- Next: G2.1 with G2.7.

### 2026-12-24 — G2.1 and G2.7: the live game runs
- `godot/game/`: `geometry.gd` and `world.gd` (the open world, 64-bit floats, every constant a setting), `settings.gd` (all settings with their defaults, on the command line or in the start panel), `sim.gd` (the run: clock, brain process, controllers, take-over, logs), `game.gd` / `game.tscn` (the start panel, keys, headless exit codes), `hud.gd` and `field_view.gd` (the screen). The project opens on the game; the G0.2 spike is started by `scripts/godot/spike.sh`.
- **The simulation has a thread of its own,** so drawing never delays the world or a move, and a windowed and a headless run go through the same code.
- **Start launches the brain** on a free port and connects; Stop, Esc and closing the window end the run, and the brain saves its weights first. A brain that can't start, refuses a flag, or dies mid-run is reported on screen with its own words, and headless in the exit status.
- **Taking the cat (K):** the arrow keys or WASD steer. *Watching:* a new message `learning` (on or off) tells the brain to go on sensing and thinking without changing its weights; its move is the ghost arrow. *Paused:* it hears nothing until it gets the cat back. `moves.csv` names who made every move.
- **Bug found and fixed (from G1.1): the brain's moves crossed the wire in q's internal direction numbers,** not in the angle order the interface note promises. The q world read them back the same way, so nothing showed until Godot followed the note: the cat learned nothing there (7, 5, 21 and 40 catches in 3,000 ticks, seeds 1–4). After the fix: 290, 285, 314 and 321 in lockstep, against 315, 297, 254 and 264 in the q world. That is a sanity check on four seeds, not the parity measurement (G3). No earlier result is affected: the internal world's 247 output files on 24 configurations stay byte-identical. Test in `test_socket.q`.
- **Fixed after looking at the real window:** the start panel was blank (its wrapping text had no width, so the panel grew far beyond the screen); trails lost the step that crosses an edge; `run.json` could hold stray memory after the CPU governor's name.
- Real time, seed 1, untrained: speed 4, 85 catches in 1,200 ticks (cat idle 2% of ticks); speed 16, 301 in 3,000 (6%); speed 48, 268 in 3,000 (19%). One seed each: G7 measures this properly.
- A brain that no world connects to gives up after `--connect-timeout-s` (default 120), so a crashed game leaves none behind.
- **Tests:** `scripts/godot/run_tests.sh`: 70 checks of the world's rules, and 20 on running games with real brains (take-over both ways, pause and step, every way a run can end). `godot/tests/play_window.gd` plays the game in a real window with key events and saves pictures. q suite: all pass.
- Godot is now 4.8 on this machine (D7 said 4.7); nothing needed changing.
- Not done yet: G2.1's switch of the default and G2.7's "writes the logs of G2.6". Next: G2.6 for the open world.

### 2026-12-24 — the mouse moves organically (the user's request)
- The user, on the live game: "the mouse doesn't really move very organically"; use the method from the first version of the project (github.com/Oiubrab/byinheritance, `KinematicBody2D.gd`). Ported as `godot/game/mouse_gait.gd`, now the game's default. The mouse always runs forward along its heading: turns of random strength and length that ease in and out along a bell curve, a slow sway underneath, and a speed of 20 / distance to the cat (units a tick, at most 4), so it bolts when the cat is close. It doesn't steer away from the cat.
- The constants are the old game's, at its rate (6 frames a tick) and with 10 of its pixels to one of our units; each is a setting. One difference: the old code took a turn's place on its curve from a shared counter, so most turns began part-way along with a jerk; here each starts at its beginning.
- **`--mouse-moves jumps` restores the random steps** (2 units every 10 ticks). The q internal world keeps them: it is the baseline, and every earlier result was measured with them. **G3's parity runs must use `--mouse-moves jumps`**, so that they compare worlds and not mice; the same holds for G2.6's comparison of scripted policies. Rewards unchanged (D1).
- **Can the brain still learn to hunt it? Yes.** Lockstep, seeds 1–16, 6,000 ticks, measured from tick 3,001, organic against jumps: alignment 0.874 against 0.854 (difference +0.020, 95% CI −0.020 to +0.060), seeds at 0.7 or more 16/16 against 15/16, catches per 1,000 ticks 103.7 against 116.2 (−12.5, CI −22.3 to −2.6). So it aims as well and catches about 11% fewer. A scripted greedy cat goes from 145.6 to 135.9.
- Also: the mouse's trail starts afresh after a catch (it drew a line to the next mouse), and the drawn mouse turns smoothly.
- Tests: 14 more in `run_tests.gd`; the ported q rules are now tested with `jumps`.

### 2026-12-24 — G2.8 done: fine steps
- The user: the cat's movement is "very robotic", with "large jagged lines"; decrease the step, and perhaps add directions. Measured, designed and predicted in §10.3 before any run; the user approved the stretched windows as a change of time axis, not of rewards (D12).
- **World:** settings in seconds (`cat-speed`, `mouse-every-s`, `mouse-nerve`, `satiety-tau-s` and so on), with `tick-rate` (now 50) setting the grain; `even-steps` makes diagonals as long as straight moves. `--tick-rate 10 --even-steps false` gives the world as it was, tick for tick over the 300 ticks checked at its start, middle and end.
- **Brain:** `--time-stretch F` (default 1, set by the game from the tick rate). At 1, all 247 output files on 24 configurations are byte-identical. A brain saved at one stretch loads at another, with an empty history.
- **Screen:** the cat's arrow and body follow its course over the last 0.2 s, because single moves now flicker by; averages are worked out ten times a second.
- **For parity (G3)** use `--tick-rate 10 --even-steps false --mouse-moves jumps`.
- Open for the user: even diagonals made the cat slower on average; `--cat-speed 60` would give back its old average pace. D13 (16 directions).

### 2026-12-24 — the brain view (G4.1, G4.3, G4.4 for the open world)
- The user asked for it now: "a matrix that represents the brain, and then input vector and an output vector … a whole bunch of colors or something really cool", for whichever brain is picked from a drop-down of the active ones, live while the brain plays. It was planned as G4.3; it is brought forward, ahead of G2.6.
- **In the game:** B, or the header button, opens it beside the field. The drop-down lists the brains the run has (sight, touch, central, reward; two with `--single-brain`) and all of them together. Each is a matrix with its input vector above and its output vector below, one hue a brain, with the wires between brains. M is slow motion: one bar's thought, step by step, each unit travelling from cell to cell. Pointing at a cell reads it out; clicking a brain opens it. Below: what the last moves taught it, and two minutes of catch rate, alignment and satiety.
- **The brain is very sparse** (about one or two units of energy at a time), so a plain picture of the cells would be nearly black. Each cell's colour is therefore how often it has been lit in the last moments, and the units themselves are white sparks on top.
- **The stream** (`.watch`, messages `watch` and `state`, BRAIN_WORLD_INTERFACE.md §2) only copies. Watched and unwatched runs give identical weights and logs, and with nobody watching the 247 output files on 24 configurations are byte-identical to the reference.
- **Its cost in real time** (seed 6, two 7-second runs each, share of ticks the cat stood still): speed 1, 0.3–0.9% hidden and 0.3% shown; speed 4, 3.1–3.4% hidden and 1.6–2.0% shown. So watching doesn't slow the brain measurably. (G4.5 asks for these numbers; its on-screen timing check is still to do.)
- Not drawn in the brain view yet: whiskers against walls (no walls yet) and one cell's synapses on a click (G5.1).
- Tests: 6 in `run_sim_tests.gd` (nothing sent unless watched, the drop-down, the energy drawn equals the energy sent, it stops when closed); `play_window.gd` opens it and plays slow motion.

### 2026-12-24 — harder worlds on screen, the camera, and what the brain has learned (G4.2, G4.4, G4.5, G5.1)

- **The harder worlds are drawn** (G4.2): walls, sight cut off at them, whiskers and the way that was barred, the dog, several mice, a hidden mouse as a ghost with a "?" where it was last seen, a red ring for a bite. The start panel offers walls, a hiding mouse, more mice, mice that run, and a dog. **Camera:** the wheel zooms, dragging looks around, C follows the cat; the field wraps, so following it never jumps (`field_camera.gd`).
- **Charts** (G4.5): seconds with the mouse hidden are shaded, and catches, bites, blocked moves and changes of the world are marked. The timing list gained ticks for each move and the share of moments the brain never saw. **Test** `what_is_drawn`: on a `rooms` run with a blinking mouse, a dog and two mice, every tick looked at is drawn as the logs have it, and the figures on screen are those of `timing.csv`.
- **What it has learned** (G5.1): the brain sends its route map once a second while watched. R switches the cells between what they do now, what they have learned (how settled each cell is, and its routes) and what learning changed in the last 30 s. The change is shown against the typical cell of the same brain, because decay lowers every weight all the time and coloured everything alike. A click on a cell opens its 64 synapses; a double click opens its brain. **Accept:** the last map equals the old viewer's formula on the saved weights (sharpness within 0.0001, same dominant routes).
- **Bug found and fixed:** with several mice, the trail on screen jumped from one to the other whenever the cat changed its target, and the mouse glided from the wrong place for one tick. Each mouse now has a trail of its own; the logs were never affected.

### 2026-12-24 — recording, replay with a timeline, two runs side by side (G5.2, G5.3); the golden test on a tape

- **Recording** (`--record-brain`, or the start panel): the brain's own messages go to `brain_frames.jsonl`, each with the tick it came in (about 4 KB a move; `--record-span A:B` seconds and `--record-every K` moves limit it). The brain learns the same, as it does when it is watched.
- **Replay** has a timeline: click or drag to go anywhere, ← → a second (shift: ten), and buttons or P and N for the catch, hidden mouse, blocked cat, bite, world switch or change of driver before and after. Going back starts the world again and runs it to that place without drawing, so it is exact by construction. **Accept:** seven jumps in a muddled order show the same positions, trails, charts and averages as a straight run-through, and exactly the recorded message of that move. After a run, "Watch it again" plays it.
- **Compare** (`--replay A --compare B`): fields, numbers and timelines side by side, always at the same tick.
- **Bug found and fixed:** a replay without `--out-dir` opened its logs in the folder of the run it was playing, and would have written over it. It now writes nothing unless told where.
- **Golden test (G2.1):** the default brain's digest is now also taken from a recorded sense tape (`q/tests/fixtures/golden_seed42.tape`, 88 KB): the same MD5 as the live q world, with no world at all. The revival plan's §2 has the principle as point 12.

### 2026-12-24 — the brain in both worlds (G3), and reports in one unit

- **G3:** the open world gives the same learning in both worlds. In pillars and blink the first 16 seeds showed fewer catches in Godot. Pillars was chance on fresh seeds. Blink came back; 128 more seeds showed no gap in the first 2,000 bars, but that doesn't cover the rest of the run, so a full-length test follows (§10.4). On the way, a Godot run's messages were played to the brain in the plain q loop: the same weights to the last bit, so the connection changes nothing. Rooms and pillars, on 96 more seeds, meet D4's recommendation.
- **Bug found and fixed:** `world_report.q`, `compare.q` and `target_report.q` counted the game's ticks as bars, so a run with fine steps (5 ticks a bar) showed a fifth of its catches per 1,000 bars, and "1–5 bars after losing sight" meant 0.1 s instead of 0.5 s. They now read the ticks per bar from the run (`.arm.stretch`). Runs at 10 ticks a second, and so all of G3, were never affected. Test: `test_godot_run.q`.
- **Bug found and fixed (a test):** "the cat went after both mice in turn" rested on an untrained brain's luck in real time. It now has a run of its own with a scripted cat (`two_mice`).
- `world_experiment.sh` and `relearn_experiment.sh` run on the Godot world unchanged, and take flags for every run (`ALL="--internal-world"`, `ALL="--speed 4"`).

### 2026-12-24 — design pass (G6.3) and documents (G6.2), first part

- **Palette measured** instead of judged by eye. Two brains' colours failed: touch (lilac) and sight (blue) were almost the same for red-blind eyes (OKLab ΔE 2.8, where 8 is the aim) and close even with full colour vision (11.4, floor 15). So did the green of a catch and the red of a bite (2.2 for green-blind eyes). Each now keeps its hue but differs in lightness as well: the worst pair of the five identity colours is 12, green against red is 21, and all are readable as small text.
- **On-screen key** (H, or the Key button; `key.gd`, setting `--key`): what every mark in the field means and what every key does.
- README, PROJECT_STRUCTURE, the header of `cat_mouse.q`, the experiments guide and the obstacles plan's I.5 are up to date with the Godot world as the default.
- Both checked in pictures of a running game in `rooms` with a dog, two mice and a hiding mouse.
- **Bug found and fixed:** with many games at once, two could be given the same port: the game looked for a free one, let go of it, and told the brain, and in between another process could take it (one run of 80 in the first latency batch failed like this). Now the brain takes a free port itself, in one step (`--port 0`), and the game reads which one from its log. Test: six games started together (`many_at_once`).
- **Bug found and fixed:** seed 0 ended the run with q's bare `domain` error, because its generator has no seed 0. Both the game and q now refuse it and say why, and neither picks it by itself.

### 2026-12-25 — how fast the world can go (G7), and the default speed (G2.6)

- **G7.2, G7.3:** 19 arms of 16 runs; results in LATENCY_RESULTS.md and §10.6. Three of seven predictions failed in part, and the note says which.
- The first batch stopped after five arms on the port bug and was run again from the start with the fix.
- **G2.6 finished:** default speed and number of parallel runs, both chosen from G7's numbers. Tests: `test_godot_run.q`.
- **G4.5 finished:** idle share at normal speed measured in a real window for 50 s, brain view on and off.
- **G3 finished:** the hiding mouse on 96 fresh full-length pairs shows no difference, so the earlier gap was chance (§10.4).

### 2026-12-25 — the dog hunts, and bites are seen (G2.10)

- The user saw that nothing seemed to happen when the dog caught the cat. The bite did reach the brain, but on screen it was only a fading ring, and the dog never chased anything. Now it hunts, and the bite is drawn.
- **A chasing dog must bite a cat that stands still;** until now a bite was only looked for along the cat's own move. The brain is told with its latest move's number.
- **Smoke check,** not a measurement (4 real-time runs of each, about 400 s of world time): 85–95 bites with the hunting dog, 17–35 with the old one.
- **Finished runs replay as they were:** a run without the new settings gets the old dog. A 20,468-tick run with pillars and a dog from before the change replays identically.
- Tests: `run_worlds_tests.gd` (113), `run_sim_tests.gd` (`hunted`; 62), `run_tests.gd` (95); all q tests pass.

### 2026-12-25 — the q world and the dashboards removed (G6.1); the plan closes

- **The user's answers:** delete the dashboards, remove the q world, move 16 directions to the vision plan, no second machine. And on the brain drawing: "what we have here right now is looking really good … I can visually interpret this very well" (G4.3).
- **Removed:** `dashboards/`, `q/modules/viz/`, `q/programs/viz/`, the q world (`q/modules/world/`, its half of `q/programs/cat_mouse/`, `rng.q`), its tests, the parity experiments, and the two programs that made the mock-up's frame. The re-learning schedule's parsing and metrics stayed, in `q/modules/analysis/relearn.q`. Old flags stop the run and name the replacement.
- **The brain is unchanged:** 20 configurations (flags × recorded senses) gave 158 output files, byte-identical before and after. The default's golden digest is the same.
- **The brain's tests run on recorded senses** (`q/tests/fixtures/`: open field, walls and a dog, switching worlds), recorded in the q world before it went. One check had to change: on a recording, output wiring can't affect learning, only the moves sent, so that is what is tested (`test_socket.q`).
- **What this costs:** results from before 2026-12-24 can be repeated only from commit `be8e563`. The fast setting takes 35 s for 20,000 moves; the q world took about 20 to 28.
- **Two bugs found and fixed:** the reward-ledger probe (`scripts/model/probe/`) had been broken since G4.1, because it never loaded `watch.q`; it now runs on a sense tape and matches the repaired old one exactly. `policy_alpha.q` ended in a length error.
- **Spun off:** more than three levels in a cell (`LEVELS_PLAN.md`, branch `levels`); telling a mouse from a dog by their shapes, and what a bite does to the reward brain (`VISION_PLAN.md`, branch `vision`).

### 2026-12-25 — after the close: the cat that stood still, and walls that hurt

- **The user, watching a run:** "when the cat can't see the mouse … the cat just sits there". In that run it pushed in 97% of the moments it saw the mouse and 36% of those it didn't. Two causes, both older than the game:
  1. **About 70% of the reward brain's energy was thrown away** (52–84% over 8 brains). It runs two cycles for each step of the central brain, every cycle clears its outputs, and only the second's were read. A unit going straight down leaves on a first cycle. So it has been since the first q version; the Fortran original also ran the two cycles back to back.
  2. **Three of its five outputs had no way in.** They enter rows 1–5, laid out for the 6-row brain; the central brain has 3 rows. (Known, and noted in OBSTACLES_RESULTS.md §4, but not fixed.) A short brain now shares its rows out.
- **The user, on walls:** "there's some reward system that's clearly backwards … Moving into the wall should be … like a punishment, a pain element." No rule rewarded walls while the mouse was hidden, but nothing punished them either, every used route gains a little, and the blocked whisker lights the input above that same direction: a push trained the next push. With the mouse in sight, a blocked move towards it was even rewarded. Now a move that a wall stopped is punished like a wrong one and never rewarded (`--wall-punish`; the world says so in `judged.blocked`). It is the default. This is a reward change, asked for by the user after D1 and after this plan closed; it was V.P2 in the vision plan.
- **Predicted before the runs:** hidden moments without a push below 10%; blocked moves down by at least a quarter in pillars and rooms, and more catches there; open-field aim within 0.05. **All held.**
- **Measured** (lockstep, the old q world's grain, 10,000 bars, 16 fresh seeds 401–416, paired; 95% CI of the difference in brackets):

| World | Measure | Before | Energy only | Energy and walls |
|---|---|---|---|---|
| Pillars | catches | 139 | 227 [−5, +191] | **601 [+383, +537]** |
| | pushes while the mouse is hidden | 54% | 99% | 98% [+36, +52] |
| | body still while hidden | 89% | 77% | 15% [−80, −66] |
| | moves blocked | 55% | 58% | 8% [−56, −38] |
| | aim, second half, mouse in sight | 0.74 | 0.70 | 0.80 [+0.005, +0.098] |
| Rooms | catches | 31 | 29 [−14, +9] | **60 [+17, +41]** |
| | body still while hidden | 86% | 79% | 52% [−38, −29] |
| | moves blocked | 76% | 76% | 49% [−33, −21] |
| | aim, second half, mouse in sight | 0.45 | 0.38 | 0.24 [−0.28, −0.12] |
| Open field | catches | 1,070 | 1,100 [−27, +84] | the same |
| | aim, second half | 0.864 | 0.842 [−0.044, −0.000] | the same |

- **The energy alone isn't what catches mice:** it makes the cat move, mostly into the next wall. The pain makes it leave. In rooms half its moves are still blocked and its aim is worse than before; why hasn't been looked into.
- **At the game's own fine steps** (pillars, 200 s, 16 other seeds, 417–432): catches 31 → 53 [+14, +29], body still while hidden 82% → 11%, moves blocked 42% → 8%.
- **Results from before this** that involve the reward brain or walls (ablation, entry points, everything in OBSTACLES_RESULTS.md with walls or blink) were measured with a reward brain that was mostly unheard. They need measuring again before anyone builds on them.
- Checks: with the reward brain ablated and `--wall-punish 0` the new code is byte-identical to the old (four recordings × three brains). New test `test_reward_energy.q`; all nine golden digests changed.

### 2026-12-26 — the line drawn: where the open ends went

- **The user, watching the fixed cat:** at a wall it turns away from the mouse, and at a corner it gets stuck. Both are real (16 cats): near a wall about three directions tie, and a tie goes to the lowest slot number; at a corner the reward brain and touch push it to and fro. Three remedies were tried in a scratch copy and none adopted. Numbers in `VISION_PLAN.md` §8.3 (branch `vision`).
- **Nothing is left open in this plan.** What came out of it went to:
  - `CREDIT_TRACE_PLAN.md` (branch `credit-trace`): how the brains' votes are settled, and that the reward brain's energy now shares most rewards.
  - `REMEASURE_PLAN.md` (branch `remeasure`, new): everything measured while the reward brain was mostly unheard and walls cost nothing; why rooms are still hard; the to and fro at corners; the speed limit of G7.
  - `VISION_PLAN.md`: telling a mouse from a dog, whether touch should forget by the clock, 16 directions.
- **The raw runs of 2026-12-25** (seeds 401–448) were kept in a temporary folder and are gone; the tables above and in the vision plan are what is left. The settings and seeds are given, so they can be run again.
- **Offered to the user and not taken up,** so in no plan: the older bash scripts turned into zsh; the game's objects as scenes that can be edited in the Godot editor; the two entries in the editor's Debugger tab.
