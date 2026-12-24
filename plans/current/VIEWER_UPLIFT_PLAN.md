# Plan: the world in Godot, the brain in q (viewer uplift)

**Status (2026-12-24):** in progress, on branch `godot-world`. The world moves into a 2D game built in Godot; the q process becomes only a brain that meets the world through senses and moves; the viewer is that game; rewards don't change (D1). The Godot world becomes the default as soon as it runs. Decisions D1, D2, D6–D9 answered (§9); D3–D5 before G3. G0 and G1 are done: q runs as a brain alone, from a sense tape or over a WebSocket. The open world is live and playable (G2.1 and G2.7, each done but for what waits on G2.6's logs). Next: G2.6 for the open world (logs in today's formats, run scripts), which makes the Godot world the default.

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
- [~] **G2.1** *(2026-12-24: the world, its settings and its tests run; making it the default waits for G2.6's logs, which the analysis programs and run scripts read.)* Open world: wrapped field, the cat's body, the mouse's random step, catch test, respawn ring, seeded RNG, settings for every constant. Godot tests for geometry (ported from `test_geometry.q`). **When it runs, the Godot world becomes the default** for the open world (decision of 2026-12-13): `cat_mouse.q` and the run scripts start Godot, the internal q world becomes the baseline `--internal-world`, the golden test moves to a sense tape, and the revival plan's §2 records the principle. The obstacle worlds follow as each of G2.2–G2.5 runs.
- [ ] **G2.2** Obstacle worlds: walls and layouts (`pillars wall rooms random`), line of sight, see-through, whiskers, blocked moves, clear spawns, layout redraws. Godot tests ported from `test_world.q`.
- [ ] **G2.3** Blink and hidden mouse, the dog, several mice, the evasive mouse.
- [ ] **G2.4** Controllers: the q brain, the scripted policies (`random greedy reactive persist planner`) and the keyboard.
- [ ] **G2.5** Re-learning worlds: the schedule, eye and leg rotations, the FLEE goal; per-switch metrics.
- [~] **G2.7** *(2026-12-24: everything but "writes the logs of G2.6".)* The game shell (§0): open the project (`godot --path godot`, or F5 in the editor), and Start launches the q brain (`env q …`, its flags from a settings panel and from the command line) and connects; Stop and closing the window end both cleanly. Cat and mouse sprites, live. The take-over key and arrow keys (G2.4's keyboard controller), with the brain paused or watching as `--takeover` says (D11). `--headless --run-for B|--run-for-s T` runs the same scene for a set time and exits 0 on a clean run, 1 otherwise. *Accept:* from a fresh checkout, opening the project and pressing Start shows the cat hunting live with no other command; the take-over key gives the cat to the arrow keys and back, marked in the logs as an intervention; `--run-for 2000` headless writes the logs of G2.6 and exits 0; a brain that fails to start is reported on screen and in the exit status.
- [ ] **G2.6** Headless runner and logs: `simulation_log.csv`, `world_log.csv` and the relearn metrics in today's formats, plus a timing log (§4.1) and the world tape (§4.2); `--lockstep` for the baseline; `run_trials.sh`, `world_experiment.sh` and `relearn_experiment.sh` start Godot + q per seed and record the machine. *Accept (tapes):* a real-time run replayed from its world tape and sense tape gives identical logs on both sides. *Accept (G2):* the ported tests pass; for each scripted policy, which needs no brain, Godot and the q internal world give matching catch rates within noise over 16 seeds in every world; the analysis programs run unchanged on Godot runs.

### G3 — Parity: measured, not a gate
- [ ] **G3.1** Predictions written here before any run: arms, measures, seeds (fresh, the next unused block at the time) and the pass criterion (decision D4).
- [ ] **G3.2** Paired experiment: default brain, the Godot world (the default) against the baseline `--internal-world`, **in lockstep** (so the port is measured apart from latency), in the open world (alignment, catches, seeds ≥ 0.7) and in pillars, rooms and blink (`world_report.q` measures). *Accept:* the criterion of D4 is met; results in §10 and a note in OBSTACLES_RESULTS or a new results note.
- [ ] **G3.3** If the worlds differ beyond D4's margin, find why (G0.1's inventory is the checklist) and fix the Godot world; the Godot world stays the default throughout. Real time becomes the default as soon as G2.6 runs (its effect against lockstep is G7's first result).

### G4 — The viewer (first release)
- [ ] **G4.1** Brain-state stream (§5.2) from q, opt-in, versioned. *Accept:* `test_viz.q`: stream off and on give byte-identical brain results; a dead viewer is tolerated.
- [ ] **G4.2** World view (§5.1): sprites, trails, wrap ghosts, vision wedge, line of sight, whiskers, hidden ghost and last-seen marker, event flashes, camera.
- [ ] **G4.3** Brain view: modules, wiring arrows, cells with fill, flow arrows and glow, step animation, transfers and losses, single-brain and taller central layouts. *Accept:* the energy drawn per brain equals the frame's sums every step, and units are conserved on screen as `test_conservation.q` asserts in code; the user judges the brain drawing and the step filmstrip readable on a live run (G0.3 could only show a still).
- [ ] **G4.4** Senses and motor panel: sight compass, whiskers and blocked direction, satiety gauge, reward-brain outputs and their entry, outputter bars, the move against the true direction.
- [ ] **G4.5** Numbers, timeline and controls: play, pause, one step, one bar, speed; the full and focus views (key F, §5.1). World speed control, and the timing measures of §4.1 live on screen (reaction time, ticks per bar, idle ticks, dropped snapshots). *Accept:* the on-screen timing measures equal the timing log; at the default speed on this machine, with the brain-state stream on and off, the idle-tick share recorded here. *Accept (G4):* on a `rooms --blink 20:20` run, an automated Godot test checks the drawn values against the logs and frames for a set of bars.

### G5 — Learning view, recording, compare
- [ ] **G5.1** Routes used, reward events, live route map, change in log-weight; click a cell for its synapses. *Accept:* the live route map equals `.viz.routesFrom` on the saved weights at the end.
- [ ] **G5.2** Recording, replay with scrubbing and jumps (next hidden episode, catch, blocked run, switch). *Accept:* scrubbing to bar b shows exactly recorded frame b.
- [ ] **G5.3** Compare: two recordings side by side, synchronised by bar.

### G7 — Latency: what the brain can do per second
- [ ] **G7.1** Predictions written here before any run: arms, measures (§4.1 and the usual alignment and catches), seeds, and what counts as a real effect.
- [ ] **G7.2** Speed sweep: the default brain at several world speeds (ticks per bar from well above 1 to below 1), with lockstep as the control, 16 seeds each, open world and one obstacle world. *Accept:* alignment, catches, idle ticks and reward delay as a curve against ticks per bar, with confidence intervals; the speed at which hunting degrades named; results in §10.
- [ ] **G7.3** Time per information: decisions per second and the information carried from the vision input to the move per second, against world speed and brain size (`--central-rows` 3, 6, 9). *Accept:* a results note with the curves and the machine.
- [ ] **G7.4** The same sweep on a second machine, if one is available, to check that ticks per bar, not the machine, explains the curve.

### G6 — Retire and document
- [ ] **G6.1** Retire the q world code (D3) and the KX Dashboards viewer (`dashboards/`, `q/modules/viz/viz.q`'s old frames, `viz_server.q`), once the Godot viewer covers what they showed.
- [ ] **G6.2** README, CLAUDE.md (commands, flags, architecture, layout), PROJECT_STRUCTURE and BAR_STRUCTURE updated; the obstacles plan's I.5 marked ready to watch.
- [ ] **G6.3** Visual design pass: palette (legible, colour-blind safe), typography, legends, an on-screen key.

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

**Open:**
3. **D3 — The q world after parity.** Retire it (one world, in Godot; the brain-only tests use sense tapes), or keep it as a fast reference world. **Recommendation: retire**, which follows the split.
4. **D4 — The parity criterion.** **Recommendation:** on fresh seeds, the paired difference (Godot − q world, same brain and rewards) in open-world alignment and catches, and in the pillars, rooms and blink measures, has a 95% CI that includes 0 and a point estimate within ±10%; and the open world keeps the share of seeds ≥ 0.7 that the q world has.
5. **D5 — Watch early?** Build the viewer only after parity (G4 after G3), or start it against the internal world while the port goes on. **Recommendation: after parity**, unless you want to watch sooner.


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
