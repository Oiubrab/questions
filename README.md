# ForWhoseAdvantage

**Can a mind grow out of nothing but energy finding its way?**

This is an attempt to find out. It starts with a cat, a mouse, and a brain of 187 cells. Nobody programs the hunt into it. Energy enters the brain from its senses and wanders from cell to cell until some of it falls out as movement. Routes that get used grow stronger. Routes that lead to food grow stronger still. Everything else fades.

There is no backpropagation, no training data and no neural-network library. About a thousand decisions after birth, the cat can hunt.

```mermaid
flowchart LR
    W(["🌍 The world<br/>a live game"]) -- "sight, touch, hunger" --> B["🧠 The brain<br/>energy wandering<br/>through cells"]
    B -- "movement" --> W
    B -- "used routes grow,<br/>unused ones fade" --> B
    W -- "a meal, a wall, a bite" --> B

    classDef world fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    class W world
    class B brain
```

**The mouse is the excuse. The goal is a general system that learns,** one where structure, strategy and creativity emerge from energy moving through a brain and nobody has to write them in. Catching a mouse is the simplest problem that lets such a thing start to grow, so that is where it begins. The world then gets harder, and we see what the brain makes of it.

[How it works](#how-it-works) · [What it can do today](#what-it-can-do-today) · [Where it is going](#where-it-is-going) · [Meet the cat](#meet-the-cat) · [Run an experiment](#run-an-experiment) · [Read more](#read-more)

---

## How it works

### One rule, everywhere

Each cell holds 0, 1 or 2 units of energy. At every step a cell with energy passes one unit to a neighbour, chosen by chance, with stronger routes more likely. Energy is never created or lost as it moves through a brain; the tests enforce it.

The twist is that a cell's choice depends on **where the energy came from**. Every cell has 64 weights, one for each pair of way in and way out. So what the brain learns is *turns*, and paths of energy can cross in the same cell without being confused.

```mermaid
flowchart LR
    A["⬇️ a unit arrives<br/>from above"] --> C(("cell"))
    C == "strong route<br/>very likely" ==> D["down"]
    C -- "weaker route<br/>now and then" --> E["down and right"]
    C -. "faint route<br/>rarely" .-> F["right"]
    D -.-> G["the route that was used<br/>is now a little stronger"]

    classDef cell fill:#b3541e,stroke:#ffb27a,color:#ffffff
    classDef note fill:#2d4a6b,stroke:#7fb2e5,color:#ffffff
    class C cell
    class G note
```

For a unit that came in from direction $d$, the chance of leaving in direction $o$ is

```math
P(o \mid d) = \frac{b_o \, W(d,o)}{\sum_{o'} b_{o'} \, W(d,o')}
```

where $W$ is the learned weight and $b$ is a gentle downward pull, summed over the neighbours that have room. That makes the whole brain a probability machine that rewires itself as it runs, and much of its behaviour [can be worked out on paper](researchNotes/THEORY.md).

### Four small brains, one creature

All four are grids of the same cells under the same rule. They differ only in what feeds them and where their energy goes.

```mermaid
flowchart TD
    eye(["👁️ Where is the mouse?<br/>8 directions"]) --> S["<b>Sight brain</b><br/>3 × 12 cells"]
    whisk(["〰️ Whiskers<br/>is there a wall in reach?"]) --> T["<b>Touch brain</b><br/>3 × 12 cells"]
    belly(["🍽️ Stomach<br/>starving … full"]) --> R["<b>Reward brain</b><br/>3 × 5 cells"]

    S --> C["<b>Central brain</b><br/>5 × 20 cells"]
    T --> C
    R -- "moves the cat when it senses nothing,<br/>decides how much a meal teaches" --> C
    C --> M(["🐾 Movement<br/>the average of everything<br/>that came out"])

    classDef sense fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef reward fill:#8a2f4b,stroke:#f08cab,color:#ffffff
    classDef move fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class eye,whisk,belly sense
    class S,T,C brain
    class R reward
    class M move
```

The **reward brain** is the unusual one. When the cat eats, it decides how much of the hunt gets the credit, and how strongly, in all three of the others. It is a brain that shapes how other brains learn, and it has a simpler want of its own: *be full*. That is the seed of a hierarchy, with systems setting the goals of other systems of the same kind.

### What shapes the routes

| | When | What it does |
|---|---|---|
| **Use** | every time energy takes a route | Strengthens it a little, whatever came of it. This keeps the brain able to explore and to retool. |
| **Direction** | every move, while the mouse is in sight | Each output's own routes are strengthened if it pointed at the mouse and weakened if it didn't. |
| **Food** | a catch | Strengthens the routes used in the hunt that led there, detours included. The reward brain decides how far back to reach. |
| **Pain** | a wall or a dog | A wall weakens only the routes that pushed into it. A bite weakens those of the last two seconds. |
| **Time** | always | Everything slowly fades, so old habits can come apart and make room. |

### The world doesn't wait

The world is a game built in [Godot](https://godotengine.org). The brain is written in [q](https://kx.com), a language made for racing through streams of data. They are separate programs, and only senses and moves pass between them. In the live game, a brain that thinks too slowly misses the moment.

```mermaid
sequenceDiagram
    participant W as 🌍 World (Godot)
    participant B as 🧠 Brain (q)
    loop up to 50 times a second
        W->>B: what the cat sees, feels and how full it is
        Note over B: energy moves for 17 steps,<br/>some of it reaches the outputs
        B->>W: which way, how far
        Note over W: the cat moves, the mouse runs
        W-->>B: how it went: closer, blocked, bitten, fed
        Note over B: the routes that did it<br/>grow or shrink
    end
```

---

## What it can do today

### It learns to hunt, every time

Sixteen cats, each born with its own random brain, in an open field. All sixteen learned.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "A newborn learns to aim (average of 16 cats)"
    x-axis "Decisions since birth" [100, 200, 300, 400, 500, 600, 700, 800, 900, 1000]
    y-axis "Aim: 0 is random, 1 is straight at the mouse" 0 --> 1
    line [0.32, 0.38, 0.47, 0.53, 0.65, 0.69, 0.77, 0.82, 0.84, 0.87]
```

### It copes when its world changes

Here walls appear halfway through a life. The brain isn't told. Its catches fall, and it carries on hunting **as well as a cat that grew up among walls** (47 catches per 1,000 decisions for each). The same holds when a dog arrives.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "Walls appear after 8,000 decisions (average of 16 cats)"
    x-axis "Thousands of decisions since birth" [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
    y-axis "Mice caught per 1,000 decisions" 0 --> 90
    bar [45, 76, 79, 79, 76, 77, 77, 76, 46, 40, 42, 49, 43, 45, 46, 49]
```

### It still has a lot to learn

We measure it against scripted cats that never learn. The *reflex* cat runs straight at any mouse it can see and wanders when it can't. The *planner* knows the whole map and always takes the shortest path. Mice caught per 1,000 decisions:

| World | Random cat | **Our cat** | Reflex cat | Planner |
|---|--:|--:|--:|--:|
| Open field | 1 | **77** | 85 | 107 |
| 6 walls | 1 | **47** | 57 | 100 |
| 6 walls, 3 mice | 3 | **79** | 101 | 132 |
| 6 walls, 3 mice, a dog | 3 | **39** | 101 | 136 |

These are the walls it is up against now:

- **It has no memory.** When the mouse slips behind a wall, it is forgotten within a move.
- **It copes with change, but doesn't invent.** After its world changes it hunts well with its old habits. It doesn't find a new strategy.
- **It is poor at telling a dog from a mouse.** One dog halves its catches, and it goes on getting bitten.
- **It gets stuck on walls,** often pushing into the same one again.

The plans below take these on.

<details>
<summary><b>How these numbers were made</b></summary>

<br/>

- Sixteen cats per world (seeds 65–80), with the world waiting for each decision, ten to a second, so that every run can be repeated exactly. The catches in the table are from decisions 4,001 to 8,000 of each life. The scripted cats lived in the same worlds, for 6,000 decisions.
- Aim is the cosine of the angle between the move and the direction to the mouse, over moves with a mouse in sight. A newborn starts a little above 0 because its outputs are laid out in the same order as its sight, which gives it a slight lean the right way.
- Results vary a great deal between brains, so nothing here rests on a single run. Conditions are compared over 16 cats or more, paired by seed, with confidence intervals. For the two experiments below, the predictions were written down first.
- The sources are the [credit-trace results](plans/completed/CREDIT_TRACE_PLAN.md#6-results) and [the two fundamental experiments](researchNotes/FUNDAMENTAL_EXPERIMENTS.md). The two charts were drawn from the logs of the same runs.

</details>

---

## Where it is going

Two experiments judge every change to the brain. **Rising complexity:** more walls, more mice, more dogs, one step at a time. **Changing conditions:** the world shifts in the middle of a life. A catch rate in one fixed world can't show whether something understands its world. These begin to.

```mermaid
flowchart LR
    N["🐈 <b>Today</b><br/>learns to hunt<br/>what it can see"]
    N --> SEE["👁️ <b>See</b><br/>two eyes, real shapes,<br/>dog from mouse"]
    N --> REM["💭 <b>Remember</b><br/>energy that stays,<br/>an inner clock"]
    N --> ACT["🐾 <b>Act</b><br/>choose its speed,<br/>learn from a person"]
    SEE --> GROW["🧬 <b>Grow</b><br/>bigger brains, evolution,<br/>brains of brains, 3D"]
    REM --> GROW
    ACT --> GROW
    GROW --> G(["✨ <b>A general system<br/>that learns</b><br/>structure, strategy,<br/>creativity"])

    classDef now fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef next fill:#2d4a6b,stroke:#7fb2e5,color:#ffffff
    classDef grow fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef goal fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class N now
    class SEE,REM,ACT next
    class GROW grow
    class G goal
```

Every step has a written plan on a branch of its own:

| | The question | Plan |
|---|---|---|
| **See** | Can it tell a mouse from a dog by nothing but the pattern each makes in its two eyes? *(done: the difference reaches its output, but it hasn't learned to keep away from the dog)* | [vision](plans/completed/VISION_PLAN.md) |
| **Remember** | Can the brain write to a memory and read it back, as energy? | [memory](https://github.com/Oiubrab/questions/blob/memory/plans/current/MEMORY_PLAN.md) |
| | Does a quiet inner clock keep it alive when nothing happens? | [metronome](https://github.com/Oiubrab/questions/blob/metronome/plans/current/METRONOME_PLAN.md) |
| **Act** | Can it choose how fast to move as well as where? | [cat-speed](https://github.com/Oiubrab/questions/blob/cat-speed/plans/current/CAT_SPEED_PLAN.md) |
| | Can it back away from a wall instead of having to turn? *(next)* | [reverse](https://github.com/Oiubrab/questions/blob/reverse/plans/current/REVERSE_PLAN.md) |
| | When a person takes the controls, can the brain learn from them? | [mind-control](https://github.com/Oiubrab/questions/blob/mind-control/plans/current/MIND_CONTROL_PLAN.md), [imitation](https://github.com/Oiubrab/questions/blob/imitation/plans/current/IMITATION_PLAN.md) |
| **Grow** | What if a whole grid is only *one cell*, and the brain is a hundred of them, with links that learn? | [cell-network](https://github.com/Oiubrab/questions/blob/cell-network/plans/current/CELL_NETWORK_PLAN.md) |
| | What does each brain's size do, and what do more energy levels add? | [brain-sizes](https://github.com/Oiubrab/questions/blob/brain-sizes/plans/current/BRAIN_SIZES_PLAN.md), [levels](https://github.com/Oiubrab/questions/blob/levels/plans/current/LEVELS_PLAN.md) |
| | Could evolution design a better brain than we can? | [evolution](https://github.com/Oiubrab/questions/blob/evolution/plans/current/EVOLUTION_PLAN.md) |
| | What happens in a 3D brain, in a 3D world? | [3d](https://github.com/Oiubrab/questions/blob/3d/plans/current/3D_PLAN.md) |
| **Solid ground** | Do the older results still stand, are any numbers still set by hand, and where does more computing power come from? | [remeasure](https://github.com/Oiubrab/questions/blob/remeasure/plans/current/REMEASURE_PLAN.md), [parameters](https://github.com/Oiubrab/questions/blob/parameters/plans/current/PARAMETERS_PLAN.md), [offload](https://github.com/Oiubrab/questions/blob/offload/plans/current/OFFLOAD_PLAN.md) |

---

## Meet the cat

You need [KDB-X](https://kx.com), with `q` on your `PATH`, and [Godot 4.8](https://godotengine.org). It is developed and tested on Linux.

```bash
git clone https://github.com/Oiubrab/questions.git
cd questions
godot --path godot
```

Press **Start**. A newborn cat stumbles about, and within a few minutes it is hunting.

- **Open its head.** Press `B` to watch the energy move through all four brains, live. `M` plays a single thought in slow motion. `R` switches to what the brain has learned, and a click on a cell shows its 64 weights.
- **Teach it.** Press `K` to take the cat. Your key doesn't move its body: it steers the energy in its brain, and the brain learns from the routes that energy takes. Keys `1` to `9` set the pace. Press `K` again to let go, and see what it has learned.
- **Make its life harder.** Add walls, more mice, mice that flee, mice that vanish, or a dog that hunts the cat.

| Key | | Key | |
|---|---|---|---|
| `Space` | pause | `K` | take the cat, or give it back |
| `.` | one step | arrows / `WASD` | steer |
| `H` | what everything on screen means | `1` to `9` | how fast, while you steer |
| `+` `−` | faster, slower | `B` `M` `R` | brain, slow motion, what it shows |
| `C` | follow the cat | `F` | only the game |
| mouse wheel | zoom | `Esc` | stop and save |

Every run can be watched again, move for move, or beside another one:

```bash
godot --path godot -- --replay results/godot/seed1
godot --path godot -- --replay results/godot/seed1 --compare results/godot/seed2
```

---

## Run an experiment

Run everything from the root of the repository. `< /dev/null` makes q exit when it is done.

```bash
# One life without a window: 20,000 bars of 0.1 s, about 8 minutes. Writes to results/seed42/
q q/programs/cat_mouse.q --seed 42 --bars 20000 < /dev/null

# The same length in under a minute, and identical every time: the world waits for the brain
q q/programs/cat_mouse.q --seed 42 --bars 20000 --lockstep --tick-rate 10 \
  --even-steps false --mouse-moves jumps < /dev/null

# A life that changes: an open field first, then 6 walls, 3 mice and a dog
q q/programs/cat_mouse.q --seed 42 --conditions "b0m1d0:8000,b6m3d1:8000" < /dev/null

# Both fundamental experiments on the default brain: 16 cats, about 30 minutes
scripts/experiments/fundamental.sh mytest

# Your own idea against the default, on the same 16 cats
ARMS="today=;noTouch=--no-touch" scripts/experiments/fundamental.sh myidea

# The tests
q/tests/run_all.sh && scripts/godot/run_tests.sh
```

Every option is described at the top of [cat_mouse.q](q/programs/cat_mouse.q) (the brain) and in [settings.gd](godot/game/settings.gd) (the world). A misspelt option stops the run, so you can't measure the wrong thing by accident.

<details>
<summary><b>What a run leaves behind</b></summary>

<br/>

| File | Contents |
|---|---|
| `summary.csv` | One row: the settings, the catches, the aim |
| `epoch_summary.csv` | Catches and moves for each stretch of the life |
| `simulation_log.csv` | Every decision: positions, what the cat saw, what it did |
| `world_ticks.csv`, `moves.csv`, `run.json` | The world at every tick, every move, every setting: enough to replay the run |
| `timing.csv` | How quickly the brain answered |
| `brain_state.csv`, `meta_brain_state.csv`, `synapse_state.csv` | The brain as it was at the end |
| `weights_seed<N>.bin` and `.bin#` | The whole brain, to carry on with (`--load-weights`) |
| `brain_frames.jsonl` | Every step of every brain, if you ask for it (`--record-brain`) |

</details>

<details>
<summary><b>Where things are</b></summary>

<br/>

| Folder | Contents |
|---|---|
| `q/modules/brain/` | The brain: cells, routes, rewards, and the constants worked out from its size |
| `q/programs/` | The programs: a cat's life, the analyses, the lab |
| `godot/game/` | The world, the animals, the live view of the brain, replays |
| `scripts/experiments/` | Experiments over many cats |
| `researchNotes/` | What we know |
| `plans/completed/` | What was tried, what was predicted and what came of it |

</details>

---

## Read more

| If you want to know | Read |
|---|---|
| Why it behaves as it does, in mathematics | [THEORY](researchNotes/THEORY.md) |
| What happens in a single decision, step by step | [BAR_STRUCTURE](researchNotes/BAR_STRUCTURE.md) |
| How the brains are joined | [CROSS_FLOW_ARCHITECTURE](researchNotes/CROSS_FLOW_ARCHITECTURE.md) |
| How a reward finds the routes that earned it | [CREDIT_ASSIGNMENT](researchNotes/CREDIT_ASSIGNMENT.md), [the credit-trace plan](plans/completed/CREDIT_TRACE_PLAN.md) |
| How the brain sets its own constants as it grows | [CONSTANT_SCALING](researchNotes/CONSTANT_SCALING.md) |
| How it is tested | [FUNDAMENTAL_EXPERIMENTS](researchNotes/FUNDAMENTAL_EXPERIMENTS.md) |
| What each part did in every world | [OBSTACLES_RESULTS](researchNotes/OBSTACLES_RESULTS.md) (an older brain; being measured again) |
| How fast the world can go before the cat falls behind | [LATENCY_RESULTS](researchNotes/LATENCY_RESULTS.md) |
| How to connect the brain to a world of your own | [BRAIN_WORLD_INTERFACE](researchNotes/BRAIN_WORLD_INTERFACE.md) |
| The ideas behind the design, and how it got here | [REVIVAL_PLAN](plans/completed/REVIVAL_PLAN.md) |

The project began in Fortran in June 2024 and moved to q in 2026. The Fortran brain is still in the history: `git show c6f1c17:src/programs/cat_mouse_learning.f90`.

If the question interests you, [open an issue](https://github.com/Oiubrab/questions/issues). Ideas, doubts and strange cats are all welcome.

[Apache License 2.0](LICENSE). The brain runs on KDB-X (q) by KX, which isn't included here and has its own licence; see [NOTICE](NOTICE).
