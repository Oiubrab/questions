# ForWhoseAdvantage

**Can a mind grow out of nothing but energy finding its way?**

This is an attempt to find out. It starts with a cat, a mouse, and a brain of about a thousand cells. Nobody programs the hunt into it. Energy enters the brain from its senses and wanders from cell to cell until some of it falls out as movement. Routes that get used grow stronger. Routes that lead to food grow stronger still. And all of them, always, relax back towards rest.

There is no backpropagation, no training data and no neural-network library. A few hundred decisions after birth, the cat can hunt in an open field. Walls and dogs still defeat it, and that is where the work is now.

```mermaid
flowchart LR
    W(["🌍 The world<br/>a live game"]) -- "sight, touch, hunger" --> B["🧠 The brain<br/>energy wandering<br/>through cells"]
    B -- "movement" --> W
    B -- "used routes grow,<br/>all of them relax" --> B
    W -- "a meal, a wall, a bite" --> B

    classDef world fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    class W world
    class B brain
```

**The mouse is the excuse. The goal is a general system that learns,** one where structure, strategy and creativity emerge from energy moving through a brain and nobody has to write them in. Catching a mouse is the simplest problem that lets such a thing start to grow, so that is where it begins. The world then gets harder, and we see what the brain makes of it.

[How it works](#how-it-works) · [What it can do today](#what-it-can-do-today) · [Where it is going](#where-it-is-going) · [Meet the cat](#meet-the-cat) · [Run an experiment](#run-an-experiment) · [Read more](#read-more) · [Glossary](researchNotes/GLOSSARY.md)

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

### Ten brains, one creature

All ten are grids of the same cells under the same rule. They differ only in what feeds them and where their energy goes.

```mermaid
flowchart TD
    left(["👁️ Left eye<br/>colour and width, all round"]) --> SL["<b>Sight brain</b><br/>3 × 388 cells"]
    right(["👁️ Right eye<br/>colour and width, all round"]) --> SR["<b>Sight brain</b><br/>3 × 388 cells"]
    whisk(["〰️ Whiskers<br/>is there a wall in reach?"]) --> T["<b>Touch brain</b><br/>3 × 12 cells"]
    belly(["🍽️ Stomach<br/>starving … full"]) --> R["<b>Reward brain</b><br/>3 × 5 cells"]
    third(["👁️ A third, simple eye<br/>and the whiskers"]) --> FE["<b>Fear</b><br/>3 × 39 cells<br/>how dangerous is each way?"]
    FE --> TU["<b>Turning</b><br/>3 × 16 cells<br/>which way eases it?"]
    FE -- "danger grows: pain<br/>danger falls: pleasure" --> MO["<b>Feeling brain</b><br/>3 × 5 cells"]

    SL --> C["<b>Central brain</b><br/>100 × 204 cells"]
    SR --> C
    T --> C
    MO -- "decides how much a feeling teaches" --> C
    R -- "stirs the cat when it got nowhere,<br/>decides how much a meal teaches" --> C
    C --> D["<b>Direction brain</b><br/>3 × 196 cells"]
    C --> V["<b>Speed brain</b><br/>3 × 25 cells"]
    TU -- "a push away from danger" --> M
    D --> M(["🐾 Which way<br/>the average of everything<br/>that came out"])
    whisk --> V
    belly --> V
    V --> P(["💨 How fast<br/>a crawl … a sprint"])

    classDef sense fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef reward fill:#8a2f4b,stroke:#f08cab,color:#ffffff
    classDef move fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class left,right,whisk,belly,third sense
    class SL,SR,T,C,D,V brain
    class R,FE,TU,MO reward
    class M,P move
```

**Nobody tells the cat what it is looking at.** Its eyes report colour and width for everything in view, and nothing says "mouse", "dog" or "wall". If those come to mean something, the brain has worked it out. It can also let go of what it sees: some of the sight brains' outputs lead nowhere, so energy can leave without pushing the cat.

The **reward brain** is the unusual one. When the cat eats, it decides how much of the hunt gets the credit, and how strongly, in the other brains. It is a brain that shapes how other brains learn, and it has a simpler want of its own: *be full*. That is the seed of a hierarchy, with systems setting the goals of other systems of the same kind.

The **feeling brains** are the second of that kind, for pain and pleasure. A small one learns what is dangerous, and it is told only one thing: *that hurt*. When danger grows the cat feels pain, when it falls the cat feels pleasure, and both teach the big brain. Getting away is worth as much as getting into trouble costs. Danger also pushes the cat, and a third small brain finds out which way to push. One life holds too few bites to learn all this from, so a newborn starts with the fear that one such brain learned in eight earlier lives: an instinct.

### Always falling back: relaxation

Learning is usually told as a story of building up. This brain is pulled the other way as well, all the time. In the live game, ten times a second, every weight in every brain loses a small share of itself, the strongest losing the most, down to a minimum. Left alone, the brain returns to rest, where no route is better than any other.

We call this **relaxation**, the word physics has for a disturbed system drifting back to equilibrium. A route lasts only as long as something keeps using it or rewarding it, so everything the cat knows is held up against that pull, moment by moment. This is the idea the project began with: that a mind may need to forget as much as it needs to learn, and that a system forever trying to restore itself to equilibrium can let go of what no longer fits and grow something new.

It isn't in balance yet. Over the years the pull became about forty times weaker than in the first version, which may be one reason the cat can't unlearn. [Giving it back its strength](https://github.com/Oiubrab/questions/blob/balance/plans/current/BALANCE_PLAN.md) is a plan of its own.

### What shapes the routes

| | When | What it does |
|---|---|---|
| **Use** | every time energy takes a route | Strengthens it a little, whatever came of it. This keeps the brain able to explore and to retool. |
| **Direction** | every move, while the mouse is in sight | Each output's own routes are strengthened if it pointed at the mouse and weakened if it didn't. Going faster towards a mouse is strengthened too, and so is slowing down when heading the wrong way. |
| **Food** | a catch | Strengthens the routes used in the hunt that led there, detours included. The reward brain decides how far back to reach. |
| **Walls** | running into one | A wall weakens only the routes that pushed into it, and the first free move after it strengthens what led off. |
| **Feeling** | danger comes nearer, or goes | Pain weakens the routes of the last few moves, pleasure strengthens them. The feeling brain decides how far back and how strongly. A bite hurts most. |
| **Relaxation** | always | Every route falls back towards the minimum, so old habits can come apart and make room. |

### The world doesn't wait

The world is a game built in [Godot](https://godotengine.org). The brain is written in [q](https://kx.com), a language made for racing through streams of data. They are separate programs, and only senses and moves pass between them. In the live game, a brain that thinks too slowly misses the moment.

```mermaid
sequenceDiagram
    participant W as 🌍 World (Godot)
    participant B as 🧠 Brain (q)
    loop up to 50 times a second
        W->>B: what the cat sees, feels and how full it is
        Note over B: energy moves for 236 steps,<br/>some of it reaches the outputs
        B->>W: which way, how far
        Note over W: the cat moves, the mouse runs
        W-->>B: how it went: closer, blocked, bitten, fed
        Note over B: the routes that did it<br/>grow or shrink
    end
```

---

## What it can do today

### In an open field it learns to hunt, every time

Sixteen cats, each born with its own random brain. All sixteen learned, most of it within their first 600 decisions.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "A newborn learns to aim (average of 16 cats)"
    x-axis "Decisions since birth" [100, 200, 300, 400, 500, 600, 700, 800, 900, 1000]
    y-axis "Aim: 0 is random, 1 is straight at the mouse" 0 --> 1
    line [0.55, 0.59, 0.68, 0.77, 0.79, 0.82, 0.83, 0.85, 0.87, 0.87]
```

### Walls are hard for it

Here walls appear halfway through a life. The brain isn't told. Its catches all but stop, and then climb back, still rising at the end.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "Walls appear after 4,000 decisions (average of 16 cats)"
    x-axis "Thousands of decisions since birth" [0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5, 5, 5.5, 6, 6.5, 7, 7.5, 8]
    y-axis "Mice caught per 1,000 decisions" 0 --> 180
    bar [92, 152, 156, 156, 157, 157, 158, 159, 6, 19, 25, 31, 34, 41, 42, 48]
```

We measure it against scripted cats that never learn. The *reflex* cat runs straight at any mouse it can see and wanders when it can't. The *planner* knows the whole map and always takes the shortest path. Mice caught per 1,000 decisions:

| World | Random cat | **Our cat** | Reflex cat | Planner |
|---|--:|--:|--:|--:|
| Open field | 1 | **163** | 86 | 107 |
| 3 walls | 1 | **79** | 67 | 106 |
| 6 walls | 1 | **45** | 54 | 103 |
| 6 walls, 3 mice | 2 | **49** | 92 | 136 |
| 6 walls, 3 mice, a dog | 2 | **44** | 93 | 137 |
| 10 walls, 3 mice, 2 dogs | 2 | **29** | 82 | 131 |

In the open field our cat beats even the planner because it can choose its speed and sprint. The scripted cats always move at the same middling pace.

Two days earlier its brain was a hundredth of the size, mixed up the colours it saw, and caught 6 in the world with a dog. [What made the difference](researchNotes/WHY_THESE_RESULTS.md) was mostly keeping the colours apart and judging its moves more fairly, not size alone.

These are the walls it is up against now:

- **Its eyes see more than it uses.** Among 6 walls, with a mouse in plain sight, its aim is 0.68. The best possible reader of the same eyes would reach 0.83 or more.
- **It can't unlearn.** Turn its legs right round, so that every move goes the opposite way, and it catches nothing for the rest of its life, another 4,000 decisions. After a quarter turn it wins back half of its catches. Only its fear unlearns: with its legs reversed it soon runs from dogs the right way again.
- **It has no memory.** When the mouse slips behind a wall, it is forgotten at once: nothing stays in its brain from one decision to the next.
- **It is still bitten.** It now runs from a pack of dogs and is bitten a quarter less than before, but with a single dog about as often as ever. How it does in a long life with this fear hasn't been measured yet.

The plans below take these on.

<details>
<summary><b>How these numbers were made</b></summary>

<br/>

- Sixteen cats per world (seeds 683–698), with the world waiting for each decision, ten to a second, so that every run can be repeated exactly. The catches in the table are from decisions 4,001 to 8,000 of each life. The scripted cats lived in the same worlds, for 4,000 decisions. Longer lives help among walls: the cats there were still improving at the end.
- Aim is the cosine of the angle between the move and the direction to the mouse, over moves with a mouse in sight.
- Results vary a great deal between brains, so nothing here rests on a single run. For the two experiments below, the predictions were written down first.
- The source is [the two fundamental experiments](researchNotes/FUNDAMENTAL_EXPERIMENTS.md), section 10. The charts were drawn from the logs of the same runs.

</details>

---

## Where it is going

Two experiments judge every change to the brain. **Rising complexity:** more walls, more mice, more dogs, one step at a time. **Changing conditions:** the world shifts in the middle of a life. A catch rate in one fixed world can't show whether something understands its world. These begin to.

```mermaid
flowchart LR
    N["🐈 <b>Today</b><br/>learns to hunt<br/>what it can see"]
    N --> REL["🔁 <b>Relearn</b><br/>drop what is wrong,<br/>find its way past walls"]
    N --> REM["💭 <b>Remember</b><br/>energy that stays,<br/>an inner clock"]
    N --> ACT["🐾 <b>Act</b><br/>back out of corners,<br/>learn from a person"]
    REL --> GROW["🧬 <b>Grow</b><br/>bigger brains, evolution,<br/>brains of brains, 3D"]
    REM --> GROW
    ACT --> GROW
    GROW --> G(["✨ <b>A general system<br/>that learns</b><br/>structure, strategy,<br/>creativity"])

    classDef now fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef next fill:#2d4a6b,stroke:#7fb2e5,color:#ffffff
    classDef grow fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef goal fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class N now
    class REL,REM,ACT next
    class GROW grow
    class G goal
```

Every step has a written plan on a branch of its own:

| | The question | Plan |
|---|---|---|
| **See** | Can it tell a mouse from a dog by nothing but the pattern each makes in its two eyes? *(done: the difference reaches its output, but only the pain plan taught it to keep away from the dog)* | [vision](plans/completed/VISION_PLAN.md) |
| | Can its eyes put together what they see, and send on less? | [sight-sorting](https://github.com/Oiubrab/questions/blob/sight-sorting/plans/current/SIGHT_SORTING_PLAN.md) |
| **Relearn** | Can a brain that feels pain and pleasure keep it away from the dog? *(done: it runs, a quarter to two fifths fewer bites when dogs come, and with its legs reversed it learns to run again)* | [pain](plans/completed/PAIN_PLAN.md) |
| | Does the brain's constant pull back to equilibrium, at its proper strength again, let it drop the old and grow something new? | [balance](https://github.com/Oiubrab/questions/blob/balance/plans/current/BALANCE_PLAN.md) |
| | Can it unlearn what has become wrong, and stay alive inside when its senses go quiet? | [relearn](https://github.com/Oiubrab/questions/blob/relearn/plans/current/RELEARN_PLAN.md) |
| | Can a newborn be taught with training wheels, and then live on being fed alone? | [training-wheels](https://github.com/Oiubrab/questions/blob/training-wheels/plans/current/TRAINING_WHEELS_PLAN.md) |
| **Remember** | Can the brain write to a memory and read it back, as energy? | [memory](https://github.com/Oiubrab/questions/blob/memory/plans/current/MEMORY_PLAN.md) |
| | Does a quiet inner clock keep it alive when nothing happens? | [metronome](https://github.com/Oiubrab/questions/blob/metronome/plans/current/METRONOME_PLAN.md) |
| **Act** | Can it choose how fast to move as well as where? *(done: it does)* | [cat-speed](plans/completed/CAT_SPEED_PLAN.md) |
| | Can it back away from a wall instead of having to turn? *(next)* | [reverse](https://github.com/Oiubrab/questions/blob/reverse/plans/current/REVERSE_PLAN.md) |
| | When a person takes the controls, can the brain learn from them? *(in progress: it can in the open field, and not yet among walls)* | [mind-control](plans/current/MIND_CONTROL_PLAN.md), [imitation](https://github.com/Oiubrab/questions/blob/imitation/plans/current/IMITATION_PLAN.md) |
| **Grow** | What if a whole grid is only *one cell*, and the brain is a hundred of them, with links that learn? | [cell-network](https://github.com/Oiubrab/questions/blob/cell-network/plans/current/CELL_NETWORK_PLAN.md) |
| | What does each brain's size do? *(done: a central brain of 20,400 cells learns and keeps up)* What do more energy levels add? | [brain-sizes](plans/completed/BRAIN_SIZES_PLAN.md), [levels](https://github.com/Oiubrab/questions/blob/levels/plans/current/LEVELS_PLAN.md) |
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

Press **Start**. A newborn cat stumbles about, and within a minute it is hunting.

- **Open its head.** Press `B` to watch the energy move through its brains, live. `M` plays a single thought in slow motion. `R` switches to what the brain has learned, and a click on a cell shows its 64 weights.
- **Teach it.** Press `K` to take the cat. Your key doesn't move its body: it steers the energy in its brain, and the brain learns from the routes that energy takes. Keys `1` to `9` set the pace. Press `K` again to let go, and see what it has learned.
- **Change its world while it lives.** Press `E` to add or take away mice, dogs and walls in the middle of a run. Nobody tells the cat.
- **Make its life harder.** Add walls, more mice, mice that flee, mice that vanish, or a dog that hunts the cat.

| Key | | Key | |
|---|---|---|---|
| `Space` | pause | `K` | take the cat, or give it back |
| `.` | one step | arrows / `WASD` | steer |
| `H` | what everything on screen means | `1` to `9` | how fast, while you steer |
| `+` `−` | faster, slower | `B` `M` `R` | brain, slow motion, what it shows |
| `C` | follow the cat | `F` | only the game |
| `E` | change mice, dogs and walls | | |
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

# Both fundamental experiments on the default brain: 16 cats, an hour or more
# (in development, a test takes 5 minutes at most: CLAUDE.md)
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
| What a word means | [GLOSSARY](researchNotes/GLOSSARY.md) |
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
