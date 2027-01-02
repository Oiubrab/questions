# ForWhoseAdvantage

**Learning without backpropagation: a network in which units of energy move at random along weighted routes, and the routes are reorganised by use, reward and relaxation.**

This project investigates whether general learning can emerge from one local rule. Discrete units of energy enter a grid of cells from sensors, move from cell to neighbouring cell with probabilities set by learned weights, and leave as motor output. Each weight increases when its route is used, changes with reward and punishment, and continuously relaxes towards a minimum.

The network controls a simulated cat that hunts mice in a two-dimensional world with walls and predators. It learns while it acts, starting from random weights in all but two of its smallest components. There is no backpropagation, no training data, no separate training phase and no neural-network library.

```mermaid
flowchart LR
    W["<b>Simulated world</b><br/>mice, dogs, walls"] -- "vision, touch, satiety" --> B["<b>Network</b><br/>23,622 cells<br/>1.5 million weights"]
    B -- "direction and speed" --> W
    W -- "outcome: catch,<br/>collision, bite" --> L["<b>Weight updates</b><br/>use, reward, relaxation"]
    L --> B

    classDef world fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef learn fill:#8a2f4b,stroke:#f08cab,color:#ffffff
    class W world
    class B brain
    class L learn
```

**Main results so far**

- **Acquisition:** in an open field, 16 of 16 randomly initialised networks learned to catch the mouse. The mean catch rate rose from 40 per 1,000 decisions in the first 100 decisions to 161 in the tenth 100. An agent that moves at random makes 1.
- **Adaptation to a changed environment:** when walls or a dog are introduced during a run, performance falls, then settles at the level of networks that were trained in that environment from the start.
- **Real-time operation:** the full network makes 50 decisions per second on a consumer graphics card (NVIDIA RTX 4060).
- **Not yet achieved:** the default network does not recover when its motor output is reversed, and it retains no information about a mouse that is out of sight.

Hunting is the test problem. The long-term aim is a general learning system in which structure, strategy and novel behaviour emerge from the movement of energy and are not programmed.

[Method](#method) · [Results](#results) · [Limitations](#limitations) · [Research programme](#research-programme) · [Running the simulation](#running-the-simulation) · [Running experiments](#running-experiments) · [Documentation](#documentation) · [Glossary](researchNotes/GLOSSARY.md)

---

## Method

### Propagation rule

Each cell holds 0, 1 or 2 units of energy. At every step, all cells act simultaneously, and each cell that holds energy sends one unit to one of its eight neighbours. A move into a cell without free capacity does not take place. Propagation conserves energy, and the test suite verifies this.

The probability of each move depends on the direction from which the unit entered the cell. A cell therefore has 8 × 8 = 64 weights, one for each pair of incoming and outgoing direction. Such a pair is called a **route**. Because weights are specific to the incoming direction, paths that cross in the same cell can be learned separately.

```mermaid
flowchart LR
    A["unit enters<br/>from above"] --> C(("cell"))
    C == "large weight:<br/>high probability" ==> D["down"]
    C -- "medium weight" --> E["down-right"]
    C -. "small weight:<br/>low probability" .-> F["right"]

    classDef cell fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class C cell
```

A unit that entered from direction $d$ leaves in direction $o$ with probability

```math
P(o \mid d) = \frac{b_o \, W(d,o)}{\sum_{o'} b_{o'} \, W(d,o')}
```

where $W$ is the learned weight, $b$ is a fixed bias towards the output side of the grid, and the sum runs over neighbours with free capacity. At low energy density the network can be analysed as an absorbing Markov chain, so several of its properties can be [calculated from the weights without simulation](researchNotes/THEORY.md).

### Relaxation

Every weight is continuously reduced towards a minimum. In the main network, every fifth decision removes on average 0.6% of each weight, so large weights lose the most in absolute terms. Without use or reward, all weights converge to the same minimum, and only the fixed bias $b$ distinguishes one direction from another.

Relaxation is the founding hypothesis of the project: a network that is continuously driven back towards equilibrium, and held away from it only by use and reward, can discard associations that no longer hold and form new ones while it operates.

The present strength of relaxation is about 40 times lower than in the first version of the project, a result of successive changes that were never derived from theory. Its strength and functional form are [under investigation](https://github.com/Oiubrab/questions/blob/balance/plans/current/BALANCE_PLAN.md).

### Weight updates

| Update | Condition | Effect |
|---|---|---|
| **Use** | a unit takes a route | The weight increases by a fixed amount, regardless of outcome (Hebbian reinforcement). |
| **Direction** | a decision with a mouse in view | Routes are strengthened or weakened according to how well the output they led to points towards the mouse, relative to an average output. Speed is trained in the same way. |
| **Catch** | a mouse is caught | Routes used since the previous catch are strengthened. The reward brain sets how far back this extends and how strong it is. |
| **Collision** | a move is stopped by a wall | Routes that drove the cat into the wall are weakened. On the first unobstructed move afterwards, routes that led away from it are strengthened. |
| **Danger** | the estimated danger changes, or a bite or collision occurs | An increase weakens recently used routes and a decrease strengthens them. The feeling brain sets the extent and strength. |
| **Relaxation** | always | Every weight decreases towards the minimum. |

The direction update uses the true direction to the mouse, which the simulator supplies. It is a teaching signal and is intended to be temporary: [one of the plans](https://github.com/Oiubrab/questions/blob/training-wheels/plans/current/TRAINING_WHEELS_PLAN.md) is to remove it once a network has been trained, leaving satiety as the source of reward.

### Architecture

The network consists of ten grids, called **brains**, built from the same type of cell. They differ in size, in input and in the destination of their output.

```mermaid
flowchart TD
    left(["Left eye<br/>colour and angular width"]) --> SL["<b>Sight brain</b><br/>3 × 388"]
    right(["Right eye<br/>colour and angular width"]) --> SR["<b>Sight brain</b><br/>3 × 388"]
    whisk(["Whiskers<br/>wall contact, 8 directions"]) --> T["<b>Touch brain</b><br/>3 × 12"]
    belly(["Satiety<br/>5 levels"]) --> R["<b>Reward brain</b><br/>3 × 5"]
    third(["Low-resolution eye<br/>and whiskers"]) --> FE["<b>Fear brain</b><br/>3 × 39<br/>danger per direction"]
    FE --> TU["<b>Turning brain</b><br/>3 × 16<br/>direction of escape"]
    FE -- "change in danger" --> MO["<b>Feeling brain</b><br/>3 × 5"]

    SL --> C["<b>Central brain</b><br/>100 × 204"]
    SR --> C
    T --> C
    R --> C
    MO --> C
    C --> D["<b>Direction brain</b><br/>3 × 196"]
    C --> V["<b>Speed brain</b><br/>3 × 25"]
    whisk --> V
    belly --> V
    D --> M(["Direction of movement<br/>mean of all outputs"])
    TU --> M
    V --> P(["Speed<br/>0.25 to 2"])

    classDef sense fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef brain fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef reward fill:#8a2f4b,stroke:#f08cab,color:#ffffff
    classDef move fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class left,right,whisk,belly,third sense
    class SL,SR,T,C,D,V brain
    class R,FE,TU,MO reward
    class M,P move
```

Sizes are rows × columns. The names describe function in the model and make no claim about subjective experience.

- **Sensory input is unlabelled.** The eyes report colour and angular width for everything in view, by the same rule for every object. No input identifies an object as a mouse, a dog or a wall, so any distinction between them has to be learned from the pattern they produce. Part of the sight brains' output leads nowhere, which allows the network to learn to discard visual input.
- **The reward brain modulates learning in the other brains.** Its input is satiety, which rises with each catch and falls with time. Its output sets the extent and strength of the catch update. Its own weights are strengthened when satiety is high and weakened when it is low. After a decision that produced no movement, its energy also enters the central brain.
- **Three small brains process danger.** The fear brain estimates the danger in each of eight directions, and its only teaching signal is the occurrence of a bite or collision. The turning brain learns which change of direction reduces that danger, and its output is added to the movement. The feeling brain converts changes in danger into weight updates for the main network. Rising danger is called *pain* in the code and falling danger *pleasure*.
- **Initial weights are random, with one exception.** The fear and turning brains start from weights learned in earlier runs, because a single run contains too few bites to learn them. `--born-with none` starts them at random as well.

### Simulation loop

The world is implemented in [Godot](https://godotengine.org). The network is implemented in [q](https://kx.com), an array language, with the large grids computed on the graphics card. The two run as separate processes that exchange messages. In real-time mode the world does not wait for the network: if a decision takes longer than one tick of 20 ms, the cat misses that tick.

```mermaid
sequenceDiagram
    participant W as World (Godot)
    participant B as Network (q)
    loop up to 50 times per second
        W->>B: vision, touch, satiety
        Note over B: 236 propagation steps
        B->>W: direction and speed
        Note over W: positions updated
        W-->>B: outcome: direction to the mouse, collision, bite, catch
        Note over B: weight updates
    end
```

---

## Results

One **decision** is one pass through the loop above and represents 0.1 s of simulated time in these experiments. Unless stated otherwise, values are means over 16 independently initialised networks (seeds 683–698), and the results were obtained on 28 December 2026 with the configuration that precedes the three danger-related brains (`--feeling off`).

### Acquisition in an open field

All 16 networks learned to catch the mouse. The mean catch rate rose from 40 per 1,000 decisions in the first 100 decisions to 161 in the tenth 100, and remained near 160 afterwards. It is above that of a random agent (1) at the start because sensors and outputs are arranged in the same angular order, which gives a random network a bias in the correct direction.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "Catch rate in an open field (n = 16)"
    x-axis "Decisions since initialisation" [100, 200, 300, 400, 500, 600, 700, 800, 900, 1000]
    y-axis "Catches per 1,000 decisions" 0 --> 180
    line [40, 69, 95, 120, 133, 146, 144, 150, 158, 161]
```

### Adaptation to a change in the environment

In these experiments the environment changes after 4,000 decisions while the network continues to run with its existing weights. The network receives no signal that a change has occurred. It is affected only through its sensory input and the outcomes of its moves.

The chart shows six walls being added to an open field. The catch rate falls from 159 to 7 per 1,000 decisions, recovers to 48, and is still increasing at the end of the run.

```mermaid
%%{init: {"themeVariables": {"xyChart": {"plotColorPalette": "#e07b39"}}}}%%
xychart-beta
    title "Six walls added after 4,000 decisions (n = 16)"
    x-axis "Decisions since initialisation (thousands)" [0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4, 4.5, 5, 5.5, 6, 6.5, 7, 7.5, 8]
    y-axis "Catches per 1,000 decisions" 0 --> 180
    bar [92, 152, 156, 156, 157, 157, 158, 159, 7, 19, 25, 31, 34, 41, 41, 48]
```

The table gives catches per 1,000 decisions. The last column is the control: networks trained only in the second environment, measured at the age of 4,000 decisions.

| Change after 4,000 decisions | Before | First 1,000 decisions after | Last 2,000 decisions | Trained only in the second environment |
|---|--:|--:|--:|--:|
| Six walls are added | 158 | 13 | 41 | 38 |
| The walls are rearranged | 38 | 42 | 40 | 41 |
| A dog is added | 50 | 36 | 37 | 39 |
| The dog is removed | 39 | 52 | 57 | 50 |
| Three mice are reduced to one | 50 | 41 | 37 | 38 |

In all five cases the final catch rate is close to that of the control. No lasting disadvantage from the earlier training is apparent.

### Increasing complexity

The network is compared with three scripted agents that do not learn. The *random* agent moves at random. The *reactive* agent moves straight towards any visible mouse and at random otherwise. The *planner* has access to the complete map and follows the shortest path. Catches per 1,000 decisions, measured over decisions 4,001 to 8,000:

| Environment | Random | **Network** | Reactive | Planner |
|---|--:|--:|--:|--:|
| Open field | 1 | **163** | 86 | 107 |
| 3 walls | 1 | **79** | 67 | 106 |
| 6 walls | 1 | **45** | 54 | 103 |
| 6 walls, 3 mice | 2 | **49** | 92 | 136 |
| 6 walls, 3 mice, 1 dog | 2 | **44** | 93 | 137 |
| 10 walls, 3 mice, 2 dogs | 2 | **29** | 82 | 131 |

The scripted agents move at a constant speed of 1, whereas the network controls its speed up to 2. This accounts for its advantage over the planner in the open field: a reactive agent at speed 1.8 reaches [160 catches](researchNotes/WHY_THESE_RESULTS.md). From six walls upwards the network performs below the reactive agent.

### Avoidance of dogs

The three danger-related brains were added to the default configuration on 29 December 2026. They were compared with the previous configuration in short runs of at most 1,300 decisions, with 8 networks per condition. These results are preliminary. Rates per 1,000 decisions:

| Condition | Bites before → with | Catches before → with |
|---|--:|--:|
| Four dogs added during the run | 49 → **37** (−13 ± 12) | 14 → 17 |
| Motor output reversed, four dogs present | 50 → **32** (−18 ± 9) | 16 → 11 (−6 ± 8) |
| 6 walls, 3 mice, 1 dog | 8 → 10 | 10 → 19 |

± denotes a 95% confidence interval over paired networks. In the second condition, 61% of the moves made with a dog within 20 units led away from it before the reversal (50% is chance). The share fell to 44% in the first 200 decisions after the reversal and returned to 58% in the following 500. This is the only part of the default network that has been shown to relearn a reversed mapping. Bites from a single dog were not reduced.

<details>
<summary><b>Experimental conditions and sources</b></summary>

<br/>

- **Reproducibility:** the world waits for each decision, so a run is determined by its seed and settings. Different configurations are compared on the same seeds.
- **Measures:** catches and bites per 1,000 decisions, the share of moves stopped by a wall, and the share of moves made near a dog that lead away from it. The directness of the path towards the mouse is deliberately not used as a measure, because interception and detours can catch more mice by less direct paths.
- **Scripted agents** were run in the same environments for 4,000 decisions.
- **Predictions** for the main experiments were recorded before the runs.
- **Variation between seeds is large,** so results from single runs are not reported.
- **Sources:** [FUNDAMENTAL_EXPERIMENTS](researchNotes/FUNDAMENTAL_EXPERIMENTS.md), section 10 (main results) and section 12 (avoidance of dogs). The two charts were computed from the logs of the runs in section 10.

</details>

---

## Limitations

- **Relearning a changed motor mapping.** When the motor output is rotated by 180° after 4,000 decisions, the default network makes no catches in the remaining 4,000. After a rotation of 90° it recovers 50% of its previous catch rate. Preliminary work identifies the geometry of the central brain as one cause. When it was arranged as 25 small maps side by side, with 5 rows instead of 100, networks made 138 catches per 1,000 decisions in an open field before a full reversal and 124 after 3,000 further decisions (8 networks; [cell-network plan](https://github.com/Oiubrab/questions/blob/cell-network/plans/current/CELL_NETWORK_PLAN.md)). With 32 rows the same arrangement made 20 and 62. The same recovery in a deep central brain, which the project requires, has not been achieved.
- **No memory.** Without sensory input, no energy remains in the main network after one decision. The position of a mouse that moves behind a wall is therefore lost immediately.
- **Performance among obstacles.** With six walls the network makes 45 catches per 1,000 decisions, compared with 54 for the reactive agent and 103 for the planner. About 10% of its moves are stopped by a wall, compared with 0.3% for the planner.
- **Limited avoidance of dogs.** Bites decrease when four dogs are present, but not with a single dog. Runs longer than 1,300 decisions have not been measured with the danger-related brains.

---

## Research programme

Every change to the network is evaluated by two experiments: **increasing complexity**, in which walls, mice and dogs are added step by step, and **changing conditions**, in which the environment or the motor mapping changes during a run. The second carries more weight, because relearning during operation is the capability that the project regards as most important.

```mermaid
flowchart LR
    N["<b>Current state</b><br/>learns to pursue<br/>visible targets"]
    N --> REL["<b>Relearning</b><br/>relaxation, geometry,<br/>removal of teaching signals"]
    N --> PER["<b>Perception and memory</b><br/>combination of visual features,<br/>persistent activity"]
    N --> ACT["<b>Action</b><br/>reverse movement,<br/>learning from a human operator"]
    REL --> SC["<b>Scale</b><br/>evolution, networks of<br/>networks, three dimensions"]
    PER --> SC
    ACT --> SC
    SC --> G["<b>Aim</b><br/>a general<br/>learning system"]

    classDef now fill:#1f6f54,stroke:#4cc79a,color:#ffffff
    classDef next fill:#2d4a6b,stroke:#7fb2e5,color:#ffffff
    classDef grow fill:#5b3a8c,stroke:#b48cf2,color:#ffffff
    classDef goal fill:#b3541e,stroke:#ffb27a,color:#ffffff
    class N now
    class REL,PER,ACT next
    class SC grow
    class G goal
```

Each topic has a written plan with its hypotheses, experiments and results. Open plans are kept on branches of their own.

| Topic | Research question | Status | Plan |
|---|---|---|---|
| **Relearning** | Which strength and functional form of relaxation allow a network to replace associations that have become incorrect? | in progress | [balance](https://github.com/Oiubrab/questions/blob/balance/plans/current/BALANCE_PLAN.md) |
| | What prevents recovery from a reversed motor mapping, and can activity persist without input? | planned | [relearn](https://github.com/Oiubrab/questions/blob/relearn/plans/current/RELEARN_PLAN.md) |
| | Can the teaching signals be removed after initial training, leaving satiety as the only reward? | planned | [training-wheels](https://github.com/Oiubrab/questions/blob/training-wheels/plans/current/TRAINING_WHEELS_PLAN.md) |
| | Can avoidance be learned from the occurrence of harm alone? | completed | [pain](plans/completed/PAIN_PLAN.md) |
| **Perception and memory** | Can sight brains combine visual features and transmit less? | planned | [sight-sorting](https://github.com/Oiubrab/questions/blob/sight-sorting/plans/current/SIGHT_SORTING_PLAN.md) |
| | Can the network store information and retrieve it as energy? | planned | [memory](https://github.com/Oiubrab/questions/blob/memory/plans/current/MEMORY_PLAN.md) |
| | Does a sparse periodic input sustain activity when sensory input is absent? | planned | [metronome](https://github.com/Oiubrab/questions/blob/metronome/plans/current/METRONOME_PLAN.md) |
| | Can objects be distinguished by visual pattern alone? | completed | [vision](plans/completed/VISION_PLAN.md) |
| **Action** | Does an output for reverse movement shorten contact with walls? | planned | [reverse](https://github.com/Oiubrab/questions/blob/reverse/plans/current/REVERSE_PLAN.md) |
| | Can the network learn from the actions of a human operator? | in progress: effective in an open field, not with walls | [mind-control](plans/current/MIND_CONTROL_PLAN.md), [imitation](https://github.com/Oiubrab/questions/blob/imitation/plans/current/IMITATION_PLAN.md) |
| | Can the network control speed as well as direction? | completed | [cat-speed](plans/completed/CAT_SPEED_PLAN.md) |
| **Scale** | Does selection over generations produce better initial weights? | next | [evolution](https://github.com/Oiubrab/questions/blob/evolution/plans/current/EVOLUTION_PLAN.md) |
| | Can about one hundred such grids, joined by links that learn, operate as one network? | planned | [cell-network](https://github.com/Oiubrab/questions/blob/cell-network/plans/current/CELL_NETWORK_PLAN.md) |
| | How do network size and the number of energy levels affect learning? | size completed, levels planned | [brain-sizes](plans/completed/BRAIN_SIZES_PLAN.md), [levels](https://github.com/Oiubrab/questions/blob/levels/plans/current/LEVELS_PLAN.md) |
| | Does the method extend to three dimensions? | planned | [3d](https://github.com/Oiubrab/questions/blob/3d/plans/current/3D_PLAN.md) |
| **Foundations** | Do earlier results hold for the current network? Which constants are still set by hand? Where can more computing power be obtained? | planned | [remeasure](https://github.com/Oiubrab/questions/blob/remeasure/plans/current/REMEASURE_PLAN.md), [parameters](https://github.com/Oiubrab/questions/blob/parameters/plans/current/PARAMETERS_PLAN.md), [offload](https://github.com/Oiubrab/questions/blob/offload/plans/current/OFFLOAD_PLAN.md) |

---

## Running the simulation

**Requirements**

- [KDB-X](https://kx.com), with `q` on the `PATH`, and [Godot 4.8](https://godotengine.org). The project is developed and tested on Linux.
- For the default network in real time: an NVIDIA graphics card and the `nvfortran` compiler from the [NVIDIA HPC SDK](https://developer.nvidia.com/hpc-sdk). The graphics card module is compiled automatically on first use.
- Without a graphics card, the default network runs on the processor but is too slow for real time. Select **Small brain** on the start panel instead.

```bash
git clone https://github.com/Oiubrab/questions.git
cd questions
godot --path godot
```

Select **Start** to run a randomly initialised network. The start panel sets the environment (walls, number of mice and dogs, intermittent visibility) and the size of every brain.

- **Inspect the network:** `B` displays the energy in every brain during the run. `M` shows a single decision step by step. `R` switches the display to the learned weights, and selecting a cell shows its 64 weights.
- **Change the environment during a run:** `E` adds or removes mice, dogs and walls.
- **Train the network by hand:** `K` switches to manual control. The selected direction determines the outputs through which energy may leave, and the routes used to reach them are updated. Pressing `K` again returns control to the network.

| Key | Function | Key | Function |
|---|---|---|---|
| `Space` | pause | `K` | manual control on or off |
| `.` | advance one tick | arrows / `WASD` | direction under manual control |
| `+` `−` | simulation speed | `1` to `9` | speed of the cat under manual control |
| `E` | edit the environment | `B` `M` `R` | network display, single decision, display mode |
| `C` | follow the cat | `F` | show only the world |
| mouse wheel | zoom | `H` | explanation of the display |
| `Esc` | stop and save | | |

Every run is recorded and can be replayed, alone or next to another run:

```bash
godot --path godot -- --replay results/godot/seed1
godot --path godot -- --replay results/godot/seed1 --compare results/godot/seed2
```

---

## Running experiments

Run all commands from the root of the repository. `< /dev/null` makes q exit at the end of the run. The durations were measured with an RTX 4060.

```bash
# 4,000 decisions, reproducible: the world waits for the network (about 1 minute)
q q/programs/cat_mouse.q --seed 42 --bars 4000 --lockstep --tick-rate 10 < /dev/null

# The same with the small network, which needs no graphics card (under 1 minute)
q q/programs/cat_mouse.q --seed 42 --bars 4000 --lockstep --tick-rate 10 \
  --central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off < /dev/null

# An environment that changes: an open field, then 6 walls, 3 mice and a dog
q q/programs/cat_mouse.q --seed 42 --lockstep --tick-rate 10 \
  --conditions "b0m1d0:2000,b6m3d1:2000" < /dev/null

# Both standard experiments with 16 networks (about 1 hour)
scripts/experiments/fundamental.sh mytest

# A modified network against the default, on the same 16 seeds (about 2 hours)
ARMS="today=;noTouch=--no-touch" scripts/experiments/fundamental.sh myidea

# Test suites
q/tests/run_all.sh && scripts/godot/run_tests.sh
```

Results are written to `results/`. The options are documented at the top of [cat_mouse.q](q/programs/cat_mouse.q) (network) and in [settings.gd](godot/game/settings.gd) (world). An unknown option stops the run with an error.

<details>
<summary><b>Output files</b></summary>

<br/>

| File | Contents |
|---|---|
| `summary.csv` | One row: settings, catches, bites, moves stopped by walls |
| `epoch_summary.csv` | Catches and moves per epoch of 2,000 decisions |
| `simulation_log.csv` | One row per decision: positions, sensory input, output |
| `world_ticks.csv`, `moves.csv`, `run.json` | State of the world at every tick, all moves, all settings; sufficient to replay the run |
| `feeling_log.csv` | Estimated danger and the updates derived from it |
| `timing.csv` | Response time of the network |
| `weights_seed<N>.bin` and its companion files (`#`, `##`) | Complete network state, for `--load-weights` |
| `brain_frames.jsonl` | Energy in every brain at every step (only with `--record-brain`) |

</details>

<details>
<summary><b>Repository structure</b></summary>

<br/>

| Folder | Contents |
|---|---|
| `q/modules/brain/` | The network: propagation, weight updates, derivation of constants from network size |
| `q/card/` | The graphics card implementation, in CUDA Fortran |
| `q/programs/` | Simulation, analysis and laboratory programs |
| `godot/game/` | The world, the animals, the network display, replays |
| `scripts/experiments/` | Experiments over many seeds |
| `researchNotes/` | Theory, methods and results |
| `plans/completed/` | Completed plans with predictions and outcomes |

</details>

---

## Documentation

| Topic | Document |
|---|---|
| Definitions of terms | [GLOSSARY](researchNotes/GLOSSARY.md) |
| Mathematical model and its predictions | [THEORY](researchNotes/THEORY.md) |
| Sequence of operations in one decision | [BAR_STRUCTURE](researchNotes/BAR_STRUCTURE.md) |
| Connections between the brains | [CROSS_FLOW_ARCHITECTURE](researchNotes/CROSS_FLOW_ARCHITECTURE.md) |
| Assignment of reward to routes | [CREDIT_ASSIGNMENT](researchNotes/CREDIT_ASSIGNMENT.md), [credit-trace plan](plans/completed/CREDIT_TRACE_PLAN.md) |
| Derivation of constants from network size | [CONSTANT_SCALING](researchNotes/CONSTANT_SCALING.md) |
| Standard experiments and reference results | [FUNDAMENTAL_EXPERIMENTS](researchNotes/FUNDAMENTAL_EXPERIMENTS.md) |
| Analysis of the current results | [WHY_THESE_RESULTS](researchNotes/WHY_THESE_RESULTS.md) |
| Effect of network size | [BRAIN_SIZES](researchNotes/BRAIN_SIZES.md) |
| Real-time performance (earlier, smaller networks) | [LATENCY_RESULTS](researchNotes/LATENCY_RESULTS.md) |
| Interface for connecting another world | [BRAIN_WORLD_INTERFACE](researchNotes/BRAIN_WORLD_INTERFACE.md) |
| Design principles and project history | [REVIVAL_PLAN](plans/completed/REVIVAL_PLAN.md) |

The project began in Fortran in June 2024 and was ported to q in March 2026. The original implementation remains in the history: `git show c6f1c17:src/programs/cat_mouse_learning.f90`.

Questions, criticism and contributions are welcome through the [issue tracker](https://github.com/Oiubrab/questions/issues).

[Apache License 2.0](LICENSE). The network runs on KDB-X (q) by KX, which is not included and has its own licence; see [NOTICE](NOTICE).
