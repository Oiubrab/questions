# Plan: the brain as one cell (a network of many small learning grids)
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

**Status (2026-12-13):** written, not started. Waiting on the user's decisions in §5. Nothing has been built or run for this plan. Every number below that is not cited is an estimate, and a task replaces it with a measurement.

**Why it exists.** The user (2026-12-13): "what if we're going about this the wrong way? … currently we're looking at this as, well, I have an input and output, and I have a matrix in between, which is essentially a probability engine … we're thinking about that as like a brain, or at least chunks of a brain. But what if actually what we should be doing is thinking about that as like an individual neuron? … we spin up … like 100 of these little what we're calling brains, and we link them up so input goes to the output of one or the output of another, and maybe that itself is randomized, or at least has its own kind of Hebbian process whereby … some inputs will link to other outputs, and that can change … what we're calling the main brain … becomes a single cell … and then the inputs and outputs are like synapses that then connect up. Then we'd have to think of some kind of … system in which we connect these objects up as well, because that will need a little bit more thought." Asked for a plan only, for now. On cell size: "that's just going to be determined by research here and it's also going to be determined by my machine's computational capability and speed."

**How to use this document:** the same rules as the other plans. Tasks are checkboxes (`[ ]` not started, `[~]` partly done, `[x]` done and verified). Tick a task only after its acceptance check passes, and add the date. Every session appends to the Progress Log (§8). Decisions in §5 belong to the user. Follow the stage order: analysis, write-up, plan, build, test. Predictions are written before any run. Claims need ≥ 16 paired seeds, on fresh seeds.

---

## 0. Goal

Today a grid of trinary neurons, with an input row and an output row, is treated as a brain, or since 2026-11-02 as one of four brains. This plan treats that whole grid as **one cell**:
- its **input columns** are the cell's dendrites;
- its **output columns** are its axon;
- its **grid and 4D synapses** are what happens inside the cell: a learned, probabilistic map from which input a unit arrived at to which output it leaves by.

The brain is then a **network of many such cells**, about a hundred to start with. One cell's output ports feed other cells' input ports. Those **links between cells** are the new synapses. They are random to start with, and they learn: links strengthen, weaken and are rewired by a Hebbian process of their own.

**Learning happens at two levels:**
1. **Inside each cell:** the existing rules, unchanged (per-use Hebb, rewards, decay, floor and cap).
2. **Between cells:** a new link layer that learns which cell talks to which.

**Success, in order** (the north star in CLAUDE.md):
1. A cell network that **conserves energy** and whose activity **can stay alive for longer than a bar** (the substrate question, asked of a network).
2. The network cat **heads towards the mouse** in the open world at least as well as today's modular default, on fresh seeds (revival plan §0 measures).
3. The network cat **finds the mouse when it can't see it**, the measure where today's brain fails because it has no memory (obstacles plan §3, OBSTACLES_RESULTS §1).

**What it does not change:** the user's design principles (revival plan §2). Energy is conserved, unconditional per-use reinforcement stays on at both levels, the cell's own rule is today's `.brain.stepNeuron`, and a satiety reward brain whose motivation is to be full keeps its place (§5, decision 6).

## 1. What earlier work says about the idea

- **The modular brain is already a tiny, fixed version of this.** Sight, touch, reward and central are four cells, wired by hand: their outputs feed the central brain's top row through `.mod.transferIn`, and the links never learn. Splitting into brains beat the single brain by 29–83% with walls (OBSTACLES_RESULTS §2). So dividing the grid into cells has helped once already. This plan generalises that split: many cells, generic rather than named, with wiring that learns.
- **The main blocker is memory.** The brain empties within one bar, and learning shortens how long energy stays in it, from about 15 steps to about 8 (OBSTACLES_RESULTS §1, §4.4). Each cell drains downwards, from input to output. A network can have **loops between cells** (A → B → C → A) that a single downward-draining sheet can't have. If loops form and hold energy, that is a memory. This is the network version of the 3D plan's hypothesis H3D (more short directed circuits, so activity circulates). It is the strongest reason to try the idea, and also the riskiest part: unchecked loops could also hold energy forever and flood the brain.
- **Depth hurts learning today.** At 9 central rows the learning signal a choice receives falls as (rows below + 1)^−0.83, upper choices lock in at random, and alignment stays at 0.34–0.47 (CATCH_RATE_PLAN §6.7, CONSTANT_SCALING §9). A chain of cells is a deep brain made of short pieces. Unless rewards reach the links and the upstream cells some other way, the network will have the same problem. Phase D of the catch-rate plan (learning that scales from the output) is the closest existing answer, and its result matters here.
- **A cell is already a matrix in theory.** THEORY.md models a brain as an absorbing Markov chain, and `.theory` computes where an entering unit exits. So each cell's behaviour is an input-port × output-port exit-share matrix (plus a "stays inside" share), and a network is those matrices composed through the links. Questions like "what can a network of such cells represent?" and "where do loops come from?" can be answered with algebra before any run (N1).
- **Cost.** At today's default a bar costs about 1.2 ms: primary propagation 0.35 ms for 12 steps of three brains, so roughly 10 µs a brain-step, and mostly per-step overhead because so few cells are active (revival plan P.7). Inside a busy grid it is about 21 µs per active neuron per step (OPTIMIZATION_NOTES). The machine has 16 cores and 31 GB of memory. A naive estimate: 100 cells × 12 steps × 10 µs ≈ 12 ms a bar, so a 10,000-bar run is about 2 minutes and a 16-seed experiment fits in a few minutes on all cores. That ignores longer bars (signals cross several cells, so more steps per bar), the reward passes and the history buffer (100 bars × every synapse in the network). N2 measures it.
- **Stacking already exists.** `.mod.stack` keeps three brains as one tall array between bars, so every reward, history, decay and save rule works on them unchanged. The same trick scales: all cells stacked into one array, with a link table on the side. That keeps today's reward code usable, and it makes a vectorised step over all cells at once possible (the 3D plan carries P.5c, the synchronous vectorised step).

### Carried over from the balance plan (2027-01-02): many small maps
Signs from short tests (4 cats an arm unless it says 8), made on 2027-01-02 during the balance plan. The code, off by default, and the full tables are on branch `balance` (its plan §1.8, §1.9 and §9) and come to `main` with it.

**What was built:** the central brain's 25 cells for each direction laid out as 25 small maps side by side, each 8 cells wide with a cell for each direction (`--central-maps many`), instead of one map 200 cells wide. It is this plan's idea in its simplest form, many small networks in place of one large one (the user saw that). It lacks the rest: the maps share one grid, so energy can drift into the next one; there are no links between them, nothing that learns to link, and no loops.

| 204 columns, lessons at full size | Last 500 before the legs are reversed | 3,000 moves after |
|---|--:|--:|
| one map, 100 rows | 114 | 0 |
| **many maps, 5 rows** (8 cats) | 138 | **124** |
| many maps, 12 rows | 100 | 102 |
| many maps, 32 rows | 20 | 62 |

- **For the idea:** small units relearn what one wide brain can't, because every way out is near every way in.
- **A unit has a natural depth.** Energy drifts 1.35 × √rows columns sideways (THEORY.md §13.2). In a map 8 wide that blurs all directions by 32 rows. So a cell's width and depth go together: N1 can work out which shapes keep a direction and still reach every way out.
- **Depth belongs to the chain, not to the cell.** The user wants a deep brain, where patterns have room. Shallow cells linked one behind the other would be one. Whether lessons reach back along such a chain is §4's second risk, and the maps say nothing about it.
- **Today's brain is starved** (N4's "flooded or starved"). 6 to 10 units a move leave a central brain of 20,400 cells. With 10 units inside, a unit spends 0.25% of its steps with another; with one at every entrance, 4% (`scripts/probes/units_meeting.q` on `balance`). **The user's intent (2027-01-02):** units should meet often enough for patterns to form, and not so often that it is chaos. Small cells that links feed together, and loops that keep energy, are two ways there. Measure how often units meet in N4.

## 2. Design

### 2.1 The cell

A cell is today's grid: R rows × C columns of trinary neurons with 8×8 direction synapses, an input row with `inLen` ports and an output row with `outLen` ports. Inside, it runs `.brain.stepNeuron` unchanged.

**Cell size is not chosen here.** As the user said, it is set by **research** (N1, N4: what a cell of a given size can hold and compute) and by **this machine's speed** (N2: what a network of a given size costs per bar). N2 and N4 produce a *feasible region*: the cell sizes and cell counts that fit the user's time budget (§5, decision 1) and still learn. The size is picked from that region and written in §6. Candidates range from today's 3×12 with 8 ports down to tiny cells (for example 3×5 with 2–4 ports, the reward brain's size).

**Ports and columns:** today's 12 columns are 8 directions plus margins. A small cell has fewer ports, so the meaning of a port changes. It is no longer "move direction k", just "output k of this cell". Only the motor cells (§2.4) keep a direction meaning.

### 2.2 The links

A link joins one output port of cell A to one input port of cell B. When a unit leaves A's output row by that port, it enters B's input row at the matching column at the next step, with an incoming direction label (as `.mod.transferIn` does today).

Two candidate designs for routing, to be chosen (§5, decision 2):
- **(a) Point to point.** Each output port has exactly one target port at a time. Rewiring moves the target. Simple and cheap, and each link is either there or not.
- **(b) Weighted choice, the same rule as inside a cell.** Each output port has a weight to each of several candidate target ports, and a leaving unit picks its target with probability proportional to the weights, exactly as a neuron picks its outgoing direction now. Then the network is **self-similar**: the same usage-weighted probabilistic choice, conserved and reinforced, at both levels. This is closest to the user's "its own kind of Hebbian process".

In both designs a unit is never copied or created: it goes to exactly one place, so energy is conserved across the network. **Overflow:** today a unit that arrives at a full cell is lost (`.mod.transferIn` counts it). Losing units breaks the network's energy accounting. The choices are to keep losing them and count it, to send them to another port, or to hold them until there is room (§5, decision 3).

### 2.3 How links learn

Proposed, to be decided (§5, decision 4). Every rule reuses the rules cells already have, so there are no new kinds of rule, only a new place to apply them:
- **Per-use Hebb:** a link that carried a unit this bar is strengthened, unconditionally. This keeps the property the user wants (the system can retool and be creative) at the link level too. CLAUDE.md: don't remove unconditional usage reinforcement.
- **Reward credit:** the link-usage flags go into the same history buffer as synapse usage (`su`, `hist`), so tactical and strategic rewards and punishments reach the links that carried the rewarded or punished traffic, exactly as they reach synapses.
- **Decay** towards the floor, as for synapses.
- **Rewiring (design a), or pruning and regrowth (design b):** a link that stays at the floor for long enough is moved to a random new target. This is the slow structural change: "some inputs will link to other outputs, and that can change".
- **Starting wiring:** random. The options are uniform random, local (cells placed on a sheet, linked mostly to neighbours), or layered (inputs towards outputs, with some backward links allowed) (§5, decision 5).

Every new number (link weights' range, rewiring threshold and period, fan-out, the start wiring's parameters) is a flag or environment variable with its default documented. That is the no-hard-coded-values rule, and where possible these values are derived from the network's configuration, as Phase R does today.

### 2.4 The outside world

- **Sensory cells:** the vision slice (8 columns, mouse label 7, dog label 6), the 8 whiskers and the satiety input each enter the input row of one or more designated cells. With small cells, one sense may need several cells side by side.
- **Motor cells:** the outputs of designated cells drive the 8 move directions, through the angle wiring as today.
- **Everything else** is hidden cells, which start with no job. They become whatever the links make them.
- Whether the sense and motor cells are fixed or also chosen by learning is decided later. Fixed comes first.

### 2.5 Time

All cells step together. One network step is: every cell runs one propagation step, then every link moves the units that left output rows this step into their target cells' input rows. A unit crossing k cells therefore needs at least k cell-depths of steps. **Steps per bar** must grow with the network's depth from sense to motor cells, as Phase R derives it from depth today (`.scale`). The reward brain runs twice per step as now, unless it becomes an ordinary cell (§5, decision 6).

### 2.6 The control: today's brain as a network

The first engine test is **a network that reproduces today's default brain exactly**: four cells (sight 3×12, touch 3×12, central 3×12, reward 3×5), wired as `.mod` and `cat_mouse.q` wire them now, with link learning off. It must match the golden digest bit for bit. That proves the engine is faithful before anything new is tried. After that, every result compares like with like.

## 3. Tasks

- [ ] **N0 Decisions** (§5).
- [ ] **N1 Analysis note** (`researchNotes/CELL_NETWORK_ANALYSIS.md`), before any code. Algebra and `.theory` only, no simulation runs:
  - a cell as an input-port × output-port exit-share matrix, measured with `.theory` on today's trained and untrained 3×12 brains and on smaller sizes: how sharp a map a cell of each size can learn, and how much energy stays inside it per bar;
  - a network as composed matrices: when loops between cells hold energy (the spectral radius of the composed matrix including links), and what stops runaway accumulation;
  - credit assignment across links: how a reward at the motor cells reaches links k cells upstream, using the attenuation law from CONSTANT_SCALING §9, and whether Phase D's correction carries over;
  - the predictions for N4–N6, written here before those tasks run.
  *Accept:* the note exists, each claim is tagged by evidence level as in THEORY.md, and its numbers are reproduced by a script under `q/programs/analysis/`.
- [ ] **N2 Cost and feasibility on this machine** (measurement only, no learning question). Time per network step and per bar against cell size (from 3×5 to 3×12, plus one larger), cell count (4, 16, 64, 100, 256), activity level and link design; memory use of the history buffer; the gain from the stacked or vectorised step. Single runs and 16 in parallel, since parallel runs share cache and memory bandwidth (OPTIMIZATION_NOTES).
  *Accept:* a table in §6 and a **feasible region** (cell size × cell count) for the user's budget (§5, decision 1), written into §6 **before N4 starts**.
- [ ] **N3 Network engine** (`q/modules/brain/network.q`, `.net`): cells stacked in one array (generalising `.mod.stack`), a link table, the network step (§2.5), and link usage flags in `su`/`hist`. No link learning yet.
  *Accept:* new tests in `q/tests/test_network.q`: energy conserved across any random network (with overflow counted, per decision 3); **the four-cell network reproduces today's default run, matching the golden digest** (§2.6); `.brain.stepNeuron` unchanged; `q/tests/run_all.sh` passes.
- [ ] **N4 Link learning in the lab, without the cat.** Implement §2.3 as decided. Run networks in the substrate-lab style (`substrate_lab.q` measures) with steady input and no world: does activity persist past a bar, do loops form and then reorganise under decay, is the network flooded or starved, and how do cell size and count change this (inside the feasible region).
  *Accept:* §6 reports persistence (steps a unit stays inside), circulating flux and the energy over time for each setting, against N1's predictions. A setting with persistent but not runaway activity is found, or it is shown that none exists in the region.
- [ ] **N5 The network cat, open world.** Attach the sense and motor cells (§2.4) and run against today's default on fresh seeds (≥ 16, 10,000 bars), paired with `compare.q`, plus re-learning (`relearn_experiment.sh`). Predictions written first, in N1.
  *Accept:* a results table in §6 with CIs: alignment, seeds ≥ 0.7, catches, acquisition time, spontaneity and re-learning. The network passes if it is **not significantly worse** than the default on alignment and catches. It is better only if a CI excludes 0.
- [ ] **N6 Hidden mouse and obstacle worlds.** `world_experiment.sh` with the network arm, against the default and the `reactive` and `persist` baselines, in all 9 worlds. Memory probes: `--log-state`, `decode.q` (can last-seen position be decoded from the state?) and carry-over between bars.
  *Accept:* §6 reports the scores and the decoding result. **The test that matters most:** does the network beat `reactive` in blink worlds, the gap that a memory would close (persist beats reactive 64.8 to 59.0 in blink 20:20, OBSTACLES_RESULTS §4)?
- [ ] **N7 Sizes and wiring inside the feasible region.** With N5–N6 working: cell size, cell count, link design, start wiring. This sweep could be handed to the evolutionary search (`EVOLUTION_PLAN.md` (branch `evolution`), Level 3: structure genes).
  *Accept:* §6 gives which size and wiring is chosen and why, with paired results on fresh seeds.
- [ ] **N8 Write-up and adoption.** `researchNotes/CELL_NETWORK_RESULTS.md` (the OBSTACLES_RESULTS pattern). If the user adopts the network as the design (§5, decision 7), it becomes the **default, not a flag** (CLAUDE.md: design principles go into the default): update the golden digest, revival plan §2, BAR_STRUCTURE.md, README, CLAUDE.md and the viewer.

## 4. Risks

- **Flooding or starving.** Loops can hold energy forever, or the network can drain like today's sheet. Pressure control (the drain at p > 0.1, the meta throttle at p ≥ 0.3) never engages today, and in a network it may have to. N1 and N4 are the guard.
- **Credit doesn't reach far enough.** Depth hurts learning today (§1). A network that is deep from sense to motor cells may learn nothing upstream. N1 checks this on paper first, and Phase D's result bears on it.
- **Cost.** More cells, more steps per bar and a bigger history buffer. The feasible region (N2) keeps experiments within the user's budget. Vectorising the step (P.5c, in the 3D plan) is the main lever if it is too slow.
- **Too many new free values** (link range, fan-out, rewiring threshold and period, start wiring). Each one is a flag with a documented default, derived where possible, and the evolutionary search can tune them later.
- **A moving baseline.** The catch-rate plan's Phase D may change the default before this starts. Compare against whatever the default is when N5 runs, and record the commit.
- **No gain in the open world.** Plausible, since the open world is already solved at 16/16 seeds ≥ 0.7. The real test is N6, the hidden mouse. A null in the open world with a gain in blink still counts.

## 5. Decisions for the user

1. **The time budget, which sets cell size and count.** You said cell size will be set by research and by what this machine can do. What is the most you want one 16-seed, 10,000-bar experiment to take: about the same as today (minutes), up to an hour, or overnight? N2 turns that into the feasible region.
2. **Link routing:** (a) point to point, rewired over time; or (b) weighted choice, the same rule as inside a cell (§2.2). **Recommendation: (b)**, since it is the same rule at both levels and fits "its own kind of Hebbian process", with (a) as the cheaper fallback if N2 says (b) costs too much.
3. **Overflow at a full cell:** keep losing the unit and count it (as today), send it to another port, or hold it until there is room? **Recommendation:** count it first (it matches today, so §2.6 can match the digest), and measure how often it happens in N4 before changing it.
4. **How links learn:** per-use Hebb, reward credit through the history buffer, decay, and rewiring or pruning (§2.3). All of them, or a subset to start with? **Recommendation:** all four, because each one already exists for synapses, and per-use Hebb is required by your earlier principle.
5. **Starting wiring:** uniform random, local (cells on a sheet, linked mostly to neighbours), or layered from inputs to outputs with some backward links? **Recommendation:** layered with some backward links first, since that gives a known path from senses to motor cells plus room for loops. Uniform random as the second arm.
6. **The reward brain:** does it stay a special cell outside the network, with its satiety input and its strategic role, or become an ordinary cell inside it whose input is satiety? **Recommendation:** keep it special at first, so only one thing changes at a time.
7. **What happens if it works:** does the network become the default design, replacing the four-brain model? CLAUDE.md says a design principle you state goes into the default, not behind a flag. For now this plan treats the network as an experiment you asked to explore, measured against the default, and N8 adopts it only with your agreement.

## 6. Results

None yet.

## 7. Later ideas (not tasks)

- **Cells that differ:** different sizes, or cells with different settings (decay, temperature), like different neuron types.
- **Growing the network:** cells are added where traffic is high and removed where it is idle (neurogenesis and pruning).
- **Cells of cells:** a network of networks, the same idea applied once more.
- **3D:** cells placed in 3D space with local links, which joins this plan to the 3D plan.
- **Evolving the wiring rules** rather than only the numbers (EVOLUTION_PLAN Level 3).

## 8. Progress Log

### 2026-12-13: plan written
- The user proposed treating today's grid (input, probabilistic matrix, output) as a single cell, and building the brain from about a hundred such cells, linked output to input by connections that start random and learn by their own Hebbian process. They asked for a plan only, and said cell size will be set by research and by this machine's speed.
- Written: the cell and link design (§2), with two routing options and the four-cell control that must match the golden digest; tasks N0–N8 in stage order (analysis note, cost and feasibility, engine, link learning in the lab, open world, hidden mouse, sizes, adoption); risks; seven decisions.
- Nothing built or run. Waiting on §5.

### 2027-01-02: findings carried over
- The balance plan had built the simplest form of this plan's idea and measured how seldom units meet; both are in §1. Nothing was built or run for this plan itself. The decisions in §5 are still open.
