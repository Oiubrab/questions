# Plan: a big brain (100 × 100) that works, fast enough for the game

> **Status (2026-12-28): completed.** The default brain has a central brain of 100 × 204 that learns, uses its room, keeps up with the game and has been through both fundamental experiments (Stage G; results in [BRAIN_SIZES.md](../../researchNotes/BRAIN_SIZES.md), [WHY_THESE_RESULTS.md](../../researchNotes/WHY_THESE_RESULTS.md) and [FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md) §10). S.11 and S.12 weren't needed: their goals were met without them. F.11 became a plan of its own (`sight-sorting`). The first version of this plan (`git show 4be717d:plans/current/BRAIN_SIZES_PLAN.md`) set out to document what each size does. The predictions in §5 were written before any cat was raised at a new size.

## 0. Goal

The user (2026-12-27): "the whole point of this is to generate complexity within the brain so that it starts to think for itself. And that's not going to happen with a 12 by 5 matrix." And: "If we could get a 100 by 100 central brain to work and also be efficient enough … in a reasonable time for the game, for each game step, that would be amazing. That would give so much space for all sorts of complexities to rise up." In the end "this system should be able to handle thousands, or eventually millions and billions of these cells. Maybe not on this particular machine."

This is also the unfinished half of the credit-trace plan. Its goal 2 was that a 9-row brain learns to aim. The deeper brains were dropped from its test to finish it, so nobody knows yet whether rewards that follow the energy let a deep brain learn.

**Done when a central brain of at least 100 × 100:**
1. **keeps up:** 99% of moves take under 20 ms (the game's 50 moves a second), everything included;
2. **learns:** on 16 fresh paired seeds in the open field, its aim is within 0.05 of today's brain and it makes at least 0.9 of its catches, given as long a life as it needs (the length is reported);
3. **uses its room:** more of it is at work than in today's brain, and different conditions (mouse alone, wall near, dog near, nothing in sight) take different routes through it (§4);
4. **has been through both fundamental experiments** beside today's brain.

And: every brain's size is a setting, with a note on what each does; and we know what a graphics card would give and at what size it starts to pay.

**And the machine is used, all of it** (the user, 2026-12-27): "creating an incredibly efficient system that uses all of the processing power of this machine, of any machine to be honest, to be able to run larger brains … can a large enough brain actually run on this one machine?" q runs the small brains and decides every lesson; the big brain lives on the graphics card, in a q module of our own written in Fortran.

If 100 × 100 can't be made to learn, the plan still ends with an answer: the largest size that does, and what stops the next one.

## 1. The sizes today

| Brain | Rows × columns | Can be changed now |
|---|---|---|
| Sight, one for each eye | 3 × 100 | columns, by the number of receptors |
| Touch | 3 × 12 | no |
| **Central** | **5 × 44** | rows (`--central-rows`); columns follow the eyes' outputs |
| Speed | 3 × 57 | follows the central brain |
| Reward | 3 × 5 | no |

- **So the central brain is wide and shallow already.** What is missing is depth.
- **The width comes from the 1-to-1 rule** (the user, 2026-12-26): each output that enters a brain has a cell of its own there. Two eyes with 16 outputs each and 8 whiskers need 40 cells, and 4 are margin.
- **"100 wide" is 108 here** (decision 1). The eyes' outputs go in eights: 48 each gives 12 + 96 = 108 columns, all of them used. It also gives each eye 48 directions in place of 16.

## 2. What is known

### 2.1 Speed (measured 2026-12-27, commit `b8bdf50`)

One life of 250 moves for each size, two or three at once, `--lockstep --tick-rate 10`, seed 901. Thinking time only (`--timing-log`). This says nothing about learning.

| Central brain (columns × rows) | Steps a move | Median | 90% under | The signal measurement, every 100 moves |
|---|---|---|---|---|
| 44 × 5 (today) | 15 | 0.6 ms | 1.5 ms | 0.1 s |
| 44 × 16 | 36 | 0.9 ms | 2.4 ms | 0.1 to 0.2 s |
| 44 × 32 | 72 | 1.6 ms | 3.9 ms | 0.5 to 0.9 s |
| 44 × 100 | 232 | 7.8 ms | 15 ms | 3.7 to 4.0 s |
| 108 × 5 | 15 | 1.2 ms | 5.2 ms | 0.2 s |
| **108 × 100** | 231 | **21 ms** | 44 ms | switched off for this run |

**So 100 × 100 is close to keeping up already, on the processor, and two things hold it back:**
1. **Random numbers that are never used.** Each move draws one for every cell at every step, 7.6 million at 108 × 100, though only a handful of cells hold energy. Drawing that many took 17 ms on its own, so most of the 21 ms. (`.kernel.steered`: `(steps*n)?1f`.)
2. **The signal measurement** (`.scale.netSignal`, Phase D) works in q through every route of every cell, up to 600 times. At 44 × 100 it stops the brain for nearly 4 seconds.

A third is waste: every brain is padded to the widest one in the stack, and at 108 × 100 that is a sight brain 292 wide.

**Memory:** q peaked at 0.1 GB for today's brain and 1.6 GB for 108 × 100, over 200 moves. The licence allows q 16 GB in all, so at most about 10 big lives at once, fewer if they grow with age.

### 2.2 Learning (the likely limit)

1. **The lesson fades with depth.** A choice high up changes where a unit leaves less and less, because the undecided rows below scramble its path again. The signal falls as (rows below + 1)^−0.83 ([CONSTANT_SCALING.md](../../researchNotes/CONSTANT_SCALING.md) §9.2, measured to 9 rows). Carried on to 100 rows it would be 0.02 at the top.
2. **Lessons get stronger with depth, wrongly.** One lesson multiplies a weight by a factor that grows with the steps in a move (`STEP_MULT`, `synapses.q`). In log weight one punishment is 0.5 today, 1.0 at 16 rows, 3.0 at 50 and **6.1 at 100**, where it divides a weight by about 430. The whole range from floor to cap is 9.9. Two lessons and a route is at the end of its range: no averaging over luck is left. This would wreck a deep brain by itself, and it is a constant, not a law.
3. **Before credit trace, 9 rows reached an aim of about 0.5** (0.51 with Phase D) against 0.86 at 3 rows; 6 rows were as good as 3. That was another brain, so it is a warning and not a measurement of this one.
4. **What credit trace changed:** which energy a lesson reaches, and a look-back over the whole hunt, up to a minute. It doesn't touch point 1 or point 2.
5. **Unlearning** (relearn plan §1.2, 4 cats): born with reversed legs, 8 and 12 rows did no better than 5.

### 2.3 Room isn't activity

**A big brain is nearly empty.** After a move, 2 units were left in today's brain, 2 in one of 44 × 100, and 8 in one of 108 × 100, which has more eyes to feed it. The brain's energy is what its senses send, so more cells alone give more empty cells. Learning also carves short ways out (OBSTACLES_RESULTS.md §4.4). Complexity needs room **and** energy that stays or keeps coming, and Stage D is about that.

### 2.4 q and Fortran together (measured 2026-12-27; code in `scripts/probes/fortran/`)

**The licence.** KX's own GPU module is installed, and loading it fails with "license must include 'gpu' feature flag" ([an add-on](https://code.kx.com/kdb-x/modules/module-index.html)). q's own threads are limited to 4 a process by this licence. **Neither limits code of our own that q calls.**

**It works, with no C between them.** nvfortran 26.11 builds a library that q loads as it loads `think.c` today:
- CUDA Fortran, called from q: right answer, 0.09 ms there and back (`hello.cuf`).
- **One Fortran source runs on the card or on every core** (`do concurrent`, built twice). Both gave the same energy and the same fingerprint of all the weights at three sizes: the random numbers are worked out from the cell, the step and the seed, so it doesn't matter who gets there first.
- **The brain stays on the card between q's calls.** q sends what enters the top row and gets the bottom row back.

One sheet, every neuron moving at once, choosing by its weights and strengthening by use, energy conserved exactly in every closed run (`live.f90`). A whole move, called from q:

| Columns × rows | Cells | Steps a move | Graphics card | 8 cores |
|---|---|---|---|---|
| 44 × 5 (today's) | 220 | 15 | 0.6 ms | 0.2 ms |
| **108 × 100** | 10,800 | 231 | **6.8 ms** | **8.7 ms** |
| 200 × 200 | 40,000 | 464 | 12.8 ms | not run |
| **1,000 × 100** | 100,000 | 232 | **9.8 ms** | 70 ms |
| **60,000 × 16** | 960,000 | 36 | **7.4 ms** | not run |

(464 steps for 200 rows is today's rule carried on; the rule itself stops looking at 400.)

**What it says:**
1. **By these times, 100,000 cells, 100 deep, can think within a game move on this machine. So can a million cells, if they are 16 deep.** Today's central brain has 220.
2. **Small brains belong on the processor.** At 108 × 100 the two are about equal; the card pulls ahead from there, 7 times at 100,000 cells.
3. **The card hardly notices how full the brain is** (1% or 25% of 10,000 cells: 29 µs a step both). So a fuller brain (Stage D) costs little there.
4. **In small brains most of the card's time goes on starting work:** about 30 µs a step whatever the size up to 10,000 cells. Started without waiting, one piece of work took 2 µs in the first trial, so there is room to improve.

**What it doesn't say:** this is a trial of the step, not a brain. It has no eyes, outputs, lessons, trace, downward pull or several brains in a chain. One pass over all weights, which a lesson costs at most, took 0.03 ms at 108 × 100, 0.2 ms at 1,000 × 100 and 2 ms at a million cells.

**And plain q does the same step well, now that it is whole-array work** (the user: q "is really good at … handling matrices, so it shouldn't just conduct"). While neurons took turns, q had to visit them one by one, which is why the step was moved to C. All at once, one thread of q, per step:

| Columns × rows | How full | Plain q | Fortran on the card |
|---|---|---|---|
| 44 × 5 | 2% | 22 µs | about 40 µs |
| 108 × 100 | 1% | 68 µs | 31 µs |
| 1,000 × 100 | 1% | 663 µs | 57 µs |
| 1,000 × 1,000 | 25% | 80,000 µs | 515 µs |

q's cost follows the energy, the card's the number of cells. q's own 4 threads made no difference here.

**What KX's module would cost:** no public price; an add-on, by request (devrel@kx.com). KX names data-centre cards only. **We write our own small module instead,** from scratch, with what a brain needs. A general one would be a large job, and too slow here: one step is some 90 small array operations, and each costs about 2 µs to start.

### 2.5 What sets the limit

| | A cell needs | A million cells |
|---|---|---|
| Weights | 256 bytes | 256 MB |
| Routes used, one bit each, for the 500 moves the game keeps | 4,000 bytes | 4 GB |

- **Memory:** about 6.9 GB of the card is free. Weights alone would allow some 25 million cells; the history is what fills it, so in a nearly empty brain it is kept as a list, as now.
- **Depth is the harder wall.** Energy moves one cell a step, so thinking time grows with height, however fast the machine: 100 rows take 232 steps, and 1,000 would take about 2,300. **Very large brains have to be wide, or many brains side by side with links between them** (`cell-network`), and not one tall sheet.
- **A billion cells** need 256 GB for weights alone: several large cards, with the brain divided over them.

### 2.6 All at once is closer to the original than taking turns

The first version of this plan said that neurons have taken turns since Fortran. **That was wrong.** In the user's Fortran (`git show c6f1c17:src/modules/brain_module.f90`) every neuron acts on its state at the start of the step, and the neurons run on all threads in no fixed order; only the claim on a place in the next cell is made one at a time. Taking turns, in reading order, each seeing the moves before it, came with the port to q in March 2026. It has a fault of its own: energy piles up on the left (finding F19 of the revival plan).

## 3. Design

1. **Each brain has a home that suits its size.**

   | q, on the processor | Fortran, on the graphics card (`.card`) |
   |---|---|
   | the small brains: eyes, touch, speed, reward | the big central brain: its energy and its weights |
   | which lesson, for which routes, how strong; the trace, the history, the constants | carrying a lesson out: these routes times these factors |
   | messages, logs, analysis, experiments | decay and the signal measurement of its own weights |
   | the same rule in plain q for any brain, which is also what the card is checked against | |

   - **Energy only goes one way,** senses → central → speed, so a move needs one handover down and one back: a list of which unit enters which cell at which step. The eyes' whole move is done before the central brain's begins, with the same result as step by step.
   - **One owner.** Each brain's energy and weights are in one place, and only that side changes them. To save, both finish the move and hand over their part.
   - **Every lesson is one operation:** weight = round(weight × factor) + term, between floor and cap, for a list of routes. q works out the list and the factors as it always has, so no rule of learning is written twice.
   - **Nothing depends on rounding or on who gets there first.** The step and decay use whole numbers only, and the random numbers come from the seed, the step and the cell. So q and the card must agree exactly.
   - **No neuron can hold more than 2 units** (the user's condition for moving all at once). A cell counts its free places from its state at the start of the step and lets in at most that many; a unit leaves its cell only if it was let in.
   - **The module is q's to use like any other:** `.card.put`, `.card.think`, `.card.amend`, `.card.fade`, `.card.get`. An operation is added when a brain needs it, and tested against plain q.
   - **`--card auto|none|central|all`** says where the brains live: all in q, the central one on the card, or all on the card. *auto* (default): all on the card from 2,000 cells (`--card-from`), else in q.
   - **`think.c` is gone** (S.6, 2026-12-27; last in commit `e7af7ff`).
   - **As built (2026-12-27): with everything on the card a big brain is fastest,** because handing over between q and the card costs more than the card's thinking about the small brains (§9). So q is home to small animals, does the lessons, trace, logs and reward brain for all of them, and is the rule the card is checked against; the split of the table above remains as `--card central`.
2. **Lessons of a size that doesn't depend on the steps.** One lesson's log-step is held at today's value whatever the depth, by a rule in `.scale` (revival plan §2 point 10: constants follow from the brain).
3. **If the signal still fades, shorten the way.** In this order, each a setting:
   - (a) **senses enter at several depths,** each by cells of its own, so that shallow and deep ways exist side by side;
   - (b) **routes that skip rows** (the option 4 of CONSTANT_SCALING §9.5);
   - (c) **several shallow brains in a chain** in place of one tall one, each with its own outputs judged. This is the step towards `cell-network`.
4. **The look-back is already long enough:** the hunt since the last meal, up to 600 tenths of a second, with the reach set by the reward brain (a third, two thirds or all of it). The user's 30 to 40 moves are inside that.
5. **Room gets filled by energy, not by rules.** More receptors, a weaker downward pull, and ways back up from the bottom to the top. Nothing tells the brain what to use the room for, and no input names a thing (CLAUDE.md).

## 4. How it is judged

- **The simple goal:** aim, catches, moves needed to learn.
- **The greater goal,** with measures that exist (`.strat`): plan, settling, own ways, variety. And how long energy stays (`fundamental.sh`, stage `dark`).
- **Is the room used?** New, built in S.10:
  - *share at work:* the cells that carry half and nine tenths of the traffic, as a number and as a share;
  - *ways apart:* how different the routes used are between conditions (mouse alone, wall near, dog near, nothing in sight), against two halves of the same condition. The conditions are named only in the analysis; the brain is told nothing.
- **Worlds:** open field and 6 walls for the screens, both fundamental experiments at the end. `--lockstep --tick-rate 10`.
- **Seeds:** screens on 501–508, decisions on 601–616, the final test on 617–632 (501–556 were partly used by S.6 and S.6b). Many arms are compared, so a surprise counts only on fresh seeds.
- **Length:** 16,000 moves; an arm still rising by more than 0.03 of aim over its last quarter is run again at 48,000 beside today's brain, so that slow isn't mistaken for unable.

## 5. Predictions (2026-12-27, before any cat was raised)

| | Prediction | Wrong if |
|---|---|---|
| BS1 | With Stage A, 108 × 100 takes under 8 ms a move at the median and passes goal 1 | the median is over 12 ms, or 1% of moves are over 20 ms |
| BS2 | As it stands, today's brain stops learning to aim (below 0.7 in the open) somewhere from 12 to 24 rows; at 100 it is below 0.3 | 32 rows reach 0.7, or 8 don't |
| BS3 | Lessons of a fixed size add at least 0.1 of aim at 32 rows | the interval includes 0 |
| BS4 | They aren't enough at 100 rows: aim stays under 0.7 until the way is shortened | 0.7 with them alone |
| BS5 | Width alone (108 × 5 against 44 × 5) changes catches in the open by less than 10% | more than 10%, interval clear of 0 |
| BS6 | A 108 × 100 brain that learns uses under 5% of its cells for nine tenths of its traffic | over 10% |
| BS7 | *(Rewritten 2026-12-27, after §2.4's trial.)* With the central brain on the card and the rest in q, 108 × 100 takes at most twice the trial's time (14 ms on the card), and 1,000 × 100 keeps up with the game on the card and not on the cores | over 14 ms, or 1,000 × 100 fails goal 1 on the card |
| BS8 | Moving all at once leaves the aim and catches of today's brain where they are | an interval that excludes 0 |

For the verdict (S.16), added 2026-12-27 after S.8 to S.10 and the confirmation, before its cats were raised. Big: 108 × 100. All per 1,000 moves, last quarter of a stage, big less today.

| | Prediction | Wrong if |
|---|---|---|
| BS9 | The big brain catches more in the open field and no more with 6 walls | the open interval includes 0, or the walls one excludes it |
| BS10 | At least 2 of 16 big cats raised among 6 walls end stuck at one (blocked in over 80% of moves); none of today's | fewer, or 2 or more of today's |
| BS11 | Raised in the open, the big cat falls further than today's when walls come, because its eyes are then full for the first time | it keeps as large a share of its catches |
| BS12 | Neither unlearns: with its legs reversed each stays under a tenth of its catches to the end | either passes a tenth |

I'm least sure of BS11: a cat that has learned to steer may get off a wall that a newborn can't.

BS2 and BS4 are guesses from the old brain's fading. I'm least sure of BS4.

## 6. Tasks

**Stage A: a home for each brain** (q and Fortran)
- [x] **S.0 Can q and nvfortran work together, and how far does this machine go?** (2026-12-27) Yes: §2.4.
- [x] **S.1 The rule, all at once, in q** (`.sync`, `q/modules/brain/together.q`): every neuron chooses by the state at the start of the step; places are given out in random order. In the substrate lab too. `--rule turns|together` until S.6. (2026-12-27) *Accept:* no cell ever above 2 or below 0, proved for every case of one cell and tested on full brains; energy conserved exactly within and between brains; routes chosen as often as their weights say; the lab's regimes compared with taking turns, and the pile on the left (F19) gone.
- [x] **S.2 The card's module** (`.card`; `q/card/`): keep a brain, think a move, get it back. (2026-12-27) *Accept:* the same energy, ways in, weights, routes used and outputs as S.1's q, bit for bit, on small, full and big brains; built at the start when missing, like `think.c`.
- [x] **S.3 Learning on the card:** every lesson as one operation, decay, and the brain as a whole with its central brain on the card. (2026-12-27) *Accept:* on recorded lives with walls, dogs and catches, the same weights at the end wherever the central brain lives; no copy of the weights in an ordinary move.
- [x] **S.4 The slow parts at 108 × 100:** the signal measurement on the card, spread over moves; the trace (going back along the routes used). (2026-12-27) *Accept:* the measurement agrees with `.scale.netSignal` to 10⁻⁵; the same trace as `.trace.pulls`; no move held up by more than 2 ms.
- [x] **S.5 Choosing the home, saving, loading.** (2026-12-27) *Accept:* weights round-trip between homes; without a card, or without nvfortran, the run says so and goes on in q.
- [x] **S.6 Is it still the same cat?** (2026-12-27) Today's size, all at once against `think.c`: 16 paired seeds, open and 6 walls, and the stage `body`. Then steering and the brain view under the new rule. *Accept:* every interval for aim and catches includes 0, or the user has seen what changed; then new golden digests, `--rule` and `think.c` go.
- [x] **S.6b A direction for every output cell** (2026-12-27) (the user, 2026-12-27: "we can add more than 8 directional output cells in the direction output vector ... with a brain as big as this"). Today 40 output cells (88 at 108 wide) share 8 directions. Each gets its own, evenly round the circle in the order the cells lie; the heading stays the average of all that left, and each cell's routes learn from that cell's own direction. `--move-directions 8` gives the old way. *Accept:* energy leaving by one cell alone moves the cat that cell's way; with 8 the brain is unchanged, byte for byte; 16 paired seeds, open and 6 walls, against 8, and the user sees the result.
- [x] **S.6c A brain for every output** (done 2026-12-27; the user, 2026-12-27: "we have intermediate brains between raw inputs and the general brain. We should have intermediate output brains as well, between the general brain and the direction, and the general brain and speed, and whatever other outputs we will have"). The speed brain is one already. New: a direction brain beside it, 3 rows, with an output for every direction of S.6b below it. In general: a list of output brains, each fed by cells of its own along the central brain's bottom edge, as each sense has cells of its own along the top. A lesson about the way teaches the direction brain and what led to it, a lesson about the pace the speed brain (as now). How the energy is shared: decision 6. *Accept:* energy conserved across all of them; a third output brain can be added in a test by one more entry in the list; 16 paired seeds, open and 6 walls, against without, and the user sees the result.
- [x] **S.7 Time and memory:** (2026-12-27) every size of §2.1 and §2.4 with the whole brain, 2,000 moves; one real-time life in the game at 108 × 100; how many big lives run side by side. *Accept:* goal 1 passed, or the rest of the time accounted for; the largest brain that keeps up, at 16, 32 and 100 rows; BS1, BS7 and BS8 scored.

**Stage B: where does learning break?**
- [x] **S.8 The ladder:** (2026-12-27) 5, 8, 12, 16, 24, 32, 50, 100 rows at 44 columns; then 5 and 100 rows at 108, and 16 rows at 1,036 (512 directions for each eye) if S.7 says it keeps up. Open and 6 walls, 8 cats. *Accept:* the curve of aim and catches over depth and over width, with the moves needed; BS2 and BS5 scored.

**Stage C: a deep brain that learns**
- [x] **S.9 Lessons of a fixed size** (2026-12-27) (§3 point 2), punishing and rewarding. *Accept:* a test that a lesson's log-step is the same at every depth; today's brain unchanged; the ladder again from 12 rows up; BS3 and BS4 scored.
- [x] **S.10 Is the room used?** (2026-12-27) The two measures of §4, in `q/modules/analysis/`. *Accept:* right on made-up traffic whose answer is known; run on the brains of S.8 and S.9.
- [x] **S.11 Shorten the way** *(not needed: lessons of a fixed size (S.9) alone took 108 × 100 past goal 2; 2026-12-27.)* (§3 point 3), if S.9 leaves 100 rows below goal 2. One option at a time, in the order given, stopping at the first that passes. *(user)* The user sees S.8 to S.10 first (decision 4). *Accept:* goal 2, or a clear reason why none does and the largest size that does.

**Stage D: a full one**
- [x] **S.12 Energy for the room:** *(not needed for goal 3: 46% of the cells carry nine tenths of the traffic (S.10); 2026-12-27.)* 16, 48 and 96 directions for each eye; the downward pull at 1, 0.5 and 0; ways back up. On the brain of Stage C. *Accept:* goal 3 or a clear reason why not; what each costs in catches; BS6 scored.

**Stage E: every size a setting** (from the first version of this plan)
- [x] **S.13 Settings** (2026-12-27) for rows and columns of the sight, touch, central, speed and reward brains, in the game and on the command line, each refusing what the 1-to-1 rule or the geometry rules out, in plain words. The reward brain's levels between starving and full follow its width. *Accept:* a test for each setting and refusal; today's brain unchanged; sizes recorded in `brain_summary.csv`.
- [x] **S.14 The start panel and the brain view** (2026-12-27) at any size, up to 108 × 100. *Accept:* the panel's numbers reach the brain; screenshots at 44 × 5, 44 × 32 and 108 × 100 with nothing cut off; a 108 × 100 brain watched for 60 s without losing the connection.
- [x] **S.15 What the other brains' sizes do:** sight 3, 6 and 9 rows; touch 3, 6 and 9; reward 3 × 5, 6 × 5 and 3 × 9. One at a time, around today's central brain and around the best big one; 8 cats, open and 6 walls. *Accept:* one table; anything that looks better confirmed on fresh seeds.

**Stage F: the verdict**
- [x] **S.16 Both fundamental experiments,** (2026-12-27; without the climb and four of the changes, see the log) the best big brain beside today's, 16 fresh seeds, all stages. Predictions for it are added to §5 first. *Accept:* the report, and goals 1 to 4 each marked passed or not.
- [x] **S.17 `researchNotes/BRAIN_SIZES.md`:** (2026-12-27) what each size does, how large a brain can be and what stops the next one, what the card gives. Then CONSTANT_SCALING.md, README and CLAUDE.md. *Accept:* every number traces to a run.
- [x] **S.18 The default.** (2026-12-28) *(user)* Decision 5: 108 × 100 is the default brain.

### Stage F: why these results (the user, 2026-12-28)

"Get surgical there and start to analyze, maybe do some more tests and figure that out … why our goals for this project are or are not being met, and what are the key factors there." The analysis of the runs there were is [WHY_THESE_RESULTS.md](../../researchNotes/WHY_THESE_RESULTS.md) §2. It names five suspects. Each is now changed by itself, everything else as it is. A change here is a test, behind a flag that is off; which of them becomes the brain is the user's decision.

- [x] **F.1 The pull map** (`q/programs/analysis/pull_map.q`). (2026-12-28) *Accept:* a test that it agrees with thousands of single units sent through the real brain.
- [x] **F.2 Is it the walls' light?** Walls the eyes can't see (black; they still stop, hide and are felt). 6 walls, small brain, then the big one.
- [x] **F.3 Is it the mixing of colours?** (a) Eyes 2 rows deep, where light mixes less. (b) `--eye-outputs 96`: an output, and a way to let go, for every cone, so that colours stay apart and reach the central brain; with 2 and with 4 columns for each cone (`--cone-columns`; light spreads 2.3, so 4 should do more than 2). 6 walls and open.
- [x] **F.4 Is it the judging, when there are several mice?** `--pull-baseline on`: a pull is judged by how much better it points than a pull in any direction would on average (0 with one mouse, 0.61 with three). 6 walls + 3 mice, with and without the dog.
- [x] **F.5 What is the pace worth?** Scripted cats first: one pace against slowing down near the mouse. Only if that is worth much, a test in the brain.
- [x] **F.6 Rows or receptors?** 5 or 100 rows with 16 or 48 receptors, open and 6 walls.
- [x] **F.7 How far can it relearn?** The law of reach ([THEORY.md](../../researchNotes/THEORY.md) §13.2, checked on newborns of 12 shapes) says which brains can. Legs reversed and a quarter turned: 44 × 32, 44 × 100, and a quarter for 108 × 100. 8 cats.
- [x] **F.9 An eye that adapts** (the user, 2026-12-28: walls are treated "like a wall of light"; "What we need is a methodology for the cat to detect the wall at close distances without overwhelming it"). `--eye-adapt N`: each of the six kinds of cone in an eye sends at most N units a move, all together. If it sees more than that, its units are spread evenly over everything it sees, and the receptors take turns. Everything in view is still reported, by one rule for all of it, and nothing says what a thing is; a view full of wall only isn't louder than any other. On recorded senses, 6 walls: units of wall for each unit of mouse 12 → 4 (small, N = 2) and 16 → 5 (big, N = 4), against 12 → 8 and 16 → 9 for an eye that reports only where the picture changes. Small brain, N = 2, 6 walls and open; then the big one, N = 4.
- [x] **F.10 Sight brains that learn slowly** (the user, 2026-12-28: "the natural decay of weights has to be a bit slower in that site brain ... because it's more about developing a long-term understanding of patterns within its input, whereas the general brain ... it's more important for there to be a faster decay of weights, because it needs to be more creative"). `--sight-decay-mult D`: the decay of the sight brains alone (default: that of the others, 0.5, half gone in 550 moves). Small brain: sight 0.125 (2,200 moves) with the others at 0.5, and with the others at 1. 6 walls, open, and walls that come halfway.
- [x] **F.11 Sight brains that sort before they send** *(2026-12-28: moved to a plan of its own, `sight-sorting`; the user's yes.)* (the user, the same day: they should "learn how to do some pre-processing", "sift out that information and transmit something to the general brain that is more condensed", and "the cells themselves can't get rid of energy"). What there is: the drain (`--let-go`), learned, at the lower edge. What is missing: (a) colours that stay apart on the way to it (F.3 b); (b) energy that meets. Units walk alone in there (the pull map assumes it and foretells the aim: 0.38 against 0.36), so a sight brain can learn "drain wide blue" and never "this one, because of what is beside it". A design for (b) that keeps energy: ways out that take only so many units a move, so that a crowd fills its own and the rest of it finds the drain, while a lone unit always gets through. F.9 is that rule by hand; this would be the learned one. Design after F.3 b and F.9 are read.
- [x] **F.8 What holds together** is tried in the big brain, alone and combined, on fresh seeds, and goes into the note. *Accept:* the user sees which causes were confirmed, which weren't, and what each is worth.

Tests: 16 pairs, seeds 667–682, whose lives with the small and the big brain are there already (`results/fe_verdict`, the same rules; 8 pairs where the card is needed), what holds again on fresh ones (683–698); lives of 8,000 moves, second half, catches per 1,000 moves, 95% intervals. Predictions, written before any of it ran (F.3 b and F.4 before their code was):

| | Prediction | Wrong if |
|---|---|---|
| F-P1 | Walls it can't see: aim with the mouse in sight and no wall in reach at least 0.8, catches among 6 walls at least twice as many | under 1.5 times |
| F-P2 | Eyes of 2 rows: less mouse light let go, +5 to +15 catches among walls, no change in the open | the interval includes 0 |
| F-P3 | An output for every cone: mouse light let go under 0.1 with wall light over 0.9; catches among walls at least doubled; the open within 10 | under 1.5 times |
| F-P4 | Judged against the average pull: with 3 mice wall light is let go again (over 0.8), and catches at least double, with the dog too | under 1.5 times |
| F-P5 | Scripted cats that slow down near the mouse catch over 20% more than at one pace of 1.8 | under 10% |
| F-P6 | In the open the receptors do it: 5 rows with 48 receptors is within 5 catches of the big brain, 100 rows with 16 within 5 of the small one | the rows bring more than the receptors |
| F-P7 | Legs a quarter turned: the big brain wins back over half | under a quarter |
| F-P8 | Legs reversed: 44 × 100 wins back at least 30%, 44 × 32 at least 10% (THEORY.md P8) | 44 × 100 under 10% |
| F-P9 | An eye that adapts (small brain, N = 2): aim with the mouse in sight and no wall in reach at least 0.55, catches among 6 walls at least 1.5 times as many, less mouse light let go than wall light by more than now; the open within 10 | the interval includes 0 |
| F-P10 | Sight brains that forget four times as slowly: no clear difference in catches among 6 walls or in the open (what loses the mouse there is mixing, not forgetting), and slower to get over walls that come halfway | +25% or more among 6 walls, interval above 0 |
| F-P11 | F.8, colours apart (`--cone-columns 4 --eye-outputs 96`, 16 receptors) with 100 central rows: at least 40 among 6 walls, and the 25 catches lost in the open with 5 rows are won back (within 10 of the small brain), because there the wider central brain is too shallow for its 204 columns, as with 48 receptors (F.6) | the open still 15 or more below |
| F-P12 | Colours apart and judged against the average pull, small brain, 6 walls + 3 mice: more than either alone (over 40) | no more than the baseline alone (26.7) |
| F-P13 | F.8 on fresh cats (683–698), 100 central rows, 16 receptors, colours apart and judged against the average pull, against today's default (108 × 100): among 6 walls at least 1.3 times as many catches; with 3 mice and a dog at least 4 times; the open 5 to 20 fewer; after walls come halfway at least 1.3 times | no clear gain among 6 walls |

### Stage G: the end (the user, 2026-12-28: "finish this … run those final measurements")

- [x] **G.1 Both fundamental experiments for the default brain, every stage,** (2026-12-28) beside the small brain this plan began with (44 × 5). Seeds 683–698, whose lives in three levels, with walls that come and with turned legs are there already (`results/fe_fresh`, `fe_fresh_legs`; the same brain bit for bit), half a life = 4,000 moves. New: the other four levels, moving walls, a dog that comes or goes, mice that become few, the climb (2,000 moves a level), the other eight cats with turned legs, the dark, the scripted cats; and walls that come and go again (`results/fe_back`). *Accept:* the report; E1 to E8 scored; goal 4 marked.
- [x] **G.2 Its room and its speed** (2026-12-28) (goals 3 and 1): `scripts/probes/room.sh` on cats from 6 walls, and from 3 mice and a dog; the game in real time on a quiet machine, 10,000 moves in each of three worlds. *Accept:* both goals marked for this brain; E9 and E10 scored.
- [x] **G.3 F.11 goes into a plan of its own** (2026-12-28) (`sight-sorting`, the user's yes of 2026-12-28). *Accept:* the plan on its branch, on GitHub, with its row on `main`.
- [x] **G.4 The papers:** (2026-12-28) README's numbers and charts, FUNDAMENTAL_EXPERIMENTS.md, BRAIN_SIZES.md, THEORY.md, CLAUDE.md; both test suites; this plan to `plans/completed/`; the pull request.

Predictions, written before any of G.1's and G.2's new lives. Seen already: 163 catches in the open, 45.5 with 6 walls, 43.7 with 3 mice and a dog, 30.7 after walls come, legs a quarter turned 52% won back, reversed nothing.

| | Prediction | Wrong if |
|---|---|---|
| E1 | It catches more than the small brain at every level with walls, and about as much in the open (within 10) | an interval at levels 1 to 6 includes 0 |
| E2 | One dog costs it under a third of its catches (level 4 against 3); the small brain never had many to lose | over a third |
| E3 | It holds up to the top: at least 15 catches at level 6 (10 walls, 3 mice, 2 dogs), and still under half of the reflex cat's | under 15 |
| E4 | It is bitten more than the small brain at every level with a dog | an interval includes 0 |
| E5 | Walls that move cost it nothing once settled (within 15%); when a dog comes it settles where cats raised with one are | outside these |
| E6 | The climber has a head start over newborns at levels 1 to 3 | an interval there includes 0 |
| E7 | When the walls go again it catches at least 90% of what it did in the open before, over the 2,000 moves after | under 90% |
| E8 | In the dark it is empty after 2 moves, like the small brain | over 1 unit left on average |
| E9 | Room: nine tenths of the traffic in 25 to 45% of the cells among 6 walls; different situations take different ways | outside, or no ways apart |
| E10 | 98% of moves under 20 ms in the open, 97% with 3 mice and a dog | below either |

## 7. Decisions for the user

1. **How wide?** (a) 108, with 48 directions for each eye, so every column has an input. (b) Exactly 100, with some columns that nothing enters. *Suggested:* (a). It gives you finer eyes as well.
2. ~~**All neurons at once, as the brain's rule?**~~ **Answered 2026-12-27: yes,** "but only if you can guarantee that the brain code can handle that and not overload neurons." §3 point 1 says how; S.1 tests it.
3. ~~**What replaces the C kernel?**~~ **Answered 2026-12-27:** q for the small brains and Fortran on the card for the big one, in a q module of our own.
4. **How may a deep brain be changed so that it learns?** (§3 point 3.) *Suggested:* the order given there; you see the ladder before anything is built.
5. ~~**When does the big brain become the default?**~~ **Answered 2026-12-28: now** ("let's make the default ... whatever the most effective brain configuration was"). *Was suggested:* when it passes goals 1 to 3 and loses no more than a tenth of the catches. If it catches fewer but forms strategies that today's brain doesn't, you decide with both in front of you. **And again the same day,** for the brain with colours apart and the fairer judging (F.8), its three costs told first: "Yes, of course, make the most effective brain the default there."
6. ~~**What does a unit that leaves the central brain do, once there are two output brains (S.6c)?**~~ **Answered 2026-12-27: (a),** each output brain has output cells of its own along the central brain's bottom edge ("obviously it's the first one. They should get brains of their own"). The user's reason: "the decision to do a thing can be smaller than figuring out how to execute that thing", so the central brain makes the plan and a small brain carries it out. Perhaps an output brain then has more outputs than inputs ("or maybe not. I'm not entirely sure about that one"): the number of each is a setting, and S.6c tries both. Also from the user the same day: "the fact that there's a big brain should allow for a flooding of senses to not necessarily flood the output".

## 8. Risks and overlaps

- **It learns, and the room stays empty.** Then size wasn't what was missing, and Stage D, `relearn` (Stage C, what stays inside) and `memory` become the way on.
- **A bigger brain unlearns even worse.** `relearn` found width bad for it. S.6 and S.16 include the stage `body`, which shows it.
- **Slow thinking looks like bad thinking.** Learning is compared in lockstep; real time is S.7's business.
- **`relearn`** wants steps chosen so that energy can reach every output (its RL.4). Here depth is chosen and steps follow by today's rule. If S.8 shows outputs that are never reached, do RL.4 here.
- **Stage A is a big piece of work before the first question about learning is answered.** Up to 32 rows the ladder (S.8) can run on today's `think.c`, slowly, if Stage A drags on.
- **Two versions of one rule drift apart.** Hence bit-for-bit tests against the q reference, as `test_kernel.q` does now.
- **The card also draws the screen.** Long pieces of work on it can make the desktop stutter; S.7 watches for it.
- **`offload`:** §2.4 and Stage A answer its R.4 (a compiled inner loop) and R.5 (would the card help?).
- **`cell-network`** and **`3d`:** S.11 (c) and S.1 are their first steps too.
- **`levels`:** more energy in a cell is another way to fill the room.

## 9. Progress log

- **2026-12-26.** First version written, then changed by the user's 1-to-1 rule.
- **2026-12-27.** The user found that credit trace had been closed without the larger brain it was meant to allow, and set the target at 100 × 100. Rewritten around that. Checked beforehand: which sizes start, their time and memory (§2.1), the licence and a CUDA call from q (§2.4). No cat was raised beyond 300 moves and no code was changed.
- **2026-12-27, later.** The user chose Fortran (nvfortran, installed the same day) for what q can't do fast, and asked for the two to be planned together. S.0 done: q calls CUDA Fortran without C; one source for card and cores gives the same brain; sizes to a million cells timed (§2.4). Stage A became the engine, and the graphics card's own stage is gone, since it is part of the engine now. Corrected: the original Fortran brain let its neurons move at once (§2.6). BS7 was rewritten after the trial, so it no longer counts as a prediction made blind; BS8 added.
- **2026-12-27, evening.** The user corrected the split: q is to do real work, not only conduct. Measured: with all neurons moving at once plain q does a step of a small or nearly empty brain in 20 to 70 µs. So q runs the small brains and decides the lessons, and a module of our own (`.card`, Fortran) holds the big one. The user asked whether we could write our own GPU module; a general one would be slow and large, a small one is what this plan needs. Decisions 2 and 3 answered. `main` merged; all q tests pass on the merge. Stage A begun.
- **2026-12-27, later.** The user asked for more than 8 directions out of the central brain: task S.6b. Found while timing: near walls the trace (which routes led to which output) took a hundred times as long as thinking at 100 rows; it was not in the timings of §2.1, which were made in the open field.
- **2026-12-27, later still.** The user asked for a brain between the central brain and each output: task S.6c, decision 6.
- **2026-12-27, S.1 to S.5 done.** What came out, and what turned out otherwise than planned:
  - *S.1:* the pile on the left (F19) is gone: in a sealed sheet of 6 × 12 the left half held 77.3% of the energy when neurons took turns, 49.9% all at once. The lab's regimes over 72 runs are like those of a random order. `test_together.q` tries every case of one place.
  - *S.2, S.3:* recorded lives with walls, rooms and switching worlds end in the same files, byte for byte, in all three homes; so does a live life of 1,500 moves.
  - **All on the card is the fastest split at every size tried.** Whole moves with their learning, median: today's size 1.6 ms (q 1.9, `think.c` 1.3); 108 × 16 2.3 ms (q 5.4); 108 × 100 8 to 9 ms, 99% under 18, longest 24 (the first 330 moves of a newborn's life; game step 20 ms).
  - **The timings of §2.1 are too low:** `--timing-log` left out what a move learns when the world judges it. It now writes both. The trace took a hundred times as long as thinking near walls; rewritten, with the same routes.
  - *S.4:* the measurement is `.signal`: the sums of `.scale.netSignal`, in an order that q and the card share, so they agree to the last bit, and with `netSignal` to 10⁻⁵ when both run to the end. It is spread over the moves until the next one, and each begins with the last one's answer. The update move takes 6.1 ms, its neighbours 6.0. **At 100 rows a newborn's energy circles for thousands of steps:** 600 steps, `netSignal`'s limit, are far too few there (error up to 0.13 of 1), 4,600 give 0.004 on average.
  - **To look at in S.8:** in wide brains the last central row's own strength is low, since 11 neighbouring outputs share a direction, and all rows are measured against it. In the 100-row newborn every row then counted as 1, so scaling did nothing.
  - *S.5:* `--card auto`. Without a card the run says so and thinks in q.
  - *Steering* works under the new rule, in q and on the card, bit for bit; about 5 ms more a move at 108 × 100.
- **2026-12-27, S.6 done: all neurons at once is the brain's rule.** 16 fresh pairs (seeds 501–516, lives of 6,000 bars, `results/fe_same_cat`), all at once less taking turns, 95% intervals:

  | | Turns | At once | Difference | Aim, difference |
  |---|---|---|---|---|
  | Open field, catches per 1,000 bars | 143.5 | 146.8 | +3.3 [−1.8, 7.5] | +0.01 [−0.00, 0.02] |
  | 6 walls | 15.4 | 20.2 | +4.8 [−0.4, 10.0] | +0.03 [−0.01, 0.07] |
  | Legs reversed, once settled | 0.1 | 0.0 | −0.1 [−0.3, 0.0] | +0.03 [−0.01, 0.07] |

  Neither relearns with its legs reversed, and cats *born* with such legs catch nothing either (0.1 and 0.0), so this is about more than unlearning (for `relearn`). With 6 walls the cats do 38 fewer different runs of 3 moves [−67, −13].
  - So `--rule`, `think.c`, `.kernel` and `test_kernel.q` are gone, and there are new golden digests; the new default is byte-identical to the arm of the experiment. The reward brain (3 × 5) still takes turns, in q.
  - *Steering:* the senses are counted one round behind, as in thinking, and then one rule serves every state. A steered move takes 7 ms in q at today's size (15 at first, too slow for the game at 4 times normal speed), and about 5 ms more than an ordinary one on the card at 108 × 100.
- **2026-12-27, S.6b tested: 40 directions are as good as 8, no better.** `--move-directions N|all`; 16 fresh pairs each time, lives of 6,000 bars, all 40 less 8, 95% intervals:

  | | First try (seeds 521–536, `fe_directions`) | Lessons shared out (seeds 541–556, `fe_directions2`) |
  |---|---|---|
  | Open field, catches per 1,000 bars | −10.5 [−15.6, −5.5] (147 → 136) | +0.7 [−6.1, 7.4] (143 → 144) |
  | Open field, aim | −0.03 [−0.05, −0.02] | +0.00 [−0.01, 0.02] |
  | 6 walls, catches | −4.5 [−8.1, −0.8] (14 → 9) | +0.8 [−4.8, 6.8] (16 → 16) |
  | 6 walls, aim | −0.06 [−0.11, −0.01] | +0.02 [−0.04, 0.08] |

  In the first try a route that led to several of an eighth's five outputs got up to five times the lesson; now it gets the outputs' mean. The default stays at 8 until the user has seen this; to be tried again at 108 columns, where the outputs are 88.
- **2026-12-27, S.7: 108 × 100 keeps up with the game.** `scripts/probes/brain_speed.sh`, whole moves with their learning, on recorded senses, ms:

  | Central brain | Median | 99% | Longest |
  |---|---|---|---|
  | 44 × 5, × 16, × 32, × 100 (wide-eyed tape, card) | 2.3, 3.2, 4.6, 7.6 | 4, 5, 9, 16 | 6, 8, 10, 21 |
  | 108 × 5, × 16, × 32, × 100 | 1.8, 2.3, 3.0, 6.8 | 3, 4, 6, 14 | 3, 5, 10, 24 |
  | 1,036 × 5, × 16, × 32, × 100 | 8, 13, 17, 56 | 23, 47, 61, 142 | 25, 49, 73, 168 |
  | 108 × 100 in q alone | 35 to 49 | 69 to 277 | |

  - *In the game, real time, 90 s:* 4,493 moves for 4,501 ticks; the brain's memory 510 MB, on the card about 130 MB. Median 10 ms, 99% 26 ms: 3% of moves are over 20 ms by the letter of goal 1, most of them where two judged moves arrive together after a tick was missed. Thinking is slower there than on a tape (9 ms against 6) because the card, idle between moves, runs at about 800 MHz in place of 2,000.
  - *Largest that keeps up:* 1,036 × 32 at the median and not at 99%; 1,036 × 100 doesn't.
  - *Side by side at 108 × 100:* 1, 2, 4, 8 brains take 7, 10, 16, 33 ms a move each, so four at once get the most out of the card (about 250 moves a second in all), and two keep up in real time.
  - *Mended on the way:* the measurement of the rows in q is shared out over the moves as on the card (longest move of today's brain 79 → 6 ms, same results); a bite weakens each route once by its uses instead of a hundred times over (89 → 21 ms; differs by rounding only, so the digests with a dog changed); the weights file holds the routes of the last bars, not masks of all routes (108 × 100: 562 MB before; old files still load); the hunt is counted move by move (18 ms on every 64th move before); `--receptors` given to a run reaches the game.
  - *Timed again with all of that in, on a quiet machine:* 108 × 100 on three tapes: median 6.8 to 9.5, 99% 13 to 16 ms, 0.3 to 0.9% over 20. In the game, 60 s: 2,985 moves for 3,001 ticks, median 10.8, 99% 23, 2.4% over 20. 1,036 × 16: median 12.5, 99% 17, so that is the widest that keeps up at 16 rows; 1,036 × 32: 16.6 and 25, 5% over.
  - **Goal 1 is passed on a tape and missed by a little in the game** (97.6% of moves under 20 ms, not 99%; the card's low clock and lessons that arrive two at a time account for it). BS1: held on a tape, not in the game. BS7: 14 ms at most, held; that 1,000 × 100 keeps up, wrong. BS8: held (S.6).
- **2026-12-27, S.9 and S.10 built, not yet run on raised cats.** `--lesson-steps N|bar`; `--log-use`, `.room` (`q/modules/analysis/room.q`), `scripts/probes/room.sh`. First look at two of today's cats among walls: half of the 220 central cells carry nine tenths of the traffic.
- **2026-12-27, S.8, the ladder (seeds 501–508, 16,000 moves, last quarter of the life; `results/fe_ladder_q`, `fe_ladder_card`).** Lessons as they were (they grow with the steps of a bar):

  | Central brain | Steps a bar | Open: aim | Catches per 1,000 | 6 walls: aim | Catches, first quarter → last |
  |---|---|---|---|---|---|
  | 44 × 5 (today) | 15 | 0.84 | 148 | 0.49 | 8 → 28 |
  | 44 × 8 | 20 | 0.86 | 154 | 0.49 | 7 → 27 |
  | 44 × 12 | 28 | 0.83 | 142 | 0.38 | 8 → 17 |
  | 44 × 16 | 36 | 0.80 | 129 | 0.30 | 6 → 10 |
  | 44 × 24 | 54 | 0.75 | 107 | 0.26 | 6 → 9 |
  | 44 × 32 | 72 | 0.71 | 91 | 0.23 | 8 → 8 |
  | 44 × 50 | 114 | 0.63 | 71 | 0.23 | 8 → 9 |
  | 44 × 100 | 232 | 0.43 | 40 | 0.25 | 12 → 11 |
  | 108 × 5 | 15 | 0.83 | 140 | 0.53 | 9 → 34 |
  | 108 × 100 | 231 | 0.66 | 83 | 0.19 | 6 → 9 |

  - **In the open the aim fades slowly with depth; among walls learning stops from about 16 rows.** BS2 was wrong: 32 rows still reach 0.71, and 100 rows 0.43, not below 0.3.
  - *Depth 8 against 5,* paired: open catches +7 [3, 11], walls −3 [−10, 4]. *Width alone* (108 × 5 against 44 × 5): open −7 [−11, −4], about 5%, so BS5 held; walls +7 [1, 14].
  - At 100 rows width helps (aim 0.66 against 0.43), and most of what a deep brain can do in the open it does within its first 4,000 moves: it isn't slow, it is stuck.
  - The rows' measured strength (Phase D) is 1 in nearly every row at the end of life, today's brain included, so that scaling does next to nothing now; only 44 × 100 has rows at 0.1 to 0.6.
  - Still to do: 16 rows at 1,036 columns.
- **2026-12-27, S.9: lessons as large at every depth as in today's brain. Deep brains learn.** (`results/fe_lessons_q`, `fe_lessons_card`; the seeds of S.8, last quarter of 16,000 moves; in brackets what S.8 gave)

  | Central brain | Open: aim | Catches per 1,000 | 6 walls: aim | Catches |
  |---|---|---|---|---|
  | 44 × 5 (today, for comparison) | 0.84 | 148 | 0.49 | 28 |
  | 44 × 12 | 0.87 (0.83) | 163 (142) | 0.46 (0.38) | 24 (17) |
  | 44 × 16 | 0.88 (0.80) | 164 (129) | 0.47 (0.30) | 28 (10) |
  | 44 × 24 | 0.88 (0.75) | 161 (107) | 0.39 (0.26) | 19 (9) |
  | 44 × 32 | 0.88 (0.71) | 165 (91) | 0.38 (0.23) | 16 (8) |
  | 44 × 50 | 0.87 (0.63) | 160 (71) | 0.34 (0.23) | 12 (9) |
  | 44 × 100 | 0.86 (0.43) | 155 (40) | 0.23 (0.25) | 5 (11) |
  | **108 × 100** | **0.90** (0.66) | **175** (83) | 0.35 (0.19) | 28 (9) |

  - One lesson's log-step at 231 steps was 12, against 1 at 15: it alone could take a weight from floor to cap. In the open every depth now does at least as well as today's brain. BS3 held (+0.17 [0.16, 0.17] of aim at 32 rows); **BS4 was wrong: they are enough at 100 rows.** Eight screening seeds; goal 2 is decided on 601–616.
  - The cat goes no faster than today's (1.77 a move against 1.76), so the catches come from better aim.
  - *Among walls* narrow brains still get worse with depth; the wide one doesn't. Its cats differ a lot: 11 to 54 catches, and one pushed against a wall in 99% of its moves.
  - It is the default (`.scale.LESSON_STEPS`), being a design principle and leaving today's brain byte for byte as it was; `--lesson-steps bar` gives the old rule, and the old digest.
- **2026-12-27, S.10: the room is used.** The cats of 6 walls watched for 3,000 moves more, in their own world and with 3 mice and a dog (`scripts/probes/room.sh`, `results/room_b6m1d0`, `room_b6m3d1`):

  | | 44 × 5 | 108 × 100 |
  |---|---|---|
  | Cells for nine tenths of the traffic, 6 walls | 118 of 220 (53%) | 5,019 of 10,800 (46%) |
  | ... with 3 mice and a dog as well | 161 (73%) | 7,662 (71%) |
  | Ways apart beyond chance: mouse and wall; nothing and wall; mouse and nothing | 0.33; 0.35; 0.19 | 0.14; 0.21; 0.08 |
  | ... dog and mouse; dog and wall | 0.12; 0.14 | 0.17; 0.12 |

  BS6 was wrong: 46%, not under 5%. Different situations take different ways through the big brain too, though in proportion the ways differ less among walls than today's. This doesn't show that the extra cells do anything new, only that they are at work.
- **2026-12-27, S.13 and the first half of S.14 built.** `--sight-rows`, `--touch-rows`, `--touch-cols`, `--central-rows`, `--central-cols`, `--speed-rows`, `--speed-cols`, `--reward-rows`, `--reward-cols`, in the game's settings and on the command line; `test_sizes.q` has a brain of each and every refusal (52 checks); today's brain is unchanged (golden digests). A reward brain of other than 5 columns reads its levels off the same curve, and its own reward runs from 2 calls of punishment (starving) to 2 of reinforcement (full) whatever the number of levels. The start panel has a second page, "The brain's sizes". Still to do: the Godot tests on a quiet machine (one failed beside 16 cats being raised: a person's key moved the cat 39 times in 39 ticks, a test of timing), the brain view at 108 × 100.
- **2026-12-27, goal 2 confirmed on 16 fresh pairs** (seeds 601 to 616; `results/fe_confirm_q`, `fe_confirm_card`; last quarter of 16,000 moves; 108 × 100 less 44 × 5, 95% intervals):

  | | 44 × 5 | 108 × 100 | Difference | Higher in |
  |---|---|---|---|---|
  | Open: catches per 1,000 moves | 148.5 | 177.4 | +28.9 [24.8, 32.8] | 16 of 16 |
  | Open: aim | 0.845 | 0.908 | +0.063 [0.055, 0.070] | 16 of 16 |
  | 6 walls: catches | 30.8 | 27.3 | −3.5 [−13.9, 7.1] | |
  | 6 walls: aim | | | −0.15 [−0.33, −0.01] | |
  | 6 walls: share of moves a wall stopped | 0.10 | 0.28 | +0.17 [0.03, 0.34] | |

  **Goal 2 passed, so S.11 isn't needed.** The big brain has finer eyes as well as more rows, so this doesn't say which of the two helps in the open (S.9 has both alone).
- **2026-12-27, some big cats are stuck at a wall for life.** 3 of those 16 (seeds 603, 609, 612), and 1 of 8 in S.9 (505); none of today's. The others catch from a few to 66. The stuck ones are stuck nearly from their first moves: a wall close by fills most of both eyes, 150 to 250 units enter the brain, a newborn spreads them over all directions, and the average of so many hardly changes from move to move. So chance, which frees today's newborn, rarely frees this one.
- **2026-12-27, S.14: the brain view works at 108 × 100.** It had lost the connection: every step of every move would be 15 MB a move. Now a small brain is still shown whole, and a large one within a budget (`--watch-cells` 40,000, `--watch-pictures` 4): 4 pictures a move, of every fourth move, at steps that shift from move to move. With fixed steps the energy, which crosses the brain as a wave, looked like standing bands. Brains over 1,000 cells are painted as an image, without their routes. Watched for 60 s in the window, the connection held. Of the moves 6.4% took over 20 ms, against 2.4% unwatched (26.5% before the card was told which pictures to make). `test_socket.q`: a brain watched this way is the same brain. Labels that were cut off are fixed; pictures checked at 44 × 5, 44 × 32 and 108 × 100.
  - **Bug fixed:** when the game vanished while the brain was watched, the brain wrote to the closed connection and died without saving. Test added.
  - The window redraws about 14 times a second with the brain view open, at any size; it did before this plan too.
- **2026-12-27, a bug in the lesson at a wall, found because the user didn't believe that cats must get stuck there.** A hit weakens the routes whose energy went into the wall (1 call) and strengthens those whose energy went away from it (4 calls, `--pull-away`). A route counted as either as soon as one unit went that way. In today's brain at most 1% of the used routes did both. In a newborn 108 × 100 brain at a wall (24 hits on `wall.tape`) it was 68% in the top rows, 35% halfway down, none in the last ten: units cross paths over 100 rows. Those routes were hurt once and strengthened four times, so **pushing against a wall strengthened most of what had caused the push.**
  - *Fixed:* a route is judged by where its energy went on balance, unit by unit (`--wall-credit lean`, the default). All into the wall: the whole pain. As many units each way: no lesson. The relief after a hit follows the same rule. `--wall-credit union` is the old rule and gives every old digest; `test_trace.q` has the case by hand.
  - `--pull-credit lean` (off) does the same for the lessons with a mouse in sight, where a route's pulls are added up.
  - Every result of a deep brain among walls before this (S.8 to S.10, the confirmation's walls) had the bug and is measured again.
  - *Measured* on ten of the confirmation's seeds (601–609 and 612, so with all three that had been stuck), 6 walls, moves 4,000 to 8,000 of a 108 × 100 brain's life, against today's brain on the same seeds:

    | | Catches per 1,000 moves, less today's | Aim | Moves a wall stopped | Stuck |
    |---|---|---|---|---|
    | Old rule (all 16 seeds) | −3.5 [−11.8, 4.4] | 0.29 | 33% | 4 |
    | Fixed (`lean`) | +8.1 [−0.6, 17.9] | 0.47 | 11% | 0 |
    | ... and `--pull-credit lean` | +12.9 [3.6, 23.3] | 0.51 | 9% | 0 |

    `lean` alone against the old rule on the ten: +16.1 [4.8, 30.4]. In the open `--pull-credit lean` changes nothing (−2.0 [−6.2, 1.8] against the old rule). Not fresh seeds: S.16 confirms it.
- **2026-12-27, S.6c built: a direction brain beside the speed brain** (decision 6 (a), the default; `--output-brains series` is the arrangement before and gives all nine old digests). Of each direction's output cells along the central brain's bottom edge the middle one enters the speed brain (`--pace-cells 1`), the others the direction brain (`--direction-rows`, `--direction-outputs`), whose outputs move the cat. Same brain in q and on the card; no extra time at 108 × 100. A third output brain is one more entry in the lists of `.sync.shape` (`test_together.q`). What had to be thought of on the way:
  - *Where the pace cells are.* At the end of each direction the last one was the nearest exit for the reward brain's energy, and a cat that sees nothing stood still in 6 of 10 moves. In the middle: 3 of 10 (a blind cat has one unit a move, and it says either where or how fast).
  - *Steering.* The pace is the nearer exit from most places, so all of a steered brain's energy left there. Steered energy in the central brain now goes for the way only.
  - **A loophole.** Among walls most lessons about the way are punishments, and energy that left for the pace never got any. So the brain learned to send its energy there: units for the way fell from 12 a move to 0.1, and cats with two pace cells a direction stood still 84% of the time. Counting that energy as let go (`--let-go-gain`) wasn't enough: 20 units a move still left that way, and 8 cats caught 1.7 per 1,000 moves among walls, against 24 in series. What works: energy that says how fast says nothing about the way, just as a pull at right angles to the mouse does, so it pays the same price (`--pull-cost`; no new number). Then 4 units a move go for the pace and cats stand still 2% of the time (5 cats, 3,000 moves).
  - *In general:* an exit that no lesson reaches collects the energy that lessons drive away from the others. Think of this for every new output brain.
- **2026-12-27, the two versions of the wall fix compared** (the ten seeds above, moves 4,000 to 8,000): with `--pull-credit lean` too, +4.8 catches [1.4, 8.4] and +0.04 aim [0.01, 0.06] among 6 walls; in the open −2.0 [−6.2, 1.8].
- **2026-12-27, the start panel's brain page rearranged** (the user found it hard to tell which number belonged to which brain). Two tabs; a table with a row for each brain in the order the energy goes, one column each for rows, columns and ways out, the brain's own number in grey in an empty box, and beside each row the size it comes to, or the least it needs. `Settings.brain_sizes` works that out, and `run_sim_tests.gd` checks it against the brain that then starts.
- **2026-12-27, S.15, first half: other sizes around today's central brain** (seeds 501–508, lives of 16,000 moves, the last 4,000; catches per 1,000 moves less today's; `results/fe_sizes_q`; code of before the wall fix and the direction brain):

  | | Open field (today 148.0) | 6 walls (today 27.9) |
  |---|---|---|
  | Sight, 6 rows | +4.8 [−0.3, 9.8] | **−24.1 [−35.0, −12.9]** |
  | Sight, 9 rows | +3.3 [−3.5, 11.2] | **−25.3 [−36.0, −14.3]** |
  | Touch, 6 rows | +1.9 [−1.0, 5.3] | +0.3 [−5.9, 6.8] |
  | Touch, 9 rows | −3.2 [−9.1, 2.0] | +4.4 [−4.5, 14.2] |
  | Reward, 6 × 5 | −0.1 [−5.4, 5.8] | −1.0 [−6.8, 5.4] |
  | Reward, 3 × 9 (and a central brain of 9 rows, one for each of its outputs) | +7.8 [2.7, 13.2] | +2.6 [−11.4, 13.8] |

  **Sight brains must stay shallow:** with 6 rows or more the cat hardly hunts among walls (aim 0.49 → 0.18). Why is open. Perhaps units of the wall and of the mouse mix on a longer way through the eye's brain, so that letting the wall go lets the mouse go too. The 3 × 9 reward brain is one of twelve comparisons and comes with a taller central brain: to be confirmed on fresh seeds. The big brain's half is still to do.
- **2026-12-27, how many cells enter and leave each brain can be chosen** (the user: "I want to be able to choose how big your input vector is and your output vector is for each of the brains"). New: `--whiskers`, `--touch-outputs`, `--reward-inputs`, `--reward-outputs`, `--central-outputs`, `--speed-outputs`, beside `--receptors`, `--eye-outputs`, `--pace-cells` and `--direction-outputs`. A brain is as wide as its longer edge needs, and the cells of the shorter one are spread out evenly. On the panel every brain has a box for its ways in and one for its ways out. What leaves one brain enters the next, so those boxes change together, and a number that can't be is said in red. With today's sizes the brain is the same byte for byte in eleven set-ups. Tests: `test_sizes.q` (122), `sizes_shown`. `test_eyes.q` and `test_directions_out.q` hadn't followed the direction brain, and do now. How other numbers hunt hasn't been measured.
- **2026-12-27, the direction brain screened** (8 cats, seeds 641–648, `--pull-credit lean` in all; catches per 1,000 moves and aim, less those of the arrangement in series; second half of the life; `results/fe_outs3_q`, `fe_outsbig_card`):

  | | Open field | 6 walls | Aim, 6 walls |
  |---|---|---|---|
  | Today's size, 32 outputs | +11.5 [4.5, 18.7] | −5.3 [−12.4, 0.1] | **−0.07 [−0.12, −0.02]** |
  | ... 64 outputs | +16.3 [10.3, 21.8] | −8.5 [−20.0, 1.9] | −0.15 [−0.35, −0.02] |
  | ... 16 outputs | +12.8 [5.3, 20.2] | −7.1 [−13.1, −2.0] | −0.10 [−0.16, −0.05] |
  | 108 × 100 | +2.8 [−2.5, 8.1] | −1.2 [−10.1, 7.1] | −0.00 [−0.05, 0.05] |

  So the small brain hunts better with it in the open and aims worse among walls, whatever the number of outputs; in the big one it makes no clear difference.
- **2026-12-27, prediction for the direction brain's test on fresh seeds** (written before it runs; today's size, seeds 651–666, lives of 16,000 moves, open field and 6 walls, `--pull-credit lean` in both arms, last 4,000 moves). Among walls it learned more slowly and was still rising at the end of the screens (108 × 100: 8.6, 22.7, 31.7, 36.8 by quarter, against 10.1, 27.7, 35.3, 35.6). So: in the open at least 5 catches per 1,000 moves more than in series; among walls behind in the first half and no clear difference at the end. If it is still behind there, the way the central brain learns to share out its energy has to change.
- **2026-12-27, the sight brains' columns can be chosen too** (`--sight-cols`; the user saw that the panel had no box for them). They had been tied to what the eye sends in. The spare columns are shared out to both sides, as in the other brains. Today's brain is the same byte for byte in the eleven set-ups; `test_sizes.q` 127, `sizes_shown` with 125 columns.
- **2026-12-27, the direction brain tested on 16 fresh pairs** (seeds 651–666, today's size, `--pull-credit lean` in both, `results/fe_long_q`), less the arrangement in series:

  | Moves | Open field: catches per 1,000 | 6 walls: catches | 6 walls: aim |
  |---|---|---|---|
  | 0–4,000 | +11.1 [6.0, 16.1] | **−5.0 [−7.4, −2.6]** | **−0.05 [−0.08, −0.02]** |
  | 4,000–8,000 | +13.7 [8.1, 19.6] | −2.3 [−6.3, 2.4] | −0.03 [−0.07, 0.02] |
  | 8,000–12,000 | +11.5 [5.0, 18.1] | +2.5 [−2.7, 7.6] | +0.02 [−0.02, 0.06] |
  | 12,000–16,000 | +10.9 [3.7, 17.8] | −2.4 [−8.0, 3.1] | +0.01 [−0.03, 0.06] |

  As predicted: better in the open for the whole life, slower to learn among walls, no clear difference once grown. S.6c is done; the direction brain stays the default.
- **2026-12-27, S.15, second half: other sizes round 108 × 100** (8 cats, seeds 641–648, moves 4,000 to 8,000, `--pull-credit lean`; `results/fe_bigsizes2_card`), less the big brain as it is:

  | | Open field (172.8) | 6 walls (34.2) |
  |---|---|---|
  | Sight, 6 rows | −12.0 [−24.6, −0.7] | **−26.4 [−38.3, −14.0]** |
  | Touch, 6 rows | +1.9 [−2.0, 6.2] | −2.5 [−10.8, 6.5] |
  | Reward, 3 × 9 | **+14.4 [8.4, 20.6]** | −2.4 [−15.3, 6.9] |

  The same as round the small brain: sight has to stay shallow, touch makes no difference, and a reward brain with 9 levels of hunger catches more in the open. That now holds on two sets of seeds and two sizes of the central brain (+7.8 [2.7, 13.2] there), with the same aim. Among walls two of its eight cats were stuck against one, so it needs 16 fresh pairs before it becomes a default. S.15 is done but for that.
- **2026-12-27, the start panel**: every brain's ways in and out and the sight brains' columns can be chosen; "Return this page to defaults"; set-ups can be saved, loaded and deleted (two come ready-made: today's brain and the big one, 100 × 108); the panel remembers what was last played (`--panel-file`); Quit.
- **2026-12-27, `--pull-credit lean` is the default**, and the digests follow the brain again. With a mouse in sight a route learns the mean of what its pulls say, by the units each carried, not their sum. In the big brain among walls +4.8 catches per 1,000 moves [1.4, 8.4], no change in the open; no clear difference in the small brain. Verified first: `--output-brains series --pull-credit sum` gives all nine golden digests of before, and the tape digests (rooms with `--wall-credit union` as well: its digest had been left behind when the wall's bug was fixed, and I had taken its failure for the direction brain's). `test_directions_out.q` now checks both rules.
- **2026-12-27, bug fixed: a run could lose the brain's last map.** The brain sent it, saved its files and hung up; a game that was busy for those few milliseconds lost it (one Godot check failed once in four runs; with the game held up for 1.5 s at that point, always). Now the brain's `stop` is the last thing it says, and it waits for the world to hang up (`--goodbye-s`, 10 s). With the same hold-up all 107 checks pass. What a brain does and learns is unchanged. Both full suites pass.
- **2026-12-27, prediction for nine levels of hunger on fresh seeds** (written before it runs; seeds 667–682, lives of 8,000 moves, open field and 6 walls, last half; `results/fe_hunger_q`, `fe_hunger_card`). Two pairs: today's brain and the same with `--reward-cols 9 --reward-outputs 5`; the big brain (108 × 100) and the same with `--reward-cols 9`. In the small brain only what goes into the reward brain differs this time: in S.15 its central brain had to grow to 9 rows for the 9 outputs, so that result was of two changes. I expect more catches in the open in the big brain (by 5 to 15 per 1,000), no clear difference among walls in either, and in the small brain less than S.15's +7.8. Wrong if the big brain's interval in the open includes 0, or a wall interval excludes it.
- **2026-12-27, nine levels of hunger don't help: the prediction was wrong** (16 fresh pairs, seeds 667–682, last half of 8,000 moves, catches per 1,000 moves, nine less five; `results/fe_hunger_q`, `fe_hunger_card`):

  | | Open field | 6 walls |
  |---|---|---|
  | Today's brain | +4.8 [−2.6, 12.9] | +1.1 [−4.2, 6.3] |
  | 108 × 100 | −8.3 [−21.6, 4.0] | −1.6 [−7.1, 3.9] |

  I expected +5 to +15 in the open in the big brain. The two earlier sets of 8 cats (+7.8 and +14.4, both intervals clear of 0) don't hold on fresh seeds; among many sizes tried, some look good by chance. In the first half of life among walls the aim is a little worse in the small brain (−0.03 [−0.05, −0.01]) and more cats are stuck (3 against 1, big 5 against 3). Five levels stay. S.15 is done: no other size of the brains round the centre is better than today's.
- **2026-12-27, how S.16 is run** (written before its new lives; the user wants a plan's test near 20 minutes, and every stage at full length would take the big brain hours). Seeds 667–682, 16 pairs, half a life = 4,000 moves. The open field and 6 walls are the lives of the hunger test (`big` and `today`, five levels), raised on these seeds with the same code; I had seen each brain's own averages there, not their difference. New: 6 walls + 3 mice + a dog, walls that come halfway, legs reversed halfway (and cats born so), the dark, and the scripted cats. Left out: the long climb, moving walls, the dog that comes or goes, mice that become few. BS9 to BS12 stand as written; BS10 was made while the wall's bug was still in the brain, so I now expect it to fail. Added, **BS13:** with three mice and a dog the big brain does no better than today's (wrong if the interval of catches excludes 0).
- **2026-12-27, S.16: both fundamental experiments, 108 × 100 beside today's brain** (16 pairs, seeds 667–682; `results/fe_verdict`; tables in [BRAIN_SIZES.md](../../researchNotes/BRAIN_SIZES.md) §2). Second half of 8,000 moves, score with 1 the planner: open +0.13 [0.07, 0.18]; 6 walls +0.09 [0.02, 0.19]; 6 walls, 3 mice and a dog −0.00. Walls that come: settled +0.07 [0.02, 0.14]. Legs reversed: 1.1 catches against 0.0, aim −0.06 against −0.38.

  | | Result |
  |---|---|
  | BS9 | Held by its letter: open +13.5 [6.8, 19.9]; 6 walls in the last quarter +6.6 [−0.7, 15.4]. Over the whole second half the walls interval is clear of 0, so "no more with 6 walls" isn't what I'd say now |
  | BS10 | **Wrong**, as expected since the wall's bug was fixed: none of 16 is stuck among 6 walls, of either. But with 3 mice and a dog 5 big cats are, and none of today's |
  | BS11 | **Wrong:** just after the walls come both keep 4% of their catches; settled the big one keeps more, 11.7% against 7.9% (+3.7 points [0.8, 7.5]) |
  | BS12 | Held: 1% and 0% won back |
  | BS13 | Held: −0.3 catches [−1.9, 1.8] |

  Left out for time: the long climb, moving walls, the dog that comes or goes, mice that become few.
- **2026-12-27, bug fixed in `fundamental.sh`:** the dark stage showed every arm a recording made with today's 16 receptors; the big brain refused it 48 times and the script reported success. Each kind of eyes and whiskers gets a recording of its own, and a failed life fails the experiment (`test_fundamental.q`). In the dark the big brain is empty after a move.
- **2026-12-27, the goals of §0:**
  1. *Keeps up:* passed but for a hair. In the real-time game on a quiet machine 99.9% of moves took under 20 ms in the open field, 99.6 and 98.9% with 6 walls, 3 mice and a dog (97.6% when first measured).
  2. *Learns:* passed.
  3. *Uses its room:* passed on its measure (46% of the cells, different ways for different situations).
  4. *Both experiments:* done, short of the stages named above.
- **2026-12-27, the brain view on a quiet machine:** 30 frames a second with today's brain, 24 with 108 × 100. The 4 to 5 seen before came from the experiments running beside it.
- **2026-12-27, prediction for the last rung of S.8, 1,036 × 16** (`--central-rows 16 --receptors 512 --eye-outputs 512`; 8 cats, seeds 667–674, 8,000 moves, open and 6 walls, beside the lives of S.16; `results/fe_wide_card`): in the open within 10 catches of 108 × 100, among 6 walls no better than it. Finer eyes tell nothing new about a mouse that a 48th of a circle already points to.
- **2026-12-27, S.8's last rung: 1,036 × 16 hunts worse; the prediction was wrong** (8 cats, seeds 667–674, moves 4,000 to 8,000, catches per 1,000 moves; `results/fe_wide_card`):

  | | 1,036 × 16 | Less 108 × 100 | Less today's |
  |---|---|---|---|
  | Open field | 132.5, aim 0.83 | −39.2 [−50.6, −28.3] | −28.9 [−36.6, −21.5] |
  | 6 walls | 15.3, aim 0.39 | −11.0 [−31.2, 3.1] | +0.1 [−8.9, 9.4] |

  I expected the open field within 10 catches of 108 × 100. It still improves there from the first half (120) to the second. Why it is worse isn't known. One guess, not tested: ten times the units and outputs make every move the average of many more, and the settings of the lessons were found for 16 directions an eye. S.8 is done; only S.18, the user's decision, is left.
- **2026-12-28, S.18: the big brain is the default** (the user: "let's make the default ... whatever the most effective brain configuration was"). 48 receptors an eye, an output for each, 100 central rows; the small one is `--central-rows 5 --receptors 16`, or "Small brain (5 × 44)" on the start panel. Real-time runs start at normal speed in place of 4 times, which is what it keeps up with. No rule changed: with the small brain asked for by name, all nine golden digests are the ones of before. The tests keep the small brain. Also fixed: `scripts/godot/run_tests.sh` said "ok" when a test stopped with a script error.
- **2026-12-28, Stage F, first results** (numbers in [WHY_THESE_RESULTS.md](../../researchNotes/WHY_THESE_RESULTS.md) §3). F.2 confirmed: with walls the eyes can't see, catches ×2.9 and aim 0.83, small brain only (the big one's share is worked out from its map; not run). F.4 confirmed: judged against the average pull, ×5.0 with 3 mice and ×2.8 with a dog too. F.3a: eyes 2 rows deep make no difference, F-P2 was wrong. F.5: slowing down near the mouse makes scripted cats worse, F-P5 was wrong, and in the open the brains already equal a perfect reflex at their pace. F.6: neither rows nor receptors do it alone, F-P6 was wrong about the receptors. F.7 so far: 44 × 32 wins back 11% of its catches on reversed legs and is still rising, 44 × 100 only 2%: F-P8 half wrong.
- **2026-12-28, F.9 added at the user's word** (walls as "a wall of light"): the eye that adapts is built, off by default, tested in `test_eyes.q`; its runs are under way.
- **2026-12-28, the user: "are the site brains doing some pre-processing there?"** Measured (four cats a kind raised among 6 walls; pictures they had seen, sent through their real brains 80 to 100 times: whole, only the mouse in them, only the walls). Per move 40 units of wall and 3 of mouse go in. A newborn's sight brain hands on 43% of the wall and 39% of the mouse; a grown one 2.5% and 57% (so more mouse than wall comes out: 13 to 1 in, 0.8 to 1 out); with colours apart 1.5% and 69% (0.35 to 1). So it learns to sift. It doesn't combine: what is handed on from the whole picture is the sum of what is handed on from its parts, output by output, within the noise, and 95 to 100% of it leaves beside where it came in. Each unit is judged by its own colour, width and direction, never by what is around it.
- **2026-12-28, F.3 b, 4 columns a cone, 6 walls (16 pairs): 40.5 against 15.8 (+24.7 [17.6, 31.7], ×2.6), aim 0.40 → 0.68.** In the open 135 against 161 (−25, 11 pairs so far). F-P3 right among walls, wrong in the open.
- **2026-12-28, F.3, F.7 and F.9 done** ([WHY_THESE_RESULTS.md](../../researchNotes/WHY_THESE_RESULTS.md) §3.6 to 3.9). F.3 b: 40.5 and 34.8 among 6 walls against 15.8, 136 and 131 in the open against 161. F.7: a quarter turn costs the big brain a third (68% won back, F-P7 right). F.9: the eye that adapts changes nothing among walls (−0.4 [−3.5, 2.5]); F-P9 was wrong: the walls aren't too loud, they are too like the mouse. The big brain's runs with it (N = 4) go on beside the baseline.
- **2026-12-28, first combinations.** Colours apart with 100 central rows (8 cats): 159.9 in the open (−1.5 [−9.3, 4.3] against the small brain, where 5 rows lost 24) and 37.8 among 6 walls (+22.6 [8.6, 32.4]): F-P11 right about the open, 2 short of its 40 among walls. Colours apart and judged against the average pull, 6 walls + 3 mice, small brain, 16 pairs: 49.2 against 5.4 (+43.9 [39.5, 49.4]), either alone 26.7 (the judging) or not run (colours): F-P12 right. The adapting eye adds nothing clear to the judging (29.2 against 26.7). Next: both in the 100-row brain on fresh cats (F-P13).
- **2026-12-28, the adapting eye isn't useless after all:** with 3 mice and a dog it adds 5.3 [2.8, 7.7] to the fairer judging (small, 16 pairs) and by itself makes the big brain's 5.2 into 16.0 (8 cats). With one mouse it still changes nothing. A candidate for the dog's worlds if the combination on fresh cats leaves room there.
- **2026-12-28, F.10 done, F-P10 right:** no clear difference anywhere from sight brains that forget four times as slowly, alone or with the others forgetting faster (note §3.10).
- **2026-12-28, F.8 on fresh cats, F-P13 right in every world** (note §3.11): 6 walls 45.5 against 24.3, 3 mice and a dog 43.7 against 6.0, walls that come halfway 30.7 against 14.1, the open 163.0 against 173.8. It keeps up with the game (9.1 ms a move). Turned legs are running (8 cats). Whether it becomes the default is the user's decision.
- **2026-12-28, turned legs with both changes (8 cats):** a quarter turn wins back 52% (today's default 68%, other seeds), a half turn nothing. Wider without being deeper costs reach, as THEORY.md §13.2 says. F.8 done; the default is the user's to decide (asked 2026-12-28, with 3 costs: 6% fewer catches in the open, a third more bites, slower relearning of its own legs).
- **2026-12-28, the default is the brain of F.8** (the user: "Yes, of course, make the most effective brain the default there"). 16 receptors an eye, 4 columns a cone, an output for each cone (96), 100 central rows, `--pull-baseline on`: sight 3 × 388, central 100 × 204, direction 3 × 196. *Checked:* with no flags at all it is the tested brain bit for bit (300 moves with walls, three mice and a dog, against the code the runs were made with), and so with 5 rows on three recordings; the older ways, asked for, give the nine golden digests of before. Three digests of today's ways are added, on 5 rows. A cone with one column has no room beside its output to let go, so with `--cone-columns 1` an eye has one output a receptor, as before. A run's summary now says `coneColumns`, `pullBaseline`, `eyeAdapt` and `sightDecayMult`, which it didn't. *In the game:* boxes for both settings, four set-ups to load (today's, today's with 5 rows, 108 × 100, 44 × 5), and the panel's rules allow up to an output for each cone. In the brain view the speed brain's name was cut off and its text ran over the direction brain's at this width; fixed. *Time:* 6.7 ms a move on the card (99%: 16.8), 2.0 in q with 5 rows (99%: 22.6), so without a card `--central-rows 5` keeps up. Tests: q 851 checks, Godot 213 and 127, all passed. The tests keep the 44 × 5 brain.
- **2026-12-28, beside the plan: the world can be changed by hand while a run goes on** (the user: "is there a way to manually change the configuration of the environment midway through a manual run? ... if I can't, can you add in a component"). `E` in the game: mice, dogs, walls (none, blocks, pillars, one wall, rooms; blocks elsewhere). From the next tick on; saved with the run and made again by a replay, tick for tick. `--conditions` takes the worlds with walls of their own too (`roomsm1d0`). No effect on what a brain does with the same world.
- **2026-12-28, the plan is being finished** (the user's yes). Stage G added with its predictions. F.11 became [SIGHT_SORTING_PLAN.md](https://github.com/Oiubrab/questions/blob/sight-sorting/plans/current/SIGHT_SORTING_PLAN.md). Found on the way: among 6 walls the best reader that weighs each cone alone points at the mouse with 0.83, today's cats with 0.68, one that takes a receptor's cones together 0.89. So most of what is lost there is lost without any need for combining.
- **2026-12-28, G.1: both experiments, every stage, for the default brain beside the small one** (16 cats, seeds 683–698, `results/fe_default/report.txt`; tables in [FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md) §10):

  | | Result |
  |---|---|
  | E1 | Held: ahead at every level with walls, by 0.18 to 0.43 in score, all intervals clear of 0; the open 163.0 against 156.3 |
  | E2 | Held: one dog costs it 11% (48.9 → 43.7). A second costs 30% |
  | E3 | Held: 29.1 at the top level, the reflex cat 82.3 |
  | E4 | Held: +5.1, +7.5 and +7.7 bites at levels 4, 5 and 6 |
  | E5 | Held: walls that move 0.36 → 0.38; after a dog comes 0.26, cats raised with one 0.27 |
  | E6 | Held: +0.10, +0.23, +0.22 in score at levels 1, 2, 3; also at 5 and 6, not clearly at 4 |
  | E7 | **Wrong, narrowly:** 88% [83, 96], not 90% |
  | E8 | Held for this brain: nothing left after one move. The small one keeps 0.4 to 3.7 units after two in most worlds, so "like the small brain" was wrong |

  Not measured: the other changes undone again, and legs turned back.
- **2026-12-28, G.2, its room:** nine tenths of the traffic in 27% of the cells among 6 walls (E9 held), 70% with 3 mice and a dog. Different situations take different ways among walls (0.24 to 0.36 beyond chance), but a dog in view hardly changes them (0.04): of use to the `pain` plan. `scripts/probes/room.sh` wasn't executable; it is now.
- **2026-12-28, G.2, its speed** (the game in real time, 10,000 moves in each world, quiet machine, seed 701; `results/rt_default`): back in under 20 ms, the whole way there and back, 99.2% of moves in the open, 99.8% with 6 walls, 99.6% with 3 mice and a dog; median 9.4 to 9.6 ms, 49.9 moves a second of 50. The brain alone 8.6 ms, 99% under 12. **E10 held.**
- **2026-12-28, the goals of §0, for the default brain:**
  1. *Keeps up:* passed (99% of moves under 20 ms in all three worlds).
  2. *Learns:* passed. Its aim in the open is 0.88 against the small brain's 0.86, its catches 163 against 156 (16 pairs).
  3. *Uses its room:* passed (27 to 70% of the cells for nine tenths of the traffic, ways of their own for different situations; not for the dog).
  4. *Both experiments:* passed, every stage, but for undoing most changes again.
- **2026-12-28, the end.** Both test suites pass on the final code: 852 checks in q, 115 + 239 + 133 in Godot. Nine of the ten predictions of Stage G held. What the plan leaves open: it can't unlearn (`relearn`), keeps nothing between moves (`memory`), learns nothing about dogs (`pain`), and uses less of what it sees than it could (`sight-sorting`). Plan completed.
