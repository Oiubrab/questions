# Plan: a big brain (100 × 100) that works, fast enough for the game

> **Status (2026-12-27): planned, not started** (branch `brain-sizes`). Next in line. Rewritten on this date: the first version (`git show 4be717d:plans/current/BRAIN_SIZES_PLAN.md`) set out to document what each size does; this one sets out to make a big brain work, and keeps the first one's settings and game panel as Stage E. §2 is measured or calculated; no cat has been raised at a new size. The predictions in §5 were written before any such run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

## 0. Goal

The user (2026-12-27): "the whole point of this is to generate complexity within the brain so that it starts to think for itself. And that's not going to happen with a 12 by 5 matrix." And: "If we could get a 100 by 100 central brain to work and also be efficient enough … in a reasonable time for the game, for each game step, that would be amazing. That would give so much space for all sorts of complexities to rise up." In the end "this system should be able to handle thousands, or eventually millions and billions of these cells. Maybe not on this particular machine."

This is also the unfinished half of the credit-trace plan. Its goal 2 was that a 9-row brain learns to aim. The deeper brains were dropped from its test to finish it, so nobody knows yet whether rewards that follow the energy let a deep brain learn.

**Done when a central brain of at least 100 × 100:**
1. **keeps up:** 99% of moves take under 20 ms (the game's 50 moves a second), everything included;
2. **learns:** on 16 fresh paired seeds in the open field, its aim is within 0.05 of today's brain and it makes at least 0.9 of its catches, given as long a life as it needs (the length is reported);
3. **uses its room:** more of it is at work than in today's brain, and different conditions (mouse alone, wall near, dog near, nothing in sight) take different routes through it (§4);
4. **has been through both fundamental experiments** beside today's brain.

And: every brain's size is a setting, with a note on what each does; and we know what a graphics card would give and at what size it starts to pay.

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
| 108 × 5 | not noted | 1.2 ms | 5.2 ms | 0.2 s |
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

### 2.4 The graphics card

**The q licence here doesn't include it.** KX's GPU module is installed (`~/.kx/mod/kx/gpu.li64.so`, 2.9.0), and loading it fails with "license must include 'gpu' feature flag". [KX sells it as an add-on](https://code.kx.com/kdb-x/modules/module-index.html) (KXG); evaluations through devrel@kx.com.

**We don't need it.** The brain's steps are already C called from q. The same works with CUDA: a small function compiled with the CUDA kit on this machine, called from q under today's licence, gave the right answer on this machine's RTX 4060 (8 GB). Measured with a trivial function (doubling 10,000 numbers):

| | Time |
|---|---|
| there and back once, with copying | 0.12 ms |
| one step over 10,000 cells, in a chain | 2.2 µs |

So 231 steps can't take less than about 0.6 ms a move. The real rule will take longer.

**What stands in the way is the rule, not the licence.** Within a step the neurons take turns: each sees where the ones before it have gone. A graphics card needs them all to move at once, which is another rule with other dynamics (3D plan, C.1; decision 2).

**And a nearly empty brain gives it little to do.** The processor visits only the handful of cells that hold energy. The card does every cell, empty or not. It should pay for a brain that is much fuller, for many cats side by side, and for the signal measurement, which does touch every cell.

### 2.5 Towards millions and billions (calculated)

| Cells | Weights (64 whole numbers a cell) | Steps a move, if square |
|---|---|---|
| 10,000 | 2.6 MB | 230 |
| 1 million | 256 MB | about 2,300 |
| 1 billion | 256 GB | about 73,000 |

- **Memory:** a million cells fit this card; a billion need a room of them.
- **Depth is the harder wall.** Energy moves one cell a step, so the time to think grows with the height of the brain, however fast the machine. **Very large brains have to be many brains side by side with links between them,** and not one tall sheet. That is the `cell-network` plan, and what is learned here decides how big one of its cells should be.

## 3. Design

1. **Speed first, same rule.** Draw random numbers only for cells that act; measure the signal in C, a little every move; stop padding. None of it changes how a neuron behaves. The first changes which random number goes where, so each seed gives another life: the golden digests change, and a paired comparison shows that nothing else did.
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
- **Is the room used?** New, built in S.7:
  - *share at work:* the cells that carry half and nine tenths of the traffic, as a number and as a share;
  - *ways apart:* how different the routes used are between conditions (mouse alone, wall near, dog near, nothing in sight), against two halves of the same condition. The conditions are named only in the analysis; the brain is told nothing.
- **Worlds:** open field and 6 walls for the screens, both fundamental experiments at the end. `--lockstep --tick-rate 10`.
- **Seeds:** screens on 501–508, decisions on 509–524, the final test on 525–540. Many arms are compared, so a surprise counts only on fresh seeds.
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
| BS7 | On the graphics card, one brain as empty as today's is no faster than on the processor; 64 at once are at least 5 times faster | one is twice as fast, or 64 gain under 3 times |

BS2 and BS4 are guesses from the old brain's fading. I'm least sure of BS4.

## 6. Tasks

**Stage A: fast enough** (needed before big brains can be raised in any number)
- [ ] **S.1 Random numbers only where needed,** in `think.c` and `.kernel`. *Accept:* `test_kernel.q` still finds the C and the q rule identical on the same numbers; energy conserved; 16 paired seeds, open and 6 walls, with every interval for aim and catches including 0; new golden digests; time at 108 × 100.
- [ ] **S.2 The signal measurement in C,** spread over the moves between two measurements. *Accept:* agrees with `.scale.netSignal` to 10⁻⁹ on random and trained weights, today's shape and 44 × 16; no move is held up by more than 2 ms at 108 × 100.
- [ ] **S.3 Each brain at its own width** in the stack (`.mod`, `.syn`, history, weight files, `.trace`). *Accept:* today's brain gives the same life; conservation within and between brains; weights round-trip, and loading another size names both sizes.
- [ ] **S.4 Time and memory again,** every size of §2.1, 2,000 moves, and one real-time life in the game at 108 × 100. *Accept:* goal 1 passed or the rest of the time accounted for; how many lives fit in the licence's 16 GB; BS1 scored.

**Stage B: where does learning break?**
- [ ] **S.5 The ladder:** 5, 8, 12, 16, 24, 32, 50, 100 rows at 44 columns; then 5 and 100 rows at 108. Open and 6 walls, 8 cats. *Accept:* the curve of aim and catches over depth and over width, with the moves needed; BS2 and BS5 scored.

**Stage C: a deep brain that learns**
- [ ] **S.6 Lessons of a fixed size** (§3 point 2), punishing and rewarding. *Accept:* a test that a lesson's log-step is the same at every depth; today's brain unchanged; the ladder again from 12 rows up; BS3 and BS4 scored.
- [ ] **S.7 Is the room used?** The two measures of §4, in `q/modules/analysis/`. *Accept:* right on made-up traffic whose answer is known; run on the brains of S.5 and S.6.
- [ ] **S.8 Shorten the way** (§3 point 3), if S.6 leaves 100 rows below goal 2. One option at a time, in the order given, stopping at the first that passes. *(user)* The user sees S.5 to S.7 first (decision 4). *Accept:* goal 2, or a clear reason why none does and the largest size that does.

**Stage D: a full one**
- [ ] **S.9 Energy for the room:** 16, 48 and 96 directions for each eye; the downward pull at 1, 0.5 and 0; ways back up. On the brain of Stage C. *Accept:* goal 3 or a clear reason why not; what each costs in catches; BS6 scored.

**Stage E: every size a setting** (from the first version of this plan)
- [ ] **S.10 Settings** for rows and columns of the sight, touch, central, speed and reward brains, in the game and on the command line, each refusing what the 1-to-1 rule or the geometry rules out, in plain words. The reward brain's levels between starving and full follow its width. *Accept:* a test for each setting and refusal; today's brain unchanged; sizes recorded in `brain_summary.csv`.
- [ ] **S.11 The start panel and the brain view** at any size, up to 108 × 100. *Accept:* the panel's numbers reach the brain; screenshots at 44 × 5, 44 × 32 and 108 × 100 with nothing cut off; a 108 × 100 brain watched for 60 s without losing the connection.
- [ ] **S.12 What the other brains' sizes do:** sight 3, 6 and 9 rows; touch 3, 6 and 9; reward 3 × 5, 6 × 5 and 3 × 9. One at a time, around today's central brain and around the best big one; 8 cats, open and 6 walls. *Accept:* one table; anything that looks better confirmed on fresh seeds.

**Stage F: the graphics card** (research; can run beside the other stages)
- [x] **S.13 Does the licence allow it, and can we do without?** (2026-12-27) No, and yes: §2.4.
- [ ] **S.14 All neurons at once,** in the substrate lab (`.sub`) only: every neuron chooses, then room decides who may enter, in random order. *Accept:* energy conserved exactly; the lab's regimes compared with the rule that takes turns; the user decides whether it may go further (decision 2).
- [ ] **S.15 A trial in CUDA** of S.14's rule: one brain from 44 × 5 to 1,000 × 1,000, from nearly empty to half full, and 1 to 256 brains at once. *Accept:* the same results as S.14 on the same random numbers; a table of where the card beats the processor; BS7 scored; an estimate for a million cells.
- [ ] **S.16 Use it or not.** *(user)* Decision 3, from S.15's table.

**Stage G: the verdict**
- [ ] **S.17 Both fundamental experiments,** the best big brain beside today's, 16 fresh seeds, all stages. Predictions for it are added to §5 first. *Accept:* the report, and goals 1 to 4 each marked passed or not.
- [ ] **S.18 `researchNotes/BRAIN_SIZES.md`:** what each size does, how large a brain can be and what stops the next one, what the card gives. Then CONSTANT_SCALING.md, README and CLAUDE.md. *Accept:* every number traces to a run.
- [ ] **S.19 The default.** *(user)* Decision 5.

## 7. Decisions for the user

1. **How wide?** (a) 108, with 48 directions for each eye, so every column has an input. (b) Exactly 100, with some columns that nothing enters. *Suggested:* (a). It gives you finer eyes as well.
2. **May all the neurons move at once?** It is what a graphics card needs, and it changes the rule the brain has had since Fortran. *Suggested:* in the lab first (S.14), and decide when you can see what it does to the patterns.
3. **Ask KX for a GPU evaluation?** *Suggested:* no. Our own CUDA code runs under today's licence.
4. **How may a deep brain be changed so that it learns?** (§3 point 3.) *Suggested:* the order given there; you see the ladder before anything is built.
5. **When does the big brain become the default?** *Suggested:* when it passes goals 1 to 3 and loses no more than a tenth of the catches. If it catches fewer but forms strategies that today's brain doesn't, you decide with both in front of you.

## 8. Risks and overlaps

- **It learns, and the room stays empty.** Then size wasn't what was missing, and Stage D, `relearn` (Stage C, what stays inside) and `memory` become the way on.
- **A bigger brain unlearns even worse.** `relearn` found width bad for it. S.17 includes the stage `body`, which shows it.
- **Slow thinking looks like bad thinking.** Learning is compared in lockstep; real time is S.4's business.
- **`relearn`** wants steps chosen so that energy can reach every output (its RL.4). Here depth is chosen and steps follow by today's rule. If S.5 shows outputs that are never reached, do RL.4 here.
- **`offload`:** S.13 to S.15 answer its R.5 (would the card help?), and Stage A part of its R.1.
- **`cell-network`** and **`3d`:** S.8 (c) and S.14 are their first steps too.
- **`levels`:** more energy in a cell is another way to fill the room.

## 9. Progress log

- **2026-12-26.** First version written, then changed by the user's 1-to-1 rule.
- **2026-12-27.** The user found that credit trace had been closed without the larger brain it was meant to allow, and set the target at 100 × 100. Rewritten around that. Checked beforehand: which sizes start, their time and memory (§2.1), the licence and a CUDA call from q (§2.4). No cat was raised beyond 300 moves and no code was changed.
