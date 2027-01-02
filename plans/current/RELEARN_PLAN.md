# Plan: a brain that can unlearn, and that stays alive inside
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-26): planned, not started** (branch `relearn`). The predictions in §6 were written before any run of this plan. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§10). The decisions in §8 belong to the user.

## 0. Goal

Two things today's brain can't do, and the project is about both:

1. **Unlearn.** When what it knows becomes wrong, it should lose it and learn the opposite. The user (2026-12-26): the system should "learn and relearn and get things wrong", and "Forgetting things is really important … dynamic as opposed to a static system."
2. **Have something of its own inside.** The moving energy is the thinking. When the senses go silent, the thinking stops within a few moves.

Done when, on 16 fresh paired seeds:
- **a cat whose legs are reversed halfway through life** wins back at least 0.8 of its catches within 8,000 moves, and so does one whose legs are turned a quarter;
- **a cat born with reversed legs** hunts at least 0.8 as well as one born with normal legs. (Then what it does is learned, and not how it was wired);
- **its brain still holds at least a fifth of its energy** 10 moves after its senses go silent, in a grown cat with walls around, and we can say whether that energy does anything;
- **both fundamental experiments** have been run beside today's brain, and the user has seen what it cost.

This comes before training wheels (branch `training-wheels`). There the lessons are taken away, and what is left has to carry on by itself. A brain that can only do what it was born to do would pass or fail that test for the wrong reason.

## 1. What is known

Setting for all of it: open field, `--lockstep --tick-rate 10`, catches per 1,000 moves, seeds from 401. Screening only: 4 or 8 cats.

### 1.1 Today's brain can't unlearn; the one before the two eyes could

Legs reversed after 3,000 moves, by 500 moves:

| Brain | Before | After the change |
|---|---|---|
| **today** (8 cats) | 147, aim 0.83 | **0 all the way**; aim −0.48, −0.35, −0.31, −0.26, −0.22, −0.17 |
| **before the two eyes** (commit `27d3570`, 4 cats) | 73, aim 0.86 | 0, 6, 12, 19, 35, **36**; aim −0.49, 0.02, 0.18, 0.29, 0.44, **0.51** |

So we broke this on 2026-12-26. The same in cats born with other legs, at 2,500 to 3,000 moves:

| Brain | Legs | Catches | Aim |
|---|---|--:|--:|
| today (two eyes, 16 outputs each, central brain 44 wide) | normal | 148 | 0.83 |
| | a quarter turn | 114 | 0.74 |
| | reversed | **0** | −0.23 |
| two eyes, 8 outputs each (28 wide) | reversed | 5 | 0.04 |
| one eye, 8 outputs (20 wide) | reversed | 19 | 0.23 |
| | normal | 154 | 0.86 |
| before the two eyes (20 wide, named mouse) | reversed | 31 | 0.43 |

**Read across:** the wider the central brain, the worse. But the narrow brain of today still learns more slowly than the old one, so width isn't all of it.

### 1.2 What has been tried, and failed

Cats born with reversed legs, 3,000 moves, 4 cats each:

| Change | Catches at the end | Aim |
|---|--:|--:|
| 24 or 36 steps a move, for 15 | 0 | −0.20, −0.31 |
| 8 or 12 central rows, for 5 | 0, 2 | −0.13, −0.02 |
| the strip's two ends joined (24 steps) | 0 | −0.24 |
| no downward pull in the central brain (48 steps) | 0 | −0.05 |
| **both of those** | **4** | **0.07** |
| ... and no pull cost, no letting go | 6 | 0.11 |
| today's shape, no pull cost, no letting go | 3 | 0.01 |
| strengthening by use from the formula (`--hebb derived`), for 600 | 0 | −0.29 |

- **Each helps the aim a little, and none is enough.** Joining the ends without a downward pull also costs: with normal legs 82 catches at the end instead of 148, and falling.
- The joined strip and the pull were tried in a throwaway copy: the learning scales (Phase D, `.scale`) still reckoned with the old shape. Done properly it may do better.

### 1.3 Why, as far as we know

- **The way across is long.** From where the mouse in the east is reported to the outputs for west takes at least 16 steps in the central brain. A move has 15, and the eye takes at least 3 of them. In the brain 20 wide it takes 7 or 8.
- **Almost nothing goes there by chance.** Of a newborn's energy, about 5 parts in a million leave by the opposite direction (8 in a thousand when the brain is 20 wide). A route that is never used can't be strengthened.
- **More steps alone don't help,** so distance isn't the whole cause. The rest is unknown, and finding it is Stage A.
- **The strip has a seam:** east and north-east are neighbours in the world, and lie at opposite ends of it.
- **How it came about:** every output got an entry cell of its own (the user's rule), so the two eyes made the brain more than twice as wide. Its 5 rows stayed, and the steps are chosen so that 60% of the energy gets *out*, which a wide brain with a downward pull does quickly.

### 1.4 Nothing stays inside

Units of energy inside, grown cats with 6 walls (8 cats, learning stopped, reward brain not heard):

| | with senses | after 1 | 2 | 3 | 5 | 10 moves of silence |
|---|--:|--:|--:|--:|--:|--:|
| today | 7.6 | 2.9 | 1.75 | 1.0 | 0.75 | 0.5 |

A newborn in the same place holds 57, and is empty in the end too. Learning takes away what carries on: it carves straight ways out. (The older brains did the same: OBSTACLES_RESULTS §4.4.)

### 1.5 Carried over from the balance plan (2027-01-02)
Signs from short tests (4 cats an arm unless it says 8), made on 2027-01-02 during the balance plan. The code, off by default, and the full tables are on branch `balance` (its plan §1.8, §1.9 and §9) and come to `main` with it.

Legs reversed after 2,000 moves; catches per 1,000 moves:

| Central brain (columns × rows) | Last 500 before | At the end, after the turn | Moves after the turn |
|---|--:|--:|--:|
| 44 × 32, a strip | 129 | 8 | 4,000 |
| 44 × 32, **a ring** | 125 | **64** | 4,000 |
| 44 × 32, a ring, lessons at full size (`--depth-gamma 0`) and a bent relaxation | 120 | **86** | 4,000 |
| 44 × 100, a ring, lessons at full size | 84 | 64 | 3,000 |
| 108 × 100, a ring, lessons at full size | 134 | 2, its aim rising from −0.42 to −0.12 | 3,000 |
| 204 × 100 (today's), a ring, lessons at full size | 114 | 0 | 3,000 |
| 204 × 5, many small maps (branch `cell-network`), 8 cats | 138 | 124 | 3,000 |

- **The strip's edge was a cause of its own.** Relearned 44 × 32 strips were right for a mouse in the west and south (0.2 to 0.85; 1 is wholly right) and wholly wrong in the east (−0.92 to −0.95): they had learned "everything sideways", and at the edge there is no sideways. The cat is then held there, because fleeing the mouse keeps it in the east ([relearned_ways.py], `scripts/probes/` on `balance`).
- **Reach and no edge are both needed.** This is why joining the ends failed in §1.2: in 5 rows and one wide map nothing gets across.
- **The second reversal goes faster than the first** (44 × 32, ring: 76 against 104 catches after 2,500 moves each).
- **Use:** cutting `--hebb` to 111 stopped relearning on the 44 × 32 strip (1% won back against 11% with 600, both at 4 times the relaxation). That speaks against RL3.
- **Relaxation:** without it relearning is slower (71% won back against 89%; 204 × 5, 8 cats).
- **Energy inside when a move ends:** 0.3 units on average in today's brain. Stage C starts from nothing.

**What this leaves open here:** the ring is built and works, but decision 2 (may the edges change?) is the user's and was skipped. The reward brain still enters by the right-hand column, which on a ring is no edge any more; what that does hasn't been looked at. Reach at 100 rows and full width isn't solved. **The central brain stays deep** (the user, 2027-01-02): fewer rows are no way out.

## 2. The idea

**First find what broke, then change the shape.** The step from a brain that unlearned to one that can't was taken in one evening, and it has few parts: the eyes, the width, five new lessons and constants, the speed brain. They can be put back one at a time, with a test that takes a minute.

**Then the shape,** by one rule instead of a constant: *a brain is as deep, and has as many steps, as it needs for energy from any entry to reach any output within a move.* Today's rule for steps asks only that enough energy gets out.

**Then what stays inside.** Nothing is added that thinks for the brain, no store and no clock (those are the plans `memory` and `metronome`). The question here is only whether its own shape lets energy stay: a weaker downward pull, ways back up, routes that aren't all worn into one.

## 3. Stage A: what broke it

One change at a time, from the old brain towards today's and from today's back. The test: `STAGES=body`, 8 cats, 3,000 moves and 3,000 more. About a minute an arm.

| Part | How |
|---|---|
| the width | `--eyes 1 --eye-outputs 8`, `--eye-outputs 8` |
| the named mouse, against an eye that sees everything | commit `9d2e249`, whose default has the named mouse and whose `--eyes 2` has the eyes |
| letting go, and its blame | `--let-go off`, `--let-go-gain 0` |
| what a pull costs and earns | `--pull-cost 0`, `--pull-gain` |
| how hard a lesson is, against use | `--reward-scale 0.25`, `--hebb 51` |
| a pull judged by the mouse it points to best | code |
| the speed brain | `--speed-brain off` |
| learning that scales from the output (Phase D) | `--depth-scaling off` |

Look at the weights as well: after the change, what still holds the old way up? Use strengthens a route each time it is taken, wrong or not. If a wrong route earns more by being used than it loses by being judged, it can never be unlearned (CATCH_RATE_ANALYSIS.md §3.2 has the condition; `--hebb derived` alone didn't mend it).

## 4. Stage B: a shape that can reach

What Stage A leaves over. Each is for every brain, by a rule in `.scale`, and not for this one's numbers.

1. **Steps and rows from the reach.** Work out the longest way from an entry to an output, and choose the steps so that a move is long enough for it.
2. **The two ends of the strip joined** (a ring) in the central brain, so that no direction is at an edge. The reward brain enters by the right edge and would need another place: see decision 2.
3. **A weaker downward pull,** in the central brain only, from 1 (today's) to 0.
4. **Narrower:** the same outputs of the eyes over fewer columns, two entry rows for instance. Each output keeps a cell of its own.

The C kernel, the q rule, `.trace`, `.scale` and the lab copy all know the shape, so each has to follow, and `test_kernel.q`, `test_conservation.q` and `test_substrate.q` have to go on passing.

## 5. Stage C: what stays inside

Measured by the stage `dark` of `fundamental.sh`: what the brain holds after its senses go silent.

1. **What Stage B did to it already.** A weaker pull and a ring should both hold energy longer.
2. **Ways back up.** Some of what leaves the central brain comes in again at the top, by cells of its own and routes that learn. A brain feeding itself is the smallest system built from systems of its own kind.
3. **Is it worth anything?** Energy that only lingers is noise. It counts if it tells the next move something beyond what is sensed (the measure *plan*), or helps when a mouse goes behind a wall, or makes the cat's ways more varied without making it miss.

## 6. Predictions (2026-12-26, before any run of this plan)

| | Prediction | Wrong if |
|---|---|---|
| RL1 | No single part explains it. The width does most | putting back one part other than the width brings back over half of what the old brain won back |
| RL2 | With the named mouse and today's width, unlearning is as bad as with the eyes | it wins back over 0.2 |
| RL3 | Weaker use (`--hebb` near 51) helps the narrow brain and not the wide one | the wide one wins back over 0.2 |
| RL4 | With reach by rule, a ring and half the pull, a cat born with reversed legs makes at least 60 catches by 8,000 moves | fewer than 30 |
| RL5 | It costs something in the open: 10 to 30% of the catches with normal legs | none, or over 40% |
| RL6 | With walls it costs nothing, because there the way to go is often not straight at the mouse | clearly fewer catches at b6m1d0 |
| RL7 | Half the pull and a ring don't keep a fifth of the energy for 10 moves. Ways back up do | the first alone does, or the second doesn't |
| RL8 | Energy that stays gives a plan of at least 0.02 bits more with walls | the interval includes 0 |

I expect RL1 and RL4 to be the shakiest. All the parts of the shape together gave 4 catches in §1.2.

## 7. Tasks

- [ ] **RL.0** Merge `main`. Run `STAGES=body` on today's brain and on `27d3570`, 8 cats, and get §1.1 again. *Accept:* the same picture.
- [ ] **RL.1** Stage A, every row of its table, in batches of a minute. *Accept:* a table of what each part costs in unlearning, and the smallest set of parts that brings it back.
- [ ] **RL.2** Which routes hold the old way up after the change, and what they earn and lose a move. *Accept:* the condition for unlearning, written with this brain's numbers, and right about at least four arms of RL.1.
- [ ] **RL.3** *(user)* Show both, and decide what of Stage B to build.
- [ ] **RL.4** Steps and rows from the reach, in `.scale`, with a test. *Accept:* in every shape the tests build, energy from each entry can reach each output within a move.
- [~] **RL.5** *(2027-01-02: the ring is built on `balance` as `--central-ring`, in q, on the card and in `.trace`, tested; the pull and the narrower entry aren't.)* The ring, the pull and the narrower entry, as settings, in the kernel, the q rule, `.trace` and `.scale`. *Accept:* the kernel and the q rule agree bit for bit with each; energy is conserved; with all of them off the brain is byte for byte today's.
- [ ] **RL.6** Screen them, 8 cats: legs reversed, legs a quarter, normal legs, 6 walls. *Accept:* the best set chosen by what it wins back, with its cost in catches beside it.
- [ ] **RL.7** Stage C.1 and C.2, by the stage `dark`. *Accept:* §0's fifth, or a clear reason why not.
- [ ] **RL.8** Is what stays inside of use (C.3)? 16 cats, 6 walls, and `--blink`. *Accept:* reported either way.
- [ ] **RL.9** The two fundamental experiments, 16 fresh seeds, today's brain beside the new one, all stages. *Accept:* the report, and RL1 to RL8 marked right or wrong.
- [ ] **RL.10** *(user)* The default, by decision 1. Then the docs, the golden digests, and the plan to `completed/`.

## 8. Decisions for the user

1. **What may it cost?** *Suggested:* up to a third of the catches in the open field, if it can unlearn. A cat that catches 100 and can change is closer to this project than one that catches 148 and can't.
2. **The downward pull and the edges are part of the original design.** May they change in the central brain? *Suggested:* yes, as far as the results ask. If the strip becomes a ring, the reward brain needs another way in, a row of cells at the top like a sense for instance. That would also end its push to the north-east, which the training wheels plan has on its list.
3. **How strong is strengthening by use?** It is set by hand at 600, because that caught more; the project's own formula gives 111, against the rule that such constants come from the equations. *Suggested:* correct the formula for eyes with many units (RL.2 gives what it needs), then remove the hand-set number.
4. **Should learning and forgetting run by the second or by the move?** Today by the move. The game makes 50 moves a second and the experiments 10, so the cat on the screen learns, and forgets, five times faster than the cats we test (half of an unused route in 11 seconds, against 55). It was chosen knowingly (viewer plan §10.3). *Suggested:* leave it, and confirm final results once at the game's 50 moves (`WORLD="--lockstep"`).

## 9. Risks

- **The old brain relearned partly because it was told which was the mouse.** Then the way back isn't open, since eyes report what they see. The one-eyed brain (19 catches, aim 0.23) says some of it comes back without that.
- **More steps and rows make a move slower.** At 50 moves a second there are 20 ms for each. Measure it with `--timing-log`.
- **A brain that holds energy may answer late:** a mouse seen a second ago pulls against the one in sight. The aim will show it.
- **Overlap.** `brain-sizes` (every brain's size as a setting) needs RL.4's rule; `memory` and `metronome` add activity where this plan asks only what the shape can hold; `training-wheels` comes after.

## 10. Progress log

- **2026-12-26.** Written after an audit of what in the project goes against its idea. The user asked which of three problems could be mended within an hour. The third (the tests don't ask about unlearning) was, on `main` (`ac5406b`): the stages `body` and `dark` of `fundamental.sh`, whose report had been failing since the cat-speed change. The first two are this plan: every quick remedy in §1.2 failed.
- **2027-01-02.** §1.5 carried over from the balance plan, which had built the ring without this plan's RL.3 and decision 2. No run was made for this plan itself.
