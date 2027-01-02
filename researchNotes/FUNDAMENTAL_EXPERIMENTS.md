# The two fundamental experiments

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). The sizes and times below are longer than that: cut a test to fit. A longer one only at the end of a plan, to gather data (rarely, and on the user's yes), or when the user says yes to that test.

**Every plan runs both** (user, 2026-12-26). **Testing is proportionate to the work** (user, 2026-12-28): after a small change they are offered and run on a yes, and **changing conditions is the more important of the two**. A plain catch rate in one fixed world is the wrong test to rely on. The user: "Those experiments will then show not just some simplistic, can the cat catch the mouse, but can the cat deal with complex environments, come up with strategies, and also change its strategy based on that changing environment. These are two fundamental … experiments that should be run for everything that we do here."

> **State (2026-12-26): built, and run on the default brain** (§4 how to run them, §5 the reference). Built as task C.13 of `CREDIT_TRACE_PLAN.md` (branch `credit-trace`).

## 1. Rising complexity

The user: "an experiment of increasing complexity, i.e. more walls, more mice, more dogs, and increase that complexity step by step, analyzing, recording how the cat does with increasing amounts of complexity."

Each level adds one thing to the level before, so that a change in how the cat does can be put down to it.

| Level | Walls (random blocks) | Mice | Dogs |
|---|---|---|---|
| 0 | 0 | 1 | 0 |
| 1 | 3 | 1 | 0 |
| 2 | 6 | 1 | 0 |
| 3 | 6 | 3 | 0 |
| 4 | 6 | 3 | 1 |
| 5 | 6 | 3 | 2 |
| 6 | 10 | 3 | 2 |

Run in two ways:
- **Raised there:** new cats at each level. How well can this brain live in a world this complex?
- **Climbing:** one cat lives through levels 0 to 6 in turn. Does what it learned lower down help it higher up, or get in its way? Compare it at each level with the cats raised there.

**The result is the curve over the levels, not one number.** A brain that does a little worse at level 0 and holds up to level 6 is the better brain.

## 2. Conditions that change halfway

The user: "change the conditions that the cat is facing mid-experiment and see how well it does at learning a new technique … halfway through change the walls, or add a dog, or … remove a mouse."

The same cat goes on living, with its brain as it is. Nothing tells it that the world has changed.

| Change | First half | Second half |
|---|---|---|
| Walls appear | level 0 | level 2 |
| Walls move | level 2 | level 2, another layout |
| A dog comes | level 3 | level 4 |
| The dog leaves | level 4 | level 3 |
| Mice become few | level 3 | level 2 |

Then the first conditions come back for a while: does it still know its old way of living?

Three groups, same seeds: cats that go through the change, cats whose world stays as it was, and cats raised in the second world from the start.

### 2b. Its own body changes

Added 2026-12-26, because nothing here asked the hardest question about relearning: what happens when what the cat knows becomes *wrong*? The five changes above never do that. The way to a mouse in the east is still east when walls come.

Halfway through a life in the open field the cat's legs are turned, so that every move takes it another way: a quarter turn, or right round. Then they are turned back. Beside it live cats born with such legs. To hunt again the cat has to lose what it knew and learn the opposite.

**The result is what it wins back:** its catches once settled with the new legs, as a share of those before. A brain that catches more and wins back nothing is a static one.

## 3. What to record

**Changed on 2027-01-02 at the user's word:** "the only metrics we should be analyzing on is the metrics that matter". A cat is judged by its catches, its bites, how often it moves away from a dog that is near and how often it stays off the walls; after a change, by how much of that comes back and how soon. All reports take them from one place, [tally.q](../q/modules/analysis/tally.q).

| Question | Measure |
|---|---|
| Does it catch mice? | Catches per 1,000 bars, by level, beside the random, reactive and planning cats in the same world. More mice make catching easier for anyone, so compare within a level |
| Does it keep clear of dogs? | Bites per 1,000 bars, and of the moves with a dog within 20 units the % that took it further away (50 by chance) |
| Does it keep off walls? | % of moves that a wall stopped |
| How hard does a change hit it? | The same, just after the change against just before |
| How fast does it adapt? | Bars until it catches nine tenths of what cats raised in the new world do |
| Can it unlearn? | The share of its catches that comes back after its legs are turned, how many bars until half are back, and what cats born so catch (§2b) |
| Did it learn something general? | Whether it adapts faster than a new cat learns, and faster at a later change than at an earlier one |
| Does it remember? | How fast it is itself again when the old conditions return |

These explain a result and don't decide it; the report prints the first with `STRATEGIES=yes`: how planned, varied and settled its moves are, how far its habits moved (`CREDIT_TRACE_PLAN.md` §0); and how much energy stays in the brain when its senses go silent (stage `dark`).

**The results below were written before this.** Leave out their aim; their score is where the catches lie between the random cat's (0) and the planning cat's (1). `fundamental_report.q` gives any finished experiment again in the measures above.

**How to run them:** at least 16 fresh paired seeds, the brain before the change beside the brain after it, and the scripted cats (random, reactive, planner) in the same worlds. The predictions are written before the runs. The planning cat pays no heed to dogs, so at levels 4 to 6 it is a mark for catching only, not for keeping clear of bites.

## 4. How to run them

```bash
scripts/experiments/fundamental.sh TAG                                    # the default brain, 16 cats: about an hour since the two eyes
ARMS="today=;noMeta=--ablate-meta" scripts/experiments/fundamental.sh TAG  # any arms, as name=brain flags; the first is the reference
```

- **Short form, for a small change** (§8; about 7 minutes): `IDS="$(print {65..76})" HALF=3000 BACK=0 SETTLED=1500 SCRIPT_BARS=3000 STAGES="levels change body scripts" LEVELS="b0m1d0 b6m1d0 b6m3d0 b6m3d1" CHANGES="walls_come:b0m1d0:b6m1d0 dog_comes:b6m3d0:b6m3d1" BODIES="legs_reversed:L180"`. Run only the worlds a fix can reach.
- **Stages:** `STAGES="body dark"` and so on runs some of them only; the report shows the sections there are lives for. `STAGES=body` is the quick test of relearning. `dark` needs the lives of `levels`.
- **Output:** `results/fe_TAG/report.txt`, with `levels.csv`, `climb.csv`, `changes.csv` and `bodies.csv` for further work. Finished lives aren't run again, so an interrupted experiment goes on, and an arm can be added later.
- **Lengths** (0.1 s bars): raised cats live 20,000 bars and are scored on the second half; a climber spends 4,000 at each level; a change comes after 8,000, and the first world returns after 8,000 more, for 4,000. With walls the default brain goes on improving for about 8,000. All are settings at the top of the script.
- **The world** waits for the brain and cuts time into 0.1 s (`--lockstep --tick-rate 10`), so a run can be repeated exactly. Walls depend only on the seed and the layout's number, so every arm meets the same ones.
- **In the game:** `--conditions "b0m1d0:800,b6m3d1:800"` (blocks, mice, dogs; seconds in the game, bars in `cat_mouse.q`), and `--dogs N`. The brain gets no message about a change.
- **The strategy measures** are in `q/modules/analysis/strategy.q`. Checked on scripted cats with a blinking mouse: the persisting cat has a plan of 1.38 bits and the planner 0.58 in the open field; the reactive and random cats have none.

## 5. Results

> **For today's brain see §10.** §5 to §9 are of earlier brains.

### 5.1 The reference: the default brain of 2026-12-26

Settings: `scripts/experiments/fundamental.sh ref`, cats 65–80, in lockstep at 10 ticks a second.

**Predictions, written before the run.** They aren't blind. While the driver was being built I saw four other cats (901–904, 10,000 bars): about 73 catches per 1,000 bars at level 0, 27 at level 2, 10 at level 4 and 7 at level 6, where the reactive cat gets 85, 54, 101 and 89. Levels 1, 3 and 5, the climb and every change are unseen, apart from three cats with lives too short to learn in.

| | Prediction | Wrong if |
|---|---|---|
| FR1 | The score falls with complexity: about 0.7 at level 0, 0.2–0.4 at level 2, under 0.15 from level 4 on | level 4, 5 or 6 scores above 0.2 |
| FR2 | From level 1 on it is below the memoryless reactive cat | it equals or beats it at any of levels 1–6 |
| FR3 | The dog costs more than the mice bring: raw catches at level 4 are under half of those at level 3 | they are more than half |
| FR4 | No plan anywhere: under 0.02 bits, where the planner has about 0.1 without dogs | above 0.03 at any level, with the interval clear of 0 |
| FR5 | The climber has a head start over newborn cats at levels 1 and 2, and none from level 4 on | the head start is missing at 1 and 2, or clear of 0 at 4–6 |
| FR6 | When walls come, it falls at once by at least a third, then does as well as cats raised there | it settles clearly below them |
| FR7 | Walls that move hardly touch it (under 0.1 in score), because it has no map to lose | it loses more than 0.1 |
| FR8 | A dog that comes halves its score or worse; when the dog leaves, it recovers to what cats raised without one do | it keeps more than half; or it stays clearly below after the dog has left |
| FR9 | Its habits move further than an unchanged cat's when walls or a dog come, and no further when walls move | the first interval includes 0, or the second doesn't |
| FR10 | When the first world returns it is itself again within the first 1,000 bars after walls came | it scores under 0.8 of what it did before |

**Results** (`results/fe_ref/report.txt`; 16 cats, 95% intervals in brackets).

| Level | Catches per 1,000 bars | Score | Reactive cat's score | Bites per 1,000 | Aim | Plan (bits) |
|---|---|---|---|---|---|---|
| 0: open | 76.7 [74.4, 78.8] | 0.71 | 0.79 | 0 | 0.86 | 0.007 |
| 1: 3 blocks | 51.7 [49.7, 53.9] | 0.48 | 0.65 | 0 | 0.63 | 0.024 |
| 2: 6 blocks | 37.8 [34.4, 41.9] | 0.37 | 0.56 | 0 | 0.49 | 0.041 |
| 3: and 3 mice | 72.0 [68.7, 75.7] | 0.54 | 0.76 | 0 | 0.73 | 0.026 |
| 4: and a dog | 11.0 [9.4, 13.0] | 0.06 | 0.74 | 17.7 | 0.17 | 0.007 |
| 5: and 2 dogs | 8.4 [7.4, 9.5] | 0.04 | 0.74 | 29.5 | 0.14 | 0.002 |
| 6: 10 blocks | 7.7 [6.2, 9.1] | 0.04 | 0.71 | 28.6 | 0.12 | 0.002 |

| Change | Before | Just after | Settled | Cats raised there | First world back | Habits moved, less drift |
|---|---|---|---|---|---|---|
| Walls come | 0.68 | 0.44 | 0.32 | 0.33 | 0.68 | 0.334 [0.280, 0.385] |
| Walls move | 0.33 | 0.29 | 0.37 | 0.35 | 0.37 | 0.016 [−0.029, 0.055] |
| A dog comes | 0.50 | 0.15 | 0.09 | 0.05 | 0.28 | 0.174 [0.122, 0.230] |
| The dog leaves | 0.05 | 0.29 | 0.56 | 0.50 | 0.15 | 0.348 [0.307, 0.387] |
| Mice become few | 0.50 | 0.36 | 0.35 | 0.33 | 0.54 | 0.055 [0.012, 0.097] |

**What it shows:**
- **A dog breaks the cat.** One dog takes 85% of its catches, and it is bitten as often as the random cat. The memoryless reactive cat, which pays the dog no heed, loses nothing.
- **It adapts, and what it learned carries over.** After every change it does as well as cats raised in the new world, sooner than a newborn learns to. A climber has a head start of 0.09 to 0.20 over newborns at levels 1 to 3.
- **It changes its strategy when what it senses changes** (walls or a dog coming or going), and not when only the walls' places do.
- **A little plan appears where there are walls,** a quarter of the planner's at level 2. What it is made of is unknown: it may be energy left over from the last bar.

**The predictions:** eight of ten held.

| | |
|---|---|
| FR1, FR2, FR3 | held; the score rises again at level 3, because more mice suit it |
| **FR4** | **wrong:** 0.041 [0.029, 0.054] bits at level 2 |
| **FR5** | **half wrong:** head starts at levels 1 and 2 as predicted, but small ones at 4 (0.05 [0.01, 0.09]) and 5 (0.02 [0.01, 0.03]) too |
| FR6, FR7, FR8, FR9, FR10 | held |

"Adapts in" can't be under 1,000 bars, the window it is measured over, and three of the five changes reach that floor.

### 5.2 Most moves are settled by the slot's number (2026-12-26)

The user, on hearing that a tie goes to the lowest slot: "no correlation between an input and an output". Measured on §5.1's lives (second half, 16 cats a level). **72–85% of moves are ties** (at least; a tie of two slots with 2 units each can't be told from the logs). In worlds with a dog slot 0 takes 30–37% of them, where an even share is 12.5%; slot 7 can never win one.

Aim at a mouse in sight, by its direction (slice k is slot k's direction):

| Level | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 0–1 less 6–7 |
|---|---|---|---|---|---|---|---|---|---|
| 0 | 0.86 | 0.85 | 0.87 | 0.89 | 0.87 | 0.85 | 0.88 | 0.81 | 0.01 [−0.03, 0.03] |
| 1 | 0.89 | 0.82 | 0.85 | 0.80 | 0.78 | 0.76 | 0.75 | 0.56 | 0.20 [0.13, 0.27] |
| 2 | 0.87 | 0.80 | 0.76 | 0.72 | 0.68 | 0.64 | 0.67 | 0.51 | 0.25 [0.19, 0.30] |
| 3 | 0.89 | 0.85 | 0.84 | 0.82 | 0.72 | 0.66 | 0.72 | 0.59 | 0.21 [0.18, 0.25] |
| 4 | 0.68 | 0.44 | 0.29 | 0.16 | 0.05 | 0.03 | 0.04 | 0.01 | 0.53 [0.51, 0.56] |
| 5 | 0.63 | 0.42 | 0.26 | 0.12 | −0.01 | −0.01 | 0.01 | 0.02 | 0.51 [0.49, 0.53] |
| 6 | 0.65 | 0.42 | 0.27 | 0.12 | −0.03 | −0.04 | 0.02 | 0.04 | 0.51 [0.49, 0.53] |

With a dog the cat can hunt only mice in low-numbered directions. Directions differ in nothing but their number and where they leave the brain, and in the open field, where fewer senses speak, the slope is absent. Another rule for ties hasn't been run yet, so how much of the collapse at level 4 it explains is unknown: aim in direction 0 falls too.

## 6. The brain whose rewards follow the energy (2026-12-26)

A shorter form of both experiments, new default against the old brain, seeds 65–80 (`CREDIT_TRACE_PLAN.md` §6). §5 is from the brain before the 1-to-1 wiring, so compare with the "old" column here. Catches per 1,000 bars, old and new: open field 75 and 77, 6 walls 37 and 47, 6 walls + 3 mice 71 and 79, the same + a dog 18 and 39. After walls or a dog come, the new cat does as well as one raised in that world. **Its habits hardly change there beyond ordinary drift: it copes, but it doesn't find a new strategy.**

**A stricter measure of "did it change its strategy?":** compare its habits just after the change with those late in the *new* world, against a cat raised there at the same age. Habits before and after the change also differ because the cat senses new things, even when it has learned nothing.

## 7. Bodies, the wall's lesson, and two eyes (2026-12-26)

The same shorter form on 8 cats (seeds 809–816), in a world where mouse and dog have width ([vision plan](../plans/completed/VISION_PLAN.md) §8.12). Catches per 1,000 moves, for the brain of §6, today's default and the one with two whole eyes: open field 74, 75 and 147; 6 walls 47, 52 and 21; + 3 mice 77, 84 and 16; + a dog 38, 41 and 18. Hits with 6 walls: 232, 60 and 87. When walls or a dog come, today's default starts ahead of a newborn, and loses nothing once they are gone.

## 8. The clean-up of 2026-12-27: a bite stops at the weight floor

A short form of both experiments (the user: an hour is too long for this fix): 12 cats (seeds 65–76), lives of 6,000 bars scored on the second half, changes after 3,000, no return; 4 levels, walls that come, a dog that comes, legs reversed. "Before" is the same code with only the floor in `applySparseScale` and `applySparseScaleR` taken out again. Only worlds with a dog can differ, so "before" is run only there.

**Predictions, written before the run:**

| | Prediction | Wrong if |
|---|---|---|
| B1 | Without a dog the two are byte-identical | any weights file differs |
| B2 | With a dog no clear difference in catches or bites | a 95% interval of the paired difference leaves out 0 |
| B3 | Today's brain is as measured before: about 145 catches per 1,000 bars in the open, 10 to 20 with 6 walls, under 10 with a dog, and none once its legs are reversed | well outside these |

**Results** (`results/fe_cleanup/report.txt`, 10 minutes for everything; 95% intervals in brackets).

| Level | Catches per 1,000 bars | Score | Reactive | Planner | Bites per 1,000 | Moves into walls | Aim |
|---|---|---|---|---|---|---|---|
| Open field | 145.9 [143.1, 148.8] | 1.36 | 84.6 | 107.7 | 0 | 0 | 0.83 |
| 6 walls | 13.0 [8.9, 17.8] | 0.13 | 53.3 | 96.8 | 0 | 0.21 | 0.24 |
| + 3 mice | 11.5 [8.1, 14.8] | 0.07 | 92.3 | 135.6 | 0 | 0.41 | 0.13 |
| + a dog | 6.2 [4.4, 8.3] | 0.03 | 95.8 | 134.1 | 11.1 | 0.53 | 0.11 |
| + a dog, before the fix | 4.9 [3.4, 6.4] | 0.02 | | | 9.6 | 0.55 | 0.09 |

A score above 1 is possible since the brain sets its own speed: the scripted cats always go at pace 1.

- **B1 held:** the weights are byte-identical without a dog (seed 65, in the open field and with 6 walls and 3 mice).
- **B2 held, narrowly:** score +0.01 [−0.01, 0.02], bites +1.6 [−0.0, 3.3] per 1,000 bars. A bite teaches less now, so slightly more bites are possible; 12 short lives can't settle it. Whether bites should teach more strongly is a question for a plan, to be answered with a setting and not by breaking the floor.
- **B3 held.** When walls come the score goes from 1.35 to 0.04, then 0.12 once settled. With its legs reversed: 145 catches, then 0.4, and aim −0.19.

## 9. The big central brain (2026-12-27)

108 × 100 beside today's 44 × 5, 16 pairs (seeds 667–682), half a life 4,000 moves: [BRAIN_SIZES.md](BRAIN_SIZES.md) §2. It scores higher in the open field and with 6 walls, the same with 3 mice and a dog, settles higher when walls come, and unlearns worse. Today's brain in these runs is the one with the direction brain; it scores 1.51, 0.15 and 0.02 at the three levels.

## 10. The reference since 2026-12-28: every stage, the default brain and the small one

**The numbers to compare a new brain with.** The default brain (central brain 204 × 100, colours apart, judged against an average pull) beside the small one of 44 × 5 (`--central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off`). 16 cats, seeds 683–698, lives of 8,000 bars scored on the second half, changes after 4,000 bars, 2,000 bars a level for the climber; `results/fe_default/report.txt` (walls that go again: `results/fe_back`). Predictions E1 to E10 are in the [brain-sizes plan](../plans/completed/BRAIN_SIZES_PLAN.md), Stage G.

| Level | Default: catches | Small | Reflex | Planner | Default: bites | Small | Reflex | Moves into walls | Plan (bits) |
|---|---|---|---|---|---|---|---|---|---|
| 0: open | 163.0 [157.1, 168.0] | 156.3 | 85.6 | 107.0 | | | | 0 | 0.17 |
| 1: 3 blocks | 79.0 [70.8, 87.3] | 34.2 | 66.6 | 105.9 | | | | 0.06 | 0.25 |
| 2: 6 blocks | 45.5 [40.8, 50.2] | 20.9 | 53.8 | 103.3 | | | | 0.10 | 0.33 |
| 3: and 3 mice | 48.9 [40.5, 55.1] | 7.0 | 92.3 | 135.5 | | | | 0.09 | 0.18 |
| 4: and a dog | 43.7 [40.2, 47.1] | 5.8 | 92.5 | 137.4 | 15.1 | 10.1 | 12.6 | 0.09 | 0.01 |
| 5: and 2 dogs | 30.4 [24.9, 35.4] | 5.3 | 94.1 | 136.3 | 27.5 | 19.9 | 23.8 | 0.20 | 0.01 |
| 6: 10 blocks | 29.1 [24.6, 34.0] | 5.3 | 82.3 | 131.2 | 23.6 | 15.9 | 23.6 | 0.27 | 0.01 |

| Change (default brain, scores: 1 is the planner) | Before | Just after | Settled | Cats raised there |
|---|---|---|---|---|
| Walls come | 1.48 | 0.12 | 0.39 | 0.36 |
| Walls move | 0.36 | 0.40 | 0.38 | 0.39 |
| A dog comes | 0.36 | 0.25 | 0.26 | 0.27 |
| The dog leaves | 0.27 | 0.37 | 0.41 | 0.36 |
| Mice become few | 0.36 | 0.39 | 0.35 | 0.36 |

| Its legs turned | Won back, default | Small |
|---|---|---|
| A quarter | 50% [45, 55] | 63% [59, 66] |
| Reversed | 0% | 0% |

- **It holds up as the world gets harder.** The small brain is all but lost from 3 mice on; the default keeps two thirds of its 6-wall catches in the hardest world. It is ahead at every level with walls (every interval clear of 0) and level with it in the open.
- **It still trails the reflex cat** from 6 walls on: about half its catches with several mice, a third at the top.
- **It copes with every change to its world,** and settles where cats raised there are. Walls that move and mice that become few cost it nothing.
- **What it learned carries over:** the climber is ahead of newborns at levels 1, 2, 3, 5 and 6.
- **When walls go again** it catches 88% [83, 96] of what it did in the open before, over the next 2,000 bars.
- **It keeps to a line of its own among walls** (0.33 bits, the planner 0.14), and that is gone once there is a dog.
- **Bites:** more than the small brain at every level with a dog, and more than the reflex cat with one. Nothing teaches it about dogs yet (§11).
- **In the dark nothing stays:** no energy is left after one move.
- **Not measured:** the other changes undone again, and legs turned back.

## 11. The lesson from a bite, and a feeling brain (2026-12-29, short form)

8 cats (1111–1118) an arm, 4.5 minutes in all, signs only; full tables in the [pain plan](../plans/completed/PAIN_PLAN.md) §10. Per 1,000 moves:

| | Catches after 4 dogs come | Bites | Catches in the hardest world of a climb (6 walls, 3 mice, 4 dogs) | Bites |
|---|--:|--:|--:|--:|
| Today's cat | 12 | 46 | 18 | 47 |
| No lesson from a bite | 29 | 56 | 37 | 55 |
| Small feeling brain, untaught | 21 | 43 | 15 | 48 |

**Today's lesson from a bite does harm:** without it +17 ± 14 and +19 ± 7 catches (95%, pairs of cats). In the open field and among walls without a dog the first two are the same cat, move for move.

## 12. The cat that feels pain and pleasure (2026-12-29, short form; the default since)

8 fresh cats (1181–1188) an arm, short lives in lockstep, signs only; the whole story is in the [pain plan](../plans/completed/PAIN_PLAN.md) §10. "Before" is `--feeling off`. Per 1,000 moves, ± a 95% interval over pairs of cats:

| | Bites: before → now | Catches | Moves into walls |
|---|--:|--:|--:|
| **4 dogs come** | 49 → **37** (−13 ± 12) | 14 → 17 | 320 → 118 |
| **Legs reversed among 4 dogs,** moves 200 to 700 after | 50 → **32** (−18 ± 9) | 16 → 11 (−6 ± 8) | 41 → 142 |
| Open field | | 60 → 85 | 0 |
| 6 walls | | 2 → 10 | 673 → 410 |
| + 2 mice and a dog | 8 → 10 | 10 → 19 | 549 → 189 |
| + 3 dogs | 47 → 35 (−12 ± 20) | 12 → 15 | 346 → 199 |

- **It changes its strategy when its body changes:** how straight it runs from a near dog goes from 0.27 before the turn to −0.03 in the 200 moves after it, and is back at 0.20 after that. Only this part of the cat unlearns; the big brain still doesn't.
- With its direction inborn instead (`--turns born`) it does as well with normal legs, and gets 74 bites with reversed ones.
- **Without the walls' own lesson** (`--wall-punish 0 --relief 0`) it catches more in every world with walls: 25 in place of 17 when dogs come.
- *The absolute numbers are those of newborns* (at most 1,200 moves); don't compare them with §10's.

