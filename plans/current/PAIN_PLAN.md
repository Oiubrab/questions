# Plan: a pain brain beside the reward brain

> **Status (2026-12-28): started** (branch `pain`; `main` merged in). A.1 and A.2 are done. **A.2 found that blaming what was unusual aims no better at the dog than blaming everything**, so A.3 waits for the user (§10). The predictions in §6 were written before any run. Start it once `brain-sizes` is in `main`, and merge `main` first: this plan is about that branch's default brain (100 × 204), and the notes it cites are there. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§10). Decisions in §8 belong to the user.

## 0. Goal

A second small brain that does for pain what the reward brain does for food. It feels how much the cat hurts, and decides how far back a hurt reaches and what it does to the routes that led there.

The user (2026-12-28):

> "The meta brain is really only controlling rewards. So … why don't we create another meta brain that controls pain. … You have a reward meta brain that works exactly the way it works now. And then you have like a pain meta brain that does something very similar, but instead … the position of energy injection now corresponds to either hitting the wall hard or being bitten by the dog. And instead of rewarding the last … 30 bars or whatever we set it to, it now either directly reduces the weights for the last 30 bars that got it to that position, or maybe it just generalizes all of the weights, kind of like pain does in organic matter … pain … just scrambles everything, so you're back to square one. Whereas a more direct approach might actually just be better."

Done when:
1. **The cat learns from being bitten:** fewer bites late in life than early, and fewer than today's cat, without losing more than a tenth of its catches.
2. **We know which kind of pain teaches:** weakening, scrambling, or neither.
3. **The pain brain earns its place:** it does better than the same lesson with fixed numbers.
4. **Fixed rules have gone, not been added:** the bite's own rule is replaced, and the wall's too if Stage C allows it.

## 1. What is already known

### 1.1 What hurts today

| Hurt | What it teaches now | Decided by |
|---|---|---|
| A bite | every route used in the last 20 bars (2 s) is weakened: × 0.82 for each use, less in rows whose choices matter little | fixed |
| A move that a wall stopped | routes whose energy went into the wall, in that one move, are weakened; those that pulled away are strengthened, and so is what leads off it on the next free move | fixed |

A bite is a meal turned upside down: a meal gives × 1.22 for each use, a bite takes it away again. So **the direct form of the idea nearly exists for bites, with 20 bars in place of 30.** What is new is a brain that decides, scrambling as another way to hurt, and one feeling for all kinds of hurt.

### 1.2 And bites teach nothing

Today's brain, 16 cats (seeds 683–698, 8,000 moves, `results/fe_fresh/apart`). Per 1,000 moves:

| Quarter of life | 1 | 2 | 3 | 4 |
|---|--:|--:|--:|--:|
| Bites (6 walls, 3 mice, a dog) | 13.5 | 15.9 | 15.2 | 15.1 |
| Moves into walls, same world | 266 | 107 | 108 | 80 |

It learns about walls, whose lesson is exact. It learns nothing about the dog, whose lesson is not.

**It isn't for want of seeing it:** the dog was in sight 3 moves before 99% of bites, and 10 moves before 90%.

### 1.3 Why: pain blames what meals praise

Second half of life, the same cats:

| | |
|---|--:|
| Moves that lie within 30 moves before a meal | 75% |
| Moves that lie within 30 moves before a bite | 45% |
| Bites with a meal in the 30 moves before | 76% |

A cat that hunts well is nearly always on its way to a meal, also when the dog gets it. So "everything used in the last 30 bars" is mostly its hunting, and what the bite takes away the next meal gives back. The routes that were *different* before a bite, those that carried the sight of a dog close by, get no more blame than the rest.

**So the size of the hurt isn't the problem, its aim is.** This plan's main addition to the idea is one more way to share out blame (§3.3).

### 1.4 Walls are another matter

With 6 walls and one mouse a cat is stopped by a wall 100 times in 1,000 moves, mostly several times in a row (24 separate visits). **61% of its life lies within 30 moves before some hit.** If each hit weakened the last 30 bars, pain would reach most of what it does, hunting included.

It would also undo a rule that worked. The user's rule of 2026-12-26: a wall hurts only what went into it, and moving along it or off it costs nothing. See decision 2.

### 1.5 What the reward brain can't do yet

A copy inherits its faults. Measured on 2026-12-26 in an earlier brain ([training-wheels plan](https://github.com/Oiubrab/questions/blob/training-wheels/plans/current/TRAINING_WHEELS_PLAN.md) §1.4):
- One unit enters it a move, so about one leaves. Its strength output never left the lowest setting.
- It showed no sign of having learned: grown and newborn ones said nearly the same.
- It is judged by how full the cat is, not by whether that got better.
- Its energy enters the central brain at one edge, and pushed hungry cats north-east.

### 1.6 A limit no pain can lift

A route that never carries energy can't be learned ([THEORY.md](../../researchNotes/THEORY.md) §13.2). In today's wide brain hardly any energy from "dog in the east" gets to "go west": after its legs were turned half round it relearned nothing, after a quarter turn about half. So pain may teach the cat to ignore a dog's light or to swerve; **running straight away from it is probably out of reach** until the brain's shape changes (`relearn`).

## 2. What the pain brain is

| | Reward brain (stays as it is) | Pain brain |
|---|---|---|
| Feels | how full the stomach is | how much the body hurts |
| Input | one unit a bar, left starving … right full | one unit a bar, left no pain … right the worst |
| Size | 3 × 5 | 3 × 5, its own settings |
| Wants | to be full | not to hurt: its routes gain on the left, lose on the right |
| Acts when | the cat eats | the cat is hurt |
| Output 1 | how much of the hunt a meal reaches: 1/3, 2/3, all | how far back a hurt reaches: 10, 20, 30 bars |
| Output 2 | how strongly: 1 or 2 | how strongly: 1 or 2 |
| Output 3 | nothing | weaken or scramble (Stage D) |

**How much it hurts.** The body keeps one number, as the stomach does: each hurt adds to it and it leaks away. A hit adds the pace at which the cat ran into the wall (0.25 to 2), so a hard one hurts more, as the user said; a bite adds 4. Brushing along a wall adds nothing. Worked out on the recorded lives, a leak of 1 second uses the whole scale (6 walls: a third of moves without pain, half below 0.4, a tenth above 3.2); with 3 seconds or more the cat would never be free of pain. First edges between the five levels: 0.1, 0.5, 1.5, 4. All are settings.

**It isn't told what hurt it.** The world sends an amount, never "a wall" or "a dog". This keeps the project's rule that sorting things into kinds is the brain's work, and it is better than today, where the message to the brain says `bitten`.

## 3. What a hurt does

At a hurt, the routes used in the last 10, 20 or 30 bars, up to the bar that hurt, are changed. Two questions, tested separately.

### 3.1 Weaken
Each use multiplies the route's strength by less than 1, as a bite does now. No strength falls below the floor.

### 3.2 Scramble
Back to square one: at every place the energy passed, all 8 ways on are drawn part of the way back to fresh random strengths, like a newborn's. All 8, because if only the used one were reset, its neighbours, long faded, would leave it the favourite.

What separates them: weakening says "not this", and can make the used way worse than its neighbours. Scrambling says "I no longer know", so the cat tries things again. When a hurt repeats, weakening ends at the floor, where all ways are equal too.

**The whole brain or the last bars?** The user's words allow both. With 15 bites in 1,000 moves, forgetting even a tenth of everything at each bite would halve all knowledge about every 440 moves, on top of a fading that takes 550. So the whole-brain form is tested once, small, and the local form is the main one.

### 3.3 Who gets the blame
- **All:** every route used, by how often. The idea as stated.
- **What was unusual:** a route is blamed by how much more it was used in those bars than it usually is. Ordinary hunting, used all day, gets nearly none; what only happens near a dog gets it all. Today's count of the hunt (`huntSum`) shows how to count cheaply; "usually" is a running average for each route.

"Unusual" names nothing and knows nothing of dogs. It is the same idea as judging a mouse's pull against an average pull, which made the cat 5 times better with 3 mice.

## 4. Order of work, and why

1. **Stage A, without a pain brain:** does any form of pain teach? Fixed numbers, bites only. If nothing teaches when we choose the numbers, no brain that chooses them can.
2. **Stage B, the pain brain,** in charge of the best form from A.
3. **Stage C, walls:** pain in place of, or beside, the wall's exact lesson. Last, because that lesson works.
4. **Stage D:** what else it may control, and both fundamental experiments.

## 5. How it is tested

- **Worlds:** 6 walls + 3 mice + a dog (`b6m3d1`) for bites; 6 walls (`b6m1d0`) for walls; the open field for harm done.
- **Measures:** bites, catches and moves into walls per 1,000 moves, always together; bites in each quarter of life (does it *learn*?); standing still. **A cat that hides or stands still is bitten less too,** so fewer bites with fewer meals is not a success.
- **Seeds:** screens on 8 cats, 1101–1108; verdicts on 16 fresh ones, 1111–1126. Lives of 8,000 moves, second half, `--lockstep --tick-rate 10`, paired, 95% intervals. Each batch about 20 minutes.
- **Both fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)) in D.2: rising complexity up to 2 dogs, and changes halfway: a dog comes, a dog leaves, walls come, legs turned. **Legs are turned among walls as well as in the open:** in the open nothing hurts, so pain can't help there.

## 6. Predictions (2026-12-28, before any run)

Against today's default: 43.7 catches, 15.1 bites (3 mice and a dog); 45.5 catches (6 walls).

| | Prediction | Wrong if |
|---|---|---|
| PN1 | Weakening all of the last 30 bars instead of 20: no clear difference in bites, because today's rule is nearly that | bites down by a fifth, interval clear of 0 |
| PN2 | Weakening what was unusual: at least a quarter fewer bites, catches within a tenth | the interval for bites includes 0 |
| PN3 | Scrambling all of the last 30 bars: catches down by more than a tenth, bites no lower than with weakening | either is false |
| PN4 | Scrambling pays when the world turns: with legs a quarter turned among 6 walls, it is back to hunting sooner than weakening | no clear difference |
| PN5 | A 3 × 5 pain brain built exactly like the reward brain does no better than fixed numbers, for §1.5's reasons | it is clearly better in bites or catches |
| PN6 | Pain on the last 30 bars in place of the wall's exact lesson: at least a quarter fewer catches among 6 walls | less than a tenth lost |
| PN7 | In the open field: no clear difference from any of it | catches change by more than a tenth |

I'm least sure of PN2, because of §1.6. PN5 is the one I'd most like to be wrong about.

## 7. Tasks

**Stage A: does pain teach?** (bites only, fixed numbers)
- [x] (2026-12-28) **A.1 One lesson for a hurt,** behind flags: `--pain today|weaken|scramble`, `--pain-reach` (30 bars), `--pain-strength`, `--pain-blame all|unusual`. Scrambling needs an operation of its own on the graphics card. *Accept:* `today` is byte-identical to the default; card and q agree bit for bit; on made-up routes, `unusual` gives an everyday route under a tenth of the blame of one used only before the hurt; no strength leaves its range; the added time is under 1 ms a move (median) on the card.
- [x] (2026-12-28) **A.2 Follow the blame.** On recorded bites: how much of it lands on routes that carried the dog's light, for each kind of blame? *Accept:* a table; if `unusual` doesn't put at least twice the share there that `all` does, say so before A.3 is run.
- [ ] **A.3 The screen:** today, weaken, scramble, each with `all` and `unusual`, and the whole-brain scramble once. 8 cats, `b6m3d1` and the open field. *Accept:* PN1, PN3 and PN7 scored, with bites by quarter of life.
- [ ] **A.4 The best one or two on 16 fresh cats.** *Accept:* PN2 scored. Then show the user (decision 1). **If nothing teaches, stop here and bring that to the user,** with A.2's answer to why.

**Stage B: the pain brain**
- [ ] **B.1 The feeling:** the world keeps the hurt (§2) and sends `pain` with the senses, and a message `hurt` with an amount in place of `bitten`. *Accept:* tests for hits by pace, bites, the leak and replay; no message or input says what hurt the cat; recorded senses from before still run.
- [ ] **B.2 The brain,** beside the reward brain and built from the same parts, its size and scale as settings on the command line and the start panel, saved with the weights, drawn in the brain view. *Accept:* the full test suites; energy conserved; with the pain brain off, the default byte for byte; weight files from before load, with a newborn pain brain.
- [ ] **B.3 Does it say anything?** On running brains: is every reach and strength used, does it say something else in pain than out of it, and does a grown one differ from a newborn? *Accept:* the three answers. Where one is no, decision 4 before going on.
- [ ] **B.4 In charge:** pain brain against the same lesson with fixed numbers, against today, 16 fresh cats. *Accept:* PN5 scored.

**Stage C: walls**
- [ ] **C.1** Three ways among 6 walls: the exact lesson alone (today); with pain for hard hits beside it; pain in its place. *Accept:* PN6 scored. The user chooses (decision 2).

**Stage D: the verdict**
- [ ] **D.1 The third output** chooses between weakening and scrambling, if A showed that each is good for something. Pain pushing the cat directly, if the user wants it (decision 5). *Accept:* each against B.4's brain.
- [ ] **D.2 Both fundamental experiments,** 16 fresh cats. *Accept:* reported first; PN4 and all others scored; goals 1 to 4 each marked passed or not.
- [ ] **D.3 Write it up:** a note in `researchNotes/`, what it adds to THEORY.md, BAR_STRUCTURE.md, BRAIN_WORLD_INTERFACE.md, README, CLAUDE.md and the revival plan's §2. The default follows decision 6.

## 8. Decisions for the user

1. **Weaken or scramble?** Both are tested. **Recommendation:** choose after A.4; if each is good for something, let the pain brain choose (D.1).
2. **What about walls? Your new idea and your rule of 2026-12-26 disagree.** Then: a wall hurts only what went into it. Now: a hard hit blames the last 30 bars. (a) Keep the exact lesson; a hit is felt by the pain brain, but only bites reach back. (b) Both, for hard hits. (c) The pain brain takes over. **Recommendation: (a) until C.1 has measured all three,** because of §1.4.
3. **Is pain a second reward the cat is born with?** On 2026-12-26 you said that in the end "the only reward that then exists is the reward of the satiation of the meta brain". A pain brain makes it two: be full, don't hurt. **Recommendation: yes, two.** It takes fixed rules away and gives their job to a brain, which is what that end state is for, and it answers the training-wheels plan's decision 1 (is pain a training wheel?).
4. **An exact copy, faults included?** (a) Exactly like the reward brain. (b) With a louder voice: more units the more it hurts. (c) Also judged by whether the pain got less, not only by how much there is. **Recommendation:** build (a), as you described, and go to (b) and (c) if B.3 shows it is mute. What works should then go to the reward brain too.
5. **Does pain also push the cat, as hunger does?** Hunger's energy enters the central brain. Pain's could, by cells of its own on the other edge. **Recommendation: not at first.** Hunger's push turned out to mean a compass direction, and a hurt cat has whiskers and eyes to go by.
6. **When does it become the default?** **Recommendation:** when goal 1 is met and it does no harm in the open field.

## 9. Risks and overlaps

- **Fear of everything.** Pain without aim makes a cat that does nothing. Hence catches and standing still beside every count of bites.
- **Pain feeds itself.** Scrambled routes hit more walls, which scramble more. Watch hits over time in every scrambling arm; the strongest setting is a limit.
- **Too rare to learn from.** 15 bites in 1,000 moves, and a lesson is half gone in 550. If A.2 finds the blame well aimed and A.3 still shows nothing, this is the next suspect.
- **`relearn`:** §1.6. If the cat can't turn away because no energy gets there, that plan comes first.
- **`training-wheels`:** its Stage B gives the reward brain a louder voice. Whichever plan is first builds it for both brains.
- **`memory`:** a dog out of sight is forgotten; 1 bite in 100 comes from a dog not seen 3 moves before, so this matters little here.

## 10. Progress log

- **2026-12-28.** Written at the user's request. §1.2 to §1.4 and the scale in §2 were counted from lives already recorded for the brain-sizes plan (`world_ticks.csv`, 16 cats a world); no cat was raised and no code was changed.
- **2026-12-28, A.1.** `--pain today|weaken|scramble` with `--pain-reach` (30), `--pain-strength` (1), `--pain-blame all|unusual|whole` and `--pain-usual` (1,000 bars: how long "usually" is). `whole` is §3.2's whole-brain form: every way as if used once, so strength 0.5 is about a tenth of the way back. A use takes from a strong route as much when it is scrambled as when it is weakened (× 0.82 at strength 1), so the two can be compared; less in rows whose choices matter little, as before. "Usually" is a sum in which each bar counts a little more than the one before, so nothing has to be faded; a newborn's average is right from its first bar.
  - *Checks:* the twelve golden digests are unchanged (`today` is the default byte for byte); card and q agree bit for bit on whole lives with each kind of pain (`test_home.q`) and on the new operation (`.card.blend`, `test_card.q`); the made-up routes are in `test_pain.q`: one used in every bar gets under a tenth of the blame of one used only before the hurt, and so does one used every other bar. Full q and Godot suites pass.
  - *Time* (card, one cat, 1,500 moves among 6 walls, 3 mice and a dog, medians): thinking 5.6 ms and learning 1.4 ms a move today, 5.7 and 1.2 with weakening of what was unusual. A bite takes 10 ms to learn from by weakening, as today, and 27 to 55 ms by scrambling, which in real time (20 ms a move) is up to two moves' delay, 15 times in 1,000 moves. A scrambled brain also uses more routes, so its ordinary moves took longer (6.8 and 4.9 ms): that is the life it leads, not the lesson.
- **2026-12-28, A.2: `unusual` doesn't aim at the dog.** Eight cats (1101-1108, 6 walls, 3 mice, a dog, 8,000 moves; `results/fe_pain_a3/today`, recorded) were lived again by the same brains (`q/programs/analysis/blame.q`; all eight ended bit for bit as recorded), and the blame for each bite was worked out both ways, reach 30. Share of the blame, each use by what its row may learn, means over the cats +/- 95%:

  | Half of life | Blame | Bites | Uses to blame | Routes that carried the dog's light | ... and nothing else |
  |---|---|--:|--:|--:|--:|
  | 1 | all | 460 | 34,400 | 36% +/- 6 | 15% +/- 2 |
  | 1 | unusual | 458 | 21,100 | 36% +/- 6 | 16% +/- 2 |
  | 2 | all | 453 | 19,700 | 22% +/- 3 | 16% +/- 1 |
  | 2 | unusual | 453 | 13,800 | 23% +/- 4 | 16% +/- 1 |

  Cat by cat `unusual` puts 1.04 times the share there in the second half (1.00 to 1.09), where this task asked for twice. So PN2's reason is gone before its test. *Probable cause, not tested:* 70% of the blame survives the subtraction, so nearly everything the cat does in any 3 seconds is unusual against its last 100 seconds. Each direction and colour has routes of its own, and a mouse in the north-east is as rare as a dog there.
  - "Carried the dog's light" is an upper bound (a route that met such energy counts whole), "nothing else" a lower one. The dog's light is what the green cones report; energy left inside from earlier moves is followed too.
  - The reference cats again learn nothing about the dog: bites 13.7, 15.1, 13.9, 14.4 per 1,000 moves by quarter of life, while catches go from 22 to 44 and moves into walls from 340 to 83 (`pain_report.q`).
  - PN7 for bites alone holds by construction: without a dog nothing bites, and an open-field life with scrambling on ended bit for bit like today's (one cat, 1,000 moves). A.3 needn't raise cats there.
  - A.1's note on rows: in grown brains a row learns at 0.6 to 1.0 of the full rate (squared for bites: 0.4 to 1), the eyes nearly fully, so the bite's lesson isn't lost on the way up.
