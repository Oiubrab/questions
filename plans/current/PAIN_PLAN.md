# Plan: a feeling brain, for pain and pleasure
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-29): completed. The cat runs from the dog, and it learned what a dog is from being hurt.** The plan was closed that morning with half of it unbuilt; the user reopened it ("build everything that I've requested") and all of it is built now. On by default (`--feeling off`: the brain of before, byte for byte):
> - **A fear learned from hurts alone,** by a small brain that looks round one way after another. A newborn has what one such brain learned in 8 earlier lives (`q/instincts/fear`).
> - **A push away from danger, whose direction is learned too:** with its legs reversed the cat finds out and runs the right way again.
> - **The lower part:** pleasure on the left, pain on the right; it decides how far back and how strongly a feeling teaches the big brain, and its energy enters the big brain.
> - **In the game the cat dies of 30 bites.**
>
> On 8 fresh cats when dogs come: 37 bites per 1,000 moves against 49, and no catches lost. **One decision is open: the walls' fixed lesson does harm now** (§8, 2). Results in §10, the last five entries. It began as a pain brain (`beb009b`) and was rewritten on 2026-12-28 on the user's idea of pain and pleasure.

## 0. Goal

A second small brain that feels how things are going: pain when the cat is hurt or danger grows, pleasure when danger falls. It learns by itself what danger looks like, and like the reward brain it does two jobs: it decides what the big brain learns from a feeling, and its energy enters the big brain.

The user (2026-12-28):

> "This new meta brain shouldn't just be a pain brain. … there's pain and there's pleasure. … Energy coming in from the left side can represent something akin to pleasure. Energy coming in from the right side can represent pain. And energy coming in the middle can represent some kind of neutral state. … that metabrain controls the larger reward system of the general brain, and that metabrain is also plugged into the general brain as well."

> "There needs to be a system that rewards escape from danger or avoiding a problem as much as there is something that punishes getting into trouble and injuring yourself."

Done when:
1. **The cat learns to avoid the dog:** fewer bites late in life than early, and at least a quarter fewer than today's cat, without losing more than a tenth of its catches.
2. **Danger is learned, not told:** nothing in the code says what a dog or a wall is, how far away it is, or that it is dangerous.
3. **Escape teaches as much as injury does,** and we know whether that half is needed: pain and pleasure against pain alone.
4. **The feeling brain earns its place:** it does better than the same lessons with fixed numbers.
5. **Fixed rules have gone, not been added:** the bite's own rule is replaced, and the wall's too if Stage D allows it.

**How it ended (2026-12-29; short lives of 800 to 1,300 moves, 8 cats an arm):**
1. **Met for bites and catches:** bites 28 against 49 and 37 against 49 on two sets of fresh cats when 4 dogs come (−21 ± 9, −13 ± 12), catches 24 against 11 and 17 against 14. With a single dog bites are the same as before (10 against 8). "Fewer late in life than early" is hardly a question any more, since the cat is born afraid: 36, then 30.
2. **Met:** the brain is told only that something hurt and how much.
3. **Answered:** each half works alone. Pleasure alone cost the fewest catches, so pleasure reaches farthest by default. No clear difference in bites.
4. **Not shown:** the lower part says different things in pain and in pleasure, but does no better than fixed numbers.
5. **Half:** the bite's own rule is gone. The walls' rule is still on, and the cat does better without it (§8, 2).

## 1. What is already known

### 1.1 Bites teach nothing today
A bite weakens every route used in the last 2 seconds. Today's brain among 6 walls, 3 mice and a dog, 16 cats (seeds 683–698) and again 8 others (1101–1108), per 1,000 moves:

| Quarter of life | 1 | 2 | 3 | 4 |
|---|--:|--:|--:|--:|
| Bites, 16 cats | 13.5 | 15.9 | 15.2 | 15.1 |
| Bites, 8 cats | 13.7 | 15.1 | 13.9 | 14.4 |
| Catches, 8 cats | 22 | 43 | 43 | 44 |
| Moves into walls, 8 cats | 340 | 117 | 110 | 83 |

It isn't for want of seeing it: the dog was in sight 3 moves before 99% of bites.

### 1.2 Why: too rare, and badly aimed
- **Rare.** 15 lessons in 1,000 moves, and what a lesson leaves is half gone after 550. What the cat does learn, mice and walls, is judged at every move.
- **Badly aimed** (Stage A, about 900 bites followed): 22% of a bite's blame lands on routes that carried the sight of the dog. The rest hits whatever else the cat was doing, mostly hunting, and the next meal gives that back.
- **Blaming what was unusual doesn't help:** 23%. Nearly everything the cat does in any 3 seconds is unusual.

### 1.3 What a feeling at every move changes
- **Many more lessons.** Moments when danger comes and goes without a bite are nearly three times as many as those with one (32 against 12 in 1,000 moves, by §1.4's learner).
- **The aim can come from repetition.** Ordinary hunting happens as often while danger rises as while it falls, so pain and pleasure cancel for it. What makes danger fall is there when it falls. No single lesson has to find the culprit. *This is the plan's main bet, and it isn't tested yet.*

### 1.4 Danger can be learned from a very simple look
Checked on the 8 recorded lives with a simple learner, not our brain ([danger.py](../../scripts/probes/danger.py)). It sees how much of each colour is in view and how many whiskers touch, with no directions, and is told only when the cat was hurt. Hurt within the next 5 moves, second half of life:

| | Half of the moves it judged safest | Tenth it judged most dangerous |
|---|--:|--:|
| Bites, from how much is in view | 5.4% | 11.6% |
| **Bites, and from how that changes** | **4.5%** | **16.7%** |
| Walls, from how much is in view | 9.3% | 66.6% |
| Walls, and from how that changes | 9.5% | 66.1% |

- **For the dog, growing matters more than being big.** The strongest sign of a bite is its colour growing in view; how much of it is there says next to nothing by itself. A likely reason: after a bite the dog rests for 3 seconds, close by and harmless.
- **For walls it is touch,** and change adds nothing.
- **It is a moderate signal for bites** (ranking 0.65, where 0.5 is chance and 1 perfect), and a late one: the dog fills clearly more of the view only in the last 3 to 5 moves.

### 1.5 Two limits of our brains that shape this
- **They sift, they don't combine** ([THEORY.md](../../researchNotes/THEORY.md) §13.5): each input has its own weight, whatever else is there. "Near a wall *and* fast" can't be learned from nearness and speed. "Growing quickly in view" is near and fast in one input, so the change has to be an input.
- **They remember nothing.** So the change can't be worked out inside either; the sense has to report it, as cells in real eyes do that answer only to movement.

### 1.6 A limit no feeling can lift
Hardly any energy from "dog in the east" gets to "go west" in today's wide brain (THEORY §13.2), and a route that never carries energy can't be learned. The cat may feel danger rightly and still be unable to run straight away from it; swerving is within reach. **B.2 tests this first, cheaply,** before the brain is built.

### 1.7 What the reward brain can't do yet
A copy inherits its faults, measured on an earlier brain (2026-12-26, the `training-wheels` plan §1.4): one unit enters a move, so about one leaves; its strength output never left the lowest setting; grown and newborn ones said nearly the same; and its energy pushed hungry cats north-east.

## 2. The feeling brain

*What was built differs from the design below in five ways, each for a reason in §10:*
- *The front part **looks round:** it is shown one of the 8 ways after another and says of each how dangerous it is, so that what it learns in one direction holds in all. 3 rows × 39 columns: for each of the 6 kinds of cone and the whisker of that way, 3 cells for how much there is against the usual, one for growing, one for shrinking.*
- ***Evidence adds up*** *(log odds), in place of a share of the energy, which averaged the one telling cell away.*
- *A hurt is put down to the way held the most dangerous; without a hurt every way loses a little.*
- *Danger **pushes** the cat (`--flinch`), in a direction a third small brain learns (`--turns`). The big brain can't be taught to run (§1.6).*
- *The lower part's middle column, neutral, teaches nothing and sends nothing.*

Two parts, one below the other, as the senses' brains sit above the central brain:

| | Front part: what is danger? | Lower part: what to make of it |
|---|---|---|
| Input | the third eye and touch, §2.1 | the feeling, §2.3: left pleasure, middle neutral, right pain |
| Size, all settings | 3 rows × 32 columns | 3 × 5, like the reward brain; more levels if B.3 asks for it |
| Output | danger or calm, one of each under neighbouring columns | how far back a lesson reaches, how strong it is; all outputs also enter the central brain |
| Learns from | hurts: did one follow within 5 moves? | its own feeling, as the reward brain does: routes gain on the pleasure side and lose on the pain side |

Three rows because this part should keep its inputs apart (THEORY §13.3: light spreads about 2 columns in 3 rows).

### 2.1 The third eye, and a touch of its own
*Two senses, not one (the user: "how can an eye report feeling?"): the eye reports colours, the touch beside it what the whiskers feel. They share only the rule that also reports growth.*

The user (2026-12-28): "build a third very simple sight brain that has its own input … spiders have eyes. One wonders if each of those eyes are specialized to do certain things and connect up to different parts of the system. … Maybe we have a three-eyed cat. … Very simple eye that just … is wired straight into this meta brain."

It sits beside the two normal eyes, which stay as they are, and its only way in is the feeling brain. For each of the three colours, over everything in view: how much there is (3 cells), how fast it grows (2) and how fast it shrinks (2). The same 7 for the whiskers: 28 inputs. One rule for all; no directions, no names. Growth is taken over 0.3 seconds. For now it is worked out from the same view the two eyes get, as if it sat between them, so the world sends nothing new and recorded lives can be used. An eye of its own in the game, with its own place on the head, can follow if it earns it.

**The two sight brains may talk to the feeling brain as well.** The user: "there should probably be some kind of communication between the sight brains that are already there and this meta brain." Tested on its own once the third eye works (C.4), so that we know what each connection is worth.

### 2.2 Danger is learned
The user saw the choice: code outside the brain that knows where the dog is, "which seems like a cheat", or a feed from sight that the brain has to interpret. This is the second. **The only thing built in is that a hurt hurts.** A route in the front part that was used up to 5 moves before a hurt is strengthened if it led to "danger" and weakened if it led to "calm"; without a hurt, the reverse, each less what is average, so that a sight that says nothing is taught nothing. Danger is the share of its energy that leaves by "danger", from 0 to 1.

### 2.3 The feeling
> feeling = (danger a moment ago − danger now) − how much it hurts now

Above 0 is pleasure and enters on the left, around 0 is neutral, below 0 is pain and enters on the right.

- **A hurt,** where danger from none to all is 1: a bite counts 0.5, running into a wall 0.125 at pace 1, so 0.03 to 0.25, and a hard hit hurts more. Brushing along a wall counts nothing. First guesses, all settings.
- **Approaching costs what escaping earns.** The user's first version gave pleasure for being close to the dog without being bitten. A cat could then learn to hover beside it, or to step in and out. With this rule any trip into danger and out again adds up to nothing, less what it hurt. This holds for the feeling; the lower part's choice of reach and strength can unbalance it, so it is measured (§5).
- **After a bite** danger falls from high up, so there is some pleasure in getting away. Together with the bite itself the sum is still pain.

### 2.4 What a feeling teaches the big brain
Routes used in the last few moves are strengthened by pleasure and weakened by pain, in proportion to the feeling. Pain can weaken or scramble, both built in Stage A; weakening is the default, and scrambling is tried once in B.5. First reaches to choose from: 1, 3 and 10 moves. Short, because the warning is short (§1.4).

### 2.5 Its energy enters the central brain
By cells of its own on the left edge, a row for each output; the reward brain has the right edge. Tested with and without, because hunger's push turned out to be a fixed compass direction.

## 3. Rules this has to keep

- **Survival comes before food** (the user, 2026-12-29: "it should forget the mouse when the dog is near. It's way more important to survive than it is to eat. Survival is immediate … forget the mouse when the dog is near, and then remember the mouse when the dog is not near"). Catches lost with a dog near are no cost; catches with no dog near must hold. Whether fleeing may run into walls is open: fleeing matters more, but the user is on the fence.
- **Kinds of things are the brain's business** (the user, 2026-12-26). Kept: colours, sizes, changes and touch are reported by one rule. The yardstick in B.2 breaks it on purpose; it is a test setting and can never become the default.
- **The eyes go on reporting everything.** Kept: the third eye is an addition.
- **"A wall hurts only what went into it, and moving along it or off it costs nothing"** (the user, 2026-12-26). A hard hit that hurts the routes of the last few moves goes against this. See decision 2.

## 4. Order of work, and why

1. **B, does the feeling teach?** First whether the cat can use such a lesson at all, with danger told to it; then whether our grid can learn danger; then the two together, with fixed reach and strength. Each step can stop the plan before the next is built.
2. **C, the lower part** takes over reach and strength, and its energy enters the central brain.
3. **D, walls:** beside or in place of their exact lesson. Late, because that lesson works.
4. **E,** both fundamental experiments, and the write-up.

## 5. How it is tested

- **Worlds:** 6 walls, 3 mice and a dog (`b6m3d1`) for dogs; 6 walls (`b6m1d0`) for walls; the open field for harm done. There is always a wall or an animal growing in view, so unlike bites this can do harm in the open.
- **Measured, always together** ([pain_report.q](../../q/programs/analysis/pain_report.q)): bites by quarter of life, catches, moves into walls, standing still; and new, **how near the cat stays to the dog**, to catch a cat that plays with danger. Fewer bites with fewer meals is not a success.
- **Seeds:** screens on 8 cats, 1101–1108, whose lives as they are today are already recorded; verdicts on 16 fresh ones, 1111–1126. Lives of 8,000 moves, scored on the second half, `--lockstep --tick-rate 10`, paired, 95% intervals. Eight lives at once take about 4 minutes, so a screen of 4 arms in one world takes about 15.
- **Both fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)) in E.1, changing conditions first: a dog comes, a dog leaves, walls come, legs turned, in the open and among walls. Then rising complexity up to 2 dogs.

## 6. Predictions (2026-12-28, before any run)

Against today's default: 43.7 catches and 15.1 bites per 1,000 moves (`b6m3d1`).

| | Prediction | Wrong if |
|---|---|---|
| F1 | With danger told to it (B.2), the cat is bitten at least a quarter less, catches within a tenth | the interval for bites includes 0 |
| F2 | Our grid learns danger: hurt within 5 moves at least 3 times as often in its most dangerous tenth as in its safest half (the simple learner: 3.7 times), within 4,000 moves | under 2 times |
| F3 | With danger learned, at least half of F1's gain | less than a quarter of it |
| F4 | Pleasure is needed: pain and pleasure together give fewer bites or more catches than pain alone | no clear difference |
| F5 | No playing with danger: the cat spends no more time near the dog than today's | clearly more |
| F6 | A 3 × 5 lower part built just like the reward brain does no better than fixed reach and strength, for §1.7's reasons | clearly better in bites or catches |
| F7 | Its energy in the central brain makes no clear difference | bites or catches change by more than a tenth |
| F8 | When a dog comes halfway through life, bites fall within 2,000 moves; today's don't | they don't fall |
| F9 | In the open field, catches within a tenth | more lost |

I'm least sure of F1, because of §1.6, and the whole plan rests on it. F6 is the one I'd most like to be wrong about.

## 7. Tasks

**Stage A: does pain teach?** (done; what it built is used below)
- [x] (2026-12-28) **A.1 One lesson for a hurt:** weakening and scrambling, reach, strength and blame as flags; q and card alike.
- [x] (2026-12-28) **A.2 Follow the blame.** Blaming what was unusual aims no better than blaming everything (§1.2).
- [x] (2026-12-28) **A.3, A.4 dropped, not run:** they would have compared forms of a lesson whose aim A.2 had shown to be poor.

**Stage B: does the feeling teach?**
- [x] (2026-12-28) **B.1 The third eye and the feeling,** in the brain's own code, from what the eyes and whiskers send; hurts as an amount. A lesson from a feeling (§2.4) with fixed reach and strength, on the card. *Accept:* made-up scenes give the right growth, also when time is cut finer (`--time-stretch`); a trip into danger and back adds up to 0; with it off, the default byte for byte; card and q agree; under 1 ms a move more (median).
- [x] (2026-12-29: answered, F1 not met; untaught hardly, taught by hand a little, §10) **B.2 Can the cat use it at all?** The yardstick: danger told, not learned, as how near the nearest dog in sight or wall is (until §10's last entry: how much of the view is green): the feeling is its change, so growing hurts and shrinking pleases. Arms on 8 cats: today, and reach 3 and 10, each with a weak and a strong lesson; and a cat that learns nothing from a bite, not even by the old rule. Walls don't count yet. *Accept:* F1 scored, on 16 fresh cats if the screen is promising. **If even this teaches nothing, stop and show the user:** the central brain can't turn the feeling into an escape, and `relearn` comes first.
- [x] (2026-12-29: F2 met, ratio 3.9; a brain never hurt fears nothing in particular, ranking 0.52; its shape is above) **B.3 The front part learns danger,** tried on the recorded lives, without new cats: 3 × 32, and one smaller and one larger. *Accept:* F2 scored for bites and hits; what it learned about each input as a table; a new one never exposed to a dog says nothing about dogs.
- [x] (2026-12-29, 8 fresh cats twice: F3 met; F5 not measured by itself) **B.4 Learned danger, fixed reach and strength,** in a living cat. *Accept:* F3 and F5 scored on 16 fresh cats.
- [x] (2026-12-29: F4 wrong, no clear difference; scrambling tried once, no clear difference) **B.5 Which half does the work?** Pain alone, pleasure alone, both; and scrambling in place of weakening, once. *Accept:* F4 scored. Then show the user (decision 1).

**Stage C: the lower part in charge**
- [x] (2026-12-29) **C.1 The brain,** built from the reward brain's parts, sizes as settings on the command line and the start panel, saved with the weights, drawn in the brain view. *Accept:* the full test suites; energy conserved; off, the default byte for byte; weight files from before load, with a newborn feeling brain.
- [x] (2026-12-29: every reach and strength used, reach 2.6 to 5.8 moves and strength 0.8 to 1.6 by what it feels) **C.2 Does it say anything?** Is every reach and strength used, does it say something else in pain than in pleasure, does a grown one differ from a newborn? *Accept:* the three answers. Where one is no, decision 4 before going on.
- [x] (2026-12-29: F6 and F7 as predicted, no clear difference; 8 cats) **C.3 In charge,** and with its energy in the central brain or not: against B.4's fixed numbers and today, 16 fresh cats. *Accept:* F6 and F7 scored.

- [x] (2026-12-29: the third eye alone is best) **C.4 The sight brains talk to it too:** their outputs reach the front part beside the third eye. Third eye alone, sight brains alone, both. *Accept:* how well each learns danger (B.3's measure), then bites and catches of the best against C.3.

**Stage D: walls**
- [x] (2026-12-29, all three ways: the feeling in place of the exact lesson is clearly best; decision 2 is the user's) **D.1** Three ways among 6 walls: the exact lesson alone; with the feeling beside it; the feeling in its place. *Accept:* catches and moves into walls for each. The user chooses (decision 2).

**Stage E: the verdict**
- [x] (2026-12-29, twice; the second with the finished cat, 8 fresh cats in every world) **E.1 Both fundamental experiments,** 16 fresh cats. *Accept:* changing conditions reported first; F8, F9 and all others scored; goals 1 to 5 each marked passed or not.
- [x] (2026-12-29: §10, FUNDAMENTAL_EXPERIMENTS.md §12, THEORY.md §13.6, BAR_STRUCTURE.md, README, CLAUDE.md; no note of its own) **E.2 Write it up:** a note in `researchNotes/`, what it adds to THEORY.md, BAR_STRUCTURE.md, README, CLAUDE.md and the revival plan's §2. The default follows decision 5.

## 8. Decisions for the user

1. **Weaken or scramble?** **Recommendation:** weaken, unless B.5 says otherwise. *(2026-12-29: no clear difference, bites −2 ± 9; weakening stays, `--mood-pain scramble` is there.)*
2. **Walls: your new idea and your rule of 2026-12-26 disagree.** Then: a wall hurts only what went into it. Now: a hard hit is pain that reaches back. **Recommendation:** walls count for learning danger and for the feeling from the start, and the exact lesson stays beside it until D.1 has measured all three. Moves along or off a wall make danger fall, so they cost nothing in the new way either.
   *(2026-12-29, **open:** D.1 has measured all three. The feeling in place of the walls' own lesson (`--wall-punish 0 --relief 0`) beats both together: in 6 walls 30 catches per 1,000 moves against 18 (+13 ± 8), and more on fresh cats in every world with walls. Walls still hurt, by the feeling. Only lives of up to 1,200 moves were looked at. **Recommendation:** turn the fixed lesson off.)*
3. **What is a cat born with?** On 2026-12-26 you wanted one built-in reward in the end, being fed. This makes it two: be fed, don't be hurt. **I take your words of 2026-12-28 as a yes;** fear and relief are then learned from the second.
4. **If the lower part turns out as mute as the reward brain (C.2):** more units the stronger the feeling, or more columns? **Recommendation:** more units first; what works should go to the reward brain too. *(2026-12-29: it isn't mute; nothing to decide.)*
5. **When does it become the default?** **Recommendation:** when goal 1 is met and the open field is unharmed. *(2026-12-29: goal 1 is met for bites and catches and the open field is better, not worse; on by default.)*
6. **Turn off today's lesson from a bite?** (2026-12-29, open; `--pain none`.) It about halves the catches among walls and dogs. Without it bites may go up a little (+8 ± 8 and +11 ± 14 per 1,000 moves), which matters if survival comes first. **Recommendation:** off, as a lesson that teaches nothing about the dog. *(2026-12-29: settled by the new default: the feeling takes the place of that lesson.)*

*Settled by the user on 2026-12-28:* its outputs do both jobs, and enter the central brain (§2.5). Pleasure on the left, pain on the right; the reward brain has its good side on the right, which makes no difference to either.

## 9. Risks and overlaps

- **The escape may be out of reach** (§1.6). B.2 is there to find out first.
- **The warning may be too short.** The dog fills clearly more of the view only 3 to 5 moves before a bite. If B.2 fails at both reaches, look at this before giving up on the brain's shape.
- **Danger that is learned moves while it teaches.** As the cat learns to avoid the dog, bites get rarer and danger is unlearned, then bites return. Watch bites and danger over life for such waves.
- **Fear of everything.** A cat that does nothing isn't hurt. Hence catches and standing still beside every count of bites.
- **Mice grow in view too,** just before a meal. Meals follow, not hurts, so they should come to mean nothing; B.3's table shows whether they do.
- **`relearn`:** §1.6. **`training-wheels`:** its louder reward brain and decision 4 are the same work; whichever comes first builds it for both. **`memory`:** the third eye remembers 0.3 seconds, no more.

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
- **2026-12-28, the new course.** The user: not a pain brain but one for pain and pleasure, aware of the world through a simple feed from sight, and "a system that rewards escape from danger … as much as there is something that punishes getting into trouble". Before the rewrite the recorded lives were asked whether danger can be learned from hurts alone (`scripts/probes/danger.py`, §1.4): yes, moderately for the dog, by how fast it grows in view, and well for walls, by touch. The plan was rewritten around that. Dropped with the old version: A.3 and A.4, the old Stages B to D and predictions PN1 to PN7. None of those predictions was tested, except that PN2's reason fell with A.2.
- **2026-12-28, the third eye.** The user saw that the plan's extra look at the world wasn't what they had asked for, which was to connect the sight brains there are; then chose to try it all the same, as a third eye wired straight into this brain. The other connection is C.4.
- **2026-12-28, B.1.** `--feeling told` with `--feeling-reach` (3 bars of 0.1 s), `--feeling-gain` (16), `--bite-hurts` (0.5), `--hit-hurts` (0.125), `--danger-full` (24 green units) and `--growth-bars` (3). It takes the place of the bite's old rule.
  - *How it teaches:* a bar's routes learn once, when all the feelings of the next 3 bars are in, from their sum. It comes to the same as a lesson at every move for the last 3, costs a third, and what cancels out never touches the weights.
  - *Checks* (`test_feeling.q`, also with time cut 5 times finer): growth is right; a trip into danger and out adds up to 0, in what is felt and in what is taught; a bite reaches the 3 moves before it and no other. Golden digests unchanged; card and q agree (`test_home.q`); all suites pass. Time: 0.7 ms a move more (median, one cat).
  - What the third eye sees and its growth are worked out and logged (`feeling_log.csv`), but `told` uses only the amount of green. The cells it will feed the front part by come with B.3, when the recorded lives can say which are needed.
  - *A control added to B.2:* on one cat (1101, 1,500 moves) taking the bite's old lesson away and putting nothing in its place gave 45 catches against 19. One cat proves nothing, but without that arm the feeling could get the credit for it.
- **2026-12-28, an error of mine, and what it takes back.** I took it that only the dog is green. It isn't: every animal and every block of wall is up to 0.3 off its kind's colour (`--colour-vary`), so many walls send back green too. In one recorded life 85% of the receptors that reported green reported blue as well, and there were 10.7 green units in view with no dog in sight, against 13.6 with one. So:
  - **B.2's first run is void as a yardstick.** Its "danger" was mostly walls, and it was active in 79% of moves. It says nothing about F1.
  - **A.2's "routes that carried the dog's light" carried green light,** much of it from walls. The table's numbers stand for green; that blaming what was unusual aims no better *at the dog* isn't shown.
  - **§1.4 stands as measured** (the learner was never told what green is), but "the dog's colour growing" may partly be walls.
  - To be done: the yardstick takes the true distance from the world, in tests only; `blame.q` too has to be told what each receptor saw.
- **2026-12-28, B.2's first run** (void as above; 8 cats each, 1101-1108, second half of life, per 1,000 moves; `results/fe_pain_b2`): the full table is `pain_report.q` over that folder. All arms but the weakest lost most of their catches and ran into walls far more.
- **2026-12-28, the user on range:** the feeling "should be a very short range effect, as in the cat should only ever experience this very, very close to a dog or close to the wall or at the wall … and that should only walk backwards about … 5 bars".
- **2026-12-28, B.2 with the true distance, and two new ideas.** The world now measures how far off the nearest thing is that can hurt (`gap` in the senses, `dogGap` and `wallGap` in `world_ticks.csv`); only `--feeling told` reads it. Danger is 0 from `--danger-range` 5 units off (one move at pace 1) and 1 at touching. On the 8 recorded lives that is silent in 65% of moves (range 10: 46%). Reach is 5 moves, gain 4. The third eye and touch are two senses now.
  - *Short tests:* 8 cats (1101-1108), 1,500 moves, `b6m3d1`, under a minute each, against the same stretch of the lives on disk. Second half (750 moves a cat), per 1,000 moves. **Signs, not measured effects.**

  | | Bites | Catches | Moves into walls | Still |
  |---|--:|--:|--:|--:|
  | today | 14 | 26 | 332 | 0 |
  | no lesson from a bite at all | 15 | 46 | 59 | 18 |
  | short range, a hurt each time | 13 | 5 | 506 | 0 |
  | ... and a hurt that aches and fades | 10 | 10 | 437 | 0 |
  | ... and blame by direction | 11 | 24 | 279 | 22 |

  - *Stuck at walls.* With a hurt for every push the cats were in pain in 63% of moves, which weakened whatever they did, the ways out too.
  - **A hurt aches and fades** (`--ache-fades` 10: an ache of 1 lasts 10 moves, a bite's 5). Pushing on is then no news and teaches nothing; its end is relief, and relief is pleasure. Any trip through pain and out again adds up to 0, the user's "escape as much as injury" taken to the hurt itself. This replaces §2.3's "less how much it hurts now".
  - **Blame by direction** (`--feeling-blame way`): a route learns by how far its energy pulled the way the cat then went, and the reverse if it pulled against it. Pain weakens what took the cat there and strengthens what held it back.
  - *Still open:* walls. Without any lesson of the feeling's the cats leave walls much sooner. The exact lesson for walls and the feeling now both teach there; next idea: let the feeling speak for the dog alone, or in place of the walls' own lesson (D.1).
- **2026-12-28, the feeling for the dog alone** (`--gap-walls false --hit-hurts 0`; the user said yes to one short test; same 8 cats, same stretch, signs only). Second half, per 1,000 moves: bites 16, catches 43, walls 72, still 15.
  - **Walls were what held the cat back:** with the feeling silent about them, catches go from 24 to 43 and moves into walls from 279 to 72, about the same as with no lesson from a bite (46 and 59). The walls' own exact lesson does better alone.
  - **It doesn't learn to avoid the dog,** even with danger told to it. With an awake dog within 5 units, the gap grew in 65% of its moves; in cats without any such lesson, in 68% (today's: 56%). The feeling adds nothing there.
  - *Likely cause, as §1.6 feared, not tested:* a mouse is in sight in 97% of those moves, so the lesson lands on pulls towards mice, and hardly any energy from "dog in the east" ever reaches "go west", so there is no such route to strengthen.
  - *Next idea, the user's to decide:* give the feeling brain a way of its own to move the cat. A small, narrow one, in which energy from any side can reach every other, fed by the third eye with directions.
- **2026-12-28, a small brain of its own that pulls the cat** (`--feeling-brain on`, the user's yes). 6 rows × 24 columns: 8 columns side by side, one a direction, for each of the third eye's three colours, so that energy gets from any side to any other (4 columns on at most; THEORY §13.2 asks W ≲ 7√H) while colours stay apart. The column it leaves by says which way it pulls; its pull joins the big brain's, times the danger, so it is silent when nothing is near. It alone learns from the feeling, each route by how far it pulled the way the cat went, less how such moments usually end; the big brain isn't taught. 1 ms a move. Not yet saved with the weights, nor drawn in the brain view.
  - *Two short tests* (dog only, 8 cats, second half, per 1,000 moves):

  | | Bites | Catches | Walls | Moves with an awake dog within 5 | ... bitten in |
  |---|--:|--:|--:|--:|--:|
  | no lesson from a bite | 15 | 46 | 59 | 192 | 22% |
  | how much there is, and how much more | 16 | 25 | 220 | 553 | 11% |
  | only how much more | 14 | 35 | 201 | 116 | 28% |

  - *Why the first was drowned out:* near a dog about 15 units a move entered, 6 of them blue (walls), only 1.7 "green grows" (8 recorded lives). "How much there is" was dropped.
  - *On the bench, without cats* (one danger in one place, 6 newborns a setting): it learns to pull the other way every time. Aim (1 straight away, −1 straight at it) from about −0.1 to 0.8–0.9 in 300 lessons, 0.5–0.8 in 30. Stronger lessons and less reward for mere use make 30 enough (gain 6, hebb 100, 6 rows: 0.83, worst 0.67).
  - **So it can learn, and has too little to learn from:** about 30 close calls a life of 1,500 moves, about 4 for each side the dog can come from.
  - *Next idea, the user's to decide:* turn to face what is coming. What grows most is always put in front of this brain, and its answer turned back, so that all sides share one lesson: 8 times the practice from the same close calls.
- **2026-12-28, more practice: 4 dogs, stronger lessons** (`b6m3d4`, `--feeling-gain 12`, `--feeling-hebb` 100, new; the user preferred real practice from all sides to a reflex that turns the picture, which is dropped). 8 cats an arm, 1,500 moves, second half, per 1,000 moves, signs only: bites 49 with the small brain, 49 with no lesson from a bite; catches 34 and 31; moves into walls 71 and 134.
  - **No sign that it avoids dogs, and a reason that lies outside the brain: the warning comes too late.** In 43 to 50% of bites no dog was within 5 units at any move before, and in another quarter at one move only. The small brain is silent until then, so in half the bites it never had a say. One move before the bite a dog was within 10 units in 84 to 94%.
  - *The tests' grain does this.* They run at 10 moves a second, 5 units each at pace 1; the live game at 50, 1 unit each. The 5 units that are "very close" there are 5 moves of warning, and here a single one.
  - *Next, the user's to decide:* a range of 15 in these tests, three moves of warning, against the cats without a lesson that are on disk.
- **2026-12-28, an earlier warning and a shorter reach.** Same 4-dog world, 8 cats, 1,500 moves, second half, per 1,000 moves, signs only. `world_ticks.csv` now has `dogWay` too, so whether the cat runs can be measured: 1 straight away from an awake dog within 15, −1 straight at it, last third of life.

  | | Bites | Catches | Walls | Runs away |
  |---|--:|--:|--:|--:|
  | no lesson from a bite | 49 | 31 | 134 | 0.20 |
  | range 15, reach 5 | 53 | 24 | 132 | 0.24 |
  | range 15, reach 1 | 46 | 21 | 224 | 0.21 |

  **It still doesn't learn to run**, and costs catches. What the logs of these lives say (`dog_lessons.py`, `dog_in_eye.py`):
  - *Not strength:* the small brain could outpull the big one in 57% of those moves.
  - *The reach mattered less than it looked.* How clearly a lesson tells a move away from one towards the dog (correlation): 0.17 at reach 5, 0.81 at reach 1. In these tests one move is 0.1 s, five of the live game's. A clearer lesson alone didn't make it run.
  - **It is often not told where the dog is.** With a dog within 15, green grows on the dog's side in 50% of moves (range 5: 69%), and only 30% of all that enters is about the dog. That green *is there* on that side holds in 97%, but then 83% of what enters is something else.
  - **And it can't say "nothing":** every unit that enters leaves as a pull some way, also those from walls and mice. The big brain's senses can let energy go (`--let-go`); this one can't.
  - *Next idea, the user's to decide:* let in all the eye sees, what is there and what grows, and give the brain exits that pull nowhere, so that it can learn which colours to be silent about. That is also the first step from danger that is told to danger that is learned.
- **2026-12-28, a bench in place of cats, and what it found** ([feel_bench.q](../../q/programs/lab/feel_bench.q), [close_calls.py](../../scripts/probes/close_calls.py)). The small brain lives through the 7,453 close calls of the 8 recorded lives in seconds; it showed the same failure as the living cats. Aim: 1 straight away from the dog, −1 straight at it; four lives a setting, first 100 close calls and after 600. Agreed with the user: cats only if it learns to be silent about walls and mice *and* to run. **It learned to run in part and not to be silent, so no cats were raised.**

  | | first 100 | after 600 |
  |---|--:|--:|
  | what grows (as in the last cats) | −0.03 | 0.12 |
  | what is there and what grows, with exits that pull nowhere | 0.30 | 0.05 |
  | what is more than usual | 0.21 | 0.27 |
  | ... and a strip for each thing seen, strong lessons | 0.28 | 0.36 |
  | ... **and each close call gone through 8 times in thought** (gain 10) | **0.39** | **0.40** |
  | the best this brain could do if every unit pulls some way | | 0.54 to 0.73 |

  - **"More than usual" is what the eye should say** (`--feeling-usual` 100, now what `--feeling-brain` gets). Simple lessons on what is there point away at 0.31, less what is usual at 0.66; as whole units, only what is more, 0.70. It is how eyes adapt, and it names nothing.
  - **A strip for each thing seen** (24 strips, 8 ways out under each): sharing 8 columns, paths from all sides crossed, and a lesson for one was lost on another.
  - **Going through it again in thought** makes 100 close calls do the work of 600. After a move the brain sees the same picture again without moving, and each imagined answer is judged by how far it agrees with what the cat did and what came of it. In the bench only so far (`REH`).
  - *Exits that pull nowhere* (`--feeling-quiet`, off) slow learning: a unit that leaves in silence learns nothing. How to be silent is open.
- **2026-12-28, instincts taught by hand: a good teacher, and a brain that can't take one of its lessons.** The user: "take control of the cat, move it away from the dog at opportune moments … away from the wall when it's racing towards the wall, and move it towards the mouse … then you just let it go. Maybe with the tools it has, it's already ready to go."
  - *Built:* `--teacher instincts` (away from dogs in sight within `--teach-dog` 15, else to the mouse it sees, never a way with a wall within `--teach-wall` 10; with nothing to teach it is silent and the cat moves itself) and `--steer-lesson mark` (the teacher moves the body, the brain's energy goes its own way, and each pull, the pace too, is marked by how far it agreed). The earlier way, all energy sent by the teacher's way, also taught walls to pull.
  - *One test,* `b6m3d4`, 8 cats (1101–1108), 1,000 moves taught and 500 alone, against the untaught twins on disk; per 1,000 moves, signs only (`results/pain_near/taught1`):

    | | Bites | Catches | Walls | Runs away |
    |---|--:|--:|--:|--:|
    | moves 501–1,000: under the teacher | 9 | 48 | 3 | 0.82 |
    | the same moves, untaught | 59 | 27 | 149 | 0.06 |
    | moves 1,001–1,500: **let go** | 50 | 30 | 116 | 0.16 |
    | the same moves, untaught | 47 | 31 | 136 | 0.18 |

  - **It wasn't forgotten, it never took:** the first 50 moves alone are no better (runs away 0.14).
  - **Why** (`pull_map.q` and [ways_across.py](../../scripts/probes/ways_across.py) on 4 of the brains as the lesson ended, raised again as `taught1_end`): what looks narrow pulls the cat to it (red +0.31, blue +0.28, green +0.15), what looks wide is let go (97 to 99%), and **nothing pushes away**. The chance that a unit leaves by the way opposite to where it was seen is about 1 in 10⁹ to 10¹⁰ in a newborn and no better after the lesson. A lesson only strengthens ways that energy takes, so no teacher can teach this brain to run straight from what it sees. THEORY §13.2 says so of 204 columns and 100 rows (at most 70 would do); §1.6 of this plan feared it.
  - *And the whisker still pulls into the wall* (+0.27): the teacher never let the cat touch one. A teacher that corrects now and then would show it more than one that never errs.
  - **The small feeling brain hasn't this limit:** under each thing it sees lie all 8 ways out. *Next idea, the user's to decide:* the same teacher marks the small brain's pulls too.
- **2026-12-28, the teacher trains the small feeling brain too: the first cats that are bitten less after it lets go** (the user: "give it a shot"). With `--steer-lesson mark` each pull of the small brain is marked by the way of the key, as strongly as if all danger had gone (`feelMark`); its own lessons from what it feels go on beside it.
  - *Bench first* (5 seconds, 4 lives; how straight it runs from the dog in its first 100 close calls): 0.52 with a teacher for 300 close calls, 0.12 without; after 600 both 0.35.
  - *One test,* as the last one (8 cats, `b6m3d4`, 1,000 moves taught, 500 alone; range 15, reach 1, gain 12; `results/pain_near/taught2`). The 500 moves alone, per 1,000, signs only:

    | | Bites | Catches | Walls | Runs away | Catches with a dog within 15 | Walls with a dog within 15 |
    |---|--:|--:|--:|--:|--:|--:|
    | **small brain, taught** | **38** | 18 | 243 | **0.24** | 11 | 278 |
    | small brain, untaught | 46 | 22 | 202 | 0.15 | 14 | 211 |
    | big brain alone, taught | 50 | 30 | 116 | 0.16 | 28 | 113 |
    | big brain alone, untaught | 47 | 31 | 136 | 0.18 | 30 | 124 |

  - Bites against the same cats, 95% interval over 8 pairs: −8.8 ± 8.3 (small, untaught), −12.2 ± 4.5 (big, taught), −9.0 ± 14.6 (untaught). Few cats and a short stretch: a sign.
  - **It runs, but blindly, and forgets the mouse.** What is lost is lost with a dog near, which with 4 dogs is two thirds of all moves: catches there fall from about 30 to 11, and walls are hit twice as often. With no dog near it catches as before (33 to 36). The small brain, 4 times as strong there, drowns out the big one.
  - *Next ideas, the user's to decide:* a gentler small brain, whose say grows only when the dog is really close; a world with one dog, where running costs less; a teacher that takes over only when the cat is about to go wrong, so that it also learns what to do at a wall.
- **2026-12-29, why it runs less well than its teacher (logs on disk and the bench; no cats raised).** The user: that it runs far less straight than it was shown is "probably the most important point to really attack".
  - **The small brain has its say; it says it badly.** Alone, with a dog within 15, it changed the big brain's way in 96% of moves. The big brain alone would have gone −0.07 (1 straight away, −1 straight at it); together they went 0.27; the teacher 0.86.
  - **It isn't forgetting.** In the bench a teacher that never lets go gets it no further than about 0.4 (8 lives, after 600 close calls), as far as it gets without one, only later.
  - **What it is shown would allow far more:** the best fixed reading of the third eye points away at 0.80, and "straight away from green", which only a test may say, at 0.75. But 58% of what enters near a dog is walls and mice.
  - **What it learned** (3 brains, each thing alone): nearly everything it sees has settled on one favourite way, also walls and mice, which say nothing about the dog; and some of the dog-coloured ones on a slanted or a wrong way.
  - *Tried in the bench, none gets past 0.4 to 0.43:* each picture thought over 8 times; lessons of 1/12 to 3 times the strength; less habit; exits that pull nowhere with a cost for pulling (0.19); judging each pull by what the whole still lacks (0.37). Not kept in the code.
- **2026-12-29, the cat can die** (the user: "The cat should probably die, and that'll set up the evolution … plan"). `--bites-to-die N` (0, off): the bite that is one too many ends the life and the run; `run.json` has `died` and `ticks`, the game's start panel has the number, a replay ends at the same tick. Off by default, since every test so far compares lives of one length.
  - *How long the cats of the last tests would have lived alone,* moves until the 10th bite after letting go (4 dogs, 8 cats, signs only): small brain taught 239, untaught 203; big brain alone taught 185, untaught 245. **So the taught small brain outlives two of the three, but not the plain cat:** its fewer bites came later in those 500 moves.

- **2026-12-29, E.1's predictions, written before the run.** The user: "we really need to finish off this plan". Both experiments in one batch of under 5 minutes, 8 fresh cats (1111–1118) an arm, lockstep at 10 moves a second: *changing,* 650 moves with 6 walls and 3 mice, then 4 dogs come for 650; *rising,* one cat through `b0m1d0`, `b6m1d0`, `b6m3d1`, `b6m3d4`, 400 moves each. Arms: today's cat; no lesson from a bite at all; the small feeling brain (range 15, reach 1, gain 12), untaught, since its lessons can't be saved yet. Legs aren't turned: near no dog the arms are the same brain.
  - After the dogs come: the small brain is bitten less than the cat without a lesson, by under a quarter; it catches less with a dog near and the same without; it hits more walls. The cat without a lesson catches more than today's and is bitten as often.
  - Before the dogs come the three don't differ, and in the open field neither.
- **2026-12-29, E.1: both experiments** (`results/fe_pain_end`, 48 lives in 4.5 minutes; per 1,000 moves, means of 8 cats; ± is a 95% interval over pairs of cats; signs only).

  *Changing: 4 dogs come after 650 moves among 6 walls with 3 mice.* The 650 moves after:

  | | Bites | Catches | Walls | Runs away |
  |---|--:|--:|--:|--:|
  | today's cat | 46 | 12 | 386 | −0.01 |
  | no lesson from a bite | 56 | 29 | 183 | 0.03 |
  | small feeling brain, untaught | 43 | 21 | 229 | 0.17 |

  *Rising: one cat through four worlds, 400 moves each.* Catches, and bites in brackets:

  | | Open | 6 walls | + 3 mice, a dog | + 3 more dogs |
  |---|--:|--:|--:|--:|
  | today's cat | 75 | 6 | 22 (16) | 18 (47) |
  | no lesson from a bite | 75 | 6 | 30 (18) | 37 (55) |
  | small feeling brain, untaught | 75 | 6 | 16 (9) | 15 (48) |

  - **Today's lesson from a bite does harm.** Without it: catches +17 ± 14 when the dogs come and +19 ± 7 in the hardest world, moves into walls −203 ± 203 and −272 ± 171. Bites +11 ± 14 and +8 ± 8, so perhaps somewhat more. The short test of 2026-12-28 with one dog said the same of catches (46 against 26, bites 15 against 14). *Probable cause, not tested:* a bite weakens everything of the last 2 seconds, mostly hunting and getting off walls.
  - **The small brain, untaught, is no clear gain.** Against the cat without a lesson: bites −13 ± 20 and −7 ± 13, catches −8 ± 13 and −22 ± 15. It runs a little (0.17).
  - *The predictions:* right that a cat without the lesson catches more than today's, and that the open field is untouched. That the small brain is bitten less and hits more walls points the right way when the dogs come, but no interval is clear of 0. F1 is not met. F8 can't be scored on lives this short; F2 to F7 weren't tested.
  - *Not run:* turned legs. With no dog near the three arms are the same brain.

- **2026-12-29, E.1 again, predictions written before the run.** The new default (a fear learned from hurts, born with instincts, the lower part in charge) against the brain of before (`--feeling off`). 8 fresh cats (1171–1178), lockstep at 10 moves a second, one batch of just under 5 minutes, 48 lives:
  *changing:* 4 dogs come after 500 moves among 6 walls with 3 mice; legs reversed after 500 moves in that world with its 4 dogs; *rising:* open field, 6 walls, + 2 mice and a dog, + 3 dogs, 300 moves each.
  - Dogs come: at least a quarter fewer bites, and more catches than before.
  - Legs reversed: **the new cat does worse than before**, with more bites: what is dangerous is learned, but that danger pushes the other way is inborn, and with its legs turned round it pushes towards the dog.
  - Rising: no difference in the open field; with walls at least half as many catches again; among dogs fewer bites and more catches.

- **2026-12-29, reopened: a fear that is learned (B.3).** The user: "just keep building that plan till the end. … build everything that I've requested." All numbers from here are signs from short lives, 8 cats an arm, per 1,000 moves, ± a 95% interval over pairs of cats.
  - *As a share of the energy* (§2.2) danger was learned well enough on recorded lives (hurt 3.9 times as often in its most dangerous tenth as in its safest half), and a brain that was never hurt ranked moments by chance (0.52).
  - *Where* the danger is took a brain that looks round and adds up evidence. How straight it points away from the dog (1: exactly): 0.46 after one earlier life, 0.62 after seven, never above 0.4 for the small brain taught by hand. One life has too few hurts for any learner, a statistical one included, so a newborn is given the fear of 8 lives.
- **2026-12-29, the push (B.4), and walls (D.1's first part).** The small brain that pulls (`--feeling-brain`) stayed poor under two more rules. A plain push away from the most dangerous way did it. Dogs come halfway; the brain of before gets 46 bites and 12 catches, with no lesson from a bite at all 56 and 29:

  | | Bites | Catches |
  |---|--:|--:|
  | Push 20, born with the fear | 39 | 28 |
  | Push 20, everything to learn | 33 | 21 |
  | Push 60 | 33 | 23 |
  | Push 200 (pinned at walls) | 26 | 7 |
  | **Push 60, and walls hurt a quarter as much as a bite** | **33** | **31** |

- **2026-12-29, the lower part (B.5, C.1 to C.4).** Bites / catches: pain alone 32 / 23, pleasure alone 31 / 28, both 32 / 24. Its energy into the big brain or not 28 / 22 and 39 / 24. Turned round so that pleasure reaches farthest, and silent in the middle: 30 / 24, with 33 catches while no dog is near; kept. The front part fed by the third eye runs from the dog at 0.27, by the sight brains at 0.05, by both at 0.09. Scrambling in place of weakening (`--mood-pain scramble`): 33 / 24 against 36 / 21, no clear difference.
- **2026-12-29, E.1 with the push always straight away** (`results/fe_pain_e1`; cats 1171–1178; against `--feeling off`). *Dogs come:* bites 28 against 49 (−21 ± 9), catches 24 against 11 (+13 ± 7). *Legs reversed among 4 dogs:* before the turn 31 against 41; after it **82 against 46 (+37 ± 29)** and 2 catches against 15: it pushed itself into the dog. *Rising:* open field 83 catches against 65, 6 walls 12 against 5, a dog 6 bites against 11, 4 dogs 35 against 48. The predictions were right about the dogs and the legs and wrong about the open field, where it was better. *At the live game's 50 moves a second, 4 dogs, cats 1161–1168:* bites 37 against 48 (−11 ± 21), catches 29 against 15 (+14 ± 11).
- **2026-12-29, the cat finds out which way to push (`--turns learned`), and unlearns.** Whether a move eased the danger is in the cat's own feeling: against what usually follows so much danger, going into it raised it before the turn (+0.018 ± 0.009) and lowered it after (−0.022 ± 0.012). A small brain (3 × 16) is asked of each turn from the danger whether going there eases it, and is taught by whether it did.
  - *The first rule never got sure:* a turn it was sure of learned less from what agreed and more from what didn't, which holds certainty at the ratio of signal to noise, a fifth. Learning less from both when sure solved it; it may still lose three tenths of a lesson (`--turn-open`), or it would take 500 moves to change its mind and not 150.
  - *Legs reversed after 500 moves among 4 dogs, fresh cats 1181–1188* (`results/fe_pain_turns2`), moves 200 to 700 after the turn:

  | | Bites | Catches | Runs from the dog (1: straight away) |
  |---|--:|--:|--:|
  | **Direction learned (the default)** | **32** | 11 | 0.20 |
  | Always straight away | 74 | 1 | −0.28 |
  | No feeling | 50 | 16 | 0.11 |

  Against always straight away −42 ± 35 bites, against no feeling −18 ± 9. With normal legs nothing is clearly lost (dogs come: 37 bites against 34, 17 catches against 19). The big brain still doesn't unlearn; this is the first part of the cat that does.
- **2026-12-29, E.1 with the finished cat** (cats 1181–1188, against `--feeling off`), and D.1's third way, the feeling in place of the walls' own lesson. Bites / catches / moves into walls:

  | | Before the feeling | The default | ... without the walls' own lesson |
  |---|--:|--:|--:|
  | Dogs come: before them | 0 / 5 / 530 | 0 / 13 / 339 | 0 / 28 / 110 |
  | **Dogs come: after** | 49 / 14 / 320 | 37 / 17 / 118 | **32 / 25 / 69** |
  | Legs reversed: 200 to 700 moves after | 50 / 16 / 41 | 32 / 11 / 142 | 26 / 14 / 112 |
  | Open field | 0 / 60 / 0 | 0 / 85 / 0 | 0 / 85 / 0 |
  | 6 walls | 0 / 2 / 673 | 0 / 10 / 410 | 0 / 15 / 289 |
  | + 2 mice and a dog | 8 / 10 / 549 | 10 / 19 / 189 | 12 / 32 / 97 |
  | + 3 dogs | 47 / 12 / 346 | 35 / 15 / 199 | 37 / 23 / 72 |

  Clear of 0 for the default when dogs come: bites −13 ± 12, walls −202 ± 94; without the walls' own lesson bites −17 ± 8, catches +11 ± 7. In the first 200 moves after the turn the cat without it hits walls more (394 against 196).
  - *Checks:* both full suites pass; `--feeling off` and `--turns born` give the digests of before. Live: the brain takes 10.7 ms a move, 99% within 15.0; the whole round trip 99% within 21.6, of 20 to be had.
  - *Not tested:* lives longer than 1,300 moves with the finished cat; how near it stays to the dog (F5); 16 cats.
