# How big can the brain be, and what does size do?

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

Results of the [brain-sizes plan](../plans/completed/BRAIN_SIZES_PLAN.md) (2026-12-27). Catches are per 1,000 moves (0.1 s each, the world waiting for the brain), intervals are 95%, and a difference is always the same cat in the same worlds. Every number is from the runs named beside it, in `results/` on the machine they were made on; the plan's §9 has the details.

> **Since 2026-12-28 the default brain is another one again:** 204 × 100, with 16 receptors an eye, a place of its own for every colour (`--cone-columns 4`, 96 outputs an eye) and pulls judged against an average one (`--pull-baseline on`). Against the 108 × 100 brain below it catches 45.5 against 24.3 among 6 walls and 43.7 against 6.0 with 3 mice and a dog, but 163 against 174 in the open: [WHY_THESE_RESULTS.md](WHY_THESE_RESULTS.md) §3.11. In this note "today's" is the 44 × 5 brain and "the big one" 108 × 100; today both need their older ways asked for: `--central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off`, and `--receptors 48 --cone-columns 1 --pull-baseline off`.

## 1. In short

- **A central brain of 108 × 100 (10,800 cells, 49 times today's) learns, uses its room and keeps up with the game** on this machine's graphics card.
- **It hunts better in the open and learns faster among walls.** It has no answer to a dog, and it unlearns even worse than today's brain.
- **What stopped deep brains was the size of a lesson.** Lessons grew with the number of steps in a move; at 100 rows a single one could take a weight from the bottom of its range to the top.
- **Only the central brain gains from size.** Deeper eyes ruin hunting among walls; deeper touch and more levels of hunger make no difference.
- **Wider still is worse.** 1,036 × 16 keeps up with the game and catches 39 fewer in the open than 108 × 100, 29 fewer than today's.

## 2. The big brain beside today's: the two fundamental experiments

16 cats each, seeds 667–682, lives of 8,000 moves; the big one has 48 receptors and 48 outputs for each eye, 100 central rows (`results/fe_verdict/report.txt`).

**Rising complexity**, second half of the life:

| World | Today's: catches | Big: catches | Difference in score (1 is the planner) |
|---|---|---|---|
| Open field | 160.6 | 173.9 | **+0.13 [0.07, 0.18]** |
| 6 walls | 15.8 | 25.1 | **+0.09 [0.02, 0.19]** |
| 6 walls, 3 mice, a dog | 5.5 | 5.2 | −0.00 [−0.01, 0.01] |

- With 6 walls both are still learning. In the last quarter the lead is +6.6 catches [−0.7, 15.4], no longer clear.
- With the dog the big cat is bitten more (+2.1 per 1,000 [0.3, 4.1]), and 5 of 16 spend over 80% of the last quarter pushing at a wall; none of today's do. (Where walls came halfway it was the other way round: 2 of today's, none of the big.)
- **Strategy:** among 6 walls the big cat's last move says more about its next one than its senses do (0.22 bits against 0.06; the planner has 0.18). It keeps to a line of its own there. In the other worlds there is no difference.

**Conditions that change after 4,000 moves:**

| Change | | Before | Just after | Settled |
|---|---|---|---|---|
| Walls come | today's, score | 1.51 | 0.06 | 0.12 |
| | big, score | 1.62 | 0.06 | **0.20** (+0.07 [0.02, 0.14]) |
| Legs reversed | today's, catches (aim) | 161 (0.86) | 0 (−0.34) | 1.1 (−0.06) |
| | big, catches (aim) | 173 (0.90) | 0 (−0.57) | 0.0 (**−0.38**) |

- When walls come both settle where cats raised among walls are.
- **Neither unlearns.** After 4,000 moves on reversed legs today's cat has at least stopped going the wrong way; the big one still runs from the mouse. Cats born with reversed legs do no better (0.5 and 0.0 catches). That is `relearn`'s question, and a bigger brain makes it more pressing.
- **Nothing stays in the big brain.** A move has 236 steps there, enough for nearly all energy to leave; when the senses go dark nothing is left to go on with.

## 3. How many rows and columns

Aim and catches in the last quarter of 16,000 moves, 8 cats each (`results/fe_lessons_q`, `fe_lessons_card`; before the wall's bug was fixed and before the direction brain):

| Central brain | Steps a move | Open: aim, lessons that grow → of one size | Catches | 6 walls: catches |
|---|---|---|---|---|
| 44 × 5 | 15 | 0.84 | 148 | 28 |
| 44 × 12 | 28 | 0.83 → 0.87 | 163 | 24 |
| 44 × 16 | 36 | 0.80 → 0.88 | 164 | 28 |
| 44 × 24 | 54 | 0.75 → 0.88 | 161 | 19 |
| 44 × 32 | 72 | 0.71 → 0.88 | 165 | 16 |
| 44 × 50 | 114 | 0.63 → 0.87 | 160 | 12 |
| 44 × 100 | 232 | 0.43 → 0.86 | 155 | 5 |
| 108 × 100 | 231 | 0.66 → 0.90 | 175 | 28 |

- **Open field, 16 fresh pairs:** 108 × 100 catches +28.9 [24.8, 32.8] more than 44 × 5 and aims better in all 16 (`results/fe_confirm_*`). With the direction brain, which helps today's size by 11 to 14 and the big one hardly, the lead is +13.
- **Width alone** (108 × 5, lessons that grow) cost about 5% in the open and gained a little among walls.
- **1,036 × 16** (512 directions for each eye), 8 cats, second half of 8,000 moves (`results/fe_wide_card`): 132.5 catches in the open, −39.2 [−50.6, −28.3] less 108 × 100 and −28.9 [−36.6, −21.5] less today's; with 6 walls 15.3, about today's. Why isn't known; the settings of the lessons were found for 16 directions an eye.
- **The walls column has a bug in it.** A route that led both into a wall and away from it was strengthened by the hit. In 100 rows two routes in three near the top do both; in 5 rows one in a hundred. Cats stuck at a wall for life came from this. The narrow deep brains haven't been measured since.
- **The room is used:** 46% of the big brain's cells carry nine tenths of its traffic (53% in today's), and different situations take different ways through it (`scripts/probes/room.sh`). This doesn't show that the extra cells do anything new.

## 4. The other brains

One size changed at a time, 8 cats each, less the same brain without the change (`results/fe_sizes_q`, `fe_bigsizes2_card`, `fe_hunger_*`):

| | Round 44 × 5: open; 6 walls | Round 108 × 100: open; 6 walls |
|---|---|---|
| Sight, 6 rows | +4.8 [−0.3, 9.8]; **−24.1 [−35.0, −12.9]** | **−12.0 [−24.6, −0.7]; −26.4 [−38.3, −14.0]** |
| Sight, 9 rows | +3.3; **−25.3 [−36.0, −14.3]** | |
| Touch, 6 rows | +1.9; +0.3 | +1.9; −2.5 |
| Touch, 9 rows | −3.2; +4.4 | |
| Reward, 6 rows | −0.1; −1.0 | |
| Reward, 9 levels of hunger (16 fresh pairs) | +4.8 [−2.6, 12.9]; +1.1 [−4.2, 6.3] | −8.3 [−21.6, 4.0]; −1.6 [−7.1, 3.9] |

- **Why sight has to stay shallow is open.** Perhaps units of the wall and of the mouse mix on a longer way, so that letting the wall go lets the mouse go too.
- **Nine levels of hunger** looked good on two sets of 8 cats and did nothing on 16 fresh pairs.
- **Ways in and out** can be chosen for every brain. How other numbers hunt hasn't been measured, but for the direction brain's outputs: 16, 32 and 64 are alike.

## 4b. The default brain of 2026-12-28 (204 × 100)

Both experiments, every stage, beside the 44 × 5 brain: [FUNDAMENTAL_EXPERIMENTS.md](FUNDAMENTAL_EXPERIMENTS.md) §10. Its room, eight grown cats watched for 3,000 moves more (`scripts/probes/room.sh`):

| | 6 walls | 6 walls, 3 mice, a dog |
|---|---|---|
| Cells for nine tenths of the traffic | 5,587 of 20,400 (27%) | 14,362 (70%) |
| Cells that carried anything | 87% | 100% |
| Ways apart beyond chance: mouse and wall; nothing and wall; mouse and nothing | 0.29; 0.36; 0.24 | 0.16 (1 cat) |
| ... dog and mouse; dog and wall | | **0.04** (7 cats); 0.13 (2 cats) |

Among walls its situations take ways of their own more clearly than in the 108 × 100 brain (0.14, 0.21, 0.08). **A dog in sight hardly changes the way its energy goes** (0.04; the 108 × 100 brain had 0.17): it does with a dog in view what it does with a mouse in view.

## 5. Time

Milliseconds for a whole move with its learning, on recorded senses (`scripts/probes/brain_speed.sh`); the game asks for one every 20:

| Central brain on the card | Median | 99% |
|---|---|---|
| 108 × 5, × 16, × 32 | 1.8, 2.3, 3.0 | 3, 4, 6 |
| 108 × 100 | 6.8 to 9.5 | 13 to 16 |
| 204 × 100, the default (sight 388 columns wide) | 6.7 (9.1 in the game among walls) | 17 (11.1) |
| 204 × 5, the default with 5 rows | 1.6 (2.0 in q) | 3 (23 in q) |
| 1,036 × 16 | 12.5 | 17 |
| 1,036 × 32 | 16.6 | 25 |
| 1,036 × 100 | 56 | 142 |
| 108 × 100 in q, on the cores | 35 to 49 | 69 to 277 |

- **In the game** (three lives of 50 s, one in the open and two with 6 walls, 3 mice and a dog): 99.9, 99.6 and 98.9% of the big brain's moves came back in under 20 ms.
- **The default brain in the game** (10,000 moves in each of three worlds, `results/rt_default`): 99.2, 99.8 and 99.6% of moves back in under 20 ms in the open, with 6 walls, and with 3 mice and a dog too; median 9.5 ms.
- **Side by side** the card gives some 250 to 300 big brains' moves a second in all, whether 4 or 12 share it. With 8 lives at once a life of 8,000 moves takes 190 to 220 s, against 80 to 100 with today's brain on the cores.
- **Where a brain lives** is chosen by its size: with 2,000 cells or more, all its parts counted, on the card, else in q (`--card-from`, `--card`). Today's has about 1,000. The brain is the same in both, bit for bit.

## 6. What stops the next one

1. **Time:** a move takes about two steps for each row, one after another, however many cells work side by side. Width is cheap on the card, depth isn't. A brain that keeps energy between moves wouldn't have to empty itself in each.
2. **Width:** with ten times the directions the cat aims worse, so the lessons' settings would have to follow the number of ways in, as the size of a lesson now follows depth.
3. **Learning among many things:** more cells haven't helped with a dog, with several mice, or with unlearning. Those are questions of the rules, not of room.
