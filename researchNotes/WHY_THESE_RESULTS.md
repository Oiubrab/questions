# Why the cat hunts as it does: where its goals are met, where not, and what decides it

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

The user (2026-12-28): "get surgical there … We need to figure out why our goals for this project are or are not being met, and what are the key factors there." Part of the [brain-sizes plan](../plans/completed/BRAIN_SIZES_PLAN.md), Stage F.

## 1. How it was found

- **Whose brains:** the 16 cats a size of the last big comparison (`results/fe_verdict`, seeds 667–682): small (44 × 5, 16 receptors an eye) and big (108 × 100, 48 receptors), raised in the open, among 6 walls, with 3 mice and a dog too, and with reversed legs.
- **The pull map** ([pull_map.q](../q/programs/analysis/pull_map.q)): from a brain's weights, exactly where a unit of light leaves that enters by one cell: which of the 8 ways it pushes the cat, whether it is let go, whether it goes to the speed brain. No cat is run for it.
- **Taking moves apart:** the grown cats' senses were recorded for 700 moves more, learning stopped, and multiplied by their maps. This foretells the aim of the real moves without fitting anything (among 6 walls, mouse in sight, no wall in reach: 0.38 against 0.36 measured in the small brain, 0.48 against 0.41 in the big one). So it can be asked what the aim would be without the walls' light, or if no light of the mouse were lost.

What follows is from existing runs. **Whether these are the causes** is tested in Stage F of the plan by changing each one; §3 has the results.

## 2. What it shows

### 2.1 Among walls the cat loses its aim to what it sees, not to what it hits

6 walls, second half of 8,000 moves:

| | Share of moves | Aim: small, big | Aim: reflex cat | Nearer the mouse a move: small, big, reflex |
|---|---|---|---|---|
| **Mouse in sight, no wall in reach** | **53–57%** | **0.40, 0.48** | 0.90 | 1.1, 1.5, 3.3 |
| Mouse in sight, at a wall | 5–8% | 0.28, 0.35 | 0.90 | 0.4, 0.5, 0.4 |
| Mouse hidden | 38–40% | about 0 | about 0 | about 0 |

In the open field the same brains aim at 0.86 and 0.89 and come 5.6 and 6.2 nearer a move.

**The eyes are flooded.** Among 6 walls they send 2 units of mouse a move and 50 of wall (small brain) or 149 (big brain, three times the receptors). The move is the average of all that comes out.

| 6 walls, mouse in sight, no wall in reach | Mouse: units in → out | Wall: in → out | Aim | If wall light pushed nothing | If no mouse light were lost |
|---|---|---|---|---|---|
| Small | 3.9 → 1.3 | 40 → 1.1 | 0.38 | 0.74 | 0.66 |
| Big | 7.9 → 1.5 | 113 → 0.6 | 0.48 | 0.78 | 0.81 |

### 2.2 It has learned to ignore the walls, and ignores the mouse with them

Chance that a unit is let go, by the cone it came in by:

| | Red, narrow (a mouse further off) | Red, wide (a mouse close by) | Blue, wide (a wall) |
|---|---|---|---|
| Small, raised in the open | 0.00 | 0.01 | 0.19 |
| Small, raised among walls | 0.34 | **0.79** | 0.96 |
| Big, raised among walls | 0.58 | **0.89** | 0.99 |
| Small, eyes 6 rows deep | **0.80** | 0.93 | 0.95 |
| Small, eyes 9 rows deep | **0.84** | 0.87 | 0.88 |

- **Letting go spreads to the neighbours.** The six cones of a receptor lie side by side and their light mixes on the way down. The nearer a cone is to the wall's, the more of its light goes the wall's way.
- **This is why deeper eyes ruined hunting among walls** (−24 and −25 catches, [BRAIN_SIZES.md](BRAIN_SIZES.md) §4): with more rows it mixes more.
- **The central brain can't mend it, because it can't see colour.** All six cones of a receptor leave the sight brain by one output. Whatever comes in there says where, never what. A hundred rows of central brain get the same colour-blind picture as five.
- **Wall light the cat has never seen pushes it towards the wall** (0.69 of the way in small brains raised in the open, 0.80 in big ones): what it learned for red holds for blue, since both take the same routes. So aim falls at once when walls appear.

### 2.3 With several mice, wrong pulls are praised

With 3 mice and a dog the walls are hardly let go at all (0.17 and 0.44), and 23 and 52 units of wall light push the cat every move, against 4 and 6 of the mouse. A pull is judged by the mouse it points to best. With one mouse a pull in a random direction is worth 0 on average, which is below the cost of a pull (0.25), so it fades. With 2 mice it is worth 0.41, **with 3 mice 0.61, and 80% of all random pulls are praised.**

### 2.4 The pace has nothing to do with what the cat sees, and in the open that costs nothing

- Pace is 1.8 with the mouse at any distance, 40 units or 5. The speed brain gets one unit a move in the open, from the stomach. Of the eyes' light 1 in 1,000 (small) or 1 in 6,000 (big) reaches it: what goes to the pace pays the cost of a pull every time and never earns anything (brain-sizes plan S.6c).
- A move of 9 units flies past a mouse 5 away: about half of the moves made within 8 units of it miss (0.53 small, 0.48 big), and aim falls from 0.92 to 0.73 there. I took that for a loss. **It isn't one** (§3.4): a scripted cat that slows down near the mouse catches less.
- **Among walls the cat is slow**, about 1.0 in place of 1.8, because the speed brain hears whiskers and stomach only and walls taught it that fast is bad. That is a loss: scripted cats catch nearly twice as many there at 1.8 as at 1.

### 2.5 What the energy can't reach can't be learned

Chance that a unit of mouse light leaves by a given direction, newborns:

| | A right angle away | Opposite | Legs a quarter turned: catches | Legs reversed: catches |
|---|---|---|---|---|
| 20 columns (one eye, 8 outputs) | | 8 in 1,000 | | 19 |
| 44 columns | 10 in 1,000 | **4 in a million** | 114 (own legs 148) | **0** |
| 108 columns × 100 rows | 8 in 1,000 | **7 in 100,000** | not known | **0** |

(Catches of small brains from the `relearn` plan §1.1.) A cat *born* with reversed legs does no better than one that has to change, so this isn't about holding on to the old. The brain is laid out like a map of directions, and from east to west is too far to be found by chance. After 4,000 moves on reversed legs the small brain has got to 3 in 100, the big one to 6 in 10,000. How far energy gets by chance follows from the brain's shape alone ([THEORY.md](THEORY.md) §13.2): rows buy reach, columns cost it.

### 2.6 Wider than 108

The 1,036-wide brain sends 0.85 of the mouse's light straight to it, hardly less than the others. It aims about as well from afar (0.92) and loses the difference close by: aim 0.68, two moves in three miss, 2.8 moves near the mouse for each catch against 1.6.

## 3. Tests: what happens when each suspect is changed

Catches per 1,000 moves, moves 4,000 to 8,000, against cats of the same seeds without the change (667–682; 667–674 where 8 cats are named), 95% intervals. The predictions, written first, are F-P1 to F-P9 in the plan. Small brain unless said otherwise.

### 3.1 The walls' light: confirmed

| 6 walls | Catches | Aim, mouse in sight and no wall in reach |
|---|---|---|
| Today | 15.8 | 0.40 |
| Walls the eyes can't see (they still stop, hide and are felt) | **46.3** (+30.5 [18.0, 42.7]) | **0.83** |

The same walls, stopping and hiding as before, cost the cat two thirds of these catches only by being seen. (Making them invisible is a test, not a cure: the cat has to see its world.)

### 3.2 Several mice, wrong pulls praised: confirmed, and the largest gain found

`--pull-baseline on`: a pull is judged by how much better it points than a pull in any direction would on average.

| | Today | Against the average pull | Moves into walls |
|---|---|---|---|
| 6 walls, 3 mice | 5.4 | **26.7** (+21.3 [13.1, 32.1]) | 0.56 → 0.13 |
| 6 walls, 3 mice, a dog | 5.5 | **15.2** (+9.7 [7.0, 13.1]) | 0.56 → 0.25 |

So the rule that more mice make hunting *harder* was the lesson's fault: with one mouse the same cats catch 15.8, with three they caught 5.4 and now catch 26.7. With one mouse the average pull is worth 0 and nothing changes. Walls are let go of again (0.91 of their wide light with 3 mice, 0.82 with a dog too, against 0.17 before; 8 cats' pull maps). The mouse's light still goes with them (0.60 to 0.73), so aim stays low (0.22, 0.15).

### 3.3 Eyes with less mixing by being shallower: no

Eyes of 2 rows instead of 3: −2.0 [−5.8, 2.1] among walls, −3.6 [−9.9, 2.3] in the open. They lose as much of the mouse's light (0.43), so this doesn't speak against the cause; it is no way to remove it.

### 3.4 Slowing down near the mouse: no

Scripted cats that go straight at the mouse, open field: 85 at pace 1, 160 at 1.8, 170 at 2. Slowing down near it costs 12 to 40%. **So in the open the brains (161 and 174) hunt as well as a perfect reflex at their pace; there is nothing left to win there by aiming better.** Among walls: 51 at pace 1, 94 at 1.8 (the planner, which knows the way round: 98 and 170). Our cats go at about 1 there, and catch 16 and 25.

### 3.5 Rows or receptors: both, together

| (8 cats in the middle rows, 16 in the others) | Open | 6 walls |
|---|---|---|
| 5 rows, 16 receptors (small) | 160.6 | 15.8 |
| 5 rows, 48 receptors | 137.4 (−24.0 [−31.9, −17.2]) | 15.0 (−0.2 [−9.7, 10.1]) |
| 100 rows, 16 receptors | 158.5 (−2.9 [−16.0, 9.5]) | 8.4 (−6.8 [−10.1, −3.4]) |
| 100 rows, 48 receptors (big) | **173.9** | **25.1** |

I expected the receptors to do it. Neither does it alone, and each alone is worse somewhere: finer eyes need a brain deep enough to bring their directions together, and depth without finer eyes only gives the walls' light more room to mix.

### 3.6 Reach: needed, and not enough

Legs reversed after 4,000 moves, catches in each 1,000 after that (16 cats for the small and the big brain, 8 for the others):

| Central brain | Opposite side reached by chance | Before | After: 1st, 2nd, 3rd, 4th thousand |
|---|---|---|---|
| 44 × 5 (small) | 4 in a million | 161 | 0, 0, 1, 2 |
| 108 × 100 (big) | 1 in 4,000 | 174 | 0, 0, 0, 0 |
| **44 × 32** | 1 in 140 | 165 | **1, 6, 11, 19** (all 8 cats, still rising) |
| 44 × 100 | 1 in 17 | 153 | 1, 3, 3, 3 |

The brain with a moderate reach is the first of today's kind that relearns reversed legs at all. The one with the most reach stops at 3, so more rows aren't simply better; why is open. Legs a **quarter** turned: it wins back 90% (112, 136, 137, 138 of 153), the big brain 68% (66, 102, 112, 117 of 171).

### 3.7 Colours apart: confirmed among walls, and it costs in the open

`--eye-outputs 96`, an output and a way to let go for each cone, with 2 or 4 columns for each (`--cone-columns`). 5 central rows, 16 pairs:

| | 6 walls | Aim there | Open |
|---|---|---|---|
| Today | 15.8 | 0.40 | 160.6 |
| 2 columns a cone | **34.8** (+19.0 [11.5, 26.1]) | 0.62 | 130.9 (−29.7 [−37.2, −22.4]) |
| 4 columns a cone | **40.5** (+24.7 [17.6, 31.7]) | 0.68 | 136.5 (−24.1 [−32.0, −16.4]) |

- That is most of the way to walls the eyes can't see (46.3). They get there sooner too: 32 catches in their third thousand moves, against 8.
- Of a far mouse's light (red, narrow) 0.06 is let go in place of 0.34, of wide wall light all of it (4 columns; 8 cats).
- The loss in the open is as large as with 48 receptors on 5 rows (§3.5). In both the central brain is far wider (204 and 108 columns) and no deeper. **100 rows mend it** (8 cats): 159.9 in the open, 37.8 among 6 walls.
- **A close mouse's light is still let go (red, wide: 0.84), and for one cone alone that is right.** Walls differ in colour, and many are a little red: of what the wide red cones report among 6 walls, 6.6 units a move are wall and 0.9 mouse. What tells them apart is whether there is blue *beside* the red. No cone knows that by itself (§3.9).

- **With the fairer judging (§3.2) it adds up:** 6 walls and 3 mice, small brain, 16 pairs: 5.4 today, 26.7 with the judging alone, **49.2** with both.

### 3.8 Walls that are less loud: no with one mouse, yes with several mice and a dog

An eye that adapts (`--eye-adapt N`: each kind of cone sends at most N units a move; with N = 2 walls send 11 units in place of 40).

| | Without | With | Difference |
|---|---|---|---|
| Small (N = 2), open | 160.6 | 167.7 | +7.1 [−1.9, 15.9] |
| Small, 6 walls | 15.8 | 15.4 | −0.4 [−3.5, 2.5] |
| Big (N = 4), 6 walls, 8 cats | 25.1 | 25.6 | −0.8 [−9.0, 7.2] |
| Big, 6 walls, 3 mice, a dog, 8 cats | 5.2 | 16.0 | +9.0 [5.7, 12.7] |

**With one mouse it isn't how much wall light there is, it is that the brain can't tell it from the mouse's.** With several mice walls aren't let go (§3.2), so all of their light pushes, and less of it helps. Beside the fairer judging it adds +5.3 [2.8, 7.7] with the dog (15.2 → 20.5) and nothing clear without it (+2.5 [−4.9, 8.9]).

### 3.9 What a sight brain does with a picture: it sifts, and doesn't combine

The user (2026-12-28): "are the site brains doing some pre-processing there?" Pictures that cats among 6 walls had seen were sent through their real sight brains 80 to 100 times: whole, only the mouse in them, only the walls. About 40 units of wall and 3 of mouse go in.

| Sight brain | Wall handed on | Mouse handed on | Wall for each unit of mouse, coming out |
|---|---|---|---|
| Newborn (1) | 0.43 | 0.39 | 17 |
| Raised in the open (1) | 0.79 | 0.97 | 12 |
| Raised among walls, today's (4) | 0.025 | 0.57 | 0.8 |
| Raised among walls, colours apart (4) | 0.015 | 0.69 | 0.35 |

- **It learns to sift**, by sending what it doesn't want to the outputs that lead nowhere.
- **It doesn't combine.** Of the whole picture it hands on the sum of what it hands on of the parts, output by output, within the noise. Units hardly ever meet, so each is judged by its own colour, width and direction and never by what is around it. "Red with no blue beside it" (§3.7) can't be learned in such a brain, however large.
- **It doesn't condense.** 95 to 100% of what it hands on of the mouse leaves within one receptor of where it came in.

### 3.10 A sight brain that forgets slowly: no difference

The user (2026-12-28) expected sight brains to want a slower relaxation, for "a long-term understanding of patterns", and the general brain a faster one, "to be more creative". `--sight-relax-mult 0.125` (half gone in 2,200 moves in place of 550), alone and with the other brains at twice their relaxation; small brain, 16 pairs:

| | Open | 6 walls | Walls that come halfway |
|---|---|---|---|
| Sight slower | −6.1 [−13.1, 0.5] | −1.9 [−7.0, 3.4] | −1.2 [−3.7, 1.5] |
| ... and the others faster | +5.4 [−1.5, 12.6] | −2.1 [−6.2, 2.7] | −1.5 [−4.8, 1.8] |

As foretold (F-P10): a sight brain has little to remember as long as it can only weigh each cone by itself (§3.9). It may matter once there are patterns to learn, and is worth asking again then.

### 3.11 What holds together, on fresh cats

**This is the default brain since 2026-12-28** (the user: "make the most effective brain the default"). "Today's" below is the default until then, 108 × 100.

100 central rows, 16 receptors an eye, colours apart (`--cone-columns 4 --eye-outputs 96`) and judged against the average pull (`--pull-baseline on`), against today's default (108 × 100). 16 pairs on seeds that no test had used (683–698), moves 4,000 to 8,000:

| | Today | Both changes | Difference |
|---|---|---|---|
| Open | **173.8** | 163.0 | −10.8 [−17.6, −3.7] |
| 6 walls | 24.3 | **45.5** | +21.2 [15.1, 26.4], ×1.9 |
| 6 walls, 3 mice, a dog | 6.0 | **43.7** | +37.7 [34.4, 41.0], ×7.2 |
| Walls that come halfway, the 4,000 moves after | 14.1 | **30.7** | +16.6 [12.5, 20.5], ×2.2 |

**It is bitten more:** 15.1 times in 1,000 moves with the dog, against 11.0 (+4.2 [2.7, 6.0]). Nothing in these changes teaches it about dogs, and it now moves about where today's cat pushes at walls (0.09 of its moves with a mouse in sight against 0.56).

All as foretold (F-P13). After the walls come it gets over it sooner: 13, 28, 38, 45 catches in each 1,000 moves, against 7, 14, 17, 19. In the live game among 6 walls it makes 1,494 moves in 1,500 ticks, thinking 9.1 ms a move (11.1 ms for 99 in 100) of the 20 it has.

**Its own body changed** (8 cats, 683–690; today's default on 667–674, so not paired). Legs a quarter turned: 28, 64, 77, 82 catches in each 1,000 moves after, 52% of the 159 before; today's default won back 68%. Legs reversed: none, and none for cats born so, as today's default. That is what the law of reach says ([THEORY.md](THEORY.md) §13.2): with colours apart the central brain is 204 columns wide in place of 108 and as deep, so a right angle is twice as far. **It copes better when its world changes and worse when its body does.**
