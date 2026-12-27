# Why the cat hunts as it does: where its goals are met, where not, and what decides it

The user (2026-12-28): "get surgical there … We need to figure out why our goals for this project are or are not being met, and what are the key factors there." Part of the [brain-sizes plan](../plans/current/BRAIN_SIZES_PLAN.md), Stage F.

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

### 2.4 The pace has nothing to do with what the cat sees

- Pace is 1.8 with the mouse at any distance, 40 units or 5. A move of 9 units flies past a mouse 5 away: **about half of the moves made within 8 units of it miss** (0.53 small, 0.48 big), and aim falls from 0.92 to 0.73 there.
- The speed brain gets one unit a move in the open, from the stomach. Of the eyes' light 1 in 1,000 (small) or 1 in 6,000 (big) reaches it: what goes to the pace pays the cost of a pull every time and never earns anything (brain-sizes plan S.6c).
- Nor would it be taught to slow down: a move that flies past the mouse was in the right direction, and faster in the right direction is always praised.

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

## 3. Tests

(Stage F of the plan; results come here.)
