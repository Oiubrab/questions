# Plan: the cat can reverse

> **Status (2026-12-26): planned, not started** (branch `reverse`). Nothing is built. A small plan: one new kind of output. Tick a task only when its check passes, and add to the log (§7). Decisions in §5 belong to the user.
> **Before starting:** merge `main`, once the vision plan is in it. This plan builds on its lesson for walls (`--relief`), its bodies with width, and its account of corners (`researchNotes/THEORY.md`, "Why the cat gets stuck at corners").

## 0. Goal

The user (2026-12-26):

> "The cat should be able to reverse. It should have a reverse output … Because right now, all the outputs just cause it to turn in a certain direction and move. Whereas there's no like reverse."

Done when:
1. **The brain can back the cat away** from where it was heading, by energy that leaves through an output of its own, learned like every other route.
2. **It gets off walls and corners sooner:** shorter stays at both, in newborns and in trained cats.
3. **Nothing is lost in the open field.** Both fundamental experiments are reported.

## 1. Why it could help

- **One lesson instead of eight.** Today the cat learns to leave a wall separately for each direction: wall in the east, go west; wall in the north, go south. "I ran into something: back" is the same for every wall, so each hit teaches it for all of them.
- **It breaks the tie at corners.** There the mouse's pull and the whisker's cancel exactly, 1 unit against 1, and the cat stands still for up to hundreds of moves. One unit of reverse and the sum is no longer zero.

**What it won't do by itself:** a move that goes nowhere is still not judged by anything. If no energy reaches the reverse output in a tie, nothing teaches the cat to send it there (R.4).

## 2. What it does

- **The cat has a facing:** the way it last went forwards. Reverse moves it the opposite way and **leaves the facing as it is**, so that it can keep backing off. If the facing turned with it, two reverses in a row would be a step back and a step forward (decision 1).
- **It is a pull like the others.** The move stays the average of every output: each unit of reverse adds one unit straight back from the facing.
- **It learns like the others.** Each pull is judged by its own direction. Reverse is right when backwards was towards the mouse, and in a move that ends a wall's pain it is strengthened with whatever else led off the wall.
- **Before the first move** there is no facing, and reverse does nothing.

**A risk seen beforehand:** reverse can make a tie of its own. Facing east, 1 unit east and 1 unit of reverse cancel. R.3 counts these. If they matter, the other way to build it is as a gear: when reverse is among the outputs, the whole move turns round (decision 2).

## 3. Where it goes in the brain

Energy mostly falls straight down, so the place decides whether it is ever reached. Worked out for an untrained central brain, one unit at a time (`scripts/probes/reverse_reach.py`):

| Where | Share of each whisker's energy that leaves by reverse (E, SE, S, SW, W, NW, N, NE) |
|---|---|
| two free columns at the right edge | 0, 0, 0, 0, 1, 5, 16, 35% |
| **one beside every direction's outputs** | 22, 31, 33, 33, 33, 34, 36, 47% |

So **one beside every direction,** all meaning the same. The central brain goes from 20 to 28 columns (3 a direction instead of 2, and the 4 at the edges). The cost: about a third of a newborn's energy says "back" until it has learned better, so a newborn may be slower in the open at first.

## 4. Tasks

- [ ] **R.1 Build it,** behind `--reverse on|off`, off until R.5. The facing is kept by the brain, from the moves it sent; when someone else drives the cat, from theirs. *Accept:* off, every golden digest is unchanged; energy conserved; tests: backs away from the last way forward, twice in a row goes on backwards, no facing yet means no move, and its routes are traced and judged as a pull of their own.
- [ ] **R.2 See it:** the brain view names the output, and lights it when it is used.
- [ ] **R.3 Short games first,** like the ones people play: `pillars` and `wall`, newborn cats, 4,000 moves (under a minute for 12 at once). With and without reverse, paired: stay at corners and at faces, share of moves standing still, hits, catches, ties with reverse in them, and how often reverse is used at walls and in the open. `scripts/probes/corners.py` measures the stays. Stop here and think if it doesn't help.
- [ ] **R.4 A lesson for a move that goes nowhere** (decision 3): with the mouse in sight, each pull of a tie is judged by its own direction, as if the move had been made. Alone, and with reverse.
- [ ] **R.5 Both fundamental experiments,** 16 fresh paired seeds, predictions below, in under about 20 minutes. Then the default, README and CLAUDE.md.

**Predictions** (written 2026-12-26, before anything is built):
- P1: stays at corners at least a third shorter than without reverse (6.8 moves today); at flat faces a little shorter.
- P2: standing still beside a corner falls from 23% to under 12% of moves.
- P3: in the open, catches in the first 1,000 moves lower, and in the settled half within 5%.
- P4: trained cats use reverse more with a whisker lit than without, at least twice the share.
- P5: after walls come, a cat with reverse needs fewer moves to get its hits down than one without.

## 5. Decisions for the user

1. **Does the facing stay when the cat backs away?** (a) It stays: it can go on backing off, as a car does. (b) It turns round. **Recommendation: (a).**
2. **A pull or a gear?** (a) A pull, averaged with the rest. (b) A gear that turns the whole move round. **Recommendation: (a)** first, because every output already works that way; (b) if R.3 shows new ties.
3. **Should a tie be judged (R.4)?** It was suggested for corners before this plan. **Recommendation: try it here, as an arm of its own,** so that we can tell which of the two helps.

## 6. What it touches

- `cat-speed`: reverse is a direction, not a pace. The two don't compete for cells.
- The two eyes (vision plan, off by default) sit either side of the way the cat faces. With a facing that stays while it backs away, they would go on looking the same way.

## 7. Progress log

- **2026-12-26:** plan written, on the user's idea.
