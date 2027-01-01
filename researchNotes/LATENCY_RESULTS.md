# How fast can the world go before the cat hunts worse?

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

The world of the Godot game doesn't wait for the brain. This note measures what that costs, and what the brain can do per second (viewer plan G7; design and predictions, written before the runs, in [VIEWER_UPLIFT_PLAN.md](../plans/completed/VIEWER_UPLIFT_PLAN.md) §10.5).

**In short**
- On this machine the default brain needs about 1 ms for a move and has 20 ms at normal speed. It keeps up until the world runs about **8 times faster than normal**.
- **Aim hardly suffers from haste.** At speed 16 the reward for a move comes a whole move late, and the cat still aims as well as with no delay.
- **Hunting fails suddenly, at speed 16, and because of legs rather than aim:** a cat that misses every fifth moment runs at 38 units a second, and a frightened mouse at 40.
- The default for command-line runs is **speed 4**, where every brain size tried still makes nearly every move.

## Setup

Seeds 1–16, 300 s of world time a run (15,000 ticks of 20 ms), fine steps and the organic mouse, everything else at its default. Figures are from the last 150 s. The control is lockstep, where the world waits for each move. Six runs at a time on an Intel i9-9900K (8 cores, 16 threads, `powersave` governor), Godot 4.8. Script: `scripts/experiments/latency_experiment.sh`; data: `results/latency_20261224/`.

"Ticks a move" is the measure that should carry over to other machines: how many moments of the world pass for each move the brain makes.

## Open field, default brain

| World speed | Ticks a move | Stood still | Alignment | Same, at the same number of moves (difference from lockstep, 95% CI) | Catches a minute | Difference in catches (95% CI) |
|---|---|---|---|---|---|---|
| lockstep | 1 | 0% | 0.860 | | 45.5 | |
| 1 | 1.00 | 1.3% | 0.850 | −0.009 (−0.028 to +0.010) | 41.0 | −10% (−8.8 to −0.8 catches) |
| 4 | 1.01 | 2.7% | 0.858 | −0.001 (−0.014 to +0.013) | 42.9 | −6% (−5.2 to −0.3) |
| 8 | 1.05 | 6.7% | 0.852 | −0.008 (−0.023 to +0.007) | 42.4 | −7% (−5.5 to −0.8) |
| 16 | 1.25 | 21% | 0.856 | −0.001 (−0.016 to +0.014) | 21.3 | **−53%** (−27.5 to −20.7) |
| 32 | 2.66 | 62% | 0.786 | **−0.056** (−0.086 to −0.028) | 3.9 | **−91%** (−43.5 to −40.1) |
| 64 | 5.94 | 83% | 0.683 | **−0.123** (−0.158 to −0.090) | 0.9 | **−98%** (−46.1 to −43.1) |

Bold: a real effect by the rule fixed beforehand (the CI excludes 0, and at least 0.05 in alignment or 10% in catches).

**The small loss at speeds 1 to 8** (6 to 10%) falls just under that rule, but it's there at all three speeds and each CI excludes 0. It doesn't grow with speed, so it isn't a matter of thinking time. It isn't seen with 6 or 9 rows or in pillars at speed 4, where the intervals are wider. Its cause is open.

**Why hunting collapses at 16.** The cat runs 50 units a second if it moves in every tick. The mouse runs faster the nearer the cat is, up to 40. Measured on six runs an arm: at speed 8 the cat makes 48 units a second, at speed 16 only 38, less than the mouse at full tilt. Its aim is unchanged there (0.856), so the lost catches are lost in the chase. This explanation fits the numbers; it hasn't been tested by itself, which would take a slower mouse at speed 16.

## Pillars, default brain

| World speed | Ticks a move | Alignment | Catches a minute | Difference in catches (95% CI) |
|---|---|---|---|---|
| lockstep | 1 | 0.476 | 9.7 | |
| 4 | 1.01 | 0.523 | 9.5 | −3% (−2.8 to +2.3) |
| 16 | 1.40 | 0.499 | 7.0 | **−28%** (−4.7 to −0.9) |
| 64 | 6.85 | 0.509 | 0.7 | **−93%** (−10.7 to −7.2) |

Aim behind pillars isn't measurably worse at any speed; it is poor to begin with.

## Bigger brains, open field

| Central rows | Thinking time a move, lockstep | Alignment, lockstep | Speed 4: ticks a move, catches | Speed 16 | Speed 64 |
|---|---|---|---|---|---|
| 3 | 1.0 ms | 0.860 | 1.01, −6% | 1.25, −53% | 5.9, −98% |
| 6 | 1.5 ms | 0.812 | 1.02, −3% | 1.81, −90% | 8.7, −99% |
| 9 | 2.0 ms | 0.756 | 1.04, +1% | 2.22, −90% | 10.0, −99% |

At speed 16 the bigger brains also lose aim, 0.14 to 0.17 even at the same number of moves, where the default brain loses none.

## Information

How much the direction of a move tells about what the cat saw (mutual information; a move could carry 3 bits at most):

| | Bits a move | Moves a second of real time | Bits a second of real time |
|---|---|---|---|
| Default brain, lockstep | 1.97 | 576 | 1,141 |
| Default brain, speed 4 | 1.98 | 198 | 392 |
| Default brain, speed 16 | 1.88 | 637 | 1,198 |
| Default brain, speed 64 | 1.11 | 536 | 597 |
| 6 rows, lockstep | 1.63 | 427 | 697 |
| 9 rows, lockstep | 1.44 | 349 | 504 |
| Default brain in pillars, lockstep | 1.02 | 536 | 563 |

The default brain passes at most about 1,200 bits a second on this machine, with six running at once. At normal speed the world asks for 50 moves a second and the brain passes 94 bits: about 8% of what it could.

## The predictions

| # | Prediction | Result |
|---|---|---|
| 1 | Ticks a move: under 1.1 up to speed 4, then 1.1–1.4, 1.5–2.5, 3–4.5 and 6–9 at 8, 16, 32 and 64 | Held up to 4. **Too pessimistic beyond:** 1.05, 1.25, 2.7, 5.9 |
| 2 | At the same number of moves, aim within 0.03 up to speed 16 and within 0.10 at 64 | Held up to 16 (−0.001). **Failed at 64** (−0.12) |
| 3 | Catches fall at least in proportion to the missed moves, and are 10% down at about speed 8 | The first held, by far: 20% fewer moves cost half the catches at 16. At 8 they are 7% down |
| 4 | Late rewards cost nothing measurable up to speed 16 | Held |
| 5 | In pillars the loss at 16 and 64 is at least as large as in the open | **Failed:** −28% and −93%, against −53% and −98% |
| 6 | Bigger brains reach the same ticks a move at a speed 1.6 (6 rows) and 2.2 times (9 rows) lower | Roughly: thinking takes 1.5 and 2.0 times as long, and at speed 64 they need 1.5 and 1.7 times the ticks |
| 7 | 1.2–1.8 bits a move, fewer with 9 rows; flat up to speed 4; 500–1,000 moves a second at most | A little more, 1.97 bits; the rest held (537 to 637 moves a second), and bits a second fall again beyond speed 16 |

## What follows

- Command-line runs default to speed 4: 20,000 bars take 8.3 minutes instead of 33. Lockstep (`--lockstep`, about 11 times normal speed when six run at once) is faster, without latency; at the old q world's grain (`--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps`) it runs about 50 times normal speed. (The q world itself was removed on 2026-12-25.)
- Real-time runs shouldn't share processors: `run_trials.sh` starts 3/8 as many as the machine has threads.
- A bigger brain can be used live: with 9 rows it still misses only 4% of moments at speed 4.
- On another machine, compare by ticks a move. Whether the curve is then the same is untested: everything here is one machine's (no second one was available, G7.4).
