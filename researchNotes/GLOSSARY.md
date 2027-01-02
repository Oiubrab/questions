# Glossary: what the words mean

For anyone new to the project. Each word is explained in plain language first; where there is more to know, a link says where. Words in *italics* have an entry of their own.

**If you read only five:** *route*, *use*, *lesson*, *relaxation*, *bar*.

## The brain and its energy

| Word | Meaning |
|---|---|
| **Cell** | One square of a brain's grid. It holds 0, 1 or 2 *units* of energy and hands them on to its neighbours. Also called a neuron. |
| **Unit** | The smallest piece of energy. Units come in from the senses, move from cell to cell and leave as movement. None is ever made or lost on the way: that is **conservation**, and the tests enforce it. |
| **Trinary** | Having three levels. A cell is LOW (0), MEDIUM (1) or HIGH (2). |
| **Route** | One way through one cell: in from one direction, out in another. Each cell has 8 × 8 = 64. A route is what the brain learns with. Also called a synapse. |
| **Weight** | How strong a route is, as a number. The stronger it is beside its rivals, the more often energy takes it. |
| **Crossing** | A cell as seen by energy that has just come in from one direction: 8 routes lead on, and one is chosen by chance. |
| **Lead** | How many times stronger one route at a crossing is than another. Only this ratio decides; doubling all 8 changes nothing. |
| **Minimum, maximum** | No weight falls below 100 (the **floor**) or climbs above 2,000,000 (the **cap**). |
| **Downward pull** | Energy slightly prefers to move down, towards the outputs. Also called the bias. |
| **Newborn** | A brain whose weights are still random. |
| **Reach** | How far sideways energy can wander while it falls through a brain. A wide, shallow brain can't get energy from one side to the other, so it can't learn to turn right round ([THEORY §13.2](THEORY.md)). |
| **Steps per bar** | How many times the energy moves on in one decision. 236 in today's brain. |

## What changes a route

| Word | Meaning |
|---|---|
| **Use** | A route gets a little stronger each time energy takes it, whatever came of it. Also called **Hebbian** strengthening or "hebb", after Donald Hebb's idea that connections grow by being used. |
| **Lesson** | A change that follows from how things went: **reinforced** when it went well, **punished** when it didn't. |
| **Relaxation** | The constant pull back to equilibrium. Every weight in every brain keeps losing a share of itself, the large ones most, down to the minimum. Left alone, a brain returns to rest, where no route is better than another. It is the founding idea of the project. *Until January 2027 it was called decay, and older plans still say so.* |
| **Relaxation time** | How long the brain takes to fall back. It is how long the brain remembers something that nothing confirms. |
| **Shape of relaxation** | How the share a weight loses depends on its size. Today every weight loses the same share (a rate). If large ones lose a larger share, relaxation also has an *acceleration*, and a long lead shrinks faster than a short one. |
| **Lead** | How many times stronger the strongest route of a *crossing* is than the next one. Relearning means turning a lead round. |
| **Signal and luck of a lesson** | What a right route is taught differs from what a wrong one is taught only on average: that difference is the signal. How much the lessons of one and the same route vary is the luck. In today's brain luck is 5 to 10 times as large (THEORY.md §7.2). |
| **Sheet model** | The central brain by itself in a fast program, with its real rules and size but without eyes, walls or dogs (`scripts/theory/sheet.f90`). It says in a second what coefficients would do; cats then have to confirm it. |
| **Map** | Cells side by side that stand for the directions of the world, in order. Today's central brain is one wide map; `--central-maps many` makes it many small ones, a whole set of 8 directions for each colour and detail. |
| **Ring** | A brain whose left and right sides meet, so that it has no edge (`--central-ring`). Otherwise it is a *strip*. |
| **Balance** | The point where what *use* and *lessons* add equals what relaxation takes. |
| **Settle** | A weight settles where those forces are in balance. |
| **Credit** | Deciding which routes earned a reward. Here each output's own routes are traced back and judged by where that output pulled ([CREDIT_ASSIGNMENT](CREDIT_ASSIGNMENT.md)). |
| **Pull** | What one unit of energy leaving the brain does: it pulls the cat in its output's direction. The cat goes the average way of all pulls. |
| **Let go** | Some outputs of the sight brains lead nowhere. Energy that leaves there has been seen, and moves nothing. |
| **Call** | One helping of a lesson. Two calls change a route twice as much (in its logarithm). Hence "punish calls". |
| **Signal** | How much a choice in one row still matters for where the cat goes. It shrinks the further a row is from the output, and lessons are scaled by it. Written *a*. |
| **Relief** | What is strengthened when the cat gets off a wall. |
| **Tactical, strategic** | A tactical reward judges a single move. A strategic one reaches back over many, as when a catch rewards the whole hunt. |
| **Unlearning, relearning** | Dropping what has become wrong, and growing something new in its place. The cat can fail at either one alone. |

## The brains

| Word | Meaning |
|---|---|
| **Sight brain** | One for each eye: sorts what the eye sees before it goes on. |
| **Touch brain** | The same for the *whiskers*. |
| **Central brain** | The large one in the middle, where everything meets. Sizes are written columns × rows or rows × columns; the text says which. |
| **Direction brain, speed brain** | Below the central brain: which way the cat goes, and how fast. |
| **Primary brain, big brain** | All of the above taken together, as opposed to the two meta-brains. |
| **Meta-brain** | A brain that decides how another brain learns. There are two: the reward brain, and the feeling brains. In older texts "the meta-brain" is always the reward brain. |
| **Reward brain** | Reads how full the cat is. Decides how far back and how strongly a catch teaches. What it wants is to be full. |
| **Feeling brains** | The second meta-brain, for pain and pleasure, in three parts. The **fear brain** learns how dangerous each way is. The **turning brain** learns which way to turn from danger. The **feeling brain** decides how far back and how strongly a feeling teaches. In settings and logs they are called `danger`, `turn` and `mood`. |
| **Pain, pleasure** | Pain is danger growing, or a hurt. Pleasure is danger or a hurt easing off. |
| **Flinch** | The push away from danger that the fear and turning brains give the cat. |
| **Instinct** | What a newborn's fear and turning brains already know, learned in earlier cats' lives. |
| **Modular** | Built of several brains that feed each other, instead of a single one. |

## The senses and the body

| Word | Meaning |
|---|---|
| **Receptor** | One of the 16 directions an eye tells apart. |
| **Cone** | A cell of a receptor that answers to one colour and to narrow or wide things: 3 colours × 2 widths = 6 for each receptor. |
| **Third eye** | A much simpler eye that feeds only the fear brain: how much of each colour there is in each of 8 directions. |
| **Whiskers** | 8 feelers that notice a wall within 3 units, and whether the last move that way was blocked. |
| **Satiety** | How full the cat is. Each catch adds 1, and it drains away over about 20 seconds. |
| **Pace** | How fast the cat goes, from 0.25 to 2. The scripted cats always go at 1. |
| **Legs reversed, a quarter turn** | A test: from some moment on, every move goes the opposite way, or 90° off. What the cat knew is now wrong. |

## Time

| Word | Meaning |
|---|---|
| **Bar** | One decision: senses in, energy moves, one move out. Much of the text simply says "move". |
| **Tick** | One step of the world. In the live game there are 50 a second, and usually one bar to each. |
| **Beat** | A tenth of a second. The feeling brains work once a beat, however many bars there are in it. |
| **Lockstep** | The world waits for the brain, so a run can be repeated exactly. Otherwise the world goes on in **real time**, and a slow brain misses the moment. |
| **Time stretch** | How many bars the brain now gets in the time it once had one. It is 5 in the live game and 1 at 10 bars a second. |
| **Epoch** | 2,000 bars. Only used in reports. |

## Measuring

| Word | Meaning |
|---|---|
| **Catches, bites, hits** | Mice caught, times the dog bit, moves that ran into a wall. Mostly per 1,000 moves. |
| **Away** | Of the moves with a dog near (within 20 units), the share that took the cat further from it. 50% is chance. |
| **Won back** | After a change: the cat's catches once it has settled, as a share of what it caught before. |
| **Aim, alignment** | In older notes only: how directly the cat heads for a mouse it sees. No longer measured (2027-01-02): a cat that heads for where the mouse will be catches more and scores less. |
| **Seed** | The number that decides everything random about a cat and its world. A new seed is a new cat. Cats differ a great deal, so one cat proves nothing. |
| **Arm** | One version of the brain in an experiment. |
| **Pair** | The same seed in two arms. The differences within pairs are compared, which takes out much of the luck. |
| **±, or [low, high]** | The range the true value probably lies in (a 95% confidence interval). If it includes 0, there may be no difference at all. |
| **A sign** | The result of a short test. It points somewhere and proves nothing. |
| **The two fundamental experiments** | Worlds that get harder step by step, and worlds that change in the middle of a life. They decide whether a change to the brain is good ([FUNDAMENTAL_EXPERIMENTS](FUNDAMENTAL_EXPERIMENTS.md)). |
| **Bench** | Trying a rule on made-up input, with no cat and no world. It takes seconds. |
| **Spontaneity** | How often the cat leaves its usual way by itself. Too little and it can't find anything new. |
| **Golden digest** | The fingerprint of a brain after a fixed recorded life. If it is unchanged, the change didn't alter the brain. |
| **Sense tape** | A recording of everything a cat sensed, which another brain can live through. |
| **Ablation** | Switching a part off to see what it was good for. |
| **Floored, saturated** | Stuck at the minimum, or at the maximum. |

## Tags and numbers in the notes

| You see | It means |
|---|---|
| **Derived, Verified, Consistent, Conjecture** | How sure a claim in [THEORY](THEORY.md) is: it follows from the rules; a measurement agrees; nothing contradicts it; a guess. |
| **P1, BA3, F-P10 …** | A prediction, written down before the test it is about. |
| **A.1, G.4, S.13 …** | A task in a plan. |
| **F1 to F22** | Faults found when the project was revived ([REVIVAL_PLAN §3](../plans/completed/REVIVAL_PLAN.md)). |
| **§** | A section of a document. |
| **×0.5, ×2** | Half as strong, twice as strong. |

*A word missing, or unclear? Add it here, in the same plain style, whenever a note needs one that a newcomer wouldn't know.*
