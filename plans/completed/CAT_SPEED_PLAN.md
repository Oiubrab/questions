# Plan: the cat chooses how fast it moves

> **Status (2026-12-26): closed at the user's request.** The speed brain (§2 A) is built and is the default. The comparison arms, the price on running and the runs of §5 were not done; what was done is in §10.

## 0. Goal

The user (2026-12-26):

> "Currently, I believe the cat can only choose which direction it moves. We need a system that interprets output that can decide how fast the cat moves. I don't know whether that's another brain sitting off the output somewhere of the central brain. Or is it just having two output vectors sitting off the edge of the central brain, or is it just the one output vector, but we just interpret some of the cells of the output as controlling speed?"

Done when:
1. **The brain sets the cat's speed,** through energy and routes that learn, as it sets the direction.
2. **The speed fits the moment:** it differs with what the cat senses, and a cat whose speeds are shuffled in time does worse.
3. **We know which of the three ways is best,** judged by the two fundamental experiments, on catches and on strategy.

In this plan **pace** means how fast the cat chooses to go: 1 is today's usual speed, 2 today's fastest. (`--speed` is already the game's clock, and `--cat-speed` is how many units a second pace 1 is.)

## 1. What happens today

**The cat has a pace already, by accident.** A move goes as far as the fullest output slot has units: 0, 1 or 2. Nobody designed it as a choice, and the cat doesn't use it as one:

| | Old steering (lowest slot wins ties) | New steering (average of all outputs; `credit-trace` C.0) |
|---|---|---|
| Lives measured | 16 cats, 20,000 bars, 7 levels | 8 cats, 8,000 bars, levels 0, 2 and 4 (a screen) |
| Moves at pace 1 | 93–99% at every level | 96%, 82%, 66% |
| Pace against distance to the mouse, level 0 | none: 99% pace 1, near or far | none: 95–97% |
| Level 2: moves stopped by a wall, pace 1 / pace 2 | 13% / 57% | 4% / 61% |

*(Second half of each life: `results/fe_ref/today` and `results/fe_c0screen2/averageIdle`.)*

**Pace 2 is a side effect.** It happens when two units leave by the same slot, which is mostly at walls: with the new steering the cat goes at pace 2 in 59% of the bars in which a whisker feels a wall. So it runs fastest where that is least use.

**Three things are missing,** and an output alone supplies only the first:

1. **A way to say it.** Energy is conserved and there is very little of it. In the open field with the new steering, 95% of bars have exactly one unit coming out. A unit that leaves by a "speed" cell can't also leave by a direction. *This decides between the three ideas (§2).*
2. **A reason to choose.** Going faster costs nothing today, and a mouse is caught if the cat's path passes within 2 units of it, so a fast cat can't overshoot. Except at walls, full speed is always right, and a brain that learned perfectly would learn a constant. At normal speed the cat already goes 50 units a second at pace 1; the mouse reaches 40 and the dog 30.
3. **Something to learn from.** The reward for a good move looks only at its direction. A right move at a crawl and one at a run earn the same.

## 2. Three ways to say it

| | How | One unit out of the central brain | Verdict |
|---|---|---|---|
| **A. A speed brain** (the user's first idea) | the energy that leaves the central brain goes on into a 3×12 brain, and where it leaves *that* brain is the pace | sets the direction as it passes, then the pace | **recommended** |
| **B. A second output vector** on another edge of the central brain | e.g. the left edge, top slow, bottom fast | sets one or the other | same trouble as C, further from the outputs |
| **C. Some output cells mean speed** (the user's third idea) | the four bottom cells that aren't outputs today: two on the left say slower, two on the right faster | sets one or the other | built as the comparison |
| **D. Every direction twice,** walk and run | 16 outputs | sets both | needs a wider brain (`brain-sizes`) and twice as much to learn; kept in reserve |

**Why A.** It is the way sight already feeds the central brain, so nothing new is needed in how energy moves. The unit isn't copied and none is taken from the direction:

```
 sight ─┐                        read as it passes            read as it leaves
 touch ─┴─► central brain ──► 8 slots = direction ──► speed brain ──► 8 slots = pace
                                                          ▲            slow … fast
                          what the body feels ────────────┘
```

It also keeps the lessons apart. A move in the wrong direction says nothing about its pace, so that punishment stops at the central brain.

**Why C is still built.** It is the smallest change, and it is the way for a brain in which direction and pace grow up together. To work at all with one unit it needs a rule: when no energy says which way, the cat carries on as it was going, and a pace holds until changed. `VISION_PLAN.md` V.D wants the same four cells as an outlet for energy that should do nothing; only one of the two can have them.

## 3. The speed brain

1. **What goes in from above:** everything that leaves the central brain, slot to column, in the same step.
2. **What the body feels:** two free cells of its top row, at most one unit each a move (decision 3). *(2026-12-26: the plan also had a cell for "mouse near" and one for "dog". Removed: the brain gets only what a sense could tell it, CLAUDE.md "What to do".)*

   | Cell | Lit when |
   |---|---|
   | hungry | satiety is in one of its two lowest cells |
   | wall | any whisker feels one |

   This energy can change the pace and never the direction.
3. **What comes out:** 8 slots, from slowest to fastest, evenly spaced. The pace is the **average of all units that came out**, the rule the user set for directions, so any pace in between is possible. An untrained brain comes out near pace 1.
4. **A bar in which nothing leaves it** keeps the last pace. Energy needs at least three more steps to get through, so a pace can come a bar late; at 50 moves a second that is 0.02 s. The bar stays at 12 steps, so the direction is untouched.
5. **Everything else is as in the other brains:** the same propagation, Hebb, decay, history and learning scales. It is stacked with sight, touch and central.

## 4. A reason, and a lesson

**Running burns food** (decision 2). The stomach leaks a little already; running adds a loss that grows with the square of the pace. Fast is then worth it when it gets a meal, and wasteful otherwise. It is a fact of the body, like hunger, and the brain is told nothing about it.

**What teaches a pace:**
- **A meal** strengthens the speed brain's routes along with all the others (`CREDIT_TRACE_PLAN.md` §2c), in proportion to what it was worth: the food it brought, less what the hunt burned.
- **Closing in,** if `credit-trace` builds that reward (its §2a). It counts the distance closed by a move, which depends on the pace as well as the direction, so it judges both. The food burned is taken off.
- **Hitting a wall** hurts in proportion to the pace.
- **The direction reward** leaves the speed brain alone.

**Settings,** each with a documented default (names provisional): `--pace amount|fixed|brain|cells` (`amount` is today's rule), `--pace-min`, `--pace-max`, `--run-cost` (0: none), `--pace-senses`, `--pace-shuffle` (the control).

## 5. How it is tested

**The two fundamental experiments decide** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)). About 30 minutes an arm on this machine.

| Arm | What |
|---|---|
| amount | the default brain when this plan starts, for reference |
| fixed | always pace 1 |
| brain | A |
| cells | C |
| shuffled | A, but each pace is drawn from the cat's own recent ones: just as fast on average, at the wrong moments |

All five live in the same world, with the same price on running.

**Measures:**
- catches, and the score between the random and the planning cat;
- food kept: meals less food burned, per 1,000 bars;
- aim, and moves into walls, so that a better pace isn't bought with a worse direction;
- pace by situation: mouse near or far, hidden or seen, wall, dog, hungry or full;
- how much of the pace the senses explain, in bits; and the strategy measures of `CREDIT_TRACE_PLAN.md` §0.

**The scripted cats go at pace 1,** so a faster brain could score above 1 without being cleverer. They get a pace too (S.1), and scores use the best of them.

**Seeds:** 801–816, paired; surprises are confirmed on 817–832. Setting: `--lockstep --tick-rate 10`.

## 6. Predictions (2026-12-26, before any run)

1. **Without a price, choosing is worthless in the open field:** no scripted rule for the pace beats the best constant pace by more than 5% there.
2. **With a price, it is worth something:** at some level a scripted rule keeps at least 10% more food than the best constant pace.
3. **Cells cost direction:** in the open field `cells` catches at least 10% fewer than `fixed`.
4. **The speed brain doesn't:** its aim in the open field is within 0.03 of `fixed`.
5. **It learns to slow at walls:** with walls, its pace is at least 10% lower when a whisker feels one, and fewer moves are stopped.
6. **Timing matters where there are walls:** `brain` keeps more food than `shuffled` at levels 1–3 (interval clear of 0), and not at level 0.
7. **No cure for the dog:** at levels 4–6 the score stays within 0.05 of `fixed`. What fails there is the aim.
8. **When walls come,** its pace changes more than an unchanged cat's drifts.

I'm least sure of 5 and 6: meals are rare and teach everything at once, so the pace may settle by habit before it settles by use.

## 7. Tasks

- [ ] **S.1 What could a pace be worth?** Before anything is built into the brain: scripted cats at constant paces from 0.5 to 2, and one with a simple rule (run when the mouse is seen and far, slow at walls and when nothing is seen), with and without a price, at every level. It also sets the default of `--run-cost`: the price at which the best constant pace is about 1. *Accept:* the curves, and predictions 1 and 2 scored. If the rule beats the best constant pace nowhere, stop and tell the user: the world gives no reason to choose.
- [ ] **S.2 A body with a pace.** The game takes a pace that isn't a whole number (`world.gd apply`, `sim.gd`, the `move` message, logs, replay), burns food for it, and reports what a move burned. *Accept:* `--pace amount --run-cost 0` leaves the golden digests and a whole recorded life unchanged, byte for byte; Godot tests for in-between paces, walls, catches on the way, and replay.
- [ ] **S.3 The speed brain** (§3), stacked as a fourth brain, with its own learning scales and place in the weights file. *Accept:* energy is conserved across all four; the direction of every move is the same as with `fixed` when learning is off; at most 1 ms more a move; the brain view shows it.
- [ ] **S.4 The lessons** (§4). *Accept:* tests that a costly meal teaches less than a cheap one, that a wall hurts more at a run, and that the direction reward leaves the speed brain's weights as they were.
- [ ] **S.5 The cells,** the shuffled control, and the measures of pace. *Accept:* conservation; shuffled paces have the same average as the unshuffled, within 1%.
- [ ] **S.6 The runs** of §5, from a zsh script, after a short smoke run. *Accept:* all complete; the fundamental experiments reported first; every prediction scored.
- [ ] **S.7 Settle it.** Write `researchNotes/CAT_SPEED.md`, bring the results to the user, and build what they choose into the default brain. Update the golden digests, the revival plan's design intent (§2), BAR_STRUCTURE.md, BRAIN_WORLD_INTERFACE.md, README and CLAUDE.md.

## 8. Decisions for the user

1. **Where does the pace come from?** (a) A speed brain after the central brain, with the output cells built as a comparison. (b) The speed brain alone. (c) Output cells alone. **Recommendation: (a).** The speed brain is the only one of your three that doesn't take energy from the direction, and the comparison shows whether that matters as much as I think.
2. **What does speed cost?** (a) Running burns food. (b) That, and a running cat startles the mouse sooner, so creeping up pays. (c) Nothing. **Recommendation: (a)** first. (b) invites stalking, a real strategy, and is a good next step; it also changes the mouse, and so every earlier comparison. With (c) the best the cat can learn is to run always.
3. **What does the speed brain feel for itself?** (a) The two cells of §3, stomach and whiskers. (b) Only what comes from the central brain. **Recommendation: (a).** By the time energy leaves the central brain, all it says is a direction, and pace has little to do with direction.
4. **Can it choose to stand still?** (a) No: the slowest is a creep, a quarter of pace 1. (b) Yes. **Recommendation: (a)** first. Every route gets stronger with use, so a cat that stops would strengthen stopping, and with no meals nothing would teach it otherwise. Waiting in ambush is worth having later.
5. **When?** (a) After `credit-trace`. (b) Before it. **Recommendation: (a).** It is rebuilding the steering, the reward for a meal, the reward for closing in and the sense of distance, and this plan uses all four. S.1 needs only the fundamental experiments.

## 9. Risks

- **A pace by habit.** Use alone strengthens a route, so a pace can lock in for no reason. The sign is cats that each settle on a different constant; `shuffled` then does as well as `brain`.
- **Always fast, or always slow.** The price decides which, and there may be only a narrow range in which choosing pays. S.1 finds it before the brain is touched.
- **A hungry cat.** Burning food lowers satiety, which is what the reward brain sees. It may change the reach and strength of rewards by itself; `fixed` pays the same price, so the comparison is fair.
- **Other plans touch the same place:** `levels` (more units in a cell make a longer step), `vision` V.D (the same four cells), `brain-sizes` (16 outputs), `mind-control` (a person's key sets a direction and will need a pace).

## 10. Results

**Built:** the speed brain (every output of the central brain enters it, with the whiskers and the stomach; pace 0.25 to 2), and a lesson for it: faster when a move went towards a mouse in sight, slower when it went away or into a wall. No price on running.

**S.1, scripted cats (16 seeds, 3,000 bars):** without a price the fastest steady pace is best at every level. With a price of 0.05 meals a bar at pace 1, a rule for the pace beat the best steady pace only with 6 walls and 1 mouse (+8.6 meals per 1,000 bars, 5.2 to 11.4) and 3 walls (+5.6, 1.3 to 9.6).

**Rough screen of the speed brain (4 seeds, 6,000 bars, second half; run while the code was still changing):** catches per 1,000 bars against pace 1: open field 144 and 86; 6 walls 16 and 12; 6 walls + 3 mice 14 and 12; + a dog 8 and 6. With 6 walls and 1 mouse its pace at a wall was 0.79, and 1.11 with a mouse in sight.

**Not done:** the two fundamental experiments, S.5, S.6, and a full run of both test suites on the final code. The q tests passed one by one before the last edits to the messages and the screen.

**Also changed here, beyond the plan:** the named mouse and dog input is removed and two eyes are the default, with their learning settings (the user's order); a pull is judged by the mouse in sight it points to best; every mouse in the cat's path is caught; `--sight`, one limit on sight for everything, off by default; old options removed (list in CLAUDE.md); two units leaving the reward brain by one output in different steps of a bar count as two; the screen draws the speed brain and what the eyes report.


## 11. Progress log

- **2026-12-26.** Written at the user's request, from the code and from lives already recorded (§1). No experiment was run and no code was changed. The user believed the cat could only choose its direction; the code does give each move a length of 0, 1 or 2, and §1 shows that it is all but constant and not a choice.
- **2026-12-26.** Built and closed at the user's request; see §10 for what was and wasn't done.
