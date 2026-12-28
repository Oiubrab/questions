# The two fundamental experiments
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). The sizes and times below are longer than that: cut a test to fit. A longer one only at the end of a plan, to gather data (rarely, and on the user's yes), or when the user says yes to that test.

**Every plan runs both, and every change to the brain is judged by them** (user, 2026-12-26). A plain catch rate in one fixed world is the wrong test to rely on. The user: "Those experiments will then show not just some simplistic, can the cat catch the mouse, but can the cat deal with complex environments, come up with strategies, and also change its strategy based on that changing environment. These are two fundamental … experiments that should be run for everything that we do here."

> **State (2026-12-26): defined, not built.** §4 lists what the game lacks. It is built as task C.13 of `CREDIT_TRACE_PLAN.md` (branch `credit-trace`). The numbers in the tables are starting values, to be settled when it is built. No results yet.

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

## 3. What to record

| Question | Measure |
|---|---|
| Does it cope? | Catches, time between meals, bites, moves into walls, by level |
| How well, for a world like this? | Where it lies between the random cat (0) and the planning cat (1) in the same world. More mice make catching easier for anyone, so raw catches can't be compared across levels |
| Does it find strategies? | The strategy measures of `CREDIT_TRACE_PLAN.md` §0: plan, settling, own ways, variety, activity in the brain; by level |
| How hard does a change hit it? | Catches just after the change against just before |
| How fast does it adapt? | Time until it does as well as cats raised in the new world |
| Did it change its strategy? | How far its habits moved across the change, against how far an unchanged cat's drift in the same time |
| Did it learn something general? | Whether it adapts faster than a new cat learns, and faster at a later change than at an earlier one |
| Does it remember? | How fast it is itself again when the old conditions return |

**How to run them:** at least 16 fresh paired seeds, the brain before the change beside the brain after it, and the scripted cats (random, reactive, planner) in the same worlds. The predictions are written before the runs. Show the catches and the strategy measures together. The planning cat pays no heed to dogs, so at levels 4 to 6 it is a mark for catching only, not for keeping clear of bites.

## 4. What has to be built

- **More than one dog.** `--distractor` is on or off.
- **Changes during a run.** Only random layouts being redrawn (`--layout-every`) and the cat's legs, eyes or goal being turned (`--relearn-schedule`) exist. A schedule of conditions is needed: from this moment, so many blocks, mice and dogs. The brain gets no message about it.
- **The same walls for every brain with the same seed,** so that arms are paired in the same worlds.
- **One driver and one report** that run both experiments for any set of brain flags, so that a plan names its arms and gets all of §3.
- **A reference:** both experiments on today's default brain, kept here, for every plan to compare with.

## 5. Results

(none yet)
