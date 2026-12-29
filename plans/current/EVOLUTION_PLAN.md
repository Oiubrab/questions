# Plan: evolution. Cats that die, and kittens born with instincts
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"): the whole batch, a whole search included. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-29): rewritten, not started.** The first version (2026-11-07: `git show 0e2d69d:plans/current/EVOLUTION_PLAN.md`) searched for better settings and scored catches. This one lets cats die, and passes on what a cat is born knowing. The old search for settings is Stage D here. It starts once the `pain` plan is merged, because it builds on that plan's parts (§1.3). The predictions in §6 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§10). Decisions in §8 belong to the user.
>
> **Read §1.0 first: later on 2026-12-29 the `pain` plan was finished after all, and it changes what this plan starts from.** Where §1.1 to §7 disagree with §1.0, §1.0 holds. They are brought in line when the plan is started (A.0), because what should be inherited is a decision for the user (§8, 0).

## 0. Goal

Cats live, die, and have kittens. The kittens of those that lived longest are born with their parent's instincts, slightly changed. Over the generations the cats are born knowing how to stay alive, and learn the rest in their own lives.

The user:

> "Animals are born with instincts. And currently our animal is not born with any instincts. We're just setting up some very basic reward systems and hoping it figures it out." (2026-12-28)

> "The cat should probably die, and that'll set up the evolution … plan. Because if we set that up now, then that will kind of lead into the evolution … plan, and that might actually get us somewhere." (2026-12-29)

> "It's way more important to survive than it is to eat. Survival is immediate. Food is a non-immediate necessity." (2026-12-29)

> "It might be … useful to apply an evolutionary process … we set off a bunch of different models … then spawn a bunch of that to test … this would mirror nature more closely." (2026-11-07)

Done when:
1. **Evolved kittens live longer than unevolved ones:** at least half as long again, on worlds no ancestor ever met.
2. **They do it by running from the dog** (0.5 or more, where 1 is straight away; the best taught cat reached 0.24), not by hiding or standing still.
3. **They still hunt:** with no dog near they catch at least nine tenths of what an unevolved cat does.
4. **Nobody told them:** no line of code says what a dog is, where it is, or that it is dangerous.
5. **We know whether it was selection:** the same machinery with parents picked at random gains clearly less.

## 1. What is already known

### 1.0 What the finished `pain` plan changes (2026-12-29)
Today's cat already runs from dogs (0.37 to 0.45 among 4 of them, where 1 is straight away) and is already born with instincts. Three small brains do it, on by default: a **fear brain** that looks round one way after another and learns from hurts how dangerous each is, a **turning brain** that learns which way to go from danger, and a **feeling brain** that teaches the big one.
- **What can be inherited is there:** `--born-with FILE` gives a newborn these three brains. Every run saves its own with its weights, and `q/instincts/fear` is today's inheritance: what one brain learned in 8 recorded lives.
- **It is a better thing to inherit than the 216 numbers of §2.2.** Its routes are the same for all 8 directions, which is the "one rule, turned round" that §6 names as the first thing to try. A.2 and most of A.3 are done with it, and so is C.4 but for the choice on the start panel; C.3 too, since it feels the whiskers.
- **`--feeling-brain`, on which §1.3 and §2.2 build, is superseded** and stays only as a test flag.
- **The marks move.** An evolved kitten has to beat a cat born with `q/instincts/fear`, and one with `--born-with none`. Goal 2's 0.5 is still ahead; EV3's 0.24 is behind.
- **§1.1 is out of date** where it says that nothing taught makes the cat run: danger pushing the cat directly did.
- **A new question worth the plan:** kittens could inherit what their parent *learned*, or only what selection kept. Both can be run with the same machinery.
- `--pain none` (§5) isn't needed any more: with the feeling on, a bite has no rule of its own.

### 1.1 Nothing the cat is taught makes it run
Three things were tried in the `pain` plan (its §10), and each failed for a reason we know:
- **A bite as a lesson:** too rare, and only about a fifth of the blame lands on what saw green, let alone the dog.
- **The big brain with a good teacher:** energy can't get from "dog in the east" to "go west" in a brain that wide (THEORY.md §13.2), so there is no route to strengthen.
- **The small feeling brain:** it has the routes, but lessons, a teacher's too, take it no further than 0.4 in the bench. What it sees would allow 0.8. Each thing it sees settles on one favourite way, walls and mice too, which say nothing about the dog.

### 1.2 Why selection may do better
- **It judges the whole cat, not one pull.** A lesson asks of each pull "did you agree?" and ends with a favourite way for everything. A life asks only "did all of it together keep you alive?", so being silent about walls is rewarded as soon as it helps.
- **It is small enough.** The small brain tells apart 24 things (3 colours × 8 directions) and can answer each with 8 ways or silence: 216 numbers.
- **The room is there.** In the 4-dog world a cat led by the teacher was bitten 9 times in 1,000 moves, one left alone 47 to 59 times.

### 1.3 What exists already
- **Death:** `--bites-to-die N`; `run.json` has `died` and `ticks`.
- **The small feeling brain:** `--feeling-brain on`, with exits that lead nowhere (`--feeling-quiet`). Its eye reports what is more than usual, of every colour and all round.
- **The measures:** bites, catches, walls (`pain_report.q`), and `dogWay` in `world_ticks.csv`, from which running away is worked out.
- **The perfect parent to compare with:** `--teacher instincts`.

### 1.4 What it costs, measured 2026-12-29
Whole lives with 6 walls, 3 mice and 4 dogs, until the tenth bite:

| Big brain | Lives at once | Time | A life | Length of life, moves |
|---|--:|--:|--:|--:|
| 5 rows, no graphics card | 16 | 4.3 s | 0.3 s | 211 ± 39 (spread between cats) |
| today's, 100 rows, on the card | 8 | 11.7 s | 1.5 s | 204 ± 69 |

So 16 families of 4 cats are about 17 seconds a generation, and **15 generations fit into 5 minutes** with the 5-row brain. Longer lives cost more, so a search slows down as it succeeds.

## 2. How it works

### 2.1 A life, and how it ends
- **Bitten too often:** 10 bites (`--bites-to-die`).
- **Starved:** no meal for too long; new, first guess 300 moves (an ordinary cat eats about every 30).
- **Old age:** a limit, so that a good cat doesn't stop the search; first guess 2,000 moves.

**How long it lived is the only score.** No weighing of catches against bites: a cat that hides starves, one that hunts beside the dog is bitten to death, and the balance is found rather than chosen. This is the user's "survival is immediate, food is a non-immediate necessity" as a rule of the world.

### 2.2 What is inherited
**Inherited, the instincts:** the small brain at birth. For each of the 24 things it can see: what share goes which of the 8 ways, and what share is silent. Later also how loud it is, and what its whiskers tell it (Stage C).

**Not inherited:** the big brain. Every kitten starts with a newborn one and learns to hunt in its own life. When brains were handed on after training (2026-11), fresh ones beat them by 28 to 42% on new layouts.

**No told danger.** In the `pain` plan the small brain spoke only when the world said something dangerous was near. That was a test setting, and here it goes: the small brain always has its say, and has to be born silent about what doesn't matter.

### 2.3 A generation
1. 16 families, each with one set of instincts. The first are all neutral (every way equally likely), each slightly changed.
2. 4 kittens of each live and die, all families in the same 4 worlds, so that they are compared on the same luck.
3. The 4 families that lived longest stay and are tested again next time; a lucky one doesn't stay long.
4. They have 12 new families: two parents mixed thing by thing (everything about "green in the east" from one of them), then small random changes.
5. New worlds every generation.

Every number is a setting. The search has a random stream of its own, so it can be repeated exactly.

### 2.4 Staying honest
- **A control without selection:** the same, with parents drawn at random. It shows how much "progress" is luck.
- **A score isn't proof.** The best of many always looks better than it is. What counts is the winner on worlds nobody has lived in.
- **Look at how they live,** not only how long: running away, still, walls, catches with no dog near.

## 3. Rules this has to keep

- **Sorting things into kinds is left to the brain** (CLAUDE.md). An instinct against green would come from selection, not from our code, so the rule holds. But it would be tied to the dog being green: decision 3.
- **Usage alone goes on strengthening routes,** energy is conserved, and what a cat learns in its life stays its own.
- **The base senses stay** as they are.
- **The living rewards** (meals, walls) stay for now. If instincts do their work, fewer of them are needed: that is the `training-wheels` plan's question.

## 4. Order of work, and why

1. **A, a life that can be inherited.** Starving, instincts that can be written down and given at birth, the marks to compare with.
2. **B, a first search,** 5 minutes. Then look, change something, again.
3. **C, more to inherit,** if B works: whiskers, loudness, learning on top of instinct.
4. **D, the settings,** the first version's idea: brain sizes, learning rates, how fast routes fade. Later, because one-at-a-time sweeps found mostly plateaus.
5. **E, the verdict.**

## 5. How it is tested

- **Search world:** 6 walls, 3 mice, 4 dogs (`b6m3d4`), 5-row big brain, lockstep at 10 moves a second, and `--pain none`: today's lesson from a bite does harm (`pain` plan §10, 2026-12-29: about half the catches). Its seeds: from 10,001 on, never used elsewhere.
- **Check:** the winner against unevolved kittens and against cats without a small brain, 16 fresh pairs (741–756), in the search world and in worlds never searched in: one dog, no walls, no dog at all.
- **Then with today's 100-row brain:** do instincts found with the small one carry over?
- **Both fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)), cut to 5 minutes, changing conditions first. Instincts are fixed at birth, so a world that changes is their hardest test.

## 6. Predictions (2026-12-29, before any run)

| | Prediction | Wrong if |
|---|---|---|
| EV1 | One 5-minute search makes lives in the search world at least a quarter longer than unevolved ones, on fresh seeds | the interval includes no gain |
| EV2 | Parents drawn at random gain less than half of that | as much |
| EV3 | The evolved cat runs from the dog at 0.4 or more | under 0.24, the taught cat's |
| EV4 | It becomes silent about walls and mice: most of blue and red leaves without a pull | it doesn't, and it lives longer all the same |
| EV5 | Instincts carry over to the 100-row brain: at least half of the gain | less |
| EV6 | Letting the small brain go on learning during life makes it worse, for §1.1's reason | better |
| EV7 | Where the dog leaves for good halfway through, the evolved cat hunts as well as an unevolved one | clearly worse |

I'm least sure of EV1: 64 lives a generation are few for 216 numbers. If it fails, the first thing to try is fewer numbers: one rule for all 8 directions, turned round, which makes 27.

## 7. Tasks

**Stage A: a life that can be inherited**
- [ ] **A.0** Merge `main` (with `pain` in it).
- [ ] **A.1 Starving and old age,** `--starve-after` and the run's length, with the cause of death in `run.json`. *Accept:* tests for each; off, the default byte for byte; a replay dies at the same move.
- [ ] **A.2 The small brain without told danger:** its own flag, its pull always counted. *Accept:* the world's `gap` isn't read; energy conserved.
- [ ] **A.3 Instincts on paper:** a file of 24 × 9 shares, and a small brain built from it at birth (`--born-with FILE`). *Accept:* what leaves a newborn matches the file within 0.05 for each share; saving a grown one and loading it gives the same brain.
- [ ] **A.4 The marks:** how long four kinds of cat live in the search world: neutral instincts, no small brain, the teacher all life long, and instincts written by hand (straight away from green, silent about the rest; a test mark, never a default). One batch, about a minute. *Accept:* the four numbers and their spread in §10. **If the hand-written one doesn't live clearly longer, stop and show the user:** then this brain can't be saved by instincts of this form.

**Stage B: the first search**
- [ ] **B.1 The search:** `q/programs/evo/evolve.q` for families, mixing and changes, a zsh script for the lives. *Accept:* the same seed gives the same search; a life that fails is reported and never counted as a short one; every number a flag; an interrupted search goes on.
- [ ] **B.2 One search of 5 minutes.** *Accept:* length of life by generation, and the winner's instincts drawn as a picture: 24 things, which way each pushes.
- [ ] **B.3 The control without selection,** 5 minutes. *Accept:* EV2 scored.
- [ ] **B.4 The winner on fresh worlds.** *Accept:* EV1, EV3, EV4 scored. Show the user, with a replay to watch.

**Stage C: more to inherit**
- [ ] **C.1** In today's 100-row brain. *Accept:* EV5 scored.
- [ ] **C.2** Does learning on top of instinct help? *Accept:* EV6 scored.
- [ ] **C.3** Whiskers as 8 more things it feels, so that a fleeing cat can be born knowing what to do at a wall. *Accept:* moves into walls with a dog near, before and after.
- [ ] **C.4** In the game: the start panel offers "born with instincts", the brain view draws the small brain. *Accept:* Godot tests; the user watches one.

**Stage D: the settings**
- [ ] **D.1** The same search over a handful of existing flags (`--hebb`, `--reward-scale`, `--decay-mult`, `--central-rows`, `--feeling-pull`), alone and together with the instincts. *Accept:* which moved and which stayed, over 3 searches from different starts.

**Stage E: the verdict**
- [ ] **E.1 Both fundamental experiments.** *Accept:* changing conditions reported first; EV7 and all others scored; goals 1 to 5 each marked.
- [ ] **E.2 Write it up;** the default follows decision 5.

## 8. Decisions for the user

0. **What is inherited, now that the cat has these brains (§1.0)?** The fear and turning brains' routes, slightly changed at each birth, in place of the 216 numbers; and from the parent as it was *born* or as it *died*? **Recommendation:** those routes; first as born (selection alone, as in nature), then as it died, to compare.

*Settled on 2026-12-29:* death decides who has kittens; the small brain is inherited; the big brain starts fresh.

1. **Can a cat starve?** Without it, a cat that hides from everything lives longest. **Recommendation:** yes, slowly: ten times an ordinary gap between meals.
2. **Do bites heal?** So that one bite a day isn't the same as ten in a row. **Recommendation:** not at first; one rule less to explain a result by.
3. **Does the dog always have its colour?** If it does, "run from green" is the easiest instinct and useless against a red dog. If colours change from life to life, only something more general can evolve, such as "run from what grows", and it will be harder to find. **Recommendation:** its own colour first, to see whether evolution works at all; then changing colours.
4. **How long may a search run?** 5 minutes are about 15 generations. **Recommendation:** stay within that until B.4 shows a gain; then ask for one longer search, with its time.
5. **When does it become the default?** **Recommendation:** when goals 1 to 3 hold with today's brain. "Born with nothing" stays a choice, as the honest comparison for learning.

## 9. Risks and overlaps

- **Luck passes for progress.** §2.4.
- **Too few lives for so many numbers.** §6, last paragraph.
- **Instincts too stiff.** A cat born to run may never learn when it needn't. Goal 3 and EV7 watch for it.
- **A trick of the world instead of an instinct,** such as living in a corner that dogs can't reach. Watch the winner; the check in other worlds shows it too.
- **`pain`** (completed 2026-12-29): §1.0.
- **`training-wheels`:** a nursery with lessons, and a brain saved after it. That passes on what one cat learned; this passes on only what selection kept. The two can be joined later.
- **`relearn`:** a big brain whose energy can reach every direction would make the small one's special position less needed.
- **`parameters`:** Stage D gets wider once every value has a name.
- **`offload`:** more computing power means more lives.

## 10. Progress log

- **2026-11-07.** First version, at the user's request: a search over settings, scored by catches. Never started.
- **2026-12-29.** Rewritten at the user's request around death and inherited instincts. Kept from the first version: fresh big brains, shared seeds, re-tested winners, the control without selection, and the settings as Stage D. Dropped: fitness from catches in three worlds, 20,000-move runs in nine worlds, and searches of several hours, which predate the 5-minute limit. §1.4 was measured on 24 lives; nothing else has been run.
- **2026-12-29, later.** The `pain` plan was reopened and finished: §1.0 and decision 0 added. Nothing was run.
