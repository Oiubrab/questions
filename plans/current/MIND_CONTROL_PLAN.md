# Plan: mind control (steering the brain when a person takes the cat)
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-26): in progress** (branch `mind-control`). A held key steers the brain and the brain learns from it (S.1 to S.4); the scripted teacher works (S.6); the first teaching runs are under way (S.7). The user's decisions are at the top of §8. §2 comes from reading the code and from calculations on brains already saved; the predictions in §6 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§10). Decisions in §8 belong to the user.

## 0. Goal

Today, taking the cat unplugs the brain: the arrow keys move the body, and the brain is paused or watches without learning. The user (2026-12-26) wants the key to act *through* the brain:

> "when I push a key on the keypad, like a direction, there's some algorithm that works out the optimal direction for data to travel within the brain in order to get from whatever input has been seen to whatever output is necessary in order to trigger the cat to move in the direction of the keyboard arrow that I pressed. And then … transport the input into that particular output and then … increase and decrease the weights as if the data moved through that brain the way that it would have to get to that point."

Done when:
1. **A held key steers the brain's own energy** from what the cat senses to the output for that direction, and that output moves the cat.
2. **The brain learns from the move** as if it had made it itself.
3. **We know whether it helps:** a cat that was driven for a while, then left alone, is compared with one that never was.
4. **With nobody driving, the brain is unchanged**, byte for byte.

For the north star: a wrong guess teaches the cat only that one direction was wrong. A person can show it the right one, including what to do at walls and corners, where it is weakest.

## 1. The idea in one picture

```
 the cat sees the mouse to the NE           the person holds S
            │                                      │
            ▼                                      ▼
   energy enters the sight brain     which output moves the cat S?
            │                                      │
            └──► at every step, the energy takes a route that leads to that output
                 (sight brain → central brain → output S)
                              │
                              ▼
        the cat moves S, and the synapses on that route are used,
        strengthened and weakened by the brain's ordinary rules
```

## 2. What is already known

**From the code:**
1. **The brain learns from the routes its energy used** (`su`, and the history of the last 100 bars). If the energy really travels the steered route, those records fill themselves in and every existing rule works: the per-use strengthening, the reward for direction, the pain from walls, the boost after a catch. No new learning rule is needed.
2. **While a person drives, the world sends the brain no `ate`, `bitten` or `judged`,** because the moves weren't the brain's. Once the move comes out of the brain, they are its moves and the messages apply again.
3. **Several senses vote.** Sight, touch and the reward brain each send energy, and the fullest output wins. All of it has to be steered, or a stray vote can win.
4. **Energy must be conserved** (a hard rule here), so it can't jump from input to output. It is steered one step at a time along real synapses.

**From calculations** (2026-12-26; every pair of the 8 sight inputs and 8 outputs; one unit alone in the brain; 4 untrained brains, and the 32 brains trained in the open field and in pillars on 2026-12-24, before the reward brain's fix):

| | Untrained | Trained |
|---|---|---|
| Steps the shortest route needs, of the 12 in a bar | 5 to 6 | 5 to 6 |
| Chance that energy reaches a given output by itself: typical (median) pair | 7% | 0.01% to 0.05% |
| The same, least likely pair | 0.2% | under 0.00001% |
| Share of that chance held by the single likeliest route | 0.7% | 11 to 12% |

5. **There is always a route, with time to spare.** Energy from the reward brain, which enters at the central brain's right edge, can also always get there.
6. **A trained brain has to be pushed.** When the key disagrees with what it has learned, the energy goes down routes it would almost never take. Those synapses start near the floor, so one lesson won't change its mind.
7. **"The" route is one of many.** The likeliest is well ahead in a trained brain and barely stands out in an untrained one (decision 1).
8. **Finding the routes took about 10 ms a move** in a first, unoptimised version. A move has 20 ms at normal speed, and the brain's own thinking takes about 1 ms. It needs to be quicker (S.1).

## 3. Design

1. **The key becomes part of the senses.** `senses` gets one more field, `steer`: the direction held (0 to 7), or −1 for none. Older recordings lack it and mean −1. It goes on the sense tape, so a driven run replays exactly.
2. **Working out the route.** The brain turns the direction into an output slot through its wiring. Then it works backwards from that slot: for every cell, and every direction energy can have come from, how likely is it to reach the slot in the steps that are left? This uses the current weights, the same probabilities by which energy moves anyway. It is the brain model of THEORY.md, run in reverse.
3. **Steering.** At each step, each unit takes the route those numbers favour (decision 1). Full cells, directions, conservation and usage work as they do now. A unit that can't arrive in this bar moves as usual, but may not leave by another output.
4. **The move comes out of the brain,** in the ordinary `move` message. The cat goes one step a move, as it does now with the arrow keys, even if several units arrive together.
5. **Learning is the ordinary learning** (decision 2). Steered routes go into the history, so a catch also rewards the steps that led to it.
6. **No key held:** the cat stands still and the brain watches without learning, as now (decision 3).
7. **Nothing to steer:** if no energy arrives, the game moves the cat itself and nothing is learned. The run counts how often.
8. **On screen:** steered energy has its own colour in the brain view. Beside "you have the cat", the game shows **how likely the brain was to make that move itself**. Point 2 gives that number for free, and it lets a person watch a lesson sink in.
9. **Settings:** `--takeover steering` joins `watching` and `paused`, and becomes the default (decision 4). `--steer-route` and `--steer-lesson` hold decisions 1 and 2. All are on the start panel.
10. **A stand-in for the person.** Learning varies too much between seeds to be judged from one person playing. `--teacher` lets one of the game's scripted cats press the keys, with `--teach-from-s` and `--teach-for-s` for when and how long. This makes paired tests over many seeds possible.

## 4. What it can't do

- **It can't teach memory.** The brain empties within about a bar. When the cat senses nothing, there is nothing to link the person's move to, so driving it to a hidden mouse can only teach a habit ("when you see nothing, go left").
- **The person sees more than the cat.** The screen shows the whole field, walls and all. A move made for a reason the cat can't sense is noise to it. The best lessons use only what the cat sees and feels.
- **It may teach little in the open field,** where the direction reward already says which moves are right. I expect the gain near walls.

## 5. How it is tested

**Teachers** (the scripted cats in `policies.gd`):
- **reactive:** uses only what the cat can see. In the old measurements it beat the brain in 8 of 9 worlds, so it has something to teach.
- **planner:** knows the shortest way round the walls, which the cat can't sense.
- **random:** the control. If it helps as much as the others, the content of the lessons doesn't matter.

| Arm | Bars 1 to 2,000 | Bars 2,001 to 10,000 |
|---|---|---|
| alone | the brain | the brain |
| reactive | taught | the brain |
| planner | taught | the brain |
| random | taught | the brain |
| reactive, other route rule (decision 1) | taught | the brain |
| reactive, other lesson rule (decision 2) | taught | the brain |

- **Late lessons:** two more arms train alone for 10,000 bars. Then one is taught by *reactive* for 2,000 bars while the other carries on alone, and both run alone for 3,000 more.
- **Worlds:** open field, pillars, rooms.
- **Setting:** `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps`, the grain of the earlier results.
- **Seeds:** 601–616, unused so far, paired. Surprises are confirmed on 617–632.
- **Measures, always with the brain on its own:** catches and aim in the 1,000 bars after the lesson and in the last 2,000; aim on the moves after hitting a wall; how evenly it chooses directions when it senses nothing (blind habits); spontaneity; re-learning.

## 6. Predictions (2026-12-26, before any run)

1. **A head start in the open:** taught by *reactive*, aim over bars 2,001–3,000 is at least 0.05 above *alone* (interval excluding 0).
2. **It fades in the open:** over the last 2,000 bars, aim is within 0.03 of *alone*.
3. **It lasts at walls:** taught by *reactive*, catches over the last 2,000 bars are higher than *alone* in pillars and in rooms (intervals excluding 0). I'm less sure of this one.
4. ***Random* doesn't help** in any world.
5. ***Planner* is no better than *reactive*** once the cat is on its own.
6. **No memory appears:** aim on the first five moves after the mouse disappears is within 0.05 of *alone* in every arm.
7. **Following only the likeliest route** learns faster than drawing among routes, and leaves less spontaneity.

**Adapted to today's brain (2026-12-26, before any run of these).** §5 was written for the brain before the two eyes. The runs now use the fundamental experiments' setting (`--lockstep --tick-rate 10`), the open field and 6 walls, a lesson of 2,000 moves and then 2,000 alone, seeds 601–616 (`scripts/experiments/teaching_experiment.sh`). The *bare* arms, with the built-in lesson for direction off for the whole life, are the game's case: the teacher takes that lesson's place. Predictions:

- **T1.** *Bare*, open field: taught by *reactive*, the cat catches more alone than its untaught twin (interval excluding 0).
- **T2.** *Bare*: *random* doesn't help, so it is what is taught that counts.
- **T3.** With the built-in lessons on, *reactive* makes no clear difference in the open: they already teach direction.
- **T4.** With 6 walls, *reactive* helps the *bare* cat less than in the open.
- **T5.** *Planner* is no better than *reactive*.

## 7. Tasks

**Stage A: the brain can be steered**
- [ ] **S.1 Find the routes** (§3 point 2): a new module, `q/modules/brain/steer.q`, for the modular brain at any central depth and the single brain. *Accept:* on small brains it agrees with listing every route; on trained brains it agrees with letting energy run freely many times; under 5 ms a move at today's size, with the time at 9 central rows recorded.
- [ ] **S.2 Steer the energy** (§3 point 3). If `.brain.stepNeuron` changes, the lab copy `.sub.step` changes with it. *Accept:* golden digests unchanged when nobody steers; energy conserved; for every sight input and direction, on untrained and trained brains, the output asked for wins in at least 99% of bars, and every miss is explained.
- [ ] **S.3 The message** (§3 points 1 and 4 to 7): `steer` in `.wire`, on the tape, and in `BRAIN_WORLD_INTERFACE.md`; events for steered moves; keys pressed and released mid-bar. *Accept:* old tapes give the same brain as before; a driven run replays from its tape to the same weights; a good steered move strengthens exactly the routes it used, a bad one weakens them, and a catch reaches back over them.

**Stage B: the game**
- [ ] **S.4 Take-over by steering** (§3 points 4, 6, 7 and 9). *Accept:* Godot tests that a held key moves the cat only that way, that the weights change while it is held and stay put when it isn't, that `watching` and `paused` behave as before, and that handing back works. In real time at normal speed, the cat answers a key within 2 ticks (40 ms).
- [ ] **S.5 On screen** (§3 point 8). *Accept:* the energy drawn is the energy sent; the user takes the cat on a live run and judges whether it is clear and feels right.
- [x] (2026-12-26) **S.6 The stand-in teacher** (§3 point 10). *Accept:* the same seed gives the same lesson; the logs mark every taught move; the test world and flags are covered by tests.

**Stage C: does it help?**
- [ ] **S.7 The runs** of §5, from a zsh script, `scripts/experiments/teaching_experiment.sh`, after a short smoke run that measures the cost. *Accept:* all runs complete; paired report; predictions scored.
- [ ] **S.8 A person teaches** (optional): the user drives a fresh cat for a few minutes, then watches it alone. An illustration, not evidence.
- [ ] **S.9 Write it down:** `researchNotes/TEACHING.md`; then README, CLAUDE.md, BAR_STRUCTURE.md, PROJECT_STRUCTURE.md and the revival plan's §2 (design intent). *Accept:* every number traces to a run in `results/`.

## 8. Decisions for the user

**Decided by the user, 2026-12-26:** (1) the likeliest route. (2) Neither option as written: **the person is the teacher.** While they drive, the built-in lessons for direction, pace and letting go are off; use, meals, walls and bites teach (`--steer-lesson person`; `rules` is option (a), kept as an arm). **Pace:** keys 1 to 9, slowest to fastest. **Telemetry:** an opt-in upload, in a plan of its own after this one. Followed as recommended, and still open to change: (3) the cat stands still with no key held, (4) steering is the default. (6) no longer applies: `credit-trace` is done. **Open: (5),** closing `imitation` into this plan.

1. **Which route does the energy take?** (a) The likeliest one: the way the brain would most probably have got there. (b) A draw among all routes that lead there, likelier ones more often. **Recommendation: (a).** It is closest to "the optimal direction", and repeated lessons land on the same synapses. (b) is nearer to how the brain moves energy by itself and may keep it more varied, so it is tested as an arm.
2. **What does the brain learn from a steered move?** (a) What it would from its own: every rule as it is, so a move away from a visible mouse is weakened even though you made it. (b) That you are always right: the steered route is strengthened whatever the direction reward says. **Recommendation: (a).** It is "as if the data moved through that brain", and adds no new rule. (b) matters for detours, so it is tested as an arm.
3. **When you have the cat but press nothing?** (a) It stands still, as now. (b) The brain drives on and your keys only nudge it. **Recommendation: (a)** first. (b) is a small addition later.
4. **Is steering the default way to take the cat?** **Recommendation: yes,** since it is your design. This replaces your decision D11 in the viewer plan, that a person's play never changes the weights. `watching` and `paused` stay for driving without teaching.
5. **What happens to the `imitation` plan?** It asks how a brain could learn from moves it didn't make, and which routes should get the credit. This plan answers both. **Recommendation:** close it into this one. Its other question, a cat that learns by *watching another cat*, would need a new plan if you want it.
6. **When?** `credit-trace` is marked as next and changes the same reward code. (a) Stages A and B now, and the runs of Stage C after `credit-trace`. (b) All of it now. (c) All of it after. **Recommendation: (a).** Steering doesn't depend on `credit-trace`, but the results would, so the runs would otherwise be done twice.

## 9. Risks

- **Blind habits.** The reward brain's energy is steered too, so when the cat senses nothing it may come to prefer the directions its driver used most. §5 measures this. If it is bad, that energy's routes are left out of the lesson.
- **A well-fed pupil.** The person's catches fill the cat's stomach, and the reward brain is rewarded for that. It then learns from success it didn't cause.
- **Overwriting.** A few minutes at 50 moves a second is thousands of lessons. A careless driver can spoil a trained cat, so the game should offer to save its weights when the cat is first taken (part of S.4).
- **Other plans.** `brain-sizes` changes the brains' shapes; S.1 reads them from the brain's settings rather than assuming 3×12. `credit-trace` will narrow rewards to the energy that moved the cat, which in a steered bar is nearly all of it.

## 10. Progress log

- **2026-12-26.** Written at the user's request. Read the brain's bar, the take-over code and the messages between game and brain. Calculated §2's table from 32 saved brains (`results/g3_open_godot_20261224`, `results/g3_pillars_godot_20261224`, seeds 81–96) and 4 untrained ones. No cat was run and no code was changed.
- **2026-12-26, later: built.** `main` merged in first. The routes are found in the C kernel (`routes()` in `q/kernel/think.c`; `q/modules/brain/steer.q` says which outputs a key asks for).
  - *S.1:* on 60 small brains every steered unit took the likeliest of all routes, listed one by one. A steered bar takes 5.9 ms against 3.6 ms, so about 2.3 ms for the routes (limit 5).
  - *S.2, acceptance not met as written:* steered energy never left by another output, but in the open field it arrived in time in 92.5% of bars (newborn) and 93 to 97% (4 trained brains), not 99%; with walls 100%. The cause is distance: 15 steps a bar for 44 central columns. With twice the steps 99.2% arrive. When none arrives the game makes the move and nothing is learned.
  - *S.3, S.4:* tested, except the time from key to move at normal speed.
  - *S.6:* `--teacher`, `--teach-from-s`, `--teach-for-s`. The same seed gives the same lesson and the same life after it, and the logs mark the taught moves `person`.
  - All tests pass, and the golden digests are unchanged with nobody steering.
- **2026-12-27: S.7, first runs** (`results/teach_main1`, 288 lives, seeds 601–616, none failed). Catches per 1,000 moves over the 2,000 moves alone after a lesson of 2,000; difference from the untaught twin with its 95% interval.

  | | Open field | 6 walls |
  |---|---|---|
  | built-in lessons on: untaught | 145.7 | 12.7 |
  | taught by *reactive* | 147.3 (−3.4 to +6.4) | 8.8 (−7.4 to −0.3) |
  | taught by *planner* | 153.2 (+1.0 to +13.9) | 9.3 (−6.9 to +0.1) |
  | taught by *random* | 136.8 (−14.5 to −3.5) | 7.8 (−7.8 to −2.0) |
  | *bare* (direction lesson off): untaught | 21.7 | 0.3 |
  | *bare*, taught by *reactive* | 89.9 (+63.0 to +73.0) | 0.7 (+0.0 to +0.8) |
  | *bare*, taught by *planner* | 91.9 (+64.3 to +76.3) | 1.1 (+0.4 to +1.1) |
  | *bare*, taught by *random* | 43.8 (+15.4 to +28.9) | 0.7 (+0.1 to +0.6) |

  - *T1 held:* a taught *bare* cat catches about four times as many as its twin, and it doesn't fade within 2,000 moves (91.9, 89.5, 88.4, 89.8 by quarter).
  - *T2 failed:* *random* helps too (it doubles the catches), so part of the gain is having been driven at all; good teaching gives about twice that again.
  - *T3 held:* no clear difference in catches with the built-in lessons on. *T4 held,* more strongly than expected: with 6 walls no teacher makes a *bare* cat hunt, though the teachers caught 50 to 100 per 1,000 themselves; and with the built-in lessons on, teaching sets the cat back.
  - *T5 held* in the *bare* arms, by eye (the two teachers weren't compared pair by pair).
  - Not done: confirmation on seeds 617–632, late lessons, and the two fundamental experiments.
- **2026-12-27: why lessons don't take among walls** (the user asked: "walls shouldn't matter. It should work no matter what"). 6 walls, *bare* unless said, teacher *reactive*, 8 cats (601–608), catches per 1,000 moves alone. Small samples: for finding the cause, not for claims about size.
  - **Too much in sight, as the user guessed.** With the mouse in view 3.0 units of what it senses are mouse and 25.3 are wall (11%; one cat). Walls hidden from the eyes: 0.6 → 45.5. Whiskers off: 0.8. A good hunter from the open field, frozen and put among walls: 0.2, and 35.3 with the walls hidden.
  - **A fault in the steering:** it shut the outputs that let energy go, so everything in sight was taught to pull the way of the key.
  - **Not forgetting:** frozen as the lesson ends it is as bad (1.4), and 32 to 35 with the walls hidden. The mouse is learned, ignoring the walls isn't.
  - **Two repairs tried** (`results/teach_fix/prototype.patch`, not adopted). *Follow:* what is seen within 45° of the key is followed, the rest let go (`--steer-wide`). *Bare* 0.8 → 1.5; with the built-in lessons on 8.9 → 18.6 (untaught 12.7), to be confirmed on more cats; open field unchanged (92.9). *Mark:* the key moves the body and each pull is marked by whether it agrees with the key: *bare* 2.4, open 92.8.
  - **This brain learns slowly among walls from any teacher.** Its own built-in lesson for 2,000 moves, then frozen: 3.8. For 8,000: 21.6, between 2 and 35 from cat to cat. *Mark* for 8,000: 5.8, and only 2 of 8 cats above 10.
  - **Open:** why 8,000 moves of its own lesson teach more than 8,000 of a teacher's. A likely reason, not tested: a teacher seldom gets stuck, so the pupil never sees what to do when it is. Then lessons in turns (it tries, the person corrects) should beat one long lesson, and so might the open field first and walls after.
- **2026-12-27: does the shape of the walls matter?** (the user's question; `results/teach_walls`, 8 cats each, the committed steering, *bare*, taught by *reactive* for 2,000 moves; catches per 1,000 moves alone). Until now every seed had its own random layout, so cat and maze were mixed up.
  - No walls 90.6; **one block 2.6**; two 1.4; three 1.4; six 0.8; pillars 1.5; one long wall 0.9; rooms 0.4. Aim is about 0 with any wall at all. It is a cliff, not a slope: one wall in sight is enough, so the amount of wall in view can't be the whole cause.
  - With the built-in lessons, the same newborn in five layouts of six blocks: 7 to 24, 0 to 16, 2 to 20, 8 to 32 (4 cats). The layout matters a lot there, though luck in one life is part of that spread. Compare arms on the same layouts, and use several layouts a cat.
- **2026-12-27, the user on the game:** "we just need to build the system and then they can figure it out": players may find ways of training that tell mouse, wall and dog apart. So the game needs worlds in which some way of teaching can work, and the telemetry to see which did.
- **2026-12-27: a clean-up of all the code** (the user's request; not part of this plan's tasks). Bugs fixed: weights below the floor after a bite, a brain stopped by a very late catch, `--punish-calls legacy` in short runs, `world_report.q`'s share of moves, `catchTimeMed`, `decode.q`, `school.q`; tools of earlier brains removed (PROJECT_STRUCTURE.md, "What isn't here"). The digests of recordings with a dog changed, by the floor after a bite alone (checked). Any earlier result with a dog, and any moveRate from `world_report.q` for a cat with a speed brain in the open field, predates these fixes; a short form of both fundamental experiments on the fixed code is in FUNDAMENTAL_EXPERIMENTS.md §8.
  - *One explanation for the walls ruled out:* lessons for opposite directions don't cancel in the same routes. Among walls about 34% of the routes a bar credits belong to two directions or more (2 to 4% in the open), but only 0.2 to 0.3% to opposite ones (one untrained brain a tape, 100 and 200 moves).
