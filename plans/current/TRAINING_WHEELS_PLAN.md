# Plan: training wheels (teach the brain, then let it go)

> **Status (2026-12-26): planned, not started** (branch `training-wheels`). Nothing is built. The predictions in §6 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§10). Decisions in §8 belong to the user.

## 0. Goal

Two stages. A newborn brain learns with every hard-coded lesson on. When it can stand by itself, the lessons stop, the brain is saved, and from then on it lives on the one reward the project is about: being fed.

The user (2026-12-26):

> "it's basically like training wheels, right? We have a whole bunch of reward functions that push the cat very distinctly towards the goal, so that it can learn … And then it gets to the point where … there's some test that's running in the background that's like, all right, satisfied … And then it stops that process, saves that brain … and then you can load up that brain mapping without all of the kind of training wheel rewards, and just have the rewards that should be there in the spirit of this project. … this whole process should then end up being self-propelling after a certain point. … It's kind of like when a baby's born and … it's born with certain neurons connected that disappear after it stops becoming a baby."

And the end state (the same day): "the only reward that then exists is the reward of the satiation of the meta brain … that little meta brain will kind of control more complex rewards, which should still stay there … any like hard-coded reward system should be removed eventually."

Done when:
1. **A brain can graduate:** a test in the background decides when, the lessons stop, and the brain is saved.
2. **A saved graduate lives on without lessons.** It holds its hunting for long enough that what it was taught has faded, so what is left is its own.
3. **It can still learn.** When its world changes, with no lessons to help, it finds its feet again.
4. **We know what carries it:** being fed, use alone, or only what it was taught.

**Why the third matters most.** The project asks whether use, reward and separate brains together make a *dynamic* system, one that learns, gets things wrong, forgets and learns again. A graduate that only coasts on its lessons is a static one.

## 1. What is already known

### 1.1 Who does the teaching today (2026-12-26, screening: 8 cats, 8,000 moves, seeds 401–408)

Mice caught per 1,000 moves, second half of life. Setting: `--lockstep --tick-rate 10 --conditions b0m1d0:8000` or `b6m1d0:8000`.

| Cat | Flags | Open field | 6 walls |
|---|---|--:|--:|
| default | | 148 | 18 |
| default, reward brain silenced | `--ablate-meta` | 145 | 17 |
| no lessons for direction, pace and letting go | `--move-reward off` | 20 | 1 |
| **food only, from birth** | `--meta-only` | **20** | **0.2** |
| newborn that never learns | `--no-learning` | 26 | 0.1 (4 cats) |
| the same, outputs wired at random | `--no-learning --wiring random` | 3 | 0.2 (3 cats) |
| use-strengthening almost off | `--hebb 1` | 157 | 2 |

So food alone doesn't raise a newborn. It has never been asked, in today's brain, whether food alone can *keep* a taught one. That is this plan.

### 1.2 It was tried once, on an old brain (2026-10-24, revival plan §6, Phase 3)

16 brains were taught for 20,000 bars, saved, and run on for 10,000 without the direction lesson.
- **On average they slid:** 20 catches per 1,000 bars, then 17, 16, 13, 11. Cats still being taught made 31.
- **But they split in two.** 3 of 16 did *better* than their taught twins (570 catches against 494, 370 against 364, 428 against 404). Others fell to 1, 8 and 9.
- **Being well taught wasn't enough:** two of those three were among the strongest at the end of teaching, but so was one that collapsed.

Since then the reward for a meal has changed completely: it reaches back over the whole hunt instead of a fixed 20 bars.

### 1.3 How long teaching lasts

A route that isn't used loses half its strength in about **555 moves** (55 s at the experiments' 10 moves a second, 11 s at the game's 50). After 5,000 moves without use about 0.2% is left. **So what a graduate still does 5,000 moves later, it has kept up by itself.** Use alone can keep a habit up too, which is why §5 has a cat without the reward for food.

### 1.4 What the reward brain can and can't do yet

It is the reward that stays, so its limits are this plan's limits. Measured the same day, in saved brains and in five that were running and learning:
- **It has almost no voice.** One unit of hunger enters it each move, so about one leaves. Its second output (how strongly a meal teaches) never left the lowest setting, and its first (how much of the hunt) never reached the whole hunt: a third or two thirds only.
- **It shows no sign of having learned.** Grown and newborn reward brains say nearly the same at every level of hunger.
- **It is judged by how full the cat is, not by whether that got better.** When full, whatever it just did is strengthened; when starving, weakened.
- **Hunger is a push to the north-east.** Its energy enters at the central brain's right edge, above that output. In food-only cats 80% of first moves after standing still go north-east, and 9% with that connection cut.
- **It is heard only after a move that went nowhere** (`--meta-when still`). The user hasn't decided this.

## 2. Which rewards are wheels

| | Reward | Now | After graduation |
|---|---|---|---|
| **Wheels** | direction, for every output | `brainOwn` | off |
| | pace | `brainPace` | off |
| | letting go | `--let-go-gain` | off |
| | pull away, relief | `--pull-away`, `--relief` | off |
| **Stays** | a meal strengthens the whole hunt, as the reward brain says | `brainFeast` | on |
| | the reward brain's own: full is good, starving is bad | `brainLearn` | on |
| | use strengthens, everything fades | Hebb, decay | on, never touched |
| **Decision 1** | pain from walls, bites | `hurtRoutes`, `brainOnBitten` | |

`--meta-only` already turns off everything in the first group, and wall pain. It leaves bites on.

**Not a reward, but part of being a baby:** a newborn leans towards the mouse because sight sits above the matching output. That is a starting point, and it fades with use like the user's example of a baby's reflex. It stays.

## 3. How it works

### 3.1 The nursery
Exactly today's default. Nothing new is taught.

### 3.2 The test in the background
1. **Ready?** The brain watches one number: meals over the last stretch of life. It is ready when that has stopped rising. The test looks at food and never at aim, because a test of aim would pass only cats that hunt the way we would.
2. **Let go.** The lessons stop for a trial stretch, in the same life. The cat isn't told.
3. **Did it hold?** If it eats at least a set share of what it did before, it graduates and is saved. If not, the lessons come back, and it tries again later: like falling off a bike.

The trial matters because of §1.2: strong pupils collapsed too, so only letting go shows who can ride.

Settings, each a flag with a documented default: the stretch, what counts as "stopped rising", the length of the trial, the share it has to hold, how many tries. The trial has to be longer than the half-life of §1.3, or it tests only the teaching. First values: 2,000 moves and 80% (decision 3).

### 3.3 The saved brain
A run already writes its brain (`weights_seed<N>.bin`) and `--load-weights` or the start panel's "Start from weights file" loads it. Missing for this plan:
- **It has to wake up as it fell asleep.** Not saved today: the current hunt, the recent meals, the adaptive numbers beside the weights, and whether it has graduated. The stomach belongs to the world and starts **empty**, so a loaded cat wakes up starving, and its reward brain is punished for it. *(The world needs a setting for how full a cat starts.)*
- **A brain should say what it is:** its sizes and settings, how it was raised, when it graduated, and its score. A graduate loaded with the lessons on by mistake would spoil an experiment, so a graduate starts without them unless told otherwise.
- **A shelf for them,** outside `results/`, with names.

### 3.4 Life afterwards
The brain goes on learning, by use and by being fed, and goes on forgetting. **It is not frozen.**

### 3.5 Another teacher
Mind control ([branch `mind-control`](https://github.com/Oiubrab/questions/blob/mind-control/plans/current/MIND_CONTROL_PLAN.md)) can be a second kind of nursery: a person teaches, the same test decides, and the brain is saved the same way. This plan builds the test and the shelf so that it can use them. Its own work stays in its own plan.

## 4. Order of work, and why

**First ask the question with today's brain (Stage A).** It needs one small flag. The answer decides what comes next:

| Stage A says | Then |
|---|---|
| Graduates hold | build the test and the shelf (C), then make them live in harder worlds |
| Some hold and some collapse, as in October | C, and find out what the ones that hold have in common |
| All collapse | the reward brain comes first (B): it is the only thing left to carry them |

**The reward brain needs work in any case (Stage B),** because it is meant to be in charge.

## 5. How it is tested

**Arms** (every cat is first taught for 8,000 moves by today's default; then 8,000 more):

| Arm | Lessons | Meals teach | Learns | What it shows |
|---|---|---|---|---|
| taught | on | yes | yes | the reference |
| **graduate** | **off** | **yes** | **yes** | the user's idea |
| unfed | off | no | yes | does being fed matter, or does use alone keep a habit up? |
| frozen | off | no | no, and forgets nothing | what the teaching alone was worth |

- *graduate* above *frozen*: it lives on its own learning. Below: it is losing what it had.
- *graduate* above *unfed*: food is what carries it.
- `unfed` needs a new value, `--catch-reward none`.
- For comparison, §1.1's cats that lived on food alone from birth.

**The two fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)), both with the lessons off:
1. **Rising complexity:** open field; 6 walls; 6 walls and 3 mice; the same and a dog. Each cat is taught in the world it will live in.
2. **Changing conditions:** taught in the open field, let go, and then walls come; and a dog comes to a cat taught with 6 walls and 3 mice. **This is the real test:** nobody helps it learn the new world. Compared with a cat still being taught through the same change, and with a frozen one.

**Measures:** catches in each 1,000 moves after letting go, **each cat's own line, not only the average** (§1.2: the average hid two kinds of cat); the share of cats that hold at least 80%; standing still; moves by compass direction (§1.4); how far its habits move; the strategy measures.

**Seeds:** 1001–1016, paired; surprises confirmed on 1017–1032. `--lockstep --tick-rate 10`. Each batch about 20 minutes on this machine, split if longer.

## 6. Predictions (2026-12-26, before any run)

Judged on moves 5,001–8,000 after letting go, when the teaching has faded.

- **TW1. Open field:** the *graduate* keeps at least half the catches of *taught*.
- **TW2. 6 walls:** it keeps less than half.
- **TW3. Two kinds of cat:** in at least one of the two worlds, at least 2 of 16 keep 80% and at least 2 keep less than 20%.
- **TW4. Food carries it:** *graduate* above *unfed* in the open field, interval clear of 0.
- **TW5. It doesn't yet live by its own learning:** *graduate* is below *frozen* in the open field.
- **TW6. Walls that come after letting go aren't learned:** the *graduate* ends with under half the catches of the cat still being taught through the same change.
- **TW7. North-east:** *graduates* that collapse go north-east more often than those that hold.

I'm least sure of TW1. TW5 and TW6 are the ones I'd most like to be wrong about.

## 7. Tasks

**Stage A: does a taught brain stand by itself?** (today's brain)
- [ ] **A.1** `--catch-reward none`; a script for the arms (`scripts/experiments/training_wheels.zsh`); check that saving and loading in mid-life changes nothing that matters. *Accept:* the default stays byte-identical; a *taught* cat that is saved and loaded catches as many as one that never stopped (paired interval includes 0, half-width under 10%), or the cause is found and fixed (§3.3).
- [ ] **A.2** The four arms in the open field and with 6 walls. *Accept:* every cat's line drawn; TW1–TW5 and TW7 scored.
- [ ] **A.3** What do the ones that hold have in common? From saved brains and logs only. *Accept:* a list of candidates, each tested against the seeds it wasn't found on.
- [ ] **A.4** Bring the result to the user, with §4's table. **Stop here until they have chosen.**

**Stage B: a reward brain that can be in charge**
- [ ] **B.1** Analysis first: how much energy it needs for all its settings to be in use, and where its energy can enter the central brain without meaning a compass direction. *Accept:* worked out from the rules and checked on saved brains; options for decisions 4 to 6.
- [ ] **B.2** Build what the user chooses. *Accept:* in a running brain every setting of reach and strength is used; it says something different when hungry and when full, *and* a grown one differs from a newborn; after standing still no compass direction takes more than 20% of moves; energy is conserved.
- [ ] **B.3** The arms of A.2 again with the new reward brain. *Accept:* paired against A.2's brain.

**Stage C: graduation**
- [ ] **C.1** The test in the background (§3.2). *Accept:* tests on made-up lives (rising, level, falling, noisy); it never reads aim or where a mouse is; every value is a flag.
- [ ] **C.2** The saved brain and the shelf (§3.3). *Accept:* a brain saved and loaded goes on exactly as if it had never stopped, move for move in lockstep; a graduate loads without lessons; a file for a brain of another size is refused with a clear message.
- [ ] **C.3** In the game: the screen says "learning with lessons", "on trial" or "graduated"; the start panel offers the brains on the shelf. *Accept:* Godot tests; the user watches one graduate and judges it.

**Stage D: does it live?**
- [ ] **D.1** Both fundamental experiments (§5). *Accept:* reported first; TW6 and every other prediction scored.
- [ ] **D.2** Letting go at once against fading the lessons out (decision 2), if A or D shows that the moment of letting go is what breaks them.
- [ ] **D.3** Write it up; update README, CLAUDE.md, BAR_STRUCTURE.md and the revival plan's §2; the default follows the user's decision 7.

## 8. Decisions for the user

1. **Is pain a training wheel?** (a) Walls and bites stop hurting at graduation, so food is the only reward. (b) The hurt stays as something the cat is born with, but goes to the reward brain as a feeling, like hunger, and the reward brain decides what it teaches. (c) It stays as it is, a fixed punishment. **Recommendation: (a) for Stage A,** because it is the cleanest test of your idea, **then (b),** built in Stage B.
2. **Let go at once, or fade the lessons out?** You described stopping. A baby's reflex fades. **Recommendation:** at once first, since it is simpler and shows who can ride; fading only if letting go is what breaks them (D.2).
3. **How well must it hold to graduate?** **Recommendation:** 80% of what it ate before, over 2,000 moves, between three and four half-lives of what it was taught. Stage A will show whether that is sensible.
4. **How does the reward brain get a louder voice?** (a) Hunger sends energy at every few steps instead of once a move. (b) More units, by how hungry or full it is. (c) A bigger reward brain. **Recommendation:** decide after B.1.
5. **What is the reward brain rewarded for?** (a) Being full, as now, which is your design. (b) That, and getting fuller: what it did just before a meal is strengthened, and what it did while the stomach emptied is weakened. **Recommendation: (b).** With (a) it can't tell which of its choices led to food. This changes a principle of yours (revival plan §2, point 9), so it is yours to make.
6. **What else should it control?** Three of its five outputs set nothing today. Candidates: how much pain teaches, how fast the brain forgets, how strongly use counts. **Recommendation:** pain first, then forgetting. A brain that can turn its own forgetting up when life gets worse could relearn by itself.
7. **What becomes the default?** (a) A newborn that goes through the nursery and graduates in one life. (b) A graduate from the shelf. **Recommendation: (a)** for experiments, because a shelf cat is one brain and brains differ a great deal; (b) as a choice in the game.

## 9. Risks

- **Coasting taken for living.** Avoided by judging only after 5,000 moves, and by the *frozen* arm.
- **A habit that keeps itself up.** Use strengthens whatever is used, so a cat can run in circles for ever with confidence. The *unfed* arm shows it.
- **Choosing the lucky ones.** If only graduates are compared, any test of graduates is a test of the best. Every report counts the cats that never graduated too.
- **Taught in one world, stuck in it.** An older brain taught on some layouts did 28–42% *worse* on new ones than a newborn (`OBSTACLES_RESULTS.md`). TW6 looks for this.
- **The wheels never come off.** If cats keep failing the trial, the temptation is another lesson. That is the drift this plan exists to undo: the answer has to be sought in the reward brain.
- **The baseline isn't settled.** Today's default was never put through the two fundamental experiments or the full test suites on its final code (`CAT_SPEED_PLAN.md` §10). A.1 runs the suites first and fixes what they find.

## 10. Progress log

- **2026-12-26.** Written at the user's request, after an audit of the project against its idea. §1.1 and §1.4 are that audit's measurements (screening runs, outputs not kept in the repository; the commands are in the table). No graduate has been run in today's brain.
