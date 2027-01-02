# Plan: the balance. The brain's pull back to equilibrium at its proper strength, against what strengthens a route
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"): the whole batch. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2027-01-02): this plan is about the coefficients and the functions inside the brain as it is** (the user): relaxation, use, lessons, pain, food. The brain's shape belongs to other plans. Done: A.0 to A.2a and A.6; next A.4 and A.3. Branch `balance`. What was found about the shape on the way is in `relearn`, `cell-network`, `sight-sorting`, `levels` and `memory` (§1.8). Criteria in §0.2, relearning above all others (§0.1). The predictions in §5 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

## 0. Goal

**The founding idea of the project** (the user, 2026-12-30):

> "There should be some function that runs at the end of every period … that reduces the probabilities that are sitting in that … 8x8 matrix for every cell, it reduces those numbers proportionate to how large they are down to some minimum value across many steps. … that was the whole reason this project exists in the first place. … forgetfulness, … having a system that is constantly trying to restore itself back to equilibrium is the key to intelligence."

That function is there and runs in every brain (`.syn.relaxBy`; **relaxation**, the user's word since 2027-01-02: a disturbed system falling back to equilibrium by itself; decay in older texts). It is about 40 times weaker than it was, against strengthening that is 60 times stronger. This plan gives it back its strength.

Every route in every brain is pushed up by being used, up or down by lessons, and down by relaxation. This plan sets those forces against each other by equations instead of by hand, in every brain, so that the cat can let go of what has become wrong **and** grow something new in its place.

The user (2026-12-29):

> "The fact that it isn't unlearning properly means that the global reduction of weights back to unity isn't happening harshly enough, or it's not happening with the right profile in all the brains. … we have mathematics that tells us exactly how we should be tweaking that kind of evening out of all the weights. … we need to sit down and do some tweaking of the [Hebbian] increase and the blanket decrease and all of the weighting here and how all of the reward system here. … we have all of the tools here, we just need the right balance in terms of constants."

### 0.1 What decides: the cat, and above all whether it relearns

The user (2027-01-02, after seeing the criteria below):

> "The ultimate test will be … the tests themselves. And … [the] kind of intelligent behavior that we are hoping to see from the cat. … maybe I get something wrong. … Maybe some of these criteria aren't actually useful, or actually anti-patterns that are debilitating the cat. … It might be useful to manipulate this criteria at some point. … the big thing is learning the difference between things, learning how to treat them as they need to be treated, and … the really big one is being able to adapt to changing conditions. … the thing that's going to really unlock this system is the capability that encompasses relearning effectively on the fly."

So, in this order:
1. **Relearning on the fly (S1).** It leads every report and weighs most. A set of constants that relearns clearly better is worth a loss elsewhere, and the user sees both.
2. **Telling things apart and treating each as it needs (S2).**
3. **The single skills (S3 to S5):** mice, dogs, walls.
4. **The guides (K1 to K8)** say where to look and why something works. **They never decide.** When a cat does better with a guide broken, the guide is wrong: change it or strike it, and write down what that taught. Every test reports which guides the better cat broke.

### 0.2 The criteria

The user (2027-01-02):

> "The relaxation needs to be strong enough to effectively remove pathways that aren't being used but it can't be so strong as to remove useful pathways immediately. There will be some removal of useful pathways. That's unavoidable … the reward that the meta brains develop have to be strong enough to overcome the reduction and then there's the Hebbian rewards that need to overcome the relaxation as well. So we might need a higher range, I think, as well. … the pain reward … is very strong but very short range, kind of like the strong nuclear force versus electromagnetism. … the reward system based on catching mice is more like electromagnetism, where it's not as strong as the pain response, but is much longer range. … ultimately, really the criteria should be that the cat succeeds in all tests after all of this tweaking. That it can catch mice, that it can run away from dogs, that it can negotiate around walls, and that it can unlearn and then relearn."

The numbers are proposals (decision 3).

**Measured by what matters** (the user, 2027-01-02): catches, bites, moves away from a near dog, moves into walls, and after a change how much of that comes back and how soon ([tally.q](../../q/modules/analysis/tally.q)). How straight the cat heads at the mouse counts for nothing here any more; where a passage below still gives an "aim", it is history.

**What decides**

| | Criterion | Number | Today |
|---|---|---|---|
| **S1** | **It relearns on the fly:** after a change it finds its way again, soon, and as well the third time as the first | reversed legs, 44 × 32 and 44 × 100: half the catches back in 4,000 moves; today's brain, a quarter turn: 0.7; walls or dogs that come: level with a cat raised there. Several changes in one life: the last is relearned as fast as the first | 11%, 2%; 50%; several changes not measured with this brain |
| **S2** | **It tells things apart and treats each as it needs:** towards the mouse, away from the dog, along the wall, all in the same life | in one life with walls, mice and dogs: more catches, fewer bites and fewer moves into walls than the random cat, all three at once; and it changes its mind when a thing's meaning changes (decision 7) | grown, hardest world: catches 29 against 2, bites 24 against 34, **walls 27% against 11%** (before it felt pain) |
| **S3** | **It catches mice** | at least 0.9 of today's catches in the open | 163 per 1,000 moves grown, 85 in the first 1,300 |
| **S4** | **It runs from dogs** | at most half the bites of a cat that feels nothing | 37 against 49 |
| **S5** | **It gets round walls** | with 6 walls: no fewer catches and no more hits than today | 45 grown, 10 young |

**Guides, to be changed or struck when the cat shows they are wrong**

| | Criterion | Number | Today |
|---|---|---|---|
| **K1** | **What isn't used goes:** a route nobody uses is back at the minimum | within 1,000 moves | 6,800 |
| **K2** | **What is useful survives the wait:** between two uses a crossing keeps at least half of its lead | for 9 of 10 crossings of a grown cat, in each brain | not measured (A.4) |
| **K3** | **Lessons beat relaxation:** what a right route gains at a use is more than it loses until the next | by half again, in every row of every brain, and for the reward brain's and the feeling brain's lessons too | not measured (A.3) |
| **K4** | **Use beats relaxation, lessons beat use:** used without any verdict, a route rises well over the minimum; used and punished every time, it sinks to a newborn's share | over 20 times the minimum; a share under 0.25 | 4,800 times; 0.69 |
| **K5** | **Room:** a good route can stand far enough over the 7 others, and the ceiling isn't what stops it | at least 20 times (0.74 of the choice), better 200 (0.97); under 1% of routes at the ceiling | 840 times |
| **K6** | **Pain is strong and short:** very near a dog the cat goes away from it whatever the mouse does; further off it behaves as if there were none | within 5 units at least 75% of its moves go away from the dog (50 is chance); beyond 15 within 5 points of a cat that feels nothing | 43% within 2, 73% at 2 to 5 (`bal_c2`) |
| **K7** | **Food is weaker and long:** with no dog near, a mouse pulls from as far as it can be seen, and pain changes nothing about it | catches while no dog is within 15 units: at least 0.9 of a cat's that feels nothing, in the same moments | not measured |
| **K8** | **Pain teaches a short way back in time, food a whole hunt** | pain: about 5 moves; food: the hunt | 1 to 10 moves, its own choice; the hunt: **as wanted** |

- **One set of constants for all of S1 to S5,** never one for each test. Where they disagree, S1 weighs most.
- **Why relaxation should help S1 most:** a brain that keeps falling back towards rest stays as open late in life as early. One that only piles up grows stiff with age. Several changes in one life show which it is; one change can't.
- **K4 is in doubt since A.1.** Its "a share under 0.25" led to use at 111, and the cats with that use relearned nothing, while those with use at 600 did, at the same relaxation. It stays as a guide only until the next test of use.
- **K1 and K2 are the sweet spot.** Each brain has a window: relaxation slow enough for its rarest useful crossing, fast enough to clear what is dead. By the sums of §1.2, a route 200 times over the minimum is back there in 1,000 moves at 0.53% a move, 4 times today's strength; its lead then halves every 130 moves, so K2 holds for every crossing used at least that often. Where the window is empty, whichever side helps the cat relearn wins.
- **"A higher range":** read as the room between a route's minimum and its maximum, K5. Today it is 100 to 2,000,000, and stronger relaxation will use less of it: the top isn't the limit. If room is short, it comes from a lower minimum (1 in the original), which K4's lift off the floor has to allow. A path through 100 rows passes many crossings, so 0.74 at each may still blur the direction; A.1 shows.
- **We also want to know what balance can't do:** for reversed legs in today's wide brain, what is left over is named, with numbers.

## 1. What is known

### 1.1 The forces, and what nobody has ever derived
Changes of a route's strength, in its logarithm, where lessons and relaxation are simple sums:

| Force | Size today | Where it comes from |
|---|---|---|
| Use | ln(1 + 600/W): large for a weak route, almost nothing for a strong one | **set by hand**; the project's formula gives 111 |
| A lesson, for or against | up to about 0.5 a call, times how much a choice in that row matters (a) | reward scale by hand, the rest derived |
| Relaxation | −0.00125 a move, the same share of every route, down to a floor of 100; half gone in 550 moves | **"No derivation yet for its value"** ([CONSTANT_SCALING.md](../../researchNotes/CONSTANT_SCALING.md) §5) |
| The reward brain's relaxation | twice that | inherited |
| The fear, turning and feeling brains' relaxation | about the same as the big brain's, a beat at a time | copied |

There is a rule for how relaxation should change with the number of different things a brain sees (0.5 × 8/K, same place). It was written when the cat saw 8 things. Its two eyes now have 192 cones, and the rule was never applied.

### 1.2 Relaxation was weakened step by step, and nobody derived any step
From the commits. The levels are what use alone gives a route that is used once a move, h/δ; lessons come on top.

| When | Loss | Use adds (h) | Floor | Settles at, over the floor | Unused, back at the floor after |
|---|---|--:|--:|--:|--:|
| 2024-06-30 to 2025-12, the original | 5% every step (0 to 10%) | 10 | 1 | 200 × | 100 steps |
| 2025-12-21 (`c9cc3b3`) | 5% every 2 steps, about 26% a move | 1,000 | 25 | 150 × | 16 moves |
| 2025-12-22 (`f16b403`) | 5% a move | 1,000 | 25 | 800 × | 130 moves |
| 2025-12-22 (`c50fe72`) | 1.25% every 5 moves, "much less aggressive, to preserve learned pathways" | 1,000 | 25 | 16,000 × | 3,900 moves |
| 2026-11-08 to today | 0.625% every 5 moves (0.125% a move) | 600 (250 until 2026-12-26) | 100 | 4,800 × | 6,800 moves |

- **The document of 2025-12-06 describes what it was for** (`95437e4`): busy routes level off at 100 to 200, unused ones sink to the floor, "this prevents runaway winners while maintaining learned patterns", and "**do not** change reinforcement/decay balance without understanding these emergent properties". Sixteen days later it was changed twice in a day.
- **The last halving was mine:** part of the catch-rate settings I recommended and the user chose. It came from sweeps of a model.
- **It runs** (2026-12-30, seed 1201, 400 moves with learning on and off): 86% of the main brain's routes lost strength; the median strong route kept 60.7% where the formula gives 60.6% for one never used. The fear, turning and feeling brains lose strength too; the reward brain's was read in the code and not measured.
- **Theory asked for this in October 2026** (THEORY.md §7, prediction P3): structures that break down and form again need a memory shorter than the life, and experience worth 1 to 10 times what a newborn has. Today it is 940 times; in the original 0.4.
- **The same share off every route changes no choice by itself:** what counts at a crossing is the *ratio* of its 8 routes. The evening out happens at the floor, once the strongest gets there. **So everything hangs on how high a route may climb and how fast it comes down.** In the original that took 100 steps. In grown cats today the strongest route at a used crossing is on average 840 times the second ([sureness.q](../../scripts/probes/sureness.q)) and an unused crossing keeps 0.89, 0.79, 0.54, 0.13 of its choice for it after 0, 1,000, 4,000, 8,000 moves (0.13 is one in eight: no preference).

**What stronger relaxation would give,** by the same sums (floor 100):

| Loss a move | Use adds | Settles at, over the floor | Half gone in | Back at the floor after | Experience over a newborn's |
|---|--:|--:|--:|--:|--:|
| 0.125% (today) | 600 | 4,800 × | 550 moves | 6,800 moves | 940 |
| 0.5% (4 times) | 111, the formula's | **220 ×, the original's** | 140 | 1,100 | 43 |
| 2% (16 times) | 111 | 56 × | 34 | 200 | 11 |
| 5% (40 times), the original's | 111 | 22 × | 14 | 60 | **4, within P3's range** |

### 1.3 But reversed legs do wipe the old knowledge. What is missing is the new
I expected to find the old routes still standing. They aren't, in any brain (4 cats each, 4,000 moves after the turn):

| Central brain | Strongest route: before, after | Where the energy goes, 0 to 4 eighths of a turn from where the mouse is seen | Won back |
|---|---|---|--:|
| 100 × 204, own legs (2 cats) | 247,000 | 0.65, 0.03, 10⁻⁴, 10⁻¹¹, 10⁻¹⁴ | |
| 100 × 204, **a newborn** (1 cat) | about 900 | 0.52, 0.17, 0.015, 10⁻⁶, 10⁻⁸ | |
| 100 × 204, reversed | 247,000 → **1,500** | 0.52, 0.17, 0.015, 10⁻⁶, 10⁻⁸ | 0% |
| 44 × 100, reversed | → 2,100 | 0.16, 0.14, 0.12, 0.10, 0.11 | 2% |
| 44 × 32, reversed | → 2,000 | 0.17, 0.14, 0.12, 0.10, 0.10 | 11%, rising |

So today lessons do the unlearning, not relaxation, and by the signal in §1.4 it is over within about 1,500 moves (the strengths themselves are known only at the end). After that:
- **Today's wide brain is a newborn again,** and a newborn's energy goes straight to the mouse, which is now the wrong way. One unit in a hundred million goes opposite. **No balance of constants can strengthen a route that no energy takes** (the law of reach, THEORY.md §13.2). The one constant that could change this is the downward pull (§2, 5).
- **The narrow deep brain sends energy everywhere about equally, and still doesn't learn.** Here reach is no excuse. **This is where the user's idea has to be right:** the forces are out of balance, and nothing new grows.

### 1.4 Why nothing new grows (likely, not shown)
- **A route is held up by its use.** A route punished by L at each use can't fall below 600/(e^L − 1). The 1,500 measured is L = 0.33. Against 7 others at the floor of 100 it keeps 1,500/(1,500 + 700) = 0.69 of the choice; 0.65 was measured. With the formula's 111 it would sink to 285 and keep 0.29, close to a newborn's 0.22. Stronger relaxation pulls it down further still. *The wrong way survives because it is walked, and nothing pulls it back.*
- **A brain that has lost its way learns more slowly for it.** How much a choice in a row matters, *a*, falls once the rows below are undecided, and every lesson is multiplied by *a*. Upper third of the central brain, 8 cats each, legs reversed at 4,000 ([signal_after_turn.py](../../scripts/probes/signal_after_turn.py)):

  | Move | 0 | 1,000 | 3,500 | 4,500 | 5,500 | 7,500 |
  |---|--:|--:|--:|--:|--:|--:|
  | 44 × 32 | 0.19 | 0.60 | 0.55 | 0.26 | 0.25 | 0.27 |
  | 44 × 100 | 0.09 | 0.26 | 0.40 | 0.20 | 0.13 | 0.13 |

  A choice shows in where the cat goes in proportion to *a*, and is then taught in proportion to *a*: the pull towards the better route goes with a². By that, 44 × 100 relearns 4 times as slowly as 44 × 32, which fits 2% against 11%.
- **A newborn climbs out of the same hole in 1,000 moves,** because straight down happens to be right for it. After a turn, what the brain does by itself is wrong, so nearly every lesson is a punishment.

### 1.5 What has been tried
- A smaller use increment alone (51, 111) on the 44 × 5 brain with reversed legs: nothing (`relearn` plan §1.2). That brain has no reach (4 in a million), so it couldn't have worked. **Never tried on a brain that has.**
- Slower relaxation in the sight brains, with faster in the rest: no clear difference in catches (WHY_THESE_RESULTS.md §3.10). Unlearning wasn't looked at.
- Two or five times relaxation in a model of the 2026-11 brain: no loss of aim, but the cat all but stopped leaving its path (0.15 to 0.005 and 0.001). There use still added 250 and the floor was 25: **the strengthening wasn't scaled with it, and what isn't walked fell to the floor sooner.** The warning stands, and it is why both are moved together here.
- A smaller use increment (250 against 1,000) relearned as fast or faster, and to a higher level (THEORY.md §7, 2026-10-27).
- **Never tried: relaxation at anything near its original strength, in any brain since 2025-12-22.**
- `--two-timescale` pulls the weights to a slow memory of themselves instead of to the minimum, so it keeps the old.

### 1.6 Pain today is weak near the dog and reaches too far
From 16 lives of the finished cat and 16 of one that feels nothing (`fe_pain_turns2`, up to 4 dogs, seeds 1181–1188; a probe since removed). **Read it as the reason C.1 was tried, not as a measure:** headings no longer count (§0.2). "Towards the dog": 1 straight at it, −1 straight away. "Aim": the same for a mouse in sight. *Corrected 2027-01-02: the first version set each direction against the move after the one it belonged to, and near a dog, which has run past by then, that hid most of the running away.*

| Gap to the nearest dog in sight | 0–2 | 2–5 | 5–10 | 10–15 | 15–20 | 20–30 | 30–45 |
|---|--:|--:|--:|--:|--:|--:|--:|
| How dangerous it finds things, dogs come | 0.24 | 0.20 | 0.17 | 0.16 | 0.11 | 0.09 | 0.09 |
| Towards the dog, dogs come | −0.11 | −0.34 | −0.40 | **−0.44** | −0.13 | +0.08 | +0.10 |
| Towards the dog, more and more dogs | −0.05 | −0.21 | −0.37 | **−0.42** | −0.15 | +0.15 | +0.05 |
| ... of a cat that feels nothing | +0.17, +0.10 | +0.05, +0.15 | −0.12, −0.04 | −0.09, −0.21 | −0.15, −0.14 | −0.03, −0.10 | 0.00, +0.01 |
| Aim at the mouse (without feeling: 0.04 to 0.18) | 0.10 | −0.04 to 0.00 | 0.05 to 0.08 | 0.07 | 0.08 to 0.12 | 0.15 to 0.20 | 0.19 to 0.20 |

- **This is nearly the reverse of the strong nuclear force.** Danger rises less than threefold from 45 units to touching. The cat turns away most at 5 to 15 units and least where it counts, and it forgets the mouse as far out as 15.
- **It isn't that it doesn't know where the dog is:** what it fears points away from the dog well at 2 to 15 units (0.56 to 0.67 of 1) and less well at 0 to 2 (0.38). Near the dog the push is too weak for what else pulls.
- **The reason I gave first was wrong** ("a hurt within 5 moves" is an honest answer out to 15 units, so ask about 2 moves): see C.1 in the log.
- At 0 to 2 units it may already be held or cornered, so part of that number isn't choice. Short lives, a sign only.

### 1.7 The shape of relaxation (the user, 2027-01-02)
"We need to consider not just a rate, but an acceleration ... does that change with the size of the weight?" and "not just the coefficients, but the function itself", for every knob.

- **The same share off every weight can't shrink a lead.** Halving 100,000, 10,000 and 100 leaves them 10 to 1 and 100 to 1. Only the minimum ends a lead, and the weak routes get there first. So making it stronger narrows the brain, as A.1 saw.
- **A share that grows with the weight shrinks every lead, all the time.** In the user's example (half above 5,000, a quarter below) 10,000 to 100 goes from 100 to 1 to 67 to 1 in one step. 100,000 to 10,000 stays 10 to 1, because both are in the same class: a smooth function has no such blind spot.
- **Rate, acceleration and so on are the terms of a series in the weight:** loss = a·w + b·w² + c·w³ ... Over time, plain decay has all its derivatives too, but they are all fixed by its one rate; what can be chosen freely is how the loss depends on the weight. Today only a is there.
- **One number covers the family:** share lost = r·(w/10,000)^p. p = 0 is today's shape, 1 the pure acceleration.
- **The theory says where today stands** (THEORY.md §7.1): a route's strength then settles at use^(1/(1+p)). In slime moulds an exponent over 1 leaves one path and under 1 a mesh; p = 0 is exactly on the border, and lessons, which multiply, push it over. Any p above 0 is on the side of the mesh.
- **Lessons multiply a weight and today's relaxation divides it,** so between them there is no resting point: a route climbs to the cap of 2,000,000 or sinks to the minimum. With p above 0 there is one, and the brain sets its own ceiling.

**Tried on made-up crossings** ([relax_shape.py](../../scripts/probes/relax_shape.py), seconds, no cats; 150 crossings of 8 routes, use 600). Before: the right route's share of the choice. After: moves until the new right route has half.

| Shape | Share a weight of 10,000 loses | Often used, lessons unclear (60% right): before, after | Seldom used (1 move in 20), lessons clear: before, after |
|---|--:|--:|--:|
| same share for all (today) | 0.125% | 0.99, 294 | 0.92, 1,240 |
| same share for all | 2% | 1.00, 281 | 0.43, never |
| same share for all (the original's rate) | 5% | 0.97, 269 | 0.16, never |
| half of it below 5,000 (the user's example) | 2% | 1.00, 355 | 0.80, 641 |
| p = 0.5 | 0.125% | 0.97, 216 | 0.94, 925 |
| p = 0.5 | 0.5% | 0.97, 232 | 0.92, 929 |
| rate and acceleration (a + b·w) | 0.5% | 0.67, 212 | 0.90, 1,142 |
| rate and the third term (a + c·w²) | 0.5% | 0.33, never | 0.82, 1,087 |

- **More of the same share relearns no faster, and wipes what is seldom used.** That may be what ruined the cats at 40 times.
- **A gently growing share relearns about a quarter faster here and keeps what is seldom used.** Too steep, and a crossing no longer makes up its mind. A third or fourth term isn't needed by this sketch.
- **What the sketch can't say:** in it every shape relearns, and use at 111 does as well as 600. The cats did neither. So it leaves out what stops them (many crossings in a row, lessons that fade when the brain is undecided, §1.4), and a better shape may not be enough by itself.

### 1.8 The brain's shape sets a ceiling on what balance can show (2027-01-02)
Every strength and shape of relaxation, and every size of lesson, stopped at the same tenth of the catches after the legs were reversed (44 × 32). The cause was the brain's shape: at the edge of the strip, and wherever opposite directions lie too far apart, the right way can't be reached and so can't be learned. That was followed up here, outside this plan's bounds, and now lives where it belongs: the ring and reach in `relearn` (§1.5 there), the many small maps in `cell-network` (§1), how seldom units meet in `sight-sorting`, `levels` and `cell-network`. The code is on this branch, off by default (`--central-ring`, `--central-maps`); the runs stay in this plan's log.

**What it means for this plan:** a comparison of constants in a brain that can't relearn shows nothing about relearning. So each is tried on two brains: **today's**, for everything it can do, and **44 × 32 as a ring**, a measuring instrument only, for relearning.

**What it taught about the balance itself** (on brains that can relearn):
- **Relaxation is needed, and today's strength does best:** none relearns more slowly (71% against 89%, 8 cats) and can't get off walls (230 hits a 1,000 moves against 63, 4 cats); 4 times as much, or a share that grows with the weight, is no better and mostly a little worse.
- **Use stays high:** at 111 nothing is relearned (44 × 32 strip).
- **Lessons at full size** (`--depth-gamma 0`) beat lessons that shrink while the brain is undecided, in both pairs tried on brains that can relearn (4 cats each).

## 2. The idea

**Relaxation stays the user's rule:** every number loses a share of itself, so large ones lose most, down to a minimum, for ever. **Since 2027-01-02 its shape is open as well as its strength** (§1.7): the share itself may grow with the weight. That use should come down to match was the first version of this plan, and A.1 refuted it.

One equation for a route, in every brain: *what use adds + what lessons add − what is forgotten = 0 where it settles.* From it:

1. **How strong relaxation is:** from how high a route may stand over the floor (the original: 200 times) and how soon the brain is even again when nothing confirms it. Today's strength follows from neither.
2. **How often it runs:** the original forgot at every step, today in lumps every 5 moves. At 5% a move a lump would take 23% at once, so it has to run every move again.
3. **The use increment, scaled to match:** large enough to lift a punished route off the floor (the relearning condition; 111 for today's brain), small enough that a wrong way can't live on being walked (§1.4). *Use always goes on strengthening: that is the user's rule too.*
4. **Each brain's own strength:** a crossing that is used once in 100 moves is forgotten 100 moves long between two uses, one in the speed brain almost never. **This is the price to watch:** what a sight brain learned about a corner of the view it seldom looks at may be gone before it is needed again. The rule 0.5 × 8/K was for this; it has to be redone for each brain from how often its crossings are used.
5. **The size of a lesson when the brain is undecided:** such that new ways grow as fast in a deep brain as in a shallow one. Today it falls with a² (§1.4).
6. *The downward pull in the central brain: `relearn`'s.*
7. **The two forces: pain strong and short, food weak and long.** Between them lies a distance at which they are equal, and it should be one or two moves away from the dog. Three constants set it: what the fear brain is asked to foresee (`--danger-ahead`, 5 moves today), how steeply the push grows with danger (straight today; a power of it would be steep), and how hard it is at most (`--flinch`). *The distance itself is told to nobody:* the brain finds it by what hurts.
8. **Pleasure, the other side of the same coin:** today it is pain easing off, so it is as short as pain. Decision 6.

**Kept aside, for the user to call for or not (decision 5):** a fading that pulls the 8 routes of a crossing towards their own middle instead of towards the minimum. It would raise weak routes as well as lower strong ones, which is a different rule from the user's.

**Every knob is a function, not only a number** (the user, 2027-01-02). What each is today, and what else it could be:

| Knob | Its function today | What to ask of it |
|---|---|---|
| Relaxation | the same share of every weight | a share that grows with the weight (§1.7, first) |
| How much relaxes at once | everything, every 5 moves | every move; or only some routes at a time, which changes nothing on average unless which ones depends on size or use |
| Use | the same +600 for a weak route and a strong one | less the stronger it is; counted in multiples of the minimum |
| A lesson | multiplies the weight, whatever it is | smaller near the top, so that a sure route stays teachable |
| A lesson far from the output | times *a*, how much a choice there matters | a gentler power of *a* (§1.4, B.3) |
| The choice of a route | in proportion to the weight | a power of it: below 1 explores, above 1 decides |
| Pain with distance | the push grows straight with danger | a power of it (C.1) |
| Food, and how a feeling fades | exponential | a long tail for food, a sharp end for pain |

One function at a time, each first on the sketch or the bench: changed together they would hide each other.

**Restore first, with the flags that are there; then derive, bench, cats.** One short test says whether the direction is right before anything is built. After it the equations rule out most combinations. The bench (a brain that gets lessons for made-up mice, with its legs reversed) takes seconds, so a sweep fits into a minute.

## 3. Rules this has to keep
- **Relaxation stays, in every brain, always on** (the user, 2026-12-30; CLAUDE.md). Its strength may change, its form only on the user's word, **given on 2027-01-02** for the share that grows with the weight. Every weight still relaxes, always, towards the minimum.
- **Use alone goes on strengthening routes** (CLAUDE.md). Its size may change, never to 0.
- **Constants come from the equations** (user, 2026-11-08), one rule in `.scale` for every brain and size.
- **The central brain stays deep** (the user, 2027-01-02): 100 rows now, far more in time, because patterns need room to develop inside. Relearning has to be won at that depth. A shallow brain may explain a result; it is never the answer.
- **Every number is a flag;** with the old values the brain is byte for byte today's.
- **q and the card give the same brain bit for bit.** Relaxation already is, at any strength.
- **What the user states as a principle becomes the default.** The strength that works is on, not behind a flag.

## 4. How it is tested
- **The first test needs no new code:** `--relax-mult` and `--hebb` are flags.
- **Then on paper and on saved brains:** a calculator for §2's equation that has to give §1's measured levels before it may choose anything.
- **Then the bench,** then cats: 44 × 32 first, because it relearns a little and is quick, then 44 × 100, then today's brain.
- **Cats:** legs reversed or turned a quarter in the open field, 8 cats, lockstep at 10 moves a second; catches by 500 moves after the turn, and how soon half of them are back. 8 of today's cats live 1,500 moves in about 65 seconds together, so about 4,000 moves for each of two arms fill 5 minutes. Seeds 1201 to 1248.
- **The measures of §1** with each: how sure the crossings are, how strong the signal is, where the energy goes.
- **Both fundamental experiments** at the end, changing conditions first, cut to 5 minutes.

## 5. Predictions (rewritten 2026-12-30, before any run)

| | Prediction | Wrong if |
|---|---|---|
| BA1 | On 44 × 32 with reversed legs, 4 times the relaxation and use at 111 win back at least 25% in 4,000 moves (today 11%) | under 15% |
| BA2 | Stronger relaxation alone (use stays at 600) does less than both together | it does as well |
| BA3 | At the original 5% a move the cat with its own legs loses more than a tenth of its catches, because seldom-used crossings are wiped between uses; a strength for each brain (§2, 4) gets them back | it loses less |
| BA4 | On 44 × 100 relaxation isn't enough by itself; it takes lessons that don't shrink with a² | it wins back 30% without them |
| BA5 | Today's brain wins back at least 70% after a quarter turn | under 60% |
| BA6 | Today's brain wins back nothing after a half turn, whatever the relaxation, as long as the downward pull stays | over 5% |
| BA7 | With the final constants the cat with its own legs loses less than a tenth of its catches | more |
| BA8 | It also finds new ways when walls come halfway (31 catches per 1,000 moves today) | no clear gain |
| BA9 | A steeper push and a fear brain that looks 2 moves ahead meet K6, with no more bites than today | more bites, or under 60% of the moves within 5 units go away from the dog |
| BA11 | On 44 × 32 reversed, p = 0.5 wins back more than today's 10%, and its strongest route leads the second by less than today's 4.9 times | no more won back, or a wider lead |
| BA12 | The original's recipe (5% a move, use 1,000, same share for all) still ruins the cat with its own legs: what is seldom used is wiped | it keeps three quarters of its catches |
| BA10 | With several changes in one life, today's brain takes longer for each new one; with stronger relaxation the last takes no longer than the first | no difference between them |

**After A.1 (4 cats an arm, signs only): BA1 refuted** (about 1% won back), **BA2 refuted** (stronger relaxation alone wins back 11%, more than both together), **BA3 as predicted** (129 catches become 14, with its own legs; but use was cut to 111 in that arm too, so the two aren't told apart).

BA1 is the bet of this plan, and the user's. In the first version I predicted that harsher relaxation wouldn't help (4 times, use left at 600); after reading its history I no longer think that holds once both are moved together. BA6 is where I still disagree with "it is the only reason that could possibly be happening", and it is cheap to prove me wrong.

## 6. Tasks

**Stage A: give relaxation its strength back**
- [x] **A.0 The word.** *(2027-01-02: relaxation in the code, the flags, the living notes and the rules; completed plans keep "decay". All q and Godot tests pass, every golden digest unchanged, so the brain is the same.)*
- [x] **A.1 One test, with the flags that are there:** 44 × 32, legs reversed halfway, 4 cats an arm: today; 4 times (`--relax-mult 2.2 --hebb 111`); 40 times, the original's 5% a move (`--relax-mult 18 --hebb 111`). Within 5 minutes; fewer moves if it doesn't fit. *Accept:* catches and aim by 500 moves before and after the turn, how sure the crossings are, and where the strongest routes stand against §1.2's table; BA1 and BA3 get a first sign, K1, K4 and K5 a first number. **Show the user.** *Done 2027-01-02, with a fourth arm (4 times, use left at 600); results in §9.*
- [x] **A.2 The shape of relaxation** (`--relax-bend P`, 0 is today's; `--relax-at W`, the weight at which `--relax-mult` holds, 10,000), in q and on the card, for every brain of the big stack. Weights are whole numbers, and with a bend a small one loses less than half of one at a time: it has to be rounded by chance, or it would never fall. *Accept:* q and card bit for bit the same; with 0 today's brain byte for byte; a brain left alone still goes back to the minimum. *Done 2027-01-02: 1,025 q checks pass, golden digests unchanged.*
- [x] **A.2a One test of it:** 44 × 32, legs reversed halfway, A.1's four seeds, 12 lives, about 2 minutes: p = 0.5 at today's rate; p = 0.5 at 4 times; the original's recipe (`--relax-mult 18 --hebb 1000`). Today's cats are there already. *Accept:* BA11 and BA12 get a sign. **Show the user.** *Done 2027-01-02 (§9): it opens the brain and doesn't relearn better.*
- [x] *(moved to `relearn`)* **A.5 The central brain as a ring** (`--central-ring`, off). *Accept:* q, card and the trace of lessons name the same neighbours; relearning on the same four seeds. *Done 2027-01-02.*
- [x] *(moved to `cell-network`)* **A.7 Many small maps** (`--central-maps`). *Done 2027-01-02.*
- [x] **A.6 What each part adds,** and lives that change several times. *Accept:* one set of settings to carry to the big brain. *Done 2027-01-02 (§9): many maps, 5 rows, full-size lessons, relaxation as today. The ring adds nothing clear once there are many maps.*
- [ ] **A.2b Relaxation every move again** (`--relax-every`, 5 is today's), in q and on the card, and in the small brains. *Accept:* bit for bit the same in both; with 5, today's brain byte for byte; under 0.5 ms a move more at the live game's pace.
- [~] **A.3 The equation and its calculator** (`q/programs/analysis/balance.q`): for each brain, what use, lessons and relaxation add up to, where a right, a wrong and an unused route settle, and how long each change takes. *Accept:* it gives the levels in §1.3 and the shares in §1.4 within a quarter, for all three shapes, and those of A.1's new arms. *(2027-01-02, §9: the equation is THEORY.md §7.2; in place of the calculator a model of the whole central brain, `scripts/theory/sheet.f90`, which foretold lessons and the limits right and use wrong. Open: the levels of §1.3 and §1.4 from it, and the other brains.)*
- [x] **A.4 How often is a crossing used,** in each of the brains, from recorded lives, and from it a strength for each brain. *Accept:* a table of each brain's memory in moves, today and by the rule. **Show the user.** *Done 2027-01-02 (§9): one strength for all is about right.*

**Stage B: the bench**
- [ ] **B.1 Made-up mice with legs that turn,** built on `q/programs/lab/school.q`. *Accept:* today's constants give the order of §1.3 (44 × 32 ahead of 44 × 100, today's brain last); a run takes under a minute.
- [ ] **B.2 The sweep:** relaxation and use, alone and together, one strength for all and one for each brain. *Accept:* BA1 to BA3 scored on the bench; where bench and equation disagree, find out why before raising cats.
- [~] **B.3 Lessons in an undecided brain** (§2, 5). *Accept:* the same bench speed at 32 and 100 rows within a third. *(2027-01-02, in cats rather than on the bench, §9: full-size lessons help small brains that can relearn, and harm today's at walls.)*
- *B.4, the downward pull, is `relearn`'s (its Stage B, 3).*

**Stage C: the two forces**
- [x] **C.1 Steeper and shorter pain:** the push as a power of danger (`--flinch-steep`, 1 is today's), and the fear brain asked about 2 or 3 moves ahead, its instincts made anew for it from recorded lives. First on recorded lives, no cats. *Accept:* danger within 5 units at least 5 times that beyond 15; with the old values byte for byte today's brain. *Done 2027-01-02, not met (§9): neither a shorter question nor a steeper push makes pain shorter; the flags stay, off.*
- [x] **C.2 One test with dogs:** today's cat against it, 8 cats. *Accept:* fewer bites, and with reversed legs it relearns to run as fast as before; §1.6's table beside it says whether K6 and K7 were the right guides. **Show the user.** *Done 2027-01-02, not met (§9): no setting gives clearly fewer bites; with reversed legs today's cat runs away again within about 400 moves. What stands in the way is walls: C.2a.*
- [ ] **C.2a Away from a dog and not into a wall:** most bites come at a wall or while running past the dog, hardly any while running away (§9). Find out on finished lives what the push does at a wall, then one change, one test. *Accept:* fewer bites at walls, and running again after the legs are reversed no slower than today.
- [ ] **C.3 The scorecard** (`scripts/experiments/scorecard.zsh`, over `.tally`, which has the measures since 2027-01-02): S1 to S5 first and then the guides, for one set of constants, today's cat beside it from lives already raised. *Accept:* one page, under 5 minutes; today's cat gets the "today" column of §0.2.

**Stage D: cats**
- [ ] **D.1** 44 × 32, reversed: today's constants against the best, 8 fresh cats. *Accept:* BA1, BA2.
- [ ] **D.2** 44 × 100, the same. *Accept:* BA4.
- [ ] **D.3** Today's brain, a quarter and a half turn, and its own legs. *Accept:* BA3, BA5 to BA7. **Show the user.**
- [ ] **D.4 The small brains:** the reward brain, and fear, turning and feeling, by the same rule. *Accept:* the cat still relearns to run from the dog in about 150 moves, and is bitten no more.
- [ ] **D.5 Several changes in one life:** legs turned, turned back, turned again, walls and dogs coming and going. 44 × 32 first. *Accept:* how long each change takes, first to last, today's constants against the best (BA10). **Show the user.**
- [ ] **D.6 The meaning of things changes** (if decision 7 is yes). *Accept:* how long until the cat treats each the new way.

**Stage E: the rule**
- [ ] **E.1** All of it in `.scale`, for every brain and size, and CONSTANT_SCALING.md §4, §5 and THEORY.md §7 rewritten with it. *Accept:* `test_scaling.q` extended; no hand-set value left among those of §2.

**Stage F: the verdict**
- [ ] **F.1 Both fundamental experiments,** changing conditions first. *Accept:* BA8 and all others scored; every criterion of §0.2 marked, and every guide kept, changed or struck.
- [ ] **F.2 Write it up;** the default by decision 1.

### 6.1 The order of turning the knobs
Each step takes only what the one before left open: relaxation from K1 and K2, then use from K4, then lessons from K3, then the minimum if K5 needs it, then the two forces (K6, K7), then the scorecard. Its first line, relearning, is looked at after every step, and a step that hurts it is taken back even if its guide is met.

## 7. Decisions for the user

1. **What may it cost?** **Recommendation:** up to a tenth of the catches without asking. Since relearning weighs most, a cat that clearly relearns may cost more: you see both and choose.
2. *(Moved: today's wide brain can't turn right round, as BA6 said. What gives is a question of shape: `relearn` and `cell-network`.)*
3. **The numbers in §0.2,** above all: how long should the cat remember what nothing confirms? Today half is gone in 550 moves (11 seconds in the game, 55 in tests); in your original it was 14 steps. **Recommendation:** decide after A.1 and A.4, which show what each length does. My guess is about 140 moves for the central brain.
4. **Should each brain have a memory of its own length?** You said on 2026-12-28 that sight should remember longer and the general brain forget faster. **Recommendation:** yes, by the rule of §2, 4, which points that way.
5. **The shape of relaxation.** *Opened by the user on 2027-01-02:* the share may grow with the weight (§1.7). The other one, towards the middle of the 8 routes, stays out: it would raise weak routes, which is a different rule.
6. **How far should pleasure reach?** You weren't sure. Today pleasure is pain easing off, and catching a mouse is the reward brain's business. **Recommendation:** keep it as short as pain and somewhat weaker, because it says "that got you out"; the long reach then belongs to food alone, and the two motives stay apart.
7. **Should the meaning of things change too?** For example, the mouse and the dog swap colours in the middle of a life. Only a cat that learns what things are, and can learn it again, would cope, and no instinct helps. It needs a small addition to the world. **Recommendation:** yes, after D.5; it tests what you call the big thing and the biggest thing at once.

## 8. Risks and overlaps

- **A brain that forgets faster loses what it should keep.** A route to something rare (a corner, a dog) fades before it is needed again. A long memory is a plan of its own (`memory`).
- **More open crossings make a busier brain:** energy takes longer to leave, and a move may be late. Measured in A.2 and D.3.
- **Short-range pain may come too late.** A dog covers 3 units a move and the cat 5 at its usual pace, so 5 units leave it two or three moves; with a wall behind it that is little. K6's distance may have to grow to 10.
- **Several constants moved at once explain nothing.** Hence one at a time on the bench.
- **`relearn`** has the same goal by another road: which change broke it, and a new shape. This plan takes over its question of constants (its decision 3 and task RL.2) and leaves it the shape and what stays inside. **Balance first:** it is cheaper, and it says how much is left for the shape.
- **`parameters`** removes hand-set values; the five here are done with this plan.
- **`levels`, `cell-network`:** a rule in `.scale` serves them too.

## 9. Progress log

- **2026-12-29.** Written at the user's request. §1.2 to §1.4 come from saved brains: `fe_default` (own and reversed legs, seeds 683–686) and `fe_why_card` (44 × 32 and 44 × 100, reversed, seeds 667–670), and the logs of all their cats. Before looking I shared the view that the old routes were still standing; §1.3 is what changed it. The rule 1,500 = 600/(e^L − 1) has L fitted; that it then gives the share of the strongest route (0.69 against 0.65) is the only check of it so far.
- **2026-12-30.** Rewritten at the user's word. The first version called the user's own rule "a flat tax" and proposed another in its place as if evening out were new. The user was rightly alarmed. Checked: the function has been in every version since 2024-06-30 and runs in today's brain, and its strength was cut in 2025-12 and 2026-11 (§1.2, from the commits and a 400-move run with learning on and off, seed 1201). Restoring it is now Stage A; the other shape is left aside as decision 5.
- **2027-01-02.** The user named it relaxation and gave the criteria (now §0.2). Renamed (A.0). Before writing K6 I looked at 32 finished lives: pain today is nearly the reverse of what the user wants (§1.6). Stage C is new, and the later stages moved up a letter.
- **2027-01-02, later.** The user put the cat's behaviour above the criteria, and relearning on the fly above everything (§0.1). The guides K1 to K8 may now be struck; the tests are renumbered with relearning first (S1); D.5 (several changes in one life) and decision 7 (things that change their meaning) are new.
- **2027-01-02, A.1 begun, not answered.** 44 × 32, 2,000 moves with its own legs and 4,000 reversed, seeds 1201–1204 (`relax_relearn.zsh`, `relearn_curve.py`; `results/bal_a1`). The lives ran one after another through a fault in the new script (in zsh `a || b &` puts only b in the background; fixed), so the 5 minutes were gone with today's four cats and one of the 4-times arm. Today: 127 catches per 1,000 moves before the turn, 12 in the last 1,000 (4 to 13% won back). The one cat with 4 times the relaxation and use at 111 (seed 1201): 110 before, **none in 4,000 moves after**, its aim staying at about −0.35, where the same cat with today's constants wins back 13%. One cat says nothing sure; it points against BA1.
- **2027-01-02, A.1 answered (a sign, 4 cats an arm).** The other 11 lives, side by side in 106 s, on the user's yes; the 16-times arm was swapped for 4 times with use left at 600. 44 × 32, seeds 1201–1204, 2,000 moves with its own legs and 4,000 reversed.

  | Arm | Flags | Catches per 1,000 moves, last 500 before the turn | By 500 moves after it | Won back, each cat | Aim, last 500 before → last 500 after |
  |---|---|---|---|---|---|
  | today | | 129 | 1 4 10 14 14 14 16 8 | 13, 9, 13, 4% | 0.77 → 0.07 |
  | 4 times, use 600 | `--relax-mult 2.2` | 123 | 0 2 4 5 12 12 12 14 | 6, 2, 18, 17% | 0.72 → 0.10 |
  | 4 times, use 111 | `--relax-mult 2.2 --hebb 111` | 112 | 0 0 0 0 0 0 1 0 | 0, 0, 0, 3% | 0.68 → −0.27 |
  | 40 times, use 111 | `--relax-mult 18 --hebb 111` | 14 | all 0 | 0% | 0.19 → −0.30 |

  Crossings at the end of life (`sureness.q`):

  | Arm | Used choices | Strongest route's median | Times the second | Its share |
  |---|---|---|---|---|
  | today | 3,027 | 2,639 | 4.9 | 0.65 |
  | 4 times, use 600 | 1,207 | 2,581 | 12.6 | 0.73 |
  | 4 times, use 111 | 165 | 5,039 | 31 | 0.80 |
  | 40 times, use 111 | 13 | 218,752 | 2,177 | 0.85 |

  - **Cutting use stopped the relearning.** At the same relaxation, use at 600 wins back 11% and use at 111 about 1%.
  - **Four times the relaxation with full use costs nothing before the turn, and doesn't clearly relearn better** (11% against today's 10%; two cats at 17 and 18%, two at 2 and 6%).
  - **Stronger relaxation makes the brain narrower, not more open:** fewer routes stay in use, and the strongest leads by more. My reading, not tested: the routes that lose go to the minimum, and only use can lift one from there, so what counts is use *against the minimum*. It was 10 to 1 in the original (10 and 1), is 6 to 1 today (600 and 100), and was about 1 to 1 in the arms with 111.
  - **Not told apart:** whether 40 times ruins the cat by itself or because use was 111 there.
  - **Proposed next:** the original's two numbers together, 5% a move and use at 10 times the minimum (`--relax-mult 18 --hebb 1000`), and today's ratio of use to relaxation at 4 times the pace (`--relax-mult 2.2 --hebb 2400`). Same four seeds, 8 lives, about 2 minutes.
- **2027-01-02, the shape.** After A.1 the user asked whether relaxation needs an acceleration, a share that changes with the size of the weight, and that every knob be thought of as a function and not only a number. Worked out against THEORY.md §6.1 and §7 and tried on made-up crossings (§1.7). A.2 is now the shape; "every move" moved to A.2b; the two arms proposed above became one of A.2a's. Nothing built yet, no cats run.
- **2027-01-02, carried on at the user's word** ("just carry on through and get to a point that we agree on is the destination"). Four batches of under 2.5 minutes each, 44 × 32, seeds 1201–1204, legs reversed after 2,000 moves. Signs only, 4 cats an arm.

  | Arm | Last 500 before | By 500 moves after | Won back, each cat | Strongest over second |
  |---|--:|---|---|--:|
  | today (strip) | 129 | 1 4 10 14 14 14 16 8 | 13, 9, 13, 4% | 4.9 |
  | bend 0.5 | 132 | 0 0 2 4 7 12 8 14 | 10, 9, 11, 5% | 2.0 |
  | bend 0.5, 4 times | 134 | 3 2 6 6 8 11 9 13 | 14, 7, 3, 8% | 2.6 |
  | the original's recipe (5% a move, use 1,000) | 92 | all 0 | 0% | 12.8 |
  | full-size lessons (`--depth-gamma 0`) | 136 | 0 10 14 10 15 12 13 16 | 8, 4, 19, 12% | 14.6 |
  | bend 0.5, full-size lessons | 124 | 0 4 5 11 16 12 19 13 | 14, 14, 12, 11% | 3.5 |
  | bend 0.5, lessons times √a | 126 | 0 2 5 9 8 13 16 12 | 23, 9, 6, 7% | 2.5 |
  | born reversed, bend 0.5 | | 0 0 2 6 6 6 18 12 | | 1.9 |
  | **ring** | 125 | 1 1 16 30 44 51 57 **64** | 34, 40, 48, 79% | 8.8 |
  | **ring, bend 0.5** | 132 | 0 0 4 10 25 35 43 **52** | 20, 38, 33, 54% | 2.1 |
  | **ring, bend 0.5, full-size lessons** | 120 | 0 4 20 42 65 67 65 **86** | 63, 65, 75, 48% | 4.0 |

  - **BA11 half right:** the bend keeps leads small and two to three times as many choices open, at no cost; it wins back no more. **BA12 as predicted:** the original's strength costs a quarter of the catches here and nothing is relearned (a brain that sees far more things than the original's did).
  - **Predicted before the ring ran:** at least half won back, and wrong if under 20%. Half for the ring alone, 63% with full-size lessons and the bend.
  - **On the ring, the bend by itself looks slower than none** (36% against 50%; 4 cats, so not sure). What it is worth is A.6's question.
- **2027-01-02, lives that change three times** (44 × 32, ring, full-size lessons; own legs 1,500, reversed 2,500, own 1,500, reversed 2,500; the same 4 seeds, 156 s). Catches per 1,000 moves by 500:

  | Relaxation | Own | Reversed | Own again | Reversed again |
  |---|---|---|---|---|
  | today's | 110 135 134 | 3 20 42 67 76 | 78 126 136 | 6 36 62 100 **104** |
  | bend 0.5 | 103 129 120 | 0 7 11 31 50 | 66 120 129 | 2 27 56 92 **95** |
  | bend 0.5, 4 times | 102 132 136 | 0 2 16 28 54 | 98 132 138 | 1 18 32 42 **55** |

  **The second reversal goes faster than the first** (BA10 feared the opposite). Stronger relaxation loses that: what helps the second time is what is left of the first.
- **2027-01-02, bigger brains** (own legs 2,000, reversed 3,000; ring, full-size lessons; 4 cats; 195 s and 96 s):

  | Brain | Last 500 before | By 500 moves after | Aim at the end |
  |---|--:|---|--:|
  | 204 × 100, one map | 114 | 0 0 0 0 0 0 | −0.46 |
  | 108 × 100 (`--eye-outputs 48`), one map | 134 | 0 0 0 0 0 2 | −0.12 |
  | 44 × 100, one map | 84 | 4 14 30 46 44 64 | 0.50 |
  | **204 × 5, many maps** | **140** | 10 52 89 106 114 **114** | **0.79** |
  | 204 × 12, many maps | 100 | 16 56 76 80 106 102 | 0.70 |
  | 204 × 32, many maps | 20 | 3 6 11 40 48 62 | 0.52 |

  Deeper is worse here: in 32 rows energy spreads over nearly two maps, so a newborn starts without a direction.
- **2027-01-02, relaxation and lessons on the brain of many maps** (204 × 5, ring; legs turned every 1,500 moves; seeds 1201–1204, 133 s). Catches per 1,000 moves by 500:

  | Arm | Own | Reversed | Own again | Reversed again |
  |---|---|---|---|---|
  | **today's relaxation, full-size lessons** | 58 128 136 | 10 60 100 | 60 124 135 | 12 70 **108** |
  | 4 times the relaxation | 64 120 136 | 4 53 83 | 64 114 132 | 14 40 98 |
  | bend 0.5 | 62 113 124 | 2 31 69 | 55 116 130 | 12 59 90 |
  | lessons times *a*, as today | 32 76 122 | 3 32 62 | 52 110 124 | 13 44 76 |

- **2027-01-02, walls come, then two mice more and a dog** (1,500 moves each; fresh seeds 1211–1214, 155 s). By 500 moves:

  | Arm | | Open | 6 walls | 6 walls, 3 mice, a dog |
  |---|---|---|---|---|
  | today's default brain | catches | 94 118 126 | 12 26 24 | 41 50 44 |
  | | hits | | 230 124 54 | 22 36 30 |
  | many maps | catches | 56 116 143 | 34 36 36 | 49 44 42 |
  | | hits | | 114 90 63 | 40 38 46 |
  | many maps, **no relaxation** | catches | 64 114 141 | 14 20 25 | 25 25 20 |
  | | hits | | 187 190 230 | 52 40 69 |

  Bites 4 to 12 in all three, no clear difference.
- **2027-01-02, confirmed on 8 fresh cats an arm** (seeds 1221–1228, legs reversed after 2,000 moves, 178 s):

  | Arm | Last 500 before | By 500 moves after | Won back, mean (each cat) |
  |---|--:|---|---|
  | many maps, ring | 138 | 8 56 89 106 118 **124** | **89%** (106 89 86 76 70 82 105 101) |
  | many maps, no ring | 146 | 8 57 92 104 114 118 | 82% (79 72 74 82 77 116 76 79) |
  | many maps, ring, no relaxation | 132 | 2 28 58 83 91 97 | 71% (54 68 69 84 92 65 61 71) |

- **What the day taught.** (1) The brain's *shape* was the obstacle, not its balance: each rule of balance hit the same ceiling until every direction could reach every other. (2) **Relaxation earns its place:** without it relearning is slower and the cat doesn't get off the walls. At this shape today's strength does best; neither more of it nor a growing share helped. (3) The suspicion that use and relaxation have to be brought down together (§1.4, K4) is refuted: cutting use stops relearning. (4) Lessons that shrink while the brain is undecided slow relearning; full-size ones are better in every pair.
  Tests: 1,034 q checks and 505 in Godot pass; with the new settings off the brain is byte for byte as before. No test ran over 3.5 minutes.
- **2027-01-02, the user's correction.** The ring and the small maps change the brain's shape, which this plan didn't ask for (the `relearn` plan has joined ends in it); I should have said so before building them. And cutting the central brain to 5 rows is wrong: depth is where internal patterns get room, and the aim is far more rows, not fewer. I had chosen 5 because it scored best in short tests of catching. The recommendation to make it the default is withdrawn. The finding stands: a direction can only be relearned if energy can reach it. It has to be met at 100 rows.
- **2027-01-02, two things the user pointed out.**
  - **This plan went outside its bounds.** The ring, and making every direction reachable, are `relearn`'s tasks RL.4 and RL.5. That plan has the user decide first whether the edges may change (RL.3, its decision 2), and that step was skipped. The small maps are the central idea of `cell-network`, many small networks in place of one large one (the user pointed this out; I had first written that no plan has them). What they lack of it: grids of their own, links between them, and links that learn. The code stays, switched off; no more work on the brain's shape here.
  - **Units hardly ever meet, and they were meant to.** Counted in today's brain ([units_meeting.q](../../scripts/probes/units_meeting.q), one grown brain, units entering at random entrances): about 6 units a move leave the central brain in the open and 10 among walls (4 cats), for 20,400 cells. With 10 units, 0.25% of a unit's steps are spent with another; with 200, one for every entrance, 4%; with 300, 6%. A newborn's numbers are the same. The eyes let go about 25 units a move (whole life, mean of 4 cats).
  - **What it means here:** the balance depends on the traffic, since every unit strengthens what it uses. If the traffic is going to change, constants set now would have to be set again.
- **2027-01-02, sorted.** At the user's word the findings about the brain's shape and its traffic went to the plans they belong to (`relearn`, `cell-network`, `sight-sorting`, `levels`, `memory`), and this plan keeps to coefficients and functions. A.8, B.4 and decisions 2 and 8 left with them. The numbers of tasks are as before.
- **2027-01-02, A.4: how often a crossing is used** (`--log-use-of all`, [use_gaps.q](../../q/programs/analysis/use_gaps.q); four grown cats of today's brain live on, 3,000 moves in the open and 3,000 with 6 walls, 3 mice and a dog; 144 s). Of all uses, how many moves ago that crossing was last used:

  | Brain | Open: half of them, 90 in 100, 95 in 100 | Walls and a dog |
  |---|---|---|
  | left eye, right eye | 12 and 13, 137 and 110, 342 and 229 | 1, 18, 46 to 48 |
  | touch | none | 4, 153, 258 |
  | central | 10, 93, 207 | 8, 184, **460** |
  | direction | 9, 83, 172 | 7, 119, 291 |
  | speed | 1, 3, 8 | 1, 23, 97 |

  **Why today's strength does best:** half of a route's height is gone after 550 moves, so about 95 in 100 uses come back in time. At 4 times the strength it is 140 moves, at the original's 14: most of what is known would be gone before it is next needed. **One strength for every brain is about right;** only the speed brain could forget much faster. In the open the eyes' rare crossings wait longest, as the user expected of sight; with walls the central brain's do.
- **2027-01-02, B.3: lessons in today's brain** (seeds 1211–1214, 168 s; open, then 6 walls, then 3 mice and a dog too; by 500 moves):

  | Lessons times | Catches | Hits | Bites |
  |---|---|---|---|
  | *a* (today) | 94 118 126, 12 26 24, 41 50 44 | 230 124 54, 22 36 30 | 12 6 8 |
  | √*a* | 102 120 126, 24 26 27, 36 42 34 | 172 51 72, 36 43 54 | 10 9 9 |
  | 1 (full size) | 114 125 126, 11 14 22, 28 35 38 | 414 308 189, 351 85 64 | 14 13 8 |

  Full-size lessons don't carry over to today's brain: two of four cats got stuck at the walls. √*a* is about as good as today's. No change.
- **2027-01-02, use** (164 s). Relearning, 44 × 32 ring, seeds 1201–1204, won back: 300: 53% (74 56 48 34), **600: 50%** (34 40 48 79), 1,500: 54% (66 63 33 55). Today's brain with 1,500: 106 116 122, 16 30 20, 36 35 26 catches, a little worse with the dog (32 against 45). A flat stretch: 600 stays.
- **2027-01-02, C.1: a shorter question doesn't make fear shorter; BA9 refuted.** The fear brain learned on three fresh lives and was scored on a fourth (6 walls, 3 mice, 2 dogs, 1,800 moves each; twice, with the lives in both orders; [fear_ahead.py](../../scripts/probes/fear_ahead.py), no cats). Danger with a dog within 2 units over that at 15 to 20, and how straight away from a dog within 15 it points:

  | A hurt within | 5 moves (today) | 3 | 2 | 1 | 5, each move further counting half |
  |---|---|---|---|---|---|
  | near ÷ far | 2.3, 3.3 | 2.0, 3.2 | 1.2, 5.0 | 1.3, 3.1 | 1.3, 3.1 |
  | points away | **0.50, 0.43** | 0.31, 0.10 | −0.05, 0.40 | −0.04, −0.15 | 0.07, 0.30 |

  Asking about nearer hurts makes all fear weaker, no shorter, and it knows less well where the dog is: fewer hurts to learn from. The question stays at 5, and the instincts as they are.
- **2027-01-02, C.1, a steeper push** (`--flinch-steep S`, `--flinch-at D`: push × (danger ÷ D)^(S−1); 1 by default, byte for byte). **One test, C.2** (8 cats an arm, seeds 1231–1238; 6 walls and 3 mice, after 600 moves 2 dogs for 1,400; `results/bal_c2`; [dog_near.py](../../scripts/probes/dog_near.py)), per 1,000 moves with dogs, against today's cat on the same seeds ± 95%:

  | | Bites | Catches |
  |---|---|---|
  | today | 16 | 26 |
  | third power, as today at 0.2 | 22 (+6 ± 6) | 29 (+4 ± 6) |
  | third power, as today at 0.1 | 23 (+7 ± 3) | 26 (+1 ± 7) |

  **Worse, and why:** it runs from a near dog no better, though the mean push there is 2 to 7 times as strong. Fear **flickers**: with a dog 2 to 5 units off it is 0.03 on one move in ten and 0.24 on another, and its direction hardly carries over to the next move (0.3 of 1; the dog's own 0.7 to 0.9). On the faint moves the big brain decides, and a steep curve silences those ([run_away_chain.py](../../scripts/probes/run_away_chain.py)).
  - My first run of this test stopped at once for the two new arms (the flags weren't in the list of known ones); today's cats are from that run, the others from the one after.
- **2027-01-02, what is missing is time:** a fear that lasts a few moves. On paper each of today's moves was decided again with the logged pulls ([fear_lasts.py](../../scripts/probes/fear_lasts.py)); as it was, that gives back what the cats did to within 0.02. How straight away from the dog, by its gap:

  | | 0–2 | 2–5 | 5–10 | 10–15 | 15–20 | 20–30 |
  |---|---|---|---|---|---|---|
  | today | 0.30 | 0.44 | 0.45 | 0.48 | 0.15 | −0.10 |
  | rises at once, fades slowly | 0.32 | 0.54 | 0.56 | 0.64 | 0.47 | 0.23 |
  | average over 5 moves, push 120 | 0.40 | 0.60 | 0.61 | 0.68 | 0.53 | 0.30 |

  Built as `--fear-rise R` and `--fear-fade R` (the part of a rise and of a fall that is made up in a tenth of a second; 1 and 1 by default, byte for byte).
- **2027-01-02, C.2, a fear that lasts: it runs away better and is bitten as often.** Eight cats an arm each time, per 1,000 moves, against today's cat on the same seeds ± 95%. *Fades*: `--fear-fade 0.3`; *steady*: `--fear-rise 0.2 --fear-fade 0.2 --flinch 120`.

  | | Bites | Catches | Into walls | Away from a dog 2 to 5 off |
  |---|---|---|---|---|
  | 2 dogs come (1231–1238): today | 16 | 26 | 110 | 0.42 |
  | ... fades | 14 (−2 ± 3) | 20 (−5 ± 8) | 108 | 0.46 |
  | ... steady | 12 (−4 ± 4) | 25 (−1 ± 11) | 218 | 0.43 |
  | 4 dogs from birth, fresh cats (1241–1248), own legs: today | 32 | 16 | 195 | 0.34 |
  | ... steady | 40 (+8 ± 9) | 16 (0 ± 9) | 291 | 0.55 |
  | ... **legs reversed**, moves 1 to 400 after: today, steady | 33, 26 (−8 ± 13) | 7, 3 | 206, 647 | −0.06, 0.10 |
  | ... moves 400 to 1,200 after: today, steady | 25, 27 (+2 ± 9) | 12, 9 | 121, 464 | 0.44, 0.40 |

  The gain of the first test didn't come back on fresh cats. **Both relearn which way to run within about 400 moves.** The default stays as it is.
- **2027-01-02, how bites come about** ([before_bites.py](../../scripts/probes/before_bites.py)), the last three moves before each, five groups of cats: a wall stopped it 34 to 64%, it ran past the dog 20 to 34%, at the dog 9 to 31%, **it was running away 2 to 7%**. A dog runs 3 units a move and the cat 4 to 7: one that runs away isn't caught. So neither the strength of pain nor its curve is what is short, but which way it sends the cat when a wall is in the way; the steadier fear ran straighter, and into walls 2 to 4 times as often. This is a sign from short lives, and "at" and "past" include the last move, in which the two meet.
- **2027-01-02, can pain be made short at all?** Not by the push's curve: with a steady fear the proportional push is the best at every distance, and danger itself is only 2 to 3 times as great at touching as at 15 to 20 units. What the fear brain sees of a way (three steps of how much light there is, against what is usual) tells near from far too little. It would take a finer look at how much of the view a thing fills.
- **2027-01-02, the equation first (A.3), at the user's word:** "use the mathematical model … to plan out and construct a system of coefficients", and try them together, on a large and mature brain. Until here settings were mostly tried one at a time and explained afterwards, and mixes only on the 44-wide test brains.
  - **Measured: how clear a lesson is** (`--log-lessons`, [lessons.q](../../q/programs/analysis/lessons.q); four cats of today's brain in the open and four with 6 walls, 3 mice and 2 dogs, seeds 1251–1254, a quarter turn after 2,400 moves, 136 s; `results/bal_d1`). In calls (one is half a step of the logarithm today), open field, moves 1,400 to 2,400 and the 500 after the turn:

    | | A route's lessons vary by | The routes of a crossing differ by, before | after the turn |
    |---|---|---|---|
    | central brain, top tenth | 2.0 | 0.45 | 0.29 |
    | ... middle | 2.2 | 0.25 to 0.29 | 0 to 0.08 |
    | ... bottom tenth | 2.2 | 0.21 | 0 |
    | direction brain | 2.3 | 0.34 | 0.05 |

    So a right route is told from a wrong one after some 20 to 200 uses, and a used crossing is used about twice in 100 moves. The brain's own number for this, *a*, says 0.7 to 0.9 in the same rows: it is measured against the last row, whose choices hardly count either where a direction is 25 columns wide.
  - **A model of it** ([sheet.f90](../../scripts/theory/sheet.f90), [search.py](../../scripts/theory/search.py)): the central brain by itself, with its rules and sizes, units one at a time; a life in about a second. Not fitted, it gives what cats did: aim after a quarter turn 0.2 to 0.3, 0.45, 0.6 (cats 0.31, 0.40, 0.45), nothing relearned after a half turn at 204 × 100, next to nothing at 44 × 32, and nothing there with use at 111. Without other light in view it aims too well before the turn (0.98; cats 0.72); with 28 stray units 0.78. It has no walls, dogs or eyes.
  - **Searched** (340 random mixes for a quarter turn, 420 for a half; 184 and 143 s, longer than they should have been). Relearning a quarter turn: the size of a lesson counts most (mean aim 0.09 at a tenth of today's, 0.45 at three times), use helps large lessons (0.42 to 0.56 from under the minimum to over 100 times it), relaxation's strength hardly counts over a factor of 300, a bend up to 0.5 does no harm, 1 and 2 do. **A half turn: the best of 420 mixes ends at −0.2, from −0.95;** 0 is no direction at all. No mix of these coefficients turns this brain right round.
  - **Predicted for cats before they ran** (`bal_d2`; today's brain, open field, a quarter turn after 1,600 moves; aim over the 1,000 after): today 0.35, use 3,600 0.45, lessons × 3 0.51, both 0.52, both and bend 0.5 0.55. *Wrong if* the mixes don't beat today by at least 0.08.
  - **The cats** (seeds 1261–1264, 216 s), means of 4:

    | | Aim before | Aim over 1,000 after: model, cats | Catches per 1,000: first 500 after, next 500 | against its twin with today's, each cat |
    |---|---|---|---|---|
    | today | 0.73 | 0.35, 0.39 | 12, 33 | |
    | use 3,600 | 0.69 | 0.45, 0.38 | 20, 32 | 0 −4 16 1 |
    | **lessons × 3** (`--reward-scale 1.5`) | 0.77 | 0.51, **0.49** | 28, 52 | 14 19 23 13 |
    | both | 0.76 | 0.52, 0.44 | 24, 42 | −1 16 16 11 |
    | **both, bend 0.5** | 0.76 | 0.55, **0.50** | 38, 50 | 14 27 28 16 |

    Nothing lost before the turn. The model was right about lessons, wrong about use.
- **2027-01-02, the same mixes among 6 walls, 3 mice and 2 dogs** (`bal_d3`; fresh seeds 1271–1276, a quarter turn after 1,000 moves, 201 s), per 1,000 moves, against today's ± 95%:

  | | Moves 500–1,000: catches, bites | 400 after the turn | the next 400 |
  |---|---|---|---|
  | today | 24, 12 | 15, 18 | 17, 14 |
  | lessons × 3 | 16 (−8 ± 21), 22 (+10 ± 9) | 11, 25 (+8 ± 8) | 21 (+5 ± 8), 19 (+5 ± 7) |
  | lessons × 3, bend 0.5 | 19 (−5 ± 23), 21 (+9 ± 5) | 16, 21 (+3 ± 7) | 18 (+1 ± 7), 21 (+7 ± 8) |
  | both, bend 0.5 | 22 (−2 ± 23), 15 (+2 ± 6) | 12, 20 (+2 ± 8) | 14 (−2 ± 9), 19 (+5 ± 12) |

  **No gain there, and larger lessons bring more bites.** Aim at the mouse is 0.10 to 0.18 in every arm: something other than these coefficients holds it down among walls. The default stays. `--reward-scale` makes every lesson larger, the walls' and pain's too; `--pull-gain` would do it for the mouse's alone, which is the next thing to ask.
- **2027-01-02, the measures (the user: "the only metrics we should be analyzing on is the metrics that matter … that's something that has to happen right now").** Every report now takes catches, bites, moves away from a near dog, moves into walls and standing still from one place ([tally.q](../../q/modules/analysis/tally.q), [tally.py](../../scripts/experiments/tally.py)); after a change, the share of its catches that comes back and the bars until half and nine tenths are. Aim is out of the logs, the reports and the game's screen; `target_report.q`, `policy_ceiling.q` and four probes that measured only headings are removed (last in `c05a338`). The brain is byte for byte the same: it still *learns* from how well a move pointed at the mouse, which is another question (below). Old runs still replay.
  - **What in this plan rested on aim:** the search over 760 mixes, and the model it used ([sheet.f90](../../scripts/theory/sheet.f90)), which has no moving mouse, no speed and no catches. Both are open again. "Nothing lost before the turn" was wrong: over the 1,000 moves before it the mixes caught 110 to 124 per 1,000, today's cat 128.
  - **What holds in the new measures:** in the open field, lessons × 3 win back 37 to 48% of a cat's catches within 900 moves of a quarter turn, all three changes together 41 to 49%, today's constants 20 to 29% (4 cats each, the last 500 of those moves, `bal_d2`). Among walls and dogs they don't help, and the cat moves away from a near dog less: 56% against 65% (−9 ± 18), bites 22 against 15 (+7 ± 6).
  - **Pain's shape again** (`bal_c2`, `bal_c3`, 8 cats each): no setting beats today's, as before. A steeper push +6 ± 2 bites; a question about nearer hurts +5 ± 5, and away from the dog in 57% of moves against 67 (−10 ± 6); a lasting push, on fresh cats once their legs are reversed: bites 26 against 28, but 39% of moves away against 64 (−24 ± 15) and 53% into walls against 15 (+38 ± 22).
  - **The cat of the pain plan does relearn to run** (`fe_pain_turns2`, 8 cats, legs reversed): 61% of its moves near a dog go away from it before, 44% in the 200 moves after, 58% in the 500 after that. The cat that feels nothing: 37% before the turn, so it goes *for* dogs as it does for mice.
  - **Not decided, the user's:** the brain's main lesson and its lesson for speed both reward pointing straight at the mouse, now. A cat rewarded less for that and more for the catch might learn to head where the mouse will be.
