# Plan: the balance. The brain's pull back to equilibrium at its proper strength, against what strengthens a route
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"): the whole batch. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-30): rewritten at the user's word, not started.** Branch `balance`. The first version put a *new* shape of fading first. The user's own rule, the constant pull of every weight back to its minimum, is the foundation and stays as it is; what changed over the years is its strength (§1.2), so restoring that comes first. The predictions in §5 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

## 0. Goal

**The founding idea of the project** (the user, 2026-12-30):

> "There should be some function that runs at the end of every period … that reduces the probabilities that are sitting in that … 8x8 matrix for every cell, it reduces those numbers proportionate to how large they are down to some minimum value across many steps. … that was the whole reason this project exists in the first place. … forgetfulness, … having a system that is constantly trying to restore itself back to equilibrium is the key to intelligence."

That function is there and runs in every brain (`.syn.applyDecayBy`; called the **forgetting** below). It is about 40 times weaker than it was, against strengthening that is 60 times stronger. This plan gives it back its strength.

Every route in every brain is pushed up by being used, up or down by lessons, and down by the forgetting. This plan sets those forces against each other by equations instead of by hand, in every brain, so that the cat can let go of what has become wrong **and** grow something new in its place.

The user (2026-12-29):

> "The fact that it isn't unlearning properly means that the global reduction of weights back to unity isn't happening harshly enough, or it's not happening with the right profile in all the brains. … we have mathematics that tells us exactly how we should be tweaking that kind of evening out of all the weights. … we need to sit down and do some tweaking of the [Hebbian] increase and the blanket decrease and all of the weighting here and how all of the reward system here. … we have all of the tools here, we just need the right balance in terms of constants."

Done when, on fresh cats:
1. **A brain that can reach the opposite way relearns reversed legs:** the 44 × 32 and the 44 × 100 brain win back at least half of their catches within 4,000 moves (today 11% and 2%).
2. **Today's brain relearns a quarter turn better:** at least 70% won back (today 50%).
3. **The constants come from equations** that hold for every brain's size, and the hand-set ones among them are gone.
4. **It costs little:** at most a tenth of the catches in the open and among walls.
5. **We know what balance can't do:** for reversed legs in today's wide brain, what is left over is named, with numbers.

## 1. What is known

### 1.1 The forces, and what nobody has ever derived
Changes of a route's strength, in its logarithm, where lessons and forgetting are simple sums:

| Force | Size today | Where it comes from |
|---|---|---|
| Use | ln(1 + 600/W): large for a weak route, almost nothing for a strong one | **set by hand**; the project's formula gives 111 |
| A lesson, for or against | up to about 0.5 a call, times how much a choice in that row matters (a) | reward scale by hand, the rest derived |
| Forgetting | −0.00125 a move, the same share of every route, down to a floor of 100; half gone in 550 moves | **"No derivation yet for its value"** ([CONSTANT_SCALING.md](../../researchNotes/CONSTANT_SCALING.md) §5) |
| The reward brain's forgetting | twice that | inherited |
| The fear, turning and feeling brains' forgetting | about the same as the big brain's, a beat at a time | copied |

There is a rule for how the forgetting should change with the number of different things a brain sees (0.5 × 8/K, same place). It was written when the cat saw 8 things. Its two eyes now have 192 cones, and the rule was never applied.

### 1.2 The forgetting was weakened step by step, and nobody derived any step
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

**What stronger forgetting would give,** by the same sums (floor 100):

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

So today lessons do the unlearning, not the forgetting, and by the signal in §1.4 it is over within about 1,500 moves (the strengths themselves are known only at the end). After that:
- **Today's wide brain is a newborn again,** and a newborn's energy goes straight to the mouse, which is now the wrong way. One unit in a hundred million goes opposite. **No balance of constants can strengthen a route that no energy takes** (the law of reach, THEORY.md §13.2). The one constant that could change this is the downward pull (§2, 5).
- **The narrow deep brain sends energy everywhere about equally, and still doesn't learn.** Here reach is no excuse. **This is where the user's idea has to be right:** the forces are out of balance, and nothing new grows.

### 1.4 Why nothing new grows (likely, not shown)
- **A route is held up by its use.** A route punished by L at each use can't fall below 600/(e^L − 1). The 1,500 measured is L = 0.33. Against 7 others at the floor of 100 it keeps 1,500/(1,500 + 700) = 0.69 of the choice; 0.65 was measured. With the formula's 111 it would sink to 285 and keep 0.29, close to a newborn's 0.22. Stronger forgetting pulls it down further still. *The wrong way survives because it is walked, and nothing pulls it back.*
- **A brain that has lost its way learns more slowly for it.** How much a choice in a row matters, *a*, falls once the rows below are undecided, and every lesson is multiplied by *a*. Upper third of the central brain, 8 cats each, legs reversed at 4,000 ([signal_after_turn.py](../../scripts/probes/signal_after_turn.py)):

  | Move | 0 | 1,000 | 3,500 | 4,500 | 5,500 | 7,500 |
  |---|--:|--:|--:|--:|--:|--:|
  | 44 × 32 | 0.19 | 0.60 | 0.55 | 0.26 | 0.25 | 0.27 |
  | 44 × 100 | 0.09 | 0.26 | 0.40 | 0.20 | 0.13 | 0.13 |

  A choice shows in where the cat goes in proportion to *a*, and is then taught in proportion to *a*: the pull towards the better route goes with a². By that, 44 × 100 relearns 4 times as slowly as 44 × 32, which fits 2% against 11%.
- **A newborn climbs out of the same hole in 1,000 moves,** because straight down happens to be right for it. After a turn, what the brain does by itself is wrong, so nearly every lesson is a punishment.

### 1.5 What has been tried
- A smaller use increment alone (51, 111) on the 44 × 5 brain with reversed legs: nothing (`relearn` plan §1.2). That brain has no reach (4 in a million), so it couldn't have worked. **Never tried on a brain that has.**
- Slower forgetting in the sight brains, with faster in the rest: no clear difference in catches (WHY_THESE_RESULTS.md §3.10). Unlearning wasn't looked at.
- Two or five times the forgetting in a model of the 2026-11 brain: no loss of aim, but the cat all but stopped leaving its path (0.15 to 0.005 and 0.001). There use still added 250 and the floor was 25: **the strengthening wasn't scaled with it, and what isn't walked fell to the floor sooner.** The warning stands, and it is why both are moved together here.
- A smaller use increment (250 against 1,000) relearned as fast or faster, and to a higher level (THEORY.md §7, 2026-10-27).
- **Never tried: the forgetting at anything near its original strength, in any brain since 2025-12-22.**
- `--two-timescale` pulls the weights to a slow memory of themselves instead of to the minimum, so it keeps the old.

## 2. The idea

**The forgetting stays exactly the user's rule:** every number loses a share of itself, so large ones lose most, down to a minimum, for ever. Its strength goes back up, and what works against it comes down to match.

One equation for a route, in every brain: *what use adds + what lessons add − what is forgotten = 0 where it settles.* From it:

1. **How strong the forgetting is:** from how high a route may stand over the floor (the original: 200 times) and how soon the brain is even again when nothing confirms it. Today's strength follows from neither.
2. **How often it runs:** the original forgot at every step, today in lumps every 5 moves. At 5% a move a lump would take 23% at once, so it has to run every move again.
3. **The use increment, scaled to match:** large enough to lift a punished route off the floor (the relearning condition; 111 for today's brain), small enough that a wrong way can't live on being walked (§1.4). *Use always goes on strengthening: that is the user's rule too.*
4. **Each brain's own strength:** a crossing that is used once in 100 moves is forgotten 100 moves long between two uses, one in the speed brain almost never. **This is the price to watch:** what a sight brain learned about a corner of the view it seldom looks at may be gone before it is needed again. The rule 0.5 × 8/K was for this; it has to be redone for each brain from how often its crossings are used.
5. **The size of a lesson when the brain is undecided:** such that new ways grow as fast in a deep brain as in a shallow one. Today it falls with a² (§1.4).
6. **The downward pull** in the central brain, a constant too: half of it makes the energy spread further sideways, at the price of more steps in a move. It decides reach, and with it whether §1.3's first case can be solved at all.

**Kept aside, for the user to call for or not (decision 5):** a fading that pulls the 8 routes of a crossing towards their own middle instead of towards the minimum. It would raise weak routes as well as lower strong ones, which is a different rule from the user's.

**Restore first, with the flags that are there; then derive, bench, cats.** One short test says whether the direction is right before anything is built. After it the equations rule out most combinations. The bench (a brain that gets lessons for made-up mice, with its legs reversed) takes seconds, so a sweep fits into a minute.

## 3. Rules this has to keep
- **The forgetting stays, in every brain, always on** (the user, 2026-12-30; CLAUDE.md). Its strength may change, its form only on the user's word.
- **Use alone goes on strengthening routes** (CLAUDE.md). Its size may change, never to 0.
- **Constants come from the equations** (user, 2026-11-08), one rule in `.scale` for every brain and size.
- **Every number is a flag;** with the old values the brain is byte for byte today's.
- **q and the card give the same brain bit for bit.** The forgetting already is, at any strength.
- **What the user states as a principle becomes the default.** The strength that works is on, not behind a flag.

## 4. How it is tested
- **The first test needs no new code:** `--decay-mult` and `--hebb` are flags.
- **Then on paper and on saved brains:** a calculator for §2's equation that has to give §1's measured levels before it may choose anything.
- **Then the bench,** then cats: 44 × 32 first, because it relearns a little and is quick, then 44 × 100, then today's brain.
- **Cats:** legs reversed or turned a quarter in the open field, 8 cats, lockstep at 10 moves a second; catches and aim by 500 moves after the turn. 8 of today's cats live 1,500 moves in about 65 seconds together, so about 4,000 moves for each of two arms fill 5 minutes. Seeds 1201 to 1248.
- **The measures of §1** with each: how sure the crossings are, how strong the signal is, where the energy goes.
- **Both fundamental experiments** at the end, changing conditions first, cut to 5 minutes.

## 5. Predictions (rewritten 2026-12-30, before any run)

| | Prediction | Wrong if |
|---|---|---|
| BA1 | On 44 × 32 with reversed legs, 4 times the forgetting and use at 111 win back at least 25% in 4,000 moves (today 11%) | under 15% |
| BA2 | Stronger forgetting alone (use stays at 600) does less than both together | it does as well |
| BA3 | At the original 5% a move the cat with its own legs loses more than a tenth of its catches, because seldom-used crossings are wiped between uses; a strength for each brain (§2, 4) gets them back | it loses less |
| BA4 | On 44 × 100 the forgetting isn't enough by itself; it takes lessons that don't shrink with a² | it wins back 30% without them |
| BA5 | Today's brain wins back at least 70% after a quarter turn | under 60% |
| BA6 | Today's brain wins back nothing after a half turn, whatever the forgetting, as long as the downward pull stays | over 5% |
| BA7 | With the final constants the cat with its own legs loses less than a tenth of its catches | more |
| BA8 | It also finds new ways when walls come halfway (31 catches per 1,000 moves today) | no clear gain |

BA1 is the bet of this plan, and the user's. In the first version I predicted that harsher forgetting wouldn't help (4 times, use left at 600); after reading its history I no longer think that holds once both are moved together. BA6 is where I still disagree with "it is the only reason that could possibly be happening", and it is cheap to prove me wrong.

## 6. Tasks

**Stage A: give the forgetting its strength back**
- [ ] **A.1 One test, with the flags that are there:** 44 × 32, legs reversed halfway, 4 cats an arm: today; 4 times (`--decay-mult 2.2 --hebb 111`); 40 times, the original's 5% a move (`--decay-mult 18 --hebb 111`). Within 5 minutes; fewer moves if it doesn't fit. *Accept:* catches and aim by 500 moves before and after the turn, how sure the crossings are, and where the strongest routes stand against §1.2's table; BA1 and BA3 get a first sign. **Show the user.**
- [ ] **A.2 The forgetting every move again** (`--forget-every`, 5 is today's), in q and on the card, and in the small brains. *Accept:* bit for bit the same in both; with 5, today's brain byte for byte; under 0.5 ms a move more at the live game's pace.
- [ ] **A.3 The equation and its calculator** (`q/programs/analysis/balance.q`): for each brain, what use, lessons and forgetting add up to, where a right, a wrong and an unused route settle, and how long each change takes. *Accept:* it gives the levels in §1.3 and the shares in §1.4 within a quarter, for all three shapes, and those of A.1's new arms.
- [ ] **A.4 How often is a crossing used,** in each of the brains, from recorded lives, and from it a strength for each brain. *Accept:* a table of each brain's memory in moves, today and by the rule. **Show the user.**

**Stage B: the bench**
- [ ] **B.1 Made-up mice with legs that turn,** built on `q/programs/lab/school.q`. *Accept:* today's constants give the order of §1.3 (44 × 32 ahead of 44 × 100, today's brain last); a run takes under a minute.
- [ ] **B.2 The sweep:** forgetting and use, alone and together, one strength for all and one for each brain. *Accept:* BA1 to BA3 scored on the bench; where bench and equation disagree, find out why before raising cats.
- [ ] **B.3 Lessons in an undecided brain** (§2, 5). *Accept:* the same bench speed at 32 and 100 rows within a third.
- [ ] **B.4 The downward pull at half** in today's brain (§2, 6). *Accept:* the share of energy going opposite, and what it costs in steps.

**Stage C: cats**
- [ ] **C.1** 44 × 32, reversed: today's constants against the best, 8 fresh cats. *Accept:* BA1, BA2.
- [ ] **C.2** 44 × 100, the same. *Accept:* BA4.
- [ ] **C.3** Today's brain, a quarter and a half turn, and its own legs. *Accept:* BA3, BA5 to BA7. **Show the user (decision 2).**
- [ ] **C.4 The small brains:** the reward brain, and fear, turning and feeling, by the same rule. *Accept:* the cat still relearns to run from the dog in about 150 moves, and is bitten no more.

**Stage D: the rule**
- [ ] **D.1** All of it in `.scale`, for every brain and size, and CONSTANT_SCALING.md §4, §5 and THEORY.md §7 rewritten with it. *Accept:* `test_scaling.q` extended; no hand-set value left among those of §2.

**Stage E: the verdict**
- [ ] **E.1 Both fundamental experiments,** changing conditions first. *Accept:* BA8 and all others scored; goals 1 to 5 each marked.
- [ ] **E.2 Write it up;** the default by decision 1.

## 7. Decisions for the user

1. **What may it cost?** **Recommendation:** up to a tenth of the catches for a cat that can change. If it costs more, you see both and choose.
2. **If today's wide brain still can't turn right round (BA6), what gives?** (a) a narrower or deeper central brain, which has the reach, and mixes colours more; (b) a weaker downward pull, which costs steps, and time is short at 50 moves a second; (c) leave it: only `relearn` takes it on. **Recommendation:** (b) on the bench first, because it is a constant like the others.
3. **How long should the cat remember what nothing confirms?** Today half is gone in 550 moves (11 seconds in the game, 55 in tests); in your original it was 14 steps. **Recommendation:** decide after A.1 and A.4, which show what each length does. My guess is about 140 moves for the central brain.
4. **Should each brain have a memory of its own length?** You said on 2026-12-28 that sight should remember longer and the general brain forget faster. **Recommendation:** yes, by the rule of §2, 4, which points that way.
5. **The other shape of forgetting (towards the middle of the 8)?** **Recommendation:** leave it out unless your rule at full strength turns out not to be enough.

## 8. Risks and overlaps

- **A brain that forgets faster loses what it should keep.** A route to something rare (a corner, a dog) fades before it is needed again. A long memory is a plan of its own (`memory`).
- **More open crossings make a busier brain:** energy takes longer to leave, and a move may be late. Measured in A.2 and C.3.
- **Several constants moved at once explain nothing.** Hence one at a time on the bench.
- **`relearn`** has the same goal by another road: which change broke it, and a new shape. This plan takes over its question of constants (its decision 3 and task RL.2) and leaves it the shape and what stays inside. **Balance first:** it is cheaper, and it says how much is left for the shape.
- **`parameters`** removes hand-set values; the five here are done with this plan.
- **`levels`, `cell-network`:** a rule in `.scale` serves them too.

## 9. Progress log

- **2026-12-29.** Written at the user's request. §1.2 to §1.4 come from saved brains: `fe_default` (own and reversed legs, seeds 683–686) and `fe_why_card` (44 × 32 and 44 × 100, reversed, seeds 667–670), and the logs of all their cats. Before looking I shared the view that the old routes were still standing; §1.3 is what changed it. The rule 1,500 = 600/(e^L − 1) has L fitted; that it then gives the share of the strongest route (0.69 against 0.65) is the only check of it so far.
- **2026-12-30.** Rewritten at the user's word. The first version called the user's own rule "a flat tax" and proposed another in its place as if evening out were new. The user was rightly alarmed. Checked: the function has been in every version since 2024-06-30 and runs in today's brain, and its strength was cut in 2025-12 and 2026-11 (§1.2, from the commits and a 400-move run with learning on and off, seed 1201). Restoring it is now Stage A; the other shape is left aside as decision 5.
