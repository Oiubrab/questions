# Plan: the balance. What strengthens a route, what weakens it, and what evens all routes out
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"): the whole batch. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-29): written, not started.** Branch `balance`. §1 was measured on brains already on disk; no cat was raised for it. The predictions in §5 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

## 0. Goal

Every route in every brain is pushed up by being used, up or down by lessons, and down by a blanket fading. This plan sets those forces against each other by equations instead of by hand, in every brain, so that the cat can let go of what has become wrong **and** grow something new in its place.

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
Changes of a route's strength, in its logarithm, where a lesson and a fading are simple sums:

| Force | Size today | Where it comes from |
|---|---|---|
| Use | ln(1 + 600/W): large for a weak route, almost nothing for a strong one | **set by hand**; the project's formula gives 111 |
| A lesson, for or against | up to about 0.5 a call, times how much a choice in that row matters (a) | reward scale by hand, the rest derived |
| Fading | −0.00125 a move, the same for every route, down to a floor of 100; half gone in 550 moves | **"No derivation yet for its value"** ([CONSTANT_SCALING.md](../../researchNotes/CONSTANT_SCALING.md) §5) |
| The reward brain's fading | twice that | inherited |
| The fear, turning and feeling brains' fading | about the same as the big brain's, a beat at a time | copied |

There is a rule for how the fading should change with the number of different things a brain sees (0.5 × 8/K, same place). It was written when the cat saw 8 things. Its two eyes now have 192 cones, and the rule was never applied.

### 1.2 The fading has the wrong profile
**It shrinks every route by the same factor, so it changes no choice.** What counts at a crossing is the *ratio* of the 8 routes. Halve all of them and the choice is what it was. Only the floor evens them out, once the strongest has come all the way down to it. In grown cats (`fe_default`, 4 cats, [sureness.q](../../scripts/probes/sureness.q)) the strongest route at a used crossing is on average 840 times the second:

| Share of the strongest route, if the crossing isn't used for ... moves | now | 1,000 | 4,000 | 8,000 |
|---|--:|--:|--:|--:|
| Today's fading | 0.89 | 0.79 | 0.54 | 0.13 |
| A fading that pulls the 8 routes towards their middle, half way every 550 moves | 0.89 | 0.49 | 0.13 | |

(0.13 is one in eight: no preference. The second is 0.71 after 550.) This is the user's "back to unity": the first is a flat tax, the second an evening out.

### 1.3 But reversed legs do wipe the old knowledge. What is missing is the new
I expected to find the old routes still standing. They aren't, in any brain (4 cats each, 4,000 moves after the turn):

| Central brain | Strongest route: before, after | Where the energy goes, 0 to 4 eighths of a turn from where the mouse is seen | Won back |
|---|---|---|--:|
| 100 × 204, own legs (2 cats) | 247,000 | 0.65, 0.03, 10⁻⁴, 10⁻¹¹, 10⁻¹⁴ | |
| 100 × 204, **a newborn** (1 cat) | about 900 | 0.52, 0.17, 0.015, 10⁻⁶, 10⁻⁸ | |
| 100 × 204, reversed | 247,000 → **1,500** | 0.52, 0.17, 0.015, 10⁻⁶, 10⁻⁸ | 0% |
| 44 × 100, reversed | → 2,100 | 0.16, 0.14, 0.12, 0.10, 0.11 | 2% |
| 44 × 32, reversed | → 2,000 | 0.17, 0.14, 0.12, 0.10, 0.10 | 11%, rising |

So lessons do the forgetting, not the fading, and by the signal in §1.4 it is over within about 1,500 moves (the strengths themselves are known only at the end). After that:
- **Today's wide brain is a newborn again,** and a newborn's energy goes straight to the mouse, which is now the wrong way. One unit in a hundred million goes opposite. **No balance of constants can strengthen a route that no energy takes** (the law of reach, THEORY.md §13.2). The one constant that could change this is the downward pull (§2, 5).
- **The narrow deep brain sends energy everywhere about equally, and still doesn't learn.** Here reach is no excuse. **This is where the user's idea has to be right:** the forces cancel out, and nothing new grows.

### 1.4 Why nothing new grows (likely, not shown)
- **A route is held up by its use.** A route punished by L at each use can't fall below 600/(e^L − 1). The 1,500 measured is L = 0.33. Against 7 others at the floor of 100 it keeps 1,500/(1,500 + 700) = 0.69 of the choice; 0.65 was measured. With the formula's 111 it would sink to 285 and keep 0.29, close to a newborn's 0.22. *The wrong way survives because it is walked.*
- **A brain that has lost its way learns more slowly for it.** How much a choice in a row matters, *a*, falls once the rows below are undecided, and every lesson is multiplied by *a*. Upper third of the central brain, 8 cats each, legs reversed at 4,000 ([signal_after_turn.py](../../scripts/probes/signal_after_turn.py)):

  | Move | 0 | 1,000 | 3,500 | 4,500 | 5,500 | 7,500 |
  |---|--:|--:|--:|--:|--:|--:|
  | 44 × 32 | 0.19 | 0.60 | 0.55 | 0.26 | 0.25 | 0.27 |
  | 44 × 100 | 0.09 | 0.26 | 0.40 | 0.20 | 0.13 | 0.13 |

  A choice shows in where the cat goes in proportion to *a*, and is then taught in proportion to *a*: the pull towards the better route goes with a². By that, 44 × 100 relearns 4 times as slowly as 44 × 32, which fits 2% against 11%.
- **A newborn climbs out of the same hole in 1,000 moves,** because straight down happens to be right for it. After a turn, what the brain does by itself is wrong, so nearly every lesson is a punishment.

### 1.5 What has been tried
- A smaller use increment alone (51, 111) on the 44 × 5 brain with reversed legs: nothing (`relearn` plan §1.2). That brain has no reach (4 in a million), so it couldn't have worked. **Never tried on a brain that has.**
- Slower fading in the sight brains, with faster fading in the rest: no clear difference in catches (WHY_THESE_RESULTS.md §3.10). Unlearning wasn't looked at.
- In a model of the 2026-11 brain, halving the fading doubled how often the cat left its path, and doubling it all but ended that. **So "harsher" with today's profile may make the cat more rigid:** what isn't walked falls to the floor sooner.
- `--two-timescale` pulls the weights to a slow memory of themselves and not to their middle, so it keeps the old instead of evening it out. The code for a fading with a target is there.

## 2. The idea

One equation for a route, in every brain: *what use adds + what lessons add − what fading takes = 0 where it settles.* From it five constants, each answering a question:

1. **The profile of the fading: towards the middle of the 8, not towards the floor.** Then forgetting takes the same time however sure the brain was, and an unused crossing becomes open again.
2. **Its speed:** how long should a preference last that nothing confirms? One number in seconds of the cat's life, from which every brain's fading follows by how often its crossings are used. A sight brain uses each crossing seldom and so has to fade more slowly than the speed brain. This is the rule 0.5 × 8/K, done for each brain.
3. **The use increment:** as large as it must be to lift a punished route off the floor (the relearning condition, there already), and small enough that a wrong way can't live on being walked (§1.4). Between those two there may be a window; the equation says whether there is and where. *Use always goes on strengthening: that is the user's rule and isn't touched.*
4. **The size of a lesson when the brain is undecided:** such that new ways grow as fast in a deep brain as in a shallow one. Today it falls with a².
5. **The downward pull** in the central brain, which is a constant too: half of it makes the energy spread further sideways, at the price of more steps in a move. It decides reach, and with it whether §1.3's first case can be solved at all.

**Derive first, then a bench without cats, then cats.** The equations rule out most combinations. The bench (a brain that gets lessons for made-up mice, with its legs reversed) takes seconds, so a sweep fits into a minute.

## 3. Rules this has to keep
- **Use alone goes on strengthening routes** (CLAUDE.md). Its size may change, never to 0.
- **Constants come from the equations** (user, 2026-11-08), one rule in `.scale` for every brain and size.
- **Every number is a flag;** with the old values the brain is byte for byte today's.
- **q and the card give the same brain bit for bit.** A fading towards the middle has to be the same whole-number arithmetic in both.
- **What the user states as a principle becomes the default.** "Evening out back to unity" is one: once it works, it is on.

## 4. How it is tested
- **On paper and on saved brains first:** a calculator for §2's equation that has to give §1's measured levels before it may choose anything.
- **Then the bench,** then cats: 44 × 32 first, because it relearns a little and is quick, then 44 × 100, then today's brain.
- **Cats:** legs reversed or turned a quarter in the open field, 8 cats, lockstep at 10 moves a second; catches and aim by 500 moves after the turn. 8 of today's cats live 1,500 moves in about 65 seconds together, so about 4,000 moves for each of two arms fill 5 minutes. Seeds 1201 to 1248.
- **The measures of §1** with each: how sure the crossings are, how strong the signal is, where the energy goes.
- **Both fundamental experiments** at the end, changing conditions first, cut to 5 minutes.

## 5. Predictions (2026-12-29, before any run)

| | Prediction | Wrong if |
|---|---|---|
| BA1 | Harsher fading with today's profile (4 times) doesn't help with reversed legs: the old is gone soon enough without it | 44 × 32 wins back clearly more |
| BA2 | On 44 × 32, a fading towards the middle and the use increment from the equation together win back at least 30% in 4,000 moves | under 20% |
| BA3 | On 44 × 100 that isn't enough; it takes lessons that don't shrink with a² | it reaches 30% without them |
| BA4 | With all of it 44 × 100 relearns at least as well as 44 × 32 | clearly worse |
| BA5 | Today's brain wins back at least 70% after a quarter turn | under 60% |
| BA6 | Today's brain wins back nothing after a half turn, whatever the constants, as long as the downward pull stays | over 5% |
| BA7 | The cat with its own legs loses less than a tenth of its catches | more |
| BA8 | It also finds new ways when walls come halfway (31 catches per 1,000 moves today) | no clear gain |

BA2 is the bet of this plan. BA6 is where I disagree with the user's "it is the only reason that could possibly be happening", and it is cheap to prove me wrong.

## 6. Tasks

**Stage A: the accounts**
- [ ] **A.1 The equation and its calculator** (`q/programs/analysis/balance.q`): for each brain, what use, lessons and fading add up to, where a right, a wrong and an unused route settle, and how long each change takes. *Accept:* it gives the levels in §1.3 and the shares in §1.4 within a quarter, for all three shapes.
- [ ] **A.2 How often is a crossing used,** in each of the brains, from recorded lives. *Accept:* a table of each brain's memory in moves, today and by the rule of §2, 2.
- [ ] **A.3 The window for the use increment.** *Accept:* its two edges for each brain, or the proof that there is none. **Show the user.**

**Stage B: the bench**
- [ ] **B.1 Made-up mice with legs that turn,** built on `q/programs/lab/school.q`. *Accept:* today's constants give the order of §1.3 (44 × 32 ahead of 44 × 100, today's brain last); a run takes under a minute.
- [ ] **B.2 The fading towards the middle,** `--fade-to middle|floor` and `--memory`, in q and on the card. *Accept:* bit for bit the same in both; with `floor`, today's brain byte for byte; under 0.5 ms a move more.
- [ ] **B.3 Lessons in an undecided brain** (§2, 4). *Accept:* the same bench speed at 32 and 100 rows within a third.
- [ ] **B.4 The sweep:** harsher fading as it is, the middle, the use increment, lessons, one at a time and together. *Accept:* BA1 to BA4 scored on the bench; where bench and equation disagree, find out why before raising cats.

**Stage C: cats**
- [ ] **C.1** 44 × 32, reversed: today's constants against the best. *Accept:* BA2.
- [ ] **C.2** 44 × 100, the same. *Accept:* BA3, BA4.
- [ ] **C.3** Today's brain, a quarter and a half turn, and its own legs. *Accept:* BA5 to BA7. **Show the user (decision 2).**
- [ ] **C.4 The small brains:** the reward brain, and fear, turning and feeling, by the same rule. *Accept:* the cat still relearns to run from the dog in about 150 moves, and is bitten no more.

**Stage D: the rule**
- [ ] **D.1** All of it in `.scale`, for every brain and size, and CONSTANT_SCALING.md §4, §5 and THEORY.md §7 rewritten with it. *Accept:* `test_scaling.q` extended; no hand-set value left among the five.

**Stage E: the verdict**
- [ ] **E.1 Both fundamental experiments,** changing conditions first. *Accept:* BA8 and all others scored; goals 1 to 5 each marked.
- [ ] **E.2 Write it up;** the default by decision 1.

## 7. Decisions for the user

1. **What may it cost?** **Recommendation:** up to a tenth of the catches for a cat that can change. If it costs more, you see both and choose.
2. **If today's wide brain still can't turn right round (BA6), what gives?** (a) a narrower or deeper central brain, which has the reach, and mixes colours more; (b) a weaker downward pull, which costs steps, and time is short at 50 moves a second; (c) leave it: only `relearn` takes it on. **Recommendation:** (b) on the bench first, because it is a constant like the others.
3. **How long should the cat remember what nothing confirms?** Today half is gone in 550 moves (11 seconds in the game, 55 in tests). **Recommendation:** keep that length and change only the profile at first, so that we see what the profile does by itself.
4. **Should each brain have a memory of its own length?** You said on 2026-12-28 that sight should remember longer and the general brain forget faster. **Recommendation:** yes, by the rule of §2, 2, which points that way.

## 8. Risks and overlaps

- **An evened-out brain forgets what it should keep.** A route to something rare (a corner, a dog) fades before it is needed again. A long memory is a plan of its own (`memory`).
- **More open crossings make a busier brain:** energy takes longer to leave, and a move may be late. Measured in B.2 and C.3.
- **Several constants moved at once explain nothing.** Hence one at a time on the bench.
- **`relearn`** has the same goal by another road: which change broke it, and a new shape. This plan takes over its question of constants (its decision 3 and task RL.2) and leaves it the shape and what stays inside. **Balance first:** it is cheaper, and it says how much is left for the shape.
- **`parameters`** removes hand-set values; the five here are done with this plan.
- **`levels`, `cell-network`:** a rule in `.scale` serves them too.

## 9. Progress log

- **2026-12-29.** Written at the user's request. §1.2 to §1.4 come from saved brains: `fe_default` (own and reversed legs, seeds 683–686) and `fe_why_card` (44 × 32 and 44 × 100, reversed, seeds 667–670), and the logs of all their cats. Before looking I shared the view that the old routes were still standing; §1.3 is what changed it. The rule 1,500 = 600/(e^L − 1) has L fitted; that it then gives the share of the strongest route (0.69 against 0.65) is the only check of it so far.
