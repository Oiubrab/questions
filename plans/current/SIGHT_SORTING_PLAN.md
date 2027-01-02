# Plan: sight brains that sort before they send
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-28): planned, not started** (branch `sight-sorting`). Nothing is built. It was task F.11 of the brain-sizes plan and got a plan of its own at that plan's end. Merge `main` first: this is about the default brain of 2026-12-28 (100 × 204), and the notes cited are there once `brain-sizes` is merged. The predictions in §5 were written before any run. Decisions in §7 belong to the user.

## 0. Goal

Each eye has a small brain of its own. It should do more than pass light on: work out what in the picture matters, and send the central brain less, and better.

The user (2026-12-28):

> "We need a way for the site brains to do some pre-processing here … sift out that information and transmit something to the general brain that is more condensed."

> "The cells themselves can't get rid of energy."

Done when:
1. **The cat gets more out of what it sees:** its aim among 6 walls, with a mouse in sight, is at least 0.80 (today 0.68), and it catches more there and with several mice.
2. **A sight brain can combine:** what it does with a unit depends on what else is in view, shown on pictures sent through real, grown sight brains.
3. **It sends less:** fewer units into the central brain for the same or better hunting.
4. The open field loses no more than a tenth.

## 1. What is already known

### 1.1 It sifts, but doesn't combine or condense
Measured in grown brains ([WHY_THESE_RESULTS.md](../../researchNotes/WHY_THESE_RESULTS.md) §3.9):
- **It sifts:** among walls it hands on 1.5% of the walls' light and 69% of the mouse's. What it doesn't want goes to outputs that lead nowhere, and it learned that by itself.
- **It doesn't combine:** a whole picture comes out as the sum of its parts. Units of energy hardly ever meet, so each is judged by its own colour, width and direction. "Red with no blue beside it" can't be learned, however large the brain ([THEORY.md](../../researchNotes/THEORY.md) §13.5).
- **It doesn't condense:** what it hands on leaves within one receptor of where it came in.

### 1.1b How often units meet in the central brain (carried over from the balance plan, 2027-01-02)
Counted in one grown brain of today's (204 × 100), units entering at random entrances; `scripts/probes/units_meeting.q` on branch `balance` does it in seconds and can be pointed at the sight brains for B.1.

| Units put in | 10 | 50 | 100 | 200 (one at every entrance) | 300 |
|---|--:|--:|--:|--:|--:|
| Share of a unit's steps spent with another | 0.25% | 1.1% | 2.1% | 4.0% | 5.6% |

About 6 units a move leave it in the open and 10 among walls; the eyes let go about 25 a move. A newborn's shares are the same. **So sending the central brain less, this plan's goal 3, makes meetings there rarer still,** while the user wants more of them (2027-01-02: neither too sparse for patterns nor flooded). Goal 3 needs the user's word before it is pursued.

### 1.2 What is there to win? (2026-12-28, no brain, no runs)
`scripts/probes/joint_reader.py` looks for the best possible reader of what the eyes report, from the recorded senses of 16 cats; fitted on 8, tried on the other 8. How directly it points at a mouse in sight (1: straight at it; with several mice, the one it points to best):

| Reader | Open | 6 walls | 3 mice and a dog too |
|---|--:|--:|--:|
| Each cone by itself: all today's kind of brain can be | 0.96 | 0.83 | 0.72 |
| The same, a crowded view turned down | 0.98 | 0.84 | **0.81** |
| The six cones of one receptor together | 0.97 | **0.89** | 0.70 |
| ... and what its neighbours see | 0.99 | 0.85 | 0.70 |
| *Today's cats, measured* | *0.88* | *0.68* | *(measured to the nearest mouse: 0.29)* |

- **Among 6 walls most of the gap needs no combining:** 0.68 to 0.83 is within reach of a brain that weighs each cone alone. Combining a receptor's own colours adds up to 0.06 more.
- **With several mice, turning a crowded view down is worth more than combining.** That is what an adapting eye does (`--eye-adapt`, built, off): in earlier brains it added 9 catches with 3 mice and a dog. It hasn't been tried beside today's brain.
- **Looking at neighbours didn't help** in this test. It has thousands of patterns to learn from a few thousand views, so it may only be short of examples.
- These are the small brain's recordings: what a better hunter gets to see may differ. A pointing score isn't a catch.

So there are three separate things to win, and the cheapest come first.

## 2. Ways to do it

All keep the brain's rules: energy is neither made nor lost, no cell holds more than 2 units, and nothing says what a thing is.

| | Way | What it could do | New rule? |
|---|---|---|---|
| **W1** | **Turn a crowd down:** the adapting eye beside today's brain | several mice, dogs | no, built |
| **W2** | **A narrow neck:** one row of the sight brain with few open cells. Units have to pass it, and a full cell turns others away, so blue light that fills a cell sends the red beside it another way, to the outputs that lead nowhere | "red, but not beside blue"; condensing | no, only a shape |
| **W3** | **Outputs that fill:** an output that hands on takes only so many units a move. The rest finds the way out that leads nowhere | the learned form of W1 | small |
| **W4** | **A pair learns for itself:** two units that meet in a cell choose their way by strengths of their own, not by the average of each one's | true combining, wherever units meet | yes, and eight times the strengths |

**W2 and W3 are the user's idea in the brain's own terms:** what is let through depends on how much else is there. W4 is the most general and the most expensive. All but W1 need units to meet, so **how often they do** is the first thing to count.

## 3. Order of work, and why

1. **Stage A:** the free win (W1), and what keeps today's cat below 0.83 without any combining.
2. **Stage B:** W2 to W4 on pictures, without raising cats: can such a sight brain learn "red alone goes on, red beside blue doesn't"? Minutes each instead of hours.
3. **Stage C:** cats, with what passed B.
4. **Stage D:** both fundamental experiments, and slower forgetting again.

## 4. How it is tested

- **Worlds:** open, 6 walls, 6 walls + 3 mice, the same + a dog.
- **Measures:** aim with a mouse in sight, catches, bites; mouse and wall light handed on; units into the central brain a move; and *combining*: how far a whole picture is from the sum of its parts (0 today).
- **Seeds:** screens on 8 cats, 1201–1208; verdicts on 16 fresh ones, 1211–1226. Lives of 8,000 moves, second half, paired, 95% intervals.
- **Both fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)) at the end.
- **It has to keep up:** 99% of moves under 20 ms on the graphics card.

## 5. Predictions (2026-12-28, before any run)

| | Prediction | Wrong if |
|---|---|---|
| SS1 | The adapting eye beside today's brain: at least 5 more catches per 1,000 moves with 3 mice and a dog, no clear difference with one mouse | the interval with 3 mice and a dog includes 0 |
| SS2 | Units meet in under 5% of the steps they make in today's sight brains | over 15% |
| SS3 | The neck learns "red, but not beside blue" on pictures: it hands on at least twice as much of a red alone as of the same red beside blue | under 1.3 times |
| SS4 | In cats, combining is worth less than 10 catches per 1,000 moves among 6 walls with one mouse, because §1.2 leaves so little | over 10, interval clear of 0 |
| SS5 | A sight brain that combines gains from forgetting slowly; today's doesn't | no clear difference |

I'm least sure of SS3: a crowded neck may simply lose the mouse too.

## 6. Tasks

**Stage A: without combining**
- [ ] **A.1** The adapting eye beside today's brain, 2 and 4 units a kind of cone. *Accept:* SS1 scored in the four worlds.
- [ ] **A.2 Why 0.68 and not 0.83?** Compare each grown brain's weights for every cone (`pull_map.q`) with the best reader's, on that cat's own recorded senses. How much is lost in the sight brain, in the central brain, and to chance, since few units say each move's way? *Accept:* the 0.15 shared out among the three, checked by exchanging one part at a time.
- [ ] **A.3** Repeat §1.2 on recordings of today's brain, with enough of them to settle what the neighbours are worth. *Accept:* the score no longer rises with more recordings. **Then show the user:** is combining worth building now (decision 1)?

**Stage B: on pictures**
- [ ] **B.1** Count how often units meet, by row, in grown sight brains. *Accept:* SS2 scored.
- [ ] **B.2** A school for a sight brain alone: pictures in, and a lesson for what should have gone on. *Accept:* today's sight brain learns to sift there as cats' do, and fails at "red, but not beside blue".
- [ ] **B.3** W2, W3 and W4 in that school, in q first. *Accept:* SS3 scored; energy conserved in every one; a table of what each learns and costs.

**Stage C: in the cat**
- [ ] **C.1** The best one or two, in q and on the card, bit for bit the same, off by default. *Accept:* the full test suites; time a move.
- [ ] **C.2** The screen on 8 cats, then 16 fresh ones. *Accept:* SS4 scored; goals 1 to 4 each marked.
- [ ] **C.3** Fewer outputs for each eye, if it condenses: 96, 48, 24. *Accept:* the fewest that lose nothing.

**Stage D: the verdict**
- [ ] **D.1** Slower forgetting in the sight brains, faster in the central one (the user's idea; no difference in today's brain). *Accept:* SS5 scored.
- [ ] **D.2** Both fundamental experiments. *Accept:* reported first, every prediction scored.
- [ ] **D.3** Write it up; the default follows decision 3.

## 7. Decisions for the user

1. **Go on to combining if Stage A closes most of the gap?** **Recommendation:** yes, but only in the school (Stage B), because it is cheap there and the greater goal, a brain that works things out, needs it more than the catches do.
2. **May the brain's basic rule grow (W4)?** It would hold for every brain. **Recommendation:** only if W2 and W3 fail. A shape is a smaller change than a rule.
3. **When does it become the default?** **Recommendation:** when goal 1 is met and the open field loses no more than a tenth.

## 8. Risks and overlaps

- **A neck starves the mouse.** A far mouse is one or two units; a crowd of wall light may block it instead of the reverse. B.2's pictures include far mice.
- **`levels`:** more than 2 units in a cell also makes units meet. If B.1 finds that they never do, that plan may have to come first.
- **`cell-network`:** W2 is a small case of it: several small sheets with narrow links.
- **`pain`:** if the cat learns to fear a colour, sight has to keep that colour apart. Test again whichever comes second.

## 9. Progress log

- **2026-12-28.** Written at the end of the brain-sizes plan, from its task F.11, with §1.2 worked out from recordings made for that plan (`joint_reader.py`; about half a minute a world). No cat was raised and the brain's code wasn't changed.
- **2027-01-02.** §1.1b carried over from the balance plan: how seldom units meet in the central brain, and the conflict with goal 3. No run was made for this plan itself.
