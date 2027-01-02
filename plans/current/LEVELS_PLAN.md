# Plan: more levels in a cell, without washing out the patterns
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

**Status (2026-12-25):** written, not started; nothing is built or measured. Waiting on the user's decisions in §7.

**Why it exists.** The user (2026-12-25), after the idea that a mouse and a dog should reach the eye as blobs of different width and height:

> "Our system is trinary. There's not a lot of fidelity in a trinary system for what we're intending here … Our Gaussian is going to be much more well defined, and … the brain's going to … interpret much better if each of the cells actually have a whole lot more levels. But the problem is that that could also wash out a lot of the pattern development in the system."

**Relation to other plans.**
- `VISION_PLAN.md` (branch `vision`): its graded picture (V10) is what needs the levels. Its screen V.S1 (can the best possible weights tell a mouse's blob from a dog's?) and this plan's Stage S use the same search, so they are built once and run together.
- `CREDIT_TRACE_PLAN.md` (branch `credit-trace`): more energy uses more routes a bar, so who gets the reward matters more (§1 point 5).
- `PARAMETERS_PLAN.md` (branch `parameters`) lists the three levels as fixed structure. If this plan is adopted they become a setting, and that line needs changing.

**How to use this document:** the same rules as the other plans. Tasks are checkboxes; tick one only after its acceptance check passes, with the date. Every session appends to the Progress Log (§9). Decisions in §7 belong to the user. Claims need at least 16 paired seeds, and surprising ones a second, fresh set.

---

## 0. Goal

A cell that can hold up to **N** units instead of 2, so that the eye can send a graded picture and the brain can act on it. It earns its place if:
1. the cat tells things apart better than with N = 2 (mouse towards, dog away; vision plan §8.1's score, then real catches and bites);
2. chasing a mouse in the open world is no worse;
3. **the patterns stay sharp** (§3's measures of wash-out), and the cat is no less spontaneous and re-learns as well as it does now.

With N = 2 the brain must stay **identical** to today's, bit for bit.

## 1. What N changes, from the code

1. **Levels carry no meaning by themselves today.** Where a unit goes depends on the cell and the side it came in from, not on how full the cell is. A cell at 7 routes each unit just as a cell at 1 does. Fullness matters only when units from two sides share a cell (their weights are averaged) or a cell is full (it turns others away). So more levels alone give the brain a stronger signal, not a new one. **Something in the rule has to depend on the level** for a high peak to mean something else than a low one (§2, step 3).
2. **A cell sends one unit a step.** Input to output takes at least 5 steps, and a bar has 12, so even with perfect routes a cell holding more than 8 units can't empty in time. Real routes are slower. A larger N needs cells that send more at once, or longer bars.
3. **A cell remembers two sides.** It stores one label for the first unit and one for the second (`inc0`, `inc1`). With N units it needs up to N.
4. **The output is also the step length.** The strongest output slot gives the direction, and its units × 5 the distance. With N = 8 unchanged, the cat would leap 40 units. The output needs its own scale: the direction from a finer vote, the distance as a share of N.
5. **Wash-out, the learning side.** A route used in a bar is rewarded once, however many units took it, and every route used gets the same. The unconditional gain is paid for every use. So with more units:
   - more different routes are used in each bar, and all get the bar's reward, good or bad;
   - the unconditional gain grows with the units while the reward doesn't, so usage outweighs reward. The balance the catch-rate plan derived (4 punish calls, hebb 252) no longer holds.
6. **Wash-out, the behaviour side.** Many units average. Take a brain that sends each unit to the best slot 30% of the time and to seven others 10% each (calculated, ties at random):

   | Units in a bar | The best slot wins | Different slots used |
   |---|---|---|
   | 1 | 30% | 1.0 |
   | 4 | 39% | 3.2 |
   | 8 | 52% | 4.9 |
   | 16 | 69% | 6.7 |

   The good half: the cat follows what it has learned more reliably. The bad half: a reward spreads over up to seven times as many exits, and the cat tries fewer odd moves. Its exploring today comes from one unit's luck.
7. **Constants tied to 2:** pressure (energy ÷ cells × 2), the transfer between brains, touch's strong signal, the reward brain's outputs (scope and magnitude), the satiety input, the overflow, the brain view's colours.

8. **Cells are almost never full today** (carried over from the balance plan, 2027-01-02; one grown brain of 204 × 100). With the 10 units or so of a real move, a unit spends 0.25% of its steps in a cell with another; with a unit at every one of the 200 entrances, 4%. So room for more than 2 changes nothing by itself: N only matters where more energy comes in or is brought together. The user's intent: units meet often enough for patterns, not so often that it is chaos. `scripts/probes/units_meeting.q` on branch `balance` counts it.

## 2. Design, in steps that can be tested one at a time

1. **Capacity N.** A cell keeps an ordered list of the sides its units came from. It chooses with the average of their weights, and the last in leaves first. At N = 2 that is exactly today's rule. `--levels N`, default 2 until adoption.
2. **Flow.** A cell sends k units a step, each choosing its own way, with k = ceiling(its units ÷ F) and F derived so that a full cell can empty within a bar, as the other constants are derived (revival plan §2 point 10). At N = 2 it is 1.
3. **Making the level matter.** The candidates, all keeping the core mechanism (energy moving by usage-weighted chance, revival plan §2 point 6):

   | | Rule | What a high peak does | For | Against |
   |---|---|---|---|---|
   | (a) | Nothing more | crowds its neighbours | the simplest; the control | probably only a louder signal (§1 point 1) |
   | (b) | **Bands:** a cell has a set of weights for dim, middle and bright | takes its own learned routes | each level can become its own pattern, which is the user's rule | three times the weights to learn, each used less often |
   | (c) | **Threshold:** a cell fires only once it holds θ units | passes on; a lone unit waits | like a real neuron; cuts the tails off and keeps patterns sharp; waiting energy is a first form of memory | dim things may never get through; energy can pile up |
   | (d) | **Sharpening:** the fuller the cell, the more it favours its strongest route | goes straight; a dim one wanders | acts directly against wash-out, and keeps exploring where the signal is weak | the strongest route is the same for a mouse and a dog |

4. **Reward by share.** A route is rewarded and gains from use in proportion to the share of the bar's energy that took it, so a bar hands out the same total whatever N is. This is the guard against §1 point 5. At N = 2 with one unit it is today's rule; with more it isn't, so it has its own flag and is measured alone first.
5. **Output.** Direction: the slot with the most units. Distance: its units ÷ N × today's longest step.

**The cheap rival: graded without more levels.** A cell could be bright 30% of the time instead of 30% bright: the eye sends its unit with that chance each bar, and the brain sees the blob over several bars. Nothing in the brain changes. If it does as well, more levels aren't needed. It is in every comparison.

## 3. Measuring wash-out

Fixed before any run, for every N:
- **Sharpness of routes:** how decided each used cell is (entropy of its choice, weighted by use).
- **Routes per bar:** the number of different routes that share a bar's reward.
- **Kind:** how well mouse or dog can be read from where the energy is, in each brain (vision plan §1.1).
- **Direction:** how well the mouse's direction can be read from the output.
- **Spontaneity and re-learning:** as in the catch-rate plan.

## 4. Stages

- [ ] **S.1 Best possible weights, no learning.** The vision plan's search, with cells that hold N units and units that meet: mouse and dog blobs at several distances; N = 2, 4, 8, 16; the rules (a)–(d); the chance-coded rival. *Accept:* a table of mouse-towards and dog-away for each, checked by running the winning weights through the real propagation rule.
- [ ] **S.2 Stop or go.** If no N above 2 beats both N = 2 and the rival by at least 0.1 on the dog's score, write that up and stop here. *Accept:* the decision recorded in §6 and agreed with the user.
- [ ] **B.1 Build steps 1, 2 and 5** in the propagation rule, the lab copy (`substrate.q`), the modular brain and the brain view. *Accept:* at N = 2 every golden digest is unchanged; energy is conserved at N = 4, 8 and 16 in one brain and across brains; weight files from before still load; the time a bar takes is recorded (real time allows the game only so much).
- [ ] **B.2 Build the winning rule** of step 3, and reward by share (step 4), each behind its own setting. *Accept:* as B.1.
- [ ] **B.3 Constants.** Derive steps per bar, punish calls, hebb and the pressure limits for any N (`.scale`). *Accept:* today's values at N = 2, and a test.
- [ ] **L.1 Open world.** N = 2, 4, 8 with today's one-cell mouse, with and without reward by share. 16 paired seeds. *Accept:* §3's measures and the catches for each.
- [ ] **L.2 The picture.** Mouse and dog as blobs (needs the vision plan's finer eye): the winning N against N = 2 and the rival. 16 paired seeds, then 16 fresh ones. *Accept:* catches, bites, and each kind's score.
- [ ] **A.1 Adopt or not.** If §0's three conditions hold, make it the default: golden digests, revival plan §2, BAR_STRUCTURE.md, THEORY.md §4 (capacity 2 becomes N), README and CLAUDE.md. *Accept:* all tests pass and the user agrees.

## 5. Predictions (fixed 2026-12-25, before any run)

1. Rule (a), more levels and nothing else, raises the dog's score in S.1 by less than 0.1 over N = 2.
2. Bands (b) score highest in S.1, since they are the only rule that gives a level its own routes.
3. In L.1, N = 8 **without** reward by share is worse than N = 2 in the open world, with less sharp routes: the wash-out the user expects.
4. With reward by share, N = 8 at least matches N = 2 on alignment, and is less spontaneous.
5. N = 4 gets most of what N = 8 gets.

## 6. Results

None yet.

## 7. Decisions for the user

1. **Is the number of levels a setting of one brain, or does each brain have its own?** The sight brain needs fidelity most; the reward brain has worked at 3 levels and is sensitive to changes. **Recommendation:** one setting for sight, touch and central, and leave the reward brain at 3 until the rest works.
2. **Which way should a level matter** (§2 step 3)? **Recommendation:** let S.1 choose, with (b) and (c) the likeliest.
3. **Reward by share** changes how reward works for every brain. **Recommendation:** try it, measured alone first. It overlaps `CREDIT_TRACE_PLAN.md`; if that plan has run by then, use its rule instead.
4. **When?** **Recommendation:** run S.1 with the vision plan's V.S1, since it is one search, and build only if S.2 says go. The finer eye comes from the vision plan and is needed before L.2.

## 8. Risks

- **It may solve the wrong problem.** Trained brains go towards the dog although today's brain has room for the right weights (vision plan §8.1). That is a learning problem, and more levels alone don't fix it.
- **More things to learn from the same number of catches,** above all with bands.
- **Jams.** More energy in the same cells; the pressure valves have never been needed and are untested in a real run.
- **Speed.** The time a bar takes grows with the number of units; the live game has to keep up.
- **Earlier results don't carry over** to N above 2: the derived constants were tested only at capacity 2.

## 9. Progress Log

### 2026-12-25 — plan written
- From the user's idea. Read the propagation rule, the usage and reward rules, the transfers and the move rule for everything that assumes 2 units (§1). The table in §1 point 6 is a calculation, not a run of the brain.
- Nothing was built and no experiment was run: analysis and plan first, as the user's stage order asks.

### 2027-01-02 — a finding carried over
- How seldom units meet in today's central brain (§1 point 8), from the balance plan. Nothing was built or run for this plan itself.
