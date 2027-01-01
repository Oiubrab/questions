# Credit assignment: where the rewarded energy actually went (analysis, 2026-12-13)

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

**The user's idea (2026-12-13), after Phase D left depth 9 at 0.51:** "what we need to do is have a much better profile of the brain sitting side by side with the brain, so that when we apply our reward functions, those functions can better represent the successes and failures of the brain in catching the mice … if you catch food and you eat it, you get a rush of endorphins that solidifies not just … the very action of putting the food to your mouth, but the action of getting to the food in the first place … not only do you need a comprehensive idea of like where each bit of energy goes in the brain, you also need a history of where that energy goes as well, so that a reward can reward, say, 10 steps back, and it can also reward all those energy steps that were more effective to get the cat to the goal."

This note measures how far today's rewards are from that, at three brain depths. It ran no new setting: it replays brains trained in the Phase D test (CATCH_RATE_PLAN §6.8, seeds 49–56) and untrained ones (bar 0, seeds 33–40) with learning off. The plan built on it is `CREDIT_TRACE_PLAN.md` (branch `credit-trace`).

Evidence tags as in THEORY.md: **Measured** (from runs or the probe), **Derived** (follows from the code or the maths), **Conjecture**.

## 0. What the rewards strengthen today (Derived, from the code)

| Reward | When | What it strengthens |
|---|---|---|
| Direct (reinforce / punish) | every bar, after the move | every synapse used anywhere in the primary brain that bar (the usage set `su`) |
| Catch boost | on a catch | every synapse used in the last 20 bars, equally (`CATCH_WINDOW`) |
| Strategic | every bar with ≥ 3 catches in 200 | every synapse used in the last 20–80 bars, times the number of bars it was used in |
| Hebb | every use | the synapse used |

None of them knows which energy moved the cat. A synapse that carried a unit to the winning output slot and one that carried a unit somewhere else, or nowhere yet, get the same reward.

## 1. Method: the energy-lineage probe

`q/programs/analysis/trace.q` replays a brain step by step as the bar loop runs it (vision overwrites its top-row cell; each step runs the sight brain, moves its outputs into the central brain, runs the central brain; the meta-brain runs on its own clock with satiety rebuilt from the run's catches, and its output overwrites the central brain's right column at the start of the next bar). It follows every unit of energy: where it entered (vision or meta), each synapse it used, in which bar, and the slot it left by. The winning slot is the bar loop's: the lowest slot with the largest single-step output. Driver: `scripts/probes/trace_depth.sh` (8 brains per group, 100 warm-up bars, 400 scored bars; output `results/trace_depth/`, and `results/trace_depth_fixed/` for §2's fix).

Approximations: no touch input (open world, as in training), no world (the vision slices and catches are replayed from the run's log), learning off, and when a neuron holds two units the one that arrived last leaves.

**Validation (Measured).** The probe's output energy per bar (the log's `outEnergy`: per slot, the largest single-step output, summed) against the real runs' logs: depth 3, 0.99–1.01 against 1.00; depth 6, 1.80 against 1.80; depth 9, 2.6–2.9 against 3.4 (same order; the meta-brain's trained weights are used without the run's history). The probe's bookkeeping never lost a unit (0 mismatches in 72 brains).

## 2. A bug: the meta-brain's output latched above 24 steps per bar (Measured; Derived; fixed 2026-12-13)

The meta-brain runs 24 cycles a bar, spread over the primary steps (`META_SCHED`, Phase R). The bar loop merges its output into the bar's total after **every** primary step, including steps in which it ran no cycle, and at the end of the bar it writes the bar's total back into the meta-brain's outputter. With more than 24 steps a bar, the first step has no meta cycle, so it merges last bar's total into this bar's. A meta output slot that fires once then fires in every later bar.

- Which brains: those with more than 24 steps per bar, which the Phase R rule gives from 8 central rows up (2–10 rows: 10, 12, 15, 18, 21, 23, 26, 29, 31 steps). Today's brain (12 steps) and depth 6 (21) are not affected; their golden digests are unchanged by it.
- Effect at depth 9: by the end of a run all five meta outputs are 1 every bar (checked in the simulator with learning off). Five units enter the central brain's right column every bar, against one vision unit, and the strategic scope and magnitude (which read the same outputs) are stuck too.
- So **every depth-9 result so far ran with the latch**: R.5 (CATCH_RATE_PLAN §6.7) and Phase D's D.4 (§6.8). Those comparisons are fair between arms (all had it), but the level reached at depth 9 says little about the brain itself.

**Fixed 2026-12-13** (`bar_loop.q`: the meta output is merged only after a step in which the meta-brain ran a cycle). Depth 6 is byte-identical before and after (3,000 bars) and the golden digests are unchanged; at depth 9 the output energy fell from 3.4 to 1.8 a bar, as the probe's `TRACE_FIXED=1` mode (§3, right-hand columns) predicted; `test_weights.q` has a regression test. Depth 9's level without the latch hasn't been measured yet (it's the base arm of the plan).

**A second loss, fixed 2026-12-25:** until then only every second meta cycle's output was read, so about 70% of its energy never reached the central brain, and in the 3-row brain outputs 2–4 had no way in. The meta-brain's shares below are therefore too low for today's brain, most of all at depth 3. `trace.q` follows the fixed loop. A first look at one brain trained after the fix (depth 3, open field, seed 401; output energy 1.84 against the run's 1.82): rewarded share 0.63 instead of 0.97, ties in 82% of bars, sight still wins 96% of them. So at depth 3 too, a good part of each reward now lands on energy that didn't move the cat. One brain only; the table needs measuring again.

## 3. How much of each bar's reward reaches the energy that moved the cat (Measured)

Mean over 8 brains each. **Rewarded share**: of the distinct synapses used in a bar (what that bar's direct reward strengthens), the share that carried a unit leaving by the winning slot that bar. **Uses by**: shares of the bar's synapse uses by where their unit went. **Ties**: bars where two or more slots shared the largest output (the lowest slot then wins). **Vision won**: bars where a vision unit left by the winning slot. **Meta**: share of uses made by units that entered from the meta-brain.

| Brain | Rewarded share | Uses: winning slot | Uses: another slot | Uses: still inside | Ties | Vision won | Meta uses | Rewarded share, no latch | Meta uses, no latch |
|---|---|---|---|---|---|---|---|---|---|
| Depth 3, Phase D on | 0.97 | 0.95 | 0.01 | 0.04 | 0.02 | 1.00 | 0.00 | same | same |
| Depth 3, Phase D off | 0.93 | 0.89 | 0.04 | 0.07 | 0.09 | 1.00 | 0.01 | same | same |
| Depth 3, untrained | 0.63 | 0.55 | 0.17 | 0.28 | 0.33 | 0.96 | 0.07 | same | same |
| Depth 6, on | 0.76 | 0.74 | 0.24 | 0.02 | 0.80 | 0.97 | 0.29 | same | same |
| Depth 6, off | 0.73 | 0.70 | 0.26 | 0.04 | 0.80 | 0.95 | 0.31 | same | same |
| Depth 6, untrained | 0.44 | 0.41 | 0.26 | 0.32 | 0.64 | 0.73 | 0.30 | same | same |
| Depth 9, on | 0.41 | 0.38 | 0.61 | 0.02 | 0.86 | 0.80 | 0.68 | 0.65 | 0.38 |
| Depth 9, off | 0.47 | 0.44 | 0.55 | 0.02 | 0.91 | 0.82 | 0.59 | 0.66 | 0.35 |
| Depth 9, untrained | 0.20 | 0.19 | 0.56 | 0.25 | 0.90 | 0.48 | 0.76 | 0.41 | 0.35 |

What it says:

1. **In today's trained brain, credit within a bar is already nearly exact.** One vision unit enters a bar, crosses the brain within the bar and moves the cat; 93–97% of what the bar's reward strengthens carried it. A per-bar energy trace can't add much at depth 3. (This refutes the guess I gave the user before measuring, that most rewarded synapses at depth 3 didn't cause the move.)
2. **In deeper brains a large part of each reward lands on the meta-brain's energy.** Its units enter the central brain's right column, cross the lower rows and leave by other slots. At depth 6, 24–26% of a bar's uses carried energy to a losing slot; at depth 9, 55–61% with the latch and about 33% without. That energy carries no information about the mouse, yet every direct reward and punishment, the catch boost and the strategic term strengthen or weaken its routes as if it had moved the cat. That's pure noise in the lower central rows: the rows every slice's path must cross.
3. **Most moves at depth 6 and 9 are decided by a tie.** With a vision unit and one or more meta units each reaching a slot, 80–91% of bars have a tie, and the lowest slot wins. Vision still wins most of them (95–97% at depth 6; 80–82% at depth 9 with the latch, 91–94% without) because the meta energy leaves on the right, but in 3–20% of bars the meta energy alone chose the move.
4. Untrained brains of every depth are diluted (rewarded share 0.20–0.63), so early learning everywhere pays for the noise.

## 4. Time: how far back the energy and the approach go (Measured)

- **Energy rarely spans bars in a trained brain.** Of the synapse uses on the winning energy's whole path, only 1–12% were made in an earlier bar (trained, every depth; 32–42% untrained). So "reward 10 steps back" isn't needed to reach the energy that made a move: almost all of it is in the move's own bar.
- **It is needed for the approach.** The catch boost strengthens the last 20 bars equally. Before a catch at depth 3 those bars are almost all good moves (mean alignment 0.84–0.87; 0.2–1% moving away), and catches come every 8 bars, so the window spans two or three catches. At depth 9 catches come every 16–20 bars and 14–18% of the reinforced bars were moves **away** from the mouse (mean alignment 0.53–0.59). The boost strengthens those as much as the moves that got the cat there.

| Arm | Median bars between catches | Mean alignment, 20 bars before a catch | Share moving away | All bars: alignment / away |
|---|---|---|---|---|
| Depth 3, off | 8 | 0.84 | 0.010 | 0.83 / 0.013 |
| Depth 3, on | 8 | 0.87 | 0.002 | 0.86 / 0.003 |
| Depth 6, on | 8 | 0.86 | 0.004 | 0.86 / 0.004 |
| Depth 9, off | 20 | 0.53 | 0.179 | 0.40 / 0.254 |
| Depth 9, on | 16 | 0.59 | 0.142 | 0.49 / 0.198 |

## 5. What this means for the user's idea (Derived; Conjecture where marked)

The idea has two parts, and the measurements say where each one pays:

1. **A profile of where each bit of energy goes** (the energy trace). Today's rewards strengthen every route used; a trace lets them strengthen only the routes whose energy reached the winning slot, and treat energy that went elsewhere differently (no reward, or the opposite sign for energy that voted for a losing slot). At depth 3 it changes little (0.93–0.97 already). At depth 6 it removes about a quarter of each reward's noise, and at depth 9 about a third (no latch) to well over half (as run), all of it in the lower central rows where the slices' paths must separate. *Conjecture:* this is a large part of why depth 9 couldn't separate its slices' paths (CONSTANT_SCALING §9.1: conflicted traffic 0.56–0.68), because the meta energy's routes are rewarded and punished at random along with them.
2. **A history of where that energy went, rewarded by how much it helped.** Energy lineage barely spans bars, so the history is a history of *moves*: each bar's traced path together with how good its move was (its alignment with the mouse, or the distance it closed). On a catch, the endorphin rush reaches back over the approach, weighted by how much each move helped and fading with age, instead of 20 bars equally. At depth 3 the approach is already almost all good moves, so the gain is small there; at depth 9, 14–18% of what the boost strengthens today was a move away.
   *(2026-12-26: the user decided against weighting by direction: a move away can be the way to the mouse, round a wall for example. Every move of the hunt counts the same; `CREDIT_TRACE_PLAN.md` §2c.)*

Two more things the probe turned up, which the plan has to handle first or alongside:

- **The meta latch (§2)**, now fixed: every depth-9 level before 2026-12-13 has to be measured again.
- **The meta-brain's energy enters where it competes with vision for the move** (§3 point 3). The trace makes it visible but doesn't decide what it should do; whether the meta-brain should be able to move the cat on its own is a design question for the user (the meta-brain's role is the satiety drive, revival §2 point 9).

Phase D's spontaneity loss (CATCH_RATE_PLAN §6.8) isn't explained here; the trace leaves Hebb and the strategic term's undirected part untouched, so the plan tests spontaneity again rather than assuming it.
