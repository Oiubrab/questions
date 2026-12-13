# Plan: rewards that follow the energy (the brain's profile and its history)

> **Status (2026-12-13): planned, not started.** Analysis done: [CREDIT_ASSIGNMENT.md](../../researchNotes/CREDIT_ASSIGNMENT.md). Nothing in §5 is built. The predictions in §3 were written before any run; tick a task only when its acceptance check passes, and add to the progress log (§8). Decisions in §7 belong to the user.

## 0. Goal

The user (2026-12-13): "what we need to do is have a much better profile of the brain sitting side by side with the brain, so that when we apply our reward functions, those functions can better represent the successes and failures of the brain in catching the mice … if you catch food and you eat it, you get a rush of endorphins that solidifies not just … the very action of putting the food to your mouth, but the action of getting to the food in the first place … not only do you need a comprehensive idea of like where each bit of energy goes in the brain, you also need a history of where that energy goes as well, so that a reward can reward, say, 10 steps back, and it can also reward all those energy steps that were more effective to get the cat to the goal."

Success, on fresh seeds 65–80:
1. **Depth 9 learns** (the scalability goal carried from CATCH_RATE_PLAN Phase D): epoch-5 alignment ≥ 0.7 in ≥ 14/16 seeds by 20,000 bars at `--central-rows 9`.
2. **Today's brain loses nothing**: depth 3 alignment, catches, spontaneity and re-learning no worse than the base arm, and no loss in the guard worlds (pillars, rooms, blink).
3. Spontaneity and re-learning no worse at any depth (the catch-rate plan's §0 condition).

## 1. Why (summary of the analysis)

From CREDIT_ASSIGNMENT.md, measured by replaying trained brains with an energy-lineage probe:

- **Today's rewards strengthen every synapse used, wherever its energy went.** In today's 3-row brain that's nearly right: one vision unit crosses the brain each bar and moves the cat, and 93–97% of what a bar's reward strengthens carried it.
- **In deeper brains a large share of each reward lands on the meta-brain's energy**, which enters the central brain's right column and leaves by other slots. At depth 6 about a quarter of a bar's synapse uses carried energy to a losing slot; at depth 9, a third (without the latch below) to more than half (as run). Those routes are rewarded and punished at random, in the lower central rows every slice's path must cross.
- **The approach before a catch** is rewarded equally over 20 bars. At depth 3 those bars are almost all good moves; at depth 9, 14–18% of them were moves away from the mouse.
- **A bug**: above 24 steps per bar (8+ central rows) the meta-brain's output latches on, so all five meta outputs fire every bar. Every depth-9 result so far (CATCH_RATE_PLAN §6.7 and §6.8) ran with it.
- Energy rarely spans bars in a trained brain (1–12% of the winning energy's path is from earlier bars), so the history the rewards need is a history of *moves*: each bar's traced path and how good its move was.

## 2. Design intent that applies

- **The user's principle goes into the default** (CLAUDE.md; revival §2): once built, rewards follow the energy by default, with a flag that restores today's rewards as the baseline. It gets revival §2 point 12.
- **Hebb stays unconditional** (revival §2 point 7): every use is reinforced whatever the trace says. The trace changes only the outcome-dependent rewards (direct, catch boost, strategic).
- **Constants come from the equations** (revival §2 point 10): the history's reach and fading are derived (from the catch interval and the history depth), not hand-tuned; any new number is a flag with a documented default.
- **The meta-brain's drive is satiety** (revival §2 point 9). The trace sees its energy; what that energy is allowed to do is §7 decision 4.

## 3. Pre-registered predictions (written 2026-12-13, before any run)

- **PC0. The latch fix alone** (C.0) raises depth-9 alignment at 10,000 bars above D.4's latched arms (0.38 off, 0.45 Phase D on; unpaired, different seeds) by more than 0.05. Depths 3 and 6 are byte-identical before and after.
- **PC1. Depth 3:** the full trace (C.3 + C.4) is no worse than base: alignment CI lower bound above −0.03, ≥ 14/16 seeds ≥ 0.7, catches not significantly lower. A gain, if any, is small (the rewarded share is already 0.93–0.97).
- **PC2. Depth 9 (latch fixed):** the trace on direct rewards (C.3) beats base by ≥ 0.05 at 10,000 bars, paired CI excluding 0, and conflicted traffic (CONSTANT_SCALING §9.1) falls below base's.
- **PC3. Depth 9:** adding the move history (C.4) beats the trace on direct rewards alone at 20,000 bars, and the share of away moves rewarded by the catch boost falls (it can't rise by construction, since it is weighted by move quality).
- **PC4. Depth 9 at 20,000 bars:** the full trace reaches ≥ 14/16 seeds ≥ 0.7. This is the target, and I'm not confident it will pass.
- **PC5. Spontaneity and re-learning:** weights-only deviation at depth 3 not below base's (Hebb is untouched); runs missing 0.6 after the leg reversal no more than base at depths 3 and 6.
- **PC6. Guard worlds at depth 3:** no significant loss in catches or alignment in pillars, rooms or blink.

## 4. Arms (C.6)

| Arm | Depths | What |
|---|---|---|
| base | 3, 6, 9 | latch fixed, today's rewards (`--credit usage`) |
| direct | 3, 6, 9 | the trace on the direct reward only (`--credit trace --credit-history off`) |
| full (default) | 3, 6, 9 | trace on direct rewards, catch boost and strategic, with the move history |
| full + Phase D off | 9 | the full trace with `--depth-scaling off` (whether Phase D still adds anything; §7 decision 5) |

Open world (depth 9 to 20,000 bars, scored at 10k and 20k), re-learning `A:10000,L180:5000,A:5000` at each depth, guard worlds at depth 3. Fresh seeds 65–80. Flag names are provisional until C.5.

## 5. Tasks

### Fix first
- [ ] **C.0** Fix the meta latch: merge the meta output only after steps in which the meta-brain ran a cycle (or clear its outputter at the start of each bar; the two are equivalent for the bar's total). Acceptance: the golden digest (depth 3, 12 steps) and a depth-6 run are byte-identical before and after; a new test shows that at 29 steps an output slot that fired in one bar doesn't fire in the next without new energy; the probe's `TRACE_FIXED=1` mode and the fixed simulator agree on one depth-9 replay (same weights, seed and vision: same per-bar output energy). Note in CATCH_RATE_PLAN §6.7–6.8 that their depth-9 levels ran latched.

### The profile: an energy trace alongside the brain
- [ ] **C.1** Build the trace into the simulation: for each propagation move, record the unit (its lineage), the synapse(s) used and the step, for sight, touch and central (`q/modules/brain/trace.q`, namespace `.trace`; the logic of `q/programs/analysis/trace.q`, which stays as the reference). Per bar it yields three synapse sets: **winning** (used by units that left by the winning slot this bar), **losing** (units that left by another slot), **inside** (units still in the brain), plus each unit's origin (vision, touch, meta). Acceptance: propagation is unchanged (with the trace's consumers off, the golden digest is unchanged); on a replay with the same weights, seed and input, the simulator's three sets equal the probe's bar for bar; energy bookkeeping never loses a unit (test); cost at most 30% of run time at depth 9 (measured).
- [ ] **C.2** The history: a ring buffer beside `hist` holding each bar's winning set and the quality of its move, q_b = the move's alignment with the mouse (the cosine the direct reward already computes; §7 decision 3), and the bar number. Saved in the weights file like `hist`. Acceptance: tests for indexing (the `histSlot` rules) and save/load.

### Rewards that use it
- [ ] **C.3** Direct reward on the trace: the bar's reinforce or punish applies to the **winning** set; the **losing** set gets what §7 decision 1 says; the **inside** set gets its credit when its units leave (as part of that later bar's winning or losing set). Acceptance: tests that a synapse used only by energy that went to a losing slot isn't reinforced by a good move; the base arm (`--credit usage`) reproduces today's golden digest.
- [ ] **C.4** Catch boost and strategic on the history: on a catch, every stored bar's winning set within reach is strengthened by the boost × w(age) × max(0, q_b); strategic the same over its scope. w(age) fades over the reach; reach and fading derived from the history depth and the catch interval (C.4 derives them and writes them into CONSTANT_SCALING; no hand-tuned value). Acceptance: tests that an away move (q_b < 0) in the window gets no catch boost, and that the boost reaching back k bars equals the formula; derived constants printed and recorded.
- [ ] **C.5** Flags and default: `--credit usage|trace` (default trace once C.6 passes its guards; usage restores today's rewards), `--credit-history on|off`, plus any derived constant's override. Outputs: per bar the three sets' sizes and the vision/meta shares in a `credit_log.csv`. Tests for flags and bad values; revival §2 point 12; golden digest updated with the reason (C.0's verification first).

### Test
- [ ] **C.6** Driver `scripts/experiments/credit_experiment.sh` (as `depth_experiment.sh`), smoke run, then the arms of §4 on seeds 65–80.
- [ ] **C.7** Score against PC0–PC6; results in §6; re-run the probe (`scripts/probes/trace_depth.sh`) on the new brains to show the rewarded share and conflicted traffic; report to the user.

## 6. Results

(none yet)

## 7. Decisions for the user

1. **Energy that reached a losing slot**: when the move was good, should its routes get (a) nothing, (b) the opposite of the move's reward (it voted for a move the cat didn't make), or (c) the same as now? **Recommendation: (a)** to start; it removes the noise without adding a new signal whose effect on spontaneity is unknown. (b) can be an arm later.
2. **Energy still inside at the end of the bar**: credit it when it leaves, with the outcome of the bar it leaves in (recommended; it is 1–7% of a trained brain's uses), or ignore it.
3. **Move quality for the history**: the move's alignment with the mouse (recommended: already computed, the same signal the direct reward uses), the distance it closed, or time to the catch.
4. **The meta-brain's energy can move the cat on its own** in 3–20% of bars at depths 6–9 (it reaches a slot and wins the tie). The trace will stop rewarding its routes for moves it didn't cause, but should it be able to drive the cat at all? Options: leave it (the trace handles the credit); enter it where it can't reach the outputs directly (`--meta-entry top|none` exist as experiments); or another design. This touches revival §2 point 9.
5. **Phase D (CATCH_RATE_PLAN §7 decision 9, carried here)**: it stays on as the default during this plan unless you say otherwise; the extra depth-9 arm shows whether it still helps once rewards follow the energy.
6. **Default**: this is your principle for how rewards should work, so by CLAUDE.md it becomes the default once built, with `--credit usage` as the baseline. Confirm, or keep it as an experiment until C.7.

## 8. Progress log

- **2026-12-13.** The user proposed the idea after Phase D's results and asked for the analysis, a write-up and a plan. Analysis done (CREDIT_ASSIGNMENT.md; probe `q/programs/analysis/trace.q`, driver `scripts/probes/trace_depth.sh`): credit within a bar is nearly exact at depth 3, diluted by the meta-brain's energy at depths 6–9; the catch boost rewards away moves at depth 9; the meta latch bug found. Plan written with predictions PC0–PC6. Waiting on the user for §7 decisions and the go-ahead for C.0.
