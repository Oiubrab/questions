# Plan: rewards that follow the energy (the brain's profile and its history)

> **Status (2026-12-13): planned, not started (on branch `credit-trace`).** Analysis done: [CREDIT_ASSIGNMENT.md](../../researchNotes/CREDIT_ASSIGNMENT.md). **Updated 2026-12-26:** the reward brain's energy now arrives in full (viewer plan, last log entries), which changes §1 for today's brain and adds §2b, task C.11 and decision 11. Nothing in §5 is built. The predictions in §3 were written before any run; tick a task only when its acceptance check passes, and add to the progress log (§8). Decisions in §7 belong to the user.

## 0. Goal

The user (2026-12-13): "what we need to do is have a much better profile of the brain sitting side by side with the brain, so that when we apply our reward functions, those functions can better represent the successes and failures of the brain in catching the mice … if you catch food and you eat it, you get a rush of endorphins that solidifies not just … the very action of putting the food to your mouth, but the action of getting to the food in the first place … not only do you need a comprehensive idea of like where each bit of energy goes in the brain, you also need a history of where that energy goes as well, so that a reward can reward, say, 10 steps back, and it can also reward all those energy steps that were more effective to get the cat to the goal."

Success, on fresh seeds 65–80:
1. **Depth 9 learns** (the scalability goal carried from CATCH_RATE_PLAN Phase D): epoch-5 alignment ≥ 0.7 in ≥ 14/16 seeds by 20,000 bars at `--central-rows 9`.
2. **Today's brain loses nothing**: depth 3 alignment, catches, spontaneity and re-learning no worse than the base arm, and no loss in the guard worlds (pillars, rooms, blink).
3. Spontaneity and re-learning no worse at any depth (the catch-rate plan's §0 condition).

## 1. Why (summary of the analysis)

From CREDIT_ASSIGNMENT.md, measured by replaying trained brains with an energy-lineage probe:

- **Today's rewards strengthen every synapse used, wherever its energy went.** In today's 3-row brain that's nearly right: one vision unit crosses the brain each bar and moves the cat, and 93–97% of what a bar's reward strengthens carried it.
  - **No longer true since 2026-12-25.** Until then about 70% of the reward brain's energy was lost and never reached the central brain. Now one of its units enters nearly every bar. In the one brain looked at since (3 rows, open field), the rewarded share is **0.63**, 82% of bars end in a tie, and sight still wins 96% of them. So the dilution below has come to depth 3 as well, and this plan has something to gain there. `REMEASURE_PLAN.md` M.2 (branch `remeasure`) measures it properly.
- **In deeper brains a large share of each reward lands on the meta-brain's energy**, which enters the central brain's right column and leaves by other slots. At depth 6 about a quarter of a bar's synapse uses carried energy to a losing slot; at depth 9, a third (without the latch below) to more than half (as run). Those routes are rewarded and punished at random, in the lower central rows every slice's path must cross.
- **The approach before a catch** is rewarded equally over 20 bars. At depth 3 those bars are almost all good moves; at depth 9, 14–18% of them were moves away from the mouse.
- **A bug, now fixed** (2026-12-13): above 24 steps per bar (8+ central rows) the meta-brain's output latched on, so all five meta outputs fired every bar. Every depth-9 result before the fix (CATCH_RATE_PLAN §6.7 and §6.8) ran with it, so depth 9's real level is unknown until this plan's base arm measures it.
- Energy rarely spans bars in a trained brain (1–12% of the winning energy's path is from earlier bars), so the history the rewards need is a history of *moves*: each bar's traced path and how good its move was.

## 2. Design intent that applies

- **The user's principle goes into the default** (CLAUDE.md; revival §2): once built, rewards follow the energy by default, with a flag that restores today's rewards as the baseline. It gets revival §2 point 12.
- **Hebb stays unconditional** (revival §2 point 7): every use is reinforced whatever the trace says. The trace changes only the outcome-dependent rewards (direct, catch boost, strategic).
- **Constants come from the equations** (revival §2 point 10): the history's reach and fading are derived (from the catch interval and the history depth), not hand-tuned; any new number is a flag with a documented default.
- **The meta-brain's drive is satiety** (revival §2 point 9). The trace sees its energy; what that energy is allowed to do is §7 decision 4.
- **Rewards come from the brain's own senses, never from world truth** (user, 2026-12-13, while planning the Godot world: "a brain only interacts with the world through inputs and outputs"). Today's direct reward reads the true direction and distance to the mouse; §2a replaces that. The Godot world plan (VIEWER_UPLIFT_PLAN.md, branch `godot-world`) leaves rewards exactly as they are and only reports what the brain already uses; every reward change is made here.

## 2a. The reward from closing in and being close (user, 2026-12-13)

The user: "The cat's meta-brain should spike on proximity to the mouse as well as on movement … The big reward comes at eating, but that's going to need some modification to the historical record of the brain as it exists", which is this plan's history (C.2, C.4).

With S the separation between cat and mouse, a reward signal R that changes as

  **dR/dt = −dS/dt + g(S)**, with g larger the closer the cat is

(the user confirmed the signs: closing in and being near are rewarded). Over one move the first term is the distance closed, S before − S after; the second makes the same approach worth more near the mouse than far from it. **Eating stays the big reward**, and the history (C.4) carries it back over the approach that led to it. **Learning from eating stays** in every arm.

**What the brain needs to sense.** S is world truth unless the cat senses it: "how far away the mouse looks", sent by the world while the mouse is visible (in the Godot world, a sense in its snapshot). Analysis done while planning the Godot world (2026-12-13), carried here:
- With S sensed just before and after a move (S₀, S₁) and the distance the body moved (m), the law of cosines gives the move's exact cosine to the mouse, cos θ = (S₀² + m² − S₁²)/(2·S₀·m): today's direct-reward signal recovered from senses. It judges the move's consequence, so rotated legs or eyes (the re-learning worlds) are read correctly. The −dS/dt term needs only S₀ − S₁.
- Rejected alternatives: building the slice-to-move mapping into the reward (the brain is meant to learn it; re-learning becomes impossible); rewarding the mouse staying in the same slice (a 5-unit move at distance 30 turns the bearing by at most 9.5°, so it can't tell towards from away); eating only (removing tactical rewards measured at −49.5%, revival plan §6).
- Without a sensed S: no reward while the mouse is hidden (today's default, `--hidden-reward none`, already does this).
- The FLEE re-learning world flips the reward's sign with no change the cat can sense; under sense-derived rewards the world has to change instead (e.g. the mouse looks like a threat and bites), or FLEE is dropped. The dog's approach punishment becomes the same rule with an innate negative sign for the dog's label.

**Order of work.** Analysis and a write-up first (§7 decisions 7–10 answered), then predictions added to §3, then C.8–C.10. It builds on C.2's history; it doesn't wait for the rest of the trace.

## 2b. Whom to listen to: the brains' votes (added 2026-12-26)

The user, watching the cat hit a wall: "as soon as it hits the wall, it immediately runs away from the mouse … it's almost like there's … a cross term."

**Measured** (vision plan §8.3; 16 cats in pillars): sight, touch and the reward brain send units of the same size. The slot with the most units moves the cat, and a tie goes to the lowest slot number. Near a wall about 3.3 slots tie. A slot within 45 degrees of the mouse is among them 9 times in 10, and mostly loses: aim falls from 0.74 to −0.14 on the move after a hit. A wall *behind* the cat spoils its aim as much as one ahead.

**Fixed priorities aren't the answer** (scratch trial, 16 seeds). Sight sending 2 units with votes counted over the bar's steps gave +31% catches in pillars and −27% in the open field. Adding the votes as arrows (each slot's units × its direction, snapped to the nearest of the 8) lost in both. Why the first loses in the open isn't known.

**What this plan can do about it.** Today a good move strengthens every route used in the bar, the losers' too, so no sense ever earns its say. With C.3 only the winning unit's routes are strengthened. That alone doesn't make a sense *louder*: weights decide where a unit goes, not how much it counts. So something has to turn earned trust into weight in the vote (decision 11).

## 3. Pre-registered predictions (written 2026-12-13, before any run)

- **PC1. Depth 3:** the full trace (C.3 + C.4) is no worse than base: alignment CI lower bound above −0.03, ≥ 14/16 seeds ≥ 0.7, catches not significantly lower. A gain, if any, is small (the rewarded share is already 0.93–0.97).
  - *(2026-12-26: written when the rewarded share at depth 3 was 0.97. It stands as written; with the share now near 0.63 a larger gain is possible, and is not claimed.)*
- **PC2. Depth 9:** the trace on direct rewards (C.3) beats base by ≥ 0.05 at 10,000 bars, paired CI excluding 0, and conflicted traffic (CONSTANT_SCALING §9.1) falls below base's.
- **PC3. Depth 9:** adding the move history (C.4) beats the trace on direct rewards alone at 20,000 bars, and the share of away moves rewarded by the catch boost falls (it can't rise by construction, since it is weighted by move quality).
- **PC4. Depth 9 at 20,000 bars:** the full trace reaches ≥ 14/16 seeds ≥ 0.7. This is the target, and I'm not confident it will pass.
- **PC5. Spontaneity and re-learning:** weights-only deviation at depth 3 not below base's (Hebb is untouched); runs missing 0.6 after the leg reversal no more than base at depths 3 and 6.
- **PC6. Guard worlds at depth 3:** no significant loss in catches or alignment in pillars, rooms or blink.
- **For C.11:** to be written once decision 11 is made, before any run. The measures: aim 1, 2 and 5 moves after a hit with the mouse in sight, and catches in pillars and in the open field.

## 4. Arms (C.6)

| Arm | Depths | What |
|---|---|---|
| base | 3, 6, 9 | today's rewards (`--credit usage`) |
| direct | 3, 6, 9 | the trace on the direct reward only (`--credit trace --credit-history off`) |
| full (default) | 3, 6, 9 | trace on direct rewards, catch boost and strategic, with the move history |
| full + Phase D off | 9 | the full trace with `--depth-scaling off` (whether Phase D still adds anything; §7 decision 5) |

Open world (depth 9 to 20,000 bars, scored at 10k and 20k), re-learning `A:10000,L180:5000,A:5000` at each depth, guard worlds at depth 3. Fresh seeds 65–80. Flag names are provisional until C.5.

## 5. Tasks

### The profile: an energy trace alongside the brain
- [ ] **C.1** Build the trace into the simulation: for each propagation move, record the unit (its lineage), the synapse(s) used and the step, for sight, touch and central (`q/modules/brain/trace.q`, namespace `.trace`; the logic of `q/programs/analysis/trace.q`, which stays as the reference). Per bar it yields three synapse sets: **winning** (used by units that left by the winning slot this bar), **losing** (units that left by another slot), **inside** (units still in the brain), plus each unit's origin (vision, touch, meta). Acceptance: propagation is unchanged (with the trace's consumers off, the golden digest is unchanged); on a replay with the same weights, seed and input, the simulator's three sets equal the probe's bar for bar; energy bookkeeping never loses a unit (test); cost at most 30% of run time at depth 9 (measured).
- [ ] **C.2** The history: a ring buffer beside `hist` holding each bar's winning set and the quality of its move, q_b = the move's alignment with the mouse (the cosine the direct reward already computes; §7 decision 3), and the bar number. Saved in the weights file like `hist`. Acceptance: tests for indexing (the `histSlot` rules) and save/load.

### Rewards that use it
- [ ] **C.3** Direct reward on the trace: the bar's reinforce or punish applies to the **winning** set; the **losing** set gets what §7 decision 1 says; the **inside** set gets its credit when its units leave (as part of that later bar's winning or losing set). Acceptance: tests that a synapse used only by energy that went to a losing slot isn't reinforced by a good move; the base arm (`--credit usage`) reproduces today's golden digest.
- [ ] **C.4** Catch boost and strategic on the history: on a catch, every stored bar's winning set within reach is strengthened by the boost × w(age) × max(0, q_b); strategic the same over its scope. w(age) fades over the reach; reach and fading derived from the history depth and the catch interval (C.4 derives them and writes them into CONSTANT_SCALING; no hand-tuned value). Acceptance: tests that an away move (q_b < 0) in the window gets no catch boost, and that the boost reaching back k bars equals the formula; derived constants printed and recorded.
- [ ] **C.5** Flags and default: `--credit usage|trace` (default trace once C.6 passes its guards; usage restores today's rewards), `--credit-history on|off`, plus any derived constant's override. Outputs: per bar the three sets' sizes and the vision/meta shares in a `credit_log.csv`. Tests for flags and bad values; revival §2 point 12; golden digest updated with the reason.

### Whom to listen to (§2b)
- [ ] **C.11** After C.3, so that its effect on the votes is known first. Settle the vote as decision 11 says; find out why "sight sends 2" loses in the open. *Accept:* aim on the second move after a hit at least 0.3 (−0.02 to 0.06 now), more catches in pillars, and no significant loss in the open field; 16 fresh paired seeds at the game's fine steps.

### The proximity-and-approach reward (§2a)
- [ ] **C.8** Analysis and write-up (no runs): what R does to learning at depth 3 against today's direct reward (expected sizes of the two terms per bar, on existing logs), where R enters (§7 decision 7), the form of g and dt (decisions 8–9), the sensed separation (decision 10), FLEE and the dog. Then predictions added to §3 before any run.
- [ ] **C.9** Build: the sensed separation as an input from the world; R and its use as decided; flags for every constant (documented defaults); the old direct reward kept as the baseline arm. Acceptance: tests for the rule's terms on hand-made moves (approach, retreat, sideways, near and far), and that the baseline arm reproduces the golden digest.
- [ ] **C.10** Test against today's reward and against the trace arms of §4 on fresh seeds; results in §6.

### Test
- [ ] **C.6** Driver `scripts/experiments/credit_experiment.sh` (as `depth_experiment.sh`), smoke run, then the arms of §4 on seeds 65–80.
- [ ] **C.7** Score against PC1–PC6, and report depth 9's level without the latch (base arm) against the latched D.4 arms; results in §6; re-run the probe (`scripts/probes/trace_depth.sh`) on the new brains to show the rewarded share and conflicted traffic; report to the user.

## 6. Results

(none yet)

## 7. Decisions for the user

1. **Energy that reached a losing slot**: when the move was good, should its routes get (a) nothing, (b) the opposite of the move's reward (it voted for a move the cat didn't make), or (c) the same as now? **Recommendation: (a)** to start; it removes the noise without adding a new signal whose effect on spontaneity is unknown. (b) can be an arm later.
2. **Energy still inside at the end of the bar**: credit it when it leaves, with the outcome of the bar it leaves in (recommended; it is 1–7% of a trained brain's uses), or ignore it.
3. **Move quality for the history**: the move's alignment with the mouse (recommended: already computed, the same signal the direct reward uses), the distance it closed, or time to the catch.
4. *(2026-12-26: now at every depth. It is what keeps the cat moving when it sees nothing, so "top" and "none" would have to keep that.)* **The meta-brain's energy can move the cat on its own** in 3–20% of bars at depths 6–9 (it reaches a slot and wins the tie). The trace will stop rewarding its routes for moves it didn't cause, but should it be able to drive the cat at all? Options: leave it (the trace handles the credit); enter it where it can't reach the outputs directly (`--meta-entry top|none` exist as experiments); or another design. This touches revival §2 point 9.
5. **Phase D (CATCH_RATE_PLAN §7 decision 9, carried here)**: it stays on as the default during this plan unless you say otherwise; the extra depth-9 arm shows whether it still helps once rewards follow the energy.
6. **Default**: this is your principle for how rewards should work, so by CLAUDE.md it becomes the default once built, with `--credit usage` as the baseline. Confirm, or keep it as an experiment until C.7.
7. **Where R goes.** The user said the meta-brain should *spike* on it. (a) R is an input to the reward (meta) brain, as satiety is now, and learning in the primary brain is shaped by the meta-brain's output; (b) R is the direct teaching signal that strengthens or weakens the primary brain's routes each bar, replacing today's threshold-and-count rule; (c) both.
8. **The shape of g(S)**: for example 1/S, or rising linearly as S shrinks; and whether it applies only while the mouse is visible.
9. **The time step**: per brain bar, or per world time (in the Godot world's real time a slower brain covers less ground per bar, which ties R to latency).
10. **The sensed separation**: a new sense (how far away the mouse looks), reported by the world only while the mouse is visible; whether it also enters the neurons (the vision plan's question) or only the reward.
11. **How is a tie settled?** (§2b)
   - (a) By trust: each sense keeps a running record of how good the moves were that its units won, and ties go to the sense trusted most. Learned, and small; but it is a number beside the synapses.
   - (b) By the strength of the route: the unit that came by stronger synapses wins. It uses what the brain already has, and C.3 makes strength mean "this route made good moves".
   - (c) By chance (`--random-tie` exists; it cost 0.05 to 0.25 of aim when tested in the revival plan, §6 G.3(c)).
   - (d) Leave the lowest slot.

   **Recommendation: (b),** tried after C.3. The trace already knows which synapses each unit came by.

## 8. Progress log

- **2026-12-13.** The user proposed the idea after Phase D's results and asked for the analysis, a write-up and a plan. Analysis done (CREDIT_ASSIGNMENT.md; probe `q/programs/analysis/trace.q`, driver `scripts/probes/trace_depth.sh`): credit within a bar is nearly exact at depth 3, diluted by the meta-brain's energy at depths 6–9; the catch boost rewards away moves at depth 9; the meta latch bug found. Plan written with predictions PC0–PC6. Waiting on the user for §7 decisions and the go-ahead for C.1.
- **2026-12-13.** At the user's request (new rule: fix bugs when found, don't defer them to a plan) the meta latch was fixed directly (`bar_loop.q`: merge the meta output only after a step in which the meta-brain ran) and task C.0 and prediction PC0 removed. Checks: depth 6 byte-identical over 3,000 bars, golden digests unchanged, depth-9 output energy 1.8 a bar instead of 3.4 (as the probe's no-latch mode predicted), new regression test in `test_weights.q` (fails with the bug). The plan moved to `plans/future/` (not started).
- **2026-12-13.** Added §2a, tasks C.8–C.10 and decisions 7–10: the user's reward from closing in and being close (dR/dt = −dS/dt + g(S), the meta-brain spiking on it, eating the big reward carried back by the history), and the principle that rewards come from the brain's senses. Moved here from the Godot world plan, which now leaves rewards unchanged (the user: "any modification to the reward system should be made in the credit trace plan"). The sense-derived reward analysis (law of cosines, rejected alternatives, FLEE) came from that plan's G0.1 work. Not started.
- **2026-12-26.** The viewer plan's last fixes changed this plan's ground: the reward brain is heard in full, so most bars end in a tie and the rewarded share at depth 3 is near 0.63, not 0.97. Added the note in §1, §2b (the votes at a wall, moved here from what the user saw), C.11, decision 11 and a note at decision 4. Predictions PC1–PC6 are unchanged. Also since this plan was written: the q world is gone, so runs need `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps` to match its grain, and `bar_loop.q` is now `brain_side.q`. Merge `main` before starting. Not started.
