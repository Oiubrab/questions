# Constants from the equations: how they scale with the brain

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

**What this is.** Tasks R.1 and R.2 of [CATCH_RATE_PLAN.md](../plans/completed/CATCH_RATE_PLAN.md) Phase R (2026-11-08): the analysis behind the user's principle that "the equations that created what is possible here should be built into any future runs of the brain … if I request a larger brain, some of these constants … should scale based on the mathematics automatically" (revival plan §2 point 10).

**Tested 2026-11-09** ([CATCH_RATE_PLAN.md](../plans/completed/CATCH_RATE_PLAN.md) §6.7, seeds 33–48): at 6 central rows the derived constants keep the 0.7 target (16/16 seeds) where today's fixed ones lose it (9/16), and re-learn far better. **At 9 rows the rules fail**: the derived 2 punish calls lock in at 0.35, worse than scaling the steps alone (0.47), and no arm reaches 0.7. Steps per bar (§2) is confirmed as the main size effect; the punish rule (§3) doesn't hold at that depth, for reasons not yet established.

**What this is not.** Not a test. Nothing here ran the simulator with a new setting. The only runs are existing configurations with learning off (`--central-rows N --no-learning`), to check the geometry calculation in §2.

Notation is as in [CATCH_RATE_ANALYSIS.md](CATCH_RATE_ANALYSIS.md) (its table at the top). New here:
- **S:** propagation steps per bar (12 today).
- **F(t):** the share of a vision unit's energy that has reached the outputter within t steps of entering.
- **K:** number of vision slices (8).
- **c:** catches per bar.

---

## 1. Which constants depend on what

Each reward is a multiplicative step, so the conditions are all in log-weight per route use. From `synapses.q` and `bar_loop.q` (Derived):

| Quantity | Per route use | Depends on |
|---|---|---|
| One punish call, P | λ (ln 1.25 + S ln(1/0.95)) | **S**, λ |
| One reinforce call | λ (ln 1.2 + S ln(1/0.95)) | **S**, λ |
| Strategic, C_strat | λ · ln 1.1 · scope · magnitude (when on) | meta-brain outputs: scope ≥ 20 bars, magnitude ≥ 1 |
| Catch boost, C_catch | λ · ln 1.5 · 20 · c | catch window (20 bars), catch rate |
| Hebb | ln(1 + h/W) | h, W; **not** λ |
| Relaxation | δ per bar; δK per slice visit | K |

**Brain size enters only through S, and S is fixed today.** Rows, columns and path length don't appear in any per-use condition. They matter through what a bar *is*: how much of the input's energy reaches the output within the bar's S steps. With S fixed, a bigger brain changes P, and therefore the separation condition and the re-learning limit, only indirectly, by changing what a bar's move responds to (§2).

λ cancels from the separation condition nP > C (both sides scale with it), but not from the re-learning limit ln(1 + h/F) > nP, because Hebb is additive and doesn't scale with λ.

## 2. What a bar is: steps per bar from the brain's geometry

An untrained brain's weights are all equal on average (initial 25–1000, uniform), so a unit's routing follows the direction bias alone. That chain (`.theory.chainG`, `chainMod`) gives the exit-time distribution of a vision unit exactly. In the modular brain, a unit leaving the sight brain enters the central brain and moves again in the same step, so one step is subtracted.

| Brain | Mean steps to exit | Median | F(12) | F(24) | Steps for 50% / 80% / 90% |
|---|---|---|---|---|---|
| Modular, central rows 2 | 10.0 | 8 | 0.76 | 0.97 | 8 / 13 / 17 |
| **Modular, central rows 3 (today)** | **12.7** | **11** | **0.60** | 0.94 | 11 / 17 / 21 |
| Modular, central rows 4 | 15.4 | 14 | 0.43 | 0.89 | 14 / 20 / 25 |
| Modular, central rows 6 | 20.6 | 19 | 0.15 | 0.74 | 19 / 27 / 32 |
| Modular, central rows 9 | 28.1 | 26 | 0.006 | 0.42 | 26 / 36 / 42 |
| Modular, central rows 12 | 35.5 | 34 | 0.000 | 0.15 | 34 / 44 / 51 |
| Single 6×12 | 14.7 | 13 | 0.48 | 0.90 | 13 / 19 / 24 |

**Check against the simulator (Measured, learning off, 4 seeds × 400 bars).** The untrained cat moves on 78%, 81%, 83% and 82% of bars at central rows 3, 4, 6 and 9, and the energy held in the brain at the end of a bar rises from 0.6 to 0.8, 1.4 and 2.3 units. The chain's mean residence at 9 rows is 28.1 steps = 2.3 bars, the same figure.

**What that means.** A deeper brain doesn't stop moving: energy is conserved, so in steady state one unit leaves per bar on average, whatever S is. What changes is **which input the move answers**. At 9 rows, under 1% of a bar's move comes from that bar's vision; the rest is input from one to three bars earlier. Rewards, though, go to the routes used *this* bar, and the reward is judged against the mouse's direction *now*. So credit is assigned to the wrong input. Today's brain is at F(12) = 0.60.

**Rule (Derived; calibrated to today).** Choose S so that a bar passes the same share of the input's energy as today's tested brain:

$$S = \min\{\,t : F(t) \ge F_{\text{today}}(12) = 0.599\,\}$$

It gives exactly 12 for today's brain, by construction. Other sizes: central rows 2 → 10, 4 → 15, 6 → 21, 9 → 29, 12 → 37; the single 6×12 brain → 15.

The meta-brain's 24 steps per bar and the step count in its rewards belong to its own (unchanged) 3×5 geometry, so they stay fixed when S changes.

## 3. Punish calls from the separation condition

A wrong route only falls if nP > C (CATCH_RATE_ANALYSIS §3.1). C must be bounded for every state the cat can reach without the meta-brain's say-so:
- **Strategic at its floor:** scope 20, magnitude 1, which is what the meta-brain outputs on about 94% of bars. If the meta-brain raises scope or magnitude, strategic can beat punishment; that is the meta-brain exercising its authority (revival §2 point 5), not a failure of the rule.
- **Catch boost at the best memoryless catch rate:** the scripted reactive cat's 126.5 per 1,000 bars in the open world (Measured, OBSTACLES_RESULTS). The brain is memoryless (§3.6 of the analysis), so it can't collect more catch boost than that for long. Walled worlds catch less, so the rule is conservative there.

**Since 2026-12-26** (one reward for a catch) the undirected gain is that reward alone, λ ln 1.5 = 0.101 for a route used once in a hunt, which gives 1 call and hebb 51 for today's brain. The rest of this section is `--catch-reward legacy`.

So C_ref = λ (20 ln 1.1 + 20 × 0.1265 × ln 1.5) = 0.733 at λ = 0.25, and

$$n = \min\{\,n : nP \ge m_{\text{sep}}\, C_{\text{ref}}\,\}$$

The margin m_sep is needed because n is an integer: with no margin, some sizes land on nP/C = 1.004 (central rows 2). **m_sep = 1.1** keeps every size at least 10% clear and gives today's 4.

| Brain | S | P | n | nP / C_ref |
|---|---|---|---|---|
| Central rows 2 | 10 | 0.184 | 5 | 1.26 |
| **Today (3)** | **12** | **0.210** | **4** | **1.14** |
| Central rows 4 | 15 | 0.248 | 4 | 1.35 |
| Central rows 6 | 21 | 0.325 | 3 | 1.33 |
| Central rows 9 | 29 | 0.428 | 2 | 1.17 |
| Central rows 12 | 37 | 0.530 | 2 | 1.45 |
| Single 6×12 | 15 | 0.248 | 4 | 1.35 |

Deeper brains need fewer calls, because each call is larger at larger S.

## 4. Hebb from the re-learning limit

Hebb must lift a punished route off the floor: ln(1 + h/F) > nP (analysis §3.2). The tested configuration (h = 250, F = 100, nP = 0.839) clears it by a factor ln 3.5 / 0.839 = 1.49. Keeping that margin, **m_h = 1.5**:

$$h = F\,\big(e^{\,m_h\, nP} - 1\big)$$

Today: h = 252 (against 250 tested). At other sizes: central rows 2 → 289, 4 → 342, 6 → 332, 9 → 261, 12 → 391; single brain → 343. This is where **the Hebbian number scales with the brain**, as the user asked. It is h rather than the floor that's derived, because the floor and the cap set the weight scale (cap ÷ floor = 20,000, which fixes the wall-trap escape time, analysis §3.7).

Hebb also depends on λ through P: at reward scale 1, h would be about 15,000. The two are no longer independent settings.

## 5. Relaxation

**Its name is relaxation since 2027-01-02** (the user; decay before, and in everything dated earlier): a disturbed system falling back to equilibrium by itself.

**No derivation yet for its value.** Relaxation ×0.5 was chosen from the model's sweeps because it restores deviation (analysis §3.4); the mechanism wasn't derived, and deviation's dependence on relaxation is steep (×0.5 → 0.33, ×2 → 0.005 in the model) with no closed form.

**What does scale:** a route serving one slice is used about once every K bars, so what relaxation does to it is δK per visit. Holding that at the tested value gives relaxation multiplier = 0.5 × 8/K. With today's 8 slices it stays 0.5 at every brain size; it would change with the vision plan's richer input.

**Not compensated:** longer paths in deeper brains have more decision points, so deviation per bar should rise with depth for the same per-step statistics (deviation = 1 − Π of the per-step shares). There's no rule for that; R.5 measures it.

## 6. What stays fixed, and why

- **Floor 100 and cap 2,000,000:** the weight scale; only ratios matter, and h is derived against them.
- **Strategic gate (3 catches in 200 bars), scope range, catch window, history depth:** time constants in bars, set by the task, not the brain's size.
- **Columns:** the brain is 12 columns wide with vision and outputs at columns 2–9; `--central-rows` is the only size control today. A wider brain would need new infrastructure; the rules above take any shape. *(2026-12-26: the central brain is 20 wide, with an entry cell and an output a direction for each of its two senses. With 3 rows the rules gave it the same values, 12 steps, 4 calls, hebb 252. Later that day it got 5 rows, one for each output of the reward brain: 17 steps, 3 calls, hebb 243. `--central-rows 6` now gives 20 steps, 3 calls, hebb 308, and fewer than 5 rows are refused.)*

## 7. R.2: why the gate arm can't re-learn

From the existing re-learning runs (`results/cr_rl_*_20261108`), Measured:

| Arm | Catches/1k after the leg reversal | Bars with strategic on | Alignment, last 1,500 bars of L180 |
|---|---|---|---|
| base | 49.3 | 90% | +0.50 |
| main | 43.9 | 77% (one seed 7%) | +0.49 |
| gate | 13.7 | **1%** | +0.13 |

**The gate locks itself shut.** Strategic needs 20 catches in 200 bars; after the reversal the cat catches about 3 in 200, so strategic stays off for the whole block, and hunting never gets good enough to switch it back on. Gate's slices settle at mixed values (+0.1 to +0.5) instead of resolving. It snaps back to 0.87 the moment the original world returns, so the old policy is kept, not lost.

**Why strategic being off stops re-learning isn't derived.** In the separation arithmetic, gate should un-learn old routes faster (net −0.63 per use against main's −0.36). One candidate, not tested: strategic is the only credit that reaches routes whose own bar wasn't rewarded, so newly found good routes grow more slowly without it. **Conclusion for Phase R:** a fixed catch-count gate is a trap during re-learning; the rules above don't use it.

**Also found:** in both main and gate, **slices 0 and 1 stay wrong after the reversal** in most seeds (main: 12% of slices below −0.3, nearly all slices 0–1). It is systematic, not seed noise, and it is what limits main's re-learning. The cause wasn't established then. **Found 2027-01-02:** they lie at the end of the strip. What a brain learns after the reversal is "everything sideways", and at the edge there is no sideways (`relearn` plan §1.5); with the strip's ends joined the directions come right.

## 8. Summary of the rules

| Constant | Rule | Today gives | Setting (margin) |
|---|---|---|---|
| Steps per bar S | smallest S with F(S) ≥ today's F(12) | 12 | none: calibrated to the tested brain |
| Punish calls n | smallest n with nP ≥ m_sep C_ref | 4 | m_sep = 1.1; c_ref = 0.1265 |
| Hebb h | F (e^(m_h nP) − 1) | 252 (tested 250) | m_h = 1.5 |
| Relaxation multiplier | 0.5 × 8/K | 0.5 | the tested per-visit value |
| Floor, cap | fixed weight scale | 100, 2,000,000 | |

**Predictions (for R.3 to fix):** at today's size the derived brain is the tested brain except h = 252, so it should perform the same. At central rows 6 and 9 the fixed constants (S = 12) leave the move answering stale input (F(12) = 0.15 and 0.006), so derived constants should beat fixed ones there, increasingly with depth.

---

## 9. Why the rules fail at 9 central rows (analysis, 2026-12-04)

The user's request (2026-12-04): "this needs to be scalable … some analysis as to why we're failing at 9 rows." This section measures the trained and untrained brains of the R.5 runs. Nothing here ran with a new setting: the untrained brains are the R.5 configurations at bar 0 (seeds 33–40). Tool: `scripts/model/depth.py` (modes: default, `share`, `rows`, `signal`). It uses the exact single-unit chain from the exported weights.

### 9.1 What the deep brain does wrong (Measured)

Means over 16 seeds (8 for untrained). *Conflicted* is the share of central-brain traffic on routes where at least 10% of the traffic is heading for a correct exit and at least 10% for a wrong one. *Iexit* is how much the exit slot tells you about the slice (3 bits = everything).

| Brain | Alignment (policy) | Step decisiveness | Conflicted traffic | Slices per route | Iexit, bits | Dominant-path merges (pairs) |
|---|---|---|---|---|---|---|
| Depth 3, untrained | 0.26 | 0.31 | 0.74 | 4.3 | 0.26 | 5.5 |
| Depth 3, derived | 0.88 | 0.93 | **0.12** | 1.9 | 2.14 | 2.7 |
| Depth 6, derived | 0.85 | 0.92 | **0.15** | 2.2 | 2.10 | 3.3 |
| Depth 6, fixed (12 steps) | 0.73 | 0.89 | 0.41 | 2.2 | 1.76 | 3.9 |
| Depth 9, untrained | 0.12 | 0.31 | 0.83 | 5.0 | 0.10 | 7.6 |
| Depth 9, derived | 0.48 | 0.78 | **0.67** | 3.2 | 1.02 | 6.5 |
| Depth 9, steps only (4 calls) | 0.58 | 0.81 | **0.68** | 3.1 | 1.19 | 4.8 |
| Depth 9, fixed | 0.35 | 0.77 | 0.56 | 3.2 | 0.53 | 6.5 |

**Learning at depths 3 and 6 separates the slices' paths: conflicted traffic falls from about 0.7 to 0.12–0.15. At depth 9 it doesn't, in any arm** (0.56–0.68). Slices' paths keep merging, and merged paths must exit at the same slot.

Row by row (derived arms; decisiveness = traffic-weighted share of the chosen route, I = slice information in the state):

| Central row | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 |
|---|---|---|---|---|---|---|---|---|---|
| Depth 3: decisiveness | 0.95 | 0.94 | 0.94 | | | | | | |
| Depth 3: I, bits | 2.25 | 2.16 | 2.14 | | | | | | |
| Depth 6: decisiveness | 0.94 | 0.93 | 0.95 | 0.93 | 0.90 | 0.87 | | | |
| Depth 6: I, bits | 2.22 | 2.17 | 2.11 | 2.08 | 2.08 | 2.05 | | | |
| Depth 9: decisiveness | 0.84 | 0.91 | 0.86 | 0.83 | 0.82 | 0.77 | 0.75 | 0.70 | 0.70 |
| Depth 9: I, bits | 1.76 | 1.69 | 1.57 | 1.52 | 1.41 | 1.27 | 1.25 | 1.14 | 1.07 |

At depth 9 every row is less decisive than at depth 3, getting worse further down, and slice information leaks steadily on the way down. Even the top row is worse (1.76 against 2.25 bits). So the failure isn't confined to the bottom of the brain.

### 9.2 The cause: the learning signal fades with the rows below a choice (Measured exactly; Derived)

A route choice is only rewarded differently from its alternatives if it changes where the unit exits. Below an undecided row, the unit's path is scrambled again, so the difference shrinks. On untrained brains (the state learning starts from), the traffic-weighted spread of expected direct reward across a state's route choices:

| Rows below the choice | 0 | 1 | 2 | 3 | 5 | 8 |
|---|---|---|---|---|---|---|
| Depth 3 | 0.364 | 0.186 | 0.141 | | | |
| Depth 6 | 0.407 | 0.219 | 0.159 | 0.128 | 0.091 | |
| Depth 9 | 0.399 | 0.221 | 0.169 | 0.138 | 0.111 | 0.067 |

At every depth this fits **a(m) ≈ (m + 1)^−0.83**, with m the number of central rows below the choice (top-to-bottom ratios 0.39, 0.22, 0.17 for depths 3, 6, 9; exponent 0.86, 0.84, 0.81). It's the brain's version of a vanishing gradient in a deep network.

The terms that don't depend on the outcome don't fade: Hebb, the strategic term, the catch boost and the noise of each reward step (analysis §3.1: "jump size per use is |D + C|"). So **the signal-to-noise ratio of a choice falls with the depth below it, while the undirected reinforcement that locks routes in (Pólya-urn, analysis §3.1) works at full strength at every row.** In a shallow brain the signal reaches the top choices before they lock in. In a deep brain the upper choices lock in mostly at random, and the lower rows then only ever see mixed traffic, which no route choice can serve: a state can't send two slices in different directions. The derived arm's plateau from bar 2,000–4,000 at 0.35 is that lock-in.

### 9.3 Where the Phase R rules go wrong

The punish rule (§3) asks that a wrong route lose more than the undirected gain, nP > C, per use. That assumes a route carries one slice's traffic, so its direct reward is either good or bad. At depth the condition must hold for the *decision*, and the decision only sees the attenuated difference, a(m) × (reward spread), against an unattenuated C. Since P grows with steps per bar, the rule cut n from 4 to 2 at depth 9 while the attenuation called for more. That fits the data: steps-only (4 calls) beats derived (2 calls) at depth 9 (0.47 against 0.34), and both work at depth 6, where learning removes the sharing.

**A corrected rule (Derived; not tested):** n = ⌈m_sep · C / (P · a_rel)⌉, with a_rel the top central row's signal relative to today's brain, computed at start-up from the same untrained chain `.scale` already builds. It gives n = 4 at depths 3, 6 and 9 (a_rel = 1, 0.65, 0.48). **On its own it can only be expected to reach the steps-only arm's 0.47 at depth 9, not 0.7:** that arm already has 4 calls and its conflicted traffic is still 0.68. Punishment can't fix a merged route, because punishing it hurts the slice it serves correctly as much as the one it doesn't.

### 9.4 The other two candidates (§6.7 of the plan)

- **Bigger reward steps at 29 steps per bar** (P and R about 2×): not separable from the existing runs. The attenuated signal is the same fraction of the step either way, so larger steps mean faster lock-in at the same signal-to-noise ratio. Plausible, untested.
- **10,000 bars too short:** not for the derived arm, which plateaued by bar 4,000. The steps-only arm was still climbing (0.37 → 0.47 over the last 4,000 bars), so a longer run would show whether it's slow or limited. Untested.

### 9.5 What a scalable fix has to do

The constants derived so far keep per-use balances fixed. **At depth the binding quantity is per-decision signal-to-noise against lock-in**, and that falls as a(m). Options (for a plan, the user's choice; none tested):

1. **Scale the punish calls by the attenuation** (the corrected rule in §9.3). Cheap, derived from the existing chain, and it can't hurt shallower brains (n stays 4). Expected to fix the "derived is worse than steps-only" part, not to reach 0.7.
2. **Slow the lock-in in proportion to depth:** scale the undirected noise (reward step size λ, and the Hebb and strategic jump per use) down by about a(m)², so a choice averages enough outcomes to read its attenuated signal before it locks. Hebb stays on (revival §2 point 7); only its size scales. The cost is slower learning, roughly 1/a² ≈ 4.4× at depth 9 if the scaling holds.
3. **Learn bottom-up:** the bottom rows have full signal. If upper rows stay plastic (weak lock-in, e.g. a lower cap or faster relaxation for rows far from the output) until the rows below them are decisive, the signal climbs row by row, as in layer-wise training. This is a depth-dependent rule per row, also derivable from a(m).
4. **Shorten the path structurally:** give deep brains routes that skip rows, the brain's version of skip connections. It removes the cause rather than compensating for it, but it changes the architecture, which is the user's decision, not a constant.

How the failure scales (Derived from §9.2): the signal at a choice halves each time (rows below + 1) grows 2.3-fold, since 2.3^−0.83 = 0.5. Going from depth 3 to 9 multiplies it by about 0.48 at the top of the central brain, and each further tripling of depth halves it again.

## 10. Learning that scales from the output (derivation for plan task R.7)

**The user (2026-12-04)**, choosing options 1 and 3 of §9.5, with 2 as tuning: "As the network becomes larger and larger, the correlation between input and output becomes smaller and smaller … Learning from the bottom up really it kind of solidifies this idea of output is most important. And learning should scale from there."

### 10.1 One mechanism for options 1, 2 and 3 (Derived)

Write a_r for the signal strength of row r: how much a choice in that row changes where the unit exits, relative to the row next to the output (a = 1 there).

**Separation per row (option 1).** §3's condition per use, nP ≥ m_sep C, becomes per decision **a_r n P ≥ m_sep C_r**: the decision sees the attenuated difference, against the full undirected gain. Instead of raising n for the whole brain, scale the undirected gain per row: **C_r = a_r C** keeps the bottom row's balance (where n is derived as in §3) at every row above it.

**Step size per row (option 2).** A route's log-weight moves λ_r (a_r s + ξ) per use, with s the signal and ξ outcome noise of unit size. It locks in once it has moved the log range L (ln(cap/floor) ≈ 9.9). The signal finishes that in T = L/(λ_r a_r s) uses; by then the noise has moved it λ_r √T. Signal dominates if λ_r √T < L, that is **λ_r < a_r s L**. So the largest safe step scales with a_r: **λ_r = λ a_r^γ with γ = 1.** Keeping the separation of 10.1 with the smaller step then needs **C_r = C a_r^(1+γ)** (C contains λ). γ is the tuning setting the user asked for: γ = 0 is option 1 alone.

**Bottom-up (option 3).** Measure a_r live from the current weights rather than once from the untrained brain. At the start only the rows near the output have signal. As they become decisive, choices above them start to lead to distinct exits, so their a_r rises and they get full-strength learning: learning climbs from the output row by row. In a fully trained brain a_r → 1 wherever the rows below are decisive.

**Hebb stays at full strength in every row.** The re-learning limit (§4, analysis §3.2) concerns a route at the floor that is punished whenever it's used. Its punishment isn't attenuated, so Hebb can't be either. Near the cap Hebb's gain is negligible (analysis ledger: +0.004 per use on bad routes), so it isn't what locks routes in; C and the step noise are.

### 10.2 Measuring a_r live (Derived)

For a state k (cell, incoming direction) with valid routes o, let h_o be the exit distribution after taking o (from the absorbing chain of the current weights, as in `depth.py`; an exiting route is a point mass on its slot). The state's **sensitivity** is the bias-weighted mean total-variation distance between the exit distributions of two different choices:

$$\sigma_k = \frac{\sum_{o \ne o'} b_o b_{o'}\, \mathrm{TV}(h_o, h_{o'})}{\sum_{o \ne o'} b_o b_{o'}}$$

It depends on the rows below, not on how decided state k itself is. So it measures readiness, unlike the signal spread of §9.2, which collapses once a state is decided. a_r is σ averaged over the row, weighted by the current traffic from vision (touch rows: evenly over their states), and divided by the same quantity for the bottom central row. The sight rows sit above the central brain in the joint chain, so they get the smallest a_r.

For the sight and touch brains, a route that leaves the brain leads to the central brain's exit distribution from the state it enters (not a point mass on the sensory brain's own slot, which would give their bottom rows a ≈ 1).

**The two open checks (Measured, 2026-12-13; `.scale.rowSignal`, `depth.py sens`):**
- At bar 0, a_r reproduces the §9.2 attenuation: the central rows' profile correlates 0.999, 0.996 and 0.994 with it at depths 3, 6 and 9 (8 untrained brains each).
- Trained brains (R.5, 16 each) don't reach 1 in their upper rows:

| Brain | Sight rows | Touch rows | Central rows, top → bottom |
|---|---|---|---|
| Depth 3, untrained | 0.21, 0.19, 0.25 | 0.16, 0.17, 0.23 | 0.38, 0.47, 1 |
| Depth 3, derived (trained) | 0.75, 0.68, 0.76 | 0.21, 0.23, 0.35 | 0.80, 0.78, 1 |
| Depth 6, derived | 0.71, 0.66, 0.69 | 0.19, 0.21, 0.32 | 0.73, 0.75, 0.73, 0.74, 0.74, 1 |
| Depth 9, derived | 0.47, 0.45, 0.47 | 0.16, 0.17, 0.26 | 0.55, 0.52, 0.52, 0.52, 0.55, 0.62, 0.65, 0.70, 1 |

So with γ = 1 today's brain changes noticeably: about 20–30% smaller directed steps in its upper rows once trained (35–50% smaller undirected boosts), and 2–5× slower learning there at first. The touch rows stay low because in the open world they carry no input.

## 11. The size of a lesson (2026-12-27, brain-sizes plan S.9)

The Fortran brain gave a lesson a log-step that grew with the steps of a bar: $N\,|\ln \text{STEP\_MULT}|$ plus a constant, with $N$ always 12. The derived steps of §2 made $N$ grow with depth: at 100 rows a bar has 232 steps, and one lesson moved a weight by a log-step of 12, enough to take it from the floor to the cap at once. One move could undo whatever a route had learned.

**Rule (Measured).** A lesson is as large at every depth as in a brain of 15 steps, which is today's (`.scale.LESSON_STEPS`; `--lesson-steps N`, or `bar` for the old rule).

| Central brain | Steps a bar | Aim in the open, lessons that grow | Lessons of a fixed size |
|---|---|---|---|
| 44 × 5 (today) | 15 | 0.84 | the same |
| 44 × 16 | 36 | 0.80 | 0.88 |
| 44 × 32 | 72 | 0.71 | 0.88 |
| 44 × 100 | 232 | 0.43 | 0.86 |
| 108 × 100 | 231 | 0.66 | 0.90 |

Eight cats a cell, last quarter of 16,000 moves; 108 × 100 confirmed on 16 fresh pairs (the plan's log). So much of what looked like depth breaking learning, in §9 too, may have been this; the depths of §9 haven't been measured again. Among walls narrow brains still learned less the deeper they were, but that was before the wall's lesson was fixed ([BRAIN_SIZES.md](BRAIN_SIZES.md) §3).
