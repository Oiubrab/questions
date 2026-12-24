# Plan: raise the catch rate without losing spontaneity or re-learning

**Status (2026-12-13): completed, wrapped up as research at the user's request.** The main arm met the goal for today's brain (§6.6: 16/16 seeds ≥ 0.7) and is the default; Phase R (constants from the equations) and Phase D (learning that scales from the output) are built and on by default. Depth 9 stayed far from the target (§6.7, §6.8), and **every depth-9 level here ran with a bug** found and fixed afterwards: above 24 steps per bar the meta-brain's output latched on (researchNotes/CREDIT_ASSIGNMENT.md §2). Comparisons between arms at depth 9 are fair (all had it); the levels aren't. Open decisions 2, 3 and 9 carry to `CREDIT_TRACE_PLAN.md` (branch `credit-trace`), which continues the depth goal with the user's next idea: rewards that follow the energy.

**Original status (2026-11-08):** Stage 3 of the user's catch-rate course (analysis → assessment → **plan** → execute → test at 0.7). The analysis and assessment are [researchNotes/CATCH_RATE_ANALYSIS.md](../../researchNotes/CATCH_RATE_ANALYSIS.md): read its §1, §3.1–3.4 and §4.2 first.

**The user's choice (2026-11-08):** take the recommended route, raised punishment with the spontaneity controls (**P4 + floor 100 + decay ×0.5**), as the main candidate, with the performance gate (**G20 + P3 + floor 100 + decay ×0.5**) as a second arm. The model scripts go into the repo (`scripts/model/`).

**How to use this document:** tasks are checkboxes (`[ ]` not started, `[~]` partly done, `[x]` done and verified). Tick `[x]` only after the acceptance check passes, with the date and what was verified. Append every session's work to the Progress Log (§8). The decisions in §7 belong to the user: ask, don't choose. Every claim needs a paired multi-seed comparison; never conclude from one seed.

---

## 0. Goal

> **The user (2026-11-07):** "how to increase the catch rate without losing this spontaneity and capacity to relearn."

Three conditions, all on fresh seeds 17–32 (seeds 1–16 are used up for this question; analysis Appendix):

1. **Catch rate and alignment.** The revival plan's §0 target: epoch-5 alignment (bars 8,001–10,000) **≥ 0.7 in ≥ 14 of 16 seeds** by 10,000 bars, in the open world. Catches per 1,000 bars above the baseline, paired.
2. **Spontaneity kept.** On the trained weights, the per-bar chance of leaving the dominant path (median "deviation") and the availability of alternatives ("alt. share") are **not below the baseline's**.
3. **Re-learning kept.** After a leg reversal (G.4, `A:10000,L180:5000,A:5000`), at least as many runs regain 0.6 alignment within the 5,000-bar L180 leg as the baseline, and the return to A is no slower.

Walled and blinking worlds are not part of the 0.7 target, but the north star needs both halves, so they are a **guard** (task E.4): a significant loss there is reported to the user before anything becomes a default.

## 1. Why these changes (summary of the analysis)

- **Separation condition (Derived).** A wrong route only falls if its punishment beats the reinforcement every used route gets regardless of outcome: nP > C. Today nP ≈ 0.21 (one punish call, and none at all before bar 2,001) against C ≈ 0.64 (strategic 0.48 + catch boost 0.16), so even a slot pointing away from the mouse gains weight. Policies lock in by bar 500 and never correct.
- **P4** (4 punish calls for neutral and bad moves, from bar 1) gives nP ≈ 0.84 > C, with strategic and the catch boost untouched.
- **G20 + P3** makes strategic reinforcement conditional on hunting going well (≥ 20 catches in the last 200 bars, against 3 today), so it stops cancelling punishment while the policy is still poor.
- **Separation costs spontaneity**: wrong routes are pushed to the floor and stay there. **Decay ×0.5** restores moment-to-moment deviation; **floor 100** makes floored alternatives more available. The floor must respect the re-learning limit ln(1 + h/F) > nP (h = 250, nP = 0.84: F < 190; F = 100 gives ln 3.5 = 1.25 > 0.84; F = 250 gives ln 2 = 0.69 < 0.84 and fails, as the model confirmed).

## 2. Design intent that applies (revival plan §2)

- The core mechanism is unchanged: usage-weighted probabilistic routing of conserved energy, rewards as multiplicative steps, decay.
- **Unconditional usage reinforcement stays at Hebb 250** (point 7). Nothing here touches it.
- **The meta-brain and the strategic term stay.** The main arm leaves strategic and the catch boost at full strength; the gate arm keeps strategic at full strength when it is on.
- **No hard-coded values** (user, 2026-11-03): every new number is a flag with a documented default that reproduces today's behaviour exactly (golden digest unchanged).
- **Flags are for experiments.** If an arm passes, making it the default is the user's decision (§7 decision 1); until then everything is opt-in.

## 3. Pre-registered predictions (written before any simulator run)

From the model (CATCH_RATE_ANALYSIS §4.2). Each pair is noisy, noise-free; the real brain sat between them at baseline. **Only direction and rank are claimed, not levels.**

| Arm | Alignment | Catches/1k | Seeds ≥ 0.7 | Deviation (median) | Alt. share | L180 missing 0.6 | L180 bars to 0.6 | Back to A, bars |
|---|---|---|---|---|---|---|---|---|
| base (today) | 0.52, 0.77 | 60, 98 | 3.5, 13 | 0.146 | 4.8e-5 | 12, 6 | never, 1,065 | 2,880, 2,660 |
| P4 | 0.82, 0.87 | 107, 118 | 14.5, 16 | 0.054 | 2.4e-5 | 1, 0 | 1,055, 1,145 | 243, 304 |
| **main**: P4 + floor 100 + decay ×0.5 | 0.86, 0.87 | 112, 117 | 16, 16 | 0.203 | 1.5e-4 | 0, 0 | 2,360, 1,860 | 267, 357 |
| **gate**: G20 + P3 + floor 100 + decay ×0.5 | 0.84, 0.87 | 110, 118 | 15.5, 16 | 0.178 | 1.5e-4 | 0, 0 | 1,982, 2,140 | 343, 393 |

Real baseline on seeds 1–16 for reference: alignment 0.661, catches 79, 7/16 seeds ≥ 0.7; L180 missing 0.6 in 13/16 (earlier single-brain system).

**Directional predictions to check:**
- **D1.** main and gate both raise epoch-5 alignment and catches over base (paired CI excluding 0).
- **D2.** main and gate meet the §0 target (≥ 14/16 seeds ≥ 0.7).
- **D3.** P4 alone collapses deviation below base; adding floor 100 + decay ×0.5 (main) restores it to at least base.
- **D4.** main and gate miss 0.6 in the L180 leg in fewer runs than base; main recovers more slowly than P4 alone.
- **D5.** The returns to A are faster than base for all three changed arms.

If a prediction fails, the result stands and goes in §6; the model doesn't get tuned to fit it after the fact.

## 4. Arms and flags

| Arm | Flags (on top of the defaults) |
|---|---|
| base | none |
| P4 | `--punish-calls 4` |
| main | `--punish-calls 4 --floor 100 --weight-ratio 20000 --decay-mult 0.5` |
| gate | `--punish-calls 3 --strategic-gate 20 --floor 100 --weight-ratio 20000 --decay-mult 0.5` |

- `--punish-calls N`: neutral and bad moves both get N punish calls, from bar 1. Unset (default) keeps today's rule: bad moves 1 + 2 × epoch ÷ numEpochs calls, neutral moves 1 call from bar 2,001 (analysis §4.3 C).
- `--strategic-gate N`: strategic reinforcement needs at least N catches in the last 200 bars (default 3, today's rule).
- `--floor F`: the weight floor (default 25). Initial weights stay 25–1000 whatever the floor, as in the model (values below the floor rise to it at the first decay, bar 5).
- `--weight-ratio 20000` keeps the cap at 2,000,000 with floor 100 (cap = ratio × floor), as in the model.
- `--decay-mult D`: multiplies the primary brain's decay loss per period (default 1: 0.5–2% every 5 bars). The meta-brain's decay is unchanged, because the model didn't include it.

## 5. Tasks

### Stage 3: plan and tools
- [x] **T.1** Write this plan, with predictions fixed before any run. Move it to `plans/inProgress/`; update CLAUDE.md's status. *(2026-11-08: done; §3 written before any simulator run with the new flags)*
- [x] **T.2** Move the model into the repo: `scripts/model/` (the mean-field model, the kinematic model, the sweeps and tables behind the analysis, the weight export, the ledger probe), with a README saying what produced which table. Paths are relative to the repo; nothing in `results/`. Acceptance: `model.py` and `kin.py` import and reproduce the kinematic validation row (reactive cat ≈ 126 catches/1k, 0.90) from the repo copy. *(2026-11-08: done. `scripts/model/` with a README mapping each note table to its script; solved tables and exported weights copied to `results/model/` (gitignored). The repo copy gives 125.8 catches/1k and 0.897 for the reactive lookup, as in the note. The buggy `mf.py` was dropped; `model.py` is the fixed version. The ledger is kept as `probe/` hooks plus `make_probe.sh`, which rebuilds the hooked bar loop from the current one, rather than as a second copy of the simulator)*
- [x] **T.3** A weights-only spontaneity measure for any arm: export each seed's weights and compute deviation and alt. share with the model's `spont()` (the same definition as the analysis). Acceptance: on `o_open_brain_20261103` it reproduces the analysis's real-baseline figures, or the difference is explained. *(2026-11-08: done. `scripts/model/spont_arm.py`: mean deviation 0.212, range 0.000–0.545, alt. share 6.2e-5, exactly the note's figures. Note: the note's "real 0.212" is a mean; the real median is 0.198. §0 condition 2 is judged on both)*

### Stage 4: execute
- [x] **E.1** Flags `--punish-calls`, `--strategic-gate`, `--floor`, `--decay-mult` (§4), documented at the top of `cat_mouse.q`, in CLAUDE.md's flag list and in `summary.csv`. Acceptance: all tests pass; the golden digest is unchanged; `test_weights.q` covers each flag's parsing and rejection of bad values; a unit test shows `--decay-mult 0.5` halves the mean decay loss and `--floor` sets the floor. *(2026-11-08: done. All 48 test files pass, golden digest unchanged. test_weights.q: defaults and flags recorded in summary.csv, each flag changes learning, floor-100 weights stay in [100, 2,000,000] and some sit at 100, `--floor` leaves the initial weights unchanged, 9 bad values rejected. test_synapses.q: applyDecay = applyDecayBy with the defaults; mean loss 1.25% per period, halved at D = 0.5; a raised floor holds. Also: `.syn.INIT_MIN` keeps initial weights at 25–1000 whatever the floor; `--weight-ratio` now checks ratio × floor ≥ 1000 (the same as ratio ≥ 40 at floor 25))*
- [x] **E.2** A driver `scripts/experiments/catch_rate_experiment.sh` running the arms of §4 on seeds 17–32: open world 10,000 bars; re-learning `A:10000,L180:5000,A:5000`; walled guard. Acceptance: a smoke run (2 seeds, short bars) completes and the reports parse. *(2026-11-08: done. Seeds 901–902, 600 bars, every stage; target, compare, spontaneity, relearn and guard reports all parse; smoke results deleted. New report `q/programs/analysis/target_report.q` (last-epoch alignment, seeds at the target, paired CIs); on `o_open_brain_20261103` it gives 0.662, 7/16, 80.2 catches/1k, as recorded)*
- [x] **E.3** Open world and re-learning, all four arms, seeds 17–32. *(2026-11-08: done, §6.1–6.3)*
- [x] **E.4** Guard worlds: base, main and gate in pillars, rooms and blink 20:20, seeds 17–32, 10,000 bars, with `reactive` as the reference baseline. *(2026-11-08: done, §6.4: no loss in any world)*

### Stage 5: test
- [x] **S.1** Score §0's three conditions for main and gate; check D1–D5; write §6. Acceptance: every number in §6 traces to a report file in `results/`. *(2026-11-08: done; every §6 number is from `results/cr_report_20261108/`)*
- [ ] **S.2** Report to the user, with the decisions in §7. Update the analysis note's §6 ("not established") and THEORY.md's tags only where a prediction was confirmed or refuted.

### Phase R: constants from the equations (user, 2026-11-08)

> **The user:** "the equations that created what is possible here should be built into any future runs of the brain … if I request a larger brain, some of these constants, like the punish metric there, or the Hebbian number, should scale based on the mathematics automatically, and that should be written into the code." (Revival plan §2 point 10.)

Same course as before: analysis, write-up, plan, execute, test. No simulator runs with new settings before R.3 exists.

- [x] **R.0** Make main the default (§7 decision 1). Acceptance: a default run is byte-identical to the explicit main run; legacy flags reproduce the old golden digest; tests pass; docs updated. *(2026-11-08: done. Seed 1, 20k bars: default and `--punish-calls 4 --floor 100 --weight-ratio 20000 --decay-mult 0.5` give identical weights and simulation logs. `--punish-calls legacy --floor 25 --decay-mult 1` restores the old default and reproduces its golden digest (checked in test_golden.q). Without `--weight-ratio` the cap now stays at 2,000,000 whatever the floor. New golden digest 5af7ecb8…; cat_mouse.q, CLAUDE.md and revival §2 (new point 10) updated; the experiment driver's arms now name all four settings)*
- [ ] **R.1** Analysis: for each constant the theory ties to the configuration (punish calls, floor, decay, cap, Hebb, steps per bar), the formula and what it depends on: steps per bar, strategic scope and magnitude, catch window, the task's catch-rate ceiling, path length and use rate through the brain, number of input slices. Derive the size-dependent quantities (path length, use rate) from the untrained brain's Markov chain (THEORY.md, `.theory.chain`), so the brain can measure its own geometry at start-up. Give decay a derivation instead of a sweep value. Written up in `researchNotes/CONSTANT_SCALING.md`. Measures existing runs and saved brains only.
- [ ] **R.2** Analysis: why the gate arm can't re-learn after the leg reversal (§6.3), from its existing logs and weights (§7 decision 5: investigate).
- [x] **R.3** Plan: the start-up rules and their margins, chosen so today's configuration gives (or nearly gives) 4 / 100 / ×0.5; predictions for other sizes, fixed before any run. *(2026-11-08: done, below)*

  **Rules (CONSTANT_SCALING.md §8), computed at start-up unless the constant's own flag is given:**

  | Constant | Rule | Flag that overrides it | Margin setting |
  |---|---|---|---|
  | Steps per bar S | smallest S with F(S) ≥ F(12) of the tested brain (modular, central rows 3), F from the bias-only chain of the requested brain | `--steps-per-bar` (new) | none |
  | Punish calls n | smallest n with nP(S) ≥ m_sep · C_ref, C_ref = λ(20 ln 1.1 + 20 c_ref ln 1.5) | `--punish-calls` | `--separation-margin` 1.1, `--catch-ref` 0.1265 |
  | Hebb h | round(F (e^(m_h nP) − 1)); with `--punish-calls legacy`, 250 | `--hebb` | `--hebb-margin` 1.5 |
  | Primary decay multiplier | 0.5 × 8 / K (K = vision slices) | `--decay-mult` | |
  | Floor, cap | 100, 2,000,000 (fixed weight scale) | `--floor`, `--weight-ratio` | |

  The meta-brain keeps 24 steps per bar (spread evenly over the primary steps) and its rewards keep the step count 12, whatever S is; at S = 12 both are exactly today's. The derived values are printed at start-up and recorded in summary.csv. Today's brain derives S 12, n 4, h 252, decay ×0.5: the tested configuration except h (250 → 252). The literals behind C_ref (strategic scope floor 20, catch window 20) become named constants used by both the rule and the bar loop.

  **R.5 arms**, open world 10,000 bars plus re-learning (`A:10000,L180:5000,A:5000`), fresh seeds 33–48:

  | Arm | Central rows | Flags | Derived S / n / h |
  |---|---|---|---|
  | c3_fixed | 3 | `--steps-per-bar 12 --punish-calls 4 --hebb 250` (the tested default) | |
  | c3_derived | 3 | none | 12 / 4 / 252 |
  | c6_fixed | 6 | `--steps-per-bar 12 --punish-calls 4 --hebb 250` | |
  | c6_steps | 6 | `--punish-calls 4 --hebb 250` (S derived only) | 21 / – / – |
  | c6_derived | 6 | none | 21 / 3 / 332 |
  | c9_fixed | 9 | `--steps-per-bar 12 --punish-calls 4 --hebb 250` | |
  | c9_steps | 9 | `--punish-calls 4 --hebb 250` | 29 / – / – |
  | c9_derived | 9 | none | 29 / 2 / 261 |

  **Predictions (fixed 2026-11-08, before any run):**
  - **PR1.** At central rows 3, derived and fixed don't differ (paired alignment CI includes 0).
  - **PR2.** At central rows 6 and 9, derived beats fixed on last-epoch alignment (paired CI excluding 0), and the gap is larger at 9 than at 6.
  - **PR3.** At central rows 6, derived meets the §0 target (≥ 14/16 seeds ≥ 0.7). At 9 no level is predicted.
  - **PR4.** Most of the gain at 6 and 9 comes from steps per bar: the steps-only arm is closer to derived than to fixed.
  - **PR5.** Deviation (weights-only) rises with depth for the derived arms, since paths are longer (CONSTANT_SCALING §5); no compensation is built in.
  - **PR6.** Re-learning after the leg reversal is no worse for derived than for fixed at each size.
- [x] **R.4** Execute: compute the constants at start-up from the configuration, print and record them in summary.csv; explicit flags still override. Tests: the rules give the expected values on today's brain and on hand-worked cases. *(2026-11-08: done. `q/modules/brain/scaling.q` (`.scale`): a cell-level bias-only chain (`exitCdf`) and the rules; `params.q` derives steps per bar, punish calls, Hebb and decay unless their flags are given, prints them and records `stepsPerBar` in summary.csv. New flags `--steps-per-bar`, `--separation-margin`, `--hebb-margin`, `--catch-ref`. The meta-brain keeps its own clock (24 cycles a bar spread over the steps; reward step count 12); the strategic and catch-window literals are named constants. **Refactor check:** with `--hebb 250` the new code reproduces the previous default byte for byte (seed 1, 20k bars), so the only change to today's default is Hebb 250 → 252 (new golden digest 3521e4e0…; legacy flags still give the old one). Tests: `test_scaling.q` (15: the exit chain equals `.theory`'s to 1e-12 for modular and single brains; S = 12, 10, 15, 21, 29 and 15 single; P, C, n, h by hand) and 9 more in test_weights.q (derived values recorded, central rows 6 gives 21 / 3 / 332, overrides, margin 2 gives 7 calls, bad values rejected). All 49 test files pass. `scripts/model/spont_any.py` measures spontaneity at any depth)*
- [~] **R.5** Test on other brain sizes (e.g. `--central-rows 6`, `--single-brain`, and any larger brain the infrastructure allows): derived constants against today's fixed ones, fresh seeds. Success: the derived constants keep the §0 conditions where fixed ones lose them, or match them where nothing should change. *(2026-11-09: run and scored, §6.7. Met at 6 central rows (derived 16/16 against fixed 9/16, re-learning far better); **not met at 9**, where the derived punishment (2 calls) loses to scaling the steps alone and no arm reaches 0.7. Open: the depth-9 failure, §6.7 candidates 1–3)*
- [x] **R.6** Analysis: why the rules fail at 9 central rows. *(2026-12-04: done, CONSTANT_SCALING §9. Learning separates slices' paths at depths 3 and 6 (conflicted traffic 0.12–0.15) but not at 9 (0.56–0.68, every arm). Cause: the learning signal a choice receives falls as (rows below + 1)^−0.83, measured exactly on untrained brains, while Hebb, the strategic term and step noise don't fade, so upper choices lock in at random. The punish rule assumed one slice per route; an attenuation-corrected rule gives 4 calls at every depth but can't reach 0.7 alone. Options in §9.5; measurements only, from R.5's weights and bar-0 brains)*
- [x] **R.7** Plan the scalable fix, once the user picks a route (§7 decision 7). *(2026-12-04: the user chose options 1 and 3 with 2 as tuning; derivation in CONSTANT_SCALING §10; plan below as Phase D)*

### Phase D: learning that scales from the output (user, 2026-12-04)

> **The user:** "As the network becomes larger and larger, the correlation between input and output becomes smaller and smaller … Learning from the bottom up really it kind of solidifies this idea of output is most important. And learning should scale from there."

**Design (CONSTANT_SCALING §10).** Every DEPTH_UPDATE bars, compute each primary row's signal strength a_r ∈ (0, 1] live from the current weights (sensitivity of its choices to where units exit, relative to the bottom central row). For routes in row r:
- direct rewards and punishments use reward scale λ · a_r^γ;
- the strategic term and catch boost use their log-steps × a_r^(1+γ);
- Hebb, decay, floor and cap are unchanged; punish calls n are derived as in Phase R (at the bottom row, where a = 1).

It is a design principle the user stated, so it is **built into the default** (CLAUDE.md), with `--depth-scaling off` restoring today's behaviour exactly as the baseline. New flags: `--depth-scaling on|off` (on), `--depth-gamma γ` (1, derived), `--depth-update N` (100 bars). a_r per row is recorded (mean over the run and at the end) in a new `depth_log.csv`.

**Tasks:**
- [x] **D.1** `.scale.sensitivity`: per-row a_r from weights (joint sight-central chain; touch rows from touch-central). Acceptance: on untrained brains at depths 3, 6 and 9 its row profile correlates ≥ 0.95 with the measured signal attenuation (CONSTANT_SCALING §9.2), bottom central row = 1, all values in (0, 1]; agrees with a Python reference in `depth.py` to 1e-9. Also report a_r on the trained depth-3 brains of R.5, before anything runs (the open check of §10.2).
  **Done 2026-12-13** as `.scale.rowSignal` (`q/modules/brain/scaling.q`; Python reference `depth.py sens`). Central rows' profile against the §9.2 attenuation on the untrained brains: correlation 0.999 / 0.996 / 0.994 at depths 3 / 6 / 9; bottom central row 1, all values in (0, 1]; q and Python agree on all 24 untrained brains to the 12 digits printed. One design fix on the way: a route leaving the sight or touch brain was first scored as a point mass on its own slot (which gave their bottom rows a ≈ 1); it now leads to the central brain's exit distribution from the entry state (CONSTANT_SCALING §10.2). The exact chain is solved by block elimination over rows (`.scale.btSolve`, same answer as the matrix inverse; a depth-9 measurement takes about 0.03 s instead of 0.9 s). **Trained brains (the open check):** depth 3 (R.5 derived) sight rows 0.68–0.76, touch 0.21–0.35, central 0.80 / 0.78 / 1; depth 9 central 0.52 … 0.70 / 1. Untrained depth 3 starts at 0.19–0.47. So the default changes today's brain: about 20–30% smaller directed steps in its upper rows once trained, and 2–5× slower learning there at first. Reported to the user; PD4 tests it.
- [x] **D.2** Per-index reward scaling: the reward functions take a per-route reward-scale vector; the bar loop rebuilds the row vectors every DEPTH_UPDATE bars. Acceptance: `--depth-scaling off` reproduces the current golden digest byte for byte; on changes learning; tests for the flags and their bad values; revival §2 gets point 11; the golden digest is updated for the new default.
  **Done 2026-12-13.** `.syn` gained per-row versions of the reinforce, punish, catch-boost and strategic updates (same random draws; tests show they equal the uniform versions when every row has the same scale). The bar loop measures a_r every DEPTH_UPDATE bars from bar 1 and uses it at every primary reward site (direct, neutral and bad moves, strategic, catch boost, the dog's contact and near-miss punishments). The policy-gradient update (`--pg-update`) and the meta-brain are not scaled. `--depth-scaling off` reproduces the previous golden digest (3521e4e0…) and a seed-1 20k-bar run byte for byte (weights and simulation log); the legacy flags with `--depth-scaling off` still give 3e7bda69…; new golden digest 29e19186…. Tests: `test_scaling.q` (+11), `test_weights.q` (flags, depth log, bad values), `test_golden.q`. One test changed for chance, not a break: the distractor mechanism test's seed-5 run meets the dog once in 400 bars under Phase R and not under Phase D (seeds 6 and 7 meet it 3 and 2 times), so that run is pinned to `--depth-scaling off`. Revival §2 point 11 added. `target_report.q --epoch N` scores an epoch other than the last.
- [x] **D.3** Driver `scripts/experiments/depth_experiment.sh` and smoke run. **Done 2026-12-13:** smoke on seeds 1–2 with shortened stages (2,000 bars; depth 9 to 10,000; re-learning A:600,L180:300,A:300; guard 400 bars): every report written (target, compare, spontaneity, re-learning, guard; depth 9 also scored at epoch 5). Smoke results deleted; no conclusions drawn from them.
- [x] **D.4** Run, fresh seeds 49–64. Open world and re-learning (`A:10000,L180:5000,A:5000`) at each depth; depth 9 open-world also to 20,000 bars, scored at 10k and 20k (smaller steps learn more slowly). Guard worlds (pillars, rooms, blink 20:20) at depth 3.

  | Arm | Depths | Flags |
  |---|---|---|
  | off | 3, 6, 9 | `--depth-scaling off` (the Phase R default) |
  | γ1 (default) | 3, 6, 9 | none |
  | γ0 | 9 | `--depth-gamma 0` (option 1 + 3 without the step-size change) |
  | γ0.5 | 9 | `--depth-gamma 0.5` |
  | steps4 | 9 | `--depth-scaling off --punish-calls 4` (R.5's best depth-9 arm) |

- [x] **D.5** Score against the predictions; write results; report to the user.

**Predictions (fixed 2026-12-04, before any run):**
- **PD1.** Depth 9: γ1 beats off on alignment at 10k bars (paired CI excluding 0) and conflicted traffic (CONSTANT_SCALING §9.1) falls below off's (0.67).
- **PD2.** Depth 9 at 20,000 bars: γ1 reaches ≥ 14/16 seeds ≥ 0.7. This is the scalability target; it may fail, and I'm not confident it will pass.
- **PD3.** Depth 9: γ1 learns more slowly than γ0 early (epoch 1 alignment lower) but ends higher at 20k.
- **PD4.** Depths 3 and 6: γ1 is no worse than off (alignment CI lower bound above −0.03, ≥ 14/16 seeds ≥ 0.7, catches not significantly lower).
- **PD5.** Re-learning after the leg reversal is no worse for γ1 than off at any depth; spontaneity (deviation) at depth 3 not below off's.
- **PD6.** Guard worlds at depth 3: no significant loss in pillars, rooms or blink.

If PD4–PD6 hold and PD1 holds, the new default stays even if PD2 fails, and the remaining depth gap goes back to analysis (option 4, skip routes, is the structural fallback). If PD4 or PD6 fails, that's a decision for the user.

## 6. Results

> **Bug fixed after these results (2026-12-13):** the direction reward judged a catch bar's move against the respawned mouse, so about one direct reward in eight (catches are ≈ 0.13 per bar) was rewarded or punished at random. Every result here that used direct rewards ran with the bug; arms without direct rewards (`--meta-only`) and scripted policies' learning are unaffected. Numbers aren't re-measured; comparisons between arms were made under the same bug. Found by a greedy-policy run (seed 5, 400 bars: 22 of 400 straight-at-the-mouse moves counted as away; 0 after the fix); regression test in `test_weights.q`.

**Run 2026-11-08**, seeds 17–32, every arm paired by seed. Reports in `results/cr_report_20261108/` (`open_target.txt`, `open_compare.txt`, `open_spontaneity.txt`, `relearn.txt`, `guard.txt`); driver `scripts/experiments/catch_rate_experiment.sh 20261108`.

### 6.1 Open world, 10,000 bars (§0 condition 1)

Epoch 5 (bars 8,001–10,000). Paired differences against base, with 95% bootstrap CIs.

| Arm | Mean alignment | Min | Seeds ≥ 0.7 | Catches/1k | Δ alignment (CI) | Δ catches/1k (CI) | Seeds better than base |
|---|---|---|---|---|---|---|---|
| base | 0.695 | 0.449 | 10/16 | 82.8 | | | |
| P4 | 0.832 | 0.729 | **16/16** | 106.5 | +0.137 (+0.091, +0.185) | +23.6 (+14.0, +33.7) | 15 |
| **main** | **0.853** | 0.790 | **16/16** | **114.1** | **+0.158 (+0.112, +0.209)** | **+31.3 (+21.3, +42.1)** | **16** |
| gate | 0.854 | 0.813 | **16/16** | 115.2 | +0.159 (+0.120, +0.205) | +32.3 (+24.4, +41.4) | 16 |

**The §0 target is met by all three changed arms: 16 of 16 seeds at ≥ 0.7, against 14 needed.** The worst main seed (0.790) is above base's mean. Base did better on these seeds than on seeds 1–16 (10/16 and 0.695, against 7/16 and 0.662); the comparison is paired, so that doesn't affect the differences.

The levels land inside the model's brackets (§3): alignment 0.82–0.87 predicted, 0.83–0.85 measured; catches 107–118 predicted, 106–115 measured.

### 6.2 Spontaneity, weights-only, at bar 10,000 (§0 condition 2)

| Arm | Deviation, median | Deviation, mean | Alt. share (geomean) | Δ mean deviation (CI) | Alt. share vs base |
|---|---|---|---|---|---|
| base | 0.207 | 0.219 | 6.4e-5 | | |
| P4 | 0.213 | 0.215 | 2.3e-4 | −0.004 (−0.093, +0.082) | ×3.7 (CI ×1.2 to ×12) |
| **main** | **0.329** | **0.316** | **4.5e-4** | **+0.097 (+0.009, +0.179)** | **×7.1 (CI ×3.5 to ×16)** |
| gate | 0.211 | 0.208 | 2.4e-4 | −0.011 (−0.073, +0.052) | ×3.8 (CI ×1.9 to ×9) |

**Main raises both measures of spontaneity, and the others keep deviation at base and raise alt. share.** All arms pass condition 2.

### 6.3 Re-learning, A:10,000 → L180:5,000 → A:5,000 (§0 condition 3)

| Arm | L180: runs missing 0.6 | L180: t06 median | L180: recovered level | Back to A: t06 median | Back to A: Δ t06 vs base (CI) | Back to A: recovered |
|---|---|---|---|---|---|---|
| base | 8/16 | 1,797 | 0.497 | 1,843 | | 0.678 |
| P4 | 8/16 | 2,582 | 0.405 | 769 | −433 (−969, +178) | 0.790 |
| **main** | **7/16** | 1,890 | 0.456 | **1,145** | −283 (−718, +192) | 0.715 |
| gate | **16/16** | never | **0.124** | 836 | −903 (−1,149, −638) | 0.872 |

(t06 medians include censored runs as not reached; L180 recovered level paired vs base: P4 −0.09 (−0.25, +0.08), main −0.04 (−0.18, +0.11), gate **−0.37 (−0.47, −0.27)**.)

- **Main passes condition 3**: as many runs regain 0.6 as base (9 against 8), the recovered level isn't significantly different, and the return to A is no slower (median 1,145 against 1,843 bars; CI includes 0).
- **Gate fails condition 3**: no run regains 0.6 after the leg reversal, and its recovered level is 0.37 below base. The cause is not established. It is not the floor condition (ln(1 + 250/100) = 1.25 > 3 × 0.21).
- **Re-learning did not improve**, which the model predicted it would (0–1 runs missing). The note said the model was optimistic on re-learning levels; this is larger than that caveat suggested.

### 6.4 Guard worlds, 10,000 bars (E.4)

Catches per 1,000 bars; paired difference in catches per run against base (CI).

| World | base | main | gate | reactive | main vs base | gate vs base |
|---|---|---|---|---|---|---|
| Pillars | 11.0 | 16.1 | 19.1 | 88.0 | **+46%** (+22, +78 per run) | **+74%** (+58, +105) |
| Rooms | 2.4 | 2.5 | 4.1 | 19.9 | +3%, ns (−10, +10) | **+71%** (+3, +28) |
| Blink 20:20 | 43.1 | 51.8 | 52.0 | 59.2 | **+20%** (+48, +124) | **+21%** (+43, +131) |

**No loss in any guard world; both arms gain in pillars and blink, and gate in rooms too.** Both still trail the memoryless reactive cat in all three, as before (OBSTACLES_RESULTS); visible alignment in blink rises (0.71 → 0.81) but hidden-bar behaviour doesn't change.

### 6.5 Predictions (§3)

| | Prediction | Outcome |
|---|---|---|
| D1 | main and gate raise alignment and catches, CI excluding 0 | **Confirmed** (both) |
| D2 | main and gate meet ≥ 14/16 at ≥ 0.7 | **Confirmed** (16/16 each; P4 too) |
| D3 | P4 collapses deviation; main restores it to at least base | **Half refuted.** P4 leaves deviation unchanged (0.213 vs 0.207). Main raises it above base: confirmed |
| D4 | main and gate miss 0.6 after L180 in fewer runs than base; main slower than P4 | **Refuted.** Main 7 vs 8 (no real change); gate 16 vs 8 (worse); main is not slower than P4 |
| D5 | returns to A faster than base for all three | **Direction confirmed** for all three medians; significant only for gate |

**What the model got right:** the separation condition's prediction that raising punishment lifts alignment and catches, at the size predicted, without weakening strategic; and that decay ×0.5 with floor 100 adds spontaneity. **What it got wrong:** re-learning (it predicted a large improvement; there is none for main and a failure for gate), and P4's cost to deviation (there is none on the real brain).

### 6.6 Verdict against §0

| Condition | main | gate | P4 |
|---|---|---|---|
| 1. ≥ 14/16 at ≥ 0.7, catches up | **Pass** (16/16, +38% catches) | Pass (16/16, +39%) | Pass (16/16, +29%) |
| 2. Spontaneity not below base | **Pass** (both measures up) | Pass (deviation equal, alt. share up) | Pass (deviation equal, alt. share up) |
| 3. Re-learning not worse | **Pass** (9 vs 8 recover; return to A no slower) | **Fail** (0 recover) | Pass (8 vs 8) |
| Guard worlds | No loss; +46% pillars, +20% blink | No loss; +21–74% | not run |

**Main meets all three conditions.** Whether it becomes the default is §7 decision 1.

### 6.7 Phase R: derived against fixed constants at three brain sizes (R.5)

> **Note (2026-12-13):** the depth-9 arms here ran with the meta-brain's output latched on (CREDIT_ASSIGNMENT.md §2; fixed 2026-12-13); depths 3 and 6 were not affected.

**Run 2026-11-08/09**, fresh seeds 33–48, open world 10,000 bars and re-learning `A:10000,L180:5000,A:5000`, each size paired against its own fixed arm (`--steps-per-bar 12 --punish-calls 4 --hebb 250`). Reports in `results/cr_report_r5_c3/`, `_c6/`, `_c9/`; spontaneity from `scripts/model/spont_any.py`.

| Central rows | Arm | S / n / h | Alignment (epoch 5) | Seeds ≥ 0.7 | Catches/1k | Δ alignment vs fixed (CI) | Deviation (median) | L180 missing 0.6 | L180 recovered, Δ vs fixed (CI) |
|---|---|---|---|---|---|---|---|---|---|
| 3 | fixed | 12 / 4 / 250 | 0.818 | 16/16 | 103.0 | | 0.332 | 13/16 | |
| 3 | derived | 12 / 4 / 252 | 0.851 | 16/16 | 110.3 | +0.033 (+0.008, +0.061) | 0.331 | 14/16 | −0.02 (−0.17, +0.13) |
| 6 | fixed | 12 / 4 / 250 | 0.697 | 9/16 | 82.6 | | 0.552 | 16/16 | |
| 6 | steps only | 21 / 4 / 250 | 0.819 | 15/16 | 111.9 | +0.122 (+0.046, +0.194) | 0.382 | 15/16 | +0.05 (−0.02, +0.18) |
| 6 | **derived** | **21 / 3 / 332** | **0.835** | **16/16** | **111.9** | **+0.137 (+0.075, +0.206)** | 0.473 | **4/16** | **+0.63 (+0.48, +0.76)** |
| 9 | fixed | 12 / 4 / 250 | 0.324 | 0/16 | 30.1 | | 0.909 | 16/16 | |
| 9 | steps only | 29 / 4 / 250 | **0.469** | 0/16 | **51.7** | **+0.145 (+0.032, +0.253)** | 0.829 | 16/16 | +0.08 (+0.06, +0.10) |
| 9 | derived | 29 / 2 / 261 | 0.344 | 0/16 | 32.6 | +0.020 (−0.100, +0.141) | 0.888 | 16/16 | +0.18 (+0.13, +0.23) |

Learning curves (mean alignment by epoch 1→5): at 6 rows, derived 0.67 → 0.83, fixed 0.28 → 0.70. At 9 rows, **derived plateaus at about 0.35 from epoch 2** (0.26, 0.35, 0.36, 0.36, 0.34), the lock-in signature of the original analysis, while fixed (0.08 → 0.32) and steps-only (0.20 → 0.47) are still climbing at bar 10,000.

**Predictions:**

| | Prediction | Outcome |
|---|---|---|
| PR1 | At 3 rows derived = fixed | **Refuted at face value** (+0.033, CI excluding 0). The only difference is hebb 252 vs 250; I don't believe that causes it. With divergent trajectories pairing removes little noise, and this is one of about ten comparisons in the test, so chance is the likely reason. Untested |
| PR2 | Derived beats fixed at 6 and 9, more at 9 | **Confirmed at 6** (+0.137). **Refuted at 9** (+0.020, ns) |
| PR3 | Derived meets ≥ 14/16 at 6 rows | **Confirmed** (16/16) |
| PR4 | Most of the gain comes from steps per bar | **Confirmed at 6** (steps-only 0.819 against derived 0.835 and fixed 0.697). At 9 steps-only is the best arm, and the derived punishment and Hebb *lose* most of its gain |
| PR5 | Deviation rises with depth for derived | **Confirmed**: medians 0.33, 0.47, 0.89 |
| PR6 | Re-learning no worse for derived | **Confirmed**, and much better at 6 rows (4/16 missing against 16/16) |

**Verdict.** At 6 central rows the derived constants do what the user asked: the fixed constants lose the §0 target (9/16) and the derived ones keep it (16/16), with better re-learning. **At 9 rows no arm comes close, and the derived punishment (2 calls) makes things worse than scaling the steps alone.** Why isn't established. Candidates for the next analysis, none tested:
1. **The common-mode bound misses something that grows with depth.** Central routes are shared by several slices, so their direct reward averages over slices while the common mode doesn't; the per-use separation condition assumes one slice per route. The early plateau fits a separation failure.
2. **One reward call's size grows with steps per bar** (P = λ(ln 1.25 + S ln(1/0.95))): at 29 steps a call is 2.0× today's, like doubling the reward scale, which the original analysis found noisier.
3. **10,000 bars may be too short** for a 9-row brain: two arms are still climbing.

### 6.8 Phase D: learning that scales from the output (D.4, seeds 49–64, 2026-12-13)

> **Note (2026-12-13, after this section was written):** the depth-9 runs here (and in §6.7) ran with the meta-brain's output latched on (CREDIT_ASSIGNMENT.md §2; fixed 2026-12-13): five extra units entered the central brain every bar. Depths 3 and 6 were not affected.

Reports: `results/cr_report_d4_c{3,6,9}/`. Each depth is paired against its own `--depth-scaling off` arm (the Phase R default). Alignment is the last-epoch mean (bars 8,001–10,000; depth 9 also at 18,001–20,000); bootstrap 95% CIs.

**Open world.**

| Depth | Arm | Alignment | Paired vs off (CI) | Seeds ≥ 0.7 | Catches /1k |
|---|---|---|---|---|---|
| 3 | off | 0.831 | | 16 | 106 |
| 3 | γ1 (default) | 0.863 | +0.032 (+0.013, +0.052) | 16 | 116 |
| 6 | off | 0.810 | | 16 | 110 |
| 6 | γ1 | 0.856 | +0.046 (+0.026, +0.068) | 16 | 118 |
| 9, 10k | off | 0.377 | | 0 | 37 |
| 9, 10k | γ1 | 0.452 | +0.076 (+0.022, +0.129) | 0 | 45 |
| 9, 10k | γ0 | 0.487 | +0.110 (+0.070, +0.147) | 0 | 50 |
| 9, 10k | γ0.5 | 0.490 | +0.113 (+0.065, +0.165) | 0 | 53 |
| 9, 10k | steps4 | 0.462 | +0.086 (+0.030, +0.139) | 0 | 51 |
| 9, 20k | off | 0.403 | | 0 | 39 |
| 9, 20k | γ1 | 0.512 | +0.109 (+0.070, +0.150) | 0 | 53 |
| 9, 20k | γ0 | 0.495 | +0.092 (+0.061, +0.126) | 0 | 50 |
| 9, 20k | γ0.5 | 0.490 | +0.087 (+0.035, +0.140) | 0 | 53 |
| 9, 20k | steps4 | 0.464 | +0.062 (+0.003, +0.124) | 0 | 53 |

Depth 9, alignment by epoch (2,000 bars each): off 0.25 0.36 0.39 0.37 0.38 0.39 0.42 0.40 0.41 0.40; γ1 0.26 0.43 0.47 0.46 0.45 0.48 0.49 0.50 0.51 0.51; γ0 0.27 0.44 0.47 0.49 0.49 0.47 0.49 0.49 0.49 0.50. γ1 minus γ0: epoch 1 −0.007 (−0.065, +0.048), epoch 5 −0.034 (−0.079, +0.006), epoch 10 +0.017 (−0.035, +0.070). Conflicted traffic (CONSTANT_SCALING §9.1) at 20k: off 0.60, γ1 0.37, γ0 0.41, steps4 0.62. Trained a_r at depth 9 (γ1): sight 0.56–0.61, central 0.49–0.66 above the bottom row.

**Spontaneity** (weights-only deviation, mean; paired vs off): depth 3 0.355 → 0.216 (−0.139; −0.197, −0.081); depth 6 0.530 → 0.298 (−0.232; −0.327, −0.119); depth 9 0.882 → 0.701 (−0.182; −0.249, −0.113). Phase D brings depth 3 back to about the pre-catch-rate base (median 0.207, §6.2).

**Re-learning** (A:10,000 → L180:5,000 → A:5,000): runs missing 0.6 after the leg reversal: depth 3 off 11/16, γ1 12/16; depth 6 off 6/16, γ1 11/16; depth 9 16/16 in every arm. Recovered level after L180, paired: depth 3 −0.048 (−0.233, +0.138); depth 6 −0.209 (−0.477, +0.097); depth 9 −0.037 (−0.093, +0.029). Back in world A: depth 6 +0.035 (+0.008, +0.068), depth 9 +0.113 (+0.055, +0.177).

**Guard worlds, depth 3** (catches in 10k bars, paired vs off): pillars 157 → 133 (−15%; CI −62.5, +15.7), rooms 23 → 28 (+19%; −3.7, +12.3), blink 527 → 513 (−3%; −47, +18.6). Alignment: pillars −0.030 (−0.100, +0.040), rooms −0.033 (−0.062, −0.003), blink −0.077 (−0.141, −0.018).

| Prediction | Result |
|---|---|
| PD1 Depth 9: γ1 beats off at 10k; conflicted traffic below off's | **Confirmed**: +0.076 (CI excludes 0); conflicted 0.37 against 0.60 |
| PD2 Depth 9 at 20k: ≥ 14/16 seeds ≥ 0.7 | **Refuted**: 0/16 (mean 0.512, still climbing about 0.01 per 2,000 bars) |
| PD3 γ1 slower than γ0 early, higher at 20k | **Refuted**: no difference at any point (all CIs include 0) |
| PD4 Depths 3 and 6 no worse | **Confirmed**, and better: +0.032 and +0.046, 16/16, catches up |
| PD5 Re-learning no worse; spontaneity at depth 3 not below off | **Refuted** for spontaneity (−0.139 at depth 3, down at every depth); re-learning not significantly worse, but worse in direction at depth 6 (11/16 against 6/16 missing 0.6) |
| PD6 Guard worlds: no significant loss | **Mixed**: catches, no significant loss in any world; alignment significantly lower in rooms (−0.033) and blink (−0.077) |

**Verdict.** Phase D does what it was built for in the open world: better alignment and catches at every depth and much less conflicted traffic at depth 9, but depth 9 stays far from the target (0.51). It costs spontaneity at every depth, back to about the level before the catch-rate plan, and somewhat re-learning and alignment in rooms and blink. That fails the plan's own condition (§0: "without losing spontaneity or re-learning"). Why spontaneity falls isn't established. A hypothesis, untested: in the upper rows the directed and strategic steps shrink while Hebb doesn't, so Hebb's rich-get-richer share grows there and routes lock in harder. Whether the default stays on is the user's decision (§7 decision 9).

## 7. Decisions for the user

1. ~~If main or gate passes, does it become the default?~~ **Answered (user, 2026-11-08): yes, main is the default (R.0), and its constants should come from the equations and scale with the brain (Phase R).**
2. **Today's punishment timing** (neutral off until bar 2,001; bad-move calls depending on the run length through `numEpochs`): `--punish-calls` replaces both. If a default changes, should the old timing go entirely?
3. **Decay ×0.5 on the primary brain only.** I applied it to the primary brain only, to match the model, which has no meta-brain. Should the meta-brain's decay follow?
4. ~~If the guard worlds show a loss~~: moot, none did (§6.4).
5. ~~The gate arm's re-learning failure~~ **Answered (user, 2026-11-08): investigate (R.2).**
6. ~~Depth 9 (§6.7): analyse first?~~ **Answered (user, 2026-12-04): yes, "this needs to be scalable".** Done as R.6 (CONSTANT_SCALING §9).
7. ~~Which route for a scalable fix?~~ **Answered (user, 2026-12-04): 1 and 3, with 2 as tuning.** Plan: Phase D.
8. **Phase D** builds the user's principle into the default with `--depth-scaling off` as the baseline (CLAUDE.md: principles aren't opt-in flags), so today's depth-3 brain changes too. PD4–PD6 guard against that. Hebb is left unscaled for the re-learning limit (CONSTANT_SCALING §10.1).
9. **Phase D's cost (§6.8): does it stay the default?** It raises open-world alignment at depths 3, 6 and 9 but lowers spontaneity at every depth (depth 3 back to about the pre-catch-rate level), with weaker re-learning at depth 6 and lower alignment in rooms and blink. Options: keep it on and analyse the spontaneity loss; turn it off by default until that's understood (the code stays); or keep it on and accept the cost.

## 8. Progress log

- **2026-11-08.** The user chose the main route (P4 + floor 100 + decay ×0.5) with the gate as a second arm, and asked for the model scripts in the repo. Plan written with predictions fixed (§3) before any simulator run.
- **2026-11-08.** T.2, T.3, E.1, E.2 done (details on each task). Also, at the user's request, defined every symbol in the analysis note (a notation table at the top, and inline at each equation). E.3 and E.4 started: `scripts/experiments/catch_rate_experiment.sh 20261108` (log `results/cr_run_20261108.log`, reports `results/cr_report_20261108/`).
- **2026-11-08.** E.3, E.4, S.1 done (§6). Main meets all three §0 conditions: 16/16 seeds ≥ 0.7 (mean 0.853 against base 0.695), catches +38%, spontaneity up, re-learning no worse, no loss in pillars, rooms or blink. Gate fails re-learning after the leg reversal (0/16), cause unknown. The model was right on the open world and wrong on re-learning. Waiting on the user for §7 decisions 1 and 5.
- **2026-11-08.** The user approved main as the default and asked for the constants to be derived from the equations so they scale with the brain (revival §2 point 10), and for the gate failure to be investigated. R.0 done (byte-identical default; legacy flags reproduce the old digest). Phase R added.
- **2026-11-08.** R.1 and R.2 done: `researchNotes/CONSTANT_SCALING.md`. Brain size enters the conditions only through steps per bar; a deeper brain at 12 steps keeps moving but on stale input (F(12) = 0.15 at 6 central rows, 0.006 at 9; simulator check agrees). Rules for S, n, h and decay derived; today's brain gives 12 / 4 / 252 / ×0.5. Gate arm: its catch-count gate stays shut for 99% of the reversed block, so strategic never returns. R.3 written with predictions PR1–PR6, fixed before any run.
- **2026-11-08.** R.4 done (details on the task). R.5 started: `scripts/experiments/scaling_experiment.sh r5` (central rows 3, 6, 9; seeds 33–48; reports `results/cr_report_r5_c*/`).

- **2026-11-09.** R.5 run and scored (§6.7): derived constants keep the §0 target at 6 central rows where fixed ones lose it (16/16 vs 9/16; re-learning 4/16 vs 16/16 missing). At 9 rows they fail: 2 punish calls plateau at 0.35 while steps-only climbs to 0.47. PR1 refuted at face value (+0.033 from hebb 252 vs 250, likely chance). Waiting on the user (§7 decision 6).
- **2026-12-04.** R.6 done (CONSTANT_SCALING §9, `scripts/model/depth.py`): depth-9 failure traced to a learning signal that fades with depth below each choice, against undirected reinforcement that doesn't. Waiting on the user for §7 decision 7.
- **2026-12-04.** The user chose options 1 and 3, with 2 as tuning. Derivation (CONSTANT_SCALING §10): all three become per-row scaling by a live signal strength a_r (directed steps × a^γ, undirected × a^(1+γ), γ = 1 derived; Hebb unchanged). Phase D planned with predictions PD1–PD6, fixed before any run; seeds 49–64.
- **2026-12-13.** The user said "run it". D.1–D.3 done (details on each task). Before any training run: trained depth-3 brains reach only 0.7–0.8 in their upper rows, so the default changes today's brain (told the user; PD4 tests it). D.4 started: `scripts/experiments/depth_experiment.sh d4` (seeds 49–64; reports `results/cr_report_d4_c*/`).
- **2026-12-13.** D.4 and D.5 done (§6.8). PD1 and PD4 confirmed; PD2, PD3 and PD5 refuted; PD6 mixed. Open world better at every depth, depth 9 still 0.51 (0/16). Spontaneity lower at every depth. Waiting on the user (§7 decision 9).
- **2026-12-13.** The user judged the depth-9 gain too small and proposed rewards that follow the energy (a profile of where each unit goes, and its history). Analysis: researchNotes/CREDIT_ASSIGNMENT.md, which also found the meta latch bug behind every depth-9 level here. Plan closed as research and moved to `plans/completed/`; the work continues in `CREDIT_TRACE_PLAN.md` (branch `credit-trace`) (decisions 2, 3 and 9 carried there; Phase D stays on by default meanwhile).
