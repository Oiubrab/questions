# CLAUDE.md — ForWhoseAdvantage / Questions
## The 5-minute limit on tests (user, 2026-12-28; it overrides every longer test written anywhere in this repo)
- **Every test finishes within 5 minutes.** The 5 minutes run from launch to answer and take in the whole batch: every arm, seed and rerun, and every batch run one after another to answer the same question.
- **Exception 1, the end of a plan,** to gather data on how effective the finished work is. This is rare, not a routine closing step: say what it adds that a short test can't show and how long it takes, and start it on the user's yes.
- **Exception 2, the user says yes to a longer test.** That yes covers that one test.
- **While building:** one test of about 30 seconds, look, change something. A few of these, about a minute and a half in all.
- **Before starting:** estimate the time, and cut cats, lengths, arms and worlds until it fits, keeping the changes halfway through a life.
- **While running:** stop at 5 minutes, or as soon as the answer is known.
- **Afterwards:** report a short test as a sign, then move on. When an idea fails, try a new one.
- **Why:** the project is building something that has never been done, so it lives on trying new ideas quickly, and hours of testing stop that. The first 5 minutes usually show what the hours would. The full fundamental experiments (about an hour an arm) and their short form (about 7 minutes) are both over this limit.

> **North star: build a general system that learns, where structure, strategy and creativity emerge from energy moving through the brain** (user, 2026-12-26). **The simple goal that drives it is catching the mouse:** the cat learns to head towards it, and to find it when it can't see it. Keep improving the simple goal, and keep the greater one in view: the mouse is there so that complexity and understanding can grow. **Judge every change by the two fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](researchNotes/FUNDAMENTAL_EXPERIMENTS.md); user, 2026-12-26: they "should be run for everything that we do here"): (1) **rising complexity**, more walls, mice and dogs step by step; (2) **conditions that change halfway through a life**, its own body included (legs turned: does it unlearn?). They show whether the cat copes with a complex world, finds strategies, and changes them when its world changes; a catch rate in one fixed world can't. In both, look at both goals: catches and aim (the open-world measures are in the [revival plan](plans/completed/REVIVAL_PLAN.md) §0, the hidden-mouse measures in the obstacles plan §3), and whether strategies form, settle and vary and activity lives in the brain (measures in the [credit-trace plan](plans/completed/CREDIT_TRACE_PLAN.md) §0). Where the two disagree, show the user both. Prefer simple, general rules of learning over rules that steer the cat's moves. The lab, the theory and the speed work are means to these goals, not ends in themselves.
>
> **Next: `BRAIN_SIZES_PLAN.md` (branch `brain-sizes`):** a central brain of 100 × 100 that learns, uses its room and keeps up with the game (the user, 2026-12-27); the half of credit trace that was left undone. After it, `REVERSE_PLAN.md` (branch `reverse`), the user's reverse output, and then `MEMORY_PLAN.md` (branch `memory`) is suggested, because the cat finds no new strategy when its world changes and forgets a mouse it can't see. The [vision plan](plans/completed/VISION_PLAN.md) (bodies, the wall's lesson, two eyes behind a flag) is completed; results in its §8.12. The [credit-trace plan](plans/completed/CREDIT_TRACE_PLAN.md) (rewards that follow the energy) is completed; results in its §6. The [catch-rate plan](plans/completed/CATCH_RATE_PLAN.md) is completed (analysis [CATCH_RATE_ANALYSIS.md](researchNotes/CATCH_RATE_ANALYSIS.md); Phases R and D in [CONSTANT_SCALING.md](researchNotes/CONSTANT_SCALING.md)). The obstacles plan is completed; [OBSTACLES_RESULTS.md](researchNotes/OBSTACLES_RESULTS.md) says what each element did in every world. Every plan has checkboxed tasks, results, decisions and a progress log: tick a task only after its acceptance check passes, append what you did to its Progress Log, and ask the user about the decisions in its decisions section rather than choosing. The completed [revival plan](plans/completed/REVIVAL_PLAN.md) holds the design intent (§2), the audit findings F1–F22 (§3) and every result so far (§6); read §2 and §6 too.

## The two fundamental experiments (every plan runs both)

Defined in [FUNDAMENTAL_EXPERIMENTS.md](researchNotes/FUNDAMENTAL_EXPERIMENTS.md): levels, changes, measures, and the reference results of the default brain.

1. **Rising complexity:** the same brain in worlds with more walls, more mice and more dogs, one step at a time. The result is the curve over the levels.
2. **Changing conditions:** halfway through a cat's life walls move, a dog comes or goes, mice become few, or its own legs are turned, so that what it knew is wrong (`STAGES=body`, added 2026-12-26). The result is how hard it is hit, how fast it adapts, and whether its strategy changes.

- **Every plan** has a task that runs both, with its predictions written first, and is completed once both are reported. Cut them to the 5-minute limit. A plan written before 2026-12-26 gets that task when it is started.
- **Other tests** (open field, guard worlds, probes) explain a result; these two decide it.
- **State (2026-12-26): built, and run on the default brain.** `scripts/experiments/fundamental.sh TAG` runs both for any set of arms (about an hour an arm since the two eyes; a short form for a small change, about 7 minutes: FUNDAMENTAL_EXPERIMENTS.md §4). The reference: score 0.71 in the open field, 0.37 with 6 walls, 0.06 once there is a dog.

## Project overview

A **q/kdb-x** simulation: a cat learns to hunt a mouse with grids of trinary neurons, using direction-dependent ("4D") synapses, energy-conserving propagation and reward-modulated route strengthening. Since 2026-11-02 the brain is **modular** (the user's design): two eyes with a sight brain each (3×100) and a touch brain (3×12) feed a central brain (5×44) whose output says which way the cat goes, a speed brain below it (3×57) says how fast, and a 3×5 **reward brain** (the meta-brain) reads the cat's satiety (starving … full), feeds the central brain and modulates a "strategic" reinforcement of past routes; its motivation is to be full.

**Branches:** each plan is worked on in its own branch, named after the plan, and merged into `main` when it is completed. The `reaction-dissaccociation` branch (spelt that way in git) was merged in PR #4; it tested whether tactical (per-move) rewards interfere with strategic (meta-brain) reinforcement.

**Plans:** one plan, one branch. A plan's branch holds that plan in `plans/current/` (only ever one file); `main` holds only `plans/completed/`. Read another branch's plan with `git show BRANCH:plans/current/NAME_PLAN.md`. The plan branches:

| Branch | Plan | State | What it is |
|---|---|---|---|
| `remeasure` | `REMEASURE_PLAN.md` | not started | the results that predate the reward brain's fix and walls that hurt, measured again; why rooms and corners are still hard |
| `brain-sizes` | `BRAIN_SIZES_PLAN.md` | next | a central brain of 100 × 100 that learns and keeps up with the game; where depth breaks learning and how to mend it; every brain's size as a setting; whether a graphics card helps |
| `relearn` | `RELEARN_PLAN.md` | not started; suggested before `training-wheels` | today's brain can't unlearn (legs reversed: no catches again) and goes silent within a few moves without its senses; finds what broke it when the two eyes came, then a shape in which energy can reach every direction and stay |
| `training-wheels` | `TRAINING_WHEELS_PLAN.md` | not started; suggested after `relearn` | teach a newborn with every hard-coded lesson, let go when a background test says it can stand, save the brain, and let it live on being fed alone; a reward brain that can be in charge |
| `pain` | `PAIN_PLAN.md` | not started; after `brain-sizes` | a second small brain that feels pain (hard hits, bites) and decides how far back a hurt reaches; whether weakening or scrambling those routes teaches, and why bites teach nothing today |
| `reverse` | `REVERSE_PLAN.md` | not started; after `brain-sizes` | small: an output that backs the cat away from where it was heading, to get off walls and corners |
| `memory` | `MEMORY_PLAN.md` | not started | a memory the brain writes and reads as energy: the last sight, a memory brain with a loop, or a notebook of past hunts |
| `levels` | `LEVELS_PLAN.md` | not started | more than three energy levels in a cell, without washing out the patterns |
| `parameters` | `PARAMETERS_PLAN.md` | not started | removing hard-coded values |
| `metronome` | `METRONOME_PLAN.md` | not started | a sparse clock-like internal input at a fixed spot, replacing the removed random `--spontaneous` |
| `imitation` | `IMITATION_PLAN.md` | a question for now | could the brain learn from a person's moves when they drive the cat |
| `mind-control` | `MIND_CONTROL_PLAN.md` | in progress; steering merged into `main` early (the user, 2026-12-27), with its plan in `plans/current/` | when a person takes the cat, their key steers the brain's own energy to that move's output, so the brain learns from it. Works in the open field; with even one wall in sight a lesson doesn't take (the plan's §10) |
| `evolution` | `EVOLUTION_PLAN.md` | not started | an evolutionary search over the setup (settings first, structure later) |
| `cell-network` | `CELL_NETWORK_PLAN.md` | not started | today's grid treated as one cell, with the brain built from about a hundred such cells joined by links that learn |
| `offload` | `OFFLOAD_PLAN.md` | not started | research only: more computing power for bigger brains and more runs, from this machine used better or from rented ones |
| `3d` | `3D_PLAN.md` | not started | a 3D world and brain, plus the carried substrate research |

- **New plan** (user, 2026-12-26): all of these steps are part of writing a plan, done straight away and without asking:
  1. Branch from `main`, named after the plan.
  2. Write the plan in `plans/current/`.
  3. Commit it on its branch and push the branch to GitHub with its upstream set (`git push -u origin BRANCH`).
  4. On `main`, add its row to this table with its state (not started, next, in progress), commit and push.
  5. Switch back to the plan's branch.
- **Starting a plan:** merge `main` into its branch first.
- **Finishing a plan:** move it to `plans/completed/`, remove its row, and merge the branch into `main`.

**Docs layout:** completed plans are in `plans/completed/` (`REVIVAL_PLAN.md`, the 2026-10 revival; `KX_DASHBOARDS_PLAN.md`, the first viewer, since removed; `OBSTACLES_PLAN.md`, harder worlds and the hidden mouse; `CATCH_RATE_PLAN.md`, the catch rate, Phase R constants and Phase D; `VIEWER_UPLIFT_PLAN.md`, the world in Godot and the brain in q; `CREDIT_TRACE_PLAN.md`, the averaged move and rewards that follow the energy; `VISION_PLAN.md`, bodies with width, the lesson for walls, two whole eyes). Reference notes live in `researchNotes/` (BRAIN_WORLD_INTERFACE, CATCH_RATE_ANALYSIS, CONSTANT_SCALING, CREDIT_ASSIGNMENT, FUNDAMENTAL_EXPERIMENTS, LATENCY_RESULTS, OBSTACLES_RESULTS, THEORY, BAR_STRUCTURE, CROSS_FLOW_ARCHITECTURE, OPTIMIZATION_NOTES, PROJECT_STRUCTURE). Only README.md and CLAUDE.md stay at the root. Keep one copy of each doc; don't duplicate.

**Status (2026-12-26; numbers in the revival plan §6, the obstacles plan §6, `researchNotes/OBSTACLES_RESULTS.md` and the catch-rate plan §6):**
- **Clean-up (2026-12-27).** Fixed: a bite took weights below the floor; a catch heard after its bar had left the history stopped the brain; `--punish-calls legacy` divided by 0 in runs under 2,000 bars; `world_report.q` took any pace that isn't a whole number for standing still (its moveRate for open-field runs since the speed brain is wrong); `catchTimeMed` counted a gap of 0 too many; `decode.q` and `school.q` run again. `policy_ceiling.q`, `structure.q` and `trace.q` read only brains from before the two eyes, and refuse today's. Tools that only worked on earlier brains are removed (last in commit `9c1eb62`; list in [PROJECT_STRUCTURE.md](researchNotes/PROJECT_STRUCTURE.md)). `test_analysis.q` runs the analysis programs on today's brain: add each new one to it. Short form of both experiments on this code (12 cats, 6,000 bars; [FUNDAMENTAL_EXPERIMENTS.md](researchNotes/FUNDAMENTAL_EXPERIMENTS.md) §8), catches per 1,000 bars: open field 146, 6 walls 13, + 3 mice 12, + a dog 6; legs reversed 0.4. The bite's fix made no clear difference (bites +1.6 [−0.0, 3.3]).
- **The q world and the KX Dashboards are gone (2026-12-25, viewer plan G6.1).** The last commit that has them is `be8e563`; results up to 2026-12-24 were measured in the q world and can only be repeated there. The brain didn't change: 158 output files of 20 configurations are byte-identical before and after.
- **Sight and touch enter the central brain by cells of their own (2026-12-26, the user's design; [CROSS_FLOW_ARCHITECTURE.md](researchNotes/CROSS_FLOW_ARCHITECTURE.md)).** Until then they shared 8 entry cells, and the label meant to tell them apart lasted one move. The central brain is 20 columns wide now. **Outputs map 1 to 1 (the user, the same day):** each of the reward brain's five outputs enters a row of its own (they shared two cells), so the central brain has 5 rows instead of 3, and its derived constants are 17 steps / 3 calls / hebb 243. **The effect of both on hunting hasn't been measured, and every earlier result of the modular brain predates it.** Weight files from before don't load; the golden digests changed. Give every output that enters a brain a cell of its own there, and make a brain at least as long, on each edge, as all the outputs that enter by it; smaller sizes are refused.
- **The reward brain is heard, and walls hurt (2026-12-25, last entry of the viewer plan's log).** Until then about 70% of the reward brain's energy was lost and pushing into a wall cost nothing, so the cat stood still or pushed a wall whenever the mouse was hidden. Fixed, 16 fresh paired seeds: catches ×4.3 in pillars (139 → 601), ×2 in rooms (31 → 60), no change in the open field (aim −0.02). **Every earlier result about the reward brain, walls or a hidden mouse predates this** and needs measuring again (`REMEASURE_PLAN.md`). The golden digests changed.
- **The brain sets the cat's speed, and sees with two eyes only (2026-12-26, [cat-speed plan](plans/completed/CAT_SPEED_PLAN.md), its §10).** A 3-row speed brain below the central brain sets the pace, 0.25 to 2 (`--speed-brain off`: always 1; `--speed-gain`). Two eyes are the default, with let-go on, pull-cost 0.25, reward-scale 0.5, hebb 600, pull-away 4, let-go-gain 8; steps per bar derive to 15. Removed: `--eyes 0`, `--single-brain`, `--efference`, `--lesion`, `--steer`, `--random-tie`, `--dog-lesson`, `--meta-entry top` (last in commit `2d69ca2`); where this file still names them or older defaults, this entry holds. The full test suites have passed on this code. **It can't unlearn** (2026-12-26, 8 cats, open field, legs reversed after 3,000 moves): 147 catches per 1,000 moves, then none for the 3,000 after, where the brain before the two eyes went from 73 to 36 and was still rising (4 cats). A rough screen on 4 seeds: 144 catches against 86 at pace 1 in the open, no clear difference with walls (16 against 12).
- **Bodies, the wall's lesson and two eyes (2026-12-26, [vision plan](plans/completed/VISION_PLAN.md)).** Default now: mouse and dog have width (radius 1 and 3; the cat 1) for seeing and touching; the first free move after a hit strengthens what led off the wall (`--relief 4`); only the bite teaches about dogs (`--dog-lesson bite`). On 8 paired seeds (its §8.12): hits per 1,000 moves with 6 walls 232 → 60, catches 47 → 52 (no clear difference), bites unchanged; it stands still more with a dog about (156 → 210). The brain before: `--relief 0 --dog-lesson near`. **Two whole eyes are off by default** (`--eyes 2`, with `--let-go on --pull-cost 0.25 --reward-scale 0.5 --hebb 600 --pull-away 4 --let-go-gain 8`): they see everything in colour, with no labels. Catches in the open 147 against 75, with 6 walls 21 against 52, and newborns stick to walls, so keep them off until that is solved. The kinds can be told apart from what leaves that brain, a newborn's too; **no cat learns to avoid the dog**. Corners: the mouse's pull and the whisker's cancel exactly, and a move that goes nowhere is never judged ([THEORY.md](researchNotes/THEORY.md)).
- **Rewards follow the energy (2026-12-26, [credit-trace plan](plans/completed/CREDIT_TRACE_PLAN.md)).** The move is the average of every output (`--steer average`), so no tie goes to the lowest slot any more. Each output's routes, found from the record of the bar (`.trace`), learn from that output's own direction; a wall hurts only what went into it, and moving along it or off it costs nothing (the user's rule). A catch is one reward for every route of the hunt, reach and strength set by the reward brain, whose energy moves the cat only when it senses nothing (`--meta-when idle`). Derived now: 1 punish call, hebb 51. Tested on 16 paired seeds (plan §6), catches per 1,000 bars against the old brain: open field 77 (75), 6 walls 47 (37), 6 walls + 3 mice 79 (71), + a dog 39 (18). After walls or a dog come it does as well as a cat raised there. **Open: it doesn't find a new strategy when its world changes, and it still gets stuck at walls** (74% of hits are followed at once by another; 47% in the old brain). The old brain, byte for byte: `--steer lowest --meta-when always --catch-reward legacy --credit shared`.
- **Of the brain before credit-trace (2026-12-25, vision plan §8.3):** near a wall about three directions tie and the lowest slot number wins, so the cat turns away from a mouse it sees (aim 0.74 → −0.14 on the next move); at corners it goes to and fro at whisker's reach. Fixed priorities helped at walls and cost a quarter of the catches in the open, so none is adopted.
- **The Godot world (2026-12-25, viewer plan §10.4 and §10.6):** the same brain learns the same in it as in the q world (catches −0.8% open, −2.2% rooms, +5.4% pillars, −1.7% blink; every 95% CI includes 0, at the q world's settings and in lockstep). In real time it keeps up until about 8 times normal speed; at 16 catches halve while aim holds (LATENCY_RESULTS.md). Two "significant" gaps on 16 to 48 pairs vanished on 96 fresh ones: confirm surprising differences on fresh seeds.
- **Bug fixed 2026-12-13:** the direction reward judged a catch bar's move against the respawned mouse (about one direct reward in eight at random). Every result below that used direct rewards predates the fix; the golden digests changed.
- **Credit assignment (2026-12-13, CREDIT_ASSIGNMENT.md):** in the brain before 2026-12-25, 93–97% of what a bar's reward strengthens carried the energy that moved the cat (63% in the one brain looked at since the reward brain's fix); at depths 6–9 a quarter to over half lands on the meta-brain's energy, which leaves by other slots. **Bug, fixed 2026-12-13:** above 24 steps per bar (8+ central rows) the meta-brain's output latched on (five extra units every bar), so every depth-9 level before the fix ran with it and needs measuring again.
- **Phase D (2026-12-13):** learning scales from the output (each row learns in proportion to its measured signal strength); on by default. Open-world alignment up at depths 3, 6 and 9 (depth 3: 0.863 against 0.831), depth 9 still 0.51; spontaneity down at every depth; keeping it on is the user's decision (CATCH_RATE_PLAN.md §6.8; carried to CREDIT_TRACE_PLAN.md §7 decision 5).
- **Catch-rate plan (2026-11-08):** 4 punish calls from bar 1, floor 100 and primary decay ×0.5 are now the default. On fresh seeds 17–32: open-world alignment 0.853 against 0.695, **16/16 seeds ≥ 0.7** (the revival target, met), catches +38%, spontaneity up, re-learning no worse, no loss in pillars, rooms or blink (CATCH_RATE_PLAN.md §6). Phase R (revival §2 point 10): those constants are now derived from the brain's configuration at start-up. Tested (plan §6.7): at `--central-rows 6` derived constants keep 16/16 seeds ≥ 0.7 where fixed ones fall to 9/16; at 9 rows the rules fail (derived 0.34, steps-only 0.47) and the cause is open.
- Removing tactical rewards **halves** performance (−49%).
- The revival's working configuration is now the **default**: cosine reward, reward scale 0.25, hebb 250, wrapped world, angle output wiring. Under it, open-world alignment was ≈ 0.68, with 7/16 seeds at ≥ 0.7 by 10k bars (target 14/16), before the catch-rate defaults above.
- The **meta-brain** (satiety input since 2026-10-29) didn't help in the open world, measured while most of its energy was lost: ablating it *raises* alignment (+0.057, CI +0.019 to +0.098). Where its output enters is obstacles-plan task O.2.
- Since 2026-11-02 the default brain is **modular** (sight + touch + reward brains → central). In the open world it ties the single brain; with walls it beats it by 29–83%, and touch is worth 47–89% of catches (all significant; OBSTACLES_RESULTS §2).
- With walls or a hidden mouse the brain still trails the memoryless `reactive` cat in 8 of 9 worlds (it beats it only with see-through pillars). It has **no memory**, and learning *shortens* how long energy stays in the brain (OBSTACLES_RESULTS §4.4). Spontaneous activity (P = 0.05) was harmful and has been **removed**; a sparse clock input replaces it as a plan (`METRONOME_PLAN.md` (branch `metronome`)). The efference copy is harmful and stays off.

The earlier "+15% meta-only" claim was an artefact. Don't repeat it, or any other performance claim not in those §6 sections or OBSTACLES_RESULTS.md.

## Commands (run from the repo root — module paths are relative)

```bash
q q/programs/cat_mouse.q --seed 42 --bars 20000 < /dev/null       # one run in the Godot world, without a window → results/seed42/
q q/programs/cat_mouse.q --seed 42 --bars 20000 --lockstep --tick-rate 10 --even-steps false --mouse-moves jumps < /dev/null   # fast (35 s) and reproducible: the old q world's grain
q q/programs/cat_mouse.q --seed 7 --bars 10000 --load-weights results/seed42/weights_seed42.bin --meta-only < /dev/null
q/tests/run_all.sh                                                  # all tests (~30 s, files run in parallel); must pass
q q/programs/cat_mouse.q --senses-from run.tape < /dev/null         # the brain alone, from a tape written by --record-senses run.tape
q q/programs/cat_mouse.q --external-world --port 5100 < /dev/null   # the brain alone, for a world that connects over WebSocket
scripts/run_trials.sh -l LABEL -i "1 2 3 4" -- --bars 5000          # parallel seeds → results/LABEL/s<id>/
q q/programs/analysis/compare.q results/REF results/OTHER < /dev/null        # paired comparison
q q/programs/lab/substrate_lab.q --rows 16 --cols 16 --wrap 1 --steps 3000 < /dev/null   # substrate lab (3D plan, Stage A)
scripts/experiments/world_experiment.sh 16 TAG                                 # obstacle worlds: brain arms vs scripted baselines
scripts/experiments/fundamental.sh TAG                              # the two fundamental experiments; ARMS="today=;name=flags" for more arms (~1 hour an arm: over the 5-minute limit)
scripts/experiments/relearn_experiment.sh 16 TAG                               # G.4 re-learning test (CONFIGS="name=flags;...")
q q/programs/analysis/policy_ceiling.q results/ARM < /dev/null             # weights-only predicted alignment (brains from before the two eyes only)
scripts/lab/lab_sweep.sh s3                                             # named lab sweep → results/lab/s3/report.txt
godot --path godot -- --replay results/seed42                       # watch a finished run again, move for move
scripts/experiments/latency_experiment.sh 16 TAG                    # how fast can the world go before the brain hunts worse? (~50 min, quiet machine: over the 5-minute limit)
godot --path godot                                                  # the live game: Start launches the q brain (or F5 in the Godot editor)
godot --headless --path godot -- --run-for 10000 --seed 1 --speed 4  # the same game without a window (--run-for counts moves, 50 a second) → results/godot/seed1/; exit 1 on failure
scripts/godot/run_tests.sh                                          # the Godot world's tests (~5 s); must pass
```

The substrate lab (`q/modules/lab/substrate.q`, `.sub`) is a configurable copy of the propagation rule, used for Phase S experiments. With `.sub.defaults` it must stay bit-identical to `.brain.propagate`; `test_substrate.q` checks this. If you change `.brain.stepNeuron`, mirror the change in `.sub.step`.

- Without `< /dev/null`, q stays at its prompt after the run, with the `simLog` table available to query.
- **Defaults:** cosine direction reward, reward scale 0.5, hebb 600 (both since 2026-12-26, for the two eyes), angle wiring, satiety meta-brain (since 2026-10-29); the modular brain and no direct reward while the mouse is hidden (since 2026-11-02); punishment for neutral and bad moves from bar 1, weight floor 100 (cap still 2,000,000) and primary decay ×0.5 (since 2026-11-08, the catch-rate plan; steps per bar, punish calls and decay are derived from the brain's size: 15 steps and 1 call for today's; `--hebb derived` would give 111); learning that scales from the output (since 2026-12-13, Phase D: each primary row's directed rewards × a_r^γ and strategic/catch boost × a_r^(1+γ), a_r measured every 100 bars by `.scale.netSignal`; Hebb unscaled). Restore the originals with `--depth-scaling off`, `--raw-dot-reward`, `--reward-scale 1`, `--hebb 1000`, `--wiring grid`, `--hidden-reward cos`, `--floor 25 --decay-mult 1 --steps-per-bar 12` (`--punish-calls legacy` too, on a tape only). `--cos-reward` and `--wrap-world` are still accepted (they're the default).
- Flags: `--seed --bars --output-dir --load-weights --meta-only/--no-direct-rewards --no-meta-rewards --ablate-meta --no-learning --cos-reward/--raw-dot-reward --reward-scale --pg-update --pg-eta --rpe --rpe-rate --hebb --relearn-schedule --wrap-world --weight-ratio --wiring --mouse-step --field-size --two-timescale --tau-fast --tau-slow --world --see-through --blink --hidden-reward --policy --central-rows --no-touch --meta-entry --mice --evasive --distractor --dogs --conditions --layout-every --log-state --sat-edges --punish-calls --wall-punish --credit --catch-reward --hunt-memory --move-reward --meta-when --relief --speed-brain --speed-gain --drain --wall-pain --pull-away --lacking --pull-cost --pull-gain --let-go --let-go-gain --steer-lesson --eyes --receptors --eye-outputs --strategic-gate --floor --decay-mult --steps-per-bar --separation-margin --hebb-margin --catch-ref --depth-scaling --depth-gamma --depth-update --timing-log --record-senses --senses-from --external-world --port --connect-timeout-s --time-stretch`. **World and brain draw from separate random streams since 2026-12-24** (viewer plan G1.2), so a seed gives a different run than before. `--timing-log` writes each bar's compute time (µs) to `timing_log.csv` (viewer plan §4.1; reads the clock only). Catch-rate plan: `--punish-calls N|legacy` (neutral and bad moves both get N punish calls from bar 1; derived, 1 for today's brain), `--wall-punish N` (a move that a wall stopped gets N punish calls; default: as many as a wrong move; 0: none), `--strategic-gate N` (strategic needs N catches in 200 bars; default 3), `--floor F` (weight floor, default 100; the cap stays 2,000,000 unless `--weight-ratio` is given), `--decay-mult D` (scales the primary brain's decay loss; derived, 0.5). **Phase R: steps per bar, punish calls, Hebb and decay are derived at start-up from the brain's configuration** (`q/modules/brain/scaling.q`, `.scale`; researchNotes/CONSTANT_SCALING.md): today's brain gives 15 steps / 1 call / ×0.5, `--central-rows 6` gives 16 steps / 1 call; Hebb is 600 unless `--hebb derived` (111 and 119). Each constant's own flag overrides it (`--steps-per-bar`, `--punish-calls`, `--hebb`, `--decay-mult`); the margins are `--separation-margin` (1.1), `--hebb-margin` (1.5) and `--catch-ref` (0.1265 catches per bar). **Phase D** (researchNotes/CONSTANT_SCALING.md §10): `--depth-scaling on|off` (on), `--depth-gamma` (1), `--depth-update` (100 bars); a_r per row goes to `depth_log.csv`. Brain: `--central-rows N`, `--no-touch`, `--meta-entry right|none` (where the reward brain's energy enters the central brain). Harder goals: `--mice N`, `--evasive`, `--distractor` (a dog to avoid), `--dogs N` (several). `--conditions "b0m1d0:8000,b6m3d1:8000"`: conditions that change during a life (blocks, mice, dogs: bars), instead of the world's other flags. `--layout-every N` redraws random layouts during training. Probe: `--log-state` (`state_log.bin`); analyse with `q/programs/analysis/decode.q`. Obstacle worlds: `--world pillars|wall|rooms|random` adds walls that block movement and sight (`--see-through` keeps sight), `--blink V:B` hides the mouse for B of every V+B bars, `--hidden-reward none` drops the direct reward while it's hidden, and `--policy random|greedy|reactive|persist|planner` runs a scripted baseline (planner: shortest path around walls) in the same world (learning off). These write `world_log.csv`; analyse with `q/programs/analysis/world_report.q`. `--wiring angle|grid|random` sets which move direction each output slot drives. `--mouse-step` and `--field-size` vary the world (G.5); `--two-timescale` (G.R5) makes weights relax towards a slow memory, saved as an 11th weights-file component. `--weight-ratio R` caps weights at R × floor (G.R4). `--relearn-schedule "A:10000,L180:5000,..."` (G.4) flicks the cat between worlds (legs/eyes rotated, goal flipped) and writes per-switch re-learning metrics; analyse with `q/programs/analysis/relearn_report.q`. `--hebb N` (G.R3) sets the unconditional per-use reinforcement (default 600; must be > 0). `--pg-update` (G.R2) makes the direct reward a policy-gradient update in log space; `--rpe` (G.R1) subtracts a running-average baseline. `--reward-scale L` (G.3b) multiplies every primary-brain reward's log-step by L. `--no-learning` disables Hebbian updates, rewards and decay while leaving propagation active. They're documented at the top of `cat_mouse.q`.
- **The world is the Godot game** (since 2026-12-24; viewer plan G2.6, the user's decision of 2026-12-13). `cat_mouse.q` and the run scripts hand their flags to it ([godot_run.q](q/programs/cat_mouse/godot_run.q)): the world's flags become the game's settings, bars become the same length of time (`--bars N` = N × 0.1 s, 5 ticks a bar at 50 ticks a second), the rest go to the brain, and any setting in `godot/game/settings.gd` can be given by its own name (`--tick-rate`, `--lockstep`, `--mouse-moves` …). It runs in **real time**, at 4 times normal speed unless `--speed` says otherwise (20,000 bars in 8 minutes; [LATENCY_RESULTS.md](researchNotes/LATENCY_RESULTS.md)): results depend on the machine and its load, which `run.json` and `timing.csv` record; `--lockstep --speed 0` is the reproducible baseline without latency. The original q world is removed; its flags (`--internal-world`, `--walled-world`, `--shared-rng`, `--viz-port`) stop the run and name the replacement.
- An unknown `--` flag aborts the run.
- Interactive: `\l q/load.q`.

Theory: [THEORY.md](researchNotes/THEORY.md) models the brain as an absorbing Markov chain and learning as a reinforced urn. Its claims are tagged by evidence level, and `q q/programs/analysis/theory_checks.q < /dev/null` reproduces the verified numbers. When an experiment confirms or refutes one of its predictions (P1–P7), update the tag there.

Layout: `q/modules/{brain,analysis,lab}/` are libraries; `q/programs/` holds `cat_mouse.q` (entry point and flag docs; the run itself is in `q/programs/cat_mouse/`: `config`, `params`, `state`, `brain_side`, `common`, one of `tape_loop` / `socket_loop`, `brain_outputs`; the world and the brain meet only in the messages of researchNotes/BRAIN_WORLD_INTERFACE.md) plus `analysis/`, `godot/` and `lab/` programs; `scripts/` has `run_trials.sh` plus `experiments/`, `probes/` and `lab/`; see [PROJECT_STRUCTURE.md](researchNotes/PROJECT_STRUCTURE.md). `godot/game/` is the live game and its world (settings and defaults in `settings.gd`; walls in `walls.gd`, scripted cats in `policies.gd`). Its mouse moves organically (`mouse_gait.gd`, the user's method from the project's first version); and its cat makes 50 one-unit moves a second, where the original q world's made 10 five-unit ones and its mouse jumped, with the brain's windows of moves stretched to match (`--time-stretch`, set from the tick rate; viewer plan §10.3). `--tick-rate 10 --even-steps false --mouse-moves jumps` gives the original's grain. The dog (`--distractor`) hunts the cat since 2026-12-25 (`--dog-sees 0`: it only wanders, as in every result before). The exact per-bar sequence and every reward rule: see [BAR_STRUCTURE.md](researchNotes/BAR_STRUCTURE.md).

## Architecture quick reference

| | Sight brain (one for each eye) | Touch brain | Central brain | Speed brain | Reward (meta) brain |
|---|---|---|---|---|---|
| Size | 3×100 | 3×12 | 5×44 (`--central-rows`, at least one for each reward output; a column for each output of each sense, and 4) | 3×57 | 3×5 |
| Input | 16 receptors all round × 6 cells (3 colours, narrow or wide) → top row, label 7 | 8 whiskers in angle order (MEDIUM: wall within 3 units; HIGH: last move that way was blocked) | top row: 5 entry cells a direction (2 from each eye, 1 from touch), a cell for each output | all that left the central brain, whiskers and stomach | satiety → top row cols 0–4: one unit a bar, col 0 starving … col 4 full |
| Output | 16 → central, and as many that lead nowhere (let go) | 8 → central | 40, five a direction → 8 directions, averaged; on into the speed brain | 8 paces, 0.25 to 2, averaged | `out[0]` scope (20/40/80 bars), `out[1]` magnitude (1/2); all 5 → central right column, a row each |
| Steps per bar | 15 (each step: every brain, then the transfers; in C, `q/kernel/think.c`) | | | | 24 |

Synapses everywhere: `syns[r][c]` = 8×8 int (inDir × outDir), init 25–1000, range [25, 2,000,000]. Between bars, sight, touch, central and speed brains are **stacked** in one 17-row primary state (`prim`; rows 0–2, 3–5, 6–8, 9–13, 14–16; 100 columns, each brain in the first of them), so rewards, history, decay and weight files treat them as one array (`q/modules/brain/modular.q`).

| Term | Meaning |
|---|---|
| Bar | One decision cycle. Epoch = 2000 bars (reporting only). |
| Trinary | LOW=0i, MEDIUM=1i, HIGH=2i energy units per neuron |
| `su` | Synapse-usage flags for the current bar, the basis for all credit assignment |
| `hist` | 100-slot circular buffer of past `su`. `histIdx` = next slot to write. Use `.syn.histSlot` / `.syn.lookbackBars`. |
| `rateCounter` | Catches in the last 200 bars (gates strategic reinforcement) |
| `satiety` | Leaky food store: +1 per catch, 200-bar decay. Its level is the meta-brain's input; the meta-brain is rewarded for being full and punished for starving |
| Pressure | Energy ÷ (rows×cols×2). **In practice < 0.06, so the drain (p > 0.1) and the meta throttle (p ≥ 0.3) never engage.** |
| Brain state dict keys | `br syns su inc0 inc1 out inp rows cols inOff inLen outOff outLen` |

## Coding conventions

- **Namespaces:** every module uses the `\d .namespace` … `\d .` pattern. The namespaces are `.trinary .dirs .syn .brain .engine`, plus `.mod` (modular brain), `.scale` (constants derived from the brain's configuration), `.trace` (which routes led to which output), `.wire` (the messages between them as JSON), `.watch` (copies of the brain's state for the game's brain view), `.relearn` (G.4 schedules and switch metrics), `.theory` (Markov-chain analysis), `.sub` (substrate lab) `.arm` (an experiment arm's run directories, for the analysis programs) and `.strat` (measures of strategy). Tests use `.t`, from `q/tests/harness.q`.
- **Block comment guard:** never put a bare `/` on its own line, because it starts a block comment that runs to the next `\`. Use `/ ` with a trailing space for dividers.
- **Multi-way conditional:** `$[c1;a1; c2;a2; default]`. Conditions are bare expressions, never wrapped in `[]` (a `[]` block is always truthy).
- **Propagation is a fold:** `f/[(br;syns;su;inc0;inc1;out); activeList]`. Never use `each` where state must accumulate, because `each` discards the updates.
- **Comments:** reward calculations, pressure control and adaptive-threshold logic need in-line explanation. Don't strip those comments.
- **Simulation log:** `simLog` is a live table (`bar mouseX mouseY catX catY visionSlice brainEnergy outEnergy outAction moveDist catches pressure overflow`), and `catches` is cumulative. Query it directly.

## q pitfalls that have caused real bugs here

- **Right-to-left evaluation:** `dx*dx+dy*dy` is `dx*(dx+(dy*dy))`, and `abs dx < y` is `abs (dx<y)`. Parenthesise the left operand. This bug class made the q port's catches phantom (F1).
- **Null comparisons:** `0n < x` is true. Guard any float that could be null before comparing it.
- **`` `int$`` rounds**, it doesn't truncate. Use `floor` for bucketing (F2).
- **`x mod y`** is x modulo y, and it's floored (`-3 mod 100` = 97).
- **Subprocesses:** use `system "env q …"`, never `system "q …"`. q can take the latter as its own `\q` command and silently do nothing.
- **Symbol literals can't contain `-`:** write `hsym `$"path"` for paths.
- **`set` on nested data** writes a companion file `name#`. Both files are needed for `get`.

## Testing

`q/tests/run_all.sh` runs every `q/tests/test_*.q` and exits 1 on any failure. Run it and `scripts/godot/run_tests.sh` one after the other: the Godot tests with a live brain fail when the q suite is using the processor (seen 2026-12-27). Add new tests as `test_<topic>.q` using `.t.eq / .t.near / .t.ok / .t.done[]`.

| Change | Covered by |
|---|---|
| Trinary constants/shift | `test_trinary.q` |
| Decay, the weight floor, history indexing | `test_synapses.q` |
| The analysis programs, on runs of today's brain | `test_analysis.q` |
| Propagation (energy conservation is a hard invariant) | `test_conservation.q` |
| Weight save/load, output files, CLI flags of the brain, on recorded senses (`q/tests/fixtures/`) | `test_weights.q`, `test_flags_brain.q`, `test_flags_learning.q` |
| Messages between world and brain, sense tape, late events, the WebSocket brain | `test_wire.q`, `test_tape.q`, `test_socket.q` |
| The brain view (`.watch`, `state` messages, `brain_view.gd`): watching changes nothing the brain learns; the energy drawn is the energy sent | `test_socket.q`, `run_sim_tests.gd` |
| The world/brain split: no brain function names a world variable or the reverse; every new global is listed as one side's | `test_split.q` |
| The Godot world (geometry, vision, catch test, walls, whiskers, planner, animals, scripted cats, re-learning worlds, settings) and the running game with a real brain (take-over, pause, brain view, replay from both tapes, how runs end) | `scripts/godot/run_tests.sh`; the window itself: `godot/tests/play_window.gd` |
| The measures of strategy, on cats whose answers are known | `test_strategy.q` |
| The two fundamental experiments, every stage, from the runs to a whole report | `test_fundamental.q` |
| The default run: flags turned into the game's settings, and the logs it leaves | `test_godot_run.q` |
| A person steering the brain (`.steer`, `--takeover steering`), the scripted teacher (`--teacher`) | `test_mind_control.q`, `run_sim_tests.gd` |
| The two eyes and their sight brains; the C kernel (`q/kernel/think.c`) bit-identical to the q rule | `test_eyes.q`, `test_kernel.q` |
| Modular brain: split/stack, transfers between brains, conservation across brains | `test_conservation.q` |
| Lab substrate (`.sub`) faithful to `.brain`, conserving under all settings | `test_substrate.q` |
| Constants derived from the configuration (`.scale`): exit-share chain matches `.theory`, rules give today's values; Phase D row signal matches the Python reference, per-row reward updates | `test_scaling.q` |
| The reward brain's energy (all of it leaves, every output has a way in, the cat moves without seeing); walls hurt | `test_reward_energy.q` |
| Whose energy led to which output (`.trace`), and who a move's lesson and a wall's pain reach; the one reward for a catch | `test_trace.q`, `test_catch_reward.q` |
| Other reward or decay rules | no unit test yet. Measure behaviour with a paired multi-seed experiment (see `scripts/experiments/META_EXPERIMENT_README.md`). |

Learning behaviour varies hugely by seed: never draw conclusions from single runs or a few seeds. A test inside the 5-minute limit gives a sign: report it as a sign, not as a measured effect.

## Tooling

Two Claude Code skills from the `q-knowledge@kx-skills` plugin apply to this repo:

| Skill | Use |
|-------|-----|
| `q` | kdb+/q language reference — idiomatic q, qsql, IPC, common errors. Auto-triggers on q work; no setup needed. |
| `/qlint-snippet` | KX qlint. Requires `AXLIBRARIES_HOME` (machine-local setup, see below). |

**qlint is a *snippet* linter, not a file linter.** Feeding it a whole module produces a cascade of false positives: every module here opens with `\d .namespace` (see Coding Conventions), and qlint parses everything after the `\d` as one unindented expression. On `trinary.q` that yields 4 bogus `UNINDENTED_CODE` errors plus `UNUSED_VAR` on every top-level constant — all noise. Lint one function at a time:

```q
shift:{[v;d] HIGH & LOW | v + `int$d}
```

Also expect `UNDECLARED_VAR` on `HIGH`/`MEDIUM`/`LOW` in any snippet lifted out of `.trinary` — they resolve through the namespace at runtime, so that warning is expected here too.

**Per-machine setup:** qlint ships inside KX Developer's *nested* `ax-libraries.zip`. Extract that, flatten `ws/lib/<os>_x64/*` into `ws/lib/`, then export `AXLIBRARIES_HOME=<ax-libraries dir>` and `QLINT_DIR=$AXLIBRARIES_HOME/ws`. `AXLIBRARIES_HOME` is the variable that matters — setting `QHOME` or `LD_LIBRARY_PATH` instead does **not** work, and a full KX Developer `install.sh` run is unnecessary.

## Key parameters (`q/programs/cat_mouse/params.q`; flag-driven ones in `config.q`)

```q
ROWS:6i; COLS:12i              / primary brain
IN_OFF:2i; OUT_OFF:2i          / input/output column offsets (8 wide)
META_ROWS:3i; META_COLS:5i     / meta-brain
META_INPUT_OFFSET              / meta output → central right column, a row each: from row 0 of 5, from row 1 of a taller one
MAX_BARS:20000i                / default; override with --bars
STEPS_PER_BAR                  / derived: 17 for today's brain (the meta-brain runs 24 a bar)
RATE_WINDOW:200i               / catch-rate window; also the satiety decay time constant
EPOCH_SIZE:2000i               / reporting epoch
HISTORY_SIZE:100i              / su history depth
FIELD_SIZE:100.0               / --field-size; both cat and mouse wrap
MOUSE_MOVE_INTERVAL:10i        / mouse steps 2.0 units every 10 bars (STEP_SIZE:5.0 is unused)
```

## What to do

- **Leave all sorting of things into kinds to the brain: an intrinsic rule of the whole project** (user, 2026-12-26: "categorization of objects outside of the perception of the brain shouldn't exist hard-coded into the system"). An input reports what a sense picks up (a colour, a width, a touch, hunger), by one rule for everything in front of it. It is fine that the dog happens to be one colour and the mouse another; an input that fires, or is tagged, because the thing *is* a dog or a mouse is not. This holds for every brain, new ones included. Since 2026-12-26 (cat-speed plan) the default input keeps this rule: two eyes report colour and width for everything in view, and the old named input is removed.
- **Run the two fundamental experiments for every plan and every change to the brain** (section above), and lead the report with them.
- **Treat performance claims with suspicion.** Repeat only the ones backed by the revival plan's or the obstacles plan's §6 (or OBSTACLES_RESULTS.md), and check any other claim before using it.
- **Build a design principle the user states into the default.** Update the golden digest and the revival plan's §2, then measure it against the old behaviour. Flags are for experiments, baselines and ablations.
- **Keep the unconditional usage reinforcement** (the per-use Hebbian increment). It's deliberate: it lets the system retool when conditions change and be creative. Tune its *ratio* to the directed (reward) reinforcement (REVIVAL_PLAN.md §2 point 7, task G.R3).
- **Check `.mod` whenever `.brain.stepNeuron` changes:** the modular brain runs it on each brain separately, and `test_conservation.q`'s cross-brain conservation must keep passing.
- **Resize the meta-brain deliberately, with the tests run and `brainEnergy` watched.** Fortran-era notes blamed sizes above 3×5 for energy accumulation. Propagation itself conserves energy at larger sizes (tested), so any accumulation would come from the overwriting inputs (F16).
- **Write dividers as `/ ` with a trailing space, and write `$[...]` conditions as bare expressions** (a lone `/` opens a block comment; a `[]` block is always truthy).
- **Use a fold wherever state must accumulate** (`each` discards the updates).
- **Keep `results/` and weight files (`*.bin`, `*.bin#`) out of commits;** both are gitignored.
- **Lint one function at a time with qlint** (see Tooling).
- **Make every tunable number a flag or an environment variable** with its default documented (user, 2026-11-03: "there should never be hard-coded values anywhere"); give structural constants a name and a comment. The existing literals (about 200) are the subject of `PARAMETERS_PLAN.md` (branch `parameters`); new code adds none.
- **Write new shell scripts in zsh** (user, 2026-12-25).
- **Commit only when the user asks.** A new plan is the standing exception: commit and push it as soon as it is written (see "New plan" above).
- **Fix bugs as soon as you find them** (user, 2026-12-13): "If you find a bug while you're working through a plan, fix the bug. Especially if it's small. If it's a massive bug, then you might need to write up a new plan for it. But for most bugs, you should just be able to fix it and move on. Don't write it into a subsequent plan." Fix it with a test (and a byte-identical check where the default shouldn't change), note it in the plan's progress log and in any results it affected, and carry on.
- **Flag any conflicts between plans and this memory**: A plan may be developed with various elements that can be hard to track and review. As such, it can happen that a plan accidentally is developed that contains elements that contravene the standards and rules set forth in this memory document. Always check, before you start on a plan element, whether that element violates one of those rules and standards set here. If such a case is detected, stop all work and flag this to the user as an issue they must resolve before moving on with the work.
