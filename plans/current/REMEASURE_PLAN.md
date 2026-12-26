# Plan: measure the fixed cat again

> **Status (2026-12-26): planned, not started** (branch `remeasure`). Written when the viewer plan closed, to hold what its last fixes left open. The predictions in §3 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§7). Decisions in §6 belong to the user.

## 0. Goal

Know again what each part of the cat is worth, and why it still fails in rooms and at corners. It adds nothing to the brain. Its results decide what the next plans build on.

## 1. Why

On 2026-12-25 three faults were fixed (viewer plan, last log entries):
- about 70% of the reward brain's energy was lost before it reached the central brain;
- three of its five outputs had no way into the 3-row central brain;
- pushing into a wall cost nothing, so each push trained the next.

The default cat now catches 601 mice in pillars instead of 139, and 60 in rooms instead of 31 (16 paired seeds, 10,000 bars). So every earlier verdict on the reward brain, on walls and on a hidden mouse describes a different cat: most of OBSTACLES_RESULTS.md, the revival plan's ablation of the meta-brain, the credit table in CREDIT_ASSIGNMENT.md, and perhaps the speed limit in LATENCY_RESULTS.md.

Two puzzles came with the fix:
- **Rooms.** Half of all moves are still blocked, and aim with the mouse in sight fell from 0.45 to 0.24. Part of that may be who is counted: before, several cats hardly ever saw the mouse, so they gave few or no moves to average.
- **Corners.** With no mouse in sight the cat goes to and fro at the reach of its whiskers (3 units) from a corner: 592 s of 16 cats' time at the fine steps, 48 s at the longest. The reward brain pushes one way, touch pushes back, and it doesn't remember.

## 2. How

- **Setting:** `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps`, 10,000 bars: the grain of every old result, so old and new tables can be laid side by side. The main findings are then checked at the game's fine steps.
- **Seeds:** 449–464, fresh, paired. (Used so far: 1–64, 81–128, 301–308, 401–448, and the parity seeds from 2,007 up. 65–80 belong to `credit-trace`.)
- **Keep the raw runs** in `results/`, with the report beside them.
- A difference counts when its 95% bootstrap interval excludes 0. Surprises are confirmed on 16 more seeds.
- **Size:** about 720 brain runs for M.1. The 144 runs of 2026-12-25 took about ten minutes, nine at a time, so about an hour on this machine.

## 3. Predictions (2026-12-26, before any run)

1. **The reward brain:** ablating it costs at least half of the catches in pillars and rooms. In the open field ablating it raises aim, by 0.01 to 0.06.
2. **Touch:** removing it costs at least half of the catches in every walled world.
3. **Modular against single:** the modular brain stays ahead in every walled world, by less than before, because the single brain gains from the same fixes.
4. **`--meta-entry top`** no longer beats the right edge in pillars.
5. **Blinking worlds:** the cat pushes in at least 95% of hidden bars (2–3% before), and catches change by less than 10%, since moving blind isn't searching.
6. **Against the scripted reactive cat:** the brain still trails it in pillars, wall, rooms and random layouts. On the scale from random (0) to planner (1) it reaches at least 0.2 in pillars (0.06 before).
7. **Credit:** at depth 3 the rewarded share is below 0.75 (0.97 before; 0.63 in the one brain looked at).
8. **Rooms:** over the bars in which the old cat also saw the mouse, aim hasn't fallen.

## 4. Tasks

- [ ] **M.1 What each part is worth.** The nine worlds of OBSTACLES_RESULTS.md (open, blink 20:5, 20:20 and 20:50, see-through pillars, pillars, wall, rooms, random layouts) × five brains (default, `--ablate-meta`, `--meta-entry top`, `--no-touch`, `--single-brain`), and the scripted cats. `world_experiment.sh` runs five of the worlds; add the others. *Accept:* tables like OBSTACLES_RESULTS.md §1 and §2, old beside new, predictions 1–6 scored.
- [ ] **M.2 Where each reward lands.** `scripts/probes/trace_depth.sh` on new brains of 3, 6 and 9 rows. *Accept:* CREDIT_ASSIGNMENT.md §3's table again, prediction 7 scored. This is what `credit-trace` starts from, so it comes first if that plan is next.
- [ ] **M.3 Rooms.** Compare old (commit `63c0fe2`) and new over the same kinds of bars: distance to the mouse, time since a hit, whiskers felt. *Accept:* the cause of the lower aim named with numbers, or prediction 8 confirmed; and where the blocked half of the moves happens.
- [ ] **M.4 Corners.** How long the to and fro lasts by place and by satiety, and what ends it. *Accept:* the share of a run it costs, and whether it goes away with each of: touch weights that don't fade by the clock (vision plan, decision 14), votes settled another way (`credit-trace` §2b). Adopting one is those plans' business.
- [ ] **M.5 How fast can the world go?** `latency_experiment.sh` at speeds 1, 4, 8 and 16. The cat now moves in nearly every tick, and that was the limit (G7). *Accept:* LATENCY_RESULTS.md updated, still for one machine.
- [ ] **M.6 Write it down.** OBSTACLES_RESULTS.md's verdicts revised where they changed, with the old numbers kept and dated; CLAUDE.md's status and THEORY.md's tags to match. *Accept:* no document states an old number as today's.

## 5. Results

(none yet)

## 6. Decisions for the user

1. **When?** (a) M.2 before `credit-trace` and the rest after it; (b) all of it first; (c) all of it after. **Recommendation: (a).** `credit-trace` changes the rewards, so most of M.1 would have to be run again after it.
2. **If a part turns out not to earn its place** (say the reward brain in the open field): it stays until you say otherwise, as before.

## 7. Progress log

- **2026-12-26.** Written at the user's request ("draw a line in the sand … any outstanding work … should either be written into an existing plan or into a new plan on another branch"). Nothing run. The runs of 2026-12-25 that §1 quotes were in a temporary folder and are gone; seeds and settings are in the viewer plan's last entries.
