# Plan: brains of different sizes

> **Status (2026-12-26): planned, not started** (branch `brain-sizes`). Nothing is built and no brain of a new size has been run. §2 comes from reading the code and from calculations; the predictions in §5 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

> **Changed by the user's rule of 2026-12-26, before the plan is started:** "if you have outputs that are mapping into another brain, it should map 1 to 1 … for a downstream brain, it can't be smaller than all of the inputs that are facing it. Or at least the surface can't be smaller." So:
> - **Minimum sizes:** each edge of a brain has at least one cell for every output that enters by it, all the brains on that edge added up. The settings refuse less, and the start panel shows the minimum. On `main` this already holds for the central brain (`q/programs/cat_mouse/params.q`): 5 rows for the reward brain's 5 outputs, 16 top cells for sight and touch.
> - **§3 point 2 no longer applies between brains** where it lets outputs share a cell (16 into 8). Connections are 1 to 1. It can still join the central outputs to the 8 moves, which aren't a brain.
> - **The central brain is 5×20 now, not 3×12**, with an entry cell for each sense in every direction. §1, §2's tables, §4's sizes and §5's predictions were written for 3×12 and need redoing when the plan is started. Brains of different widths already stack, by padding (`.mod.stack`).

## 0. Goal

The user (2026-12-26): "I just want to check out brain components of different sizes. So a brain that has 9 rows instead of 3, or 100 columns instead of 12 … the output of this plan might simply just be to add to documentation regarding what certain sizes look like within the architecture that's sitting there now." And: "add some feature into the game that allows the user to decide on the brain sizes of all of the brain components and all of the input and output lengths for each of those brains."

Done when:
1. **Every size is a setting**, on the game's start panel and on the command line: rows, columns, input length and output length of the sight, touch, central and reward brains.
2. **`researchNotes/BRAIN_SIZES.md` says what each size does**: how well the cat hunts, how fast it learns, how the energy flows, what it costs to run, and a picture of it.
3. **The default brain is unchanged**, byte for byte.

For the north star, this shows whether a different size hunts better. It also gives the vision plan (a finer eye) and the evolution plan (sizes as genes) the settings they need.

## 1. What can be set

| | Sight | Touch | Central | Reward | Settings |
|---|---|---|---|---|---|
| Rows | 3 | 3 | 3 | 3 | `--sight-rows` `--touch-rows` `--central-rows` (exists) `--reward-rows` |
| Columns | 12 | 12 | 12 | 5 | `--sight-cols` … |
| Input length | 8 | 8 | 8 | 5 | `--sight-in` … |
| Output length | 8 | 8 | 8 | 5 | `--sight-out` … |

The numbers are today's and stay the defaults. Only the central brain's rows can be changed now. Inputs and outputs sit in the middle of their row, (columns − length) ÷ 2 from the left, which gives today's positions.

## 2. What stands in the way

**From the code:**
1. **All three hunting brains share one width and one pair of lengths.** Between bars they are stacked in one grid, and the number of a used synapse is worked out from its row and that one width (`.mod.stack`, `.syn.indexOf`, `rowOf`). The rewards reshape the weights the same way.
2. **Sight and touch share one row count,** `SENSE_ROWS`, a fixed 3.
3. **The reward brain's size is written into its rules:** cell 4 is "full" and cell 0 "starving", there are four satiety edges, and its clock is a fixed 24 steps a bar.
4. **The game draws the central brain at 52 pixels a column,** so 100 columns would need 5,200. Its connection to the brain also keeps Godot's default message buffer (about 64 KB, to be confirmed). By my estimate one brain-view message of three 9×100 brains is about 300 KB.
5. **Some analysis programs assume 3 rows, 12 columns or 12 steps** (`policy_ceiling.q`, `trace.q`, `lesion_report.q`, `scripts/model/`). They would misread another size without saying so.

**From calculations** (2026-12-26, the start-up formulas and random weights; no cat was run):

| Sight and touch / central rows | Columns | In / out | Steps a bar | Punish calls | Hebb |
|---|---|---|---|---|---|
| 3 / 3 (today) | 12 | 8 / 8 | 12 | 4 | 252 |
| 3 / 9 | 12 | 8 / 8 | 29 | 2 | 261 |
| 9 / 3 | 12 | 8 / 8 | 29 | 2 | 261 |
| 9 / 9 | 12 | 8 / 8 | 45 | 2 | 568 |
| 3 / 3 | 8 | 8 / 8 | 11 | 5 | 338 |
| 3 / 3 | 24, 50 or 100 | 8 / 8 | 13 | 4 | 280 |
| 9 / 9 | 100 | 8 / 8 | 58 | 2 | 1,001 |
| 3 / 3 | 100 | 100 / 100 | 11 | 5 | 338 |
| 3 / 3 | 24 | 24 / 8 | 102 | 1 | 673 |
| 3 / 3 | 100 | 100 / 8 | **none up to 400** | | |

6. **Depth changes a bar a lot, width hardly at all**, as long as inputs and outputs stay above one another.
7. **A funnel jams.** With 100 inputs over 8 outputs, too little energy ever finds the way out, and the brain stops at start-up with an error.
8. **A wide brain can't hear the reward brain.** Its energy enters at the central brain's right edge. The share that has left by an output:

   | Central columns | Enters at | Within 1 bar | Within 10 bars |
   |---|---|---|---|
   | 12 (today) | 12th, the edge | 83% | 100% |
   | 24 | the edge | 1% | 82% |
   | 50 | the edge | 0% | 7% |
   | 100 | the edge | 0% | 0% |
   | 24 or 100 | beside the outputs, as far from them as today | 50% | 93% / 85% |

   When the mouse is hidden this energy is what keeps the cat moving, so a wide brain would stand still (decision 3).
9. **One calculation gets very slow with width.** Every 100 bars (500 at the game's 50 moves a second) the brain measures each row's signal (`.scale.rowSignal`): 25 ms today, 1.4 s at 50 columns, 10.7 s at 100. It works through the grid row by row. Working column by column gives the same answer (largest difference 10⁻¹³) in 5.6 ms instead of 2,100 ms for one solve at 3×100, and is faster at today's size too (0.6 against 3.8 ms).

**Known already:** of these sizes only the central brain's rows have been tried. 6 rows hunt about as well as 3. 9 rows are worse: the signal a choice learns from fades with the rows below it (CONSTANT_SCALING.md §9). Those results predate the reward brain's fix of 2026-12-25.

## 3. Design

1. **Stack brains of different shapes** by giving each stacked row its own width and its own first cell number. Padding every brain to the widest would add idle cells that still cost time and random draws. The vision plan's V.C3 needs the same change, so it is done once, here.
2. **One rule joins lengths that differ:** place j of n connects to place ⌊(2j + 1) · m ÷ 2n⌋ of m. Equal lengths connect one to one, as today; 8 into 24 lands on every third; 16 into 8 pairs neighbours. It is used from the sight and touch outputs into the central input, and from the central outputs to the 8 moves.
3. **What a length means:**
   - *Sight in:* how many slices the eye cuts the view into (`--vision-slices` follows it; decision 1).
   - *Touch in:* how many whiskers, evenly spread. A blocked move lights the nearest.
   - *Central out:* how many slots vote for the 8 moves (decision 2). The fullest slot wins, as today.
   - *Reward in:* how many levels between starving and full. The satiety edges are interpolated from today's, and the reward runs evenly from punish ×2 to reinforce ×2, which gives today's rule at 5.
   - *Reward out:* the first two outputs stay "how far back" and "how strongly", so at least 2. All of them feed the central brain.
4. **Constants follow the size,** as now (revival plan §2 point 10). Steps a bar come from the slower of sight and touch, and the reward brain's clock from the same rule applied to its own shape (24 today).
5. **The signal calculation goes column by column** wherever that is quicker. Where it would change the default's output even by rounding, the default keeps the old order.
6. **Sizes that can't work are refused in plain words** before the run starts: a length above its columns, fewer than 2 rows, or a funnel that never drains.
7. **`--single-brain`** stays the original 6×12 and refuses the new settings.

## 4. Sizes to try

Each changes one thing from the default, except where it says otherwise. "All three" means sight, touch and central.

| Group | Sizes |
|---|---|
| **Deeper** | sight 6, 9 rows · touch 6, 9 · central 6, 9 · all three 6, 9 |
| **Wider, same 8 inputs and outputs** | all three 8 (no margins), 24, 50, 100 columns |
| **More inputs and outputs** | sight in 16 (20 columns) · central out 16 (20 columns) · all three 16 in and out (20 columns) · all three 96 in and out (100 columns) |
| **Reward brain** | 3×9 with 9 in and out · 6×5 · 9×5 |
| **Both** | all three 9×100, 8 in and out |
| **Check of §2 point 8** | all three 100 columns, reward energy at the right edge |

- **Worlds:** the open field and pillars. Touch sizes run only in pillars (nothing to touch in the open), and so does the last row.
- **Setting:** `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps`, 10,000 bars, the grain of the earlier results.
- **Seeds:** 501–516, unused so far, paired with the default. Surprises are confirmed on 517–532.
- **Longer runs:** a size whose aim still rises by more than 0.03 over the last two epochs is run again at 40,000 bars, with the default beside it. A slow learner then isn't mistaken for a poor one.
- **Cost:** 21 sizes and the check, 656 runs. The 144 runs of 2026-12-25 took about ten minutes, so about 45 minutes if all were today's size. Bigger brains take longer, and T.1 measures how much.

**Measured for each size:** alignment in the last epoch and how many seeds reach 0.7; catches; bars to learn; spontaneity; the share of a bar's input that leaves in that bar; energy held; the share of cells that carry any; thinking time a move, and whether it fits the 20 ms the game allows at normal speed; the size of the weights file; a picture of a trained brain.

## 5. Predictions (2026-12-26, before any run)

1. **Deeper is worse.** With all three at 9 rows, aim in the open is at least 0.2 below the default (interval excluding 0). At 6 rows it is within 0.1.
2. **Depth costs the same wherever it is:** sight at 9 rows is within 0.1 of central at 9.
3. **Width alone changes little:** 8, 24, 50 and 100 columns are all within 0.05 of the default's aim in the open. The cat sends one unit of sight a bar, so there is no crowd for the extra room to relieve.
4. **Most of a 100-column brain stays dark:** under 5% of the energy is ever more than 10 columns outside the outputs.
5. **More inputs learn more slowly.** At 16 in and out the final aim is within 0.05 and takes at least 1.5 times as long to reach. At 96 each slice is seen a twelfth as often, so aim is below 0.5 at 10,000 bars and still rising.
6. **Reward energy at the right edge** of a 100-column brain at least halves the catches in pillars, against the same brain with it beside the outputs.
7. **The reward brain's size** makes no difference in the open (within 0.05). In pillars I have no basis for a prediction.
8. **Speed:** every size except 9×100 thinks within 20 ms a move at the median.

## 6. Tasks

**Stage A: the brain takes any size**
- [ ] **A.1 Different shapes in one stack** (§3 points 1 and 2): `.mod`, the synapse numbering, the reward and decay rules, history, weights files. *Accept:* the default is byte-identical on the golden digests and about 20 other configurations; energy is conserved within and between brains of unequal shapes; weights files round-trip, and loading one of another size names both sizes.
- [ ] **A.2 The settings,** with their checks (§1, §3 points 3, 6 and 7), including the reward brain's levels and where its energy enters (decision 3). *Accept:* a test for each setting and each refusal; the default is byte-identical; sizes are recorded in `brain_summary.csv` and `summary.csv`.
- [ ] **A.3 Constants for any shape** (§3 point 4). *Accept:* today's values for today's brain; the values in §2's table for the others.
- [ ] **A.4 The faster signal calculation** (§3 point 5). *Accept:* it agrees with the old one to 10⁻⁹ on random and trained weights; under 100 ms at 3×100; time and memory at 9×100 recorded.
- [ ] **A.5 Analysis programs:** those used here read the sizes from the run; the others stop with a clear message on a size they don't know. *Accept:* unchanged output on an old run, and a correct or refused result on a 9×24 one.

**Stage B: the game**
- [ ] **B.1 Settings and start panel.** A "Brain sizes" part of the panel: the four brains across, the four sizes down, and a button back to the defaults. Start passes them to the brain it launches. `cat_mouse.q` takes the same names. *Accept:* Godot tests that the panel's numbers reach the brain, that the game's defaults equal the brain's, and that a refused size is explained on the panel.
- [ ] **B.2 The brain view at any size:** each brain's own shape from the brain's `hello`, the central brain scaled to fit, a big enough message buffer. BRAIN_WORLD_INTERFACE.md updated. *Accept:* screenshots at 3×12, 9×12, 3×100 and 9×100, all brains together and one at a time, with nothing cut off; a 9×100 brain watched for 60 s without losing the connection; a recorded run replays.
- [ ] **B.3 Eyes and whiskers of any number** (§3 point 3). *Accept:* world tests at 8, 16 and 96; the 8-slice world is unchanged.

**Stage C: try them**
- [ ] **T.1 Smoke and timing:** every size in §4 for 500 bars. *Accept:* none fails; thinking time and memory tabled; the cost in §4 replaced by a measured one.
- [ ] **T.2 The runs** in §4, from a zsh script, `scripts/experiments/sizes_experiment.sh`, with sizes, seeds and length as settings. *Accept:* all runs complete, paired report, predictions scored.
- [ ] **T.3 Pictures:** a trained brain of each size, what it has learned and what it does, from the game's `--shot`. *Accept:* one of each per size, in the note.

**Stage D: write it down**
- [ ] **D.1 `researchNotes/BRAIN_SIZES.md`:** a short summary, one table over all sizes, then each group with its pictures and what it teaches, and what sizes to avoid. *Accept:* every number traces to a run in `results/`.
- [ ] **D.2 The other documents:** README and CLAUDE.md (settings, tests), BAR_STRUCTURE.md, CONSTANT_SCALING.md §6 (which says columns are fixed), PROJECT_STRUCTURE.md. *Accept:* none still says a size is fixed when it isn't.

## 7. Decisions for the user

1. **What should more sight inputs mean?** (a) A finer eye: 16 inputs, 16 slices of the view. (b) The same 8 slices, spread over more cells. **Recommendation: (a).** With (b) the extra cells stay dark.
2. **What should more central outputs mean?** (a) More slots voting for today's 8 moves. (b) More moves, such as 16 directions. **Recommendation: (a) here.** (b) changes the cat's body and is already the vision plan's V.16.
3. **Where should the reward brain's energy enter a wide brain?** (a) At the right edge, as now, where a wide brain never hears it (§2 point 8). (b) Beside the outputs, as far from them as today. **Recommendation: (b).** At 12 columns it is the same cell, so the default doesn't change.
4. **When?** `credit-trace` is marked as next, and it changes how deep brains learn. (a) This plan first, then its deep sizes again after `credit-trace`. (b) After `credit-trace`. **Recommendation: (a).** The settings are useful to every later plan, and only the deep sizes would need repeating.
5. **The sizes in §4:** any to add or drop?
6. **If a size hunts better than today's,** should it become the default? **Recommendation:** decide then, after it has been confirmed on fresh seeds and in every world.

## 8. Risks and overlaps

- **Many comparisons.** With 20 sizes in one or two worlds, one or two will look different by chance. Hence the second set of seeds.
- **The reward brain has misbehaved at other sizes before** (old notes report energy piling up above 3×5). Watch `brainEnergy` in T.1.
- **Memory at 9×100:** the signal calculation's matrix alone would take about 400 MB per brain as written now, which limits parallel runs unless A.4 avoids it.
- **Other plans:** A.1 does the stacking half of the vision plan's V.C3. The evolution plan says columns can't simply grow; after Stage A they can. The parameters plan counts these sizes among its hard-coded values. Update each when this one is done.

## 9. Progress log

- **2026-12-26.** Written at the user's request. Read the brain, the constants, the game's panel and brain view for everything that assumes a size. Calculated §2's tables from the existing start-up formulas and timed the size-dependent functions on random weights. No brain was run at a new size, and no code was changed.
