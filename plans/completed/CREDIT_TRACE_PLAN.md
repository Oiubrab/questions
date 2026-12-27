# Plan: rewards that follow the energy (the brain's profile and its history)

> **Completed 2026-12-26.** Built: the averaged move, the energy trace, lessons that reach only the energy they are about, one reward for a catch (§5). Tested with both fundamental experiments in a shorter form (§6): more catches in every world with walls, most of all with a dog; no new strategy when the world changes; still stuck at walls. **Not done: goal 2, that a deep brain (9 rows) learns.** The deeper brains were dropped from the test when the plan was cut down to finish it, and this note didn't say so until 2026-12-27; `BRAIN_SIZES_PLAN.md` (branch `brain-sizes`) takes it on, with 100 × 100 as its target. Also not done, and for other plans: the reward for closing in (§2a, C.8 to C.10), telling a dog from a mouse and seeing walls (`vision`). The analysis behind it is [CREDIT_ASSIGNMENT.md](../../researchNotes/CREDIT_ASSIGNMENT.md); §1 to §4 describe the brain as it was before.

## 0. Goal

The user (2026-12-13): "what we need to do is have a much better profile of the brain sitting side by side with the brain, so that when we apply our reward functions, those functions can better represent the successes and failures of the brain in catching the mice … if you catch food and you eat it, you get a rush of endorphins that solidifies not just … the very action of putting the food to your mouth, but the action of getting to the food in the first place … not only do you need a comprehensive idea of like where each bit of energy goes in the brain, you also need a history of where that energy goes as well, so that a reward can reward, say, 10 steps back, and it can also reward all those energy steps that were more effective to get the cat to the goal."

**What it is for (user, 2026-12-26):** "We're trying to build a general system of learning and understanding here … the only point of having a goal in the first place is to generate complexity and structure and some kind of generalized understanding in the movement of data through this matrix … It's just about a basic look back and then improve whatever is looking back … What I want to see from this kind of improvement is more creativity emerging … More solidifying of strategy that … may or may not end up being more effective at catching mice, but has … some kind of plan to it."

And, the same day: "we shouldn't lose the judgment of … how many times it catches the mouse … there is a simple goal, but there's a greater goal … I still want that simple goal to be optimized, at least in the short term."

So there are two goals, and every arm is judged on both, on fresh seeds 65–80, **by the two fundamental experiments** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)): worlds of rising complexity, and conditions that change halfway through a life. The single worlds below help to explain what those show.

**The simple goal: catch mice.**
1. **Today's brain catches at least as many** as the base arm at depth 3, in the open field and in pillars, rooms and blink. More is better.
2. **Depth 9 learns:** aim ≥ 0.7 in ≥ 14/16 seeds by 20,000 bars at `--central-rows 9`.
3. Aim at depth 3, and re-learning at every depth, no worse than base.

**The greater goal: a general system that learns, where structure, strategy and creativity emerge** (task C.12 builds and checks the measures):

| Question | Measure |
|---|---|
| Is there a plan? | How much a cat's past moves tell about its next one beyond what its present senses already tell |
| Does a strategy settle? | How alike a cat's habits are in one stretch of its life and the next |
| Is it the cat's own? | How far cats that lived with the same settings differ from each other in what they do with the same senses |
| Is there variety? | How many different runs of moves a cat uses, so that settling isn't one rut |
| Does activity live in the brain? | How long energy stays inside, and the loops it runs in (`structure.q`) |

**When the two disagree,** the plan reports both and the user decides. A change that costs catches doesn't become the default without their word, and a gain in catches that comes from every cat doing the same simple thing is reported as that.

## 1. Why (summary of the analysis)

From CREDIT_ASSIGNMENT.md, measured by replaying trained brains with an energy-lineage probe:

- **Today's rewards strengthen every synapse used, wherever its energy went.** In today's 3-row brain that's nearly right: one vision unit crosses the brain each bar and moves the cat, and 93–97% of what a bar's reward strengthens carried it.
  - **No longer true since 2026-12-25.** Until then about 70% of the reward brain's energy was lost and never reached the central brain. Now one of its units enters nearly every bar. In the one brain looked at since (3 rows, open field), the rewarded share is **0.63**, 82% of bars end in a tie, and sight still wins 96% of them. So the dilution below has come to depth 3 as well, and this plan has something to gain there. `REMEASURE_PLAN.md` M.2 (branch `remeasure`) measures it properly.
- **In deeper brains a large share of each reward lands on the meta-brain's energy**, which enters the central brain's right column and leaves by other slots. At depth 6 about a quarter of a bar's synapse uses carried energy to a losing slot; at depth 9, a third (without the latch below) to more than half (as run). Those routes are rewarded and punished at random, in the lower central rows every slice's path must cross.
- **The approach before a catch** is rewarded equally over 20 bars. At depth 3 those bars are almost all good moves; at depth 9, 14–18% of them were moves away from the mouse. *(2026-12-26: that is no fault to correct. A move away can be the way round a wall; §2c.)*
- **A bug, now fixed** (2026-12-13): above 24 steps per bar (8+ central rows) the meta-brain's output latched on, so all five meta outputs fired every bar. Every depth-9 result before the fix (CATCH_RATE_PLAN §6.7 and §6.8) ran with it, so depth 9's real level is unknown until this plan's base arm measures it.
- Energy rarely spans bars in a trained brain (1–12% of the winning energy's path is from earlier bars), so the history the rewards need is a history of *moves*: each bar's traced path.

## 2. Design intent that applies

- **The user's principle goes into the default** (CLAUDE.md; revival §2): once built, rewards follow the energy by default, with a flag that restores today's rewards as the baseline. It gets revival §2 point 14.
- **Hebb stays unconditional** (revival §2 point 7): every use is reinforced whatever the trace says. The trace changes only the outcome-dependent rewards (the direct reward and the catch reward).
- **Constants come from the equations** (revival §2 point 10): constants are derived, not hand-tuned; any new number is a flag with a documented default.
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

## 2c. One reward for a catch (user, 2026-12-26)

The user: "The intention was to just look back, from a particular catch over … a significant time for which the cat was probably chasing the mouse, and then improve all of those actions, even if they're moving away from the mouse … because it might move away from the mouse to get to the mouse, like if it's getting around an obstacle. If you're improving the cat just on heading towards the mouse only, then that will break the whole system." And: "the [catch] boost and the strategic reward … should be the same thing", with the meta-brain in control.

**Today there are two rewards, and neither is this.**

| | Catch boost | Strategic reward |
|---|---|---|
| When | at a catch | every bar, once there were 3 catches in the last 200 bars |
| Reaches back | 20 bars, fixed | 20, 40 or 80 bars, set by the meta-brain |
| Strength | ×1.5 a bar, fixed | ×1.1 or ×1.21 a bar, set by the meta-brain |

The strategic reward and its 3-catch rule came with the Fortran original (first in git on 2025-12-24, `03aeefb`) and were carried into q. The user didn't ask for them.

**The design: one catch reward.**
- **When:** the cat eats. Nothing else sets it off: no 3-catch rule, nothing every bar.
- **What:** every route used in every bar of the look-back, whatever the energy did: moved the cat, voted for another way, or was still circulating. A bar in which the cat stayed still counts like any other.
- **How much:** the same for every move, towards the mouse, away from it, or made while it was hidden. No weighting by direction. The cat needs only its own history and the fact that it ate, so no world truth is used.
- **The meta-brain sets the reach and the strength,** by its first and second outputs, read at the bar of the catch. Its own reward stays as it is: full is good, starving is bad.

**Why everything** (user, 2026-12-26): "Everything should be strengthened when it comes from the point of view of … the cat having a full stomach. In the same way that any creature, if it's registering its needs being satiated, then it will remember whatever actions or inaction it needed to execute in order to repeat that satiation." It also protects revival §2 point 3 (activity that lives in the brain): rewarding only the energy that moved the cat would favour energy that goes straight through and out, and training already does that. A unit stays 14.3 steps in an untrained brain and 8.2 in a trained one, and the states on loops go from 4.2 to 0.6 (OBSTACLES_RESULTS §4.4).

Moves that didn't matter are strengthened too. Over many catches the ones that keep leading to food are strengthened most.

**Still pulling the other way:** the direct reward punishes a move away from a mouse in sight. Behind a solid wall the mouse is hidden and there is no direct reward, so a detour is safe from it. Round a corner where the mouse still shows, or a see-through wall, it isn't. §2a's −dS/dt has the same pull. C.7 measures it.

**The balance with punishment changes.** Today's 4 punish calls are derived from what the two old rewards give a used route: 0.73 in log weight (`.scale.commonMode`), most of it (0.48) from the strategic reward. If each move is rewarded once, for the meal it led to, that falls to about 0.10, and the same formulas would give 1 punish call and hebb 37 instead of 4 and 252. See decision 13.

## 2d. The move is the average of every output (user, 2026-12-26; comes first, task C.0)

The user, on learning that a tie went to the lowest slot number: "we respect any energy that gets to the output … treat multiple activated output neurons as the same way as, say, when you're on a keyboard, if you press the up and the left arrow key, then you're moving diagonally … we just take an average of the direction … It doesn't have to be one of the 8 directions … the weighted average … it moves more to the direction that is represented by the slot with 2 energy units in it."

**The rule.** Each output slot is an arrow in its direction, as long as the units in it (0, 1 or 2). The cat moves along the sum of the arrows.
- **Any heading** is possible, not only the 8. No slot number decides anything.
- **How far:** as now, by the units in the fullest slot. The average sets the direction only. (Two arrow keys don't make you slower.)
- **Arrows that cancel** (left and right alike): the cat stays where it is, as with two opposite keys.
- **There is no winner and no loser any more.** All energy that reached the output made the move. What is left to tell apart is energy that came out and energy still inside, so C.1 to C.3 get simpler and decision 1 falls away.

**What stands in its way: the reward brain's constant push.** In the open field 78% of moves have exactly two units out: sight's, and the reward brain's, which leaves by nearly the same slot whatever the mouse does. The old rule hid it, because it loses every tie. Averaged, it bends every move. With one unit from sight and one fixed unit, the best aim any wiring can reach is 1, 1, 0.92, 0.38, −0.38, 0.38, 0.92, 1 for the mouse in each of the 8 slices from the push round: **0.65 on average.** A mouse opposite the push can't be aimed at. The trial of 2026-12-25 that added the votes as arrows (`VISION_PLAN.md` §8.3) got 0.58 in the open field, and lost over half the catches; it wasn't known why. This is the likely reason.

So the average is tested with that push and without it (`--meta-entry none`: the reward brain still sets how far back and how strongly rewards reach, and its energy no longer enters the central brain). Without it the cat has nothing to move it when it senses nothing at all; the share of still moves is watched.

## 3. Pre-registered predictions (written 2026-12-13, before any run)

- **PC1. Depth 3:** the full trace (C.3 + C.4) is no worse than base: alignment CI lower bound above −0.03, ≥ 14/16 seeds ≥ 0.7, catches not significantly lower. A gain, if any, is small (the rewarded share is already 0.93–0.97).
  - *(2026-12-26: written when the rewarded share at depth 3 was 0.97. It stands as written; with the share now near 0.63 a larger gain is possible, and is not claimed.)*
- ~~**PC2. Depth 9:** the trace on direct rewards (C.3) beats base by ≥ 0.05 at 10,000 bars, paired CI excluding 0, and conflicted traffic (CONSTANT_SCALING §9.1) falls below base's.~~ *(Withdrawn 2026-12-26, before any run: its arm is gone, §4.)*
- **PC2b (2026-12-26). Depth 9:** full beats the `catch` arm, which differs only in the trace, by ≥ 0.05 at 10,000 bars, paired CI excluding 0, and conflicted traffic falls below base's.
- ~~**PC3. Depth 9:** adding the move history (C.4) beats the trace on direct rewards alone at 20,000 bars, and the share of away moves rewarded by the catch boost falls (it can't rise by construction, since it is weighted by move quality).~~ *(Withdrawn 2026-12-26, before any run: rewarding away moves is the design, §2c.)*
- **PC3b (2026-12-26). Depth 3, open field:** the `catch` arm is no worse than base: alignment CI lower bound above −0.03, catches not significantly lower.
- **PC4. Depth 9 at 20,000 bars:** the full trace reaches ≥ 14/16 seeds ≥ 0.7. This is the target, and I'm not confident it will pass.
- **PC5. Spontaneity and re-learning:** weights-only deviation at depth 3 not below base's (Hebb is untouched); runs missing 0.6 after the leg reversal no more than base at depths 3 and 6.
- **PC6. Guard worlds at depth 3:** no significant loss in catches or alignment in pillars, rooms or blink.
- **PC7 (2026-12-26). Rooms:** full catches significantly more than base, because that is where hunts are longest and need moves away. I'm not confident of this one.
- *(2026-12-26: PC1–PC7 are about the simple goal, PS1–PS3 about the greater one, §0.)*
- **PS1 (2026-12-26). Own ways:** cats with the look-back alone differ from each other more than base cats do. Base rewards every cat for the same thing, heading for the mouse.
- **PS2 (2026-12-26). Settling:** with the look-back alone, a cat's habits are more alike from one stretch to the next late in its life than early.
- **PS3 (2026-12-26). A plan:** past moves tell little more about the next one than in base. The brain is nearly empty at the end of most moves, so there is little to carry a plan from one move to the next. If energy stays longer when every used route is rewarded, this should rise with it.
- **PS4 (2026-12-26). Catches** fall with the look-back alone, and don't die out in the open field.
- **For the fundamental experiments:** predictions for the arms are added once C.13's reference is in, before C.6.
- **For C.0** (2026-12-26, written before its code; the trial of §2d had been seen). *lowest* is the old rule, *average* the new, *quiet* means `--meta-entry none`:
  - **PV1.** Average alone loses in the open field: aim 0.55–0.65, against 0.86.
  - **PV2.** With average, aim no longer falls with the slot's number: at level 4, directions 0–1 less 6–7 is within ±0.15 in average + quiet (0.53 now).
  - **PV3.** Average + quiet is no worse than lowest in the open field (aim within 0.03, catches not significantly lower).
  - **PV4.** Average + quiet is the best of the four at levels 4 to 6, with a score of at least 0.20 at level 4 (0.06 now).
  - **PV5.** Quiet by itself, with the old rule, doesn't cure level 4: its score stays under 0.12.
  - **PV6.** Quiet costs something where the mouse is often hidden: more still moves at levels 1 and 2. I don't know which way catches go there.
- **For C.11:** to be written once decision 11 is made, before any run. The measures: aim 1, 2 and 5 moves after a hit with the mouse in sight, and catches in pillars and in the open field.

**For C.6, written 2026-12-26 before it is run** (they replace every prediction above, which was made for brains that are gone):
- **CT1** The new brain catches more than the old one at every level with a dog (levels 4–6), interval clear of 0.
- **CT2** At levels 1–3 it catches more too, by less: 10% to 40%.
- **CT3** In the open field it is within 5 catches per 1,000 bars of the old one.
- **CT4** After each change it settles at least as high as the old brain; where walls come, it is back within 2,000 bars.
- **CT5** The look-back alone catches less than half as much as the new brain at every level, and its plan and variety measures (§0) are no higher. If they are higher, the user hears both.

## 4. Arms (C.6)

| Arm | Depths | What |
|---|---|---|
| base | 3, 6, 9 | today's rewards (`--credit usage --catch-reward legacy`) |
| look-back | 3, 6, 9 | the one catch reward (§2c) on every route used, and no move-by-move direction reward; walls still hurt. The user's idea by itself |
| catch | 3, 6, 9 | the one catch reward (§2c) on every route used (`--credit usage --catch-reward one`): what merging the two rewards does |
| full (default) | 3, 6, 9 | the one catch reward on every route used, and the direct reward on the trace: what following the energy adds to the move-by-move reward |
| narrow | 3, 9 | as full, with the catch reward only on the routes that moved the cat (`--catch-routes winning`) |
| full + Phase D off | 9 | the full trace with `--depth-scaling off` (whether Phase D still adds anything; §7 decision 5) |

Open world (depth 9 to 20,000 bars, scored at 10k and 20k), re-learning `A:10000,L180:5000,A:5000` at each depth, guard worlds at depth 3. Fresh seeds 65–80. Flag names are provisional until C.5. *(2026-12-26: `catch` replaces an arm with the trace on the direct reward only. There, losing routes would have lost their punishment and kept both old boosts.)*

## 5. Tasks

**The finish line (user, 2026-12-26: "I just want this thing to be … done so I can move on to other plans").** What is left, in this order, and nothing is added:
1. **C.0** settle the averaged move on today's brain (the 1-to-1 wiring), with one quick check.
2. **C.1 to C.5** the reward: what each bar's energy did, one reward for a catch.
3. **C.6, C.7** one full test at today's brain size, both fundamental experiments, and the report. It says what happens when the cat hits a wall, because the user sees it getting stuck there.

**Out of this plan:** telling a dog from a mouse (by how it looks, such as its size, and not by a label: the user) and seeing walls go to the `vision` plan, which is about both. C.8 to C.10 (the reward for closing in) are parked for a plan of their own. C.11 is answered by C.0. The arms at depths 6 and 9 are dropped from C.6: the brain they were written for is gone.

### First: the move
- [x] **C.0** The move is the average of every output (§2d): any heading, sent as a real number of slots; `--steer average|lowest|random` (default average). The reward brain's energy enters the central brain only while the cat senses nothing (`--meta-when idle`, the default; `always` is as before), because its constant push otherwise bends or cancels the average. *Accepted on:* `--steer lowest` with the other old settings reproduces every old digest; tests of the average and of replays; the quick check `wired` on today's brain (log, 2026-12-26). Both fundamental experiments are C.6.

### The profile: an energy trace alongside the brain
- [x] **C.1** The trace (`q/modules/brain/trace.q`, `.trace`). Built more simply than first written: a route (cell, way in, way out) already says where its energy went next, so each output's routes are found by going back from its exit through the routes used in that bar, across the brains. Propagation is untouched. Two units that met in one cell by the same way in are one to the brain, and count for both outputs; energy left inside from an earlier bar has only this bar's part of its way. *Accepted on* (`test_trace.q`, both kinds of brain): every route of a lone unit is given to the slot it left by, over 300 bars; followed forwards instead of back, the same routes, over 200 busy bars; about 0.025 ms a move.
- [x] **C.2** The record. For each bar of the last 100: every route used (so every output's share of them, by C.1), the heading, what was seen, and the reward brain's reach and strength; and for the whole hunt since the last meal, up to 600 bars (one minute), every route used in each bar. A window of N bars is N x the time stretch in the game. The routes of the last 100 bars are saved with the weights, as before; the hunt isn't, because a loaded brain starts a new one.

*(2026-12-26, §2d: with the average there is no winning and losing slot. Read "winning" in C.1 to C.5 as **energy that came out this bar**, and drop the losing set; `--catch-routes winning` becomes the routes whose energy came out. C.0 decides this for good; the tasks are rewritten once it is in.)*

### Rewards that use it
- [x] **C.3** Each output learns from its own direction (`--credit own`, the default): its routes are reinforced if that way was towards the mouse and punished if not, wherever the average took the cat. **A wall hurts only what went into it; along it or off it costs nothing (the user, 2026-12-26).** The world says which side of the mouse the move went (`sin`) and which way the wall lies (`wall`). `wall` does only the second part; `shared` is the old rule. Energy still inside learns nothing until it comes out. The dog's lesson still goes to the whole bar.
- [x] **C.4** One reward for a catch (`--catch-reward one`, the default; `legacy`: the old boost and strategic reward). Every route used in the hunt gains equally for each use, moves away, stillness and circling energy included; the reward brain's first output sets the reach (a third, two thirds or all of the hunt), its second the strength (1 or 2). A route gains at most as if used 20 times. *Accepted on:* `test_catch_reward.q`.
- [x] **C.5** Flags `--credit`, `--catch-reward`, `--hunt-memory`, `--move-reward`, `--meta-when`, recorded in `brain_summary.csv`; the new rules are the default; punish calls and Hebb follow from the new reward by the existing formulas (1 call, hebb 51). `--steer lowest --meta-when always --catch-reward legacy --credit shared` is the old brain, byte for byte. `--catch-routes` and `credit_log.csv` weren't built: nothing needs them.

### Whom to listen to (§2b)
- **C.11** Answered by C.0 and C.3: no vote is settled any more.

### The proximity-and-approach reward (§2a)
- *(not done, parked)* **C.8** Analysis and write-up (no runs): what R does to learning at depth 3 against today's direct reward (expected sizes of the two terms per bar, on existing logs), where R enters (§7 decision 7), the form of g and dt (decisions 8–9), the sensed separation (decision 10), FLEE and the dog. Then predictions added to §3 before any run.
- *(not done, parked)* **C.9** Build: the sensed separation as an input from the world; R and its use as decided; flags for every constant (documented defaults); the old direct reward kept as the baseline arm. Acceptance: tests for the rule's terms on hand-made moves (approach, retreat, sideways, near and far), and that the baseline arm reproduces the golden digest.
- *(not done, parked)* **C.10** Test against today's reward and against the trace arms of §4 on fresh seeds; results in §6.

### Test
- [x] **C.13** *(first of all tasks)* Build the two fundamental experiments (their note, §4): several dogs and a schedule of conditions in the game, one driver, one report; then run both on today's brain as the reference for every plan. Predictions for today's brain go into the note before the run. *Accept:* game tests for several dogs and for each kind of change; the brain gets no message about a change; the same seed gives the same walls whatever the brain; a run without the new settings is unchanged, move for move; the scripted cats give sensible curves (the planner above the reactive cat, the reactive cat above the random one, at every level); the reference is in the note.
- [x] **C.12** The measures of §0, in `q/modules/analysis/strategy.q`, from logs the runs already write (senses, moves). *Accept:* on scripted cats whose answers are known: the reactive and the random cat score no plan, and the persisting and the planning cat, which remember, score clearly above them; a control with moves shuffled among moments with the same senses scores zero. Built before C.6.
- [x] **C.6** Both fundamental experiments, cut to what decides this plan (the user, 2026-12-26: two hours was far too much): `new=` (the default) against `old=--steer lowest --meta-when always --catch-reward legacy --credit shared`, seeds 65–80, lives of 16,000 bars. Rising complexity: open field, 6 walls, 6 walls + 3 mice, the same + a dog (the open field and the 3 mice are the first halves of the lives that change). Changes: walls come, a dog comes. Predictions CT1–CT4 in §3, at these levels only; CT5 and the look-back arm are dropped, and so is the return to the first world.
- [x] **C.7** Reported in §6: both experiments, CT1–CT4, walls, and whether the strategy changes.

## 6. Results

### The full test (C.6; 2026-12-26, `results/fe_final`, seeds 65–80, new brain against old, paired)

Catches per 1,000 bars, bars 4,001–8,000 of each life:

| World | old | new | difference [95%] | better in |
|---|---|---|---|---|
| open field | 75.4 | 76.7 | +1.3 [−1.5, +4.2] | 10/16 |
| 6 walls | 37.0 | 46.5 | +9.5 [+4.5, +14.8] | 13/16 |
| 6 walls, 3 mice | 71.4 | 78.9 | +7.5 [+3.8, +11.6] | 14/16 |
| 6 walls, 3 mice, a dog | 18.4 | 39.0 | +20.6 [+16.0, +25.0] | 16/16 |

**When the world changes** at bar 8,000 (catches per 1,000 bars; "raised there": the same brain in the new world from birth, at the same age):

| | before | first 2,000 bars | last 2,000 of 8,000 | raised there |
|---|---|---|---|---|
| walls come, new | 76.8 | 43.2 | 47.3 | 47.1 |
| walls come, old | 76.5 | 34.2 | 32.1 | 40.9 |
| a dog comes, new | 78.1 | 34.9 | 42.3 | 40.2 |
| a dog comes, old | 71.9 | 19.3 | 23.6 | 22.0 |

**It copes with a change, but doesn't find a new strategy.**
- After a change the new cat does as well as one raised in that world (+0.2 [−3.3, +3.8] with walls, +2.1 [−3.1, +7.3] with the dog). The old cat was left worse off by walls (−8.8 [−14.9, −2.2]).
- Its habits (which way it goes for each sight of the mouse, with or without a wall in reach) hardly go on changing inside the new world. With walls no more than a raised cat's drift at the same age (+0.003 [−0.023, +0.026]); with the dog a little more (+0.018 [+0.004, +0.033], on a scale of 0 to 1), while catches rise by 7.4 [+3.4, +11.7]. It doesn't come nearer to the raised cats' habits.
- The big shift when the dog comes (0.45) is there at once, so most of it is a response to a new sight, not something learned.
- So it goes on aiming at the mouse, which works in all these worlds. Bites hardly fall (18.3 to 15.9 per 1,000 bars).

**At walls** it isn't better in the plain 6-wall world: hits 208 per 1,000 bars against the old brain's 133, hit again at once 74% against 47%, moving by a wall 9% of the time against 22%. With the dog, hits are 92 against 177. No ambush: about 1% of catches follow a second of waiting by a wall.

**Predictions:** CT1 held (at the one dog level run). CT2 held (+26% and +11%). CT3 held. CT4 held: it settles higher after both changes, and where walls come its first 1,000 bars (45.9) are already at its settled level (45.6), with a dip to 40.4 between. CT5 wasn't tested.

**Not run:** two dogs, 10 walls, walls that move, a dog leaving, few mice, the return to the first world.

### Quick checks while building


**Quick checks on today's brain** (seeds 901–908, 8,000 bars, the second half; catches per 1,000 bars; hits: moves in 1,000 stopped by a wall, with 6 walls). They guided the building and are no substitute for C.6.

| Brain | open field | 6 walls | 6 walls, 3 mice, a dog | hits | aim, 6 walls |
|---|---|---|---|---|---|
| old: lowest slot | 75 | 34 | 20 | | |
| average, the reward brain always pushing | 7 | 4 | 11 | 520 | |
| average, pushing only when idle; old rewards | 77 | 40 | 19 | 203 | 0.82 |
| + one reward for a catch, old constants (3 calls, hebb 243) | 75 | 29 | 14 | | |
| + the constants its formula gives (1 call, hebb 51) | 74 | 39 | 27 | 305 | 0.81 |
| + a wall hurts only what went into it | 74 | 46 | 28 | 224 | 0.83 |
| **+ each output learns from its own direction (the default)** | **74** | **42** | **38** | **222** | **0.83** |
| the look-back alone, no lesson for a move's direction (built before the trace) | 18 | 17 | 10 | | |

**At a wall.** About 80% of hits come while the mouse is out of sight. The brain isn't overloaded there: under 1 unit is left in it at the end of a bar. The cat pushes again because, seeing nothing, its next push comes from much the same energy: 84% of hits were followed at once by another with shared lessons, 72% now, and half the time it is 5 units away within 3 bars. It spends 24% of its life near a wall it just hit (32% before). More pain (3 or 6 calls) lowers hits little and costs aim.

## 7. Decisions for the user

1. **Energy that reached a losing slot**: when the move was good, should its routes get (a) nothing, (b) the opposite of the move's reward (it voted for a move the cat didn't make), or (c) the same as now? **Recommendation: (a)** to start; it removes the noise without adding a new signal whose effect on spontaneity is unknown. (b) can be an arm later.
2. **Energy still inside at the end of the bar**: credit it when it leaves, with the outcome of the bar it leaves in (recommended; it is 1–7% of a trained brain's uses), or ignore it.
3. ~~**Move quality for the history**~~ **Answered 2026-12-26: none.** Every move in the look-back counts the same, away moves included (§2c).
4. *(2026-12-26: now at every depth. It is what keeps the cat moving when it sees nothing, so "top" and "none" would have to keep that.)* **The meta-brain's energy can move the cat on its own** in 3–20% of bars at depths 6–9 (it reaches a slot and wins the tie). The trace will stop rewarding its routes for moves it didn't cause, but should it be able to drive the cat at all? Options: leave it (the trace handles the credit); enter it where it can't reach the outputs directly (`--meta-entry top|none` exist as experiments); or another design. This touches revival §2 point 9.
5. **Phase D (CATCH_RATE_PLAN §7 decision 9, carried here)**: it stays on as the default during this plan unless you say otherwise; the extra depth-9 arm shows whether it still helps once rewards follow the energy.
6. **Default**: this is your principle for how rewards should work, so by CLAUDE.md it becomes the default once built, with `--credit usage` as the baseline. Confirm, or keep it as an experiment until C.7.
7. **Where R goes.** The user said the meta-brain should *spike* on it. (a) R is an input to the reward (meta) brain, as satiety is now, and learning in the primary brain is shaped by the meta-brain's output; (b) R is the direct teaching signal that strengthens or weakens the primary brain's routes each bar, replacing today's threshold-and-count rule; (c) both.
8. **The shape of g(S)**: for example 1/S, or rising linearly as S shrinks; and whether it applies only while the mouse is visible.
9. **The time step**: per brain bar, or per world time (in the Godot world's real time a slower brain covers less ground per bar, which ties R to latency).
10. **The sensed separation**: a new sense (how far away the mouse looks), reported by the world only while the mouse is visible; whether it also enters the neurons (the vision plan's question) or only the reward.
11. **How is a tie settled?** (§2b) **Answered by the user, 2026-12-26: there are no ties. The move is the weighted average of every output, in any direction (§2d).** The options below are history. **Still open:** what becomes of the reward brain's constant push, once C.0 has measured it.
   - (a) By trust: each sense keeps a running record of how good the moves were that its units won, and ties go to the sense trusted most. Learned, and small; but it is a number beside the synapses.
   - (b) By the strength of the route: the unit that came by stronger synapses wins. It uses what the brain already has, and C.3 makes strength mean "this route made good moves".
   - (c) By chance (`--random-tie` exists; it cost 0.05 to 0.25 of aim when tested in the revival plan, §6 G.3(c)).
   - (d) Leave the lowest slot.

   **Recommendation: (b),** tried after C.3. The trace already knows which synapses each unit came by.
12. **How far back does a catch reach?** (§2c) At the catches measured after 2026-12-25's fixes, a hunt averages about 9 bars in the open field, 17 in pillars and 167 in rooms.
   - (a) The meta-brain picks 20, 40 or 80 bars, as now. In the open that runs over several earlier catches, so each move is rewarded many times; in rooms it covers at most half a hunt.
   - (b) The meta-brain picks how much of the hunt, back to the last meal: a third, two thirds or all of it. It then has a real choice in every world, and each move is rewarded at most once, for the meal it led to. The history has to be longer than today's 100 bars.

   **Recommendation: (b).**
13. **Punishment and Hebb under the new reward** (§2c). The formulas would give 1 punish call and hebb 37 (with decision 12 (b)).
   - (a) Hold both at today's 4 and 252 in every arm. They still satisfy the condition, which is a minimum, and the test then shows what the new reward does by itself.
   - (b) Let them follow the formulas at once, as revival §2 point 10 asks. Reward and punishment then change together, and a difference can't be put down to either.

   **Recommendation: (a)** for C.6, then a separate comparison of (b) before the default is settled.
14. ~~**What does the look-back strengthen?**~~ **Answered 2026-12-26: everything used during the hunt,** circulating energy and moments of staying still included (§2c). Only the routes that moved the cat is kept as a comparison (`narrow`, §4).
15. **Does the move-by-move direction reward stay?** It rewards each move for pointing at a mouse in sight and punishes it otherwise, so it teaches one strategy to every cat.
   - (a) It goes, and the look-back teaches alone (walls still hurt). Removing it from trained cats once halved their catches (revival §6), in an older brain.
   - (b) It stays beside the look-back.
   - (c) It only starts a cat off, and fades.

   **Recommendation: (b)** for the default, since catches still count, with (a) run beside it (`look-back` and `catch`, §4) to see what the look-back grows by itself. (c) is worth trying if (a) wins on the greater goal and loses catches. §2a's reward for closing in raises the same question, so it waits for this answer.

## 8. Progress log

- **2026-12-13.** The user proposed the idea after Phase D's results and asked for the analysis, a write-up and a plan. Analysis done (CREDIT_ASSIGNMENT.md; probe `q/programs/analysis/trace.q`, driver `scripts/probes/trace_depth.sh`): credit within a bar is nearly exact at depth 3, diluted by the meta-brain's energy at depths 6–9; the catch boost rewards away moves at depth 9; the meta latch bug found. Plan written with predictions PC0–PC6. Waiting on the user for §7 decisions and the go-ahead for C.1.
- **2026-12-13.** At the user's request (new rule: fix bugs when found, don't defer them to a plan) the meta latch was fixed directly (`bar_loop.q`: merge the meta output only after a step in which the meta-brain ran) and task C.0 and prediction PC0 removed. Checks: depth 6 byte-identical over 3,000 bars, golden digests unchanged, depth-9 output energy 1.8 a bar instead of 3.4 (as the probe's no-latch mode predicted), new regression test in `test_weights.q` (fails with the bug). The plan moved to `plans/future/` (not started).
- **2026-12-13.** Added §2a, tasks C.8–C.10 and decisions 7–10: the user's reward from closing in and being close (dR/dt = −dS/dt + g(S), the meta-brain spiking on it, eating the big reward carried back by the history), and the principle that rewards come from the brain's senses. Moved here from the Godot world plan, which now leaves rewards unchanged (the user: "any modification to the reward system should be made in the credit trace plan"). The sense-derived reward analysis (law of cosines, rejected alternatives, FLEE) came from that plan's G0.1 work. Not started.
- **2026-12-26.** The viewer plan's last fixes changed this plan's ground: the reward brain is heard in full, so most bars end in a tie and the rewarded share at depth 3 is near 0.63, not 0.97. Added the note in §1, §2b (the votes at a wall, moved here from what the user saw), C.11, decision 11 and a note at decision 4. Predictions PC1–PC6 are unchanged. Also since this plan was written: the q world is gone, so runs need `--lockstep --tick-rate 10 --even-steps false --mouse-moves jumps` to match its grain, and `bar_loop.q` is now `brain_side.q`. Merge `main` before starting. Not started.
- **2026-12-26.** Reading the plan, the user asked what the meta-brain controls, and settled the design: the catch boost and the strategic reward become one reward at a catch, set by the meta-brain, for every move of the hunt whichever way it went. Added §2c, decisions 12 and 13, PC2b, PC3b and PC7; rewrote C.2 and C.4 and the arms; withdrew PC2 and PC3 (nothing had been run); decision 3 answered. C.4 had given moves away from the mouse nothing, which was wrong. `main` is merged. Not started.
- **2026-12-26.** The user set a greater goal above aim and catches: they want a general system that learns, with creativity and strategies that settle, whether or not those catch more mice. §0 gained measures of plan, settling, own ways, variety and activity; added the `look-back` arm, C.12, PS1–PS4 and decisions 14 and 15. I first took catches out of the pass marks; the user corrected that: catching mice is still the simple goal, to be optimised at least in the short term, under the greater one. §0 now has both. Nothing run.
- **2026-12-26.** Decision 14 answered: a meal strengthens everything used during the hunt, stillness included. §2c, C.4, C.5 and the arms follow; `narrow` added as the comparison. To watch in C.7: under C.3 a losing route is no longer punished but still gains at a catch, about 0.10 in log weight, against 0.73 from the two old rewards. The north star in CLAUDE.md now names both goals, at the user's request.
- **2026-12-26.** The user set two fundamental experiments for everything in the project: rising complexity (walls, mice, dogs), and conditions that change mid-life. Defined in FUNDAMENTAL_EXPERIMENTS.md, put into CLAUDE.md, and made this plan's first task (C.13) and its main test. Nothing built or run.
- **2026-12-26.** C.13 and C.12 done. The game has several dogs (`--dogs`) and conditions that change (`--conditions`); `fundamental.sh` runs both experiments and `fundamental_report.q` reports them. Seven earlier world setups are unchanged, move for move. The plan measure finds a plan in the persisting cat (1.38 bits) and the planner (0.58) and none in the reactive or random cat. Reference on seeds 65–80 (FUNDAMENTAL_EXPERIMENTS.md §5.1): score 0.71 in the open, 0.37 with 6 walls, 0.06 once there is a dog; 8 of 10 predictions held (FR4 wrong, FR5 half wrong). A Godot test that relied on what a real-time cat happened to see now watches until it has seen enough.
- **2026-12-26.** The user, on learning that ties go to the lowest slot: "this is horrible". Measured (§5.2 of the same note), and they are right. The rule came from the Fortran loop, was copied by the q port, and was listed in the October audit (F11) without being fixed: a random tie-break lost aim then, because the old rule was hiding the reward brain's constant vote. Decision 11 put to the user again, to come first. Nothing changed in the brain.
- **2026-12-26.** The user moved the fix for ties to the front of the plan and set the rule: the weighted average of all outputs, in any direction. Written as §2d, C.0 and PV1–PV6. Found while planning it: the reward brain's constant push caps the average's aim at about 0.65 in the open field, which explains the failed trial of 2026-12-25. So the average is tested with the push and without.
- **2026-12-26.** C.0 built: `--steer average|lowest|random`, any heading in the game, logs and replay. `--steer lowest` reproduces all nine golden digests and a whole 20,000-bar life of the reference, byte for byte. Also fixed, with the new rule only: after a punished move the momentum bonus was reset to direction 0, so moves that way got a bonus they hadn't earned. **Screen** (seeds 901–908, 8,000 bars, second half; catches per 1,000 bars, at levels 0 / 2 / 4): lowest 77 / 35 / 11.0; average 7.6 / 2.9 / 6.0; average + quiet 74 / 12 / 10.6; lowest + quiet 73 / 9.8 / 11.8. The average with the push freezes in the open field (70% of moves cancel, and a cat that stays still gets no lesson). Without the push the cat stands still when it senses nothing (65% of bars at level 2). The slope of aim over slot numbers at level 4 goes from 0.53 to 0.09, and catches there don't rise.
  - **Added before its code: a fifth arm, average + idle** (`--meta-when idle`): the reward brain's energy enters the central brain only in a bar in which the cat senses no mouse, dog or wall. Predicted: as good as average + quiet at level 0 (74), clearly above it at level 2 (12) and near lowest (35) there, and no better at level 4.
- **2026-12-26.** Found on the way: two units that left by the same slot in different steps of a bar counted as one. With the average every unit counts. **Second screen** (same seeds; levels 0 / 2 / 4): average 8.8 / 5.9 / 9.1; average + quiet 75 / 18 / 13.5; **average + idle 75 / 45 / 13.8**, against lowest's 77 / 35 / 11.0. With average + idle, aim at level 2 is 0.79–0.84 in every direction. The prediction for idle held at levels 0 and 2 (better than "near lowest").
  - **The full test, changed before it is run:** seeds 65–80, both experiments, arms lowest (the reference of §5.1, which `--steer lowest` reproduces byte for byte), average + idle, and lowest + idle (is it the average or the push?). Average alone and average + quiet are dropped: the screens lost 90% and half of the catches at levels 0 and 2.
  - **Predictions:** PV7: average + idle beats lowest at levels 1–3, with the interval clear of 0, and is within 5 catches per 1,000 of it at level 0. PV8: it beats lowest + idle at level 2. PV9: at levels 4–6 its score stays under 0.15: the dog is a trouble of its own. PV10: aim falls by less than 0.1 from directions 0–1 to 6–7 at every level. PV11: after every change it settles no lower than lowest does.
- **2026-12-26. The full test `c0` was stopped at the user's word, unfinished, because the brain it tested changed.** Sight and touch entered the central brain by the same 8 cells; now each has cells of its own (built on `main` as `4f2bb73`, merged here; [CROSS_FLOW_ARCHITECTURE.md](../../researchNotes/CROSS_FLOW_ARCHITECTURE.md)). `--steer lowest` here gives the same digests as `main`'s new brain, so the averaged move is still the only difference between the branches' brains.
  - **What this undoes:** the reference of §5.1, both screens above and `c0`'s finished runs all belong to the old entrance. `--steer lowest` no longer reproduces the reference.
  - **When the test is run again, give it a new TAG.** `fundamental.sh` skips runs that are finished, so going on with `c0` (or adding arms to `ref`) would mix cats of both brains in one comparison. The scripted cats' runs have no brain and stay valid.
- **2026-12-26. The central brain has 5 rows now, not 3** (`main` `93ba0b7`, merged here). The user: outputs map 1 to 1, and a brain is never smaller than what feeds it. The reward brain's five outputs shared two cells; each has a row of its own. Derived constants: 17 steps, 3 punish calls, hebb 243. This matters for `--meta-when idle` and for the finding that the reward brain's push bends the average (above): both were measured with the shared cells, so they are open questions again for the new brain. As with the entrances, old runs can't be compared with new ones: use a new TAG.
- **2026-12-26.** The user capped the plan's scope: see "The finish line" at the top of §5. Next: a quick check of the averaged move on the 1-to-1 brain (tag `wired`, seeds 901–908), with what happens after a wall hit and how full the brain is.
- **2026-12-26. C.0 to C.5 built; both test suites pass.** Quick checks are in §6. What changed on the way:
  - **The reward brain pushes only when the cat senses nothing** (`--meta-when idle`). On today's brain the average with a constant push lost 90% of its catches; this is now the default, so it is a choice the user should know of.
  - **The one reward needed its own constants.** With the old ones (decision 13 (a)) it did worse, because three calls of punishment were set to outweigh a gain that is no longer there. The formulas' values (13 (b)) mended it, so they are the default.
  - **Pain for the whole bar taught the wrong thing:** more of it meant fewer hits and worse aim. The user, the same day: hitting a wall should be painful; moving along it or off it should be fine. With the trace only the energy that went into the wall is hurt.
  - Recordings from before today don't say on which side of the mouse a move went; on them the lesson is shared by the whole bar. A new recording, `walls_seed7.tape`, does.
  - Fixed: `CHANGES=""` in `fundamental.sh` meant the default changes, not none.
- **2026-12-26. C.6 and C.7 done** (§6). The new brain catches more in every world with walls, most of all with a dog, and does as well after a change as a cat raised in the new world. It does not work out a new strategy, and it still gets stuck at walls. The first start of the test lost its 64 changing lives, because `BACK=0` gave the game a condition of 0 bars; fixed in `fundamental.sh`, and those lives run again. The two scripts that measured this are kept beside the results (`final.py`, `change.py`).
- **2026-12-26. Plan completed** at the user's word and merged into `main` by pull request.
