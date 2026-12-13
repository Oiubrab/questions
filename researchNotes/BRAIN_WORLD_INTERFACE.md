# The world/brain interface

**What this is.** Task G0.1 of [VIEWER_UPLIFT_PLAN.md](../plans/inProgress/VIEWER_UPLIFT_PLAN.md). The world is moving into Godot and q becomes only a brain (the user, 2026-12-13: "a brain only interacts with the world through inputs and outputs"). This note lists everything that crosses between world and brain in today's bar loop, says which side owns it, and gives the message schema. **Rewards don't change** (the user, 2026-12-13): where a reward rule reads world truth today, the world measures that value and sends it, and the brain applies the rule as it is. Rewards derived from the brain's own senses, and the user's reward from closing in and being close, are in [CREDIT_TRACE_PLAN.md](../plans/future/CREDIT_TRACE_PLAN.md) §2a. Line numbers are `q/programs/cat_mouse/bar_loop.q` on 2026-12-13.

**Conventions used below.** Directions are in **angle order**, 0 E, 1 SE, 2 S, 3 SW, 4 W, 5 NW, 6 N, 7 NE (45k° from +x towards +y, with +y pointing down the screen as in Godot). Vision slices, touch cells and moves already use this order (BAR_STRUCTURE §2, §9).

---

## 1. Inventory: what the bar loop reads, and who owns it

| Lines | What | Today | Owner after the split | Crosses as |
|---|---|---|---|---|
| 35–37 | Re-learning world: legs, eyes | `legPerm`, `eyePerm` | **World** (the body) | Nothing: the world applies them before sending senses and after receiving moves |
| 35–37, 229, 342, 419, 431 | Goal (chase or flee) | `goalSign`, `fleeNow` gate the strategic and catch boosts and flip the direct reward | World (the re-learning schedule) | `goal`: +1 or −1 each snapshot |
| 50 | Catch rate | `rateCounter` from `catchTs` | Brain | Built from `ate` events |
| 57–59 | Satiety | the leaky store, decayed per bar | **World** (the body, D9) | `satiety` level each snapshot; the brain maps it to the reward brain's input cell (`.brain.satietyCell`) |
| 63, 380, 405–407 | True distance to the mouse | `prevDist`, `currDist`, `bestDist` (adaptive threshold) | World truth, measured by the world | `judged.dist` (after the move) and `dist` (before it) |
| 92–100 | Layout redraws | `--layout-every` | World | Nothing (the brain isn't told; it feels the walls) |
| 101–115 | Mouse step, evasive mouse, several mice, the dog's step | | World | Nothing |
| 116–127 | Vision | `visionSlice` (−1 when hidden), the eye permutation, blink, line of sight | World computes | `vision`: the lit input column, or −1 |
| 129–137 | Dog vision | `dogSlice` | World computes | `dogVision`: column or −1. The brain injects it with label 6, as today |
| 139–144 | Touch | `.world.whiskers`, `lastBlockedDir` | World computes | `whiskers` (8 × 0/1), `blocked` (direction or −1) |
| 146–167 | Meta cross-flow, efference copy | | Brain | Nothing |
| 170–206 | Propagation, pressure, drain | | Brain | Nothing |
| 216–258 | Strategic reinforcement, meta reward, decay, history | `rateCounter`, `satCell`, `fleeNow` | Brain (`fleeNow` from `goal`) | Nothing |
| 260–268 | Action | `outAction`, `moveDist` | Brain | — |
| 270–282 | Scripted policies | use the true vector to the mouse | **World** (controllers) | Nothing: a scripted controller drives the body instead of the brain |
| 294–307 | Move | `wiringPerm` (slot → direction), `legPerm`, ×5 units, `.world.move`, `blocked` | Wiring: **brain**; legs, scale, collision: **world** | `move`: direction (after wiring) and output count |
| 308–320 | Alignment, path distance | `moveAlignment` | World (a measurement) | Logged by the world; never sent |
| 321–360 | Catch, catch boost, respawn | `closestDist<2`, `satiety+:1`, the boost over 20 bars | Catch, respawn, satiety: world. Boost: brain | `ate` |
| 362–377 | Dog contact, dog approach | the inverse boost; the true vector to the dog for the approach punishment | Contact: world. Inverse boost: brain. Approach: measured by the world | `bitten`; `judged.dogCos`, `judged.dogDist` |
| 382–457 | Direct reward | `dotP` (true vector to the mouse), adaptive threshold, momentum, `visible`, `HIDDEN_REWARD`, PG | The rules: brain, unchanged. `dotP` and distances: measured by the world | `judged.cos`, `visible` |
| 460 | Re-learning goal alignment | `relearnGA` | World (a measurement) | Logged by the world |
| 461–462 | Efference copy, blocked reset | `lastMoveSlot`, `lastBlockedDir` | Brain; world | — |
| 470–486 | `simLog` | positions (world), energies and action (brain) | Split | Each side logs its columns; merged by bar for the analysis programs |
| 488–489 | Viewer frames | positions and brain values | Split | The world draws its own state; the brain publishes its own (plan §5.2) |

**World truth used by learning today** (measured by the world and sent; the rules that use it don't change): the true vector to the mouse (`dotP`, the PG reward), the true distance (the adaptive threshold), the true vector and distance to the dog (the approach punishment) and the goal sign. Everything else the brain uses is a sense (vision, touch), a bodily event (catch, contact) or the brain's own state.

## 2. The message schema (version 1)

JSON over WebSocket (D2). q serves; Godot connects. Every message has `t` (type) and `v` (schema version).

**Start of run.** Godot sends `{"t":"hello","v":1,"world":{seed, settings, tick rate}}`; q answers `{"t":"hello","v":1,"brain":{seed, flags, layout}}`. A version mismatch stops both.

**The exchange.** The brain asks for senses when it is free: `{"t":"ready","v":1}` after `hello`, and from then on each `move` is also the next request. The world answers with its newest snapshot at once, or at its next tick if it has already sent the current one. (Pushing a snapshot every tick let them queue behind a busy brain; found in G0.2.)

**World → brain, in answer to a request** (`senses`):

```json
{"t":"senses","v":1,"tick":1234,
 "vision":3, "dogVision":-1, "visible":true,
 "whiskers":[0,0,1,0,0,0,0,0], "blocked":-1,
 "satiety":2.7, "ate":false, "bitten":false,
 "goal":1, "dist":31.2,
 "judged":{"bar":1229,"cos":0.97,"dist":26.4,"dogCos":null,"dogDist":null}}
```

- `vision`, `dogVision`: the lit input column (after the world's eye permutation) or −1 when nothing is seen; `visible`: whether the mouse is in sight (the direct reward applies only then, by default).
- `whiskers`: 1 where a wall is within reach; `blocked`: the direction the last applied move was blocked in, or −1.
- `satiety`: the body's food store (D9); `ate`, `bitten`: events since the last snapshot.
- `goal`: +1 chase, −1 flee (re-learning worlds; +1 otherwise).
- `dist`: the true distance to the mouse now (today's `prevDist`, for the adaptive threshold).
- `judged`: present on the tick a move was applied: which bar's move it was, the move's cosine to the mouse it was aimed at (today's `dotP`; the PG reward uses the same value), the distance after the move (today's `currDist`), and with a dog the move's cosine and distance to it. Measured by the world from its own state, exactly as `bar_loop.q` computes them today.

The brain never receives positions. The world-truth values are there because today's rules read them; replacing them with sensed ones is CREDIT_TRACE_PLAN §2a.

**Brain → world, at the end of every bar** (`move`): `{"t":"move","v":1,"bar":1229,"fromTick":1226,"dir":2,"dist":1}`. `dir` in angle order, after the brain's output wiring; `dist` = the winning slot's output count (0 = no move). The world applies legs, the 5-units-per-count scale and walls.

**Viewer and control** (later tasks): `frame` (brain state, plan §5.2), `get` / `reply` (one cell's synapses, the route map), `stop`.

## 3. Notes for the build

- **Lockstep reproduces today.** With one tick per bar and the world waiting (`--lockstep`), each bar's `judged` values arrive with the next snapshot and are applied before the brain's next bar, which is today's order. In real time they can arrive bars later and are applied to the judged bar's routes from the history buffer.
- **Order inside a world tick** (mouse step, apply move, catch, senses) must match `bar_loop.q` (mouse step before vision; move, catch and respawn after the brain's decision; the direction reward judged against the mouse the move was aimed at) so the lockstep baseline matches the internal world.
- **Satiety on world time** (D9) is identical to today at one tick per bar.
- **The bug fixed on 2026-12-13** (a catch bar's move judged against the respawned mouse) came out of this inventory; `judged.cos` is defined against the mouse the move was aimed at.
