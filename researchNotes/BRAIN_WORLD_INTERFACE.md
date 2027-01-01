# The world/brain interface

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

**What this is.** Task G0.1 of [VIEWER_UPLIFT_PLAN.md](../plans/completed/VIEWER_UPLIFT_PLAN.md). The world is moving into Godot and q becomes only a brain (the user, 2026-12-13: "a brain only interacts with the world through inputs and outputs"). This note lists everything that crosses between world and brain in today's bar loop, says which side owns it, and gives the message schema. **Rewards don't change** (the user, 2026-12-13): where a reward rule reads world truth today, the world measures that value and sends it, and the brain applies the rule as it is. Rewards derived from the brain's own senses, and the user's reward from closing in and being close, are in `CREDIT_TRACE_PLAN.md` (branch `credit-trace`) §2a. Line numbers are `q/programs/cat_mouse/bar_loop.q` on 2026-12-13; that file and the q world were removed on 2026-12-25 (viewer plan G6.1), and "the internal world" below means that q world.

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
| 216–258 | Strategic reinforcement, meta reward, relaxation, history | `rateCounter`, `satCell`, `fleeNow` | Brain (`fleeNow` from `goal`) | Nothing |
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

**Start of run.** Godot sends `{"t":"hello","v":1,"world":{seed, settings, tick rate}}`; q answers `{"t":"hello","v":1,"brain":{seed, architecture, senseRows, senseCols, centralRows, cols, stepsPerBar, wiring, learning, bars, satEdges}}`, then `ready`. A version mismatch stops both.

**End of run.** Either side sends `{"t":"stop","v":1}`: the world when it is done, the brain when it has lived its `--bars`. The brain sends its last `routes` if it is watched, then a `stop` of its own, which is always the last thing it says; it writes its files, waits for the world to hang up (at most `--goodbye-s`, 10 s) and exits 0. (Until 2026-12-27 the brain hung up first, and a world that was busy for those few milliseconds lost the last `routes`.) If the world disconnects without a `stop`, the brain still writes its files, says so, and exits 1. If the brain can't use a message, or fails, it sends `{"t":"error","v":1,"why":"…"}` and exits 1.

**The exchange.** The brain asks for senses when it is free: `{"t":"ready","v":1}` after `hello`, and from then on each `move` is also the next request. The world answers with its newest snapshot at once, or at its next tick if it has already sent the current one. (Pushing a snapshot every tick let them queue behind a busy brain; found in G0.2.)

**World → brain, in answer to a request** (`senses`):

```json
{"t":"senses","v":1,"tick":1234,
 "vision":3, "dogVision":-1, "visible":true,
 "whiskers":[0,0,1,0,0,0,0,0], "blocked":-1,
 "satiety":2.7, "goal":1, "dist":31.2}
```

- `vision`, `dogVision`: the lit input column (after the world's eye permutation) or −1 when nothing is seen; `visible`: whether the mouse is in sight (the direct reward applies only then, by default).
- `whiskers`: 1 where a wall is within reach, one for each whisker, evenly all round from the east on (`--whiskers`, 8 or a multiple); `blocked`: the whisker that points where the last applied move was blocked, or −1.
- `satiety`: the body's food store (D9).
- `goal`: +1 chase, −1 flee (re-learning worlds; +1 otherwise).
- `steer`, `pace` (mind-control plan, 2026-12-26): the direction a person holds, 0 to 7 in the order of the cat's own legs, and how fast they want to go; `steer` −1 when nobody holds a key, which is also what a message without it means, so older tapes play as they did.
- `gap` (pain plan, 2026-12-28): how far off, edge to edge, the nearest thing is that can hurt, a dog in sight or a wall; null if there is none, which is also what a message without it means. No input of the brain's: only the test setting `--feeling told` reads it.
- `dist`: the true distance to the mouse now (today's `prevDist`; the brain's adaptive threshold starts from the first one).

**With whole eyes** (`--eyes 1` or `2`; vision plan, 2026-12-26; off by default) `senses` also carries `left` and `right`: what each cell of each eye reports, 0 to 2 units, 6 cells a receptor in angle order (red, green and blue cone for a thing that looks narrow, then the same three for a wide one). `vision` and `dogVision` are then −1: the world names nothing. Without eyes both are empty lists, which is also what a message without them means, so older tapes play as they did. The brain's `hello` adds, in `grid`, `eyes` and `senses`: for each sense brain its rows, columns, first row in the stack, inputs, the columns above its outputs (`outs`) and the central columns they enter by (`entry`; outputs beyond those lead nowhere, `--let-go`). In `state`, both eyes' cells travel in one list, and so do their outputs.

**World → brain, the moment each happens** (events; changed in G1.1 from fields of the next `senses`, see §3):

```json
{"t":"ate","v":1,"bar":1229}
{"t":"bitten","v":1,"bar":1229}
{"t":"judged","v":1,"bar":1229,"cos":0.97,"dot":4.85,"dist":26.4,"dogCos":null,"dogDist":null,"blocked":false,"sin":-0.24,"wall":null}
```

- `ate`: the cat caught the mouse with this bar's move (sent before the mouse respawns). The brain records it for its catch rate and applies the catch boost.
- `bitten`: the cat touched the dog (sent before the dog respawns). The brain applies the inverse boost.
- `judged`: sent when a move has been applied (none when the cat didn't move): which bar's move it was; `cos`, the move's cosine to the mouse it was aimed at (today's `dotP`; the PG reward uses the same value; null when the cat was on the mouse); `dot`, the unnormalised move on that direction (the `--raw-dot-reward` baseline's `dotP`); `dist`, the distance after the move and any respawn (today's `currDist`); with a dog, `dogCos`, the move's cosine to the dog, and `dogDist`, the dog's distance before the move; `blocked` (since 2026-12-25), whether a wall stopped it (a message without it means no); since 2026-12-26 `sin`, on which side of the mouse the move went (positive: further on in angle order), and `wall`, which way the wall that stopped it lies, as a direction of the cat's own legs (0, 2, 4 or 6; null if none did). Measured by the world from its own state, exactly as the single loop computed them.

The brain never receives positions. The world-truth values are there because today's rules read them; replacing them with sensed ones is CREDIT_TRACE_PLAN §2a.

**Brain → world, at the end of every bar** (`move`): `{"t":"move","v":1,"bar":1229,"fromTick":1226,"dir":2,"dist":1,"brainUs":912.4}`. `dir` in angle order, after the brain's output wiring; `dist` = the winning slot's output count (0 = no move); `brainUs` = how long the brain took over the bar, in microseconds (plan §4.1). The world applies legs, the 5-units-per-count scale and walls.

**When a person steers** (`--takeover steering`, the default since 2026-12-26; [mind-control plan](../plans/current/MIND_CONTROL_PLAN.md)). Each `senses` carries the held direction, and the brain sends its own energy along the likeliest routes to that direction's outputs. The `move` that answers it carries the same `steer`. It is the brain's move: the world applies it and sends `ate`, `bitten` and `judged` for it. If no energy arrived in time (`dist` 0), the world makes the move itself and sends none of them, so nothing is learned. `learning` goes off while the person has the cat but holds no key.

**World → brain, when a person takes the cat or hands it back** (`--takeover watching`, plan D11): `{"t":"learning","v":1,"on":false}`. With learning off the brain still senses, thinks and sends moves (the world draws them and doesn't apply them), its weights stand still, and those bars leave no routes in the history buffer. While a person drives, the world sends no `ate` or `judged`: the moves weren't the brain's. The food still counts in the body's `satiety`.

**World → brain, when someone opens or closes the brain view** (plan G4.1): `{"t":"watch","v":1,"on":true,"every":50}`. It starts and stops the `state` messages below, and `routes` every `every` bars (0: only when asked). `{"t":"look","v":1,"part":0,"cell":17}` (plan G5.1) asks for one cell's synapses: `part` 0 is the primary brain, 1 the reward brain, -1 none; `cell` counts row after row. Neither is one of the senses: they never reach the brain's own code or the sense tape.

**Brain → world, one a bar while watched, for a large brain one every few bars** (`state`, sent right after the bar's `move`; [watch.q](../q/modules/brain/watch.q)). Everything in it is a copy of a value the brain had already worked out, so a watched brain learns exactly what an unwatched one does (`test_socket.q`). A grid is a string of digits, one a cell, row after row; an array holds one entry a picture. A brain the size of today's gives a picture after every step. A larger one gives fewer, at steps that shift from bar to bar, and a very large one (108 × 100) only every few bars: `--watch-cells`, `--watch-pictures`, `.watch.plan`. `routes` then come as many times more rarely. With a feeling (`--feeling learned`) it also has `felt`: `ways` (how dangerous each of the 8 is held to be, 0 to 1), `danger` (of the most dangerous), `feeling` (above 0 pleasure, below pain), `reach` and `strength` (how far back in 0.1 s, and how strongly, that teaches the big brain; strength 0: not at all).

| Field | What |
|---|---|
| `bar`, `out`, `rewardOut`, `slot`, `scope`, `magnitude` | The bar, the central brain's 8 outputs, the reward brain's 5, the winning slot, and what the reward brain asked for (bars back, strength) |
| `at` | The steps the pictures were taken after, from 0; the last step is always among them |
| `energy`, `into` | The stacked primary brain in each picture: units in each cell (0–2), and the direction each unit came in by (1–8, 0 for none) |
| `reward`, `rewardInto` | The same for the reward brain |
| `sightLeft`, `touchLeft`, `centralLeft`, `rewardLeft` | What left each brain since the picture before, by output slot: a digit, or above 9 the characters that follow it (`:` is 10), at most 78 |
| `speedLeft`, `speedInto`, `directionLeft`, `directionInto` | The same for the speed brain (by column) and the direction brain (by each way it can pull, `grid.moveDirs` of them), and what entered each from the central brain, by entry cell. The direction brain's are empty with `--output-brains series`. The `hello` message's `grid` says where the brains are and which columns their cells have (`directionRows`, `directionEntry`, `directionOuts`, `centralOuts`, `centralOutWays`, `paceLen` …) |
| `lost` | Units lost so far in the bar because the central cell they entered was full |
| `sight`, `touch`, `satiety` | The input vectors as they entered |
| `used`, `rewardUsed` | The synapses used in the bar, as indices: `cell × 64 + inDir × 8 + outDir`, directions in the brain's own order |
| `lessons` | What learning did since the last message: `[kind, count]` pairs (`reinforce`, `punish`, `strategic`, `catch`) |

The brain's `hello` describes the drawing it needs in `grid`: where the inputs and outputs sit (`inOff inLen outOff outLen`; each of `senses` lists the columns its input enters by, `ins`; until 2026-12-27 it gave the first, `inOff`), the reward brain's size (`rewardRows rewardCols`), its columns with an input and with an output (`rewardIns rewardOuts`), those of the speed brain with an output (`speedOuts`) and where its energy enters (`rewardEntry`, `rewardRow`).

**Brain → world, what it has learned** (`routes`, plan G5.1): when watching starts, every `every` bars, in answer to `look`, and once more when the run stops. `share` holds, for every primary cell, the share of its energy that its weights would send each of the 8 ways, whichever way it came in and before ways that lead nowhere are left out (whole ten-thousandths, cell after cell); `level` the mean log of each cell's 64 weights (whole thousandths); `rewardShare` and `rewardLevel` the same for the reward brain; `part`, `cell` and `synapses` the 64 weights of the cell last asked for (8 incoming × 8 outgoing directions).

**In q** (G1.2, G1.3): `.wire` ([wire.q](../q/modules/brain/wire.q)) encodes and decodes the messages, giving every field the schema's type; floats go out with 17 digits, so they arrive exact. [socket_loop.q](../q/programs/cat_mouse/socket_loop.q) (`--external-world --port N`) serves them, on this machine only.

**The sense tape** (`--record-senses FILE`): a header line `{"t":"tape","v":1,"seed":…,"flags":"…"}`, then every world → brain message the brain took, one per line, in the order it took them. `--senses-from FILE` runs the brain from it with no world.

## 3. Notes for the build

- **Lockstep reproduces today.** With one tick per bar and the world waiting (`--lockstep`), each bar's events arrive before the brain's next bar, which is today's order. In real time they can arrive bars later; the brain applies them to the routes, action, visibility and goal of the bar they name, from its history buffer (100 bars; an event older than that is counted and dropped, except that a catch still counts towards the catch rate). Built in G1.3; `test_tape.q` checks which weights a late event changes.
- **Why the events are their own messages (G1.1).** The reward rules draw random numbers (the noise on each reward), and so do the respawns. In the single loop the draws were interleaved: catch boost, mouse respawn, dog-contact boost, dog respawn, dog-approach punishment, direct reward. Sending `ate` and `bitten` before the respawns and `judged` after the move keeps that order in the internal world, so the split is byte-identical to the single loop (checked on 22 configurations). Since G1.2 the world and the brain each draw from their own stream, so the order no longer matters.
- **Order inside a world tick** (mouse step, apply move, catch, senses) must match `world_side.q` (mouse step before vision; move, catch and respawn after the brain's decision; the direction reward judged against the mouse the move was aimed at) so the lockstep baseline matches the internal world.
- **Satiety on world time** (D9) is identical to today at one tick per bar.
- **The bug fixed on 2026-12-13** (a catch bar's move judged against the respawned mouse) came out of this inventory; `judged.cos` is defined against the mouse the move was aimed at.
