# Cross-Flow and Pressure Architecture

*New to the project? The words are explained in the [glossary](GLOSSARY.md).*

**Since 2026-11-02 the default brain is modular** (the user's design; obstacles plan §7 decision 4):

```
     vision (8 slices)            whiskers + blocked sense (8 directions)
            ↓ top cols 2–9                    ↓ top cols 2–9
   ┌──────────────────┐            ┌──────────────────┐
   │ SIGHT BRAIN 3×12 │            │ TOUCH BRAIN 3×12 │
   └──────────────────┘            └──────────────────┘
            ↓ bottom cols 2–9                 ↓ bottom cols 2–9
            └────────┐               ┌────────┘   each sense has cells of its own:
                     ↓ cols 2 4 … 16 ↓ cols 3 5 … 17   direction j = one of each, side by side
                 ┌────────────────────┐
                 │ CENTRAL BRAIN 5×20 │  ←  reward (meta) brain output, right column, a row each
                 └────────────────────┘
                           ↓ bottom cols 2–17, two a direction
                outputter: 8 move directions
```

**With two whole eyes** (`--eyes 2`, off by default; vision plan V.B1) each eye has a sight brain of its own, 3×100 (16 receptors × 6 cells, and 2 columns at each side) with 16 outputs, and the central brain is 5×44: five entry columns a direction, two of each eye and one of touch. The stack is 14 rows of 100 columns. (Since 2026-12-27 all neurons move at once, in q or on the graphics card: [together.q](../q/modules/brain/together.q).) Derived: 26 steps, 1 punish call, hebb 79.

**Each output has a brain of its own (2026-12-27; brain-sizes plan S.6c).** The user: "we have intermediate brains between raw inputs and the general brain. We should have intermediate output brains as well", because "the decision to do a thing can be smaller than figuring out how to execute that thing". So the bottom edge is laid out like the top one: in each direction's place there are cells for each thing the cat decides.

```
                 ┌──────────────────────────────┐
                 │      CENTRAL BRAIN 5×44      │
                 └──────────────────────────────┘
          ↓ 32 cells for the way           ↓ 8 cells for the pace (the middle one of each direction's five)
   ┌──────────────────────┐        ┌───────────────────┐
   │ DIRECTION BRAIN 3×36 │        │ SPEED BRAIN 3×25  │  ←  whiskers and stomach, beside them in the top row
   └──────────────────────┘        └───────────────────┘
          ↓ 32 outputs, four a direction   ↓ 25 outputs, 8 paces over and over
        which way                        how fast
```

- **Layout:** `--pace-cells`, `--direction-rows`, `--direction-outputs`, `--direction-cols`. `--output-brains series` is the arrangement of before: the central brain's outputs say which way, and all of them then enter the speed brain.
- **Another output brain** is one more entry in the lists of `.mod.shape` and `.sync.shape`: its block, its outputs, and which of the central brain's outputs enter it where. All output brains think side by side, one round behind the central brain.
- **Where the cells are matters.** Energy leaves by the nearest exit. Pace cells at the end of each direction's place stood next to the reward brain's entrance, and took most of a blind cat's energy.
- **Energy can hide.** An exit that no lesson reaches collects the energy that lessons drive away from the others. Energy that says how fast therefore costs what a pull at right angles to the mouse costs (`--pull-cost`).

**Each sense enters by its own cells (2026-12-26).** The user: "touch and sight need to enter the central brain in two distinct vectors. The whole point of building out the central brain is so that many different subbrains can input into the central brain at different sites." Until then both entered at columns 2–9, so "mouse in the east" and "wall in the east" were the same cell. The incoming label that was meant to tell them apart (7 for sight, 6 for touch) lasted one move: the next cell's label is the direction the unit came from, whichever sense it began in. The two meanings then shared every synapse below, a reward for one trained the other, and touch lost its units whenever sight had filled the cell.

- **Layout** (`q/programs/cat_mouse/params.q`): `SENSES` brains feed the central brain, each direction gets a place `SENSES` columns wide with one entry cell a sense on top and as many outputs below. A third sense is one more: the brain grows 8 columns.
- **Why side by side:** an entrance far from the outputs is as good as closed. In an untrained 3-row brain, with touch's 8 cells placed left of sight's, a touch unit needs 107 steps to leave (7% leave within a bar's 12) and nearly always leaves by the nearest outputs. With an output below each entry cell both senses are as near to the outputs as before (the derived constants didn't change with it), and what the two say about one direction can meet one move further on.
- **The rule for every brain (2026-12-26).** The user: "if you have outputs that are mapping into another brain, it should map 1 to 1", and a downstream brain "can't be smaller than all of the inputs that are facing it": each output has an entry cell of its own on the edge it enters by, so an edge is at least as long as all the outputs that enter there. Until then the reward brain's five outputs shared two cells of the 3-row central brain. Now the central brain has 5 rows, one for each. That makes the derived constants 17 steps, 3 punish calls and hebb 243. `--central-rows` below 5 is refused (below 2 when nothing enters at the side), and with `--meta-entry top` the brain is 21 columns wide: 16 cells for the senses, 5 for the reward brain. Any setting for a brain's size has these minimums.
- **What still shares:** a dog enters the sight brain by the mouse's cells with a label that lasts one move.
- **Not measured yet:** what this does to hunting. Every result before 2026-12-26 was measured with the shared entrance, and weight files from before don't load.

Each step, sight and touch propagate first; what leaves their bottom rows enters the central brain's top row the same step (`.mod.transferIn`, additive, conserving except for units that find a full cell). The rest of this note describes the edges of the original single primary brain (`--single-brain`), which the central brain inherits for its right and left edges.

The primary brain (6×12) has four edges. Two carry signals *in* and two carry signals *out*. A "pressure" mechanism was designed to stop the grid filling up with energy.

**Summary of current state:** the top/bottom and right-edge flows are active. The left edge is only logged. The pressure controls (the meta-input throttle and the drain) are implemented but **never engage in practice**, because measured pressure stays far below their thresholds.

```
                       vision (8 slices)
                               ↓  top row, cols 2–9
                 ┌───────────────────────────┐
  overflow    ←  │                           │  ←  meta-brain output
  (logged only)  │   PRIMARY BRAIN  6 × 12   │     (previous bar)
  left col,      │                           │     right col,
  rows 1–4       │                           │     rows 1–5
                 └───────────────────────────┘
                               ↓  bottom row, cols 2–9
                  outputter: 8 move directions
```

## The four edges

| Edge | Direction | Code | What actually happens |
|---|---|---|---|
| Top | in | `.brain.copyInputToTopRow` | On the first step of each bar, the active vision slice is written as MEDIUM into the top row (cols `IN_OFF`=2 to 9), with incoming-direction label 7. |
| Bottom | out | inside `.brain.stepNeuron` | A bottom-row neuron can move an energy unit into the outputter slot below it (cols `OUT_OFF`=2 to 9). That energy leaves the brain. The slot with the highest value picks the move. |
| Right | in | `.brain.applyThrottledMetaInput` | The previous bar's meta-brain output (5 values, 0–2) is written into the right column, rows 1–5, with incoming-direction label 8, subject to valve 1. In the modular brain this is the central brain's right column. Each output has a row of its own (`.brain.metaRows`), rows 0–4 of the 5-row central brain; a brain with fewer rows is refused. `--meta-entry top` adds each output into a top-row cell of its own beside the senses' instead; `--meta-entry none` injects nothing (obstacles plan §6). |
| Left | out | `.brain.captureOverflow` | Rows 1–4 of the left column are read and summed into `simLog.overflow`. **Nothing is removed or fed back;** this is a logging hook only. |

Notes:
- The top and right inputs **overwrite** cells rather than adding to them. So they can create or destroy energy (finding F16 in [REVIVAL_PLAN.md](../plans/completed/REVIVAL_PLAN.md)). Conservation is guaranteed only inside propagation.
- The incoming-direction labels (7 = S, 8 = SE in `.dirs` numbering) only choose which row of a neuron's 8×8 synapse matrix is used next. They don't mean "came from above" or "came from the right" geometrically. The system is consistent, so this doesn't break anything.
- Propagation always uses the downward bias `.dirs.vBias`. The horizontal bias `.dirs.hBias` is defined but unused.

## Pressure

```q
.brain.pressure: total energy / (rows × cols × 2)      / 0 = empty, 1 = every neuron HIGH
```

Pressure is computed after each bar's propagation and is used by:

| Mechanism | Status | Rule |
|---|---|---|
| **Valve 1** — meta-input throttle | implemented | flow probability 1 if p < 0.3; falls linearly to 0 between 0.3 and 0.6; 0 above 0.6 |
| **Drain** | implemented | if p > 0.1, each active neuron independently loses 1 unit with probability `min(0.15, 0.3p)` (uniform, not directional) |

**Measured in practice** (16 brains × 20,000 bars, October 2026):
- Mean pressure per run: 0.0002–0.009.
- The peak in a full training run was about 0.056.
- So **valve 1 is always fully open and the drain has never fired.** The brain ends almost every bar nearly empty, so energy does not build up between bars.

Two further valves in the original design (a leftward pull and a pressure-dependent bias steepening) were never implemented. The user removed them from the design on 2026-10-29 (revival plan §7 decision 2), with the dead code that went with them. Energy control now belongs to the substrate research in the 3D plan (thermostat, task A.3).

## Meta-brain size

The meta-brain is 3×5. Fortran-era notes said larger meta-brains caused "energy accumulation". In the q version, `q/tests/test_conservation.q` shows propagation conserves energy at 3×5, 6×12 and 8×16. So if accumulation does occur, it would come from the overwriting inputs (F16), not from propagation. This hasn't been re-tested. Run the tests and check `simLog.brainEnergy` before resizing.
