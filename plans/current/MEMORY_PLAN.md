# Plan: a memory the brain can understand
> **Tests take 5 minutes at most** (user, 2026-12-28; CLAUDE.md, "The 5-minute limit on tests"). This overrides every number of seeds, cats, run lengths and times written below: cut a test to fit. A longer one only at the end of this plan, to gather data on how effective it is (rarely, and on the user's yes), or when the user says yes to that test.

> **Status (2026-12-26): planned, not started** (branch `memory`). Nothing is built or run. The predictions in §6 were written before any run. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§11). Decisions in §8 belong to the user.

## 0. Goal

The cat has learned behaviour and no memory: when the mouse goes behind a wall, it is forgotten within one move. The user (2026-12-26):

> "this is a computer … I don't have to match the organic reality of a physical brain. Like, I can take advantage of … the precision of a database, for instance. But then the brain would somehow have to interact with [it] … it would have to be a true memory system that the brain would have to be able to read from … and have its system be affected by this memory system, whatever it is. … Or it might be we just have another brain, we just call it the memory brain, and we have exactly the same system."

The database was a suggestion, not a requirement. This plan keeps both ideas open and lets the tests choose.

Done when:
1. **The brain writes to a memory and reads from it,** using only what it senses and does itself.
2. **What it remembers changes what it does:** with the mouse out of sight, the cat heads where it last saw it more often than a cat without memory, or than one given a false memory.
3. **We know which kind of memory is worth having,** judged by the two fundamental experiments, on catches and on strategy.

## 1. What is already known

- **The brain empties within a move.** A unit of energy stays about 8 steps in a trained brain, and a move has 12. Where the mouse was last seen can't be read from the brain's state at all ([OBSTACLES_RESULTS.md](../../researchNotes/OBSTACLES_RESULTS.md) §4.4).
- **Learning makes it worse.** Training carves straight routes from input to output and breaks the loops that could hold energy. So a memory brain that is an exact copy of the others would forget just as fast. It needs something more: a loop, or a store.
- **Remembering a direction pays a little in the open.** With the mouse hidden half the time, a scripted cat that keeps its last heading catches 64.8 mice per 1,000 moves, against 59.0 for one that wanders.
- **It isn't enough with walls.** In pillars the same cat scores almost nothing (0.01, against 0.63 for the wanderer), because it pushes into the wall the mouse went behind. A useful memory has to be allowed to let go.
- **Extra energy is dangerous.** Random activity cost 62–93% of catches, and feeding the cat's last move back in cost 66%. Memory has to speak quietly.
- **Extra energy can also flatter.** A cat that is merely kept moving when blind catches more. So every memory is compared with a false one that speaks just as often.

- **Still true of today's brain** (carried over from the balance plan, 2027-01-02; lives of 4,500 moves, 4 cats): 0.3 units are left inside all its brains when a move ends, and in 99 of 100 moves no more than 3. Nothing of the last sight can be in there.

## 2. The idea

**Memory speaks the brain's own language: energy, arriving at an input.** The brain never looks anything up. It senses its memory the way it senses the world.

```
   senses ──────────────► sight, touch ──► central brain ──► move
      │                       ▲                               │
      │                       │ one unit of energy            │
      ▼                       │                               ▼
   ┌─────────────────────────────────────────────────────────────┐
   │ MEMORY: keeps moments (what was sensed, what the cat did)   │
   └─────────────────────────────────────────────────────────────┘
```

**The simplest way in is through the sight brain.** It already has eight inputs, one per direction, and the cat already knows what to do when one lights up. So a memory of "the mouse was over there" lights the same input that seeing it would: the cat sees it in its mind's eye. Nothing new has to be learned before the memory is useful.

It arrives with a label of its own, as the dog does, so the brain can learn to treat a memory differently from a sight. Label 2 ("from above") is free: nothing else enters or reaches the top row with it.

**The connection stays the same whatever is behind it.** That is what lets different kinds of memory be swapped and compared.

## 3. Three kinds of memory, simplest first

| | What it keeps | What it gives back | Whose idea |
|---|---|---|---|
| **A. The last sight** | the last direction the mouse was seen in, and how long ago | that direction, more and more rarely as it ages, then nothing | the smallest thing that is a memory |
| **B. The memory brain** | energy going round in a 3×12 brain like the others, whose outputs feed back into its own inputs | what leaves it also goes to the central brain | the user's "exactly the same system" |
| **C. The notebook** | exact records of moments from hunts that ended in a meal: what the cat sensed just then and just before, and what it did | the move made in the kept moment most like this one; nothing if none is alike | the user's "precision of a database" |

- **A** answers "where did it go?". It is a few lines of code, and it tests the connection.
- **B** has to learn everything, loops included, from the ordinary rules. It is the purest form, and I expect it to hold energy but lose the message.
- **C** answers "what worked last time it was like this?". It can hold a way round a wall, which A can't. The likeness of two moments is how many inputs they share, with older ones counting less.

## 4. Rules for every kind

1. **Only the brain's own experience goes in:** its senses, its moves and its meals. The true position of the mouse never does.
2. **At most one unit of energy a move,** the same as sight.
3. **It speaks when the cat sees no mouse** (decision 3). A cat that always sees its mouse therefore behaves exactly as today, which is also a test.
4. **Recalled energy is ordinary energy.** It counts as input, is conserved like all other energy, and the routes it takes are strengthened and weakened by the ordinary rules. A meal then teaches the cat to trust a memory that led to it.
5. **It forgets.** Each kind has a length or a size, as a setting.
6. **Times are in seconds,** because the game makes 50 moves a second and the experiments 10.
7. **Every number is a flag with a documented default:** `--memory off|last|loop|notebook`, `--memory-entry sight|own`, `--memory-when blind|always`, `--memory-hold-s`, `--memory-size`, and `--memory-false` for the control. Names are provisional.

**What A and C can't do at first:** a remembered direction goes stale as the cat moves sideways. Correcting it needs the distance to the mouse, which the cat doesn't sense yet (`CREDIT_TRACE_PLAN.md` §2a proposes it). If staleness turns out to be what limits A, that is the next step.

## 5. How it is tested

**The two fundamental experiments decide** ([FUNDAMENTAL_EXPERIMENTS.md](../../researchNotes/FUNDAMENTAL_EXPERIMENTS.md)). Two of its questions are about memory directly: does the cat adapt when its world changes, and does it still know its old life when the first world comes back?

**Three single worlds explain the result:** the mouse hidden half the time (`--blink 20:20`), pillars and rooms.

| Arm | What |
|---|---|
| none | the default brain when this plan starts |
| last | kind A |
| loop | kind B |
| notebook | kind C |
| false | speaks exactly when `last` would, in a random direction |
| last, own brain | kind A, entering through a 3×12 memory brain instead of the sight brain (decision 2) |

**Measures:**
- catches, and the score between the random and the planning cat;
- aim in the 1–5, 6–20 and later moves after the mouse disappears;
- how often the memory was right (within 45 degrees of the mouse);
- the strategy measures of `CREDIT_TRACE_PLAN.md` §0, above all whether past moves tell something about the next one that present senses don't. A memory should show up there.

**Seeds:** 701–716, unused so far, paired. Surprises are confirmed on 717–732. Setting: `--lockstep --tick-rate 10`.

## 6. Predictions (2026-12-26, before any run)

1. **Mouse hidden half the time:** `last` catches more than `none` and more than `false` (intervals excluding 0), by 5–20%.
2. **Just after it disappears:** `last` raises aim over the first five moves by at least 0.3 in all three worlds.
3. **Pillars and rooms:** `last` doesn't lose catches. I'm not confident that it gains any.
4. **The memory brain** keeps energy for longer than a move, but five moves after a sighting the direction can't be read from it (under 0.2, where chance is 0.125).
5. **The notebook** beats `last` in rooms, where hunts are longest. I'm not confident of this one.
6. **When walls move,** the notebook is hit harder than `last`, because what it kept is about the old walls. **When the first world returns,** it recovers faster than `none`.
7. **`false` doesn't help** with the mouse hidden half the time. It may help in pillars, by keeping the cat moving.

## 7. Tasks

- [ ] **M.1 What could a memory be worth?** Two scripted cats, before anything is built into the brain: one that heads for the last sighting until it is blocked or the memory is too old, then wanders; and one with a perfect notebook. *Accept:* scores in all three worlds and at every level of complexity, beside the reactive cat and the planner. If neither beats the reactive cat somewhere, stop and tell the user.
- [ ] **M.2 The connection, and kind A.** A module `q/modules/brain/memory.q` (namespace `.mem`), its way into the sight brain, `false`, the flags, and a log of what was recalled and whether it was right. The game marks the remembered direction on the field. *Accept:* `--memory off` leaves the golden digests unchanged; in the open field with nothing hidden, `last` gives the same moves as `off`; energy is conserved with recall counted as input; the memory is saved with the weights and restored; a test shows it is given nothing the brain didn't sense.
- [ ] **M.3 Kind B.** The memory brain with its loop, stacked with sight, touch and central so that the rewards, the history, the decay and the learning scales reach it. *Accept:* conservation across all the brains; with its input cut, the other three behave as today.
- [ ] **M.4 Kind C.** Writing at a meal, likeness, recall, and dropping the oldest when full. *Accept:* on hand-made moments it recalls the right one, and nothing when none is alike; at most 2 ms a move with a full notebook (a move has 20 ms at normal speed).
- [ ] **M.5 The runs** of §5, from a zsh script, after a short smoke run that measures the cost. *Accept:* all complete; the fundamental experiments reported first; every prediction scored.
- [ ] **M.6 Settle it.** Write `researchNotes/MEMORY.md`, bring the results to the user, and build the kind they choose into the default brain, with `--memory off` as the comparison. Update the revival plan's design intent (§2), BAR_STRUCTURE.md, BRAIN_WORLD_INTERFACE.md if messages changed, README and CLAUDE.md.

## 8. Decisions for the user

1. **Which kinds are built?** (a) All three, A first. (b) A and the notebook. (c) A and the memory brain. **Recommendation: (a).** A is needed for the connection anyway, and B and C are your two ideas, so it is worth seeing them side by side.
2. **How does memory enter the brain?** (a) Through the sight brain, as if seen. (b) Through a memory brain of its own that feeds the central brain, as touch does. **Recommendation: (a)** first, because the cat already understands it. In (b) the routes start blank, and with the mouse hidden only meals and walls can teach them. Kind B is always (b).
3. **When does it speak?** (a) Only when the cat sees no mouse. (b) Always, and the brain learns when to listen. **Recommendation: (a)** first. (b) is the more general rule and worth trying once ties between the senses are settled (`CREDIT_TRACE_PLAN.md` decision 11); until then a second voice would often just tie with sight.
4. **Who decides what is kept in the notebook?** (a) A meal: the moments of that hunt are kept. (b) Everything is kept, and likeness sorts it out. (c) The brain has an output for it and learns when to write. **Recommendation: (a),** the same principle as your one reward for a meal. (c) is the fullest version of a brain that writes its own memory, and a natural next plan.
5. **When?** (a) After `credit-trace`. (b) Before it. **Recommendation: (a).** With the mouse hidden, a meal is the main thing that can teach the cat to use a memory, and `credit-trace` rebuilds that reward. It also builds the fundamental experiments and the strategy measures used here. M.1 needs only the experiments.

## 9. Risks

- **Chasing ghosts.** An old memory can hold the cat against a wall. Walls hurt, and the memory fades; the measure is moves into walls while it speaks.
- **A notebook can become a rut.** Repeating what worked is the opposite of creativity. The variety measure watches for it.
- **The reward brain speaks too.** It sends about one unit a move when the cat is blind, so memory will often tie with it, and a tie goes to the lowest slot number. Kind A may look weaker than it is until ties are settled.
- **Other plans aim at memory by other roads:** loops between many cells (`cell-network`) and a sealed 3D brain (`3d`). This one is the direct road, and its scripted cats and measures will serve them too.

## 10. Results

None yet.

## 11. Progress log

- **2026-12-26.** Written at the user's request, from the earlier results on memory and a reading of the brain's code. Nothing was run and no code was changed.
- **2027-01-02.** One number carried over from the balance plan: how little energy is left when a move ends (§1). Nothing was run for this plan itself.
