# Plan: learning from a person's moves (imitation)

**Status (2026-12-13):** a question, not yet a plan. Split from the viewer plan's decision D11(c) by the user. Nothing here is designed or scheduled; the next step is analysis (what the brain would need), then a write-up, then tasks.

**Why it exists.** The Godot game lets a person take the cat with the arrow keys (VIEWER_UPLIFT_PLAN.md §0, G2.7). While the person drives, the brain is either paused or watching with learning off (D11 (a) and (b)). The third option, the brain learning from the person's moves as if they were its own, was taken out of that plan because it isn't a viewer question. The user (2026-12-13):

> "D11C is a special case, and I think that should actually be a new plan, because I'm not quite sure how you would institute a system whereby the control you have over the brain is somehow interpreted as a learning process … how do you confer your expected output to it? Maybe … this might actually be a very interesting insight as to why learning and mimicking other creatures is an incredibly advanced stage in the history of evolution in terms of the brain."

## 1. The problem

Every reward rule today strengthens or weakens **the routes the brain's own energy took** in a bar (`su`, the history buffer; BAR_STRUCTURE.md). When a person moves the cat, the brain's energy didn't produce that move: there is no route that carried it, so there is nothing for the existing rules to credit. To learn from the person, the brain would need some way to connect an output it didn't produce to the internal activity that should have produced it. That is the open question; it is about credit assignment, so it sits next to `CREDIT_TRACE_PLAN.md` (branch `credit-trace`).

## 2. Questions to answer in the analysis (none decided)

1. How is the person's move given to the brain: as a sense (the brain feels its body move, like an efference or proprioceptive signal), as an imposed output, or not at all (the brain only learns from the consequences)?
2. Which routes get credit for a move the brain didn't make: the routes active in that bar that ended at the slot the person chose, routes that ended elsewhere (weakened), or none?
3. Does this need something the brain doesn't have yet (memory, a model of another agent, a mirror-like mapping from observed moves to its own outputs)?
4. The user's insight as a hypothesis: imitation needs machinery beyond reinforcement of one's own actions, which would explain why it appears late in evolution. What would show this in this brain?

## 3. Constraints carried from CLAUDE.md

Any reward change is measured with a paired multi-seed experiment; a principle the user states goes into the default; no hard-coded values; predictions written before any run.

## 4. Progress Log

### 2026-12-13 — created
- Split from VIEWER_UPLIFT_PLAN.md D11(c) at the user's request. Not started.
