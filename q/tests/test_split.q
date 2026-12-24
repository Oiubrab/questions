/ The bar is split into a world side and a brain side that meet only in messages (viewer plan G1.1;
/ researchNotes/BRAIN_WORLD_INTERFACE.md). This checks the split in the code itself: every global that a world
/ function names (in its body or in a lambda inside it) is the world's own, shared, or a module function, and
/ never the brain's; and the same for the brain. A new global on either side must be added to that side's
/ list (WORLD_NAMES in world_side.q, BRAIN_NAMES in brain_side.q), which makes its owner a decision.
/ Byte-identity of the split with the single loop it replaced was checked on 22 configurations (plan §11).
/ Run from repo root: q q/tests/test_split.q

\l q/tests/harness.q
\l q/programs/cat_mouse/world_side.q
\l q/programs/cat_mouse/brain_side.q

-1 "test_split";

/ the globals a function names, including those named inside lambdas it holds as constants
globalsOf:{[f] v: value f; g: v 3; inner: v where 100h=type each v; distinct g,raze .z.s each inner}

WORLD_FNS: `worldTick`worldApply
BRAIN_FNS: `brainBar`brainSense`brainThink`brainLearn`brainAct`brainHear`brainOnLearning`brainOnAte`brainOnBitten`brainOnJudged`brainDirect`boostSlots
/ shared settings: the run's length and epochs, and the width of the vision input (one column per slice);
/ toBrain is the world's channel to the brain
SHARED: `MAX_BARS`EPOCH_SIZE`IN_LEN
/ module functions (.syn, .world, .vision ...) are libraries; `q is the built-ins' namespace (show), ` an empty name
own:{x except ``q,x where "."=first each string x}

wg: distinct raze globalsOf each get each WORLD_FNS;
bg: distinct raze globalsOf each get each BRAIN_FNS;
.t.ok["the check sees the globals (sanity: over 100 brain names, over 50 world names)";(100<count own bg)&50<count own wg];

.t.eq["world functions name none of the brain's state or settings";(own wg) inter BRAIN_NAMES,BRAIN_FNS;`symbol$()];
.t.eq["brain functions name none of the world's state or settings";(own bg) inter WORLD_NAMES,WORLD_FNS,`toBrain;`symbol$()];
.t.eq["every global a world function names is the world's, shared or the channel";(own wg) except WORLD_NAMES,WORLD_FNS,SHARED,`toBrain;`symbol$()];
.t.eq["every global a brain function names is the brain's or shared";(own bg) except BRAIN_NAMES,BRAIN_FNS,SHARED;`symbol$()];
.t.eq["no name is listed as both the world's and the brain's";WORLD_NAMES inter BRAIN_NAMES;`symbol$()];
.t.done[];
