/ The brain knows the world only from messages (viewer plan G1.1; researchNotes/BRAIN_WORLD_INTERFACE.md). The world is a
/ program of its own (the Godot game), so the brain can't read its state; this keeps the brain's own state in order: every
/ global that a brain function names (in its body or in a lambda inside it) is a module function, shared, or on the brain's
/ list (BRAIN_NAMES in brain_side.q), so a new one, which might be a fact about the world, is always a decision.
/ Run from repo root: q q/tests/test_split.q

\l q/tests/harness.q
\l q/programs/cat_mouse/brain_side.q

-1 "test_split";

/ the globals a function names, including those named inside lambdas it holds as constants
globalsOf:{[f] v: value f; g: v 3; inner: v where 100h=type each v; distinct g,raze .z.s each inner}

BRAIN_FNS: `dangerSees`roundWays`pushing`lasting`flinch`scramble`turnLearns`learnedDanger`moodThink`moodEnters`feltNow`moodTeaches`brainBar`unitsBy`byDirection`brainSense`adaptCone`adaptEye`brainThink`brainLearn`brainAct`brainHear`brainOnLearning`brainOnAte`brainOnBitten`brainOnJudged`brainDirect`brainFeast`huntCount`huntSum`huntUses`brainOwn`pullWays`lean`teach`brainPace`waysTo`best`jPulls`pullLessons`punishRoutes`hurtRoutes`reinforceRoutes`cosTurn`boostSlots`slotsBack`usualBar`blameOf`brainHurt`thirdEye`feltTouch`toldDanger`eyeRound`roundInput`feelThink`feelLed`feelMark`feelGive`feelTeach`growth`brainFeel
/ shared settings: the run's length and epochs
SHARED: `MAX_BARS`EPOCH_SIZE
/ module functions (.syn, .mod ...) are libraries; `q is the built-ins' namespace (show), ` an empty name
own:{x except ``q,x where "."=first each string x}

bg: distinct raze globalsOf each get each BRAIN_FNS;
.t.ok["the check sees the globals (sanity: over 100 names)";100<count own bg];
.t.eq["every global a brain function names is the brain's or shared";(own bg) except BRAIN_NAMES,BRAIN_FNS,SHARED;`symbol$()];
.t.eq["and every name on the list is used";BRAIN_NAMES except own bg;`symbol$()];
.t.done[];
