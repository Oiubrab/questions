/ Watching the brain think (viewer plan G4.1, §5.2): a copy of what every brain holds after every step of a bar, sent to
/ the world as one `state` message a bar while someone is looking (the world's `watch` message turns it on and off).
/ It only copies values the brain has already worked out: it draws no random number and changes nothing the brain reads,
/ so a watched brain is the same brain (test_socket.q). The message is described in BRAIN_WORLD_INTERFACE.md §2.

\d .watch

on: 0b

/ Grids travel as strings of digits, one character a cell, row after row: energies are 0-2, incoming directions 0-8
digits:{[g] .Q.n `long$raze g}

/ a new bar: forget the last one's steps. vecs: the input vectors (sight; touch; reward), as they enter
start:{[vecs] inputs:: vecs; frames:: (); lost:: 0i}

/ what learning has done since the last message: (kind; count) pairs, e.g. (`punish;4)
lessons: ()
lesson:{[kind;n] if[on; lessons,: enlist (kind;n)]}

/ after a step: the stacked primary brain's energy and incoming directions, the reward brain's, and what left each brain
/ in this step (sight; touch; central, by direction; reward; speed, by column; central, by column, as it enters the speed brain), plus the units lost so far because the cell they entered was full
step:{[br;inc;mbr;minc;outs] frames,: enlist (digits br;digits inc;digits mbr;digits minc),(digits each outs),lost}

/ the bar's message. o: `bar`out`rewardOut`slot`scope`magnitude; used: routes used (synapse indices) of both brains
message:{[o;used]
  f: flip frames;
  m: (`t`v!(`state;.wire.VERSION)),o,
    (`energy`into`reward`rewardInto`sightLeft`touchLeft`centralLeft`rewardLeft`speedLeft`speedInto`lost!f),
    (`sight`touch`satiety!inputs),(`used`rewardUsed!used),(enlist `lessons)!enlist lessons;
  lessons:: ();
  m}

/ ---- what it has learned: its routes (viewer plan G5.1), every `every` bars, and one cell's synapses on request ----

every: 0i          / bars between two `routes` messages; 0: only when asked for a cell
part: -1i          / the cell the world looks into: part 0 the primary brain, 1 the reward brain, -1 none
cell: 0i           / ... and its place there, row after row
SHARE: 1e4         / shares travel as whole ten-thousandths, and mean log-weights as whole thousandths
LEVEL: 1e3

/ For every cell, the share of its energy each of the 8 routes would get, whichever way it came in: the weights summed over
/ incoming directions, times the downward bias
shares:{[syns] raze {[w] s: .dirs.vBias*`float$sum w; s%sum s} each raze syns}
/ For every cell, the mean log of its 64 weights: learning multiplies weights, so this moves evenly as it learns
levels:{[syns] {[w] avg log `float$raze w} each raze syns}

routes:{[bar;syns;msyns]
  `t`v`bar`share`level`rewardShare`rewardLevel`part`cell`synapses!(`routes;.wire.VERSION;bar;
    `long$SHARE*shares syns; `long$LEVEL*levels syns; `long$SHARE*shares msyns; `long$LEVEL*levels msyns;
    part; cell; $[part<0; (); raze raze[(syns;msyns) part] cell])}

\d .
