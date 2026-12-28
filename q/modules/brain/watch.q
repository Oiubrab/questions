/ Watching the brain think (viewer plan G4.1, §5.2): a copy of what every brain holds after every step of a bar, sent to
/ the world as one `state` message a bar while someone is looking (the world's `watch` message turns it on and off).
/ It only copies values the brain has already worked out: it draws no random number and changes nothing the brain reads,
/ so a watched brain is the same brain (test_socket.q). The message is described in BRAIN_WORLD_INTERFACE.md §2.

\d .watch

on: 0b

/ Grids travel as strings of digits, one character a cell, row after row: energies are 0-2, incoming directions 0-8
digits:{[g] .Q.n `long$raze g}
/ Units that left between two pictures: a digit too, and past 9 the characters that follow it, as far as they go (78, at "~")
counts:{[g] "c"$48+78&`long$raze g}

/ How much of a brain is shown. A small brain is shown after every step of every bar. A large one gets fewer pictures of a bar, evenly spaced,
/ and one of the last step; if that is still too much only every `gap`-th bar is shown: 108 x 100 with every step would be 15 MB a bar.
/ The pictures of the next bar shown are taken at other steps: energy crosses the brain as a wave, and pictures of the same few moments
/ would show it as standing bands
MOST: 40000        / the most cells a bar's pictures may show together, on average over the bars (--watch-cells)
LEAST: 4           / ... but no fewer pictures of a bar than this (--watch-pictures)
SHIFT: 0.618034   / how far the pictures move from one bar shown to the next, in parts of the time between two (the golden ratio: they never fall into step)
gap: 1; pics: steps: 1; at: enlist 0; showing: 0b
plan:{[cells;n] steps:: n; pics:: n & LEAST | MOST div cells; gap:: 1 | `long$ceiling (pics*cells)%MOST;}
/ a new bar: is this one shown?
look:{[bar]
  if[not showing:: $[on; 0=bar mod gap; 0b]; :()];
  at:: $[pics=steps; til steps; asc distinct (steps-1),`long$floor (steps%1|pics-1)*(til pics-1)+(SHIFT*bar div gap) mod 1f];}

/ a new bar: forget the last one's steps. vecs: the input vectors (sight; touch; reward), as they enter
start:{[vecs] inputs:: vecs; frames:: (); lost:: 0i}

/ what learning has done since the last message: (kind; count) pairs, e.g. (`punish;4)
lessons: ()
lesson:{[kind;n] if[on; lessons,: enlist (kind;n)]}

/ a picture: the stacked primary brain's energy and incoming directions, the reward brain's, and what left each brain
/ since the picture before it (sight; touch; central, by direction; reward; speed, by column; what the central brain sent into the speed brain; what it sent into the direction brain; the direction brain, by each way it can pull (--move-directions); the last two empty without that brain), plus the units lost so far because the cell they entered was full
step:{[br;inc;mbr;minc;outs] frames,: enlist (digits br;digits inc;digits mbr;digits minc),(counts each outs),lost}

/ the bar's message. o: `bar`out`rewardOut`slot`scope`magnitude; used: routes used (synapse indices) of both brains
message:{[o;used]
  f: flip frames;
  m: (`t`v!(`state;.wire.VERSION)),o,(enlist[`at]!enlist at),
    (`energy`into`reward`rewardInto`sightLeft`touchLeft`centralLeft`rewardLeft`speedLeft`speedInto`directionInto`directionLeft`lost!f),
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
/ incoming directions, times the downward bias. w: the weights in a row (cell x 64 + incoming x 8 + outgoing direction)
shares:{[w] n: count[w] div 64; s: `float$(8*n)#0; o: raze (64*til n)+\:til 8;
  d: 0; while[d<8; s+: w o+8*d; d+:1]; s*: (8*n)#.dirs.vBias; s%raze 8#'sum each 8 cut s}
/ For every cell, the mean log of its 64 weights: learning multiplies weights, so this moves evenly as it learns
levels:{[w] avg each 64 cut log `float$w}

/ w, mw: the weights of both brains, each in a row
routes:{[bar;w;mw]
  `t`v`bar`share`level`rewardShare`rewardLevel`part`cell`synapses!(`routes;.wire.VERSION;bar;
    `long$SHARE*shares w; `long$LEVEL*levels w; `long$SHARE*shares mw; `long$LEVEL*levels mw;
    part; cell; $[part<0; (); (w;mw)[part] (64*cell)+til 64])}

\d .
