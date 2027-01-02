/ Where the energy went (.trace): which of a bar's routes led to which output (credit-trace plan C.1)
/ The move is the average of every output, so each output is a pull of its own, and a reward can ask which pull did what.
/ Nothing is added to propagation. A route (cell, way in, way out) says which cell its energy went to next and which way it
/ came in there, so a pull's routes are found by going back from its exit through the routes used in that bar, across the
/ brains. Two units that met in one cell by the same way in are one to the brain itself, and count for both pulls.
/ Energy left inside from an earlier bar has only this bar's part of its way here.

\d .trace

FAST: ()                 / the walk back through the routes in Fortran, once .card has built it (.card.reach); without it q does it
GONE: 1000000            / the slot of energy that a sense let go (an output beyond those that enter the last brain): more than any brain has outputs
ASIDE: 1+GONE           / ... and of energy that went into a brain that is no part of this (entry -1): it says something else

/ A brain's shape. nC: the stack's width; blocks: (first row; rows) of each brain, the one that moves the cat last;
/ outs: the columns above each brain's outputs, or for all of them the first column (8 outputs; 8 x per in the last); per: output cells a slot; entry: for each sense its columns in the last brain's top row, a
/ slot each; label: the way in it is given there (1-8)
/ shapeInto: where the brains don't all enter the last one; into: for each brain but the last, the one its outputs enter
shape:{[nC;blocks;outs;per;entry;label] shapeInto[nC;blocks;outs;per;entry;label;(-1+count blocks)#-1+count blocks]}
shapeInto:{[nC;blocks;outs;per;entry;label;into]
  if[0>type outs; outs: outs+til each ((-1+count blocks)#8),8*per];
  slot: {[nC;cs] @[nC#-1;cs;:;til count cs]}[nC] each `long$outs;     / for each brain and column of the stack, the output below it
  slot: (-1_slot),enlist ?[0>last slot;-1;(last slot) div per];
  g: `nC`blocks`slot`entry`label`top!(`long$nC;`long$blocks;slot;`long$entry;`long$label;`long$blocks[into;0]);
  / the answers of `leads`, worked out once: they depend only on the cell and the way out
  nC: `long$nC; n: 8*nC*sum last g`blocks; k: (8*nC*first first g`blocks)_til n;       / (null above its first brain: that is somebody else's)
  g,`states`on!(`long$n;@[n#0N;k;:;work[g;(64*k div 8)+k mod 8]])}

/ Where each route in idx leads: the state (8 x cell + way in) its energy is in next, -1-k when it leaves by slot k, null
/ when nowhere
leads:{[g;idx] g[`on] (8*idx div 64)+idx mod 8}
work:{[g;idx]
  nC: g`nC; b: g`blocks;
  cell: idx div 64; out: idx mod 8; r: cell div nC; c: cell mod nC;
  tr: r+.dirs.dr out; tc: .dirs.ringed[r;c+.dirs.dc out];
  k: b[;0] bin r;                                      / which brain
  bottom: tr>=sum each b k; inside: (tr>=b[k;0])&(not bottom)&(tc>=0)&tc<nC;
  final: k=-1+count b;
  slot: -1^(g`slot) ./: flip (k;tc); ok: bottom&slot>=0;
  goes: ?[inside;(8*(nC*tr)+tc)+7-out;0N];
  goes: ?[ok&final;-1-slot;goes];
  goes: ?[ok&(not final)&slot>=0^(count each g`entry) k;-1-GONE;goes];      / let go: an output that enters nowhere
  up: where ok&(not final)&slot<0^(count each g`entry) k;                              / a brain's output goes on into the next one's top row
  if[count up; c: (g`entry) ./: flip (k up;slot up); goes[up]: ?[c<0; -1-ASIDE; (8*(nC*g[`top] k up)+c)+-1+(g`label) k up]];      / (entry -1: into a brain that is no part of this)
  `long$goes}

/ The routes in idx that are in rows from (first) to to (one past the last)
within0:{[g;from;to;idx] r: idx div 64*g`nC; idx where (r>=from)&r<to}

/ The routes of each pull among those used in a bar: slot -> routes that led there
/ All pulls go back from their exits together, a step at a time: on: which routes each has reached (one pull's after another's), new: those it
/ reached in the last step. Each route is followed once for each pull. Until 2026-12-27 every route was looked at again in every step, for
/ every pull: in a brain 100 rows deep that took a hundred times as long as thinking
pulls:{[g;idx] r: split[g;idx]; (r 0)!(`long$idx) where each r 1}
/ ... or for each slot (r 0) a flag for each route in idx (r 1): did it lead there?
split:{[g;idx]
  if[0=count idx; :(`long$();())];
  idx: `long$idx; m: count idx; to: leads[g;idx];
  ks: asc distinct neg 1+to where to<0; ks: ks where not null ks;
  if[0=count ks; :(ks;())];
  if[count FAST; :(ks;(first FAST)[count ks;g`states;idx div 8;-1|to;@[m#-1;i;:;ks?-1-to i: where (to<0)&not null to]])];     / (Fortran, on the processor: the same, faster)
  states: distinct idx div 8; from: states?idx div 8; into: states?to;           / a state's place in the list; one that no route leaves: the last
  o: iasc into; begins: (into o) binr til 1+count states; many: 1_deltas begins; / the routes that lead into state x: o from begins x on, many x of them
  begins: -1_begins;
  on: (m*count ks)#0b;
  out: where to<0; new: out+m*ks?-1-to out; new@: where (new<count on)&not null to out;
  while[count new;
    on[new]: 1b;
    x: from new mod m; n: many x; j: where n; if[0=count j; :(ks;m cut on)];
    r: o (til count j)+(begins x j)-(-1_0,sums n) j;                              / the routes into those states ...
    new: distinct r+m*(new div m) j; new@: where not on new];                    / ... for the same pull, if it hasn't been there
  (ks;m cut on)}

/ The other way: the routes in idx that energy can have taken which was in one of the states src when the bar began, or came in there: a flag for each
/ (for the analysis of who gets the blame, blame.q). Fortran's walk back is a walk forwards when each route's two ends change places
forward:{[g;idx;src]
  if[(0=count idx)|0=count src; :count[idx]#0b];
  idx: `long$idx; n: g`states; from: idx div 8; to: leads[g;idx]; to: ?[(null to)|to<0;n;to];
  if[count FAST; at: @[(1+n)#0b;src;:;1b]; :first (first FAST)[1;1+n;to;from;-1+at from]];
  on: @[(1+n)#0b;src;:;1b]; new: on from; got: count[idx]#0b;
  while[any new; got|: new; on[to where new]: 1b; new: on[from]&not got];
  got}

\d .
