/ Where the energy went (.trace): which of a bar's routes led to which output (credit-trace plan C.1)
/ The move is the average of every output, so each output is a pull of its own, and a reward can ask which pull did what.
/ Nothing is added to propagation. A route (cell, way in, way out) says which cell its energy went to next and which way it
/ came in there, so a pull's routes are found by going back from its exit through the routes used in that bar, across the
/ brains. Two units that met in one cell by the same way in are one to the brain itself, and count for both pulls.
/ Energy left inside from an earlier bar has only this bar's part of its way here.

\d .trace

/ A brain's shape. nC: the stack's width; blocks: (first row; rows) of each brain, the one that moves the cat last;
/ off: its first output column; per: output cells a slot; entry: for each sense its columns in the last brain's top row, a
/ slot each; label: the way in it is given there (1-8)
shape:{[nC;blocks;off;per;entry;label] `nC`blocks`off`per`entry`label!(`long$nC;`long$blocks;`long$off;`long$per;`long$entry;`long$label)}

/ Where each route in idx leads: the state (8 x cell + way in) its energy is in next, -1-k when it leaves by slot k, null
/ when nowhere
leads:{[g;idx]
  nC: g`nC; b: g`blocks; last0: first last b;
  cell: idx div 64; out: idx mod 8; r: cell div nC; c: cell mod nC;
  tr: r+.dirs.dr out; tc: c+.dirs.dc out;
  k: b[;0] bin r;                                      / which brain
  bottom: tr>=sum each b k; inside: (tr>=b[k;0])&(not bottom)&(tc>=0)&tc<nC;
  s: tc-g`off; n: 8;
  final: k=-1+count b;
  slot: ?[final;s div g`per;s]; ok: bottom&(s>=0)&slot<n;
  goes: ?[inside;(8*(nC*tr)+tc)+7-out;0N];
  goes: ?[ok&final;-1-slot;goes];
  up: where ok&not final;                              / a sense's output goes on into the last brain's top row
  if[count up; goes[up]: (8*(nC*last0)+(g`entry) ./: flip (k up;slot up))+-1+(g`label) k up];
  `long$goes}

/ The routes of each pull among those used in a bar: slot -> routes that led there
pulls:{[g;idx]
  if[0=count idx; :(`long$())!()];
  idx: `long$idx; to: leads[g;idx]; state: idx div 8;
  back: {[to;state;on] on|to in state where on}[to;state];
  ks: asc distinct neg 1+to where to<0;
  ks: ks where not null ks;
  ks!{[back;to;idx;k] idx where back/[to=-1-k]}[back;to;idx] each ks}

\d .
