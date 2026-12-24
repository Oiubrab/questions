/ cat_mouse.q part: the bar loop without a world (--senses-from): the brain takes a recorded run's messages in order
/ Loaded by q/programs/cat_mouse.q in place of bar_loop.q. Its moves go nowhere: what they led to is already on the
/ tape. With the recorded run's flags the brain does exactly what it did then (test_tape.q); with other flags it is a
/ different brain shown the same senses, and the judged moves on the tape are the recorded brain's, not its own.

/ every message up to the end of bar MAX_BARS: its senses and the events that followed
tapeUse: (count tapeMsgs) & (where `senses=tapeMsgs@\:`t) MAX_BARS   / (an index past the last bar is null: use them all)
if[null tapeUse; tapeUse: count tapeMsgs]
bar: 0i
fromTapeMsg:{[m]
  if[not m[`t]=`senses; :hear m];
  bar+:1i;
  barT0: .z.p;
  takeSenses[bar;m];
  if[timingLog; barMicros,: 1e-3*`long$.z.p-barT0];
  if[0i=bar mod 1000i; show "Progress: ",(string bar),"/",string MAX_BARS]}
fromTapeMsg each tapeUse#tapeMsgs;
