/ Where each of the animal's brains lives (.home; brain-sizes plan S.3): in q (.sync), on the processor, or on the graphics card (.card): the
/ central brain alone, with the small ones, senses and speed, in q; or all of them, which saves the handing over and is faster when a move has many steps. Each brain's weights are in one place, and are changed only there.
/ The rest of the animal needn't know: its weights are .home.AT, and every rule of learning (.syn) takes that for the weights
/ themselves. Wherever they live, the same life gives the same brain, bit for bit (test_home.q).

\d .home

AT: `home                    / what stands for the weights: prim`syns
g: ways: ()!()               / the network, and where its ways lead (.sync.exits, for steering)
up: `long$(); b: 0Ni         / the groups of brains that live on the card (0 senses, 1 central, 2 speed), and their number there
cells: far: `long$()         / their cells; and for each cell of the stack, is it there?
mine: grain: `long$()        / the routes whose home is q, and their salts (.sync.grain): what relaxation goes through

/ net: .sync.shape's network; w: weights, flat; groups: those that go to the card (neighbours, in order; none: all stay in q)
start:{[net;w;groups]
  g:: net; ways:: .sync.exits net; up:: groups; .sync.W: `int$w; far:: (net`n)#0b; cells:: `long$();
  if[count up; cells:: asc raze net[`groups] up; b:: .card.put[net;w;up]; far[cells]:: 1b];
  real: asc raze net`groups; mine:: raze (64*real where not far real)+\:til 64; grain:: .sync.grain[net`n] mine;
  AT}

/ all weights, flat; and other ones instead
weights:{[] $[count up; @[.sync.W;raze (64*cells)+\:til 64;:;.card.weights b]; .sync.W]}
replace:{[w] .sync.W: `int$w; if[count up; .card.replace[b;w]]; AT}

/ a lesson (.syn.times)
times:{[idx;f;lo;hi]
  if[0=count idx; :AT];
  if[count up; there: far idx div 64;
    if[any there; i: where there; .card.amend[b;idx i;$[0>type f; count[i]#f; f i];lo;hi]; i: where not there; idx@: i; if[0<type f; f@: i]]];
  if[0=count idx; :AT];
  .sync.W[idx]: `int$(`float$lo)|(`float$hi)&f*.sync.W idx;
  AT}
/ ... and one that adds something too (.syn.blend). f, g: a number for each route
blend:{[idx;f;g;lo;hi]
  if[0=count idx; :AT];
  if[count up; there: far idx div 64;
    if[any there; i: where there; .card.blend[b;idx i;f i;g i;lo;hi]; i: where not there; idx@: i; f@: i; g@: i]];
  if[count idx; .sync.W[idx]: .syn.blended[.sync.W idx;f;g;lo;hi]];
  AT}
/ relaxation. lo, span: one for all, or a number for each cell of the stack; a card's cells all have the same
at:{[v;c] $[0>type v; v; v c]}
one:{[v] v: distinct (),v; if[1<count v; '"home: brains on the card share one relaxation"]; first v}
relax:{[lo;span]
  s: first 1?.sync.P; if[count mine; .sync.W[mine]: .sync.relaxed[.sync.W mine;grain;s;at[lo;mine div 64];at[span;mine div 64]]];
  if[count up; .card.relax[b;s;one at[lo;cells];one at[span;cells]]];
  AT}

/ One move of every brain. s: (energy;first;second way in) of the whole stack, flat. As .sync.think, without the weights
/ goal: when somebody steers, a flag for each output of each brain: may this move's energy leave there? (.steer.goals); or an empty list
think:{[s;steps;keep;goal]
  if[0=count goal; :think1[s;steps;keep]];
  if[(count up)=count g`groups; .card.lead[b;goal;steps]; r: @[think1[s;steps];keep;{.card.lead[b;();0]; 'x}]; .card.lead[b;();0]; :r];
  if[count up; '"a person can't steer with --card central: --card all or none"];
  .sync.lead[ways;g`bias;.sync.W;goal;steps]; r: @[think1[s;steps];keep;{.sync.LED: `int$(); 'x}]; .sync.LED: `int$(); r}
think1:{[s;steps;keep]
  want: .sync.wanted[keep;steps]; keep: 0<count want; luck: steps?.sync.P; n: g`n; gs: til count g`groups;
  if[not (count up)=count gs; .sync.lay[g;();s]];
  if[0=count up; t: .sync.tell[g;enlist .sync.move[g;gs;steps;luck;keep;()];count[gs]#0;gs;want]; :(`int$n#/:(.sync.E;.sync.A;.sync.B)),t];
  .card.lay[b;s@\:cells];
  / those above the card's, then the card's, then those below
  above: gs where gs<first up; below: gs where gs>last up; came: (); parts: ();
  if[count above; parts,: enlist .sync.move[g;above;steps;luck;keep;()]; came: (last parts) 1];
  i: asc distinct raze want+\:til count up;            / (the rounds in which its brains take those steps)
  r: .card.move[b;up;steps;luck;i;came]; if[keep; r[3;i]: {[n;x] {[n;y] @[n#0;cells;:;y]}[n] each x}[n] each r[3] i]; parts,: enlist r;
  if[count below; parts,: enlist .sync.move[g;below;steps;luck;keep;(count[up]-1)_r 1]];
  e: {[x;y] `int$@[x;cells;:;y]}'[$[(count up)=count gs; 3#enlist n#0; n#/:(.sync.E;.sync.A;.sync.B)];.card.state b];
  e,.sync.tell[g;parts;raze (count each (above;up;below) except enlist `long$())#'til count parts;raze til each count each (above;up;below);want]}

/ ---- how much a choice in each row matters (.signal), measured while the animal lives ----
/ The brain of one moment is measured, over the next moves: `weigh` begins, `sweep` after every move goes on, `weighed` gives each row's strength.
/ With some of the animal on the card, a copy of it all is measured there; else in q (`found`: how far it has got, then what it found)
pl: ()!(); most: share: left: 0; scale: 0Ni; found: (); new: 1b
/ plan: .signal.plan's; sweeps: the most a measurement may take; moves: how many moves it is shared out over
measure:{[plan;sweeps;moves] pl:: plan; most:: sweeps; share:: `long$ceiling sweeps%moves; if[count up; scale:: $[(count up)=count g`groups; b; .card.put[g;weights[];til count g`groups]]; .card.ready[scale;pl]]; found:: (); new:: 1b;}
weigh:{[]
  left:: $[new; .signal.BIRTH*most; most]; new:: 0b;
  if[0=count up; found:: .signal.begin[pl;.sync.W;$[count found; found 3; ()]]; :(::)];
  if[not scale=b; .card.replace[scale;weights[]]]; .card.weigh[scale;pl];}
go:{[n] $[count up; .card.sweep[scale;n]; found:: .signal.carry[pl;found;n]]; left-: n;}
sweep:{[] if[left>0; go share&left];}
weighed:{[] if[left>0; go left]; if[0=count up; found:: .signal.end[pl;found]]; .signal.rows[pl;$[count up; .card.weighed[scale;pl]; found]]}

\d .
