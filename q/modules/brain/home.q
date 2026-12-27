/ Where each of the animal's brains lives (.home; brain-sizes plan S.3). The small ones, senses and speed, live in q (.sync), on the
/ processor; the central brain there too, or on the graphics card (.card). Each brain's weights are in one place, and are changed only there.
/ The rest of the animal needn't know: its weights are .home.AT, and every rule of learning (.syn) takes that for the weights
/ themselves. Wherever the central brain lives, the same life gives the same brain, bit for bit (test_home.q).

\d .home

AT: `home                    / what stands for the weights: prim`syns
CENTRAL: 1                   / its group in the network (.sync.shape)
g: ()!()                     / the network
place: `q; b: 0Ni            / where the central brain lives, and its number on the card
cells: routes: 0 0           / its rows in the stack, from and to (one past the last): cells, routes
grain: `long$()

/ net: .sync.shape's network; w: weights, flat; at: `q or `card
start:{[net;w;at]
  g:: net; place:: at; .sync.W: `int$w; grain:: .sync.grain net`n;
  c: net[`groups] CENTRAL; w0: net`nC; cells:: w0*(first[c] div w0;1+last[c] div w0); routes:: 64*cells;
  if[at=`card; b:: .card.put[net;w]];
  AT}
away:{[idx] (idx>=routes 0)&idx<routes 1}
here:{[] (til routes 0),routes[1]+til count[.sync.W]-routes 1}

/ all weights, flat; and other ones instead
weights:{[] $[place=`q; .sync.W; @[.sync.W;i;:;(.card.weights b) i: routes[0]+til routes[1]-routes 0]]}
replace:{[w] .sync.W: `int$w; if[place=`card; .card.replace[b;w]]; AT}

/ a lesson (.syn.times)
times:{[idx;f;lo;hi]
  if[0=count idx; :AT];
  if[place=`card; far: away idx;
    if[any far; i: where far; .card.amend[b;idx i;$[0>type f; count[i]#f; f i];lo;hi]; i: where not far; idx@: i; if[0<type f; f@: i]]];
  @[`.sync.W;idx;{[w;f;lo;hi] `int$(`float$lo)|(`float$hi)&w*f}[;;lo;hi];f];
  AT}
/ decay
fade:{[lo;span]
  s: first 1?.sync.P;
  $[place=`q; .sync.W: .sync.faded[.sync.W;grain;s;lo;span];
    [i: here[]; .sync.W[i]: .sync.faded[.sync.W i;grain i;s;lo;span]; .card.fade[b;s;lo;span]]];
  AT}

/ One move of every brain. s: (energy;first;second way in) of the whole stack, flat. As .sync.think, without the weights
think:{[s;steps;keep]
  luck: steps?.sync.P; n: g`n; gs: til count g`groups;
  .sync.lay[g;();s];
  if[place=`q; t: .sync.tell[g;enlist .sync.move[g;gs;steps;luck;keep;()];count[gs]#0;gs;steps;keep]; :(`int$n#/:(.sync.E;.sync.A;.sync.B)),t];
  .card.lay[b;s];
  up: .sync.move[g;enlist 0;steps;luck;keep;()];
  mid: .card.move[b;enlist CENTRAL;steps;luck;keep;up 1];
  down: .sync.move[g;enlist 2;steps;luck;keep;mid 1];
  i: cells[0]+til cells[1]-cells 0; e: {[i;x;y] `int$@[x;i;:;y i]}[i]'[n#/:(.sync.E;.sync.A;.sync.B);.card.state b];
  e,.sync.tell[g;(up;mid;down);0 1 2;0 0 0;steps;keep]}

\d .
