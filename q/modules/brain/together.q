/ All neurons at once (.sync), in whole-array q: the rule of the brain since the brain-sizes plan (S.1), and what the graphics
/ card's version is checked against. As .brain.stepNeuron, each neuron with energy sends one unit a step along a random route,
/ likelier the stronger it is, and strengthens it. The difference: nobody takes turns. In every step
/   1. choose: each neuron looks at the brain as it was when the step began, and picks a route to a place with room;
/   2. claim:  a place takes no more units than it had room for (2 less what it held), whoever comes first in a random order;
/   3. settle: units that were let in move; the others stay where they are.
/ So no neuron can hold more than 2: it held e, lets in at most 2-e, and its own unit leaving only makes it less. And no energy
/ is lost or made: a unit leaves its cell only when another place has taken it. (User, 2026-12-27: all at once, "but only if you can guarantee
/ that the brain code can handle that and not overload neurons".) test_together.q tries every case of one place.
/ Everything is whole numbers, so that any machine gives the same brain, bit for bit.

\d .sync

/ ---- random numbers that q and the card can both work out ----
/ Each cell has a number of its own that never changes (salt), each step of a move a new random one; together they give the cell's
/ number for the step, from 0 to P-1. x^5 mod P scatters: it gives every number below P once, neighbours far apart
P: 2147483647                              / a prime, 2^31-1
fifth:{[x] y: (x*x) mod P; (x*(y*y) mod P) mod P}
SALTS: 1299709 15485863                    / (any two numbers will do: these are primes)
salt:{[cells] fifth (SALTS[1]+fifth SALTS[0]+cells) mod P}
draw:{[y;s] fifth (y+s) mod P}

/ ---- relaxation ----
/ Each weight keeps lo + span x a random share of itself, rounded, and no less than the floor. In whole numbers, as everything here:
/ a share is in parts of ONE. Each route has a salt of its own (grain), and each time a new random number turns them all
ONE: 16777216                              / 2^24
grain:{[n] salt n+til 64*n}
/ The shape of it (the user, 2027-01-02: "not just a rate, but an acceleration"): the share a weight loses may grow with the weight, times
/ (weight / at)^p. Any function will do: BENT is a table of how many times the loss (in parts of 65,536), one for each class of weights, so that q
/ and the card work with the same whole numbers. A class begins at each of CLASSES and is a sixteenth of its weights wide. Empty: the same share for all
CLASSES: `int$(til 16),raze (16+til 16)*/:`long$2 xexp til 27
BENT: `long$()
MOST_LOST: `long$floor 0.9*ONE             / no weight loses more than this at once
bent:{[p;at] if[0f=p; :`long$()]; `long$(2 xexp 36)&65536*((0.5*CLASSES+(-1+1_`float$CLASSES),-1+2 xexp 31)%at) xexp p}
relaxed:{[w;grain;s;lo;span]
  x: grain+s; x-: P*x>=P; keep: (`long$ONE*lo)+((`long$ONE*span)*x) div P;
  if[0=count BENT; :`int$.syn.MIN_STRENGTH|((ONE div 2)+w*keep) div ONE];
  / (those at the floor stay there: in a grown brain nearly all, so they aren't looked up)
  i: where w>.syn.MIN_STRENGTH; v: w i; lost: MOST_LOST&((ONE-keep i)*BENT CLASSES bin v) div 65536;
  / a small weight may have less than half of one to lose: rounded by chance (the rest of x), or it would never fall
  @[.syn.MIN_STRENGTH|w;i;:;`int$.syn.MIN_STRENGTH|((x[i] mod ONE)+v*ONE-lost) div ONE]}

/ ---- where a unit can go ----
/ The 8 places around each cell of a sheet, cell after cell. slots: for each column the output below it (-1: none).
/ from: the sheet's first cell in the stack; W: the stack's width; full: a place that never has room; out0: where the outputs begin
around:{[nR;nC;wrap;slots;from;W;full;out0]
  cell: raze 8#/:til nR*nC;
  r: (cell div nC)+(8*nR*nC)#`long$.dirs.dr; c: (cell mod nC)+(8*nR*nC)#`long$.dirs.dc;
  c: .dirs.ringed[(cell div nC)+from div W;c]; if[wrap; r: r mod nR; c: c mod nC];
  side: (c>=0)&c<nC; o: -1^slots c;
  ?[side&(r>=0)&r<nR; from+c+r*W; ?[side&(r=nR)&o>=0; out0+o; full]]}

/ A network of brains, stacked. nC, blocks, outs, entry, mid: as for .mod.shape (mid: which brain is the central one, or .mod.into's lists). Its cells are numbered row after row through the
/ stack; behind them comes the place that is always full, and then nC outputs for each brain
/   T: the 8 places around each cell; C: the cell each output's units enter next (-1: let go, -2: they leave the network); L: with
/   what label; Y: each cell's salt; G: which group its brain is in,
/   in the order the energy goes: 0 the senses, 1 the central brain, 2 the brains it feeds; G2: the same for each output; groups: the cells of each
shape:{[nC;blocks;outs;entry;mid]
  nb: count blocks; blocks: `long$blocks; n: nC*sum last[blocks] 0 1; out0: n+1;
  slots: {[nC;cs] @[nC#-1;cs;:;til count cs]}[nC] each outs;
  T: (8*n)#n;
  k: 0; while[k<nb;
    b: blocks k; cells: raze (nC*b[0]+til b 1)+\:til b 2;
    T[raze (8*cells)+\:til 8]: around[b 1;b 2;0b;slots k;nC*b 0;nC;n;out0+k*nC];
    k+:1];
  into: .mod.into[nb;mid];
  to: {[nC;blocks;entry;into;k] $[0=count into k; nC#-2; nC#((nC*blocks[(count entry k)#into k;0])+`long$entry k),nC#-1]}[nC;blocks;entry;into] each til nb;
  parts: value group .mod.depth into;
  groups: {[nC;blocks;ks] raze {[nC;b] raze (nC*b[0]+til b 1)+\:til b 2}[nC] each blocks ks}[nC;blocks] each parts;
  G: @[n#0;raze groups;:;where count each groups];
  G2: raze nC#/:G nC*blocks[;0]; C: raze to;
  / for steering: the outputs somebody can ask for. In one line, those of the central brain (the way) and of the one after it (the pace); else only
  / those by which energy leaves the animal, and a steered unit can cross into every brain on its way there
  / shut: outputs a steered unit doesn't leave by, though they lead on into a brain (none, unless whoever steers says so)
  line: 0>type mid;
  `nC`n`nb`T`C`L`Y`G`G2`groups`ends`shut`crossings`bias!(nC;n;nb;T;C;raze nC#/:blocks[;3];salt til n;G;G2;groups;$[line;0<G2;C=-2];C<-2;$[line;1;max G];percent .dirs.vBias)}
/ (the bias in hundredths, so that a route's weight is a whole number)
percent:{[bias] `long$100*bias}

/ ---- the brain on the desk: what it is made of while it thinks ----
/ E: units in each place (cells, the full one, outputs); A, B: by which way the first and the second came in (1-8, 0: none);
/ W: every route's strength (.syn.flat). Kept here, not handed from step to step, so that q changes them where they are
E: A: B: `long$(); W: `int$();
HIGHEST: 9223372036854775807 div 2*P*830   / a cap on weights beyond this could overflow step 1 (830: the biases, in hundredths)

/ w: the weights, or an empty list when they are there already (.home)
lay:{[g;w;s]
  if[.syn.MAX_STRENGTH>HIGHEST; '"weights above ",(string HIGHEST)," are too large for .sync (see --weight-ratio)"];
  z: (1+g[`nb]*g`nC)#0;
  E:: @[(`long$s 0),z;g`n;:;2]; A:: (`long$s 1),z; B:: (`long$s 2),z; if[count w; W:: w];}

/ Units arrive at places ts, in order of place, with the ways in ls; nth: how many came to the same place before this one
nths:{[ts] i: til count ts; i-maxs i*differ ts}
settle:{[ts;ls;nth]
  new: (nth=0)&0=E ts; A[ts where new]: ls where new; B[ts where not new]: ls where not new;
  E[ts]+:1;}

/ Units from another brain come in at cells ts. Those that find no room are lost; gives the cells where that happened
enter:{[ts;ls]
  o: iasc ts; ts@:o; nth: nths ts; ok: nth<2-E ts; i: where ok;
  settle[ts i;ls o i;nth i]; ts where not ok}

/ ---- steering: somebody else says by which outputs this move's energy should leave (.steer) ----
/ Every unit then takes the likeliest route, by the brain's own weights, that gets it there before the move ends, as if every cell had room; one
/ that can't get there goes by chance, but by no other output. Costs stand for chances: the cost of a way is -log2 of its
/ share, in whole parts of FINE, so that the costs of a long route can be added up without becoming too small to tell apart
/ LED: round after round, a cost for each state (cell i, way in d: number i + n x d, cells counted without the padding), output and nowhere: that of
/ the best route from there. A state's cost in a round follows from the round after it. As in `move` a brain runs one round behind the one that
/ feeds it (`lag`), so that a unit's crossing takes no time of its own. WAYS: what .sync.exits says; LED empty: nobody steers. NOW: the step each group is at
FINE: 4096; FAR: 1073741823i               / (FAR: no way there; twice as much is still a number)
LED: `int$(); NOW: `long$(); WAYS: ()!()
cost:{[w] ?[w>0; `int$neg FINE*2 xlog w|0.0000000001; FAR]}
/ where the ways of a network's cells lead. cells: their numbers; at: the place of each number among them; go: for each way out, then each cell: a state of the same brain; from a
/ sense's output, the state in the central brain's entry; an output (8n + its number); or nowhere, the last. from: where each of a state's 8 weights is; S: how many places there are
exits:{[g] cells: asc raze g`groups; n: count cells; at: @[(1+g`n)#n;cells;:;til n]; m: 8*n; T: g[`T] raze (til 8)+\:8*cells; N: g`n;
  o: 0|T-N+1; C: g[`C] o; none: m+g[`nb]*g`nC;
  `n`cells`at`go`ok`from`lag`crossings`S!(n;cells;at;?[T<N; at[N&T]+n*7-raze n#/:til 8; ?[T=N; none; ?[g[`ends] o; m+o; ?[(C>=0)&not g[`shut] o; at[C|0]+n*g[`L][o]-1; none]]]];
    n cut T<>N;{[c;j] j+raze (8*til 8)+\:c}[64*cells] each til 8;g[`crossings]&g`G;g`crossings;1+none)}
/ x: .sync.exits; goal: a flag for each output of each brain
lead:{[x;bias;w;goal;steps]
  m: 8*x`n; ends: (FAR*`int$not goal),FAR; go: (x`n) cut x`go;
  v: bias*'{[w;ok;i] (count[i]#ok)*w i}[w]'[x`ok;x`from]; price: cost each v%\:1|sum v;
  LED:: raze reverse {[price;go;m;ends;r;k] (FAR&(&/){[m;r;p;g] p+m#r g}[m;r]'[price;go]),ends}[price;go;m;ends]\[(m#FAR),ends;til steps+x`crossings];     / (the first of them, before any step, is the senses' round 0)
  LED,: (m#FAR),ends; WAYS:: x;}

/ One step of all brains that are at work. T, bias, Y: of the network; s: the step's random number, for each group (G) of brains; act: the cells that hold energy, in order; h: how much a used route gains; sharp: a change to the weights of the 8 routes before
/ choosing (:: none; for the lab). Gives (routes used; places that took a unit)
step:{[T;bias;Y;G;h;sharp;s;act]
  act@: where 0<in1: A act; if[0=count act; :2#enlist `long$()]; in1@: where 0<in1;
  a: (64*act)+8*in1-1; two: (2=E act)&0<b: B act; pair: any two; each8: (til 8)+\:;
  w: `long$W each8 a; w: $[pair; w+W each8 b: ?[two;(64*act)+8*b-1;a]; 2*w];    / both ways in count; with one, it counts twice
  w: sharp bias*w*2>E T each8 8*act;
  if[count LED;
    x0: WAYS; i: x0[`at] act; n: x0`n; to: x0[`go] (n*til 8)+\:i; mine: G act; S: x0`S;
    on: LED to+\:S*1+NOW[mine]+x0[`lag] act;                                     / the round after this one
    w*: not (mine>0)&/:(to>=8*n)&on>=FAR;
    score: ?'[(on>=FAR)|w=0;FAR;on+cost each w]; near: min score; led: near<FAR; best: sum not sums score=\:near];
  upto: sums w; total: last upto;
  x: total*draw[Y act;s G act]; pick: x div P; way: sum upto<=\:pick; if[count LED; way: ?[led;best;way]];              / the first route that takes the sum beyond the pick
  go: where total>0; act@:go; way@:go; ts: T way+8*act;
  o: iasc x[go]+P*ts-pick go;                                                / by place, then by what the pick left over: that is a random order
  ts@:o; nth: nths ts; ok: where nth<2-E ts; if[0=count ok; :2#enlist `long$()];
  o@:ok; ts@:ok; nth@:ok; act@:o; way@:o; go@:o;
  used: way+a go; W[used]: `int$.syn.MAX_STRENGTH&h+W used;
  also: `long$(); if[pair; i: where two go; also: way[i]+b go i; W[also]: `int$.syn.MAX_STRENGTH&h+W also];
  E[act]-:1; B[act]: 0; A[act where 0=E act]: 0;
  settle[ts;8-way;nth];
  (used,also;ts)}

/ `steps` steps of the brains of groups gs (neighbours, in order), on the desk. Energy only goes one way, senses to central to speed, and what leaves a
/ brain in a step enters the next one in that same step. So the brains needn't wait for each other: each group runs one step behind the one that
/ feeds it, all in the same round, and the result is the same as one after the other.
/ came: for each step the outputs of the group above that let a unit go, when that group is not one of these (or an empty list).
/ Gives (routes used; for each round, the outputs that let a unit go, once for each unit; for each lost unit, the step; if keep, how each round ended)
move:{[g;gs;steps;luck;keep;came]
  h: $[.brain.hebbEnabled;`long$.brain.HEBB;0]; T: g`T; bias: g`bias; Y: g`Y; G: g`G; C: g`C; L: g`L; first0: 1+g`n;
  m: count gs; n: g`n;
  live: $[m=count g`groups; where 0<n#E; [c: asc raze g[`groups] gs; c where 0<E c]];       / the cells that hold energy: from here on they are kept, not looked for
  used: gone: seen: (); lost: `long$(); o: `long$();
  k: 0; while[k<steps+m-1;
    if[count came; if[k<steps; o,: came k]];
    if[count o; o@: where (G C o) in gs; if[count o; to: C o; lost,: k-G[enter[to;L o]]-gs 0; live: asc distinct live,to]];
    now: k-til m; on: (now>=0)&now<steps;             / the step each group is at; one that hasn't begun, or is done, does nothing
    o: `long$();
    if[count live;
      if[count LED; NOW:: @[count[g`groups]#0;gs;:;now]];
      r: step[T;bias;Y;G;h;::;@[count[g`groups]#0;gs;:;0^luck now];$[all on; live; live where (G live) in gs where on]];
      used,: enlist r 0; ts: r 1;
      if[count ts; i: ts>n; o: asc ts[where i]-first0; if[count o; E[first0+o]: 0]; live: asc distinct live,ts where not i; live@: where 0<E live]];
    gone,: enlist o; if[keep; seen,: enlist (E;A)];
    k+:1];
  (distinct `long$raze used;gone;lost;seen)}

/ What the moves came to, for the rest of the animal. parts: results of `move`, together all the groups; by, lag: for each group, which of
/ them it was in and how many rounds behind; want: the steps to give a picture of. Gives (routes used, in order; units out, brain by brain; units lost; the pictures; units let go)
/ A picture of step t: each group's energy, ways in and outputs as they were in its own round of that step (outputs: since the picture before), and the units lost so far
tell:{[g;parts;by;lag;want]
  tally: {[m;x] `int$@[m#0;x;+;1]}[g[`nb]*g`nC]; gone: raze raze parts[;1]; lost: raze parts[;2];
  at: {[g;parts;by;lag;tally;lost;t0;t] is: til count by; f: parts[;3] ./: flip (by;t+lag);
    pick: {[g;f;k] `int$@[g[`n]#0;raze g`groups;:;raze f[;k]@'g`groups]}[g;f];
    left: raze {[g;parts;by;lag;is;t] raze {[g;o;i] o where i=g[`G2] o}[g]'[parts[;1] ./: flip (by;t+lag);is]}[g;parts;by;lag;is] each t0+1+til t-t0; (pick 0;pick 1;tally left;`int$sum lost<=t)}[g;parts;by;lag;tally;lost];
  (asc raze `int$/:parts[;0];tally gone;`int$count lost;$[count want;at'[count[want]#-1,want;want];()];`int$sum -1=g[`C] gone)}

/ keep: 1b, a picture after every step; 0b, none; or the numbers of the steps to give one of
wanted:{[keep;steps] $[-1h=type keep; $[keep; til steps; `long$()]; keep]}

/ One move of a whole network, all of it here. keep: pictures for the brain view (wanted);
/ w: flat weights; s: (energy;first;second way in), flat. luck: a random number below P for each step
think:{[g;w;s;steps;keep;luck]
  want: wanted[keep;steps]; lay[g;w;s]; n: g`n; gs: til count g`groups;
  t: tell[g;enlist move[g;gs;steps;luck;0<count want;()];count[gs]#0;gs;want];
  (W;`int$n#E;`int$n#A;`int$n#B),t}

/ The same with grids and nested weights: (weights;energy;first;second way in;routes used;units out, brain by brain;lost;every step;let go)
bar:{[g;syns;s;steps;keep]
  r: think[g;.syn.flat syns;raze each s;steps;keep;steps?P];
  r[0]: .syn.asWas[syns;r 0]; r[1 2 3]: (0N;g`nC)#/:r 1 2 3; r[5]: (g`nC) cut r 5; r}

\d .
