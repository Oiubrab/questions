/ Brains on the graphics card (.card; brain-sizes plan S.2): our own small module, in CUDA Fortran (q/card/card.cuf), called from q.
/ A brain is put on the card and stays there; what goes back and forth is what the senses say, what the brain answers, and lessons.
/   b: .card.put[g;w;gs]         groups gs of a network (.sync.shape) with these weights (flat); gives the brain's number
/   .card.lay[b;s]               its energy: (units;first;second way in), a number for each cell
/   .card.move[b;...]            steps, as .sync.move
/   .card.relax[b;s;lo;span]      relaxation, as .sync.relaxed, with the shape in .sync.BENT
/   .card.amend[b;routes;f;lo;hi]   a lesson: these routes' weights times these factors, rounded, between lowest and highest
/   .card.blend[b;routes;f;g;lo;hi] ... times their factors, and g on top
/   .card.weights b, .card.state b  the brain back again; .card.replace[b;w] other weights
/   .card.drop b
/ .sync (q/modules/brain/together.q) is the reference: test_card.q wants the same brain from both, bit for bit

\d .card

SRC: "q/card/card.cuf"; LIB: "q/card/card"
/ nvfortran: CARD_FC names it; otherwise the one on the PATH, or the newest that NVIDIA's installer put in its usual place
FC: {[] f: getenv `CARD_FC; $[count f; f; first (system "env sh -c 'command -v nvfortran || ls -d /opt/nvidia/hpc_sdk/*/*/compilers/bin/nvfortran 2>/dev/null | tail -1 || true'"),enlist ""]}
FLAGS: "-O3 -cuda -gpu=ccnative -Mnofma -fPIC -shared"      / (nofma: a product and a rounding are two operations, as in q)
FUNCS: `card_count`card_put`card_free`card_lay`card_get`card_think`card_amend`card_relax`card_set`card_reach`card_ready`card_weigh`card_sweep`card_weighed`card_lead`card_blend!1 5 1 4 1 4 3 2 2 4 4 2 2 2 4 4
up: 0b
/ Builds the library when it is missing or older than its source, in a folder of its own and then moved into place, so that brains
/ starting together don't read half a library. Fails with a message when there is no card or no nvfortran
start:{[]
  if[up; :(::)];
  if[not "yes"~raze system "env sh -c 'test ",LIB,".so -nt ",SRC," && echo yes || echo no'";
    fc: FC[]; if[0=count fc; '"card: nvfortran isn't installed (NVIDIA HPC SDK); CARD_FC can name it"];
    tmp: LIB,".",(string .z.i),".build";
    @[system;"mkdir -p ",tmp," && ",fc," ",FLAGS," -module ",tmp," -o ",tmp,"/card.so ",SRC," && mv ",tmp,"/card.so ",LIB,".so && rm -r ",tmp;
      {[tmp;e] system "rm -r ",tmp; '"card: cannot build ",.card.SRC,": ",e}[tmp]]];
  lib: `$":",(first system "pwd"),"/",LIB;
  f:: (key FUNCS)!{[lib;f;n] lib 2: (f;n)}[lib]'[key FUNCS;value FUNCS];
  if[0=first f[`card_count] 0i; '"card: there is no graphics card here that CUDA can use"];
  .trace.FAST: enlist reach; up:: 1b;}
f: ()!()                                   / the library's functions, by name
NET: PART: ()!()                           / for each brain up there: the network it is part of, and which part (below)

/ Puts groups gs of network g on the card, with their weights out of w, everybody's. Only their own cells and the outputs they give to or
/ get from go up, close together: the padding beside a narrow brain would cost the card as much as the brain. q goes on speaking of cells,
/ outputs and routes by their numbers in the whole network. cells: which cells are up there; at: a cell's place there (null: not there); outs, slot: the same for outputs
/ The card numbers places from 1. from: for each place, the cell each way leads here from; feeder and label: for each cell the output that
/ leads into it, and how its units are known. An output has a cell of its own there, so one is enough
put:{[g;w;gs]
  start[]; N: g`n; O: g[`nb]*g`nC; C: g`C;
  if[(64*N)<>count w; '"card: a weight for every route, please"];
  cells: asc raze g[`groups] gs; n: count cells; at: @[N#0N;cells;:;til n];
  T: g[`T] raze (8*cells)+\:til 8;
  up: where not null at C; if[(count up)<>count distinct C up; '"card: two outputs enter the same cell"];
  outs: asc distinct up,(T where T>N)-1+N; slot: @[O#0N;outs;:;til count outs];
  t: (at,n,n+1+slot) T;
  from: @[(8*1+n+count outs)#0;(8*t)+(8*n)#til 8;:;1+raze 8#/:til n]; from[(8*n)+til 8]: 0;
  own: `int$/:(g[`Y] cells;g[`G] cells;@[n#0;at C up;:;1+slot up];@[n#0;at C up;:;g[`L] up];cells);
  b: first f[`card_put][`int$(n;count outs;N);`int$1+t;`int$from;own;`int$w raze (64*cells)+\:til 64];
  NET[b]:: g; PART[b]:: `cells`at`outs`slot!(cells;at;outs;slot); b}
drop:{[b] SAID:: SAID except b; f[`card_free] enlist b; NET:: (enlist b)_NET; PART:: (enlist b)_PART;}
/ energy and ways in, a number for each of its cells, in order
lay:{[b;s] f[`card_lay][enlist `int$b;`int$s 0;`int$s 1;`int$s 2];}
get0:{[what;b] f[`card_get] `int$(b;what)}
weights: get0 0
state:{[b] get0[;b] each 1 2 3}

/ steps of the brains of groups gs; all as in .sync.move (keep: 1b, a picture after every round, of its own cells only; 0b: none; or the rounds to give one of, rising)
move:{[b;gs;steps;luck;keep;came]
  g: NET b; p: PART b; m: count p`outs; h: $[.brain.hebbEnabled;.brain.HEBB;0i];
  if[.syn.MAX_STRENGTH>.sync.HIGHEST; '"weights above ",(string .sync.HIGHEST)," are too large (see --weight-ratio)"];
  rounds: steps+(count gs)-1; keep: $[-1h=type keep; $[keep; til rounds; `long$()]; keep];
  c: `byte$();
  if[count came; came: steps#came; k: where count each came; o: p[`slot] raze came; i: where not null o; c: "x"$@[(steps*m)#0;o[i]+m*k i;+;1]];
  r: f[`card_think][`int$(b;steps;h;.syn.MAX_STRENGTH;first gs;count gs;count keep),keep;g`bias;`int$luck;c];
  / which outputs let a unit go, round by round: r 1 has a byte for each output and round (what came from above is in there too)
  i: where 0x00<r 1; i: i where `int$r[1] i; k: i div m; o: p[`outs] i-m*k; i: where g[`G2][o] in gs;
  (r 0;$[count i;@[rounds#enlist `long$();key j;:;value j: o[i] group k i];rounds#enlist `long$()];where r 2;@[rounds#enlist ();keep;:;2 cut (count p`cells) cut r 3])}
/ steering (.sync.lead), for a brain that is all here: goal: a flag for each output of the whole network; empty: nobody steers any more
SAID: `long$()                             / the brains that know where their ways lead
lead:{[b;goal;steps]
  g: NET b; p: PART b; e: `int$();
  if[count[goal]&not b in SAID; x: .sync.exits g; m: 8*x`n; SAID,: b; e: `int$1+?[m>x`go; x`go; m+(count p`outs)^p[`slot] 0|x[`go]-m]];
  f[`card_lead][`int$(b;$[count goal;steps;0];g`crossings);e;$[count goal; `int$.sync.FAR*not goal p`outs; `int$()];g`bias];}
/ which routes lead to which exit (.trace.pulls): for each exit, a flag for each route
reach:{[exits;states;from;into;out] (0N;count from)#0x00<f[`card_reach][`int$(exits;states);`int$from;`int$into;`int$out]}
local:{[b;routes] (routes mod 64)+64*PART[b;`at] routes div 64}
replace:{[b;w] f[`card_set][enlist `int$b;`int$w raze (64*PART[b;`cells])+\:til 64];}
relax:{[b;s;lo;span] f[`card_relax][`int$(b;.syn.MIN_STRENGTH;count .sync.BENT);.sync.SALTS,s,(`long$.sync.ONE*lo,span),.sync.MOST_LOST,.sync.BENT];}
/ how much a choice matters (.signal), for a brain that is all here. ready: once, before the first; weigh: begin; sweep: so many more
/ sweeps; weighed: what .signal.work gives, for the whole network. The processor goes on at once after a sweep: only `weighed` waits
ready:{[b;pl]
  if[not pl[`cells]~PART[b;`cells]; '"card: this measurement needs the whole network here"]; i: where 0<pl`x0;
  f[`card_ready][enlist `int$b;`int$1+pl`go;`int$i;pl[`x0] i];}
weigh:{[b;pl] f[`card_weigh][enlist `int$b;`long$pl`bias];}
sweep:{[b;many] f[`card_sweep][`int$(b;many;.signal.LOOK);enlist `real$.signal.STILL];}
weighed:{[b;pl] r: f[`card_weighed][enlist `int$b;`long$pl`bias]; (pl[`n] cut r 0),`long$r 1}
amend:{[b;routes;factors;low;high] f[`card_amend][`int$(b;low;high);`int$local[b;routes];`float$factors];}
blend:{[b;routes;factors;more;low;high] f[`card_blend][`int$(b;low;high);`int$local[b;routes];`float$factors;`float$more];}

\d .
