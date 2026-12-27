/ Brains on the graphics card (.card; brain-sizes plan S.2): our own small module, in CUDA Fortran (q/card/card.cuf), called from q.
/ A brain is put on the card and stays there; what goes back and forth is what the senses say, what the brain answers, and lessons.
/   b: .card.put[g;w]            a network (.sync.shape) with these weights (flat); gives the brain's number
/   .card.lay[b;s]               its energy: (units;first;second way in), a number for each cell
/   .card.move[b;...]            steps, as .sync.move
/   .card.fade[b;s;lo;span]      decay, as .sync.faded
/   .card.amend[b;routes;f;lo;hi]   a lesson: these routes' weights times these factors, rounded, between lowest and highest
/   .card.weights b, .card.state b  the brain back again; .card.replace[b;w] other weights
/   .card.drop b
/ .sync (q/modules/brain/together.q) is the reference: test_card.q wants the same brain from both, bit for bit

\d .card

SRC: "q/card/card.cuf"; LIB: "q/card/card"
/ nvfortran: CARD_FC names it; otherwise the one on the PATH, or the newest that NVIDIA's installer put in its usual place
FC: {[] f: getenv `CARD_FC; $[count f; f; first (system "env sh -c 'command -v nvfortran || ls -d /opt/nvidia/hpc_sdk/*/*/compilers/bin/nvfortran 2>/dev/null | tail -1 || true'"),enlist ""]}
FLAGS: "-O3 -cuda -gpu=ccnative -Mnofma -fPIC -shared"      / (nofma: a product and a rounding are two operations, as in q)
FUNCS: `card_count`card_put`card_free`card_lay`card_get`card_think`card_amend`card_fade`card_set!1 5 1 4 1 4 3 2 2
up: 0b
/ Builds the library when it is missing or older than its source, in a folder of its own and then moved into place, so that brains
/ starting together don't read half a library. Fails with a message when there is no card or no nvfortran
start:{[]
  if[up; :(::)];
  if[not "yes"~raze system "env sh -c 'test ",LIB,".so -nt ",SRC," && echo yes || echo no'";
    fc: FC[]; if[0=count fc; '"card: nvfortran isn't installed (NVIDIA HPC SDK); CARD_FC can name it"];
    tmp: LIB,".",(string .z.i),".build";
    @[system;"mkdir -p ",tmp," && ",fc," ",FLAGS," -module ",tmp," -o ",tmp,"/card.so ",SRC," && mv ",tmp,"/card.so ",LIB,".so && rm -r ",tmp;
      {'"card: cannot build ",.card.SRC,": ",x}]];
  lib: `$":",(first system "pwd"),"/",LIB;
  f:: (key FUNCS)!{[lib;f;n] lib 2: (f;n)}[lib]'[key FUNCS;value FUNCS];
  if[0=first f[`card_count] 0i; '"card: there is no graphics card here that CUDA can use"];
  up:: 1b;}
f: ()!()                                   / the library's functions, by name
GRID: ()!()                                / what q needs to know of each brain up there: its network

/ The network as the card wants it: places from 1; from: for each place, the cell each way leads here from; feeder and label: for each
/ cell the output that leads into it, and how its units are known. An output has a cell of its own there, so one is enough
put:{[g;w]
  start[]; n: g`n; outs: g[`nb]*g`nC; T: g`T;
  if[(64*n)<>count w; '"card: a weight for every route, please"];
  from: @[(8*1+n+outs)#0;(8*T)+(8*n)#til 8;:;1+raze 8#/:til n]; from[(8*n)+til 8]: 0;
  o: where 0<=g`C; if[(count o)<>count distinct g[`C] o; '"card: two outputs enter the same cell"];
  b: first f[`card_put][`int$(n;outs);`int$1+T;`int$from;`int$/:(g`Y;g`G;@[n#0;g[`C] o;:;1+o];@[n#0;g[`C] o;:;g[`L] o]);`int$w];
  GRID[b]:: g; b}
drop:{[b] f[`card_free] enlist b; GRID:: (enlist b)_GRID;}
lay:{[b;s] f[`card_lay][enlist `int$b;`int$s 0;`int$s 1;`int$s 2];}
get0:{[what;b] f[`card_get] `int$(b;what)}
weights: get0 0
state:{[b] get0[;b] each 1 2 3}

/ steps of the brains of groups gs; all as in .sync.move (with more than one group, a lost unit is noted by its round, not its step)
move:{[b;gs;steps;luck;keep;came]
  g: GRID b; outs: g[`nb]*g`nC; h: $[.brain.hebbEnabled;.brain.HEBB;0i];
  if[.syn.MAX_STRENGTH>.sync.HIGHEST; '"weights above ",(string .sync.HIGHEST)," are too large (see --weight-ratio)"];
  c: $[count came; "x"$@[(steps*outs)#0;(raze came)+outs*where count each came:steps#came;+;1]; `byte$()];
  r: f[`card_think][`int$(b;steps;h;.syn.MAX_STRENGTH;first gs;count gs;keep);g`bias;`int$luck;c];
  / which outputs let a unit go, round by round: r 1 has a byte for each output and round (what came from above is in there too)
  i: where `int$r 1; i@: where g[`G2][i mod outs] in gs; k: i div outs; rounds: steps+(count gs)-1;
  (`long$r 0;$[count i;@[rounds#enlist `long$();key j;:;value j: (i mod outs) group k];rounds#enlist `long$()];where r 2;$[keep;2 cut (g`n) cut r 3;()])}
replace:{[b;w] f[`card_set][enlist `int$b;`int$w];}
fade:{[b;s;lo;span] f[`card_fade][`int$(b;.syn.MIN_STRENGTH);.sync.SALTS,s,`long$.sync.ONE*lo,span];}
amend:{[b;routes;factors;low;high] f[`card_amend][`int$(b;low;high);`int$routes;`float$factors];}

\d .
