/ Where the brains live (.home; brain-sizes plan S.3): the same recorded life gives the same brain, bit for bit, whether all of them live in
/ q, the central one lives on the graphics card, or all of them do. Lives with walls, a dog, catches, late learning and every rule of learning
/ Run from the repo root: q q/tests/test_home.q

\l q/load.q
\l q/modules/brain/trace.q
\l q/tests/harness.q
-1 "test_home";
dir: "results/_test_home/";
/ the state a brain ends in: weights, energy, history
life:{[name;flags] d: dir,name,"/"; .t.run flags," --output-dir ",d;
  f: string first k where (k: key hsym `$d) like "weights_seed*.bin"; get hsym `$d,f}
why: @[{.card.start[]; ""};0;{x}];
if[count why; -1 "  SKIPPED: ",why; .t.done[]];

lives: (("walls, three mice, a dog";"--senses-from ",.t.WALLS);("rooms, touch, a hidden mouse, a dog";"--senses-from ",.t.ROOMS," --bars 250");
  ("worlds that switch";"--senses-from ",.t.RELEARN," --bars 200");("a taller brain";"--senses-from ",.t.ROOMS," --central-rows 9 --bars 120");
  ("older rules of learning";"--senses-from ",.t.ROOMS," --meta-when always --catch-reward legacy --credit shared --relief 0 --wall-pain net --bars 200");
  ("bites that weaken what was unusual";"--senses-from ",.t.WALLS," --pain weaken --pain-blame unusual");("bites that scramble";"--senses-from ",.t.WALLS," --pain scramble");
  ("bites that scramble the whole brain";"--senses-from ",.t.WALLS," --pain scramble --pain-blame whole --pain-strength 0.5");
  ("pain and pleasure";"--senses-from ",.t.WALLS," --feeling told");
  ("a fear learned, and what it makes of it";"--senses-from ",.t.WALLS," --feeling learned");
  ("a central brain that is a ring, and a bent relaxation";"--senses-from ",.t.WALLS," --central-ring on --relax-bend 0.5"));
/ (the three homes of a life side by side)
three:{[names;flags] ds: dir,/:names,\:"/";
  system raze[{"env q q/programs/cat_mouse.q ",.t.small[x],x," --output-dir ",y," < /dev/null > /dev/null 2>&1 & "}'[flags;ds]],"wait";
  {f: string first k where (k: key hsym `$x) like "weights_seed*.bin"; get hsym `$x,f} each ds}
{[i;what;flags] r: three[string[i],/:"qca";flags,/:("";" --card central";" --card all")]; a: r 0; c: r 1; e: r 2;
  .t.ok[what,": the central brain on the card, the others in q";a~c]; .t.ok[what,": all on the card";a~e]}'[til count lives;lives[;0];lives[;1]];
/ a life goes on where it was: saved from the card, loaded in q, and the other way round
w: dir,"0a/weights_seed7.bin";
.t.ok["a brain saved from one place goes on the same in another";(life["0qq";"--senses-from ",.t.WALLS," --bars 60 --load-weights ",w])~life["0aa";"--senses-from ",.t.WALLS," --bars 60 --card all --load-weights ",w]];

/ a machine without a card (here: a card that CUDA may not see)
hidden: system "env CUDA_VISIBLE_DEVICES= q q/programs/cat_mouse.q ",.t.SMALL,"--card all --senses-from ",.t.WALLS," --bars 60 --output-dir ",dir,"no/ < /dev/null 2>&1";
.t.ok["without a card the run says so, goes on in q, and ends with the same brain";(any hidden like "*thinks in q*")&(life["yes";"--card all --senses-from ",.t.WALLS," --bars 60"])~get hsym `$dir,"no/weights_seed7.bin"];

/ the trace: Fortran's walk back and q's give the same routes
sh: .trace.shape[14;(0 3;3 2;5 4);(`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8);1;(`int$2 4 6 8;`int$3 5 7 9);7 6 0];
walks:{[x] u: `int$asc neg[50+rand 1500]?64*9*14; fast: .trace.pulls[sh;u]; f: .trace.FAST; .trace.FAST: (); slow: .trace.pulls[sh;u]; .trace.FAST: f; (fast~slow;0<count raze value slow)};
r: walks each til 200; .t.ok["the trace in Fortran is the trace in q (200 sets of routes)";all r[;0]]; .t.ok["(and led somewhere)";100<sum r[;1]];
/ and forwards: Fortran, q, and one route at a time from the definition (a route is reached when its state is a source, or a reached route leads there)
ahead:{[x] u: `long$asc neg[50+rand 1500]?64*9*14; src: neg[1+rand 5]?distinct u div 8; fast: .trace.forward[sh;u;src]; f: .trace.FAST; .trace.FAST: (); slow: .trace.forward[sh;u;src]; .trace.FAST: f;
  to: .trace.leads[sh;u]; st: u div 8; said: {[to;st;src;on] st in src,to where on}[to;st;src]/[count[u]#0b]; (fast~slow;slow~said;(any slow)&not all slow)};
r: ahead each til 200; .t.ok["the walk forwards: Fortran's, q's and the definition agree (200 sets of routes)";all raze r[;0 1]]; .t.ok["(and reached some routes, not all)";100<sum r[;2]];
/ lessons and relaxation reach every brain, and only what they name
nC: 14; net: .sync.shape[nC;(0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0);(`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14);(`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);2];
w: .syn.flat .syn.init[12;nC]; real: raze (64*asc raze net`groups)+\:til 64;
teach:{[groups] system "S 4"; .home.start[net;w;groups]; i: `int$neg[900]?real; .home.times[i;900?3f;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]; a: .home.weights[];
  .home.times[i;0.5;.syn.NO_LOW;.syn.MAX_STRENGTH]; .home.relax[0.9;0.05]; b: .home.weights[]; if[count groups; .card.drop .home.b]; (a;b)};
r: teach each (`long$();enlist 1;0 1 2;1 2;0 1); .t.ok["lessons and relaxation are the same wherever the brains live (5 ways to share them out)";1=count distinct r];
.home.start[net;w;`long$()]; .home.relax[@[(12*nC)#0.9;til 3*nC;:;1f];(12*nC)#0f]; d: .home.weights[]%w; k: (64*nC*3)>til count w;
.t.ok["brains can have a relaxation of their own: the first sheet keeps all, the others 0.9";(all 1f=d real where k real)&all 0.02>abs 0.9-d j where 200<w j: real where not k real];
.t.ok["(they changed something)";not w~r[0;0]];
/ chosen pictures for the brain view are the same wherever the brains live
s: `int$@[;;:;]'[3#enlist (12*nC)#0;(b;b;b: neg[40]?raze net`groups);(1+40?2;40?1+til 8;40#0)];
film:{[groups] system "S 4"; .home.start[net;w;groups]; r: .home.think[s;25;5 6 17 24;`long$()]; if[count groups; .card.drop .home.b]; r}
r: film each (`long$();enlist 1;0 1 2;1 2;0 1); .t.ok["four pictures of a move are the same, too";(1=count distinct r)&4=count r[0;6]];
system "rm -rf ",dir;
/ ---- a central brain whose sides meet (--central-ring; rows 5 to 8 of this stack, 12 wide): thinking and the trace of lessons agree on the neighbours ----
netOf:{[ring] .dirs.RING: ring; x: (.sync.shape[14;(0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0);(`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14);(`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);2]`T;
  .trace.shape[14;(0 3;3 2;5 4);(`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8);1;(`int$2 4 6 8;`int$3 5 7 9);7 6 0]`on); .dirs.RING: `long$(); x}
strip: netOf `long$(); ring: netOf 5 4 12;
mid: raze (14*5+til 4)+\:til 12; way: {[x;c;d] x[0;(8*c)+d]}; 
.t.eq["left of its first column is its last, and the other way round";(way[ring;70;3];way[ring;81;4]);81 70];
.t.ok["(a strip has nothing there)";all 168=(way[strip;70;3];way[strip;81;4])];
.t.ok["thinking and tracing name the same neighbour, for every way out of every cell";all {[x;s] $[168>c: x[0;s]; c=x[1;s] div 8; 1b]}[ring] each raze (8*mid)+\:til 8];
.t.ok["... and every cell of the ring has a place on both sides, in every row";all 168>raze way[ring;;]'[mid;] each 3 4];
.t.ok["nobody else's neighbours change";(strip[0] o)~ring[0] o: (til 8*168) except raze (8*mid)+\:til 8];
.t.done[];
