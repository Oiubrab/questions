/ All neurons at once (.sync, q/modules/brain/together.q; brain-sizes plan S.1): no neuron is ever overloaded, no energy is lost or
/ made, places are given out fairly, and routes are chosen as often as their weights say
/ Run from the repo root: q q/tests/test_together.q

\l q/load.q
\l q/modules/brain/watch.q
\l q/tests/harness.q
-1 "test_together";
system "S 11";
P: .sync.P;

/ ---- the random numbers ----
/ how far x (numbers from 0 to P-1) is from even over k drawers: chi-square less its mean, in standard deviations
uneven:{[k;x] drawers[k;(x*k) div P]}
drawers:{[k;d] c: @[k#0;d;+;1]; e: count[d]%k; ((sum (c-e)*(c-e)%e)-k-1)%sqrt 2*k-1}
y: .sync.salt til 10000; luck: 100?P;
u: .sync.draw[y] each luck;
.t.ok["random numbers: spread evenly over cells and steps";5>abs uneven[1000;raze u]];
.t.ok["... for one cell over many steps, for each of 200 cells";6>max abs uneven[20] each .sync.draw[;5000?P] each 200#y];
far:{[a;b] abs (a cor b)*sqrt count a};       / a correlation, in standard deviations
.t.ok["... neighbours don't go together, nor do rows";5>max {[k] far[`float$raze (neg k)_/:u;`float$raze k _/:u]} each 1 2 44 100 108];
.t.ok["... nor one step and the next";5>far[`float$raze -1_u;`float$raze 1_u]];
.t.ok["... nor pairs of neighbours, drawer by drawer";5>abs drawers[400;((20*raze 1_/:u) div P)+20*(20*raze -1_/:u) div P]];

/ ---- one place: every case. A cell and its 8 neighbours; those in `who` all want the middle one, which holds e; many random orders ----
one: .sync.shape[3;enlist 0 3 3 0;enlist `int$();();0];
round8: 0 1 2 3 5 6 7 8;                      / the neighbours, and which way the middle is from each
toward: 7 6 5 4 3 2 1 0;
place:{[who;v;e]
  br: 9#0; br[round8 where who]: v; br[4]: e; w: (9*64)#0i; w[raze {[c;d] (64*c)+d+8*til 8}'[round8;toward]]: 100i;
  (`int$w;br;(br>0)*1+9?8;(br=2)*1+9?8)}
.brain.HEBB: 0i;
try:{[who;v;e] p: place[who;v;e]; .sync.lay[one;p 0;1_p]; .sync.move[one;enlist 0;1;1?P;0b;()];
  b: 9#.sync.E; came: (sum who)&2-e; in2: 9#.sync.B; in1: 9#.sync.A;
  (b[4]=e+came; (sum b)=sum p 1; all b within 0 2; all (v-1 0) in\: v-til 2; all (in1>0)=b>0; all b[where in2>0]=2; (sum b[round8 where who])=(v*sum who)-came;
    / the middle knows by which ways they came: those of neighbours that gave one up
    (asc (in1 4;in2 4) except 0)~asc $[e=0;();e=1;enlist p[2;4];p[2 3;4]],(1+round8?c) where (p[1] c)>b c: round8)}
sets: 0b vs/: `byte$til 256;
r: raze {[who] raze {[who;x] try[who;x 0;x 1]}[who] each raze (4#enlist 1 2 cross 0 1 2)} each sets;
r: (0N;8)#r;
{[r;i;what] .t.ok["one place, all 256 sets of neighbours, holding 1 or 2, middle 0 to 2: ",what;all r[;i]]}[r]'[0 1 2 4 6 7;
  ("it takes as many as it has room for";"energy kept";"nobody above 2 or below 0";"energy and ways in agree";"only those let in give one up";"it knows where they came from")];
/ fair: with n neighbours after room for m, each gets in m times in n
fair:{[n;e] who: 8#0b; who[neg[n]?8]: 1b; N: 4000;
  c: sum {[who;e;x] p: place[who;1;e]; .sync.lay[one;p 0;1_p]; .sync.move[one;enlist 0;1;1?P;0b;()]; 0=.sync.E round8 where who}[who;e] each til N;
  q: (2-e)%n; max abs (c-N*q)%sqrt N*q*1-q}
.t.ok["one place: everybody has the same chance (2 to 8 neighbours, room for 1 or 2)";4.5>max fair ./: (2 3 5 8 cross enlist 1),3 4 8 cross enlist 0];

/ ---- the choice of route ----
.brain.HEBB: 0i;
choose:{[two] w: `int$25+576?1000; w[(64*4)+raze 8 cut til 64]: `int$1+64?2000; N: 20000;
  s: (9#0;9#0;9#0); s[0;4]: 1+two; s[1;4]: 3; if[two; s[2;4]: 6];
  .sync.lay[one;w;s];
  c: @[8#0;{[s;x] .sync.lay[one;.sync.W;s]; .sync.move[one;enlist 0;1;1?P;0b;()]; first where round8 in where 0<(9#.sync.E)-0 0 0 0 9 0 0 0 0} [s] each til N;+;1];
  p: .dirs.vBias*w[256+16+til 8]+$[two;w[256+40+til 8];0]; p%: sum p; ((sum ((c-N*p) xexp 2)%N*p)-7)%sqrt 14}
.t.ok["routes are chosen as often as their weights and the bias say (one way in, and two)";5>max abs choose each 01b];
w: 576#100i; w[256+16+til 8]: 0 0 0 0 0 0 7 0i; .sync.lay[one;w;(9#0 0 0 0 1;9#0 0 0 0 3;9#0)];
E0: {[w;x] .sync.lay[one;w;(@[9#0;4;:;1];@[9#0;4;:;3];9#0)]; .sync.move[one;enlist 0;1;1?P;0b;()]; .sync.E 7}[w] each til 500;
.t.ok["a route without weight is never taken";all E0=1];

/ ---- whole sheets, nearly full, of every shape ----
.brain.HEBB: 51i;
hammer:{[nR;nC;fill;seed] system "S ",string seed; g: .sync.shape[nC;enlist (0;nR;nC;0);enlist `int$();();0];
  n: nR*nC; br: (n?1f)<fill; br+: br&(n?1f)<fill; s: (br;(br>0)*1+n?8;(br=2)*n?9); w: .syn.flat .syn.init[nR;nC];
  r: .sync.think[g;w;s;200;1b;200?P];
  (all {[t] all (t[0] within 0 2)&(t[0]>0)=t[1]>0} each r 7; all (sum br)={sum x 0} each r 7; (0<count r 4)|(n=1)|(sum br) in 0,2*n)}
r: hammer .' (1 1;1 7;7 1;2 2;3 3;5 44;16 16;12 100) cross (0.1 1;0.5 2;0.9 3;0.98 4);
.t.ok["sealed sheets of 8 shapes, 10 to 98% full, 200 steps: no neuron ever above 2 or below 0";all r[;0]];
.t.ok["... and the energy is the same after every step";all r[;1]];
.t.ok["... and it moved, unless the sheet was full or empty";all r[;2]];

/ ---- brains that feed each other: two senses, one with outputs that lead nowhere, a central brain, and one it feeds ----
nC: 14; blocks: (0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0); outs: (`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14); entry: (`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);
net: .sync.shape[nC;blocks;outs;entry;2];
state:{[full] live: raze {[b] (b[1]*nC)#((b 2)#1b),(nC-b 2)#0b} each blocks; br: live*(12*nC)?full; (br;(br>0)*1+(12*nC)?8;(br=2)*(12*nC)?9)}
bars:{[seed;full] system "S ",string seed; w: .syn.flat .syn.init[12;nC]; s: state full; l: 25?P;
  a: .sync.think[net;w;s;25;1b;l]; z: .sync.think[net;w;s;25;0b;l];
  / the brains one after another, with what left handed on
  .sync.lay[net;w;s]; went: `long$(); used: (); came: ();
  k: 0; while[k<3; r: .sync.move[net;enlist k;25;l;0b;came]; came: r 1; went,: raze r 1; used,: r 0; k+:1];
  apart: (.sync.W;`int$168#.sync.E;`int$168#.sync.A;`int$168#.sync.B;`int$asc distinct used);
  f: a 7; lets: sum f[;2];
  ((sum s 0)=(sum a 1)+(sum last nC cut a 5)+(a 6)+a 8;
   all a[1] within 0 2; a[0 1 2 3 4 5 6 8]~z 0 1 2 3 4 5 6 8; apart~5#a; (f[24;0]~a 1)&f[24;1]~a 2; lets~a 5; f[24;3]=a 6; (0<a 8)&0<sum last nC cut a 5;
   not count (where 0<`int$raze {[b] (b[1]*nC)#((b 2)#0b),(nC-b 2)#1b} each blocks) inter where a[1]>0)}
r: bars .' (1+til 12) cross 2 3;
{[r;i;what] .t.ok["four brains, 25 steps, 24 lives: ",what;all r[;i]]}[r]'[til 9;("every unit is inside, came out of the last brain, was let go or is counted as lost";"nobody above 2";"watching changes nothing";
  "all in the same round is the same, bit for bit, as one brain after another";"the last picture is how it ended";"the pictures' outputs add up";"... and their lost units";"(some were let go, some came out)";"no energy beside a narrow brain")];
/ ---- a brain for every output (brain-sizes plan S.6c): the central brain feeds as many brains as are listed, side by side, each by output cells of its own ----
/ of each: rows; columns; which of the central brain's 10 outputs enter it; the columns they enter by; the columns of its outputs
three: ((2;7;0 1 2;1 3 5;0 2 4 6);(3;6;3 4 5 6;1 2 3 4;til 6);(2;5;7 8 9;1 2 3;1 3));
fans:{[brains]
  tops: 9+-1_0,sums brains[;0]; order: raze brains[;2]; e: raze brains[;3]; to: raze (count each brains[;2])#'3+til count brains;
  b3: (blocks 0 1 2),{[t;b] (t;b 0;b 1;0)}'[tops;brains];
  .sync.shape[nC;b3;(outs 0 1),(enlist `int$1+til 10),`int$brains[;4];(entry 0 1),enlist (`int$e) iasc order;(enlist each 2 2),(enlist `long$to iasc order),(count brains)#enlist `long$()]}
life:{[net;goal;seed] system "S ",string seed; R: (net`n) div nC; w: .syn.flat .syn.init[R;nC]; live: @[(R*nC)#0b;raze net`groups;:;1b];
  br: live*(R*nC)?3; s: (br;(br>0)*1+(R*nC)?8;(br=2)*(R*nC)?9); l: 40?P;
  if[count goal; .sync.lead[.sync.exits net;net`bias;w;goal;40]]; a: .sync.think[net;w;s;40;0b;l]; .sync.LED: `int$();
  o: 3_nC cut a 5; ((sum s 0)=(sum a 1)+(sum raze o)+(a 6)+a 8;all a[1] within 0 2;all 0<sum each o;sum each o)}
{[n] net: fans n#three; r: life[net;()] each 1+til 12;
  .t.ok[(string n)," brains for the outputs: they think side by side, in the round after the central brain's";3=count net`groups];
  .t.ok["... every unit is inside, came out of one of them, was let go or is counted as lost, and nobody holds more than 2 (12 lives)";all raze r[;0 1]];
  .t.ok["... and each of them gets energy";all 0<sum r[;3]]} each 2 3;
net3: fans three; asked: @[(nC*6)#0b;(nC*5)+0 1;:;1b]; r: life[net3;asked] each 1+til 12;
.t.ok["steered to the third one's first output, energy leaves there and by no other";(all raze r[;0 1])&(all 0=2#sum r[;3])&0<last sum r[;3]];
/ weights: a route gains what it is used, up to the cap, and learning can be off
system "S 5"; w: .syn.flat .syn.init[12;nC]; s: state 2; .brain.hebbEnabled: 0b; a: .sync.think[net;w;s;25;0b;l: 25?P]; .brain.hebbEnabled: 1b;
.t.ok["without learning the weights stay, and routes are still noted";(w~a 0)&0<count a 4];
b: .sync.think[net;w;s;1;0b;1#l]; d: b[0]-w;
.t.ok["a route used once gains the reinforcement, nothing else changes";(asc distinct d)~0 51i]; .t.ok["... and it is the routes noted";(where d>0)~`long$b 4];
.t.ok["no weight goes beyond the cap";.syn.MAX_STRENGTH=max first .sync.think[net;(count w)#.syn.MAX_STRENGTH-10i;s;25;0b;l]];

/ a few pictures instead of all of them: the same as those of all the steps, with what left summed up since the picture before
system "S 6"; l: 25?P; all25: (.sync.think[net;w;s;25;1b;l]) 7; few: (.sync.think[net;w;s;25;5 6 17 24;l]) 7;
.t.ok["pictures of chosen steps are those steps' pictures";(few[;0 1 3]~all25[5 6 17 24;0 1 3])&few[;2]~sum each 0 6 7 18 cut all25[;2]];
/ how many pictures: every step of a small brain; of a large one the fewest allowed, the last step among them, in some of the bars
.watch.on: 1b; .watch.plan[1700;15]; .t.eq["today's brain is shown after every step of every bar";[.watch.look 3; (.watch.showing;.watch.at;.watch.gap)];(1b;til 15;1)];
.watch.plan[32704;232]; ats: {.watch.look x; $[.watch.showing; .watch.at; `long$()]} each til 400;
.t.eq["108 x 100 with its eyes: every fourth bar is shown, with 4 pictures (3 if two fall together), the last step always";(where 0<count each ats;all (count each ats where 0<count each ats) in 3 4;distinct last each ats where 0<count each ats);(4*til 100;1b;enlist 231)];
c: count each group (raze -1_/:ats where 0<count each ats) div 29;
.t.ok["... and over the bars every part of the move is seen about as often (8 parts, 37 times)";(8=count c)&6>(max c)-min c];

/ ---- one unit at a time: where it leaves, against the exact chances of its walk (which are those of the brain whose neurons took turns, .brain.stepNeuron) ----
.brain.hebbEnabled: 0b; system "S 9"; w: .syn.flat .syn.init[12;nC]; N: 6000; n: net`n;
s: 3#enlist n#0; s[0;5]: 1; s[1;5]: 7;
a: sum {[w;s;x] (.sync.think[net;w;s;40;0b;40?P]) 5}[w;s] each til N;
T8: {[j] raze 8#/:net[`T] j+8*til n} each til 8; p: ((T8<>n)*net[`bias]*w (til 8)+\:8*til 8*n)%\:1|sum (T8<>n)*net[`bias]*w (til 8)+\:8*til 8*n;
/ one step for the brains of group k: (chances of the states; of having left by each output). What leaves a brain is in the next one before that one steps
walk:{[k;xy] x: xy 0; f: raze p*\:x*k=raze 8#/:net`G; t: raze T8; j: raze (8*n)#/:til 8; i: where t<n; o: where t>n;
  y: @[(8*n)#0f;(7-j i)+8*t i;+;f i]; left: @[(4*nC)#0f;t[o]-n+1;+;f o]; on: where net[`C]>=0;
  (@[y+x*not k=raze 8#/:net`G;(net[`L][on]-1)+8*net[`C] on;+;left on];xy[1]+left)};
e: N*last 40 {[xy] walk[2] walk[1] walk[0] xy}/(@[(8*n)#0f;46;:;1f];(4*nC)#0f);
k: where e>5; z: (a[k]-e k)%sqrt e k;
.t.ok["one unit alone leaves by each output as often as its walk says (chi-square)";(4>((sum z*z)-count k)%sqrt 2*count k)&10<count k];
.brain.hebbEnabled: 1b;
.t.ok["weights that would overflow the sums are refused";10h=type @[{.syn.MAX_STRENGTH:: 0Wi; .sync.lay[net;w;s]};0;{x}]];
.t.done[];
