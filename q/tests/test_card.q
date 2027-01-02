/ Brains on the graphics card (.card, q/card/card.cuf; brain-sizes plan S.2) against the reference in q (.sync): the same brain, bit for bit
/ Run from the repo root: q q/tests/test_card.q. Without a card or without nvfortran there is nothing to test, and it says so

\l q/load.q
\l q/tests/harness.q
-1 "test_card";
why: @[{.card.start[]; .card.drop .card.put[.sync.shape[2;enlist 0 1 2 0;enlist `int$();();0];128#1i;enlist 0]; ""};0;{x}];
if[count why; -1 "  SKIPPED: ",why; .t.done[]];

P: .sync.P; .brain.HEBB: 51i;
/ the same steps on both sides from the same brain; what differs (empty: nothing)
both:{[g;w;s;gs;steps;luck;came]
  .sync.lay[g;w;s]; a: .sync.move[g;gs;steps;luck;0b;came]; n: g`n;
  b: .card.put[g;w;til count g`groups]; .card.lay[b;s@\:cs: asc raze g`groups]; c: .card.move[b;gs;steps;luck;0b;came];
  / and once more, from where they are: the card must be ready for the next move
  a2: .sync.move[g;gs;steps;reverse luck;0b;came]; c2: .card.move[b;gs;steps;reverse luck;0b;came];
  r: `weights`energy`first`second`routes`gone`lost`again where not ((.sync.W raze (64*cs)+\:til 64)~.card.weights b;.sync.E[cs]~`long$.card.state[b] 0;.sync.A[cs]~`long$.card.state[b] 1;.sync.B[cs]~`long$.card.state[b] 2;
    (asc distinct a 0)~asc `long$c 0;(a 1)~c 1;(asc a 2)~asc c 2;((asc distinct a2 0)~asc `long$c2 0)&((a2 1)~c2 1)&(count a2 2)=count c2 2);
  .card.drop b; r}

/ ---- one sheet, with an output below every column, of many shapes, from nearly empty to nearly full ----
sheet:{[nR;nC;fill;steps;seed] system "S ",string seed; g: .sync.shape[nC;enlist (0;nR;nC;0);enlist `int$til nC;();0]; n: nR*nC;
  br: (n?1f)<fill; br+: br&(n?1f)<fill; both[g;`int$25+(64*n)?$[seed mod 2;976;2000000];(br;(br>0)*1+n?8;(br=2)*n?9);enlist 0;steps;steps?P;()]}
r: sheet .' flip (1 1 9 3 5 5 5 16 100 100 100 17;1 9 1 3 44 44 44 16 108 108 108 1000;0.9 0.7 0.7 1 0.02 0.5 0.99 0.3 0.002 0.3 0.98 0.05;5 20 20 40 15 15 60 200 232 60 40 30;1 2 3 4 5 6 7 8 9 10 11 12);
.t.eq["12 sheets, 1 x 1 to 108 x 100, 2% to 99% full: what differs between the card and q";raze r;`$()];

/ ---- a network of brains, all of it there; and only its central brain there, the others here ----
nC: 14; blocks: (0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0); outs: (`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14); entry: (`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);
net: .sync.shape[nC;blocks;outs;entry;2];
state:{[full] live: raze {[b] (b[1]*nC)#((b 2)#1b),(nC-b 2)#0b} each blocks; br: live*(12*nC)?full; (br;(br>0)*1+(12*nC)?8;(br=2)*(12*nC)?9)}
nets:{[seed;full] system "S ",string seed; both[net;.syn.flat .syn.init[12;nC];state full;0 1 2;25;25?P;()]};
.t.eq["four brains that feed each other, 16 lives: what differs";raze nets .' (1+til 8) cross 2 3;`$()];
split:{[seed;full] system "S ",string seed; w: .syn.flat .syn.init[12;nC]; s: state full; l: 25?P;
  .sync.lay[net;w;s]; a: .sync.move[net;0 1 2;25;l;0b;()]; whole: (.sync.W;168#.sync.E;168#.sync.A;168#.sync.B);
  .sync.lay[net;w;s]; b: .card.put[net;w;enlist 1]; c: asc net[`groups] 1; .card.lay[b;s@\:c];
  up: .sync.move[net;enlist 0;25;l;0b;()]; mid: .card.move[b;enlist 1;25;l;0b;up 1]; down: .sync.move[net;enlist 2;25;l;0b;mid 1];
  pick: {[c;x;y] @[x;c;:;`long$y]}[c]; st: .card.state b; cw: raze (64*c)+\:til 64;
  r: ((@[.sync.W;cw;:;.card.weights b];pick[168#.sync.E;st 0];pick[168#.sync.A;st 1];pick[168#.sync.B;st 2])~whole;
    (asc distinct a 0)~asc distinct (up 0),(`long$mid 0),down 0; ((count a 2)=sum count each (up 2;mid 2;down 2))&(asc raze a 1)~asc raze raze (up 1;mid 1;down 1));
  .card.drop b; r}
r: split .' (11+til 8) cross 2 3;
.t.ok["the central brain there and the others here is the same as all in one place (weights and energy)";all r[;0]];
.t.ok["... routes used";all r[;1]]; .t.ok["... units let go and lost";all r[;2]];

/ ---- learning ----
.brain.hebbEnabled: 0b; .t.eq["without learning: what differs";nets[31;3];`$()]; .brain.hebbEnabled: 1b;
.t.eq["at the cap: what differs";both[net;(64*12*nC)#.syn.MAX_STRENGTH-60i;state 3;0 1 2;25;25?P;()];`$()];
here: asc raze net`groups; hr: raze (64*here)+\:til 64;      / the cells of the four brains, without the padding, and their routes
w: `int$25+(64*12*nC)?1999976; b: .card.put[net;w;0 1 2]; i: neg[3000]?hr; f: exp (3000?4f)-2;
.card.amend[b;i;f;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];
.t.ok["a lesson: 3,000 routes times their factors, rounded, between floor and cap, as q does it";(.card.weights b)~@[w;i;:;.syn.MIN_STRENGTH|.syn.MAX_STRENGTH&`int$w[i]*f] hr];
.card.amend[b;`int$();`float$();100i;2000000i]; .t.ok["a lesson for nobody changes nothing";(.card.weights b)~@[w;i;:;.syn.MIN_STRENGTH|.syn.MAX_STRENGTH&`int$w[i]*f] hr];
w1: .card.weights b; f: 3000?1f; g: (1f-f)*.syn.newborn 3000; .card.blend[b;i;f;g;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]; at: hr?i;
.t.ok["scrambling: 3,000 routes drawn part of the way back to fresh strengths, as q does it";(.card.weights b)~@[w1;at;:;.syn.blended[w1 at;f;g;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]]];
/ halves: rounded up, on both sides
.card.drop b; b: .card.put[net;(count w)#1 3 5 7i;0 1 2]; .card.amend[b;til 8;8#0.5;0i;100i]; .t.eq["... and halves are rounded alike";8#.card.weights b;`int$0.5*8#1 3 5 7]; .card.drop b;
/ relaxation: a route's share of luck is the same wherever it lives
relaxTest:{[gs] b: .card.put[net;w;gs]; c: raze (64*asc raze net[`groups] gs)+\:til 64; .card.relax[b;12345;0.99;0.0075]; r: (.card.weights b)~.sync.relaxed[w c;.sync.grain[net`n] c;12345;0.99;0.0075]; .card.drop b; r};
.t.ok["relaxation is q's, bit for bit: four brains there, and the central one alone";all relaxTest each (0 1 2;enlist 1)];
/ ... with a bend, on weights of every size
wide: `int$100|2 xexp (count w)?21f; bentTest:{[p;gs] .sync.BENT: .sync.bent[p;10000f]; b: .card.put[net;wide;gs]; c: raze (64*asc raze net[`groups] gs)+\:til 64; .card.relax[b;4711;0.96;0.03];
  r: (.card.weights b)~.sync.relaxed[wide c;.sync.grain[net`n] c;4711;0.96;0.03]; .card.drop b; .sync.BENT: `long$(); r};
.t.ok["a bent relaxation is q's too, bit for bit (bends 0.25 to 3)";all raze {bentTest[x] each (0 1 2;enlist 1)} each 0.25 0.5 1 3];
fd: .sync.relaxed[1000000#1000000i;.sync.grain[100000] til 1000000;777;0.99;0.0075]; .t.ok["... and takes what it should: the mean, and the range";(all fd within 990000 997500)&20>abs 993750-avg fd];
/ many brains, put and dropped
.t.ok["brains come and go (40 times)";all {b: .card.put[net;w;0 1 2]; r: w[hr]~.card.weights b; .card.drop b; r} each til 40];
bs: .card.put[net;;0 1 2] each (w;reverse w); .card.lay[;state[2]@\:here] each bs; .card.move[bs 0;0 1 2;5;5?P;0b;()]; .t.ok["two brains don't touch each other";(reverse[w] hr)~.card.weights bs 1]; .card.drop each bs;
.t.ok["two outputs into one cell are refused";(@[{.card.put[.sync.shape[nC;blocks;outs;(`int$2 4 6 8;`int$2 5 7 9;`int$3+til 8);2];x;0 1 2]};w;{x}]) like "card: two outputs*"];
.t.done[];
