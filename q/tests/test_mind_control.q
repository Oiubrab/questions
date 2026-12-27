/ A person steers the brain's own energy (mind-control plan): the route it takes, where it leaves, and what that teaches
/ Run from the repo root: q q/tests/test_mind_control.q

\l q/tests/harness.q
/ ---- the whole brain, on senses recorded in the open field, with somebody steering: this file runs itself again as that brain ----
if[count .z.x;
  {system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"trace";"kernel";"steer");
  {system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side";"common");
  sen: tapeMsgs where `senses=tapeMsgs@\:`t; bar: 0i;
  one:{[s;d;p] bar+:1i; s[`steer`pace]: (`int$d;p); takeSenses[bar;s]};
  / directions in turn, and paces
  n: 400; ds: n#raze 10#'til 8; ps: n#raze 7#'PACES;
  before: prim`syns; ms: one'[n#sen;ds;ps]; went: 0<ms@\:`dist;
  -1 "@went ",string avg went; -1 "@way ",string all (ds=ms@\:`dir) where went;
  -1 "@pace ",string all (ps=ms@\:`dist) where went;
  -1 "@learned ",string not before~prim`syns;
  / a judged move: away from the mouse, in sight. Nobody marks it when a person chose it
  judge:{[c;w] brainHear `t`v`bar`cos`dot`dist`blocked`sin`wall`mice!(`judged;1i;bar;c;c;20f;w;0f;$[w;0f;0n];enlist 4f)};
  seen: first sen where sen@\:`visible;
  away: {[d] one[seen;d;1f]; w: prim`syns; judge[-1f;0b]; not w~prim`syns};
  -1 "@marked ",string any away each 40#0; -1 "@markedOwn ",string any away each 40#-1;
  one[seen;0;1f]; one[seen;0;1f]; w: prim`syns; judge[1f;1b]; -1 "@wall ",string not w~prim`syns;
  do[5;one[seen;2;1f]]; w: prim`syns; brainHear `t`v`bar!(`ate;1i;bar); -1 "@meal ",string not w~prim`syns;
  t0: .z.p; do[200;one[sen 5;2;1f]]; t1: .z.p; do[200;one[sen 5;-1;1f]]; -1 "@ms ",(string 5e-9*`long$t1-t0)," ",string 5e-9*`long$.z.p-t1;
  exit 0];

\l q/load.q
-1 "test_mind_control";
.kernel.start[];

/ ---- the likeliest route, against a list of every route there is ----
/ a small animal: one sense (2 rows of 5), and a central brain (2 rows of 6) with outputs under columns 1 to 4
nC: 6; blocks: (0 2 5 7;2 2 6 0); outs: (`int$1 3;`int$1+til 4); entry: enlist `int$1 4;
net: .kernel.shape[nC;blocks;outs;entry;1];
/ where a unit at (row;col) goes by direction d: (row;col;way in), an output, or nothing. Crossing into the central brain takes no step of its own
onward:{[r;c;d] b: blocks k: `int$r>=2; nr: r+.dirs.dr d; nc: c+.dirs.dc d;
  $[(nc<0)|(nc>=b 2)|nr<b 0; (); nr<sum b 0 1; (nr;nc;7-d); not nc in outs k; (); k=1; enlist outs[1]?nc; (2;entry[0;outs[0]?nc];6)]}
/ every route from a state in n steps: (chance; the routes used; the output)
walk:{[w;n;r;c;came] if[n=0; :()];
  to: onward[r;c] each til 8; ok: where 0<count each to; p: w[r;c;came;ok]*.dirs.vBias ok; p%:sum p;
  raze {[w;n;r;c;came;d;p;x] me: (8*came+8*c+nC*r)+d; $[1=count x; enlist (p;enlist me;first x);
    {[p;me;z] (p*z 0;me,z 1;z 2)}[p;me] each walk[w;n-not (r<2)&2=x 0;x 0;x 1;x 2]]}[w;n;r;c;came]'[ok;p;to ok]}
/ one unit alone, steered to output g: the routes it used and where it came out, against the best of the list
alone:{[seed;steps] system "S ",string seed; w: .syn.init[4;nC];
  r: first 1?2; c: first 1?blocks[0;2]; came: first 1?8; g: first 1?4;
  z: 4 6#0i; a: .kernel.steered[net;w;(.[z;(r;c);:;1i];.[z;(r;c);:;`int$came+1];z);steps;0;.steer.goals[net;enlist[1]!enlist enlist g]];
  all0: walk[w;steps;r;c;came]; there: all0 where g=all0@\:2;
  $[count there; (1b;(asc distinct first[there idesc there@\:0] 1)~asc `long$a 4;1=a[5;1;g]); (0b;1b;0=sum a[5] 1)]}
r: alone[;5] each 1+til 60;
.t.ok["(most of the units could get there: 60 brains)";30<sum r[;0]];
.t.ok["a steered unit takes the likeliest of all its routes";all r[;1]];
.t.ok["and leaves by the output asked for; one that can't get there leaves by none";all r[;2]];

/ ---- all neurons at once (.sync; brain-sizes plan S.6): the same, in q and on the card ----
net2: .sync.shape[nC;blocks;outs;entry;1]; all1: {all[x]&0<count x};
card: 0=count why: @[{.card.start[]; ""};0;{x}]; if[not card; -1 "  SKIPPED (the card): ",why];
alone2:{[there;seed;steps] system "S ",string seed; w: .syn.init[4;nC]; h: .brain.HEBB;
  r: first 1?2; c: first 1?blocks[0;2]; came: first 1?8; g: first 1?4; z: 24#0; at: c+nC*r;
  .home.start[net2;.syn.flat w;$[there;0 1;`long$()]];
  a: .home.think[(@[z;at;:;1];@[z;at;:;came+1];z);steps;0b;.steer.goals[net;enlist[1]!enlist enlist g]]; if[there; .card.drop .home.b];
  all0: walk[w;steps;r;c;came]; ok: all0 where g=all0@\:2; if[0=count ok; :(0b;1b;0=sum nC _ a 4)];
  took: ok where {x~y}[asc distinct `long$a 3] each asc each distinct each ok@\:1;
  (1b;$[count took; 0.998<(max took@\:0)%max ok@\:0; 0b];1=a[4] g+nC)}
{[there;name] r: alone2[there;;5] each 1+til 60;
  .t.ok["all at once, ",name,": a steered unit takes the likeliest of all its routes (to 0.2%; 60 brains, most of which could)";all[r[;1]]&30<sum r[;0]];
  .t.ok["... and leaves by the output asked for, or by none";all r[;2]]}'[0b,card#1b;("in q";"on the card") til 1+card];

/ crowded brains, steered: q and the card agree, bit for bit, on four brains that feed each other
nC4: 14; blocks4: (0 3 14 7;3 2 8 6;5 4 12 7;9 3 14 0); outs4: (`int$3 6 9 12 2 5 8 11;`int$2+til 4;`int$2+til 8;`int$til 14); entry4: (`int$2 4 6 8;`int$3 5 7 9;`int$3+til 8);
net4: .sync.shape[nC4;blocks4;outs4;entry4;2]; live: asc raze net4`groups; .brain.HEBB: 51i;
crowd:{[seed] w: .syn.flat .syn.init[12;nC4]; br: @[168#0;live;:;count[live]?3]; s: (br;(br>0)*1+168?8;(br=2)*168?9);
  goal: .steer.goals[.kernel.shape[nC4;blocks4;outs4;entry4;2];2 3!(enlist rand 8;3 7)];
  {[w;s;goal;seed;groups] .home.start[net4;w;groups]; system "S ",string seed; r: .home.think[s;25;1b;goal]; r2: .home.think[3#r;25;0b;`long$()]; x: (r;r2;.home.weights[]);
    if[count groups; .card.drop .home.b]; x}[w;s;goal;seed] each (`long$();0 1 2)};
if[card; r: crowd each 1+til 12; .t.ok["crowded brains, steered and then let be: the card's is q's, bit for bit (12 lives)";all {x[0]~x 1} each r];
  .t.ok["(energy left by the outputs asked for)";all {0<sum x[0;0;4]} each r]];

/ ---- the whole brain ----
said: system "env q q/tests/test_mind_control.q --senses-from ",.t.OPEN," --seed 5 --output-dir results/_test_mind/ < /dev/null 2>&1";
if[0=count said where said like "@ms*"; -1 -20 sublist said];
ans: (`$1_'first each " " vs/: s)!(1+count each first each " " vs/: s)_'s: said where said like "@*";
/ (a unit that starts too far from its output for one bar's steps arrives in a later one, or not at all)
.t.ok["energy came out in most steered bars (",(ans`went),")";0.8<"F"$ans`went];
{[k;want;what] .t.eq[what;ans k;enlist want]}'[`way`pace`learned`marked`markedOwn`wall`meal;"1110111";
  ("every steered move goes the way that was asked";"at the pace that was asked";"the routes it used have learned";"nobody marks a move that a person chose";
   "the same move of the brain's own is marked";"a wall still hurts";"and a meal still teaches")];
-1 "  a steered bar and an ordinary one take (ms): ",ans`ms;
.t.done[];
