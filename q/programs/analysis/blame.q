/ Who gets the blame for a bite (pain plan A.2)? Of all that a hurt takes away, how much lands on routes that carried the dog's light, when every route used is
/ blamed (all) and when only what was unusual is (unusual)?
/ A recorded life is lived again, move for move, by the same brain (--record-senses, then --senses-from), and at every bite the blame is worked out both ways,
/ and only looked at: the brain goes on learning as it did. "The dog's light" is what the green cones report, and THAT IS NOT ONLY THE DOG'S: walls and mice are up to
/ --colour-vary off their usual colour, so many send back green too (found 2026-12-28, pain plan §10). Read `dog` as "green light", until this program is told what each
/ receptor saw. It is followed forwards through the routes used, from sight to the direction brain, energy left inside from earlier bars too. Only this
/ program knows which colour a dog has; the brain is told nothing.
/ Usage (repo root):  q q/programs/analysis/blame.q OUT.csv --senses-from RUN.tape --pain weaken --pain-blame unusual [the recorded run's brain flags] --output-dir DIR < /dev/null
/                     q q/programs/analysis/blame.q report OUT1.csv OUT2.csv ... < /dev/null       (a file for each cat)
/ OUT.csv, a row for each bite and way to blame: bar; blame (all, unusual); total: uses to blame, each by what its row may learn; and the shares of it, 0 to 1, on routes that carried
/   dog: the dog's light, alone or with other energy;  only: nothing but the dog's light;  eyes: in the sight brains;  traffic: (the same for all) routes in use a bar

if[2>count .z.x; -2 "usage: see the top of q/programs/analysis/blame.q"; exit 1]
if["report"~first .z.x;
  one: {[f] t: ("ISFFFFF";enlist ",") 0: hsym `$f; if[0=count t; :()]; update cat:`$f, half:`first`second bar>4000 from t};
  t: raze one each 1_.z.x; ci: {[x] 1.96*dev[x]%sqrt count x}; pc: {.1*floor 0.5+1000*x};
  c: 0!select bites:count i, total:avg total, dog:sum[dog*total]%sum total, only:sum[only*total]%sum total, eyes:sum[eyes*total]%sum total by cat, half, blame from t;
  -1 "Where the blame for a bite lands (% of it; means over the cats, +/- 95%). dog: routes that carried green light, walls' green too; only: that carried nothing else";
  show select cats:count i, bites:sum bites, total:avg total, dog:pc avg dog, dogCi:pc ci dog, only:pc avg only, onlyCi:pc ci only, eyes:pc avg eyes by half, blame from c;
  w: (`cat`half xkey select cat, half, dogAll:dog, onlyAll:only from c where blame=`all) ij `cat`half xkey select cat, half, dog, only from c where blame=`unusual;
  -1 ""; -1 "unusual against all, cat by cat: how many times the share";
  show select cats:count i, dog:avg dog%dogAll, least:min dog%dogAll, most:max dog%dogAll, only:avg only%onlyAll by half from w;
  exit 0]

OUT: first .z.x            / (the rest are flags, which config.q reads)
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel";"steer");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side";"common");
if[not USUAL_ON&PAIN=`weaken; -2 "blame.q needs --pain weaken --pain-blame unusual, to keep count of what is usual"; exit 1]
PAIN: `today                                         / (the brain itself learns from a bite as it did when it was recorded)
if[0=count .trace.FAST; @[.card.start;::;{}]]        / (the walk through the routes, in Fortran where there is a card)

GREEN: 1                                             / of each receptor's cones, narrow (0-2) and wide (3-5): red, green, blue
green: GREEN=(til SIGHT_LEN) mod 3
entries: {[s] ((8*COLS*SENSE_TOPS s)+8*IN_COLS s)+-1+7} each til EYES                / the state a cone's unit enters in: its cell, way in 7 (.brain.copyInputToTopRow)
kept: dogKept: othKept: `long$()                     / the states that still hold energy at the end of a bar; those where some of it is the dog's, or somebody else's
seen: ()                                             / the last PAIN_REACH bars: (routes; carried the dog's light?; nothing else?)
follow: {[s]
  us: `long$.trace.within0[TRACE_SHAPE;0;SPEED_TOP;.syn.usageIndices hist first boostSlots bNow];
  from: us div 8; to: .trace.leads[TRACE_SHAPE;us]; to: ?[to<0;0N;to];      / (null: it left, or leads nowhere)
  lit: raze {[s;k] entries[k] where green&0<s[`left`right] k}[s] each til EYES;
  roots: distinct[from] except to;
  d: .trace.forward[TRACE_SHAPE;us;lit,dogKept]; o: .trace.forward[TRACE_SHAPE;us;othKept,roots except lit,dogKept];
  seen,: enlist (us;d;d&not o); if[(TIME_STRETCH*PAIN_REACH)<count seen; seen:: 1_seen];
  e: raze prim`br; c: where e>0; two: where e>1; st: distinct ((8*c)+-1+(raze prim`inc0) c),(8*two)+-1+(raze prim`inc1) two;
  dogKept:: st inter (to where d),dogKept; othKept:: st inter (to where o),othKept; }
rows0: ()
measure: {[how]
  PAIN_BLAME:: how; r: blameOf bNow; k: where (r 0)<64*COLS*SPEED_TOP; idx: (r 0) k; c: (r 1) k; if[0=count idx; :()];
  c*: $[DEPTH_ACTIVE; depthER .syn.rowOf[prim`syns;idx]; 1f];
  n: (64*ROWS*COLS)#0i; uses: @[n;raze seen[;0];+;1i] idx; dog: @[n;raze (seen[;0])@'where each seen[;1];+;1i] idx; only: @[n;raze (seen[;0])@'where each seen[;2];+;1i] idx;
  rows0,: enlist (bNow;how;sum c;sum[c*dog%uses]%sum c;sum[c*only%uses]%sum c;(sum c where idx<64*COLS*sum EYES#SENSE_ROWS)%sum c;avg count each seen[;0]);}
bar0: brainBar; brainBar: {[b;s] m: bar0[b;s]; follow s; m}
bitten0: brainOnBitten; brainOnBitten: {[m] if[(m[`bar]=bNow)&not noLearning; measure each `all`unusual]; bitten0 m}
part: {system "l q/programs/cat_mouse/",x,".q"}
system "mkdir -p ",outputDir
part each ("tape_loop";"brain_outputs");
(hsym `$OUT) 0: csv 0: $[count rows0; flip `bar`blame`total`dog`only`eyes`traffic!flip rows0; ([] bar:`int$(); blame:`$(); total:`float$(); dog:`float$(); only:`float$(); eyes:`float$(); traffic:`float$())];
-1 OUT,": ",(string (count rows0) div 2)," bites";
exit 0
