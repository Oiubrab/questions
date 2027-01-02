/ The report of the two fundamental experiments (researchNotes/FUNDAMENTAL_EXPERIMENTS.md), over all arms of one experiment
/ Usage (repo root): q q/programs/analysis/fundamental_report.q results/fe_TAG [strategies] [-s N] < /dev/null    (fundamental.sh runs it)
/ Reads plan.txt and <arm>/<run>/s<id>/ as scripts/experiments/fundamental.sh leaves them. The first arm is the reference.
/ Also writes levels.csv, climb.csv, changes.csv, bodies.csv (one row a cat) beside the runs.
/ A cat is judged by its catches, its bites, how often it moves away from a dog that is near and how often it pushes a wall (q/modules/analysis/tally.q), and after
/ a change by how much of its catches comes back and how soon. `strategies` adds how varied, settled and planned its moves are: they explain, they don't judge.

\l q/modules/analysis/arms.q
\l q/modules/analysis/strategy.q
\l q/modules/analysis/tally.q
\c 200 250
system "S 42"                 / the bootstrap and the shuffles are reproducible
if[0=count .z.x; -2 "usage: q q/programs/analysis/fundamental_report.q results/fe_TAG"; exit 1]
D: .arm.strip first .z.x
STRATEGIES: any .z.x~\:"strategies"
NEAR: 0.9                     / a cat has adapted when it catches this share of what cats raised there do
HALF_BACK: 0.5                / ... and with other legs it has come back half way when it catches this share of what it did before
BOOT: 2000                    / bootstrap samples
SAT_EDGES: 0.5 2 5 10f        / the satiety the reward brain tells apart (.brain.SAT_EDGES)

plan: (!). flip {(`$first x;1_x)} each " " vs/: read0 hsym `$D,"/plan.txt"
LEVELS: plan`levels
CHANGES: {`name`from`to!3#":" vs x} each plan`changes
BODIES: {`name`to!2#":" vs x} each $[`bodies in key plan; (plan`bodies) except enlist ""; ()]      / (experiments before 2026-12-26 have none)
HALF: "J"$first plan`half; BACK: "J"$first plan`back; STEP: "J"$first plan`step
WIN: "J"$first plan`after     / bars over which "just after" is measured ...
SET: "J"$first plan`settled   / ... and "settled"; also a stretch of life, over which habits are counted
SCRIPTS: "script_",/:plan`scripts
ARMS: plan`arms
base:{first "w" vs x}         / a world's walls, mice and dogs, whichever its layout

/ ---- one run, a row a bar ----
TT: .tally.TYPES,`vision`satiety`dogVision`touch!"IFI*"
MT: `appliedTick`dir`dist!"IFF"
cols0:{[tt;f] h: `$"," vs first read0 f; (tt h;enlist ",") 0: f}
oneRun:{[d]
  t: cols0[TT;hsym `$d,"/world_ticks.csv"];
  / a heading between two directions counts as the nearer one
  m: select dir:last `int$(floor 0.5+dir) mod 8 by tick:appliedTick from cols0[MT;hsym `$d,"/moves.csv"] where dist>0;
  j: .tally.judge[.tally.field d;t]; t: update still:j`still, near:j`near, away:j`away from t;
  t: update did:8^dir from t lj m;
  / what it felt at the start of a tick: the whiskers, and the way it was stopped last time (9: it wasn't)
  t: update felt:touch?touch, stopped:9^prev ?[blocked;did;0N], fed:SAT_EDGES bin 0f^prev satiety from t;
  / one number for all it sensed (only whether two are the same counts, so what the whiskers felt is the row that felt it first)
  t: update sensed:(vision+1)+9*(dogVision+1)+9*stopped+10*(fed+1)+5*felt from t;
  f: .arm.stretch[first s;last s: {(("/" sv -1_x);last x)} "/" vs d];
  / a bar is `stretch` ticks: what happened in any of them, and the last move
  $[f=1; select see:vision+1, did, sensed, caught, bitten, blocked, still, near, away from t;
    0!select see:1+last vision, last did, last sensed, sum caught, sum bitten, avg blocked, avg still, sum near, sum away by bar:(tick-1) div f from t]}
ids:{[arm;run] asc "J"$1_/:.arm.runs[D,"/",arm,"/",run;"summary.csv"]}
/ every run of an arm: id -> bars
load1:{[arm;run] i: ids[arm;run]; i!{[arm;run;i] oneRun D,"/",arm,"/",run,"/s",string i}[arm;run] peach i}

/ ---- measures over bars a (first) to b (last) ----
cut0:{[t;a;b] (0|a-1) _ (b&count t)#t}
per:{[t;c] 1000f*sum[t c]%count t}            / so many in 1,000 bars
of:{[t] .tally.of[1;t]}                       / catches and bites in 1,000 bars, walls, away and still in % of the moves
stretches:{[n] SET*til n div SET}
hab:{[t] .strat.habits[t`see;t`did]}
planOf:{[t] k: (til count t) div SET; .strat.plan[1_t[`sensed]+k*1000000;-1_t`did;1_t`did]}
strategy:{[t]
  h: hab each {[t;a] SET#a _ t}[t] each stretches count t;
  `plan`varied`settledBy!(planOf t; avg {[t;a] .strat.variety SET#a _ t[`did]}[t] each stretches count t; $[2>count h; 0n; avg .strat.far'[-1_h;1_h]])}
/ how far apart the habits of different cats are, on average over pairs of them
apart:{[hs] n: count hs; avg raze {[hs;n;i] .strat.far[hs i] each hs (i+1)_til n}[hs;n] each til n-1}

/ ---- statistics ----
ci:{[x] x: x where not null x; $[2>count x; 2#0n; [m: asc avg each x (BOOT;count x)#(BOOT*count x)?count x; m "j"$0.025 0.975*BOOT-1]]}
fmt:{[d;x] $[null x; enlist "-"; d=0; string "j"$x; trim .Q.fmt[d+12;d;x]]}
withCi:{[d;x] if[all null x; :enlist "-"]; c: ci x; fmt[d;avg x where not null x]," [",fmt[d;c 0],", ",fmt[d;c 1],"]"}
table:{[head;rows] w: max each (count'') flip enlist[head],rows; line:{[w;r] "| ",(" | " sv w$'r)," |"}[w]; -1 line head; -1 "|",("|" sv (2+w)#\:"-"),"|"; -1 line each rows; -1 ""}

/ ---- the scripted cats: what can be caught in each world ----
script: SCRIPTS!{[s] LEVELS!{[s;l] $[count i: ids[s;l]; avg of each value load1[s;l]; .tally.NAMES!5#0n]}[s] each LEVELS} each SCRIPTS

/ ---- 1. rising complexity ----
R: ARMS!{[a] w: distinct LEVELS,CHANGES[;`to]; w!load1[a] each w} each ARMS      / the cats raised in each world
old:{[t] cut0[t;1+(count t)-HALF;count t]}     / the second half of a life
lev: raze {[a] raze {[a;l] r: R[a;l]; {[a;l;i;t] o: old t; (`arm`level`id!(`$a;`$l;i)),of[o],
    strategy o}[a;l]'[key r;value r]}[a] each LEVELS} each ARMS
cats: count distinct raze {[a] raze ids[a] each LEVELS,({x`name} each CHANGES),({x`name} each BODIES),enlist "climb"} each ARMS
if[count lev; (hsym `$D,"/levels.csv") 0: csv 0: lev];      / a stage that wasn't run (STAGES) has no section
-1 "# The two fundamental experiments: ",D,"\n";
-1 "Arms: ",(", " sv ARMS)," (the first is the reference). A bar is 0.1 s. ",(string cats)," cats an arm; 95% bootstrap intervals in brackets.\n";
if[count lev;
  -1 "## 1. Rising complexity: cats raised at each level, second half of a life of ",(string (2*HALF)+BACK)," bars\n";
  -1 "catches, bites: in 1,000 bars. into walls: % of moves that a wall stopped. away from dog: of the moves with a dog within ",(string "j"$.tally.NEAR_DOG)," units, the % that took the cat further from it (by chance about 50).";
  -1 "still: % of moves that went nowhere. bNmNdN: blocks of wall, mice, dogs. random, reactive, planner: scripted cats in the same worlds.\n";
  ];
sel:{[a;l;c] exec c from ?[lev;((=;`arm;enlist `$a);(=;`level;enlist `$l));0b;(enlist `c)!enlist c]}
if[count lev;
  table[("level";"arm";"catches";"bites";"away from dog";"into walls";"still");
    raze {[l] ({[l;s] (l;7_s),fmt'[1 1 0 1 1;script[s;l] `catches`bites`away`walls`still]}[l] each SCRIPTS),
      {[l;a] (l;a;withCi[1;sel[a;l;`catches]];withCi[1;sel[a;l;`bites]];withCi[0;sel[a;l;`away]];withCi[1;sel[a;l;`walls]];fmt[1;avg sel[a;l;`still]])}[l] each ARMS} each LEVELS];
  ];
if[STRATEGIES&0<count lev;
  -1 "### Strategies\n";
  -1 "plan: bits its last move tells about its next beyond all it senses (0: none). variety: different runs of 3 moves in ",(string SET)," bars.";
  -1 "drift: how far its habits move from one stretch of ",(string SET)," bars to the next. own ways: how far apart different cats' habits are (0 alike, 1 nothing in common).\n";
  ];
habitsAt:{[a;l] {hab old x} each value R[a;l]}
scriptRow:{[l;s] r: value load1[s;l]; q: strategy each r; (l;7_s;fmt[3;avg q@\:`plan];fmt[0;avg q@\:`varied];fmt[3;avg q@\:`settledBy];fmt[3;apart hab each r])}
if[STRATEGIES&0<count lev;
  table[("level";"arm";"plan (bits)";"variety";"drift";"own ways");
    raze {[l] (scriptRow[l] each SCRIPTS where {[l;s] 0<count ids[s;l]}[l] each SCRIPTS),{[l;a] (l;a;withCi[3;sel[a;l;`plan]];fmt[0;avg sel[a;l;`varied]];fmt[3;avg sel[a;l;`settledBy]];fmt[3;apart habitsAt[a;l]])}[l] each ARMS} each LEVELS];
  ];

/ ---- 1b. the climb ----
C: ARMS!{[a] load1[a;"climb"]} each ARMS
clm: raze {[a] raze {[a;i;t] raze {[a;i;t;k] l: LEVELS k; b: cut0[t;1+k*STEP;(k+1)*STEP]; new: R[a;l;i];
    enlist `arm`level`id`climber`newborn`raised!(`$a;`$l;i),per[;`caught] each (b;cut0[new;1;STEP];old new)}[a;i;t] each til count LEVELS}[a]'[key C a;value C a]} each ARMS
if[count clm;
  (hsym `$D,"/climb.csv") 0: csv 0: clm;
  -1 "## 1b. One cat climbs all the levels, ",(string STEP)," bars each (catches in 1,000 bars)\n";
  -1 "newborn: a new cat's first ",(string STEP)," bars there. head start: climber less newborn, same worlds. raised: a cat that has lived there all its life.\n";
  g:{[a;l;c] exec c from ?[clm;((=;`arm;enlist `$a);(=;`level;enlist `$l));0b;(enlist `c)!enlist c]};
  table[("level";"arm";"climber";"newborn";"head start";"raised");
    raze {[l] {[l;a] (l;a;fmt[1;avg g[a;l;`climber]];fmt[1;avg g[a;l;`newborn]];withCi[1;g[a;l;`climber]-g[a;l;`newborn]];fmt[1;avg g[a;l;`raised]])}[l] each ARMS} each LEVELS]];

/ ---- 2. changing conditions ----
/ bars from the change until, over WIN bars, it catches NEAR of what cats raised there do (null: not in this half)
adapted: .tally.back[WIN]
PHASES: `before`hit`newborn`settled`raised`back
chg: raze {[a] raze {[a;c] r: load1[a;c`name]; same: R[a;c`from]; there: R[a;c`to]; if[0=count r; :()];
    goal: NEAR*avg {per[cut0[x;1+HALF-SET;HALF];`caught]} each value there;
    raze {[a;c;same;there;goal;i;t] half2: cut0[t;1+HALF;2*HALF]; before: hab cut0[t;1+HALF-SET;HALF]; after: hab cut0[t;1+(2*HALF)-SET;2*HALF];
      / every measure in every phase: catchesbefore, catcheshit ... stillback
      ph: of each (cut0[t;1+HALF-SET;HALF];cut0[t;1+HALF;HALF+WIN];cut0[there i;1;WIN];cut0[t;1+(2*HALF)-SET;2*HALF];cut0[there i;1+HALF-SET;HALF];cut0[t;1+2*HALF;(2*HALF)+WIN]);
      enlist (`arm`change`id!(`$a;`$c`name;i)),((raze {`$(string x),/:string PHASES} each .tally.NAMES)!raze {[ph;m] ph[;m]}[ph] each .tally.NAMES),
        `took`newTook`moved`driftSame!(adapted[goal;half2`caught];adapted[goal;cut0[there i;1;HALF]`caught];
        .strat.far[before;after];.strat.far[hab cut0[same i;1+HALF-SET;HALF];hab cut0[same i;1+(2*HALF)-SET;2*HALF]])}[a;c;same;there;goal]'[key r;value r]}[a] each CHANGES} each ARMS
h:{[a;c;f] exec c from ?[chg;((=;`arm;enlist `$a);(=;`change;enlist `$c));0b;(enlist `c)!enlist f]}
took:{[x] fmt[0;`float$med x where not null x]," (",(string sum null x)," never)"}
if[count chg;
  (hsym `$D,"/changes.csv") 0: csv 0: chg;
  -1 "## 2. The conditions change after ",(string HALF)," bars, and change back after ",(string HALF)," more\n";
  -1 "before: its last ",(string SET)," bars in the first world. just after: its first ",(string WIN)," bars in the second; newborn: a new cat's first ",(string WIN)," there.";
  -1 "settled: its last ",(string SET)," in the second; raised: cats raised there, at the age of ",(string HALF),". back: its first ",(string WIN)," when the first world returns.";
  -1 "adapts in: median bars until it catches ",(string NEAR)," of what raised cats do, and how many never did in this half; newborn adapts in: the same for a new cat. Units as in section 1.\n";
  table[("change";"what";"arm";"before";"just after";"newborn";"settled";"raised";"settled less raised";"back";"adapts in";"newborn adapts in");
    raze {[c] raze {[c;m] {[c;m;a] g: {[a;c;m;p] h[a;c;`$m,string p]}[a;c;string m]; d: $[m=`away;0;1];
      (c;(.tally.NAMES!("catches";"bites";"into walls";"away from dog";"still")) m;a),(fmt[d] each avg each g each `before`hit`newborn`settled`raised),(withCi[d;g[`settled]-g`raised];fmt[d;avg g`back]),
      $[m=`catches;(took h[a;c;`took];took h[a;c;`newTook]);("";"")]}[c;m] each ARMS}[c`name] each $[any (c`from`to) like \:"*d[1-9]*"; `catches`bites`away`walls; `catches`walls]} each CHANGES]];
if[STRATEGIES&0<count chg;
  -1 "habits moved: from before the change to settled after it; drift: the same for a cat whose world stayed.\n";
  table[("change";"arm";"habits moved";"drift";"moved less drift");
    raze {[c] {[c;a] g: h[a;c]; (c;a;fmt[3;avg g`moved];fmt[3;avg g`driftSame];withCi[3;g[`moved]-g`driftSame])}[c`name] each ARMS} each CHANGES]];

/ ---- 2b. its own body changes: what it knew is wrong now. Relearning is judged here, not by catches in a world that stays ----
bod: raze {[a] raze {[a;c] r: load1[a;c`name]; born: load1[a;"born_",c`to];
    raze {[a;c;born;i;t] p: {[t;a;b] per[cut0[t;a;b];`caught]}; s: 1+HALF-SET; new: born i; before: p[t;s;HALF]; turned: cut0[t;1+HALF;2*HALF]`caught;
      enlist `arm`body`id`before`hit`settled`born`back`halfBack`mostBack!(`$a;`$c`name;i;
        before;p[t;1+HALF;HALF+WIN];p[t;HALF+s;2*HALF];$[count new;p[new;s;HALF];0n];p[t;1+2*HALF;(2*HALF)+WIN];
        adapted[HALF_BACK*before;turned];adapted[NEAR*before;turned])}[a;c;born]'[key r;value r]}[a] each BODIES} each ARMS
if[count bod;
  (hsym `$D,"/bodies.csv") 0: csv 0: bod;
  -1 "## 2b. Its body changes: after ",(string HALF)," bars its legs are turned, after ",(string HALF)," more turned back (catches in 1,000 bars)\n";
  -1 "won back: catches once settled with the new legs, as a share of those before (1: it relearned completely, 0: not at all). born so: cats that never had other legs.";
  -1 "half back in, ",(string NEAR)," back in: median bars until it caught that share of what it did before, over ",(string WIN)," bars (",(string WIN),": it never fell below), and how many never did. Windows as in section 2.\n";
  bo:{[a;c;f] exec c from ?[bod;((=;`arm;enlist `$a);(=;`body;enlist `$c));0b;(enlist `c)!enlist f]};
  table[("body";"arm";"before";"just after";"settled";"won back";"half back in";(string NEAR)," back in";"born so";"own legs back");
    raze {[c] {[c;a] g: bo[a;c]; (c;a),(fmt[1] each avg each g each `before`hit`settled),(withCi[2;g[`settled]%g`before];took g`halfBack;took g`mostBack),fmt[1] each avg each g each `born`back}[c`name] each ARMS} each BODIES]];

/ ---- arms against the reference, cat by cat ----
if[1<count ARMS;
  -1 "## 3. Each arm less ",(first ARMS),", the same cat in the same worlds\n";
  dif:{[t;k;c;a;v] x: exec id!c from ?[t;((=;`arm;enlist `$a);(=;k;enlist v));0b;`id`c!`id,c]; y: exec id!c from ?[t;((=;`arm;enlist `$first ARMS);(=;k;enlist v));0b;`id`c!`id,c]; i: key[x] inter key y; x[i]-y i};
  if[count lev; table[("level";"arm";"catches";"bites";"away from dog";"into walls");
    raze {[l] {[l;a] (l;a),{[l;a;d;c] withCi[d;dif[lev;`level;c;a;`$l]]}[l;a]'[1 1 0 1;`catches`bites`away`walls]}[l] each 1_ARMS} each LEVELS]];
  if[count chg; table[("change";"arm";"catches just after";"catches settled";"bites settled";"away from dog settled";"into walls settled";"catches back");
    raze {[c] {[c;a] (c;a),{[c;a;d;f] withCi[d;dif[chg;`change;f;a;`$c]]}[c;a]'[1 1 1 0 1 1;`catcheshit`catchessettled`bitessettled`awaysettled`wallssettled`catchesback]}[c`name] each 1_ARMS} each CHANGES]];
  if[count bod; table[("body";"arm";"catches just after";"catches settled";"own legs back");
    raze {[c] {[c;a] (c;a),{[c;a;d;f] withCi[d;dif[bod;`body;f;a;`$c]]}[c;a]'[1 1 1;`hit`settled`back]}[c`name] each 1_ARMS} each BODIES]];
  if[STRATEGIES&0<count lev; table[("level";"arm";"plan (bits)";"variety";"drift");
    raze {[l] {[l;a] (l;a),{[l;a;d;c] withCi[d;dif[lev;`level;c;a;`$l]]}[l;a]'[3 0 3;`plan`varied`settledBy]}[l] each 1_ARMS} each LEVELS]]];
/ ---- 4. does activity live in the brain: what it still holds when its senses go silent ----
DARK_AT: 1 2 5 10             / moves into the dark
darkOne:{[lit;d] f: hsym `$d,"/brain_log.csv"; h: `$"," vs first read0 f; e: first value flip ((" J" h=`brainEnergy;enlist ",") 0: f); (avg e -20+lit+til 20),e lit+DARK_AT-1}
drk: raze {[a] raze {[a;l] d: D,"/dark/",a,"/",l; {[a;l;d;s] `arm`level`v!(a;l;darkOne["J"$first plan`lit;d,"/",s])}[a;l;d] each .arm.runs[d;"brain_log.csv"]}[a] each LEVELS} each ARMS
if[count drk;
  -1 "## 4. Activity in the brain: units of energy inside, with its senses and after they go silent (learning stopped, reward brain not heard)\n";
  table[("level";"arm";"with senses"),("after ",/:string DARK_AT),enlist "share left after ",string last DARK_AT;
    raze {[l] {[l;a] v: flip exec v from drk where arm like a, level like l; (l;a),(fmt[1] each avg each v),enlist fmt[2;avg[last v]%avg first v]}[l] each ARMS where {[l;a] any (drk[`arm] like a)&drk[`level] like l}[l] each ARMS} each LEVELS]];
exit 0
