/ Re-learning test (.relearn) — REVIVAL_PLAN.md G.4: reading a schedule, and measuring its switches
/ Worlds change one thing about the cat's situation; a schedule flicks between them, and the switch metrics measure how
/ much of its catches comes back after each change, and how soon. The Godot world plays the schedule (godot/game/sim.gd);
/ q/programs/godot/logs.q loads this to write relearn_log.csv and switches.csv.

\l q/modules/analysis/tally.q
\d .relearn

/ The worlds: A normal; L180, L90 the cat's legs turned by 180 or 90 degrees; E180 its eyes turned by 180; FLEE its goal
/ flipped (moving away from the mouse is rewarded, so there fewer catches are better)
WORLDS: `A`L180`L90`E180`FLEE

/ Parse "A:10000,L180:5000,..." into (worlds; block lengths). Signals on malformed specs.
parseSchedule:{[spec]
  kv: ":" vs/: "," vs spec;
  if[any 2<>count each kv; '"relearn schedule: each block must be WORLD:BARS"];
  w: `$kv[;0]; n: "I"$kv[;1];
  if[any not w in WORLDS; '"relearn schedule: unknown world (use ",(", " sv string WORLDS),")"];
  if[any (null n)|n<=0i; '"relearn schedule: block lengths must be positive integers"];
  (w;n)}

/ What one block of a schedule did to the cat (bars s to e of r, 1-based: a row a bar with caught, bitten and blocked; f: ticks a bar); the block before it
/ ran from ps to pe (null for the first block). Catches and bites in 1,000 bars, walls: % of moves that a wall stopped
/   before     catches over the last LEVEL bars of the block before: what the cat could do
/   hit        ... over the first WIN bars of this one
/   settled    ... over its last LEVEL bars, and bites and walls there
/   wonBack    settled as a share of before (1: all its catches came back)
/   half, most bars of this block until, over the last WIN bars, it caught half of `before`, or MOST of it (null: not in this block). WIN is the least it
/              can be: then it never fell below
WIN: 500i
LEVEL: 1000i
MOST: 0.9
blockMetrics:{[f;r;s;e;ps;pe]
  part:{[r;a;b] a: 1|a; b: count[r]&b; r (a-1)+til 0|1+b-a}[r];
  per:{[f;t] k: .tally.of[1] update still:0b, near:0b, away:0b from t; k[`walls]%:f; `catches`bites`walls#k}[f];
  before: $[null ps; 0n; per[part[ps|pe+1-LEVEL;pe]]`catches];
  settled: per part[s|e+1-LEVEL;e];
  own: part[s;e]`caught;
  `before`hit`settled`bites`walls`wonBack`half`most!(before;per[part[s;e&s+WIN-1]]`catches;settled`catches;settled`bites;settled`walls;
    $[0f<before; settled[`catches]%before; 0n];`int$.tally.back[WIN;0.5*before;own];`int$.tally.back[WIN;MOST*before;own])}

/ One row per block (row 0 = the first block: learning from scratch) for schedule (w;n)
switchTable:{[f;r;sched]
  w: sched 0; n: sched 1; ends: sums n; starts: 1i+ends-n;
  {[f;r;w;starts;ends;k]
    m: blockMetrics[f;r;starts k;ends k;$[k=0; 0Ni; starts k-1];$[k=0; 0Ni; ends k-1]];
    (`switch`bar`fromWorld`toWorld!(k;starts k;$[k=0; `; w k-1];w k)),m}[f;r;w;starts;ends] each til count w}

\d .
