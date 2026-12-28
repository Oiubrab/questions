/ A finished Godot run's logs in the formats the analysis programs read (viewer plan G2.6)
/ Usage (repo root): q q/programs/godot/logs.q RUN_DIR < /dev/null      (the game runs it itself at the end: --logs)
/ Reads what the game wrote (run.json, world_ticks.csv, moves.csv) and what the brain wrote, if one played
/ (brain_log.csv, brain_summary.csv), and writes:
/   simulation_log.csv   one row a tick ("bar" is the tick): the world at the end of it, and the brain's numbers for the
/                        move made in it (none: no move arrived)
/   summary.csv, epoch_summary.csv
/   world_log.csv        with walls, blink, several mice, an evasive mouse, a dog or a scripted cat
/   relearn_log.csv, switches.csv   with a re-learning schedule; in reference bars (1/brain-rate s, 0.1 s), whatever the
/                        tick rate, so that their windows and times mean what they always have
/   timing.csv           one row: how fast the animal thought (plan §4.1)
/ Windows and epochs that were counted in bars span the same time: they are `stretch` times as many ticks.

\l q/modules/analysis/relearn.q
if[1<>count .z.x; -2 "usage: q q/programs/godot/logs.q RUN_DIR"; exit 1]
dir: $["/"=last d: first .z.x; d; d,"/"]
file:{[f] hsym `$dir,f}
has:{[f] (`$f) in key hsym `$dir}
saveCsv:{[f;t] file[f] 0: csv 0: t}
/ read the named columns of a CSV (types: name -> type), whatever order they are in
load0:{[f;types] h: `$"," vs first read0 file f; (types h;enlist ",") 0: file f}

run: .j.k raze read0 file "run.json"
S: run`settings
opt:{[k] S`$k}
F: `int$run`stretch

T: load0["world_ticks.csv";`tick`mouseX`mouseY`catX`catY`vision`visible`sinceSeen`driver`moves`dist`alignment`blocked`caught`bitten`satiety`goal`world!"IFFFFIBISIFFBBBFIS"]
M: load0["moves.csv";`bar`fromTick`appliedTick`driver`dir`dist`alignment`caught`roundTripUs`brainUs`cosine!"IIISFFFBFFF"]
if[0=count T; -2 "no ticks in ",dir; exit 1]
n: count T
brained: has "brain_log.csv"

/ ---- simulation_log.csv ----
/ the brain's row for the last of its moves made in each tick
BL: $[brained; load0["brain_log.csv";`bar`brainEnergy`outEnergy`outAction`pressure!"IIIIF"];
  ([] bar:`int$(); brainEnergy:`int$(); outEnergy:`int$(); outAction:`int$(); pressure:`float$())]
byTick: select last bar by tick:appliedTick from M where not null bar
J: (T lj byTick) lj `bar xkey BL
simLog: select bar:tick, mouseX:`int$mouseX, mouseY:`int$mouseY, catX:`int$catX, catY:`int$catY, visionSlice:vision,
  brainEnergy:0i^brainEnergy, outEnergy:0i^outEnergy, outAction:0i^outAction, moveDist:dist, alignment,
  catches:`int$sums `int$caught, pressure:0f^pressure, overflow:0i from J
saveCsv["simulation_log.csv";simLog];

/ ---- epoch_summary.csv ----
EPOCH: 2000i*F
/ a move is towards the mouse, away from it or across, by the same margin as in the brain's own count
side: select ep:(appliedTick-1i) div EPOCH, s:(cosine>0.01)-cosine<-0.01 from M where dist>0i, not null cosine
per:{[k;s] 0i^(exec count i by ep from side where s=k) s}
eps: `int$til 1+(n-1) div EPOCH
eT: update ep:(tick-1i) div EPOCH from T
epochSummary: ([] epoch:1i+eps; bars:`int$value exec count i by ep from eT; catches:`int$value exec sum caught by ep from eT;
  towards:`int$per[1i;eps]; away:`int$per[-1i;eps]; perp:`int$per[0i;eps]; meanAlignment:`float$value exec avg alignment by ep from eT)
saveCsv["epoch_summary.csv";epochSummary];

/ ---- summary.csv ----
/ acquisition: the first tick, after a full window (500 bars' time), with a mean alignment above 0.6 over the window
W: 500*F
al: T`alignment
roll: (W msum 0f^al)%W msum `float$not null al
acq: first where (roll>0.6)&(1+til n)>=W
policy: `$$["keys"~opt "controller"; "person"; opt "controller"]
relearn: 0<count opt "relearn"
/ blink and the schedule are in seconds in the game; here in bars, as on the command line
R: opt "brain-rate"
inBars:{[x] string `long$R*"F"$x}
blinkBars: $[count b: opt "blink"; ":" sv inBars each ":" vs b; ""]
relearnBars: $[relearn; "," sv {p: ":" vs x; p[0],":",inBars p 1} each "," vs opt "relearn"; ""]
moved: 0i<T`dist
conditionBars: $[count opt "conditions"; "," sv {p: ":" vs x; p[0],":",inBars p 1} each "," vs opt "conditions"; ""]
worldSummary: `seed`bars`catches`totalMoves`towards`away`perp`meanPressure`meanAlignment`acquisitionTime`relearnSchedule`wrapWorld`world`blink`policy`seeThrough`visibleFrac`alignVisible`alignHidden`blockedFrac`catchTimeMed`mouseStep`fieldSize`mice`evasive`distractor`dogContacts`layoutEvery!
  (`int$opt "seed"; `int$n; `int$sum T`caught; `int$count side; `int$sum 1i=side`s; `int$sum -1i=side`s; `int$sum 0i=side`s;
  avg simLog`pressure; avg al; $[null acq; 0Ni; `int$1+acq]; `$relearnBars; 1b;
  `$opt "world"; `$blinkBars; policy; opt "see-through"; avg T`visible; avg al where T`visible; avg al where not T`visible;
  avg (T`blocked) where moved; $[any T`caught; `float$med 1_deltas 0,1+where T`caught; 0n];
  opt "mouse-step"; opt "field-size"; `int$opt "mice"; opt "evasive"; opt "distractor"; `int$sum T`bitten; $[0f<x: opt "layout-every-s"; `int$R*x; 0Ni])
/ of the Godot world only: how finely time was cut, and how it ran
/ what someone changed by hand while it ran: "tick:condition|..." (the game's E)
changedAt: $[`changes in key run; {(string `long$x 0),":",x 1} each run`changes; ()]
gameSummary: (`tickRate`stretch`speed`lockstep`mouseMoves`dogs`conditions!(opt "tick-rate";F;opt "speed";opt "lockstep";`$opt "mouse-moves";`int$(opt "dogs")|`int$opt "distractor";`$ssr[conditionBars;",";"|"])),enlist[`changes]!enlist `$"|" sv changedAt
summary: enlist worldSummary,gameSummary
if[(policy in `brain`tape) & has "brain_summary.csv";
  / the brain's half goes in as it stands, column by column
  bs: "," vs/: read0 file "brain_summary.csv";
  summary: enlist (first summary),(`$bs 0)!`$bs 1]
if[not policy in `brain`tape; summary: update noLearning:1b from summary]
saveCsv["summary.csv";summary];

/ ---- world_log.csv ----
if[(not (opt "world")~"none")|(count opt "blink")|(not policy in `brain`person`tape)|(1<opt "mice")|(opt "evasive")|(opt "distractor")|(0<opt "dogs")|(0<count opt "conditions")|0<count changedAt;
  saveCsv["world_log.csv";select bar:tick, visible, sinceSeen, moved:0i<dist, blocked, alignment, caught from T]]

/ ---- relearn_log.csv, switches.csv ----
if[relearn;
  ga: value exec avg goal*alignment by (tick-1) div F from T;            / one value a reference bar
  sched: .relearn.parseSchedule relearnBars;
  ends: sums sched 1;
  saveCsv["relearn_log.csv";([] bar:1i+til count ga; world:(sched 0) (count[ends]-1)&ends binr 1i+til count ga; goalAlignment:ga)];
  / only the blocks the run reached; the last may have been cut short
  k: 1+(count[ends]-1)&ends binr count ga;
  saveCsv["switches.csv";.relearn.switchTable[ga;(k#sched 0;`int$deltas (count ga)&k#ends)]]]

/ ---- timing.csv: the brain's moves only ----
BM: select from M where not null bar
if[count BM;
  react: BM[`appliedTick]-BM`fromTick;
  q99:{x[iasc x] "j"$0.99*count[x]-1};
  secs: n%opt "tick-rate";
  timing: `ticks`brainMoves`ticksPerMove`movesPerWorldS`reactionTicksMed`reactionTicksP99`reactionTicksMax`roundTripMsMed`roundTripMsP99`roundTripMsMax`brainMsMed`brainMsP99`idleShare`unseenShare!
    (n; count BM; n%count BM; count[BM]%secs; med react; q99 react; max react),(1e-3*(med;q99;max)@\:BM`roundTripUs),(1e-3*(med;q99)@\:BM`brainUs),
    (avg 0i=T`moves; 1f-(count distinct BM`fromTick)%n);
  saveCsv["timing.csv";enlist timing]]
-1 "Logs written in ",dir;
exit 0
