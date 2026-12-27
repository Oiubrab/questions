/ What latency costs the brain (viewer plan G7; latency_experiment.sh): each speed against lockstep, paired by seed
/ Usage (repo root): q q/programs/analysis/latency_report.q results/latency_TAG < /dev/null
/ Arms are directories WORLD_rowsN_speedS (speed 0: lockstep, the reference of its world and size), each with s<id>/ runs of
/ the Godot world. Everything is measured over the second half of the run. "Same moves" compares with the lockstep run of
/ the same seed over the stretch in which it made the same moves of its life (one a tick): what is left is latency itself.
/ Information: bits between the slice seen and what the cat did (8 ways or nothing), Miller-Madow corrected.

\c 90 250
\l q/modules/analysis/arms.q
if[1<>count .z.x; -2 "usage: q q/programs/analysis/latency_report.q results/latency_TAG"; exit 1]
top: .arm.strip first .z.x
arms: {x where (x like "*_rows*")&x like "*_speed*"} string key hsym `$top
TT: `tick`vision`visible`moves`alignment`caught!"IIBIFB"
MT: `bar`fromTick`appliedTick`dir`dist`brainUs!"IIIFFF"
/ the columns named in t, from a csv with more
cols0:{[t;f] h: `$"," vs first read0 f; (key t)#((" "^t h);enlist ",") 0: f}

/ mutual information in bits of two integer lists, less the bias of a finite sample
info:{[a;b] n: count a; if[n<50; :0n];
  p: {(value count each group x)%sum count each group x};
  h: {neg sum x*2 xlog x};
  k: {count distinct x};
  j: flip (a;b);
  (h[p a]+h[p b]-h p j)-((k[j]+1)-k[a]+k b)%2*n*log 2}

one:{[a;s] d: top,"/",a,"/",s;
  T: cols0[TT;hsym `$d,"/world_ticks.csv"]; M: cols0[MT;hsym `$d,"/moves.csv"]; M: select from M where not null bar;
  R: .j.k raze read0 hsym `$d,"/run.json";
  n: count T; h: n div 2; m: select from M where appliedTick>h;
  minutes: (n-h)%60*R[`settings]`$"tick-rate";
  / the judgement of a move goes out in the tick it is applied; by then the brain has been given all senses up to that tick
  delay: (M[`fromTick] bin m`appliedTick)-M[`bar]?m`bar;
  see: (T`vision) (m`fromTick)-1; did: ?[0<m`dist;`int$(floor 0.5+m`dir) mod 8;8i];
  `arm`id`perMove`still`react`delay`unseen`align`catches`bits`perS`ms`realS`from`to!(`$a;"I"$1_s;(n-h)%count m;avg 0=T[`moves] where T[`tick]>h;
    avg m[`appliedTick]-m`fromTick;avg delay;1-(count distinct m`fromTick)%n-h;avg {x where not null x} T[`alignment] where T[`tick]>h;
    (sum T[`caught] where T[`tick]>h)%minutes;info[see where see>=0;did where see>=0];(count m)%60*minutes;1e-3*med m`brainUs;R[`seconds]%n;first m`bar;last m`bar)}
runs: raze {[a] one[a] each .arm.runs[top,"/",a;"timing.csv"]} each arms
runs: update world:`${first "_" vs string x} each arm, rows:{"I"$4_("_" vs string x) 1} each arm, speed:{"F"$5_last "_" vs string x} each arm from runs

/ the lockstep run of the same seed, over the moves numbered from .. to
sameMoves:{[r] d: top,"/",(string r`world),"_rows",(string r`rows),"_speed0/s",string r`id;
  T: cols0[TT;hsym `$d,"/world_ticks.csv"]; x: T[`alignment] where T[`tick] within r`from`to; avg x where not null x}
runs: update alignSame:sameMoves each runs from runs

boot:{[d] d: d where not null d; if[2>count d; :0n 0n]; b: asc {[d;x] avg d (count d)?count d}[d] each til 4000; (b 100;b 3899)}
-1 "=== Each arm (second half of each run; means over seeds) ===";
arm: select n:count i, ticksPerMove:avg perMove, stoodStill:avg still, seeToMove:avg react, rewardLateBars:avg delay, neverSeen:avg unseen, brainMs:avg ms,
  align:avg align, at7:sum align>=0.7, catchesMin:avg catches, bitsMove:avg bits, movesWorldS:avg perS, bitsWorldS:avg bits*perS, movesRealS:avg (1%realS)%perMove, bitsRealS:avg bits*(1%realS)%perMove by world, rows, speed from runs
show arm;
row:{[k] a: `id xkey select from runs where world=k`world, rows=k`rows, speed=k`speed; b: `id xkey select id, rAlign:align, rCatch:catches from runs where world=k`world, rows=k`rows, speed=0f;
  j: 0!a ij b; dA: j[`align]-j`rAlign; dC: j[`catches]-j`rCatch; dS: j[`align]-j`alignSame; ca: boot dA; cc: boot dC; cs: boot dS;
  k,`n`dAlign`lo`hi`dCatch`cLo`cHi`catchPct`dSameMoves`sLo`sHi!(count j;avg dA;ca 0;ca 1;avg dC;cc 0;cc 1;100*(avg dC)%avg j`rCatch;avg dS;cs 0;cs 1)}
-1 "\n=== Against lockstep, paired by seed (95% bootstrap CI): alignment, catches a minute, and alignment at the same number of moves ===";
show row each 0!select distinct world, rows, speed from runs where speed>0;
exit 0
