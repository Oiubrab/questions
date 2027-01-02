/ What latency costs the brain (viewer plan G7; latency_experiment.sh): each speed against lockstep, paired by seed
/ Usage (repo root): q q/programs/analysis/latency_report.q results/latency_TAG < /dev/null
/ Arms are directories WORLD_rowsN_speedS (speed 0: lockstep, the reference of its world and size), each with s<id>/ runs of
/ the Godot world. Everything is measured over the second half of the run: what the cat is judged by (q/modules/analysis/tally.q), and how late it was.

\c 90 250
\l q/modules/analysis/arms.q
\l q/modules/analysis/tally.q
if[1<>count .z.x; -2 "usage: q q/programs/analysis/latency_report.q results/latency_TAG"; exit 1]
top: .arm.strip first .z.x
arms: {x where (x like "*_rows*")&x like "*_speed*"} string key hsym `$top
MT: `bar`fromTick`appliedTick`brainUs!"IIIF"
/ the columns named in t, from a csv with more
cols0:{[t;f] h: `$"," vs first read0 f; (key t)#((" "^t h);enlist ",") 0: f}

one:{[a;s] d: top,"/",a,"/",s;
  M: cols0[MT;hsym `$d,"/moves.csv"]; M: select from M where not null bar;
  R: .j.k raze read0 hsym `$d,"/run.json";
  T: .tally.read d; n: count T; h: n div 2; m: select from M where appliedTick>h;
  / the judgement of a move goes out in the tick it is applied; by then the brain has been given all senses up to that tick
  delay: (M[`fromTick] bin m`appliedTick)-M[`bar]?m`bar;
  (`arm`id`perMove`react`delay`unseen`ms`realS!(`$a;"I"$1_s;(n-h)%count m;avg m[`appliedTick]-m`fromTick;avg delay;1-(count distinct m`fromTick)%n-h;
    1e-3*med m`brainUs;R[`seconds]%n)),.tally.of[.arm.stretch[top,"/",a;s];h _ T]}
runs: raze {[a] one[a] each .arm.runs[top,"/",a;"timing.csv"]} each arms
runs: update world:`${first "_" vs string x} each arm, rows:{"I"$4_("_" vs string x) 1} each arm, speed:{"F"$5_last "_" vs string x} each arm from runs

boot:{[d] d: d where not null d; if[2>count d; :0n 0n]; b: asc {[d;x] avg d (count d)?count d}[d] each til 4000; (b 100;b 3899)}
-1 "=== Each arm (second half of each run; means over seeds) ===";
-1 "catches, bites: in 1,000 bars (0.1 s of the world). walls: % of moves that a wall stopped. away: of the moves with a dog near, the % that went away from it. still: % that went nowhere";
-1 "ticksPerMove: ticks of the world for each move of the brain. seeToMove: ticks from seeing to moving. rewardLateBars: how many bars late a lesson comes. neverSeen: share of ticks the brain never saw";
show select n:count i, catches:avg catches, bites:avg bites, walls:avg walls, away:avg away, still:avg still, ticksPerMove:avg perMove, seeToMove:avg react,
  rewardLateBars:avg delay, neverSeen:avg unseen, brainMs:avg ms, movesRealS:avg (1%realS)%perMove by world, rows, speed from runs;
row:{[k] a: `id xkey select from runs where world=k`world, rows=k`rows, speed=k`speed; b: `id xkey select id, rCatch:catches, rBite:bites, rWall:walls from runs where world=k`world, rows=k`rows, speed=0f;
  j: 0!a ij b; d: (j[`catches]-j`rCatch;j[`bites]-j`rBite;j[`walls]-j`rWall); c: boot each d;
  k,`n`catches`lo`hi`catchPct`bites`bLo`bHi`walls`wLo`wHi!(count j;avg d 0;c[0;0];c[0;1];100*(avg d 0)%avg j`rCatch;avg d 1;c[1;0];c[1;1];avg d 2;c[2;0];c[2;1])}
-1 "\n=== Against lockstep, paired by seed: the differences, each with its 95% bootstrap interval ===";
show row each 0!select distinct world, rows, speed from runs where speed>0;
exit 0
