/ How each arm does in one world (OBSTACLES_PLAN.md W.0-W.3): catches, bites and walls, beside the scripted cats
/ Usage (repo root): q q/programs/analysis/world_report.q results/ARM [results/ARM2 ...] < /dev/null
/ Each ARM holds s<id>/ runs of the Godot world. Arms are compared as given; put the scripted baselines (random, reactive, persist, greedy) beside
/ the brain arms on the same world, so "better than memoryless" can be read off directly.

\c 60 250
\l q/modules/analysis/arms.q
\l q/modules/analysis/tally.q
a: .z.x
if[0=count a; -2 "usage: q q/programs/analysis/world_report.q results/ARM [...]"; exit 1]

/ Typed read of the summary columns this report uses (others are skipped: type " "), always in this order
COLS: `seed`visibleFrac`catchTimeMed`world`blink`policy!"IFFSSS"
readSum:{[f] h: `$"," vs first read0 f; t: ((" "^COLS h);enlist ",") 0: f; (key COLS)#first t}

/ One seed: everything here is in bars, whatever the ticks (F: rows a bar)
seedRow:{[d;s] F: .arm.stretch[d;s]; r: readSum hsym `$d,"/",s,"/summary.csv"; r[`catchTimeMed]%:F; r,.tally.of[F] .tally.read d,"/",s}
arm:{[d] d: .arm.strip d;
  subs: .arm.runs[d;"summary.csv"];
  if[0=count subs; -2 "no runs under ",d; exit 1];
  update arm:`$last "/" vs d from seedRow[d] each subs}

t: raze arm each a
-1 "a bar is 0.1 s of the world's time, however many moves the cat makes in it";
-1 "catches, bites: in 1,000 bars. walls: % of moves that a wall stopped. away: of the moves with a dog near, the % that went away from it. still: % of moves that went nowhere";
-1 "between: median bars from one catch to the next. visible: share of the time with a mouse in sight";
show select seeds:count i, world:first world, blink:first blink, policy:first policy, catches:avg catches, between:med catchTimeMed,
  bites:avg bites, walls:avg walls, away:avg away, still:avg still, visible:avg visibleFrac by arm from t;
