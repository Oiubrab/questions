/ Re-learning report (REVIVAL_PLAN.md G.4): how much of its catches comes back after each change, and how soon.
/ Usage (repo root), one group per configuration, groups separated by "+" (q itself rejects a bare "--"):
/   q q/programs/analysis/relearn_report.q SCHED_ARM [FRESH_ARM ...] + SCHED_ARM2 [FRESH_ARM ...] < /dev/null
/ SCHED_ARM: runs made with a multi-block --relearn-schedule. FRESH_ARMs: same configuration,
/ single-world schedules (e.g. "L180:10000"); they say what a cat born in that world catches.
/ The first group is the reference for paired comparisons (matched by seed and switch number).
/ The measures: q/modules/analysis/relearn.q. Runs from before 2027-01-02 were measured by how straight the cat headed at the mouse: make their
/ switches.csv anew with q q/programs/godot/logs.q RUN_DIR

\c 60 250
system "S 42"   / fixed seed: reproducible bootstrap CIs

\l q/modules/analysis/arms.q
a: .z.x
if[0=count a; -2 "usage: q q/programs/analysis/relearn_report.q SCHED_ARM [FRESH_ARM ...] [+ SCHED_ARM2 ...]"; exit 1]
groups: {x where not x~\:enlist "+"} each (0,where a~\:enlist "+") cut a
groups: groups where 0<count each groups
cfgName: {[g] `$last "/" vs .arm.strip first g}

SW_TYPES: `switch`bar`fromWorld`toWorld`before`hit`settled`bites`walls`wonBack`half`most!"IISSFFFFFFII"
loadArm:{[d]
  d: .arm.strip d;
  subs: .arm.runs[d;"switches.csv"];
  if[0=count subs; -2 "no switches.csv under ",d; exit 1];
  t: raze {[d;s] f: hsym `$d,"/",s,"/switches.csv"; h: `$"," vs first read0 f;
     if[not all (key SW_TYPES) in h; -2 (1_string f)," has the measures of before 2027-01-02: run q q/programs/godot/logs.q on it"; exit 1];
     update seed:"I"$1_s from (SW_TYPES h;enlist ",") 0: f}[d] each subs;
  update arm:`$last "/" vs d from t}

mednn: {med x where not null x}     / median ignoring nulls (not reached)

-1 "catches and bites in 1,000 bars. before: what it caught before the change; hit: in the first 500 bars after it; settled: at the end of the block. bites, walls (% of moves): there too";
-1 "wonBack: settled as a share of before (1: everything came back). half, most: median bars until it caught half, or nine tenths, of before (500: it never fell below); never: cats that didn't in this block";

report:{[g]
  sw: loadArm first g;
  fresh: $[1<count g; raze loadArm each 1_g; 0#sw];
  -1 ""; -1 "################ CONFIGURATION ",(string cfgName g)," ################";
  -1 "=== Every change (means over cats) ===";
  show select cats:count i, before:avg before, hit:avg hit, settled:avg settled, wonBack:avg wonBack, half:mednn half, neverHalf:sum null half,
     most:mednn most, neverMost:sum null most, bites:avg bites, walls:avg walls by switch, fromWorld, toWorld from sw where switch>0;
  / Learning each world from scratch = row 0 of every arm in the group (schedule arm + controls)
  -1 "=== Cats born in each world, at the end of their first block ===";
  show 0!select cats:count i, settled:avg settled, bites:avg bites, walls:avg walls by toWorld from (sw,fresh) where switch=0;
  sw}

swAll: report each groups;

/ Paired comparison of each configuration against the first, matched by seed and switch. Only pairs where both values are defined are compared
boot:{[d] asc {[d;x] avg d (count d)?count d}[d] each til 5000}
cmp:{[ref;oth;col]
  r: `seed`switch xkey ?[ref;enlist (>;`switch;0);0b;`seed`switch`toWorld`r!(`seed;`switch;`toWorld;col)];
  o: `seed`switch xkey ?[oth;enlist (>;`switch;0);0b;`seed`switch`o!(`seed;`switch;col)];
  j: 0!r ij o;
  {[j;s] k: j where j[`switch]=s; d: `float$k[`o]-k`r; d: d where not null d;
    b: $[count d; boot d; enlist 0n];
    `switch`toWorld`pairs`meanDiff`ci95lo`ci95hi!(s; first k`toWorld; count d; avg d; b `long$0.025*count b; b `long$0.975*count b)}[j] each asc distinct j`switch}
if[1<count groups;
  -1 ""; -1 "################ PAIRED vs ",(string cfgName first groups)," (other minus reference) ################";
  {[ref;oth]
    -1 "--- ",string first oth`arm;
    {[ref;oth;c;says] -1 says; show cmp[ref;oth;c]}[ref;oth]'[`settled`wonBack`half`bites`walls;
      ("catches once settled (more is better):";"share of the catches won back (more is better):";"bars until half the catches were back (fewer is better; pairs where both got there):";
       "bites once settled (fewer is better):";"moves into walls once settled, % (fewer is better):")]}[first swAll] each 1_swAll];
