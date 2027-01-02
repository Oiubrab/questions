/ Compare experiment arms produced by scripts/run_trials.sh, by what matters (q/modules/analysis/tally.q)
/ Usage (repo root): q q/programs/analysis/compare.q results/<ref> results/<other> ... < /dev/null
/ The first directory is the reference arm. Other arms are paired with it by brain
/ id (the s<id> directory name), so every comparison is within-brain.

\l q/modules/analysis/arms.q
\l q/modules/analysis/tally.q
dirs: .arm.strip each .z.x
if[0=count dirs; -2 "usage: q q/programs/analysis/compare.q results/<ref> results/<other> ..."; exit 1]
system "S 42"    / fixed seed so bootstrap CIs are reproducible
system "c 50 250" / wide console so epoch tables aren't truncated
EPOCH: 2000      / bars

/ One run: what it is judged by over its whole life, and its catches in each epoch
one:{[d;s] f: .arm.stretch[d;s]; t: .tally.read d,"/",s; e: f*EPOCH;
  ((`label`id!(`$last "/" vs d;"I"$1_s)),.tally.of[f;t];
   ([] label:`$last "/" vs d; id:"I"$1_s; epoch:1+til count c; catches:c: {[f;t] .tally.of[f;t]`catches}[f] each (e*til ceiling count[t]%e) cut t))}
all1: raze {[d] r: .arm.runs[d;"world_ticks.csv"]; if[0=count r; -2 "no runs under ",d; exit 1]; one[d] each r} each dirs
runs: all1[;0]; eps: raze all1[;1]
labels: distinct runs`label

-1 "catches and bites: in 1,000 bars. walls: % of moves that a wall stopped. away: of the moves with a dog near, the % that went away from it. still: % of moves that went nowhere";
-1 "";
-1 "=== PER ARM (means over cats) ===";
show select cats:count i, catches:avg catches, sd:sdev catches, minimum:min catches, maximum:max catches, bites:avg bites, walls:avg walls, away:avg away, still:avg still by label from runs;

/ One measure of arm l less the reference arm's, matched by brain id; lo and hi: 95% bootstrap interval of the mean difference.
pair:{[runs;refL;l;m]
  r: (exec id from runs where label=refL)!(runs m) where refL=runs`label; o: (exec id from runs where label=l)!(runs m) where l=runs`label;
  i: key[r] inter key o; d: `float$o[i]-r i; d: d where not null d; n: count d;
  b: $[n<2; 10000#0n; asc {[d;x] avg d (count d)?count d}[d] each til 10000];
  `arm`what`pairs`reference`arm1`difference`lo`hi!(l;m;n;avg r i;avg o i;avg d;b 250;b 9749)}
if[1<count labels;
  -1 "";
  -1 "=== AGAINST ",(string first labels),", cat by cat ===";
  show (`arm`what`pairs`reference`itself`difference`lo`hi) xcol raze {[l] pair[runs;first labels;l] each .tally.NAMES} each 1_labels];

-1 "";
-1 "=== CATCHES IN 1,000 BARS, BY EPOCH OF ",(string EPOCH)," BARS (means over cats) ===";
/ Pivot to one column per epoch; arms may have different epoch counts (missing -> null)
er: select rate:avg catches by label, epoch from eps;
ec: asc distinct exec epoch from er;
d: exec epoch!rate by label from er;
show 1!([] label:key d) ,' flip (`$"e",/:string ec)!flip (value d)@\:ec;
