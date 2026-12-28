/ Does the cat learn from being hurt (pain plan)? For each arm: bites, catches, moves into walls and moves that went nowhere, per 1,000 moves, in each quarter of
/ life; and against the first arm, cat by cat, over the second half. All four always together: a cat that hides or stands still is bitten less too
/ Usage (repo root): q q/programs/analysis/pain_report.q results/TAG/REFERENCE/WORLD results/TAG/ARM/WORLD ... < /dev/null
/   each holds s<id>/ runs (world_ticks.csv); cats are paired by their id.  +/-: half of a 95% interval (Student's t)
\c 200 250
\l q/modules/analysis/arms.q
a: .arm.strip each .z.x
if[0=count a; -2 "usage: q q/programs/analysis/pain_report.q results/TAG/ARM/WORLD [...]"; exit 1]
name: {`$first -2#"/" vs x} each a
if[count[name]<>count distinct name; name: `$a]
WHAT: `bites`catches`walls`still
/ Student's t, 97.5%, for 1 to 30 degrees of freedom
T975: 12.706 4.303 3.182 2.776 2.571 2.447 2.365 2.306 2.262 2.228 2.201 2.179 2.16 2.145 2.131 2.12 2.11 2.101 2.093 2.086 2.08 2.074 2.069 2.064 2.06 2.056 2.052 2.048 2.045 2.042
half95: {[x] n: count x; $[n<2; 0n; $[n>31; 1.96; T975 n-2]*(sdev x)%sqrt n]}
flag: {(first each x)in"1t"}                                   / (1 or true)
cat: {[d;s] f: hsym `$d,"/",s,"/world_ticks.csv"; h: `$"," vs first read0 f;
  t: ((" "^(`bitten`caught`blocked`dist!"***F") h);enlist ",") 0: f; n: count t; q: (4*til n) div n;
  r: 1000*{[q;x] value avg each `float$x group q}[q] each (flag t`bitten;flag t`caught;flag t`blocked;0f=t`dist);
  ([] id:4#`$s; quarter:1+til 4),'flip WHAT!r}
/ (.arm.runs: the runs that have finished)
arm: {[d;n] r: .arm.runs[d;"world_ticks.csv"]; if[0=count r; -2 "no runs under ",d; exit 1]; update arm:n from raze cat[d] each r}
t: raze arm'[a;name]
one: {.1*floor .5+10*x}
-1 "Per 1,000 moves, by quarter of life (means over the cats)";
show raze {[t;w] (`what`arm`cats xcols update what:w from 0!select cats:count distinct id, q1:one avg v where quarter=1, q2:one avg v where quarter=2, q3:one avg v where quarter=3, q4:one avg v where quarter=4 by arm from ?[t;();0b;`arm`id`quarter`v!`arm`id`quarter,w])}[t] each WHAT;
h: 0!select avg bites, avg catches, avg walls, avg still by arm, id from t where quarter>2
early: 0!select avg bites by arm, id from t where quarter=1
-1 ""; -1 "Second half of life, against ",(string first name),", cat by cat: the difference, +/- 95%; bitesLate: bites in the last quarter less those in the first (below 0: it learned)";
late: exec (id!bites) by arm from select from t where quarter=4; first1: exec (id!bites) by arm from early
against: {[h;late;first1;ref;n]
  r: `id xkey select from h where arm=ref; m: select from h where arm=n, id in exec id from r; b: r ([] id:m`id);
  d: {[m;b;w] (m w)-b w}[m;b] each WHAT; l: value (late n)-first1 n;
  (`arm`pairs!(n;count m)),(raze {(x;`$string[x],"_ci")} each WHAT)!raze {one (avg x;half95 x)} each d}
if[1<count name; show against[h;late;first1;first name] each 1_name; -1 ""];
show ([] arm:name; bites:one {exec avg bites from h where arm=x} each name; catches:one {exec avg catches from h where arm=x} each name;
  bitesLate:one {avg value (late x)-first1 x} each name; bitesLate_ci:one {half95 value (late x)-first1 x} each name);
exit 0
