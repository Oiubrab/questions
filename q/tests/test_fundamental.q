/ The two fundamental experiments from start to report, in miniature: scripts/experiments/fundamental.sh with every stage, and
/ fundamental_report.q over what it leaves. Lives this short show nothing about a cat: what is tested is that the report comes
/ out, whole. (From 2026-12-26's cat-speed change until that evening it stopped with an error on any experiment, and nobody knew.)
\l q/tests/harness.q
D: "results/_test_fundamental"
system "rm -rf ",D
settings: "STRATEGIES=yes IDS='1 2' LEVELS='b0m1d0 b3m1d0' CHANGES='walls_come:b0m1d0:b3m1d0' BODIES='legs_reversed:L180' SCRIPTS='random planner' HALF=80 BACK=40 STEP=40 SCRIPT_BARS=80 AFTER=20 SETTLED=40 LIT=40 DARK=12 JOBS=4 ARMS='today=--central-rows 5 --receptors 16 --cone-columns 1 --pull-baseline off;other=--central-rows 5 --hebb 60 --receptors 32 --cone-columns 1'"
r: system "env OUT=",D," ",settings," zsh scripts/experiments/fundamental.sh x > ",D,".txt 2>&1; echo $?"
.t.eq["the experiment ends well";last r;enlist "0"];
rep: read0 hsym `$D,"/report.txt"
has:{[s] any rep like "*",s,"*"}
.t.ok["every section is there";all has each ("## 1. Rising";"away from dog";"### Strategies";"## 1b. One cat climbs";"## 2. The conditions change";"## 2b. Its body changes";"## 3. Each arm less";"## 4. Activity in the brain")];
.t.ok["no error in it";not any rep like "'20*"];
b: ("SSJ",5#"F";enlist ",") 0: hsym `$D,"/bodies.csv"
.t.eq["a row for each cat and arm whose legs were turned";count b;4];
.t.ok["catches are counted in every phase of a turned life";all all each not null b`before`hit`settled`born`back];
/ the tape that goes dark: the same moves, then nothing seen or felt
senses:{[f] .j.k each {x where x like "*\"senses\"*"} read0 hsym `$D,"/dark/tapes/b3m1d0_receptors16.",f}
a: senses "tape"; k: senses "dark"
.t.ok["it sees what the cat saw while there is light";(40#a[;`left`right`whiskers])~40#k[;`left`right`whiskers]];
.t.eq["cats with other eyes go dark on a tape made with their own";{count key hsym `$D,"/dark/",x,"/b3m1d0"} each ("today";"other");2 2];
.t.eq["... of 32 receptors";count first (.j.k each {x where x like "*\"senses\"*"} read0 hsym `$D,"/dark/tapes/b3m1d0_receptors32.dark")`left;192];
.t.ok["and then nothing";0f=sum raze raze (40_k)[;`left`right`whiskers]];
system "rm -rf ",D," ",D,".txt"
.t.done[]
