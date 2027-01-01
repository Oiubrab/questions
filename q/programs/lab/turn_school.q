/ Can a cat learn from its own feeling which way to turn from danger? (.feel.turnTold; pain plan 10, the legs that go the other way) The rule on recorded lives, one after another:
/ for each, at so many moves, how surely the brain says "straight away" (1: as sure as it can be; 0: no idea; -1: straight at it), and what it says of the 8 turns at the end
/ Usage (repo root):  q q/programs/lab/turn_school.q RUN_DIR [MORE ...] [--gain 3] [--open 0.3] [--rows 3] [--looks 2] [--hebb 20] [--over 20] [--fresh 1: each life starts from the first's beginning] [--from FILE] [--save FILE] < /dev/null
/ RUN_DIR: a run in lockstep with --tick-rate 10 and --feeling learned (its feeling_log.csv and brain_log.csv). --save adds to what FILE holds already (q/instincts/fear: the fear round_school.q saved)
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"together";"signal";"card";"trace";"home";"feel");
opt: {[n;d] i: .z.x?n; $[i<count .z.x; "F"$.z.x i+1; d]}; said: {[n] i: .z.x?n; $[i<count .z.x; .z.x i+1; ""]}
GAIN: opt["--gain";3f]; LOOKS: `long$opt["--looks";2f]; FRESH: opt["--fresh";0f]; system "S 1"; OPEN: opt["--open";0.3]; OVER: opt["--over";20f]; KEEP: opt["--keep";0.99];
t0: .feel.turnNew[`long$opt["--rows";3f];`long$opt["--hebb";20f];(0.2;0.2)];
if[count f: said "--from"; d: get hsym `$f; t0[`brain;`sys;`syns]: d`turn; t0[`usual]: d`turnUsual; t0[`v]: d`turnSaid];
column: {[f;cs] r: "," vs/: read0 hsym `$f; "F"$'/:r[1_til count r;(first r)?cs]};
sure: {[v] neg avg 2*v*cos (acos[-1]%4)*til 8}; span: {[o;a;b] avg o a+til b-a};
t: t0; AT: 100 200 300 400 490 600 700 800 900 990;
life: {[dir] if[FRESH>0; t:: t0]; ways: column[dir,"/feeling_log.csv";string `$"way",/:string til 8]; went: (column[dir,"/brain_log.csv";enlist "heading"])[;0]; n: count[ways]&count went; t[`was]: ();
  o: {[ways;went;i] t:: .feel.turnTold[t;GAIN;OPEN;ways i;$[i; went i-1; 0n];1b]; t:: .feel.turnAsk[t;LOOKS;1b;OVER]; if[0=i mod 5; t[`brain]:: .feel.relax[t`brain;KEEP;0.0075]]; sure t`v}[ways;went] each til n;
  -1 " " sv .Q.f[2] each {[o;a] avg o a+til 10}[o] each AT where AT<n-10; o};
files: (first where (.z.x,enlist "--") like "--*")#.z.x; r: life each files;
-1 "mean   "," " sv .Q.f[2] each avg {[o] {[o;a] avg o a+til 10}[o] each AT} each r where 1000<=count each r;
if[all 1490<count each r; m: {[a;b] span[;a;b] each r}'[200 700 1000;500 1000 1490]; -1 "moves 200-500, 700-1000, 1000-1490: "," " sv .Q.f[2] each (avg each m),dev each m];
-1 "says of the turns 0 (at it) to 7: "," " sv .Q.f[2] each t`v;
if[count f: said "--save"; (hsym `$f) set $[()~key hsym `$f; ()!(); get hsym `$f],`turn`turnUsual`turnSaid!(t[`brain;`sys;`syns];t`usual;t`v)];
exit 0
