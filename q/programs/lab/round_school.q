/ Can the front part of the feeling brain learn, from hurts alone, WHERE danger is? (pain plan B.3) As danger_school.q, but it looks one way after another (.feel.round).
/ Several recorded lives are lived one after another; the last one is scored, its last SCORED moves: ranking (the chance that a moment before a hurt was called more dangerous than another;
/ 0.5 is chance), and how straight away from the dog it points while one is within 15 (1 straight away, 0 anywhere, -1 at it): a yardstick from WAYS, that life's world_ticks.csv, which the brain never sees
/ Then, for moves with a dog so far off (0-2, 2-5, 5-10, 10-15, 15-20, 20-30, 30 and more): how dangerous the most dangerous way was, and how many moves that is (balance plan C.1)
/ Usage (repo root):  TAG=x WAYS=DIR/world_ticks.csv q q/programs/lab/round_school.q LIFE.tape [MORE.tape ...] [--rows 3] [--looks 1] [--gain 1] [--hebb 20] [--evidence 0.5] [--hits 0: how much running into a wall hurts, a bite being 1] [--ahead 5] [--fade 1: a hurt k moves ahead counts for FADE^(k-1)] [--moves 0: at most so many of each life] [--scored 650] [--save FILE] < /dev/null
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"together";"signal";"card";"trace";"home";"feel");
opt: {[n;d] i: .z.x?n; $[i<count .z.x; "F"$.z.x i+1; d]}
ROWS: `long$opt["--rows";3f]; LOOKS: `long$opt["--looks";1f]; GAIN: opt["--gain";1f]; HEBB: `long$opt["--hebb";20f]; AHEAD: `long$opt["--ahead";5f]; BACK: 3; SLOW: 1%opt["--usual";300f]; FOLLOWS: opt["--follows";0.01]; EVIDENCE: opt["--evidence";0.5]; HITS: opt["--hits";0f]; FADE: opt["--fade";1f]; MOVES: `long$opt["--moves";0f]
system "S ",string `long$opt["--seed";1f];
KINDS: 7; IN: KINDS*.feel.DANGER_CELLS;
b: .feel.new[ROWS;IN+4;2+til IN;HEBB;(0.2;0.2)]; usual: moves: KINDS#0.25; base: 0.1;
/ of each way: the light of each kind of cone that falls into the two receptors around it, in both eyes, and what the whisker there feels
wayOf: {[s] e: (0N;6)#`float$s[`left]+s`right; i: 2*til 8; (e[i]+e (i-1) mod 16),'`float$s`whiskers};
life: {[f] m: .j.k each read0 hsym `$f; t: `$m@\:`t; s: m where t=`senses; if[MOVES>0; s: (MOVES&count s)#s]; n: count s; bit: n#0b; bi: -1+`long$(m where t=`bitten)@\:`bar; bit[bi where bi<n]: 1b;
  hits: ?[bit;1f;n#0f]; j: m where t=`judged; j@: where j@\:`blocked; i: -1+`long$j@\:`bar; i@: where i<n; hits[i]|: HITS; now: wayOf each s; y: {[h;i] any h i+1+til AHEAD}[bit,AHEAD#0b] each til n; hurt: {[h;i] max (FADE xexp til AHEAD)*h i+1+til AHEAD}[hits,AHEAD#0f] each til n; past: ();
  r: {[n;now;hurt;st;i] a: now i; then: now 0|i-BACK; usual+: SLOW*(avg a)-usual; moves+: SLOW*(avg abs a-then)-moves;
    x: .feel.round[b;.feel.cellsOf[a;then;usual;moves];LOOKS;1b;base;EVIDENCE]; b:: x 0; st: st,enlist 1_x;
    if[i>=AHEAD; p: st i-AHEAD; yy: hurt i-AHEAD; base+: FOLLOWS*yy-base; e: GAIN*.feel.wrong[p 1;yy];
      b:: {[b;l;e] .feel.give[b;l 0;e*l 1]}/[b;p 0;e]; st[i-AHEAD;0]: ()];
    if[0=i mod 5; b:: .feel.relax[b;0.99;0.0075]]; st}[n;now;hurt]/[();til n];
  (r[;1];y)};
files: (first where (.z.x,enlist "--") like "--*")#.z.x; st: .z.p; r: last life each files;
h: neg[`long$opt["--scored";650f]]#til count r 1; d: (r 0) h; y: (r 1) h; p: .feel.whole each d; rk: rank p+1e-6*count[p]?1f; np: sum y; auc: ((avg rk where y)-(np-1)%2)%count[y]-np;
away: {[d] .dirs.heading[(max d)-d;`float$til 8]} each d; cosTurn: {cos x*0.25*acos -1};
w: ("FF";enlist ",") 0: {[f] r: "," vs/: read0 f; c: (first r)?("dogGap";"dogWay"); "," sv/: r[;c]} hsym `$getenv`WAYS; w: w h&-1+count w;
near: where (not null w`dogWay)&w[`dogGap]<15; a: 0f^neg cosTurn away[near]-w[`dogWay] near;
-1 (getenv`TAG)," "," " sv .Q.f[3] each (auc;avg a;avg p where y;avg p where not y;avg max each d;avg avg each d;(`long$.z.p-st)%1e6*1300*count files);
far: 0 2 5 10 15 20 30f bin w`dogGap; seen: where not null w`dogWay; m8: max each d;
-1 (getenv`TAG)," by distance: "," " sv {[m8;far;seen;k] i: seen where k=far seen; (.Q.f[3] avg m8 i)," (",(string count i),")"}[m8;far;seen] each til 7;
if[count f: 1_(.z.x?"--save")_.z.x; (hsym `$first f) set `danger`usual`moves`base!(b[`sys;`syns];usual;moves;base)];
exit 0
