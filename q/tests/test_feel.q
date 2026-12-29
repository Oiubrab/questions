/ The small brains of the second meta-brain (.feel; pain plan 2): what a way looks like to the front part, that evidence adds up, and that from hurts alone it learns which sight hurts and in which way
/ Run from repo root: q q/tests/test_feel.q
\l q/load.q
\l q/tests/harness.q
-1 "test_feel";
system "S 5";
KINDS: 2; IN: KINDS*.feel.DANGER_CELLS; newborn: .feel.new[3;IN+4;2+til IN;20;0.2 0.2];
/ ---- one small brain ----
b: .feel.think[newborn;@[IN#0i;3 4;:;2i];1;1b]; .t.eq["all energy that comes in leaves again";`long$(sum b`out;sum raze b[`sys;`br]);4 0];
.t.eq["nothing in, nothing out";sum .feel.think[newborn;IN#0i;1;1b]`out;0];
b: .feel.think[newborn;@[IN#0i;3 4;:;2i];1;0b]; .t.ok["one that doesn't learn isn't changed by use";b[`sys;`syns]~newborn[`sys;`syns]];
l: .feel.led[b;.feel.says count b`out]; .t.ok["what its routes led to is between all danger and all calm";(count l 0)&all (l 1) within -1 1f];
c: .feel.give[b;l 0;1f+0*l 1]; .t.ok["a lesson above 0 strengthens, below 0 weakens, and only what was used";
  (all (raze over c[`sys;`syns])>=raze over b[`sys;`syns])&(all (raze over .feel.give[b;l 0;-1f+0*l 1][`sys;`syns])<=raze over b[`sys;`syns])&(count l 0)>=sum not (raze over c[`sys;`syns])=raze over b[`sys;`syns]];
/ ---- what a way looks like: kind 0 is usual here and doesn't change; kind 1 is 4 times as much as usual, and growing ----
now: 8#enlist 1 1f; now[2]: 1 4f; then: 8#enlist 1 1f;
x: .feel.cellsOf[now;then;1 1f;1 1f];
.t.eq["a way with what is usual";x 0;raze flip 2i*`int$(11b;00b;00b;00b;00b)];
.t.eq["... with four times as much of the second thing, and growing";x 2;raze flip 2i*`int$(11b;01b;01b;01b;00b)];
.t.eq["... and shrinking";(.feel.cellsOf[then;now;1 1f;1 1f]) 2;raze flip 2i*`int$(11b;00b;00b;00b;01b)];
/ ---- how dangerous ----
r: .feel.round[newborn;8#enlist IN#0i;1;0b;0.16;0.5]; .t.near["where nothing speaks a way is as dangerous as things usually are, an eighth each";r 2;8#0.02%1.02;1e-9];
.t.near["the chance that at least one of them hurts";.feel.whole 0.5 0.5 0f;0.75;1e-9];
.t.near["a hurt is put down to the most dangerous way; the others lose nothing";.feel.wrong[0.1 0.4 0.2;1f];0 0.6 0f;1e-9];
.t.near["nothing hurt: each was held too dangerous";.feel.wrong[0.1 0.4 0.2;0f];-0.1 -0.4 -0.2;1e-9];
.t.near["a small hurt lies between";.feel.wrong[0.1 0.4 0.2;0.25];-0.075 -0.15 -0.15;1e-9];
/ ---- a life: the second thing hurts when it is in view, whichever way; the first is there as often and never hurts. It is only told that something hurt, not what or where ----
SAY: 2f      / how much one cell says: only three speak here, and it has to be able to say "surely"
sight: {[k;way] m: 8#enlist KINDS#0f; m[way;k]: 4f; .feel.cellsOf[m;m;1 1f;1 1f]};
live: {[hurts;b] ways: 2?8; k: first 1?3; both: sight[0;ways 0]|$[k=0; sight[1;ways 1]; 0i]; r: .feel.round[b;both;1;1b;0.3;SAY]; y: `float$hurts&k=0; e: .feel.wrong[r 2;y]; b: r 0;
  {[b;l;e] .feel.give[b;l 0;4*e*l 1]}/[b;r 1;e]};       / (4: lessons four times as strong as a cat's, to be done sooner)
held: {[b;k] avg {[b;k;i] (.feel.round[b;sight[k;i mod 8];1;0b;0.3;SAY] 2) i mod 8}[b;k] each til 200};
grown: live[1b]/[600;newborn]; h: held[grown] each 0 1;
.t.ok["it finds out which of two things hurts (",(" and " sv .Q.f[2] each h),")";h[1]>2*h 0];
.t.ok["... in every direction";(min {[k] avg {[k;i] (.feel.round[grown;sight[1;k];1;0b;0.3;SAY] 2) k}[k] each til 40} each til 8)>1.5*h 0];
calm: live[0b]/[600;newborn]; h: held[calm] each 0 1; .t.ok["one that was never hurt fears neither (",(" and " sv .Q.f[2] each h),")";all h<0.05];
/ ---- which way to turn: a body that goes where it means to, then one that goes the other way. Danger is always in way 2; it eases when the body goes from it, and wobbles much more than that ----
WOBBLE: 0.1; toward: {cos x*0.25*acos -1}; ways: {[d] @[8#0.05;2;:;d]};
turned: .feel.turnNew[3;20;0.2 0.2];
.t.eq["one that knows nothing pushes nowhere";.feel.turnPush[turned`v;ways 0.5;0.2];8#0f];
/ body: 1 goes where it means to, -1 the other way. It tries every way as often
walk: {[body;st;i] t: st 0; d: st 1; go: `float$first 1?8; d: 0.1|0.9&d+(0.1*0.5-d)+(body*0.03*toward go-2)+WOBBLE*-0.5+first 1?1f;
  (.feel.turnAsk[.feel.turnTold[t;3;0.3;ways d;go;1b];2;1b;20];d)};
t1: first walk[1f]/[(turned;0.5);til 600]; p: .dirs.heading[.feel.turnPush[t1`v;ways 0.5;0.2];`float$til 8];
.t.ok["from what follows alone it finds out to turn away from danger in the south (way ",(.Q.f[1] p),", sure ",(.Q.f[2] .feel.turnSure t1`v),")";0.7<toward p-6];
t1[`was]: (); t2: first walk[-1f]/[(t1;0.5);til 900]; p: .dirs.heading[.feel.turnPush[t2`v;ways 0.5;0.2];`float$til 8];
.t.ok["... and with a body that goes the other way it changes its mind (way ",(.Q.f[1] p),")";0.7<toward p-2];
.t.near["wholly sure, it pushes as hard as going straight away from the danger";.dirs.heading[.feel.turnPush[neg toward `float$til 8;ways 0.5;0.2];`float$til 8];6f;1e-9];
t3: .feel.turnTold[t1;3;0.3;ways 0.5;1f;1b]; .t.ok["told while it doesn't learn, it stays as it was";(.feel.turnTold[t3;3;0.3;ways 0.9;1f;0b]`brain)~t3`brain];
.t.done[];
