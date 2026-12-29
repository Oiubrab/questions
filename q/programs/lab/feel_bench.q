/ Does the feeling's small brain learn to pull away from a dog? A bench without cats (pain plan B.2): it lives through the close calls of a recorded life, seeing what
/ the eyes saw; the big brain pulls 3.4 units any way, the cat goes 5 units where both pull, the dog comes 3 nearer, and the change in danger teaches it.
/ Prints, for moments 1-100, 101-300, 301-600 and later: how straight away from the dog the cat goes (1: straight away, -1: at it); how its own pull does; and how much of
/ its energy pulls at all. MOMENTS: a file of scripts/probes/close_calls.py. REH: how often each close call is gone through again in thought, judged by what really came of it. TAG: a name
/ TEACH=n: in the first n close calls a teacher moves the cat straight away from the dog and marks each pull (--steer-lesson mark); the cat says what it would have done itself
/ Usage (repo root):  TAG=x REH=8 MOMENTS=DIR/moments1101.csv q q/programs/lab/feel_bench.q --senses-from q/tests/fixtures/walls_seed7.tape --central-rows 5 --receptors 16 --cone-columns 1
/                       --pull-baseline off --feeling told --feeling-brain on --danger-range 15 --feeling-gain 3 --output-dir DIR/x/ < /dev/null
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
REH: "J"$getenv`REH; TEACH: 0^"J"$getenv`TEACH; M: ("FF*";",") 0: hsym `$getenv`MOMENTS; gap: M 0; way: M 1; inps: {"I"$" " vs x} each M 2;
/ each moment: the big brain pulls 3.4 units some way; the dog comes 3 units nearer, the cat goes 5; t: how danger changed
res: {[i] danger:: 1f&0f|1f-gap[i]%DANGER_RANGE; feelThink inps i; b: 8*first 1?1f;
  h: .dirs.heading[3.4,FEEL_PULL*danger*feelOut FEEL_PULLS;b,FEEL_WAYS FEEL_PULLS]; a: neg cosTurn h-way i;
  if[i<TEACH; feelMark feelLed 4f+way i];
  if[(i>=TEACH)&not null h; T: FEEL_GAIN*danger-1f&0f|1f-(0f|gap[i]+(5*a)-3)%DANGER_RANGE; real: feelOut; feelTeach[T;feelLed h]; do[REH; feelThink inps i; keep: feltUsual; feelTeach[T;feelLed h]; feltUsual:: keep]; feelOut:: real];
  u: feelOut FEEL_PULLS; own: $[0=sum u; 0n; sum[u*neg cosTurn FEEL_WAYS[FEEL_PULLS]-way i]%sum u]; (0f^a;own;sum[u]%1|sum feelOut)} each til count gap;
-1 (getenv`TAG)," ",raze {[k] " | ",(.Q.f[2] avg res[k;0])," ",(.Q.f[2] avg res[k;1])," ",.Q.f[2] avg res[k;2]} each (til 100;100+til 200;300+til 300;600+til (count gap)-600);
exit 0
