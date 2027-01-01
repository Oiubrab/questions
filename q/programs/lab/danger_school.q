/ Can the front part of the feeling brain learn, from hurts alone, that one is near? (pain plan B.3) It lives through recorded lives without a cat: at every move it sees what
/ the third eye and the touch beside it saw, says how dangerous that is, and AHEAD moves later hears whether a hurt followed.
/ Several lives are lived one after another, and the last one is scored (--scored N: its last N moves). --save FILE: the brain it ends with, for --born-with
/ Prints, for the second half of life (of the last life, if there are several): ranking (the chance that a moment before a hurt was called more dangerous than another; 0.5 is chance), hurts soon after the tenth it
/ called most dangerous and after the safest half.   TAG: a name.   HITS=1: running into a wall hurts too.   UNHURT=1: it is never told that anything hurt (the score still counts what did): a brain that was never hurt should have nothing to say about dogs
/ Usage (repo root):  TAG=x q q/programs/lab/danger_school.q LIFE.tape [MORE.tape ...] [--rows 3] [--looks 3] [--gain 1] [--hebb 20] [--follows 0.003] < /dev/null
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"together";"signal";"card";"trace";"home";"feel");
opt: {[n;d] i: .z.x?n; $[i<count .z.x; "F"$.z.x i+1; d]}
ROWS: `long$opt["--rows";3f]; LOOKS: `long$opt["--looks";3f]; GAIN: opt["--gain";1f]; HEBB: `long$opt["--hebb";20f]; AHEAD: 5; BACK: 3; HITS: "1"~first getenv`HITS; UNHURT: "1"~first getenv`UNHURT; RULE: `long$opt["--rule";1f]; FOLLOWS: opt["--follows";0.003]; SLOW: 1%opt["--usual";300f]
system "S ",string `long$opt["--seed";1f];
m: .j.k each (`long$1+2.05*MOVES:opt["--moves";1e6]) sublist raze lives: read0 each hsym each `$(count[.z.x]&first where .z.x like "--*")#.z.x; t: `$m@\:`t; k: where t=`senses; n: count k;
life: 0,-1_sums {sum x=`senses} each (0,-1_sums count each lives) _ t; from: raze (count each lives)#'life;      / (each life counts its bars from 1)
eye: {[s] sum (0N;6)#`long$s} each (m[k]@\:`left),'m[k]@\:`right; touch: sum each m[k]@\:`whiskers;
now: `float$eye,'touch;                                    / 7 channels: narrow red green blue, wide red green blue, whiskers
bit: n#0b; bit[-1+from[i]+`long$m[i: where t=`bitten]@\:`bar]: 1b; ji: where t=`judged; j: m ji; hit: n#0b; hit[-1+from[ji where j@\:`blocked]+`long$(j where j@\:`blocked)@\:`bar]: 1b;
hurt: bit|HITS&hit;
y: {[h;i] any h i+1+til AHEAD}[hurt,AHEAD#0b] each til n;
/ cells: how much there is of each (3), how fast it grows (2), how fast it shrinks (2), each against what is usual for it
CH: 7; usual: usualMove: CH#1f;
see: {[i] a: now i; d: a-now 0|i-BACK; usual+: SLOW*a-usual; usualMove+: SLOW*(abs d)-usualMove;
  r: a%0.5|usual; g: d%0.5|usualMove; raze flip 2*`int$(r>0.5;r>1.25;r>2.5;g>0.75;g>2;g<-0.75;g<-2)}
IN: 7*CH; COLS: IN+4; SAYS: COLS#1 -1f;
b: .feel.new[ROWS;COLS;2+til IN;HEBB;(0.2;0.2)];
says: n#0f; past: (); base: 0.1;
go: {[i] b:: .feel.think[b;see i;LOOKS;1b]; d: 0.5*1+(sum b[`out]*SAYS)%1|sum b`out; says[i]: d; past,: enlist (.feel.led[b;SAYS];d);
  if[i>=AHEAD; p: first past; past:: 1_past; yy: `float$(not UNHURT)&y i-AHEAD; base+: FOLLOWS*yy-base; w: $[yy>0; 0.5%0.02|base; 0.5%1-base];
    e: $[RULE; yy-p 1; -1+2*yy]; b:: .feel.give[b;p[0;0];GAIN*w*e*p[0;1]]]; if[0=i mod 5; b:: .feel.relax[b;0.99;0.0075]];}
st: .z.p; go each til n; ms: (`long$.z.p-st)%1e6*n;
k0: n-`long$opt["--scored";$[1<count lives; sum (.j.k each last lives)[;`t] like "senses"; n-n div 2]]; h: k0 _til n; d: says h; yy: y h; r: rank d+1e-6*count[d]?1f; np: sum yy; auc: ((avg r where yy)-(np-1)%2)%count[yy]-np;
o: idesc d; q: count o; top: avg yy o til q div 10; safe: avg yy (neg q div 2)#o; more: avg each (d where yy;d where not yy);
-1 (getenv`TAG)," ",(" " sv .Q.f[3] each (auc;top;safe;top%safe;avg d;dev d;more 0;more 1;ms));
wt: {[k] x: IN#0i; x[k]: 2i; o: sum {[x;z] .feel.think[b;x;1;0b]`out}[x] each til 15; (sum o*SAYS)%sum o} each til IN;
if["1"~first getenv`SHOW; -1 {[c] "  ",(.Q.s1 c)} each flip (`$("red narrow";"green narrow";"blue narrow";"red wide";"green wide";"blue wide";"whiskers");.1*floor 0.5+10*flip CH cut wt)];
if[count f: raze 1_(.z.x?"--save")_.z.x,enlist""; (hsym `$first 1_(.z.x?"--save")_.z.x) set `danger`usual`moves`base!(b[`sys;`syns];usual;usualMove;base)];
exit 0
