/ The brains of the second meta-brain (.feel; pain plan §2): small grids of the same neurons as the reward brain's, each with ways out that say something
/ Here is what they share: thinking, finding which routes led where, and a lesson for them. What goes in and what a lesson is about is the brain side's business.

\d .feel

STEPS_MORE: 40                      / steps after the last look at most (a small brain is empty long before)
WAY_IN: 7                           / the label the senses' units get (.brain.copyInputToTopRow)

/ A brain of nR rows x nC columns; entry: for each input its column in the top row; hebb: what a use adds to a route; lesson: (the log of one call that strengthens; of one that weakens, both above 0)
new:{[nR;nC;entry;hebb;lesson]
  sys: .engine.initSystem[`int$nR;`int$nC;`int$count entry;`int$nC;`int$entry;0i]; sys[`su]: .syn.emptySparseUsage[];
  `sys`shape`hebb`lesson`out!(sys;.trace.shapeInto[nC;enlist 0,nR;enlist til nC;1;enlist til nC;enlist WAY_IN;enlist 0];`int$hebb;lesson;nC#0)}

/ It is shown inp (units for each input) `looks` times, a step apart, and goes on until it is empty. What left by each column: out. learns: does use strengthen?
think:{[b;inp;looks;learns]
  sys: b`sys; sys[`su]: .syn.emptySparseUsage[]; out: count[b`out]#0; n: 0; inp: `int$inp;
  if[0<sum inp;
    habit: .brain.HEBB; .brain.HEBB: b`hebb; on: .brain.hebbEnabled; .brain.hebbEnabled: learns;
    while[(n<looks)|(n<looks+STEPS_MORE)&0<sum raze sys`br; if[n<looks; sys[`inp]: inp]; sys: .engine.runCycle sys; out+: sys`out; n+: 1];
    .brain.HEBB: habit; .brain.hebbEnabled: on];
  b[`sys]: sys; b[`out]: out; b}

/ Which routes were used, and what their energy came to say on balance. says: a number for each way out. (routes; the mean of `says` over what each led to)
led:{[b;says]
  none: (`long$();`float$()); us: `long$.syn.usageIndices b[`sys;`su]; if[0=count us; :none];
  p: .trace.split[b`shape;us]; if[0=count p 0; :none];
  w: (p 1)*`float$b[`out] p 0; (us;(sum w*says p 0)%1e-9|sum w)}

/ A lesson: each route by its number of calls, above 0 to strengthen, below 0 to weaken
give:{[b;us;c]
  k: where c<>0f; if[0=count k; :b]; c@: k;
  b[`sys;`syns]: .syn.times[b[`sys;`syns];us k;exp c*?[c>0f;b[`lesson] 0;b[`lesson] 1];.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]; b}

/ ---- looking round: one brain that looks one way after another, so that what it learns about a sight in one direction holds in every direction ----
/ Each way of the 8 is held to be as dangerous as the evidence says: every unit that leaves by "danger" (every other way out) speaks for it, every one that leaves by "calm" against
/ it, and where nothing speaks it is as dangerous as things usually are. Evidence adds up: as a share it averaged out, and the way to a dog was lost (pain plan 10, 2026-12-29)
WAYS: 8                             / all round
DANGER_CELLS: 5                     / for each thing seen: 3 for how much of it there is, one for growing, one for shrinking
says:{[n] n#1 -1f}
/ cells: what each way looks like (cellsOf), all of them or the ones it looks at now; usually: how often a hurt comes; evidence: what a cell that speaks for danger with all its units adds to the log of the odds
/ (b; for each way: the routes used and what they said; how dangerous each way is)
round:{[b;cells;looks;learns;usually;evidence]
  s: says count b`out; none: log[0.02|usually]-log WAYS;
  {[s;looks;learns;k;none;st;c] b: think[st 0;c;looks;learns]; (b;st[1],enlist led[b;s];st[2],1%1+exp neg none+k*sum b[`out]*s)}[s;looks;learns;evidence%2*looks;none]/[(b;();`float$());cells]}
/ now, then: units of each thing in each way (8 lists); usual, moves: how much there usually is of each in one way, and how much it usually changes there
cellsOf:{[now;then;usual;moves]
  {[u;m;a;d] r: a%0.25|u; g: d%0.25|m; raze flip 2i*`int$(r>0.5;r>1.5;r>3;g>1;g<-1)}[usual;moves]'[now;now-then]}
/ How dangerous all of it is: the chance that at least one of them hurts
whole:{[d] 1-prd 1-0.99&d}
/ How wrong each way was, once it is known how much what followed hurt (y: 0 nothing, 1 as much as a bite): the hurt is put down to the way that was held the most dangerous; where
/ nothing hurt, every way was held too dangerous
wrong:{[d;y] ?[d>=max d;y-d;(y-1)*d]}

/ ---- which way to get away: a brain asked about one turn after another, "does going there ease it?" ----
/ A turn is counted from the way that is held the most dangerous: 0 straight at it, 4 straight away. Every other way out says it does, the rest that it makes it worse; a turn enters by a column
/ of each. It is taught by what followed: danger whose odds fell more than they usually do from there speaks for the turn the cat took, and as much against the opposite one.
/ With legs that go the other way it finds out: on recorded lives in about 450 moves (pain plan 10, 2026-12-29)
LEVELS: 8                           / how much danger there was, in so many steps: what usually follows is known for each
LEVEL_RATE: 0.02                    / how fast "usually" follows, a part of the difference each time
SPREAD: 0.05                        / with less between the most dangerous way and the least there is nothing to turn from
odds:{[d] log d%1-d: 0.001|0.999&d}
turnNew:{[nR;hebb;lesson]
  b: new[nR;2*WAYS;til 2*WAYS;hebb;lesson]; `brain`led`v`usual`was!(b;WAYS#enlist (`long$();`float$());WAYS#0f;LEVELS#0f;())}
/ What it says of each turn: v, from -1 (makes it worse) to 1 (eases it), on average over about the last `lately` times it was asked: what it says at one moment is a few units, and wobbles
turnAsk:{[t;looks;learns;lately]
  {[how;t;r] b: think[t`brain;@[(2*WAYS)#0i;(2*r)+0 1;:;1i];how 0;how 1]; t[`brain]: b; o: b`out; w: says count o;
    x: $[0<n: sum o; (sum o*w)%n; 0f]; was: t[`v;r]; t[`v;r]: was+(x-was)%how 2; t[`led;r]: led[b;w]; t}[(looks;learns;lately)]/[t;til WAYS]}
/ ways: how dangerous each is now; went: the way the cat went since it was last told (0n: nowhere). A turn it is sure of learns less, whatever the news (the part `open` of a lesson at least, so that it can still change its mind): when only what agreed
/ with it counted less, it stayed at the fifth that the signal is of the noise and was never sure
turnTold:{[t;gain;open;ways;went;learns]
  m: max ways; now: (m;`float$ways?m;m-min ways;odds m); was: t`was; t[`was]: now; if[0=count was; :t];
  k: `long$floor LEVELS*0.999&was 0; e: (odds[m]-was 3)-t[`usual;k]; t[`usual;k]+: LEVEL_RATE*e;
  if[(not learns)|(null went)|was[2]<SPREAD; :t];
  x: neg gain*e*cos (acos[-1]%4)*(til WAYS)-went-was 1;                     / (above 0: it eases)
  x*: open|1-t[`v]*t`v;
  t[`brain]: {[b;l;x] give[b;l 0;x*l 1]}/[t`brain;t`led;x]; t}
/ How sure it is of some direction, 0 to 1: how far its 8 answers lean one way together
turnSure:{[v] a: (acos[-1]%4)*til WAYS; x: sum v*cos a; y: sum v*sin a; 0.25*sqrt (x*x)+y*y}
/ The push on each way, from what it says of the turns and how much more dangerous each way is than the safest: as strong as going straight away from each once it is as sure as `enough`
turnPush:{[v;ways;enough] p: (0.25%enough|turnSure v)*sum v*{[d;r] d ((til WAYS)-r) mod WAYS}[ways-min ways] each til WAYS; (0f|p)+0f|neg p 4 5 6 7 0 1 2 3}

fade:{[b;keep;span] b[`sys;`syns]: .syn.applyDecayBy[b[`sys;`syns];keep;span]; b}

\d .
