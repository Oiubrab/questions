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

fade:{[b;keep;span] b[`sys;`syns]: .syn.applyDecayBy[b[`sys;`syns];keep;span]; b}

\d .
