/ cat_mouse.q part: the brain side of the bar (viewer plan G1.1)
/ Loaded by q/programs/cat_mouse.q before the loop (socket_loop.q or tape_loop.q); defines functions only. The brain owns the sight, touch,
/ central and reward brains, propagation, every learning rule and their state. It knows the world only from
/ messages (researchNotes/BRAIN_WORLD_INTERFACE.md §2): brainBar takes a `senses` message and returns a `move`;
/ brainOnAte, brainOnBitten and brainOnJudged take the world's events as they happen. The reward rules are
/ unchanged; where they read world truth (the move's cosine to the mouse, distances), the world measures it and
/ sends it. test_split.q checks that every global these functions name is on the brain's list below.
/ State is global (as in the single script); assignments to it inside these functions use :: or an amend.

/ ---- one bar: senses in, a move out ----
brainBar:{[bar;s]
  / the goal comes with the senses (+1 chase, -1 flee in a re-learning world)
  bNow:: bar;
  bGoal:: `float$s`goal; fleeNow:: bGoal<0f;
  bVisible:: s`visible;
  if[null bestDist; bestDist:: s`dist];     / the adaptive threshold starts from the first distance

  / ---- epoch boundary (reporting) ----
  if[(bar>1i)&0i=(`int$bar-1i) mod EPOCH_SIZE;
    epochCatches,: catchesThisEpoch; epochTowards,: towardsEpoch; epochAway,: awayEpoch; epochPerp,: perpEpoch;
    show "Epoch ",(string currentEpoch+1i)," complete: ",(string catchesThisEpoch)," catches";
    currentEpoch+:1i;
    catchesThisEpoch:: 0i; towardsEpoch:: 0i; awayEpoch:: 0i; perpEpoch:: 0i];

  / ---- rate counter (catches in the last RATE_WINDOW bars, from the ate events) ----
  rateCounter:: `int$sum (bar - catchTs[til catchCount]) <= RATE_WINDOW;

  / ---- satiety into the meta inputter: starving enters on the left, full on the right ----
  satCell:: .brain.satietyCell s`satiety; satCells,: satCell;
  metaBr[`inp]: .brain.satietyInput[s`satiety;META_IN_LEN];

  / ---- PHASE D: each row's signal strength from the current weights (CONSTANT_SCALING.md §10) ----
  / A choice far from the output barely changes where a unit exits, so its learning signal is weak (§9.2). Rows learn
  / in proportion: directed rewards x a^gamma, strategic and catch boost x a^(1+gamma); Hebb unchanged. As the rows
  / below a row become decisive its a rises, so learning climbs from the output upwards.
  if[DEPTH_ACTIVE & 0i=(bar-1i) mod DEPTH_UPDATE;
    / (the brain as it was at the last update, measured since then a little after every move. Only a newborn's first one is waited for)
    if[bar=1i; .home.weigh[]]; a: .home.weighed[]; .home.weigh[];
    depthA:: a,(ROWS-count a)#1f;      / (the brains behind the central one learn at the full rate)
    depthLamR:: REWARD_SCALE*depthA xexp DEPTH_GAMMA;
    depthER:: depthA xexp 1f+DEPTH_GAMMA;
    depthLog,: enlist (`float$bar),depthA];

  / ---- reset synapse usage ----
  prim[`su]: .syn.emptySparseUsage[];
  metaBr[`su]: .syn.emptySparseUsage[];

  who: .wire.LATER[`senses],(`steer`pace inter key s)#s; bSteer:: `int$who`steer; bPace:: who`pace;     / (nobody steers unless the senses say so)
  if[not FEELING=`off; brainFeel[bar;s]];
  brainSense s;
  brainThink bar;
  brainLearn bar;
  move: brainAct bar;
  if[DEPTH_ACTIVE; .home.sweep[]];
  move}

/ ---- A FEELING (pain plan §2): danger falling or an ache easing is pleasure, danger rising or a hurt is pain ----
/ Two senses of its own, wired to nothing but this. The third eye, simpler than the other two: how much of each colour is in view, all round; it sees what they see
/ (left, right: the same view). Its touch: how much the whiskers feel, all round. Of both, by one rule, also how much more there is than GROWTH_BARS ago
RECEPTOR_COLOURS: 3
thirdEye:{[s] `float$sum each flip (0N;RECEPTOR_COLOURS)#s[`left],s`right}
feltTouch:{[s] w: s`whiskers; if[s[`blocked]>=0i; w[s`blocked]: .trinary.HIGH]; `float$sum w}
/ ... and for the feeling's own brain, direction by direction (8 for red, 8 for green, 8 for blue): each the receptors around it, and of how much more there is than usual
/ as many units as EYE3_UNIT goes into it
eyeRound:{[s] m: (2*RECEPTOR_COLOURS) cut s[`left]+s`right; m: (3#'m)+3_'m;
  n: count m; q: n div 8; raze flip sum each q cut m ((til n)-q div 2) mod n}
roundInput:{[now] more: 0f|now-usualRound; usualFrom+: 1; usualRound+: (now-usualRound)%usualFrom&TIME_STRETCH*FEEL_USUAL;
  `int$.trinary.HIGH&floor more%EYE3_UNIT}
/ Its brain thinks: in danger only, until it is empty. Its routes then wait for how it ends, each with how far it pulled the way the cat goes, and how much
/ of what it led to was a pull at all
feelThink:{[inp]
  feelBr[`su]: .syn.emptySparseUsage[]; feelOut:: FEEL_COLS#0;
  if[(fear=0f)|0=sum inp; :()];
  feelBr[`inp]: inp; n: 0; habit: .brain.HEBB; .brain.HEBB:: FEEL_HEBB;
  while[(n<FEEL_STEPS)&(n=0)|0<sum raze feelBr`br; feelBr:: .engine.runCycle feelBr; feelOut+: feelBr`out; n+: 1];
  .brain.HEBB:: habit;}
feelLed:{[way]
  us: `long$.syn.usageIndices feelBr`su; if[(null way)|0=count us; :(`long$();`float$();`float$())];
  p: .trace.split[FEEL_SHAPE;us]; if[0=count p 0; :(`long$();`float$();`float$())];
  w: (p 1)*`float$feelOut p 0; all0: 1e-9|sum w; (us;(sum w*0f^cosTurn FEEL_WAYS[p 0]-way)%all0;(sum w*not null FEEL_WAYS p 0)%all0)}
/ What a feeling teaches its own brain: how it ended, less how such moments usually end, by how far a route pulled the way the cat went; and what pulling costs
feelTeach:{[t;r]
  c: ((t-feltUsual)*r 1)-FEEL_COST*r 2; feltUsual+: FEEL_USUAL_RATE*t-feltUsual; .watch.lesson[$[t>feltUsual;`reinforce;`punish];1i]; feelGive[c;r 0]}
/ ... and what a teacher's key does (--steer-lesson mark): each route by how far it pulled the way of the key, as strongly as if all danger had gone
feelMark:{[r] if[count r 0; .watch.lesson[`reinforce;1i]; feelGive[(FEEL_GAIN*r 1)-FEEL_COST*r 2;r 0]]}
feelGive:{[c;us]
  up: log .syn.REINF_MULT%.syn.STEP_MULT xexp LESSON_STEPS; down: neg log .syn.PUNISH_MULT*.syn.STEP_MULT xexp LESSON_STEPS;
  feelBr[`syns]: .syn.times[feelBr`syns;us;exp REWARD_SCALE*c*?[c>0f;up;down];.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];}
/ How near the nearest thing is that can hurt, 0 to 1, as the world measures it: a yardstick for tests, not one of the senses
toldDanger:{[s] 0f^0f|1f-s[`gap]%DANGER_RANGE}
growth:{[now] looks:: enlist[now],looks; looks:: (count[looks]&1+TIME_STRETCH*GROWTH_BARS)#looks; now-last looks}
/ ---- the front part: how dangerous is this? (--feeling learned; pain plan 2.2) Nothing says what anything is: only that a hurt hurts ----
/ It looks one way after another with the same small brain, so that what it learns about a sight in one direction holds in all
/ What it sees of each way: the light of each kind of cone in the receptors around it, in both eyes, and what the whisker there feels; and what the sight brains said of that way in the last bar
roundWays:{[m] n: count m; q: n div 8; sum each q cut m ((til n)-q div 2) mod n}
dangerSees:{[s] w: s`whiskers; if[s[`blocked]>=0i; w[s`blocked]: .trinary.HIGH];
  e: $[DANGER_FROM in `eye`both; roundWays[(0N;`long$RECEPTOR_CELLS)#`float$s[`left]+s`right],'sum each (count[w] div 8) cut `float$w; 8#enlist `float$()]; $[DANGER_FROM in `sight`both; e,'sightSays; e]}
/ It says how dangerous each way is. Then it hears whether what it said DANGER_AHEAD beats ago was followed by a hurt, and how bad a one (hurtBeat: the worst since the last beat), and each route learns by
/ how wrong it was about that way (.feel.wrong). The most dangerous way is how dangerous it is here
/ With time cut finer (--time-stretch) it looks at a few ways in each bar and has gone round once in a beat: all 8 in one bar made every fifth move late (24 ms; 20 are to be had)
/ part: which bar of the beat this is
learnedDanger:{[s;part]
  if[part=0;
    now: dangerSees s; dangerSaw:: enlist[now],dangerSaw; dangerSaw:: ((1+GROWTH_BARS)&count dangerSaw)#dangerSaw; then: last dangerSaw;
    dangerUsual+: (avg[now]-dangerUsual)%DANGER_USUAL; dangerMoves+: (avg[abs now-then]-dangerMoves)%DANGER_USUAL;
    dangerCells:: .feel.cellsOf[now;then;dangerUsual;dangerMoves]; dangerRound:: (();`float$())];
  each1: `long$ceiling .feel.WAYS%TIME_STRETCH; if[0=count ways: (each1*part) _ (.feel.WAYS&each1*1+part)#til .feel.WAYS; :danger];
  r: .feel.round[dangerBr;dangerCells ways;DANGER_LOOKS;not noLearning;dangerBase;DANGER_EVIDENCE]; dangerBr:: r 0; dangerRound:: dangerRound,'1_r;
  if[.feel.WAYS>count dangerRound 1; :danger];
  dangerWays:: dangerRound 1; fearWays:: lasting[fearWays;dangerWays];
  dangerHurts,: hurtBeat; hurtBeat:: 0f; dangerHurts:: (neg DANGER_AHEAD&count dangerHurts)#dangerHurts;
  dangerSaid,: enlist dangerRound;
  if[DANGER_AHEAD<count dangerSaid; was: first dangerSaid; dangerSaid:: 1_dangerSaid;
    if[not noLearning; y: 1f&max[dangerHurts]%1e-9|BITE_HURTS;       / (as much as a bite: 1)
      dangerBase+: DANGER_FOLLOWS*y-dangerBase;
      {[l;e] dangerBr:: .feel.give[dangerBr;l 0;e*l 1]}'[was 0;DANGER_GAIN*.feel.wrong[was 1;y]]]];
  max dangerWays}
/ Which way to turn from it (--turns learned): told what became of the danger since the last look round, and which way the cat meant to go in between; then asked again
turnLearns:{[part]
  back: part+1+til TIME_STRETCH; back@: where back<bNow; a: recHeading .syn.histSlot[histIdx;bNow;bNow-back;HISTORY_SIZE];
  went: .dirs.heading[(count a)#1f;a];
  turning:: .feel.turnAsk[.feel.turnTold[turning;TURN_GAIN;TURN_OPEN;dangerWays;went;not noLearning];TURN_LOOKS;not noLearning;TURN_OVER];}
/ Danger on one side pushes the cat to the other: units for each way, from how much more dangerous the way opposite it is than the safest
/ The fear that pushes, from what it was and how dangerous each way is found now: it follows a rise and a fall each at its own pace (--fear-rise, --fear-fade)
lasting:{[f;now] f+(now-f)*?[now>f;FEAR_RISE;FEAR_FADE]}
/ How much counts for the push: in proportion, or as a power of it (--flinch-steep)
pushing:{[d] $[FLINCH_STEEP=1f; d; d*(d%FLINCH_AT) xexp FLINCH_STEEP-1]}
flinch:{[] f: $[FEAR_LASTS; fearWays; dangerWays]; d: pushing f-min f; FLINCH*$[count turning; .feel.turnPush[turning`v;d;TURN_SURE]; d 4 5 6 7 0 1 2 3]}
/ ---- the lower part: what to make of a feeling (--mood; pain plan 2.4 and 2.5) ----
/ The feeling enters by one of its columns: far left great pleasure, far right great pain, against the size it usually has; the greater it is, the more units
moodThink:{[bar;f]
  if[(count moodRoutes)&not noLearning; moodBr:: .feel.give[moodBr;moodRoutes;(count moodRoutes)#-2f|2f&f%moodUsual]];     / it is taught by its own motive, as the reward brain is: what came after it spoke
  x: f%moodUsual; moodUsual+: ((0.001|abs f)-moodUsual)%MOOD_USUAL*TIME_STRETCH; half: (MOOD_COLS-1)%2; big: 1f&(abs x)%2;     / (twice the usual size, or more: the last column)
  c: `long$floor 0.5+half-half*big*signum x; quiet: c=`long$half; moodOut:: MOOD_COLS#0i; reach: sqrt MOOD_FAR; strong: 1f;
  if[abs[f]>1e-9;
    moodBr:: .feel.think[moodBr;@[MOOD_COLS#0i;c;:;2i];1+`long$2*big;not noLearning]; o: `float$moodBr`out; moodRoutes:: `long$.syn.usageIndices moodBr[`sys;`su];
    v: {[o;s] k: where not null s; $[0<n: sum o k; (sum o[k]*s k)%n; 0.5]}[o] each MOOD_SAYS;            / 0 the least, 1 the most; silence: half way
    reach: MOOD_FAR xexp v 0; strong: MOOD_STRONG xexp -1+2*v 1; if[not quiet; moodOut:: .trinary.HIGH&`int$o];
    moodLog,: enlist (bar;f;c;reach;strong),o];
  if[abs[f]<=1e-9; moodRoutes:: `long$()];
  moodChose:: (reach;strong*not quiet); moodFelt:: enlist[(f*moodChose 1;reach)],moodFelt;          / (in the middle is neither pain nor pleasure: it teaches nothing)
  moodFelt:: (count[moodFelt]&1+`long$TIME_STRETCH*MOOD_FAR)#moodFelt;}
/ What its energy does in the central brain: a row for each output on the left edge, beside what is there already
moodEnters:{[] if[0<sum moodOut; rs: CENTRAL_TOP+.brain.metaOff[CENTRAL_ROWS;MOOD_COLS]+k: where moodOut>0i;
  r: .brain.injectAdd[prim`br;prim`inc0;rs;(count rs)#0i;moodOut k;6i]; prim[`br]: r 0; prim[`inc0]: r 1];}
/ The big brain's routes of a bar learn once, when every feeling that can reach back to it is in: from the sum of those that did
moodTeaches:{[bar]
  n: -1+count moodFelt; if[noLearning|(n<`long$TIME_STRETCH*MOOD_FAR)|bar<=n; :()];
  t: MOOD_GAIN*sum (moodFelt[;0] til n)*(n-til n)<=TIME_STRETCH*moodFelt[;1] til n;
  if[1e-9<abs t; r: recBig .syn.histSlot[histIdx;bar;bar-n;HISTORY_SIZE]; if[count r 0; .watch.lesson[$[t>0f;`reinforce;`punish];1i|`int$abs t]; $[MOOD_PAIN=`scramble; scramble[r 0;t*r 1]; teach[r 0;t*r 1;1b]]]];}
/ --mood-pain scramble: what c > 0 strengthens as ever; where c < 0 a place (a cell and a way in) loses as much as a route would by weakening, but to a newborn's routes in place of to nothing
scramble:{[idx;c]
  teach[idx;0f|c;1b]; b: @[(8*ROWS*COLS)#0f;idx div 8;+;0f|neg c]; st: where b>0f; if[0=count st; :()];
  f: exp b[st]*(log .syn.PUNISH_MULT*.syn.STEP_MULT xexp LESSON_STEPS)*$[DEPTH_ACTIVE; depthLamR .syn.rowOf[prim`syns;8*st]; REWARD_SCALE]; f: raze 8#'f;
  prim[`syns]: .syn.blend[prim`syns;raze (8*st)+\:til 8;f;(1f-f)*.syn.newborn count f;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];}

/ Each feeling belongs to the moves just before it: the routes of a bar learn once, when all FEEL_REACH feelings that followed it are in, from their sum
brainFeel:{[bar;s]
  now: thirdEye[s],feltTouch s; grows: growth now;
  beat: 0i=(bar-1i) mod TIME_STRETCH;
  hurtBeat:: hurtBeat|hurtSince;
  d: $[FEELING=`told; toldDanger s; 0f^learnedDanger[s;(bar-1i) mod TIME_STRETCH]];
  if[(count turning)&TIME_STRETCH=1+part: (bar-1i) mod TIME_STRETCH; turnLearns `long$part];      / (in the last bar of a beat: by then it has gone round, and in the game that bar has nothing else to do)
  a: hurtSince|0f|ache-1%TIME_STRETCH*ACHE_FADES;       / the worst of them: a new hurt, or what is left of the old
  f: ((d^danger)-d)+ache-a; danger:: d; ache:: a; hurtSince:: 0f; fear:: d;
  f: $[FEEL_HALF=`both; f; FEEL_HALF=`pain; 0f&f; 0f|f];
  n: TIME_STRETCH*FEEL_REACH; feelings:: f,feelings; feelings:: (n&count feelings)#feelings;
  feelLog,: enlist (bar;d;a;f),now,grows,dangerWays,$[count turning; turning`v; ()];
  if[beat&(not noLearning)&0=((bar-1i) div TIME_STRETCH) mod 5; if[count dangerBr; dangerBr:: .feel.relax[dangerBr;FEEL_RELAX 0;FEEL_RELAX 1]]; if[count moodBr; moodBr:: .feel.relax[moodBr;FEEL_RELAX 0;FEEL_RELAX 1]]; if[count turning; turning[`brain]:: .feel.relax[turning`brain;FEEL_RELAX 0;FEEL_RELAX 1]]];
  if[MOOD_ON; moodThink[bar;f]; moodTeaches bar];
  if[FEEL_BRAIN;
    if[(not noLearning)&bar>n; if[count first r: recLed .syn.histSlot[histIdx;bar;bar-n;HISTORY_SIZE]; feelTeach[FEEL_GAIN*sum feelings;r]]];
    :feelThink roundInput eyeRound s];
  if[MOOD_ON|noLearning|(bar<=n)|1e-9>abs t: FEEL_GAIN*sum feelings; :()];      / (what cancels out may leave a rounding error)
  k: .syn.histSlot[histIdx;bar;bar-n;HISTORY_SIZE];
  r: $[FEEL_BLAME=`all; (us;count[us: `long$.syn.usageIndices hist k]#1f); recBig k];
  if[count r 0; .watch.lesson[$[t>0f;`reinforce;`punish];1i|`int$abs t]; teach[r 0;t*r 1;1b]];}

/ For the brain view: how dangerous each way is held to be, what is felt, and how far back and how strongly that teaches the big brain (strength 0: not at all)
feltNow:{[] $[FEELING=`off; ()!(); enlist[`felt]!enlist `ways`danger`feeling`reach`strength!(dangerWays;danger;last[feelLog] 3;moodChose 0;moodChose 1)]}

/ ---- what every sense reports enters the top row of its own brain in the stack ----
/ Each cell of an eye reports how strongly one kind of cone sees whatever is in front of it. Nothing says what the thing is
/ An eye that adapts (--eye-adapt): each kind of cone sends EYE_ADAPT units at most. Its lit units are counted off all round the eye and every (n/EYE_ADAPT)th is
/ sent, starting a golden section further each move so that they take turns
ADAPT_TURN: (-1+sqrt 5)%2
adaptCone:{[turn;lit] n: sum lit; $[n<=EYE_ADAPT; lit; `int$1_deltas (floor[n*turn]+EYE_ADAPT*0,sums `long$lit) div n]}
adaptEye:{[tick;eye] raze flip adaptCone[(tick*ADAPT_TURN) mod 1f] each flip RECEPTOR_CELLS cut eye}
brainSense:{[s]
  tin: IN_LEN#0i;
  if[not noTouch; tin: s`whiskers; if[s[`blocked]>=0i; tin[s`blocked]: .trinary.HIGH]];
  inps: (EYES#s`left`right),enlist tin;
  if[not (`int$count each inps)~(EYES#SIGHT_LEN),IN_LEN; '"brainSense: this brain has ",(string EYES)," eyes of ",(string SIGHT_LEN)," cells and ",(string IN_LEN)," whiskers; the world sent ",", " sv string count each inps];
  if[0<EYE_ADAPT; inps: @[inps;til EYES;adaptEye s`tick]];
  k: 0; while[k<SENSE_BRAINS;
    r: SENSE_TOPS k; r0: .brain.copyInputToTopRow[inps k;IN_COLS k;enlist prim[`br] r;enlist prim[`inc0] r];
    prim[`br;r]: first r0 0; prim[`inc0;r]: first r0 1; k+:1];
  / whiskers and stomach enter the speed brain too, beside what will leave the central brain in this bar
  r0: .brain.copyInputToTopRow[tin,metaBr`inp;IN_OFF+PACE_LEN;enlist prim[`br] SPEED_TOP;enlist prim[`inc0] SPEED_TOP];
  prim[`br;SPEED_TOP]: first r0 0; prim[`inc0;SPEED_TOP]: first r0 1;
  / the reward brain pushes the cat when nothing else moved it (--meta-when)
  idle: not any 0<raze inps;
  if[(META_ENTRY=`right) & $[META_WHEN=`always; 1b; META_WHEN=`idle; idle; moveDist=0f];
    rs: CENTRAL_TOP+til CENTRAL_ROWS;
    r0: .brain.applyThrottledMetaInput[sideMetaInp;META_INPUT_OFFSET;brainPressure;CENTRAL_COLS#/:prim[`br] rs;CENTRAL_COLS#/:prim[`inc0] rs];
    prim[`br;rs]: .mod.pad[COLS;0i;r0 0]; prim[`inc0;rs]: .mod.pad[COLS;0i;r0 1]];
  if[MOOD_ON&MOOD_ENTRY=`left; moodEnters[]];
  if[.watch.showing; .watch.start (raze -1_inps;tin;metaBr`inp)]}

/ ---- propagation: STEPS_PER_BAR steps of every brain, all neurons at once (.sync; .home knows where), then pressure and drain ----
/ The reward brain runs beside it, in q: what it says is heard in the next bar anyway. It keeps its own clock, META_STEPS_PER_BAR
/ cycles a bar spread over the primary steps, and its outputs are merged after each cycle (researchNotes/CREDIT_ASSIGNMENT.md §2)
brainThink:{[bar]
  accMetaOut: `int$META_OUT_LEN#0i; metaFrames: (); step: 0i;
  while[step<STEPS_PER_BAR;
    metaStep: `int$META_OUT_LEN#0i;
    do[META_SCHED step; metaBr:: .engine.runCycle metaBr; metaStep: .trinary.HIGH & metaStep + metaBr`out];
    accMetaOut: .trinary.HIGH & accMetaOut + metaStep;     / every unit counts (two by one output in different steps counted as one until 2026-12-26)
    if[.watch.showing; metaFrames,: enlist (metaBr`br;metaBr`inc0;metaStep)];
    step+:1i];
  / a person steers: every unit that can still leave in this bar goes to the output of their direction, and on to that of their pace
  goal: $[(bSteer<0i)|STEER_LESSON=`mark; `long$(); .steer.goals[NET;(WAY_BRAIN,PACE_BRAIN)!((q*wiringAngle?bSteer)+til q: MOVE_LEN div 8i;SPEED_LEVELS .steer.nearest[PACES;bPace])]];
  r: (enlist (::)),.home.think[raze each prim`br`inc0`inc1;STEPS_PER_BAR;$[.watch.showing;.watch.at;0b];goal]; r[1 2 3]: (0N;`long$COLS)#/:r 1 2 3; r[5]: COLS cut r 5;
  prim[`br`inc0`inc1]: r 1 2 3; prim[`su]: (1b;r 4); prim[`out]: .mod.fold[MOVE_LEN div 8i;MOVE_LEN#r[5] WAY_BRAIN]; moveOut:: .mod.fold[MOVE_SHARE;MOVE_LEN#r[5] WAY_BRAIN];
  speedOut:: `int$sum each (r[5] PACE_BRAIN) @/:SPEED_LEVELS;
  unitsLost+: r 6; unitsGone+: barGone:: r 8; barAside:: $[OWN_OUTPUTS; `int$sum neg[PACE_LEN]#CENTRAL_LEN#r[5] SENSE_BRAINS; 0i];
  / what left the reward brain is summed up from picture to picture too
  if[.watch.showing; metaFrames: (metaFrames .watch.at)[;0 1],'enlist each sum each (0,1+-1_.watch.at) cut metaFrames[;2]; {[f;m] o: COLS cut f 2; .watch.lost: f 3;
    .watch.step[f 0;f 1;m 0;m 1;(raze EYE_OUTPUTS#/:EYES#o;TOUCH_OUTS#o EYES;byDirection o SENSE_BRAINS;m 2;SPEED_LEN#o PACE_BRAIN;neg[PACE_LEN]#CENTRAL_LEN#o SENSE_BRAINS;$[OWN_OUTPUTS; WAY_LEN#o SENSE_BRAINS; `int$()];$[OWN_OUTPUTS; .mod.fold[MOVE_SHARE;MOVE_LEN#o WAY_BRAIN]; `int$()])]}'[r 7;metaFrames]];
  metaBr[`out]: accMetaOut;
  if[FEELING=`learned; if[DANGER_FROM in `sight`both; sightSays:: roundWays (0N;`long$RECEPTOR_CELLS)#`float$sum EYE_OUTPUTS#/:EYES#r 5]];     / (the front part hears them in the next bar)
  sideMetaInp:: $[ablateMeta; `int$META_INPUT_MAP_LEN#0i; accMetaOut];
  / pressure: energy in what the brains can hold (the padding beside the narrower ones holds nothing)
  brainPressure:: (sum raze prim`br)%2*sum prd each NET_SIZES;
  if[DRAIN & brainPressure>0.1; prim[`br`inc0`inc1]: .brain.drain[0.15 & brainPressure*0.3;prim`br;prim`inc0;prim`inc1]];
  if[0i=bar mod 1000i; show "BAR ",(string bar)," | ENERGY INSIDE: ",(string sum raze prim`br)," (",(string `int$100*brainPressure),"% full), units lost so far: ",(string unitsLost)," | reward brain ",(string sum raze metaBr`br)," | rate=",string rateCounter];
  }

/ What left the central brain (o: by output), by the direction each output belongs to
byDirection:{[o] @[8#0i;CENTRAL_EIGHTH;+;CENTRAL_LEN#o]}

/ ---- the bar's own learning: strategic reinforcement, the reward brain's reward, relaxation, history ----
brainLearn:{[bar]
  / temporal scope: output[0]*40 clamped to [20,120]
  / magnitude:      output[1] clamped to [1,2]
  temporalScope:: `int$ STRAT_SCOPE_MIN | STRAT_SCOPE_MAX & (metaBr`out)[0] * STRAT_SCOPE_PER_OUT;
  magnitude::     `int$ STRAT_MAG_MIN | (metaBr`out)[1];
  / --ablate-meta: behave as if meta output were all-zero (the clamps above give 20 and 1)
  if[ablateMeta; temporalScope:: STRAT_SCOPE_MIN; magnitude:: STRAT_MAG_MIN];
  / One reward for a catch: the first output says how much of the hunt a meal would strengthen, the second how strongly
  if[CATCH_REWARD=`one;
    quietMeta: ablateMeta|noMetaRewards;
    recReach[histIdx]: $[quietMeta; 0i; (metaBr`out) 0];
    recMag[histIdx]: magnitude:: $[quietMeta; STRAT_MAG_MIN; magnitude];
    / for the brain view: how many bars that is, in reference bars
    temporalScope:: `int$ceiling (HUNT_SHARE[recReach histIdx]*1+count hunt)%TIME_STRETCH];

  / Strategic reinforcement rewards catching, so it is off in a FLEE world (G.4). It needs STRAT_GATE catches in the
  / last 200 bars (--strategic-gate; default 3); a high gate keeps it from cancelling punishment while hunting is poor
  / With --time-stretch F the lookback covers F times as many bars and is applied every F-th bar, so each use of a
  / route is still reinforced once per reference bar of the scope
  if[(CATCH_REWARD=`legacy)&(0i=bar mod TIME_STRETCH)&(not noLearning)&(not fleeNow)&((noDirectRewards & rateCounter>=1i) | rateCounter>=STRAT_GATE);
    / Reinforce primary brain synapses active during lookback window
    / lookback: bars bar-1, bar-2, ..., bar-temporalScope (clamped to history buffer depth)
    lookback: $[noMetaRewards; `int$(); .syn.lookbackBars[bar;TIME_STRETCH*temporalScope;HISTORY_SIZE]];
    / Fortran applied x1.1 `magnitude` times (x1.1 or x1.21); the original q port
    / used magnitude*1.1 (x2.2) — restored to Fortran (REVIVAL_PLAN.md F17)
    mag: STRAT_MULT xexp magnitude;
    if[count lookback; .watch.lesson[`strategic;count lookback]];
    lookbackSlots: .syn.histSlot[histIdx;bar;lookback;HISTORY_SIZE];
    prim[`syns]: $[DEPTH_ACTIVE;
      .syn.applySparseLookbackScaleR[prim`syns;hist[lookbackSlots];.syn.scaleMult[mag;REWARD_SCALE];depthER];
      .syn.applySparseLookbackScale[prim`syns;hist[lookbackSlots];.syn.scaleMult[mag;REWARD_SCALE]]]];

  / ---- META-BRAIN REWARD (every bar): be full, not starving ----
  / User, 2026-10-29: "the motivation should be to ... change the system so that energy comes in on
  / the right and avoid energy coming in on the left." The meta-brain's routes used this bar are
  / reinforced when its input enters on the full side and punished on the starving side, graded:
  / full x2 reinforce, cell 3 reinforce, cell 2 neutral, cell 1 punish, starving x2 punish. Its output
  / reaches the primary brain (cross-flow, strategic scope and magnitude), so routes that help the
  / cat eat are the ones that survive. This is the meta-brain's only reward.
  if[not noLearning;
    / full (1): 2, starving (-1): -2, half way: 1 and -1, the middle: nothing, however many levels there are between
    full: -1+2*satCell%META_IN_LEN-1; calls: `int$(signum full)*floor 0.5+2*abs full;
    $[calls=2i; [metaBr[`syns]: .syn.applySparseReinforceN[metaBr`syns;metaBr`su;META_REWARD_STEPS;2i]];
      calls=1i; [metaBr[`syns]: .syn.applySparseReinforce[metaBr`syns;metaBr`su;META_REWARD_STEPS]];
      calls=-1i; [metaBr[`syns]: .syn.applySparsePunish[metaBr`syns;metaBr`su;META_REWARD_STEPS]];
      calls=-2i; [metaBr[`syns]: .syn.applySparsePunishN[metaBr`syns;metaBr`su;META_REWARD_STEPS;2i]];
      0]];

  / ---- RELAXATION (every 5 bars) ----
  / G.R5 (--two-timescale): the primary brain's weights relax towards the slow memory e^M instead of
  / relaxing towards the floor, then M moves a 1/TAU_SLOW step towards ln W (consolidation). After a
  / world switch, rewards move W quickly while M still holds the old world, so returning is faster.
  if[(not noLearning)&(0i=bar mod 5i);
    $[twoTS;
      [prim[`syns]: .syn.towardsMemory[prim`syns;slowM;TAU_FAST]; slowM:: .syn.consolidate[prim`syns;slowM;TAU_SLOW]];
      prim[`syns]: .syn.relaxBy[prim`syns;PRIM_RELAX 0;PRIM_RELAX 1]];   / --relax-mult scales the loss
    metaBr[`syns]: .syn.relax[metaBr`syns]];

  / ---- STORE SYNAPSE USAGE IN HISTORY BUFFER ----
  hist[histIdx]: $[watching; .syn.emptySparseUsage[]; prim`su];
  if[USE_BARS>0; useLog,: enlist $[USE_OF=`all; .syn.usageIndices prim`su; .trace.within0[TRACE_SHAPE;CENTRAL_TOP;DIR_TOP;.syn.usageIndices prim`su]]; if[USE_BARS<count useLog; useLog:: 1_useLog]];
  if[CATCH_REWARD=`one; hunt,: enlist .syn.usageIndices hist histIdx; huntAt:: bar; if[HUNT_MAX<count hunt; hunt:: 1_hunt]; huntSum bar];
  if[USUAL_ON&not watching; usualBar .syn.usageIndices hist histIdx];
  histIdx+:1i;
  if[histIdx>=HISTORY_SIZE; histIdx:: 0i];
  }

/ ---- the output: which way and how fast, as a move message ----
brainAct:{[bar]
  / All energy that reached the central brain's outputs says which way: each slot pulls its way by its units, and the cat goes
  / where they pull together (moveAngle: 8 ways, or one for each output cell). Pulls that cancel leave it where it is. outAction: the slot nearest to that heading, for the logs
  pulls: (`float$moveOut;`float$moveAngle);
  if[bSteer<0i; if[FEEL_BRAIN; pulls: pulls,'(FEEL_PULL*fear*feelOut FEEL_PULLS;FEEL_WAYS FEEL_PULLS)]; if[(FEELING=`learned)&FLINCH>0f; pulls: pulls,'(flinch[];`float$til 8)]];
  heading:: .dirs.heading . pulls;
  still: null heading;
  marked: (bSteer>=0i)&STEER_LESSON=`mark;
  if[marked; still: 0b; heading:: `float$bSteer];                          / the person moves the body, even one whose brain says nothing
  if[(bSteer>=0i)&(not still)&MOVE_DIRS>8i; heading:: `float$bSteer];     / (a person's way exactly: the energy went to the outputs around it)
  heading:: 0f^heading;
  outAction:: `int$wiringAngle?`int$(floor 0.5+heading) mod 8;
  / All that left the speed brain says how fast: the average of its outputs' paces. In a bar in which nothing left it, as before
  if[0<sum speedOut; pace:: PACES wsum speedOut%sum speedOut];
  wishes: $[marked&0<sum speedOut; (bPace-pace)%PACE_MAX-PACE_MIN; 0f];     / how much faster than the brain the person went
  if[(bSteer>=0i)&not still; pace:: bPace];      / their pace, exactly: the energy went to the output nearest to it
  moveDist:: $[still; 0f; SPEED_ON; pace; 1f];
  brainEnergy:: `int$sum raze prim`br;
  outEnergy::   `int$sum prim`out;
  if[logState; stBr,: enlist raze prim`br; stInc,: enlist raze prim`inc0; stVis,: bVisible];    / I.2
  / what this bar did and saw, kept beside its routes in the history buffer: the world may judge the move bars later
  recAction[i: .syn.histSlot[histIdx;bar+1i;bar;HISTORY_SIZE]]: outAction; recHeading[i]: heading; recForce[i]: .trinary.HIGH & max prim`out; recGone[i]: barGone; recAside[i]: barAside; recPulls[i]: moveOut; recSteer[i]: bSteer; recFaster[i]: wishes;
  recVisible[i]: bVisible; recGoal[i]: bGoal; if[not FEELING=`off; recBig[i]: (`long$();`float$()); recLed[i]: $[FEEL_BRAIN; feelLed[$[still; 0n; heading]]; (`long$();`float$();`float$())]];      / (the big brain's: when the move is judged)
  / dir is in angle order, after the output wiring (the identity for --wiring angle)
  / steer: whose move it is, so that the world never takes a person's move for the brain's or the reverse
  `t`v`bar`dir`dist`steer!(`move;1i;bar;heading;moveDist;bSteer)}

/ ---- the world's events, as they happen ----
/ Every event names the bar whose move caused it. In lockstep it comes before the next bar; in real time it can
/ arrive bars later, and then it still belongs to that bar's routes, which the history buffer holds for HISTORY_SIZE
/ bars. An event older than that has nothing left to credit: it is counted and dropped (a catch still counts as eaten).
brainHear:{[m]
  if[m[`t]=`learning; :brainOnLearning m];
  late: bNow-m`bar;
  if[late<0i; '"brainHear: ",(string m`t)," for bar ",(string m`bar),", which hasn't happened (now ",(string bNow),")"];
  eventLate:: eventLate|late;
  if[late>=HISTORY_SIZE; eventsLost+:1i; if[m[`t]<>`ate; :()]];
  $[m[`t]=`ate; brainOnAte m; m[`t]=`bitten; brainOnBitten m; m[`t]=`judged; brainOnJudged m; '"brainHear: ",string m`t]}

/ Someone else drives the body (a person took the cat; viewer plan D11, --takeover watching): the brain goes on sensing
/ and thinking, and nothing it does is learned from until learning is switched on again. Off is exactly --no-learning,
/ and the bars leave no routes in the history buffer (brainLearn), so a later catch can't reward moves nobody made.
/ A run started with --no-learning stays that way
brainOnLearning:{[m] watching:: not m`on; noLearning:: watching|neverLearns; .brain.hebbEnabled: not noLearning;}

/ A catch: the rate counter's record and the success pathway boost (the last CATCH_WINDOW bars' routes)
brainOnAte:{[m]
  catchesThisEpoch+:1i;
  bAte:: 1b;
  catchTs[catchHead]: m`bar;
  catchHead:: `int$(catchHead+1i) mod MAX_CATCHES_IN_WINDOW;
  if[catchCount<MAX_CATCHES_IN_WINDOW; catchCount+:1i];
  / SUCCESS PATHWAY BOOST: reinforce the catching bar and the 19 before it in history (fold to accumulate)
  / History was already written for this bar, so slot histIdx-1 holds the current bar and boostSlots counts back
  / from the bar that made the catch. Off with --no-learning (F21: it used to
  / run anyway) and in a FLEE world, where catching is the opposite of the goal (G.4).
  if[CATCH_REWARD=`one; brainFeast m`bar];
  if[(CATCH_REWARD=`legacy)&(not noLearning)&not fleeNow;
    .watch.lesson[`catch;TIME_STRETCH*CATCH_WINDOW];
    prim[`syns]: ({[histBuf;syns;i]
      $[DEPTH_ACTIVE; .syn.applySparseScaleR[syns;histBuf[i];CATCH_MULT;depthER]; .syn.applySparseScale[syns;histBuf[i];CATCH_MULT]]
      }[hist]/)[prim`syns;boostSlots m`bar]];
  }

/ ONE REWARD FOR A CATCH (credit-trace plan §2c). The user, 2026-12-26: "Everything should be strengthened when it comes from
/ the point of view of the cat having a full stomach ... it will remember whatever actions or inaction it needed to execute."
/ The meal of bar b strengthens every route used on the hunt that led to it, as far back as the reward brain said in that
/ bar, and as strongly. Each use counts the same: towards the mouse, away from it, with the mouse hidden, in a bar without a
/ move, whether its energy came out or stayed inside. Then a new hunt begins, with the bars after b (a catch can be heard late)
brainFeast:{[b]
  n: 0|(count hunt)-huntAt-b;                  / the hunt up to bar b
  led: n#hunt; hunt:: n _ hunt;
  if[(0=n)|noLearning|fleeNow|HISTORY_SIZE<=bNow-b; :()];     / (heard so late that what the reward brain said in that bar is gone: eaten, but nothing to credit)
  i: first boostSlots b;
  far: `long$ceiling n*HUNT_SHARE recReach i;
  .watch.lesson[`catch;far];
  uses: HUNT_USES&huntUses[led;b;far];
  if[0=count idx: where uses>0; :()];
  uses@: idx;
  scale: CATCH_MULT xexp uses*(recMag i)*$[DEPTH_ACTIVE; depthER .syn.rowOf[prim`syns;idx]; 1f];
  prim[`syns]: .syn.times[prim`syns;idx;scale;.syn.NO_LOW;.syn.MAX_STRENGTH];
  }

/ How often each route was used in the last `far` bars of a hunt that ended with bar b (led: its bars' routes). A deep brain uses 20,000
/ routes a move, and a hunt can last thousands of moves, so whole blocks of HUNT_BLOCK bars are counted once, when they are complete (huntSum),
/ and only added up here. sums: block (bar div HUNT_BLOCK) -> (routes; how often)
huntCount:{[us] @[(64*ROWS*COLS)#0i;raze us;+;1i]}
huntSum:{[bar]
  u: last hunt; huntNew,: enlist u where 0i=huntNow u; huntNow[u]+:1i;                              / (bar by bar: all at the end of the block, it took a deep brain as long as three moves)
  if[0<>(bar+1) mod HUNT_BLOCK; :()];
  i: raze huntNew; huntNew:: (); c: huntNow i; huntNow[i]:: 0i;
  if[HUNT_BLOCK>count hunt; :()];                               / a meal in between: the block isn't one hunt's
  huntSums[bar div HUNT_BLOCK]:: (i;c);
  k: key huntSums; huntSums:: (k where k<ceiling (1+bar-count hunt)%HUNT_BLOCK) _ huntSums;}      / (blocks that have left the hunt)
huntUses:{[led;b;far]
  bars: (1+b-far)+til far; k: bars div HUNT_BLOCK; n: count each group k;
  whole: (where n=HUNT_BLOCK) inter key huntSums;
  c: huntCount (neg[far]#led) where not k in whole;
  {[c;s] @[c;s 0;+;s 1]}/[c;huntSums whole]}

/ history slots of bar b and the bars before it, TIME_STRETCH*CATCH_WINDOW in all (fewer when b is so old that they are overwritten).
/ j is slots back from the write head (1 = current bar); q's mod is floored
boostSlots:{[b] slotsBack[b;TIME_STRETCH*CATCH_WINDOW]}
slotsBack:{[b;n] j: (bNow-b)+1i+til n; `int$(histIdx-j where j<=HISTORY_SIZE) mod HISTORY_SIZE}

/ W.5 dog: touching it punishes the last 20 bars' routes (inverse of the catch boost)
brainOnBitten:{[m]
  if[not FEELING=`off; hurtSince+: BITE_HURTS; :()];
  if[PAIN=`none; :()];
  if[(not noLearning)&not PAIN=`today; :brainHurt m`bar];
  if[not noLearning;
    / each route weakened once, by as much as it was used (slot after slot, a bite took a deep brain 90 ms); no weight falls below the floor
    uses: huntCount .syn.usageIndices each hist boostSlots m`bar; idx: where uses>0;
    if[count idx; prim[`syns]: .syn.times[prim`syns;idx;(1f%CATCH_MULT) xexp uses[idx]*$[DEPTH_ACTIVE; depthER .syn.rowOf[prim`syns;idx]; 1f];.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]]];
  }

/ ---- WHAT A HURT TEACHES (pain plan §3; --pain weaken or scramble), at the end of bar b ----
/ Blame: for each route, how often it was used in the PAIN_REACH bars up to b; or how much more often than usual; or 1 for every route
usualBar:{[u] usualSum[u]+: usualNow; usualAll+: usualNow; usualNow*: USUAL_GROW;
  if[usualNow>USUAL_MOST; usualSum%: usualNow; usualAll%: usualNow; usualNow:: 1f];}
blameOf:{[b]
  slots: slotsBack[b;TIME_STRETCH*PAIN_REACH]; uses: huntCount .syn.usageIndices each hist slots; idx: where uses>0; c: `float$uses idx;
  if[PAIN_BLAME=`unusual; c-: (count slots)*usualSum[idx]%usualAll; k: where c>0f; idx@: k; c@: k];
  (idx;c)}
/ Each use to blame takes away what PAIN_STRENGTH meals give a use, less in rows whose choices matter little (Phase D), as a meal does
brainHurt:{[b]
  much: {[idx;c] (1f%CATCH_MULT) xexp PAIN_STRENGTH*c*$[DEPTH_ACTIVE; depthER .syn.rowOf[prim`syns;idx]; 1f]};
  if[PAIN=`weaken; r: blameOf b; if[count r 0; prim[`syns]: .syn.times[prim`syns;r 0;much . r;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH]]; :()];
  / scramble: a place the energy passed is a cell and a way in; it has the blame of all its ways on, and all 8 are drawn back
  st: $[PAIN_BLAME=`whole; raze (8*asc raze SYNC_NET`groups)+\:til 8; [r: blameOf b; c: @[(8*ROWS*COLS)#0f;(r 0) div 8;+;r 1]; where c>0f]];
  if[0=count st; :()];
  f: much[8*st;$[PAIN_BLAME=`whole; 1f; c st]]; f: raze 8#'f;
  prim[`syns]: .syn.blend[prim`syns;raze (8*st)+\:til 8;f;(1f-f)*.syn.newborn count f;.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];}

/ The body moved: the move judged by the world. mice: the way to every mouse in sight, in slots, none before another; cos, sin,
/ dot, dist: the move and the nearest mouse, for the counts and for worlds that don't say mice; blocked: a wall stopped it, wall: which way that lay
brainOnJudged:{[j]
  / the judged bar: its routes, action, and what it saw (the current bar's when the world answers before the next bar)
  i: first boostSlots bJudged:: j`bar;
  jSu:: hist i; jTraced:: (); jAction:: recAction i; jVisible:: recVisible i; jGoal:: recGoal i;
  / A person chose this move: with --steer-lesson person nobody marks its direction, its pace or what was let go. Walls, meals and
  / use teach as ever (the user, 2026-12-26: the player is the teacher)
  jTaught:: (STEER_LESSON in `person`mark)&0i<=recSteer i; jMarked:: jTaught&STEER_LESSON=`mark;
  / a catch restarts the adaptive threshold's progress clock from the new mouse's distance
  if[bAte; bestDist:: j`dist; barsSinceProgress:: 0i; bAte:: 0b];
  / A wall hurts (user, 2026-12-25: "moving into the wall should be ... like a punishment, a pain element"): a move that a
  / wall stopped is punished like a wrong one, whether or not the mouse is in sight, and is never rewarded for its
  / direction. Brushing a wall costs nothing. Without this a push into a wall trains the next one: every used route
  / gains a little (Hebb), and the blocked whisker lights the input above that same direction.
  if[j[`blocked]&not FEELING=`off; hurtSince+: HIT_HURTS*pace];
  if[(not FEELING=`off)&(MOOD_ON|not FEEL_BRAIN)&FEEL_BLAME=`way; x: lean[i;0f^cosTurn pullWays[]-recHeading i]; recBig[i]: (jOn 0;x)];
  hurts: j[`blocked] & WALL_PUNISH>0i;
  if[hurts & (not noLearning) & (not noDirectRewards) & (CREDIT=`own) & WALL_CREDIT=`lean;
    .watch.lesson[`wall;WALL_PUNISH]; if[PULL_AWAY>0i; .watch.lesson[`reinforce;PULL_AWAY]];
    c: cosTurn pullWays[]-recHeading[i]^j`wall;
    x: lean[i;?[0.001<abs c;neg c;0f]];                          / -1: all its energy went into the wall; 1: all of it away; along it: 0
    if[WALL_PAIN=`net; k: (jOn 0) where x<0f; prim[`syns]: .syn.asWas[prim`syns;@[.syn.flat prim`syns;k;{.syn.MIN_STRENGTH|x-.brain.HEBB}]]];
    teach[jOn 0;x*?[x<0f;WALL_PUNISH;PULL_AWAY];WALL_PAIN=`rows];
    hurtBar:: j`bar; hurtWall:: recHeading[i]^j`wall];
  if[hurts & (not noLearning) & (not noDirectRewards) & (CREDIT=`shared)|WALL_CREDIT=`union;
    .watch.lesson[`wall;WALL_PUNISH];
    / the pulls that went into the wall are hurt; one that pulled along it or off it is spared. A world that doesn't say where
    / the wall is (tapes from before 2026-12-26): it lies the way the cat was sent
    pain: $[CREDIT=`shared; jSu; .syn.sparseUsage raze value ((key ps) where 0.001<cosTurn (key ps)-recHeading[i]^j`wall)#ps: jPulls[]];
    hurtRoutes[pain;WALL_PUNISH];
    if[(PULL_AWAY>0i)&CREDIT=`own; away: raze value ((key ps) where -0.001>cosTurn (key ps)-recHeading[i]^j`wall)#ps: jPulls[];
      if[count away; .watch.lesson[`reinforce;PULL_AWAY]; reinforceRoutes[.syn.sparseUsage away;PULL_AWAY]]];
    hurtBar:: j`bar; hurtWall:: recHeading[i]^j`wall];
  if[hurts & (not noLearning) & not noDirectRewards;
    lastRewDir:: NO_DIR; momStreak:: 0i];
  if[(RELIEF>0i) & (not hurts) & (not noLearning) & (j[`bar]-hurtBar) within 1,TIME_STRETCH;
    hurtBar:: 0Wi;
    lean1: (CREDIT=`own)&WALL_CREDIT=`lean;
    if[lean1; .watch.lesson[`reinforce;RELIEF]; jPulls[]; teach[jOn 0;RELIEF*0f|lean[i;?[0.001<cosTurn pullWays[]-hurtWall;-1f;1f]];1b]];
    ps: jPulls[]; free: raze value ((key ps) where 0.001>=cosTurn (key ps)-hurtWall)#ps;
    if[(not lean1)&count free; .watch.lesson[`reinforce;RELIEF]; reinforceRoutes[.syn.sparseUsage free;RELIEF]]];
  if[jMarked&(not hurts)&(not noLearning)&not noDirectRewards; brainOwn[j;i]; if[FEEL_BRAIN; feelMark recLed i]];
  if[not null j`cos; brainDirect[j;hurts]];
  if[(SPEED_GAIN>0f)&(jMarked|not jTaught)&(not noLearning)&(not noDirectRewards)&MOVE_REWARD=`on; brainPace[j;hurts;i]];
  if[(LET_GO_GAIN>0f)&LET_GO&(not noLearning)&(not noDirectRewards)&jMarked|(not jTaught)&jVisible&MOVE_REWARD=`on;
    / the units a whole move lacked, shared out over the units let go: among walls each of 30 is hardly to blame, in the open one of 2 is
    blame: 1f&(.trinary.HIGH-recForce i)%1|recGone i;
    if[(blame>0f)&0<recGone i; jPulls[];
      if[count jGone; .watch.lesson[`punish;1i];
        prim[`syns]: .syn.applySparsePunishNR[prim`syns;.syn.sparseUsage jGone;LESSON_STEPS;1i;LET_GO_GAIN*blame*$[DEPTH_ACTIVE; depthLamR; (count prim`br)#REWARD_SCALE]]]]];
  }

/ The cosine of a turn of x slots (45 degrees each)
cosTurn:{[x] cos x*0.25*acos -1}
/ (worked out once for each judged move, however many lessons ask)
/ The judged bar's pulls: direction (in slots, after the wiring) -> the routes whose energy pulled that way
jPulls:{[] if[count jTraced; :jTraced 0]; us: `long$.trace.within0[TRACE_SHAPE;0;SPEED_TOP;.syn.usageIndices jSu]; jOn:: (enlist us),.trace.split[TRACE_SHAPE;us]; p: (jOn 1)!us where each jOn 2; jGone:: p .trace.GONE; p: (.trace.GONE,.trace.ASIDE) _ p; p: (moveAngle key p)!value p; jTraced:: enlist p; p}
/ The directions of the judged bar's pulls, in slots, in the order of jOn 1 (without what was let go)
pullWays:{[] jPulls[]; moveAngle (jOn 1) except .trace.GONE,.trace.ASIDE}
/ Where each route's energy (jOn 0) went, on balance. says: a number for each pull; for each route: their sum over the pulls it led to, each
/ counted by the units that left there, over the sum of their sizes: from -1 (only to pulls below 0) to 1 (only to pulls above 0)
lean:{[i;says] k: where (jOn 1)<.trace.GONE; if[0=count k; :count[jOn 0]#0f];
  w: ((jOn 2) k)*`float$1i|recPulls[i] (jOn 1) k; (sum w*says)%1e-9|sum w*abs says}
/ The units that left by exits ks of the judged bar (slot i of the history): the ways, or aside
unitsBy:{[i;ks] (recPulls[i],recAside i) ks&MOVE_DIRS}
/ Lessons of any size at once: routes idx get calls c, above 0 to strengthen and below 0 to weaken, each with the random part that many calls
/ would have. rows: less where a row's choices don't matter yet (Phase D)
teach:{[idx;c;rows]
  k: where c<>0f; if[0=count k; :()]; idx@: k; c@: k; a: abs c;
  up: log .syn.REINF_MULT%.syn.STEP_MULT xexp LESSON_STEPS; down: log .syn.PUNISH_MULT*.syn.STEP_MULT xexp LESSON_STEPS;
  says: (a*?[c>0f;up;down])+(sqrt a)*log 0.9+0.2*(count k)?1f;
  prim[`syns]: .syn.times[prim`syns;idx;exp says*$[rows&DEPTH_ACTIVE; depthLamR .syn.rowOf[prim`syns;idx]; REWARD_SCALE];.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];}

/ All pulls of the judged move learn in one lesson : ns: how many calls each pull's routes get, in the order of jPulls, below 0
/ to weaken them. A route that served several pulls gets the sum of what they say (in logs, as the calls themselves add up), and one random
/ part as wide as that many calls' would be. With more than 8 ways (--move-directions) the outputs of one eighth speak as one. Pull after pull, a deep brain's 20,000 routes were gone through once for each direction
/ (ns: ... and last that of the energy that went aside, if any did)
pullLessons:{[ns]
  if[PULL_CREDIT=`lean; k: where (jOn 1)<>.trace.GONE; w: ((jOn 2) k)*`float$1i|unitsBy[first boostSlots bJudged;(jOn 1) k]; c: (sum w*ns)%1e-9|sum w; if[LESSON_BARS>0; lessonLog,: enlist (bJudged;`int$jOn 0;`real$c); if[LESSON_BARS<count lessonLog; lessonLog:: 1_lessonLog]]; :teach[jOn 0;c;1b]];
  k: where (jOn 1)<>.trace.GONE; on: (jOn 2) k; up: log .syn.REINF_MULT%.syn.STEP_MULT xexp LESSON_STEPS; down: neg log .syn.PUNISH_MULT*.syn.STEP_MULT xexp LESSON_STEPS;
  if[MOVE_DIRS>8i; e: ((jOn 1) k) div MOVE_DIRS div 8i; on: on%1|(sum each on group e) e];     / outputs of one eighth: their mean, or a route above them all would learn five times as fast as with 8 ways
  calls: sum abs[ns]*on; i: where calls>0; if[0=count i; :()];
  idx: (jOn 0) i; says: (sum (ns*?[ns>0;up;down])*on) i; wobble: (sqrt calls i)*log 0.9+0.2*(count i)?1f;
  prim[`syns]: .syn.times[prim`syns;idx;exp (says+wobble)*$[DEPTH_ACTIVE; depthLamR .syn.rowOf[prim`syns;idx]; REWARD_SCALE];.syn.MIN_STRENGTH;.syn.MAX_STRENGTH];}
punishRoutes:{[su;n] prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;su;LESSON_STEPS;n;depthLamR];
  .syn.applySparsePunishNL[prim`syns;su;LESSON_STEPS;n;REWARD_SCALE]];}
/ What a wall does to the routes that went into it (--wall-pain)
hurtRoutes:{[su;n]
  if[WALL_PAIN=`rows; :punishRoutes[su;n]];
  if[WALL_PAIN=`net;
    flat: .syn.flat prim`syns; idx: .syn.usageIndices su;
    flat[idx]: .syn.MIN_STRENGTH | flat[idx]-.brain.HEBB;       / what this use has just added
    prim[`syns]: .syn.asWas[prim`syns;flat]];
  prim[`syns]: .syn.applySparsePunishNL[prim`syns;su;LESSON_STEPS;n;REWARD_SCALE];}
reinforceRoutes:{[su;n] prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparseReinforceNR[prim`syns;su;LESSON_STEPS;n;depthLamR];
  .syn.applySparseReinforceNL[prim`syns;su;LESSON_STEPS;n;REWARD_SCALE]];}
/ The ways to the mice in sight, in slots (a world that doesn't send them: to the one its cosine was measured against)
waysTo:{[j;i] $[jMarked; enlist `float$recSteer i; count j`mice; j`mice; (null j`cos)|null j`sin; `float$(); enlist recHeading[i]-(.dirs.atan2[j`sin;j`cos])%0.25*acos -1]}
/ How well each heading x (in slots) points to a mouse: the cosine to the one it points to best. Going for any mouse is as good as for another
best:{[ways;x] max each cosTurn x-\:ways}
ROUND: 0.125*til 64                        / directions all round, in slots
/ --credit own: each pull learns from its own direction, to whichever mouse in sight it points to best
brainOwn:{[j;i]
  ways: waysTo[j;i]; if[0=count ways; :()];
  ps: jPulls[]; if[(0=count ps)&not .trace.ASIDE in jOn 1; :()];
  g: jGoal*best[ways;key ps];
  if[PULL_BASELINE; g-: jGoal*avg best[ways;ROUND]];             / how good a pull in any direction would be, on average
  g-: LACKING*cosTurn (key ps)-recHeading i;
  if[not null PULL_COST;
    / Energy that left the central brain to say how fast (--output-brains own) said nothing about the way, just as a pull at right angles to the mouse does, and
    / costs as much. Free of cost it took in all that lessons drove away from the other exits: among walls 20 units a move left there, and the cat stood still
    n: `int$PULL_GAIN*(g,(`int$.trace.ASIDE in jOn 1)#0f)-PULL_COST;
    {[n] $[n>0i; .watch.lesson[`reinforce;n]; n<0i; .watch.lesson[`punish;neg n]; 0]} each n; :pullLessons n];
  {[su;g] su: .syn.sparseUsage su;
    if[(LACKING>0f)&LACK_MIN>abs g; :()];
    $[g>$[LACKING>0f; 0f; adaptThresh]; [n: `int$1+3*1f&g; .watch.lesson[`reinforce;n]; reinforceRoutes[su;n]];
      [n: 1i^PUNISH_CALLS; .watch.lesson[`punish;n]; punishRoutes[su;n]]]}'[value ps;g];
  }

/ ---- WHAT A MOVE TEACHES THE SPEED BRAIN (cat-speed plan §4) ----
/ A move that went towards a mouse was worth making faster, one that went away from it slower, and one into a wall slower still.
/ Each of its outputs is judged by its own pace: x runs from -1 (slowest) to 1 (fastest), and G x how right the move was x x says how
/ many calls that output's routes are strengthened (or, below 0, weakened) by. Only the speed brain's own routes: a pace says
/ nothing about the way, and the lesson for the way (brainOwn) stops at the central brain
brainPace:{[j;hurts;i]
  ways: waysTo[j;i];
  right: $[hurts; -1f; jMarked; recFaster i; jVisible&0<count ways; jGoal*first best[ways;enlist recHeading i]; 0f];
  if[right=0f; :()];
  us: .trace.within0[SPEED_TRACE;SPEED_TOP;ROWS;.syn.usageIndices jSu];
  if[0=count us; :()];
  ps: .trace.pulls[SPEED_TRACE;us]; if[0=count ps; :()];
  lv: (key ps) mod SPEED_STEPS;
  .watch.lesson[$[right>0f;`faster;`slower];1i|`int$SPEED_GAIN*abs right];
  {[right;l;rs] n: `int$SPEED_GAIN*right*-1f+2f*l%SPEED_STEPS-1; su: .syn.sparseUsage distinct rs;
    $[n>0i; reinforceRoutes[su;n]; n<0i; punishRoutes[su;neg n]; 0]}[right]'[distinct lv;raze each (value ps) group lv];
  }

/ ---- DIRECTION-BASED REWARD ----
brainDirect:{[j;hurts]
  currDist: j`dist;
  / Default: the move vector is not normalised (length 5-14), so dotP is not a cosine,
  / adaptThresh (0.6-0.85) is not a real cone, and one good move fires ~15 reinforce calls
  / (F10). --cos-reward normalises the move, so dotP is the cosine of the angle to the mouse:
  / adaptThresh becomes a true cone and round(1+3*dotP) gives 1-4 calls.
  dotP: $[cosReward; j`cos; j`dot];

  / Track directionality
  totalMoves+:1i;
  $[dotP>0.01;  [movesTowards+:1i; towardsEpoch+:1i];
    dotP<-0.01; [movesAway+:1i;    awayEpoch+:1i];
                [movesPerp+:1i;    perpEpoch+:1i]];

  / Adaptive threshold update
  barsSinceProgress+:1i;
  if[barsSinceProgress>=PROGRESS_INTERVAL;
    $[currDist<bestDist*0.9;
      [adaptThresh:: THRESH_MAX & adaptThresh+0.03;
       bestDist:: currDist; barsSinceProgress:: 0i];
      barsSinceProgress>=2i*PROGRESS_INTERVAL;
      [adaptThresh:: THRESH_MIN | adaptThresh-0.02;
       barsSinceProgress:: PROGRESS_INTERVAL];
      0]];

  / Momentum tracking
  $[jAction=lastRewDir; [momStreak+:1i]; [momStreak:: 0i]];
  momBonus: `int$ 4i & 1i+momStreak div TIME_STRETCH;

  / Direction multiplier
  / Goal-relative direction score: equals dotP when chasing; negated in a FLEE world (G.4)
  goalDot: jGoal*dotP;
  dirMult: $[goalDot>adaptThresh; 0.5+1.5*goalDot; 1.0];

  / Progressive punishment epoch scaling
  epochProg: `float$currentEpoch % numEpochs;

  / Phase W: with --hidden-reward none there is no direct reward while the mouse is hidden
  / A move that hurt has had its lesson
  dirReward: (not hurts)&(not jTaught)&(MOVE_REWARD=`on)&(not noLearning)&(not noDirectRewards)&jVisible|HIDDEN_REWARD=`cos;

  / G.R2 policy-gradient direct reward (replaces the threshold/count rule below when on)
  if[dirReward&pgUpdate;
    pgR: jGoal*j`cos;                                 / the move cosine x the goal (G.4)
    pgDelta: $[rpe; pgR-rBar; pgR];
    prim[`syns]: .syn.applySparsePG[prim`syns;jSu;.dirs.vBias;PG_ETA;pgDelta];
    if[rpe; rBar+: RPE_RATE*pgR-rBar]];

  own: CREDIT=`own;
  if[dirReward&(not pgUpdate)&own; brainOwn[j;first boostSlots j`bar]];
  if[dirReward&(not pgUpdate)&not own;
    / Reward: accurate direction; Punish: wrong/perpendicular direction
    $[goalDot>adaptThresh;
      [reinforceCalls:`int$`float$dirMult*2.0;
       reinforceCalls+:momBonus-1i;
       .watch.lesson[`reinforce;reinforceCalls];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparseReinforceNR[prim`syns;jSu;LESSON_STEPS;reinforceCalls;depthLamR];
         .syn.applySparseReinforceNL[prim`syns;jSu;LESSON_STEPS;reinforceCalls;REWARD_SCALE]];
       lastRewDir:: jAction];
      / Bad move. --punish-calls N (catch-rate plan): N calls from bar 1, so a wrong route's punishment
      / can beat the reinforcement every used route gets (nP > C, CATCH_RATE_ANALYSIS.md §3.1)
      goalDot<-0.01;
      [punishCalls:$[null PUNISH_CALLS; `int$1.0+epochProg*2.0; PUNISH_CALLS];
       .watch.lesson[`punish;punishCalls];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;jSu;LESSON_STEPS;punishCalls;depthLamR];
         .syn.applySparsePunishNL[prim`syns;jSu;LESSON_STEPS;punishCalls;REWARD_SCALE]];
       lastRewDir:: NO_DIR; momStreak:: 0i];
      / Neutral move: 1 call from bar 2,001 by default; with --punish-calls, N calls from bar 1
      (currentEpoch>0i)|not null PUNISH_CALLS;
      [.watch.lesson[`punish;$[null PUNISH_CALLS;1i;PUNISH_CALLS]];
       prim[`syns]: $[DEPTH_ACTIVE; .syn.applySparsePunishNR[prim`syns;jSu;LESSON_STEPS;$[null PUNISH_CALLS;1i;PUNISH_CALLS];depthLamR];
         .syn.applySparsePunishNL[prim`syns;jSu;LESSON_STEPS;$[null PUNISH_CALLS;1i;PUNISH_CALLS];REWARD_SCALE]];
       lastRewDir:: NO_DIR; momStreak:: 0i];
      0]];
  }

/ Every name the brain side owns (state and settings; test_split.q)
BRAIN_NAMES: `TIME_STRETCH`bGoal`fleeNow`bVisible`bestDist`epochCatches`epochTowards`epochAway`epochPerp`currentEpoch,
  `EYES`EYE_OUTPUTS`SIGHT_LEN`SENSE_BRAINS`SENSE_TOPS`CENTRAL_COLS`NET`unitsLost`DRAIN`catchesThisEpoch`towardsEpoch`awayEpoch`perpEpoch`rateCounter`catchTs`catchCount`RATE_WINDOW`satCell`satCells,
  `metaBr`META_IN_LEN`DEPTH_ACTIVE`DEPTH_UPDATE`depthA`prim`depthLamR`REWARD_SCALE`DEPTH_GAMMA,
  `depthER`depthLog`CENTRAL_TOP`DIR_TOP`IN_COLS`IN_LEN`TOUCH_OUTS`COLS`ROWS`MOVE_LEN`PACE_LEN`WAY_LEN`CENTRAL_LEN`CENTRAL_EIGHTH`OWN_OUTPUTS`WAY_BRAIN`PACE_BRAIN`IN_OFF`CENTRAL_ROWS`noTouch,
  `META_ENTRY`META_WHEN`sideMetaInp`META_INPUT_OFFSET`brainPressure`STEPS_PER_BAR`LESSON_STEPS,
  `META_OUT_LEN`META_SCHED`ablateMeta`META_INPUT_MAP_LEN,
  `temporalScope`magnitude`CATCH_REWARD`HUNT_SHARE`HUNT_USES`HUNT_MAX`hunt`huntAt`huntSums`huntNow`huntNew`HUNT_BLOCK`recReach`recMag`recHeading`CREDIT`TRACE_SHAPE`MOVE_REWARD`STRAT_SCOPE_MIN`STRAT_SCOPE_MAX`STRAT_SCOPE_PER_OUT`STRAT_MAG_MIN,
  `noLearning`noDirectRewards`STRAT_GATE`noMetaRewards`HISTORY_SIZE`STRAT_MULT`histIdx`hist`META_REWARD_STEPS,
  `twoTS`slowM`TAU_FAST`TAU_SLOW`PRIM_RELAX`outAction`heading`NO_DIR`moveDist`brainEnergy`outEnergy`logState`USE_BARS`USE_OF`useLog`LESSON_BARS`lessonLog,
  `stBr`stInc`stVis`wiringAngle`bAte`catchHead`MAX_CATCHES_IN_WINDOW`CATCH_MULT`CATCH_WINDOW,
  `watching`neverLearns`bNow`recAction`recVisible`recGoal`eventLate`eventsLost`jSu`jAction`jVisible`jGoal,
  `barsSinceProgress`cosReward`totalMoves`movesTowards`movesAway`movesPerp`PROGRESS_INTERVAL`adaptThresh,
  `THRESH_MAX`THRESH_MIN`lastRewDir`momStreak`numEpochs`HIDDEN_REWARD`pgUpdate`rpe`rBar`PG_ETA`RPE_RATE`PUNISH_CALLS`WALL_PUNISH`WALL_PAIN`WALL_CREDIT`PULL_CREDIT`PULL_BASELINE`ROUND`EYE_ADAPT`ADAPT_TURN`RECEPTOR_CELLS`recPulls`bJudged`RELIEF`PULL_AWAY`LACKING`LACK_MIN`PULL_COST`PULL_GAIN`unitsGone`LET_GO`LET_GO_GAIN`recGone`barGone`recAside`barAside`jGone`hurtBar`hurtWall,
  `SPEED_LEN`SPEED_TOP`ROWS`SPEED_LEVELS`speedOut`pace`PACES`SPEED_ON`SPEED_GAIN`SPEED_STEPS`SPEED_TRACE`NET_SIZES`recForce`bSteer`bPace`recSteer`jTaught`jMarked`recFaster`PACE_MAX`PACE_MIN`STEER_LESSON`jTraced`jOn`moveOut`moveAngle`MOVE_SHARE`MOVE_DIRS,
  `PAIN`PAIN_REACH`PAIN_STRENGTH`PAIN_BLAME`USUAL_ON`USUAL_GROW`USUAL_MOST`usualSum`usualNow`usualAll`SYNC_NET,
  `FEELING`FEEL_REACH`FEEL_GAIN`FEEL_BLAME`FEEL_BRAIN`FEEL_PULL`FEEL_HEBB`FEEL_STEPS`FEEL_COLS`FEEL_WAYS`FEEL_PULLS`FEEL_USUAL`FEEL_COST`FEEL_SHAPE`FEEL_USUAL_RATE`EYE3_UNIT`feelBr`usualRound`usualFrom`feelOut`feltUsual`recLed`BITE_HURTS`HIT_HURTS`ACHE_FADES`DANGER_RANGE`GROWTH_BARS`RECEPTOR_COLOURS`looks`danger`hurtSince`ache`feelings`feelLog,
  `fear`hurtBeat`recBig`FEEL_HALF`FEEL_RELAX`DANGER_FROM`DANGER_LOOKS`DANGER_GAIN`DANGER_USUAL`DANGER_AHEAD`DANGER_FOLLOWS`DANGER_EVIDENCE`FLINCH`FLINCH_STEEP`FLINCH_AT`FEAR_RISE`FEAR_FADE`FEAR_LASTS`fearWays`TURN_GAIN`TURN_OPEN`TURN_LOOKS`TURN_SURE`TURN_OVER`MOOD_PAIN`turning`dangerWays`dangerCells`dangerRound`dangerBr`dangerSaw`dangerUsual`dangerMoves`dangerSaid`dangerBase`dangerHurts`sightSays,
  `MOOD_ON`MOOD_COLS`MOOD_ENTRY`MOOD_GAIN`MOOD_FAR`MOOD_STRONG`MOOD_USUAL`MOOD_SAYS`moodBr`moodUsual`moodRoutes`moodOut`moodFelt`moodChose`moodLog
