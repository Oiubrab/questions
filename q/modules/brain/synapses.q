/ Synapse module
/ 4D synapse array: rows x cols x 8 x 8
/ syns[r][c] is an 8x8 integer matrix where syns[r][c][inDir-1][outDir-1] = weight
/ Mirrors synapses_module.f90

\d .syn

MAX_STRENGTH: 2000000i
MIN_STRENGTH: 25i          / weight floor; --floor sets it (CATCH_RATE_PLAN.md)
MAX_INIT: 1000i
INIT_MIN: 25i              / lowest initial weight; fixed whatever the floor, so --floor leaves the starting brain unchanged
/ RELAXATION (the user's word, 2027-01-02; decay until then): all weights, always, fall back towards the minimum by a share of themselves, the
/ large ones most: a brain left alone returns to rest. It is the founding idea of the project; use and lessons work against it.
/ Relaxation multiplier per element per relaxation period: RELAX_LO + RELAX_SPAN*U(0,1), i.e. 0.98-0.995 (0.5-2% loss).
/ --relax-mult D scales the primary brain's loss by D (cat_mouse/config.q); these are the defaults.
RELAX_LO: 0.98
RELAX_SPAN: 0.015
/ Reward multipliers per call (Fortran's adaptive rule): reinforce REINF_MULT/STEP_MULT^steps, punish
/ PUNISH_MULT*STEP_MULT^steps, so one call's log-step grows with the steps per bar. .scale uses them too.
REINF_MULT: 1.2
PUNISH_MULT: 0.8
STEP_MULT: 0.95

/ Initialize 4D synapse array (rows x cols x 8 x 8 integer)
/ Returns nested list: rows lists, each containing cols 8x8 int matrices
init:{[nR;nC]
  / Projection f[;nC] fixes nC so inner lambda can generate fresh random matrices per row
  f:{[x;n] {`int$(INIT_MIN + (MAX_INIT - INIT_MIN) * 8 8#64?1.0)} each til n};
  f[;nC] each til nR}

/ Initialize synapse usage tracker (nR x nC x 8 x 8 boolean)
initSU:{[nR;nC]
  nR # enlist nC # enlist 8 8#0b}

/ Sparse usage is tagged so empty index lists remain distinguishable from dense masks.
emptySparseUsage:{[](1b;`int$())}
isSparseUsage:{[usage]
  if[2<>count usage; :0b];
  if[-1h<>type first usage; :0b];
  first usage}
sparseUsage:{[indices](1b;`int$distinct indices)}
addSparseUsage:{[usage;idx] (1b;asc distinct (usage 1),enlist `int$idx)}
/ (each route is listed once wherever a list is made: sparseUsage, .sync.move, the card. Making sure again cost a deep brain 1 ms a move)
usageIndices:{[usage] `int$usage 1}
indexOf:{[r;c;inDir;outDir;nC]
  cellIndex:((r*nC)+c);
  dirIndex:((inDir*8i)+outDir);
  `int$((cellIndex*64i)+dirIndex)}

/ Weights come nested (rows x columns x 8 x 8) or flat, the same numbers in one vector; every rule below takes both and gives back
/ what it was given. Flat is for big brains: unpacking a sight brain 100 columns wide took longer than the lesson itself.
/ Or they are .home.AT: the animal's own weights, wherever each of its brains lives (home.q), changed there without a copy.
COLS: 0Ni                  / a flat brain's columns
flat:{[syns] $[6h=type syns; syns; -11h=type syns; .home.weights[]; raze raze raze syns]}
nested:{[syns;nR;nC] $[(type syns) in 6 -11h; (`int$(nR;nC;8;8))#flat syns; syns]}
asWas:{[syns;new] $[6h=type syns; new; -11h=type syns; .home.replace new; (`int$(count syns;count first syns;8i;8i))#new]}

/ Every lesson ends here: routes idx (each once) get their weight times f, rounded, and no lower than lo or higher than hi
NO_LOW: neg 0Wi; NO_HIGH: 0Wi       / (a lesson that can only strengthen needn't look at the floor, nor one that weakens at the cap)
times:{[syns;idx;f;lo;hi]
  if[-11h=type syns; :.home.times[idx;f;lo;hi]];
  flat: .syn.flat syns;
  asWas[syns;@[flat;idx;:;`int$(`float$lo)|(`float$hi)&flat[idx]*f]]}
/ ... or times f and g on top: f = 1-s and g = s x (a newborn's strength) draw a route the part s of the way back to a newborn's (scrambling pain)
blend:{[syns;idx;f;g;lo;hi]
  if[-11h=type syns; :.home.blend[idx;f;g;lo;hi]];
  flat: .syn.flat syns;
  asWas[syns;@[flat;idx;:;blended[flat idx;f;g;lo;hi]]]}
blended:{[w;f;g;lo;hi] `int$(`float$lo)|(`float$hi)&g+w*f}
/ n strengths as a newborn has them, but none below the floor
newborn:{[n] MIN_STRENGTH|`int$INIT_MIN+(MAX_INIT-INIT_MIN)*n?1f}

/ Update only the indices in tagged sparse usage.
applySparseReinforce:{[syns;usage;numSteps]
  idx: usageIndices usage;
  mult: `float$REINF_MULT%STEP_MULT xexp numSteps;
  noise: 0.9 + 0.2*(count idx)?1.0;
  times[syns;idx;mult*noise;NO_LOW;MAX_STRENGTH]}
applySparseReinforceN:{[syns;usage;numSteps;calls]
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$REINF_MULT%STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noiseShape:`int$(calls;count idx);
  noise: prd noiseShape#noise;
  times[syns;idx;mult*noise;NO_LOW;MAX_STRENGTH]}
applySparsePunish:{[syns;usage;numSteps]
  idx: usageIndices usage;
  mult: `float$PUNISH_MULT*STEP_MULT xexp numSteps;
  noise: 0.9 + 0.2*(count idx)?1.0;
  times[syns;idx;mult*noise;MIN_STRENGTH;NO_HIGH]}
applySparsePunishN:{[syns;usage;numSteps;calls]
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$PUNISH_MULT*STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noiseShape:`int$(calls;count idx);
  noise: prd noiseShape#noise;
  times[syns;idx;mult*noise;MIN_STRENGTH;NO_HIGH]}
/ G.3(b) bounded log-space rewards: the same update as applySparseReinforceN/PunishN, with the
/ same RNG draws, but each synapse's total log-change is multiplied by lam. So lam=0.25 makes a
/ reward a quarter as large in log space. lam=1 calls the original update (bit-identical).
applySparseReinforceNL:{[syns;usage;numSteps;calls;lam]
  if[1f=lam; :applySparseReinforceN[syns;usage;numSteps;calls]];
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$REINF_MULT%STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noise: prd (`int$(calls;count idx))#noise;
  times[syns;idx;(mult*noise) xexp lam;NO_LOW;MAX_STRENGTH]}
applySparsePunishNL:{[syns;usage;numSteps;calls;lam]
  if[1f=lam; :applySparsePunishN[syns;usage;numSteps;calls]];
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$PUNISH_MULT*STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noise: prd (`int$(calls;count idx))#noise;
  times[syns;idx;(mult*noise) xexp lam;MIN_STRENGTH;NO_HIGH]}
/ Deterministic multiplier m scaled in log space by lam (lam=1 returns m unchanged)
scaleMult:{[m;lam] $[1f=lam; m; m xexp lam]}

/ ---- Phase D: learning that scales from the output (CONSTANT_SCALING.md §10; CATCH_RATE_PLAN.md D.2) ----
/ The same updates as above with a log-step scale per row of the brain: lamR[r] (or eR[r]) for synapses in row r
/ (row of flat index i = i div 64*cols). They draw the same random numbers as the versions above. Rows far from
/ the output get a weaker learning signal (a_r, .scale.rowSignal), so their directed steps are scaled by a_r^gamma
/ and their undirected boosts (strategic, catch boost) by a_r^(1+gamma). Hebb is not scaled.
rowOf:{[syns;idx] idx div 64*$[(type syns) in 6 -11h; COLS; count first syns]}
applySparseReinforceNR:{[syns;usage;numSteps;calls;lamR]
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$REINF_MULT%STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noise: prd (`int$(calls;count idx))#noise;
  times[syns;idx;(mult*noise) xexp lamR rowOf[syns;idx];NO_LOW;MAX_STRENGTH]}
applySparsePunishNR:{[syns;usage;numSteps;calls;lamR]
  if[calls<=0i; :syns];
  idx: usageIndices usage;
  mult: (`float$PUNISH_MULT*STEP_MULT xexp numSteps) xexp calls;
  noise: 0.9 + 0.2*(calls*count idx)?1.0;
  noise: prd (`int$(calls;count idx))#noise;
  times[syns;idx;(mult*noise) xexp lamR rowOf[syns;idx];MIN_STRENGTH;NO_HIGH]}
/ As applySparseScale and applySparseLookbackScale, with the multiplier's exponent scaled by eR[row]. A multiplier below 1
/ (a bite) stops at the floor
applySparseScaleR:{[syns;usage;mult;eR]
  idx: usageIndices usage;
  times[syns;idx;mult xexp eR rowOf[syns;idx];MIN_STRENGTH;MAX_STRENGTH]}
applySparseLookbackScaleR:{[syns;usages;mult;eR]
  allIdx:raze usageIndices each usages;
  grouped:group allIdx;
  idx:key grouped;
  nUsed:count each value grouped;
  times[syns;idx;mult xexp nUsed*eR rowOf[syns;idx];NO_LOW;MAX_STRENGTH]}

/ G.R2 policy-gradient update in log space (REINFORCE for the softmax route choice at T=1).
/ Route choice is p_s(o) = bias_o*W_s,o / sum bias*W_s for a directed state s = (cell, inDir),
/ i.e. a softmax over theta = ln W, so d ln p_s(c) / d theta_s,o = 1[o=c] - p_s(o).
/ For every used state s (flat index s*8+c records route c taken from s):
/   dtheta_s,o = eta * delta * (n_s,o - n_s * p_s(o))
/ where n_s,o = 1 if route o of s was used this bar and n_s = routes used from s. All 8 routes of
/ a used state move: chosen ones by (1-p), siblings by -p. So the row's total log-change is zero
/ (before clamping) and updates shrink as a route becomes certain. Unused states are untouched.
/ No RNG is used.
applySparsePG:{[syns;usage;bias;eta;delta]
  idx: usageIndices usage;
  if[(0=count idx)|0f=delta; :syns];
  flat: .syn.flat syns;
  st: distinct idx div 8i;                      / used directed states
  rowsIdx: (8i*st) +\: til 8i;                  / states x 8 flat indices
  W: `float$flat rowsIdx;
  bw: W *\: bias;
  p: bw % sum each bw;
  used: `float$rowsIdx in idx;                  / n_s,o
  dth: eta*delta*used - p*sum each used;
  new: .syn.MIN_STRENGTH | .syn.MAX_STRENGTH & `int$W*exp dth;
  flat: @[flat; raze rowsIdx; :; raze new];
  asWas[syns;flat]}

applySparseScale:{[syns;usage;mult]
  times[syns;usageIndices usage;mult;MIN_STRENGTH;MAX_STRENGTH]}
applySparseLookbackScale:{[syns;usages;mult]
  allIdx:raze usageIndices each usages;
  grouped:group allIdx;
  idx:key grouped;
  nUsed:count each value grouped;
  times[syns;idx;mult xexp nUsed;NO_LOW;MAX_STRENGTH]}

/ Initialize 5D synapse history buffer (histSize x nR x nC x 8 x 8 boolean)
initHist:{[histSize;nR;nC]
  histSize # enlist nR # enlist nC # enlist 8 8#0b}

initSparseHist:{[histSize] histSize#enlist emptySparseUsage[]}
denseHistToSparse:{[hist]
  sparseUsage each {where raze raze raze x} each hist}
sparseHistToDense:{[hist;nR;nC]
  {[usage;nR;nC]
    flat:(nR*nC*64)#0b;
    idx:usageIndices usage;
    flat:@[flat;idx;:;(count idx)#1b];
    shape:`int$(nR;nC;8i;8i);
    shape#flat
  }'[hist;count[hist]#nR;count[hist]#nC]}

/ History buffer slot holding bar b, seen from current bar barN with write head hi
/ (hi is the NEXT slot to be written, so bar barN-1 is at hi-1). Relies on q's
/ floored mod: -3 mod 100 is 97.
histSlot:{[hi;barN;b;histSize] `int$(hi-(barN-b)) mod histSize}

/ Bars to look back over for strategic reinforcement: bar-1, bar-2, ..., bar-scope,
/ keeping only bars >= 1 that are still in the history buffer (bars-ago < histSize)
lookbackBars:{[bar;scope;histSize]
  b: `int$(bar-1i) - til scope;
  b where (b>=1i) & (bar-b)<histSize}

/ Apply relaxation to entire synapse array: each weight times lo + span*U(0,1), floored
relaxBy:{[syns;lo;span]
  if[-11h=type syns; :.home.relax[lo;span]];
  flat: .syn.flat syns;
  noise: lo + span*(count flat)?1.0;
  updated: MIN_STRENGTH | `int$`float$flat*noise;
  asWas[syns;updated]}
relax:{[syns] relaxBy[syns;RELAX_LO;RELAX_SPAN]}

/ G.R5 two-timescale weights (REVIVAL_PLAN.md; Benna & Fusi 2016). M is the slow memory in log-weights,
/ a flat float vector in the order of .syn.flat.
/ towardsMemory: instead of W <- W*u (relaxation towards the floor), relax towards e^M: W <- e^M + (W-e^M)*d,
/ where d = 1-(1-u)*80/tauF uses today's relaxation noise u (0.98-0.995, mean loss 1.25% per period, a
/ time constant of ~80 periods), rescaled to tauF periods. Same RNG use as relax.
towardsMemory:{[syns;M;tauF]
  flat: `float$.syn.flat syns;
  u: 0.98 + 0.015*(count flat)?1.0;
  d: 1f-(1f-u)*80f%tauF;
  target: exp M;
  updated: MIN_STRENGTH | MAX_STRENGTH & `int$target+(flat-target)*d;
  asWas[syns;updated]}
/ consolidate: M moves 1/tauS of the way towards ln W (one relaxation period)
consolidate:{[syns;M;tauS] M+((log `float$.syn.flat syns)-M)%tauS}

\d .
