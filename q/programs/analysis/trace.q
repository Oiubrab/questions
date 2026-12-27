/ Energy-lineage probe (researchNotes/CREDIT_ASSIGNMENT.md, 2026-12-13). Replays a trained brain with learning off and
/ follows every unit of energy from the vision input, through each synapse it uses, to the output slot it leaves by.
/ Question: how much of what a bar's rewards strengthen (every synapse used that bar, .syn's usage set) actually carried
/ the energy that moved the cat (the units leaving by the winning slot), and how much of that energy's path was laid
/ down in earlier bars.
/ Replays the open world as the bar loop runs it: vision overwrites its top-row cell (.brain.copyInputToTopRow), each
/ step runs the sight brain, moves its outputs into the central brain (.mod.transferIn), then runs the central brain;
/ the winning slot is the lowest slot with the largest single-step output. The meta-brain runs too (its trained weights,
/ satiety rebuilt from the run's catches, its own clock), and its output overwrites the central brain's right column at
/ the start of the next bar (.brain.applyThrottledMetaInput; pressure stays below 0.3, so all of it), as in the bar loop.
/ Each unit is tagged by where it entered: vision or meta. Approximations: no touch input (open world), no world (the
/ vision slices and catches are replayed from a real run's log), learning off. A neuron holding two units sends the one
/ that arrived last (the remaining one keeps the first arrival's label, inc0).
/ Usage: q q/programs/analysis/trace.q WEIGHTS VISION_LOG CENTRAL_ROWS STEPS BARS WARM SEED OUT_CSV LABEL < /dev/null
/   WEIGHTS: a run's weights_seed*.bin; VISION_LOG: a simulation_log.csv (the last WARM+BARS vision slices are replayed);
/   STEPS: steps per bar (12 / 21 / 29 at central rows 3 / 6 / 9); WARM bars run first so carried energy exists;
/   OUT_CSV gets one row of metrics (appended, header if new).
\l q/load.q
\l q/modules/brain/modular.q
a:.z.x
if[9>count a; -2 "usage: q q/programs/analysis/trace.q WEIGHTS VISION_LOG CENTRAL_ROWS STEPS BARS WARM SEED OUT_CSV LABEL"; exit 1]
WF:a 0; VL:a 1; CR:"J"$a 2; S:"J"$a 3; NB:"J"$a 4; WARM:"J"$a 5; SEED:"J"$a 6; OUTF:a 7; LABEL:a 8
system "S ",string SEED
.brain.hebbEnabled:0b
SR:3; IN_OFF:2; OUT_OFF:2; L:8; VLAB:7i; SLAB:7i     / modular geometry and labels (cat_mouse/config.q, params.q)
W:(get hsym `$WF) 0
/ NC: the stack's width, which is the central brain's; NCS: each brain's own; PER: its output cells a slot (in the central
/ brain one for each sense: 2 in today's 20 columns, 1 in the 12 before 2026-12-26); CAT: where sight enters the central brain
NC:count first W; NCS:`s`c!(12;NC); PER:`s`c!(1;(NC-4) div 8); CAT:.mod.entry[IN_OFF;L;PER`c;0]
if[((2*SR)+CR)<>count W; -2 "trace.q reads one sight, one touch and a central brain of CENTRAL_ROWS rows: brains from before the two eyes only"; exit 1]

/ vision slices and satiety cells to replay (satiety as the bar loop keeps it: x exp(-1/200) a bar, +1 per catch)
h:`$"," vs first read0 hsym `$VL
LG:((@[count[h]#" ";h?`visionSlice`catches`outEnergy;:;"III"]);enlist ",") 0: hsym `$VL
SATD:exp neg 1%200
satAll:{x*SATD} each 0f,-1_{[s;c] (s*SATD)+c}\[0f;deltas `float$LG`catches]
vis:(neg WARM+NB)#LG`visionSlice; satc:(neg WARM+NB)#satAll
MW:(get hsym `$WF) 1
META:.engine.initSystem[3i;5i;5i;5i;0i;0i]; META[`syns]:MW; META[`su]:.syn.emptySparseUsage[]
MSCHED:`int$deltas floor (24*1+til S)%S                       / meta cycles in each primary step (params.q META_SCHED)
if[CR<5; -2 "trace: before 2026-12-26 a central brain this short shared its rows out between the meta outputs; use that version's trace.q"; exit 1]
MOFF:.brain.metaOff[CR;5]; MLAB:8i                            / meta output -> central right column, a row each, label 8
FIXED:(enlist "1")~getenv`TRACE_FIXED                                 / TRACE_FIXED=1: no meta latch (see runBar)
side:5#0i

/ ---- brain state and unit bookkeeping (b: `s sight, `c central) ----
ROWOFF:`s`c!(0;2*SR)             / row in the stacked primary state (the touch rows sit between)
NR:`s`c!(SR;CR)
SY:`s`c!(NCS[`s]#/:SR#W;(2*SR)_W)
B:`s`c!((SR;NCS`s)#0i;(CR;NC)#0i); I0:B; I1:B
U:`s`c!((SR*NCS`s)#enlist `long$();(CR*NC)#enlist `long$())   / unit ids per cell, last = most recent arrival
nextU:0
evU:`long$(); evBar:`long$(); evSyn:`long$()               / one row per synapse use
exU:`long$(); exBar:`long$(); exSlot:`long$()              / units leaving the central brain
bornBar:`long$(); bornKind:`symbol$()                      / bar each unit entered, and from where (`v vision, `m meta)
lostU:`long$(); lostBar:`long$()                           / units destroyed (overwritten input, full transfer target)
bad:0                                                      / bookkeeping mismatches (expected 0)
newUnit:{[bar] u:nextU; `nextU set nextU+1; `bornBar set bornBar,bar; `bornKind set bornKind,KIND; u}
KIND:`v

/ One traced propagation cycle of brain b: as .brain.propagate (each neuron active at the start moves once, row-major),
/ with each move's target read from the change in energy. Returns (out;units leaving at each slot).
cycle:{[b;bar]
  nR:NR b; nC:NCS b; n:PER b; br:B b; i0:I0 b; i1:I1 b; syns:SY b; out:`int$(n*L)#0i; ro:ROWOFF b;
  act:where 0i<raze br; outU:(n*L)#enlist `long$(); k:0;
  while[k<count act;
    idx:act k; r:idx div nC; c:idx mod nC; v:br[r;c]; d1:i0[r;c]; d2:i1[r;c];
    acc:.brain.stepNeuron[nR;nC;IN_OFF;L;OUT_OFF;n*L;(br;syns;.syn.emptySparseUsage[];i0;i1;out);idx];
    nb:acc 0; no:acc 5;
    if[nb[r;c]<v;
      dB:(raze nb)-raze br; dB[idx]:0; t:where dB>0;
      tgt:$[count t; first t; -1]; slot:$[count t; -1; first where no>out];
      dR:$[tgt>=0; (tgt div nC)-r; 1]; dC:$[tgt>=0; (tgt mod nC)-c; (slot+OUT_OFF)-c];
      ch:first where (.dirs.dr=dR)&.dirs.dc=dC;
      cu:U[b;idx];
      $[count cu; [u:last cu; .[`U;(b;idx);:;-1_cu]]; [`KIND set `x; u:newUnit bar; `bad set bad+1]];
      sy:enlist (64*((ro+r)*NC)+c)+(8*d1-1)+ch;
      if[(v=2i)&d2>0i; sy,:(64*((ro+r)*NC)+c)+(8*d2-1)+ch];
      `evU set evU,(count sy)#u; `evBar set evBar,(count sy)#bar; `evSyn set evSyn,sy;
      $[tgt>=0; .[`U;(b;tgt);,;u]; outU[slot],:u]];
    br:nb; i0:acc 3; i1:acc 4; out:no; k+:1];
  .[`B;enlist b;:;br]; .[`I0;enlist b;:;i0]; .[`I1;enlist b;:;i1];
  (.trinary.HIGH&.mod.fold[n;out];raze each n cut outU)}

/ Sight outputs into the central brain's top row (as .mod.transferIn): units that don't fit are lost
transfer:{[r1;bar]
  v:r1 0; ou:r1 1; old:B[`c;0];
  t:.mod.transferIn[B`c;I0`c;I1`c;CAT;v;SLAB];
  .[`B;enlist `c;:;t 0]; .[`I0;enlist `c;:;t 1]; .[`I1;enlist `c;:;t 2];
  {[old;bar;j;us] col:CAT j; n:B[`c;0;col]-old col;
    .[`U;(`c;col);,;n#us]; if[count[us]>n; `lostU set lostU,n _ us; `lostBar set lostBar,(count[us]-n)#bar]}[old;bar]'[til L;ou];}

winBar:`long$()
runBar:{[bar;slice;sc]
  / last bar's meta output overwrites the central right column (rows MOFF..), old units there are lost
  {[bar;i;v] r:.brain.metaRows[NR`c;MOFF;5] i; if[v>0i; cl:(r*NC)+NC-1;
     if[count U[`c;cl]; `lostU set lostU,U[`c;cl]; `lostBar set lostBar,count[U[`c;cl]]#bar];
     .[`B;(`c;r;NC-1);:;v]; .[`I0;(`c;r;NC-1);:;MLAB]; `KIND set `m; .[`U;(`c;cl);:;newUnit each v#bar]]}[bar]'[til 5;side];
  `KIND set `v;
  .[`META;enlist `inp;:;.brain.satietyInput[sc;5i]];
  if[slice>=0;
    col:IN_OFF+slice;
    if[count U[`s;col]; `lostU set lostU,U[`s;col]; `lostBar set lostBar,count[U[`s;col]]#bar];
    .[`B;(`s;0;col);:;1i]; .[`I0;(`s;0;col);:;VLAB]; .[`U;(`s;col);:;enlist newUnit bar]];
  acc:`int$L#0i;
  / As the bar loop: the meta output is merged after every primary step, even one in which the meta-brain ran no cycle
  / (at more than 24 steps a bar the first step has none), and META`out holds last bar's merged output at the start of
  / the bar, so a slot that fired once is merged into every later bar (the latch, CREDIT_ASSIGNMENT.md §2). With
  / TRACE_FIXED=1 the probe merges only steps that ran a cycle: the behaviour without the latch.
  macc:5#0i; st:0;
  do[S; transfer[cycle[`s;bar];bar]; r2:cycle[`c;bar]; acc:acc|r2 0;
    {[bar;j;us] `exU set exU,us; `exBar set exBar,(count us)#bar; `exSlot set exSlot,(count us)#j}[bar]'[til L;r2 1];
    do[MSCHED st; `META set .engine.runCycle META; macc:macc|META`out]; if[(not FIXED)&0=MSCHED st; macc:macc|META`out]; st+:1];
  `side set macc; .[`META;enlist `out;:;macc];
  `winBar set winBar,$[0i<max acc; first where acc=max acc; -1];
  `tieBar set tieBar,(0i<max acc)&1<sum acc=max acc;
  `accSum set accSum,sum acc;}
tieBar:`boolean$(); accSum:`long$()            / accSum: the log's outEnergy (sum over slots of the largest step output)

t0:.z.p
runBar'[til count vis;vis;satc];
el:(.z.p-t0)%1e9

/ ---- metrics over the scored bars (after WARM, with a move) ----
nU:nextU
xB:@[nU#0N;exU;:;exBar]; xS:@[nU#0N;exU;:;exSlot]                  / each unit's exit bar and slot (null: never left)
lB:@[nU#0N;lostU;:;lostBar]
E:([] u:evU; bar:evBar; syn:evSyn)
E:update xb:xB u, xs:xS u, lb:lB u from E
E:update win:winBar bar from E
E:update cat:?[(xb=bar)&xs=win;`now;?[xb=bar;`other;?[not null xb;`later;?[not null lb;`lost;`inside]]]] from E
E:update laterWin:(cat=`later)&xs=winBar 0^xb from E
sc:where (WARM<=til count winBar)&winBar>=0
Es:select from E where bar in sc
nBars:count sc
/ share of the bar's rewarded set (distinct synapses used) that carried this bar's winning energy
perBar:select nAll:count distinct syn, nWin:count distinct syn where cat=`now by bar from Es
fSet:avg exec nWin%nAll from perBar
/ shares of the bar's synapse uses by where that energy went
cats:`now`other`later`lost`inside
fU:{[Es;c] (count select from Es where cat=c)%count Es}[Es] each cats
fLaterWin:(count select from Es where laterWin)%count Es
/ the winning energy's whole path: share laid down in earlier bars, and how many bars back
W0:select from E where (xb in sc)&(xs=winBar 0^xb)
W0:update lag:xb-bar from W0
lagShare:(count select from W0 where lag>0)%count W0
lags:asc exec lag from W0 where lag>0
pct:{[x;p] $[count x; x floor p*count x; 0N]}
/ residence: bars from entering to leaving, for units leaving in the scored bars
ux:where (not null xB)&xB in sc; res:xB[ux]-bornBar ux
/ which energy decides the move: bars where vision energy left by the winning slot, ties, the meta share of uses
kd:bornKind
winExit:([] u:exU; bar:exBar; slot:exSlot) where (exBar in sc)&exSlot=winBar exBar
fWinVision:(count distinct exec bar from winExit where `v=kd u)%nBars
fTie:avg tieBar sc
fUsesMeta:(count select from Es where `m=kd u)%count Es
visEx:select from ([] u:exU; bar:exBar; slot:exSlot) where (bar in sc)&`v=kd u
fVisAgree:(count select from visEx where slot=winBar bar)%count visEx
row:([] label:enlist `$LABEL; centralRows:CR; steps:S; bars:nBars; fSet:fSet; fNow:fU 0; fOther:fU 1; fLater:fU 2; fLaterWin:fLaterWin;
  fLost:fU 3; fInside:fU 4; lagShare:lagShare; lagMed:pct[lags;0.5]; lagP90:pct[lags;0.9]; lagMax:$[count lags; last lags; 0N];
  resMed:med res; fWinVision:fWinVision; fVisAgree:fVisAgree; fTie:fTie; fUsesMeta:fUsesMeta; outPerBar:(count exU where exBar in sc)%nBars; outEnergy:avg WARM _ accSum; logOutEnergy:avg `float$(neg NB)#LG`outEnergy; usesPerBar:(count Es)%nBars; setPerBar:avg exec nAll from perBar; bad:bad; secs:el)
$[()~key hsym `$OUTF; (hsym `$OUTF) 0: csv 0: row; [fh:hopen hsym `$OUTF; neg[fh] last csv 0: row; hclose fh]];
show row
if[count getenv`TRACE_DEBUG; system "l ",getenv`TRACE_DEBUG]
exit 0
