/ Can the brain's own lessons find the mouse? Every bar a fresh scene from scripts/probes/school.py (usage there), judged as the
/ world would judge the move. Prints, for each EVERY bars, the progress a move makes towards the mouse (its cosine x its length,
/ 1 for a whole move straight at it), then for the last EVERY: the share of bars with a move, the aim of those, units out and let go
EVERY: 1000
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"trace";"kernel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
if[EYES=0; -2 "school.q needs a tape from scripts/probes/school.py"; exit 1];
mouse: {[l] "F"$last ": " vs -1_l} each 1_read0 hsym `$flagVal "--senses-from";
progress: aim: `float$(); units: gone: `int$();
{[bar;s;at]
  m: brainBar[bar;s]; t: (acos -1)*0.25*m[`dir]-at; c: $[0i<m`dist; cos t; 0n];
  progress,: 0.5*(0f^c)*m`dist; aim,: c; units,: outEnergy; gone,: barGone;
  brainHear `t`v`bar`cos`sin`dot`dist`dogCos`dogDist`blocked`wall!(`judged;1i;bar;c;$[null c;0n;sin t];c;s`dist;0n;0n;0b;0n);
  }'[`int$1+til count mouse;tapeMsgs;mouse];
l: neg[EVERY]#aim;
-1 "progress per ",(string EVERY),": ",(" " sv .Q.f[2] each avg each EVERY cut progress)," | at the end: moves ",(.Q.f[2] avg not null l),", aim ",(.Q.f[2] avg l),", units out ",(.Q.f[1] avg neg[EVERY]#units),", let go ",.Q.f[1] avg neg[EVERY]#gone;
exit 0
