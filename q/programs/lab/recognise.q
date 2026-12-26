/ What a brain does with one thing alone in view (vision plan L.3; usage in scripts/probes/recognise.py). Every bar starts empty
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"trace";"kernel");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state";"brain_side");
if[EYES=0; -2 "recognise.q needs a tape from scripts/probes/recognise.py"; exit 1];
at: {[l] "F"$last ": " vs -1_l} each 1_read0 hsym `$flagVal "--senses-from";
-1 "t,at,came,gone,outs";
{[bar;s;at]
  prim[`br`inc0`inc1]: 0i*prim`br`inc0`inc1;
  brainBar[bar;s];
  -1 "," sv (string bar;string at;string sum raze s`left`right;string barGone;raze string 9i&@[8#0i;wiringAngle;:;prim`out]);
  }'[`int$1+til count at;tapeMsgs;at];
exit 0
