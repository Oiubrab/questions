/ Trained primary weights as text, for walls.py: one line a cell, its 64 weights (8 ways in x 8 ways out)
/   q scripts/probes/export_weights.q TOP OUT < /dev/null     every weights file under TOP goes to OUT, / in its path as __
top: .z.x 0; out: .z.x 1
files: system "find ",top," -name 'weights_seed*.bin'"
{[f] w: first get hsym `$f; nm: ssr[(1+count top)_f;"/";"__"]; (hsym `$out,"/",nm,".csv") 0: {","sv string raze x} each raze w;} each files;
exit 0
