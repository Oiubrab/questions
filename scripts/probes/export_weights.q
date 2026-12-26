/ The trained weights of results/fe_final as text, for whisker_routes.py: mkdir -p DIR/w; OUT=DIR/w q scripts/probes/export_weights.q < /dev/null
g:{[d;i] w:get hsym `$"results/fe_final/new/",d,"/s",(string i),"/weights_seed",(string i),".bin";
  (hsym `$(getenv`OUT),"/",d,"_",(string i),".csv") 0: {","sv string raze x} each raze w 0;}
{g[x] each 65+til 16} each ("b6m1d0";"b6m3d1";"walls_come")
