/ Usage (repo root): q scripts/probes/units_meeting.q --seed N [the brain's flags, --load-weights W] < /dev/null     (needs the graphics card; seconds)
/ How often do units meet in the central brain? A grown brain (flags), U units put in its top row at entrances drawn at random
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel";"steer");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state");
g: SYNC_NET; n: g`n; w: .syn.flat prim`syns; b: .card.put[g;w;til count g`groups]; cells: asc raze g`groups
mid: where cells within (COLS*CENTRAL_TOP;-1+COLS*CENTRAL_TOP+CENTRAL_ROWS); ent: (COLS*CENTRAL_TOP)+`long$raze -1_ENTRY;
one: {[u] e: n#0; e[neg[u&count ent]?ent]: 1; if[u>count ent; e[(u-count ent)?ent]: 2]; .card.lay[b;(e;7*e>0;7*e=2)@\:cells];
  r: .card.move[b;til count g`groups;STEPS_PER_BAR;STEPS_PER_BAR?.sync.P;1b;()]; p: {x[0] mid} each r 3; (sum sum each p;sum 2*sum each p=2;max sum each p)};
-1 "central cells ",string count mid;
{r: one each 20#x; -1 "units in ",(string x),": of a unit's steps in the central brain, spent together with another: ",(string 100*(sum r[;1])%sum r[;0]),"%; cells in use at most ",(string 100*(avg r[;2])%count mid),"%"} each 2 5 10 20 50 100 200 300;
exit 0
