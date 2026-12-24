/ CLI flags of the world: obstacle worlds, blink, scripted policies, harder goals, layout redraws, probes
/ Run from repo root: q q/tests/test_flags_world.q

part: "flags_world";
\l q/tests/flags_common.q

-1 "test_flags_world";
/ Phase W: worlds, blinking vision and scripted baselines
WL:{[d] ("IBIBBFB";enlist ",") 0: hsym `$dir,d,"/world_log.csv"}
run "--seed 5 --bars 400 --wrap-world --blink 20:30 --output-dir ",dir,"blink";
bl: WL "blink";
.t.eq["blink: visible exactly 20 of every 50 bars";sumOf["blink";`visibleFrac];0.4];
.t.ok["blink: hidden bars give the brain no vision input";all -1i=((("IIIIII";enlist ",") 0: hsym `$dir,"blink/simulation_log.csv")`visionSlice) where not bl`visible];
.t.eq["blink: sinceSeen counts the hidden bars";bl[`sinceSeen] 20+til 31;`int$(1+til 30),0];
.t.eq["no W flag: no world_log.csv";`world_log.csv in key hsym `$dir,"a";0b];
.t.eq["summary records the default world, policy and hidden reward";(sumOf["a";`world];sumOf["a";`policy];sumOf["a";`hiddenReward]);`none`brain`none];
run "--seed 5 --bars 400 --wrap-world --policy greedy --output-dir ",dir,"greedy";
run "--seed 5 --bars 400 --wrap-world --policy random --output-dir ",dir,"rand";
.t.ok["greedy in the open world heads at the mouse (alignment > 0.9)";0.9<sumOf["greedy";`meanAlignment]];
.t.ok["random policy is near zero alignment";0.15>abs sumOf["rand";`meanAlignment]];
/ The direction reward judges a move against the mouse it was aimed at: greedy moves all count as towards,
/ catch bars included (before 2026-12-13 a catch bar was judged against the respawned mouse: 22 of 400 "away")
.t.eq["greedy: every move counts as towards the mouse, catch bars included";(sumOf["greedy";`towards];sumOf["greedy";`away]);(sumOf["greedy";`totalMoves];0i)];
.t.ok["scripted policies don't learn";(wi 0)~(get hsym `$dir,"greedy/weights_seed5.bin") 0];
.t.eq["summary records noLearning for a scripted policy";sumOf["greedy";`noLearning];1b];
run "--seed 5 --bars 400 --wrap-world --world rooms --output-dir ",dir,"rooms";
rl: ("IIIII";enlist ",") 0: hsym `$dir,"rooms/simulation_log.csv";
R: .world.tile[.world.LAYOUTS`rooms;100f];
.t.ok["rooms: the cat is never inside a wall (1-unit rounding allowance)";not any {.world.inWall[R;x;-1f]} each flip `float$rl 3 4];
.t.ok["rooms: the mouse is never inside a wall";not any {.world.inWall[R;x;-1f]} each flip `float$rl 1 2];
.t.ok["rooms: world_log.csv written";`world_log.csv in key hsym `$dir,"rooms"];
.t.ok["--world with --walled-world exits non-zero";`failed~@[run;"--seed 5 --bars 1 --world pillars --walled-world --output-dir ",dir,"w0";{`failed}]];
.t.ok["--blink 20 exits non-zero";`failed~@[run;"--seed 5 --bars 1 --blink 20 --output-dir ",dir,"w1";{`failed}]];
.t.ok["--policy xyz exits non-zero";`failed~@[run;"--seed 5 --bars 1 --policy xyz --output-dir ",dir,"w2";{`failed}]];
.t.ok["--policy with --relearn-schedule exits non-zero";`failed~@[run;"--seed 5 --policy greedy --relearn-schedule A:10 --output-dir ",dir,"w3";{`failed}]];

/ Planner baseline (W.0): shortest path around walls; in rooms it beats the straight-line greedy cat
run "--seed 5 --bars 400 --world rooms --policy planner --output-dir ",dir,"plan";
run "--seed 5 --bars 400 --world rooms --policy greedy --output-dir ",dir,"greedyR";
.t.ok["planner catches more than greedy in rooms";sumOf["plan";`catches]>sumOf["greedyR";`catches]];

/ W.5 harder goals, W.6 layout redraws, I.2 state log, I.4 lesions
run "--seed 5 --bars 400 --mice 3 --evasive --output-dir ",dir,"mice";
/ a mechanism test: pinned to the Phase R learning rule, whose seed-5 run meets the dog (about one contact in 400 bars)
run "--seed 5 --bars 400 --distractor --depth-scaling off --output-dir ",dir,"dog";
.t.eq["summary records mice, evasive, distractor defaults";(sumOf["a";`mice];sumOf["a";`evasive];sumOf["a";`distractor]);(1i;0b;0b)];
.t.eq["summary records --mice 3 --evasive";(sumOf["mice";`mice];sumOf["mice";`evasive]);(3i;1b)];
.t.ok["--distractor: the dog is met and counted";(sumOf["dog";`distractor])&0<sumOf["dog";`dogContacts]];
.t.ok["--mice 3 --evasive and --distractor change the run";(not (logOf "a")~logOf "mice")&not (logOf "a")~logOf "dog"];
/ A single evasive mouse is respawned away from the cat after a catch, not caught again at once (bug fixed
/ 2026-11-03: greedy "caught" it ~985 times per 1,000 bars). Greedy catches about 146 per 1,000 bars
/ without --evasive; a fleeing mouse can't be easier to catch than that.
run "--seed 5 --bars 400 --evasive --policy greedy --output-dir ",dir,"ev1";
run "--seed 5 --bars 400 --policy greedy --output-dir ",dir,"ev0";
.t.ok["--evasive with one mouse: no faster catching than a mouse that doesn't flee";sumOf["ev1";`catches]<=sumOf["ev0";`catches]];
run "--seed 5 --bars 200 --timing-log --output-dir ",dir,"tim";
tl: ("IF";enlist ",") 0: hsym `$dir,"tim/timing_log.csv";
.t.eq["--timing-log: one positive time per bar";(count tl;all 0<tl`micros);(200;1b)];
.t.ok["--timing-log reads the clock only: the run is unchanged";(get hsym `$dir,"tim/weights_seed5.bin")~get hsym `$dir,"a/weights_seed5.bin"];
run "--seed 5 --bars 300 --blink 20:20 --log-state --output-dir ",dir,"st";
sl: get hsym `$dir,"st/state_log.bin";
.t.eq["--log-state: one brain state (9 rows x 12) per bar";(count sl`br;count first sl`br);300 108];
.t.ok["--log-state: last-seen slice is held through hidden bars";all (sl[`lastSeen] where not sl`visible) within 0 7];
run "--seed 5 --bars 50 --no-learning --lesion 7:5 --load-weights ",dir,"a/weights_seed5.bin --output-dir ",dir,"les";
wl: (get hsym `$dir,"les/weights_seed5.bin") 0;
.t.eq["--lesion 7:5: every route into the cell is zero";{[w;d] w[7-.dirs.dr d;5-.dirs.dc d;;d]}[wl] each 1 6;2#enlist 8#0i];
.t.ok["--lesion 7:5: routes into the cell from the brain above (sight/touch) are untouched";all 0<raze wl[5;4 5 6;;]];
.t.ok["--lesion without --no-learning exits non-zero";`failed~@[run;"--seed 5 --bars 1 --lesion 7:5 --output-dir ",dir,"les0";{`failed}]];
run "--seed 5 --bars 600 --world random --layout-every 200 --output-dir ",dir,"lay";
.t.eq["--layout-every recorded";sumOf["lay";`layoutEvery];200i];
.t.ok["--layout-every without --world random exits non-zero";`failed~@[run;"--seed 5 --bars 1 --layout-every 200 --output-dir ",dir,"lay0";{`failed}]];

system "rm -rf ",dir;
.t.done[];
