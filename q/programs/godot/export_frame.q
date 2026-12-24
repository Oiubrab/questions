/ Viewer plan G0.3: one bar of a recorded run as JSON, for the Godot mock-up.
/   q q/programs/godot/export_frame.q RUN_DIR RECORDING BAR OUT.json < /dev/null
/ RUN_DIR: a run's output directory, run with --bars BAR so its weights are the weights at that bar.
/ RECORDING: frames from q/programs/godot/record_bars.q for at least TRAIL_BARS bars up to BAR.
/ Everything in the output is the run's real data, except what the simulator doesn't publish yet (plan §5.2: the
/ outputter's other slots, the reward brain's outputs, the rewards applied); the mock-up marks those as illustrative.
/ Run from the repo root.

\l q/load.q
\l q/modules/world/world.q

a: .z.x
if[4>count a; -2 "usage: export_frame.q RUN_DIR RECORDING BAR OUT.json"; exit 1]
RUN: a 0; REC: get hsym `$a 1; BAR: "I"$a 2; OUT: a 3

/ Settings of the export (named, not buried): the timeline's length and the rolling windows used today
TIMELINE_BARS: 1000i     / bars shown in the timeline
RATE_WINDOW: 200i        / catch-rate window (the simulator's RATE_WINDOW)
ALIGN_WINDOW: 100i       / alignment curve: rolling mean, as the old dashboard
SAT_DECAY: exp -1%200    / satiety decay a bar (the simulator's SAT_DECAY)
WHISKER: 3f              / whisker reach (the simulator's WHISKER)
FIELD: 100f
LAYOUT: `rooms           / the recorded run's --world

csv0:{[f;types] (types;enlist ",") 0: hsym `$RUN,"/",f}
sim: csv0["simulation_log.csv";"IIIIIIIIIIFIFI"]
wl: csv0["world_log.csv";"IBIBBFB"]
sm: first csv0["summary.csv";(count "," vs first read0 hsym `$RUN,"/summary.csv")#"*"]

steps: REC`steps; bars: REC`bars
stepsAt:{[b] s: steps where b=steps@\:`bar; s iasc s@\:`step}
barAt:{[b] first bars where b=bars@\:`bar}
cur: barAt BAR; before: barAt BAR-1

/ The walls, tiled so whiskers and line of sight see across the wrapped edges
R: .world.LAYOUTS LAYOUT; T: .world.tile[R;FIELD]
/ What the brain sensed comes from the start of the bar: the cat where the previous bar left it
cat0: `float$before`cat; cat: `float$cur`cat; mouse: `float$cur`mouse
whisk: `int$.world.whiskers[T;cat0;WHISKER]
seen: cat0+.vision.torDelta[cat0;mouse;FIELD]

/ Satiety at the start of BAR: decays every bar, +1 per catch (the simulator's rule), rebuilt from the catch count
caught: 0,1_0<deltas sim`catches
satAt: {[c;d] {[d;s;x] (s*d)+x}[d]/[0f;c]}[;SAT_DECAY]
satiety: SAT_DECAY*satAt (BAR-1)#caught
satCell: .brain.satietyCell satiety

/ The timeline: the last TIMELINE_BARS bars
i0: 0|BAR-TIMELINE_BARS; idx: i0+til BAR-i0
rate: (RATE_WINDOW msum caught) idx
al: 0f^sim`alignment; aw: ALIGN_WINDOW msum not null sim`alignment
alignRoll: ((ALIGN_WINDOW msum al)%1|aw) idx

/ Route map from the weights at BAR: per cell, the sharpest route and its direction (q/programs/viz/viz_server.q)
W: get hsym `$RUN,"/",first {x where x like "weights_seed*.bin"} string key hsym `$RUN
routes: raze {[syns;r] {[syns;r;c] s: .dirs.vBias*`float$sum syns[r;c]; p: s%sum s;
  `row`col`sharp`dom!(r;c;max p;first idesc p)}[syns;r] each til count syns 0}[W 0] each til count W 0

frame: `schema`run`world`bar`brain`timeline`routes!(
  1;
  `seed`world`bars`catches`meanAlignment!(sm`seed;string LAYOUT;BAR;sum caught til BAR;avg sim[`alignment] til BAR);
  `field`walls`catEnd`catStart`mouse`mouseSeen`visible`sinceSeen`blocked`caught`whiskers`slice`trailCat`trailMouse!(
    FIELD; flip R; cat; cat0; mouse; seen; wl[`visible] BAR-1; wl[`sinceSeen] BAR-1; wl[`blocked] BAR-1;
    wl[`caught] BAR-1; whisk; cur`slice;
    {`float$x`cat} each bars where (bars@\:`bar) within (BAR-60;BAR);
    {`float$x`mouse} each bars where (bars@\:`bar) within (BAR-60;BAR));
  `action`moveDist`alignment`catches`satiety`satCell`energy`pressure!(
    cur`action; sim[`moveDist] BAR-1; cur`align; cur`catches; satiety; satCell; sim[`brainEnergy] BAR-1; cur`pressure);
  `steps`prevSteps`rows`cols`senseRows`metaRows`metaCols`inOff`outOff!(
    {`br`mbr!(x`br;x`mbr)} each stepsAt BAR; {`br`mbr!(x`br;x`mbr)} each stepsAt BAR-1;
    9;12;3;3;5;2;2);
  `bars`rate`align`visible`caught`blocked!(1+idx; rate; alignRoll; wl[`visible] idx; caught idx; wl[`blocked] idx);
  routes)

(hsym `$OUT) 0: enlist .j.j frame
-1 "export_frame: bar ",(string BAR)," -> ",OUT;
exit 0
