/ cat_mouse.q part: the brain for a world in another process (--external-world; viewer plan G1.3)
/ Loaded by q/programs/cat_mouse.q. Serves a WebSocket on PORT, on this machine only; the world
/ connects and they exchange the messages of researchNotes/BRAIN_WORLD_INTERFACE.md §2 as JSON:
/   world: hello            brain: hello, ready (the first request for senses)
/   world: senses           brain: one bar, then move (which is also the request for the next senses)
/   world: ate, bitten, judged    the brain learns; no answer
/   world: learning (on or off)   the brain learns, or only watches (a person has the cat)
/   world: watch (on or off)      after each move the brain also sends `state`, what every brain held at every step (.watch)
/                                 and, every so many bars, `routes`: what it has learned
/   world: look (part, cell)      the brain answers with `routes`, which holds that cell's synapses from then on
/   world: stop             brain: writes its files and exits 0
/ With --bars N the brain says stop itself when senses arrive after bar N. If the world vanishes without a stop, the
/ brain writes its files, says so and exits 1; a message it can't use, or an error of its own, ends the run with exit 1.
/ There is nothing to loop over: q hands each message to .z.ws once this file has loaded.

world: 0Ni        / the world's connection, once it has said hello
bar: 0i
say:{[m] neg[world] .wire.encode m}
sayRoutes:{[] say .watch.routes[bar;.syn.nested[prim`syns;ROWS;COLS];metaBr`syns]}
/ write the brain's files and leave; `code` is the exit status
finish:{[code] if[(.watch.on) & not null world; sayRoutes[]; neg[world][]]; world:: 0Ni; part "brain_outputs"; exit code}

onHello:{[m]
  world:: .z.w;
  -1 "The world connected";
  say `t`v`brain!(`hello;.wire.VERSION;`seed`architecture`senseRows`senseCols`centralRows`centralCols`cols`stepsPerBar`wiring`learning`bars`satEdges`grid!
    (userSeed;$[MODULAR;`modular;`single];$[MODULAR;SENSE_ROWS;0i];SENSE_COLS;$[MODULAR;CENTRAL_ROWS;ROWS];CENTRAL_COLS;COLS;STEPS_PER_BAR;wiringAngle;not noLearning;MAX_BARS_ARG;.brain.SAT_EDGES;
     `inOff`inLen`outOff`outLen`moveLen`sightCols`touchCols`rewardRows`rewardCols`rewardEntry`rewardInto`eyes`senses!(IN_OFF;IN_LEN;OUT_OFF;OUT_LEN;MOVE_LEN;SIGHT_COLS;TOUCH_COLS;META_ROWS;META_COLS;META_ENTRY;.brain.metaRows[$[MODULAR;CENTRAL_ROWS;ROWS];META_INPUT_OFFSET;META_COLS];EYES;
     / with whole eyes: each sense brain, where it is in the stack, and which columns its cells enter and leave by
     $[EYES>0; {[k] `rows`cols`top`inLen`outs`entry!(SENSE_ROWS;SENSE_WIDTHS k;SENSE_TOPS k;$[k<EYES;SIGHT_LEN;8i];OUTS k;ENTRY k)} each til SENSE_BRAINS; ()])));
  say `t`v!(`ready;.wire.VERSION)}

onSenses:{[s]
  if[bar>=MAX_BARS_ARG|0Wi*null MAX_BARS_ARG;
    -1 "Bar limit reached (",(string bar),")"; say `t`v!(`stop;.wire.VERSION); neg[world][]; finish 0];
  bar+:1i;
  barT0: .z.p;
  m: takeSenses[bar;s];
  us: 1e-3*`long$.z.p-barT0;
  / fromTick: the snapshot this move was decided on; brainUs: how long the brain took (plan §4.1)
  say m,`fromTick`brainUs!(s`tick;us);
  if[timingLog; barMicros,: us];
  / after the move, so that watching never delays it
  if[.watch.on; say .watch.message[`bar`out`rewardOut`slot`made`heading`dist`scope`magnitude!(bar;prim`out;metaBr`out;outAction;$[STEER=`average; `int$where 0<prim`out; enlist outAction];heading;moveDist;temporalScope;magnitude);((prim`su) 1;(metaBr`su) 1)];
    if[$[0<.watch.every; 0i=bar mod .watch.every; 0b]; sayRoutes[]]];
  if[0i=bar mod 1000i; -1 "Progress: ",string bar]}

onMessage:{[x]
  t: `$.wire.parse0[x]`t;
  if[t=`hello; if[not null world; '"a second hello"]; :onHello x];
  if[not .z.w=world; '"the first message must be hello"];
  if[t=`stop; -1 "The world stopped the run after ",(string bar)," bars"; finish 0];
  m: .wire.decode x;
  / not senses and not events: these never reach the brain
  if[t=`watch; .watch.on: m`on; .watch.every: m`every; .watch.lessons: (); if[.watch.on; sayRoutes[]]; :()];
  if[t=`look; .watch.part: m`part; .watch.cell: m`cell; sayRoutes[]; :()];
  $[t=`senses; onSenses m; hear m]}

.z.ws:{[x]
  if[(not null world) & not .z.w=world; -2 "A second world tried to connect; refused"; hclose .z.w; :()];
  .Q.trp[onMessage;x;{[e;bt]
    -2 "The run ended on an error: ",e,"\n",.Q.sbt bt;
    neg[.z.w] .j.j `t`v`why!(`error;.wire.VERSION;e); neg[.z.w][]; exit 1}]}
.z.wc:{[h] if[h=world; -2 "The world disconnected without a stop, after ",(string bar)," bars; saving what the brain learned"; finish 1]}
/ the port is for the world only: no q commands from other processes
.z.pg:.z.ps:{[x] '"this port only speaks to the world (WebSocket)"}
.z.ph:{[x] .h.hn["404 Not Found";`txt;"this port only speaks to the world (WebSocket)"]}

/ port 0: q takes a free one itself, in one step, so that no other process can slip in; the world reads which from this line
@[system;"p 127.0.0.1:",$[PORT=0i; "0W"; string PORT];{[e] -2 "Cannot listen on port ",(string PORT)," (",e,"): is another brain running?"; exit 1}];
-1 "Listening for the world on port ",string system "p";
/ checked every second against a deadline (q's timer also fires as soon as it is set)
if[CONNECT_TIMEOUT_S>0;
  connectBy: .z.p+`timespan$1000000000*CONNECT_TIMEOUT_S;
  .z.ts:{[x]
    if[not null world; system "t 0"; :()];
    if[.z.p>connectBy; -2 "No world connected within ",(string CONNECT_TIMEOUT_S)," s"; exit 1]};
  system "t 1000"];
