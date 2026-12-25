/ Viewer plan G0.2 spike: a stand-in brain for the Godot world, over WebSocket (JSON).
/ Whenever it is free it asks for senses (its move is the request; after "hello" it sends "ready"), the world
/ answers with its newest snapshot, the brain "thinks" for one bar's worth of time and sends a move stamped with
/ the bar and the snapshot's tick. The world never waits for it, and snapshots can't queue up behind a busy brain
/ (pushing one every tick did: q handed them over oldest first, so a slow brain fell further and further behind).
/ Run from the repo root (scripts/godot/spike.sh starts both sides):
/   q q/programs/godot/spike_brain.q -p 5100 [--work-us N | --work-from timing_log.csv]
/ Flags:
/   -p PORT            the port the world connects to (q's own flag)
/   --work-us N        each bar takes N microseconds (default 0: answer at once)
/   --work-from FILE   each bar takes the time of the next bar in a --timing-log file (cycled), so the stand-in
/                      thinks as long as the real brain did
/ The brain exits when the world sends "stop" or disconnects.

args: .z.x
KNOWN: ("--work-us";"--work-from")
bad: (args where args like "--*") except KNOWN
if[count bad; -2 "Unknown flag(s): ",", " sv bad; exit 1]
flagVal:{[f] i: first where args like f; $[null i; ""; args i+1]}
if[null system "p"; -2 "spike_brain: give a port with -p"; exit 1]

WORK_US: $[count flagVal "--work-us"; "J"$flagVal "--work-us"; 0j]
WORK: $[count f: flagVal "--work-from"; `long$(("IF";enlist ",") 0: hsym `$f)`micros; `long$()]

bar: 0j
received: 0j
world: 0Ni          / the world's connection handle

/ Busy-wait us microseconds: the stand-in for one bar of propagation and learning
think:{[us] e: .z.p+`timespan$1000*us; while[.z.p<e; ]}

.z.ws:{[x]
  m: .j.k x; world:: .z.w;
  $[m[`t]~"senses"; [received+:1; runBar m];
    m[`t]~"hello";  [neg[.z.w] .j.j `t`v`brain!("hello";1;`work`workUs!($[count WORK;"replay";"fixed"];WORK_US));
                     neg[.z.w] .j.j `t`v!("ready";1)];
    m[`t]~"stop";   [-1 "spike_brain: stop after ",(string bar)," bars, ",(string received)," snapshots"; exit 0];
    -2 "spike_brain: unknown message ",x]}

/ One bar on the snapshot s; the move it sends is also the request for the next snapshot
runBar:{[s]
  t0: .z.p;
  think $[count WORK; WORK bar mod count WORK; WORK_US];
  bar+:1;
  / a dummy decision: head for the lit vision column (the move format is the real one)
  d: $[0<=v: `long$s`vision; v; `long$bar mod 8];
  neg[world] .j.j `t`v`bar`fromTick`dir`dist`brainUs!("move";1;bar;`long$s`tick;d;1;1e-3*`long$.z.p-t0)}

.z.wc:{[h] if[h=world; -1 "spike_brain: world disconnected after ",(string bar)," bars"; exit 0]}

-1 "spike_brain: listening on port ",(string system "p"),$[count WORK; ", replaying ",(string count WORK)," bar times"; ", ",(string WORK_US)," us a bar"];
