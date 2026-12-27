/ A stand-in for the Godot world (viewer plan G1.3): plays a sense tape to the brain over its WebSocket, in lockstep
/ The brain (cat_mouse.q --external-world) asks for senses with each move; this sends the events the tape has for that bar,
/ then the next senses, word for word as recorded. Used by test_socket.q; also a way to try the brain without Godot.
/ Run from the repo root:
/   q q/programs/godot/tape_client.q --tape FILE [--port N] [--ending stop|vanish] [--schema N] < /dev/null
/ Flags:
/   --tape FILE        a tape written by --record-senses
/   --port N           the brain's port (default 5100, as the brain's)
/   --ending E         after the last bar: stop (say stop; default) or vanish (disconnect without a word)
/   --hang-up on|off   hang up on the brain's stop (default), or leave that to the brain, which waits --goodbye-s
/   --states FILE      watch the brain: ask for its state messages and write them, one a line
/   --every N          ... and what it has learned every N bars (default 100), with the synapses of cell --cell N (default 25)
/   --moves FILE       write the move messages the brain sends, one a line
/   --schema N         the schema version to claim in hello (default: the real one; another is refused by the brain)
/   --connect-ms N     how long to keep trying to reach the brain (default 5000)
/ Exits 0 when the run ended as it should, 1 when the brain refused, failed or disappeared.

\l q/modules/brain/wire.q
args: .z.x
KNOWN: ("--tape";"--moves";"--states";"--every";"--cell";"--port";"--ending";"--hang-up";"--schema";"--connect-ms")
bad: (args where args like "--*") except KNOWN
if[count bad; -2 "Unknown flag(s): ",", " sv bad; exit 1]
flagVal:{[f;d] i: first where args like f; $[null i; d; args i+1]}
PORT: "I"$flagVal["--port";"5100"]; ENDING: `$flagVal["--ending";"stop"]
HANG_UP: "on"~flagVal["--hang-up";"on"]
EVERY: "I"$flagVal["--every";"100"]; CELL: "I"$flagVal["--cell";"25"]
SCHEMA: "I"$flagVal["--schema";string .wire.VERSION]; CONNECT_MS: "J"$flagVal["--connect-ms";"5000"]
if[not ENDING in `stop`vanish; -2 "--ending must be stop or vanish"; exit 1]

/ the tape in blocks: one senses line and the events that followed it
lines: 1_read0 hsym `$flagVal["--tape";""]
blocks: (where lines like "{\"t\":\"senses\"*") cut lines
sent: 0; ending: 0b
MOVES: flagVal["--moves";""]
if[count MOVES; (hsym `$MOVES) 0: (); movesH: neg hopen hsym `$MOVES]

STATES: flagVal["--states";""]
if[count STATES; (hsym `$STATES) 0: (); statesH: neg hopen hsym `$STATES]

next1:{[]
  if[sent>0; {neg[h] x} each 1_blocks sent-1];           / what the last move led to
  if[sent=count blocks;
    ending:: 1b;
    -1 "tape_client: played ",(string sent)," bars";
    if[ENDING=`vanish; neg[h][]; hclose h; exit 0];
    neg[h] .wire.encode `t`v!(`stop;.wire.VERSION); :()];
  neg[h] first blocks sent; sent+:1}

.z.ws:{[x]
  m: .j.k x; t: `$m`t;
  if[(t=`move)&count MOVES; movesH x];
  if[t in `state`routes; if[count STATES; statesH x]; :()];
  if[(t=`ready)&count STATES; neg[h] .wire.encode `t`v`on`every!(`watch;.wire.VERSION;1b;EVERY);
    neg[h] .wire.encode `t`v`part`cell!(`look;.wire.VERSION;0i;CELL)];
  $[t in `ready`move; next1[];
    t=`hello; -1 "tape_client: the brain says ",.Q.s1 m`brain;
    t=`stop; [if[not ending; -1 "tape_client: the brain stopped after ",(string sent-1)," bars"]; ending:: 1b; if[HANG_UP; hclose h; exit 0]];     / the last thing it says
    t=`error; [-2 "tape_client: the brain refused: ",m`why; exit 1];
    -2 "tape_client: unknown message ",x]}
.z.wc:{[x] $[ending; exit 0; [-2 "tape_client: the brain disconnected"; exit 1]]}

system "p 0W";      / q leaves when stdin ends unless it is listening on something; any free port will do
connect:{[] @[{first (`$":ws://127.0.0.1:",string PORT) "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"};::;0Ni]}
t0: .z.p
while[(null h: connect[]) & (`long$.z.p-t0)<1000000*CONNECT_MS; system "sleep 0.05"]
if[null h; -2 "tape_client: no brain on port ",string PORT; exit 1]
neg[h] .j.j `t`v`world!(`hello;SCHEMA;(enlist `source)!enlist "tape")
