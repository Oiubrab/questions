/ Viewer plan G0.3: record the viewer stream (--viz-port) for a range of bars, for the mock-up's real data.
/ Stands in for q/programs/viz/viz_server.q: it answers the same two calls the simulator makes.
/   q q/programs/godot/record_bars.q -p PORT --from A --to B --out FILE
/   q q/programs/cat_mouse.q --internal-world ... --viz-port PORT < /dev/null
/ Writes FILE (q binary, `set`): steps (bar step br mbr: every step's stacked primary energy and reward-brain energy)
/ and bars (bar mouse cat slice energy action catches align pressure). Exits when the simulator disconnects.

args: .z.x
KNOWN: ("--from";"--to";"--out")
bad: (args where args like "--*") except KNOWN
if[count bad; -2 "Unknown flag(s): ",", " sv bad; exit 1]
flagVal:{[f] i: first where args like f; $[null i; ""; args i+1]}
FROM: "I"$flagVal "--from"; TO: "I"$flagVal "--to"; OUT: flagVal "--out"
if[(null FROM)|(null TO)|0=count OUT; -2 "record_bars: give --from, --to and --out"; exit 1]
if[null system "p"; -2 "record_bars: give a port with -p"; exit 1]

/ Frames are kept as lists of dictionaries: the stream's values are matrices and lists, not table columns
steps: ()
bars: ()
sim: 0Ni   / the simulator's handle; closing the console (stdin) also calls .z.pc, which must be ignored

.viz.onStep:{[bar;step;b;m] sim:: .z.w; if[bar within FROM,TO; steps,: enlist `bar`step`br`mbr!(bar;step;b;m)]}
.viz.onBar:{[bar;mouse;cat;rest]
  if[bar within FROM,TO; bars,: enlist (`bar`mouse`cat!(bar;mouse;cat)),`slice`energy`action`catches`align`pressure!rest]}

/ When the simulator disconnects (its run is over), write the frames and stop
.z.pc:{[h] if[not h~sim; :()]; (hsym `$OUT) set `steps`bars!(steps;bars);
  -1 "record_bars: ",(string count steps)," steps, ",(string count bars)," bars -> ",OUT; exit 0}
-1 "record_bars: listening on port ",(string system "p"),", bars ",(string FROM),"-",string TO;
