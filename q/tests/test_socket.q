/ The brain for a world in another process (viewer plan G1.3): --external-world over a WebSocket
/ A client plays a tape over the socket; the brain must end up exactly as it does replaying the tape itself.
/ Run from repo root: q q/tests/test_socket.q

\l q/tests/harness.q
\l q/modules/brain/trinary.q
\l q/modules/brain/wire.q
\l q/modules/brain/directions.q

-1 "test_socket";
dir: "results/_test_socket/";
PORT: 6931
run: .t.run
read:{[f] $[()~key p: hsym `$dir,f; 0x; read1 p]}
same:{[a;b;f] (0<count read a,"/",f)&read[a,"/",f]~read b,"/",f}
/ start a brain in the background, play a tape to it, wait for both; returns (brain's exit status; client's)
play:{[out;brainFlags;clientFlags]
  system "mkdir -p ",dir,out;
  system "(env q q/programs/cat_mouse.q --external-world --port ",(string PORT)," --receptors 16 ",.t.small[brainFlags],brainFlags," --output-dir ",dir,out," < /dev/null > ",dir,out,"/brain.out 2>&1; echo $? > ",dir,out,"/brain.status) &";
  c: "I"$last system "env q q/programs/godot/tape_client.q --port ",(string PORT)," ",clientFlags," < /dev/null > ",dir,out,"/client.out 2>&1; echo $?";
  n: 0; while[(0=count read out,"/brain.status")&n<200; system "sleep 0.05"; n+:1];
  ("I"$first read0 hsym `$dir,out,"/brain.status";c)}
says:{[out;txt] any (read0 hsym `$dir,out,"/brain.out") like "*",txt,"*"}

run "--seed 5 --senses-from ",.t.ROOMS," --output-dir ",dir,"replay";
.t.eq["a whole run over the socket: both sides end cleanly";play["sock";"--seed 5 --record-senses ",dir,"b.tape";"--tape ",.t.ROOMS," --moves ",dir,"sock/client.moves"];0 0i];
.t.ok["over the socket and from the tape: weights and brain log are the same bytes";all same["replay";"sock"] each ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv")];
.t.eq["another, in today's world";play["today";"--seed 7 --record-senses ",dir,"b.tape";"--tape ",.t.WALLS];0 0i];
.t.eq["a tape recorded over the socket holds the same messages";.wire.decode each 1_read0 hsym `$dir,"b.tape";.wire.decode each 1_read0 hsym `$.t.WALLS];

/ the move's direction is in angle order (0 E .. 7 NE; with the default wiring, the output slot itself): a world in
/ another process has only the schema to go by. Until 2026-12-24 q sent its internal numbering, and only q understood it
mv: .j.k each read0 hsym `$dir,"sock/client.moves";
al: ("IIIIIIIF";enlist ",") 0: hsym `$dir,"sock/brain_log.csv";
near8:{`int$(floor 0.5+x) mod 8}
.t.eq["one move message per bar, near the slot it is logged under";near8 mv@\:`dir;al`outAction];

/ with another wiring the slots drive other directions: grid wiring's slot s is .dirs direction s, sent in angle order
play["grid";"--seed 5 --bars 50 --wiring grid";"--tape ",.t.ROOMS," --moves ",dir,"grid/client.moves"];
mg: .j.k each read0 hsym `$dir,"grid/client.moves";
ag: ("IIIIIIIF";enlist ",") 0: hsym `$dir,"grid/brain_log.csv";
.t.eq["--wiring grid: the slot's direction in angle order is sent";near8 50#mg@\:`dir;`int$.dirs.ANGLE_ORDER?ag`outAction];

/ watching the brain (viewer plan G4.1): the same run with every step sent to the world is the same brain
.t.eq["a watched run ends cleanly";play["watched";"--seed 5";"--tape ",.t.ROOMS," --states ",dir,"watched/states"];0 0i];
.t.ok["watching changes nothing the brain does or learns";all same["sock";"watched"] each ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv")];
st: .j.k each read0 hsym `$dir,"watched/states";
/ a brain too large to show every step of every bar gets fewer pictures: here 2 a bar, every other bar
play["thin";"--seed 5 --watch-cells 2000 --watch-pictures 2";"--tape ",.t.ROOMS," --states ",dir,"thin/states"];
.t.ok["a brain shown in part is the same brain, too";all same["sock";"thin"] each ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv")];
th: .j.k each read0 hsym `$dir,"thin/states"; th: th where (th@\:`t)~\:"state";
isRoutes: (st@\:`t)~\:"routes"; ro: st where isRoutes; st: st where not isRoutes;
/ what it has learned, on screen, is what the weights file says in the end (G5.1), by the old viewer's own formula
sw: first w: get hsym `$dir,"watched/weights_seed5.bin";
rf: raze {[c] s: .dirs.vBias*`float$sum c; enlist (max p;first idesc p: s%sum s)} each raze sw;
sh: 8 cut 1e-4*(last ro)`share;
.t.eq["routes come when asked for, every 100 bars, and at the end";`int$ro@\:`bar;0 0 100 200 300 400 400i];
.t.ok["the last route map is that of the saved weights: sharpness";all 1e-4>abs (max each sh)-rf[;0]];
.t.ok["... and the dominant route of every cell";all {[p;d] p[d]>=max[p]-1e-4}'[sh;rf[;1]]];
.t.eq["the cell looked into shows its 64 synapses";`long$(last ro)`synapses;`long$raze raze[sw] 25];
.t.ok["its mean log-weight, too";1e-3>abs (1e-3*((last ro)`level) 25)-avg log `float$raze raze[sw] 25];
.t.ok["learning shows: some cells' levels moved";any (ro[1]`level)<>(last ro)`level];
.t.eq["one state message per bar, naming its bar";`int$st@\:`bar;al`bar];
.t.eq["it names the slot nearest to the move";`int$st@\:`slot;al`outAction];
en: {sum each "J"$/:'x`energy} each st;
.t.eq["18 steps, 20x100 cells each";distinct {(count x`energy;count first x`energy;count first x`reward)} each st;enlist 18 2000 15];
.t.eq["what left the speed brain, by pace, comes to what the pace was made of";{t: sum "J"$/:/:x`speedLeft; sum each t (til count t) value group (til count t) mod 8} each st;"J"$" " vs/:(("IIIIIIIFFF**";enlist ",") 0: hsym `$dir,"sock/brain_log.csv")`paces];
.t.eq["the last step's energy is the energy the brain logged";last each en;`long$al`brainEnergy];
at: `long$th@\:`at;
.t.ok["shown in part: every other bar, two pictures, the last step's among them, each as in the whole picture";
  (17=min last each at)&(1<count distinct at)&((th@\:`energy)~(st where 0=(`long$st@\:`bar) mod 2)[;`energy]@'at)];
/ from step to step the primary side only loses what left the speed brain and the direction brain (all that leaves the central brain enters one of them) and units
/ with nowhere to land; without the units a sight brain lets go, which the message doesn't count
play["kept";"--seed 5 --let-go off --bars 200";"--tape ",.t.ROOMS," --states ",dir,"kept/states"];
sk: .j.k each read0 hsym `$dir,"kept/states"; sk: sk where (sk@\:`t)~\:"state"; ek: {sum each "J"$/:'x`energy} each sk;
.t.ok["energy is conserved from step to step on screen, too";all {[s;e]
  o: (sum each "J"$/:'s`speedLeft)+sum each "J"$/:'s`directionLeft; l: `long$s`lost; (1_deltas e)~neg (1_o)+1_deltas l}'[sk;ek]];
.t.ok["the routes used are the brain's (inside 20x100 cells x 64 routes)";all {all (x`used) within 0 127999} each st];
.t.ok["lessons are reported";all ("reinforce";"punish") in raze {first each x`lessons} each st];

.t.eq["--bars 100: the brain stops the run, cleanly";play["limit";"--seed 5 --bars 100";"--tape ",.t.ROOMS];0 0i];
.t.eq["--bars 100: it lived the run's first 100 bars";read0 hsym `$dir,"limit/brain_log.csv";101#read0 hsym `$dir,"replay/brain_log.csv"];

/ (until 2026-12-27 the brain hung up as soon as its files were written, and a world busy just then lost the last map)
t0: .z.p; .t.eq["a world that never hangs up: the brain leaves by itself";play["stays";"--seed 5 --bars 50 --goodbye-s 2";"--hang-up off --tape ",.t.ROOMS];0 0i];
.t.ok["... after --goodbye-s, having waited for it";says["stays";"didn't hang up"]&2000000000<`long$.z.p-t0];
.t.ok["a world that hangs up isn't waited for";not says["limit";"didn't hang up"]];

.t.eq["the world vanishes: the brain exits 1";first play["gone";"--seed 5";"--tape ",.t.ROOMS," --ending vanish"];1i];
play["gone2";"--seed 5";"--tape ",.t.ROOMS," --ending vanish --states ",dir,"gone2/states"];
.t.ok["... also while somebody watches the brain";same["sock";"gone2";"brain_log.csv"]];
.t.ok["the world vanishes: it says so, and what it learned is saved";says["gone";"disconnected without a stop"]&same["sock";"gone";"brain_log.csv"]];
.t.eq["another schema version: refused on both sides";play["ver";"--seed 5";"--tape ",.t.ROOMS," --schema 2"];1 1i];
.t.ok["another schema version: the reason is given";says["ver";"schema version"]];

fails:{[f] .t.ok[f,": exits non-zero";`failed~@[run;f," --output-dir ",dir,"bad";{`failed}]]}
fails each ("--external-world --world rooms";"--external-world --senses-from ",.t.ROOMS;"--port 5100";"--external-world --port 70000";"--external-world --port 6932 --connect-timeout-s 1";"--external-world --punish-calls legacy");
system "rm -rf ",dir;
.t.done[];
