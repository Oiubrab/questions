/ The brain for a world in another process (viewer plan G1.3): --external-world over a WebSocket
/ A client plays a tape over the socket; the brain must end up exactly as it does replaying the tape itself.
/ Run from repo root: q q/tests/test_socket.q

\l q/tests/harness.q

-1 "test_socket";
dir: "results/_test_socket/";
PORT: 6931
run: .t.run
read:{[f] $[()~key p: hsym `$dir,f; 0x; read1 p]}
same:{[a;b;f] (0<count read a,"/",f)&read[a,"/",f]~read b,"/",f}
/ start a brain in the background, play a tape to it, wait for both; returns (brain's exit status; client's)
play:{[out;brainFlags;clientFlags]
  system "mkdir -p ",dir,out;
  system "(env q q/programs/cat_mouse.q --external-world --port ",(string PORT)," ",brainFlags," --output-dir ",dir,out," < /dev/null > ",dir,out,"/brain.out 2>&1; echo $? > ",dir,out,"/brain.status) &";
  c: "I"$last system "env q q/programs/godot/tape_client.q --port ",(string PORT)," ",clientFlags," < /dev/null > ",dir,out,"/client.out 2>&1; echo $?";
  n: 0; while[(0=count read out,"/brain.status")&n<200; system "sleep 0.05"; n+:1];
  ("I"$first read0 hsym `$dir,out,"/brain.status";c)}
says:{[out;txt] any (read0 hsym `$dir,out,"/brain.out") like "*",txt,"*"}

run "--seed 5 --bars 400 --world rooms --blink 20:20 --distractor --record-senses ",dir,"a.tape --output-dir ",dir,"a";
run "--senses-from ",dir,"a.tape --output-dir ",dir,"replay";
.t.eq["a whole run over the socket: both sides end cleanly";play["sock";"--seed 5 --record-senses ",dir,"b.tape";"--tape ",dir,"a.tape --moves ",dir,"sock/client.moves"];0 0i];
.t.ok["over the socket and from the tape: weights and brain log are the same bytes";all same["replay";"sock"] each ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv")];
.t.ok["and the same as beside the world it was recorded in";all same["a";"sock"] each ("weights_seed5.bin";"brain_log.csv")];
.t.eq["a tape recorded over the socket holds the same messages";1_read0 hsym `$dir,"b.tape";1_read0 hsym `$dir,"a.tape"];

/ the move's direction is in angle order (0 E .. 7 NE; with the default wiring, the output slot itself): a world in
/ another process has only the schema to go by. Until 2026-12-24 q sent its internal numbering, and only q understood it
mv: .j.k each read0 hsym `$dir,"sock/client.moves";
al: ("IIIIIIII";enlist ",") 0: hsym `$dir,"sock/brain_log.csv";
.t.eq["one move message per bar, dir = the winning output slot";`int$mv@\:`dir;al`outAction];

.t.eq["--bars 100: the brain stops the run, cleanly";play["limit";"--seed 5 --bars 100";"--tape ",dir,"a.tape"];0 0i];
.t.eq["--bars 100: it lived the run's first 100 bars";read0 hsym `$dir,"limit/brain_log.csv";101#read0 hsym `$dir,"a/brain_log.csv"];

.t.eq["the world vanishes: the brain exits 1";first play["gone";"--seed 5";"--tape ",dir,"a.tape --ending vanish"];1i];
.t.ok["the world vanishes: it says so, and what it learned is saved";says["gone";"disconnected without a stop"]&same["sock";"gone";"brain_log.csv"]];
.t.eq["another schema version: refused on both sides";play["ver";"--seed 5";"--tape ",dir,"a.tape --schema 2"];1 1i];
.t.ok["another schema version: the reason is given";says["ver";"schema version"]];

fails:{[f] .t.ok[f,": exits non-zero";`failed~@[run;f," --output-dir ",dir,"bad";{`failed}]]}
fails each ("--external-world --world rooms";"--external-world --senses-from ",dir,"a.tape";"--port 5100";"--external-world --port 0";"--external-world --port 6932 --connect-timeout-s 1";"--external-world --punish-calls legacy");
system "rm -rf ",dir;
.t.done[];
