/ The sense tape (viewer plan G1.2): a run replayed from its own tape, with no world, gives the same brain
/ Each case records a run and replays it with the same brain flags; weights and brain logs must be the same bytes.
/ Run from repo root: q q/tests/test_tape.q

\l q/tests/harness.q
\l q/modules/brain/wire.q

-1 "test_tape";
dir: "results/_test_tape/";
run: .t.run
same:{[a;b;f] (read1 hsym `$dir,a,"/",f)~read1 hsym `$dir,b,"/",f}
BRAIN_FILES: ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv";"brain_state.csv";"synapse_state.csv";"meta_brain_state.csv")
tape:{[n] dir,n,".tape"}

/ name; the world's flags (recording only); the brain's flags (both runs)
cases: (
  ("open";"--bars 400";"");
  ("rooms";"--bars 400 --world rooms --blink 20:20";"");
  ("dog";"--bars 400 --distractor --mice 2 --evasive";"--random-tie --efference");
  ("relearn";"--relearn-schedule A:120,E180:100,FLEE:100";"--punish-calls legacy --floor 25");
  ("scripted";"--bars 300 --world pillars --policy reactive";"--no-learning"));
{[c]
  run "--seed 5 ",c[1]," ",c[2]," --record-senses ",tape[c 0]," --output-dir ",dir,c[0];
  run "--senses-from ",tape[c 0]," ",c[2]," --output-dir ",dir,c[0],"_replay";
  f: BRAIN_FILES where {[n;f] (`$f) in key hsym `$dir,n}[c 0] each BRAIN_FILES;
  .t.ok[c[0],": the recorded run wrote its brain files";all ("weights_seed5.bin";"brain_log.csv") in f];
  .t.ok[c[0],": replayed from its tape, every brain file is byte-identical";all same[c 0;c[0],"_replay"] each f]} each cases;

/ recording changes nothing; a replay writes no world files
run "--seed 5 --bars 400 --output-dir ",dir,"plain";
.t.ok["recording doesn't change the run";all same["plain";"open"] each ("weights_seed5.bin";"simulation_log.csv";"summary.csv")];
.t.eq["a replay writes no world files";(key hsym `$dir,"open_replay") inter `simulation_log.csv`summary.csv`world_log.csv;`symbol$()];
/ the check has teeth: another seed's initial weights on the same tape give another brain
run "--seed 6 --senses-from ",tape["open"]," --output-dir ",dir,"other";
.t.ok["another brain on the same senses differs";not (read1 hsym `$dir,"other/brain_log.csv")~read1 hsym `$dir,"open/brain_log.csv"];
/ part of a tape is the start of the run
run "--senses-from ",tape["open"]," --bars 150 --output-dir ",dir,"part";
.t.eq["--bars 150 on a 400-bar tape: the run's first 150 bars";read0 hsym `$dir,"part/brain_log.csv";151#read0 hsym `$dir,"open/brain_log.csv"];

/ the tape itself: a header, one senses per bar, and nothing with a position in it
t: read0 hsym `$tape "open"; m: .wire.decode each 1_t;
.t.eq["one senses message per bar";`long$sum `senses=m@\:`t;400];
.t.eq["the header has the seed";`long$(.j.k first t)`seed;5];
/ An event that arrives late (real time) credits the routes of the bar it names, not the current bar's: take a 60-bar tape
/ without events and add one at the end about bar 40; the weights that change are exactly the routes used then
L: 1_read0 hsym `$tape "open"; isS: L like "{\"t\":\"senses\"*";
quiet: 60#L where isS;
withEvent:{[n;ev]
  (hsym `$tape n) 0: (enlist first read0 hsym `$tape "open"),quiet,ev;
  run "--senses-from ",tape[n]," --depth-scaling off --output-dir ",dir,n;
  get hsym `$dir,n,"/weights_seed5.bin"};
flat:{raze raze raze x}
W0: withEvent["quiet";()];
used:{[bars] any flat each 0<W0[8] (),bars-1};      / a run shorter than the buffer keeps bar b in history slot b-1
changed:{[w] not flat[w 0]=flat W0 0};
judgedAt:{[b;c] enlist .wire.encode `t`v`bar`cos`dot`dist`dogCos`dogDist!(`judged;1i;b;c;5*c;20f;0n;0n)};
wJ: withEvent["late";judgedAt[40i;1f]];
.t.ok["a move judged 20 bars late: exactly that bar's routes are reinforced";(changed[wJ]~used 40)&all (flat[wJ 0]>flat W0 0) where used 40];
wP: withEvent["lateP";judgedAt[40i;-1f]];
.t.ok["a wrong move judged 20 bars late: only that bar's routes are punished";(any changed wP)&not any changed[wP]&not used 40];
.t.ok["(the current bar's routes differ from that bar's, so the check can fail)";not used[40]~used 60];
wA: withEvent["lateA";enlist .wire.encode `t`v`bar!(`ate;1i;40i)];
.t.ok["a catch heard 20 bars late: the 20 bars up to the catch are boosted, none after";(any changed wA)&not any changed[wA]&not used 21+til 20];

/ A person takes the cat (viewer plan D11): learning off for bars 101-200; the brain watches and its weights stand still
on:{[b] .wire.encode `t`v`on!(`learning;1i;b)};
S: L where isS;
tapeOf:{[n;ls] (hsym `$tape n) 0: (enlist first read0 hsym `$tape "open"),ls; run "--senses-from ",tape[n]," --output-dir ",dir,n; get hsym `$dir,n,"/weights_seed5.bin"};
w1: tapeOf["take1";100#S];
w2: tapeOf["take2";(100#S),(enlist on 0b),100#100_S];
.t.ok["watching: 100 bars with learning off change no weight, in either brain";(w1 0 1)~w2 0 1];
.t.ok["watching: the brain still thinks (its energy and actions go on)";200=count select from (("IIIIIIIIIFI";enlist ",") 0: hsym `$dir,"take2/brain_log.csv") where not null outAction];
.t.ok["watching: those bars leave no routes to reward later";not any raze/[w2[8] til 100]];
w3: tapeOf["take3";(100#S),(enlist on 0b),(50#100_S),(enlist on 1b),50#150_S];
.t.ok["handed back: learning goes on";not (w1 0)~w3 0];

/ --time-stretch F (viewer plan G2.8): windows counted in bars reach F times as far, and nothing else changes
run "--senses-from ",tape["open"]," --time-stretch 1 --output-dir ",dir,"stretch1";
.t.ok["--time-stretch 1 is the default brain";all same["open_replay";"stretch1"] each BRAIN_FILES];
long: 200#L where isS;
stretched:{[n;ev;f]
  (hsym `$tape n) 0: (enlist first read0 hsym `$tape "open"),long,ev;
  run "--senses-from ",tape[n]," --depth-scaling off ",f," --output-dir ",dir,n;
  get hsym `$dir,n,"/weights_seed5.bin"};
ate:{[b] enlist .wire.encode `t`v`bar!(`ate;1i;b)};
S0: stretched["s0";();"--time-stretch 5"]; S1: stretched["s1";ate 150i;"--time-stretch 5"];
.t.eq["stretched by 5, the history keeps 500 bars";count S0 8;500];
usedS:{[bars] any flat each 0<S0[8] bars-1};
chg: not flat[S1 0]=flat S0 0;
.t.ok["a catch at bar 150 boosts the 100 bars up to it, not 20";(all not chg and not usedS 51+til 100)&(sum chg)>sum chg and usedS 131+til 20];
/ strategic: with the gate open from bar 1, a route used once is reinforced as often as unstretched (its scope in
/ reference bars), but on every fifth bar only. Three catches at the end open the gate; the next bars show the rhythm
early: {[f;k] d: 100#long; e: raze ate each 98 99 100i;
  (hsym `$tape "g") 0: (enlist first read0 hsym `$tape "open"),d,e,k#100_long;
  run "--senses-from ",tape["g"]," --depth-scaling off --hebb 1 --decay-mult 0 --time-stretch ",f," --output-dir ",dir,"g";
  sum log flat (get hsym `$dir,"g/weights_seed5.bin") 0};
g5: early["5"] each 3 4 5 6;
.t.ok["stretched by 5, strategic reinforcement comes on every fifth bar";(1<g5[2]-g5 1)&(0.5>abs g5[1]-g5 0)&0.5>abs g5[3]-g5 2];
/ a brain saved unstretched goes on in a finer world, with an empty history
run "--senses-from ",tape["open"]," --time-stretch 5 --load-weights ",dir,"open/weights_seed5.bin --bars 1 --no-learning --output-dir ",dir,"finer";
.t.ok["a brain saved at one stretch loads at another";(get[hsym `$dir,"finer/weights_seed5.bin"] 0)~get[hsym `$dir,"open/weights_seed5.bin"] 0];

fails:{[n;f] .t.ok[n," exits non-zero";`failed~@[run;f," --output-dir ",dir,"bad";{`failed}]]}
fails["a tape longer than recorded (--bars 401)";"--senses-from ",tape["open"]," --bars 401"];
fails["a world flag without a world";"--senses-from ",tape["open"]," --world rooms"];
fails["a file that isn't a tape";"--senses-from README.md"];
fails["a missing tape";"--senses-from ",dir,"none.tape"];
fails["--record-senses with --shared-rng";"--seed 5 --bars 1 --record-senses ",tape["x"]," --shared-rng"];
fails["--time-stretch with the internal world";"--seed 5 --bars 1 --time-stretch 5"];
system "rm -rf ",dir;
.t.done[];
