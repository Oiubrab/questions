/ The sense tape (viewer plan G1.2): a brain run from recorded senses, and events that arrive late
/ That a tape gives the brain it was recorded from is checked with the Godot world and a real brain in godot/tests/run_sim_tests.gd.
/ Run from repo root: q q/tests/test_tape.q

\l q/tests/harness.q
\l q/modules/brain/wire.q

-1 "test_tape";
dir: "results/_test_tape/";
run: .t.run
same:{[a;b;f] (read1 hsym `$dir,a,"/",f)~read1 hsym `$dir,b,"/",f}
BRAIN_FILES: ("weights_seed5.bin";"weights_seed5.bin#";"brain_log.csv";"depth_log.csv")
tape:{[n] dir,n,".tape"}

/ (updated on 2026-12-25, -26 and -27 with the brain, see test_golden.q; run_sim_tests.gd compares a live brain with its tape)
/ the brain's log on each tape (that a brain beside its world writes the same: run_sim_tests.gd, test_socket.q); weights: test_golden.q
/ 2026-12-27: verified first that --output-brains series --pull-credit sum gives the digests of before (rooms: with --wall-credit union too; the
/ wall's bug fix of that day had changed it, and this file hadn't followed)
beside: `OPEN`ROOMS`RELEARN!("5ff5aa9e8b08288b64443a576a88e20c";"e765fdaec5eaf66d642f1bb85abf6239";"b1bc59ba729ed05f83aa001146d39e89");
{[k]
  run "--senses-from ",(.t k)," --output-dir ",d: dir,string k;   / the brain of then
  .t.eq["what the brain does on a recording: ",.t k;raze string md5 "c"$read1 hsym `$d,"/brain_log.csv";beside k]} each key beside;
/ the check has teeth: another seed's initial weights on the same tape give another brain
run "--seed 6 --senses-from ",.t.OPEN," --output-dir ",dir,"other";
.t.ok["another brain on the same senses differs";not (read1 hsym `$dir,"other/brain_log.csv")~read1 hsym `$dir,"OPEN/brain_log.csv"];
/ part of a tape is the start of the run
run "--senses-from ",.t.OPEN," --bars 150 --output-dir ",dir,"part";
.t.eq["--bars 150 on a 400-bar tape: the run's first 150 bars";read0 hsym `$dir,"part/brain_log.csv";151#read0 hsym `$dir,"OPEN/brain_log.csv"];

/ the tape itself: a header, one senses per bar, and nothing with a position in it
t: read0 hsym `$.t.OPEN; m: .wire.decode each 1_t;
.t.eq["one senses message per bar";`long$sum `senses=m@\:`t;400];
.t.eq["the header has the seed";`long$(.j.k first t)`seed;5];
/ An event that arrives late (real time) credits the routes of the bar it names, not the current bar's: take a 60-bar tape
/ without events and add one at the end about bar 40; the weights that change are exactly the routes used then
L: 1_read0 hsym `$.t.OPEN; isS: L like "{\"t\":\"senses\"*";
quiet: 60#L where isS;
withEvent:{[n;ev;f]
  (hsym `$tape n) 0: (enlist first read0 hsym `$.t.OPEN),quiet,ev;
  run "--senses-from ",tape[n]," --depth-scaling off ",f," --output-dir ",dir,n;
  get hsym `$dir,n,"/weights_seed5.bin"};
flat:{raze raze raze x}
W0: withEvent["quiet";();""];
mask:{[w;slots] @[(count flat w 0)#0b;raze w[8] (),slots;:;1b]};
used:{[bars] mask[W0;bars-1]};      / a run shorter than the buffer keeps bar b in history slot b-1
changed:{[w] not flat[w 0]=flat W0 0};
judgedAt:{[b;c] enlist .wire.encode .t.judged[b;`cos`dot!(c;5*c)]};
wJ: withEvent["late";judgedAt[40i;1f];"--credit shared --let-go-gain 0"];
.t.ok["a move judged 20 bars late: exactly that bar's routes are reinforced";(changed[wJ]~used 40)&all (flat[wJ 0]>flat W0 0) where used 40];
wP: withEvent["lateP";judgedAt[40i;-1f];"--credit shared"];
.t.ok["a wrong move judged 20 bars late: only that bar's routes are punished";(any changed wP)&not any changed[wP]&not used 40];
ways: enlist .wire.encode .t.judged[40i;`cos`dot`mice!(1f;5f;enlist 6f)];
wO: withEvent["own";ways;""];
.t.ok["with a mouse in sight: some of that bar's routes are reinforced and some punished, and no others";(any flat[wO 0]>flat W0 0)&(any flat[wO 0]<flat W0 0)&not any changed[wO]&not used 40];
.t.ok["(the current bar's routes differ from that bar's, so the check can fail)";not used[40]~used 60];
wA: withEvent["lateA";enlist .wire.encode `t`v`bar!(`ate;1i;40i);""];
.t.ok["a catch heard 20 bars late: only bars of the hunt up to the catch are rewarded, none after";(any changed wA)&not any changed[wA]&not used 1+til 40];

/ A person takes the cat (viewer plan D11): learning off for bars 101-200; the brain watches and its weights stand still
on:{[b] .wire.encode `t`v`on!(`learning;1i;b)};
S: L where isS;
tapeOf:{[n;ls] (hsym `$tape n) 0: (enlist first read0 hsym `$.t.OPEN),ls; run "--senses-from ",tape[n]," --output-dir ",dir,n; get hsym `$dir,n,"/weights_seed5.bin"};
w1: tapeOf["take1";100#S];
w2: tapeOf["take2";(100#S),(enlist on 0b),100#100_S];
.t.ok["watching: 100 bars with learning off change no weight, in either brain";(w1 0 1)~w2 0 1];
.t.ok["watching: the brain still thinks (its energy and actions go on)";200=count select from (("IIIIIIIIIFI";enlist ",") 0: hsym `$dir,"take2/brain_log.csv") where not null outAction];
.t.ok["watching: those bars leave no routes to reward later";0=count raze w2[8] til 100];
w3: tapeOf["take3";(100#S),(enlist on 0b),(50#100_S),(enlist on 1b),50#150_S];
.t.ok["handed back: learning goes on";not (w1 0)~w3 0];

/ --time-stretch F (viewer plan G2.8): windows counted in bars reach F times as far, and nothing else changes
run "--senses-from ",.t.OPEN," --time-stretch 1 --output-dir ",dir,"stretch1";
.t.ok["--time-stretch 1 is the unstretched brain";all same["OPEN";"stretch1"] each BRAIN_FILES];
long: 200#L where isS;
stretched:{[n;ev;f]
  (hsym `$tape n) 0: (enlist first read0 hsym `$.t.OPEN),long,ev;
  run "--senses-from ",tape[n]," --depth-scaling off ",f," --output-dir ",dir,n;
  get hsym `$dir,n,"/weights_seed5.bin"};
ate:{[b] enlist .wire.encode `t`v`bar!(`ate;1i;b)};
S0: stretched["s0";();"--time-stretch 5 --catch-reward legacy"]; S1: stretched["s1";ate 150i;"--time-stretch 5 --catch-reward legacy"];
.t.eq["stretched by 5, the history keeps 500 bars";count S0 8;500];
usedS:{[bars] mask[S0;bars-1]};
chg: not flat[S1 0]=flat S0 0;
.t.ok["a catch at bar 150 boosts the 100 bars up to it, not 20";(all not chg and not usedS 51+til 100)&(sum chg)>sum chg and usedS 131+til 20];
/ strategic: with the gate open from bar 1, a route used once is reinforced as often as unstretched (its scope in
/ reference bars), but on every fifth bar only. Three catches at the end open the gate; the next bars show the rhythm
early: {[f;k] d: 100#long; e: raze ate each 98 99 100i;
  (hsym `$tape "g") 0: (enlist first read0 hsym `$.t.OPEN),d,e,k#100_long;
  run "--senses-from ",tape["g"]," --depth-scaling off --hebb 1 --decay-mult 0 --catch-reward legacy --time-stretch ",f," --output-dir ",dir,"g";
  sum log flat (get hsym `$dir,"g/weights_seed5.bin") 0};
g5: early["5"] each 3 4 5 6;
.t.ok["stretched by 5, strategic reinforcement comes on every fifth bar";(1<g5[2]-g5 1)&(0.5>abs g5[1]-g5 0)&0.5>abs g5[3]-g5 2];
/ a brain saved unstretched goes on in a finer world, with an empty history
run "--senses-from ",.t.OPEN," --time-stretch 5 --load-weights ",dir,"OPEN/weights_seed5.bin --bars 1 --no-learning --output-dir ",dir,"finer";
.t.ok["a brain saved at one stretch loads at another";(get[hsym `$dir,"finer/weights_seed5.bin"] 0)~get[hsym `$dir,"OPEN/weights_seed5.bin"] 0];

fails:{[n;f] .t.ok[n," exits non-zero";`failed~@[run;f," --output-dir ",dir,"bad";{`failed}]]}
fails["a tape longer than recorded (--bars 401)";"--senses-from ",.t.OPEN," --bars 401"];
fails["a world flag without a world";"--senses-from ",.t.OPEN," --world rooms"];
fails["a file that isn't a tape";"--senses-from README.md"];
fails["a missing tape";"--senses-from ",dir,"none.tape"];
fails["--record-senses of a tape (it would only copy it)";"--senses-from ",.t.OPEN," --record-senses ",tape "x"];
system "rm -rf ",dir;
.t.done[];
