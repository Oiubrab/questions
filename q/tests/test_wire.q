/ The message format between world and brain (.wire) and the two random streams (.rng) (viewer plan G1.2)
/ Run from repo root: q q/tests/test_wire.q

\l q/tests/harness.q
\l q/modules/brain/wire.q
\l q/modules/brain/rng.q

-1 "test_wire";
sen: `t`v`tick`vision`dogVision`visible`whiskers`blocked`satiety`goal`dist!(`senses;1i;1234i;3i;-1i;1b;0 0 1 0 0 0 0 0i;-1i;1f%3;-1f;31.2);
jud: `t`v`bar`cos`dot`dist`dogCos`dogDist!(`judged;1i;7i;exp neg 1f;-4.85;2 xexp -40;0n;0n);
{[m] .t.eq["decode[encode m] is m, types included: ",string m`t;.wire.decode .wire.encode m;m]} each (sen;jud;`t`v`bar!(`ate;1i;9i);`t`v`bar!(`bitten;1i;9i);`t`v`on!(`learning;1i;0b);`t`v`on`every!(`watch;1i;1b;50i);`t`v`part`cell!(`look;1i;0i;17i));
/ whole numbers arrive as JSON integers and must come back as floats
.t.eq["a whole float stays a float";.wire.decode .wire.encode @[sen;`satiety`dist;:;(0f;100000000f)];@[sen;`satiety`dist;:;(0f;100000000f)]];
system "S 4"; x: (2000?1f),(2000?1000f),exp neg 2000?30f;
.t.ok["every float survives exactly (6,000 of them)";x~{(.wire.decode .wire.encode @[jud;`cos;:;x])`cos} each x];
.t.eq["the display precision is left as it was";{p: system "P"; .wire.encode jud; p~system "P"}[];1b];
bad:{[x] @[{.wire.decode x; ""};x;{x}]}
.t.ok["another schema version is refused";(bad .wire.encode @[sen;`v;:;2i]) like "*schema version*"];
.t.ok["a missing field is refused, by name";(bad .wire.encode `dist _ sen) like "*senses without dist"];
.t.ok["an unknown message is refused";(bad "{\"t\":\"move\",\"v\":1}") like "*not a message for the brain*"];
.t.ok["text that isn't JSON is refused";(bad "hello") like "wire: *"];

/ Two streams taking turns each give what they'd give alone
draw:{[s;n] system "S ",string s; {[i] (rand 1f;rand 8i;first 1?1000)} each til n};
wantB: draw[42;60]; wantW: draw[99;60];
system "S 42"; .rng.start 99;
got:{[i] .rng.turn `world; w: (rand 1f;rand 8i;first 1?1000); .rng.turn `brain; (w;(rand 1f;rand 8i;first 1?1000))} each til 60;
.t.eq["the world's stream doesn't depend on the brain's draws";got[;0];wantW];
.t.eq["the brain's stream doesn't depend on the world's draws";got[;1];wantB];
.rng.split: 0b; system "S 42"; .rng.start 99;
one:{[i] .rng.turn $[i mod 2;`world;`brain]; (rand 1f;rand 8i;first 1?1000)} each til 60;
.t.eq["--shared-rng: one stream, whoever draws";one;wantB];
.t.done[];
