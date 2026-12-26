/ The message format between world and brain (.wire) (viewer plan G1.2)
/ Run from repo root: q q/tests/test_wire.q

\l q/tests/harness.q
\l q/modules/brain/wire.q

-1 "test_wire";
sen: `t`v`tick`vision`dogVision`visible`whiskers`blocked`satiety`goal`dist`left`right!(`senses;1i;1234i;3i;-1i;1b;0 0 1 0 0 0 0 0i;-1i;1f%3;-1f;31.2;0 2 1i;1 0 0i);
jud: `t`v`bar`cos`dot`dist`dogCos`dogDist`blocked`sin`wall!(`judged;1i;7i;exp neg 1f;-4.85;2 xexp -40;0n;0n;1b;-0.25;6f);
{[m] .t.eq["decode[encode m] is m, types included: ",string m`t;.wire.decode .wire.encode m;m]} each (sen;jud;`t`v`bar!(`ate;1i;9i);`t`v`bar!(`bitten;1i;9i);`t`v`on!(`learning;1i;0b);`t`v`on`every!(`watch;1i;1b;50i);`t`v`part`cell!(`look;1i;0i;17i));
/ whole numbers arrive as JSON integers and must come back as floats
.t.eq["a whole float stays a float";.wire.decode .wire.encode @[sen;`satiety`dist;:;(0f;100000000f)];@[sen;`satiety`dist;:;(0f;100000000f)]];
system "S 4"; x: (2000?1f),(2000?1000f),exp neg 2000?30f;
.t.ok["every float survives exactly (6,000 of them)";x~{(.wire.decode .wire.encode @[jud;`cos;:;x])`cos} each x];
.t.eq["the display precision is left as it was";{p: system "P"; .wire.encode jud; p~system "P"}[];1b];
bad:{[x] @[{.wire.decode x; ""};x;{x}]}
.t.ok["another schema version is refused";(bad .wire.encode @[sen;`v;:;2i]) like "*schema version*"];
.t.ok["a missing field is refused, by name";(bad .wire.encode `dist _ sen) like "*senses without dist"];
.t.eq["a judged move from before walls hurt wasn't blocked";.wire.decode .wire.encode `blocked _ jud;@[jud;`blocked;:;0b]];
.t.eq["senses from before the cat had eyes: neither eye reports anything";.wire.decode .wire.encode `left`right _ sen;@[sen;`left`right;:;(`int$();`int$())]];
.t.ok["an unknown message is refused";(bad "{\"t\":\"move\",\"v\":1}") like "*not a message for the brain*"];
.t.ok["text that isn't JSON is refused";(bad "hello") like "wire: *"];

.t.done[];
