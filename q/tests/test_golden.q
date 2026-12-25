/ Seeded 300-bar golden state: protects tier-1 performance work from behavior drift.
/ The digest is md5(-8! finalState) for seed 42 with the current sparse-learning code.
/ Updated 2026-10-29: the meta-brain input became the satiety scale (starving left .. full right) and
/ its reward follows it (REVIVAL_PLAN.md §2 points 8-9); every default run changed by design.
/ Updated 2026-10-29 again: the revival plan's working configuration became the default (cosine reward,
/ reward scale 0.25, hebb 250, wrapped world, angle wiring). Verified first: a default 20k-bar run of
/ seed 1 is byte-identical (weights and simulation log) to the same run with those flags given explicitly.
/ Updated 2026-11-02: the modular brain became the default (sight, touch and reward brains feeding a
/ central brain; OBSTACLES_PLAN.md §7 decision 4). Verified first: --single-brain reproduces the
/ previous default byte for byte (seed 1, 20k bars: weights and simulation log).
/ Updated 2026-11-08: the catch-rate plan's main arm became the default (4 punish calls from bar 1, floor 100 with the
/ cap kept at 2,000,000, primary decay x0.5; plans/completed/CATCH_RATE_PLAN.md). Verified first: a default 20k-bar
/ run of seed 1 is byte-identical (weights and simulation log) to the same run with those flags given explicitly.
/ The legacy flags must still reproduce the previous default's digest, checked below.
/ Updated 2026-11-08 again (Phase R): constants are derived from the brain's configuration (q/modules/brain/scaling.q).
/ Today's brain derives the same values except hebb 252 (was 250). Verified first: with --hebb 250 the new code
/ reproduces the previous default byte for byte (seed 1, 20k bars: weights and simulation log).
/ Updated 2026-12-13 (Phase D): learning scales from the output, on by default (CONSTANT_SCALING.md §10). Verified
/ first: with --depth-scaling off the new code reproduces the previous default byte for byte (seed 1, 20k bars:
/ weights and simulation log), and the previous digest below.
/ Updated 2026-12-13 (bug fix): the direction reward judged a catch bar's move against the respawned mouse; it now
/ judges it against the mouse it was aimed at (bar_loop.q). All three digests below
/ changed with it. Verified first: with direct rewards off (--meta-only, seed 42, 2000 bars) weights and simulation log
/ are byte-identical before and after, so only the direct reward changed.
/ Updated 2026-12-24 (viewer plan G1.2): world and brain draw from random streams of their own (q/modules/brain/rng.q), so a
/ brain replayed from its senses draws what it drew beside its world. Verified first: with --shared-rng the new code is
/ byte-identical to the old on 24 configurations (every output file), and gives all three previous digests below.
/ Since 2026-12-24 (viewer plan G2.1) the default brain's digest comes from a sense tape, q/tests/fixtures/golden_seed42.tape:
/ 300 bars of seed 42 recorded in the q world. No world is needed, so it still holds when the q world is retired. The same
/ digest from the live q world is checked beside it, as long as that world is there. A tape's senses are fixed: when the brain
/ changes by design, only the digest changes. To record it again (only if the messages change):
/   q q/programs/cat_mouse.q --internal-world --seed 42 --bars 300 --record-senses q/tests/fixtures/golden_seed42.tape < /dev/null
/ Run from repo root: q q/tests/test_golden.q

\l q/tests/harness.q

-1 "test_golden";
dir: "results/_test_golden/";
system "rm -rf ",dir;
run:.t.run
/ digest of the final state a run with these flags saves
digestOf:{[f]
  run "--seed 42 --bars 300 ",f," --output-dir ",dir;
  payloadPath 1: -8! get hsym `$dir,"weights_seed42.bin";
  d: 32#first system "md5sum ",dir,"state.serialized";
  system "rm -rf ",dir; d}
run "--seed 42 --bars 300 --output-dir ",dir;
state: get hsym `$dir,"weights_seed42.bin";
payloadPath: hsym `$dir,"state.serialized";
payloadPath 1: -8! state;
.t.ok["serialized state bytes round-trip";(read1 payloadPath)~(-8!state)];
md5Path: hsym `$dir,"state.md5";
md5Output: system "md5sum ",dir,"state.serialized";
.t.ok["md5sum produced output";count md5Output];
digest: 32#first md5Output;
GOLDEN: "4fc15a8a2e3a772da234b113420b8656"
.t.eq["seed 42 300-bar final state matches golden MD5";digest;GOLDEN];
system "rm -rf ",dir;
.t.eq["the same brain on the recorded senses, with no world: the same MD5";digestOf "--senses-from q/tests/fixtures/golden_seed42.tape";GOLDEN];
/ The default before the streams were split
.t.eq["--shared-rng reproduces the previous default's golden MD5";digestOf "--shared-rng";"ffbee86cc7c467840d7962df191bd156"];
/ The pre-2026-12-13 default (Phase R), restored by --depth-scaling off
.t.eq["--depth-scaling off reproduces the Phase R default's golden MD5 (with the 2026-12-13 fix)";digestOf "--shared-rng --depth-scaling off";"e547679a5c68190223e2d7505e4e46de"];
/ The pre-2026-11-08 default, restored by flags
.t.eq["legacy flags reproduce the default before that (with the 2026-12-13 fix)";digestOf "--shared-rng --depth-scaling off --punish-calls legacy --floor 25 --decay-mult 1";"8a60b9062a8c8e9d93fa63b272226649"];
.t.done[];
