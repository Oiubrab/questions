/ Seeded golden states: protect performance work and refactoring from changing what the brain does.
/ Each digest is md5(-8! finalState) of a brain that lived through a recording (q/tests/fixtures), so no world is needed.
/ A recording's senses are fixed: when the brain changes by design, only the digests change.
/ History of the default's digest (GOLDEN: seed 42, 300 bars):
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
/ 2026-12-24 (viewer plan G2.1): the default's digest comes from a sense tape, golden_seed42.tape, 300 bars of seed 42
/ recorded in the q world; until the q world was removed the same digest from the live world was checked beside it.
/ 2026-12-25 (viewer plan G6.1): the q world is gone, and with it --shared-rng and the digests of older defaults in that
/ world. Verified first: 20 configurations (every output file, 158 in all) are byte-identical before and after. The digests
/ below other than GOLDEN were taken from the last version that had the q world (commit be8e563).
/ Run from repo root: q q/tests/test_golden.q

\l q/tests/harness.q

-1 "test_golden";
dir: "results/_test_golden/";
/ digest of the final state of a brain given `flags` on the recording `tape`; every run in a folder of its own
digestOf:{[name;tape;flags]
  d: dir,ssr[name;"[ ,]";"_"],"/"; .t.run "--senses-from ",.t.FIX,tape,".tape ",flags," --output-dir ",d;
  f: string first k where (k: key hsym `$d) like "weights_seed*.bin";
  raze string md5 "c"$-8! get hsym `$d,f}
check:{[name;tape;flags;want] .t.eq[name,": ",tape," ",flags;digestOf[name;tape;flags];want]}

GOLDEN: "4fc15a8a2e3a772da234b113420b8656"
check["the default brain";"golden_seed42";"";GOLDEN];
/ the default before Phase D, and the one before 2026-11-08, restored by flags
check["before Phase D";"golden_seed42";"--depth-scaling off";"618122edd0d8c7de588cad655047a285"];
check["before the catch-rate plan";"golden_seed42";"--depth-scaling off --punish-calls legacy --floor 25 --decay-mult 1";"510f6ca844bd6dfc3a904f149de12a9e"];
/ what an open field doesn't exercise: touch, a hidden mouse, a dog and its bites; turned eyes and fleeing; other brains
check["walls, touch, a hidden mouse, a dog";"rooms_seed34";"";"73a16f0fbd2890a7a2f8a5561345b7ff"];
check["worlds that switch";"relearn_seed5";"";"7e38b483cccd5d68fdc9505d0c8ea6d7"];
check["one brain";"rooms_seed34";"--single-brain";"80da217c00df02737865078f0f58b210"];
check["a taller central brain";"rooms_seed34";"--central-rows 6";"c93c5e4896b742bbe8b975a92a93dc4e"];
check["rarer options";"rooms_seed34";"--random-tie --efference --hidden-reward cos --meta-entry top";"a0ea1dff3fef458f4297dad29b3157e5"];
check["stretched time";"rooms_seed34";"--time-stretch 5";"835adce2676c0ed96b70b074a9546850"];
system "rm -rf ",dir;
.t.done[];
