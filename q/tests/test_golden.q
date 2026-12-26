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
/ below other than GOLDEN were first taken from the last version that had the q world (commit be8e563).
/ Updated 2026-12-25 (bug fixes, viewer plan's progress log): all of the reward brain's energy reaches the central brain, and a
/ move that a wall stopped is punished. All nine digests changed. Verified first: with --ablate-meta --wall-punish 0 the new
/ code is byte-identical to the old (four recordings x three brains, every file but the summary's new column).
/ Updated 2026-12-26 (credit-trace plan §2d, the user's rule): the move is the average of every output, not the lowest of the
/ fullest slots. Verified first: --steer lowest gives all nine digests of before, and a whole 20,000-bar life in the game
/ (seed 65, 6 walls, 3 mice, a dog) with the same world, log and weights, byte for byte.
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

GOLDEN: "46c48d12ddf20da85303c0601f202df1"
check["the default brain";"golden_seed42";"";GOLDEN];
check["walls, touch, a hidden mouse, a dog, as it is now";"rooms_seed34";"";"e55126803e7d315af6ba79d3cef922f9"];
/ from here on with the old rule for the move
LOWEST: "4d5ea565420a84bb8316c4393d272977"
check["before the averaged move";"golden_seed42";"--steer lowest";LOWEST];
/ the default before Phase D, and the one before 2026-11-08, restored by flags
check["before Phase D";"golden_seed42";"--steer lowest --depth-scaling off";"f4de997cefa940fb1bf6753ebfed0c38"];
check["before the catch-rate plan";"golden_seed42";"--steer lowest --depth-scaling off --punish-calls legacy --floor 25 --decay-mult 1";"4dc74a1efe324ba0d27aa537217bb84f"];
/ what an open field doesn't exercise: touch, a hidden mouse, a dog and its bites; turned eyes and fleeing; other brains
check["walls, touch, a hidden mouse, a dog";"rooms_seed34";"--steer lowest";"4ed778043b7766528eb070170a1c8460"];
check["worlds that switch";"relearn_seed5";"--steer lowest";"fbdf587f8824245c0d8b6bffd5b9304b"];
check["one brain";"rooms_seed34";"--steer lowest --single-brain";"0a29afad61da51e23f52913c77d50963"];
check["a taller central brain";"rooms_seed34";"--steer lowest --central-rows 6";"271947f7edc96838afda7a85f993906f"];
check["rarer options";"rooms_seed34";"--steer random --efference --hidden-reward cos --meta-entry top";"965be2035b0d934e41dd5b51007731de"];
check["stretched time";"rooms_seed34";"--steer lowest --time-stretch 5";"b906045598b04fb31e0ae6ad76407322"];
system "rm -rf ",dir;
.t.done[];
