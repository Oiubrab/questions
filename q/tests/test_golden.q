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
/ cap kept at 2,000,000, primary relaxation x0.5; plans/completed/CATCH_RATE_PLAN.md). Verified first: a default 20k-bar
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
/ Updated 2026-12-26 (the user: "touch and sight need to enter the central brain in two distinct vectors"): each sense has entry
/ cells of its own in the central brain, which is 20 columns wide instead of 12. Every digest of the modular brain changed; the
/ single brain's didn't, and the derived constants (12 steps, 4 punish calls, hebb 252, relaxation x0.5) are the same.
/ Updated 2026-12-26 again (the user: outputs "should map 1 to 1", and a brain "can't be smaller than all inputs facing it"): each
/ of the reward brain's five outputs enters a row of its own, so the central brain has 5 rows instead of 3 (17 steps, 3 punish
/ calls, hebb 243). The 6-row central brain and the single brain already had a row for each, and their digests are the same.
/ Updated 2026-12-26 (credit-trace plan C.0-C.5): the reward brain's energy moves the cat only when it senses nothing; one reward
/ for a catch looks back over the hunt; each output's routes learn from that output's own direction, and a wall hurts only
/ what went into it; 1 punish call and hebb 51 follow from the new reward. Verified first: --meta-when always --catch-reward
/ legacy --credit shared gives every digest of before. walls_seed7.tape is from the Godot world of that day (6 walls, 3 mice, a
/ dog): the older recordings don't say on which side of the mouse a move went or where a wall is, which --credit own reads.
/ Updated 2026-12-26 (vision plan V.W1, V.B3): the first free move after a hit is rewarded, and only the bite teaches about dogs.
/ Verified first: --relief 0 --dog-lesson near gives every digest of before.
/ Updated 2026-12-26 (cat-speed plan; the user: "categorization of objects outside of the perception of the brain shouldn't exist
/ hard-coded into the system"): the cat sees with two eyes and nothing names or picks out a mouse or a dog; a speed brain says how
/ fast it goes; two units leaving the reward brain by one output in different steps count as two. The named input is gone, so
/ the recordings were made again with the two-eyed cat, and the digests of older brains went with it (last in commit 2d69ca2).
/ Updated 2026-12-27 (bug fix): a bite's punishment stops at the weight floor. Only the recordings with a dog changed. Verified
/ first: with the floor taken out of applySparseScale and applySparseScaleR again, every digest is the one of before.
/ Updated 2026-12-27 (brain-sizes plan S.6): all neurons act at once (.sync) in place of one after another in C; every digest changed by design. Verified
/ first: on three recordings the new default is byte-identical to the brain that 16 fresh pairs compared with the old one (no clear difference: plan §9).
/ Run from repo root: q q/tests/test_golden.q
/ Updated 2026-12-27 again (brain-sizes plan S.7): a bite weakens each route once, by as much as it was used in the last 20 bars, not bar after bar:
/ it rounds once. The same day (S.9) a lesson became as large at every depth as in today's brain: only the 6-row brain changed; it has its old digest with --lesson-steps bar.
/ Of the bites: only the recordings with a dog changed. Checked at 7 bites, on the same weights: no weight differs by more than 3, or 1%.
/ Updated 2026-12-27 (bug fix, brain-sizes plan's log): at a wall a route is judged by where its energy went on balance; one that led both into the wall and
/ away from it was hurt once and then strengthened four times. Only recordings with walls changed. Verified first: --wall-credit union gives every digest of before.
/ Updated 2026-12-27 (brain-sizes plan S.6c and S.8): every output has a brain of its own, a direction brain beside the speed brain (18 steps, 20 rows), and
/ with a mouse in sight a route learns the mean of what its pulls say. Every digest changed. Verified first: --output-brains series --pull-credit sum
/ gives every digest of before (MORE_FLAGS below).
/ 2026-12-28: the default brain has 100 central rows and 48 receptors an eye (the user's decision). These digests stay those of the small one, which is asked for by its
/ rows (.t.SMALL): only sizes changed, no rule. That today's brain is the same on the card and in q is test_home.q's and test_card.q's
/ The same day, later (the user: "make the most effective brain the default"): colours apart in the sight brains, and pulls judged against an average one. The small brain asks
/ for the older ways too (.t.SMALL) and keeps its digests; the last three below are today's brain with 5 rows. Verified first: the older ways, asked for, give every digest of before
/ 2026-12-28 again: a way for each output cell is the default (the user). The small brain asks for 8 (.t.SMALL) and keeps its digests; the three of today's
/ ways changed by design. Verified first: the nine of the small brain are unchanged
/ 2026-12-29 (pain plan, the user's design): the default brain feels: a second meta-brain that learns what is dangerous. The small brain and the three of today's ways ask for none (.t.small)
/ and keep their digests; the last three below are of the feeling, with the instincts in q/instincts/fear and without

\l q/load.q
\l q/tests/harness.q

-1 "test_golden";
dir: "results/_test_golden/";
APART: "--central-rows 5 --cone-columns 4 --pull-baseline on --move-directions all"
FELT: APART," --feeling learned"
/ digest of the final state of a brain given `flags` on the recording `tape`; every run in a folder of its own
/ (what it is; its tape; its flags; the digest)
cases: (
  ("the small brain in the open";"golden_seed42";"";"4dfb0a7339f7e78870cc59689e09da31");
  ("walls, three mice, a dog";"walls_seed7";"";"41e7aed852477a805af7713964d704f3");
  ("rooms, touch, a hidden mouse, a dog";"rooms_seed34";"";"5c5f0c9164bf8167598970e9c62b57ec");
  ("worlds that switch, two mice that flee";"relearn_seed5";"";"70de02a9c64f9d763ca025e464f49c6a");
  ("a speed brain that is never taught";"rooms_seed34";"--speed-gain 0";"0d94dc6346861e2fba14aff049825a4f");
  ("a taller central brain";"rooms_seed34";"--central-rows 6";"fa42599fe92d3f73736c615d422a6b16");
  ("stretched time";"rooms_seed34";"--time-stretch 5";"c736d495a604782409c0aadaaf99eb7e");
  ("older rules of learning";"rooms_seed34";"--meta-when always --catch-reward legacy --credit shared --relief 0";"98e8012a8dc647b1b9ca3d99ebc7f258");
  ("older rules, without Phase D";"golden_seed42";"--depth-scaling off --punish-calls legacy --floor 25 --relax-mult 1 --catch-reward legacy";"a3d20575feb6d84d532b669818378e86");
  ("today's ways in 5 rows, in the open";"golden_seed42";APART;"8911da5f92f180ab24387105adc95ff5");
  ("... walls, three mice, a dog";"walls_seed7";APART;"ca3cd2957611b03e4d188df4a93e57e0");
  ("... rooms, touch, a hidden mouse, a dog";"rooms_seed34";APART;"b962dab0066d078acac1e198036e56d8");
  ("a feeling, born with instincts: walls, three mice, a dog";"walls_seed7";FELT;"a52e17dd167deb7195ad0c3d229326bd");
  ("... that always pushes straight away from danger";"walls_seed7";FELT," --turns born";"40bbb10467c153b4ad8dd0614e7b7c91");
  ("... with everything to learn, and time cut finer";"rooms_seed34";FELT," --born-with none --time-stretch 5";"7a7bb709970c88de2a576a48cc44923f"));
/ all lives at once, each in a directory of its own
MORE: getenv `MORE_FLAGS       / flags for every life, to look for the digests of before: MORE_FLAGS="--output-brains series" q q/tests/test_golden.q
system raze[{[k;c] "env q q/programs/cat_mouse.q --senses-from ",.t.FIX,c[1],".tape ",.t.small[c 2],c[2]," ",MORE," --output-dir ",dir,(string k)," > /dev/null 2>&1 < /dev/null & "}'[til count cases;cases]],"wait";
digestOf:{[k]
  d: dir,(string k),"/";
  f: string first k where (k: key hsym `$d) like "weights_seed*.bin";
  w: get hsym `$d,f; nR: count w 0; nC: count first w 0;
  w[8]: .syn.sparseHistToDense[.syn.sparseUsage each w 8;nR;nC];      / as the file held it until 2026-12-27: the digests are of that
  raze string md5 "c"$-8!w}
{[k;c] .t.eq[c[0],": ",c[1]," ",c 2;digestOf k;c 3]}'[til count cases;cases];
system "rm -rf ",dir;
.t.done[];
