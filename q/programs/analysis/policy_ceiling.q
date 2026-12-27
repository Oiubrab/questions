/ Where is the alignment ceiling: in the weights, or in execution? (REVIVAL_PLAN.md G.R0)
/ For each seed of each arm, compute the policy from the final saved weights alone (linear chain:
/ the vision unit only, a 12-step bar, T=1, vBias, saturation ignored; modular brains: sight then
/ central as one joint chain) and compare its expected
/ alignment with the alignment the run actually achieved in its last epoch.
/ Brains from before the two eyes only (one vision unit by slice); today's are refused.
/ Usage (repo root): q q/programs/analysis/policy_ceiling.q results/<arm> [results/<arm2> ...] < /dev/null
/ Optional: -seeds to print the per-seed table. Best possible E[cos] with 8 slices x 8 moves ~ 0.90;
/ predicted E[cos] uses slice-centre angles, so it reads ~2-3% optimistic vs true-angle alignment.

\l q/load.q
\l q/modules/analysis/theory.q
\l q/modules/analysis/arms.q
\c 50 220

a: .z.x
showSeeds: any a like "-seeds"
dirs: .arm.strip each a where not a like "-*"
if[0=count dirs; -2 "usage: q q/programs/analysis/policy_ceiling.q results/<arm> [...] [-seeds]"; exit 1]

/ One seed: weights-only policy statistics plus measured last-epoch and whole-run alignment
seedRow:{[d;s]
  id: "I"$1_s;
  w: get hsym `$d,"/",s,"/weights_seed",(string id),".bin";
  / output wiring and architecture from summary.csv (older runs: grid wiring, single brain)
  sf: hsym `$d,"/",s,"/summary.csv"; hdr: `$"," vs first read0 sf;
  sm: first (((count hdr)#"*";enlist ",") 0: sf);
  if[$[`eyes in hdr; 0<"I"$sm`eyes; 0b]; -2 "policy_ceiling.q reads the brains from before the two eyes only: ",d; exit 1];
  perm: $[`wiringPerm in hdr; -48+"i"$sm`wiringPerm; til 8];
  / modular brain: weights stack sight (3 rows), touch (3) and central; the open-world policy runs
  / vision through sight then central (touch gets no input without walls)
  QR: $[(`architecture in hdr) & "modular"~sm`architecture;
    .theory.chainMod[3#w 0;6_w 0;.dirs.vBias]; .theory.chain[w 0;.dirs.vBias]];
  pr: .theory.statsW[.theory.policyG[QR;12];perm];
  f: hsym `$d,"/",s,"/epoch_summary.csv";
  e: ((`epoch`bars`catches`towards`away`perp`meanAlignment!"IIIIIIF") `$"," vs first read0 f;enlist ",") 0: f;
  (`id`predExpCos`predPMove`predMI!(id; pr`expCos; pr`pMove; pr`MIbits)),
    `measLastEpoch`measRun!(last e`meanAlignment; (sum e[`bars]*e`meanAlignment)%sum e`bars)}

arm:{[d]
  subs: .arm.runs[d;"epoch_summary.csv"];
  t: `id xasc seedRow[d] each subs;
  if[showSeeds; -1 "--- ",d; show t];
  `arm`n`predExpCos`measLastEpoch`gapInExecution`predPMove`predMI`corrPredMeas!
    (`$last "/" vs d; count t; avg t`predExpCos; avg t`measLastEpoch;
     (avg t`predExpCos)-avg t`measLastEpoch; avg t`predPMove; avg t`predMI;
     t[`predExpCos] cor t`measLastEpoch)}

-1 "Weights-only predicted alignment vs measured (best possible ~0.90):";
show arm each dirs;
