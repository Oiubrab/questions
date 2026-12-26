/ Measures of strategy (.strat): is there a plan, does it settle, is it the cat's own, is there variety
/ (researchNotes/FUNDAMENTAL_EXPERIMENTS.md §3; the greater goal of CREDIT_TRACE_PLAN.md §0). They look only at what a cat
/ sensed and did, so they are the same for any brain and for the scripted cats. Tests: q/tests/test_strategy.q

\d .strat

DIRS: 9                    / what a cat can do in a bar: move in one of 8 directions (0-7), or stay still (8)
SIGHTS: 9                  / what it can see of the mouse: nothing (0), or one of 8 slices (1-8)
MIN_SEEN: 20               / a habit is what a cat does with a sight it had at least this often
SHUFFLES: 5                / times the past is shuffled to find what chance alone would give
RUN: 3                     / moves in a row that count as one run of moves

/ Entropy in bits of the values in x
ent:{[x] p: (value count each group x)%count x; neg sum p*2 xlog p}

/ How differently two sets of shares are spread, 0 (alike) to 1 (nothing in common): the Jensen-Shannon divergence in bits
jsd:{[p;q] m: 0.5*p+q; kl: {[a;b] sum 0f^a*2 xlog a%b}; 0.5*kl[p;m]+kl[q;m]}

/ A cat's habits over some bars: how often it did each thing (columns) with each sight of the mouse (rows)
habits:{[see;did] (SIGHTS;DIRS)#@[(SIGHTS*DIRS)#0;did+DIRS*see;+;1]}

/ How far apart two sets of habits are, 0 to 1: over the sights both had often enough, weighted by how common they were
far:{[a;b]
  na: sum each a; nb: sum each b; ok: where (na>=MIN_SEEN)&nb>=MIN_SEEN;
  if[0=count ok; :0n];
  w: (na[ok]%sum na)+nb[ok]%sum nb;
  (w wsum jsd'[a[ok]%na ok;b[ok]%nb ok])%sum w}

/ Does it have a plan: how many bits its past move tells about its next one beyond what `sensed` (one number for everything
/ it senses, and the stretch of its life) tells already. A cat that chooses from its present senses alone scores 0 on
/ average: what chance gives, found by shuffling the past among moments with the same senses, is taken off
plan:{[sensed;past;then]
  s: (distinct sensed)?sensed;
  code: {[s;then;past] then+DIRS*past+DIRS*s}[s;then];
  i: iasc s;
  shuffled: {[code;s;past;i;x] j: neg[count s]?count s; ent code @[past;i;:;past j iasc s j]}[code;s;past;i] each til SHUFFLES;
  (avg shuffled)-ent code past}

/ Variety: how many different runs of RUN moves a cat uses, counting rare ones for less (2 to the power of their entropy)
variety:{[did] n: 1+count[did]-RUN; if[n<1; :0n]; 2 xexp ent sum {[did;n;k] (DIRS xexp k)*n#k _ did}[did;n] each til RUN}

\d .
