/ Is the brain's room used (.room; brain-sizes plan §4, S.10)? Two measures of the central brain's traffic, from a run's use_log.bin (--log-use):
/ how many of its cells do the work, and whether different conditions take different ways through it. The conditions are named only
/ here, from what the world logged; the brain is told nothing. Tests: q/tests/test_room.q

\d .room

/ bars: for each bar, the routes it used (numbers: 64 x cell + 8 x way in + way out)

/ How many routes each of n cells had in use, over all these bars
traffic:{[bars;n] @[n#0;raze[`long$bars] div 64;+;1]}

/ The fewest cells that carry share p of the traffic
carry:{[t;p] $[0=s: sum t; 0; 1+(sums `float$desc t) binr (p*s)-1e-9*s]}

/ How far apart the ways of two sets of bars are, 0 (every route has the same share of the traffic) to 1 (no route in common)
gap:{[a;b]
  a: count each group raze `long$a; b: count each group raze `long$b; if[(0=count a)|0=count b; :0n];
  k: distinct (key a),key b; 0.5*sum abs ((0^a k)%sum a)-(0^b k)%sum b}

/ Do conditions take ways of their own? label: a symbol for each bar. Each condition's bars are dealt out to two halves, block after block of
/ `block` bars; each half gives `take` bars, evenly spread, so that every comparison rests on as much. own: how far apart the two halves of one condition are
/ (chance, and the brain's own variety); other: the halves of two conditions. other-own is what the condition makes of the ways
/ Conditions with fewer than `take` bars in a half are left out. Gives a table, a row for each pair of conditions
apart:{[bars;label;block;take]
  half: (til[count bars] div block) mod 2;
  pick: {[take;i] i@(til take)*count[i] div take}[take];
  cs: asc distinct label; hs: {[label;half;c] {[label;half;c;h] where (label=c)&half=h}[label;half;c] each 0 1}[label;half] each cs;
  ok: where take<=min each count each/: hs; cs@: ok; hs: pick each/: hs ok;
  own: {[bars;h] gap[bars h 0;bars h 1]}[bars] each hs;
  ps: raze {[n;i] i,/:(1+i)_til n}[count cs] each til count cs;
  if[0=count ps; :([] a:`$(); b:`$(); own:`float$(); other:`float$())];
  ([] a: cs ps[;0]; b: cs ps[;1]; own: avg each own ps;
    other: {[bars;hs;p] avg {[bars;x;y;i] gap[bars x i 0;bars y i 1]}[bars;hs p 0;hs p 1] each 0 1 cross 0 1}[bars;hs] each ps)}

/ What a bar was like, from the world's log (world_ticks.csv, one row a bar): a dog in sight; else a wall in reach of a whisker; else a mouse in
/ sight; else nothing
labels:{[w] ?[w[`dogVision]>=0; `dog; ?[any each "0"<>w`touch; `wall; ?[w`visible; `mouse; `nothing]]]}

\d .
