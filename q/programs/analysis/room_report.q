/ Is the brain's room used (brain-sizes plan S.10)? How many of the central brain's cells do the work, and whether the cat's situations take ways of
/ their own through it (.room, q/modules/analysis/room.q), for runs made with --log-use N in a world that moves once a bar (--tick-rate 10).
/ Usage (repo root): [BLOCK=25] [TAKE=100] q q/programs/analysis/room_report.q results/ARM [results/ARM2 ...] < /dev/null
/   ARM holds s<id>/ runs with use_log.bin and world_ticks.csv.  TAKE: bars compared from each half of a situation (seen less often: left out).
/   BLOCK: bars in a row that go to the same half
\c 200 250
\l q/modules/analysis/arms.q
\l q/modules/analysis/room.q
a: .z.x
if[0=count a; -2 "usage: q q/programs/analysis/room_report.q results/ARM [...]"; exit 1]
num:{[v;d] $[count s: getenv v; "J"$s; d]}
BLOCK: num[`BLOCK;25]; TAKE: num[`TAKE;100]
world:{[f] h: `$"," vs first read0 f; t: ((" "^(`tick`visible`dogVision`touch!"IBI*") h);enlist ",") 0: f; (exec tick from t)!t}
cat:{[d;s]
  u: get hsym `$d,"/",s,"/use_log.bin"; n: u[`rows]*u`cols; t: .room.traffic[u`used;n]; k: .room.carry[t] each 0.5 0.9;
  w: world[hsym `$d,"/",s,"/world_ticks.csv"] u`bar;
  if[any null w`tick; -2 d,"/",s,": bars without a tick of the world: run it with --lockstep --tick-rate 10"; exit 1];
  p: .room.apart[u`used;.room.labels w;BLOCK;TAKE];
  (`rows`cells`routes`half`nine`half_pc`nine_pc`touched_pc!(u`rows;n;avg count each u`used),k,100*(k,sum t>0)%n;update arm:`$last "/" vs d,cat:`$s from p)}
one:{[d] d: .arm.strip d; found: .arm.runs[d;"use_log.bin"]; if[0=count found; -2 "no runs with a use_log.bin under ",d; exit 1];
  r: cat[d] each found; (((enlist `arm)!enlist `$"/" sv -2#"/" vs d),(enlist[`cats]!enlist count found),avg r[;0];raze r[;1])}
r: one each a
-1 "The central brain's cells at work. routes: in use a bar; half, nine: the fewest cells that carry half and nine tenths of the traffic, and their share of all cells;";
-1 "touched: cells that carried anything. Means over the cats.";
show r[;0];
-1 "";
-1 "Ways apart, 0 (the same routes) to 1 (none in common). own: two halves of one situation; other: two situations; extra: other-own, what the situation makes of the ways";
show select cats:count i, own:avg own, other:avg other, extra:avg other-own, least:min other-own, most:max other-own by arm:arm, a, b from raze r[;1];
exit 0
