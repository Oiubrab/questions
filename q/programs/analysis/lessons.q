/ How clear are the lessons a route gets (balance plan A.3)? At a crossing (a cell and the way in) the route that is right is told from the 7 others only by what
/ each is taught on average. From runs with --log-lessons N.
/ Usage (repo root): q q/programs/analysis/lessons.q ARM FROM TO [LEAST] < /dev/null      ARM holds s<id>/lessons.bin; FROM, TO: the moves looked at; LEAST: lessons a route must have had there to count (5)
/ For each brain, and tenths of the central one from the top: crossings a move; uses of a used crossing in 100 moves; the mean lesson (calls); `luck`: how much the lessons of one route vary
/ (standard deviation); `signal`: how much the means of the routes of one crossing differ beyond what luck makes them differ (standard deviation; an analysis of variance, so it is 0 on average where
/ all routes are taught alike); clarity: signal / luck; needed: how many uses of a route until its mean is known as well as it differs, 1/clarity^2
\l q/load.q
\c 60 220
if[3>count .z.x; -2 "usage: q q/programs/analysis/lessons.q ARM FROM TO [LEAST]"; exit 1]
ARM: first .z.x; win: "J"$.z.x 1 2; LEAST: $[3<count .z.x; "J"$.z.x 3; 5]
fs: {x where not ()~/:key each x} hsym each `$(ARM,"/"),/:(string key hsym `$ARM),\:"/lessons.bin"
if[0=count fs; -2 "no lessons.bin under ",ARM; exit 1]
/ sums that add up over crossings and cats: uses, moves, crossings seen, lessons, squares within routes and their freedom, squares between routes and theirs, and n0
one: {[f] d: get f; k: where d[`bar] within win; r: `long$raze d[`routes] k; c: `float$raze d[`calls] k; w: 64*d`cols; row: r div w;
  tops: `long$d`tops; ce: tops 3; n: tops[4]-ce; edges: tops[0 1 2],(ce+(n*til 10) div 10),tops 4 5; part: edges bin row; names: string[3#d`names],({"central ",string x} each 1+til 10),string d[`names] 4 5;
  g: select n:count c, m:avg c, v:sum (c-avg c)*c-avg c by part,x:r div 8,r from ([] part;r;c);
  u: select uses:sum n, sumc:sum n*m, sq:sum v, df:sum n-1, seen:count distinct x by part from g;
  h: select from g where n>=LEAST; h: select from (update k:count i by part,x from h) where k>1;
  b: select bs:sum n*(m-(n wsum m)%sum n)*m-(n wsum m)%sum n, bf:-1+count i, n0:((sum n)-(sum n*n)%sum n) by part,x from h;
  s: select bs:sum bs, bf:sum bf, n0:sum n0, pairs:count i by part from b;
  update moves:count k, name:names part from 0!u lj s}
t: raze one each fs
t: 0!select first name, sum uses, sum moves, sum seen, sum sumc, sum sq, sum df, sum 0^bs, sum 0^bf, sum 0f^n0, sum 0^pairs by part from t
t: select name, crossings:uses%moves, per_100_moves:100*uses%seen*(avg moves)%count fs, mean_lesson:sumc%uses, luck:sqrt sq%df, signal:sqrt 0f|(bs-bf*sq%df)%n0, compared:pairs from t
t: update clarity:signal%luck, needed:(luck*luck)%signal*signal from t
-1 ARM,": ",(string count fs)," cats, moves ",(string win 0)," to ",string win 1; show t
exit 0
