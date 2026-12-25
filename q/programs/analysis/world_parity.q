/ Do the q world and the Godot world give the scripted cats the same hunting? (viewer plan G2; world_parity.sh)
/ Usage (repo root): q q/programs/analysis/world_parity.q results/parity_TAG < /dev/null
/ The arms are named q_WORLD_POLICY and godot_WORLD_POLICY. The two worlds draw different random numbers, so seeds
/ aren't pairs: each difference is between two independent groups (Welch). z is the difference in standard errors; if the worlds
/ are the same, about 1 row in 20 has |z| > 2 and hardly any has |z| > 3, and the z's have mean 0 and sd 1.

\c 80 200
\l q/modules/analysis/arms.q
if[1<>count .z.x; -2 "usage: q q/programs/analysis/world_parity.q results/parity_TAG"; exit 1]
top: .arm.strip first .z.x
TYPES: `bars`catches`meanAlignment`visibleFrac`blockedFrac`dogContacts!"IIFFFI"
one:{[d;s] f: hsym `$d,"/",s,"/summary.csv"; first ((TYPES `$"," vs first read0 f);enlist ",") 0: f}
arms: string {x where any x like/: ("q_*";"godot_*")} key hsym `$top
runs: raze {[a] p: "_" vs a; d: top,"/",a;
  {[p;r] (`side`world`policy!`$p),r}[p] each one[d] each .arm.runs[d;"summary.csv"]} each arms
runs: update per1k:1000*catches%bars, bites:1000*dogContacts%bars from runs
/ difference of two groups' means, in standard errors (null if neither varies)
z:{[a;b] a: a where not null a; b: b where not null b; se: sqrt ((var a)%-1+count a)+(var b)%-1+count b; $[0=se; 0n; (avg[a]-avg b)%se]}
row:{[k] a: select from runs where world=k`world, policy=k`policy, side=`godot; b: select from runs where world=k`world, policy=k`policy, side=`q;
  k,`seeds`godot`q`pct`z`zAlign`zSeen`zBlocked`zBites!(count a; avg a`per1k; avg b`per1k; 100*-1+(avg a`per1k)%avg b`per1k),
    z'[a `per1k`meanAlignment`visibleFrac`blockedFrac`bites;b `per1k`meanAlignment`visibleFrac`blockedFrac`bites]}
t: row each distinct select world, policy from runs
-1 "Catches per 1,000 bars in each world, and differences (Godot - q) in standard errors:";
show t;
zs: {x where not null x} raze t `z`zAlign`zSeen`zBlocked`zBites
-1 "";
-1 (string count zs)," comparisons: mean z ",(.Q.f[2;avg zs]),", sd ",(.Q.f[2;dev zs]),"; |z| > 2: ",(string sum 2<abs zs)," (expected ",(.Q.f[1;0.0455*count zs]),"); |z| > 3: ",(string sum 3<abs zs)," (expected ",(.Q.f[1;0.0027*count zs]),")";
