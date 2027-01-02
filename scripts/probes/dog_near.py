#!/usr/bin/env python3
"""What the cats of each arm do with a dog about: bites, catches and moves into walls per 1,000 moves against the first arm's (the same seeds; the means of the
pairs and a 95% interval), and how much they go towards the dog (1 at it, -1 away) by how far off it is (balance plan C.2).
python3 scripts/probes/dog_near.py results/TAG FROM ARM [ARM ...]      FROM: the move from which on it counts, at least 1; or FROM-TO"""
import csv, glob, math, statistics as st, sys

E = [0, 2, 5, 10, 15, 20, 30, 1e9]
T = {2: 12.71, 3: 4.30, 4: 3.18, 5: 2.78, 6: 2.57, 7: 2.45, 8: 2.36, 12: 2.20, 16: 2.13}
root, arms = sys.argv[1], sys.argv[3:]
since, until = ([int(x) for x in sys.argv[2].split("-")] + [10 ** 9])[:2]
w = lambda d: (d + 50) % 100 - 50
tot = {}
print("towards the dog, its gap", *["0-2", "2-5", "5-10", "10-15", "15-20", "20-30", "30+"], sep="\t")
for arm in arms:
    c, n = [0.0] * 7, [0] * 7
    tot[arm] = {}
    for d in sorted(glob.glob(f"{root}/{arm}/s*")):
        r = list(csv.DictReader(open(d + "/world_ticks.csv")))
        q = r[since:until]
        if not q: continue
        tot[arm][d.split("/")[-1]] = [1000 / len(q) * sum(x[k] not in ("", "0") for x in q) for k in ("bitten", "caught", "blocked")]
        for z, a in zip(r[since - 1:], q):      # a row's dogGap and dogWay are of before its move, catX of after it
            if a["dogGap"] in ("", "-1"): continue
            k = next(i for i in range(7) if float(a["dogGap"]) < E[i + 1])
            dx, dy = w(float(a["catX"]) - float(z["catX"])), w(float(a["catY"]) - float(z["catY"]))
            if math.hypot(dx, dy) > .1:
                c[k] += math.cos(math.atan2(dy, dx) - float(a["dogWay"]) * math.pi / 4)
                n[k] += 1
    print(f"{arm:24}", *[f"{x / max(1, y):+.2f}" for x, y in zip(c, n)], sep="\t")
for arm in arms:
    both = sorted(set(tot[arm]) & set(tot[arms[0]]))
    o = []
    for i, name in enumerate(("bites", "catches", "into walls")):
        d = [tot[arm][s][i] - tot[arms[0]][s][i] for s in both]
        gap = f" ({st.mean(d):+.0f} ± {T.get(len(d), 2) * st.stdev(d) / len(d) ** .5:.0f})" if arm != arms[0] and len(d) > 1 else ""
        o.append(f"{name} {st.mean(tot[arm][s][i] for s in both):.0f}{gap}")
    print(f"{arm}, {len(both)} cats:", ", ".join(o))
