#!/usr/bin/env python3
"""What the cats of each arm do with a dog about (balance plan C.2): bites, catches, moves into walls and moves away from a near dog, against the first arm's (the
same seeds; the mean of the pairs and a 95% interval), and how often they move away from the dog by how far off it is. Measures: scripts/experiments/tally.py
python3 scripts/probes/dog_near.py results/TAG FROM ARM [ARM ...]      FROM: the move from which on it counts, at least 1; or FROM-TO"""
import glob, os, statistics as st, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "experiments"))
import tally

E = [0, 2, 5, 10, 15, 20, 30, 1e9]
T = {2: 12.71, 3: 4.30, 4: 3.18, 5: 2.78, 6: 2.57, 7: 2.45, 8: 2.36, 12: 2.20, 16: 2.13}
root, arms = sys.argv[1], sys.argv[3:]
since, until = ([int(x) for x in sys.argv[2].split("-")] + [10 ** 9])[:2]
tot = {}
print("% of moves that went away from the dog (about 50 by chance), by its gap", *["0-2", "2-5", "5-10", "10-15", "15-20", "20-30", "30+"], sep="\t")
for arm in arms:
    c, n, tot[arm] = [0] * 7, [0] * 7, {}
    for d in sorted(glob.glob(f"{root}/{arm}/s*")):
        q = tally.read(d)[since:until]
        if not q: continue
        tot[arm][os.path.basename(d)] = tally.of(q)
        for t in q:
            if t["gap"] >= 0 and t["along"] == t["along"]:
                k = next(i for i in range(7) if t["gap"] < E[i + 1])
                c[k] += t["along"] < -tally.STEP
                n[k] += 1
    print(f"{arm:24}", *[f"{100 * x / y:.0f}" if y else "-" for x, y in zip(c, n)], sep="\t")
print("bites and catches per 1,000 moves; into walls: % of moves; away: % of the moves with a dog within 20")
for arm in arms:
    both = sorted(set(tot[arm]) & set(tot[arms[0]]))
    o = []
    for k, name in (("bites", "bites"), ("catches", "catches"), ("walls", "into walls"), ("away", "away")):
        d = [tot[arm][s][k] - tot[arms[0]][s][k] for s in both]
        d = [x for x in d if x == x]
        v = [tot[arm][s][k] for s in both if tot[arm][s][k] == tot[arm][s][k]]
        gap = f" ({st.mean(d):+.0f} ± {T.get(len(d), 2) * st.stdev(d) / len(d) ** .5:.0f})" if arm != arms[0] and len(d) > 1 else ""
        o.append(f"{name} {st.mean(v):.0f}{gap}" if v else f"{name} -")
    print(f"{arm}, {len(both)} cats:", ", ".join(o))
