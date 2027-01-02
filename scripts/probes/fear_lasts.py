#!/usr/bin/env python3
"""If fear lasted a few moves, which way would the cat have chosen (balance plan C.2)? Each move of finished lives is decided again from what was logged: the big
brain's own pulls and the small brain's turns, with the push from a fear that lasts. Only that one move: what would have come of it isn't known. 1: straight away from the dog, -1: at it.
Ways to last: mean N: an average that fades over N moves; peak F: never less than F times what it was a move ago.
python3 scripts/probes/fear_lasts.py results/TAG/ARM FROM [mean:5:120:1:1 ...]"""
import csv, glob, math, sys
E = [0, 2, 5, 10, 15, 20, 30, 1e9]; Q = math.pi / 4; C = [math.cos(i * Q) for i in range(8)]; Z = [math.sin(i * Q) for i in range(8)]
way = lambda f: (sum(a * c for a, c in zip(f, C)), sum(a * s for a, s in zip(f, Z)))
L = []
for d in sorted(glob.glob(sys.argv[1] + "/s*")):
    w = {int(x["tick"]): x for x in csv.DictReader(open(d + "/world_ticks.csv"))}; b = {int(x["bar"]): x for x in csv.DictReader(open(d + "/brain_log.csv"))}; l = []
    for x in csv.DictReader(open(d + "/feeling_log.csv")):
        t = int(x["bar"])
        if t not in w or t not in b: continue
        v = [float(x[f"turn{i}"]) for i in range(8)]; s = way(v)
        g = w[t]["dogGap"]; k = 7 if g in ("", "-1") else next(i for i in range(7) if float(g) < E[i + 1])
        mw = None
        l.append((t, [float(x[f"way{i}"]) for i in range(8)], v, 0.25 / max(0.2, 0.25 * math.hypot(*s)), way([float(n) for n in b[t]["outs"].split()]), k, float(w[t]["dogWay"] or 0) * Q + math.pi))
    L.append(l)
def score(last, n, P, S, AT):
    s = [[0.0, 0.0, 0] for _ in range(8)]
    for l in L:
        f = None
        for t, now, v, h, own, k, away in l:
            f = now if f is None or last == "none" else [a + (b - a) / n for a, b in zip(f, now)] if last == "mean" else [max(b, n * a) for a, b in zip(f, now)]
            if t < int(sys.argv[2]): continue
            m = min(f); g = [(a - m) * ((a - m) / AT) ** (S - 1) if a > m else 0 for a in f]
            p = [h * sum(v[q] * g[(i - q) % 8] for q in range(8)) for i in range(8)]; p = [max(0, p[i]) + max(0, -p[(i + 4) % 8]) for i in range(8)]
            x, y = way(p); s[k][0] += P * math.hypot(x, y); x, y = P * x + own[0], P * y + own[1]; r = math.hypot(x, y); s[k][2] += 1
            if r: s[k][1] += (x * math.cos(away) + y * math.sin(away)) / r
    return [a[1] / max(1, a[2]) for a in s[:7]], [a[0] / max(1, a[2]) for a in s]
print("lasts, P, steep, at     ", *["0-2", "2-5", "5-10", "10-15", "15-20", "20-30", "30+", "| units: 0-2, 10-15, 20-30, none"], sep="\t")
S = [("none", 0, 60, 1, 1), ("mean", 3, 120, 1, 1), ("mean", 5, 120, 1, 1), ("mean", 8, 120, 1, 1), ("mean", 5, 240, 1, 1), ("mean", 3, 120, 1.5, .05), ("mean", 5, 120, 1.5, .05), ("mean", 5, 120, 2, .05), ("mean", 5, 240, 2, .05), ("mean", 5, 120, 3, .05), ("peak", .7, 60, 1, 1), ("peak", .85, 60, 1, 1)]
if len(sys.argv) > 3: S = [(a.split(":")[0], *map(float, a.split(":")[1:])) for a in sys.argv[3:]]      # how it lasts : N or F : P : steep : at
for c in S:
    a, u = score(*c); print(f"{str(c):26}", *[f"{x:+.2f}" for x in a], f"| {u[0]:.0f} {u[3]:.0f} {u[5]:.0f} {u[7]:.0f}", sep="\t")
