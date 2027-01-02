#!/usr/bin/env python3
"""Where does running away from a dog get lost (balance plan C.2)? By how far off the dog is, how straight away from it point, one after another: what is feared
(straight away from it), the push (the turn the small brain believes in), the way the cat chose (the push and the big brain together), and the move it made
(walls). 1: straight away, 0: anywhere, -1: at it. Also: how often a wall stopped it, and the push in units. From feeling_log, brain_log and world_ticks.
python3 scripts/probes/run_away_chain.py results/TAG FROM "ARM:P:STEEP:AT" ...   (--flinch, --flinch-steep, --flinch-at; today is 60:1:0.2)"""
import csv, glob, math, sys
E = [0, 2, 5, 10, 15, 20, 30, 1e9]; Q = math.pi / 4; SURE = 0.2
w = lambda d: (d + 50) % 100 - 50
def way(f): return sum(a * math.cos(i * Q) for i, a in enumerate(f)), sum(a * math.sin(i * Q) for i, a in enumerate(f))
def add(s, k, x, y, away):
    l = math.hypot(x, y)
    if l > 1e-6: s[k][0] += (x * math.cos(away) + y * math.sin(away)) / l; s[k][1] += 1
for spec in sys.argv[3:]:
    arm, P, S, AT = spec.split(":"); P, S, AT = float(P), float(S), float(AT)
    T = {n: [[0.0, 0] for _ in range(7)] for n in ("feared", "push", "chosen", "moved")}; N = [0] * 7; stop = [0] * 7; units = [0.0] * 7
    for d in sorted(glob.glob(f"{sys.argv[1]}/{arm}/s*")):
        r = list(csv.DictReader(open(d + "/world_ticks.csv"))); f = {int(x["bar"]): x for x in csv.DictReader(open(d + "/feeling_log.csv"))}
        b = {int(x["bar"]): x for x in csv.DictReader(open(d + "/brain_log.csv"))}
        for z, a in zip(r[int(sys.argv[2]) - 1:], r[int(sys.argv[2]):]):
            t = int(a["tick"])
            if a["dogGap"] in ("", "-1") or t not in f or t not in b: continue
            k = next(i for i in range(7) if float(a["dogGap"]) < E[i + 1]); away = float(a["dogWay"]) * Q + math.pi; N[k] += 1
            ways = [float(f[t][f"way{i}"]) for i in range(8)]; v = [float(f[t][f"turn{i}"]) for i in range(8)]
            m = min(ways); g = [(x - m) * ((x - m) / AT) ** (S - 1) if x > m else 0 for x in ways]
            x, y = way(g); add(T["feared"], k, -x, -y, away)
            sx, sy = way(v); sure = 0.25 * math.hypot(sx, sy)
            p = [0.25 / max(SURE, sure) * sum(v[q] * g[(i - q) % 8] for q in range(8)) for i in range(8)]
            p = [max(0, p[i]) + max(0, -p[(i + 4) % 8]) for i in range(8)]
            x, y = way(p); add(T["push"], k, x, y, away); units[k] += P * math.hypot(x, y)
            if b[t]["heading"] not in ("", "0n"): h = float(b[t]["heading"]) * Q; add(T["chosen"], k, math.cos(h), math.sin(h), away)
            dx, dy = w(float(a["catX"]) - float(z["catX"])), w(float(a["catY"]) - float(z["catY"]))
            if math.hypot(dx, dy) > .1: add(T["moved"], k, dx, dy, away)
            stop[k] += a["blocked"] == "1"
    print(f"{arm:12}", *["0-2", "2-5", "5-10", "10-15", "15-20", "20-30", "30+"], sep="\t")
    for n, s in T.items(): print(f"  {n:10}", *[f"{x / max(1, c):+.2f}" for x, c in s], sep="\t")
    print("  push units", *[f"{x / max(1, c):.1f}" for x, c in zip(units, N)], sep="\t"); print("  stopped   ", *[f"{x / max(1, c):.2f}" for x, c in zip(stop, N)], sep="\t"); print("  moves     ", *N, sep="\t")
