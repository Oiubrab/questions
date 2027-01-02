#!/usr/bin/env python3
"""How does a cat come to be bitten (balance plan C.2)? The last three moves before each bite, and beside them three moves in a row with a dog within 15 that weren't followed by a bite.
For each: how far it went, how often a wall stopped it, how straight away from the nearest dog it went, whether a mouse was in sight and how straight at it it went.
Then the bites by their first reason: a wall stopped it, it hardly moved (under 1.5 units a move; a dog runs 3), it ran at the dog (over 0.3), it ran and was caught all the same.
python3 scripts/probes/before_bites.py results/TAG/ARM [FROM-TO]"""
import csv, glob, math, sys
a = sys.argv[1]; lo, hi = [int(x) for x in sys.argv[2].split("-")] if len(sys.argv) > 2 else (4, 10 ** 9)
w = lambda d: (d + 50) % 100 - 50
B, O, why = [], [], {}
for d in sorted(glob.glob(a + "/s*")):
    r = list(csv.DictReader(open(d + "/world_ticks.csv"))); m = [None]
    for z, x in zip(r, r[1:]):
        dx, dy = w(float(x["catX"]) - float(z["catX"])), w(float(x["catY"]) - float(z["catY"])); l = math.hypot(dx, dy); g = x["dogGap"] not in ("", "-1")
        q = float(x["dogWay"]) * math.pi / 4 if g else 0
        aim = float(x["alignment"]) if x["visible"] == "1" and x["alignment"] not in ("", "nan") else None
        m.append((l, x["blocked"] == "1", -(dx * math.cos(q) + dy * math.sin(q)) / l if g and l > .1 else None, aim, float(x["dogGap"]) if g else 99, x["bitten"] not in ("", "0")))
    for i in range(max(4, lo), min(hi, len(m))):
        t = m[i - 2:i + 1]
        if any(y[5] for y in t[:-1]) or t[0][4] > 15: continue
        (B if t[-1][5] else O).append(t)
mean = lambda s: sum(s) / max(1, len(s))
def line(n, T):
    f = lambda k: [y[k] for t in T for y in t if y[k] is not None]
    print(f"{n:12} {len(T):6}  units a move {mean(f(0)):.1f}  stopped by a wall {mean(f(1)):.2f}  away from the dog {mean(f(2)):+.2f}  at the mouse {mean(f(3)):+.2f}")
print(a); line("bitten", B); line("not bitten", O)
for t in B:
    away = mean([y[2] for y in t if y[2] is not None])
    k = "a wall stopped it" if any(y[1] for y in t) else "hardly moved" if mean([y[0] for y in t]) < 1.5 else "ran at the dog" if away < -.3 else "ran away, caught" if away > .3 else "ran past it"
    why[k] = why.get(k, 0) + 1
print("  ", ", ".join(f"{k} {100 * v / len(B):.0f}%" for k, v in sorted(why.items(), key=lambda q: -q[1])))
