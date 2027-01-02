#!/usr/bin/env python3
"""How hard danger pushes the cat at each distance from a dog, and how straight away from it, for different shapes of the push (balance plan C.1).
From finished lives (feeling_log.csv, world_ticks.csv); the cats aren't raised again, so it says what the push would be, not what the cat would do.
A shape: push of a way = P * d * (d/REF)^(S-1), d: how much more dangerous the way is than the safest. mode "sum": that for every way; "whole": all ways' push is
scaled by the most dangerous way's (d/REF)^(S-1), so that the direction stays what it is today.
python3 scripts/probes/push_range.py LIVES [P]"""
import csv, glob, math, sys
E = [0, 2, 5, 10, 15, 20, 30, 1e9]
P = float(sys.argv[2]) if len(sys.argv) > 2 else 60
rows = []
for d in sorted(glob.glob(sys.argv[1] + "/s*")):
    w = {int(r["tick"]): r for r in csv.DictReader(open(d + "/world_ticks.csv"))}
    for r in csv.DictReader(open(d + "/feeling_log.csv")):
        t = w.get(int(r["bar"]))                         # (dogGap and dogWay are of what the senses of that tick showed)
        if t and int(r["bar"]) > 300: rows.append(([float(r[f"way{i}"]) for i in range(8)], t))
def far(t):
    g = t["dogGap"]
    if t["dogWay"] in ("", "-1") or g in ("", "-1"): return 7
    return next(i for i in range(7) if float(g) < E[i + 1])
U = [(math.cos(math.pi * i / 4), math.sin(math.pi * i / 4)) for i in range(8)]
def push(ways, s, ref, mode):
    m = min(ways); d = [x - m for x in ways]; top = max(d)
    if top <= 0: return (0, 0)
    f = [P * x * ((top if mode == "whole" else x) / ref) ** (s - 1) if x > 0 else 0 for x in d]
    return (-sum(a * u[0] for a, u in zip(f, U)), -sum(a * u[1] for a, u in zip(f, U)))
print("gap to the nearest dog:", *["0-2", "2-5", "5-10", "10-15", "15-20", "20-30", "30+", "none seen"], sep="\t")
n = [0] * 8
for _, t in rows: n[far(t)] += 1
print("moves\t", *n, sep="\t")
for s, ref, mode in [(1, 1, "sum"), (2, .1, "sum"), (2, .1, "whole"), (3, .1, "sum"), (3, .1, "whole"), (3, .2, "whole")]:
    size = [0.0] * 8; straight = [0.0] * 8
    for ways, t in rows:
        k = far(t); x, y = push(ways, s, ref, mode); l = math.hypot(x, y); size[k] += l
        if k < 7 and l > 0: a = float(t["dogWay"]) * math.pi / 4; straight[k] -= (x * math.cos(a) + y * math.sin(a)) / l
    print(f"S={s} REF={ref} {mode}: units", *[f"{a / max(1, b):.1f}" for a, b in zip(size, n)], sep="\t")
    if mode == "sum": print("   straight away", *[f"{a / max(1, b):+.2f}" for a, b in zip(straight[:7], n)], sep="\t")
