#!/usr/bin/env python3
"""How far round can what an eye sees turn the cat? From pull_map.q's files: for each cone, how strongly a unit pulls towards the thing seen
(1: straight at it, below 0: away), how much is let go, and the chance that it leaves 0 to 4 eighths of a turn from where the thing is
(4: the opposite way). What has no chance in a newborn can't be taught: a lesson only strengthens ways that energy takes.
Usage: scripts/probes/ways_across.py OUT.csv ...     (several brains: their mean)"""
import csv
import math
import sys

import numpy as np

CONES = ["red narrow", "green narrow", "blue narrow", "red wide", "green wide", "blue wide"]

rows = [r for f in sys.argv[1:] for r in csv.DictReader(open(f))]
if not rows:
    sys.exit(__doc__)
eyes = [r for r in rows if r["sense"] in ("left", "right")]
receptors = 1 + max(int(r["at"]) for r in eyes)
print(f"{len(sys.argv) - 1} brains\n{'':13} towards  let go   chance to leave 0, 1, 2, 3, 4 eighths of a turn away")
for cone, name in enumerate(CONES):
    towards, gone, away = [], [], []
    for r in (r for r in eyes if int(r["cell"]) == cone):
        at = 8 * (int(r["at"]) + 0.5) / receptors      # where it looks, in eighths of a turn
        a = at * math.pi / 4
        towards.append(float(r["x"]) * math.cos(a) + float(r["y"]) * math.sin(a))
        gone.append(float(r["gone"]))
        o = np.zeros(5)
        for d in range(8):
            o[min(4, round(abs((d - at + 4) % 8 - 4)))] += float(r[f"d{d}"])
        away.append(o)
    print(f"{name:13} {np.mean(towards):+.2f}    {np.mean(gone):.2f}    " + "  ".join(f"{x:.1e}" for x in np.mean(away, 0)))
