#!/usr/bin/env python3
"""scripts/experiments/change_report.py results/fe_TAG  (after fundamental.sh TAG with the stage change): what a cat is judged by (tally.py), in each 1,000
moves after a change, beside cats raised in that world at the same age"""
import glob, os, sys
import tally

top = sys.argv[1]
plan = {l.split()[0]: l.split()[1:] for l in open(top + "/plan.txt") if l.split()}
H, B, Q = int(plan["half"][0]), int(plan["back"][0]), 1000


def lives(p):
    return [tally.read(d) for d in sorted(glob.glob(p + "/s*")) if os.path.exists(d + "/summary.csv")]


def cell(cats, a, b):
    ticks = [t for c in cats for t in c[a:b]]
    if not ticks: return f"{'':26}"
    k = tally.of(ticks)
    away = "  -" if k["away"] != k["away"] else f"{k['away']:3.0f}"
    return f"{k['catches']:6.1f} {k['bites']:6.1f} {away} {k['walls']:6.1f}   "


print("In each cell: catches and bites per 1,000 moves, % of the moves near a dog that went away from it (-: no dog near), % of moves that a wall stopped")
for arm in plan["arms"]:
    print(f"\n{arm}")
    for ch in plan["changes"]:
        name, w1, w2 = ch.split(":")
        C, N1, N2 = (lives(f"{top}/{arm}/{x}") for x in (name, w1, w2))
        print(f" {name} ({len(C)} cats) {w1} -> {w2} -> {w1}")
        for says, cats, at in (("before, last 1,000", C, [H - Q]), ("changed cats, each 1,000 after", C, range(H, 2 * H, Q)), ("newborns in that world", N2, range(0, H, Q)),
                               ("back again, each 1,000", C, range(2 * H, 2 * H + B, Q)), ("cats that never left, same age", N1, range(2 * H, 2 * H + B, Q))):
            if at: print(f"   {says:31}", *[cell(cats, a, a + Q) for a in at], sep=" | ")
