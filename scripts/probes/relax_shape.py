#!/usr/bin/env python3
"""One crossing with 8 routes, no cat: what the SHAPE of relaxation does to learning and relearning (balance plan, stage A).

  python3 scripts/probes/relax_shape.py [use=600] [crossings=150] [before=3000] [after=6000]

Each move every weight loses a share of itself, never more than 0.9 of it, and stops at the floor. The shapes, where r is the
share a weight of 10,000 loses and x = weight / 10,000:
  same     r                             every weight the same share (today's shape; today r = 0.125%)
  step     r, and r/2 below 5,000        the user's example of 2027-01-02
  root     r x^0.5                       between same and line
  line     a + (r-a) x                   rate and acceleration: the first two terms of the series; a = 0.125%
  square   a + (r-a) x^2                 rate and the third term
Each move a crossing is used with chance f. One route is drawn in proportion to its weight and gains `use`; then a lesson
multiplies it by e^L (good) or e^-L (bad), and the lesson is right with chance q. After `before` moves another route is the
right one. Printed for three kinds of crossing: the share of the choice the right route has before the change, and how many moves
after it the new right route takes until it has half. A sketch to compare shapes with: its numbers aren't the cat's.
"""
import sys
from multiprocessing import Pool
import numpy as np
USE, N, T0, T1 = (int(a) for a in (sys.argv[1:] + [600, 150, 3000, 6000][len(sys.argv) - 1:]))
FLOOR, CAP, REF, L, A = 100.0, 2e6, 1e4, 0.33, 0.00125
SHAPES = {
    "same":   lambda r, x: r + 0 * x,
    "step":   lambda r, x: np.where(x < 0.5, r / 2, r),
    "root":   lambda r, x: r * np.sqrt(x),
    "line":   lambda r, x: A + (r - A) * x,
    "square": lambda r, x: A + (r - A) * x * x}
RATES = [0.00125, 0.0025, 0.005, 0.01, 0.02, 0.05]
CASES = {"often, clear": (1.0, 0.9), "often, unclear": (1.0, 0.6), "seldom, clear": (0.05, 0.9)}

def run(case):
    f, q = case
    g = np.random.default_rng(7)
    r = np.array(RATES)[:, None, None]
    w = g.uniform(25, 1000, (len(SHAPES), len(RATES), N, 8)).clip(FLOOR)
    s, k, n = np.ogrid[:len(SHAPES), :len(RATES), :N]
    dim = (len(SHAPES), len(RATES), N)
    before, smooth, half = 0, np.zeros(dim[:2]), np.full(dim[:2], -1)
    for t in range(T0 + T1):
        right = 0 if t < T0 else 4
        c = w.cumsum(3)
        o = (g.random((*dim, 1)) * c[..., -1:] > c).sum(3).clip(0, 7)
        on = g.random(dim) < f
        good = (o == right) == (g.random(dim) < q)
        old = w[s, k, n, o]
        w[s, k, n, o] = np.where(on, np.clip((old + USE) * np.exp(np.where(good, L, -L)), FLOOR, CAP), old)
        for i, shape in enumerate(SHAPES.values()):
            w[i] = np.maximum(FLOOR, w[i] * (1 - np.minimum(0.9, shape(r, w[i] / REF))))
        share = (w[..., right] / w.sum(3)).mean(2)
        if T0 - 200 <= t < T0: before = before + share / 200
        if t >= T0:
            smooth += (share - smooth) / 20
            half[(half < 0) & (smooth >= 0.5)] = t - T0
    return before, half

if __name__ == "__main__":
    with Pool(3) as pool: res = pool.map(run, CASES.values())
    print(f"use {USE}: share of the right route before the change, moves until the new one has half (-: never in {T1})")
    print(f"{'shape':<8}{'at 10,000':>10}" + "".join(f"{c:>18}" for c in CASES))
    for i, name in enumerate(SHAPES):
        for j, r in enumerate(RATES):
            print(f"{name:<8}{r:>10.3%}" + "".join(f"{b[i, j]:>12.2f}{h[i, j] if h[i, j] >= 0 else '-':>6}" for b, h in res))
