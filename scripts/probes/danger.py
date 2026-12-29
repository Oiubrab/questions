"""Can a very coarse look at the world learn, from hurts alone, that a hurt is near? (pain plan §1.4)

A simple learner (logistic regression, move by move, knowing only what has happened so far) lives through recorded senses. It sees how much of
each kind of cone is lit all round and how many whiskers touch, without directions, and, in the second version, how much each has changed over
the last CHANGE moves. It is told only when the cat was hurt. This is not the cat's brain: it says what there is to be learned.

Usage: python3 scripts/probes/danger.py bites|hits LIFE.tape ...      (tapes: --record-senses; a cat each; scored on the second half of life)
"""
import json
import sys
from concurrent.futures import ProcessPoolExecutor

import numpy as np

AHEAD = 5       # moves: "soon"
CHANGE = 3      # moves over which a change is measured
RATE = 0.1      # the learner's
CELLS = 6       # of a receptor: red, green, blue cone for narrow things, then for wide ones
NAMES = ["red narrow", "green narrow", "blue narrow", "red wide", "green wide", "blue wide", "whiskers"]


def ranking(d, y):
    """The chance that a moment before a hurt was ranked above one that wasn't (0.5: chance)"""
    order = np.lexsort((np.random.default_rng(1).random(len(d)), d))
    r = np.empty(len(d))
    r[order] = np.arange(1, len(d) + 1)
    p = y > 0
    return (r[p].mean() - (p.sum() + 1) / 2) / (~p).sum()


def learn(z, y):
    w = np.zeros(z.shape[1])
    seen = np.full(z.shape[1], 1e-2)
    says = np.zeros(len(y))
    chance = lambda row: 1 / (1 + np.exp(-np.clip(row @ w, -30, 30)))
    for t in range(len(y)):
        says[t] = chance(z[t])
        if t >= AHEAD:                       # only now is it known how move t-AHEAD ended
            e = (y[t - AHEAD] - chance(z[t - AHEAD])) * z[t - AHEAD]
            seen += e * e
            w += RATE * e / np.sqrt(seen)
    return says, w


def life(job):
    what, path = job
    look, hurt = [], []
    for line in open(path):
        m = json.loads(line)
        if m["t"] == "senses":
            lit = sum(np.array(m[eye]).reshape(-1, CELLS).sum(0) for eye in ("left", "right"))
            look.append([*(lit / 20), sum(m["whiskers"]) / 4])
            hurt.append(False)
        elif m["t"] == ("bitten" if what == "bites" else "judged") and (what == "bites" or m["blocked"]):
            hurt[-1] = True
    look, hurt = np.array(look), np.array(hurt)
    n = len(hurt)
    y = np.array([hurt[t + 1:t + 1 + AHEAD].any() for t in range(n)], float)
    change = np.r_[np.zeros((CHANGE, look.shape[1])), look[CHANGE:] - look[:-CHANGE]]
    half, one, out = slice(n // 2, n), np.ones((n, 1)), []
    for z in (np.c_[look, one], np.c_[look, change, one]):
        says, w = learn(z, y)
        d, yy = says[half], y[half]
        out += [ranking(d, yy), yy[d >= np.quantile(d, .9)].mean(), yy[d <= np.quantile(d, .5)].mean()]
    return out, w


if __name__ == "__main__":
    if len(sys.argv) < 3 or sys.argv[1] not in ("bites", "hits"):
        sys.exit(__doc__)
    with ProcessPoolExecutor() as pool:
        r = list(pool.map(life, [(sys.argv[1], p) for p in sys.argv[2:]]))
    a = np.array([x[0] for x in r])
    print(f"{sys.argv[1]}, {len(r)} cats, second half of life: mean (lowest to highest cat)")
    for i, seen in enumerate(("how much is in view", "... and how it changes")):
        for j, name in enumerate(("ranking", f"hurt within {AHEAD} moves, most dangerous tenth", "hurt soon, safest half")):
            c = a[:, 3 * i + j]
            print(f"  {seen:24}{name:46}{c.mean():.3f} ({c.min():.3f} to {c.max():.3f})")
    w = np.mean([x[1] for x in r], 0)
    print("  weights, amount:", ", ".join(f"{n} {v:.2f}" for n, v in zip(NAMES, w)))
    print("  weights, change:", ", ".join(f"{n} {v:.2f}" for n, v in zip(NAMES, w[len(NAMES):])))
