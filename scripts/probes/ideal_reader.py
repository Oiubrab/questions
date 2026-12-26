"""How well could a perfect reader tell a mouse from a dog by what the eyes' receptors send? (vision plan V.S1, no brain)
  python3 scripts/probes/ideal_reader.py [SCENES]
One animal in an open field: mouse (radius 1) 3-40 units away, dog (radius 3) 5-30. A receptor sends 1 unit when anything is in it and 2
when over half of it is filled. Two eyes sit `apart` units apart across the last heading, one of 8, which the reader knows ("told") or
doesn't. The reader has seen half the scenes and names the kind that was commoner for the same input in the rest; chance is 0.50."""
import sys, numpy as np
M = int(sys.argv[1]) if len(sys.argv) > 1 else 400000
rng = np.random.default_rng(1)

def eye(ox, oy, x, y, rad, n):
    dx, dy = x - ox, y - oy; d = np.hypot(dx, dy); h = np.arcsin(np.minimum(1, rad / d)); a = np.arctan2(dy, dx); w = 2 * np.pi / n
    k = np.arange(n)[None, :] * w; f = np.zeros((len(x), n))
    for turn in (-2 * np.pi, 0, 2 * np.pi):
        f += np.clip(np.minimum(k + w, (a + h)[:, None] + turn) - np.maximum(k, (a - h)[:, None] + turn), 0, None)
    f /= w; return (f > 1e-9).astype(np.int8) + (f > .5)

def score(n, eyes, apart, told):
    kind = rng.integers(0, 2, M); d = np.where(kind, rng.uniform(5, 30, M), rng.uniform(3, 40, M)); a = rng.uniform(0, 2 * np.pi, M)
    x, y = d * np.cos(a), d * np.sin(a); h = rng.integers(0, 8, M); rad = np.where(kind, 3., 1.)
    if eyes == 1: v = eye(0 * x, 0 * x, x, y, rad, n)
    else:
        c, s = np.cos(h * np.pi / 4) * apart / 2, np.sin(h * np.pi / 4) * apart / 2
        v = np.concatenate([eye(s, -c, x, y, rad, n), eye(-s, c, x, y, rad, n)], 1)
    key = np.zeros(M, np.uint64)
    for j in range(v.shape[1]): key = key * np.uint64(1099511628211) + v[:, j].astype(np.uint64) + np.uint64(7)
    if told and eyes == 2: key = key * np.uint64(1099511628211) + h.astype(np.uint64)
    _, i = np.unique(key, return_inverse=True); tr = np.arange(M) < M // 2; c = np.zeros((i.max() + 1, 2)); np.add.at(c, (i[tr], kind[tr]), 1)
    ok = (c[i, 1] > c[i, 0]) == kind; te = ~tr
    return ok[te].mean(), ok[te & (kind == 0) & (d < 12)].mean(), ok[te & (kind == 1) & (d > 20)].mean()

print(f"{'':34s}{'right':>7s}{'near mouse (<12)':>18s}{'far dog (>20)':>15s}")
for n in (8, 16, 32):
    for eyes, apart, told in ((1, 0, 0), (2, 2, 1), (2, 4, 1), (2, 4, 0), (2, 8, 1)):
        a, b, c = score(n, eyes, apart, told)
        print(f"{n:3d} receptors, " + (f"{eyes} eye           " if eyes == 1 else f"{eyes} eyes {apart} apart{'' if told else ' (untold)'}").ljust(20) + f"{a:7.2f}{b:18.2f}{c:15.2f}")
