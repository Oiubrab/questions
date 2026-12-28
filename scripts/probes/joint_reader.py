"""Would an eye that looks at colours together see the mouse better than one that weighs each by itself? (sight-sorting plan §1, no brain)
  python3 scripts/probes/joint_reader.py TAPE [TAPE ...]     tapes: --record-senses, one a cat, 16 receptors
Each reader says which way a mouse in sight lies (with several: the one it points to best), from what the eyes report, and is the best of its kind (least squares, the same
for every direction). It is fitted on half of the cats and tried on the others: the mean cosine to the mouse, 1 is straight at it.
  each alone    every cone has one weight, whatever else is lit: all that today's brain can be (THEORY.md 13.5)
  capped        ... after each kind of cone was scaled down so that together they weigh as much in a crowded view as in an empty one
  a receptor    a weight for each pattern of a receptor's six cones
  and beside it ... and for each pattern of what it sees beside how much of each colour its two neighbours see"""
import sys, json, numpy as np

def load(f):
    eyes, way, last = [], [], None
    for line in open(f):
        m = json.loads(line)
        if m["t"] == "senses": last = m
        elif m["t"] == "judged" and last is not None and m.get("mice"):
            eyes.append([last["left"], last["right"]]); way.append(m["mice"])
    return np.array(eyes, float), way

def turn(f, n):                     # f: (views, eyes, receptors, features), added up all round with each receptor's own direction
    a = (np.arange(n) + .5) * 2 * np.pi / n; z = np.exp(1j * a)
    g = np.einsum("verf,r->vef", f, z); return g.reshape(len(g), -1)

def onehot(k, n): return np.eye(n, dtype=np.float32)[k]
def readers(x):                     # x: (views, 2, receptors, 6)
    lit = x > 0; pat = np.zeros(x.shape[:3], int)
    for c in range(6): pat = pat * 3 + x[..., c].astype(int)
    col = lit[..., :3] | lit[..., 3:]; nb = np.roll(col, 1, 2).astype(int) + np.roll(col, -1, 2); side = nb[..., 0] * 9 + nb[..., 1] * 3 + nb[..., 2]
    low = (lit * (1 << np.arange(6))).sum(-1)
    yield "each alone", x
    yield "capped", x / np.maximum(1, x.sum(2, keepdims=True))
    yield "a receptor", onehot(pat, 729)
    yield "and beside it", np.concatenate([onehot(pat, 729), onehot(low * 27 + side, 64 * 27)], -1)

data = [load(f) for f in sys.argv[1:]]; n = data[0][0].shape[2] // 6
print(f"{len(data)} cats, {sum(len(w) for _, w in data)} views with a mouse in sight")
half = [i % 2 for i in range(len(data)) for _ in data[i][1]]; half = np.array(half)
X = np.concatenate([d[0].reshape(-1, 2, n, 6) for d in data]); W = [w for d in data for w in d[1]]
for name, f in readers(X):
    F = np.concatenate([turn(f[i:i + 500], n) for i in range(0, len(f), 500)]).astype(np.complex64); keep = np.abs(F).sum(0) > 0; F = F[:, keep]
    best = []; angles = [np.pi / 4 * np.array(w) for w in W]
    for lam in (3., 30., 300.):
        s = []
        for h in (0, 1):
            tr, te = half == h, half != h; at = np.where(tr)[0]; G = F[tr].conj().T; A = G @ F[tr] + lam * np.eye(F.shape[1])
            t = np.array([np.exp(1j * angles[i]).mean() for i in at])      # with several mice: first the middle of them, then whichever it points to best
            for _ in range(4 if max(map(len, W)) > 1 else 1):
                w = np.linalg.solve(A, G @ t); a = np.angle(F[tr] @ w)
                t = np.array([np.exp(1j * angles[i][np.argmax(np.cos(a[j] - angles[i]))]) for j, i in enumerate(at)])
            a = np.angle(F[te] @ w); s += [np.cos(a[j] - angles[i]).max() for j, i in enumerate(np.where(te)[0])]
        best.append(np.mean(s))
    print(f"  {name:15s}{max(best):6.3f}")
