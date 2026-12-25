"""Can this kind of brain tell two things apart at all? Finds the best weights it could ever have, without learning.

A unit of energy walks from cell to cell; where it goes next depends only on the cell it is in and the side it came in
from (brain.q stepNeuron). So the brain is a Markov chain (researchNotes/THEORY.md), and this script climbs the
gradient of "a unit sent in by the mouse leaves towards the mouse, one sent in by the dog leaves away from it".
Weights stay within the brain's own range (floor : cap = 1 : 20,000). Low-density limit: units don't meet.
Score: mean cosine of the move to what is wanted; the most 8 directions allow is cos(22.5 deg) = 0.924.
It is a local search, so a score is what is certainly possible; a low one may only mean a harder search.

  python3 scripts/probes/tell_apart.py STEPS LAYOUT RESTARTS      LAYOUT counts from 0, in the order of layouts()
  for w in $(seq 0 13); do echo $w; done | OPENBLAS_NUM_THREADS=1 xargs -P 8 -I{} python3 scripts/probes/tell_apart.py 12 {} 4
Needs numpy. Results: the vision plan, section 8.1.
"""
import sys
import numpy as np

DR = np.array([-1, -1, -1, 0, 0, 1, 1, 1]); DC = np.array([-1, 0, 1, -1, 1, -1, 0, 1])   # directions.q
BIAS = np.array([.5, .5, .5, 1, 1, 1.5, 1.8, 1.5])
RANGE = np.log(20000.0)          # cap / floor (params: 2,000,000 / 100)
ABOVE = 6; SIDE = 5              # incoming labels 7 (sight) and 6 (dog, touch), counted from 0

TH = (0.5 + np.arange(8)) * np.pi / 4      # middle of each vision slice
MV = np.arange(8) * np.pi / 4              # slot -> direction, in angle order
COS = np.cos(TH[:, None] - MV[None, :])    # slice x slot


class Net:
    """Grids joined by their outputs. grids: name -> (rows, cols, {output column: slot}); joins: (from, slot) -> (to, col, label)."""
    def __init__(self, grids, joins):
        self.off = {}; n = 0
        for g, (r, c, _) in grids.items():
            self.off[g] = n; n += r * c * 8
        self.n = n; self.grids = grids
        self.to = np.full((n, 8), n + 8)               # target state; n..n+7 the move slots; n+8 nowhere
        for g, (nr, nc, outs) in grids.items():
            for r in range(nr):
                for c in range(nc):
                    for m in range(8):
                        tr, tc = r + DR[m], c + DC[m]
                        if 0 <= tr < nr and 0 <= tc < nc: t = self.at(g, tr, tc, 7 - m)
                        elif tr == nr and tc in outs:
                            j = joins.get((g, outs[tc])); t = self.at(*[j[0], 0, j[1], j[2]]) if j else n + outs[tc]
                        else: continue
                        for d in range(8): self.to[self.at(g, r, c, d), m] = t
        self.ok = self.to < n + 8
        self.cell_to = self.to[::8]                    # the target depends on the cell and the move, not on the label
        order = np.argsort(self.cell_to.ravel(), kind="stable"); self.order = order
        self.got, self.first = np.unique(self.cell_to.ravel()[order], return_index=True)

    def at(self, g, r, c, d): return self.off[g] + (r * self.grids[g][1] + c) * 8 + d

    def best(self, starts, want, steps, iters=600, restarts=6, seed=1, lr=0.15):
        """starts: list of states; want: starts x 8 slots. Returns best score and its policy."""
        rng = np.random.default_rng(seed); S = len(starts); n = self.n
        top = (-9, None)
        for _ in range(restarts):
            z = rng.normal(0, 1.0, (n, 8)); m1 = np.zeros_like(z); m2 = np.zeros_like(z)
            for it in range(iters + 1):
                w = np.exp(RANGE / (1 + np.exp(-z))) * BIAS * self.ok
                P = w / w.sum(1, keepdims=True)
                Pc = P.reshape(-1, 8, 8)               # cell, label, move
                x = np.zeros((S, n)); x[np.arange(S), starts] = 1; xs = []; e = np.zeros((S, 8))
                for t in range(steps):
                    xc = x.reshape(S, -1, 8).transpose(1, 0, 2); xs.append(xc)
                    f = np.matmul(xc, Pc).transpose(1, 0, 2).reshape(S, -1)
                    y = np.zeros((S, n + 9)); y[:, self.got] = np.add.reduceat(f[:, self.order], self.first, axis=1)
                    e += y[:, n:n + 8]; x = y[:, :n]
                score = (e * want).sum() / S
                if it == iters: break
                V = np.concatenate([np.zeros((S, n)), want, np.zeros((S, 1))], 1); G = np.zeros((n, 8))
                Gc = G.reshape(-1, 8, 8); PT = Pc.transpose(0, 2, 1)
                for t in reversed(range(steps)):
                    q = V[:, self.cell_to].transpose(1, 0, 2)          # cell, start, move
                    Gc += np.matmul(xs[t].transpose(0, 2, 1), q)
                    V = np.concatenate([np.matmul(q, PT).transpose(1, 0, 2).reshape(S, n), V[:, n:]], 1)
                g = P * (G - (P * G).sum(1, keepdims=True)) / S       # d score / d log w
                s = 1 / (1 + np.exp(-z)); g = g * RANGE * s * (1 - s)
                m1 = .9 * m1 + .1 * g; m2 = .999 * m2 + .001 * g * g
                z += lr * m1 / (1 - .9 ** (it + 1)) / (np.sqrt(m2 / (1 - .999 ** (it + 1))) + 1e-9)
            if score > top[0]: top = (score, e)
        return top


OUT = {2 + j: j for j in range(8)}
def two(r1, r2): return {"sight": (r1, 12, OUT), "central": (r2, 12, OUT)}
SC = {("sight", j): ("central", 2 + j, ABOVE) for j in range(8)}


def kind(turn):                                     # what is wanted for a kind of thing: move turned this far from it
    return np.cos(TH[:, None] + turn - MV[None, :])
TOWARDS, AWAY, LEFT, RIGHT = kind(0), kind(np.pi), kind(-np.pi / 2), kind(np.pi / 2)

def layouts():
    """name -> (net, [(kind, starts, wanted)])"""
    t = {}; s8 = range(8)
    sizes = [(3, 3), (6, 3), (3, 6), (6, 6)]
    n = Net(two(3, 3), SC)
    cell = [n.at("sight", 0, 2 + s, ABOVE) for s in s8]
    t["size: the dog lights 2 cells, the mouse 1   3+3"] = (n, [("mouse", cell, TOWARDS), ("dog", cell + cell[1:] + cell[:1], np.concatenate([AWAY, AWAY]))])
    for r1, r2 in sizes:
        n = Net(two(r1, r2), SC)
        at = lambda lab: [n.at("sight", 0, 2 + s, lab) for s in s8]
        t["today: same cells, own label                %d+%d" % (r1, r2)] = (n, [("mouse", at(ABOVE), TOWARDS), ("dog", at(SIDE), AWAY)])
    n = Net({"sight": (3, 20, {3 + 2 * j: j for j in s8}), "central": (3, 12, OUT)}, SC)
    t["own cells in one wide sight brain           3+3"] = (n, [("mouse", [n.at("sight", 0, 2 + 2 * s, ABOVE) for s in s8], TOWARDS), ("dog", [n.at("sight", 0, 3 + 2 * s, ABOVE) for s in s8], AWAY)])
    labs = [ABOVE, SIDE, 7, 4]; names = ["mouse", "dog", "left", "right"]; wants = [TOWARDS, AWAY, LEFT, RIGHT]
    for k, rows in [(2, sizes), (4, sizes[:1] + sizes[3:])]:
        for r1, r2 in rows:
            g = {names[i]: (r1, 12, OUT) for i in range(k)}; g["central"] = (r2, 12, OUT)
            n = Net(g, {(names[i], j): ("central", 2 + j, labs[i]) for i in range(k) for j in s8})
            t["%d kinds, a sight brain for each             %d+%d" % (k, r1, r2)] = (n, [(names[i], [n.at(names[i], 0, 2 + s, ABOVE) for s in s8], wants[i]) for i in range(k)])
    for r1, r2 in (sizes[0], sizes[3]):
        n = Net(two(r1, r2), SC)
        t["4 kinds, same cells, own labels             %d+%d" % (r1, r2)] = (n, [(names[i], [n.at("sight", 0, 2 + s, labs[i]) for s in s8], wants[i]) for i in range(4)])
    return t

if __name__ == "__main__":
    steps, which, restarts = map(int, sys.argv[1:4])
    name, (net, kinds) = list(layouts().items())[which]
    # every kind counts the same, however many cells it lights
    starts = [s for k in kinds for s in k[1]]
    want = np.concatenate([k[2] * 8 / len(k[1]) for k in kinds])
    score, e = net.best(starts, want, steps, restarts=restarts)
    line = "%-48s steps %d " % (name, steps); i = 0
    for k, st, w in kinds:
        x = e[i:i + len(st)]; i += len(st); line += "  %s %.2f" % (k, (x * w).sum() / len(st))
    print(line + "   out in time %.2f" % (e.sum() / len(starts)), flush=True)
