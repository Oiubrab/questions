"""What the cat does at walls, and where its senses' energy goes (vision plan, section 8.4).

  python3 scripts/probes/walls.py TOP WORLD FROM:TO          e.g. results/fe_final b6m1d0 12000:16000
Reads TOP/<arm>/WORLD/s<id>/ (fundamental.sh). First column: the first arm; other arms are compared with it, cat by cat.
Whisker and sight cosines: exact, from the weights at the end of the life, units of energy taken alone (two-sense brain, 5 x 20 centre).
"""
import csv, glob, os, subprocess, sys, tempfile
import numpy as np
from concurrent.futures import ProcessPoolExecutor

DR = [-1, -1, -1, 0, 0, 1, 1, 1]; DC = [-1, 0, 1, -1, 1, -1, 0, 1]; BIAS = np.array([.5, .5, .5, 1, 1, 1.5, 1.8, 1.5])
NC = 20; STEPS = 17; STUCK_TICKS = 20; STUCK_IN = 6.0
NAMES = ["catches/1000", "bites/1000", "aim, mouse in sight", "hits/1000", "hit again at once", "wall in reach", "visit to a wall, moves",
         "mouse hidden: into the wall", "  along it", "  away", "stuck (<6 units for 2 s)", "whisker cosine to the wall", "sight cosine to the mouse"]


def chain(W, r0, nr, nc, outs):
    n = nr * nc * 8; Q = np.zeros((n, n)); R = np.zeros((n, 8))
    for k in range(n):
        r, c, d = k // 8 // nc, k // 8 % nc, k % 8; w = W[(r0 + r) * NC + c, d] * BIAS; to = [None] * 8
        for m in range(8):
            a, b = r + DR[m], c + DC[m]
            if 0 <= a < nr and 0 <= b < nc: to[m] = (Q, 8 * (a * nc + b) + 7 - m)
            elif a == nr and b in outs: to[m] = (R, outs[b])
            else: w[m] = 0
        if w.sum() > 0:
            for m in range(8):
                if to[m]: to[m][0][k, to[m][1]] += w[m] / w.sum()
    return Q, R


def senses(f):
    W = np.loadtxt(f, delimiter=",").reshape(-1, 8, 8); C = chain(W, 6, 5, 20, {2 + i: i // 2 for i in range(16)}); out = []
    for r0, enter, label, half in ((3, 3, 6, 0), (0, 2, 7, .5)):
        Q, R = chain(W, r0, 3, 12, {2 + j: j for j in range(8)}); ns, nc = len(Q), len(C[0])
        A = np.zeros((ns + nc,) * 2); A[:ns, :ns] = Q; A[ns:, ns:] = C[0]
        for j in range(8): A[:ns, ns + 8 * (enter + 2 * j) + label - 1] = R[:, j]
        E = np.r_[np.zeros((ns, 8)), C[1]]; X = np.zeros((8, ns + nc)); X[range(8), [8 * (2 + j) + 6 for j in range(8)]] = 1; e = 0
        for _ in range(STEPS): e = e + X @ E; X = X @ A
        out.append(((e / e.sum(1, keepdims=True)) * np.cos((np.arange(8)[:, None] + half - np.arange(8)) * np.pi / 4)).sum(1).mean())
    return out


def life(job):
    d, a, b, weights = job
    r = list(csv.DictReader(open(d + "/world_ticks.csv")))[a:b]
    f = lambda k: np.array([float(x[k]) if x[k] not in ("", "nan") else np.nan for x in r])
    x, y, see, hit, went, got, aim = map(f, ("catX", "catY", "vision", "blocked", "dist", "caught", "alignment"))
    T = np.array([[int(c) for c in s["touch"]] if len(s["touch"]) == 8 else [0] * 8 for s in r]); touch = T.sum(1) > 0
    way = {int(m["appliedTick"]): float(m["dir"]) for m in csv.DictReader(open(d + "/moves.csv")) if m["dir"] not in ("", "nan")}
    way = np.array([way.get(int(s["tick"]), np.nan) for s in r]) * np.pi / 4
    ang = np.arange(8) * np.pi / 4; wx, wy = (T * np.cos(ang)).sum(1), (T * np.sin(ang)).sum(1); wl = np.hypot(wx, wy)
    c = (np.cos(way) * wx + np.sin(way) * wy) / np.maximum(wl, 1e-9); s = (wl > .5) & (went > 0) & (see < 0)
    e = np.diff(np.r_[0, touch.astype(int), 0]); visits = np.where(e == -1)[0] - np.where(e == 1)[0]
    k = STUCK_TICKS; stuck = np.zeros(len(r), bool); cum = np.r_[0, np.cumsum(got)]
    for i in range(len(r) - k):
        if cum[i + k] == cum[i] and np.ptp((x[i:i + k] - x[i] + 50) % 100) < STUCK_IN and np.ptp((y[i:i + k] - y[i] + 50) % 100) < STUCK_IN: stuck[i:i + k] = True
    h = np.where(hit[:-1] == 1)[0]; mean = lambda v: float(np.nanmean(v)) if len(v) and np.isfinite(v).any() else np.nan
    return [1000 * got.mean(), 1000 * f("bitten").mean(), mean(aim[see >= 0]), 1000 * hit.mean(), mean(hit[h + 1]), touch.mean(), mean(visits),
            mean(c[s] > .5), mean(np.abs(c[s]) <= .5), mean(c[s] < -.5), stuck.mean()] + (senses(weights) if weights else [np.nan] * 2)


if __name__ == "__main__":
    os.environ["OPENBLAS_NUM_THREADS"] = "1"
    top, world, span = sys.argv[1:4]; a, b = map(int, span.split(":"))
    arms = [l.split()[1:] for l in open(top + "/plan.txt") if l.startswith("arms")][0] if os.path.exists(top + "/plan.txt") else sorted(os.listdir(top))
    with tempfile.TemporaryDirectory() as tmp, ProcessPoolExecutor(12) as pool:
        subprocess.run(["env", "q", "scripts/probes/export_weights.q", top, tmp], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, check=True)
        R = {}
        for arm in arms:
            ds = sorted(glob.glob(f"{top}/{arm}/{world}/s*/summary.csv")); ds = [os.path.dirname(p) for p in ds]
            w = [glob.glob(f"{tmp}/{arm}__{world}__{os.path.basename(p)}__*.csv") for p in ds]
            R[arm] = dict(zip([os.path.basename(p) for p in ds], pool.map(life, [(p, a, b, x[0] if x else None) for p, x in zip(ds, w)])))
    rng = np.random.default_rng(1); ref = R[arms[0]]
    print(f"{top} {world} moves {a}-{b}, {len(ref)} cats; [95% interval of the difference from {arms[0]}]")
    print(f"{'':30s}" + "".join(f"{arm:>26s}" for arm in arms))
    for k, n in enumerate(NAMES):
        line = f"{n:30s}"
        for arm in arms:
            v = np.array([x[k] for x in R[arm].values()]); cell = f"{np.nanmean(v):.2f}" if np.isfinite(v).any() else "-"
            if arm != arms[0] and np.isfinite(v).any():
                d = np.array([R[arm][i][k] - ref[i][k] for i in ref if i in R[arm]]); d = d[np.isfinite(d)]
                if len(d) > 1: lo, hi = np.quantile(rng.choice(d, (4000, len(d))).mean(1), [.025, .975]); cell += f" [{lo:+.2f}, {hi:+.2f}]"
            line += f"{cell:>26s}"
        print(line)
    print(f"{'cats whose whiskers say away':30s}" + "".join(f"{sum(x[11] < 0 for x in R[arm].values()):>23d}/{len(R[arm])}" for arm in arms))
