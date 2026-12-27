"""What the cat does at walls (vision plan, section 8.4).

  python3 scripts/probes/walls.py TOP WORLD FROM:TO          e.g. results/fe_final b6m1d0 12000:16000
Reads TOP/<arm>/WORLD/s<id>/ (fundamental.sh). First column: the first arm; other arms are compared with it, cat by cat.
"""
import csv, glob, os, sys
import numpy as np
from concurrent.futures import ProcessPoolExecutor

STUCK_TICKS = 20; STUCK_IN = 6.0
NAMES = ["catches/1000", "bites/1000", "aim, mouse in sight", "hits/1000", "hit again at once", "wall in reach", "visit to a wall, moves",
         "mouse hidden: into the wall", "  along it", "  away", "stuck (<6 units for 2 s)"]


def life(job):
    d, a, b = job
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
            mean(c[s] > .5), mean(np.abs(c[s]) <= .5), mean(c[s] < -.5), stuck.mean()]


if __name__ == "__main__":
    os.environ["OPENBLAS_NUM_THREADS"] = "1"
    top, world, span = sys.argv[1:4]; a, b = map(int, span.split(":"))
    arms = [l.split()[1:] for l in open(top + "/plan.txt") if l.startswith("arms")][0] if os.path.exists(top + "/plan.txt") else sorted(os.listdir(top))
    with ProcessPoolExecutor(12) as pool:
        R = {}
        for arm in arms:
            ds = sorted(glob.glob(f"{top}/{arm}/{world}/s*/summary.csv")); ds = [os.path.dirname(p) for p in ds]
            R[arm] = dict(zip([os.path.basename(p) for p in ds], pool.map(life, [(p, a, b) for p in ds])))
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
