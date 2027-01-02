#!/usr/bin/env python3
"""Looks for the coefficients with which the one-unit model (sheet.f90) relearns best (balance plan A.3).
python3 scripts/theory/search.py random N [seed]            N random mixes, two lives each: a quarter turn after 1,600 moves, 1,200 after it
python3 scripts/theory/search.py try "name use=600 relax=0.00125 ..." ...   these mixes, more lives: own legs, a quarter and a half turn, and what is left after 1,000 moves without a mouse
Keys: rows cols way use floor relax bend lesson gamma usual units junk own turn after gap; those left out are today's."""
import os, random, subprocess, sys
import numpy as np
K = "rows cols way use floor relax bend lesson gamma usual units junk own turn after seed gap".split()
TODAY = dict(zip(K, [100, 204, 25, 600, 100, .00125, 0, .5, 1, 0, 7, 14, 1600, 2, 1200, 1, 0]))
def run(mixes):
    """mixes: list of dicts; gives an array: a row for each, its 10 tenths before and 10 after"""
    exe = "results/_sheet/sheet"; src = "scripts/theory/sheet.f90"
    if not os.path.exists(exe) or os.path.getmtime(exe) < os.path.getmtime(src):
        os.makedirs("results/_sheet", exist_ok=True)
        subprocess.run(["gfortran", "-O3", "-march=native", "-fopenmp", "-fno-range-check", "-J", "results/_sheet", "-o", exe, src], check=True)
    text = "".join("x " + " ".join(f"{(TODAY | m)[k]:.8g}" for k in K) + "\n" for m in mixes)
    out = subprocess.run([exe], input=text, capture_output=True, text=True, check=True, env=dict(os.environ, OMP_NUM_THREADS="14")).stdout
    return np.array([[float(v) for v in l.split()[1:]] for l in out.splitlines()])
def lives(mixes, seeds): return run([m | dict(seed=s) for m in mixes for s in seeds]).reshape(len(mixes), len(seeds), 20).mean(1)
if __name__ == "__main__":
    if sys.argv[1] == "random":
        g = random.Random(int(sys.argv[3]) if len(sys.argv) > 3 else 1); lg = lambda a, b: a * (b / a) ** g.random()
        M = [dict()] + [dict(use=lg(20, 1e5), floor=g.choice([10, 100, 100, 1000]), relax=lg(1e-4, .05), bend=g.choice([0, 0, .25, .5, 1, 2]), lesson=lg(.02, 2), usual=g.choice([0, 0, .01, .1])) for _ in range(int(sys.argv[2]))]
        r = lives(M, [1, 2]); own = r[:, 5:10].mean(1); new = r[:, 10:].mean(1); end = r[:, 17:].mean(1)
        print("own legs, after the turn (mean, end): today", *np.round([own[0], new[0], end[0]], 2))
        for i in np.argsort(-new)[:25]: print(f"{own[i]:.2f} {new[i]:.2f} {end[i]:.2f} ", " ".join(f"{k}={v:.3g}" for k, v in M[i].items()))
        X = np.array([[np.log10(m["use"]), np.log10(m["relax"]), np.log10(m["lesson"]), m["bend"], m["usual"] > 0, np.log10(m["floor"])] for m in M[1:]])
        for j, n in enumerate("use relax lesson bend usual floor".split()):
            q = np.unique(np.quantile(X[:, j], [0, .25, .5, .75, 1])); b = np.clip(np.searchsorted(q, X[:, j], side="right") - 1, 0, max(0, len(q) - 2)) if len(q) > 5 or j < 3 else X[:, j]
            print(f"{n:7}", "  ".join(f"{X[b == v, j].mean():.2f}: {own[1:][b == v].mean():.2f} {new[1:][b == v].mean():.2f}" for v in np.unique(b)))
        np.save("results/_sheet/random.npy", np.c_[X, own[1:], new[1:], end[1:]])
    elif sys.argv[1] == "half":      # half N [seed]: mixes around large use and large lessons, scored on a half turn and 2,000 moves
        g = random.Random(int(sys.argv[3]) if len(sys.argv) > 3 else 1); lg = lambda a, b: a * (b / a) ** g.random()
        M = [dict()] + [dict(use=lg(600, 1e6), relax=lg(3e-4, .05), bend=g.choice([0, .25, .5, 1]), lesson=lg(.5, 4), usual=g.choice([0, .03, .1, .3])) for _ in range(int(sys.argv[2]))]
        r = lives([m | dict(junk=3, own=1000, turn=4, after=2000) for m in M], [1, 2]); own = r[:, 5:10].mean(1); new = r[:, 15:].mean(1)
        print("own legs, second thousand after a half turn: today", *np.round([own[0], new[0]], 2))
        for i in np.argsort(-new)[:16]: print(f"{own[i]:.2f} {new[i]:5.2f}  by 200:", " ".join(f"{v:5.2f}" for v in r[i, 10:]), " ", " ".join(f"{k}={v:.3g}" for k, v in M[i].items()))
        X = np.array([[np.log10(m["use"]), np.log10(m["relax"]), np.log10(m["lesson"]), m["bend"], m["usual"]] for m in M[1:]])
        for j, n in enumerate("use relax lesson bend usual".split()):
            b = np.argsort(np.argsort(X[:, j])) * 4 // len(X) if j < 3 else X[:, j]
            print(f"{n:7}", "  ".join(f"{(10 ** X[b == v, j].mean() if j < 3 else v):.3g}: {new[1:][b == v].mean():.2f}" for v in np.unique(b)))
    else:
        names, M = [], []
        for a in sys.argv[2:]: w = a.split(); names.append(w[0]); M.append({k: float(v) for k, v in (x.split("=") for x in w[1:])})
        S = range(1, 5); q = lives(M, S); h = lives([m | dict(turn=4) for m in M], S); keep = lives([m | dict(turn=0, gap=1000, after=100) for m in M], S)
        print(f"{'':22}own   quarter turn, by 120 moves" + " " * 33 + "half turn, end   after a gap of 1,000")
        for n, a, b, c in zip(names, q, h, keep): print(f"{n:22}{a[5:10].mean():.2f}  " + " ".join(f"{v:5.2f}" for v in a[10:]) + f"      {b[17:].mean():5.2f}          {c[10:].mean():5.2f}")
