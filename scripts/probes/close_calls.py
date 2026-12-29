"""The moves with an awake dog within 15 units in the 8 recorded lives, for q/programs/lab/feel_bench.q: gap, the way to the dog, and what the third eye reports

Usage: python3 scripts/probes/close_calls.py DIR     (DIR/way/today1/s*: replays with dogWay of results/fe_pain_a3/today/b6m3d1; writes DIR/moments<seed>.csv)
"""
import csv, json, sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np

S = sys.argv[1]
USUAL, UNIT = 100, 2      # as --feeling-usual and --third-eye-unit


def life(s):
    eye = []
    for l in open(f"results/fe_pain_a3/today/b6m3d1/s{s}/life.tape"):
        if '"t":"senses"' in l:
            m = json.loads(l)
            a = (np.array(m["left"]) + np.array(m["right"])).reshape(16, 2, 3).sum(1)
            eye.append(np.roll(a, 1, 0).reshape(8, 2, 3).sum(1).T.ravel())
    rows = list(csv.DictReader(open(f"{S}/way/today1/s{s}/world_ticks.csv")))
    usual, rest = np.zeros(24), 0
    with open(f"{S}/moments{s}.csv", "w") as f:
        for t, (now, r) in enumerate(zip(eye, rows)):
            units = np.minimum(2, np.maximum(0, now - usual) // UNIT)
            usual += (now - usual) / min(USUAL, t + 1)
            if r["dogGap"] and 0 < float(r["dogGap"]) < 15 and rest == 0:
                f.write(f"{r['dogGap']},{r['dogWay']},{' '.join(str(int(x)) for x in units)}\n")
            rest = 30 if r["bitten"] == "1" else max(0, rest - 1)


if __name__ == "__main__":
    with ProcessPoolExecutor(8) as p:
        list(p.map(life, range(1101, 1109)))
