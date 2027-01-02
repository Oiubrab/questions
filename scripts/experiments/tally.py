"""What a cat is judged by, for the Python reports: the same measures as q/modules/analysis/tally.q, which explains them (test_analysis.q holds the two together).
  python3 scripts/experiments/tally.py RUN_DIR [FROM-TO]      one run's, over its moves FROM to TO"""
import csv, json, math, sys

NEAR_DOG, STEP = 20.0, 0.01
NAMES = ("catches", "bites", "walls", "away", "still")
yes = lambda s: s not in ("", "0", "0b", "false")
num = lambda s: float(s) if s not in ("", "nan", "0n") else math.nan


def read(d):
    """The ticks of run d, each with caught, bitten, blocked, still, near (a dog), away (from it), gap (to it) and the rest of its row."""
    field = float(json.load(open(d + "/run.json"))["settings"]["field-size"])
    part = lambda a: (a + field / 2) % field - field / 2
    out, before = [], None
    for r in csv.DictReader(open(d + "/world_ticks.csv")):
        t = dict(row=r, caught=yes(r["caught"]), bitten=yes(r["bitten"] or ""), blocked=yes(r["blocked"]), still=not num(r["dist"]) > 0, gap=num(r.get("dogGap", "")))
        x, y, way = num(r["catX"]), num(r["catY"]), num(r.get("dogWay", "")) * math.pi / 4
        along = part(x - before[0]) * math.cos(way) + part(y - before[1]) * math.sin(way) if before else math.nan
        t["near"] = 0 <= t["gap"] <= NEAR_DOG and along == along
        t["away"] = t["near"] and along < -STEP
        t["along"] = along
        before = x, y
        out.append(t)
    return out


def of(ticks, per_bar=1):
    """catches and bites in 1,000 bars; walls and still, % of moves; away, % of the moves with a dog near."""
    n, s = max(1, len(ticks)), lambda k: sum(t[k] for t in ticks)
    return dict(catches=1000 * per_bar * s("caught") / n, bites=1000 * per_bar * s("bitten") / n, walls=100 * s("blocked") / n,
                away=100 * s("away") / s("near") if s("near") else math.nan, still=100 * s("still") / n)


if __name__ == "__main__":
    a, b = (int(x) for x in sys.argv[2].split("-")) if len(sys.argv) > 2 else (0, None)
    print(" ".join(f"{k} {v:.3f}" for k, v in of(read(sys.argv[1])[a:b]).items()))
