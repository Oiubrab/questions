"""Report of teaching_experiment.sh: catches, bites and walls once the cat is left alone, each arm paired with its untaught twin.

Usage: teaching_report.py results/teach_TAG LESSON_TICKS
"""
import csv, random, sys
from pathlib import Path

root, lesson = Path(sys.argv[1]), int(sys.argv[2])
RESAMPLES = 4000   # of the seeds, for the 95% intervals


def run(d):
    ticks = [r for r in csv.DictReader(open(d / "world_ticks.csv"))]
    taught = [r for r in ticks if r["driver"] == "person"]
    after = [r for r in ticks if int(r["tick"]) > lesson]
    k = 1000 / max(1, len(after))
    moves = [r for r in csv.DictReader(open(d / "moves.csv")) if r["driver"] == "person" and r["dist"] not in ("", "0")]
    return {"catches": k * sum(int(r["caught"]) for r in after), "bites": k * sum(int(r["bitten"] or 0) for r in after), "walls": k * sum(int(r["blocked"]) for r in after),
            "still": k * sum(float(r["dist"]) == 0 for r in after),
            "lesson": 1000 * sum(int(r["caught"]) for r in taught) / len(taught) if taught else float("nan"),
            "led": sum(r["bar"] != "" for r in moves) / len(moves) if moves else float("nan")}


def mean(x): return sum(x) / len(x)


def interval(d):
    rng = random.Random(1)
    m = sorted(mean(rng.choices(d, k=len(d))) for _ in range(RESAMPLES))
    return m[int(.025 * RESAMPLES)], m[int(.975 * RESAMPLES)]


res = {}
for f in root.glob("*/*/s*/summary.csv"):
    d = f.parent
    res.setdefault(d.parent.name, {}).setdefault(d.parent.parent.name, {})[d.name] = run(d)
print("Measured after the lesson, the cat alone. Catches, bites, walls (moves that one stopped) and still: per 1,000 moves. In brackets: against the untaught twin, 95% interval.")
for level, arms in sorted(res.items()):
    print(f"\n{level}\n{'arm':16}{'n':>3}{'catches':>9}  {'difference':26}{'bites':>6}{'walls':>6}  {'difference':26}{'still':>6}{'lesson catches':>16}{'led':>6}")
    for arm, runs in sorted(arms.items()):
        twin = arms.get("bare_alone" if arm.startswith("bare_") else "alone", {})
        ids = sorted(set(runs) & set(twin))
        def diff(key, p):
            if arm.endswith("alone") or not ids: return ""
            d = [runs[i][key] - twin[i][key] for i in ids]
            lo, hi = interval(d)
            return f"{mean(d):+.{p}f} ({lo:+.{p}f} to {hi:+.{p}f})"
        a = {k: mean([r[k] for r in runs.values()]) for k in next(iter(runs.values()))}
        print(f"{arm:16}{len(runs):3}{a['catches']:9.1f}  {diff('catches', 1):26}{a['bites']:6.1f}{a['walls']:6.0f}  {diff('walls', 0):26}{a['still']:6.0f}{a['lesson']:16.1f}{a['led']:6.2f}")
