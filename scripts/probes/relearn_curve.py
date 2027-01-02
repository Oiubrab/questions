#!/usr/bin/env python3
"""What a cat is judged by through lives that change (relax_relearn.zsh): python3 scripts/probes/relearn_curve.py results/TAG [block, default 500 moves]
Catches and bites per 1,000 moves, % of moves that a wall stopped, % of the moves near a dog that went away from it; means over the cats, a column a block. Then how
much of its catches each cat won back (the last block after the first change, of the 1,000 moves before it), and after how many moves half of them were back (over a block; the block itself: it never fell below)."""
import glob, os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "experiments"))
import tally

root, B = sys.argv[1], int(sys.argv[2]) if len(sys.argv) > 2 else 500
LAST = 1000
mean = lambda s: sum(s) / len(s) if s else float("nan")
for arm in sorted(os.listdir(root), key=lambda a: (len(a), a)):
    L = [tally.read(os.path.dirname(f)) for f in sorted(glob.glob(f"{root}/{arm}/s*/world_ticks.csv"))]
    n = min((len(l) for l in L), default=0) // B
    if not n: continue
    W = [L[0][i * B]["row"]["world"] for i in range(n)]
    P = [[tally.of(l[i * B:(i + 1) * B]) for i in range(n)] for l in L]
    print(f"\n{arm}: {len(L)} cats, {n * B} moves\n  world   " + " ".join(f"{w[:6]:>6}" for w in W))
    for name, says in (("catches", "catches"), ("bites", "bites"), ("walls", "walls %"), ("away", "away %")):
        v = [mean([p[i][name] for p in P if p[i][name] == p[i][name]]) for i in range(n)]
        if any(x == x and x for x in v): print(f"  {says:8}" + " ".join("     -" if x != x else f"{x:6.0f}" for x in v))
    worlds = [x["row"]["world"] for x in L[0][:n * B]]
    k = next((i for i, w in enumerate(worlds) if w != worlds[0]), None)      # the move of the first change, which needn't begin a block
    if not k: continue
    end = next((i for i in range(k, len(worlds)) if worlds[i] != worlds[k]), len(worlds))
    won, half = [], []
    for l in L:
        before = tally.of(l[max(0, k - LAST):k])["catches"]
        won.append(100 * tally.of(l[max(k, end - B):end])["catches"] / before if before else float("nan"))
        run, at = 0, None
        for i in range(k, end):
            run += l[i]["caught"] - (l[i - B]["caught"] if i - B >= k else 0)
            if i - k >= B - 1 and run * 1000 / B >= before / 2: at = i - k + 1; break
        half.append(at)
    print("  won back, each cat: " + " ".join(f"{x:.0f}%" for x in won) + "   half of it back after: " + " ".join("never" if h is None else str(h) for h in half) + " moves")
