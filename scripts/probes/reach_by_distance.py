# Where does what moves the cat go, by how far (eighths of a turn) from where the mouse is seen? From the files of q/programs/analysis/pull_map.q (balance plan 1.3)
# Usage: python3 scripts/probes/reach_by_distance.py DIR NAME [NAME ...]    (DIR/NAME.csv)
import csv,sys,numpy as np
for n in sys.argv[2:]:
    try: r=[x for x in csv.DictReader(open(f'{sys.argv[1]}/{n}.csv')) if x['sense'] in('left','right')]
    except Exception as e: print(n,e); continue
    k=max(int(x['at']) for x in r)+1; o={}
    for x in r:
        d=np.array([float(x[f'd{j}']) for j in range(8)]); s=d.sum()
        if s<=0: continue
        a=int(x['at'])*8/k
        for j in range(8):
            t=abs((j-a+4)%8-4); o.setdefault(int(round(t)),[]).append((d[j]/s))
    print(n,k,'receptors; share of what moves the cat, by how far from where it is seen (0..4 eighths):',' '.join('%.1e'%np.mean(o[t]) for t in sorted(o)))
