# How much a choice in each row matters (Phase D's a_r, depth_log.csv) before and after the legs are reversed at move 4,000 (balance plan 1.3)
# Usage (repo root): python3 scripts/probes/signal_after_turn.py
import csv,glob,numpy as np
for a in('fe_why_card/r32x16','fe_why_card/r100x16','fe_default/today'):
    o={}; 
    for d in sorted(glob.glob(f'results/{a}/legs_reversed/s*/depth_log.csv')):
        for x in csv.DictReader(open(d)):
            b=int(float(x['bar'])); v=[float(z) for k,z in x.items() if k.startswith('a') and z]
            if b//500*500 in(0,1000,3500,4000,4500,5500,7500): o.setdefault(b//500*500,[]).append(v)
    for b in sorted(o):
        m=np.mean(o[b],0); n=len(m); c=m[9:n-6] if n>30 else m
        print(a,'move',b,'mean signal by row, central top / middle / bottom third: ',' '.join('%.2f'%q.mean() for q in np.array_split(c,3)),'| eyes %.2f'%m[:6].mean(),'rows',n)
