# Catches and aim through lives that change (relax_relearn.zsh): python3 scripts/probes/relearn_curve.py results/TAG [block, default 500]
import csv,glob,json,os,sys
import numpy as np
root=sys.argv[1]; B=int(sys.argv[2]) if len(sys.argv)>2 else 500
for arm in sorted(os.listdir(root),key=lambda a:(len(a),a)):
    C=[];A=[];H=[];D=[];W=None
    for d in sorted(glob.glob(f'{root}/{arm}/s*/world_ticks.csv')):
        r=list(csv.DictReader(open(d))); n=len(r)//B*B
        if not n: continue
        C.append([1000/B*sum(int(x['caught']) for x in r[i:i+B]) for i in range(0,n,B)])
        H.append([1000/B*sum(x['blocked']=='1' for x in r[i:i+B]) for i in range(0,n,B)]); D.append([1000/B*sum(int(x['bitten'] or 0) for x in r[i:i+B]) for i in range(0,n,B)])
        al=[float(x['alignment']) if x['visible']=='1' and x['alignment'] not in('','nan') else np.nan for x in r[:n]]
        A.append([np.nanmean(al[i:i+B]) for i in range(0,n,B)]); W=[x['world'] for x in r[:n:B]]
    if not C: print(arm,'no lives'); continue
    m=min(map(len,C)); C=np.array([c[:m] for c in C]); A=np.array([a[:m] for a in A])
    print(f"\n{arm}: {len(C)} cats, {m*B} moves"); print('  world  '+' '.join(f'{w:>5}' for w in W[:m]))
    print('  catches'+' '.join(f'{x:5.0f}' for x in C.mean(0))); 
    for name,v in (('hits   ',H),('bites  ',D)):
        v=np.array([x[:m] for x in v]).mean(0)
        if v.any(): print('  '+name+' '.join(f'{x:5.0f}' for x in v))
    print('  aim    '+' '.join(f'{x:5.2f}' for x in A.mean(0)))
    k=next((i for i,w in enumerate(W[:m]) if w!=W[0]),None)
    if k: print('  won back, each cat (last 1,000 moves / last 1,000 before the change): '+' '.join(f'{100*c[-1000//B:].mean()/max(c[k-1000//B:k].mean(),1e-9):.0f}%' for c in C))
