"""Which directions has a brain relearned? From pull maps (q/programs/analysis/pull_map.q), for brains whose legs are reversed (balance plan, A.5).
  python3 scripts/probes/relearned_ways.py DIR    with DIR/<arm>_<seed>.csv, one map a cat
For each cone: how much of its light pushes the cat, and how well it pushes away from where the mouse is seen (right with reversed legs; 1: wholly),
by direction; then where the light of the strongest cone goes."""
import csv,glob,sys,numpy as np
d=sys.argv[1]; ang=np.pi/4*np.arange(8)
for tag in sorted({f.split('/')[-1].rsplit('_',1)[0] for f in glob.glob(f'{d}/*.csv')}):
    per=[]
    for f in sorted(glob.glob(f'{d}/{tag}_*.csv')):
        R=[r for r in csv.DictReader(open(f)) if r['sense'] in('left','right')]
        nrec=max(int(r['at']) for r in R)+1
        M=np.zeros((6,nrec,8)); 
        for r in R: M[int(r['cell']),int(r['at'])]+=np.array([float(r[f'd{k}']) for k in range(8)])/2
        per.append(M)
    P=np.array(per)   # cats, cone, receptor, way
    rec=np.arange(P.shape[2])*2*np.pi/P.shape[2]
    X=(P*np.cos(ang)).sum(3);Y=(P*np.sin(ang)).sum(3)
    for c in range(6):
        good=-(X*np.cos(rec)+Y*np.sin(rec))     # push away from where it is seen: right with reversed legs
        tot=P.sum(3)
        if tot[:,c].mean()<0.02: continue
        print(tag,'cone',c,'units that push %.2f'%tot[:,c].mean(),' push the right way, by direction seen (E NE N NW W SW S SE):',' '.join('%5.2f'%v for v in (good[:,c]/tot[:,c].clip(1e-9)).mean(0).reshape(8,-1).mean(1)))
    c=int(np.argmax(P.sum(3).mean((0,2))))
    print(' ways out of it, rows: seen at E NE N NW W SW S SE; columns: pushed to, cone',c); print(np.round(P[:,c].mean(0).reshape(8,-1,8).mean(1),2))
