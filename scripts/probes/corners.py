#!/usr/bin/env python3
"""scripts/probes/corners.py RUN_DIR ... : finished games in --world pillars. How long the cat stays beside a corner and along a face, how often it
stands still there, and whether its pulls cancelled or nothing came out (THEORY.md, "Why the cat gets stuck at corners")"""
import csv,sys,math,glob,random
from collections import Counter,defaultdict
P=[(20,20,32,32),(68,20,80,32),(20,68,32,80),(68,68,80,80)]; wr=lambda v:(v+50)%100-50
WAY="E SE S SW W NW N NE".split(); net=lambda o:math.hypot(sum(v*math.cos(k*math.pi/4) for k,v in enumerate(o)),sum(v*math.sin(k*math.pi/4) for k,v in enumerate(o)))
def place(x,y):   # near a pillar: beside a corner (within 3 of it), or along a face
    for a,b,c,d in P:
        dx=max(a-x,0,x-c); dy=max(b-y,0,y-d)
        if math.hypot(dx,dy)<=3.0:
            return "corner" if min(math.hypot(x-p,y-q) for p in(a,c) for q in(b,d))<=3.0 else "face"
    return None
why=Counter(); pairs=Counter(); spells=defaultdict(list); frozen=defaultdict(int); tot=defaultdict(int)
for f in sys.argv[1:]:
    W=list(csv.DictReader(open(f+"/world_ticks.csv"))); B={}
    for b in csv.DictReader(open(f+"/brain_log.csv")): B[int(b["tick"])]=b
    cur=None; n=0; still=0
    for w in W:
        pl=place(float(w["catX"]),float(w["catY"]))
        if pl:
            tot[pl]+=1
            if w["dist"] in("0",""):
                frozen[pl]+=1; b=B.get(int(w["tick"]))
                if b:
                    o=[int(c) if c.isdigit() else 9 for c in b["outs"]]; s=w["visible"]=="1" and w["vision"]!="-1"
                    why[("mouse seen" if s else "mouse hidden","pulls cancel exactly" if sum(o) and net(o)<1e-9 else "nothing came out" if not sum(o) else "other")]+=1
                    if sum(o) and net(o)<1e-9: pairs[" + ".join(f"{v}{WAY[k]}" for k,v in enumerate(o) if v)]+=1
        if pl!=cur:
            if cur: spells[cur].append(n)
            cur=pl; n=0
        n+=1
for p in spells:
    v=sorted(spells[p]); print(p,"visits",len(v),"mean stay %.1f"%(sum(v)/len(v)),"median",v[len(v)//2],"longest",v[-5:],"| standing still in %.0f%% of moves"%(100*frozen[p]/tot[p]))
print("why it stood still beside a pillar:",why.most_common()); print("what cancelled:",pairs.most_common(8))
random.seed(1); C=Counter()
def lit(x,y):
    n=0
    for k in range(8):
        n+=any(a<x+t*math.cos(k*math.pi/4)<c and b<y+t*math.sin(k*math.pi/4)<d for t in [i*.1 for i in range(1,31)] for a,b,c,d in P[:1])
    return n
for _ in range(6000):
    x,y=random.uniform(16,36),random.uniform(16,36)
    p=place(x,y)
    if p and max(20-x,0,x-32)**2+max(20-y,0,y-32)**2>=1: C[p,lit(x,y)]+=1
for p in("corner","face"): t=sum(v for k,v in C.items() if k[0]==p); print("geometry,",p,{n:f"{100*C[p,n]/t:.0f}%" for n in range(5)},"of the places the cat can be: whiskers lit")
