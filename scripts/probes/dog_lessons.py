"""Does the cat run from the dog, and how clearly does a lesson of a given range and reach say which way was right? (pain plan B.2)

Usage: python3 scripts/probes/dog_lessons.py DIR ARM ...     (DIR/way/ARM/s*/world_ticks.csv, logs with dogGap and dogWay; older runs: replay them with --out-dir)
"""
import csv,glob,sys,numpy as np
S=sys.argv[1]
def lives(a):
    for f in sorted(glob.glob(f'{S}/way/{a}/s*/world_ticks.csv')):
        r=list(csv.DictReader(open(f))); n=len(r); num=lambda k:np.array([float(x[k]) if x[k] else np.nan for x in r])
        x,y=num('catX'),num('catY'); dx=np.r_[np.nan,(np.diff(x)+50)%100-50]; dy=np.r_[np.nan,(np.diff(y)+50)%100-50]
        away=-np.cos(np.arctan2(dy,dx)-num('dogWay')*np.pi/4); away[np.hypot(dx,dy)<.05]=np.nan
        bit=np.array([q['bitten']=='1' for q in r]); rest=np.zeros(n,bool)
        for t in np.flatnonzero(bit): rest[t+1:t+31]=True
        yield away,np.nan_to_num(num('dogGap'),nan=99.),bit,rest
print('does it run? 1: straight away from a dog within 15 that is awake, -1: at it; thirds of life')
for a in sys.argv[2:]:
    print(f'  {a:12}',[f"{np.nanmean(np.concatenate([w[lo:lo+500][(g[lo:lo+500]<15)&(~q[lo:lo+500])] for w,g,b,q in lives(a)])):.2f}" for lo in(0,500,1000)])
print('how clearly a lesson tells a move away from one towards the dog (correlation), and what the two are taught')
for R in (5,15):
  for reach in (1,2,3,5):
    A=[];L=[]
    for a in sys.argv[2:]:
        for w,g,b,q in lives(a):
            d=np.clip(1-g/R,0,1); ache=0; F=[]
            for t in range(len(g)):
                ache=max(ache-.1,0,.5*(b[t-1] if t else 0)); F.append(d[t]+ache)
            F=np.array(F)
            for t in range(len(g)-reach):
                if d[t]>0 and not q[t] and w[t]==w[t]: A.append(w[t]); L.append(F[t]-F[t+reach])
    A,L=np.array(A),np.array(L); print(f'  range {R:2} reach {reach}: {np.corrcoef(A,L)[0,1]:.2f} | away {L[A>.5].mean():.2f} towards {L[A<-.5].mean():.2f} | n {len(A)}')
