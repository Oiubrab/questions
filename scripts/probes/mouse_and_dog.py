# What the cat senses when it hits a wall, and what it does with a mouse and a dog in sight (vision plan, sections 8.4 and 8.5). Run from the repo root.
import csv,sys,numpy as np
from concurrent.futures import ProcessPoolExecutor
def job(q):
    fo,i,a,b=q; r=list(csv.DictReader(open(f'results/fe_final/new/{fo}/s{i}/world_ticks.csv')))[a:b]
    f=lambda k:np.array([float(x[k]) if x[k] not in('','nan') else np.nan for x in r])
    v,g,bl,al,dist,x,y=map(f,('vision','dogVision','blocked','alignment','dist','catX','catY'))
    t=np.array([any(c in '12' for c in s['touch']) for s in r]); pb=np.r_[0,bl[:-1]]==1
    idle=(v<0)&(g<0)&~t&~pb; hit=bl==1; still=dist==0; both=(v>=0)&(g>=0)
    # the cat's step direction in slots, against the dog's slice centre (slice k covers k..k+1 slots? use k+.5)
    dx=(np.r_[np.diff(x),0]+50)%100-50; dy=(np.r_[np.diff(y),0]+50)%100-50
    dx=np.r_[(x[1:]-x[:-1]+50)%100-50,0]; mv=np.hypot(dx,dy)>.5; th=np.arctan2(dy,dx)
    tod=np.cos(th-(g+.5)*np.pi/4)
    M=lambda z,s: z[s].mean() if s.any() else np.nan
    only=(g>=0)&(v<0)&~t
    same=both&(v==g)
    return [idle.mean(),(v<0).mean(),M((v<0)*1.,hit),M(idle*1.,hit),(g>=0).mean() ,both.mean(),
      np.nanmean(al[(v>=0)&(g<0)]),np.nanmean(al[both]) if both.any() else np.nan,M(still*1.,(v>=0)&(g<0)),M(still*1.,both),M(still*1.,same),
      M(tod,only&mv), M(still*1.,only)]
N='senses nothing|mouse hidden|of hits: mouse hidden|of hits: sensed nothing at all|dog in sight|mouse and dog both|aim, mouse only|aim, both|still, mouse only|still, both|still, both in one slice|step towards dog, dog only (cosine)|still, dog only'.split('|')
if __name__=='__main__':
    for fo,a,b in(('walls_come',4000,8000),('b6m1d0',4000,16000),('b6m3d1',4000,16000)):
        with ProcessPoolExecutor(8) as e: R=np.array(list(e.map(job,[(fo,i,a,b) for i in range(65,81)])),float)
        print('\n'+fo)
        for k,n in enumerate(N):
            c=R[:,k]
            if np.isfinite(c).any(): print(f'  {n:38s}{np.nanmean(c):7.3f}   min {np.nanmin(c):.3f} max {np.nanmax(c):.3f}')
