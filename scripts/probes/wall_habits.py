# How long the cat stays at walls and which way it pushes there (vision plan, section 8.4). Run from the repo root; reads results/fe_final and results/fe_ref.
import csv,sys,collections,numpy as np
from concurrent.futures import ProcessPoolExecutor
def load(d,a,b):
    r=list(csv.DictReader(open(d+'/world_ticks.csv')))[a:b]
    f=lambda k:np.array([float(x[k]) if x[k] not in('','nan') else np.nan for x in r])
    w={k:f(k) for k in('catX','catY','vision','dist','blocked','caught')}
    w['T']=np.array([[int(c) for c in s['touch']] if len(s['touch'])==8 else [0]*8 for s in r])
    m={int(x['appliedTick']):float(x['dir']) for x in csv.DictReader(open(d+'/moves.csv')) if x['dir'] not in('','nan')}
    t=[int(x['tick']) for x in r]; w['dir']=np.array([m.get(k,np.nan) for k in t]); return w
def job(q):
    d,a,b=q; w=load(d,a,b); T=w['T']; n=len(T); touch=T.sum(1)>0
    x,y=w['catX'],w['catY']; dx=np.r_[(x[1:]-x[:-1]+50)%100-50,0]; dy=np.r_[(y[1:]-y[:-1]+50)%100-50,0]
    # the touch logged at tick t is what the brain senses for the NEXT move: move k uses sense k (same row = after advance, before apply)
    ang=np.arange(8)*np.pi/4; wx=(T*np.cos(ang)).sum(1); wy=(T*np.sin(ang)).sum(1); wl=np.hypot(wx,wy); ok=touch&(wl>.5)
    c=np.cos(w['dir']*np.pi/4)*np.where(wl>0,wx/np.maximum(wl,1e-9),0)+np.sin(w['dir']*np.pi/4)*np.where(wl>0,wy/np.maximum(wl,1e-9),0)
    go=ok&(w['dist']>0); hid=go&(w['vision']<0); vis=go&(w['vision']>=0)
    B=lambda s:[np.mean(c[s]>.5),np.mean(np.abs(c[s])<=.5),np.mean(c[s]<-.5)] if s.any() else [np.nan]*3
    # visits: runs of ticks with a wall in reach
    e=np.diff(np.r_[0,touch.astype(int),0]); st=np.where(e==1)[0]; en=np.where(e==-1)[0]; L=en-st
    # stuck: the cat stays within 6 units for >= 20 ticks (2 s), mouse not caught
    k=20; stuck=np.zeros(n,bool)
    for i in range(0,n-k):
        xx=(x[i:i+k]-x[i]+50)%100-50; yy=(y[i:i+k]-y[i]+50)%100-50
        if max(np.ptp(xx),np.ptp(yy))<6 and w['caught'][i:i+k].sum()==0: stuck[i:i+k]=1
    still=w['dist']==0
    return [touch.mean(),L.mean() if len(L) else np.nan,np.quantile(L,.9) if len(L) else np.nan,L.max() if len(L) else np.nan]+B(hid)+B(vis)+[stuck.mean(),(stuck&touch).sum()/max(1,stuck.sum()),(stuck&(w['vision']<0)).sum()/max(1,stuck.sum()),(still&stuck).sum()/max(1,stuck.sum()),1000*w['blocked'].mean(),1000*w['caught'].mean()]
N='wall in reach|visit, mean bars|visit, 90th pct|visit, longest|HIDDEN into wall|HIDDEN along|HIDDEN away|SEEN into wall|SEEN along|SEEN away|stuck (<6 units in 2 s)|..of it by a wall|..of it mouse hidden|..of it not moving|hits/1000|catches/1000'.split('|')
if __name__=='__main__':
    R=[('new 6 walls, young','results/fe_final/new/b6m1d0',0,3000),('new 6 walls, 4-8k','results/fe_final/new/b6m1d0',4000,8000),('new 6 walls, 12-16k','results/fe_final/new/b6m1d0',12000,16000),('old 6 walls, 12-16k','results/fe_final/old/b6m1d0',12000,16000),('new + dog 12-16k','results/fe_final/new/b6m3d1',12000,16000),('reactive 6 walls','results/fe_ref/script_reactive/b6m1d0',0,6000),('random 6 walls','results/fe_ref/script_random/b6m1d0',0,6000)]
    with ProcessPoolExecutor(12) as ex:
        X=[np.nanmean(np.array(list(ex.map(job,[(f'{d}/s{i}',a,b) for i in range(65,81)])),float),0) for _,d,a,b in R]
    print(' '*26+''.join(f'{r[0][:19]:>21s}' for r in R))
    for k,n in enumerate(N): print(f'{n:26s}'+''.join(f'{x[k]:21.2f}' for x in X))
