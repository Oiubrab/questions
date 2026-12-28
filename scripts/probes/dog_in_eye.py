"""Does the third eye point at the dog? What it reports near one, against where the dog is (pain plan B.2)

Usage: python3 scripts/probes/dog_in_eye.py DIR     (DIR/way/today1/s*/world_ticks.csv: replays, with dogWay, of the lives recorded in results/fe_pain_a3/today/b6m3d1)
"""
import json,csv,sys,numpy as np
from concurrent.futures import ProcessPoolExecutor
S=sys.argv[1]; T=np.arange(8)*np.pi/4
def life(s):
    r=list(csv.DictReader(open(f'{S}/way/today1/s{s}/world_ticks.csv'))); g=np.array([float(x['dogGap']) if x['dogGap'] else 99 for x in r]); w=np.array([float(x['dogWay']) if x['dogWay'] else np.nan for x in r])
    rest=np.zeros(len(r),bool)
    for t in np.flatnonzero([x['bitten']=='1' for x in r]): rest[t+1:t+31]=True
    E=[]
    for l in open(f'results/fe_pain_a3/today/b6m3d1/s{s}/life.tape'):
        if '"t":"senses"' in l:
            m=json.loads(l); a=(np.array(m['left'])+np.array(m['right'])).reshape(16,2,3).sum(1); E.append(np.roll(a,1,0).reshape(8,2,3).sum(1).T)
    E=np.array(E); out={}
    for R in (5,15):
        for back in (1,3):
            G=np.zeros_like(E); G[back:]=np.maximum(0,E[back:]-E[:-back])
            for name,U in (('grows',np.minimum(2,G//3)),('is there',np.minimum(2,E//3))):
                n=min(len(E),len(g)); k=np.flatnonzero((g[:n]<R)&(g[:n]>0)&~rest[:n]); u=U[k]; near=np.abs((T[None]-w[k][:,None]*np.pi/4+np.pi)%(2*np.pi)-np.pi)<np.pi/4+1e-6
                gr=u[:,1]; out[(R,back,name)]=((gr.sum(1)>0).sum(),((gr*near).sum(1)>0).sum(),len(k),(gr*near).sum(),u.sum())
    return out
if __name__=='__main__':
    with ProcessPoolExecutor(8) as p: L=list(p.map(life,range(1101,1109)))
    for k in L[0]:
        if k[2]=='is there' and k[1]==3: continue
        a=np.sum([l[k] for l in L],0); print(f"range {k[0]:2}, green {k[2]}{' vs '+str(k[1])+' ago' if k[2]=='grows' else '':10}: some green in {a[0]/a[2]:.2f} of the moves, on the dog's side in {a[1]/a[2]:.2f}; share of ALL units that are the dog's: {a[3]/a[4]:.2f}   (n {a[2]})")
