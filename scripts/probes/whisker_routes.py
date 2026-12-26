# Vision plan, section 8.4. First: OUT=DIR/w q scripts/probes/export_weights.q < /dev/null. Then from the repo root: python3 scripts/probes/whisker_routes.py DIR
# Where does one unit from whisker j (or from a mouse in slice j) leave the central brain? Exact chain on the trained weights, units alone.
import numpy as np,sys,csv
from concurrent.futures import ProcessPoolExecutor
S=sys.argv[1]
DR=[-1,-1,-1,0,0,1,1,1]; DC=[-1,0,1,-1,1,-1,0,1]; B=np.array([.5,.5,.5,1,1,1.5,1.8,1.5]); NC=20
def chain(W,r0,nr,nc,outs):
    n=nr*nc*8; Q=np.zeros((n,n)); R=np.zeros((n,8)); w_=np.zeros((n,8))
    for r in range(nr):
        for c in range(nc):
            for d in range(8):
                k=8*(r*nc+c)+d; w=W[(r0+r)*NC+c,d]*B; t=[None]*8
                for m in range(8):
                    a,b=r+DR[m],c+DC[m]
                    if 0<=a<nr and 0<=b<nc: t[m]=(0,8*(a*nc+b)+7-m)
                    elif a==nr and b in outs: t[m]=(1,outs[b])
                    else: w[m]=0
                if w.sum()==0: continue
                p=w/w.sum()
                for m in range(8):
                    if t[m] and p[m]>0: (R if t[m][0] else Q)[k,t[m][1]]+=p[m]
                w_[k]=p
    return Q,R,w_
def solve(W,steps=17):
    o1={2+j:j for j in range(8)}; o2={2+i:i//2 for i in range(16)}
    out={}
    C=chain(W,6,5,20,o2)
    for name,r0,ent,lab in(('sight',0,2,7),('touch',3,3,6)):
        Q,R,p=chain(W,r0,3,12,o1); ns=len(Q); nc=len(C[0])
        Q2=np.zeros((ns+nc,)*2); Q2[:ns,:ns]=Q; Q2[ns:,ns:]=C[0]
        for j in range(8): Q2[:ns,ns+8*(ent+2*j)+lab-1]=R[:,j]
        R2=np.r_[np.zeros((ns,8)),C[1]]
        X=np.zeros((8,ns+nc)); X[range(8),[8*(2+j)+6 for j in range(8)]]=1
        E=np.zeros((8,8)); vis=np.zeros((8,ns+nc))
        for _ in range(steps): vis+=X; E+=X@R2; X=X@Q2
        out[name]=(E,vis,ns,np.r_[p,C[2]])
    return out
COS=np.cos((np.arange(8)[:,None]-np.arange(8)[None,:])*np.pi/4)       # whisker j points along slot j
COSS=np.cos((np.arange(8)[:,None]+.5-np.arange(8)[None,:])*np.pi/4)   # slice j is centred half a slot on
def one(W):
    o=solve(W); r=[]
    for n,c in(('touch',COS),('sight',COSS)):
        E=o[n][0]; P=E/E.sum(1,keepdims=True); r+=[E.sum(1).mean(),(P*c).sum(1).mean(),(P*(c>.5)).sum(1).mean(),(P*(c<-.5)).sum(1).mean(),P.max(1).mean()]
    # one painful hit on a used touch-brain route: +51 for the use, then e^(-pain*a_row)
    E,vis,ns,p=o['touch']; w=np.concatenate([W[(3+r)*NC:(3+r)*NC+12].reshape(-1,8) for r in range(3)]); f=vis[:,:ns].sum(0)[:,None]*p[:ns]; f/=f.sum()
    r+=[(f*np.log(w)).sum()]
    return r+[(f,w)]
def job(q):
    d,i=q
    if d=='fresh': W=np.random.default_rng(i).integers(25,1001,(220,8,8)).astype(float); a=None
    else: W=np.loadtxt(f'{S}/w/{d}_{i}.csv',delimiter=',').reshape(220,8,8); a=np.array([float(x) for x in open(f'results/fe_final/new/{d}/s{i}/depth_log.csv').read().split()[-1].split(',')[1:]])
    r=one(W); f,w=r.pop()
    if a is None: return r+[np.nan]*3
    pain=.2738*np.repeat(a[3:6],96)[:,None]; net=np.log((w+51)/w)-pain
    return r+[(f*net).sum(),f[net>0].sum(),pain.mean()]
N='TOUCH leaves in the bar|TOUCH mean cosine to the wall|TOUCH share into (<=45 deg)|TOUCH share away|TOUCH how sure (top slot)|SIGHT leaves in the bar|SIGHT mean cosine to mouse|SIGHT share towards|SIGHT share away|SIGHT how sure|touch route mean ln weight|one painful hit: net ln change of touch routes|..share of touch routes that GAIN from it|..pain per hit, touch rows'.split('|')
if __name__=='__main__':
    A=['fresh','walls_come','b6m1d0','b6m3d1']
    with ProcessPoolExecutor(8) as e: R=np.array(list(e.map(job,[(d,i) for d in A for i in range(65,81)])),float).reshape(4,16,-1)
    print(' '*50+''.join(f'{a:>14s}' for a in A))
    for k,n in enumerate(N): print(f'{n:50s}'+''.join(f'{R[a,:,k].mean():14.2f}' for a in range(4)))
    print('cats whose whisker energy goes towards the wall on average:',[(R[a,:,1]>0).sum() for a in range(4)])
