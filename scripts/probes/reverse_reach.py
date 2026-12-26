"""Untrained central brain, one unit at a time (weights alike, the downward bias of .dirs.vBias): how much of each whisker's energy leaves by a reverse output"""
import numpy as np
DR=[-1,-1,-1,0,0,1,1,1];DC=[-1,0,1,-1,1,-1,0,1];B=[.5,.5,.5,1,1,1.5,1.8,1.5]
def share(cols,outs,entry,rows=5):   # outs: column -> name
    n=rows*cols; Q=np.zeros((n,n)); names=sorted(set(outs.values())); R=np.zeros((n,len(names)))
    for r in range(rows):
        for c in range(cols):
            go=[]
            for d in range(8):
                a,b=r+DR[d],c+DC[d]
                if 0<=b<cols and 0<=a<rows: go.append((B[d],a*cols+b,None))
                elif a==rows and b in outs: go.append((B[d],None,names.index(outs[b])))
            t=sum(g[0] for g in go)
            for w,i,o in go:
                if o is None: Q[r*cols+c,i]+=w/t
                else: R[r*cols+c,o]+=w/t
    H=np.linalg.solve(np.eye(n)-Q,R); return [dict(zip(names,H[e])) for e in entry]
D="E SE S SW W NW N NE".split()
def show(t,cols,outs,entry):
    H=share(cols,outs,entry); print(t); print("  reverse gets, by whisker:"," ".join(f"{D[j]} {100*H[j].get('back',0):.0f}%" for j in range(8)),"| own direction still gets",f"{100*np.mean([H[j][D[j]] for j in range(8)]):.0f}%")
o={2+2*j+k:D[j] for j in range(8) for k in(0,1)}
show("today (20 wide)",20,o,[3+2*j for j in range(8)])
show("reverse at the right edge, columns 18-19",20,{**o,18:"back",19:"back"},[3+2*j for j in range(8)])
o3={2+3*j+k:(D[j] if k<2 else "back") for j in range(8) for k in(0,1,2)}
show("reverse beside every direction (28 wide)",28,o3,[3+3*j for j in range(8)])
