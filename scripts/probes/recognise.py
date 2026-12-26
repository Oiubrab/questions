#!/usr/bin/env python3
"""Does a two-eyed cat tell a mouse, a dog and a wall apart, and act on it? (vision plan L.3)
  recognise.py scenes N SEED > one_thing.tape            one thing in view, mouse, dog or wall in turn, at the same apparent widths
  q q/programs/lab/recognise.q --senses-from one_thing.tape --no-learning --load-weights W [its brain flags] < /dev/null > cat1.csv      (from the repo root)
  recognise.py report cat1.csv cat2.csv ...
Newborn: leave out --load-weights. Widths: narrow, under 15 degrees (the eyes' narrow cells), and wide, up to 60."""
import sys,json,math,random,os
if sys.argv[1]=="scenes":
    n,seed=int(sys.argv[2]),int(sys.argv[3]); src=open(os.path.join(os.path.dirname(__file__),"school.py")).read()
    g={}; exec(src[src.index("import sys"):src.index("def hits")].replace("parts=[tuple(map(int,sys.argv[i:i+3])) for i in range(1,len(sys.argv),3)]; ",""),g)      # its eyes and colours
    R=g["R"]; R.seed(seed); g["U"]["d"]=(.2,1,.2)
    print(json.dumps({"t":"tape","v":1,"seed":1,"flags":""}))
    for t in range(1,n+1):
        kind="mdw"[t%3]; far=(t//3)%2; w=math.radians(R.uniform(6,14) if far else R.uniform(16,60)); a=R.random()*2*math.pi; h=R.random()*2*math.pi
        half={"m":1.0,"d":3.0,"w":5.0}[kind]; d=half/math.sin(w/2); x,y=d*math.cos(a),d*math.sin(a); c=g["paint"](kind)
        B=[(x,y,half,c)] if kind!="w" else []; W=[(x-half,y-half,x+half,y+half,c)] if kind=="w" else []
        e=[g["look"](B,W,-math.sin(h)*s,math.cos(h)*s) for s in(-4,4)]
        print(json.dumps({"t":"senses","v":1,"tick":t,"vision":-1,"dogVision":-1,"visible":True,"whiskers":[0]*8,"blocked":-1,"satiety":1.0,"goal":1,"dist":d,"left":e[0],"right":e[1],"mouse":round(a/(2*math.pi)*8,4)}))
else:
    import csv,numpy as np
    rows=[]
    for i,f in enumerate(sys.argv[2:]):
        for r in csv.DictReader(l for l in open(f) if l[0].isdigit() or l.startswith("t,")): r["cat"]=i; rows.append(r)
    kind=np.array([int(r["t"])%3 for r in rows]); far=np.array([(int(r["t"])//3)%2 for r in rows]); cat=np.array([r["cat"] for r in rows]); at=np.array([float(r["at"]) for r in rows])
    o=np.array([[int(c) for c in r["outs"]] for r in rows],float); k=np.arange(8); th=(k[None]-at[:,None])*math.pi/4
    toward=(o*np.cos(th)).sum(1); side=(o*np.sin(th)).sum(1); gone=np.array([float(r["gone"]) for r in rows]); came=np.array([float(r["came"]) for r in rows])
    net=np.hypot(toward,side); names=["mouse","dog","wall"]; cats=sorted(set(cat))
    print(f"{len(cats)} cats. For one thing alone in view:  goes to it (cosine, still counts 0; +1 straight at it) | how hard (units towards it) | units in | let go | cats that approach it by over 0.2")
    for fa in(1,0):
        for j,nm in enumerate(names):
            m=(kind==j)&(far==fa); c=np.where(net>1e-9,toward/np.maximum(net,1e-9),0); per=[c[m&(cat==q)].mean() for q in cats]
            print(f"  {'narrow' if fa else 'wide  '} {nm:6s} {np.mean(per):+.2f} | {toward[m].mean():+.2f} | {came[m].mean():4.1f} | {100*gone[m].sum()/max(1,came[m].sum()):3.0f}% | {sum(p>.2 for p in per)}/{len(cats)}")
    # can the kind be read from what leaves the central brain? 10 looks at a time, turned to where the thing is; a plain least-squares reader, tested on looks it hasn't seen
    f=np.c_[toward,side,np.abs(side),o.sum(1),net]
    def read(a,b,fa):
        out=[]
        for q in cats:
            X=[];y=[]
            for lab,j in((0,a),(1,b)):
                v=f[(kind==j)&(far==fa)&(cat==q)]; v=v[:len(v)//10*10].reshape(-1,10,5).mean(1); X.append(v); y+=[lab]*len(v)
            X=np.vstack(X); y=np.array(y); X=np.c_[(X-X.mean(0))/(X.std(0)+1e-9),np.ones(len(X))]; tr=np.arange(len(y))%2==0
            w=np.linalg.lstsq(X[tr].T@X[tr]+.1*np.eye(6),X[tr].T@(2*y[tr]-1),rcond=None)[0]; out.append(((X[~tr]@w>0)==y[~tr]).mean())
        return np.mean(out)
    print("  read from what leaves the central brain, ten looks (0.50: by chance):",", ".join(f"{names[a]}/{names[b]} {read(a,b,1):.2f} narrow, {read(a,b,0):.2f} wide" for a,b in((0,1),(0,2),(1,2))))
