#!/usr/bin/env python3
"""A school for the two-eyed brain (vision plan §8.11): every move a fresh scene, a mouse in plain sight among walls, as godot/game/eyes.gd
sees it. The cat can't get stuck, so what the brain doesn't learn here its lessons can't teach.

  scripts/probes/school.py BLOCKS N SEED [BLOCKS N SEED ...] > scenes.tape      parts one after the other: a world that changes
  q q/programs/lab/school.q --senses-from scenes.tape --seed 1 [brain flags] < /dev/null

Each line is a senses message with one more field, mouse: which way the mouse is, in slots of 45 degrees. (Other settings are the game's defaults.)"""
import sys,random,math,json
parts=[tuple(map(int,sys.argv[i:i+3])) for i in range(1,len(sys.argv),3)]; R=random.Random(); F=100.0; n=16; w=2*math.pi/n; narrow=math.radians(15); TAU=2*math.pi
U={"m":(1,.2,.2),"w":(.2,.2,1)}
paint=lambda k:[min(1,max(0,c+.3*(2*R.random()-1))) for c in U[k]]
wrap=lambda a:(a+math.pi)%TAU-math.pi
def look(bodies,walls,ex,ey):
    near=[1e9]*n; cov=[0]*n; wide=[0]*n; col=[None]*n
    def offer(k,d,c,colour,span):
        k%=n
        if c>1e-9 and d<near[k]: near[k]=d; cov[k]=c; wide[k]=int(span>narrow); col[k]=colour
    for x,y,r,c in bodies:
        x-=ex;y-=ey;d=math.hypot(x,y);h=math.asin(r/d) if d>r else math.pi/2; m=math.atan2(y,x)
        for k in range(math.floor((m-h)/w),math.floor((m+h)/w)+1): offer(k,d,min((k+1)*w,m+h)-max(k*w,m-h),c,2*h)
    for x0,y0,x1,y1,c in walls:
        x0-=ex;x1-=ex;y0-=ey;y1-=ey; m=math.atan2(y0+y1,x0+x1); t=[wrap(math.atan2(y,x)-m) for x in(x0,x1) for y in (y0,y1)]; a=m+min(t); b=m+max(t)
        for k in range(math.floor(a/w),math.floor(b/w)+1):
            f=max(k*w,a);g=min((k+1)*w,b);ux=math.cos((f+g)/2);uy=math.sin((f+g)/2);d=0
            if abs(ux)>1e-9:d=max(d,min(x0/ux,x1/ux))
            if abs(uy)>1e-9:d=max(d,min(y0/uy,y1/uy))
            offer(k,d,g-f,c,b-a)
    o=[0]*(6*n)
    for i in range(n):
        if col[i]:
            for c in range(3): o[6*i+3*wide[i]+c]=int(col[i][c]*(2 if cov[i]>w/2 else 1)+.5)
    return o
def hits(x,y,r):   # does the straight way to (x,y) cross the block?
    a,b=0,1
    for p,lo,hi in((x,r[0],r[2]),(y,r[1],r[3])):
        if abs(p)<1e-9:
            if not lo<0<hi:return False
        else: s,t=sorted((lo/p,hi/p)); a=max(a,s);b=min(b,t)
    return a<b
print(json.dumps({"t":"tape","v":1,"seed":1,"flags":""})); t=0
for B,N,seed in parts:
    R.seed(seed)
    for _ in range(N):
        while 1:
            an=R.random()*TAU; d=3+42*math.sqrt(R.random()); x,y=d*math.cos(an),d*math.sin(an); W=[]
            for b in range(B):
                p,q,X,Y=6+14*R.random(),6+14*R.random(),F*R.random(),F*R.random(); c=paint("w")
                for i in(-1,0,1):
                    for j in(-1,0,1):
                        r=(X-50+i*F,Y-50+j*F,X-50+i*F+p,Y-50+j*F+q,c)
                        if r[0]<50 and r[2]>-50 and r[1]<50 and r[3]>-50: W.append(r)
            if not any((r[0]<1 and r[2]>-1 and r[1]<1 and r[3]>-1) or hits(x,y,r) for r in W): break
        h=R.random()*TAU; m=[(x,y,1.0,paint("m"))]; e=[look(m,W,-math.sin(h)*s,math.cos(h)*s) for s in(-4,4)]
        t+=1; print(json.dumps({"t":"senses","v":1,"tick":t,"vision":-1,"dogVision":-1,"visible":True,"whiskers":[0]*8,"blocked":-1,"satiety":1.0,"goal":1,"dist":d,"left":e[0],"right":e[1],"mouse":round(an/TAU*8,4)}))
