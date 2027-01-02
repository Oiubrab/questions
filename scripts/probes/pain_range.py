# How pain acts at each distance from a dog, from finished lives (balance plan §1.6): how dangerous the cat finds it, whether it goes
# towards the dog (+1) or away (-1), and how well it still aims at a mouse it sees.
# In world_ticks.csv a row's dogGap and dogWay are of before that tick's move, catX and mouseX of after it; feeling_log's bar is the tick. (Until 2027-01-02
# this took the move after, and near a dog the directions were those of a dog already past.)
# python3 scripts/probes/pain_range.py [results/fe_pain_turns2] [off new]
import csv,glob,math,sys
def rows(p): return list(csv.DictReader(open(p)))
def w(d): return (d+50)%100-50
edges=[0,2,5,10,15,20,30,45,200]
root=sys.argv[1] if len(sys.argv)>1 else 'results/fe_pain_turns2'
for arm in sys.argv[2:] or ['off','new']:
  for world in ['dogs_come','climb']:
    B=[dict(n=0,d=0.,cd=0.,cn=0,al=0.,an=0,sp=0.) for _ in edges[1:]]
    for s in glob.glob(f'{root}/{arm}/{world}/s*'):
      t=rows(s+'/world_ticks.csv'); 
      try: f={int(r['bar']):r for r in rows(s+'/feeling_log.csv')}
      except FileNotFoundError: f={}
      for z,a in zip(t,t[1:]):
        try: g=float(a['dogGap'])
        except: continue
        if g!=g or a['dogGap'] in('','-1') or g<0: continue
        k=next(i for i in range(len(B)) if g<edges[i+1]); q=B[k]; q['n']+=1
        r=f.get(int(a['tick'])); 
        if r: q['d']+=float(r['danger'])
        dx,dy=w(float(a['catX'])-float(z['catX'])),w(float(a['catY'])-float(z['catY'])); m=math.hypot(dx,dy); q['sp']+=m
        if m>.1:
          q['cd']+=math.cos(math.atan2(dy,dx)-float(a['dogWay'])*math.pi/4); q['cn']+=1
          if a['visible']=='1' and a['caught']!='1': 
            mx,my=w(float(z['mouseX'])-float(z['catX'])),w(float(z['mouseY'])-float(z['catY'])); q['al']+=(dx*mx+dy*my)/m/max(1e-9,math.hypot(mx,my)); q['an']+=1
    print(arm,world)
    for i,q in enumerate(B):
      n=max(1,q['n']); print(f"  gap {edges[i]:>3}-{edges[i+1]:<3} moves {q['n']:5d} danger {q['d']/n:.2f}  towards dog {q['cd']/max(1,q['cn']):+.2f}  towards mouse {q['al']/max(1,q['an']):+.2f} ({q['an']})  pace {q['sp']/n:.1f}")
