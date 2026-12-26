#!/usr/bin/env python3
"""scripts/experiments/change_report.py results/fe_TAG  (after fundamental.sh TAG with the stage change): catches, hits (per 1,000 moves), aim, in each quarter of a stretch after a change, beside cats raised in that world at the same age"""
import csv,sys,os,glob
top=sys.argv[1]; plan=dict((l.split()[0],l.split()[1:]) for l in open(top+"/plan.txt") if l.split()); H=int(plan["half"][0]); B=int(plan["back"][0]); Q=1000
def rows(p):
    return {os.path.basename(d):list(csv.DictReader(open(d+"/world_ticks.csv"))) for d in glob.glob(p+"/s*") if os.path.exists(d+"/summary.csv")}
def cell(R,a,b):
    c=h=0;al=[];n=0
    for r in R.values():
        for x in r[a:b]: n+=1; c+=x["caught"]=="1"; h+=x["blocked"]=="1"; al+=[float(x["alignment"])] if x["alignment"] and x["visible"]=="1" else []
    return f"{1000*c/max(1,n):5.1f} {1000*h/max(1,n):4.0f} {sum(al)/max(1,len(al)):+.2f}"
for arm in plan["arms"]:
    print(f"\n{arm}: per 1,000 moves, catches hits aim")
    for ch in plan["changes"]:
        name,w1,w2=ch.split(":"); C,N1,N2=(rows(f"{top}/{arm}/{x}") for x in (name,w1,w2)); print(f" {name} ({len(C)} cats) {w1} -> {w2} -> {w1}")
        print("   before, last 1,000            ",cell(C,H-Q,H))
        print("   changed cats, each 1,000 after",*[cell(C,H+i,H+i+Q) for i in range(0,H,Q)],sep=" | ")
        print("   newborns in that world        ",*[cell(N2,i,i+Q) for i in range(0,H,Q)],sep=" | ")
        print("   back again, each 1,000        ",*[cell(C,2*H+i,2*H+i+Q) for i in range(0,B,Q)],sep=" | ")
        print("   cats that never left, same age",*[cell(N1,2*H+i,2*H+i+Q) for i in range(0,B,Q)],sep=" | ")
