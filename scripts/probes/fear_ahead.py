#!/usr/bin/env python3
"""How far ahead should the fear brain look (balance plan C.1)? It learns on recorded lives, one after another, and the last one is scored; each way of
asking is tried twice, with the lives in both orders, all side by side. No cats.
python3 scripts/probes/fear_ahead.py LIVES OUT "name=flags of round_school.q" ...
LIVES holds s<id>/life.tape and s<id>/world_ticks.csv (a run with --record-senses). OUT gets what each learned (--save) and its report."""
import glob, os, subprocess, sys

lives, out, arms = sys.argv[1], sys.argv[2], sys.argv[3:]
os.makedirs(out, exist_ok=True)
dirs = sorted(glob.glob(lives + "/s*"))
jobs = []
for arm in arms:
    name, flags = arm.split("=", 1)
    for k, order in enumerate((dirs, dirs[::-1])):
        env = dict(os.environ, TAG=f"{name}-{k}", WAYS=order[-1] + "/world_ticks.csv")
        cmd = ["q", "q/programs/lab/round_school.q"] + [d + "/life.tape" for d in order] + flags.split() + ["--save", f"{out}/{name}-{k}"]
        jobs.append((name, subprocess.Popen(cmd, env=env, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)))
print("ranking (0.5 chance), straight away from a dog within 15 (1 best), danger before a hurt, danger otherwise, most dangerous way, mean way, ms a move")
for name, job in jobs:
    print(job.communicate()[0].strip().replace("()\n", ""))
