/ Grown weights: how sure is each used choice, and how sure would it be after so many moves without use, by today's fading (times a factor, down to the floor) and by one that
/ pulls the logarithms of the 8 ways to their middle (balance plan 1.2)
/ Usage (repo root): q scripts/probes/sureness.q results/ARM/s1/weights_seed1.bin [MORE ...] < /dev/null
fs: .z.x; L: 0.5*0.0125%5;      / loss of the logarithm a move, today
flat: {[f] w: get hsym `$f; s: first w; `float$(raze/) s};
top: {[u] avg (max each u)%sum each u};
one: {[f] w: flat f; u: 8 cut w; m: max each u; u: u where m>1000f; m: max each u;
  fadeT: {[u;T] 100f|u*exp neg L*T}[u];
  pull: {[u;T] k: exp neg L*T; c: avg each log u; exp c+k*(log u)-c}[u];
  (count m;avg w<=101;avg m>1e6;med m;med m%{(desc x) 1} each u;top u;top fadeT 1000;top fadeT 4000;top fadeT 8000;top pull 550;top pull 1000;top pull 4000)};
{[g] r: one each g; -1 ("/" sv -2_"/" vs first g),": brains ",(string count g),"; used choices ",(string `long$avg r[;0]),", at the floor ",.Q.f[3;avg r[;1]],", of the used above 1e6 ",.Q.f[2;avg r[;2]],", strongest median ",(string `long$avg r[;3]),", times the second ",(.Q.f[1] avg r[;4]),"\n   share of the strongest: now ",(.Q.f[2] avg r[;5]),"; today's fading 1000/4000/8000 moves ",(" " sv .Q.f[2] each avg each flip r[;6 7 8]),"; pulled to the middle 550/1000/4000 ",(" " sv .Q.f[2] each avg each flip r[;9 10 11]);} each value fs group {"/" sv -2_"/" vs x} each fs;
exit 0
