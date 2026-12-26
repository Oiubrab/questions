/ The measures of strategy (.strat) on cats whose answers are known
/ Run from repo root: q q/tests/test_strategy.q
\l q/tests/harness.q
\l q/modules/analysis/strategy.q
-1 "test_strategy";
system "S 11"
n: 20000
see: n?9; coin: n?2
.t.near["entropy of a fair coin";.strat.ent 0 1 0 1;1f;1e-9];
.t.near["alike: 0";.strat.jsd[0.5 0.5 0;0.5 0.5 0];0f;1e-9];
.t.near["nothing in common: 1";.strat.jsd[1 0f;0 1f];1f;1e-9];
/ reactive: one of two ways, by what it sees and a coin
react: (see+coin) mod 8
.t.near["a cat that reacts to what it sees has no plan";.strat.plan[1_see;-1_react;1_react];0f;0.02];
.t.near["nor has one that does anything";.strat.plan[1_see;-1_r;1_r: n?8];0f;0.02];
/ persisting: while it sees nothing it keeps on as it was going
blind: 0=see&n?4; keep: {[x;y] $[y 0; x; y 1]}\[0;flip (blind;react)]
.t.ok["one that keeps going while it sees nothing has";0.3<.strat.plan[1_see*not blind;-1_keep;1_keep]];
/ a round: always the next of a fixed row of moves, whatever it sees
.t.ok["and so has one that goes in rounds, blind";2.5<.strat.plan[(n-1)#0;-1_n#til 8;1_n#til 8]];
/ the control: the same moves, dealt out anew among the moments with the same senses, hold no plan
deal:{[s;x] {[x;i] @[x;i;:;x i neg[count i]?count i]}/[x;value group s]}
.t.near["its past dealt out anew among moments with the same senses has none";.strat.plan[1_see*not blind;deal[1_see*not blind;-1_keep];1_keep];0f;0.02];
/ habits
half: n div 2
ha: .strat.habits[half#see;half#react]; hb: .strat.habits[half _ see;half _ react]
.t.eq["habits count every bar";sum sum ha;half];
.t.near["the same cat, later: alike";.strat.far[ha;hb];0f;0.01];
.t.near["a cat that does the opposite: nothing in common";.strat.far[ha;.strat.habits[half#see;8+0*half#react]];1f;1e-9];
.t.ok["a cat that turned its habits by one slice is in between";(.strat.far[ha;.strat.habits[half#see;(1+half#react) mod 8]]) within 0.3 0.7];
.t.ok["habits it never showed say nothing";null .strat.far[ha;.strat.habits[10#0;10#0]]];
/ variety
.t.near["always the same: 1 run of moves";.strat.variety 100#3;1f;1e-9];
.t.near["there and back: 2";.strat.variety 101#0 4;2f;0.01];
.t.ok["anything: nearly all 512";(.strat.variety n?8) within 480 512];
.t.done[];
