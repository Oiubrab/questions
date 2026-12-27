/ A tape of senses that go dark: after LIT moves nothing is seen or felt any more (scripts/experiments/fundamental.sh, stage dark)
/ Usage (repo root): q q/programs/analysis/dark_tape.q IN.tape OUT.tape LIT < /dev/null
/ What a brain still holds when its senses are silent is its own. The rest of a line (time, hunger) stays as it was.
if[3<>count .z.x; -2 "usage: q q/programs/analysis/dark_tape.q IN.tape OUT.tape LIT"; exit 1]
LIT: "J"$.z.x 2
/ every number of the list called k in a line becomes 0
silent:{[l;k] if[0=count i: ss[l;"\"",k,"\":"]; :l]; a: first[i]+(first[i]_l)?"["; n: (a _ l)?"]"; (a#l),ssr[n#a _ l;"[0-9]";"0"],(a+n) _ l}
/ (a whisker's or a receptor's number has one digit, so the line keeps its length; the number of the barred whisker can have more)
dark:{[l] ssr[;"\"visible\":true";"\"visible\":false"] ssr[;"\"blocked\":[0-9]";"\"blocked\":-1"] ssr[;"\"blocked\":[0-9][0-9]";"\"blocked\":0"] silent/[l;("left";"right";"whiskers")]}
/ only what the brain senses: what the world said of its moves (judged, bitten) belongs to the cat that made the tape
t: read0 hsym `$.z.x 0
t: (1#t),{x where x like "*\"t\":\"senses\"*"} 1_t
if[(1+LIT)>=count t; -2 "the tape has only ",(string -1+count t)," moves"; exit 1]
(hsym `$.z.x 1) 0: ((1+LIT)#t),dark each (1+LIT)_t
exit 0
