/ What each sense does to the cat, worked out from a brain's weights: a unit that enters by one cell of an eye, a whisker or the reward brain's
/ side, where does it leave, and with what chance? The brain is a chain of chances (THEORY.md), so this is exact but for two things that need company:
/ a full neighbour, and two units in one cell. With the energy that waits in real brains (under 1 unit in 100 cells) both are rare.
/ Usage (repo root): q q/programs/analysis/pull_map.q OUT.csv [the brain's own flags, --load-weights W] --seed N < /dev/null     (no weights: the newborn of that seed)
/ OUT.csv, a row for each way in: sense (left, right, touch, reward), at (receptor, whisker or row), cell (0-2 red, green, blue seen narrow; 3-5 wide),
/   d0 .. d7 (the chance to push the cat that way, angle order), pace, gone (let go), stays (still inside when the move ends), and
/   x, y: the push itself, the mean of the ways it may leave by (x: east; length 1: all of it one way; 0: none, or all ways alike)

if[0=count .z.x; -2 "usage: q q/programs/analysis/pull_map.q OUT.csv [brain flags]"; exit 1]
OUT: first .z.x            / (the rest are flags, which config.q reads)
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"modular";"scaling";"brain";"brain_engine";"wire";"watch";"together";"signal";"card";"trace";"home";"feel";"steer");
{system "l q/programs/cat_mouse/",x,".q"} each ("config";"params";"state");

g: SYNC_NET; g[`shut]: (count g`shut)#0b; x: .sync.exits g; n: x`n; m: 8*n; nb: g`nb; nC: `long$g`nC
W: `long$.syn.flat prim`syns
/ the kinds of end: 8 ways, the pace, let go. Every state (cell, way in) has a chance of each; from one round to the one before it, the mean over its 8 routes
KINDS: 10
v: g[`bias]*'{[w;ok;i] (count[i]#ok)*w i}[W]'[x`ok;x`from]; p: v%\:1|sum v; go: n cut x`go
endOf: {[nb;nC;b;outs;kind] @[(nb*nC)#0b;(b*nC)+where outs=kind;:;1b]}[nb;nC]
ends: {[k] $[k<8; endOf[WAY_BRAIN;(til MOVE_LEN) div MOVE_LEN div 8;k]; k=8; ((nb*nC)#0b)|@[(nb*nC)#0b;(PACE_BRAIN*nC)+til SPEED_LEN;:;1b]; (nb*nC)#0b]} each til KINDS
/ (what leads nowhere is an eye's let-go output: a route that is blocked has no weight)
chance: {[e;last0] e: ("f"$e),last0; f: {[e;V] ((+/){[V;q;t] q*m#V t}[V]'[p;go]),e}[e]; (STEPS_PER_BAR+x`crossings) f/ (m#0f),e}'[ends;"f"$9=til KINDS]

state: {[row;cs;label] (x[`at] (nC*row)+cs)+n*label-1}
in7: 7                                               / the label of what the senses put in (.brain.copyInputToTopRow)
rows: raze (
  raze {[s] ([] sense: SIGHT_LEN#`left`right s; at: (til SIGHT_LEN) div RECEPTOR_CELLS; cell: (til SIGHT_LEN) mod RECEPTOR_CELLS; i: state[SENSE_TOPS s;IN_COLS s;in7])} each til EYES;
  ([] sense: IN_LEN#`touch; at: til IN_LEN; cell: IN_LEN#0; i: state[SENSE_TOPS EYES;IN_COLS EYES;in7]))
P: flip chance[;rows`i]                              / a row for each way in
ang: 0.25*acos[-1]*til 8
r: rows,'flip (`$"d",/:string til 8)!flip P[;til 8]
r: update pace: P[;8], gone: P[;9], stays: 1-sum each P, x: P[;til 8] mmu cos ang, y: P[;til 8] mmu sin ang from r
(hsym `$OUT) 0: csv 0: delete i from r
-1 OUT,": ",(string count r)," ways in; mean chance to push ",(string avg sum each P[;til 8]),", pace ",(string avg P[;8]),", let go ",(string avg P[;9]),", stays ",string avg 1-sum each P;
exit 0
