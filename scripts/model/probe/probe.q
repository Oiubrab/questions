/ CATCH_RATE_ANALYSIS.md §2 ledger: a brain with its reward functions wrapped (probe_wrap.q) to record each reward term per
/ route. The wrappers use no RNG, so a probed brain does exactly what the plain one does. It lives through a recorded run:
/   1. q q/programs/cat_mouse.q --seed N --bars 10000 --lockstep --record-senses FILE < /dev/null
/   2. q scripts/model/probe/probe.q --senses-from FILE --output-dir DIR/ < /dev/null      -> DIR/probe.bin
/ with the same brain flags in both. Summarise: q scripts/model/probe/ledger.q PARENT < /dev/null (PARENT/pr1 .. pr16);
/ ctl.q: per-seed controls. "Bars" are the brain's moves: 50 a second in the Godot world, unless --tick-rate says otherwise.
/ The load list mirrors q/programs/cat_mouse.q; keep it in step if that changes.
{system "l q/modules/brain/",x,".q"} each ("trinary";"directions";"synapses";"scaling";"brain";"brain_engine";"modular";"wire";"watch");
part:{system "l q/programs/cat_mouse/",x,".q"}
part each ("config";"params";"state";"brain_side");
if[not fromTape; -2 "probe: give the recorded run with --senses-from"; exit 1];
\l scripts/model/probe/probe_wrap.q
part each ("common";"tape_loop");
.p.barEnd[];
part "brain_outputs";
(hsym `$outputDir,"probe.bin") set (.p.L;first .p.phase;.p.U;.p.C;.p.N;.p.B;.p.snaps;.p.flat prim`syns)
