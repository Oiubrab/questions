/ Minimal test harness shared by q/tests/test_*.q
/ Usage (from repo root): \l q/tests/harness.q, then .t.eq / .t.near / .t.ok, then .t.done[]
/ .t.done exits 1 if any assertion failed, so run_all.sh can detect failure.

\d .t

passes:0i
fails:0i

/ Record one result
report:{[name;okFlag;detail]
  $[okFlag;
    [.t.passes+:1i; -1 "  PASS ",name];
    [.t.fails+:1i;  -1 "  FAIL ",name,$[count detail; ": ",detail; ""]]]}

/ Exact match (value and type)
eq:{[name;got;want] report[name;got~want;"got ",(.Q.s1 got),", want ",.Q.s1 want]}

/ Float match within tolerance
near:{[name;got;want;tol] report[name;all tol>abs got-want;"got ",(.Q.s1 got),", want ",.Q.s1 want]}

/ Boolean condition
ok:{[name;cond] report[name;all cond;""]}

/ Run a brain (q/programs/cat_mouse.q) with the given flags, for tests that check what a run writes (output discarded).
/ Unless the flags name another source of senses it lives through OPEN, 400 bars recorded in an open field, so no world is
/ needed (the world, and a brain living in it, are tested in godot/tests/ and test_godot_run.q).
/ It is the small brain (SMALL) that lives, unless the flags give central rows: today's takes a graphics card or ten times as long, and has the same rules
/ The recordings in q/tests/fixtures are of the two-eyed cat in the Godot world (2026-12-26; those before it held a named mouse and dog)
FIX: "q/tests/fixtures/"
OPEN: FIX,"open_seed5.tape"
ROOMS: FIX,"rooms_seed34.tape"       / walls, touch, a mouse that is often hidden, a dog that bites; 400 bars
WALLS: FIX,"walls_seed7.tape"        / walls, three mice, a dog; 300 bars
RELEARN: FIX,"relearn_seed5.tape"    / worlds that switch (eyes turned, then flee), two mice that flee; 320 bars
/ Senses made by hand, for tests that need no world: nothing in sight, nothing touched; and a small thing in direction k (0 E ..
/ 7 NE, in angle order) as both eyes would report it: one cone of the colour c (0 red, 1 green, 2 blue), cells for narrow things
RECEPTORS: 16; CONES: 6
blank: `t`v`tick`visible`whiskers`blocked`satiety`goal`dist`left`right!(`senses;1i;1i;0b;8#0i;-1i;0f;1f;30f;(RECEPTORS*CONES)#0i;(RECEPTORS*CONES)#0i)
lit:{[ks;cs] `int$@[(RECEPTORS*CONES)#0;(CONES*(RECEPTORS div 8)*ks)+cs;:;1]}
sees:{[ks;cs] blank,`visible`left`right!(1b;lit[ks;cs];lit[ks;cs])}
/ what the world says of a move: nothing in particular, but for what j says
judged:{[b;j] (`t`v`bar`cos`dot`dist`blocked`sin`wall`mice!(`judged;1i;`int$b;0n;0n;20f;0b;0n;0n;`float$())),j}
/ with the recordings' 16 receptors, the default brain until 2026-12-28: 5 central rows, neighbouring colours mixed, every pull judged by itself, 8 ways
SMALL_IS: ("--central-rows";"--cone-columns";"--pull-baseline";"--move-directions";"--feeling")!("5";"1";"off";"8";"off")
SMALL: raze {x," ",y," "}'[key SMALL_IS;value SMALL_IS]
small:{[a] raze {[a;f;v] $[count a ss f; ""; f," ",v," "]}[a]'[key SMALL_IS;value SMALL_IS]}       / but for what the flags say themselves
run:{[a] w: small[a], $[any 0<count each a ss/: ("--senses-from";"--external-world"); ""; "--senses-from ",OPEN," "];
  system "env q q/programs/cat_mouse.q ",w,a," < /dev/null > /dev/null 2>&1"}

done:{[]
  -1 (string .t.passes)," passed, ",(string .t.fails)," failed";
  exit $[.t.fails>0i; 1; 0]}

\d .
