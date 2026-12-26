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
/ The recordings in q/tests/fixtures were made in the original q world just before it was removed (2026-12-25)
FIX: "q/tests/fixtures/"
OPEN: FIX,"open_seed5.tape"
ROOMS: FIX,"rooms_seed34.tape"       / walls, touch, a mouse that is often hidden, a dog that bites; 400 bars
WALLS: FIX,"walls_seed7.tape"        / walls, three mice, a dog, from the Godot world of 2026-12-26; 300 bars
RELEARN: FIX,"relearn_seed5.tape"    / worlds that switch (eyes turned, then flee), two mice that flee; 320 bars
run:{[a] w: $[any 0<count each a ss/: ("--senses-from";"--external-world"); ""; "--senses-from ",OPEN," "];
  system "env q q/programs/cat_mouse.q ",w,a," < /dev/null > /dev/null 2>&1"}

done:{[]
  -1 (string .t.passes)," passed, ",(string .t.fails)," failed";
  exit $[.t.fails>0i; 1; 0]}

\d .
