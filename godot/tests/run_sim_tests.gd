extends SceneTree
## Tests of the running game with a real q brain (viewer plan G2.7): taking the cat and handing it back, and every way a
## run can end. Real time, so about 10 s; the cases run side by side, each with its own brain.
## Run from the repo root: godot --headless --path godot --script res://tests/run_sim_tests.gd   (exit 1 on a failure)

const Sim := preload("res://game/sim.gd")
const Settings := preload("res://game/settings.gd")
const OUT := "results/_test_godot"
const TIMEOUT_MS := 45000

var passed := 0
var failed := 0
var waiting := 0


func _init() -> void:
	for f: Callable in [takeover_watching, takeover_paused, brain_dies, brain_cannot_start, brain_refuses, pause_and_step, brain_limit]:
		waiting += 1
		_case(f)
	while waiting > 0:
		await process_frame
	print("%d passed, %d failed" % [passed, failed])
	quit(1 if failed > 0 else 0)


func _case(f: Callable) -> void:
	await f.call()
	waiting -= 1


func ok(what: String, cond: bool) -> void:
	if cond:
		passed += 1
	else:
		failed += 1
		print("  FAIL ", what)


func start(out: String, overrides: Dictionary) -> Sim:
	var c := Settings.DEFAULTS.duplicate()
	c.merge({"seed": 5, "speed": 6.0, "out-dir": OUT.path_join(out)}, true)
	c.merge(overrides, true)
	var s := Sim.new(c)
	s.start()
	return s


## Wait until the run satisfies `cond` (given the view), it ends, or time runs out.
func until(s: Sim, cond: Callable) -> bool:
	var t0 := Time.get_ticks_msec()
	while Time.get_ticks_msec() - t0 < TIMEOUT_MS:
		var v := s.view()
		if not v.is_empty():
			if cond.call(v):
				return true
			if s.ended():
				return false
		await process_frame
	return false


func end(s: Sim) -> Dictionary:
	await until(s, func(v: Dictionary) -> bool: return v["status"] in ["over", "failed"])
	s.join()
	return s.view()


func at(tick: int) -> Callable:
	return func(v: Dictionary) -> bool: return v["tick"] >= tick


func rows(s: Sim, file: String) -> Array[PackedStringArray]:
	var out: Array[PackedStringArray] = []
	var lines := FileAccess.get_file_as_string(s.out_dir.path_join(file)).strip_edges().split("\n")
	for i in range(1, lines.size()):
		out.append(lines[i].split(","))
	return out


## A person takes the cat at about tick 60, steers east, and hands it back at about 120.
func _drive(s: Sim) -> Vector2i:
	await until(s, at(60))
	s.post("take", true)
	s.post("hold", 0)
	await until(s, func(v: Dictionary) -> bool: return v["person"])
	var from: int = s.view()["tick"]
	await until(s, at(120))
	s.post("hold", -1)
	s.post("take", false)
	await until(s, func(v: Dictionary) -> bool: return not v["person"])
	var to: int = s.view()["tick"]
	await until(s, at(200))
	s.post("stop")
	return Vector2i(from, to)


func _check_driving(name: String, s: Sim, span: Vector2i) -> void:
	var person := 0
	var strays := 0
	var after := 0
	for r in rows(s, "moves.csv"):
		var t := r[2].to_int()
		if r[3] == "person":
			person += 1
			strays += int(r[4] != "0" or t < span.x - 1 or t > span.y + 1)
		elif t > span.x + 1 and t <= span.y - 1:
			strays += 1
		elif t > span.y + 1:
			after += 1
	ok("%s: the held arrow key moved the cat (%d moves in ticks %s)" % [name, person, span], person > 40)
	ok("%s: only the person moved it meanwhile, only east" % name, strays == 0)
	ok("%s: the brain had it again afterwards (%d moves)" % [name, after], after > 40)


func takeover_watching() -> void:
	var s := start("watching", {})
	var span: Vector2i = await _drive(s)
	var v := await end(s)
	ok("watching: a clean end (%s)" % v["why"], v["status"] == "over")
	_check_driving("watching", s, span)
	var thought := 0
	for r in rows(s, "brain_log.csv"):
		thought += int(r[1].to_int() > span.x and r[1].to_int() < span.y)
	ok("watching: the brain went on thinking meanwhile (%d bars)" % thought, thought > 40)
	var governor: String = JSON.parse_string(FileAccess.get_file_as_string(s.out_dir.path_join("run.json")))["machine"]["governor"]
	ok("run.json names the CPU governor cleanly (%s)" % governor, governor.length() < 32 and governor == governor.validate_filename())
	ok("watching: what it learned is saved", FileAccess.file_exists(s.out_dir.path_join("weights_seed5.bin")))


func takeover_paused() -> void:
	var s := start("paused", {"takeover": "paused"})
	var span: Vector2i = await _drive(s)
	var v := await end(s)
	ok("paused: a clean end (%s)" % v["why"], v["status"] == "over")
	_check_driving("paused", s, span)
	var thought := 0
	for r in rows(s, "brain_log.csv"):
		thought += int(r[1].to_int() > span.x + 1 and r[1].to_int() < span.y - 1)
	ok("paused: the brain heard nothing meanwhile (%d bars)" % thought, thought == 0)


func brain_dies() -> void:
	var s := start("dies", {})
	await until(s, at(30))
	OS.execute("kill", ["-9", str(s._pid)])   # from outside: OS.kill would also collect the exit code
	var v := await end(s)
	ok("a brain that dies mid-run fails the run, and it says so (%s)" % v["why"], v["status"] == "failed" and v["why"].contains("disconnected"))


func brain_cannot_start() -> void:
	var v := await end(start("nobrain", {"brain-command": "no-such-q"}))
	ok("a brain that can't be found fails the run (%s)" % v["why"], v["status"] == "failed" and v["why"].contains("no-such-q"))


func brain_refuses() -> void:
	var v := await end(start("flag", {"brain-flags": "--central-rowz 6"}))
	ok("a brain flag it doesn't know fails the run, with the reason (%s)" % v["why"], v["status"] == "failed" and v["why"].contains("--central-rowz"))


func pause_and_step() -> void:
	var s := start("pause", {"controller": "keys"})
	await until(s, at(20))
	s.post("pause", true)
	await until(s, func(v: Dictionary) -> bool: return v["paused"])
	var t: int = s.view()["tick"]
	await create_timer(0.5).timeout
	ok("paused: the world stands still", s.view()["tick"] == t)
	s.post("step")
	await until(s, at(t + 1))
	await create_timer(0.2).timeout
	ok("one step is one tick", s.view()["tick"] == t + 1)
	s.post("pause", false)
	await create_timer(0.5).timeout
	var ran: int = s.view()["tick"] - t - 1
	ok("resumed: paused time isn't owed (%d ticks in 0.5 s at 60 a second)" % ran, ran > 20 and ran < 45)
	s.post("stop")
	var v := await end(s)
	ok("no brain in a keys run, and it ends cleanly", v["status"] == "over" and s._pid == -1)


func brain_limit() -> void:
	var s := start("limit", {"brain-flags": "--bars 50"})
	var v := await end(s)
	ok("a brain that ends the run itself ends it cleanly (%s)" % v["why"], v["status"] == "over" and rows(s, "brain_log.csv").size() == 50)
