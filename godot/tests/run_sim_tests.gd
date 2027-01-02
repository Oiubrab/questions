extends SceneTree
## Tests of the running game with a real q brain (viewer plan G2.7): taking the cat and handing it back, and every way a
## run can end. Real time, so about 10 s; the cases run side by side, each with its own brain.
## Run from the repo root: godot --headless --path godot --script res://tests/run_sim_tests.gd   (exit 1 on a failure)

const Geo := preload("res://game/geometry.gd")
const Sim := preload("res://game/sim.gd")
const Settings := preload("res://game/settings.gd")
const BrainView := preload("res://game/brain_view.gd")
const OUT := "results/_test_godot"
const TIMEOUT_MS := 45000

var passed := 0
var failed := 0
var waiting := 0


func _init() -> void:
	for f: Callable in [takeover_steering, taught, takeover_watching, takeover_paused, brain_dies, brain_cannot_start, brain_refuses, many_at_once, pause_and_step, sizes_shown, brain_limit, watching_the_brain, the_tapes, what_is_drawn, two_mice, hunted, mortal, changed, changed_by_hand, going_back]:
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


## The small brain, the default until 2026-12-28: many of these run at once, and today's would take turns on the graphics card
const SMALL := {"central-rows": 5, "eye-receptors": 16, "cone-columns": 1, "pull-baseline": "off", "feeling": "off", "bites-to-die": 0}


func start(out: String, overrides: Dictionary) -> Sim:
	var c := Settings.DEFAULTS.duplicate()
	c.merge({"seed": 5, "speed": 1.2, "out-dir": OUT.path_join(out)}.merged(SMALL), true)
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
	var made := rows(s, "moves.csv")
	var by: Array = made.map(func(r: PackedStringArray) -> bool: return r[3] == "person")
	var first := by.find(true)
	var last := by.rfind(true)
	var person := by.count(true)
	# between the person's first move and last nobody else moved the cat, and it only went east; the screen, which the test
	# watches, may show both a few ticks late on a busy machine
	var strays := 0
	for r in made.slice(first, last + 1):
		strays += int(r[3] != "person" or r[4] != "0")
	strays += int(absi(made[first][2].to_int() - span.x) > 10) + int(absi(made[last][2].to_int() - span.y) > 10)
	var after := made.size() - 1 - last
	ok("%s: the held arrow key moved the cat (%d moves in ticks %s)" % [name, person, span], person > 40)
	ok("%s: only the person moved it meanwhile, only east" % name, strays == 0)
	ok("%s: the brain had it again afterwards (%d moves)" % [name, after], after > 40)


## The key steers the brain's own energy: the moves are the brain's, all the asked way at the asked pace, and it learns from them.
func takeover_steering() -> void:
	var s := start("steering", {})
	s.post("pace", 0.25)
	var span: Vector2i = await _drive(s)
	var v := await end(s)
	ok("steering: a clean end (%s)" % v["why"], v["status"] == "over")
	_check_driving("steering", s, span)
	var mine := rows(s, "moves.csv").filter(func(r: PackedStringArray) -> bool: return r[3] == "person" and r[5].to_float() > 0.0)
	var led := mine.filter(func(r: PackedStringArray) -> bool: return r[0] != "")
	ok("steering: the brain's own energy made some of the moves (%d of %d), and the view counts them" % [led.size(), mine.size()], led.size() > 0 and v["led"] == led.size() and v["unled"] == mine.size() - led.size())
	ok("steering: all at the pace asked for", mine.all(func(r: PackedStringArray) -> bool: return is_equal_approx(r[5].to_float(), 0.25)))


## The scripted teacher takes the cat, presses the keys, and lets go; the same seed gives the same lesson.
func taught() -> void:
	var lesson := {"lockstep": true, "tick-rate": 10.0, "speed": 0.0, "run-for": 120, "teacher": "reactive", "teach-from-s": 2.0, "teach-for-s": 6.0}
	var runs: Array = []
	for i in 2:
		var s := start("taught%d" % i, lesson)
		var v := await end(s)
		ok("taught: a clean end (%s)" % v["why"], v["status"] == "over")
		runs.append(rows(s, "moves.csv").map(func(r: PackedStringArray) -> Array: return [r[0], r[2], r[3], r[4], r[5], r[6]]))      # without the timings
		var drivers := rows(s, "world_ticks.csv").map(func(r: PackedStringArray) -> Array: return [r[0].to_int(), r[8]])
		var mine := drivers.filter(func(r: Array) -> bool: return r[1] == "person")
		ok("taught: the log marks the lesson's ticks, and only those (%d)" % mine.size(), mine.size() == 60 and mine.all(func(r: Array) -> bool: return r[0] >= 20 and r[0] < 80))
		ok("taught: the brain's own energy made most of the lesson's moves (%d, the world %d)" % [v["led"], v["unled"]], v["led"] > v["unled"] and v["led"] + v["unled"] > 50)
		ok("taught: it lets go", not v["person"])
	ok("taught: the same seed gives the same lesson and the same life after it", runs[0].size() > 100 and runs[0] == runs[1])
	# a teacher that speaks only when it has something to teach: in between the brain moves itself, and no tick is lost
	var g := start("guided", lesson.merged({"teacher": "instincts", "conditions": "b6m1d1:100", "brain-flags": "--steer-lesson mark"}, true))
	var gv := await end(g)
	var told := rows(g, "moves.csv").size()
	ok("instincts: a clean end, and the cat moved all the time (%s, %d rows, idle %.2f)" % [gv["why"], told, gv["idleShare"] if gv.has("idleShare") else 0.0], gv["status"] == "over" and told > 110)
	ok("a teacher without a brain is refused", Settings.check(Settings.DEFAULTS.merged({"teacher": "reactive", "controller": "keys"}, true)).contains("--teacher"))


func takeover_watching() -> void:
	var s := start("watching", {"takeover": "watching"})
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


## The brain picks its own free port: many games at once can't take each other's.
func many_at_once() -> void:
	var games := range(6).map(func(i: int) -> Sim: return start("many%d" % i, {"seed": i + 1, "run-for": 50, "logs": false}))
	var ports := {}
	var fine := 0
	for s: Sim in games:
		fine += int((await end(s))["status"] == "over")
		ports[s._port] = true
	ok("six games at once, each with a brain on a port of its own", fine == 6 and ports.size() == 6 and not ports.has(0))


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


## The sizes the start panel says a brain will have (Settings.brain_sizes) are those of the brain that then starts.
func sizes_shown() -> void:
	for more: Dictionary in [{}, {"central-rows": 0, "cone-columns": 0, "pull-baseline": "on"}, {"cone-columns": 0}, {"cone-columns": 2, "eye-outputs": 48}, {"central-rows": 9, "eye-receptors": 24, "eye-outputs": 24, "touch-cols": 15, "reward-cols": 7, "direction-outputs": 64, "speed-rows": 4, "pace-cells": 2},
			{"sight-cols": 125, "whiskers": 16, "touch-outputs": 24, "reward-inputs": 9, "reward-outputs": 6, "central-rows": 6, "central-outputs": 72, "speed-outputs": 24, "world": "pillars"}]:
		var s := start("sizes", {"brain-flags": "--bars 5"}.merged(more))
		var v := await end(s)
		var said := Settings.brain_sizes(s.cfg)
		var g: Dictionary = v["brain"]["grid"]
		var eye: Dictionary = g["senses"][0]
		var touch: Dictionary = g["senses"].back()
		var is_so := {"sight": [eye["rows"], eye["cols"], eye["ins"].size(), eye["entry"].size()], "touch": [touch["rows"], touch["cols"], touch["ins"].size(), touch["entry"].size()],
			"reward": [g["rewardRows"], g["rewardCols"], g["rewardIns"].size(), g["rewardOuts"].size()],
			"central": [v["brain"]["centralRows"], v["brain"]["centralCols"], g["senses"].reduce(func(n: int, b: Dictionary) -> int: return n + b["entry"].size(), 0), g["centralOuts"].size()],
			"direction": [g["directionRows"], g["directionCols"], g["directionEntry"].size(), g["directionOuts"].size()],
			"speed": [g["speedRows"], g["speedCols"], int(g["paceLen"]) + int(g["inLen"]) + g["rewardIns"].size(), g["speedOuts"].size()]}
		for name: String in is_so:
			var want: Array = is_so[name].map(func(x: float) -> int: return int(x))
			var b: Dictionary = said[name]
			var says := [b["rows"], b["cols"], b["ins"], b["outs"]]
			ok("the panel's size of the %s brain is the brain's (%s, %s)" % [name, says, want], says == want and b["wrong"] == "")
	for wrong: Array in [["touch-outputs", 12, "touch"], ["eye-outputs", 40, "sight"], ["eye-outputs", 24, "sight"], ["central-outputs", 8, "direction"], ["reward-inputs", 2, "reward"], ["speed-outputs", 4, "speed"], ["central-rows", 4, "central"]]:
		ok("%s %d: the panel says what is wrong" % [wrong[0], wrong[1]], Settings.brain_sizes(Settings.DEFAULTS.merged({wrong[0]: wrong[1]}, true))[wrong[2]]["wrong"] != "")
	ok("no column to let go by: the panel says so", Settings.brain_sizes(Settings.DEFAULTS.merged({"cone-columns": 1, "eye-outputs": 96}, true))["sight"]["wrong"] != "")


func brain_limit() -> void:
	var s := start("limit", {"brain-flags": "--bars 50"})
	var v := await end(s)
	ok("a brain that ends the run itself ends it cleanly (%s)" % v["why"], v["status"] == "over" and rows(s, "brain_log.csv").size() == 50)


## The brain view (plan G4.1, G4.3): the brain sends its state only while asked, and what is drawn is what it sent.
func watching_the_brain() -> void:
	var s := start("watched", {})
	await until(s, at(30))
	ok("not watched: no state is sent", s.view()["states"].is_empty())
	s.post("watch", true)
	await until(s, func(v: Dictionary) -> bool: return v["states"].size() >= 8 and not v["routes"].is_empty())
	var v := s.view()
	var view := BrainView.new()
	root.add_child(view)
	view.size = Vector2(900, 834)
	view.v = v
	view._build(v["brain"])
	ok("the menu has every brain, and all of them together", view.menu.item_count == 8 and view.mods.size() == 7)
	var centre: Dictionary = view.mods[3]
	ok("both eyes, touch, the brain they enter, the direction and the speed brain, and the reward brain", view.mods.map(func(m: Dictionary) -> String: return m["key"]) == ["left", "right", "touch", "central", "direction", "speed", "reward"])
	for b: Dictionary in v["states"]:
		var before: Array = view.mods.map(func(m: Dictionary) -> float: return _total(m["heat"]))
		view._absorb(b)
		var a := 1.0 - exp(-1.0 / (BrainView.GLOW_S * v["tickRate"]))
		var sent := 0.0
		var drawn := 0.0
		for grid: String in ["energy", "reward"]:
			for step: String in b[grid]:
				for c in step.to_ascii_buffer():
					sent += (c - 48) / float(b[grid].size())
		for i in view.mods.size():
			drawn += before[i] + (_total(view.mods[i]["heat"]) - before[i]) / a
		if absf(sent - drawn) > 1e-3:
			ok("bar %d: the energy drawn in the brains is the energy sent (%f, %f)" % [b["bar"], drawn, sent], false)
	ok("the energy drawn in the brains is the energy sent, bar by bar", true)
	var newest: Dictionary = v["states"].back()
	ok("every output whose energy made the move is lit", newest["made"].all(func(i: float) -> bool:
		var each: int = view.mods[4]["out_len"] / 8
		return range(int(i) * each, (int(i) + 1) * each).any(func(k: int) -> bool: return view.mods[4]["out_now"][k] > 0.0)))
	ok("the direction brain shows each direction by itself", view.mods[4]["out_len"] == int(v["brain"]["grid"]["moveDirs"]) and view.mods[4]["out_len"] > 8)
	var by := [0, 0, 0, 0, 0, 0, 0, 0]
	for step: String in newest["speedLeft"]:
		for i in step.length():
			by[i % 8] += step.unicode_at(i) - 48
	var units: int = by.reduce(func(a: int, b: int) -> int: return a + b)
	var mean := 0.0
	for i in 8:
		mean += (0.25 + 0.25 * i) * by[i] / maxf(units, 1.0)
	ok("the pace is the average of what is drawn leaving the speed brain (%s, %s)" % [mean, newest["dist"]], units == 0 or newest["dist"] == 0.0 or absf(mean - newest["dist"]) < 1e-3)
	# what it has learned (G5.1): the map on screen, and one cell's synapses on a click
	view.look.connect(func(part: int, cell: int) -> void: s.post("look", [part, cell]))
	view._learn(v["routes"])
	var fair := true
	for m in view.mods:
		for i in m["rows"] * m["cols"]:
			fair = fair and absf(_total(view.learned_shares(m, i)) - 1.0) < 1e-3
	ok("every cell's learned shares add up to all of its energy", fair)
	var mid: int = (int(centre["rows"]) - 1) * int(centre["cols"]) + 5
	view._choose(0, view._sent(centre, mid))       # central brain, bottom row, column 6
	await until(s, func(now: Dictionary) -> bool: return int(now["routes"]["part"]) == 0)
	var r: Dictionary = s.view()["routes"]
	view._learn(r)
	var sums := PackedFloat32Array([0, 0, 0, 0, 0, 0, 0, 0])
	for i in 64:
		sums[i % 8] += r["synapses"][i] * BrainView.BIAS[i % 8]
	var shares := view.learned_shares(centre, mid)
	var worst := 0.0
	for d in 8:      # a cell in the middle of the bottom row: every way leads somewhere
		worst = maxf(worst, absf(sums[d] / _total(sums) - shares[d]))
	ok("the synapses of the cell clicked add up to its routes on the map (%f)" % worst, int(r["cell"]) == view._sent(centre, mid) and r["synapses"].size() == 64 and worst < 1e-3)
	s.post("watch", false)
	await create_timer(0.3).timeout
	var last := int(s.view()["states"].back()["bar"])
	await create_timer(0.5).timeout
	ok("no longer watched: it stops", int(s.view()["states"].back()["bar"]) == last)
	s.post("watch", true)
	await until(s, func(now: Dictionary) -> bool: return int(now["routes"]["bar"]) > last)
	s.post("stop")
	v = await end(s)
	ok("a clean end", v["status"] == "over")
	ok("the last map is what the brain knew in the end", int(v["routes"]["bar"]) == rows(s, "brain_log.csv").size())
	view.queue_free()


func _total(a: PackedFloat32Array) -> float:
	var t := 0.0
	for x in a:
		t += x
	return t


## The world tape and the sense tape (plan G1.2, §4.2): a real-time run, with a person taking over, played again exactly.
func the_tapes() -> void:
	var tape := OS.get_cache_dir().path_join("run_sim_tests_%d.tape" % OS.get_process_id())
	var setup := {"world": "rooms", "blink": "1:1", "mice": 2, "distractor": true}
	var s := start("taped", setup.merged({"brain-flags": "--record-senses " + tape}))
	await until(s, at(150))
	s.post("take", true)
	s.post("hold", 3)
	await until(s, at(250))
	s.post("hold", -1)
	await until(s, at(300))
	s.post("take", false)
	await until(s, at(500))
	s.post("stop")
	ok("the run to replay ended well", (await end(s))["status"] == "over")
	ok("some of its moves went between two directions", rows(s, "moves.csv").any(func(r: PackedStringArray) -> bool: return r[4].contains(".")))
	var again := start("replayed", {"replay": s.out_dir, "speed": 0.0})
	ok("the replay ended well: %s" % again.view().get("why"), (await end(again))["status"] == "over")
	for f: String in ["world_ticks.csv", "moves.csv", "simulation_log.csv", "world_log.csv", "epoch_summary.csv"]:
		var a := FileAccess.get_file_as_string(s.out_dir.path_join(f))
		ok("replayed from the world tape: the same %s" % f, a != "" and a == FileAccess.get_file_as_string(again.out_dir.path_join(f)))
	# a run of before 2027-01-02, whose moves.csv had two columns more, is played again too
	var old := OS.get_cache_dir().path_join("run_sim_tests_old_%d" % OS.get_process_id())
	DirAccess.make_dir_recursive_absolute(old)
	DirAccess.copy_absolute(s.out_dir.path_join("run.json"), old.path_join("run.json"))
	DirAccess.copy_absolute(s.out_dir.path_join("world_ticks.csv"), old.path_join("world_ticks.csv"))
	var wide := FileAccess.open(old.path_join("moves.csv"), FileAccess.WRITE)
	for line in FileAccess.get_file_as_string(s.out_dir.path_join("moves.csv")).strip_edges().split("\n"):
		var c := Array(line.split(","))
		c.insert(6, "alignment" if c[0] == "bar" else "0.5")
		c.append("cosine" if c[0] == "bar" else "0.5")
		wide.store_line(",".join(c))
	wide.close()
	var older := start("replayed_old", {"replay": old, "speed": 0.0, "logs": false})
	ok("a run with the older columns is replayed", (await end(older))["status"] == "over"
		and FileAccess.get_file_as_string(s.out_dir.path_join("world_ticks.csv")) == FileAccess.get_file_as_string(older.out_dir.path_join("world_ticks.csv")))
	for f in DirAccess.get_files_at(old):
		DirAccess.remove_absolute(old.path_join(f))
	DirAccess.remove_absolute(old)
	var out := again.out_dir.path_join("brain_again/")
	DirAccess.make_dir_recursive_absolute(out)
	var code := again._run_q(["q/programs/cat_mouse.q", "--senses-from", tape, "--central-rows", str(s.cfg["central-rows"]), "--cone-columns", str(s.cfg["cone-columns"]), "--pull-baseline", s.cfg["pull-baseline"], "--feeling", s.cfg["feeling"], "--seed", str(s.cfg["seed"]), "--time-stretch", str(s.stretch), "--output-dir", out], out + "log")
	ok("the brain played its tape", code == 0)
	for f: String in ["brain_log.csv", "weights_seed%d.bin" % s.cfg["seed"]]:
		var a := FileAccess.get_file_as_bytes(s.out_dir.path_join(f))
		ok("replayed from the sense tape: the same %s" % f, not a.is_empty() and a == FileAccess.get_file_as_bytes(out + f))
	DirAccess.remove_absolute(tape)
	s = start("no such run", {"replay": "results/no_such_run"})
	ok("nothing to replay is reported", (await end(s))["status"] == "failed" and s.view()["why"].contains("no finished run"))


## A replay in the window (plan G5.2): every place on its timeline shows exactly what was there.
func going_back() -> void:
	var s := start("recorded", {"seed": 7, "world": "rooms", "blink": "1:1", "mice": 2, "distractor": true, "record-brain": true, "lockstep": true, "speed": 0.0, "run-for": 900, "logs": false})
	ok("the recorded run ended well", (await end(s))["status"] == "over")
	var before := {}
	for f in DirAccess.get_files_at(s.out_dir):
		before[f] = FileAccess.get_md5(s.out_dir.path_join(f))
	var kept := {}                # the file itself: tick -> the brain's message in it
	for line in FileAccess.get_file_as_string(s.out_dir.path_join("brain_frames.jsonl")).split("\n", false).slice(1):
		if line.contains('"t":"state"'):
			kept[line.get_slice(" ", 0).to_int()] = JSON.parse_string(line.substr(line.find(" ") + 1))
	ok("one message kept for every move", kept.size() == rows(s, "moves.csv").size())
	# straight through once, stopping at each place; then there again by jumps, in a muddled order
	var places: Array[int] = [120, 333, 334, 610, 899]
	var c := Settings.parse(PackedStringArray(["--replay", s.out_dir, "--speed", "0"]))
	var once := Sim.new(c)
	once.stay = true
	once._paused = true
	once.start()
	var straight := {}
	for t in places:
		once.post("seek", t)      # forwards only: this is the run itself, move after move
		straight[t] = await until_tick(once, t)
	var jumps := Sim.new(c)
	jumps.stay = true
	jumps._paused = true
	jumps.start()
	var differ := []
	for t: int in [899, 120, 610, 333, 899, 334, 120]:
		jumps.post("seek", t)
		var v := await until_tick(jumps, t)
		for key: String in ["cat", "mouse", "trailCat", "trailMice", "vision", "touch", "dog", "satiety", "catches", "bites", "history", "hits", "rate", "others"]:
			if str(v[key]) != str(straight[t][key]):
				differ.append([t, key])
		if v["states"].back() != kept[t] or v["states"].size() != Sim.SEEK_FRAMES:
			differ.append([t, "the brain's message"])
		if int(v["routes"]["bar"]) > t or t - int(v["routes"]["bar"]) > 50:
			differ.append([t, "its route map"])
	ok("a jump to a tick shows the run as it was there, and the brain's message of that move %s" % [differ], differ.is_empty())
	var log := rows(s, "world_ticks.csv")
	var ev: Dictionary = jumps.view()["replay"]["events"]
	ok("the timeline has every catch and bite", ev["caught"].size() == log.filter(func(r: PackedStringArray) -> bool: return r[12] == "1").size() and ev["bitten"].size() == log.filter(func(r: PackedStringArray) -> bool: return r[13] == "1").size())
	var hidden := []              # by the log: from which tick, when it lasted half a second
	var since := 0
	for i in log.size():
		since = since + 1 if log[i][6] == "0" else 0
		if since == 25:
			hidden.append(i - 23)
	ok("and the times the mouse was hidden %s" % [hidden], not hidden.is_empty() and ev["hidden"] == hidden)
	jumps.post("pause", false)
	await until(jumps, func(v: Dictionary) -> bool: return v["replay"]["over"])
	ok("at the end it waits", jumps.view()["status"] == "running" and jumps.view()["tick"] == 900)
	jumps.post("pause", true)
	jumps.post("seek", 200)
	ok("and can go back from there", int((await until_tick(jumps, 200))["tick"]) == 200)
	# keeping level with another replay (G5.3): by a few ticks, and by a jump
	for t: int in [215, 700]:
		jumps.post("follow", t)
		once.post("seek", t)
		var a := await until_tick(jumps, t)
		var b := await until_tick(once, t)
		ok("two replays kept level show the same tick, %d" % t, ["tick", "cat", "mouse", "trailCat", "catches", "history"].all(func(key: String) -> bool: return str(a[key]) == str(b[key])) and a["states"].back() == b["states"].back())
	for r in [once, jumps]:
		r.post("stop")
		await end(r)
	var after := {}
	for f in DirAccess.get_files_at(s.out_dir):
		after[f] = FileAccess.get_md5(s.out_dir.path_join(f))
	ok("watching a replay writes nothing over the run it plays", before == after)


## Wait until a jump to tick t has been made (a paused replay stays there).
func until_tick(s: Sim, t: int) -> Dictionary:
	await until(s, func(v: Dictionary) -> bool: return v["tick"] == t)
	return s.view()


## The places where a trail jumps: no animal goes this far in a tick.
func torn(v: Dictionary) -> int:
	var n := 0
	for trail: Array in [v["trailCat"]] + v["trailMice"]:
		for i in range(1, trail.size()):
			n += int(Vector2(Geo.delta(trail[i - 1].x, trail[i].x, v["field"]), Geo.delta(trail[i - 1].y, trail[i].y, v["field"])).length() > 6.0)
	return n


## Each mouse keeps a trail of its own when the cat turns from one to the other. A scripted cat: which mice it goes after
## is then the same in every run, where an untrained brain leaves it to luck.
func two_mice() -> void:
	var s := start("mice", {"seed": 7, "world": "rooms", "mice": 2, "controller": "persist"})
	var targets := {}
	var tears := {}
	await until(s, func(v: Dictionary) -> bool:
		if v["status"] == "running":
			targets[v["target"]] = true
			tears[v["tick"]] = torn(v)
		return targets.size() == 2 and v["tick"] >= 400)
	s.post("stop")
	await end(s)
	ok("the cat went after both mice in turn, and no trail jumped", targets.size() == 2 and tears.values().max() == 0)


## The dog that hunts (plan G2.10) reaches a cat that never moves; the screen and the logs say so, and so does a replay.
func hunted() -> void:
	var s := start("hunted", {"seed": 7, "distractor": true, "controller": "keys", "dog-sees": 60.0, "speed": 4.0, "logs": false})
	var moods := {}
	await until(s, func(v: Dictionary) -> bool:
		if v["status"] == "running":
			moods[v["dogMood"]] = true
		return v["bites"] >= 2)
	s.post("stop")
	var last := await end(s)
	var bites := rows(s, "world_ticks.csv").filter(func(r: PackedStringArray) -> bool: return r[13] == "1").size()
	ok("a cat that stands still is hunted and bitten (%d, %s)" % [bites, moods.keys()], bites >= 2 and last["bites"] == bites and moods.has("chases") and moods.has("rests"))
	ok("the bite is drawn where the cat is", Vector2(last["bite"]["x"], last["bite"]["y"]) == last["cat"])
	var again := start("hunted again", {"replay": s.out_dir, "speed": 0.0, "logs": false})
	await end(again)
	ok("and a replay of it is the same, tick for tick", FileAccess.get_md5(again.out_dir.path_join("world_ticks.csv")) == FileAccess.get_md5(s.out_dir.path_join("world_ticks.csv")))


## --bites-to-die: its life ends with the bite that is one too many, the run is saved as any other, and a replay dies at the same tick.
func mortal() -> void:
	var s := start("mortal", {"seed": 7, "dogs": 4, "bites-to-die": 2, "lockstep": true, "tick-rate": 10.0, "speed": 0.0, "run-for": 3000, "logs": false})
	var last := await end(s)
	var log := rows(s, "world_ticks.csv")
	var bitten := range(log.size()).filter(func(i: int) -> bool: return log[i][13] == "1")
	ok("the second bite is the end of it: bites at %s of %d ticks, %s" % [bitten, log.size(), last["why"]],
		last["status"] == "over" and last["why"].begins_with("the cat died of 2 bites") and bitten.size() == 2 and bitten[1] == log.size() - 1 and log.size() < 3000)
	var said: Variant = JSON.parse_string(FileAccess.get_file_as_string(s.out_dir.path_join("run.json")))
	ok("the run says that it died, and when", said["died"] == true and int(said["ticks"]) == log.size())
	var again := start("mortal again", {"replay": s.out_dir, "speed": 0.0, "logs": false})
	await end(again)
	ok("and a replay of a life that ended is the same", FileAccess.get_md5(again.out_dir.path_join("world_ticks.csv")) == FileAccess.get_md5(s.out_dir.path_join("world_ticks.csv")))


## Conditions that change under a live brain: the log says when, the brain goes on, and a replay is the same.
func changed() -> void:
	var s := start("changed", {"seed": 7, "conditions": "b0m1d0:3,b6m3d2:3,b6m1d0w1:3", "lockstep": true, "speed": 0.0, "run-for": 450, "logs": false})
	var last := await end(s)
	var log := rows(s, "world_ticks.csv")
	var names := {}
	for r in log:
		names[r[16]] = names.get(r[16], 0) + 1
	ok("each lasts as long as it should %s" % names, names == {"b0m1d0": 150, "b6m3d2": 150, "b6m1d0w1": 150} and last["status"] == "over")
	var again := start("changed again", {"replay": s.out_dir, "speed": 0.0, "logs": false})
	await end(again)
	ok("and a replay of changing conditions is the same", FileAccess.get_md5(again.out_dir.path_join("world_ticks.csv")) == FileAccess.get_md5(s.out_dir.path_join("world_ticks.csv")))


## Someone changes the world while a brain lives in it: it goes on, the run says what was changed and when, and a replay is the same.
func changed_by_hand() -> void:
	var s := start("by hand", {"seed": 7, "run-for": 400, "speed": 4.0})
	await until(s, at(60))
	s.post("change", {"mice": 2})
	s.post("change", {"dogs": 1})
	await until(s, func(v: Dictionary) -> bool: return v["condition"].get("name", "") == "b0m2d1")
	ok("a mouse and a dog more, on screen too", s.view()["others"].size() == 1 and s.view()["dogs"].size() == 1)
	s.post("pause", true)
	await create_timer(0.2).timeout
	s.post("change", {"world": "rooms"})
	await until(s, func(v: Dictionary) -> bool: return v["soon"]["name"] == "roomsm2d1")
	ok("paused: it is asked for, and comes with the next tick", s.view()["walls"].is_empty())
	s.post("pause", false)
	await until(s, func(v: Dictionary) -> bool: return not v["walls"].is_empty())
	var last := await end(s)
	ok("the run went on to its end: %s" % last["why"], last["status"] == "over" and last["tick"] == 400)
	var info: Dictionary = JSON.parse_string(FileAccess.get_file_as_string(s.out_dir.path_join("run.json")))
	var log := rows(s, "world_ticks.csv")
	ok("the run says what was changed and when %s" % [info["changes"]], info["changes"].size() >= 2 and info["changes"].size() <= 3 and info["changes"].back()[1] == "roomsm2d1"
		and info["changes"].all(func(c: Array) -> bool: return log[int(c[0]) - 1][16] == c[1] and log[int(c[0]) - 2][16] != c[1]))
	ok("so does its summary", FileAccess.get_file_as_string(s.out_dir.path_join("summary.csv")).contains(":roomsm2d1"))
	var again := start("by hand again", {"replay": s.out_dir, "speed": 0.0, "logs": false})
	again.post("change", {"mice": 5})
	var v := await end(again)
	ok("a replay makes the same changes at the same ticks, and takes no new ones", v["status"] == "over" and FileAccess.get_md5(again.out_dir.path_join("world_ticks.csv")) == FileAccess.get_md5(s.out_dir.path_join("world_ticks.csv")))


## What the screen shows against what the logs say (plan G4.5 and G4's acceptance), among pillars with mice that
## blink: whatever the cat does, one is in sight for some of the time and none for the rest (in rooms that was left to luck).
func what_is_drawn() -> void:
	var s := start("drawn", {"seed": 7, "world": "pillars", "blink": "0.4:0.4", "dogs": 2, "mice": 3})
	var shown := {}
	await until(s, func(v: Dictionary) -> bool:
		if v["status"] == "running":
			shown[v["tick"]] = v
		return v["tick"] >= 400)
	s.post("stop")
	var last := await end(s)
	ok("the run ended well", last["status"] == "over")
	var log := rows(s, "world_ticks.csv")
	var wrong := {}
	var hidden := 0
	for t: int in shown:
		if t < 2 or t > log.size():
			continue
		var v: Dictionary = shown[t]
		var now := log[t - 1]       # the tick's own row: what the cat sensed in it
		var before := log[t - 2]    # it starts where the last one ended
		hidden += int(not v["visible"])
		wrong["trail"] = wrong.get("trail", 0) + torn(v)
		if wrong["trail"] == 0:
			wrong.erase("trail")
		for c: Array in [["vision", int(now[5]) == v["vision"]], ["visible", (now[6] == "1") == v["visible"]],
			["ticks since seen", is_equal_approx(v["sinceSeenS"] * v["tickRate"], int(now[7]))],
			["cat", absf(v["cat"].x - before[3].to_float()) < 1e-3 and absf(v["cat"].y - before[4].to_float()) < 1e-3],
			["mouse", now[12] == "1" or (absf(v["mouse"].x - now[1].to_float()) < 1e-3 and absf(v["mouse"].y - now[2].to_float()) < 1e-3)],
			["last seen", not v["visible"] or v["seenAt"] == v["mouse"]]]:
			if not c[1]:
				wrong[c[0]] = wrong.get(c[0], 0) + 1
	ok("every one of the %d ticks looked at is drawn as logged %s" % [shown.size(), wrong], wrong.is_empty() and shown.size() > 100)
	ok("the mouse was hidden in some of them and not in others (%d)" % hidden, hidden > 20 and hidden < shown.size() - 20)
	# the run is shorter than the screen's window, so its figures are the whole run's
	var t := {}
	var csv := FileAccess.get_file_as_string(s.out_dir.path_join("timing.csv")).split("\n")
	for i in csv[0].split(",").size():
		t[csv[0].split(",")[i]] = csv[1].split(",")[i].to_float()
	for c: Array in [["idle", "idleShare"], ["ticksPerMove", "ticksPerMove"], ["unseen", "unseenShare"], ["brainMs", "brainMsMed"]]:
		ok("on screen as in timing.csv: %s (%s, %s)" % [c[0], last[c[0]], t[c[1]]], absf(last[c[0]] - t[c[1]]) < 0.06)
