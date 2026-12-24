extends RefCounted
## The running game: the world's clock, the brain's process and socket, who drives the cat, and the logs.
## It runs in a thread of its own, so the brain is answered as quickly in a window as headless: drawing never delays it,
## and a watched run is the same run (viewer plan §0). The screen talks to it only through post() (commands) and
## view() (a snapshot of everything there is to draw, replaced once a tick).
##
## Two clocks (plan §4): the world ticks in real time and never waits; the brain asks for senses whenever it is free
## (each move is the next request). A tick in which no move has arrived leaves the cat where it is. With --lockstep the
## world waits for every move instead (the baseline without latency).

const World := preload("res://game/world.gd")
const Geo := preload("res://game/geometry.gd")

const SCHEMA_VERSION := 1
const RATE_WINDOW := 200      # ticks: the window of the catch rate, idle share and timing shown on screen
const ALIGN_WINDOW := 100     # moves: the window of the alignment shown on screen
const TRAIL := 60             # ticks of trail to draw
const BURST := 200            # most ticks to run before looking at commands and the brain again

var cfg: Dictionary
var world: World
var out_dir := ""

var _thread := Thread.new()
var _mutex := Mutex.new()
var _commands: Array[Dictionary] = []
var _view := {}

# the clock
var _speed := 1.0
var _paused := false
var _single := false          # run one tick although paused
var _next_us := 0             # when the next tick is due
var _started_us := 0
var _tick_us := 0             # when the last tick happened
var _status := "starting"     # starting, running, stopping, over, failed
var _why := ""                # what happened, in words
var _finish_asked := false

# the brain
var _ws: WebSocketPeer = null
var _pid := -1
var _brain_ended := false
var _port := 0
var _brain_info := {}
var _brain_left := false      # the brain said stop or error, or closed the connection: expected from then on
var _wanted := false          # it has asked for senses
var _awaiting := false        # it has senses it hasn't answered with a move (lockstep waits for this)
var _sent_tick := 0
var _sent_us := {}            # tick -> when its senses were sent
var _arrived: Array[Dictionary] = []

# who drives
var _person := false          # a person has the cat
var _held := -1               # the direction their keys hold, or -1

# what the screen shows, and the logs
var _ticks_log: FileAccess
var _moves_log: FileAccess
var _trail_cat: Array[Vector2] = []
var _trail_mouse: Array[Vector2] = []
var _cat_delta := Vector2.ZERO
var _mouse_delta := Vector2.ZERO
var _last_dir := -1
var _last_cos := NAN
var _ghost_dir := -1          # the move the watching brain would have made
var _catch := {}              # the last catch: where and when
var _align: Array[float] = []
var _align_sum := 0.0
var _align_n := 0
var _catch_ticks: Array[int] = []
var _idle: Array[bool] = []
var _idle_total := 0
var _moves_total := 0
var _reaction: Array[int] = []
var _brain_ms: Array[float] = []


func _init(settings: Dictionary) -> void:
	cfg = settings.duplicate()
	if cfg["seed"] < 0:
		cfg["seed"] = randi() % 100000
	world = World.new(cfg)
	_speed = cfg["speed"]
	_person = cfg["controller"] == "keys"
	var dir: String = cfg["out-dir"] if cfg["out-dir"] != "" else "results/godot/seed%d" % cfg["seed"]
	out_dir = dir if dir.is_absolute_path() else repo_root().path_join(dir)


static func repo_root() -> String:
	return ProjectSettings.globalize_path("res://").trim_suffix("/").get_base_dir()


func start() -> void:
	_thread.start(_run)


## Commands from the screen: {"do": "pause"|"step"|"speed"|"take"|"hold"|"stop", "value": ...}
func post(what: String, value: Variant = null) -> void:
	_mutex.lock()
	_commands.append({"do": what, "value": value})
	_mutex.unlock()


func view() -> Dictionary:
	_mutex.lock()
	var v := _view
	_mutex.unlock()
	return v


func ended() -> bool:
	return view().get("status", "") in ["over", "failed"]


func join() -> void:
	if _thread.is_started():
		_thread.wait_to_finish()


# ---------------------------------------------------------------- the loop

func _run() -> void:
	_publish()
	if DirAccess.make_dir_recursive_absolute(out_dir) != OK:
		_end("failed", "cannot create " + out_dir)
		return
	_ticks_log = FileAccess.open(out_dir.path_join("world_ticks.csv"), FileAccess.WRITE)
	_moves_log = FileAccess.open(out_dir.path_join("moves.csv"), FileAccess.WRITE)
	if _ticks_log == null or _moves_log == null:
		_end("failed", "cannot write logs in " + out_dir)
		return
	_ticks_log.store_line("tick,mouseX,mouseY,catX,catY,vision,driver,moves,satiety,catches")
	_moves_log.store_line("bar,fromTick,appliedTick,driver,dir,dist,alignment,caught,roundTripUs,brainUs")
	if cfg["controller"] == "brain" and not _start_brain():
		return
	_status = "running"
	_started_us = Time.get_ticks_usec()
	_next_us = _started_us
	while _status == "running":
		_take_commands()
		if _ws != null:
			_poll()
		var burst := 0
		while _status == "running" and burst < BURST and _due():
			_single = false
			_tick()
			burst += 1
		if cfg["run-for-s"] > 0.0 and Time.get_ticks_usec() - _started_us >= cfg["run-for-s"] * 1e6:
			_finish_asked = true
		if _finish_asked and _status == "running":
			_finish()
		OS.delay_usec(cfg["loop-sleep-us"])


## Is a tick due now? Real time: the world owes a tick for every period of the wall clock, whatever the brain is doing.
func _due() -> bool:
	if _single:
		return true
	if _paused or Time.get_ticks_usec() < _next_us:
		return false
	return not (cfg["lockstep"] and _awaiting)


func _period_us() -> int:
	return 0 if _speed == 0.0 else int(1e6 / (cfg["tick-rate"] * _speed))


func _tick() -> void:
	var now := Time.get_ticks_usec()
	# the next tick follows this one's due time, so real time never drifts; lockstep counts from now (it owes nothing)
	_next_us = (now if cfg["lockstep"] or _paused else _next_us) + _period_us()
	_tick_us = now
	_cat_delta = Vector2.ZERO
	# 1. the moves that arrived since the last tick; none: the cat does nothing
	var moves := 0
	if world.tick > 0:
		moves = _act()
		if cfg["run-for"] > 0 and world.tick >= cfg["run-for"]:
			_finish_asked = true
			_publish()
			_finish()
			return
	# 2. the world moves on, and offers the brain what can be sensed now
	var mx := world.mouse_x
	var my := world.mouse_y
	world.advance()
	_mouse_delta = Vector2(Geo.delta(mx, world.mouse_x, world.field), Geo.delta(my, world.mouse_y, world.field))
	_answer()
	_ticks_log.store_line("%d,%.4f,%.4f,%.4f,%.4f,%d,%s,%d,%.4f,%d" % [world.tick, world.mouse_x, world.mouse_y,
		world.cat_x, world.cat_y, world.vision, _driver(), moves, world.satiety, world.catches])
	_trail_cat.append(Vector2(world.cat_x, world.cat_y))
	_trail_mouse.append(Vector2(world.mouse_x, world.mouse_y))
	for trail: Array[Vector2] in [_trail_cat, _trail_mouse]:
		if trail.size() > TRAIL:
			trail.pop_front()
	_publish()


func _driver() -> String:
	return "person" if _person else str(cfg["controller"])


func _act() -> int:
	var n := 0
	if _person:
		# the brain's moves are only watched
		if not _arrived.is_empty():
			var last: Dictionary = _arrived.back()
			_ghost_dir = int(last["dir"]) if int(last["dist"]) > 0 else -1
			_arrived.clear()
		if _held >= 0:
			_move(_held, 1, {})
			n = 1
	elif cfg["controller"] == "brain":
		for m: Dictionary in _arrived:
			_reaction.append(world.tick - int(m["fromTick"]))
			_brain_ms.append(float(m["brainUs"]) / 1000.0)
			if _reaction.size() > RATE_WINDOW:
				_reaction.pop_front()
				_brain_ms.pop_front()
			if int(m["dist"]) > 0:
				_move(int(m["dir"]), int(m["dist"]), m)
			else:
				_last_dir = -1
				_log_move(m, 0, NAN, false)
		n = _arrived.size()
		_arrived.clear()
	else:
		var dir := world.rng.randi_range(0, 7)
		if cfg["controller"] == "greedy":
			# the direction closest to the mouse's
			var a := atan2(Geo.delta(world.cat_y, world.mouse_y, world.field), Geo.delta(world.cat_x, world.mouse_x, world.field))
			dir = posmod(roundi(a / (TAU / 8)), 8)
		_move(dir, 1, {})
		n = 1
	_idle.append(n == 0)
	_idle_total += int(n == 0)
	if _idle.size() > RATE_WINDOW:
		_idle.pop_front()
	return n


## Move the cat and tell the brain what came of it, if the move was the brain's (`m`: its move message, or empty).
func _move(dir: int, count: int, m: Dictionary) -> void:
	var r := world.apply(dir, count)
	_cat_delta += Vector2(r["dx"], r["dy"])
	_last_dir = dir
	_last_cos = r["alignment"]
	_moves_total += 1
	if not is_nan(r["alignment"]):
		_align.append(r["alignment"])
		_align_sum += r["alignment"]
		_align_n += 1
		if _align.size() > ALIGN_WINDOW:
			_align.pop_front()
	if r["caught"]:
		_trail_mouse.clear()   # the next mouse leaves a trail of its own
		_catch_ticks.append(world.tick)
		_catch = {"x": world.cat_x, "y": world.cat_y, "us": Time.get_ticks_usec()}
	if not m.is_empty():
		if r["caught"]:
			_send({"t": "ate", "v": SCHEMA_VERSION, "bar": int(m["bar"])})
		var judged: Dictionary = r["judged"]
		judged.merge({"t": "judged", "v": SCHEMA_VERSION, "bar": int(m["bar"])})
		_send(judged)
	_log_move(m, dir, r["alignment"], r["caught"], count)


func _log_move(m: Dictionary, dir: int, alignment: float, caught: bool, count := 0) -> void:
	var align := "" if is_nan(alignment) else "%.6f" % alignment
	if m.is_empty():
		_moves_log.store_line(",,%d,%s,%d,%d,%s,%d,," % [world.tick, _driver(), dir, count, align, int(caught)])
	else:
		_moves_log.store_line("%d,%d,%d,%s,%d,%d,%s,%d,%d,%.1f" % [int(m["bar"]), int(m["fromTick"]), world.tick, _driver(),
			dir, count, align, int(caught), m["roundTripUs"], float(m["brainUs"])])


# ---------------------------------------------------------------- commands from the screen

func _take_commands() -> void:
	_mutex.lock()
	var todo := _commands
	_commands = []
	_mutex.unlock()
	if todo.is_empty():
		return
	for c in todo:
		match c["do"]:
			"pause":
				_paused = c["value"]
				_next_us = Time.get_ticks_usec()      # paused time isn't owed
			"step":
				_paused = true
				_single = true
			"speed":
				_speed = c["value"]
				_next_us = mini(_next_us, Time.get_ticks_usec() + _period_us())
			"take":
				_take(c["value"])
			"hold":
				_held = c["value"]
			"stop":
				_finish_asked = true
	_publish()


## A person takes the cat, or hands it back (D11). Watching: the brain goes on but doesn't learn. Paused: it hears nothing.
func _take(person: bool) -> void:
	if cfg["controller"] == "keys" or person == _person:
		return
	_person = person
	_ghost_dir = -1
	if cfg["controller"] != "brain":
		return
	if cfg["takeover"] == "watching":
		_send({"t": "learning", "v": SCHEMA_VERSION, "on": not person})
	if not person:
		_arrived.clear()      # moves decided for a body someone else had
		_answer()


# ---------------------------------------------------------------- the brain

func _start_brain() -> bool:
	_port = cfg["port"]
	if cfg["launch-brain"]:
		if _port == 0:
			var probe := TCPServer.new()
			probe.listen(0, "127.0.0.1")
			_port = probe.get_local_port()
			probe.stop()
		var args: Array[String] = ["q/programs/cat_mouse.q", "--external-world", "--port", str(_port),
			"--seed", str(cfg["seed"]), "--output-dir", out_dir]
		if cfg["weights"] != "":
			args.append_array(["--load-weights", cfg["weights"]])
		args.append_array(Array(str(cfg["brain-flags"]).split(" ", false)))
		# bash: run in the repo root, with no console input, output to brain.log; q may be installed outside the PATH
		# a desktop launcher knows. exec, so the process id is q's own
		var script := 'cd "$1" && log="$2" && q="$3" && shift 3 && { command -v "$q" > /dev/null || q="$HOME/.kx/bin/$q"; } && exec "$q" "$@" < /dev/null > "$log" 2>&1'
		var argv: Array[String] = ["-c", script, "brain", repo_root(), _brain_log(), str(cfg["brain-command"])]
		argv.append_array(args)
		_pid = OS.create_process("bash", argv)
		if _pid <= 0:
			_end("failed", "cannot start the brain")
			return false
	# q needs a moment to load; keep trying until it answers with "ready"
	var give_up := Time.get_ticks_usec() + int(cfg["brain-start-s"] * 1e6)
	while _status == "starting":
		_take_commands()
		if _finish_asked:
			_finish()
			return false
		if _pid > 0 and not _brain_alive():
			_end("failed", "the brain stopped while starting" + _brain_says())
			return false
		if Time.get_ticks_usec() > give_up:
			_end("failed", "no brain answered on port %d within %d s%s" % [_port, int(cfg["brain-start-s"]), _brain_says()])
			return false
		if _ws == null or _ws.get_ready_state() == WebSocketPeer.STATE_CLOSED:
			_ws = WebSocketPeer.new()
			_ws.connect_to_url("ws://127.0.0.1:%d" % _port)
			OS.delay_msec(20)
		_ws.poll()
		if _ws.get_ready_state() == WebSocketPeer.STATE_OPEN:
			if _brain_info.is_empty():
				_brain_info = {"asked": true}
				_send({"t": "hello", "v": SCHEMA_VERSION, "world": {"seed": cfg["seed"], "tickRate": cfg["tick-rate"] * _speed, "lockstep": cfg["lockstep"]}})
			while _ws.get_available_packet_count() > 0:
				_receive(_ws.get_packet().get_string_from_utf8())
			if _wanted:
				return _status == "starting"
		OS.delay_usec(cfg["loop-sleep-us"])
	return false


func _poll() -> void:
	_ws.poll()
	while _ws.get_available_packet_count() > 0:
		_receive(_ws.get_packet().get_string_from_utf8())
	if _status == "running" and _ws.get_ready_state() == WebSocketPeer.STATE_CLOSED:
		if _brain_left:
			_finish()
		else:
			_end("failed", "the brain disconnected" + _brain_says())


func _receive(text: String) -> void:
	var m: Variant = JSON.parse_string(text)
	if typeof(m) != TYPE_DICTIONARY:
		_end("failed", "unreadable message from the brain: " + text)
		return
	var now := Time.get_ticks_usec()
	match m.get("t", ""):
		"hello":
			if int(m.get("v", -1)) != SCHEMA_VERSION:
				_end("failed", "the brain speaks schema version %s, this world speaks %d" % [m.get("v"), SCHEMA_VERSION])
			_brain_info = m["brain"]
		"ready":
			_wanted = true
		"move":
			var from := int(m["fromTick"])
			m["roundTripUs"] = now - int(_sent_us.get(from, now))
			_sent_us.erase(from)
			_arrived.append(m)
			_awaiting = false
			_wanted = true
			_answer()
		"stop":
			_brain_left = true
			_finish_asked = true
			_why = "the brain ended the run"
		"error":
			_end("failed", "the brain refused: " + str(m.get("why", "")))


## Send the newest senses if the brain has asked for them and hasn't had this tick's yet.
func _answer() -> void:
	if not _wanted or _ws == null or world.tick <= _sent_tick or (_person and cfg["takeover"] == "paused"):
		return
	_wanted = false
	_awaiting = true
	_sent_tick = world.tick
	_sent_us[world.tick] = Time.get_ticks_usec()
	_send(world.senses())


func _send(d: Dictionary) -> void:
	if _ws != null and _ws.get_ready_state() == WebSocketPeer.STATE_OPEN:
		_ws.send_text(JSON.stringify(d, "", false, true))      # full precision: floats arrive exact


func _brain_log() -> String:
	return out_dir.path_join("brain.log")


## The last thing the brain printed that looks like a reason.
func _brain_says() -> String:
	if not cfg["launch-brain"] or not FileAccess.file_exists(_brain_log()):
		return ""
	var lines := FileAccess.get_file_as_string(_brain_log()).strip_edges().split("\n")
	for l in lines:
		if l.begins_with("'") or l.contains("rror"):
			return ": " + l
	return ": " + lines[lines.size() - 1]


# ---------------------------------------------------------------- the end

## Whether the brain we started is still running. Once it has ended we stop asking: its process id is gone by then.
func _brain_alive() -> bool:
	if _pid > 0 and not _brain_ended:
		_brain_ended = not OS.is_process_running(_pid)
	return _pid > 0 and not _brain_ended


## A clean end: tell the brain, and wait while it saves what it learned.
func _finish() -> void:
	_status = "stopping"
	_publish()
	var code := 0
	if _ws != null:
		if not _brain_left:
			_send({"t": "stop", "v": SCHEMA_VERSION})
		var give_up := Time.get_ticks_usec() + int(cfg["brain-stop-s"] * 1e6)
		while _ws.get_ready_state() != WebSocketPeer.STATE_CLOSED and Time.get_ticks_usec() < give_up:
			_ws.poll()
			while _ws.get_available_packet_count() > 0:
				_ws.get_packet()
			OS.delay_msec(5)
		while _brain_alive() and Time.get_ticks_usec() < give_up:
			OS.delay_msec(5)
	if _pid > 0:
		if _brain_alive():
			_end("failed", "the brain didn't finish within %d s and was stopped" % int(cfg["brain-stop-s"]))
			return
		code = OS.get_process_exit_code(_pid)
	if code != 0:
		_end("failed", "the brain ended with exit code %d%s" % [code, _brain_says()])
	else:
		_end("over", _why if _why != "" else "stopped after %d ticks" % world.tick)


func _end(status: String, why: String) -> void:
	if _brain_alive():
		OS.kill(_pid)
	if _ws != null:
		_ws.close()
	_status = status
	_why = why
	for f: FileAccess in [_ticks_log, _moves_log]:
		if f != null:
			f.close()
	_write_summary()
	_publish()


## The first line of a system file. These misreport their length, so reading one whole returns stray memory after the text.
func _first_line(path: String) -> String:
	var f := FileAccess.open(path, FileAccess.READ)
	return "" if f == null else f.get_line()


func _write_summary() -> void:
	var f := FileAccess.open(out_dir.path_join("run.json"), FileAccess.WRITE)
	if f == null:
		return
	var settings := cfg.duplicate()
	settings.erase("error")
	f.store_string(JSON.stringify({
		"status": _status, "why": _why, "settings": settings, "brain": _brain_info,
		"ticks": world.tick, "moves": _moves_total, "catches": world.catches,
		"catchesPerTick": float(world.catches) / maxi(world.tick, 1),
		"meanAlignment": _align_sum / _align_n if _align_n > 0 else null,
		"idleShare": float(_idle_total) / maxi(world.tick, 1),
		"seconds": (Time.get_ticks_usec() - _started_us) / 1e6 if _started_us > 0 else 0.0,
		"machine": {"cpu": OS.get_processor_name(), "cores": OS.get_processor_count(), "godot": Engine.get_version_info()["string"],
			"governor": _first_line("/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor"),
			"load": _first_line("/proc/loadavg")},
	}, "  ", false))
	f.close()


# ---------------------------------------------------------------- what the screen sees

func _mean(xs: Array) -> float:
	if xs.is_empty():
		return NAN
	var s := 0.0
	for x: float in xs:
		s += x
	return s / xs.size()


func _median(xs: Array[float]) -> float:
	if xs.is_empty():
		return NAN
	var s := xs.duplicate()
	s.sort()
	return s[s.size() / 2]


func _publish() -> void:
	while not _catch_ticks.is_empty() and _catch_ticks[0] <= world.tick - RATE_WINDOW:
		_catch_ticks.pop_front()
	var v := {
		"status": _status, "why": _why, "seed": cfg["seed"], "field": world.field, "slices": world.slices,
		"tick": world.tick, "tickUs": _tick_us, "periodUs": _period_us(), "paused": _paused, "speed": _speed,
		"cat": Vector2(world.cat_x, world.cat_y), "catDelta": _cat_delta,
		"mouse": Vector2(world.mouse_x, world.mouse_y), "mouseDelta": _mouse_delta,
		"trailCat": _trail_cat.duplicate(), "trailMouse": _trail_mouse.duplicate(),
		"vision": world.vision, "satiety": world.satiety, "catches": world.catches, "catch": _catch,
		"dir": _last_dir, "cos": _last_cos, "ghost": _ghost_dir,
		"person": _person, "controller": cfg["controller"], "takeover": cfg["takeover"], "lockstep": cfg["lockstep"],
		"rate": _catch_ticks.size(), "align": _mean(_align), "idle": _idle.count(true) / float(maxi(_idle.size(), 1)),
		"reaction": _mean(_reaction), "brainMs": _median(_brain_ms), "brain": _brain_info, "outDir": out_dir,
	}
	_mutex.lock()
	_view = v
	_mutex.unlock()
