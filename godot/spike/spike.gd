extends Node
## Viewer plan G0.2 spike: a stand-in world that ticks in real time and applies the q brain's moves. It never waits
## for the brain: a tick in which no move has arrived leaves the cat where it is (plans/inProgress/VIEWER_UPLIFT_PLAN.md
## §4). The brain asks for senses when it is free (each move is a request; "ready" is the first) and gets the
## newest snapshot: at once if a tick newer than the last one sent exists, otherwise at the next tick.
##
## Run headless (scripts/godot/spike.sh starts both sides):
##   godot --headless --path godot -- --port 5100 --tick-rate 20 --ticks 400 --out /path/spike.csv
## Settings (all optional, defaults in SETTINGS): --port, --host, --tick-rate (ticks per second of world time),
## --ticks (how many ticks to run), --out (per-move CSV), --connect-timeout-ms, --frame-sleep-us (the main loop's
## sleep between frames; Godot's headless default is 6900).

const SCHEMA_VERSION := 1
const SETTINGS := {
	"port": 5100,
	"host": "127.0.0.1",
	"tick-rate": 20.0,
	"ticks": 400,
	"out": "user://spike.csv",
	"connect-timeout-ms": 5000,
	"frame-sleep-us": 250,
}

var cfg := {}
var ws := WebSocketPeer.new()
var opened := false
var t_start_us := 0
var t_connect_us := 0
var tick := 0
var sent_us := {}        # tick -> when its snapshot was sent
var arrived: Array = []  # moves received since the last tick, each with its arrival time
var applied: Array = []  # one row per applied move
var idle_ticks := 0
var moves_per_tick: Array = []
var snapshot := {}       # the newest senses
var wanted := false      # the brain has asked for senses
var last_sent_tick := 0
var frames := 0


func _ready() -> void:
	cfg = _parse_args(OS.get_cmdline_user_args())
	# Headless Godot sleeps between frames (6.9 ms by default, so the world saw the brain's answers up to a frame
	# late). --frame-sleep-us sets that sleep: shorter means quicker to notice a move, more CPU
	OS.low_processor_usage_mode = false
	OS.low_processor_usage_mode_sleep_usec = int(cfg["frame-sleep-us"])
	Engine.max_fps = 0
	t_connect_us = Time.get_ticks_usec()
	var err := ws.connect_to_url("ws://%s:%d" % [cfg["host"], int(cfg["port"])])
	if err != OK:
		_fail("cannot start a connection to the brain (error %d)" % err)


func _process(_delta: float) -> void:
	frames += 1
	ws.poll()
	var state := ws.get_ready_state()
	if state == WebSocketPeer.STATE_OPEN:
		if not opened:
			opened = true
			_send({"t": "hello", "v": SCHEMA_VERSION, "world": {"tickRate": cfg["tick-rate"], "ticks": cfg["ticks"]}})
			t_start_us = Time.get_ticks_usec()
		while ws.get_available_packet_count() > 0:
			_receive(ws.get_packet().get_string_from_utf8())
		# World time runs on the wall clock: every tick that is due happens now, whatever the brain is doing
		var due := int((Time.get_ticks_usec() - t_start_us) * float(cfg["tick-rate"]) / 1e6)
		while tick < due and tick < int(cfg["ticks"]):
			_tick()
		if tick >= int(cfg["ticks"]):
			_finish()
	elif state == WebSocketPeer.STATE_CLOSED:
		if opened:
			_fail("the brain disconnected (code %d)" % ws.get_close_code())
		elif Time.get_ticks_usec() - t_connect_us > int(cfg["connect-timeout-ms"]) * 1000:
			_fail("no brain at %s:%d" % [cfg["host"], int(cfg["port"])])
		else:
			ws.connect_to_url("ws://%s:%d" % [cfg["host"], int(cfg["port"])])


func _receive(text: String) -> void:
	var m: Variant = JSON.parse_string(text)
	if typeof(m) != TYPE_DICTIONARY:
		_fail("unreadable message from the brain: " + text)
		return
	match m.get("t", ""):
		"hello":
			if int(m.get("v", -1)) != SCHEMA_VERSION:
				_fail("schema version %s, expected %d" % [str(m.get("v")), SCHEMA_VERSION])
		"ready":
			wanted = true
			_answer()
		"move":
			m["arrivedUs"] = Time.get_ticks_usec()
			arrived.append(m)
			wanted = true
			_answer()
		_:
			push_warning("unknown message: " + text)


func _tick() -> void:
	tick += 1
	# Apply every move that arrived since the last tick, in order; none arrived: the cat stands still
	if arrived.is_empty():
		idle_ticks += 1
	for m: Dictionary in arrived:
		var from_tick := int(m["fromTick"])
		applied.append({
			"bar": int(m["bar"]), "fromTick": from_tick, "appliedTick": tick,
			"roundTripUs": int(m["arrivedUs"]) - int(sent_us.get(from_tick, 0)),
			"brainUs": float(m["brainUs"]),
		})
	moves_per_tick.append(arrived.size())
	arrived.clear()
	# A dummy snapshot in the real format: the mouse seen in a random slice, or not at all
	var vision := randi_range(-1, 7)
	snapshot = {"t": "senses", "v": SCHEMA_VERSION, "tick": tick, "vision": vision, "dogVision": -1,
		"visible": vision >= 0, "whiskers": [0, 0, 0, 0, 0, 0, 0, 0], "blocked": -1,
		"satiety": 0.0, "ate": false, "bitten": false, "goal": 1, "dist": 30.0}
	_answer()


## Send the newest snapshot if the brain has asked and it hasn't had this tick's yet
func _answer() -> void:
	if wanted and tick > last_sent_tick:
		wanted = false
		last_sent_tick = tick
		sent_us[tick] = Time.get_ticks_usec()
		_send(snapshot)


func _finish() -> void:
	set_process(false)
	_send({"t": "stop", "v": SCHEMA_VERSION})
	ws.close()
	_write_csv()
	var used := {}
	for a: Dictionary in applied:
		used[a["fromTick"]] = true
	var rt: Array = applied.map(func(a: Dictionary) -> float: return a["roundTripUs"] / 1000.0)
	var br: Array = applied.map(func(a: Dictionary) -> float: return a["brainUs"] / 1000.0)
	var lag: Array = applied.map(func(a: Dictionary) -> float: return float(a["appliedTick"] - a["fromTick"]))
	var n := int(cfg["ticks"])
	print("ticks %d at %.1f/s; moves %d; idle ticks %.1f%%; snapshots never used %.1f%%" % [
		n, float(cfg["tick-rate"]), applied.size(), 100.0 * idle_ticks / n, 100.0 * (n - used.size()) / n])
	print("world frames per second %.0f" % (frames / ((Time.get_ticks_usec() - t_connect_us) / 1e6)))
	print("round trip ms   %s" % _stats(rt))
	print("brain ms        %s" % _stats(br))
	print("reaction ticks  %s" % _stats(lag))
	get_tree().quit(0)


func _stats(xs: Array) -> String:
	if xs.is_empty():
		return "(none)"
	var s := xs.duplicate()
	s.sort()
	var n := s.size()
	return "median %.3f  p99 %.3f  max %.3f" % [s[n / 2], s[mini(n - 1, int(0.99 * n))], s[n - 1]]


func _write_csv() -> void:
	var f := FileAccess.open(cfg["out"], FileAccess.WRITE)
	if f == null:
		push_error("cannot write " + str(cfg["out"]))
		return
	f.store_line("bar,fromTick,appliedTick,roundTripUs,brainUs")
	for a: Dictionary in applied:
		f.store_line("%d,%d,%d,%d,%.1f" % [a["bar"], a["fromTick"], a["appliedTick"], a["roundTripUs"], a["brainUs"]])


func _send(d: Dictionary) -> void:
	if ws.get_ready_state() == WebSocketPeer.STATE_OPEN:
		ws.send_text(JSON.stringify(d))


func _fail(why: String) -> void:
	push_error("spike: " + why)
	printerr("spike: " + why)
	set_process(false)
	get_tree().quit(1)


func _parse_args(user_args: PackedStringArray) -> Dictionary:
	var out := SETTINGS.duplicate()
	var i := 0
	while i < user_args.size():
		var a := user_args[i]
		if not a.begins_with("--") or not out.has(a.substr(2)):
			_fail("unknown setting " + a)
			return out
		if i + 1 >= user_args.size():
			_fail("setting %s needs a value" % a)
			return out
		var key := a.substr(2)
		var v := user_args[i + 1]
		out[key] = v.to_float() if typeof(SETTINGS[key]) == TYPE_FLOAT else (v.to_int() if typeof(SETTINGS[key]) == TYPE_INT else v)
		i += 2
	return out
