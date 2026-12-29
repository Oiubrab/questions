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
const Policies := preload("res://game/policies.gd")
const Settings := preload("res://game/settings.gd")

const SCHEMA_VERSION := 1
const RATE_WINDOW_S := 20.0   # the window of the catch rate, idle share and timing shown on screen
const ALIGN_WINDOW_S := 10.0  # the window of the alignment shown on screen
const GOING_S := 0.2          # the cat's course on screen: its moves over this long (single moves flicker by)
const TRAIL_S := 6.0          # how much trail to draw
const SAME_PLACE := 0.01      # two places closer than this (in units of the field) are one, for a trail
const STATES_KEPT := 8        # state messages kept for the screen (it draws less often than the brain moves at high speed)
const HISTORY_S := 120        # world seconds of the charts beside the brain, one point a second
const STATS_EVERY_US := 100000   # how often the averages on screen are worked out again
## The settings a replay takes from the run it plays: all but these belong to how it is shown, run or saved.
const OF_THE_WORLD: Array[String] = ["seed", "field-size", "mouse-moves", "mouse-fps", "mouse-turn-deg", "mouse-turn-frames",
	"mouse-sway-deg", "mouse-sway-frames", "mouse-nerve", "mouse-max-speed", "mouse-step", "mouse-every-s", "cat-speed",
	"even-steps", "catch-radius", "cat-size", "mouse-size", "dog-size", "spawn-min", "spawn-max", "satiety-tau-s", "vision-slices", "eyes", "sight", "eye-receptors", "eye-apart", "eye-narrow-deg", "mouse-colour", "dog-colour", "wall-colour", "colour-vary", "world", "see-through", "blocks",
	"block-min", "block-max", "layout-every-s", "spawn-clear", "whisker", "whiskers", "gap-walls", "blink", "mice", "evasive", "evade-radius",
	"evade-speed", "dogs", "distractor", "conditions", "dog-speed", "dog-sees", "dog-chase-speed", "dog-rest-s", "relearn", "tick-rate", "brain-rate", "time-stretch"]
const BEFORE := {"dog-sees": 0.0, "cat-size": 0.0, "mouse-size": 0.0, "dog-size": 0.0, "sight": 0.0}      # settings younger than some finished runs: how the world was before them
const INBOX := 1 << 22                  # bytes a message from the brain may have: whole eyes make its picture some 200 KB (Godot's own limit is 64 KB)
const FRAMES := "brain_frames.jsonl"   # --record-brain: the brain's own messages, each after the tick it came in
const SEEK_FRAMES := 64       # moves before the place jumped to whose frames warm the brain view's glow
const BRAIN_LISTENS := "Listening for the world on port "      # socket_loop.q prints it
const EPISODE_S := 0.5        # a mouse hidden, or a cat barred, for this long is an episode to jump to in a replay
const BURST := 200            # most ticks to run before looking at commands and the brain again

var cfg: Dictionary
var world: World
var stretch := 1              # moves of this world per move of the world the brain's constants were found in
var _rate_window: int         # the windows above in ticks
var _align_window: int
var _trail_len: int
var _going_len: int
var out_dir := ""

var _thread := Thread.new()
var _mutex := Mutex.new()
var _commands: Array[Dictionary] = []
var _view := {}
var _watch := false           # the screen shows the brain: ask it for what it holds at every step
var _states: Array[Dictionary] = []
var _routes := {}             # what the brain has learned: its newest `routes` message
var _look := [-1, 0]          # the cell whose synapses it sends along: [part, cell], part -1 for none
var _history: Array[Array] = []   # one a world second: [catch rate, alignment, satiety, share of it the mouse was hidden, share the cat was barred, catches, bites, a new layout or world]
var _hidden := 0              # of the second now under way, in ticks
var _barred := 0
var _caught_s := 0            # ... and in events
var _bitten_s := 0
var _changed := false
var _world_was := []          # the layout and re-learning world at the last look
var _stats := {}              # the averages on screen, and when they were worked out
var _stats_us := 0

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
var _script: Policies = null  # or a scripted cat
var _teacher: Policies = null # a script that presses the keys (--teacher)
var _tape := {}               # --replay: tick -> the moves made in it, as [driver, dir, count]
var _tape_changes := {}       # ... and tick -> the conditions someone changed to
var _changes: Array = []      # what someone changed by hand in this run: [tick, condition]
var _tape_driver := ""
var _tape_from := ""
var _tape_end := 0            # ... and the tick the run ended with
var stay := false             # at the end of a replay, wait there instead of ending (the window can still go back)
var _tape_over := false
var _events := {}             # what there is to jump to: kind -> the ticks it began in
var _hides: Array = []        # the ticks the mouse was hidden: [first, last], for the timeline
var _seeks := 0               # jumps made: the screen forgets what it was showing when this changes
var _quiet := false           # on the way to the place jumped to: nothing is published
var _frames: FileAccess       # the recorded brain: written during a run, read in a replay
var _frame_ticks := PackedInt32Array()
var _frame_at := PackedInt64Array()
var _frame_learned := PackedByteArray()   # 1: what it had learned, 0: what it did
var _frame_next := 0
var _routes_past := {}        # the route map from before the place jumped to, to compare with
var _span: Array = []         # the seconds to record

# what the screen shows, and the logs
var _ticks_log: FileAccess
var _tick_open := false       # the current tick has no row in the log yet
var _done := {}               # what the cat did in it
var _moves_log: FileAccess
var _trail_cat: Array[Vector2] = []
var _trail_mice: Array = []        # one trail for each mouse
var _cat_delta := Vector2.ZERO
var _steps: Array[Vector2] = []   # the last moves, one entry a tick
var _last_dir := -1.0
var _held_pace := 1.0         # how fast the person wants to go
var _learning := true         # what the brain was last told
var _led := 0                 # steered moves that the brain's own energy made ...
var _unled := 0               # ... and those that no energy reached in time: the world made them, and the brain learned nothing
var _ghost_dir := -1.0        # the move the watching brain would have made
var _catch := {}              # the last catch: where and when
var _bite := {}               # and the last bite
var _bar := -1                # the brain's last move that arrived
var _align: Array[float] = []
var _align_sum := 0.0
var _align_n := 0
var _catch_ticks: Array[int] = []
var _idle: Array[bool] = []
var _idle_total := 0
var _moves_total := 0
var _reaction: Array[int] = []
var _used: Array[Vector2i] = []   # the last moves: [tick made in, tick of the senses it was decided on]
var _brain_ms: Array[float] = []


func _init(settings: Dictionary) -> void:
	cfg = settings.duplicate()
	if cfg["replay"] != "":
		_load_tape()
	if cfg["seed"] < 0:
		cfg["seed"] = 1 + randi() % 99999
	_from_the_start()
	_span = Settings.parse_span(cfg["record-span"])
	stretch = cfg["time-stretch"] if cfg["time-stretch"] > 0 else maxi(1, roundi(cfg["tick-rate"] / cfg["brain-rate"]))
	_rate_window = roundi(RATE_WINDOW_S * cfg["tick-rate"])
	_align_window = roundi(ALIGN_WINDOW_S * cfg["tick-rate"])
	_trail_len = roundi(TRAIL_S * cfg["tick-rate"])
	_going_len = maxi(1, roundi(GOING_S * cfg["tick-rate"]))
	_speed = cfg["speed"]
	_person = cfg["controller"] == "keys"
	if not cfg["controller"] in ["brain", "keys", "tape"]:
		_script = Policies.new(cfg)
	if cfg["teacher"] != "none" and cfg["controller"] == "brain":      # (a replay has the lesson on its tape)
		_teacher = Policies.new(cfg, cfg["teacher"])
	var dir: String = cfg["out-dir"] if cfg["out-dir"] != "" else "results/godot/seed%d" % cfg["seed"]
	out_dir = dir if dir.is_absolute_path() else repo_root().path_join(dir)


## The world as the run began, with nothing remembered. A replay goes back by starting again: the same moves in the same
## world lead to the same place.
func _from_the_start() -> void:
	world = World.new(cfg)
	world.ordered = _tape_changes.duplicate()
	_changes = []
	_trail_cat = []
	_trail_mice = []
	_steps = []
	_last_dir = -1
	_align = []
	_align_sum = 0.0
	_align_n = 0
	_catch_ticks = []
	_idle = []
	_idle_total = 0
	_moves_total = 0
	_history = []
	_hidden = 0
	_barred = 0
	_caught_s = 0
	_bitten_s = 0
	_changed = false
	_world_was = []
	_stats = {}
	_tick_open = false
	_tape_over = false


## Go to a tick of the replay, back or forth, and show it as it was.
func _seek(to: int) -> void:
	if _tape_end == 0 or _ticks_log != null:      # (logs being written can't take a jump)
		return
	to = clampi(to, 1, _tape_end)
	if to < world.tick or _tape_over:
		_from_the_start()
	_quiet = true
	while world.tick < to:
		_tick()
	_quiet = false
	_catch = {}
	_bite = {}
	_stats = {}
	_seeks += 1
	_states = []
	_routes = {}
	_routes_past = {}
	# the brain's frames up to here: the last few moves, the newest route map, and one from before to compare it with
	_frame_next = _frame_ticks.bsearch(to, false)
	var before := to - int(cfg["brain-change-s"] * cfg["tick-rate"])
	var i := _frame_next - 1
	while i >= 0 and (_states.size() < SEEK_FRAMES or _routes_past.is_empty()):
		if _frame_learned[i] == 0:
			if _states.size() < SEEK_FRAMES:
				_states.push_front(_frame(i))
		elif _routes.is_empty():
			_routes = _frame(i)
		elif _frame_ticks[i] <= before:
			_routes_past = _frame(i)
		i -= 1
	_next_us = Time.get_ticks_usec() + _period_us()
	_publish()


## Keep level with another replay, which is at this tick: a few ticks on, or a jump.
func _follow(to: int) -> void:
	to = mini(to, _tape_end)
	if to < world.tick or to > world.tick + int(cfg["tick-rate"]):
		_seek(to)
	while world.tick < to:
		_tick()


func _frame(i: int) -> Dictionary:
	_frames.seek(_frame_at[i])
	var line := _frames.get_line()
	return JSON.parse_string(line.substr(line.find(" ") + 1))


## Open a run's recorded brain, if it has one: where each message starts, and the tick it came in.
func _open_frames(path: String) -> void:
	_frames = FileAccess.open(path, FileAccess.READ)
	if _frames == null:
		return
	_brain_info = JSON.parse_string(_frames.get_line())["brain"]
	while true:
		var at := _frames.get_position()
		var line := _frames.get_line()
		if line == "":
			break
		_frame_ticks.append(line.to_int() if line.find(" ") < 0 else line.substr(0, line.find(" ")).to_int())
		_frame_at.append(at)
		_frame_learned.append(int(line.contains('"t":"routes"')))


## What there is to jump to, from the run's own log of ticks.
func _find_events(path: String) -> void:
	var f := FileAccess.open(path, FileAccess.READ)
	if f == null:
		return
	var head := f.get_csv_line()
	var col := {}
	for name: String in ["tick", "visible", "blocked", "caught", "bitten", "world", "driver"]:
		col[name] = head.find(name)
		if col[name] < 0:
			return                         # a log from before these were written
	var episode := maxi(1, roundi(EPISODE_S * cfg["tick-rate"]))
	_events = {"caught": [], "bitten": [], "hidden": [], "barred": [], "switch": [], "driver": []}
	var since := {"hidden": 0, "barred": 0}
	var was: PackedStringArray = []
	while not f.eof_reached():
		var r := f.get_csv_line()
		if r.size() < head.size():
			continue
		var t := r[col["tick"]].to_int()
		for k: Array in [["caught", "caught"], ["bitten", "bitten"]]:
			if r[col[k[1]]] == "1":
				_events[k[0]].append(t)
		for k: Array in [["hidden", r[col["visible"]] == "0"], ["barred", r[col["blocked"]] == "1"]]:
			since[k[0]] = since[k[0]] + 1 if k[1] else 0
			if since[k[0]] == episode:
				_events[k[0]].append(t - episode + 1)
			if k[0] == "hidden" and since["hidden"] >= episode:
				if since["hidden"] == episode:
					_hides.append([t - episode + 1, t])
				_hides.back()[1] = t
		if not was.is_empty():
			if r[col["world"]] != was[col["world"]]:
				_events["switch"].append(t)
			if r[col["driver"]] != was[col["driver"]]:
				_events["driver"].append(t)
		was = r


static func repo_root() -> String:
	return ProjectSettings.globalize_path("res://").trim_suffix("/").get_base_dir()


## The world tape (plan §4.2): a finished run's settings (run.json) and every move with the tick it was made in (moves.csv).
## The same world with the same moves is the same run, whatever the machine was doing at the time.
func _load_tape() -> void:
	var from: String = cfg["replay"] if cfg["replay"].is_absolute_path() else repo_root().path_join(cfg["replay"])
	var info: Variant = JSON.parse_string(FileAccess.get_file_as_string(from.path_join("run.json"))) if FileAccess.file_exists(from.path_join("run.json")) else null
	var moves := FileAccess.open(from.path_join("moves.csv"), FileAccess.READ)
	if typeof(info) != TYPE_DICTIONARY or moves == null:
		_why = "no finished run to replay in " + from
		return
	cfg.merge(BEFORE, true)
	for key: String in info["settings"]:
		if key in OF_THE_WORLD:
			var x: Variant = info["settings"][key]
			cfg[key] = int(x) if typeof(cfg.get(key)) == TYPE_INT else x      # JSON numbers are all floats
	_tape_driver = "person" if info["settings"]["controller"] == "keys" else info["settings"]["controller"]
	_tape_from = from
	cfg["controller"] = "tape"
	_tape_end = int(info["ticks"])
	_brain_info = info.get("brain", {})
	_open_frames(from.path_join(FRAMES))
	_find_events(from.path_join("world_ticks.csv"))
	for c: Array in info.get("changes", []):
		_tape_changes[int(c[0])] = World.read_condition(c[1])
	moves.get_line()
	while not moves.eof_reached():
		var c := moves.get_csv_line()
		if c.size() > 5:
			_tape.get_or_add(int(c[2]), []).append([c[3], c[4].to_float(), c[5].to_float(), {} if c[0] == "" else {"bar": int(c[0]), "fromTick": int(c[1]), "roundTripUs": int(c[8]), "brainUs": float(c[9])}])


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
	if cfg["replay"] != "" and _tape_end == 0:
		_end("failed", _why if _why != "" else "the run to replay has no ticks")
		return
	if cfg["replay"] != "" and cfg["out-dir"] == "":
		_status = "running"        # only to be watched: it writes nothing, least of all over the run it plays
		_started_us = Time.get_ticks_usec()
		_next_us = _started_us
		_loop()
		return
	if DirAccess.make_dir_recursive_absolute(out_dir) != OK:
		_end("failed", "cannot create " + out_dir)
		return
	_ticks_log = FileAccess.open(out_dir.path_join("world_ticks.csv"), FileAccess.WRITE)
	_moves_log = FileAccess.open(out_dir.path_join("moves.csv"), FileAccess.WRITE)
	if _ticks_log == null or _moves_log == null:
		_end("failed", "cannot write logs in " + out_dir)
		return
	_ticks_log.store_line("tick,mouseX,mouseY,catX,catY,vision,visible,sinceSeen,driver,moves,dist,alignment,blocked,caught,bitten,satiety,goal,world,dogVision,touch,dogGap,wallGap,dogWay")
	_moves_log.store_line("bar,fromTick,appliedTick,driver,dir,dist,alignment,caught,roundTripUs,brainUs,cosine")
	if cfg["controller"] == "brain" and not _start_brain():
		return
	_status = "running"
	_started_us = Time.get_ticks_usec()
	_next_us = _started_us
	_loop()


func _loop() -> void:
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
	if _tape_over:
		return false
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
		_log_tick(moves)
		_barred += int(_done["blocked"])
		_caught_s += int(_done["caught"])
		_bitten_s += int(_done["bitten"])
		if _tape_end > 0 and world.tick >= _tape_end and stay:
			_tape_over = true
			_publish()
			return
		if world.dead() and _why == "":
			_why = "the cat died of %d bite%s after %.1f s, with %d caught" % [world.bites, "" if world.bites == 1 else "s", world.tick / float(cfg["tick-rate"]), world.catches]
		if world.dead() or (cfg["run-for"] > 0 and world.tick >= cfg["run-for"]) or (_tape_end > 0 and world.tick >= _tape_end):
			_finish_asked = true
			_publish()
			_finish()
			return
	# 2. the world moves on, and offers the brain what can be sensed now
	world.advance()
	if world.ordered.has(world.tick):
		_changes.append([world.tick, world.ordered[world.tick]["name"]])
	_tick_open = true
	_done = {"dist": 0.0, "align": 0.0, "aligned": 0, "blocked": false, "caught": false, "bitten": false}
	if _teacher != null:
		_teach()
	_answer()
	_hidden += int(not world.visible)
	var world_is := [world.layouts, world.relearn, world.condition]
	_changed = _changed or (not _world_was.is_empty() and world_is != _world_was)
	_world_was = world_is
	var second := maxi(1, roundi(cfg["tick-rate"]))
	if world.tick % second == 0:
		_history.append([float(_catch_ticks.size()), _mean(_align), world.satiety, _hidden / float(second), _barred / float(second), _caught_s, _bitten_s, _changed])
		_hidden = 0
		_barred = 0
		_caught_s = 0
		_bitten_s = 0
		_changed = false
		if _history.size() > HISTORY_S:
			_history.pop_front()
	_steps.append(_cat_delta)
	if _steps.size() > _going_len:
		_steps.pop_front()
	_leave_trail(_trail_cat, Vector2(world.cat_x, world.cat_y), _cat_delta)
	if _trail_mice.size() > world.mice.size():
		_trail_mice.resize(world.mice.size())
	for i in world.mice.size():
		if i == _trail_mice.size():
			_trail_mice.append([])
		var m := world.mice[i]
		_leave_trail(_trail_mice[i], Vector2(m.x, m.y), Vector2(m.dx, m.dy))
	if not _quiet:
		while _frame_next < _frame_ticks.size() and _frame_ticks[_frame_next] <= world.tick:
			_heard(_frame(_frame_next))
			_frame_next += 1
	_publish()


## An animal that didn't walk to where it is (caught, or a new layout fell on it) starts a trail of its own.
func _leave_trail(trail: Array, at: Vector2, step: Vector2) -> void:
	if not trail.is_empty():
		var from: Vector2 = trail[-1]
		if Vector2(Geo.delta(from.x + step.x, at.x, world.field), Geo.delta(from.y + step.y, at.y, world.field)).length() > SAME_PLACE:
			trail.clear()
	trail.append(at)
	if trail.size() > _trail_len:
		trail.pop_front()


## The tick's row, once everything in it has happened: what could be seen at its start, the moves made in it, and where
## that left everyone. This is the original q world's order inside a bar, so the analysis programs read its runs too (logs.q).
func _log_tick(moves: int) -> void:
	if not _tick_open:
		return
	_tick_open = false
	if _ticks_log == null:
		return
	_ticks_log.store_line("%d,%.4f,%.4f,%.4f,%.4f,%d,%d,%d,%s,%d,%s,%s,%d,%d,%d,%.4f,%d,%s,%d,%s,%s,%s,%s" % [world.tick, world.mouse_x, world.mouse_y,
		world.cat_x, world.cat_y, world.vision, int(world.visible), world.since_seen, _driver(), moves, _pace_text(_done["dist"]),
		"%.6f" % (_done["align"] / _done["aligned"]) if _done["aligned"] > 0 else "", int(_done["blocked"]), int(_done["caught"]), int(_done["bitten"]),
		world.satiety, world.goal, world.condition.get("name", world.relearn), world.dog_vision, "".join(world.touch), _gap_text(world.dog_gap), _gap_text(world.wall_gap), "" if is_nan(world.dog_way) else "%.3f" % world.dog_way])


## A distance as the log writes it: empty where there is nothing to be distant from.
static func _gap_text(gap: float) -> String:
	return "" if is_inf(gap) else "%.4f" % gap


func _driver() -> String:
	if _tape_end > 0:
		return _tape_driver
	return "person" if _person else str(cfg["controller"])


func _act() -> int:
	var n := 0
	if _tape_end > 0:
		for t: Array in _tape.get(world.tick, []):
			_tape_driver = t[0]
			if t[2] > 0:
				_move(t[1], t[2], t[3])
			else:
				_last_dir = -1
				_log_move(t[3], 0, NAN, false, NAN)
			n += int(t[2] > 0 or not t[3].is_empty())   # (a row with neither is a hand-over)
	elif _person and _steering():
		n = _act_steered()
	elif _person:
		# the brain's moves are only watched
		if not _arrived.is_empty():
			var last: Dictionary = _arrived.back()
			_ghost_dir = _heading(last) if float(last["dist"]) > 0.0 else -1
			_arrived.clear()
		if _held >= 0:
			_move(_held, 1, {})
			n = 1
	elif cfg["controller"] == "brain":
		_arrived = _arrived.filter(func(m: Dictionary) -> bool: return int(m.get("steer", -1)) < 0)      # not one a person asked for just before handing back
		for m: Dictionary in _arrived:
			_reaction.append(world.tick - int(m["fromTick"]))
			_used.append(Vector2i(world.tick, int(m["fromTick"])))
			_brain_ms.append(float(m["brainUs"]) / 1000.0)
			if _reaction.size() > _rate_window:
				_reaction.pop_front()
				_brain_ms.pop_front()
			_own_move(m)
		n = _arrived.size()
		_arrived.clear()
	else:
		_move(_script.choose(world), _script.pace(world), {})
		n = 1
	if _done["dist"] == 0.0 and world.rest():
		_bitten()
		if _bar >= 0 and not _person and _tape_end == 0:
			_send({"t": "bitten", "v": SCHEMA_VERSION, "bar": _bar})
	_idle.append(n == 0)
	_idle_total += int(n == 0)
	if _idle.size() > _rate_window:
		_idle.pop_front()
	return n


## A move the brain chose itself.
func _own_move(m: Dictionary) -> void:
	_bar = int(m["bar"])
	if _pace_text(float(m["dist"])).to_float() > 0.0:
		_move(_heading(m), _pace_text(float(m["dist"])).to_float(), m)
	else:
		_last_dir = -1
		_log_move(m, 0, NAN, false, NAN)


## A person steers the brain's own energy (mind-control plan): what it moves is the brain's move, judged and learned from.
func _steering() -> bool:
	return cfg["controller"] == "brain" and cfg["takeover"] == "steering"


## The scripted teacher takes the cat for its lesson, chooses a key every tick from what the world shows it now, and lets go.
func _teach() -> void:
	var s: float = world.tick / float(cfg["tick-rate"])
	var on: bool = s >= cfg["teach-from-s"] and s < cfg["teach-from-s"] + cfg["teach-for-s"]
	if on != _person:
		_take(on)
	var way := _teacher.choose(world) if on else -1
	_held = posmod(way - world.legs, 8) if way >= 0 else -1      # (a script says true directions, a key those of the cat's legs)
	if on:
		_held_pace = _teacher.pace(world)


func _act_steered() -> int:
	var n := 0
	for m: Dictionary in _arrived:
		var asked := int(m.get("steer", -1))
		if asked < 0:      # nobody was holding a key: what the brain would have done
			if _teacher != null:      # it had nothing to teach: the cat's own move
				_own_move(m)
				n += 1
				continue
			_ghost_dir = _heading(m) if float(m["dist"]) > 0.0 else -1.0
			continue
		_ghost_dir = -1.0
		n += 1
		if float(m["dist"]) > 0.0:
			_bar = int(m["bar"])
			_led += 1
			_move(_heading(m), _pace_text(float(m["dist"])).to_float(), m)
		else:
			_unled += 1
			_move(asked, _pace_text(_held_pace).to_float(), {})
	_arrived.clear()
	return n


## A dog has just bitten the cat.
func _bitten() -> void:
	_done["bitten"] = true
	_bite = {"x": world.cat_x, "y": world.cat_y, "us": Time.get_ticks_usec()}


## Where a move message sends the cat: in angle order, 0 E to 7 NE, and anywhere in between. Taken as the log writes it
## (_dir_text), so that a replay makes exactly the same move.
func _heading(m: Dictionary) -> float:
	return _dir_text(float(m["dir"])).to_float()


func _dir_text(dir: float) -> String:
	return str(int(dir)) if dir == floorf(dir) else "%.3f" % dir


## How fast, as the log writes it and a replay reads it: 1 is cat-speed.
func _pace_text(pace: float) -> String:
	return _dir_text(pace)


## Move the cat and tell the brain what came of it, if the move was the brain's (`m`: its move message, or empty).
func _move(dir: float, pace: float, m: Dictionary) -> void:
	var r := world.apply(dir, pace, _script == null and _tape_driver in ["", "brain", "person"])
	_done["dist"] += pace
	_done["blocked"] = _done["blocked"] or r["blocked"]
	_done["caught"] = _done["caught"] or r["caught"]
	_cat_delta += Vector2(r["dx"], r["dy"])
	_last_dir = dir
	_moves_total += 1
	if not is_nan(r["alignment"]):
		_done["align"] += r["alignment"]
		_done["aligned"] += 1
		_align.append(r["alignment"])
		_align_sum += r["alignment"]
		_align_n += 1
		if _align.size() > _align_window:
			_align.pop_front()
	if r["caught"]:
		_catch_ticks.append(world.tick)
		_catch = {"x": world.cat_x, "y": world.cat_y, "us": Time.get_ticks_usec()}
	if r["bitten"]:
		_bitten()
	if not m.is_empty():
		if r["caught"]:
			_send({"t": "ate", "v": SCHEMA_VERSION, "bar": int(m["bar"])})
		if r["bitten"]:
			_send({"t": "bitten", "v": SCHEMA_VERSION, "bar": int(m["bar"])})
		var judged: Dictionary = r["judged"]
		judged.merge({"t": "judged", "v": SCHEMA_VERSION, "bar": int(m["bar"])})
		_send(judged)
	_log_move(m, dir, r["alignment"], r["caught"], NAN if r["judged"]["cos"] == null else r["judged"]["cos"], pace)


## alignment: of the move as made; cos: of the move as ordered, which is what the brain is judged by.
func _log_move(m: Dictionary, dir: float, alignment: float, caught: bool, cosine: float, pace := 0.0) -> void:
	if _moves_log == null:
		return
	var align := "" if is_nan(alignment) else "%.6f" % alignment
	var cos_text := "" if is_nan(cosine) else "%.6f" % cosine
	if m.is_empty():
		_moves_log.store_line(",,%d,%s,%s,%s,%s,%d,,,%s" % [world.tick, _driver(), _dir_text(dir), _pace_text(pace), align, int(caught), cos_text])
	else:
		_moves_log.store_line("%d,%d,%d,%s,%s,%s,%s,%d,%d,%.1f,%s" % [int(m["bar"]), int(m["fromTick"]), world.tick, _driver(),
			_dir_text(dir), _pace_text(pace), align, int(caught), m["roundTripUs"], float(m["brainUs"]), cos_text])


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
			"watch":
				if c["value"] != _watch:
					_watch = c["value"]
					_send_watch()
			"look":
				_look = c["value"]
				if _watch or cfg["record-brain"]:
					_send_watch()
			"seek":
				_seek(c["value"])
			"follow":
				_follow(c["value"])
			"hold":
				_held = c["value"]
			"pace":
				_held_pace = c["value"]
			"change":
				if _tape_end == 0:      # (what happened in a replay has happened)
					world.order(c["value"])
			"stop":
				_finish_asked = true
	_publish()


## A person takes the cat, or hands it back (D11). Watching: the brain goes on but doesn't learn. Paused: it hears nothing.
func _take(person: bool) -> void:
	if cfg["controller"] in ["keys", "tape"] or person == _person:
		return
	_person = person
	_ghost_dir = -1
	if _status == "running":
		_log_move({}, 0, NAN, false, NAN)      # a row without a move: who has the cat from here on (for the replay)
	if cfg["controller"] != "brain":
		return
	if cfg["takeover"] == "watching":
		_send({"t": "learning", "v": SCHEMA_VERSION, "on": not person})
	if person and _steering():
		_arrived.clear()      # the brain's own last moves: the body is no longer its to move
	if not person:
		_arrived.clear()      # moves decided for a body someone else had
		_answer()


# ---------------------------------------------------------------- the brain

func _start_brain() -> bool:
	_port = cfg["port"]
	if cfg["launch-brain"]:
		if FileAccess.file_exists(_brain_log()):
			DirAccess.remove_absolute(_brain_log())      # an earlier run's would tell an earlier port
		var args: Array[String] = ["q/programs/cat_mouse.q", "--external-world", "--port", str(_port),
			"--seed", str(cfg["seed"]), "--output-dir", out_dir, "--time-stretch", str(stretch), "--eyes", str(cfg["eyes"]), "--receptors", str(cfg["eye-receptors"]), "--whiskers", str(cfg["whiskers"])]
		for key: String in Settings.BRAIN_SIZES:
			if cfg[key] > 0:
				args.append_array(["--" + key, str(cfg[key])])
		args.append_array(["--pull-baseline", cfg["pull-baseline"]])
		if cfg["feeling"] == "off":
			args.append_array(["--feeling", "off"])
		else:
			for key: String in Settings.FEELING_SIZES:
				if cfg[key] > 0:
					args.append_array(["--" + key, str(cfg[key])])
		if cfg["weights"] != "":
			args.append_array(["--load-weights", cfg["weights"]])
		args.append_array(Array(str(cfg["brain-flags"]).split(" ", false)))
		_pid = OS.create_process("bash", _q_command(args, _brain_log()))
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
		if _port == 0:
			_port = _brain_port()      # the brain takes a free one, and says which
			if _port == 0:
				OS.delay_msec(5)
				continue
		if _ws == null or _ws.get_ready_state() == WebSocketPeer.STATE_CLOSED:
			_ws = WebSocketPeer.new()
			_ws.inbound_buffer_size = INBOX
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
			if _watch or cfg["record-brain"]:
				_send_watch()
		"state", "routes":
			_heard(m)
			_record(m, text)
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


## What the brain says about itself, for the screen.
func _heard(m: Dictionary) -> void:
	if m["t"] == "routes":
		_routes = m
		return
	_states.append(m)
	while _states.size() > STATES_KEPT:
		_states.pop_front()


func _record(m: Dictionary, text: String) -> void:
	if not cfg["record-brain"] or (m["t"] == "state" and int(m["bar"]) % int(cfg["record-every"]) != 0):
		return
	if not _span.is_empty() and (world.tick < _span[0] * cfg["tick-rate"] or world.tick > _span[1] * cfg["tick-rate"]):
		return
	if _frames == null:
		_frames = FileAccess.open(out_dir.path_join(FRAMES), FileAccess.WRITE)
		_frames.store_line(JSON.stringify({"t": "frames", "v": SCHEMA_VERSION, "brain": _brain_info}))
	_frames.store_line("%d %s" % [world.tick, text])


## Send the newest senses if the brain has asked for them and hasn't had this tick's yet.
func _answer() -> void:
	if not _wanted or _ws == null or world.tick <= _sent_tick or (_person and cfg["takeover"] == "paused"):
		return
	_wanted = false
	_awaiting = true
	_sent_tick = world.tick
	_sent_us[world.tick] = Time.get_ticks_usec()
	var s := world.senses()
	s["steer"] = _held if _person and _steering() else -1
	s["pace"] = _held_pace
	if _steering():
		var learns := not _person or _held >= 0 or _teacher != null      # while a person has the cat but presses nothing, the brain only watches
		if learns != _learning:
			_learning = learns
			_send({"t": "learning", "v": SCHEMA_VERSION, "on": learns})
	_send(s)


## Ask the brain for its inner state after every move, for what it has learned now and then, and for one cell's synapses.
func _send_watch() -> void:
	_send({"t": "watch", "v": SCHEMA_VERSION, "on": _watch or cfg["record-brain"], "every": maxi(1, roundi(cfg["brain-routes-s"] * cfg["tick-rate"]))})
	if _watch or cfg["record-brain"]:
		_send({"t": "look", "v": SCHEMA_VERSION, "part": _look[0], "cell": _look[1]})


func _send(d: Dictionary) -> void:
	if _ws != null and _ws.get_ready_state() == WebSocketPeer.STATE_OPEN:
		_ws.send_text(JSON.stringify(d, "", false, true))      # full precision: floats arrive exact


func _brain_log() -> String:
	return out_dir.path_join("brain.log")


## The port the brain says it listens on; 0 while it hasn't said.
func _brain_port() -> int:
	if FileAccess.file_exists(_brain_log()):
		for l in FileAccess.get_file_as_string(_brain_log()).split("\n").slice(0, -1):      # only finished lines
			if l.begins_with(BRAIN_LISTENS):
				return l.trim_prefix(BRAIN_LISTENS).to_int()
	return 0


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
				var last: Variant = JSON.parse_string(_ws.get_packet().get_string_from_utf8())
				if last is Dictionary and last.get("t", "") == "routes":
					_routes = last      # what it knows in the end
					_record(last, JSON.stringify(last, "", false))
				_brain_left = _brain_left or (last is Dictionary and last.get("t", "") == "stop")
			if _brain_left and _ws.get_ready_state() == WebSocketPeer.STATE_OPEN:
				_ws.close()      # stop is the last thing it says, so nothing is left to read; it waits for us to hang up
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
	if _tick_open and _ticks_log != null:
		_log_tick(0)
	if _brain_alive():
		OS.kill(_pid)
	if _ws != null:
		_ws.close()
	_status = status
	_why = why
	for f: FileAccess in [_ticks_log, _moves_log, _frames]:
		if f != null:
			f.close()
	if _ticks_log == null:      # nothing was written: a replay that is only watched, or a run that never began
		_publish()
		return
	_write_summary()
	if status == "over" and _tape_from != "":
		# a replay has no brain: its half of the logs is the recorded one
		for f: String in ["brain_log.csv", "brain_summary.csv"]:
			if FileAccess.file_exists(_tape_from.path_join(f)):
				DirAccess.copy_absolute(_tape_from.path_join(f), out_dir.path_join(f))
	if status == "over" and cfg["logs"] and world.tick > 0:
		if _run_q(["q/programs/godot/logs.q", out_dir], out_dir.path_join("logs.log")) != 0:
			_status = "failed"
			_why = "the run is saved, but its logs could not be put in the analysis programs' formats: see " + out_dir.path_join("logs.log")
			_write_summary()
	_publish()


## Run a q program to its end; its exit code. (OS.execute would pass the arguments through a second shell, which spoils them.)
func _run_q(args: Array[String], log: String) -> int:
	var pid := OS.create_process("bash", _q_command(args, log))
	if pid <= 0:
		return -1
	while OS.is_process_running(pid):
		OS.delay_msec(5)
	return OS.get_process_exit_code(pid)


## Arguments for bash to run q in the repo root, with no console input and its output in `log`; q may be installed outside
## the PATH a desktop launcher knows. exec, so the process id is q's own.
func _q_command(args: Array[String], log: String) -> Array[String]:
	var script := 'cd "$1" && log="$2" && q="$3" && shift 3 && { command -v "$q" > /dev/null || q="$HOME/.kx/bin/$q"; } && exec "$q" "$@" < /dev/null > "$log" 2>&1'
	var argv: Array[String] = ["-c", script, "q", repo_root(), log, str(cfg["brain-command"])]
	argv.append_array(args)
	return argv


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
		"changes": _changes, "stretch": stretch, "ticks": world.tick, "worldSeconds": world.tick / cfg["tick-rate"], "moves": _moves_total, "catches": world.catches, "bites": world.bites, "died": world.dead(),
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


## How the brain keeps up with the world, over the last window (plan §4.1): ticks a move takes, and the share of the
## world's senses it never saw.
func _thinking() -> Dictionary:
	while not _used.is_empty() and _used[0].x <= world.tick - _rate_window:
		_used.pop_front()
	var ticks := mini(world.tick - int(_tick_open), _rate_window)
	if _used.is_empty() or ticks <= 0:
		return {"ticksPerMove": NAN, "unseen": NAN}
	var seen := {}
	for u in _used:
		seen[u.y] = true
	return {"ticksPerMove": float(ticks) / _used.size(), "unseen": maxf(0.0, 1.0 - float(seen.size()) / ticks)}


## An animal for the screen: where it is, and what it did this tick.
func _animal(a: World.Animal) -> Array:
	return [Vector2(a.x, a.y), Vector2(a.dx, a.dy)]


func _publish() -> void:
	if _quiet:
		return
	while not _catch_ticks.is_empty() and _catch_ticks[0] <= world.tick - _rate_window:
		_catch_ticks.pop_front()
	var now := Time.get_ticks_usec()
	if _stats.is_empty() or now - _stats_us > STATS_EVERY_US or _status != "running":
		_stats_us = now
		_stats = {"align": _mean(_align), "idle": _idle.count(true) / float(maxi(_idle.size(), 1)),
			"reaction": _mean(_reaction), "brainMs": _median(_brain_ms)}
		_stats.merge(_thinking())
	var v := {
		"status": _status, "why": _why, "seed": cfg["seed"], "field": world.field, "slices": world.slices,
		"tick": world.tick, "tickUs": _tick_us, "periodUs": _period_us(), "paused": _paused, "speed": _speed,
		"cat": Vector2(world.cat_x, world.cat_y), "catDelta": _cat_delta,
		"mouse": Vector2(world.mouse_x, world.mouse_y), "mouseDelta": Vector2(world.mice[world.target].dx, world.mice[world.target].dy),
		"trailCat": _trail_cat.duplicate(), "trailMice": _trail_mice.duplicate(true), "target": world.target,
		"vision": world.vision, "visible": world.visible, "sinceSeenS": world.since_seen / float(cfg["tick-rate"]), "seenAt": world.seen_at,
		"walls": world.walls.rects, "eyesAt": world.eyes_at.duplicate(), "seen": world.seen.duplicate(true), "wallColours": world.wall_colours, "sizes": [world.cat_size, world.mouse_size, world.dog_size], "whisker": world.whisker, "touch": world.touch, "blockedDir": world.blocked_dir,
		"others": range(world.mice.size()).filter(func(i: int) -> bool: return i != world.target).map(func(i: int) -> Array: return _animal(world.mice[i])),
		"dog": _animal(world.dog) if world.dog != null else [], "dogMood": world.dog_mood, "dogs": world.dogs.map(func(d: World.Animal) -> Array: return _animal(d) + [d.mood]), "dogVision": world.dog_vision, "bites": world.bites, "bitesToDie": cfg["bites-to-die"], "bite": _bite,
		"world": cfg["world"], "relearn": world.relearn if cfg["relearn"] != "" else "", "goal": world.goal, "condition": world.condition, "soon": world.soon(),
		"satiety": world.satiety, "catches": world.catches, "catch": _catch,
		"dir": _last_dir, "going": _steps.reduce(func(a: Vector2, b: Vector2) -> Vector2: return a + b, Vector2.ZERO), "ghost": _ghost_dir,
		"heldPace": _held_pace, "led": _led, "unled": _unled, "person": _person, "controller": cfg["controller"], "takeover": cfg["takeover"], "lockstep": cfg["lockstep"],
		"rate": _catch_ticks.size(), "rateS": RATE_WINDOW_S, "alignS": ALIGN_WINDOW_S,
		"states": _states.duplicate(), "routes": _routes, "routesPast": _routes_past, "seeks": _seeks,
		"replay": {} if _tape_end == 0 else {"from": _tape_from, "end": _tape_end, "over": _tape_over, "events": _events, "hides": _hides, "brain": _frames != null}, "driver": _driver(), "saved": _ticks_log != null, "history": _history.duplicate(), "tickRate": cfg["tick-rate"], "stretch": stretch,
		"brain": _brain_info, "outDir": out_dir,
	}
	v.merge(_stats)
	_mutex.lock()
	_view = v
	_mutex.unlock()
