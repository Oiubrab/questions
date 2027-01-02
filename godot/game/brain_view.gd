extends Control
## The brain at work, beside the game (viewer plan G4.3, G4.4): each brain as a grid of cells with its input vector on top
## and its output vector below, live. The menu shows them all, wired together, or one of them large.
##
## A bar holds only a few units of energy, and at full speed it is over in a fiftieth of a second. So there are two ways
## to watch. Live: a cell's colour is how often it has been lit lately, the lines are the routes the energy took, and
## white sparks are the units themselves. Slow motion: one bar at a time, each unit gliding from cell to cell step by
## step, while the game runs on.
##
## What the cells show is a choice (R): what they do now, what they have learned (how settled each cell is on a route, and
## which), or what learning has changed lately. Clicking a cell shows its 64 synapses.
##
## Everything drawn comes from the brain's `state` messages (q/modules/brain/watch.q), copied after every step
## (of a large brain: after a few of the steps, of some of the bars).

signal look(part: int, cell: int)      # the cell the person wants to look into (part -1: none)

const SMALLEST := Vector2(480, 500)  # below this the brains, the lessons and the charts do not fit, and nothing is drawn
const Hud := preload("res://game/hud.gd")

const GLOW_S := 1.5            # seconds of world time a cell's colour remembers
const SPARK_S := 0.12          # how fast a spark fades, in real seconds
const SLOW_STEP_S := 0.22      # one step in slow motion
const NAME_WIDE := 104.0      # pixels a brain's name takes: a brain drawn beside others gets at least so many
const INNER := ["central", "direction", "speed"]      # the brains no sense has to itself
const MANY_CELLS := 1000       # a brain with more cells than this is painted as one image, without its routes
const LESSON_S := 0.6          # how long a lesson stays lit
const HISTORY_S := 120.0       # world seconds in the charts
const MAPS := {"activity": "what it does now", "learned": "what it has learned", "changed": "what learning changed"}
const UP := Hud.CAT               # a weight that rose, and one that fell
const DOWN := Hud.SIGHT
const LEAST_CHANGE := 0.05     # a change in the mean log-weight below this is drawn faint, however small the others are
const SHOWN_SHARE := 0.15      # a learned route with a smaller share of its cell's energy isn't drawn (1/8: no preference)
const CONES: Array[Color] = [Color(0.95, 0.35, 0.3), Color(0.35, 0.85, 0.4), Color(0.4, 0.55, 1.0)]     # red, green, blue
const SLICES: Array[String] = ["E–SE", "SE–S", "S–SW", "SW–W", "W–NW", "NW–N", "N–NE", "NE–E"]   # what each eye sees
const WAYS: Array[String] = ["E", "SE", "S", "SW", "W", "NW", "N", "NE"]
const OUT8: Array[String] = ["up-left", "up", "up-right", "left", "right", "down-left", "down", "down-right"]   # the brain's 8 routes
const BIAS: Array[float] = [0.5, 0.5, 0.5, 1.0, 1.0, 1.5, 1.8, 1.5]   # .dirs.vBias: energy falls more easily than it rises
const DR: Array[int] = [-1, -1, -1, 0, 0, 1, 1, 1]
const DC: Array[int] = [-1, 0, 1, -1, 1, -1, 0, 1]

var v := {}
var show_which := "all"
var slow := false
var map := "activity"                 # what the cells show
var change_s := 30.0                  # what "changed" compares: now, and this many seconds of the world ago
var map_button: Button
var open_cell := ""                    # a cell to look into from the start: brain:row:column
var chosen := [-1, 0]                 # the cell looked into: [part, cell]; part 0 the primary brain, 1 the reward brain
var _learned: Array[Dictionary] = []  # the `routes` messages of the last change_s seconds, oldest first
var font: Font = ThemeDB.fallback_font
var menu: OptionButton
var slow_button: Button

var mods: Array[Dictionary] = []      # the brains, built from what the brain said about itself
var _built_for := {}
var _last_bar := -1
var _seeks := 0                       # jumps in a replay so far
var _latest := {}
var _shown := {}                      # slow motion: the bar being played, and how far
var _at := 0.0
var _lessons := {}                    # kind -> [count, seconds since]
var _cells: Array[Dictionary] = []    # what the mouse can point at: {rect, mod, cell}
var _most := LEAST_CHANGE             # the largest change on the map, and the route maps it was found in
var _most_at := [-1]


func _ready() -> void:
	clip_contents = true
	menu = OptionButton.new()
	menu.focus_mode = Control.FOCUS_NONE
	menu.item_selected.connect(func(i: int) -> void: show_which = menu.get_item_metadata(i))
	add_child(menu)
	slow_button = Button.new()
	slow_button.focus_mode = Control.FOCUS_NONE
	slow_button.pressed.connect(toggle_slow)
	add_child(slow_button)
	map_button = Button.new()
	map_button.focus_mode = Control.FOCUS_NONE
	map_button.pressed.connect(next_map)
	add_child(map_button)


func next_map() -> void:
	map = MAPS.keys()[(MAPS.keys().find(map) + 1) % MAPS.size()]


## The bar on screen: the newest, or the one slow motion is playing.
func _bar() -> Dictionary:
	return _shown if slow and not _shown.is_empty() else _latest


func toggle_slow() -> void:
	slow = not slow
	_shown = {}


func _process(delta: float) -> void:
	if not visible or v.is_empty():
		return
	_build(v["brain"])
	if v["seeks"] != _seeks:
		# somewhere else in the run: forget what was showing, and warm up on the moves before this place
		_seeks = v["seeks"]
		var info := _built_for
		var kept := chosen
		_built_for = {}
		_build(info)
		chosen = kept
		_learn(v["routesPast"])
	for s: Dictionary in v["states"]:
		if int(s["bar"]) > _last_bar:
			var gone := int(s["bar"]) - _last_bar if _last_bar >= 0 else 1      # a large brain shows only some of its bars
			_last_bar = int(s["bar"])
			_absorb(s, gone)
	_learn(v["routes"])
	for m in mods:
		for i in m["spark"].size():
			m["spark"][i] *= exp(-delta / SPARK_S)
	for k: String in _lessons:
		_lessons[k][1] += delta
	if slow and not _latest.is_empty():
		_at += delta / SLOW_STEP_S
		if _shown.is_empty() or _at >= _shown["energy"].size() + 1.0:
			_shown = _latest
			_at = 0.0
			for m in mods:
				m["in_now"] = _entered(m, _shown)
				m["out_now"] = _sum(_shown[m["left"]], m["out_len"], m["out_from"])
	queue_redraw()


# ---------------------------------------------------------------- the brains and their glow

func _build(info: Dictionary) -> void:
	if info == _built_for or not info.has("grid"):
		return
	_built_for = info
	_last_bar = -1
	_latest = {}
	_shown = {}
	_lessons = {}
	_learned.clear()
	_choose(-1, 0)
	mods.clear()
	var g: Dictionary = info["grid"]
	var cols := int(info["cols"])
	var narrow := int(info.get("senseCols", cols))      # the senses' own width; a recording from before 2026-12-26 has one width
	var central := int(info["centralRows"])
	if not g.get("senses", []).is_empty():
		_build_eyes(g, central, int(info["centralCols"]))
	elif info["architecture"] == "modular":
		var n := int(info["senseRows"])
		_add("sight", "SIGHT BRAIN", Hud.SIGHT, n, narrow, 0, "energy", "sightLeft", g)
		_add("touch", "TOUCH BRAIN", Hud.TOUCH, n, narrow, n, "energy", "touchLeft", g)
		_add("central", "CENTRAL BRAIN", Hud.CENTRAL, central, cols, 2 * n, "energy", "centralLeft", g)
		# each sense enters by cells of its own, and each direction has as many outputs side by side
		var c: Dictionary = mods.back()
		if g.has("sightCols"):
			c["in_at"] = PackedInt32Array(Array(g["sightCols"]) + Array(g["touchCols"]))
			c["per"] = int(g["moveLen"]) / int(g["outLen"])
			for k in ["in", "in_now"]:
				var a := PackedFloat32Array()
				a.resize(c["in_at"].size())
				c[k] = a
			c["in_len"] = c["in_at"].size()
	else:
		_add("central", "THE BRAIN", Hud.CENTRAL, central, cols, 0, "energy", "centralLeft", g)
	_add("reward", "REWARD BRAIN", Hud.REWARD, int(g["rewardRows"]), int(g["rewardCols"]), 0, "reward", "rewardLeft", g)
	for each in mods:
		each["stride"] = int(g["rewardCols"]) if each["src"] == "reward" else cols      # the width of the grid it is sent in
		each["sent"] = PackedInt32Array(range(each["rows"] * each["cols"]).map(func(i: int) -> int: return _sent(each, i)))
	menu.clear()
	menu.add_item("All brains together")
	menu.set_item_metadata(0, "all")
	for m in mods:
		menu.add_item(str(m["title"]).capitalize())
		menu.set_item_metadata(menu.item_count - 1, m["key"])
	pick(show_which)
	var p := open_cell.split(":")
	for m in mods:
		if p.size() == 3 and p[0] == m["key"]:
			_choose(int(m["src"] == "reward"), (m["r0"] + clampi(p[1].to_int(), 1, m["rows"]) - 1) * m["stride"] + clampi(p[2].to_int(), 1, m["cols"]) - 1)


## With whole eyes: a sight brain for each, then touch, then the brain they all enter, each output by a cell of its own.
func _build_eyes(g: Dictionary, central_rows: int, central_cols: int) -> void:
	var senses: Array = g["senses"]
	var eyes := senses.size() - 1
	var entries := []
	var whose := []
	for k in senses.size():
		var b: Dictionary = senses[k]
		var touch := k == eyes
		var at := {"inLen": b["inLen"], "outLen": b["entry"].size(), "inOff": b.get("inOff", g["inOff"]), "outOff": 0}      # (inOff: recordings from before 2026-12-27)
		_add("touch" if touch else ("left" if k == 0 else "right") if eyes == 2 else "eye", "TOUCH BRAIN" if touch else "LEFT EYE'S BRAIN" if eyes == 2 and k == 0 else "RIGHT EYE'S BRAIN" if eyes == 2 else "SIGHT BRAIN",
			Hud.TOUCH if touch else Hud.SIGHT, int(b["rows"]), int(b["cols"]), int(b["top"]), "energy", "touchLeft" if touch else "sightLeft", at)
		var m := _own_columns()
		if b.has("ins"):
			m["in_at"] = PackedInt32Array(b["ins"])
		m["eye"] = not touch
		m["in_from"] = 0 if touch else k * int(b["inLen"])           # both eyes' cells travel in one list, and so do their outputs
		m["out_from"] = 0 if touch else k * int(b["entry"].size())
		for i in b["outs"].size():
			m["slot"][int(b["outs"][i])] = i                             # beyond the ones that enter the central brain: let go
			if i < m["out_len"]:
				m["out_at"][i] = float(b["outs"][i])
		entries += b["entry"]
		for i in b["entry"].size():
			whose.append(m["col"])
	_add("central", "CENTRAL BRAIN", Hud.CENTRAL, central_rows, central_cols, int(senses[eyes]["top"]) + int(senses[eyes]["rows"]), "energy", "centralLeft", g)
	var c := _own_columns()
	c["in_at"] = PackedInt32Array(entries)
	c["in_len"] = entries.size()
	c["whose"] = whose
	c["touch_len"] = senses[eyes]["entry"].size()
	for k in ["in", "in_now"]:
		c[k] = PackedFloat32Array()
		c[k].resize(entries.size())
	var per := int(g["moveLen"]) / int(g["outLen"])
	var outs: Array = g.get("centralOuts", range(c["out_off"], c["out_off"] + int(g["moveLen"])))      # (recordings from before 2026-12-27)
	_ways_below(c, outs, g.get("centralOutWays", range(outs.size()).map(func(i: int) -> int: return i / per)))
	if not g.has("speedRows"):
		return
	var pace_len := int(g.get("paceLen", g["moveLen"]))
	# the direction brain: what left the central brain by the cells for the way; its outputs move the cat
	if int(g.get("directionRows", 0)) > 0:
		var way_len: int = g["directionEntry"].size()
		# every way it can pull is drawn by itself (recordings from before 2026-12-28 sent the 8 directions)
		var ways := int(g.get("moveDirs", g["outLen"]))
		_add("direction", "DIRECTION BRAIN: %d DIRECTIONS" % ways, Hud.CENTRAL, int(g["directionRows"]), int(g["directionCols"]), int(g["directionTop"]), "energy", "directionLeft",
			{"inLen": way_len, "outLen": ways, "inOff": 0, "outOff": 0})
		var d := _own_columns()
		d["in_at"] = PackedInt32Array(g["directionEntry"])
		d["whose"] = range(way_len).map(func(_i: int) -> Color: return Hud.CENTRAL)
		d["from_central"] = way_len
		var share := int(g["moveLen"]) / ways
		_ways_below(d, g["directionOuts"], range(int(g["moveLen"])).map(func(i: int) -> int: return i / share))
	# the speed brain: what left the central brain by the cells for the pace, then the whiskers and the stomach. Every column is an output,
	# and going along them the paces run from slow to fast over and over
	var levels: int = g.get("rewardIns", range(int(g["rewardCols"]))).size()
	var into := pace_len + int(g["inLen"]) + levels
	_add("speed", "SPEED BRAIN", Hud.CAT, int(g["speedRows"]), int(g["speedCols"]), int(g["speedTop"]), "energy", "speedLeft",
		{"inLen": into, "outLen": g.get("speedOuts", range(int(g["speedCols"]))).size(), "inOff": int(g["speedEntry"][0]), "outOff": 0})
	var s: Dictionary = mods.back()
	if s["out_len"] < s["cols"]:
		_own_columns()
		for i in s["out_len"]:
			s["slot"][int(g["speedOuts"][i])] = i
			s["out_at"][i] = float(g["speedOuts"][i])
	s["paces"] = g["paces"]
	s["from_central"] = pace_len
	s["whose"] = []
	for i in into:
		s["whose"].append(Hud.CENTRAL if i < pace_len else Hud.TOUCH if i < pace_len + int(g["inLen"]) else Hud.REWARD)


## Which direction the outputs of brain m (cols: their columns; ways: the direction of each) belong to. A direction's outputs are drawn as one.
func _ways_below(m: Dictionary, cols: Array, ways: Array) -> void:
	var n := PackedInt32Array()
	n.resize(m["out_len"])
	for i in cols.size():
		m["slot"][int(cols[i])] = int(ways[i])
		m["out_at"][int(ways[i])] += float(cols[i])
		n[int(ways[i])] += 1
	for i in m["out_len"]:
		m["out_at"][i] /= maxi(n[i], 1)
	m["per"] = cols.size() / int(m["out_len"])


## The brain added last, ready to be told which of its columns have an output below them.
func _own_columns() -> Dictionary:
	var m: Dictionary = mods.back()
	m["slot"].resize(m["cols"])
	m["slot"].fill(-1)
	m["out_at"].resize(m["out_len"])
	return m


func pick(which: String) -> void:
	show_which = "all"
	for i in menu.item_count:
		if menu.get_item_metadata(i) == which:
			show_which = which
			menu.select(i)


func _add(key: String, title: String, col: Color, rows: int, cols: int, r0: int, src: String, left: String, g: Dictionary) -> void:
	var whole := src == "reward"          # the reward brain's vectors span its whole width, unless it says otherwise
	var ins: Array = g.get("rewardIns", range(cols)) if whole else []
	var outs: Array = g.get("rewardOuts", range(cols)) if whole else []
	var n_in := ins.size() if whole else int(g["inLen"])
	var n_out := outs.size() if whole else int(g["outLen"])
	var m := {"key": key, "title": title, "col": col, "rows": rows, "cols": cols, "r0": r0, "src": src, "left": left,
		"in_off": int(ins[0]) if whole else int(g["inOff"]), "in_len": n_in, "out_off": int(outs[0]) if whole else int(g["outOff"]), "out_len": n_out, "per": 1,
		"in_from": 0, "out_from": 0, "eye": false, "many": rows * cols > MANY_CELLS}
	m["in_at"] = PackedInt32Array(range(m["in_off"], m["in_off"] + n_in))      # the column each input enters at
	m["slot"] = []                                                             # for each column, the output below it (empty: they lie side by side)
	m["out_at"] = PackedFloat32Array()                                         # ... and the column each output is drawn below
	for k: Array in [["heat", rows * cols], ["spark", rows * cols], ["edge", 0 if m["many"] else rows * cols * 8], ["in", n_in], ["out", n_out], ["in_now", n_in], ["out_now", n_out]]:
		var a := PackedFloat32Array()
		a.resize(k[1])
		m[k[0]] = a
	mods.append(m)


## Where cell i of a brain is in what the brain sends: the brains stand one below the other in one grid as wide as the widest.
func _sent(m: Dictionary, i: int) -> int:
	return (m["r0"] + i / int(m["cols"])) * m["stride"] + i % int(m["cols"])


## Keep the newest route map, and those it is compared with.
func _learn(r: Dictionary) -> void:
	if r.is_empty() or (not _learned.is_empty() and is_same(_learned.back(), r)):
		return
	if not _learned.is_empty() and _learned.back()["bar"] == r["bar"]:
		_learned.pop_back()          # the same moment again: it answers a click
	_learned.append(r)
	while _learned.size() > 2 and r["bar"] - _learned[1]["bar"] >= change_s * v["tickRate"]:
		_learned.pop_front()


## Whether a route leads anywhere: to another cell, or out of the bottom row into an output slot.
func _leads(m: Dictionary, i: int, d: int) -> bool:
	var tr: int = i / int(m["cols"]) + DR[d]
	var tc: int = i % int(m["cols"]) + DC[d]
	if tr == m["rows"] and not m["slot"].is_empty():
		return tc >= 0 and tc < m["cols"] and m["slot"][tc] >= 0
	if tr == m["rows"]:
		return tc >= m["out_off"] and tc < m["out_off"] + m["out_len"] * m["per"]
	return tr >= 0 and tc >= 0 and tc < m["cols"]


## The share of cell i's energy that would leave by each of the 8 routes, of those that lead anywhere.
func learned_shares(m: Dictionary, i: int) -> PackedFloat32Array:
	var out := PackedFloat32Array()
	if not _learned.is_empty():
		var all: Array = _learned.back()["rewardShare" if m["src"] == "reward" else "share"]
		for d in 8:
			out.append(all[_sent(m, i) * 8 + d] if _leads(m, i, d) else 0.0)
		var sum := 0.0
		for x in out:
			sum += x
		for d in 8:
			out[d] /= maxf(sum, 1e-9)
	return out


## How far cell i's mean log-weight has moved over the last change_s seconds, beyond the typical cell of its brain: relaxation
## lowers every weight, all the time, and would hide what the rewards do.
func learned_change(m: Dictionary, i: int) -> float:
	if _learned.is_empty():
		return 0.0
	if m.get("typical_at") != _learned.back()["bar"] or m.get("typical_from") != _learned[0]["bar"]:
		var all := range(m["rows"] * m["cols"]).map(func(j: int) -> float: return _moved(m, j))
		all.sort()
		m["typical"] = all[all.size() / 2]
		m["typical_at"] = _learned.back()["bar"]
		m["typical_from"] = _learned[0]["bar"]
	return _moved(m, i) - m["typical"]


func _moved(m: Dictionary, i: int) -> float:
	var key := "rewardLevel" if m["src"] == "reward" else "level"
	var j := _sent(m, i)
	return (_learned.back()[key][j] - _learned[0][key][j]) * 1e-3


func _choose(part: int, cell: int) -> void:
	if [part, cell] == chosen:
		return
	chosen = [part, cell]
	look.emit(part, cell)


## One bar into the glow: every value moves towards what this bar did, forgetting over GLOW_S. bars: since the last one shown.
func _absorb(s: Dictionary, bars := 1) -> void:
	_latest = s
	if int(s["lost"].back()) > 0:
		_lessons["lost"] = [int(s["lost"].back()), 0.0]
	var a := 1.0 - exp(-bars / (GLOW_S * float(v["tickRate"])))
	for m in mods:
		var n: int = m["rows"] * m["cols"]
		var at: PackedInt32Array = m["sent"]
		var units := PackedFloat32Array()
		units.resize(n)
		var steps: Array = s[m["src"]]
		for step: String in steps:
			var b := step.to_ascii_buffer()
			for i in n:
				units[i] += b[at[i]] - 48
		var used := PackedFloat32Array()
		used.resize(m["edge"].size())
		for idx: float in s["rewardUsed" if m["src"] == "reward" else "used"] if not m["many"] else []:
			var row: int = int(idx) / 64 / int(m["stride"]) - m["r0"]
			var cell: int = row * m["cols"] + int(idx) / 64 % int(m["stride"])
			if row >= 0 and row < m["rows"]:
				used[cell * 8 + int(idx) % 8] = 1.0
		for i in n:
			m["heat"][i] += (units[i] / steps.size() - m["heat"][i]) * a
			m["spark"][i] = maxf(m["spark"][i], minf(units[i], 1.0))
		for i in used.size():
			m["edge"][i] += (used[i] - m["edge"][i]) * a
		var came := _entered(m, s)
		var went := _sum(s[m["left"]], m["out_len"], m["out_from"])
		for i in m["in_len"]:
			m["in"][i] += (minf(came[i], 1.0) - m["in"][i]) * a
		for i in m["out_len"]:
			m["out"][i] += (minf(went[i], 1.0) - m["out"][i]) * a
		if not slow:
			m["in_now"] = came
			m["out_now"] = went
	for l: Array in s["lessons"]:
		_lessons[l[0]] = [int(l[1]), 0.0]


## What entered a brain in this bar, by column.
func _entered(m: Dictionary, s: Dictionary) -> PackedFloat32Array:
	if m["eye"]:
		return PackedFloat32Array(s["sight"].slice(m["in_from"], m["in_from"] + m["in_len"]))
	if m["key"] == "speed":
		var left := _sum(s["speedInto"], m["in_len"] - s["touch"].size() - s["satiety"].size())
		return left + PackedFloat32Array(s["touch"]) + PackedFloat32Array(s["satiety"])
	if m["key"] == "direction":
		return _sum(s["directionInto"], m["in_len"])
	if m.has("whose"):
		return _sum(s["sightLeft"], m["in_len"] - m["touch_len"]) + _sum(s["touchLeft"], m["touch_len"])      # the eyes' entry cells, then touch's
	match m["key"]:
		"sight", "touch":
			return PackedFloat32Array(s[m["key"]])
		"reward":
			return PackedFloat32Array(s["satiety"])
	if mods.size() == 2:
		return PackedFloat32Array(s["sight"])       # the single brain sees for itself
	var a := _sum(s["sightLeft"], m["out_len"])
	var b := _sum(s["touchLeft"], m["out_len"])
	if m["in_len"] == a.size() + b.size():
		return a + b                                # sight's entry cells, then touch's
	for i in a.size():
		a[i] += b[i]                                # before 2026-12-26 they shared theirs
	return a


func _sum(steps: Array, n: int, from := 0) -> PackedFloat32Array:
	var out := PackedFloat32Array()
	out.resize(n)
	for step: String in steps:
		for i in mini(n, step.length() - from):
			out[i] += step.unicode_at(from + i) - 48
	return out


# ---------------------------------------------------------------- drawing

func _draw() -> void:
	if size.x < SMALLEST.x or size.y < SMALLEST.y:
		return
	draw_rect(Rect2(Vector2.ZERO, size), Hud.PANEL)
	draw_rect(Rect2(Vector2.ZERO, size), Hud.EDGE, false, 1.0)
	menu.position = Vector2(16, 12)
	slow_button.text = "Slow motion: on  (M)" if slow else "Slow motion: off  (M)"
	slow_button.position = Vector2(menu.position.x + maxf(menu.size.x, 190.0) + 12, 12)
	map_button.text = "Cells: %s  (R)" % MAPS[map]
	map_button.position = Vector2(slow_button.position.x + slow_button.size.x + 12, 12)
	map_button.visible = not mods.is_empty()
	_cells.clear()
	menu.visible = not mods.is_empty()
	slow_button.visible = menu.visible
	if mods.is_empty() or _latest.is_empty():
		var why := "Waiting for the brain …"
		if v.is_empty() or not v["controller"] in ["brain", "tape"]:
			why = "There is no brain in this run."
		elif v["controller"] == "tape" and not v["replay"]["brain"]:
			why = "What the brain did wasn't kept in this run. (To keep it: --record-brain, or the start panel.)"
		_text(why, Vector2(0, size.y / 2), 18, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, size.x)
		if not v.is_empty():
			_draw_history(Rect2(16, size.y - 142, size.x - 32, 134))
		return
	var note := "bar %d, step %d of %d" % [int(_shown["bar"]), _step_no(int(_at)), _step_no(_shown["energy"].size() - 1)] if slow and not _shown.is_empty() else "bar %d, live" % _last_bar
	_text(note, Vector2(size.x - 316, 34), 14, Hud.MUTED, HORIZONTAL_ALIGNMENT_RIGHT, 300)
	if show_which == "all":
		_draw_all()
	else:
		for m in mods:
			if m["key"] == show_which:
				_draw_one(m)
	_draw_legend(size.y - 244)
	_draw_lessons(size.y - 208)
	_draw_history(Rect2(16, size.y - 142, size.x - 32, 134))
	_draw_synapses()
	_tooltip()


## The number of the step picture k was taken after. A recording from before 2026-12-27 has one of every step.
func _step_no(k: int) -> int:
	k = clampi(k, 0, _shown["energy"].size() - 1)
	return int(_shown["at"][k]) + 1 if _shown.has("at") else k + 1


func _draw_one(m: Dictionary) -> void:
	var top := 64.0
	var room := size.y - 244 - top - 24
	var pitch := Vector2(minf((size.x - 60) / m["cols"], 150.0), 0)
	pitch.y = minf((room - 190) / m["rows"], 130.0)
	var tall: float = pitch.y * m["rows"] + 170
	_place(m, Vector2((size.x - pitch.x * m["cols"]) / 2, top + maxf(0, (room - tall) / 2)), pitch, true)
	_grid(m, true)


## All of them: the senses and the reward brain above, the central brain below, joined as they really are.
func _draw_all() -> void:
	var gap := 44.0
	var senses := mods.size() > 2
	var cols := 0
	for m in mods:
		if not m["key"] in INNER:
			cols += m["cols"]
	var p := minf((size.x - 48 - gap * 2) / maxi(cols, 24), 40.0)
	var widths := {}
	if mods.any(func(m: Dictionary) -> bool: return m["eye"]):      # the eyes' brains are wide: they get what the small ones leave
		gap = 16.0
		var eyes := mods.filter(func(m: Dictionary) -> bool: return m["eye"])
		var small := 0.0
		for m in mods:
			if not m["key"] in INNER and not m["eye"]:
				# wide enough for its name, too
				widths[m["key"]] = maxf(9.0, 88.0 / m["cols"]) if m["key"] == "touch" else maxf(13.0, 118.0 / m["cols"])
				small += widths[m["key"]] * m["cols"]
		for m: Dictionary in eyes:
			widths[m["key"]] = (size.x - 32 - gap * (eyes.size() + 1) - small) / (eyes.size() * m["cols"])
	var x := 16.0 if not widths.is_empty() else (size.x - cols * p - gap * 2) / 2 if senses else size.x - cols * p - 24
	var central: Dictionary
	var fed := []                                     # the brains that say which way and how fast, where they are brains of their own
	for m in mods:
		if m["key"] in ["direction", "speed"]:
			fed.append(m)
			continue
		if m["key"] == "central":
			central = m
			continue
		var wide: float = widths.get(m["key"], p)
		_place(m, Vector2(x, 64), Vector2(wide, minf(p, 110.0 / m["rows"]) if widths.is_empty() else 18.0), false)
		x += m["cols"] * wide + gap
	var top: float = mods[0]["out_y"] + 24 + 74 if senses else mods[1]["out_y"] + 24 + 74
	var room := size.y - 244 - top - 148
	var q := Vector2(minf(52.0, (size.x - 48) / central["cols"]), minf(52.0, room / central["rows"]))
	if not fed.is_empty():
		# side by side: together they are wider than the central one, and below it there is no room
		var width := func(m: Dictionary, a_col: float) -> float: return maxf(a_col, NAME_WIDE / m["cols"])      # of one of its columns
		var space: float = size.x - 32 - gap * 2 * fed.size()
		var pitch: float = space / fed.reduce(func(n: int, m: Dictionary) -> int: return n + m["cols"], central["cols"])
		var small := fed.filter(func(m: Dictionary) -> bool: return m["cols"] * pitch < NAME_WIDE)      # too narrow for its name: it gets more, the others share the rest
		pitch = (space - NAME_WIDE * small.size()) / fed.reduce(func(n: int, m: Dictionary) -> int: return n + (0 if small.has(m) else m["cols"]), central["cols"])
		q.x = pitch
		_place(central, Vector2(16, top), q, true)
		var at: float = 16 + gap * 2 + pitch * central["cols"]
		for m: Dictionary in fed:
			var own: float = width.call(m, pitch)
			_place(m, Vector2(at, top + 6), Vector2(own, q.y), false)
			at += gap * 2 + own * m["cols"]
			var each: int = m["from_central"] / central["out_len"]
			for i in central["out_len"]:
				_wire(_out_at(central, i) + Vector2(0, 12), _in_at(m, i * each + each / 2) - Vector2(0, 12), central, i, 0.4)
	# the single brain stands to the left, so the reward brain's wires reach its right side
	else:
		_place(central, Vector2((size.x - q.x * central["cols"]) / (2.0 if senses else 6.0), top), q, true)
	var entry := 0
	for m in mods:
		if central.has("whose") and m["src"] == "energy" and not m["key"] in INNER:
			for i in m["out_len"]:
				_wire(_out_at(m, i) + Vector2(0, 12), _in_at(central, entry) - Vector2(0, 28), m, i)
				entry += 1
		elif m["key"] in ["sight", "touch"]:
			for i in m["out_len"]:
				var k: int = i + (m["out_len"] if m["key"] == "touch" and central["in_len"] > m["out_len"] else 0)
				_wire(_out_at(m, i) + Vector2(0, 12), _in_at(central, k) - Vector2(0, 28), m, i)
		elif m["key"] == "reward" and _built_for["grid"]["rewardEntry"] == "right":
			for i in m["out_len"]:
				var r := int(_built_for["grid"]["rewardInto"][i])
				_wire(_out_at(m, i) + Vector2(0, 12), _cell_at(central, r, central["cols"] - 1) + Vector2(q.x * 0.5, 0), m, i)
	for m in mods:
		_grid(m, m["key"] == "central")


func _place(m: Dictionary, o: Vector2, pitch: Vector2, big: bool) -> void:
	m["title_at"] = o + Vector2(0, 14)
	m["pitch"] = pitch
	m["in_y"] = o.y + (52.0 if big else 46.0)
	m["grid_at"] = Vector2(o.x, m["in_y"] + 22)
	m["out_y"] = m["grid_at"].y + pitch.y * m["rows"] + 22


func _cell_at(m: Dictionary, r: int, c: int) -> Vector2:
	return m["grid_at"] + Vector2(c + 0.5, r + 0.5) * m["pitch"]


func _in_at(m: Dictionary, i: int) -> Vector2:
	return Vector2(m["grid_at"].x + (m["in_at"][i] + 0.5) * m["pitch"].x, m["in_y"])


func _out_at(m: Dictionary, i: int) -> Vector2:
	if not m["slot"].is_empty():
		return Vector2(m["grid_at"].x + (m["out_at"][i] + 0.5) * m["pitch"].x, m["out_y"])
	return Vector2(m["grid_at"].x + (m["out_off"] + (i + 0.5) * m["per"]) * m["pitch"].x, m["out_y"])


## Dark to the brain's own colour to nearly white, for 0 to 1.
static func ramp(col: Color, x: float) -> Color:
	x = clampf(x, 0.0, 1.0)
	return Hud.TILE.lerp(col, x / 0.7) if x < 0.7 else col.lerp(Color.WHITE, (x - 0.7) / 0.3 * 0.75)


func _grid(m: Dictionary, labels: bool) -> void:
	var col: Color = m["col"]
	var pitch: Vector2 = m["pitch"]
	var cell := pitch - (pitch * 0.3).min(Vector2(3, 3))
	draw_rect(Rect2(m["title_at"] + Vector2(0, -11), Vector2(4, 14)), col)
	_text(m["title"], m["title_at"] + Vector2(10, 1), 13, Hud.TEXT)
	# the vectors: what enters on top, what leaves below
	var box := Vector2(maxf(pitch.x - 6, pitch.x * 0.7), 20)
	for i in m["in_len"]:
		var whose: Color = col if m["in_len"] <= m["out_len"] else Hud.SIGHT if i < m["out_len"] else Hud.TOUCH      # which sense enters here
		if m["eye"]:
			whose = CONES[i % CONES.size()]                 # which kind of cone reports here
		elif m.has("whose"):
			whose = m["whose"][i]
		_vector_box(Rect2(_in_at(m, i) - box / 2, box), whose, m["in"][i], m["in_now"][i] > 0)
	if m["eye"]:
		box.x = minf(pitch.x * m["cols"] / m["out_len"] * 0.6, 26.0)      # an eye has more cells than outputs
	for i in m["out_len"]:
		if m["key"] == "direction" and m["out_len"] > WAYS.size():
			# too many, side by side, for a frame each: a bar each, white if it pulled in this move
			var bar := Vector2(maxf(pitch.x * m["per"] - 0.5, 1.0), 20)
			draw_rect(Rect2(_out_at(m, i) - bar / 2, bar), Color.WHITE if m["out_now"][i] > 0 else ramp(col, sqrt(m["out"][i])))
		else:
			_vector_box(Rect2(_out_at(m, i) - box / 2, box), col, m["out"][i], m["out_now"][i] > 0)
	_vector_names(m, labels)
	# the cells
	var top := 1e-4
	for h: float in m["heat"]:
		top = maxf(top, h)
	if m["many"]:
		_paint(m, top)
	for r in 0 if m["many"] else m["rows"]:
		for c in m["cols"]:
			var at := _cell_at(m, r, c)
			var i: int = r * m["cols"] + c
			var rect := Rect2(at - cell / 2, cell)
			draw_rect(rect, _fill(m, i, top))
			if chosen[0] == int(m["src"] == "reward") and chosen[1] == _sent(m, i):
				draw_rect(rect, Color.WHITE, false, 2.5)
			_cells.append({"rect": rect, "mod": m, "cell": i})
	# units from the senses that found their central cell full are lost
	var gone: Array = _lessons.get("lost", [0, INF])
	if m["key"] == "central" and gone[1] < LESSON_S:
		_text("✕ %d lost: no room" % gone[0], m["title_at"] + Vector2(10, 19), 12, Color(Hud.BAD, 1.0 - gone[1] / LESSON_S))
	if m["key"] == "touch" and top < 0.001:
		_text("touches nothing", m["grid_at"] + Vector2(0, pitch.y * m["rows"] / 2 + 5), 13, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, pitch.x * m["cols"])
	if map == "changed":
		return
	# the routes: the thicker, the more often used (or the larger its share of what its cell has learned)
	for r in 0 if m["many"] else m["rows"]:
		for c in m["cols"]:
			var i: int = r * m["cols"] + c
			var shares := learned_shares(m, i) if map == "learned" else PackedFloat32Array()
			for d in 8:
				var w: float = m["edge"][i * 8 + d]
				if map == "learned":
					w = shares[d] if d < shares.size() and shares[d] >= SHOWN_SHARE else 0.0
				if w < 0.01:
					continue
				var to := _target(m, r, c, d)
				if to != Vector2.INF:
					var k := clampf(sqrt(w), 0.0, 1.0)
					draw_line(_cell_at(m, r, c), to, Color(col.lerp(Color.WHITE, 0.55), 0.15 + 0.75 * k), 1.0 + minf(pitch.y, 60.0) * 0.12 * k, true)
	if map != "activity":
		return
	if slow and not _shown.is_empty():
		_thought(m)
	elif not m["many"]:
		for r in m["rows"]:
			for c in m["cols"]:
				var s: float = m["spark"][r * m["cols"] + c]
				if s > 0.05:
					_dot(_cell_at(m, r, c), pitch, s)


## The colour of cell i. top: the most energy any cell of its brain holds.
func _fill(m: Dictionary, i: int, top: float) -> Color:
	if map == "learned" and not _learned.is_empty():
		return ramp(m["col"], (Array(learned_shares(m, i)).max() - 0.125) / 0.875)
	if map == "changed":
		var moved := learned_change(m, i) / _most_change()
		return Hud.TILE.lerp(UP if moved > 0.0 else DOWN, sqrt(absf(moved)))
	return ramp(m["col"], sqrt(m["heat"][i] / top))


## The largest change learning made to any cell of any brain, found once for each route map.
func _most_change() -> float:
	var now := [] if _learned.is_empty() else [_learned.back()["bar"], _learned[0]["bar"], mods.size()]
	if now != _most_at:
		_most_at = now
		_most = LEAST_CHANGE
		for m in mods:
			for i in m["rows"] * m["cols"]:
				_most = maxf(_most, absf(learned_change(m, i)))
	return _most


## A large brain: one image, a point for each cell, made anew only when there is something new to show.
func _paint(m: Dictionary, top: float) -> void:
	var now := [map, _last_bar if map == "activity" or _learned.is_empty() else int(_learned.back()["bar"])]
	if m.get("painted") != now:
		m["painted"] = now
		var picture := Image.create_empty(m["cols"], m["rows"], false, Image.FORMAT_RGB8)
		for i in m["rows"] * m["cols"]:
			picture.set_pixel(i % int(m["cols"]), i / int(m["cols"]), _fill(m, i, top))
		m["image"] = ImageTexture.create_from_image(picture)
	var whole := Rect2(m["grid_at"], m["pitch"] * Vector2(m["cols"], m["rows"]))
	draw_texture_rect(m["image"], whole, false)
	_cells.append({"rect": whole, "mod": m, "cell": -1})
	var at: int = m["sent"].find(chosen[1]) if chosen[0] == 0 else -1
	if at >= 0:
		draw_rect(Rect2(_cell_at(m, at / int(m["cols"]), at % int(m["cols"])) - m["pitch"] / 2, m["pitch"]).grow(1), Color.WHITE, false, 2.0)


## The cell under the mouse, of an entry of _cells: a large brain has one entry for all of its cells.
func _cell_in(c: Dictionary, at: Vector2) -> int:
	if c["cell"] >= 0:
		return c["cell"]
	var m: Dictionary = c["mod"]
	var k := Vector2i(((at - m["grid_at"]) / m["pitch"]).floor()).clamp(Vector2i.ZERO, Vector2i(m["cols"] - 1, m["rows"] - 1))
	return k.y * int(m["cols"]) + k.x


## Where the route in direction d leads: the next cell, the output slot below, or nowhere (INF).
func _target(m: Dictionary, r: int, c: int, d: int) -> Vector2:
	var tr := r + DR[d]
	var tc := c + DC[d]
	if tr == m["rows"] and not m["slot"].is_empty():
		var k: int = m["slot"][tc] if tc >= 0 and tc < m["cols"] else -1
		if k >= m["out_len"]:
			return _cell_at(m, r, tc) + Vector2(0, m["pitch"].y / 2 + 5)      # let go: it leads nowhere
		return _out_at(m, k) - Vector2(0, 10) if k >= 0 else Vector2.INF
	if tr == m["rows"]:
		var slot: int = floori(float(tc - m["out_off"]) / m["per"])
		return _out_at(m, slot) - Vector2(0, 10) if slot >= 0 and slot < m["out_len"] else Vector2.INF
	return _cell_at(m, tr, tc) if tr >= 0 and tc >= 0 and tc < m["cols"] else Vector2.INF


func _dot(at: Vector2, pitch: Vector2, bright: float) -> void:
	var r := minf(clampf(minf(pitch.x, pitch.y) * 0.17, 4.0, 13.0), pitch.x * 0.6)      # (an eye's cells are narrow)
	draw_circle(at, r * 1.9, Color(1, 1, 1, 0.16 * bright), true, -1.0, true)
	draw_circle(at, r, Color(1, 1, 1, 0.9 * bright), true, -1.0, true)


func _vector_box(r: Rect2, col: Color, level: float, now: bool) -> void:
	draw_rect(r, ramp(col, sqrt(level)))
	draw_rect(r, Color.WHITE if now else Hud.FAINT, false, 2.0 if now else 1.0)


func _vector_names(m: Dictionary, big: bool) -> void:
	var p: Vector2 = m["pitch"]
	if m["key"] == "reward":
		var y: float = m["in_y"] - 14
		_text("starving", Vector2(_in_at(m, 0).x - p.x / 2 + 3, y), 11, Hud.MUTED)
		_text("full", Vector2(_in_at(m, m["in_len"] - 1).x + p.x / 2 - 63, y), 11, Hud.MUTED, HORIZONTAL_ALIGNMENT_RIGHT, 60)
		if show_which == "reward":
			for i in 2:
				_text(["how far back", "how strongly"][i], Vector2(_out_at(m, i).x - p.x / 2, m["out_y"] + 28), 12, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, p.x)
			_text("All %d also feed the central brain's right column. A meal now would strengthen the last %d moves, strength %d." % [m["out_len"], int(_bar()["scope"]) * int(v["stretch"]), int(_bar()["magnitude"])],
				Vector2(0, m["out_y"] + 56), 13, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, size.x)
		return
	if m["key"] == "speed":
		_text(_pace(), Vector2(size.x - 316, m["out_y"] + (30 if big else 50)), 14, Hud.TEXT, HORIZONTAL_ALIGNMENT_RIGHT, 300)        # (wider than its brain, so below the names of the ways)
		if big:
			_text("from the central brain, then whiskers and stomach", Vector2(m["grid_at"].x, m["in_y"] - 15), 12, Hud.MUTED)
			for i in m["out_len"]:
				_text("%.1f" % m["paces"][i % m["paces"].size()], Vector2(_out_at(m, i).x - p.x / 2, m["out_y"] + 54), 9, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, p.x)
		return
	if m["key"] == "direction":
		_way_names(m)
		if big:
			_text("from the central brain", Vector2(m["grid_at"].x, m["in_y"] - 15), 12, Hud.MUTED)
		return
	if not big and m["eye"]:
		return                    # its cells begin at the edge: no room, and the title says it
	if not big:
		_text("sees" if m["key"] == "sight" or m["eye"] else "feels", Vector2(m["grid_at"].x, m["in_y"] + 4), 11, Hud.MUTED)
		return
	for i in range(0, m["in_len"], m["in_len"] / 8) if m["eye"] else []:
		_text(SLICES[i * 8 / m["in_len"]], Vector2(_in_at(m, i).x, m["in_y"] - 15), 12, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, p.x * m["in_len"] / 8)
	for i in m["in_len"] if not m["eye"] else 0:
		var n := SLICES[i] if m["key"] == "sight" or mods.size() == 2 else WAYS[i % WAYS.size()]
		if i < m["in_len"] and m["key"] == "central" and m["in_len"] > m["out_len"]:
			continue                  # two entry cells a direction: the wires' colours say which sense; the outputs name the ways
		_text(n, Vector2(_in_at(m, i).x - p.x / 2, m["in_y"] - 15), 12, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, p.x)
	if m["key"] == "central":
		# with a direction brain below, these outputs are only its input: the directions are named there
		if not mods.any(func(d: Dictionary) -> bool: return d["key"] == "direction"):
			_way_names(m)
		if _out_at(m, 0).x - m["grid_at"].x > 50:      # if there is room beside the first of them
			_text("moves", Vector2(m["grid_at"].x, m["out_y"] + 4), 12, Hud.MUTED)
		if _in_at(m, 0).x - m["grid_at"].x > 50:
			_text("senses" if mods.size() > 2 else "sees", Vector2(m["grid_at"].x, m["in_y"] + 4), 12, Hud.MUTED)
	else:
		_text("to the central brain", Vector2(0, m["out_y"] + 30), 12, Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, size.x)


## The directions below a brain's outputs; where they move the cat, those whose energy made this move stand out.
func _way_names(m: Dictionary) -> void:
	var made: Array = _bar().get("made", [_bar()["slot"]])
	var each: int = m["out_len"] / WAYS.size()        # outputs in an eighth: its name is under their middle
	for i in WAYS.size():
		var won: bool = made.has(float(i)) and range(i * each, (i + 1) * each).any(func(k: int) -> bool: return m["out_now"][k] > 0)
		var x := (_out_at(m, i * each).x + _out_at(m, (i + 1) * each - 1).x) / 2
		_text(WAYS[i], Vector2(x - 20, m["out_y"] + 28), 15 if won else 13, Hud.TEXT if won else Hud.MUTED, HORIZONTAL_ALIGNMENT_CENTER, 40)


## How fast the cat goes, in words: the pace of the bar on screen.
func _pace() -> String:
	var pace := float(_bar().get("dist", 0.0))
	return "stands still" if pace == 0.0 else "goes at %.2f of its usual speed" % pace


func _wire(a: Vector2, b: Vector2, m: Dictionary, slot: int, bold := 1.0) -> void:
	var pts := _curve(a, b)
	var k := clampf(sqrt(m["out"][slot]), 0.0, 1.0)
	draw_polyline(pts, Color(m["col"], (0.14 + 0.7 * k) * bold), 1.0 + 4.0 * k * bold, true)
	if slow and not _shown.is_empty():
		var s := int(_at)
		var left: Array = _shown[m["left"]]
		if s < left.size() and m["out_from"] + slot < str(left[s]).length() and left[s].unicode_at(m["out_from"] + slot) > 48:
			_dot(pts[clampi(int((_at - s) * pts.size()), 0, pts.size() - 1)], Vector2(30, 30), 1.0)


func _curve(a: Vector2, b: Vector2) -> PackedVector2Array:
	var out := PackedVector2Array()
	var h := absf(b.y - a.y) * 0.5
	for i in 25:
		out.append(a.bezier_interpolate(a + Vector2(0, h), b - Vector2(0, h), b, i / 24.0))
	return out


## Slow motion: every unit of the current step, on its way from the cell it came from.
func _thought(m: Dictionary) -> void:
	var s := int(_at)
	var steps: Array = _shown[m["src"]]
	if s >= steps.size():
		return
	var part := smoothstep(0.0, 0.7, _at - s)
	var into: String = _shown["rewardInto" if m["src"] == "reward" else "into"][s]
	var next := _step_no(s) - _step_no(s - 1) <= 1      # pictures further apart don't show where a unit came from
	for r in m["rows"]:
		for c in m["cols"]:
			var i: int = m["sent"][r * m["cols"] + c]
			var units: int = steps[s].unicode_at(i) - 48
			if units == 0:
				continue
			var at := _cell_at(m, r, c)
			# the cell remembers which neighbour the unit came from; one that wasn't lit a step ago means it came from outside
			var d := into.unicode_at(i) - 49
			var pr: int = r + (DR[d] if d >= 0 else 0)
			var pc: int = c + (DC[d] if d >= 0 else 0)
			var inside: bool = d >= 0 and pr >= 0 and pr < m["rows"] and pc >= 0 and pc < m["cols"]
			if not next:
				_dot(at, m["pitch"], part)
			elif inside and s > 0 and steps[s - 1].unicode_at(_sent(m, pr * m["cols"] + pc)) > 48:
				_dot(_cell_at(m, pr, pc).lerp(at, part), m["pitch"], 1.0)
			elif r == 0:
				_dot((at - Vector2(0, m["pitch"].y / 2 + 12)).lerp(at, part), m["pitch"], 1.0)
			else:
				_dot(at, m["pitch"], part)
			if units == 2:
				draw_arc(at, minf(m["pitch"].x, m["pitch"].y) * 0.36, 0, TAU, 24, Color(1, 1, 1, 0.8 * part), 2.0, true)
	for j in m["out_len"]:
		if _shown[m["left"]][s].unicode_at(m["out_from"] + j) > 48:
			var b := _out_at(m, j)
			_dot((b - Vector2(0, m["pitch"].y / 2 + 22)).lerp(b, part), m["pitch"], 1.0)


# ---------------------------------------------------------------- below the brains

func _draw_legend(y: float) -> void:
	var col := Hud.MUTED
	for m in mods:
		if m["key"] == show_which:
			col = m["col"]
	var x := 16.0
	if map == "learned":
		_text("cell: no preference", Vector2(x, y + 12), 12, Hud.MUTED)
		x += 122
		for i in 24:
			draw_rect(Rect2(x + i * 5, y + 1, 5, 13), ramp(Hud.CENTRAL if show_which == "all" else col, i / 23.0))
		_text("always the same way out", Vector2(x + 128, y + 12), 12, Hud.MUTED)
		draw_line(Vector2(x + 300, y + 7), Vector2(x + 334, y + 7), Color(Hud.TEXT, 0.8), 4.0, true)
		_text("a route that gets at least %d%% of its cell's energy: thicker = more" % roundi(100 * SHOWN_SHARE), Vector2(x + 342, y + 12), 12, Hud.MUTED)
		return
	if map == "changed":
		var span: float = (_learned.back()["bar"] - _learned[0]["bar"]) / float(v["tickRate"]) if not _learned.is_empty() else 0.0
		_text("in the last %d s, against the typical cell, its weights: fell" % roundi(span), Vector2(x, y + 12), 12, Hud.MUTED)
		x += 380
		for i in 24:
			var k := (i - 11.5) / 11.5
			draw_rect(Rect2(x + i * 5, y + 1, 5, 13), Hud.TILE.lerp(UP if k > 0 else DOWN, sqrt(absf(k))))
		_text("rose  (brightest: the largest change)", Vector2(x + 128, y + 12), 12, Hud.MUTED)
		return
	_text("cell: rarely lit", Vector2(x, y + 12), 12, Hud.MUTED)
	x += 96
	for i in 24:
		draw_rect(Rect2(x + i * 5, y + 1, 5, 13), ramp(Hud.CENTRAL if show_which == "all" else col, i / 23.0))
	_text("most often, in the last moments", Vector2(x + 128, y + 12), 12, Hud.MUTED)
	x += 350
	draw_line(Vector2(x, y + 7), Vector2(x + 34, y + 7), Color(Hud.TEXT, 0.8), 4.0, true)
	_text("route the energy takes: thicker = more often", Vector2(x + 42, y + 12), 12, Hud.MUTED)
	x += 330
	_dot(Vector2(x + 8, y + 7), Vector2(26, 26), 1.0)
	_text("a unit of energy", Vector2(x + 22, y + 12), 12, Hud.MUTED)


## What the last moves taught it. Lit for a moment each time.
func _draw_lessons(y: float) -> void:
	var kinds := [["reinforce", "good move: reinforced", Hud.GOOD, "× %d"], ["punish", "poor move: punished", Hud.BAD, "× %d"], ["wall", "pushed a wall: it hurts", Hud.BAD, "× %d"],
		["strategic", "eating well: routes boosted", Hud.REWARD, "last %d moves"], ["catch", "caught it: the hunt rewarded", Hud.CAT, "last %d moves"]]
	kinds.append(["faster", "right way: be faster", Hud.CAT, "× %d"] if _lessons.get("faster", [0, INF])[1] <= _lessons.get("slower", [0, INF])[1] else ["slower", "wrong way, a wall: slower", Hud.CAT, "× %d"])
	kinds = kinds.filter(func(k: Array) -> bool: return k[0] != "strategic" or _lessons.has("strategic"))     # only the old rewards have it
	var felt: Dictionary = _bar().get("felt", {})
	var w := (size.x - 32 - (kinds.size() - 1 + int(not felt.is_empty())) * 8) / (kinds.size() + int(not felt.is_empty()))
	for i in kinds.size():
		var k: Array = kinds[i]
		var l: Array = _lessons.get(k[0], [0, INF])
		var lit := clampf(1.0 - l[1] / LESSON_S, 0.0, 1.0)
		var r := Rect2(16 + i * (w + 8), y, w, 56)
		draw_rect(r, Hud.TILE.lerp(k[2], 0.45 * lit))
		draw_rect(Rect2(r.position, Vector2(3, r.size.y)), k[2])
		_text(k[1], r.position + Vector2(12, 21), 12, Hud.TEXT if lit > 0.0 else Hud.MUTED)
		_text(k[3] % l[0] if l[1] < INF else "—", r.position + Vector2(12, 44), 16, Hud.TEXT if lit > 0.0 else Hud.MUTED)

	if not felt.is_empty():
		_draw_felt(Rect2(16 + kinds.size() * (w + 8), y, w, 56), felt)


## The second meta-brain: how dangerous it holds each of the 8 ways to be (a rose: the longer and redder, the more), what it feels, and how strongly that teaches (× 0.5 to × 2).
func _draw_felt(r: Rect2, felt: Dictionary) -> void:
	var f := float(felt["feeling"])
	draw_rect(r, Hud.TILE.lerp(Hud.GOOD if f > 0 else Hud.BAD, clampf(3.0 * absf(f), 0.0, 0.45)))
	draw_rect(Rect2(r.position, Vector2(3, r.size.y)), Hud.BAD)
	var c := r.position + Vector2(30, 28)
	for i in 8:
		var d := float(felt["ways"][i])
		var at := Vector2.from_angle(i * PI / 4)
		draw_line(c + at * 5.0, c + at * (7.0 + 18.0 * d), Hud.FAINT.lerp(Hud.BAD, clampf(2.0 * d, 0.0, 1.0)), 5.0, true)
	_text("danger %d%%" % roundi(100 * float(felt["danger"])), r.position + Vector2(60, 21), 12, Hud.TEXT)
	_text(("pleasure" if f > 0 else "pain") + " × %.1f" % float(felt["strength"]) if float(felt["strength"]) > 0.0 else "nothing much", r.position + Vector2(60, 43), 12, Hud.TEXT if float(felt["strength"]) > 0.0 else Hud.MUTED)


## Catch rate, moves into walls and satiety over the last two minutes of the world's time, each on its own scale.
func _draw_history(r: Rect2) -> void:
	var h: Array = v["history"]
	var step := 1.0 / HISTORY_S
	var hides := h.any(func(row: Array) -> bool: return row[3] > 0.0)
	var barred := h.any(func(row: Array) -> bool: return row[4] > 0.0)
	# what the marks mean: only those that are there
	var x := r.position.x
	for key: Array in [[hides, "mouse hidden", Hud.SIGHT], [barred, "barred by a wall", Hud.TOUCH], [h.any(func(row: Array) -> bool: return row[5] > 0), "caught", Hud.GOOD],
			[h.any(func(row: Array) -> bool: return row[6] > 0), "bitten", Hud.BAD], [h.any(func(row: Array) -> bool: return row[7]), "the world changed", Hud.TEXT]]:
		if key[0]:
			draw_rect(Rect2(x, r.end.y - 11, 10, 10), Color(key[2], 0.45 if key[2] == Hud.SIGHT else 0.9))
			_text(key[1], Vector2(x + 16, r.end.y - 1), 12, Hud.MUTED)
			x += 40 + font.get_string_size(key[1], HORIZONTAL_ALIGNMENT_LEFT, -1, 12).x
	r.size.y -= 18
	var charts := [["catches in the last %d s" % int(v["rateS"]), 0, Hud.CAT, "%d"], ["moves into walls in the last %d s" % int(v["rateS"]), 1, Hud.TOUCH, "%d"], ["meals in the stomach", 2, Hud.REWARD, "%.1f"]]
	var w := (r.size.x - 2 * 12) / 3
	for i in charts.size():
		var c: Array = charts[i]
		var b := Rect2(r.position + Vector2(i * (w + 12), 0), Vector2(w, r.size.y))
		draw_rect(b, Hud.TILE)
		_text(c[0], b.position + Vector2(12, 20), 12, Hud.MUTED)
		var plot := Rect2(b.position + Vector2(12, 34), Vector2(w - 24, b.size.y - 46))
		var lo := 0.0
		var hi := 1.0
		for row: Array in h:
			if not is_nan(row[c[1]]):
				lo = minf(lo, row[c[1]])
				hi = maxf(hi, row[c[1]])
		for j in h.size():
			var second := Rect2(plot.position + Vector2(plot.size.x * (j + HISTORY_S - 1 - h.size()) * step, 0), Vector2(plot.size.x * step, plot.size.y))
			if h[j][3] > 0.0:
				draw_rect(second, Color(Hud.SIGHT, 0.16 * h[j][3]))
			if h[j][4] > 0.0:
				draw_rect(Rect2(second.position + Vector2(0, second.size.y + 3), Vector2(second.size.x, 4)), Color(Hud.TOUCH, 0.9 * h[j][4]))
			var up := 0.0
			for mark: Array in [[h[j][5] > 0, Hud.GOOD], [h[j][6] > 0, Hud.BAD]]:
				if mark[0]:
					draw_rect(Rect2(second.position + Vector2(0, up), Vector2(3, 7)), mark[1])
				up += 8.0
			if h[j][7]:
				draw_line(second.position, second.position + Vector2(0, second.size.y), Color(Hud.TEXT, 0.6), 1.0)
		draw_line(plot.position + Vector2(0, plot.size.y * hi / (hi - lo)), plot.position + Vector2(plot.size.x, plot.size.y * hi / (hi - lo)), Hud.FAINT)
		var pts := PackedVector2Array()
		for j in h.size():
			if not is_nan(h[j][c[1]]):
				pts.append(plot.position + Vector2(plot.size.x * (j + HISTORY_S - h.size()) / HISTORY_S, plot.size.y * (hi - h[j][c[1]]) / (hi - lo)))
		if pts.size() > 1:
			draw_polyline(pts, c[2], 2.0, true)
			_text(c[3] % h.back()[c[1]] if not is_nan(h.back()[c[1]]) else "—", b.position + Vector2(0, 22), 16, Hud.TEXT, HORIZONTAL_ALIGNMENT_RIGHT, w - 12)


func _tooltip() -> void:
	var at := get_local_mouse_position()
	for c in _cells:
		if not c["rect"].has_point(at):
			continue
		var m: Dictionary = c["mod"]
		var i := _cell_in(c, at)
		var best := 0
		var total := 0.0
		for d in 0 if m["many"] else 8:
			var w: float = m["edge"][i * 8 + d]
			total += w
			if w > m["edge"][i * 8 + best]:
				best = d
		var lines := ["%s: row %d, column %d" % [str(m["title"]).capitalize(), i / m["cols"] + 1, i % m["cols"] + 1],
			"holds %.2f units of energy on average" % m["heat"][i],
			"it has learned to send %d%% %s" % [roundi(100 * Array(learned_shares(m, i)).max()), OUT8[Array(learned_shares(m, i)).find(Array(learned_shares(m, i)).max())]] if not _learned.is_empty() else "",
			"energy mostly leaves %s (%d%%)" % [OUT8[best], roundi(100 * m["edge"][i * 8 + best] / total)] if total > 0.001 else "" if m["many"] else "no energy has left it lately"]
		lines = lines.filter(func(l: String) -> bool: return l != "")
		var w := 0.0
		for l: String in lines:
			w = maxf(w, font.get_string_size(l, HORIZONTAL_ALIGNMENT_LEFT, -1, 13).x)
		var r := Rect2((at + Vector2(16, 16)).min(size - Vector2(w + 28, 17 + lines.size() * 19)), Vector2(w + 24, 13 + lines.size() * 19))
		if not m["many"]:
			draw_rect(c["rect"], Color.WHITE, false, 2.0)
		draw_rect(r, Hud.BG)
		draw_rect(r, Hud.MUTED, false, 1.0)
		for j in lines.size():
			_text(lines[j], r.position + Vector2(12, 21 + j * 19), 13, Hud.TEXT if j == 0 else Hud.MUTED)
		return


## The chosen cell's 64 synapses: where a unit came from (rows) and where it would go from there (columns). A row's shares
## are what the brain draws from: the weights times the downward bias, over the ways that lead anywhere.
func _draw_synapses() -> void:
	if chosen[0] < 0 or _learned.is_empty() or int(_learned.back()["part"]) != chosen[0] or int(_learned.back()["cell"]) != chosen[1]:
		return
	var owner: Dictionary
	for m in mods:
		if (m["src"] == "reward") == (chosen[0] == 1) and chosen[1] >= m["r0"] * m["stride"] and chosen[1] < (m["r0"] + m["rows"]) * m["stride"]:
			owner = m
	var i: int = (chosen[1] / int(owner["stride"]) - owner["r0"]) * owner["cols"] + chosen[1] % int(owner["stride"])
	var w: Array = _learned.back()["synapses"]
	var pitch := 23.0
	var box := Vector2(8 * pitch + 48, 8 * pitch + 104)
	# beside the central brain in the picture of them all; else in the corner away from the cell
	var at := Vector2(6, size.y - 256 - box.y)
	if show_which != "all" and i % int(owner["cols"]) < owner["cols"] / 2:
		at.x = size.x - box.x - 16
	draw_rect(Rect2(at, box), Hud.BG)
	draw_rect(Rect2(at, box), Hud.MUTED, false, 1.0)
	_text("%s, row %d, column %d" % [str(owner["title"]).capitalize(), i / int(owner["cols"]) + 1, i % int(owner["cols"]) + 1], at + Vector2(12, 20), 12, Hud.TEXT)
	_text("came from ↓      goes to →", at + Vector2(12, 40), 11, Hud.MUTED)
	var o := at + Vector2(38, 74)
	for d in 8:
		var way := Vector2(DC[d], DR[d]).normalized() * 7.0
		Hud.arrow(self, o + Vector2((d + 0.5) * pitch, -12) - way, o + Vector2((d + 0.5) * pitch, -12) + way, Hud.TEXT, 1.5, 6.0)
		draw_circle(o + Vector2(-16, (d + 0.5) * pitch), 2.0, Hud.TEXT)
		draw_line(o + Vector2(-16, (d + 0.5) * pitch), o + Vector2(-16, (d + 0.5) * pitch) + way * 1.4, Hud.TEXT, 1.5, true)
		var sum := 0.0
		for k in 8:
			sum += w[d * 8 + k] * BIAS[k] * int(_leads(owner, i, k))
		for k in 8:
			var share: float = w[d * 8 + k] * BIAS[k] / sum if _leads(owner, i, k) else 0.0
			var r := Rect2(o + Vector2(k, d) * pitch, Vector2.ONE * (pitch - 2))
			draw_rect(r, ramp(owner["col"], share))
			if share >= 0.005:
				_text("%d" % roundi(100 * share), r.position + Vector2(0, 16), 10, Hud.BG if share > 0.6 else Hud.TEXT, HORIZONTAL_ALIGNMENT_CENTER, r.size.x)
	_text("% of what came in that way", at + Vector2(12, box.y - 12), 11, Hud.MUTED)


## A click on a cell looks into it (again: closes it); a double click opens its brain large, and closes it.
func _gui_input(e: InputEvent) -> void:
	var b := e as InputEventMouseButton
	if b == null or not b.pressed or b.button_index != MOUSE_BUTTON_LEFT:
		return
	for c in _cells:
		if c["rect"].has_point(b.position):
			var m: Dictionary = c["mod"]
			var here := [int(m["src"] == "reward"), _sent(m, _cell_in(c, b.position))]
			if b.double_click:
				pick("all" if show_which != "all" else m["key"])
				_choose(-1, 0)
			elif here == chosen:
				_choose(-1, 0)
			else:
				_choose(here[0], here[1])
			accept_event()
			return


func _text(s: String, p: Vector2, px: int, col: Color, align := HORIZONTAL_ALIGNMENT_LEFT, width := -1.0) -> void:
	draw_string(font, p, s, align, width, px, col)
