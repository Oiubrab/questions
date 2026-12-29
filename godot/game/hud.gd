extends Control
## Everything on screen around the field: the controls, the cat's card and the move at a glance (the focus view of the
## G0.3 mock-up, live). F hides all of it but the game; B puts the brain beside the game instead (brain_view.gd); H explains.

signal command(what: String)

const TOWARDS := 0.6            # a move's cosine to the mouse above this is described as towards it, below minus this as away
const FieldCamera := preload("res://game/field_camera.gd")
const Geo := preload("res://game/geometry.gd")
const Eyes := preload("res://game/eyes.gd")
const BrainView := preload("res://game/brain_view.gd")
const Timeline := preload("res://game/timeline.gd")

const BG := Color("0d1117")
const PANEL := Color("161b22")
const EDGE := Color("2a313c")
const TEXT := Color("c9d1d9")
const MUTED := Color("7d8590")
const FAINT := Color("30363d")
const TILE := Color("1c2128")
# Whose something is: one colour each, everywhere. Chosen so that any two can be told apart with every common kind of colour
# vision (OKLab ΔE at least 12 between any two for red- and green-blind eyes; 8 is the usual aim) and read as small text.
const SIGHT := Color("2c90e8")
const CENTRAL := Color("55ca9d")
const REWARD := Color("b57596")
const TOUCH := Color("d3befd")
const CAT := Color("f7972c")
const MOUSE := Color("e6edf3")
const DOG := Color("8b7d74")
const GOOD := Color("b5f06a")     # much lighter than BAD, not only another hue: ΔE 21 for green-blind eyes
const BAD := Color("f85149")

## Who moves the cat, by the controller setting (policies.gd says what each script does)
const DRIVERS := {"brain": "the brain", "keys": "nobody", "random": "chance", "greedy": "a greedy script", "reactive": "a script that goes where it looks",
	"persist": "a script that keeps going", "planner": "a script that plans", "person": "a person"}

const CARD_W := 378.0
const STRIP_H := 180.0          # the numbers under each field when two runs are compared
const BRAIN_FIELD := 760.0      # the field's side while the brain is on screen

var v := {}
var other := {}                 # a second replay beside the first (--compare)
var focus := false
var brain_open := false
var brain: BrainView
var timeline: Timeline          # of a replay
var other_field: FieldCamera
var other_timeline: Timeline
var bottom := 0.0               # the screen's lower edge, or the timeline's upper one
var font: Font = ThemeDB.fallback_font
var field: FieldCamera
var bar: HBoxContainer
var buttons := {}


func _ready() -> void:
	mouse_filter = Control.MOUSE_FILTER_PASS
	field = FieldCamera.new()
	add_child(field)
	brain = BrainView.new()
	add_child(brain)
	timeline = Timeline.new()
	add_child(timeline)
	other_field = FieldCamera.new()
	add_child(other_field)
	other_timeline = Timeline.new()
	other_timeline.go.connect(func(tick: int) -> void: timeline.go.emit(tick))
	add_child(other_timeline)
	bar = HBoxContainer.new()
	bar.add_theme_constant_override("separation", 8)
	add_child(bar)
	for b: Array in [["stop", "Stop  (Esc)"], ["pause", ""], ["step", "Step  (.)"], ["slower", "−"], ["faster", "+"], ["take", ""], ["world", "Change the world  (E)"], ["brain", ""], ["focus", "Game only  (F)"], ["key", "Key  (H)"]]:
		var btn := Button.new()
		btn.text = b[1]
		btn.focus_mode = Control.FOCUS_NONE      # the arrow keys and space belong to the game
		btn.pressed.connect(func() -> void: command.emit(b[0]))
		bar.add_child(btn)
		buttons[b[0]] = btn


func _draw() -> void:
	draw_rect(Rect2(Vector2.ZERO, size), BG)
	other_field.visible = not other.is_empty() and not v.is_empty()
	other_timeline.visible = other_field.visible and not focus
	if other_field.visible:
		_draw_two()
		return
	bar.visible = not focus and not v.is_empty()
	var beside := brain_open and not focus
	timeline.visible = not focus and not v.is_empty() and not v["replay"].is_empty()
	bottom = size.y - (Timeline.HEIGHT + 8.0 if timeline.visible else 0.0)
	timeline.position = Vector2(16, bottom - 4.0)
	timeline.size = Vector2(size.x - 32, Timeline.HEIGHT)
	timeline.v = v
	var side := size.y - 16.0 if focus else minf(BRAIN_FIELD, bottom - 66.0 - 210.0) if beside else bottom - 54.0 - 24.0
	field.position = Vector2(16.0 if beside else (size.x - side) / 2.0, 8.0 if focus else 66.0)
	brain.visible = beside and not v.is_empty()
	brain.position = Vector2(side + 32, 66)
	brain.size = Vector2(size.x - side - 48, bottom - 66 - 12)
	brain.v = v
	field.size = Vector2(side, side)
	field.v = v
	field.visible = not v.is_empty()
	if v.is_empty():
		return
	draw_rect(Rect2(field.position - Vector2.ONE, field.size + Vector2.ONE * 2), MUTED, false, 1.0)
	if focus:
		_text("%d" % v["catches"], Vector2(24, 60), 44, CAT)
		_text("catches", Vector2(24, 82), 14, MUTED)
		if not v["dog"].is_empty():
			_text("%d" % v["bites"], Vector2(124, 60), 44, BAD)
			_text("bites" if v["bitesToDie"] == 0 else "bites of %d" % v["bitesToDie"], Vector2(124, 82), 14, MUTED)
		_text("you have the cat" if v["person"] else str(DRIVERS[v["driver"]]) + (" had the cat" if v["controller"] == "tape" else " has the cat"), Vector2(24, 112), 14, CAT if v["person"] else CENTRAL)
		_text("F: all panels", Vector2(24, size.y - 24), 13, MUTED)
		return
	if field.follow or field.zoom > 1.0:
		_text("×%.1f%s" % [field.zoom, "  following the cat (C: stop)" if field.follow else "  (C: follow the cat)"], field.position + Vector2(2, -4), 11, MUTED)
	_header()
	if beside:
		_strip(Rect2(16, 66 + side + 12, side, bottom - 66 - side - 24))
		return
	var y := 66.0
	_cat_card(Vector2(16, y))
	_move_card(Vector2(size.x - CARD_W - 16, y))


## Two finished runs, tick for tick (plan G5.3): fields, numbers and timelines side by side.
func _draw_two() -> void:
	brain.visible = false
	timeline.visible = not focus
	bar.visible = not focus
	bottom = size.y - (2 * (Timeline.HEIGHT + 4.0) + 4.0 if not focus else 0.0)
	var top := 8.0 if focus else 66.0
	var half := size.x / 2.0
	var side := minf(half - 24.0, size.y - 16.0 if focus else bottom - top - STRIP_H - 16.0)
	var first := v
	for i in 2:
		var cam: FieldCamera = [field, other_field][i]
		var time: Timeline = [timeline, other_timeline][i]
		cam.v = [first, other][i]
		cam.visible = true
		cam.position = Vector2(half * i + (half - side) / 2.0, top)
		cam.size = Vector2(side, side)
		draw_rect(Rect2(cam.position - Vector2.ONE, cam.size + Vector2.ONE * 2), MUTED, false, 1.0)
		time.v = cam.v
		time.position = Vector2(16, bottom + i * (Timeline.HEIGHT + 4.0))
		time.size = Vector2(size.x - 32, Timeline.HEIGHT)
		if not focus:
			v = cam.v
			_strip(Rect2(half * i + 16, top + side + 8, half - 32, STRIP_H), str(v["replay"]["from"]).trim_suffix("/").get_file())
	v = first
	if not focus:
		_header()


func _header() -> void:
	draw_rect(Rect2(0, 0, size.x, 54), PANEL)
	draw_line(Vector2(0, 54), Vector2(size.x, 54), EDGE)
	_text("CAT  &  MOUSE", Vector2(20, 34), 20, CAT)
	var state: String = "PAUSED" if v["paused"] and v["status"] == "running" else "REPLAY" if v["status"] == "running" and not v["replay"].is_empty() else {"starting": "starting the brain …", "running": "LIVE", "stopping": "saving …", "over": "OVER", "failed": "FAILED"}[v["status"]]
	_text(state, Vector2(200, 33), 16, GOOD if state == "LIVE" else BAD if state == "FAILED" else MUTED)
	_text("seed %d   ·   tick %d   ·   ×%s speed%s" % [v["seed"], v["tick"], _num(v["speed"]), ("   ·   lockstep" if v["lockstep"] else "") + ("" if v["relearn"] == "" else "   ·   world %s%s" % [v["relearn"], ": flee!" if v["goal"] < 0 else ""]) + ("" if v["condition"].is_empty() else "   ·   " + _conditions(v["condition"]))], Vector2(380, 33), 16, TEXT)
	buttons["pause"].text = "Resume  (Space)" if v["paused"] else "Pause  (Space)"
	buttons["take"].text = "Give it back  (K)" if v["person"] else "Take the cat  (K)"
	buttons["brain"].text = "Hide the brain  (B)" if brain_open else "Show the brain  (B)"
	buttons["brain"].visible = other.is_empty()
	buttons["take"].visible = not v["controller"] in ["keys", "tape"]
	buttons["world"].visible = v["controller"] != "tape"
	bar.position = Vector2(size.x - bar.size.x - 16, (54 - bar.size.y) / 2.0)


## Under the field while the brain is beside it: who drives, and the numbers.
func _strip(r: Rect2, name := "") -> void:
	draw_rect(r, PANEL)
	draw_rect(r, EDGE, false, 1.0)
	var col := CAT if v["person"] else CENTRAL
	draw_rect(Rect2(r.position + Vector2(16, 16), Vector2(r.size.x - 32, 40)), Color(col, 0.15))
	draw_rect(Rect2(r.position + Vector2(16, 16), Vector2(r.size.x - 32, 40)), Color(col, 0.6), false, 1.0)
	var who: String = str(DRIVERS[v["driver"]]) + (" had the cat" if v["controller"] == "tape" else " has the cat")
	if name != "":
		who = "%s:  %s" % [name, who]
	if v["person"]:
		who = "you have the cat"
		if v["controller"] == "brain":
			who += ", and the brain is %s" % ({"steering": "learning from you", "watching": "watching, not learning", "paused": "paused"}[v["takeover"]])
	_text(who, r.position + Vector2(30, 42), 16, TEXT)
	var tiles := [["catches", str(v["catches"]), _this_run()], ["catch rate", str(v["rate"]), "in the last %d s" % int(v["rateS"])],
		["alignment", _num2(v["align"]), "last %d s" % int(v["alignS"])], ["thinking time", _num2(v["brainMs"]) + " ms", "per move"], ["stood still", "%d%%" % roundi(100 * v["idle"]), "of the time"]]
	var w := (r.size.x - 32 - 8 * (tiles.size() - 1)) / tiles.size()
	for i in tiles.size():
		var o := r.position + Vector2(16 + i * (w + 8), 72)
		draw_rect(Rect2(o, Vector2(w, 92)), TILE)
		_text(tiles[i][0], o + Vector2(12, 22), 12, MUTED)
		_text(tiles[i][1], o + Vector2(12, 58), 26, TEXT)
		_text(tiles[i][2], o + Vector2(12, 80), 11, MUTED)
	if r.size.y > 200:
		_text("B: hide the brain   ·   point at a cell to read it, click it for its synapses, double-click a brain to open it", r.position + Vector2(16, 190), 13, MUTED)


func _card(o: Vector2, title: String, col: Color) -> void:
	var r := Rect2(o, Vector2(CARD_W, bottom - o.y - 12))
	draw_rect(r, PANEL)
	draw_rect(r, EDGE, false, 1.0)
	_text(title, o + Vector2(16, 30), 13, col)


func _cat_card(o: Vector2) -> void:
	_card(o, "THE CAT", CAT)
	var x := o.x + 16
	var y := o.y
	var col := CAT if v["person"] else CENTRAL
	draw_rect(Rect2(x, y + 44, 346, 52), Color(col, 0.15))
	draw_rect(Rect2(x, y + 44, 346, 52), Color(col, 0.6), false, 1.0)
	var who: String = "driven by: you (arrow keys)" if v["person"] else "driven by: " + str(DRIVERS[v["driver"]])
	_text(who, Vector2(x + 12, y + 68), 16, col)
	var sub := "K: take the cat" if v["controller"] != "tape" else "a finished run, played again"
	if v["person"]:
		sub = "no brain in this run" if v["controller"] != "brain" else {"steering": "it learns from you · 1-9: speed %.2f · K: let go" % v["heldPace"], "watching": "the brain is watching, not learning · K: give it back", "paused": "the brain is paused · K: give it back"}[v["takeover"]]
	_text(sub, Vector2(x + 12, y + 87), 12, MUTED)
	var tiles := [
		["catches", str(v["catches"]), _this_run()],
		["catch rate", str(v["rate"]), "in the last %d s of its time" % int(v["rateS"])],
		["alignment", _num2(v["align"]), "last %d s  (1 straight at the mouse, −1 away)" % int(v["alignS"])],
	]
	for i in tiles.size():
		var ty := y + 112 + i * 86
		draw_rect(Rect2(x, ty, 346, 76), TILE)
		_text(tiles[i][0], Vector2(x + 12, ty + 20), 12, MUTED)
		_text(tiles[i][1], Vector2(x + 12, ty + 52), 28, TEXT)
		_text(tiles[i][2], Vector2(x + 12, ty + 69), 12, MUTED)
	# satiety: the reward brain's five input cells; the edges between them come from the brain
	y += 398
	_text("SATIETY", Vector2(x, y), 12, REWARD)
	var edges: Array = v["brain"].get("satEdges", [])
	if edges.is_empty():
		_text("%.1f meals in the stomach" % v["satiety"], Vector2(x, y + 24), 13, TEXT)
	else:
		var cell := 0
		for e: float in edges:
			cell += int(v["satiety"] >= e)
		for i in edges.size() + 1:
			var w := 346.0 / (edges.size() + 1)
			draw_rect(Rect2(x + i * w, y + 10, w - 4, 20), Color(REWARD, 0.75 if i == cell else 0.1))
			if i == 0:
				_text("starving", Vector2(x, y + 46), 11, MUTED, HORIZONTAL_ALIGNMENT_LEFT, 60)
			elif i == edges.size():
				_text("full", Vector2(x + (i + 1) * w - 64, y + 46), 11, MUTED, HORIZONTAL_ALIGNMENT_RIGHT, 60)
		_text("%.1f meals in the stomach (each leaks away)" % v["satiety"], Vector2(x, y + 66), 12, MUTED)
	# timing: how fast the animal thinks (plan §4.1)
	if v["controller"] == "brain":
		y += 106
		_text("TIMING  (last %d s)" % int(v["rateS"]), Vector2(x, y), 12, SIGHT)
		var rows := [
			["thinking time per move", "%s ms" % _num2(v["brainMs"])],
			["seeing to moving", "%s ticks" % _num2(v["reaction"])],
			["ticks for each move", _num2(v["ticksPerMove"])],
			["ticks the cat stood still", "%.1f%%" % (100 * v["idle"])],
			["moments it never saw", "—" if is_nan(v["unseen"]) else "%.1f%%" % (100 * v["unseen"])],
		]
		for i in rows.size():
			_text(rows[i][0], Vector2(x, y + 24 + i * 20), 13, MUTED)
			_text(rows[i][1], Vector2(x + 246, y + 24 + i * 20), 13, TEXT, HORIZONTAL_ALIGNMENT_RIGHT, 100)


## What an eye reports, as a ring round `at`: a piece for each receptor, in the colours its cones send (dark: nothing there).
static func eye_ring(on: CanvasItem, at: Vector2, from: float, to: float, cells: Array) -> void:
	var n := cells.size() / Eyes.CELLS
	for k in n:
		var six := cells.slice(k * Eyes.CELLS, (k + 1) * Eyes.CELLS)
		var a := k * TAU / n + 0.02
		var b := (k + 1) * TAU / n - 0.02
		var col := Color(FAINT, 0.35)
		if six.max() > 0:
			col = Color((six[0] + six[3]) / 2.0, (six[1] + six[4]) / 2.0, (six[2] + six[5]) / 2.0).lerp(Color.WHITE, 0.12)
		on.draw_arc(at, (from + to) / 2, a, b, 5, col, to - from, true)


func _move_card(o: Vector2) -> void:
	_card(o, "THE MOVE", CENTRAL)
	var x := o.x + 16
	# what each eye tells the brain: the colours in front of it, all round
	_text("SEES", Vector2(x, o.y + 62), 12, SIGHT)
	var c := Vector2(o.x + CARD_W / 2, o.y + 190)
	var two: bool = not v["seen"][1].is_empty()
	eye_ring(self, c, 80, 104, v["seen"][0])
	if two:
		eye_ring(self, c, 48, 72, v["seen"][1])
		_text("outer ring: left eye, inner: right eye", Vector2(o.x, o.y + 78), 11, MUTED, HORIZONTAL_ALIGNMENT_CENTER, CARD_W)
	# what the whiskers tell it: walls close by, and the way the last move was stopped in
	if not v["walls"].is_empty():
		var n: int = v["touch"].size()
		for i in n:
			var at := c + Vector2.from_angle(i * TAU / n) * 118
			draw_circle(at, minf(6.0, 250.0 / n), BAD if v["blockedDir"] == i else TOUCH if v["touch"][i] else FAINT, true, -1.0, true)
		_text("FEELS", Vector2(o.x + CARD_W - 116, o.y + 62), 12, TOUCH, HORIZONTAL_ALIGNMENT_RIGHT, 100)
	if not v["visible"]:
		_text("no mouse in sight", c + Vector2(-100, 5), 11, MUTED, HORIZONTAL_ALIGNMENT_CENTER, 200)
	# what it does about it: the direction it moved against the direction of the mouse
	_text("DOES", Vector2(x, o.y + 340), 12, CAT)
	c.y = o.y + 468
	draw_arc(c, 104, 0, TAU, 64, FAINT, 1.0, true)
	for s in Geo.DIR_NAMES.size():
		_text(Geo.DIR_NAMES[s], c + Vector2.from_angle(s * TAU / 8) * 120 + Vector2(-12, 5), 12, MUTED, HORIZONTAL_ALIGNMENT_CENTER, 24)
	var f: float = v["field"]
	var before: Vector2 = v["cat"]
	var to := Vector2(Geo.delta(before.x, v["mouse"].x, f), Geo.delta(before.y, v["mouse"].y, f))
	if to != Vector2.ZERO:
		arrow(self, c, c + to.normalized() * 100, MOUSE, 2.0, 12)
	if v["person"] and v["ghost"] >= 0:
		arrow(self, c, c + Vector2.from_angle(v["ghost"] * TAU / 8) * 84, CENTRAL, 3.0, 13)
	var going: Vector2 = v["going"]
	if going.length() > 0.001:
		arrow(self, c, c + going.normalized() * 100, CAT, 5.0, 17)
	var y := o.y + 628
	for row: Array in [[MOUSE, "where the mouse is now"], [CAT, "where the cat is heading (last 0.2 s)"], [CENTRAL, "what the brain would do (while you drive)"]]:
		draw_line(Vector2(x, y - 4), Vector2(x + 22, y - 4), row[0], 3.0)
		_text(row[1], Vector2(x + 32, y), 13, MUTED)
		y += 22
	if going.length() > 0.001 and to.length() > 0.001:
		var cosine := going.normalized().dot(to.normalized())
		_text("heading %s, %s the mouse (cos %.2f)" % [Geo.DIR_NAMES[posmod(roundi(going.angle() / (TAU / 8)), 8)],
			"towards" if cosine > TOWARDS else "away from" if cosine < -TOWARDS else "sideways to", cosine], Vector2(x, y + 10), 12, TEXT)


func _this_run() -> String:
	return "this run" if v["dogs"].is_empty() and v["bites"] == 0 else "bitten %d time%s" % [v["bites"], "" if v["bites"] == 1 else "s"] if v["bitesToDie"] == 0 else "bitten %d of %d" % [v["bites"], v["bitesToDie"]]


func _conditions(c: Dictionary) -> String:
	var walls: String = {"pillars": "pillars", "wall": "one wall", "rooms": "rooms"}.get(c["world"], "no walls" if c["blocks"] == 0 else _some(c["blocks"], "block", "blocks"))
	return "%s, %s, %s" % [walls, _some(c["mice"], "mouse", "mice"), _some(c["dogs"], "dog", "dogs")]


func _some(n: int, one: String, more: String) -> String:
	return "%d %s" % [n, one if n == 1 else more]


func _num(x: float) -> String:
	return str(int(x)) if x == floorf(x) else str(x)


func _num2(x: float) -> String:
	return "—" if is_nan(x) else "%.2f" % x


func _text(s: String, p: Vector2, px: int, col: Color, align := HORIZONTAL_ALIGNMENT_LEFT, width := -1.0) -> void:
	draw_string(font, p, s, align, width, px, col)


static func arrow(on: CanvasItem, a: Vector2, b: Vector2, col: Color, w: float, head: float) -> void:
	var d := (b - a).normalized()
	var n := Vector2(-d.y, d.x)
	on.draw_line(a, b - d * head * 0.8, col, w, true)
	on.draw_colored_polygon(PackedVector2Array([b, b - d * head + n * head * 0.5, b - d * head - n * head * 0.5]), col)
