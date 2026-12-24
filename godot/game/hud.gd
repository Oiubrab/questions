extends Control
## Everything on screen around the field: the controls, the cat's card and the move at a glance (the focus view of the
## G0.3 mock-up, live). F hides all of it but the game. The brain, learning and timeline panels come with G4.

signal command(what: String)

const TOWARDS := 0.6            # a move's cosine to the mouse above this is described as towards it, below minus this as away
const FieldView := preload("res://game/field_view.gd")
const Geo := preload("res://game/geometry.gd")

const BG := Color("0d1117")
const PANEL := Color("161b22")
const EDGE := Color("2a313c")
const TEXT := Color("c9d1d9")
const MUTED := Color("7d8590")
const FAINT := Color("30363d")
const TILE := Color("1c2128")
const SIGHT := Color("58a6ff")
const CENTRAL := Color("3fb6a8")
const REWARD := Color("f778ba")
const CAT := Color("f2a541")
const MOUSE := Color("e6edf3")
const GOOD := Color("3fb950")
const BAD := Color("f85149")

const CARD_W := 378.0

var v := {}
var focus := false
var font: Font = ThemeDB.fallback_font
var field: FieldView
var bar: HBoxContainer
var buttons := {}


func _ready() -> void:
	mouse_filter = Control.MOUSE_FILTER_PASS
	field = FieldView.new()
	add_child(field)
	bar = HBoxContainer.new()
	bar.add_theme_constant_override("separation", 8)
	add_child(bar)
	for b: Array in [["stop", "Stop  (Esc)"], ["pause", ""], ["step", "Step  (.)"], ["slower", "−"], ["faster", "+"], ["take", ""], ["focus", "Game only  (F)"]]:
		var btn := Button.new()
		btn.text = b[1]
		btn.focus_mode = Control.FOCUS_NONE      # the arrow keys and space belong to the game
		btn.pressed.connect(func() -> void: command.emit(b[0]))
		bar.add_child(btn)
		buttons[b[0]] = btn


func _draw() -> void:
	draw_rect(Rect2(Vector2.ZERO, size), BG)
	bar.visible = not focus and not v.is_empty()
	var side := size.y - 16.0 if focus else size.y - 54.0 - 24.0
	field.position = Vector2((size.x - side) / 2.0, 8.0 if focus else 66.0)
	field.size = Vector2(side, side)
	field.v = v
	field.visible = not v.is_empty()
	if v.is_empty():
		return
	draw_rect(Rect2(field.position - Vector2.ONE, field.size + Vector2.ONE * 2), MUTED, false, 1.0)
	if focus:
		_text("%d" % v["catches"], Vector2(24, 60), 44, CAT)
		_text("catches", Vector2(24, 82), 14, MUTED)
		_text("you have the cat" if v["person"] else "the brain has the cat" if v["controller"] == "brain" else str(v["controller"]), Vector2(24, 112), 14, CAT if v["person"] else CENTRAL)
		_text("F: all panels", Vector2(24, size.y - 24), 13, MUTED)
		return
	_header()
	var y := 66.0
	_cat_card(Vector2(16, y))
	_move_card(Vector2(size.x - CARD_W - 16, y))


func _header() -> void:
	draw_rect(Rect2(0, 0, size.x, 54), PANEL)
	draw_line(Vector2(0, 54), Vector2(size.x, 54), EDGE)
	_text("CAT  &  MOUSE", Vector2(20, 34), 20, CAT)
	var state: String = "PAUSED" if v["paused"] and v["status"] == "running" else {"starting": "starting the brain …", "running": "LIVE", "stopping": "saving …", "over": "OVER", "failed": "FAILED"}[v["status"]]
	_text(state, Vector2(200, 33), 16, GOOD if state == "LIVE" else BAD if state == "FAILED" else MUTED)
	_text("seed %d   ·   tick %d   ·   ×%s speed%s" % [v["seed"], v["tick"], _num(v["speed"]), "   ·   lockstep" if v["lockstep"] else ""], Vector2(380, 33), 16, TEXT)
	buttons["pause"].text = "Resume  (Space)" if v["paused"] else "Pause  (Space)"
	buttons["take"].text = "Give it back  (K)" if v["person"] else "Take the cat  (K)"
	buttons["take"].visible = v["controller"] != "keys"
	bar.position = Vector2(size.x - bar.size.x - 16, (54 - bar.size.y) / 2.0)


func _card(o: Vector2, title: String, col: Color) -> void:
	var r := Rect2(o, Vector2(CARD_W, size.y - o.y - 12))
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
	var who: String = "driven by: you (arrow keys)" if v["person"] else {"brain": "driven by: the q brain", "greedy": "driven by: a greedy script", "random": "driven by: chance", "keys": ""}[v["controller"]]
	_text(who, Vector2(x + 12, y + 68), 16, col)
	var sub := "K: take the cat"
	if v["person"]:
		sub = "no brain in this run" if v["controller"] != "brain" else "the brain is watching, not learning · K: give it back" if v["takeover"] == "watching" else "the brain is paused · K: give it back"
	_text(sub, Vector2(x + 12, y + 87), 12, MUTED)
	var tiles := [
		["catches", str(v["catches"]), "this run"],
		["catch rate", str(v["rate"]), "in the last 200 ticks"],
		["alignment", _num2(v["align"]), "last 100 moves  (1 straight at the mouse, −1 away)"],
	]
	for i in tiles.size():
		var ty := y + 112 + i * 86
		draw_rect(Rect2(x, ty, 346, 76), TILE)
		_text(tiles[i][0], Vector2(x + 12, ty + 20), 12, MUTED)
		_text(tiles[i][1], Vector2(x + 12, ty + 52), 28, TEXT)
		_text(tiles[i][2], Vector2(x + 12, ty + 68), 10, MUTED)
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
			_text("starving" if i == 0 else "full" if i == edges.size() else "", Vector2(x + i * w, y + 46), 11, MUTED, HORIZONTAL_ALIGNMENT_CENTER, w - 4)
		_text("%.1f meals in the stomach (each leaks away)" % v["satiety"], Vector2(x, y + 66), 12, MUTED)
	# timing: how fast the animal thinks (plan §4.1)
	if v["controller"] == "brain":
		y += 106
		_text("TIMING  (last 200 ticks)", Vector2(x, y), 12, SIGHT)
		var rows := [
			["thinking time per move", "%s ms" % _num2(v["brainMs"])],
			["seeing to moving", "%s ticks" % _num2(v["reaction"])],
			["ticks the cat stood still", "%d%%" % roundi(100 * v["idle"])],
		]
		for i in rows.size():
			_text(rows[i][0], Vector2(x, y + 24 + i * 20), 13, MUTED)
			_text(rows[i][1], Vector2(x + 246, y + 24 + i * 20), 13, TEXT, HORIZONTAL_ALIGNMENT_RIGHT, 100)


func _move_card(o: Vector2) -> void:
	_card(o, "THE MOVE", CENTRAL)
	var x := o.x + 16
	# what the eyes tell the brain: one lit slice
	_text("SEES", Vector2(x, o.y + 62), 12, SIGHT)
	var c := Vector2(o.x + CARD_W / 2, o.y + 190)
	var n: int = v["slices"]
	for s in n:
		var pts := PackedVector2Array([c])
		for j in 9:
			pts.append(c + Vector2.from_angle((s + j / 8.0) * TAU / n) * 104)
		draw_colored_polygon(pts, Color(SIGHT, 0.7 if s == v["vision"] else 0.07))
		draw_line(c, c + Vector2.from_angle(s * TAU / n) * 104, FAINT, 1.0, true)
	draw_arc(c, 104, 0, TAU, 64, FAINT, 1.0, true)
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
	if v["dir"] >= 0 and v["catDelta"] != Vector2.ZERO:
		arrow(self, c, c + Vector2.from_angle(v["dir"] * TAU / 8) * 100, CAT, 5.0, 17)
	var y := o.y + 628
	for row: Array in [[MOUSE, "where the mouse is now"], [CAT, "the cat's last move"], [CENTRAL, "what the brain would do (while you drive)"]]:
		draw_line(Vector2(x, y - 4), Vector2(x + 22, y - 4), row[0], 3.0)
		_text(row[1], Vector2(x + 32, y), 13, MUTED)
		y += 22
	if not is_nan(v["cos"]):
		_text("last move: %s, %s the mouse (cos %.2f)" % [Geo.DIR_NAMES[v["dir"]] if v["dir"] >= 0 else "none",
			"towards" if v["cos"] > TOWARDS else "away from" if v["cos"] < -TOWARDS else "sideways to", v["cos"]], Vector2(x, y + 10), 12, TEXT)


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
