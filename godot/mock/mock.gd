extends Control
## Viewer plan G0.3: a static mock-up of the whole screen (plan §5.1), drawn from one recorded bar's real data
## (frame.json, exported from a run of the original q world). For the user to react to before the viewer is built.
##
##   godot --path godot res://mock/mock.tscn -- --frame /path/frame.json [--step N] [--shot /path/out.png]
## --step picks the propagation step shown in the brain (default: the last step with a unit in the central brain);
## --shot saves the screen as a PNG and quits.
##
## Values the simulator doesn't publish yet (plan §5.2) are either inferred from the step frames (unit paths, the
## outputter, exits) or derived from the rules (the rewards this bar); both are marked on screen.

const W := 1920
const H := 1080
const DIRS := ["E", "SE", "S", "SW", "W", "NW", "N", "NE"]   # angle order: 45k° from +x towards +y (y down)

# Palette (dark theme, decision carried from 2026-11-03). Energy levels differ in lightness as well as hue.
const BG := Color("0d1117")
const PANEL := Color("161b22")
const EDGE := Color("2a313c")
const TEXT := Color("c9d1d9")
const MUTED := Color("7d8590")
const FAINT := Color("30363d")
const CELL0 := Color("1c2128")
const MED := Color("2f9e9e")       # MEDIUM: one unit
const HIGH := Color("f5c542")      # HIGH: two units
const SIGHT := Color("58a6ff")
const TOUCH := Color("b392f0")
const CENTRAL := Color("3fb6a8")
const REWARD := Color("f778ba")
const CAT := Color("f2a541")
const MOUSE := Color("e6edf3")
const WALL := Color("3d4450")
const GOOD := Color("3fb950")
const BAD := Color("f85149")
const NOTE := Color("d29922")      # badges: inferred / derived / not yet published

var f: Dictionary = {}
var font: Font
var step_shown := 0
var view := "full"          # "full": every panel; "focus": the game, with a few numbers (key F)
var tracks: Array = []       # unit paths through the stacked brain: [{cells:[[step,r,c]], exit:slot|-1}]
var meta_tracks: Array = []
var out_slots := [0, 0, 0, 0, 0, 0, 0, 0]
var meta_out := [0, 0, 0, 0, 0]


func _ready() -> void:
	font = ThemeDB.fallback_font
	var args := _args()
	if not args.has("frame"):
		push_error("mock: give --frame FILE")
		get_tree().quit(1)
		return
	f = JSON.parse_string(FileAccess.get_file_as_string(args["frame"]))
	var steps: Array = f["brain"]["steps"]
	tracks = _track(steps, "br", 9)
	meta_tracks = _track(steps, "mbr", 3)
	for t: Dictionary in tracks:
		if t["exit"] >= 0:
			out_slots[t["exit"]] += 1
	for t: Dictionary in meta_tracks:
		if t["exit"] >= 0:
			meta_out[t["exit"]] += 1
	step_shown = int(args.get("step", _default_step(steps)))
	view = args.get("view", "full")
	queue_redraw()
	if args.has("shot"):
		for i in 3:
			await RenderingServer.frame_post_draw
		get_viewport().get_texture().get_image().save_png(args["shot"])
		get_tree().quit(0)


func _unhandled_input(e: InputEvent) -> void:
	if e is InputEventKey and e.pressed and not e.echo:
		match e.keycode:
			KEY_F:
				view = "focus" if view == "full" else "full"
			KEY_RIGHT:
				step_shown = mini(step_shown + 1, f["brain"]["steps"].size() - 1)
			KEY_LEFT:
				step_shown = maxi(step_shown - 1, 0)
		queue_redraw()


func _args() -> Dictionary:
	var out := {}
	var a := OS.get_cmdline_user_args()
	for i in range(0, a.size() - 1, 2):
		out[a[i].trim_prefix("--")] = a[i + 1]
	return out


# ---------------------------------------------------------------- inference from the step frames

## Follow each unit from step to step: a unit at step s continues from a unit of step s-1 in a neighbouring cell
## of the same brain, or from the bottom row of sight or touch into the central brain. A unit that vanishes from
## the bottom output row (cols 2-9) left by that output slot.
func _track(steps: Array, key: String, rows: int) -> Array:
	var out: Array = []
	var open: Array = []
	for s in steps.size():
		var cur: Array = []
		var m: Array = steps[s][key]
		for r in m.size():
			for c in m[r].size():
				for _u in int(m[r][c]):
					cur.append([r, c])
		var next_open: Array = []
		var taken := {}
		for cell: Array in cur:
			var best := -1
			for i in open.size():
				if taken.has(i):
					continue
				var p: Array = open[i]["cells"].back()
				if _linked(p[1], p[2], cell[0], cell[1], rows):
					best = i
					break
			if best >= 0:
				taken[best] = true
				open[best]["cells"].append([s, cell[0], cell[1]])
				next_open.append(open[best])
			else:
				var t := {"cells": [[s, cell[0], cell[1]]], "exit": -1, "end": -1}
				out.append(t)
				next_open.append(t)
		for i in open.size():
			if not taken.has(i):
				_close(open[i], rows, s)
		open = next_open
	for t: Dictionary in open:
		t["end"] = steps.size()
	return out


func _linked(r0: int, c0: int, r1: int, c1: int, rows: int) -> bool:
	if rows == 9 and r0 in [2, 5] and r1 in [6, 7] and absi(c1 - c0) <= 1:
		return true   # out of sight or touch, into the central brain's top
	if rows == 9 and _brain_of(r0) != _brain_of(r1):
		return false
	return absi(r1 - r0) <= 1 and absi(c1 - c0) <= 1


func _close(t: Dictionary, rows: int, s: int) -> void:
	var p: Array = t["cells"].back()
	t["end"] = s
	if rows == 9 and p[1] == 8 and p[2] >= 2 and p[2] <= 9:
		t["exit"] = p[2] - 2
	elif rows == 3 and p[1] == 2:
		t["exit"] = p[2]


func _brain_of(r: int) -> int:
	return 0 if r < 3 else (1 if r < 6 else 2)


func _default_step(steps: Array) -> int:
	var best := 0
	for s in steps.size():
		var m: Array = steps[s]["br"]
		var n := 0
		for r in m.size():
			for v in m[r]:
				n += int(v)
		if n >= 2:
			best = s
	return best


# ---------------------------------------------------------------- drawing

func _draw() -> void:
	if f.is_empty():
		return
	draw_rect(Rect2(0, 0, W, H), BG)
	if view == "focus":
		_focus()
		_header()
		return
	# full view: the world takes the whole left column; brain and senses are drawn at their native layout
	# (1252×632 from x 652) and scaled to fit the right of it
	_world(Rect2(16, 68, 760, 844))
	var s := 1112.0 / 1252.0
	_scaled(Vector2(792, 68), Vector2(652, 68), s)
	_brain(Rect2(652, 68, 840, 632))
	_senses(Rect2(1508, 68, 396, 632))
	draw_set_transform(Vector2.ZERO)
	_numbers_strip(Rect2(792, 645, 1112, 78))
	var sl := 181.0 / 196.0
	_scaled(Vector2(792, 731), Vector2.ZERO, sl)
	_learning(Rect2(0, 0, 1112.0 / sl, 196))
	draw_set_transform(Vector2.ZERO)
	_timeline(Rect2(16, 928, 1888, 136))
	_header()


## Draw what follows at scale k, with native point `from` landing on screen point `to`.
func _scaled(to: Vector2, from: Vector2, k: float) -> void:
	draw_set_transform(to - from * k, 0.0, Vector2(k, k))


## Focus view: the game itself, large, with the few numbers a player watches. Everything else is one key away.
func _focus() -> void:
	_world(Rect2(410, 68, 1100, 996))
	var b: Dictionary = f["bar"]
	var tl: Dictionary = f["timeline"]
	# left: the cat's card
	var x := 16.0
	var y := 68.0
	draw_rect(Rect2(x, y, 378, 996), PANEL)
	draw_rect(Rect2(x, y, 378, 996), EDGE, false, 1.0)
	_text("THE CAT", Vector2(x + 16, y + 30), 13, CAT)
	draw_rect(Rect2(x + 16, y + 44, 346, 52), Color(CENTRAL, 0.15))
	draw_rect(Rect2(x + 16, y + 44, 346, 52), Color(CENTRAL, 0.6), false, 1.0)
	_text("driven by: q brain", Vector2(x + 28, y + 68), 16, CENTRAL)
	_text("K: take the cat (arrow keys)", Vector2(x + 28, y + 87), 12, MUTED)
	var tiles := [
		["catches", str(int(b["catches"])), "this run"],
		["catch rate", str(int(tl["rate"].back())), "in the last 200 bars"],
		["alignment", "%.2f" % float(tl["align"].back()), "last 100 bars (−1 … 1)"],
	]
	for i in tiles.size():
		var ty := y + 116 + i * 86
		draw_rect(Rect2(x + 16, ty, 346, 76), Color("1c2128"))
		_text(tiles[i][0], Vector2(x + 28, ty + 20), 12, MUTED)
		_text(tiles[i][1], Vector2(x + 28, ty + 52), 28, TEXT)
		_text(tiles[i][2], Vector2(x + 28, ty + 68), 10, MUTED)
	_satiety(Vector2(x + 16, y + 402), 66)
	_text("TIMING", Vector2(x + 16, y + 520), 12, NOTE)
	_text("reaction —   ticks per bar —   idle —", Vector2(x + 16, y + 542), 12, MUTED)
	_badge("live only: not in a recorded bar", Vector2(x + 16, y + 554))
	# right: the move, at a glance
	x = 1526.0
	draw_rect(Rect2(x, y, 378, 996), PANEL)
	draw_rect(Rect2(x, y, 378, 996), EDGE, false, 1.0)
	_text("THE MOVE", Vector2(x + 16, y + 30), 13, CENTRAL)
	_outputter(Vector2(x + 16, y + 60), 42)
	_move_compass(Vector2(x + 16, y + 200))
	_text("F: full view (brain, learning, timeline)", Vector2(x + 16, y + 980), 12, MUTED)


func _panel(r: Rect2, title: String, accent: Color = MUTED) -> void:
	draw_rect(r, PANEL)
	draw_rect(r, EDGE, false, 1.0)
	draw_rect(Rect2(r.position, Vector2(3, 22)), accent)
	_text(title.to_upper(), r.position + Vector2(12, 17), 13, accent)


func _text(s: String, p: Vector2, size: int = 14, col: Color = TEXT, align := HORIZONTAL_ALIGNMENT_LEFT, width := -1.0) -> void:
	draw_string(font, p, s, align, width, size, col)


func _badge(s: String, p: Vector2) -> void:
	var w := font.get_string_size(s, HORIZONTAL_ALIGNMENT_LEFT, -1, 11).x + 10
	draw_rect(Rect2(p, Vector2(w, 16)), Color(NOTE, 0.15))
	draw_rect(Rect2(p, Vector2(w, 16)), Color(NOTE, 0.6), false, 1.0)
	_text(s, p + Vector2(5, 12), 11, NOTE)


func _arrow(a: Vector2, b: Vector2, col: Color, w := 2.0, head := 8.0) -> void:
	draw_line(a, b, col, w, true)
	var d := (b - a).normalized()
	var n := Vector2(-d.y, d.x)
	draw_colored_polygon(PackedVector2Array([b, b - d * head + n * head * 0.5, b - d * head - n * head * 0.5]), col)


func _dir(k: int) -> Vector2:
	return Vector2.from_angle(k * PI / 4.0)


func _header() -> void:
	draw_rect(Rect2(0, 0, W, 54), PANEL)
	draw_line(Vector2(0, 54), Vector2(W, 54), EDGE)
	var run: Dictionary = f["run"]
	_text("CAT  &  MOUSE", Vector2(20, 34), 20, CAT)
	_text("seed %s   ·   world: %s   ·   bar %s   ·   step %d / %d   ·   LIVE" % [
		run["seed"], run["world"], _thousands(int(run["bars"])), step_shown + 1, f["brain"]["steps"].size()],
		Vector2(210, 33), 16, TEXT)
	_badge("MOCK-UP · one recorded bar, nothing plays · F: view · ←/→: the bar's 12 steps", Vector2(760, 19))
	# controls (drawn only: the mock-up isn't interactive)
	var x := 1268.0
	for label in ["■ stop", "❚❚ pause", "step ▶", "bar ▶▶", "K  take the cat", "F  " + ("focus" if view == "full" else "full view")]:
		var w := font.get_string_size(label, HORIZONTAL_ALIGNMENT_LEFT, -1, 13).x + 18
		var works: bool = label.begins_with("F ")   # in the mock-up only F (and ←/→ for the steps) does anything
		if works:
			draw_rect(Rect2(x, 14, w, 26), FAINT)
		else:
			draw_rect(Rect2(x, 14, w, 26), Color(FAINT, 0.6), false, 1.0)
		_text(label, Vector2(x + 9, 32), 13, TEXT if works else Color(MUTED, 0.7))
		x += w + 6
	_text("×1 speed", Vector2(x + 4, 32), 13, MUTED)


func _thousands(n: int) -> String:
	var s := str(n)
	return s if s.length() <= 3 else s.substr(0, s.length() - 3) + "," + s.substr(s.length() - 3)


# ---------------------------------------------------------------- world

func _world(r: Rect2) -> void:
	_panel(r, "World", CAT)
	var w: Dictionary = f["world"]
	var field: float = w["field"]
	var side := minf(r.size.x - 60, r.size.y - 84)
	var box := Rect2(r.position + Vector2((r.size.x - side) / 2, 34), Vector2(side, side))
	var k := box.size.x / field
	var g := side / 10.0
	var P := func(p: Array) -> Vector2: return box.position + Vector2(p[0], p[1]) * k
	draw_rect(box, Color("10151c"))
	# faint 10-unit grid, wrap edges marked as dashed (the field is a torus)
	for i in range(1, 10):
		draw_line(box.position + Vector2(i * g, 0), box.position + Vector2(i * g, side), Color(FAINT, 0.35))
		draw_line(box.position + Vector2(0, i * g), box.position + Vector2(side, i * g), Color(FAINT, 0.35))
	for e in [[Vector2(0, 0), Vector2(side, 0)], [Vector2(0, side), Vector2(side, side)], [Vector2(0, 0), Vector2(0, side)], [Vector2(side, 0), Vector2(side, side)]]:
		draw_dashed_line(box.position + e[0], box.position + e[1], MUTED, 1.0, 6.0)
	_text("edges wrap", box.position + Vector2(side - 70, -6), 10, MUTED)
	# walls
	var walls: Array = w["walls"]
	for wr: Array in walls:
		draw_rect(Rect2(P.call([wr[0], wr[1]]), Vector2(wr[2] - wr[0], wr[3] - wr[1]) * k), WALL)
	# trails (last 60 bars), broken where they wrap
	_trail(w["trailMouse"], P, field, MOUSE, 0.25)
	_trail(w["trailCat"], P, field, CAT, 0.45)
	var c0: Vector2 = P.call(w["catStart"])
	var c1: Vector2 = P.call(w["catEnd"])
	var mo: Vector2 = P.call(w["mouse"])
	var seen: Vector2 = P.call(w["mouseSeen"])
	# vision: 8 slices of 45°, the lit one filled, reaching the mouse
	var slice := int(w["slice"])
	var reach := 32.0 * k
	for s in 8:
		var a0 := s * PI / 4.0
		draw_line(c0, c0 + Vector2.from_angle(a0) * reach, Color(SIGHT, 0.18), 1.0, true)
	if slice >= 0:
		var pts := PackedVector2Array([c0])
		for j in 13:
			pts.append(c0 + Vector2.from_angle((slice + j / 12.0) * PI / 4.0) * maxf(reach, c0.distance_to(seen) + 14))
		draw_colored_polygon(pts, Color(SIGHT, 0.16))
	draw_arc(c0, reach, 0, TAU, 64, Color(SIGHT, 0.18), 1.0, true)
	# line of sight
	if bool(w["visible"]):
		draw_line(c0, seen, Color(SIGHT, 0.7), 1.5, true)
	else:
		draw_dashed_line(c0, seen, Color(SIGHT, 0.5), 1.5, 5.0)
	# the sight range reaches past the field (it wraps); mask what falls outside the drawn box
	var pc := PANEL
	draw_rect(Rect2(r.position.x + 1, r.position.y + 24, box.position.x - r.position.x - 1, r.size.y - 25), pc)
	draw_rect(Rect2(box.end.x, r.position.y + 24, r.end.x - box.end.x - 1, r.size.y - 25), pc)
	draw_rect(Rect2(box.position.x, box.end.y, box.size.x, r.end.y - box.end.y - 1), pc)
	draw_rect(Rect2(box.position.x, r.position.y + 24, box.size.x, box.position.y - r.position.y - 24), pc)
	draw_rect(Rect2(r.position.x, r.end.y, r.size.x, H - r.end.y), BG)
	for e in [[Vector2(0, 0), Vector2(side, 0)], [Vector2(0, side), Vector2(side, side)], [Vector2(0, 0), Vector2(0, side)], [Vector2(side, 0), Vector2(side, side)]]:
		draw_dashed_line(box.position + e[0], box.position + e[1], MUTED, 1.0, 6.0)
	_text("edges wrap", box.position + Vector2(side - 70, -6), 10, MUTED)
	# whiskers (3 units), lit where a wall is within reach
	var wh: Array = w["whiskers"]
	for d in 8:
		var lit := int(wh[d]) > 0
		draw_line(c0, c0 + _dir(d) * 3.0 * k, TOUCH if lit else Color(TOUCH, 0.25), 2.5 if lit else 1.0, true)
	# the move this bar: from where the bar started to where it ended
	_arrow(c0, c1, Color(CAT, 0.9), 2.0, 9.0)
	draw_circle(c1, 4, Color(CAT, 0.35))
	# mouse and cat sprites
	var sz := k / 5.6   # sprites keep their size relative to the field (drawn at 1 for a 560-pixel field)
	_mouse(mo, bool(w["visible"]), sz)
	_cat(c0, (c1 - c0).angle(), sz)
	# caption
	var b: Dictionary = f["bar"]
	_text("This bar: the cat sees the mouse in slice %d (%s) and a whisker touches the wall to the %s." % [
		slice, DIRS[slice] if slice >= 0 else "-", _lit_names(wh)], Vector2(box.position.x, box.end.y + 22), 12, MUTED)
	_text("It moves %s (slot %d): cos %.2f to the mouse. Arrow: this bar's move; trail: the last 60 bars." % [
		DIRS[int(b["action"])], int(b["action"]), float(b["alignment"])], Vector2(box.position.x, box.end.y + 38), 12, MUTED)


func _lit_names(wh: Array) -> String:
	var n: Array = []
	for d in 8:
		if int(wh[d]) > 0:
			n.append(DIRS[d])
	return ", ".join(n) if n.size() else "none"


func _trail(pts: Array, P: Callable, field: float, col: Color, alpha: float) -> void:
	for i in range(1, pts.size()):
		var a: Array = pts[i - 1]
		var b: Array = pts[i]
		if absf(b[0] - a[0]) > field / 2 or absf(b[1] - a[1]) > field / 2:
			continue
		var t := float(i) / pts.size()
		draw_line(P.call(a), P.call(b), Color(col, alpha * t), 2.0, true)


func _cat(p: Vector2, heading: float, sz: float) -> void:
	# a cat's head seen from above: round face, two ears, eyes looking along the heading
	var fwd := Vector2.from_angle(heading) * sz
	var side := Vector2(-fwd.y, fwd.x)
	draw_circle(p, 14 * sz, CAT)
	for sgn in [-1.0, 1.0]:
		var base: Vector2 = p + fwd * 6 + side * sgn * 10
		draw_colored_polygon(PackedVector2Array([base - side * sgn * 7, base + side * sgn * 2, p + fwd * 18 + side * sgn * 12]), CAT)
		draw_circle(p + fwd * 6 + side * sgn * 5, 2.8 * sz, BG)
	draw_circle(p + fwd * 12, 2.0 * sz, Color("8a4b14"))


func _mouse(p: Vector2, visible: bool, sz: float) -> void:
	var col := MOUSE if visible else Color(MOUSE, 0.35)
	draw_arc(p + Vector2(7, 2) * sz, 7 * sz, -0.3, 1.9, 12, col, 1.5 * sz, true)   # tail
	draw_circle(p, 6 * sz, col)
	draw_circle(p + Vector2(-5, -4) * sz, 3 * sz, col)
	draw_circle(p + Vector2(-5, 4) * sz, 3 * sz, col)
	draw_circle(p + Vector2(-6, 0) * sz, 1.2 * sz, BG)
	if not visible:
		_text("hidden", p + Vector2(10, -8), 11, MUTED)


# ---------------------------------------------------------------- brain

const CS := 22.0   # cell size
const CG := 3.0    # gap


func _brain(r: Rect2) -> void:
	_panel(r, "Brain", CENTRAL)
	_badge("unit paths, exits and outputter inferred from the 12 step frames", r.position + Vector2(r.size.x - 390, 4))
	var steps: Array = f["brain"]["steps"]
	var br: Array = steps[step_shown]["br"]
	var mbr: Array = steps[step_shown]["mbr"]
	var sight := Vector2(676, 150)
	var touch := Vector2(1000, 150)
	var central := Vector2(838, 330)
	var reward := Vector2(1330, 150)
	# wiring between modules (drawn first, under the cells)
	var used := [{}, {}]   # which wire each brain's units crossed this bar
	for t: Dictionary in tracks:
		var cells: Array = t["cells"]
		for i in range(1, cells.size()):
			var a: Array = cells[i - 1]
			if _brain_of(a[1]) < 2 and _brain_of(cells[i][1]) == 2:
				used[_brain_of(a[1])][int(a[2])] = true
	_wires(sight, central, SIGHT, "label 7", used[0])
	_wires(touch, central, TOUCH, "label 6", used[1])
	_arrow(reward + Vector2(40, 3 * (CS + CG) + 40), central + Vector2(12 * (CS + CG) + 14, 1.5 * (CS + CG)), Color(REWARD, 0.6), 2.0, 8.0)
	_text("out 0–1 → central brain", reward + Vector2(24, 96), 11, Color(REWARD, 0.8))
	_text("out 2–4: nowhere to land", reward + Vector2(24, 111), 11, Color(REWARD, 0.6))
	# modules
	_module(sight, br, 0, 3, 12, "SIGHT  3×12", SIGHT, "vision slice → top row, cols 2–9")
	_module(touch, br, 3, 3, 12, "TOUCH  3×12", TOUCH, "whiskers / blocked → top row, cols 2–9")
	_module(central, br, 6, 3, 12, "", CENTRAL, "")
	_text("CENTRAL  3×12", central + Vector2(-150, 30), 13, CENTRAL)
	_text("moves the cat", central + Vector2(-150, 46), 11, MUTED)
	_module(reward, mbr, 0, 3, 5, "REWARD  3×5", REWARD, "satiety → top row")
	# input markers: the cells that received this bar's input
	var w: Dictionary = f["world"]
	if int(w["slice"]) >= 0:
		_input_mark(sight, 2 + int(w["slice"]), SIGHT)
	for d in 8:
		if int(w["whiskers"][d]) > 0:
			_input_mark(touch, 2 + d, TOUCH)
	_input_mark(reward, int(f["bar"]["satCell"]), REWARD)
	# unit paths for the whole bar, fading from early to late; exits into the output slots
	var origin := {0: sight, 1: touch, 2: central}
	for t: Dictionary in tracks:
		_path(t, func(rr: int, cc: int) -> Vector2:
			var b := _brain_of(rr)
			return origin[b] + Vector2(cc * (CS + CG) + CS / 2, (rr - b * 3) * (CS + CG) + CS / 2))
	for t: Dictionary in meta_tracks:
		_path(t, func(rr: int, cc: int) -> Vector2: return reward + Vector2(cc * (CS + CG) + CS / 2, rr * (CS + CG) + CS / 2))
	# output slots under the central brain, with the move direction each drives (angle wiring)
	var oy := central.y + 3 * (CS + CG) + 22
	var win := int(f["bar"]["action"])
	for s in 8:
		var x := central.x + (s + 2) * (CS + CG)
		var col := CAT if s == win else (CENTRAL if out_slots[s] > 0 else FAINT)
		draw_rect(Rect2(x, oy, CS, 16), Color(col, 0.25 if out_slots[s] == 0 else 0.5))
		draw_rect(Rect2(x, oy, CS, 16), col, false, 1.0)
		if out_slots[s] > 0:
			_text(str(out_slots[s]), Vector2(x + 7, oy + 13), 12, TEXT)
		_arrow(Vector2(x + CS / 2, oy + 30) - _dir(s) * 6, Vector2(x + CS / 2, oy + 30) + _dir(s) * 7, col, 1.5, 5)
		_text(DIRS[s], Vector2(x, oy + 52), 10, MUTED, HORIZONTAL_ALIGNMENT_CENTER, CS)
	_text("output slots → move", Vector2(central.x - 128, oy + 13), 12, MUTED)
	_text("winner: slot %d (%s) · tie 1–1 with slot 7, lowest slot wins" % [win, DIRS[win]] if out_slots.count(out_slots.max()) > 1 else "winner: slot %d (%s)" % [win, DIRS[win]],
		Vector2(central.x - 128, oy + 72), 12, CAT)
	# filmstrip: all 12 steps of the bar, the shown one outlined
	_filmstrip(Vector2(668, 560), steps)
	# legend
	var lx := 1330.0
	var ly := 330.0
	for item in [[MED, "1 unit (MEDIUM)"], [HIGH, "2 units (HIGH)"], [CELL0, "empty"]]:
		draw_rect(Rect2(lx, ly, 14, 14), item[0])
		_text(item[1], Vector2(lx + 20, ly + 12), 12, MUTED)
		ly += 20
	draw_line(Vector2(lx, ly + 7), Vector2(lx + 14, ly + 7), Color(TEXT, 0.8), 2.0)
	_text("a unit's path this bar", Vector2(lx + 20, ly + 12), 12, MUTED)
	ly += 20
	draw_rect(Rect2(lx + 1, ly + 1, 12, 12), TEXT, false, 1.5)
	_text("input cell this bar", Vector2(lx + 20, ly + 12), 12, MUTED)


func _module(o: Vector2, m: Array, r0: int, rows: int, cols: int, title: String, col: Color, sub: String) -> void:
	_text(title, o + Vector2(0, -44), 13, col)
	if title == "":
		pass
	if sub != "":
		_text(sub, o + Vector2(0, -29), 11, MUTED)
	var frame := Rect2(o - Vector2(6, 6), Vector2(cols * (CS + CG) + 9, rows * (CS + CG) + 9))
	draw_rect(frame, Color(col, 0.06))
	draw_rect(frame, Color(col, 0.5), false, 1.0)
	for r in rows:
		for c in cols:
			var v := int(m[r0 + r][c])
			var p := o + Vector2(c * (CS + CG), r * (CS + CG))
			draw_rect(Rect2(p, Vector2(CS, CS)), CELL0 if v == 0 else (MED if v == 1 else HIGH))
	# in and out ports: top row cols 2-9 and bottom row cols 2-9 (the reward brain: cols 0-4)
	var span := [2, 9] if cols == 12 else [0, 4]
	var x0: float = o.x + span[0] * (CS + CG)
	var x1: float = o.x + (span[1] + 1) * (CS + CG) - CG
	draw_line(Vector2(x0, o.y - 3), Vector2(x1, o.y - 3), Color(col, 0.9), 2.0)
	draw_line(Vector2(x0, o.y + rows * (CS + CG) + 1), Vector2(x1, o.y + rows * (CS + CG) + 1), Color(col, 0.9), 2.0)


func _input_mark(o: Vector2, c: int, col: Color) -> void:
	draw_rect(Rect2(o + Vector2(c * (CS + CG) - 2, -2), Vector2(CS + 4, CS + 4)), Color(1, 1, 1, 0.9), false, 1.5)
	_arrow(o + Vector2(c * (CS + CG) + CS / 2, -22), o + Vector2(c * (CS + CG) + CS / 2, -4), col, 1.5, 6)


## The real wiring: output column c of sight or touch feeds column c of the central brain's top row
func _wires(src: Vector2, dst: Vector2, col: Color, label: String, used: Dictionary) -> void:
	for c in range(2, 10):
		var a := src + Vector2(c * (CS + CG) + CS / 2, 3 * (CS + CG) + 2)
		var b := dst + Vector2(c * (CS + CG) + CS / 2, -6)
		var on := used.has(c)
		draw_polyline(_curve(a, b), Color(col, 0.85 if on else 0.16), 2.5 if on else 1.0, true)
	var mid := _curve(src + Vector2(5.5 * (CS + CG), 3 * (CS + CG)), dst + Vector2(5.5 * (CS + CG), -6))[8]
	_text(label, mid + Vector2(-20, 0), 11, Color(col, 0.9))


func _curve(a: Vector2, b: Vector2) -> PackedVector2Array:
	var pts := PackedVector2Array()
	for i in 17:
		var t := i / 16.0
		pts.append(Vector2(lerpf(a.x, b.x, t * t * (3 - 2 * t)), lerpf(a.y, b.y, t)))
	return pts


func _path(t: Dictionary, at: Callable) -> void:
	var cells: Array = t["cells"]
	var n := 12.0
	for i in range(1, cells.size()):
		var a: Array = cells[i - 1]
		var b: Array = cells[i]
		var alpha: float = 0.25 + 0.75 * (b[0] + 1) / n
		var past: bool = b[0] <= step_shown
		var colr := Color(TEXT, alpha if past else alpha * 0.35)
		if _brain_of(a[1]) != _brain_of(b[1]):
			# a transfer: down the wire of its column, then on to the cell it reached
			var pa: Vector2 = at.call(a[1], a[2])
			var top: Vector2 = at.call(6, a[2]) - Vector2(0, CS / 2 + 6)
			var wire := _curve(pa + Vector2(0, CS / 2 + 4), top)
			draw_polyline(wire, colr, 2.0 if past else 1.0, true)
			_arrow(top, at.call(b[1], b[2]), colr, 2.0 if past else 1.0, 6.0)
		else:
			_arrow(at.call(a[1], a[2]), at.call(b[1], b[2]), colr, 2.0 if past else 1.0, 6.0)
	for c: Array in cells:
		_text(str(int(c[0]) + 1), at.call(c[1], c[2]) + Vector2(-3, 4), 10, BG if c[0] == step_shown else Color(TEXT, 0.6))
	if t["exit"] >= 0 and cells.size() > 0:
		var last: Array = cells.back()
		var p: Vector2 = at.call(last[1], last[2])
		_arrow(p, p + Vector2(0, CS + 10), Color(TEXT, 0.7), 1.5, 6)


func _filmstrip(o: Vector2, steps: Array) -> void:
	_text("THE BAR STEP BY STEP  (sight · touch · central, stacked)", o + Vector2(0, -8), 11, MUTED)
	var cs := 4.0
	for s in steps.size():
		var m: Array = steps[s]["br"]
		var x := o.x + s * 68
		var fr := Rect2(Vector2(x - 3, o.y + 2), Vector2(12 * (cs + 1) + 5, 9 * (cs + 1) + 7))
		draw_rect(fr, Color(CAT, 0.12) if s == step_shown else Color(0, 0, 0, 0))
		draw_rect(fr, CAT if s == step_shown else FAINT, false, 1.0)
		for r in 9:
			for c in 12:
				var v := int(m[r][c])
				var y := o.y + 5 + r * (cs + 1) + (r / 3) * 1.0
				draw_rect(Rect2(x + c * (cs + 1), y, cs, cs), CELL0 if v == 0 else (MED if v == 1 else HIGH))
		_text(str(s + 1), Vector2(x, o.y + 72), 10, CAT if s == step_shown else MUTED, HORIZONTAL_ALIGNMENT_CENTER, 60)


# ---------------------------------------------------------------- senses and motor

func _senses(r: Rect2) -> void:
	_panel(r, "Senses & motor", SIGHT)
	var w: Dictionary = f["world"]
	var b: Dictionary = f["bar"]
	# sight compass
	var sc := r.position + Vector2(100, 130)
	_text("SIGHT", sc + Vector2(-80, -84), 12, SIGHT)
	_compass(sc, 62, func(k: int) -> Color: return Color(SIGHT, 0.75) if k == int(w["slice"]) else Color(SIGHT, 0.08))
	_text("slice %d → col %d" % [int(w["slice"]), 2 + int(w["slice"])], sc + Vector2(-60, 86), 12, MUTED)
	# touch compass
	var tc := r.position + Vector2(296, 130)
	_text("TOUCH", tc + Vector2(-80, -84), 12, TOUCH)
	var wh: Array = w["whiskers"]
	var blocked := bool(w["blocked"])
	_compass(tc, 62, func(k: int) -> Color: return Color(TOUCH, 0.75) if int(wh[k]) > 0 else Color(TOUCH, 0.08))
	_text("whisker: %s · blocked: %s" % [_lit_names(wh), "yes" if blocked else "no"], tc + Vector2(-86, 86), 12, MUTED)
	var gy := r.position.y + 262
	_satiety(Vector2(r.position.x + 16, gy), 74)
	# reward brain outputs
	var oy := gy + 92
	_text("REWARD BRAIN OUT", Vector2(r.position.x + 16, oy), 12, REWARD)
	for i in 5:
		var x := r.position.x + 150 + i * 30
		draw_rect(Rect2(x, oy - 13, 24, 16), Color(REWARD, 0.6) if meta_out[i] > 0 else Color(REWARD, 0.1))
		_text(str(meta_out[i]), Vector2(x + 8, oy), 11, TEXT)
	var scope := clampi(meta_out[0] * 40, 20, 120)
	_text("strategic scope %d bars · magnitude %d" % [scope, maxi(1, meta_out[1])], Vector2(r.position.x + 16, oy + 20), 12, MUTED)
	_badge("inferred", Vector2(r.position.x + 310, oy - 14))
	var my := oy + 54
	_outputter(Vector2(r.position.x + 16, my), 46)
	_move_compass(Vector2(r.position.x + 16, my + 104))


func _satiety(o: Vector2, cw: float) -> void:
	var b: Dictionary = f["bar"]
	_text("SATIETY  (reward brain input)", o, 12, REWARD)
	var names := ["starving", "hungry", "", "", "full"]
	for i in 5:
		var x := o.x + i * cw
		var on := i == int(b["satCell"])
		draw_rect(Rect2(x, o.y + 10, cw - 4, 20), Color(REWARD, 0.7) if on else Color(REWARD, 0.1))
		_text(names[i], Vector2(x, o.y + 46), 11, MUTED, HORIZONTAL_ALIGNMENT_CENTER, cw - 4)
	_text("store %.2f (+1 a catch, 200-bar decay)" % float(b["satiety"]), o + Vector2(0, 64), 12, MUTED)


## Units out of each output slot this bar; the winning slot in the cat's colour.
func _outputter(o: Vector2, pitch: float) -> void:
	var win := int(f["bar"]["action"])
	_text("OUTPUTTER  (units out of each slot this bar)", o, 12, CENTRAL)
	for s in 8:
		var x := o.x + s * pitch
		var h: float = 22.0 * out_slots[s]
		draw_rect(Rect2(x, o.y + 60 - h, pitch - 10, h), CAT if s == win else CENTRAL)
		draw_line(Vector2(x, o.y + 60), Vector2(x + pitch - 10, o.y + 60), FAINT)
		_text(DIRS[s], Vector2(x, o.y + 76), 11, CAT if s == win else MUTED, HORIZONTAL_ALIGNMENT_CENTER, pitch - 10)


## The move made against the direction to the mouse.
func _move_compass(o: Vector2) -> void:
	var w: Dictionary = f["world"]
	var b: Dictionary = f["bar"]
	var win := int(b["action"])
	var cc := o + Vector2(94, 56)
	_text("MOVE vs MOUSE", o, 12, CAT)
	draw_arc(cc, 52, 0, TAU, 48, FAINT, 1.0, true)
	var to_mouse: Vector2 = (Vector2(w["mouseSeen"][0], w["mouseSeen"][1]) - Vector2(w["catStart"][0], w["catStart"][1])).normalized()
	_arrow(cc, cc + to_mouse * 50, MOUSE, 2.0, 9)
	_arrow(cc, cc + _dir(win) * 50, CAT, 3.0, 10)
	_text("move  %s (slot %d)" % [DIRS[win], win], cc + Vector2(70, -14), 13, CAT)
	_text("mouse %d°" % int(round(fposmod(rad_to_deg(to_mouse.angle()), 360))), cc + Vector2(70, 4), 13, MOUSE)
	_text("cos %.2f" % float(b["alignment"]), cc + Vector2(70, 24), 13, TEXT)


func _compass(c: Vector2, rad: float, fill: Callable) -> void:
	for k in 8:
		var pts := PackedVector2Array([c])
		for j in 7:
			pts.append(c + Vector2.from_angle((k + j / 6.0) * PI / 4.0) * rad)
		draw_colored_polygon(pts, fill.call(k))
		draw_line(c, c + Vector2.from_angle(k * PI / 4.0) * rad, FAINT, 1.0, true)
		var mid := Vector2.from_angle((k + 0.5) * PI / 4.0) * (rad + 10)
		_text(str(k), c + mid + Vector2(-4, 4), 10, MUTED)
	draw_arc(c, rad, 0, TAU, 48, FAINT, 1.0, true)


# ---------------------------------------------------------------- learning

func _learning(r: Rect2) -> void:
	_panel(r, "Learning", GOOD)
	# route map: every primary cell's dominant route from the current weights, brightness = sharpness
	var o := r.position + Vector2(20, 44)
	_text("ROUTE MAP  (bright: one route dominates)", o + Vector2(0, -8), 11, MUTED)
	var cs := 12.0
	var dir_vec := {0: Vector2(-1, -1), 1: Vector2(0, -1), 2: Vector2(1, -1), 3: Vector2(-1, 0), 4: Vector2(1, 0), 5: Vector2(-1, 1), 6: Vector2(0, 1), 7: Vector2(1, 1)}
	for rt: Dictionary in f["routes"]:
		var rr := int(rt["row"])
		var cc := int(rt["col"])
		var p := o + Vector2(cc * (cs + 2), rr * (cs + 2) + (rr / 3) * 4)
		var sharp := float(rt["sharp"])
		var col: Color = [SIGHT, TOUCH, CENTRAL][_brain_of(rr)]
		draw_rect(Rect2(p, Vector2(cs, cs)), Color(col, 0.08 + 0.5 * clampf((sharp - 0.15) / 0.6, 0, 1)))
		var d: Vector2 = dir_vec[int(rt["dom"])]   # .dirs order: NW N NE W E SW S SE
		draw_line(p + Vector2(cs, cs) / 2, p + Vector2(cs, cs) / 2 + d.normalized() * cs * 0.45, Color(TEXT, 0.4 + 0.6 * sharp), 1.5, true)
	# rewards this bar, derived from the rules and this bar's values
	var x := r.position.x + 330
	_text("REWARDS THIS BAR", Vector2(x, r.position.y + 36), 12, GOOD)
	_badge("derived from the reward rules and this bar's values", Vector2(x + 140, r.position.y + 23))
	var b: Dictionary = f["bar"]
	var rate := int(f["timeline"]["rate"].back())
	var bar := int(f["run"]["bars"])
	var cosv := float(b["alignment"])
	var rows := [
		[BAD, "−", "direct: punish ×4", "neutral move: cos %.2f, below the cone (0.60–0.85), not away; 4 punish calls" % cosv] if cosv < 0.6 and cosv >= -0.01
			else ([GOOD, "+", "direct: reinforce", "cos %.2f inside the cone" % cosv] if cosv >= 0.6 else [BAD, "−", "direct: punish ×4", "away move: cos %.2f" % cosv]),
		[GOOD, "+", "Hebb on every route used", "+252 per use, unconditional (both units' paths)"],
		[FAINT, "·", "catch boost", "no catch this bar"],
		[GOOD if rate >= 3 else FAINT, "+" if rate >= 3 else "·", "strategic", "%d catches in the last 200 bars (gate 3): %s" % [rate, "on, scope %d bars" % clampi(meta_out[0] * 40, 20, 120) if rate >= 3 else "off"]],
		[BAD, "−", "reward brain: punish ×1", "satiety cell %d (hungry)" % int(b["satCell"])] if int(b["satCell"]) == 1 else [FAINT, "·", "reward brain", "satiety cell %d" % int(b["satCell"])],
		[MUTED, "↓", "decay", "every synapse ×0.98–0.995 (bar %d is a multiple of 5)" % bar] if bar % 5 == 0 else [FAINT, "·", "decay", "not this bar (every 5 bars)"],
	]
	var y := r.position.y + 62
	for row: Array in rows:
		draw_rect(Rect2(x, y - 12, 16, 16), Color(row[0], 0.25))
		_text(row[1], Vector2(x + 4, y + 1), 13, row[0])
		_text(row[2], Vector2(x + 24, y + 1), 13, TEXT)
		_text(row[3], Vector2(x + 210, y + 1), 12, MUTED)
		y += 22


# ---------------------------------------------------------------- numbers

func _numbers(r: Rect2) -> void:
	_panel(r, "Numbers", TEXT)
	var tl: Dictionary = f["timeline"]
	var vis: Array = tl["visible"]
	var blk: Array = tl["blocked"]
	var al: Array = tl["align"]
	var vfrac := vis.filter(func(v: Variant) -> bool: return bool(v)).size() / float(vis.size())
	var bfrac := blk.filter(func(v: Variant) -> bool: return bool(v)).size() / float(blk.size())
	var b: Dictionary = f["bar"]
	var tiles := [
		["catches", str(int(b["catches"])), "this run"],
		["catch rate", str(int(tl["rate"].back())), "in the last 200 bars"],
		["alignment", "%.2f" % float(al.back()), "last 100 bars (−1 … 1)"],
		["mean alignment", "%.2f" % float(f["run"]["meanAlignment"]), "whole run"],
		["visible", "%d%%" % int(round(vfrac * 100)), "of the last 1,000 bars"],
		["blocked moves", "%d%%" % int(round(bfrac * 100)), "of the last 1,000 bars"],
		["satiety", "%.2f" % float(b["satiety"]), "cell %d of 0–4" % int(b["satCell"])],
		["steps per bar", str(f["brain"]["steps"].size()), "derived from the brain's size"],
	]
	for i in tiles.size():
		var x := r.position.x + 16 + (i % 4) * 188
		var y := r.position.y + 34 + (i / 4) * 78
		draw_rect(Rect2(x, y, 178, 70), Color("1c2128"))
		_text(tiles[i][0], Vector2(x + 10, y + 18), 12, MUTED)
		_text(tiles[i][1], Vector2(x + 10, y + 46), 24, TEXT)
		_text(tiles[i][2], Vector2(x + 10, y + 63), 10, MUTED)


## The same eight numbers as one row of compact tiles (full view).
func _numbers_strip(r: Rect2) -> void:
	var tl: Dictionary = f["timeline"]
	var vis: Array = tl["visible"]
	var blk: Array = tl["blocked"]
	var vfrac := vis.filter(func(v: Variant) -> bool: return bool(v)).size() / float(vis.size())
	var bfrac := blk.filter(func(v: Variant) -> bool: return bool(v)).size() / float(blk.size())
	var b: Dictionary = f["bar"]
	var tiles := [
		["catches", str(int(b["catches"])), "this run"],
		["catch rate", str(int(tl["rate"].back())), "last 200 bars"],
		["alignment", "%.2f" % float(tl["align"].back()), "last 100 bars"],
		["mean alignment", "%.2f" % float(f["run"]["meanAlignment"]), "whole run"],
		["visible", "%d%%" % int(round(vfrac * 100)), "last 1,000 bars"],
		["blocked moves", "%d%%" % int(round(bfrac * 100)), "last 1,000 bars"],
		["satiety", "%.2f" % float(b["satiety"]), "cell %d of 0–4" % int(b["satCell"])],
		["steps per bar", str(f["brain"]["steps"].size()), "from brain size"],
	]
	var tw := (r.size.x - 7 * 6) / 8.0
	for i in tiles.size():
		var x := r.position.x + i * (tw + 6)
		draw_rect(Rect2(x, r.position.y, tw, r.size.y), PANEL)
		draw_rect(Rect2(x, r.position.y, tw, r.size.y), EDGE, false, 1.0)
		_text(tiles[i][0], Vector2(x + 10, r.position.y + 18), 11, MUTED)
		_text(tiles[i][1], Vector2(x + 10, r.position.y + 48), 22, TEXT)
		_text(tiles[i][2], Vector2(x + 10, r.position.y + 68), 10, MUTED)


# ---------------------------------------------------------------- timeline

func _timeline(r: Rect2) -> void:
	_panel(r, "Timeline", MUTED)
	var tl: Dictionary = f["timeline"]
	var bars: Array = tl["bars"]
	var n := bars.size()
	var plot := Rect2(r.position + Vector2(130, 30), Vector2(r.size.x - 150, r.size.y - 50))
	draw_rect(plot, Color("10151c"))
	var X := func(i: int) -> float: return plot.position.x + plot.size.x * i / float(n - 1)
	# hidden bars shaded
	var vis: Array = tl["visible"]
	for i in n:
		if not bool(vis[i]):
			draw_rect(Rect2(X.call(i), plot.position.y, plot.size.x / n + 0.5, plot.size.y), Color(MUTED, 0.13))
	# catch rate (0 … max) and alignment (−1 … 1)
	var rate: Array = tl["rate"]
	var rmax := maxf(1.0, rate.max())
	var pr := PackedVector2Array()
	var pa := PackedVector2Array()
	for i in n:
		pr.append(Vector2(X.call(i), plot.end.y - plot.size.y * float(rate[i]) / rmax))
		pa.append(Vector2(X.call(i), plot.position.y + plot.size.y * (1 - (float(tl["align"][i]) + 1) / 2)))
	draw_line(Vector2(plot.position.x, plot.position.y + plot.size.y / 2), Vector2(plot.end.x, plot.position.y + plot.size.y / 2), FAINT)
	draw_polyline(pa, Color(CAT, 0.9), 1.5, true)
	draw_polyline(pr, Color(GOOD, 0.9), 1.5, true)
	# events: catches above, blocked moves below
	for i in n:
		if bool(tl["caught"][i]):
			draw_line(Vector2(X.call(i), plot.position.y - 6), Vector2(X.call(i), plot.position.y + 2), GOOD, 2.0)
		if bool(tl["blocked"][i]):
			draw_line(Vector2(X.call(i), plot.end.y - 2), Vector2(X.call(i), plot.end.y + 4), Color(TOUCH, 0.7), 1.0)
	draw_line(Vector2(plot.end.x, plot.position.y - 6), Vector2(plot.end.x, plot.end.y + 6), CAT, 2.0)
	_text("bar %s" % _thousands(int(bars.back())), Vector2(plot.end.x - 60, plot.end.y + 16), 11, CAT)
	_text(_thousands(int(bars[0])), Vector2(plot.position.x, plot.end.y + 16), 11, MUTED)
	# legend
	var lx := r.position.x + 12
	_text("— catch rate", Vector2(lx, r.position.y + 46), 11, GOOD)
	_text("— alignment", Vector2(lx, r.position.y + 62), 11, CAT)
	_text("▒ mouse hidden", Vector2(lx, r.position.y + 78), 11, MUTED)
	_text("| catch  | blocked", Vector2(lx, r.position.y + 94), 11, TOUCH)
