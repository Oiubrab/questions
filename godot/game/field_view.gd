extends Control
## The field, drawn from the simulation's latest snapshot. Between two ticks the animals glide from where they were to
## where they are, so the picture trails the world by at most one tick. Edges wrap: an animal near one is drawn on both
## sides.

const Geo := preload("res://game/geometry.gd")
const Hud := preload("res://game/hud.gd")
const CATCH_FLASH_S := 0.7
const SIGHT_REACH := 32.0     # how far the vision wedge is drawn, in units (the eyes themselves see the whole field)

var v := {}
var heading := 0.0            # the drawn cat turns smoothly
var mouse_heading := 0.0      # and so does the mouse
var stride := 0.0             # distance walked, drives the legs


func _init() -> void:
	clip_contents = true


func _process(delta: float) -> void:
	if v.is_empty():
		return
	var d: Vector2 = v["catDelta"]
	if d != Vector2.ZERO:
		heading = lerp_angle(heading, d.angle(), 1.0 - exp(-14.0 * delta))
		if not v["paused"]:
			stride += delta * 14.0
	var m: Vector2 = v["mouseDelta"]
	if m != Vector2.ZERO:
		mouse_heading = lerp_angle(mouse_heading, m.angle(), 1.0 - exp(-14.0 * delta))
	queue_redraw()


func _draw() -> void:
	draw_rect(Rect2(Vector2.ZERO, size), Color("10151c"))
	if v.is_empty():
		return
	var field: float = v["field"]
	var k := size.x / field
	for i in range(1, 10):
		draw_line(Vector2(i * size.x / 10, 0), Vector2(i * size.x / 10, size.y), Color(Hud.FAINT, 0.35))
		draw_line(Vector2(0, i * size.y / 10), Vector2(size.x, i * size.y / 10), Color(Hud.FAINT, 0.35))
	if v["tick"] == 0:
		return
	# how far through the current tick the wall clock is
	var part := 1.0
	if not v["paused"] and v["periodUs"] > 0 and v["status"] == "running":
		part = clampf(float(Time.get_ticks_usec() - v["tickUs"]) / v["periodUs"], 0.0, 1.0)
	var cat: Vector2 = (v["cat"] - v["catDelta"] * (1.0 - part)).posmod(field)
	var mouse: Vector2 = (v["mouse"] - v["mouseDelta"] * (1.0 - part)).posmod(field)
	_trail(v["trailMouse"], k, field, Hud.MOUSE, 0.25)
	_trail(v["trailCat"], k, field, Hud.CAT, 0.45)

	# sight: the lit slice, and the line to the nearest copy of the mouse
	var c := cat * k
	var to := Vector2(Geo.delta(cat.x, mouse.x, field), Geo.delta(cat.y, mouse.y, field)) * k
	var n: int = v["slices"]
	for g: Vector2 in _copies(c, SIGHT_REACH * k):
		for s in n:
			draw_line(g, g + Vector2.from_angle(s * TAU / n) * SIGHT_REACH * k, Color(Hud.SIGHT, 0.12), 1.0, true)
	if v["vision"] >= 0:
		var reach := maxf(SIGHT_REACH * k, to.length() + 14.0)
		for g: Vector2 in _copies(c, reach):
			var pts := PackedVector2Array([g])
			for j in 13:
				pts.append(g + Vector2.from_angle((v["vision"] + j / 12.0) * TAU / n) * reach)
			draw_colored_polygon(pts, Color(Hud.SIGHT, 0.13))
			draw_line(g, g + to, Color(Hud.SIGHT, 0.45), 1.5, true)

	# the watching brain's own idea of where to go, while a person drives
	if v["person"] and v["ghost"] >= 0:
		var e := Vector2(Geo.DIR_X[v["ghost"]], Geo.DIR_Y[v["ghost"]]).normalized() * 13.0 * k
		for g: Vector2 in _copies(c, 13.0 * k):
			Hud.arrow(self, g + e * 0.35, g + e, Color(Hud.CENTRAL, 0.75), 3.0, 14.0)

	# a catch: a ring where it happened
	if not v["catch"].is_empty():
		var age: float = (Time.get_ticks_usec() - v["catch"]["us"]) / 1e6
		if age < CATCH_FLASH_S:
			var t := age / CATCH_FLASH_S
			var at := Vector2(v["catch"]["x"], v["catch"]["y"]) * k
			for g: Vector2 in _copies(at, 12.0 * k):
				draw_arc(g, (2.0 + 9.0 * t) * k, 0, TAU, 48, Color(Hud.GOOD, 1.0 - t), 4.0, true)

	for g: Vector2 in _copies(mouse * k, 4.0 * k):
		_mouse(g, k * 0.62)
	for g: Vector2 in _copies(c, 7.0 * k):
		_cat(g, k * 0.62)
	draw_set_transform(Vector2.ZERO)


## p, and its copies across the edges it is within `margin` pixels of.
func _copies(p: Vector2, margin: float) -> Array[Vector2]:
	var out: Array[Vector2] = []
	for ox: int in [-1, 0, 1]:
		for oy: int in [-1, 0, 1]:
			var q := p + Vector2(ox, oy) * size
			if q.x > -margin and q.x < size.x + margin and q.y > -margin and q.y < size.y + margin:
				out.append(q)
	return out


func _trail(pts: Array, k: float, field: float, col: Color, alpha: float) -> void:
	for i in range(1, pts.size()):
		var a: Vector2 = pts[i - 1]
		var b: Vector2 = pts[i]
		var step := Vector2(Geo.delta(a.x, b.x, field), Geo.delta(a.y, b.y, field))
		var c := Color(col, alpha * i / pts.size())
		draw_line(a * k, (a + step) * k, c, 2.0, true)
		if not (a + step).is_equal_approx(b):   # it crossed an edge: the rest of the step, on the other side
			draw_line((b - step) * k, b * k, c, 2.0, true)


func _ellipse(at: Vector2, rx: float, ry: float, col: Color, turn := 0.0) -> void:
	var pts := PackedVector2Array()
	for i in 24:
		pts.append(at + Vector2(cos(i * TAU / 24) * rx, sin(i * TAU / 24) * ry).rotated(turn))
	draw_colored_polygon(pts, col)


## The cat from above, facing +x in its own space; its middle is the cat's position. About 9 by 5 in its own units.
func _cat(at: Vector2, sz: float) -> void:
	draw_set_transform(at, heading, Vector2(sz, sz))
	var dark := Hud.CAT.darkened(0.35)
	var tail := PackedVector2Array()
	for i in 12:
		var t := i / 11.0
		tail.append(Vector2(-3.6 - 4.6 * t, sin(stride * 0.5 + t * 3.2) * 1.5 * t))
	draw_polyline(tail, Hud.CAT, 0.9, true)
	for leg: Array in [[1.8, 1.7, 0.0], [1.8, -1.7, PI], [-2.4, 1.8, PI], [-2.4, -1.8, 0.0]]:
		_ellipse(Vector2(leg[0] + sin(stride + leg[2]) * 1.0, leg[1]), 1.1, 0.65, dark)
	_ellipse(Vector2(-0.8, 0), 3.6, 2.0, Hud.CAT)
	for x: float in [-2.6, -1.2, 0.2]:
		draw_line(Vector2(x, -1.3), Vector2(x - 0.3, 1.3), dark, 0.45, true)
	var h := Vector2(3.4, 0)
	for s: float in [-1.0, 1.0]:
		draw_colored_polygon(PackedVector2Array([h + Vector2(-1.1, 0.7 * s), h + Vector2(0.6, 1.7 * s), h + Vector2(-0.9, 2.7 * s)]), dark)
	draw_circle(h, 1.9, Hud.CAT)
	for s: float in [-1.0, 1.0]:
		draw_circle(h + Vector2(0.85, 0.75 * s), 0.38, Hud.BG)
		draw_line(h + Vector2(1.6, 0.3 * s), h + Vector2(2.6, 1.5 * s), Color(Hud.TEXT, 0.5), 0.12, true)
	draw_circle(h + Vector2(1.75, 0), 0.3, Color("8a4b14"))


func _mouse(at: Vector2, sz: float) -> void:
	draw_set_transform(at, mouse_heading, Vector2(sz, sz))
	var tail := PackedVector2Array()
	for i in 8:
		var t := i / 7.0
		tail.append(Vector2(-1.7 - 2.8 * t, sin(t * 5.0) * 0.6))
	draw_polyline(tail, Color("d8a0a0"), 0.3, true)
	_ellipse(Vector2.ZERO, 2.0, 1.25, Hud.MOUSE)
	for s: float in [-1.0, 1.0]:
		draw_circle(Vector2(1.0, 1.05 * s), 0.65, Color("d8a0a0"))
		draw_circle(Vector2(1.55, 0.4 * s), 0.18, Hud.BG)
	draw_circle(Vector2(2.05, 0), 0.22, Color("d8a0a0"))
