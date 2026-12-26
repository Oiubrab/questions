extends Control
## The field, drawn from the simulation's latest snapshot. Between two ticks the animals glide from where they were to
## where they are, so the picture trails the world by at most one tick. Edges wrap: an animal near one is drawn on both
## sides.

const Geo := preload("res://game/geometry.gd")
const Hud := preload("res://game/hud.gd")
const Walls := preload("res://game/walls.gd")
const CATCH_FLASH_S := 0.7
const BITE_SHAKE := 0.9        # how far the bitten cat is thrown about, in units ...
const BITE_LUNGE := 2.5        # ... and how far the dog leaps at it
## The drawings' scale for a body of radius 1, so that a body fills its circle (one without a size is drawn as if it had the usual one)
const CAT_FILLS := 0.62
const MOUSE_FILLS := 0.62
const DOG_FILLS := 0.25
const USUAL := [1.0, 1.0, 3.0]
const WALL := Color("39424f")
const SIGHT_REACH := 32.0     # how far the vision wedge is drawn, in units (the eyes themselves see the whole field)

var v := {}
var heading := 0.0            # the drawn cat turns smoothly
var mouse_heading := 0.0      # and so does the mouse
var turned := {}              # the other animals' headings, by their place in the snapshot
var walls: Walls = null       # those in the snapshot, to cut the drawn sight short at them
var stride := 0.0             # distance walked, drives the legs


func _init() -> void:
	clip_contents = true


func _process(delta: float) -> void:
	if v.is_empty():
		return
	var d: Vector2 = v["going"]
	if d != Vector2.ZERO:
		heading = lerp_angle(heading, d.angle(), 1.0 - exp(-14.0 * delta))
		if not v["paused"]:
			stride += delta * 14.0
	var m: Vector2 = v["mouseDelta"]
	if m != Vector2.ZERO:
		mouse_heading = lerp_angle(mouse_heading, m.angle(), 1.0 - exp(-14.0 * delta))
	var i := 0
	for a: Array in v["others"] + v["dogs"]:
		if a[1] != Vector2.ZERO:
			turned[i] = lerp_angle(turned.get(i, 0.0), a[1].angle(), 1.0 - exp(-14.0 * delta))
		i += 1
	if walls == null or walls.rects != v["walls"]:
		walls = Walls.new(v["field"], v["walls"])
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
	for r: PackedFloat64Array in v["walls"]:
		var box := Rect2(r[0] * k, r[1] * k, (r[2] - r[0]) * k, (r[3] - r[1]) * k)
		draw_rect(box, WALL)
		draw_rect(box, WALL.lightened(0.25), false, 1.5)
	if v["tick"] == 0 or walls == null:
		return
	var cat := gliding(v, v["cat"], v["catDelta"])
	var mouse := gliding(v, v["mouse"], v["mouseDelta"])
	for i in v["trailMice"].size():
		_trail(v["trailMice"][i], k, field, Hud.MOUSE, 0.25 if i == v["target"] else 0.12)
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
				# as far as the first wall (unless they can be seen through: then the mouse shows behind one)
				var ray := Vector2.from_angle((v["vision"] + j / 12.0) * TAU / n) * reach
				pts.append(g + ray * minf(1.0, walls.hit(cat.x, cat.y, ray.x / k, ray.y / k)))
			for j in range(1, 13):
				# (one triangle at a time: cut short by walls, the whole wedge may be too thin in places to fill)
				if absf((pts[j] - g).cross(pts[j + 1] - g)) > 1.0:
					draw_colored_polygon(PackedVector2Array([g, pts[j], pts[j + 1]]), Color(Hud.SIGHT, 0.13))
			draw_line(g, g + to, Color(Hud.SIGHT, 0.45), 1.5, true)

	# the watching brain's own idea of where to go, while a person drives
	if v["person"] and v["ghost"] >= 0:
		var e := Vector2.from_angle(v["ghost"] * TAU / 8) * 13.0 * k
		for g: Vector2 in _copies(c, 13.0 * k):
			Hud.arrow(self, g + e * 0.35, g + e, Color(Hud.CENTRAL, 0.75), 3.0, 14.0)

	# a catch or a bite: a ring where it happened
	for ring: Array in [[v["catch"], Hud.GOOD], [v["bite"], Hud.BAD]]:
		if ring[0].is_empty():
			continue
		var age: float = (Time.get_ticks_usec() - ring[0]["us"]) / 1e6
		if age < CATCH_FLASH_S:
			var t := age / CATCH_FLASH_S
			var at := Vector2(ring[0]["x"], ring[0]["y"]) * k
			for g: Vector2 in _copies(at, 12.0 * k):
				draw_arc(g, (2.0 + 9.0 * t) * k, 0, TAU, 48, Color(ring[1], 1.0 - t), 4.0, true)

	# whiskers, where there are walls to feel: those that touch one, and the way that was barred
	if not v["walls"].is_empty():
		for g: Vector2 in _copies(c, 6.0 * k):
			for i in 8:
				var dir := Vector2.from_angle(i * TAU / 8)
				var barred: bool = v["blockedDir"] == i
				draw_line(g, g + dir * v["whisker"] * k, Hud.BAD if barred else Color(Hud.TOUCH, 0.9 if v["touch"][i] else 0.12), 3.0 if barred else 2.0, true)

	# a mouse the cat can't see: a ghost where it is, and a mark where it was last seen
	if not v["visible"] and v["seenAt"] != Vector2.ZERO:
		for g: Vector2 in _copies(v["seenAt"] * k, 5.0 * k):
			draw_arc(g, 2.6 * k, 0, TAU, 32, Color(Hud.SIGHT, 0.5), 1.5, true)
			draw_string(ThemeDB.fallback_font, g + Vector2(-20, 7), "?", HORIZONTAL_ALIGNMENT_CENTER, 40, 20, Color(Hud.SIGHT, 0.8))
	var big := [0, 1, 2].map(func(j: int) -> float: return v["sizes"][j] if v["sizes"][j] > 0.0 else USUAL[j])
	for g: Vector2 in _copies(mouse * k, 4.0 * k * big[1]):
		_body(g, v["sizes"][1] * k, Hud.MOUSE)
		_mouse(g, k * MOUSE_FILLS * big[1], mouse_heading, 1.0 if v["visible"] else 0.3)
	var i := 0
	for a: Array in v["others"]:
		for g: Vector2 in _copies(gliding(v, a[0], a[1]) * k, 4.0 * k * big[1]):
			_body(g, v["sizes"][1] * k, Hud.MOUSE)
			_mouse(g, k * MOUSE_FILLS * big[1], turned.get(i, 0.0), 0.65)
		i += 1
	var hurt := 0.0                # 1 at the bite, falling to 0
	if not v["bite"].is_empty():
		hurt = maxf(0.0, 1.0 - (Time.get_ticks_usec() - v["bite"]["us"]) / 1e6 / CATCH_FLASH_S)
	for d: Array in v["dogs"]:
		var bit := hurt if v["dogs"].size() == 1 or d[2] == "rests" else 0.0    # of several, the one that rests is the one that bit
		for g: Vector2 in _copies(gliding(v, d[0], d[1]) * k, 4.0 * k * big[2]):
			_body(g, v["sizes"][2] * k, Hud.DOG)
			_dog(g, k * DOG_FILLS * big[2], turned.get(i, 0.0), d[2], bit)
		i += 1
	# a bitten cat turns red and is shaken, until the bite's ring has faded
	var shake := Vector2(sin(hurt * 43.0), cos(hurt * 31.0)) * hurt * BITE_SHAKE * k
	for g: Vector2 in _copies(c, 7.0 * k * big[0]):
		_body(g, v["sizes"][0] * k, Hud.CAT)
		_cat(g + shake, k * CAT_FILLS * big[0], Hud.CAT.lerp(Hud.BAD, hurt))
	draw_set_transform(Vector2.ZERO)


## Where an animal is now, on its way through the tick's step `by` to `to`: as far as the wall clock is through the tick.
static func gliding(view: Dictionary, to: Vector2, by: Vector2) -> Vector2:
	var part := 1.0
	if not view["paused"] and view["periodUs"] > 0 and view["status"] == "running":
		part = clampf(float(Time.get_ticks_usec() - view["tickUs"]) / view["periodUs"], 0.0, 1.0)
	return (to - by * (1.0 - part)).posmod(view["field"])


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
func _cat(at: Vector2, sz: float, coat := Hud.CAT) -> void:
	draw_set_transform(at, heading, Vector2(sz, sz))
	var dark := coat.darkened(0.35)
	var tail := PackedVector2Array()
	for i in 12:
		var t := i / 11.0
		tail.append(Vector2(-3.6 - 4.6 * t, sin(stride * 0.5 + t * 3.2) * 1.5 * t))
	draw_polyline(tail, coat, 0.9, true)
	for leg: Array in [[1.8, 1.7, 0.0], [1.8, -1.7, PI], [-2.4, 1.8, PI], [-2.4, -1.8, 0.0]]:
		_ellipse(Vector2(leg[0] + sin(stride + leg[2]) * 1.0, leg[1]), 1.1, 0.65, dark)
	_ellipse(Vector2(-0.8, 0), 3.6, 2.0, coat)
	for x: float in [-2.6, -1.2, 0.2]:
		draw_line(Vector2(x, -1.3), Vector2(x - 0.3, 1.3), dark, 0.45, true)
	var h := Vector2(3.4, 0)
	for s: float in [-1.0, 1.0]:
		draw_colored_polygon(PackedVector2Array([h + Vector2(-1.1, 0.7 * s), h + Vector2(0.6, 1.7 * s), h + Vector2(-0.9, 2.7 * s)]), dark)
	draw_circle(h, 1.9, coat)
	for s: float in [-1.0, 1.0]:
		draw_circle(h + Vector2(0.85, 0.75 * s), 0.38, Hud.BG)
		draw_line(h + Vector2(1.6, 0.3 * s), h + Vector2(2.6, 1.5 * s), Color(Hud.TEXT, 0.5), 0.12, true)
	draw_circle(h + Vector2(1.75, 0), 0.3, Color("8a4b14"))


## The circle an animal takes up in the world: what is seen of it, and what can be touched.
func _body(at: Vector2, radius: float, col: Color) -> void:
	draw_set_transform(Vector2.ZERO)
	if radius > 0.0:
		draw_circle(at, radius, Color(col, 0.10))
		draw_arc(at, radius, 0, TAU, 40, Color(col, 0.35), 1.0, true)


func _mouse(at: Vector2, sz: float, facing: float, alpha: float) -> void:
	draw_set_transform(at, facing, Vector2(sz, sz))
	var pink := Color("d8a0a0", alpha)
	var tail := PackedVector2Array()
	for i in 8:
		var t := i / 7.0
		tail.append(Vector2(-1.7 - 2.8 * t, sin(t * 5.0) * 0.6))
	draw_polyline(tail, pink, 0.3, true)
	_ellipse(Vector2.ZERO, 2.0, 1.25, Color(Hud.MOUSE, alpha))
	for s: float in [-1.0, 1.0]:
		draw_circle(Vector2(1.0, 1.05 * s), 0.65, pink)
		draw_circle(Vector2(1.55, 0.4 * s), 0.18, Color(Hud.BG, alpha))
	draw_circle(Vector2(2.05, 0), 0.22, pink)


## The dog: bigger than the cat, square-shouldered, with hanging ears and a red collar. `mood`: see world.gd; `bite`: 1 as
## it bites, falling to 0.
func _dog(at: Vector2, sz: float, facing: float, mood: String, bite: float) -> void:
	# it leaps forward and back again
	at += Vector2.from_angle(facing) * (sin(bite * PI) * BITE_LUNGE) * sz
	draw_set_transform(at, facing, Vector2(sz, sz))
	var coat := Hud.DOG
	var dark := coat.darkened(0.4)
	var now := Time.get_ticks_msec()
	var run := 1.3 if mood == "chases" and not v["paused"] else 0.0       # how far its legs swing
	draw_line(Vector2(-4.0, 0), Vector2(-6.4, sin(now / 90.0) * (0.3 if mood == "rests" else 1.2)), coat, 0.9, true)
	for leg: Array in [[2.2, 2.0, 0.0], [2.2, -2.0, PI], [-2.8, 2.0, PI], [-2.8, -2.0, 0.0]]:
		_ellipse(Vector2(leg[0] + sin(now / 45.0 + leg[2]) * run, leg[1]), 1.2, 0.7, dark)
	_ellipse(Vector2(-0.6, 0), 4.2, 2.3, coat)
	draw_line(Vector2(3.0, -1.6), Vector2(3.0, 1.6), Hud.BAD, 0.6, true)
	draw_circle(Vector2(4.4, 0), 1.9, coat)
	var open := maxf(bite, 0.45 if mood == "chases" else 0.0)              # its jaws
	if open > 0.0:
		draw_circle(Vector2(6.2, 0), 0.9, Hud.BAD)
	for s: float in [-1.0, 1.0]:
		_ellipse(Vector2(6.0, 0.9 * s * open), 1.3, 0.9 - 0.35 * open, coat, 0.35 * s * open)
		_ellipse(Vector2(3.9, 1.9 * s), 1.2, 0.6, dark)
		if mood == "rests" and bite == 0.0:
			draw_line(Vector2(4.8, 0.8 * s), Vector2(5.4, 0.8 * s), Hud.BG, 0.2, true)
		else:
			draw_circle(Vector2(5.1, 0.8 * s), 0.3, Hud.BG)
	draw_circle(Vector2(7.1, 0), 0.4, Hud.BG)
	draw_set_transform(Vector2.ZERO)
	if mood == "chases":
		draw_string(ThemeDB.fallback_font, at + Vector2(-20, -5.0 * sz), "!", HORIZONTAL_ALIGNMENT_CENTER, 40, 26, Hud.BAD)
