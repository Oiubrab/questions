extends RefCounted
## The scripted cats, for comparison with the brain (obstacles plan W.0). Each picks a direction every tick:
##   random    anywhere
##   greedy    straight at the mouse, through walls
##   reactive  the best a cat without memory can do: along one of the two edges of the slice it sees; at random when it
##             doesn't see the mouse
##   persist   like reactive, but keeps its last heading while the mouse is hidden
##   planner   the shortest way around the walls: the ceiling in a world with walls
##   instincts a teacher's (pain plan, the user's idea of 2026-12-28): away from dogs that are near, else to the mouse it sees, never into a wall;
##             it says nothing (-1) when there is nothing to teach, and the cat goes its own way. It goes only by what the cat can see
## How fast they go (cat-speed plan S.1): at policy-pace, or by the situation with --policy-paces "far:near:blind:wall": the paces when it
## sees the mouse further than policy-near away, when it sees it nearer, when it sees none, and when a whisker feels a wall (which goes first).
## Their coin tosses last policy-hold-s seconds, so a finer tick rate doesn't make them wander less.

const World := preload("res://game/world.gd")
const Geo := preload("res://game/geometry.gd")

const PLAN_ORDER: Array[int] = [5, 6, 7, 4, 0, 3, 2, 1]   # the order q tries the planner's moves in: the first best one wins

var kind: String
var rng := RandomNumberGenerator.new()    # its own: the world's draws don't depend on who moves the cat
var hold: int                 # ticks a toss lasts
var look: float               # how far ahead the planner tries each direction
var plan_cell: float
var plan_clear: float
var paces: Array[float] = []      # far, near, blind, wall
var near: float
var shy_of_dogs: float        # instincts: a dog nearer than this is run from (edge to edge) ...
var shy_of_walls: float       # ... and a way is free if no wall is this close along it
var fast: float
var _left := 0                # ticks before the next toss
var _coin := 0
var _any := 0
var _last := -1               # the last direction chosen with the mouse in sight
var _mapped: RefCounted = null    # the walls the planner's map was made for


## `who`: which script; by default the one that has the cat (--controller), otherwise the one that teaches (--teacher).
func _init(cfg: Dictionary, who := "") -> void:
	kind = who if who != "" else str(cfg["controller"])
	rng.seed = hash([cfg["seed"], "policy"])
	hold = maxi(1, roundi(cfg["policy-hold-s"] * cfg["tick-rate"]))
	look = cfg["plan-look"]
	plan_cell = cfg["plan-cell"]
	plan_clear = cfg["plan-clear"]
	paces = parse_paces(cfg["policy-paces"])
	if paces.is_empty():
		var p: float = cfg["policy-pace"]
		paces.assign([p, p, p, p])
	near = cfg["policy-near"]
	shy_of_dogs = cfg["teach-dog"]
	shy_of_walls = cfg["teach-wall"]
	fast = cfg["steer-fastest"]


## "far:near:blind:wall" -> four paces; empty if it can't be read.
static func parse_paces(text: String) -> Array[float]:
	var out: Array[float] = []
	for x in text.split(":"):
		if not x.is_valid_float() or x.to_float() <= 0.0:
			return []
		out.append(x.to_float())
	if out.size() != 4:
		out.clear()
	return out


## How fast it goes this tick.
func pace(w: World) -> float:
	if kind == "instincts":      # as fast as it can, but not past a mouse that is near, nor along a wall
		return 1.0 if w.wall_gap < shy_of_walls or (w.vision >= 0 and w.distance() < near) else fast
	if w.touch.max() > 0:
		return paces[3]
	if w.vision < 0:
		return paces[2]
	return paces[0] if w.distance() > near else paces[1]


func choose(w: World) -> int:
	if _left == 0:
		_left = hold
		_coin = rng.randi_range(0, 1)
		_any = rng.randi_range(0, 7)
	_left -= 1
	var dx := Geo.delta(w.cat_x, w.mouse_x, w.field)
	var dy := Geo.delta(w.cat_y, w.mouse_y, w.field)
	match kind:
		"greedy":
			return posmod(roundi(atan2(dy, dx) / (TAU / 8)), 8)
		"planner":
			return _plan(w, dx, dy)
		"instincts":
			return _instinct(w, dx, dy)
		"reactive", "persist":
			if w.vision >= 0:
				_last = roundi((w.vision + _coin) * 8.0 / w.slices) % 8
				return _last
			if kind == "persist" and _last >= 0:
				return _last
	return _any


## Of the ways that are free of walls, the nearest to the one it wants: away from the dogs that are near, the nearer the more; else to the mouse
## in sight; else straight on, when a wall is ahead. Nothing of all that: -1.
func _instinct(w: World, dx: float, dy: float) -> int:
	var away := Vector2.ZERO
	for d in w.dogs:
		var x := Geo.delta(w.cat_x, d.x, w.field)
		var y := Geo.delta(w.cat_y, d.y, w.field)
		var gap := maxf(0.0, sqrt(x * x + y * y) - w.cat_size - d.size)
		if gap < shy_of_dogs and w.in_view(x, y, d.size):
			away -= Vector2(x, y).normalized() * (1.0 - gap / shy_of_dogs)
	var clear := shy_of_walls
	var want := w.facing
	if away.length() > World.TOO_SHORT:
		want = away.angle()
	elif w.vision >= 0:
		want = atan2(dy, dx)
		clear = minf(clear, w.distance())
	elif w.walls.hit(w.cat_x, w.cat_y, clear * cos(want), clear * sin(want), w.cat_size) >= 1.0:
		return -1
	var best := -1
	var nearest := INF
	for d in 8:
		var a := d * TAU / 8
		var off := absf(angle_difference(a, want))
		if off < nearest and w.walls.hit(w.cat_x, w.cat_y, clear * cos(a), clear * sin(a), w.cat_size) >= 1.0:
			nearest = off
			best = d
	return best


## Of the 8 directions, the one that passes the mouse, or else ends nearest to it by a way around the walls.
func _plan(w: World, dx: float, dy: float) -> int:
	if _mapped != w.walls:
		_mapped = w.walls
		w.walls.map_out(plan_cell, maxf(plan_clear, w.cat_size))
	for d in PLAN_ORDER:
		if Geo.path_distance(look * cos(d * TAU / 8), look * sin(d * TAU / 8), dx, dy) < w.catch_radius:
			return d
	w.walls.plan_to(w.mouse_x, w.mouse_y)
	var ahead := look * maxf(1.0, pace(w))      # at least as far as it will go
	var best := PLAN_ORDER[0]
	var nearest := INF
	for d in PLAN_ORDER:
		var ex := ahead * cos(d * TAU / 8)
		var ey := ahead * sin(d * TAU / 8)
		if w.walls.hit(w.cat_x, w.cat_y, ex, ey, w.cat_size) >= 1.0:
			var left := w.walls.distance_to_goal(w.cat_x + ex, w.cat_y + ey)
			if left < nearest:
				nearest = left
				best = d
	return best
