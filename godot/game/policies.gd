extends RefCounted
## The scripted cats, for comparison with the brain (obstacles plan W.0). Each picks a direction every tick:
##   random    anywhere
##   greedy    straight at the mouse, through walls
##   reactive  the best a cat without memory can do: along one of the two edges of the slice it sees; at random when it
##             doesn't see the mouse
##   persist   like reactive, but keeps its last heading while the mouse is hidden
##   planner   the shortest way around the walls: the ceiling in a world with walls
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
var _left := 0                # ticks before the next toss
var _coin := 0
var _any := 0
var _last := -1               # the last direction chosen with the mouse in sight
var _mapped: RefCounted = null    # the walls the planner's map was made for


func _init(cfg: Dictionary) -> void:
	kind = cfg["controller"]
	rng.seed = hash([cfg["seed"], "policy"])
	hold = maxi(1, roundi(cfg["policy-hold-s"] * cfg["tick-rate"]))
	look = cfg["plan-look"]
	plan_cell = cfg["plan-cell"]
	plan_clear = cfg["plan-clear"]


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
		"reactive", "persist":
			if w.vision >= 0:
				_last = roundi((w.vision + _coin) * 8.0 / w.slices) % 8
				return _last
			if kind == "persist" and _last >= 0:
				return _last
	return _any


## Of the 8 directions, the one that passes the mouse, or else ends nearest to it by a way around the walls.
func _plan(w: World, dx: float, dy: float) -> int:
	if _mapped != w.walls:
		_mapped = w.walls
		w.walls.map_out(plan_cell, maxf(plan_clear, w.cat_size))
	for d in PLAN_ORDER:
		if Geo.path_distance(look * cos(d * TAU / 8), look * sin(d * TAU / 8), dx, dy) < w.catch_radius:
			return d
	w.walls.plan_to(w.mouse_x, w.mouse_y)
	var best := PLAN_ORDER[0]
	var nearest := INF
	for d in PLAN_ORDER:
		var ex := look * cos(d * TAU / 8)
		var ey := look * sin(d * TAU / 8)
		if w.walls.hit(w.cat_x, w.cat_y, ex, ey, w.cat_size) >= 1.0:
			var left := w.walls.distance_to_goal(w.cat_x + ex, w.cat_y + ey)
			if left < nearest:
				nearest = left
				best = d
	return best
