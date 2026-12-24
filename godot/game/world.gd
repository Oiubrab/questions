extends RefCounted
## The world: the wrapped field, the mouse, the cat's body (position, stomach), sight and catches (viewer plan G2.1).
## A port of the open world in q/programs/cat_mouse/world_side.q, rule for rule and in the same order, except that the
## mouse runs like an animal by default (mouse_gait.gd); --mouse-moves jumps restores q's random steps. It knows nothing
## of brains, screens or clocks: sim.gd calls advance() once a tick and apply() for each move.

const Geo := preload("res://game/geometry.gd")
const MouseGait := preload("res://game/mouse_gait.gd")

# Settings (defaults and meanings in settings.gd)
var field: float
var mouse_step: float
var mouse_every: int
var mouse_frames: int
var move_scale: float
var catch_radius: float
var spawn_min: float
var spawn_max: float
var satiety_decay: float
var slices: int

var rng := RandomNumberGenerator.new()
var tick := 0
var cat_x: float
var cat_y: float
var mouse_x: float
var mouse_y: float
var gait: MouseGait       # how the mouse runs; null when it jumps
var satiety := 0.0        # the stomach: +1 a catch, leaking away on world time
var catches := 0
var dist_before: float    # the distance to the mouse before anything moved this tick
var vision := -1          # the slice the mouse is seen in


func _init(cfg: Dictionary) -> void:
	field = cfg["field-size"]
	mouse_step = cfg["mouse-step"]
	mouse_every = cfg["mouse-every"]
	mouse_frames = cfg["mouse-frames"]
	move_scale = cfg["move-scale"]
	catch_radius = cfg["catch-radius"]
	spawn_min = cfg["spawn-min"]
	spawn_max = cfg["spawn-max"]
	satiety_decay = exp(-1.0 / float(cfg["satiety-tau"]))
	slices = cfg["vision-slices"]
	rng.seed = cfg["seed"]
	mouse_x = field / 2.0
	mouse_y = field / 2.0
	var p := _ring(mouse_x, mouse_y)
	cat_x = p[0]
	cat_y = p[1]
	dist_before = distance()
	if cfg["mouse-moves"] == "organic":
		gait = MouseGait.new(cfg, rng)


func distance() -> float:
	var dx := Geo.delta(cat_x, mouse_x, field)
	var dy := Geo.delta(cat_y, mouse_y, field)
	return sqrt(dx * dx + dy * dy)


## The world moves on by one tick: hunger, then the mouse, then what the cat can see.
func advance() -> void:
	tick += 1
	satiety *= satiety_decay
	dist_before = distance()
	if gait != null:
		for i in mouse_frames:
			gait.steer(rng)
			var step := gait.speed(distance()) / mouse_frames
			mouse_x = Geo.wrap(mouse_x + step * cos(gait.heading), field)
			mouse_y = Geo.wrap(mouse_y + step * sin(gait.heading), field)
	elif tick % mouse_every == 0:
		var a := rng.randf() * TAU
		mouse_x = Geo.wrap(mouse_x + mouse_step * cos(a), field)
		mouse_y = Geo.wrap(mouse_y + mouse_step * sin(a), field)
	vision = Geo.slice(Geo.delta(cat_x, mouse_x, field), Geo.delta(cat_y, mouse_y, field), slices)


## The senses message (BRAIN_WORLD_INTERFACE.md §2). It never holds a position.
func senses() -> Dictionary:
	return {"t": "senses", "v": 1, "tick": tick, "vision": vision, "dogVision": -1, "visible": true,
		"whiskers": [0, 0, 0, 0, 0, 0, 0, 0], "blocked": -1, "satiety": satiety, "goal": 1, "dist": dist_before}


## Move the body: `count` units of move_scale along direction `dir`. Returns what happened:
##   caught, dx, dy (the move, unwrapped), alignment (NAN if undefined), and judged: the values the brain's reward
##   rules read (cos, dot, dist), measured against the mouse the move was aimed at, before any respawn.
func apply(dir: int, count: int) -> Dictionary:
	var dx := Geo.DIR_X[dir] * count * move_scale
	var dy := Geo.DIR_Y[dir] * count * move_scale
	var to_x := Geo.delta(cat_x, mouse_x, field)
	var to_y := Geo.delta(cat_y, mouse_y, field)
	var alignment := Geo.cosine(dx, dy, to_x, to_y)
	var caught := Geo.path_distance(dx, dy, to_x, to_y) < catch_radius
	cat_x = Geo.wrap(cat_x + dx, field)
	cat_y = Geo.wrap(cat_y + dy, field)
	if caught:
		catches += 1
		satiety += 1.0
		var p := _ring(cat_x, cat_y)
		mouse_x = p[0]
		mouse_y = p[1]
		if gait != null:
			gait.born(rng)
	var judged := {"cos": null, "dot": null, "dist": distance(), "dogCos": null, "dogDist": null}
	var to_len := sqrt(to_x * to_x + to_y * to_y)
	if to_len > 0.001 and not is_nan(alignment):
		judged["cos"] = alignment
		judged["dot"] = (dx * to_x + dy * to_y) / to_len
	return {"caught": caught, "dx": dx, "dy": dy, "alignment": alignment, "judged": judged}


## A point spawn_min to spawn_max away from (x, y), in the direction q draws: a random point of a square, normalised.
func _ring(x: float, y: float) -> PackedFloat64Array:
	var rx := 2.0 * rng.randf() - 1.0
	var ry := 2.0 * rng.randf() - 1.0
	var n := sqrt(rx * rx + ry * ry)
	if n > 0.0:
		rx /= n
		ry /= n
	var r := spawn_min + (spawn_max - spawn_min) * rng.randf()
	return PackedFloat64Array([Geo.wrap(x + rx * r, field), Geo.wrap(y + ry * r, field)])
