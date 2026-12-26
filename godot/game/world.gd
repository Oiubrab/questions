extends RefCounted
## The world: the wrapped field, walls, the mice, the dog, the cat's body (position, legs, eyes, whiskers, stomach),
## sight, catches and bites (viewer plan G2.1-G2.5). A port of the original q world (removed 2026-12-25), rule for rule and in
## the same order, except that the animals run like animals by default (mouse_gait.gd); --mouse-moves jumps restores q's
## random steps. It knows nothing of brains, screens or clocks: sim.gd calls advance() once a tick and apply() for each
## move.

const Geo := preload("res://game/geometry.gd")
const MouseGait := preload("res://game/mouse_gait.gd")
const Walls := preload("res://game/walls.gd")

const TOO_SHORT := 0.001      # a move or a distance below this has no direction

## The re-learning worlds (G2.5; revival plan G.4). Each changes one thing: quarter turns of 45 degrees the
## legs add to every move, the same for the eyes, and whether the aim is to chase (1) or to flee (-1).
const RELEARN := {"A": [0, 0, 1], "L180": [4, 0, 1], "L90": [2, 0, 1], "E180": [0, 4, 1], "FLEE": [0, 0, -1]}


class Animal:
	var x: float
	var y: float
	var gait: MouseGait       # how it runs; null when it jumps
	var dx := 0.0             # what it did this tick
	var dy := 0.0


# Settings (defaults and meanings in settings.gd)
var field: float
var mouse_step: float
var mouse_every: int
var mouse_frames: float   # frames of the animals' gait in a tick ...
var mouse_substeps: int   # ... taken in this many steps, none longer than a frame
var mouse_substep_s: float
var evasive: bool
var evade_radius: float
var evade_step: float
var dog_speed: float
var dog_sees: float
var dog_chase_step: float      # units a tick
var dog_rest_ticks: int
var move_scale: float     # units a move, for one unit of output
var diagonal := 1.0       # a diagonal move's share of that along each axis
var catch_radius: float
var spawn_min: float
var spawn_max: float
var spawn_clear: float
var satiety_decay: float
var slices: int
var see_through: bool
var whisker: float
var blink_on := 0         # ticks the mouse shows itself, then hides, over and over; 0: it never hides
var blink_off := 0
var layout_every := 0     # ticks between new random layouts; 0: never
var blocks: int
var block_min: float
var block_max: float
var schedule: Array = []  # re-learning: [world, first tick after it] in turn

var rng := RandomNumberGenerator.new()
var _seed: int
var tick := 0
var walls: Walls
var layouts := 0          # random layouts drawn so far
var cat_x: float
var cat_y: float
var mice: Array[Animal] = []
var target := 0           # the mouse the cat sees, and its moves are judged against
var mouse_x: float:
	get: return mice[target].x
	set(v): mice[target].x = v
var mouse_y: float:
	get: return mice[target].y
	set(v): mice[target].y = v
var gait: MouseGait:
	get: return mice[target].gait
var dog: Animal = null
var dog_hunts := false    # it chases the cat, and rests where it bit; otherwise it only wanders, and is elsewhere after a bite
var dog_mood := "wanders" # wanders | chases | rests
var dog_rest := 0         # ticks it still rests
var satiety := 0.0        # the stomach: +1 a catch, leaking away on world time
var catches := 0
var bites := 0
var dist_before: float    # the distance to the mouse before anything moved this tick
var visible := true       # the mouse can be seen
var vision := -1          # the slice it is seen in; -1 when it can't be
var since_seen := 0       # ticks
var seen_at := Vector2.ZERO    # where it was last seen (for the screen; the brain is never told)
var dog_vision := -1
var touch: Array[int] = [0, 0, 0, 0, 0, 0, 0, 0]
var blocked_dir := -1     # the direction the last move was stopped in
var relearn := "A"        # the re-learning world it is now
var legs := 0
var eyes := 0
var goal := 1


func _init(cfg: Dictionary) -> void:
	field = cfg["field-size"]
	mouse_step = cfg["mouse-step"]
	var tick_rate: float = cfg["tick-rate"]
	mouse_every = maxi(1, roundi(cfg["mouse-every-s"] * tick_rate))
	mouse_frames = cfg["mouse-fps"] / tick_rate
	mouse_substeps = ceili(mouse_frames)
	mouse_substep_s = 1.0 / (tick_rate * mouse_substeps)
	evasive = cfg["evasive"]
	evade_radius = cfg["evade-radius"]
	evade_step = cfg["evade-speed"] / tick_rate
	dog_speed = cfg["dog-speed"]
	dog_sees = cfg["dog-sees"]
	dog_chase_step = cfg["dog-chase-speed"] / tick_rate
	dog_rest_ticks = roundi(cfg["dog-rest-s"] * tick_rate)
	move_scale = cfg["cat-speed"] / tick_rate
	if cfg["even-steps"]:
		diagonal = sqrt(0.5)
	catch_radius = cfg["catch-radius"]
	spawn_min = cfg["spawn-min"]
	spawn_max = cfg["spawn-max"]
	spawn_clear = cfg["spawn-clear"]
	satiety_decay = exp(-1.0 / (cfg["satiety-tau-s"] * tick_rate))
	slices = cfg["vision-slices"]
	see_through = cfg["see-through"]
	whisker = cfg["whisker"]
	var blink := parse_blink(cfg["blink"])
	if blink.size() == 2:
		blink_on = maxi(1, roundi(blink[0] * tick_rate))
		blink_off = maxi(1, roundi(blink[1] * tick_rate))
	layout_every = roundi(cfg["layout-every-s"] * tick_rate)
	blocks = cfg["blocks"]
	block_min = cfg["block-min"]
	block_max = cfg["block-max"]
	var ends := 0
	for b: Array in parse_schedule(cfg["relearn"]):
		ends += maxi(1, roundi(b[1] * tick_rate))
		schedule.append([b[0], ends])
	_seed = cfg["seed"]
	rng.seed = _seed

	if cfg["world"] == "random":
		_new_layout()
	else:
		walls = Walls.new(field, Walls.layout(cfg["world"], field))
	mice.append(Animal.new())
	mouse_x = field / 2.0
	mouse_y = field / 2.0
	if _in_wall(mouse_x, mouse_y):
		_put(mice[0], _anywhere())
	var p := _ring(mouse_x, mouse_y)
	cat_x = p[0]
	cat_y = p[1]
	dist_before = distance()
	var organic: bool = cfg["mouse-moves"] == "organic"
	if organic:
		mice[0].gait = MouseGait.new(cfg, rng)
	for i in range(1, int(cfg["mice"])):
		var m := Animal.new()
		_put(m, _anywhere())
		if organic:
			m.gait = MouseGait.new(cfg, rng)
		mice.append(m)
	if cfg["distractor"]:
		dog = Animal.new()
		_put(dog, _ring(cat_x, cat_y))
		if organic:
			dog.gait = MouseGait.new(cfg, rng)
			dog_hunts = dog_sees > 0.0


## "V:B", seconds in sight and seconds hidden -> [V, B]; empty for none, or if it can't be read.
static func parse_blink(text: String) -> Array:
	var p := text.split(":")
	return [p[0].to_float(), p[1].to_float()] if p.size() == 2 and p[0].is_valid_float() and p[1].is_valid_float() and p[0].to_float() > 0 and p[1].to_float() > 0 else []


## "A:1000,L180:500" -> [["A", 1000.0], ["L180", 500.0]], seconds each; empty for none, or if it can't be read.
static func parse_schedule(text: String) -> Array:
	var out := []
	for b in text.split(",", false):
		var p := b.split(":")
		if p.size() != 2 or not RELEARN.has(p[0]) or not p[1].is_valid_float() or p[1].to_float() <= 0:
			return []
		out.append([p[0], p[1].to_float()])
	return out


func distance() -> float:
	var dx := Geo.delta(cat_x, mouse_x, field)
	var dy := Geo.delta(cat_y, mouse_y, field)
	return sqrt(dx * dx + dy * dy)


## The world moves on by one tick: hunger, a new layout, the mice and the dog, then what the cat can see and feel.
func advance() -> void:
	tick += 1
	for b: Array in schedule:
		if tick <= b[1]:
			if b[0] != relearn:
				relearn = b[0]
				legs = RELEARN[relearn][0]
				eyes = RELEARN[relearn][1]
				goal = RELEARN[relearn][2]
			break
	satiety *= satiety_decay
	dist_before = distance()
	if layout_every > 0 and tick > 1 and (tick - 1) % layout_every == 0:
		_new_layout()
		if _in_wall(cat_x, cat_y):
			var p := _anywhere()
			cat_x = p[0]
			cat_y = p[1]
		for a: Animal in mice + ([dog] if dog != null else []):
			if _in_wall(a.x, a.y):
				_put(a, _anywhere())
	for m in mice:
		_live(m)
	if dog != null:
		_dog_lives()
	if mice.size() > 1:
		_choose_mouse()

	# sight: the nearest copy of the mouse, unless it is in the hidden part of its cycle or behind a wall
	var dx := Geo.delta(cat_x, mouse_x, field)
	var dy := Geo.delta(cat_y, mouse_y, field)
	visible = (blink_off == 0 or (tick - 1) % (blink_on + blink_off) < blink_on) and (see_through or walls.sees(cat_x, cat_y, dx, dy))
	vision = Geo.slice(dx, dy, slices) if visible else -1
	since_seen = 0 if visible else since_seen + 1
	if visible:
		seen_at = Vector2(mouse_x, mouse_y)
	if dog != null:
		dx = Geo.delta(cat_x, dog.x, field)
		dy = Geo.delta(cat_y, dog.y, field)
		dog_vision = Geo.slice(dx, dy, slices) if see_through or walls.sees(cat_x, cat_y, dx, dy) else -1
	if not walls.rects.is_empty():
		touch = walls.whiskers(cat_x, cat_y, whisker)


## One tick of an animal's life. An evasive mouse runs from a cat that is near. `pace`: units a second, or -1 for a
## mouse's own, which rises as the cat comes closer.
func _live(a: Animal, pace := -1.0) -> void:
	a.dx = 0.0
	a.dy = 0.0
	var flees := evasive and pace < 0.0
	if a.gait != null:
		for i in mouse_substeps:
			a.gait.steer(rng, mouse_frames / mouse_substeps)
			var ox := Geo.delta(cat_x, a.x, field)
			var oy := Geo.delta(cat_y, a.y, field)
			var away := sqrt(ox * ox + oy * oy)
			if flees and away < evade_radius and away > TOO_SHORT:
				a.gait.heading = atan2(oy, ox)
			var step := (a.gait.speed(away) if pace < 0.0 else pace) * mouse_substep_s
			var sx := step * cos(a.gait.heading)
			var sy := step * sin(a.gait.heading)
			var free := _step(a, sx, sy)
			if free < 1.0:
				# it turns off the wall like a ball, and runs along it for the rest of this step
				var side_on := walls.hit_axis == 0
				a.gait.heading = PI - a.gait.heading if side_on else -a.gait.heading
				_step(a, 0.0 if side_on else sx * (1.0 - free), sy * (1.0 - free) if side_on else 0.0)
		return
	if tick % mouse_every == 0:
		var turn := rng.randf() * TAU
		_step(a, mouse_step * cos(turn), mouse_step * sin(turn))
	if flees:
		var ox := Geo.delta(cat_x, a.x, field)
		var oy := Geo.delta(cat_y, a.y, field)
		var away := sqrt(ox * ox + oy * oy)
		if away < evade_radius and away >= TOO_SHORT:
			_step(a, evade_step * ox / away, evade_step * oy / away)


## One tick of the dog's life: it wanders until it sees the cat near, then runs at it; after a bite it rests.
func _dog_lives() -> void:
	dog_mood = "wanders"
	var pace := dog_speed
	if dog_rest > 0:
		dog_rest -= 1
		dog_mood = "rests"
		dog.dx = 0.0
		dog.dy = 0.0
		return
	if dog_hunts:
		var ox := Geo.delta(dog.x, cat_x, field)
		var oy := Geo.delta(dog.y, cat_y, field)
		var away := sqrt(ox * ox + oy * oy)
		if away < dog_sees and (see_through or walls.sees(dog.x, dog.y, ox, oy)):
			dog_mood = "chases"
			pace = minf(dog_chase_step, away) / (mouse_substep_s * mouse_substeps)    # (it stops at the cat, not beyond)
			if away > TOO_SHORT:
				dog.gait.heading = atan2(oy, ox)
	_live(dog, pace)


func _bite() -> void:
	bites += 1
	if dog_hunts:
		dog_rest = dog_rest_ticks
		dog_mood = "rests"
	else:
		_put(dog, _ring(cat_x, cat_y))


## Move an animal, as far as the walls let it; the share of the step it could make.
func _step(a: Animal, dx: float, dy: float) -> float:
	if dx == 0.0 and dy == 0.0:
		return 1.0
	var free := walls.reach(a.x, a.y, dx, dy)
	a.x = Geo.wrap(a.x + dx * free, field)
	a.y = Geo.wrap(a.y + dy * free, field)
	a.dx += dx * free
	a.dy += dy * free
	return free


## With several mice the cat attends to the nearest it can see, or the nearest of all if it sees none.
func _choose_mouse() -> void:
	var best := -1
	var nearest := INF
	var best_seen := false
	for i in mice.size():
		var dx := Geo.delta(cat_x, mice[i].x, field)
		var dy := Geo.delta(cat_y, mice[i].y, field)
		var d := sqrt(dx * dx + dy * dy)
		var seen := see_through or walls.sees(cat_x, cat_y, dx, dy)
		if (seen and not best_seen) or (seen == best_seen and d < nearest):
			best = i
			nearest = d
			best_seen = seen
	target = best


## The senses message (BRAIN_WORLD_INTERFACE.md §2). It never holds a position.
func senses() -> Dictionary:
	return {"t": "senses", "v": 1, "tick": tick, "vision": vision if vision < 0 else (vision + eyes * slices / 8) % slices,
		"dogVision": dog_vision, "visible": visible, "whiskers": touch, "blocked": blocked_dir,
		"satiety": satiety, "goal": goal, "dist": dist_before}


## Move the body: `count` units of move_scale along direction `dir`, through its legs (which a re-learning world may
## have turned; a scripted cat's directions are the true ones: own_legs false). Returns what happened:
##   caught, bitten, blocked, dx, dy (the move made, unwrapped), alignment (of it, to the mouse; NAN if undefined), and
##   judged: the values the brain's reward rules read, measured against the mouse the move was aimed at, before any
##   respawn: cos and dot of the move as ordered, dist after it, whether a wall stopped it, and the
##   direction and distance of the dog.
func apply(dir: int, count: int, own_legs := true) -> Dictionary:
	if own_legs:
		dir = (dir + legs) % 8
	var length := count * move_scale * (diagonal if dir % 2 == 1 else 1.0)   # odd directions are the diagonals
	var dx := Geo.DIR_X[dir] * length
	var dy := Geo.DIR_Y[dir] * length
	var to_x := Geo.delta(cat_x, mouse_x, field)
	var to_y := Geo.delta(cat_y, mouse_y, field)
	var to_len := sqrt(to_x * to_x + to_y * to_y)
	var free := walls.reach(cat_x, cat_y, dx, dy)
	var blocked := free < 1.0
	var judged := {"cos": null, "dot": null, "dist": 0.0, "dogCos": null, "dogDist": null, "blocked": blocked}
	if to_len > TOO_SHORT:
		judged["cos"] = Geo.cosine(dx, dy, to_x, to_y)
		judged["dot"] = (dx * to_x + dy * to_y) / to_len
	blocked_dir = dir if blocked else -1
	dx *= free
	dy *= free
	var made := sqrt(dx * dx + dy * dy)
	var alignment := Geo.cosine(dx, dy, to_x, to_y) if made > TOO_SHORT and to_len > TOO_SHORT else NAN
	var caught := Geo.path_distance(dx, dy, to_x, to_y) < catch_radius
	var dog_x := 0.0
	var dog_y := 0.0
	if dog != null:
		dog_x = Geo.delta(cat_x, dog.x, field)
		dog_y = Geo.delta(cat_y, dog.y, field)
		judged["dogDist"] = sqrt(dog_x * dog_x + dog_y * dog_y)
		var c := Geo.cosine(dx, dy, dog_x, dog_y)
		judged["dogCos"] = null if is_nan(c) else c
	cat_x = Geo.wrap(cat_x + dx, field)
	cat_y = Geo.wrap(cat_y + dy, field)
	if caught:
		catches += 1
		satiety += 1.0
		_put(mice[target], _ring(cat_x, cat_y))
		if gait != null:
			gait.born(rng)
	var bitten := dog != null and dog_rest == 0 and Geo.path_distance(dx, dy, dog_x, dog_y) < catch_radius
	if bitten:
		_bite()
	judged["dist"] = distance()
	return {"caught": caught, "bitten": bitten, "blocked": blocked, "dx": dx, "dy": dy, "alignment": alignment, "judged": judged}


## The cat didn't move, so nothing stopped it. A dog that hunts can still have reached it: returns whether it bit.
func rest() -> bool:
	blocked_dir = -1
	var bitten := dog_hunts and dog_rest == 0 and Geo.path_distance(0.0, 0.0, Geo.delta(cat_x, dog.x, field), Geo.delta(cat_y, dog.y, field)) < catch_radius
	if bitten:
		_bite()
	return bitten


func _put(a: Animal, p: PackedFloat64Array) -> void:
	a.x = p[0]
	a.y = p[1]


func _in_wall(x: float, y: float) -> bool:
	return walls.inside(x, y, spawn_clear)


## A new random layout, from a stream of its own, so the animals' luck doesn't depend on the walls.
func _new_layout() -> void:
	var r := RandomNumberGenerator.new()
	r.seed = hash([_seed, "layout", layouts])
	layouts += 1
	walls = Walls.new(field, Walls.random_layout(r, blocks, block_min, block_max, field))


func _anywhere() -> PackedFloat64Array:
	return walls.clear_place(spawn_clear, func() -> PackedFloat64Array: return PackedFloat64Array([rng.randf() * field, rng.randf() * field]))


## A point spawn_min to spawn_max away from (x, y) and clear of walls, in the direction q draws: a random point of a
## square, normalised.
func _ring(x: float, y: float) -> PackedFloat64Array:
	return walls.clear_place(spawn_clear, _draw_ring.bind(x, y))


func _draw_ring(x: float, y: float) -> PackedFloat64Array:
	var rx := 2.0 * rng.randf() - 1.0
	var ry := 2.0 * rng.randf() - 1.0
	var n := sqrt(rx * rx + ry * ry)
	if n > 0.0:
		rx /= n
		ry /= n
	var r := spawn_min + (spawn_max - spawn_min) * rng.randf()
	return PackedFloat64Array([Geo.wrap(x + rx * r, field), Geo.wrap(y + ry * r, field)])
