extends RefCounted
## The world: the wrapped field, walls, the mice, the dogs, the cat's body (position, legs, eyes, whiskers, stomach),
## sight, catches and bites (viewer plan G2.1-G2.5). A port of the original q world (removed 2026-12-25), rule for rule and in
## the same order, except that the animals run like animals by default (mouse_gait.gd); --mouse-moves jumps restores q's
## random steps. It knows nothing of brains, screens or clocks: sim.gd calls advance() once a tick and apply() for each
## move.

const Geo := preload("res://game/geometry.gd")
const MouseGait := preload("res://game/mouse_gait.gd")
const Walls := preload("res://game/walls.gd")
const Eyes := preload("res://game/eyes.gd")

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
	var mood := "wanders"     # a dog's: wanders | chases | rests
	var rest := 0             # ticks a dog still rests
	var size := 0.0           # its body: a circle of this radius
	var colour: Array = []    # how strongly it sends back red, green and blue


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
var cat_size: float       # the bodies: circles of these radii
var mouse_size: float
var dog_size: float
var catch_radius: float   # how near the middles of cat and mouse are when their bodies meet ...
var bite_radius: float    # ... and of cat and dog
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
var conditions: Array = []     # conditions that change (researchNotes/FUNDAMENTAL_EXPERIMENTS.md): [condition, first tick after it] in turn

var rng := RandomNumberGenerator.new()
var _seed: int
var tick := 0
var walls: Walls
var layouts := 0          # random layouts drawn so far
var condition := {}       # the conditions it is under now (read_condition); empty without a schedule of them, until someone changes something
var ordered := {}         # changes made by hand, or on a replay's tape: tick -> the condition from that tick on
var _block := 0           # which of the scheduled conditions it is
var cat_x: float
var cat_y: float
var mice: Array[Animal] = []
var target := 0           # the nearest mouse in sight: what the scripted cats go for and the logs measure against. The brain is never told which it is
var mouse_x: float:
	get: return mice[target].x
	set(v): mice[target].x = v
var mouse_y: float:
	get: return mice[target].y
	set(v): mice[target].y = v
var gait: MouseGait:
	get: return mice[target].gait
var dogs: Array[Animal] = []
var dog_target := 0       # the nearest dog in sight: for the logs and the screen, like target
var dog: Animal:
	get: return null if dogs.is_empty() else dogs[dog_target]
var dog_mood: String:
	get: return "wanders" if dogs.is_empty() else dog.mood
var dog_hunts := false    # dogs chase the cat, and rest where they bit; otherwise they only wander, and are elsewhere after a bite
var satiety := 0.0        # the stomach: +1 a catch, leaking away on world time
var catches := 0
var bites := 0
var dist_before: float    # the distance to the mouse before anything moved this tick
var visible := true       # the mouse can be seen
var eye: Eyes             # the eyes' receptors
var sight: float          # how far they see, everything alike; 0: as far as the field goes
var n_eyes := 0
var eye_apart: float
var seen: Array = [[], []]     # what the left and the right eye report (one eye: the left)
var eyes_at: Array[Vector2] = []    # where they are, from the cat
var facing := 0.0         # the way the cat last moved: its eyes are either side of that
var colours := {}         # each kind's usual colour, and how far one of its kind may be from it
var _paint := RandomNumberGenerator.new()      # a stream of its own, so that colours change nobody's luck
var wall_colours: Array = []
var vision := -1          # the slice it is seen in; -1 when it can't be
var since_seen := 0       # ticks
var seen_at := Vector2.ZERO    # where it was last seen (for the screen; the brain is never told)
var dog_vision := -1
var dog_gap := INF        # how far the cat's edge is from that of the nearest dog in sight, and from the nearest wall (INF: none)
var wall_gap := INF
var dog_way := NAN        # which way that dog is: 0 east, 2 south ... (for the logs; the brain is never told)
var touch: Array[int] = []      # what each whisker feels: 1 where a wall is
var blocked_dir := -1     # the whisker that points where the last move was stopped
var relearn := "A"        # the re-learning world it is now
var legs := 0
var eyes := 0
var goal := 1
var _cfg: Dictionary
var _organic := false


func _init(cfg: Dictionary) -> void:
	_cfg = cfg
	_organic = cfg["mouse-moves"] == "organic"
	dog_hunts = _organic and cfg["dog-sees"] > 0.0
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
	cat_size = cfg["cat-size"]
	mouse_size = cfg["mouse-size"]
	dog_size = cfg["dog-size"]
	catch_radius = cat_size + mouse_size + cfg["catch-radius"]
	bite_radius = cat_size + dog_size + cfg["catch-radius"]
	spawn_min = cfg["spawn-min"]
	spawn_max = cfg["spawn-max"]
	spawn_clear = cfg["spawn-clear"]
	satiety_decay = exp(-1.0 / (cfg["satiety-tau-s"] * tick_rate))
	slices = cfg["vision-slices"]
	n_eyes = cfg["eyes"]
	sight = cfg["sight"]
	eye = Eyes.new(cfg["eye-receptors"], cfg["eye-narrow-deg"], field, sight)
	eye_apart = cfg["eye-apart"]
	for kind: String in ["mouse", "dog", "wall"]:
		var usual: Array[float] = []
		for x: String in str(cfg[kind + "-colour"]).split(","):
			usual.append(x.to_float())
		colours[kind] = usual
	colours["vary"] = cfg["colour-vary"]
	_paint.seed = hash([cfg["seed"], "colours"])
	see_through = cfg["see-through"]
	whisker = cfg["whisker"]
	touch.resize(cfg["whiskers"])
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
	ends = 0
	for b: Array in parse_conditions(cfg["conditions"]):
		ends += maxi(1, roundi(b[1] * tick_rate))
		conditions.append([b[0], ends])
	_seed = cfg["seed"]
	rng.seed = _seed

	var n_mice: int = cfg["mice"]
	var n_dogs := maxi(cfg["dogs"], int(cfg["distractor"]))
	if not conditions.is_empty():
		condition = conditions[0][0].duplicate()
		n_mice = condition["mice"]
		n_dogs = condition["dogs"]
		walls = _walls_of(condition)
	elif cfg["world"] == "random":
		_new_layout()
	else:
		walls = Walls.new(field, Walls.layout(cfg["world"], field))
	mice.append(Animal.new())
	mice[0].size = mouse_size
	mice[0].colour = _coloured("mouse", _paint)
	mouse_x = field / 2.0
	mouse_y = field / 2.0
	if _in_wall(mouse_x, mouse_y, mouse_size):
		_put(mice[0], _anywhere(mouse_size))
	var p := _ring(mouse_x, mouse_y, cat_size)
	cat_x = p[0]
	cat_y = p[1]
	dist_before = distance()
	if _organic:
		mice[0].gait = MouseGait.new(cfg, rng)
	_so_many(n_mice, n_dogs)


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


## "b0m1d0:1000,b6m3d1w1:500" -> [[a condition, 1000.0], ...], seconds each. Empty for none, or if it can't be read.
static func parse_conditions(text: String) -> Array:
	var out := []
	for b in text.split(",", false):
		var p := b.split(":")
		var c := read_condition(p[0])
		if p.size() != 2 or c.is_empty() or not p[1].is_valid_float() or p[1].to_float() <= 0:
			return []
		out.append([c, p[1].to_float()])
	return out


## "b6m3d1w1" -> {name, world, blocks, mice, dogs, layout}: b blocks of wall, m mice, d dogs, and w which of the seed's random layouts
## (0 if it isn't said). Fewer blocks of a layout are its first ones, so b10 is b6 with four more. Or a world with walls of its own in
## place of the blocks: "roomsm1d0". Empty if it can't be read.
static func read_condition(text: String) -> Dictionary:
	var c := RegEx.create_from_string("^(?:b(\\d+)|(pillars|wall|rooms))m(\\d+)d(\\d+)(?:w(\\d+))?$").search(text)
	if c == null or c.get_string(3).to_int() < 1:
		return {}
	return {"name": text, "world": "random" if c.get_string(2) == "" else c.get_string(2), "blocks": c.get_string(1).to_int(), "mice": c.get_string(3).to_int(),
		"dogs": c.get_string(4).to_int(), "layout": c.get_string(5).to_int()}


static func condition_name(c: Dictionary) -> String:
	return "%sm%dd%d%s" % ["b%d" % c["blocks"] if c["world"] == "random" else c["world"], c["mice"], c["dogs"], "w%d" % c["layout"] if c["world"] == "random" and c["layout"] > 0 else ""]


## The conditions as they are, whatever they came from: a schedule, a hand, or the settings the world began with.
func now() -> Dictionary:
	if not condition.is_empty():
		return condition.duplicate()
	var kind: String = _cfg["world"]
	var c := {"world": "random" if kind == "none" else kind, "blocks": blocks if kind == "random" else 0, "mice": mice.size(), "dogs": dogs.size(), "layout": maxi(0, layouts - 1)}
	c["name"] = condition_name(c)
	return c


## ... and as they will be when the next tick has come, with what was asked for since the last one.
func soon() -> Dictionary:
	return ordered[tick + 1].duplicate() if ordered.has(tick + 1) else now()


## Someone changes the conditions by hand ({"mice": 3}, {"world": "rooms"} ...), from the next tick on. It stays so until a schedule's next change.
func order(what: Dictionary) -> void:
	var c := soon()
	c.merge(what, true)
	if c["world"] == "none":
		c["world"] = "random"
		c["blocks"] = 0
	if c["world"] != "random":      # its walls are always the same
		c["blocks"] = 0
		c["layout"] = 0
	c["name"] = condition_name(c)
	ordered[tick + 1] = c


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
	if not conditions.is_empty():
		var is_in := conditions.find_custom(func(b: Array) -> bool: return tick <= b[1])
		if is_in > _block:
			_block = is_in
			_change(conditions[is_in][0].duplicate())
	if ordered.has(tick):
		var walls_were := walls
		_change(ordered[tick])
		if walls != walls_were:
			layout_every = 0      # walls put there by hand stay
	satiety *= satiety_decay
	dist_before = distance()
	if layout_every > 0 and tick > 1 and (tick - 1) % layout_every == 0:
		_new_layout()
		if not condition.is_empty():      # (someone changed the animals: what is said of the walls has to stay true)
			condition["layout"] = layouts - 1
			condition["name"] = condition_name(condition)
		_out_of_the_walls()
	for m in mice:
		_live(m)
	for d in dogs:
		_dog_lives(d)
	if mice.size() > 1:
		target = _nearest(mice)
	if dogs.size() > 1:
		dog_target = _nearest(dogs)

	# sight: the nearest copy of the mouse, unless it is in the hidden part of its cycle or behind a wall
	var dx := Geo.delta(cat_x, mouse_x, field)
	var dy := Geo.delta(cat_y, mouse_y, field)
	visible = (blink_off == 0 or (tick - 1) % (blink_on + blink_off) < blink_on) and in_view(dx, dy, mice[target].size)
	vision = Geo.slice(dx, dy, slices) if visible else -1
	since_seen = 0 if visible else since_seen + 1
	if visible:
		seen_at = Vector2(mouse_x, mouse_y)
	if dog != null:
		dx = Geo.delta(cat_x, dog.x, field)
		dy = Geo.delta(cat_y, dog.y, field)
		dog_vision = Geo.slice(dx, dy, slices) if in_view(dx, dy, dog.size) else -1
	else:
		dog_vision = -1
	if not walls.rects.is_empty():
		touch = walls.whiskers(cat_x, cat_y, whisker, touch.size())
	dog_gap = INF
	dog_way = NAN
	for d in dogs:
		dx = Geo.delta(cat_x, d.x, field)
		dy = Geo.delta(cat_y, d.y, field)
		if in_view(dx, dy, d.size):
			var gap := maxf(0.0, sqrt(dx * dx + dy * dy) - cat_size - d.size)
			if gap < dog_gap:
				dog_gap = gap
				dog_way = fposmod(atan2(dy, dx) / (TAU / 8), 8.0)
	wall_gap = maxf(0.0, walls.distance(cat_x, cat_y) - cat_size)
	_look()


## What both eyes see: every mouse, every dog and every wall, as far as half the field each way. A mouse in the hidden part of
## its cycle can't be seen, and neither can a wall you can see through.
func _look() -> void:
	var half := eye_apart / 2 if n_eyes == 2 else 0.0
	eyes_at.clear()
	var hidden := blink_off > 0 and (tick - 1) % (blink_on + blink_off) >= blink_on
	var bodies: Array = []
	for a: Animal in (dogs if hidden else mice + dogs):
		bodies.append([Geo.delta(cat_x, a.x, field), Geo.delta(cat_y, a.y, field), a.size, a.colour])
	var stones: Array = []
	if not see_through:
		var far := field / 2
		if wall_colours.size() != walls.rects.size():
			_colour_walls()
		for i in walls.rects.size():
			var r := walls.rects[i]
			for ox: float in [-field, 0.0, field]:
				if r[2] + ox - cat_x < -far or r[0] + ox - cat_x > far:
					continue
				for oy: float in [-field, 0.0, field]:
					if r[3] + oy - cat_y >= -far and r[1] + oy - cat_y <= far:
						stones.append([r[0] + ox - cat_x, r[1] + oy - cat_y, r[2] + ox - cat_x, r[3] + oy - cat_y, wall_colours[i]])
	for i in 2:
		if i >= n_eyes:
			seen[i] = []
			continue
		# the left eye is to the left of the way it goes (y points down); neither gets into a wall
		var side := -half if i == 0 else half
		var ex := -sin(facing) * side
		var ey := cos(facing) * side
		if side != 0.0:
			var free := walls.reach(cat_x, cat_y, ex, ey)
			ex *= free
			ey *= free
		eyes_at.append(Vector2(ex, ey))
		seen[i] = eye.look(bodies, stones, eyes * eye.receptors / 8, ex, ey)


## One of a kind has its kind's colour, a little different.
func _coloured(kind: String, from: RandomNumberGenerator) -> Array:
	return colours[kind].map(func(x: float) -> float: return clampf(x + colours["vary"] * (2.0 * from.randf() - 1.0), 0.0, 1.0))


## The blocks of a layout keep their colours for as long as it stands, whatever else is born meanwhile.
func _colour_walls() -> void:
	var r := RandomNumberGenerator.new()
	r.seed = hash([_seed, "walls"])
	wall_colours = walls.rects.map(func(_r: Variant) -> Array: return _coloured("wall", r))



## The conditions change. Nobody tells the cat: it finds other walls, other mice or dogs, and lives on where it was (unless a
## wall now stands there). Mice and dogs that stay are where they were, too.
func _change(to: Dictionary) -> void:
	var from := now()
	if ["world", "blocks", "layout"].any(func(k: String) -> bool: return to[k] != from[k]):
		walls = _walls_of(to)
		touch.fill(0)      # (with no walls left, nothing would clear it)
		_out_of_the_walls()
	condition = to
	_so_many(to["mice"], to["dogs"])


## Make it this many mice and dogs. The last to come are the first to go.
func _so_many(n_mice: int, n_dogs: int) -> void:
	while mice.size() > n_mice:
		mice.pop_back()
	while mice.size() < n_mice:
		mice.append(_animal(_anywhere(mouse_size), mouse_size, "mouse"))
	while dogs.size() > n_dogs:
		dogs.pop_back()
	while dogs.size() < n_dogs:
		dogs.append(_animal(_ring(cat_x, cat_y, dog_size), dog_size, "dog"))
	target = mini(target, mice.size() - 1)
	dog_target = clampi(dog_target, 0, maxi(0, dogs.size() - 1))


func _animal(at: PackedFloat64Array, size: float, kind: String) -> Animal:
	var a := Animal.new()
	a.size = size
	a.colour = _coloured(kind, _paint)
	_put(a, at)
	if _organic:
		a.gait = MouseGait.new(_cfg, rng)
	return a


## Whoever a new wall fell on is somewhere else.
func _out_of_the_walls() -> void:
	if _in_wall(cat_x, cat_y, cat_size):
		var p := _anywhere(cat_size)
		cat_x = p[0]
		cat_y = p[1]
	for a: Animal in mice + dogs:
		if _in_wall(a.x, a.y, a.size):
			_put(a, _anywhere(a.size))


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


## One tick of a dog's life: it wanders until it sees the cat near, then runs at it; after a bite it rests.
func _dog_lives(d: Animal) -> void:
	d.mood = "wanders"
	var pace := dog_speed
	if d.rest > 0:
		d.rest -= 1
		d.mood = "rests"
		d.dx = 0.0
		d.dy = 0.0
		return
	if dog_hunts:
		var ox := Geo.delta(d.x, cat_x, field)
		var oy := Geo.delta(d.y, cat_y, field)
		var away := sqrt(ox * ox + oy * oy)
		if away < dog_sees and (see_through or walls.sees(d.x, d.y, ox, oy)):
			d.mood = "chases"
			pace = minf(dog_chase_step, away) / (mouse_substep_s * mouse_substeps)    # (it stops at the cat, not beyond)
			if away > TOO_SHORT:
				d.gait.heading = atan2(oy, ox)
	_live(d, pace)


## Has the cat taken as many bites as it can bear?
func dead() -> bool:
	return _cfg["bites-to-die"] > 0 and bites >= _cfg["bites-to-die"]


func _bite(d: Animal) -> void:
	bites += 1
	if dog_hunts:
		d.rest = dog_rest_ticks
		d.mood = "rests"
	else:
		_put(d, _ring(cat_x, cat_y, d.size))


## Move an animal, as far as the walls let it; the share of the step it could make.
func _step(a: Animal, dx: float, dy: float) -> float:
	if dx == 0.0 and dy == 0.0:
		return 1.0
	var free := walls.reach(a.x, a.y, dx, dy, a.size)
	a.x = Geo.wrap(a.x + dx * free, field)
	a.y = Geo.wrap(a.y + dy * free, field)
	a.dx += dx * free
	a.dy += dy * free
	return free


## Of several mice (or dogs) the cat attends to the nearest it can see, or the nearest of all if it sees none.
func _nearest(animals: Array[Animal]) -> int:
	var best := -1
	var nearest := INF
	var best_seen := false
	for i in animals.size():
		var dx := Geo.delta(cat_x, animals[i].x, field)
		var dy := Geo.delta(cat_y, animals[i].y, field)
		var d := sqrt(dx * dx + dy * dy)
		var seen := in_view(dx, dy, animals[i].size)
		if (seen and not best_seen) or (seen == best_seen and d < nearest):
			best = i
			nearest = d
			best_seen = seen
	return best


## The senses message (BRAIN_WORLD_INTERFACE.md §2). It never says what a thing is or where: left and right are what each eye's
## cones report of everything in view, whiskers what they touch. visible, goal and dist are for the lessons, not for the brain's inputs; so is
## gap, how far off the nearest thing is that can hurt (null: none), which only a test setting of the brain's reads (--feeling told).
func senses() -> Dictionary:
	var gap := minf(dog_gap, wall_gap if _cfg["gap-walls"] else INF)
	return {"t": "senses", "v": 1, "tick": tick, "left": seen[0], "right": seen[1], "visible": visible, "whiskers": touch, "blocked": blocked_dir,
		"satiety": satiety, "goal": goal, "dist": dist_before, "gap": null if is_inf(gap) else gap}


## Move the body: `pace` times move_scale (1: the usual speed; any number above 0) along direction `dir`, through its legs (which a re-learning world may
## have turned; a scripted cat's directions are the true ones: own_legs false). Returns what happened:
##   caught, bitten, blocked, dx, dy (the move made, unwrapped), alignment (of it, to the mouse; NAN if undefined), and
##   judged: the values the brain's reward rules read, measured before any respawn: mice, the way to every mouse in sight, as
##   directions of the cat's own legs, none before another; whether a wall stopped the move, and which way it lay; and for the logs
##   cos, sin and dot of the move as ordered to the nearest mouse, and dist to it afterwards.
func apply(dir: float, pace: float, own_legs := true) -> Dictionary:
	if own_legs:
		dir = fposmod(dir + legs, 8.0)
	if pace > 0.0:
		facing = dir * TAU / 8
	var near_dir := posmod(roundi(dir), 8)
	var dx: float
	var dy: float
	if dir == near_dir:
		var length := pace * move_scale * (diagonal if near_dir % 2 == 1 else 1.0)   # odd directions are the diagonals
		dx = Geo.DIR_X[near_dir] * length
		dy = Geo.DIR_Y[near_dir] * length
	else:
		# in between: as long as any other step (or, with uneven steps, on the same square as the diagonals)
		dx = cos(dir * TAU / 8)
		dy = sin(dir * TAU / 8)
		var length := pace * move_scale / (1.0 if diagonal < 1.0 else maxf(absf(dx), absf(dy)))
		dx *= length
		dy *= length
	var to_x := Geo.delta(cat_x, mouse_x, field)
	var to_y := Geo.delta(cat_y, mouse_y, field)
	var to_len := sqrt(to_x * to_x + to_y * to_y)
	var free := walls.reach(cat_x, cat_y, dx, dy, cat_size)
	var blocked := free < 1.0
	var judged := {"cos": null, "sin": null, "dot": null, "dist": 0.0, "blocked": blocked, "wall": null, "mice": _ways_to_mice(legs if own_legs else 0)}
	if blocked:
		# straight into the wall that stopped it, as a direction of the cat's own legs: 0 east, 2 south, 4 west, 6 north
		var into := (0.0 if dx > 0.0 else 4.0) if walls.hit_axis == 0 else (2.0 if dy > 0.0 else 6.0)
		judged["wall"] = fposmod(into - legs, 8.0) if own_legs else into
	if to_len > TOO_SHORT:
		judged["cos"] = Geo.cosine(dx, dy, to_x, to_y)
		# which side of the mouse the move went: positive when it turned on from the mouse in angle order
		judged["sin"] = (to_x * dy - to_y * dx) / (to_len * sqrt(dx * dx + dy * dy))
		judged["dot"] = (dx * to_x + dy * to_y) / to_len
	blocked_dir = posmod(roundi(dir * touch.size() / 8.0), touch.size()) if blocked else -1
	dx *= free
	dy *= free
	var made := sqrt(dx * dx + dy * dy)
	var alignment := Geo.cosine(dx, dy, to_x, to_y) if made > TOO_SHORT and to_len > TOO_SHORT else NAN
	var met: Array[Animal] = mice.filter(func(m: Animal) -> bool: return Geo.path_distance(dx, dy, Geo.delta(cat_x, m.x, field), Geo.delta(cat_y, m.y, field)) < catch_radius)
	var caught := not met.is_empty()
	var near: Array[Animal] = dogs.filter(func(d: Animal) -> bool: return d.rest == 0 and Geo.path_distance(dx, dy, Geo.delta(cat_x, d.x, field), Geo.delta(cat_y, d.y, field)) < bite_radius)
	cat_x = Geo.wrap(cat_x + dx, field)
	cat_y = Geo.wrap(cat_y + dy, field)
	for m in met:                 # every mouse it ran into, whichever was nearest
		catches += 1
		satiety += 1.0
		_put(m, _ring(cat_x, cat_y, mouse_size))
		m.colour = _coloured("mouse", _paint)
		if m.gait != null:
			m.gait.born(rng)
	for d in near:
		_bite(d)
	var bitten := not near.is_empty()
	judged["dist"] = distance()
	return {"caught": caught, "bitten": bitten, "blocked": blocked, "dx": dx, "dy": dy, "alignment": alignment, "judged": judged}


## The way to every mouse the cat can see now, in the order they were born: 0 east, 2 south ... of its own legs, turned by `turn`.
func _ways_to_mice(turn: int) -> Array[float]:
	var ways: Array[float] = []
	if blink_off > 0 and (tick - 1) % (blink_on + blink_off) >= blink_on:
		return ways
	for m in mice:
		var x := Geo.delta(cat_x, m.x, field)
		var y := Geo.delta(cat_y, m.y, field)
		if sqrt(x * x + y * y) > TOO_SHORT and in_view(x, y, m.size):
			ways.append(fposmod(atan2(y, x) / (TAU / 8) - turn, 8.0))
	return ways


## Is a body of this size, (dx, dy) from the cat, near enough to see and not behind a wall?
func in_view(dx: float, dy: float, size: float) -> bool:
	return (sight == 0.0 or sqrt(dx * dx + dy * dy) - size <= sight) and (see_through or walls.sees(cat_x, cat_y, dx, dy))


## The cat didn't move, so nothing stopped it. A dog that hunts can still have reached it: returns whether it bit.
func rest() -> bool:
	blocked_dir = -1
	var bitten := false
	for d in dogs:
		if dog_hunts and d.rest == 0 and Geo.path_distance(0.0, 0.0, Geo.delta(cat_x, d.x, field), Geo.delta(cat_y, d.y, field)) < bite_radius:
			_bite(d)
			bitten = true
	return bitten


func _put(a: Animal, p: PackedFloat64Array) -> void:
	a.x = p[0]
	a.y = p[1]


func _in_wall(x: float, y: float, size: float) -> bool:
	return walls.inside(x, y, _clear(size))


## How far from the walls a body of this size appears: at least spawn-clear, and never touching one.
func _clear(size: float) -> float:
	return maxf(spawn_clear, size + Walls.STOP_SHORT if size > 0.0 else 0.0)


## A new random layout, from a stream of its own, so the animals' luck doesn't depend on the walls.
func _new_layout() -> void:
	walls = _layout(blocks, layouts)
	layouts += 1


func _walls_of(c: Dictionary) -> Walls:
	return _layout(c["blocks"], c["layout"]) if c["world"] == "random" else Walls.new(field, Walls.layout(c["world"], field))


## The first n blocks of this seed's random layout number `which`.
func _layout(n: int, which: int) -> Walls:
	var r := RandomNumberGenerator.new()
	r.seed = hash([_seed, "layout", which])
	return Walls.new(field, Walls.random_layout(r, n, block_min, block_max, field))


func _anywhere(size: float) -> PackedFloat64Array:
	return walls.clear_place(_clear(size), func() -> PackedFloat64Array: return PackedFloat64Array([rng.randf() * field, rng.randf() * field]))


## A point spawn_min to spawn_max away from (x, y) and clear of walls, in the direction q draws: a random point of a
## square, normalised.
func _ring(x: float, y: float, size: float) -> PackedFloat64Array:
	return walls.clear_place(_clear(size), _draw_ring.bind(x, y))


func _draw_ring(x: float, y: float) -> PackedFloat64Array:
	var rx := 2.0 * rng.randf() - 1.0
	var ry := 2.0 * rng.randf() - 1.0
	var n := sqrt(rx * rx + ry * ry)
	if n > 0.0:
		rx /= n
		ry /= n
	var r := spawn_min + (spawn_max - spawn_min) * rng.randf()
	return PackedFloat64Array([Geo.wrap(x + rx * r, field), Geo.wrap(y + ry * r, field)])
