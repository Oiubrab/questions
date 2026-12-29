extends SceneTree
## Tests of the harder worlds (viewer plan G2.2-G2.5): walls, whiskers, sight, hidden mice, the dog, scripted cats and
## the re-learning worlds. The wall and planner tests are the original q world's, case for case.
## Run from the repo root: godot --headless --path godot --script res://tests/run_worlds_tests.gd   (exit 1 on a failure)

const Geo := preload("res://game/geometry.gd")
const Walls := preload("res://game/walls.gd")
const World := preload("res://game/world.gd")
const Policies := preload("res://game/policies.gd")
const Settings := preload("res://game/settings.gd")
const Eyes := preload("res://game/eyes.gd")

var passed := 0
var failed := 0


func _init() -> void:
	walls()
	planner()
	instincts()
	walled_world()
	bodies()
	sight()
	hiding()
	animals()
	pack()
	changing()
	by_hand()
	any_way()
	any_pace()
	relearning()
	cats()
	settings()
	print("%d passed, %d failed" % [passed, failed])
	quit(1 if failed > 0 else 0)


func ok(what: String, cond: bool) -> void:
	if cond:
		passed += 1
	else:
		failed += 1
		print("  FAIL ", what)


func near(what: String, got: float, want: float, within := 1e-9) -> void:
	ok("%s: got %s, want %s" % [what, got, want], got == want or absf(got - want) < within)


func make(overrides: Dictionary = {}) -> World:
	return World.new(config(overrides))


## The q world's rules (its tick rate, steps, jumping mice and animals that are points), unless overridden.
func config(overrides: Dictionary) -> Dictionary:
	var c := Settings.DEFAULTS.duplicate()
	c["seed"] = 1
	c.merge({"mouse-moves": "jumps", "tick-rate": 10.0, "even-steps": false, "cat-size": 0.0, "mouse-size": 0.0, "dog-size": 0.0, "catch-radius": 2.0}, true)
	c.merge(overrides, true)
	return c


func walls() -> void:
	var b := Walls.new(100, [[40, 40, 60, 60]])
	near("hit: straight at the block's face", b.hit(30, 50, 20, 0), 0.5)
	ok("which is a side", b.hit_axis == 0)
	near("miss: passes beside the block", b.hit(30, 30, 40, 0), INF)
	near("miss: stops before the block", b.hit(30, 50, 5, 0), INF)
	near("ending exactly at the face is not a hit", b.hit(30, 50, 10, 0), INF)
	near("sliding along a face is not a hit", b.hit(30, 40, 40, 0), INF)
	near("diagonal hit at the corner region", b.hit(30, 30, 20, 20), 0.5)
	near("vertical move hits", b.hit(50, 30, 0, 20), 0.5)
	ok("which is a top", b.hit_axis == 1)
	near("vertical move beside the block misses", b.hit(35, 30, 0, 40), INF)
	near("no walls: never hits", Walls.new(100, []).hit(10, 10, 50, 50), INF)
	var w := Walls.new(100, [[0, 40, 4, 60]])
	near("a path across the east edge hits the wall's copy", w.hit(98, 50, 10, 0), 0.2)
	near("a blocked move stops 0.05 short of the wall", 30 + 20 * b.reach(30, 50, 20, 0), 39.95)
	ok("the stopped cat is outside the wall", not b.inside(39.95, 50, 0))
	ok("and its next move into the wall is blocked at once", b.hit(39.95, 50, 5, 0) < 0.02)
	near("a free move is made in full", b.reach(30, 30, 5, 5), 1)
	ok("a block hides what is behind it", not b.sees(30, 50, 40, 0))
	ok("a clear line is visible", b.sees(30, 30, 40, 0))
	var p := Walls.new(100, Walls.layout("pillars", 100))
	ok("pillars hide along the diagonal", not p.sees(10, 10, 30, 30))
	ok("pillars: the open corridor is visible", p.sees(10, 50, 80, 0))
	ok("inside", b.inside(50, 50, 0))
	ok("within the margin", b.inside(39, 50, 2))
	ok("outside", not b.inside(30, 50, 2))
	ok("the margin reaches a wall across the edge", w.inside(99, 50, 2))
	var r := Walls.new(100, Walls.layout("rooms", 100))
	near("rooms: through the door at y 50", r.hit(20, 50, 10, 0), INF)
	ok("rooms: the wall at y 30 blocks", r.hit(20, 30, 10, 0) < 1)
	near("rooms: the door at the field's edge is open", r.hit(20, 0.5, 10, 0), INF)
	ok("whiskers: a wall 2 units east is felt E, SE and NE", b.whiskers(38, 50, 3) == ([1, 1, 0, 0, 0, 0, 0, 1] as Array[int]))
	ok("whiskers: a wall exactly at reach isn't felt", b.whiskers(37, 50, 3).max() == 0)
	var rng := RandomNumberGenerator.new()
	rng.seed = 5
	var l := Walls.random_layout(rng, 6, 6, 20, 100)
	ok("random layout: 6 blocks inside the field, sides 6-20", l.size() == 6 and l.all(func(x: Array) -> bool:
		return x.min() >= 0 and x.max() <= 100 and x[2] - x[0] >= 6 and x[2] - x[0] <= 20 and x[3] - x[1] >= 6 and x[3] - x[1] <= 20))
	near("a layout scales with the field", Walls.layout("pillars", 200)[0][2], 64)


func planner() -> void:
	var b := Walls.new(100, [[40, 40, 60, 60]])
	b.map_out(2, 1)
	b.plan_to(30, 50)
	near("0 at the goal", b.distance_to_goal(30, 50), 0)
	ok("around the block is longer than the straight line", b.distance_to_goal(70, 50) > 40)
	near("an open straight line is about its length", b.distance_to_goal(30, 20), 30, 3)
	near("inside the block is out of reach", b.distance_to_goal(50, 50), INF)
	var w := make({"controller": "planner"})
	w.walls = b
	var c := Policies.new(config({"controller": "planner"}))
	w.cat_x = 70.0; w.cat_y = 50.0; w.mouse_x = 30.0; w.mouse_y = 50.0
	ok("behind the block it doesn't push into it", c.choose(w) != 4)
	w.cat_x = 30.0; w.cat_y = 30.0; w.mouse_x = 34.0; w.mouse_y = 30.0
	ok("it goes straight for a mouse within reach", c.choose(w) == 0)


## The teacher "instincts": away from a near dog, to the mouse otherwise, never into a wall, and silent with nothing to teach.
func instincts() -> void:
	var c := Policies.new(config({"controller": "brain"}), "instincts")
	var w := make(BODIES.merged({"dogs": 1}))
	w.walls = Walls.new(100, [])
	w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 80.0; w.mouse_y = 50.0; w.dog.x = 50.0; w.dog.y = 90.0
	w.vision = 0
	ok("with the dog far away it goes to the mouse, fast", c.choose(w) == 0 and c.pace(w) == 2.0)
	w.dog.x = 62.0; w.dog.y = 50.0
	ok("with a dog near it runs the other way, mouse or not", c.choose(w) == 4)
	w.walls = Walls.new(100, [[35, 48, 43, 52]])
	w.dog.y = 51.0
	ok("... and aside when a wall is there (%d)" % c.choose(w), c.choose(w) == 5)
	w.dog.x = 50.0; w.dog.y = 90.0
	w.vision = -1; w.facing = 0.0
	ok("no mouse in sight and the way free: it says nothing", c.choose(w) == -1)
	w.facing = PI
	ok("... but it turns the cat aside when it runs at a wall", c.choose(w) in [2, 3, 5, 6])


const BODIES := {"cat-size": 1.0, "mouse-size": 1.0, "dog-size": 3.0, "catch-radius": 0.0}


## Bodies with a width: they meet, and walls stop them at their edge (vision plan E.1).
func bodies() -> void:
	var b := Walls.new(100, [[40, 40, 60, 60]])
	near("a body of radius 1 is stopped at its edge", 30 + 20 * b.reach(30, 50, 20, 0, 1.0), 38.95)
	near("it passes the block with room to spare", b.hit(30, 38.9, 40, 0, 1.0), INF)
	ok("but not where its edge would scrape it", b.hit(30, 39.1, 40, 0, 1.0) < 1.0)
	near("and slides along it when it just touches", b.hit(30, 39, 40, 0, 1.0), INF)
	var gap := Walls.new(100, [[40, 0, 50, 48], [40, 53, 50, 99]])
	ok("a gap of 5 lets a cat through and keeps a dog out", gap.hit(30, 50.5, 30, 0, 1.0) == INF and gap.hit(30, 50.5, 30, 0, 3.0) < 1.0)
	var w := make(BODIES)
	near("cat and mouse meet at 2, as far as a catch reached before", w.catch_radius, 2.0)
	near("cat and dog at 4", w.bite_radius, 4.0)
	for off: Array in [[1.9, true], [2.1, false]]:
		w = make(BODIES)
		w.cat_x = 20.0; w.cat_y = 20.0; w.mouse_x = 25.0; w.mouse_y = 20.0 + off[0]
		ok("a mouse %s to the side of the path: caught %s" % off, w.apply(0, 1)["caught"] == off[1])
	for off: Array in [[3.9, true], [4.1, false]]:
		w = make(BODIES.merged({"dogs": 1}))
		w.cat_x = 20.0; w.cat_y = 20.0; w.mouse_x = 70.0; w.mouse_y = 70.0; w.dog.x = 22.0; w.dog.y = 20.0 + off[0]
		ok("a dog %s to the side of the path: bitten %s" % off, w.apply(0, 1)["bitten"] == off[1])
	for moves: String in ["jumps", "organic"]:
		w = make(BODIES.merged({"world": "random", "mouse-moves": moves, "mice": 3, "dogs": 2}))
		var c := Policies.new(config({"controller": "random"}))
		var out := true
		for i in 3000:
			w.advance()
			w.apply(c.choose(w), 1, false)
			out = out and not w.walls.inside(w.cat_x, w.cat_y, 0.999)
			for a: World.Animal in w.mice + w.dogs:
				out = out and not w.walls.inside(a.x, a.y, a.size - 0.001)
		ok("%s: no part of anybody is ever inside a wall" % moves, out)


## Which receptors report anything, and by which cells: receptor -> [units of its six cells].
func lit(cells: Array) -> Dictionary:
	var out := {}
	for i in cells.size() / Eyes.CELLS:
		var six := cells.slice(i * Eyes.CELLS, (i + 1) * Eyes.CELLS)
		if six.max() > 0:
			out[i] = six
	return out


const RED := [1.0, 0.0, 0.0]
const GREEN := [0.4, 1.0, 0.0]
const BLUE := [0.0, 0.0, 1.0]


## The eyes report what is in front of each receptor: how much of it, and its colour (vision plan E.2, E.3).
func sight() -> void:
	var e := Eyes.new(16, 15.0, 100.0)            # 22.5 degrees a receptor
	ok("nothing there, nothing reported", lit(e.look([], [])).is_empty())
	var s := lit(e.look([[12.0, 2.0, 1.0, RED]], []))
	ok("a mouse 12 away: one receptor, the red cone for narrow things, one unit", s == {0: [1, 0, 0, 0, 0, 0]})
	s = lit(e.look([[10.0, 0.0, 1.0, RED]], []))
	ok("across the line between two receptors both see it", s.keys() == [0, 15])
	s = lit(e.look([[10.0, 2.0, 3.0, GREEN]], []))
	ok("a dog there is wide, fills one and part of those beside it, and sends green and a little red", s == {0: [0, 0, 0, 1, 2, 0], 1: [0, 0, 0, 0, 1, 0], 15: [0, 0, 0, 0, 1, 0]})
	s = lit(e.look([[30.0, 6.0, 3.0, GREEN]], []))
	ok("from far away it looks as narrow as a mouse", s == {0: [0, 1, 0, 0, 0, 0], 1: [0, 1, 0, 0, 0, 0]} or s == {0: [0, 2, 0, 0, 0, 0]} or s == {0: [1, 2, 0, 0, 0, 0]})
	var wall := [20.0, -30.0, 24.0, 30.0, BLUE]
	s = lit(e.look([], [wall]))
	ok("a wall fills all it covers", s.keys() == [0, 1, 2, 13, 14, 15] and s[0] == [0, 0, 0, 0, 0, 2])
	s = lit(e.look([[12.0, 2.0, 1.0, RED]], [wall]))
	ok("a mouse before the wall is seen instead of it", s[0] == [1, 0, 0, 0, 0, 0] and s[15] == [0, 0, 0, 0, 0, 2])
	s = lit(e.look([[30.0, 6.0, 1.0, RED]], [wall]))
	ok("behind it, it isn't", s[0] == [0, 0, 0, 0, 0, 2])
	ok("turned eyes (a re-learning world) report it elsewhere", lit(e.look([[12.0, 2.0, 1.0, RED]], [], 4)).keys() == [4])
	# two eyes, either side of the way it goes
	var plain := {"eyes": 2, "eye-receptors": 32, "cat-size": 1.0, "mouse-size": 1.0, "dog-size": 3.0, "catch-radius": 0.0, "mouse-step": 0.0}
	for d: float in [10.0, 20.0, 40.0]:
		var w := make(plain)
		w.cat_x = 20.0; w.cat_y = 50.0; w.mouse_x = 20.0 + d; w.mouse_y = 50.0
		w.advance()
		var part := atan2(4.0, d)
		ok("%d away: the left eye sees it to the right, the right eye to the left, further apart the nearer" % d,
			lit(w.seen[0]).has(int(part / (TAU / 32))) and lit(w.seen[1]).has(31 - int(part / (TAU / 32))))
	var w := make(plain)
	w.cat_x = 20.0; w.cat_y = 50.0; w.mouse_x = 40.0; w.mouse_y = 50.0
	w.apply(2, 1)
	w.advance()
	ok("after a move south the eyes are east and west of it", w.eyes_at[0].is_equal_approx(Vector2(4, 0)) and w.eyes_at[1].is_equal_approx(Vector2(-4, 0)))
	var m := w.senses()
	ok("the message says what the eyes see, and not what or where anything is", m["left"].size() == 192 and m["right"].size() == 192 and not m.has("vision") and not m.has("dogVision"))
	w = make(plain.merged({"eyes": 1}, true))
	w.advance()
	ok("one eye: nothing from the other", w.senses()["left"].size() == 192 and w.senses()["right"].is_empty() and w.eyes_at.size() == 1 and w.eyes_at[0] == Vector2.ZERO)
	# one limit on how far it sees, for everything alike (the user, 2026-12-26: "that would have to be for everything")
	for far: float in [0.0, 20.0]:
		w = make(plain.merged({"sight": far, "dogs": 1, "eye-receptors": 16}, true))
		w.walls = Walls.new(100, [[20.0, 80.0, 30.0, 90.0]])
		w.cat_x = 50.0; w.cat_y = 50.0
		w.mouse_x = 75.0; w.mouse_y = 50.0; w.dog.x = 50.0; w.dog.y = 21.0
		w._look()
		ok("sight %s: mouse, dog and wall further away than that are %s" % [far, "unseen" if far > 0.0 else "seen"], lit(w.seen[0]).is_empty() == (far > 0.0) and (lit(w.seen[0]).size() >= 3 or far > 0.0))
		w.mouse_x = 65.0; w.dog.y = 35.0
		w.walls = Walls.new(100, [[40.0, 62.0, 60.0, 72.0]])
		w._look()
		ok("sight %s: nearer, each is seen" % far, lit(w.seen[0]).size() >= 5)
	# the whole of a walled world: eyes stay out of walls, everybody in clear sight is seen, and it is quick
	w = make(plain.merged({"world": "random", "blocks": 10, "mice": 3, "dogs": 2, "eye-receptors": 16, "mouse-moves": "organic"}, true))
	var blind := make({"world": "random", "blocks": 10, "mice": 3, "dogs": 2, "mouse-moves": "organic", "cat-size": 1.0, "mouse-size": 1.0, "dog-size": 3.0, "catch-radius": 0.0, "mouse-step": 0.0})
	var c := Policies.new(config({"controller": "random"}))
	var out := true
	var found := true
	var same := true
	var us := 0
	for i in 500:
		w.advance()
		blind.advance()
		var t := Time.get_ticks_usec()
		w._look()
		us += Time.get_ticks_usec() - t
		same = same and w.mouse_x == blind.mouse_x and w.dogs[1].y == blind.dogs[1].y
		for at: Vector2 in w.eyes_at:
			out = out and not w.walls.inside(w.cat_x + at.x, w.cat_y + at.y, 0.0)
		if w.visible and w.distance() < 20.0:
			found = found and w.seen[0].max() > 0
		var way := c.choose(w)
		w.apply(way, 1)
		blind.apply(way, 1)
	ok("no eye is ever inside a wall", out)
	ok("a near mouse in clear sight lights the eyes", found)
	ok("eyes and colours change nobody's luck", same)
	ok("both eyes take %.2f ms a move among 10 blocks (at most 0.5)" % (us / 500e3), us < 500 * 500)
	var alike := make(plain.merged({"mice": 4}))
	ok("no two mice have quite the same colour", alike.mice[0].colour != alike.mice[1].colour and alike.mice[0].colour[0] > 0.6)
	ok("a colour that isn't one is refused", Settings.check(Settings.DEFAULTS.merged({"mouse-colour": "1,2,0"}, true)) != "" and Settings.check(Settings.DEFAULTS.duplicate()) == "")


func walled_world() -> void:
	for name: String in ["pillars", "wall", "rooms", "random"]:
		for moves: String in ["jumps", "organic"]:
			var w := make({"world": name, "mouse-moves": moves, "mice": 3, "distractor": true, "evasive": true, "controller": "random"})
			var c := Policies.new(config({"controller": "random"}))
			var out := true
			var clear := true
			for i in 3000:
				w.advance()
				var before := w.catches
				w.apply(c.choose(w), 1, false)
				out = out and not w.walls.inside(w.cat_x, w.cat_y, 0) and w.mice.all(func(m: World.Animal) -> bool: return not w.walls.inside(m.x, m.y, 0)) and not w.walls.inside(w.dog.x, w.dog.y, 0)
				if w.catches > before:
					clear = clear and not w.walls.inside(w.mouse_x, w.mouse_y, 2)
			ok("%s, %s: nobody is ever inside a wall" % [name, moves], out)
			ok("%s, %s: new mice appear clear of the walls" % [name, moves], clear)
	var w := make({"world": "pillars"})
	w.cat_x = 18.0; w.cat_y = 26.0; w.mouse_x = 40.0; w.mouse_y = 26.0
	w.advance()
	ok("a pillar hides the mouse: no slice, and visible is false", w.vision == -1 and not w.senses()["visible"])
	ok("unless walls aren't to count", make({"world": "pillars", "gap-walls": false}).senses()["gap"] == null)
	near("and it is 2 units from the cat's edge", w.senses()["gap"], 2 - w.cat_size)
	ok("the whiskers feel it to the east", w.senses()["whiskers"][0] == 1 and w.senses()["whiskers"][4] == 0)
	var r := w.apply(0, 1)
	ok("the move into it is blocked", r["blocked"])
	near("and stops short of it", w.cat_x, 19.95)
	ok("the brain is told that it was", r["judged"]["blocked"])
	ok("and which way the wall is", r["judged"]["wall"] == 0.0)
	var off: Dictionary = w.apply(4, 1)["judged"]
	ok("a free move wasn't", not off["blocked"])
	ok("and tells of no wall", off["wall"] == null)
	w.apply(0, 1)
	w.apply(0, 1)
	near("the order is still judged by its direction to the mouse", r["judged"]["cos"], 1)
	w.advance()
	ok("the blocked direction is felt next tick", w.senses()["blocked"] == 0)
	w.rest()
	w.advance()
	ok("and not after a rest", w.senses()["blocked"] == -1)
	w = make({"world": "pillars", "see-through": true})
	w.cat_x = 18.0; w.cat_y = 26.0; w.mouse_x = 40.0; w.mouse_y = 26.0
	w.advance()
	ok("a see-through pillar hides nothing", w.vision == 0)
	ok("but stops the cat", w.apply(0, 1)["blocked"])
	w = make({"world": "random", "layout-every-s": 10.0})
	var first := w.walls.rects.duplicate()
	for i in 100:
		w.advance()
	ok("the layout holds for its time", w.walls.rects == first and w.layouts == 1)
	w.advance()
	ok("then it is redrawn", w.walls.rects != first and w.layouts == 2)
	ok("with everyone clear of the new walls", not w.walls.inside(w.cat_x, w.cat_y, 0) and not w.walls.inside(w.mouse_x, w.mouse_y, 0))
	ok("the same seed draws the same layouts", make({"world": "random"}).walls.rects == first)


func hiding() -> void:
	var w := make({"blink": "2:3"})
	var seen := []
	for i in 100:
		w.advance()
		seen.append(w.visible)
	ok("blink 2:3: 20 ticks in sight, 30 hidden, over and over", range(100).all(func(i: int) -> bool: return seen[i] == (i % 50 < 20)))
	ok("ticks since it was seen", w.since_seen == 30 and w.vision == -1)
	ok("a hidden mouse is still judged", w.apply(0, 1)["judged"]["cos"] != null)


func animals() -> void:
	var w := make({"mice": 3})
	w.cat_x = 50.0; w.cat_y = 50.0
	for i in 3:
		w.mice[i].x = [80.0, 60.0, 10.0][i]
		w.mice[i].y = 50.0
	w.advance()
	ok("of several mice a scripted cat attends to the nearest", w.target == 1 and w.vision == 0)
	var told: Array = w.apply(0, 2)["judged"]["mice"]
	ok("the brain is told the way to every mouse in sight, and picks for itself %s" % [told], told.size() == 3 and told.count(0.0) == 2 and told.count(4.0) == 1)
	ok("which it catches, and only that one", w.catches == 1 and w.mice[0].x == 80.0 and w.mice[2].x == 10.0 and w.mice[1].x != 60.0)
	w = make({"mice": 2, "world": "pillars"})
	w.cat_x = 18.0; w.cat_y = 26.0
	w.mice[0].x = 34.0; w.mice[0].y = 26.0
	w.mice[1].x = 18.0; w.mice[1].y = 60.0
	w.advance()
	ok("one in sight comes before a nearer one behind a wall", w.target == 1)
	ok("and only that one is told of", w.apply(2, 1)["judged"]["mice"] == ([2.0] as Array[float]))
	# two mice in one path, or both on the cat: each is a catch
	w = make({"mice": 2})
	w.cat_x = 50.0; w.cat_y = 50.0
	w.mice[0].x = 54.0; w.mice[0].y = 50.0
	w.mice[1].x = 58.0; w.mice[1].y = 50.0
	w.apply(0, 2)
	ok("whichever mouse it runs into is caught, both if it is both", w.catches == 2)
	# the evasive mouse
	w = make({"evasive": true})
	w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 60.0; w.mouse_y = 50.0
	w.advance()
	near("a jumping mouse 10 units away steps 2 units off", w.mouse_x, 62)
	w.mouse_x = 66.0
	w.advance()
	near("16 units away it stays", w.mouse_x, 66)
	w = make({"evasive": true, "mouse-moves": "organic"})
	w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 60.0; w.mouse_y = 50.0
	w.gait.heading = PI
	w.advance()
	ok("an organic one turns and runs", w.mouse_x > 61.0 and absf(w.mouse_y - 50.0) < 0.1)
	# the dog
	w = make({"distractor": true})
	w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 50.0; w.mouse_y = 80.0; w.dog.x = 57.0; w.dog.y = 50.0
	w.advance()
	ok("the dog is seen in a slice of its own", w.dog_vision == 0 and w.vision == 2)
	near("how far off what can hurt is: from the cat's edge to the dog's", w.senses()["gap"], sqrt(pow(Geo.delta(w.cat_x, w.dog.x, 100), 2) + pow(Geo.delta(w.cat_y, w.dog.y, 100), 2)) - w.cat_size - w.dog.size)
	ok("and nothing where there is neither dog nor wall", make().senses()["gap"] == null)
	var r := w.apply(0, 1)
	ok("nothing names it to the brain", not r["judged"].keys().any(func(k: String) -> bool: return k.contains("dog")) and not w.senses().keys().any(func(k: String) -> bool: return k.contains("dog")))
	ok("and passes close enough to be bitten", not r["bitten"] and not w.apply(4, 1)["bitten"] and w.apply(0, 2)["bitten"] and w.bites == 1)
	var d := sqrt(pow(Geo.delta(w.cat_x, w.dog.x, 100), 2) + pow(Geo.delta(w.cat_y, w.dog.y, 100), 2))
	ok("then the dog is elsewhere", d >= 30.0 - 1e-9)
	# the dog that hunts
	var hunt := {"distractor": true, "mouse-moves": "organic", "tick-rate": 50.0, "even-steps": true, "mouse-max-speed": 0.0}
	w = make(hunt)
	w.cat_x = 50.0; w.cat_y = 50.0; w.dog.x = 85.0; w.dog.y = 50.0
	w.advance()
	ok("35 units away it only wanders", w.dog_mood == "wanders" and absf(Vector2(w.dog.dx, w.dog.dy).length() - 0.1) < 1e-6)
	w.dog.x = 75.0; w.dog.y = 50.0
	var ticks := 0
	var bitten := false
	while not bitten and ticks < 100:
		w.advance()
		if ticks == 0:
			ok("25 units away it runs at the cat", w.dog_mood == "chases" and absf(w.dog.dx + 0.6) < 0.01)
		bitten = w.rest()
		ticks += 1
	ok("and bites it, though the cat stands still (after %d ticks: 23 units at 30 a second)" % ticks, absi(ticks - 39) <= 1 and w.bites == 1)
	var at := Vector2(w.dog.x, w.dog.y)
	ok("a resting dog doesn't bite", not w.apply(4, 1)["bitten"])
	var rests := 0
	bitten = false
	while not bitten and rests < 200:
		w.cat_x = at.x; w.cat_y = at.y
		w.advance()
		bitten = w.rest()
		rests += 1
	ok("it rests where it bit for 3 seconds (%d ticks), then bites again" % rests, rests == 150 and w.bites == 2 and at == Vector2(w.dog.x, w.dog.y))
	w = make(hunt.merged({"world": "pillars"}))
	w.cat_x = 18.0; w.cat_y = 26.0; w.dog.x = 34.0; w.dog.y = 26.0
	w.advance()
	ok("it doesn't chase a cat behind a pillar", w.dog_mood == "wanders")
	w = make(hunt.merged({"dog-sees": 0.0}))
	w.cat_x = 50.0; w.cat_y = 50.0; w.dog.x = 50.5; w.dog.y = 50.0
	w.advance()
	ok("--dog-sees 0: it never hunts or bites a cat that stands still, and is elsewhere after a bite", w.dog_mood == "wanders" and not w.rest()
		and w.apply(0, 1)["bitten"] and Vector2(Geo.delta(w.cat_x, w.dog.x, 100), Geo.delta(w.cat_y, w.dog.y, 100)).length() > 29.0)


## Several dogs (researchNotes/FUNDAMENTAL_EXPERIMENTS.md).
func pack() -> void:
	var hunt := {"dogs": 2, "mouse-moves": "organic", "tick-rate": 50.0, "even-steps": true, "mouse-max-speed": 0.0}
	var w := make(hunt)
	ok("two dogs", w.dogs.size() == 2)
	w.cat_x = 50.0; w.cat_y = 50.0
	w.dogs[0].x = 70.0; w.dogs[0].y = 50.0
	w.dogs[1].x = 50.0; w.dogs[1].y = 65.0
	w.advance()
	ok("the log speaks of the nearer one", w.dog_target == 1 and w.dog_vision == 2)
	ok("both hunt it", w.dogs.all(func(d: World.Animal) -> bool: return d.mood == "chases"))
	w.cat_x = 50.0; w.cat_y = 50.0
	w.dogs[0].x = 50.5; w.dogs[0].y = 50.0
	w.dogs[1].x = 90.0; w.dogs[1].y = 90.0
	ok("one bites", w.rest() and w.bites == 1)
	ok("and rests; the other doesn't", w.dogs[0].rest == 150 and w.dogs[1].rest == 0)
	w.dogs[1].x = 50.0; w.dogs[1].y = 50.5
	ok("so the other can still bite", w.rest() and w.bites == 2)
	ok("without --bites-to-die it never dies", not w.dead())
	w = make(hunt.merged({"bites-to-die": 2}))
	w.bites = 1
	ok("one bite of two: it lives", not w.dead())
	w.bites = 2
	ok("two of two: it is dead", w.dead())
	w = make({"dogs": 2, "world": "pillars"})
	w.cat_x = 18.0; w.cat_y = 26.0
	w.dogs[0].x = 34.0; w.dogs[0].y = 26.0
	w.dogs[1].x = 18.0; w.dogs[1].y = 60.0
	w.advance()
	ok("a dog in sight comes before a nearer one behind a wall", w.dog_target == 1 and w.dog_vision >= 0)
	ok("--distractor is one dog", make({"distractor": true}).dogs.size() == 1)


## Conditions that change during a run.
func changing() -> void:
	var c := World.parse_conditions("b6m3d1:2,b10m1d0w1:0.5")
	ok("a schedule of conditions is read %s" % [c], c.size() == 2 and c[0][0]["blocks"] == 6 and c[0][0]["mice"] == 3 and c[0][0]["dogs"] == 1
		and c[0][0]["layout"] == 0 and c[1][0]["layout"] == 1 and c[1][1] == 0.5)
	var w := make({"mouse-moves": "organic", "conditions": "b0m1d0:2,b6m1d0:2,b6m1d0w1:2,b6m3d2w1:2,b6m1d1w1:2,b0m1d0:2,b6m1d0:2,b10m1d0:2"})
	var seen := []
	var held := true
	var stayed := true
	var was := Vector2(w.cat_x, w.cat_y)
	for i in 160:
		w.advance()
		if i % 20 == 0:
			seen.append({"rects": w.walls.rects.duplicate(), "n": [w.walls.rects.size(), w.mice.size(), w.dogs.size()], "name": w.condition["name"]})
			stayed = stayed and (Vector2(w.cat_x, w.cat_y) == was or w.walls.inside(was.x, was.y, w.spawn_clear))
		held = held and not w.walls.inside(w.cat_x, w.cat_y, 0) and (w.mice + w.dogs).all(func(a: World.Animal) -> bool: return not w.walls.inside(a.x, a.y, 0))
		held = held and w.target < w.mice.size() and (w.dogs.is_empty() or w.dog_target < w.dogs.size())
		held = held and (not w.walls.rects.is_empty() or w.touch.max() == 0) and (not w.dogs.is_empty() or w.dog_vision == -1)
		w.apply(i % 8, 1)
		was = Vector2(w.cat_x, w.cat_y)
	ok("walls, mice and dogs come and go on time %s" % [seen.map(func(s: Dictionary) -> Array: return s["n"])],
		seen.map(func(s: Dictionary) -> Array: return s["n"]) == [[0, 1, 0], [6, 1, 0], [6, 1, 0], [6, 3, 2], [6, 1, 1], [0, 1, 0], [6, 1, 0], [10, 1, 0]])
	ok("nobody is ever in a wall, feels one that has gone, or sees a dog that has gone", held)
	ok("the cat stays where it was, unless a wall fell on it", stayed)
	ok("another layout is another", seen[1]["rects"] != seen[2]["rects"])
	ok("and the first one comes back as it was", seen[1]["rects"] == seen[6]["rects"])
	ok("more blocks are the same ones and some more", seen[7]["rects"].slice(0, 6) == seen[6]["rects"])
	ok("the message to the brain says nothing of a change", w.senses().keys() == make().senses().keys())
	# whatever the cat does, the walls of a seed are the same ones
	var other := make({"mouse-moves": "organic", "conditions": "b0m1d0:2,b6m3d1:2"})
	for i in 25:
		other.advance()
		other.apply(0, 2)
	ok("the walls depend on the seed alone", other.walls.rects == seen[1]["rects"] and make({"world": "random"}).walls.rects == seen[1]["rects"]
		and make({"conditions": "b6m1d0:1", "seed": 2}).walls.rects != seen[1]["rects"])


## Conditions that someone changes while the world goes on (the game's E).
func by_hand() -> void:
	for name: String in ["b6m3d1", "b6m3d1w2", "roomsm1d0", "pillarsm2d2", "b0m1d0"]:
		ok("a condition's name says all of it: %s" % name, World.condition_name(World.read_condition(name)) == name)
	ok("no mouse, or an unknown world, can't be read", World.read_condition("b1m0d0").is_empty() and World.read_condition("mazem1d0").is_empty())
	for begun: Array in [[{}, "b0m1d0"], [{"world": "rooms", "mice": 2}, "roomsm2d0"], [{"world": "random", "blocks": 5, "dogs": 1}, "b5m1d1"], [{"conditions": "b3m1d0:9"}, "b3m1d0"]]:
		ok("what a world begins as: %s" % [begun], make(begun[0]).now()["name"] == begun[1])
	var w := make({"mouse-moves": "organic"})
	for i in 5:
		w.advance()
		w.apply(0, 1)
	var cat := Vector2(w.cat_x, w.cat_y)
	var mouse := w.mice[0]
	w.order({"mice": 2})
	w.order({"dogs": 1})
	ok("changes add up, and nothing happens before the next tick", w.soon()["name"] == "b0m2d1" and w.now()["name"] == "b0m1d0" and w.mice.size() == 1)
	w.advance()
	ok("then they are there; the cat and the first mouse live on", w.mice.size() == 2 and w.dogs.size() == 1 and w.mice[0] == mouse and Vector2(w.cat_x, w.cat_y) == cat)
	var rects := []
	for to: Array in [[{"world": "random", "blocks": 6}, 6], [{"layout": 1}, 6], [{"world": "pillars"}, -1], [{"world": "rooms"}, -1], [{"world": "none"}, 0]]:
		w.order(to[0])
		w.advance()
		w.apply(0, 1)
		ok("walls changed by hand: %s" % [to[0]], (w.walls.rects.size() == to[1] or to[1] < 0 and not w.walls.rects.is_empty()) and not w.walls.rects in rects and w.mice.size() == 2)
		ok("... and nobody is in them", not w.walls.inside(w.cat_x, w.cat_y, 0) and (w.mice + w.dogs).all(func(a: World.Animal) -> bool: return not w.walls.inside(a.x, a.y, 0)))
		rects.append(w.walls.rects)
	var planned := make({"conditions": "b0m1d0:1,b0m3d0:1"})      # 10 ticks each
	planned.order({"dogs": 1})
	for i in 10:
		planned.advance()
	ok("a schedule goes on after a change by hand, which lasts until its next one", planned.dogs.size() == 1 and planned.mice.size() == 1)
	planned.advance()
	ok("... and then it is as planned", planned.dogs.is_empty() and planned.mice.size() == 3)
	var drawn := make({"world": "random", "blocks": 4, "layout-every-s": 1.0})
	drawn.advance()
	drawn.order({"mice": 2})
	for i in 11:
		drawn.advance()
	ok("walls that are drawn again and again still are when a mouse is added", drawn.layouts > 1 and drawn.walls.rects == drawn._walls_of(drawn.now()).rects)
	drawn.order({"layout": 9})
	for i in 25:
		drawn.advance()
	ok("... and walls put there by hand stay", drawn.now()["layout"] == 9 and drawn.walls.rects == drawn._walls_of(drawn.now()).rects)


## The cat can go any way, not only the eight (credit-trace plan §2d).
func any_way() -> void:
	for even: bool in [true, false]:
		var w := make({"even-steps": even})
		w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 80.0; w.mouse_y = 50.0
		var r := w.apply(0.5, 1)
		near("0.5 is halfway between E and SE", rad_to_deg(atan2(r["dy"], r["dx"])), 22.5, 1e-9)
		near("one step long" if even else "with uneven steps, on the square the eight lie on", Vector2(r["dx"], r["dy"]).length() if even else r["dx"], 5.0, 1e-5)
		near("and it is judged by where it really went", r["judged"]["cos"], cos(PI / 8), 1e-9)
		var a := make({"even-steps": even}).apply(3.0, 1)
		var b := make({"even-steps": even}).apply(3.0001, 1)
		ok("nothing jumps at one of the eight", absf(a["dx"] - b["dx"]) + absf(a["dy"] - b["dy"]) < 0.002)
	var p := make({"world": "pillars"})
	p.cat_x = 18.0; p.cat_y = 26.0; p.mouse_x = 40.0; p.mouse_y = 26.0
	var slant := p.apply(7.7, 1)
	ok("a wall stops it on any heading", slant["blocked"])
	ok("and lies straight on, whatever the heading", slant["judged"]["wall"] == 0.0)
	p.advance()
	ok("and is felt by the nearest whisker", p.senses()["blocked"] == 0)
	var turned := make({"relearn": "L180:100"})
	turned.cat_x = 50.0; turned.cat_y = 50.0
	turned.advance()
	near("turned legs turn any heading", turned.apply(0.5, 1)["dx"], -5.0, 1e-9)


## A pace needn't be a whole number (cat-speed plan S.1): the body goes that much further, catches on the way, and walls stop it.
func any_pace() -> void:
	for p: float in [0.25, 0.8, 1.0, 1.37, 2.0]:
		near("pace %s straight" % p, make({"cat-speed": 50.0}).apply(0, p)["dx"], 5.0 * p)
		var slant := make({"even-steps": true}).apply(0.5, p)
		near("pace %s in between two directions" % p, sqrt(slant["dx"] * slant["dx"] + slant["dy"] * slant["dy"]), 5.0 * p)
	var w := make()
	w.mouse_x = Geo.wrap(w.cat_x + 9.0, 100)
	w.mouse_y = w.cat_y
	ok("a mouse out of reach at pace 1.3", not w.apply(0, 1.3)["caught"])
	w = make()
	w.mouse_x = Geo.wrap(w.cat_x + 9.0, 100)
	w.mouse_y = w.cat_y
	ok("is caught on the way at pace 1.5", w.apply(0, 1.5)["caught"])
	var set_ := {"controller": "reactive", "policy-paces": "2:1.5:0.5:0.25", "policy-near": 15.0}
	w = make(set_)
	var cat := Policies.new(config(set_))
	w.touch = [0, 0, 0, 0, 0, 0, 0, 0]
	w.vision = 0
	w.mouse_y = w.cat_y
	w.mouse_x = Geo.wrap(w.cat_x + 30, 100)
	near("a scripted cat's pace: the mouse far away", cat.pace(w), 2.0)
	w.mouse_x = Geo.wrap(w.cat_x + 10, 100)
	near("near", cat.pace(w), 1.5)
	w.vision = -1
	near("not in sight", cat.pace(w), 0.5)
	w.touch = [0, 0, 1, 0, 0, 0, 0, 0]
	near("and a wall at its whiskers, whatever it sees", cat.pace(w), 0.25)
	near("one pace for everything", Policies.new(config({"policy-pace": 1.25})).pace(w), 1.25)
	ok("paces that can't be read are refused", Settings.check(config({"policy-paces": "1:2:3"})) != "" and Settings.check(config({"policy-paces": "1:2:3:0"})) != "" and Settings.check(config({"policy-paces": "1:2:3:0.5"})) == "")


## The slice (0 E .. 7 NE) in which an eye's cells for red, the mouse's colour, report the most.
func _mostly(cells: Array) -> int:
	var by := [0, 0, 0, 0, 0, 0, 0, 0]
	var n := cells.size() / Eyes.CELLS
	for i in n:
		by[int((i + 0.5) * 8 / n + 0.5) % 8] += cells[i * Eyes.CELLS] + cells[i * Eyes.CELLS + 3]
	return by.find(by.max())


func relearning() -> void:
	var w := make({"relearn": "A:1,L180:1,L90:1,E180:1,FLEE:1,A:1", "mouse-size": 1.0})
	var got := {}
	for i in 65:
		w.advance()
		w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 80.0; w.mouse_y = 51.0
		w._look()
		var s := w.senses()
		w.apply(0, 1)
		var moved := Vector2(w.cat_x - 50.0, w.cat_y - 50.0)
		got[[i / 10, w.relearn]] = [_mostly(s["left"]), moved, s["goal"]]
	ok("the schedule: %s" % [got.keys()], got.keys() == [[0, "A"], [1, "L180"], [2, "L90"], [3, "E180"], [4, "FLEE"], [5, "A"], [6, "A"]])
	ok("A: as it is", got[[0, "A"]] == [0, Vector2(5, 0), 1])
	ok("L180: ordered east, the legs go west", got[[1, "L180"]] == [0, Vector2(-5, 0), 1])
	ok("L90: ordered east, they go south", got[[2, "L90"]] == [0, Vector2(0, 5), 1])
	ok("E180: a mouse in the east is seen in the west", got[[3, "E180"]] == [4, Vector2(5, 0), 1])
	ok("FLEE: only the goal turns", got[[4, "FLEE"]] == [0, Vector2(5, 0), -1])


func cats() -> void:
	var c := config({"controller": "persist"})
	var p := Policies.new(c)
	var w := World.new(c)
	w.vision = 2
	var d := p.choose(w)
	ok("persist follows an edge of the slice it sees", d in [2, 3])
	w.vision = -1
	ok("and keeps going when the mouse is gone", range(20).all(func(_i: int) -> bool: return p.choose(w) == d))
	p = Policies.new(config({"controller": "reactive"}))
	w.vision = -1
	var tried := {}
	for i in 100:
		tried[p.choose(w)] = true
	ok("reactive wanders when the mouse is gone", tried.size() == 8)
	p = Policies.new(config({"controller": "random", "tick-rate": 50.0}))
	var run: Array[int] = []
	for i in 500:
		run.append(p.choose(w))
	ok("a random choice lasts 0.1 s at any tick rate", range(100).all(func(i: int) -> bool: return run.slice(i * 5, i * 5 + 5).max() == run.slice(i * 5, i * 5 + 5).min()))
	# in rooms, the one that plans must do best, and seeing must beat chance
	var got := {}
	for kind: String in ["random", "reactive", "planner"]:
		got[kind] = 0
		for s in 4:
			c = config({"controller": kind, "world": "rooms", "seed": s})
			w = World.new(c)
			p = Policies.new(c)
			for i in 1500:
				w.advance()
				w.apply(p.choose(w), 1, false)
			got[kind] += w.catches
	ok("in rooms: planner > reactive > random %s" % got, got["planner"] > got["reactive"] and got["reactive"] > got["random"])


func settings() -> void:
	for good: String in ["--world rooms --see-through", "--blink 2:2", "--relearn A:10,FLEE:5", "--world random --layout-every-s 100", "--mice 3 --evasive --distractor", "--dogs 3 --world rooms", "--conditions b0m1d0:10,b6m3d2w1:5 --blink 2:2"]:
		ok("accepted: " + good, Settings.parse(good.split(" "))["error"] == "")
	for bad: String in ["--world maze", "--blink 2", "--blink 0:2", "--relearn A", "--relearn B:10", "--relearn A:0", "--world wall --layout-every-s 100", "--mice 0", "--block-min 30", "--dogs -1", "--conditions b0m1d0", "--conditions b0m0d0:10", "--conditions b6m1d0:0", "--conditions m1d0:5",
			"--conditions b6m1d0:5 --world rooms", "--conditions b6m1d0:5 --dogs 1", "--conditions b6m1d0:5 --relearn A:10"]:
		ok("refused: " + bad, Settings.parse(bad.split(" "))["error"] != "")
