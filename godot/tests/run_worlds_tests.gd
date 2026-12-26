extends SceneTree
## Tests of the harder worlds (viewer plan G2.2-G2.5): walls, whiskers, sight, hidden mice, the dog, scripted cats and
## the re-learning worlds. The wall and planner tests are the original q world's, case for case.
## Run from the repo root: godot --headless --path godot --script res://tests/run_worlds_tests.gd   (exit 1 on a failure)

const Geo := preload("res://game/geometry.gd")
const Walls := preload("res://game/walls.gd")
const World := preload("res://game/world.gd")
const Policies := preload("res://game/policies.gd")
const Settings := preload("res://game/settings.gd")

var passed := 0
var failed := 0


func _init() -> void:
	walls()
	planner()
	walled_world()
	hiding()
	animals()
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


## The q world's rules (its tick rate, steps and jumping mice), unless overridden.
func config(overrides: Dictionary) -> Dictionary:
	var c := Settings.DEFAULTS.duplicate()
	c["seed"] = 1
	c.merge({"mouse-moves": "jumps", "tick-rate": 10.0, "even-steps": false}, true)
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
	ok("the whiskers feel it to the east", w.senses()["whiskers"][0] == 1 and w.senses()["whiskers"][4] == 0)
	var r := w.apply(0, 1)
	ok("the move into it is blocked", r["blocked"])
	near("and stops short of it", w.cat_x, 19.95)
	ok("the brain is told that it was", r["judged"]["blocked"])
	ok("a free move wasn't", not w.apply(4, 1)["judged"]["blocked"])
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
	ok("of several mice it attends to the nearest", w.target == 1 and w.vision == 0)
	w.apply(0, 2)
	ok("which it catches, and only that one", w.catches == 1 and w.mice[0].x == 80.0 and w.mice[2].x == 10.0 and w.mice[1].x != 60.0)
	w = make({"mice": 2, "world": "pillars"})
	w.cat_x = 18.0; w.cat_y = 26.0
	w.mice[0].x = 34.0; w.mice[0].y = 26.0
	w.mice[1].x = 18.0; w.mice[1].y = 60.0
	w.advance()
	ok("one in sight comes before a nearer one behind a wall", w.target == 1)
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
	ok("the dog is seen in a slice of its own", w.senses()["dogVision"] == 0 and w.senses()["vision"] == 2)
	var r := w.apply(0, 1)
	near("the move is judged against the dog too: straight at it", r["judged"]["dogCos"], 1)
	near("from 7 units away", r["judged"]["dogDist"], 7)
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
	ok("no dog: nothing is said of one", make().senses()["dogVision"] == -1 and make().apply(0, 1)["judged"]["dogCos"] == null)


func relearning() -> void:
	var w := make({"relearn": "A:1,L180:1,L90:1,E180:1,FLEE:1,A:1"})
	var got := {}
	for i in 65:
		w.advance()
		w.cat_x = 50.0; w.cat_y = 50.0; w.mouse_x = 80.0; w.mouse_y = 51.0
		w.vision = Geo.slice(30, 1, 8)
		var s := w.senses()
		w.apply(0, 1)
		var moved := Vector2(w.cat_x - 50.0, w.cat_y - 50.0)
		got[[i / 10, w.relearn]] = [s["vision"], moved, s["goal"]]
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
	for good: String in ["--world rooms --see-through", "--blink 2:2", "--relearn A:10,FLEE:5", "--world random --layout-every-s 100", "--mice 3 --evasive --distractor"]:
		ok("accepted: " + good, Settings.parse(good.split(" "))["error"] == "")
	for bad: String in ["--world maze", "--blink 2", "--blink 0:2", "--relearn A", "--relearn B:10", "--relearn A:0", "--world wall --layout-every-s 100", "--mice 0", "--block-min 30"]:
		ok("refused: " + bad, Settings.parse(bad.split(" "))["error"] != "")
