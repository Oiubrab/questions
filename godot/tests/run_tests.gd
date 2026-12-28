extends SceneTree
## Tests of the Godot world (viewer plan G2.1), ported from q/tests/test_geometry.q, plus the world's own rules.
## Run from the repo root: godot --headless --path godot --script res://tests/run_tests.gd   (exit 1 on a failure)

const Geo := preload("res://game/geometry.gd")
const World := preload("res://game/world.gd")
const MouseGait := preload("res://game/mouse_gait.gd")
const Settings := preload("res://game/settings.gd")

var passed := 0
var failed := 0


func _init() -> void:
	geometry()
	world_rules()
	gait()
	steps()
	scripted()
	settings()
	start_panel()
	print("%d passed, %d failed" % [passed, failed])
	quit(1 if failed > 0 else 0)


func ok(what: String, cond: bool) -> void:
	if cond:
		passed += 1
	else:
		failed += 1
		print("  FAIL ", what)


func near(what: String, got: float, want: float) -> void:
	ok("%s: got %s, want %s" % [what, got, want], absf(got - want) < 1e-9)


func geometry() -> void:
	near("path distance: a far mouse is far", Geo.path_distance(10, 0, 5, 30), 30)
	near("path distance: a near mouse", Geo.path_distance(10, 0, 5, 1), 1)
	near("path distance clamps before the start", Geo.path_distance(10, 0, -3, 4), 5)
	near("path distance clamps past the end", Geo.path_distance(10, 0, 13, 4), 5)
	near("path distance of no move", Geo.path_distance(0, 0, 3, 4), 5)
	near("path distance, diagonal", Geo.path_distance(10, 10, 0, 10), sqrt(50.0))
	near("cosine towards", Geo.cosine(1, 0, 1, 0), 1)
	near("cosine away", Geo.cosine(1, 0, -1, 0), -1)
	near("cosine across", Geo.cosine(1, 0, 0, 1), 0)
	ok("cosine of nothing is undefined", is_nan(Geo.cosine(0, 0, 1, 0)))
	var pts := [[10, 0], [10, 10], [0, 10], [-10, 10], [-10, 0], [-10, -10], [0, -10], [10, -10]]
	for k in 8:
		var a := (k + 0.5) * TAU / 8
		ok("slice %d at its centre" % k, Geo.slice(10 * cos(a), 10 * sin(a), 8) == k)
		ok("slice %d at its boundary" % k, Geo.slice(pts[k][0], pts[k][1], 8) == k)
		ok("moving along direction %d is the lower edge of slice %d" % [k, k], Geo.slice(Geo.DIR_X[k], Geo.DIR_Y[k], 8) == k)
	ok("just below a full turn is the last slice", Geo.slice(10, -1e-7 * 100, 8) == 7)
	ok("no direction, no slice", Geo.slice(0, 0, 8) == -1)
	near("across the east edge", Geo.delta(98, 2, 100), 4)
	near("across the west edge", Geo.delta(2, 98, 100), -4)
	near("inside the field, the plain difference", Geo.delta(10, 30, 100), 20)
	near("wrapping a negative", Geo.wrap(-3, 100), 97)
	near("wrapping an overflow", Geo.wrap(103, 100), 3)


func make(overrides: Dictionary = {}) -> World:
	var c := Settings.DEFAULTS.duplicate()
	c["seed"] = 1
	c.merge({"mouse-moves": "jumps", "tick-rate": 10.0, "even-steps": false}, true)   # the q world's rules; gait() and steps() test the defaults
	c.merge(overrides, true)
	return World.new(c)


func world_rules() -> void:
	var w := make()
	ok("the mouse starts in the middle", w.mouse_x == 50.0 and w.mouse_y == 50.0)
	ok("the cat starts 30-45 units away", w.distance() >= 30.0 - 1e-9 and w.distance() <= 45.0 + 1e-9)
	for i in 9:
		w.advance()
	ok("the mouse stands still for 9 ticks", w.mouse_x == 50.0 and w.mouse_y == 50.0)
	w.advance()
	near("and steps 2 units on the 10th", sqrt(pow(w.mouse_x - 50, 2) + pow(w.mouse_y - 50, 2)), 2)

	# a catch: the move passes the mouse
	w = make()
	w.cat_x = 97.0; w.cat_y = 50.0; w.mouse_x = 3.0; w.mouse_y = 51.0
	w.advance()
	ok("a mouse across the edge is seen to the east", w.vision == 0)
	var r := w.apply(0, 2)
	ok("a move across the edge passes the mouse and catches it", r["caught"] and w.catches == 1)
	near("the cat wrapped", w.cat_x, 7)
	near("one meal in the stomach", w.satiety, 1)
	near("the move is judged against the mouse it was aimed at, not the new one", r["judged"]["cos"], 6 / sqrt(37.0))
	near("judged dist is the distance to the new mouse", r["judged"]["dist"], w.distance())
	ok("the new mouse is 30-45 units from the cat", w.distance() >= 30.0 - 1e-9 and w.distance() <= 45.0 + 1e-9)
	w.advance()
	near("hunger: the stomach leaks", w.satiety, exp(-1.0 / 200))

	# judged values of a diagonal move
	w = make()
	w.cat_x = 20.0; w.cat_y = 20.0; w.mouse_x = 40.0; w.mouse_y = 20.0
	w.advance()
	r = w.apply(1, 1)
	near("judged cos of SE against E", r["judged"]["cos"], sqrt(0.5))
	near("judged dot is the unnormalised move", r["judged"]["dot"], 5)
	near("a diagonal move is 5 units along each axis", w.cat_x + w.cat_y, 50)
	ok("no catch from far away", not r["caught"])
	ok("the senses hold no position", not w.senses().keys().any(func(k: String) -> bool: return k in ["catX", "mouseX", "x", "y"]))

	# the same seed is the same world
	var a := make()
	var b := make()
	for i in 200:
		for v: World in [a, b]:
			v.advance()
			v.apply(maxi(v.vision, 0), 1)
	ok("the same seed is the same world", a.cat_x == b.cat_x and a.mouse_y == b.mouse_y and a.catches == b.catches)
	ok("another seed is another world", make({"seed": 2}).cat_x != make().cat_x)
	ok("positions stay in the field", a.cat_x >= 0 and a.cat_x < 100 and a.mouse_x >= 0 and a.mouse_x < 100)


## The organic mouse (mouse_gait.gd): turns along a bell curve, sway, and nerves.
func gait() -> void:
	ok("the mouse is organic by default", Settings.DEFAULTS["mouse-moves"] == "organic")
	var rng := RandomNumberGenerator.new()
	rng.seed = 4
	var c := Settings.DEFAULTS.duplicate()
	c["mouse-sway-deg"] = 0.0
	var g := MouseGait.new(c, rng)
	var sharpest := 0.0
	var jerk := 0.0
	var last := 0.0
	var left := 0
	for i in 20000:
		var before := g.heading
		g.steer(rng)
		var t := g.heading - before
		sharpest = maxf(sharpest, absf(t))
		if g._length > 40 and g._at > 1:
			jerk = maxf(jerk, absf(t - last))
		left += int(t < 0)
		last = t
	ok("no turn is sharper than the setting (%.3f)" % sharpest, sharpest <= deg_to_rad(11.25) + 1e-12 and sharpest > 0.15)
	ok("longer turns ease in and out (largest change a frame %.3f)" % jerk, jerk < 0.04)
	ok("it turns both ways", left > 5000 and left < 15000)

	c["mouse-turn-deg"] = 0.0
	c["mouse-sway-deg"] = 0.05
	g = MouseGait.new(c, rng)
	var from := g.heading
	for i in 500:
		g.steer(rng)
	near("the sway: 25 degrees one way in half a period", g.heading, from - deg_to_rad(25))
	for i in 499:
		g.steer(rng)
	near("and back", g.heading, from - deg_to_rad(0.05))
	near("nerves: 20 units away, 10 units a second", g.speed(20), 10)
	near("never above the top speed", g.speed(1), 40)

	# in the world, with no turning: it runs straight, and across the edges
	var w := make({"mouse-moves": "organic", "mouse-turn-deg": 0.0, "mouse-sway-deg": 0.0, "mouse-max-speed": 6.0})
	w.mouse_x = 99.5; w.mouse_y = 50.0; w.cat_x = 90.0; w.cat_y = 50.0
	w.gait.heading = 0.0
	w.advance()
	near("one tick is its speed, across the edge", w.mouse_x, 0.1)
	near("and straight ahead", w.mouse_y, 50)
	var a := make({"mouse-moves": "organic"})
	var b := make({"mouse-moves": "organic"})
	for i in 500:
		for v: World in [a, b]:
			v.advance()
			v.apply(maxi(v.vision, 0), 1)
	ok("the same seed is the same mouse", a.mouse_x == b.mouse_x and a.catches == b.catches)
	ok("it stays in the field and gets caught (%d catches)" % a.catches, a.mouse_x >= 0 and a.mouse_x < 100 and a.catches > 25)


## The default world's fine steps (plan §10.3): everything in seconds, cut by the tick rate.
func steps() -> void:
	var c := Settings.DEFAULTS.duplicate()
	c["seed"] = 1
	var w := World.new(c)
	w.cat_x = 20.0; w.cat_y = 20.0; w.mouse_x = 60.0; w.mouse_y = 20.0
	w.apply(0, 1)
	near("a straight move is 1 unit", w.cat_x, 21)
	w.apply(1, 1)
	near("a diagonal move is 1 unit too", sqrt(pow(w.cat_x - 21, 2) + pow(w.cat_y - 20, 2)), 1)
	# the same second at three tick rates: the stomach leaks alike, and a straight-running mouse gets as far
	for rate: float in [10.0, 50.0, 60.0]:
		c.merge({"tick-rate": rate, "mouse-turn-deg": 0.0, "mouse-sway-deg": 0.0, "mouse-max-speed": 5.0}, true)
		w = World.new(c)
		w.cat_x = 30.0; w.cat_y = 50.0; w.mouse_x = 40.0; w.mouse_y = 50.0
		w.gait.heading = 0.0
		w.satiety = 1.0
		for i in int(rate):
			w.advance()
		near("%d ticks a second: the mouse runs 5 units in one" % rate, w.mouse_x, 45)
		near("%d ticks a second: the stomach leaks e^(-1/20)" % rate, w.satiety, exp(-0.05))
	# the sway, cut finer
	c["mouse-sway-deg"] = 0.05
	w = World.new(c)
	var from := w.gait.heading
	for i in 480:
		w.advance()
	near("the sway at 60 ticks a second", w.gait.heading, from - deg_to_rad(24))


func scripted() -> void:
	# a cat that always moves along the seen slice's lower edge is at most 45 degrees off
	var w := make({"seed": 3})
	var total := 0.0
	for i in 1000:
		w.advance()
		total += w.apply(maxi(w.vision, 0), 1)["alignment"]
	ok("following the seen slice: mean alignment above 0.8 (%.2f)" % (total / 1000), total / 1000 > 0.8)
	ok("and it eats (%d catches in 1,000 ticks)" % w.catches, w.catches > 50)


func settings() -> void:
	var c := Settings.parse(PackedStringArray(["--seed", "7", "--lockstep", "--speed", "4"]))
	ok("settings parse: %s" % c["error"], c["error"] == "" and c["seed"] == 7 and c["lockstep"] and c["speed"] == 4.0)
	for bad: Array in [["--sede", "7"], ["--seed"], ["--seed", "x"], ["--seed", "0"], ["--controller", "dog"], ["--speed", "0"], ["--field-size", "0"], ["--mouse-moves", "hops"], ["--mouse-fps", "0"], ["--time-stretch", "-1"]]:
		ok("refused: %s" % " ".join(bad), Settings.parse(PackedStringArray(bad))["error"] != "")


## The start panel: defaults, saved set-ups and what it remembers. Built without a window; nothing is started.
func start_panel() -> void:
	var file := "user://_test_panel.json"
	DirAccess.remove_absolute(file)
	var g := panel(file)
	ok("nothing is chosen from the list of set-ups at first", g.pick_setup.selected == 0)
	g._put("mice", "4")
	g._put("evasive", "true")
	g._put("world", "pillars")
	g._put("sight-cols", "400")
	g._sizes_changed()
	ok("the panel says how wide the sight brains become", (g.size_shown["sight"][3] as Label).text == "3 × 400 each")
	g.setup_name.text = "mine"
	g._save_setup()
	g._to_defaults()
	ok("defaults: the page on screen goes back", g._text_in("mice") == "1" and g._text_in("evasive") == "false" and g._text_in("world") == "none")
	ok("... and the other page stays", g._text_in("sight-cols") == "400")
	g.world_page.visible = false
	g._to_defaults()
	ok("... until it is its turn", g._text_in("sight-cols") == "")
	g._load_setup("Small brain (5 × 44)")
	ok("the small brain is 5 by 44, and nothing is wrong with it", (g.size_shown["central"][3] as Label).text == "5 × 44")
	ok("... judged as it was then", g._text_in("pull-baseline") == "off")
	for ready: String in g.Setups.READY:
		g._load_setup(ready)
		ok("%s has the size in its name, and nothing is wrong with it" % ready, ready.ends_with("(%s)" % (g.size_shown["central"][3] as Label).text) and g.size_shown.keys().all(func(b: String) -> bool: return (g.size_shown[b][3] as Label).text.contains(" × ")))
	g._load_setup("Today's brain (100 × 204)")
	ok("today's brain is all defaults", g._text_in("cone-columns") == "" and g._text_in("pull-baseline") == "on" and g._text_in("eye-receptors") == "")
	var asked := []
	var changer := (load("res://game/changer.gd") as GDScript).new() as PanelContainer      # (without a window the game has none)
	root.add_child(changer)
	changer.change.connect(func(what: Dictionary) -> void: asked.append(what))
	changer.show_now({"name": "b0m1d0", "world": "random", "blocks": 0, "mice": 1, "dogs": 0, "layout": 0})
	ok("the world's panel: one mouse is the least, and without walls there are no blocks to count", changer.steps["mice"][0].disabled and not changer.another.visible)
	changer.steps["mice"][1].pressed.emit()
	changer.kinds["random"].pressed.emit()
	changer.kinds["none"].pressed.emit()
	ok("each press asks for one change, and what is so already for none %s" % [asked], asked == [{"mice": 2}, {"world": "random", "blocks": 6}])
	ok("a set-up that comes with the game can't be deleted", g.drop_setup.disabled)
	var again := panel(file)
	again._load_setup("mine")
	ok("a saved set-up is there the next time, whole", again._text_in("mice") == "4" and again._text_in("world") == "pillars" and again._text_in("sight-cols") == "400" and again._text_in("central-rows") == "")
	again._list_setups("mine")
	again._delete_setup()
	ok("deleting asks once more", again.setups.saved.has("mine"))
	again._delete_setup()
	again.setups.remember({"mice": "3", "no-such-setting": "1", "world": "no-such-world"})
	var third := panel(file)
	ok("... and then it is gone for good", not third.setups.saved.has("mine"))
	ok("what was last played is in the boxes; what no longer exists is passed over", third._text_in("mice") == "3" and third._text_in("world") == "none")
	var f := FileAccess.open(file, FileAccess.WRITE)
	f.store_string("not a set-up")
	f.close()
	var broken := panel(file)
	broken.setup_name.text = "x"
	broken._save_setup()
	ok("a file that can't be read is said to be so, and left alone", "can't be read" in broken.message.text and FileAccess.get_file_as_string(file) == "not a set-up")
	for x: Control in [g, again, third, broken]:
		x.free()
	DirAccess.remove_absolute(file)


func panel(file: String) -> Control:
	var g: Control = load("res://game/game.gd").new()
	g.cfg = Settings.parse(PackedStringArray(["--panel-file", file]))
	g._build_panel()
	return g
