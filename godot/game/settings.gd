extends RefCounted
## Every setting of the game, with its default. Give any of them after `--` on the command line
## (godot --path godot -- --seed 7 --speed 4); the start panel shows the ones a player changes.

const World := preload("res://game/world.gd")
const Policies := preload("res://game/policies.gd")

const DEFAULTS := {
	# --- the world ---
	"seed": -1,              # the world's and the brain's random seed; -1 picks one
	"field-size": 100.0,     # side of the square field; both animals wrap around its edges
	"mouse-moves": "organic", # organic (runs, turns and bolts: mouse_gait.gd) | jumps (the old q world's random steps)
	# organic: the constants of the user's first version, whose arena was about 10 pixels to one of our units
	"mouse-fps": 60.0,       # its frames a second: what "a frame" means below
	"mouse-turn-deg": 11.25, # the sharpest turn, in degrees a frame at the top of its bell curve
	"mouse-turn-frames": 300, # a turn lasts 1 to this many frames
	"mouse-sway-deg": 0.05,  # the slow sway, in degrees a frame ...
	"mouse-sway-frames": 1000, # ... and the frames it takes to sway there and back
	"mouse-nerve": 200.0,    # speed in units a second = this / distance to the cat ...
	"mouse-max-speed": 40.0, # ... up to this
	# jumps:
	"mouse-step": 2.0,       # units the mouse steps ...
	"mouse-every-s": 1.0,    # ... every this many seconds, in a random direction
	"cat-speed": 50.0,       # units a second the cat runs, for one unit of brain output a move
	"even-steps": true,      # a diagonal move is as long as a straight one; false: 5 across and 5 down, as in the old q world
	# bodies: circles of this radius, seen and felt (vision plan E.1). They meet in a catch or a bite, and none goes into a wall.
	# Until 2026-12-26 every animal was a point: --cat-size 0 --mouse-size 0 --dog-size 0 --catch-radius 2
	"cat-size": 1.0,
	"mouse-size": 1.0,
	"dog-size": 3.0,
	"catch-radius": 0.0,     # bodies this far apart still meet
	"spawn-min": 30.0,       # a new mouse appears this far from the cat ...
	"spawn-max": 45.0,       # ... to this far
	"satiety-tau-s": 20.0,   # seconds for the food in the stomach to leak to 1/e
	# eyes (vision plan). They report whatever is in front of each receptor, by its colour and how wide it looks (eyes.gd)
	"eyes": 2,               # two eyes or one. They see everything in view alike: nothing names a mouse or a dog for the brain, or picks one out
	"sight": 0.0,            # how far they see, whatever is there (0: as far as the field goes, half its side each way)
	"eye-receptors": 16,     # directions an eye tells apart, all round: a multiple of 8
	"eye-apart": 8.0,        # units between the two, either side of the way the cat last moved; near a wall they are closer
	"eye-narrow-deg": 15.0,  # what looks at most this wide goes to the cells for narrow things
	"mouse-colour": "1,0.2,0.2",  # how strongly a mouse sends back red, green and blue, from 0 to 1 ...
	"dog-colour": "0.2,1,0.2",
	"wall-colour": "0.2,0.2,1",
	"colour-vary": 0.3,      # ... and how far each animal and each block of wall may be from its kind's colour. All alike: camouflage
	"vision-slices": 8,      # directions told apart by the scripted cats and in the logs
	# --- harder worlds ---
	"world": "none",         # walls: none | pillars | wall | rooms | random (walls.gd). They block the way and the view
	"see-through": false,    # walls block the way but not the view
	"blocks": 6,             # random: this many blocks ...
	"block-min": 6.0,        # ... with sides from this long ...
	"block-max": 20.0,       # ... to this long
	"layout-every-s": 0.0,   # random: seconds between new layouts (0: never)
	"spawn-clear": 2.0,      # animals appear at least this far from a wall
	"whisker": 3.0,          # how far the whiskers reach
	"whiskers": 8,           # how many there are, evenly all round: a multiple of 8
	"gap-walls": true,       # for tests: the distance to the nearest thing that can hurt, which --feeling told reads, counts walls
	"blink": "",             # "V:B": the mouse shows itself for V seconds, then hides for B, over and over
	"mice": 1,               # the cat attends to the nearest it can see
	"evasive": false,        # mice run from the cat when it is ...
	"evade-radius": 15.0,    # ... this close ...
	"evade-speed": 20.0,     # ... at this speed if they jump (an organic mouse has its own)
	"dogs": 0,               # dogs, which bite; the cat attends to the nearest it can see. Organic ones (--mouse-moves) hunt the cat:
	"distractor": false,     # ... the same as --dogs 1
	"dog-speed": 5.0,        # ... it wanders at this many units a second ...
	"dog-sees": 30.0,        # ... until it sees the cat this close (0: it never hunts, and is elsewhere after a bite) ...
	"dog-chase-speed": 30.0, # ... then runs at it this fast ...
	"dog-rest-s": 3.0,       # ... and after a bite sits still for this many seconds
	"bites-to-die": 30,      # the cat dies of this many bites, and its life, the run, is over (0: it never dies; so in runs of cat_mouse.q unless they ask, since tests compare lives of one length)
	"relearn": "",           # re-learning test: worlds and seconds in turn, "A:1000,L180:500" (world.gd RELEARN)
	"conditions": "",        # walls, mice and dogs that change during a run, and seconds, in turn: "b0m1d0:1000,b6m3d1:500" is no walls
	                         # and 1 mouse, then 6 blocks, 3 mice and a dog; w1 after it: another layout; "roomsm1d0", pillars or wall: the walls of
	                         # that world (world.gd read_condition). While the game runs, E changes them by hand
	# --- time ---
	# Everything above is in seconds, so the tick rate alone sets how finely the world and the cat's moves are cut.
	# The old q world: --tick-rate 10 --even-steps false --mouse-moves jumps
	"tick-rate": 50.0,       # world ticks a second at speed 1; the brain makes one move a tick
	"brain-rate": 10.0,      # moves a second the brain's constants were found with ...
	"time-stretch": 0,       # ... its windows of moves grow by this factor; 0: tick-rate / brain-rate, rounded (plan §10.3)
	"speed": 1.0,            # multiplies the tick rate; 0 = as fast as possible (only when nothing runs in real time)
	"lockstep": false,       # the world waits for each move (the baseline: no latency); normally it never waits
	# --- who moves the cat ---
	"controller": "brain",   # brain | keys (no brain at all) | a script: random greedy reactive persist planner (policies.gd)
	"policy-hold-s": 0.1,    # seconds a script keeps a random choice
	"policy-pace": 1.0,      # how fast a script goes: 1 is cat-speed
	"policy-paces": "",      # ... or by the situation, "far:near:blind:wall": the mouse in sight further than policy-near, nearer, none in sight, a wall at its whiskers
	"policy-near": 15.0,
	"plan-look": 5.0,        # planner: how far ahead it tries each direction
	"plan-cell": 2.0,        # planner: the size of its map's cells ...
	"plan-clear": 1.0,       # ... which must be this clear of walls
	"replay": "",            # play a finished run again from its folder, move for move (its settings, no brain). Writes nothing, unless --out-dir says where
	"compare": "",           # with --replay: a second finished run beside it, tick for tick
	"record-brain": false,   # keep the brain's every step in brain_frames.jsonl, so that a replay shows it thinking (about 4 KB a move)
	"record-span": "",       # ... only from second A to second B of the world, as A:B
	"record-every": 1,       # ... and only every so many moves
	"takeover": "steering",  # the brain while a person has the cat: steering (the key sends its energy to that move, and it learns), watching (senses and thinks) or paused
	"teacher": "none",       # a script that takes the cat and presses the keys as a person would, for tests that need the same lesson many times
	"teach-from-s": 0.0,     # ... from this second of the world on
	"teach-for-s": 200.0,    # ... for this long; then it lets go
	"teach-dog": 15.0,       # the teacher "instincts" takes the cat away from a dog in sight nearer than this ...
	"teach-wall": 10.0,      # ... and never a way on which a wall is nearer than this
	"steer-slowest": 0.25,   # the pace of key 1 while steering ...
	"steer-fastest": 2.0,    # ... and of key 9; the keys between are evenly spaced. Until one is pressed the pace is 1
	# --- the brain process ---
	"launch-brain": true,    # start the q brain; false connects to one already running on --port
	"brain-command": "q",    # looked up in PATH, then in ~/.kx/bin
	# every brain's size, in cells; 0: the brain's own default (cat_mouse.q). A size too small for what enters and leaves is refused by the brain
	"central-rows": 0,
	"central-cols": 0,
	"central-outputs": 0,    # its ways out, into the direction and the speed brain: a multiple of 8
	"sight-rows": 0,
	"sight-cols": 0,         # at least 6 x cone-columns for each of eye-receptors, and 4
	"cone-columns": 0,       # columns each colour of each receptor has to itself in its sight brain: more of them keep colours apart
	"eye-outputs": 0,        # ways out of each sight brain into the central brain: 8 or a multiple, at most 6 for each of eye-receptors
	"touch-rows": 0,
	"touch-cols": 0,
	"touch-outputs": 0,      # its ways out into the central brain: a multiple of 8
	"speed-rows": 0,
	"speed-cols": 0,
	"speed-outputs": 0,      # its ways out, slow to fast over and over: at least 8, at most its columns
	"direction-rows": 0,
	"direction-cols": 0,
	"direction-outputs": 0,  # its ways out: a multiple of 8
	"pace-cells": 0,         # of each direction's output cells of the central brain, those that enter the speed brain
	"reward-rows": 0,
	"reward-cols": 0,
	"reward-inputs": 0,      # the levels between starving and full: at least 3
	"reward-outputs": 0,     # its ways out into the central brain, a row each: at least 2
	"pull-baseline": "on",   # judge what pulled the cat against an average pull, which matters with several mice (off: each by itself, as before 2026-12-28)
	"feeling": "learned",    # a second meta-brain feels pain and pleasure: it learns what is dangerous, shies away from it and teaches the big brain (off: a bite has a rule of its own)
	"danger-rows": 0,        # ... its front part, which says how dangerous each way is
	"mood-rows": 0,          # ... and its lower part, which decides what the big brain learns from a feeling
	"turn-rows": 0,          # ... and the one that says which way to turn from it
	"mood-cols": 0,          # ... at least 4; as many ways out enter the central brain, a row each
	"brain-flags": "",       # extra flags for cat_mouse.q, in one string: "--central-rows 6 --timing-log"
	"weights": "",           # a weights file to start from (cat_mouse.q --load-weights)
	"port": 0,               # 0 picks a free one
	"brain-start-s": 30.0,   # give up if the brain hasn't answered by then
	"brain-stop-s": 30.0,    # how long it may take to save its files at the end
	# --- running ---
	"panel-file": "user://panel.json",   # where the start panel keeps what was last played and the saved set-ups ("": nowhere)
	"start": false,          # start at once instead of showing the start panel (a headless game always does)
	"run-for": 0,            # stop after this many ticks (0: no limit)
	"run-for-s": 0.0,        # stop after this many seconds (0: no limit)
	"out-dir": "",           # where logs and weights go, from the repo root; default results/godot/seed<seed>
	"logs": true,            # at a clean end, write the logs the analysis programs read (q/programs/godot/logs.q)
	"loop-sleep-us": 250,    # the simulation thread's rest between looks at the clock and the brain
	# --- the screen ---
	"focus": false,          # start with only the game on screen (key F)
	"follow": false,         # start with the camera following the cat (key C)
	"key": false,            # start with the key to every mark and button on screen (key H)
	"zoom": 1.0,             # how far the camera is zoomed in at the start (the mouse wheel)
	"brain-view": false,     # start with the brain beside the game (key B)
	"brain-show": "all",     # which brain it shows first: all | left | right | touch | central | speed | reward
	"brain-map": "activity", # what its cells show first: activity | learned | changed (key R)
	"brain-routes-s": 1.0,   # how often the brain sends what it has learned while it is watched, in seconds of the world
	"brain-change-s": 30.0,  # the span over which "changed" compares
	"brain-cell": "",        # a cell whose synapses it opens: brain:row:column, from 1, like sight:1:5
	"brain-slow": false,     # start it in slow motion (key M)
	"shot": "",              # save the screen to this PNG after --shot-after-s seconds, then stop
	"shot-after-s": 5.0,
}
const CHOICES := {
	"mouse-moves": ["organic", "jumps"],
	"world": ["none", "pillars", "wall", "rooms", "random"],
	"controller": ["brain", "keys", "random", "greedy", "reactive", "persist", "planner"],
	"takeover": ["steering", "watching", "paused"],
	"pull-baseline": ["on", "off"],
	"feeling": ["learned", "off"],
	"teacher": ["none", "random", "greedy", "reactive", "persist", "planner", "instincts"],
	"brain-map": ["activity", "learned", "changed"],
	"brain-show": ["all", "left", "right", "eye", "sight", "touch", "central", "direction", "speed", "reward"],
}


## Command-line settings over the defaults. A mistake is returned in "error" (a misspelt setting must not be ignored).
static func parse(args: PackedStringArray) -> Dictionary:
	var out := DEFAULTS.duplicate()
	out["error"] = ""
	var i := 0
	while i < args.size():
		var key := args[i].trim_prefix("--")
		if not args[i].begins_with("--") or not DEFAULTS.has(key):
			out["error"] = "unknown setting " + args[i]
			return out
		if typeof(DEFAULTS[key]) == TYPE_BOOL and (i + 1 >= args.size() or args[i + 1].begins_with("--")):
			out[key] = true
			i += 1
			continue
		if i + 1 >= args.size():
			out["error"] = "setting %s needs a value" % args[i]
			return out
		var text := args[i + 1]
		var ok := true
		match typeof(DEFAULTS[key]):
			TYPE_BOOL:
				ok = text in ["true", "false"]
				out[key] = text == "true"
			TYPE_INT:
				ok = text.is_valid_int()
				out[key] = text.to_int()
			TYPE_FLOAT:
				ok = text.is_valid_float()
				out[key] = text.to_float()
			_:
				out[key] = text
		if not ok:
			out["error"] = "setting %s: %s is not a valid value" % [args[i], text]
			return out
		i += 2
	out["error"] = check(out)
	return out


## "r,g,b" -> [r, g, b]; empty if it can't be read.
static func parse_colour(text: String) -> Array:
	var p := Array(text.split(","))
	return p.map(func(x: String) -> float: return x.to_float()) if p.size() == 3 and p.all(func(x: String) -> bool: return x.is_valid_float() and x.to_float() >= 0.0 and x.to_float() <= 1.0) else []


## "A:B", seconds -> [A, B]; empty for none, or if it can't be read.
static func parse_span(text: String) -> Array:
	var p := text.split(":")
	return [p[0].to_float(), p[1].to_float()] if p.size() == 2 and p[0].is_valid_float() and p[1].is_valid_float() and p[0].to_float() >= 0.0 and p[1].to_float() > p[0].to_float() else []


## the sizes the game hands on to the brain, where they aren't 0
const BRAIN_SIZES := ["central-rows", "central-cols", "sight-rows", "sight-cols", "cone-columns", "eye-outputs", "touch-rows", "touch-cols", "touch-outputs", "speed-rows", "speed-cols", "speed-outputs", "central-outputs", "direction-rows", "direction-cols", "direction-outputs", "pace-cells", "reward-rows", "reward-cols", "reward-inputs", "reward-outputs"]
const FEELING_SIZES := ["danger-rows", "turn-rows", "mood-rows", "mood-cols"]      # ... and those of the feeling's brains, where it has any

const CENTRAL_ROWS := 100    # of the central brain, unless given (config.q DEFAULT_CENTRAL_ROWS)
const CONE_COLUMNS := 4      # columns for each cone in a sight brain, unless given (config.q DEFAULT_CONE_COLS)
const CARD_FROM := 2000      # cells from which the brain thinks on the graphics card (cat_mouse.q --card-from)


## How large every brain becomes: its rows, columns, ways in and ways out, the least it can have, and what is wrong with it ("": nothing). The rules are
## the brain's (config.q, params.q); this says the same before one is started, for the start panel. run_sim_tests.gd compares the two.
static func brain_sizes(c: Dictionary) -> Dictionary:
	var of := func(key: String, otherwise: int) -> int: return c[key] if c[key] != 0 else otherwise
	var eyes_see: int = c["eye-receptors"] * 6                            # the cones of an eye
	var cone: int = of.call("cone-columns", CONE_COLUMNS)
	var eye_outs: int = of.call("eye-outputs", eyes_see if cone > 1 else c["eye-receptors"])
	var touch_outs: int = of.call("touch-outputs", 8)
	var levels: int = of.call("reward-inputs", of.call("reward-cols", 5))
	var says: int = of.call("reward-outputs", of.call("reward-cols", 5))
	var into: int = c["eyes"] * eye_outs + touch_outs                     # what enters the central brain, and what leaves it
	var out: int = of.call("central-outputs", into)
	var pace: int = of.call("pace-cells", 1)
	var ways := out - 8 * pace
	var outs: int = of.call("direction-outputs", ways)
	var ins := {"sight": eyes_see, "touch": c["whiskers"], "reward": levels, "central": into, "direction": ways, "speed": 8 * pace + c["whiskers"] + levels}
	var need := {"sight": eyes_see * cone + 4, "touch": maxi(c["whiskers"], touch_outs) + 4, "reward": maxi(levels, says), "central": maxi(into, out) + 4, "direction": maxi(ways, outs) + 4, "speed": ins["speed"] + 4}
	var all := {}
	for name: String in need:
		var least := maxi(2, says) if name == "central" else 2
		var rows: int = of.call(name + "-rows", maxi(least, CENTRAL_ROWS) if name == "central" else 3)
		var cols: int = of.call(name + "-cols", need[name])
		var leave: int = {"sight": eye_outs, "touch": touch_outs, "reward": says, "central": out, "direction": outs, "speed": of.call("speed-outputs", cols)}[name]
		var wrong := ""
		if name == "reward":
			wrong = "at least 3 in" if levels < 3 else "at least 2 out" if says < 2 else ""
		elif name == "speed":
			wrong = "at least 8 out" if leave < 8 else "at most %d out" % cols if leave > cols else ""
		elif ins[name] < 8:
			wrong = "at least 8 in"
		elif ins[name] % 8 != 0:
			wrong = "in: a multiple of 8"
		elif leave < 8 or leave % 8 != 0:
			wrong = "out: a multiple of 8"
		elif name == "sight" and (eyes_see % eye_outs != 0 or (eye_outs > c["eye-receptors"] and eye_outs % int(c["eye-receptors"]) != 0)):
			wrong = "out: %d, or up to 6 times that" % c["eye-receptors"]
		elif name == "sight" and eyes_see * cone < 2 * eye_outs:
			wrong = "too few columns a colour"      # an output needs a column beside it that lets go (--let-go)
		if wrong == "":
			wrong = "at least %d rows" % least if rows < least else "at least %d columns" % need[name] if cols < need[name] else ""
		all[name] = {"rows": rows, "cols": cols, "ins": ins[name], "outs": leave, "min_rows": least, "min_cols": need[name], "wrong": wrong}
	return all


static func check(c: Dictionary) -> String:
	for key: String in CHOICES:
		if not c[key] in CHOICES[key]:
			return "--%s must be one of: %s" % [key, ", ".join(CHOICES[key])]
	for key: String in ["field-size", "mouse-every-s", "mouse-fps", "brain-rate", "mouse-turn-frames", "mouse-sway-frames", "cat-speed", "satiety-tau-s", "vision-slices", "tick-rate", "mice", "blocks", "block-min", "whisker", "policy-hold-s", "policy-pace", "teach-dog", "teach-wall", "plan-look", "plan-cell", "brain-routes-s", "brain-change-s", "record-every"]:
		if c[key] <= 0:
			return "--%s must be above 0" % key
	for key: String in ["speed", "run-for", "run-for-s", "teach-from-s", "teach-for-s", "time-stretch", "mouse-step", "mouse-nerve", "mouse-max-speed", "catch-radius", "cat-size", "mouse-size", "dog-size", "eye-apart", "eye-narrow-deg", "sight", "colour-vary", "port", "loop-sleep-us", "layout-every-s", "dogs", "spawn-clear", "evade-radius", "evade-speed", "dog-speed", "dog-sees", "dog-chase-speed", "dog-rest-s", "bites-to-die", "plan-clear"]:
		if c[key] < 0:
			return "--%s must not be negative" % key
	if not c["eyes"] in [1, 2]:
		return "--eyes must be 1 or 2 (0, where the world named a mouse and a dog for the brain, was removed on 2026-12-26)"
	for key: String in BRAIN_SIZES + FEELING_SIZES:
		if c[key] < 0:
			return "--%s must not be negative (0: the brain's default)" % key
	if c["eye-receptors"] < 8 or c["eye-receptors"] % 8 != 0:
		return "--eye-receptors must be a multiple of 8"
	if c["whiskers"] < 8 or c["whiskers"] % 8 != 0:
		return "--whiskers must be a multiple of 8"
	for key: String in ["mouse-colour", "dog-colour", "wall-colour"]:
		if parse_colour(c[key]).is_empty():
			return "--%s must be red,green,blue, each from 0 to 1" % key
	if c["seed"] == 0:
		return "--seed can't be 0 (the brain's random generator has no such seed); -1 picks one"
	if c["spawn-min"] > c["spawn-max"] or c["spawn-max"] > c["field-size"] / 2.0:
		return "--spawn-min to --spawn-max must be a range within half the field"
	if c["block-min"] > c["block-max"] or c["block-max"] >= c["field-size"]:
		return "--block-min to --block-max must be a range within the field"
	if c["policy-paces"] != "" and Policies.parse_paces(c["policy-paces"]).is_empty():
		return "--policy-paces must be four paces above 0: far:near:blind:wall"
	if c["blink"] != "" and World.parse_blink(c["blink"]).is_empty():
		return "--blink must be V:B, seconds in sight and seconds hidden"
	if c["relearn"] != "" and World.parse_schedule(c["relearn"]).is_empty():
		return "--relearn must be worlds and seconds, like A:1000,L180:500 (worlds: %s)" % ", ".join(World.RELEARN.keys())
	if c["layout-every-s"] > 0.0 and c["world"] != "random":
		return "--layout-every-s needs --world random"
	if c["conditions"] != "":
		if World.parse_conditions(c["conditions"]).is_empty():
			return "--conditions must be conditions and seconds, like b0m1d0:1000,b6m3d1:500 (b blocks, m mice, d dogs, w which layout)"
		if c["world"] != "none" or c["relearn"] != "" or c["mice"] != 1 or c["dogs"] != 0 or c["distractor"]:
			return "--conditions says itself how many walls, mice and dogs there are: leave out --world, --mice, --dogs, --distractor and --relearn"
	if c["compare"] != "" and c["replay"] == "":
		return "--compare needs --replay, the run to compare with"
	if c["record-span"] != "" and parse_span(c["record-span"]).is_empty():
		return "--record-span must be A:B, the seconds to record from and to"
	if c["zoom"] < 1.0:
		return "--zoom must be at least 1 (the whole field)"
	if c["speed"] == 0.0 and c["controller"] == "brain" and not c["lockstep"] and c["replay"] == "":
		return "--speed 0 (as fast as possible) needs --lockstep when a brain plays: a real-time world has a rate"
	if c["teacher"] != "none" and c["replay"] == "" and c["controller"] != "brain":
		return "--teacher needs a brain to teach: --controller brain"
	if not c["launch-brain"] and c["port"] == 0:
		return "--launch-brain false needs the --port of the running brain"
	return ""
