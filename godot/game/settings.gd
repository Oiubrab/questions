extends RefCounted
## Every setting of the game, with its default. Give any of them after `--` on the command line
## (godot --path godot -- --seed 7 --speed 4); the start panel shows the ones a player changes.

const DEFAULTS := {
	# --- the world ---
	"seed": -1,              # the world's and the brain's random seed; -1 picks one
	"field-size": 100.0,     # side of the square field; both animals wrap around its edges
	"mouse-moves": "organic", # organic (runs, turns and bolts: mouse_gait.gd) | jumps (the old q world's random steps)
	# organic: the constants of the user's first version, whose arena was about 10 pixels to one of our units
	"mouse-frames": 6,       # frames of movement per tick (it ran 60 a second; a tick is 1/10 s)
	"mouse-turn-deg": 11.25, # the sharpest turn, in degrees a frame at the top of its bell curve
	"mouse-turn-frames": 300, # a turn lasts 1 to this many frames
	"mouse-sway-deg": 0.05,  # the slow sway, in degrees a frame ...
	"mouse-sway-frames": 1000, # ... and the frames it takes to sway there and back
	"mouse-nerve": 20.0,     # speed in units a tick = this / distance to the cat ...
	"mouse-max-speed": 4.0,  # ... up to this
	# jumps:
	"mouse-step": 2.0,       # units the mouse steps ...
	"mouse-every": 10,       # ... every this many ticks, in a random direction
	"move-scale": 5.0,       # units the cat moves per output count
	"catch-radius": 2.0,     # a move passing this close to the mouse catches it
	"spawn-min": 30.0,       # a new mouse appears this far from the cat ...
	"spawn-max": 45.0,       # ... to this far
	"satiety-tau": 200.0,    # ticks for the food in the stomach to leak to 1/e
	"vision-slices": 8,      # directions the eyes tell apart
	# --- time ---
	"tick-rate": 10.0,       # world ticks a second at speed 1 (one tick is one bar of the old q world)
	"speed": 1.0,            # multiplies the tick rate; 0 = as fast as possible (only when nothing runs in real time)
	"lockstep": false,       # the world waits for each move (the baseline: no latency); normally it never waits
	# --- who moves the cat ---
	"controller": "brain",   # brain | keys (no brain at all) | greedy (straight at the mouse) | random
	"takeover": "watching",  # the brain while a person has the cat: watching (senses and thinks) or paused
	# --- the brain process ---
	"launch-brain": true,    # start the q brain; false connects to one already running on --port
	"brain-command": "q",    # looked up in PATH, then in ~/.kx/bin
	"brain-flags": "",       # extra flags for cat_mouse.q, in one string: "--central-rows 6 --timing-log"
	"weights": "",           # a weights file to start from (cat_mouse.q --load-weights)
	"port": 0,               # 0 picks a free one
	"brain-start-s": 30.0,   # give up if the brain hasn't answered by then
	"brain-stop-s": 30.0,    # how long it may take to save its files at the end
	# --- running ---
	"start": false,          # start at once instead of showing the start panel (a headless game always does)
	"run-for": 0,            # stop after this many ticks (0: no limit)
	"run-for-s": 0.0,        # stop after this many seconds (0: no limit)
	"out-dir": "",           # where logs and weights go, from the repo root; default results/godot/seed<seed>
	"loop-sleep-us": 250,    # the simulation thread's rest between looks at the clock and the brain
	# --- the screen ---
	"focus": false,          # start with only the game on screen (key F)
	"shot": "",              # save the screen to this PNG after --shot-after-s seconds, then stop
	"shot-after-s": 5.0,
}
const CHOICES := {
	"mouse-moves": ["organic", "jumps"],
	"controller": ["brain", "keys", "greedy", "random"],
	"takeover": ["watching", "paused"],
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


static func check(c: Dictionary) -> String:
	for key: String in CHOICES:
		if not c[key] in CHOICES[key]:
			return "--%s must be one of: %s" % [key, ", ".join(CHOICES[key])]
	for key: String in ["field-size", "mouse-every", "mouse-frames", "mouse-turn-frames", "mouse-sway-frames", "move-scale", "satiety-tau", "vision-slices", "tick-rate"]:
		if c[key] <= 0:
			return "--%s must be above 0" % key
	for key: String in ["speed", "run-for", "run-for-s", "mouse-step", "mouse-nerve", "mouse-max-speed", "catch-radius", "port", "loop-sleep-us"]:
		if c[key] < 0:
			return "--%s must not be negative" % key
	if c["spawn-min"] > c["spawn-max"] or c["spawn-max"] > c["field-size"] / 2.0:
		return "--spawn-min to --spawn-max must be a range within half the field"
	if c["speed"] == 0.0 and c["controller"] == "brain" and not c["lockstep"]:
		return "--speed 0 (as fast as possible) needs --lockstep when a brain plays: a real-time world has a rate"
	if not c["launch-brain"] and c["port"] == 0:
		return "--launch-brain false needs the --port of the running brain"
	return ""
