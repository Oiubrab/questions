extends SceneTree
## What could choosing a pace be worth (cat-speed plan S.1)? Scripted cats in the game's own world, without brain, clock or logs.
## Usage: godot --headless --path godot -s "$PWD/scripts/probes/pace.gd" -- OUT.csv SCRIPT BARS "LEVEL ..." "SEED ..." "PACES ..."
##   PACES: a pace, or far:near:blind:wall (policies.gd). One line a life: catches, bites, moves into walls, and the sum of
##   pace squared, from which the food burned at any price follows: a scripted cat never looks at its stomach.
const World := preload("res://game/world.gd")
const Policies := preload("res://game/policies.gd")
const Settings := preload("res://game/settings.gd")

func _init() -> void:
	var a := OS.get_cmdline_user_args()
	var out := FileAccess.open(a[0], FileAccess.WRITE)
	var bars := a[2].to_int()
	for level in a[3].split(" "):
		for seed_ in a[4].split(" "):
			for paces in a[5].split(" "):
				var cfg := Settings.parse(PackedStringArray(["--controller", a[1], "--seed", seed_, "--tick-rate", "10", "--conditions", "%s:%d" % [level, bars],
					"--policy-paces" if paces.contains(":") else "--policy-pace", paces]))
				if cfg["error"] != "":
					printerr(cfg["error"])
					quit(1)
					return
				var w := World.new(cfg)
				var cat := Policies.new(cfg)
				var hits := 0
				var squares := 0.0
				for t in bars:
					w.advance()
					var p := cat.pace(w)
					var r := w.apply(cat.choose(w), p, false)
					hits += int(r["blocked"])
					squares += p * p
				out.store_line("%s,%s,%s,%s,%d,%d,%d,%d,%.3f" % [a[1], level, seed_, paces, bars, w.catches, w.bites, hits, squares])
	quit(0)
