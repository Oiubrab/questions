extends Control
## The game (viewer plan G2.7): start, stop, watch, and take the cat. Open the project and press F5, or
##   godot --path godot                                      the start panel
##   godot --path godot -- --start --speed 8                 straight into a run
##   godot --headless --path godot -- --run-for 10000        the same game as a test: exits 0 after a clean run, else 1
## All settings are in settings.gd. This script is only the shell; the running game is sim.gd, in its own thread.

const Settings := preload("res://game/settings.gd")
const Sim := preload("res://game/sim.gd")
const Hud := preload("res://game/hud.gd")
const Key := preload("res://game/key.gd")

const PANEL_WIDTH := 760.0      # of the start panel's text
const SPEEDS: Array[float] = [0.1, 0.25, 0.5, 1.0, 2.0, 4.0, 8.0, 16.0, 32.0, 64.0]

var cfg := {}
var sim: Sim = null
var second: Sim = null        # --compare: the other replay; it follows the first
var held_back := {}           # ... whose view waits here for it
var hud: Hud = null
var sizes_button: Button     # shows the brain's sizes in the start panel
var panel: PanelContainer
var marks: Control             # what the marks and keys mean (H)
var fields := {}              # start panel: setting -> its control
var message: Label
var again: Button               # after a run: watch it from the start
var headless := DisplayServer.get_name() == "headless"
var quitting := false
var held := -1
var shot_us := 0


func _ready() -> void:
	get_tree().auto_accept_quit = false
	cfg = Settings.parse(OS.get_cmdline_user_args())
	if cfg["error"] != "":
		printerr("game: " + cfg["error"])
		if headless:
			get_tree().quit(1)
			return
	if headless:
		# nothing to draw, so the main loop only looks now and then whether the run is over
		OS.low_processor_usage_mode = true
		OS.low_processor_usage_mode_sleep_usec = 20000
	else:
		hud = Hud.new()
		hud.focus = cfg["focus"]
		hud.brain_open = cfg["brain-view"]
		hud.set_anchors_preset(Control.PRESET_FULL_RECT)
		hud.command.connect(_command)
		add_child(hud)
		hud.timeline.go.connect(func(tick: int) -> void:
			if sim != null:
				sim.post("seek", tick))
		hud.field.zoom = cfg["zoom"]
		if cfg["follow"]:
			hud.field.toggle_follow()
		hud.brain.show_which = cfg["brain-show"]
		hud.brain.slow = cfg["brain-slow"]
		hud.brain.map = cfg["brain-map"]
		hud.brain.change_s = cfg["brain-change-s"]
		hud.brain.open_cell = cfg["brain-cell"]
		hud.brain.look.connect(func(part: int, cell: int) -> void:
			if sim != null:
				sim.post("look", [part, cell]))
		_build_panel()
		var middle := CenterContainer.new()
		middle.set_anchors_preset(Control.PRESET_FULL_RECT)
		middle.mouse_filter = Control.MOUSE_FILTER_IGNORE
		add_child(middle)
		marks = Key.new()
		marks.visible = cfg["key"]
		middle.add_child(marks)
	if cfg["shot"] != "":
		shot_us = Time.get_ticks_usec() + int(cfg["shot-after-s"] * 1e6)
	if (headless or cfg["start"]) and cfg["error"] == "":
		_start()


func _notification(what: int) -> void:
	if what == NOTIFICATION_WM_CLOSE_REQUEST:
		quitting = true
		if sim == null or sim.ended():
			_quit(0)
		else:
			sim.post("stop")


func _quit(code: int) -> void:
	_drop_second()
	if sim != null:
		sim.join()
	get_tree().quit(code)


func _forget_view() -> void:
	if hud != null:
		hud.v = {}


func _drop_second() -> void:
	if second != null:
		second.post("stop")
		second.join()
		second = null
	if hud != null:
		hud.other = {}


func _start() -> void:
	if sim != null:
		sim.join()
	held = -1
	_drop_second()
	held_back = {}
	_forget_view()
	sim = Sim.new(cfg)
	sim.stay = not headless
	if cfg["compare"] != "" and not headless:
		var c := cfg.duplicate()
		c["replay"] = cfg["compare"]
		second = Sim.new(c)
		second.stay = true
		second._paused = true       # it moves only to keep level with the first
		second.start()
	sim.start()
	_watch()
	if panel != null:
		panel.hide()


func _process(_delta: float) -> void:
	if shot_us > 0 and Time.get_ticks_usec() > shot_us:
		shot_us = 0
		get_viewport().get_texture().get_image().save_png(cfg["shot"])
		_notification(NOTIFICATION_WM_CLOSE_REQUEST)
	if sim == null:
		return
	var v := sim.view()
	if v.is_empty():
		return
	if hud != null:
		if second != null and v["status"] == "running":
			_show_level(v)
		else:
			hud.v = v
		hud.queue_redraw()
		_arrow_keys(v)
	if sim.ended():
		var failed: bool = v["status"] == "failed"
		if headless or quitting:
			if headless:
				print("%s: %s" % ["FAILED" if failed else "OK", v["why"]])
				print("ticks %d  catches %d  idle %.1f%%  reaction %.2f ticks  logs: %s" % [
					v["tick"], v["catches"], 100.0 * v["idle"], v["reaction"], v["outDir"]])
			_quit(1 if failed else 0)
			sim = null
		elif not panel.visible:
			message.text = ("The run failed: " if failed else "The run is over: ") + str(v["why"]) + ("\nSaved in " + str(v["outDir"]) if v["saved"] and not failed else "")
			again.visible = not failed and (v["saved"] or cfg["replay"] != "")
			message.modulate = Hud.BAD if failed else Hud.TEXT
			panel.show()


## Two replays, always shown at the same tick: the first is held back until the second has reached it.
func _show_level(v: Dictionary) -> void:
	var o := second.view()
	if o.is_empty():
		return
	if o["status"] == "failed":
		_drop_second()
		sim.post("stop")
		sim._why = "there is nothing to compare with: " + str(o["why"])
		return
	if not held_back.is_empty() and o["tick"] == mini(held_back["tick"], o["replay"]["end"]):
		hud.v = held_back
		hud.other = o
		held_back = {}
	if held_back.is_empty():
		held_back = v
		second.post("follow", v["tick"])


## Held arrow keys (or WASD) steer while a person has the cat: two keys together make a diagonal.
func _arrow_keys(v: Dictionary) -> void:
	var d := Vector2i.ZERO
	if v["person"] and get_window().has_focus() and not panel.visible:
		d.x = int(_down(KEY_RIGHT, KEY_D)) - int(_down(KEY_LEFT, KEY_A))
		d.y = int(_down(KEY_DOWN, KEY_S)) - int(_down(KEY_UP, KEY_W))
	var dir := -1 if d == Vector2i.ZERO else posmod(roundi(atan2(d.y, d.x) / (TAU / 8)), 8)
	if dir != held:
		held = dir
		sim.post("hold", dir)


func _down(a: Key, b: Key) -> bool:
	return Input.is_physical_key_pressed(a) or Input.is_physical_key_pressed(b)


func _unhandled_key_input(e: InputEvent) -> void:
	var k := e as InputEventKey
	if k.pressed and hud.timeline.visible and k.keycode in [KEY_LEFT, KEY_RIGHT]:
		hud.timeline.nudge(1 if k.keycode == KEY_RIGHT else -1, k.shift_pressed)      # held down, it goes on
		return
	if not k.pressed or k.echo:
		return
	match k.keycode:
		KEY_SPACE:
			_command("pause")
		KEY_PERIOD:
			_command("step")
		KEY_PLUS, KEY_EQUAL, KEY_KP_ADD:
			_command("faster")
		KEY_MINUS, KEY_KP_SUBTRACT:
			_command("slower")
		KEY_K:
			_command("take")
		KEY_1, KEY_2, KEY_3, KEY_4, KEY_5, KEY_6, KEY_7, KEY_8, KEY_9:
			_pace_key(k.keycode - KEY_1)
		KEY_KP_1, KEY_KP_2, KEY_KP_3, KEY_KP_4, KEY_KP_5, KEY_KP_6, KEY_KP_7, KEY_KP_8, KEY_KP_9:
			_pace_key(k.keycode - KEY_KP_1)
		KEY_B:
			_command("brain")
		KEY_M:
			hud.brain.toggle_slow()
		KEY_C:
			hud.field.toggle_follow()
		KEY_N, KEY_P:
			if hud.timeline.visible:
				hud.timeline.jump(hud.timeline.kind, 1 if k.keycode == KEY_N else -1)
		KEY_R:
			hud.brain.next_map()
		KEY_H:
			_command("key")
		KEY_F:
			_command("focus")
		KEY_ESCAPE:
			_command("stop")
		KEY_ENTER, KEY_KP_ENTER:
			if panel.visible:
				_from_panel()


## Keys 1 (slowest) to 9 (fastest): how fast the cat goes while a person steers it.
func _pace_key(i: int) -> void:
	if sim != null and not sim.ended() and cfg["takeover"] == "steering":
		sim.post("pace", lerpf(cfg["steer-slowest"], cfg["steer-fastest"], i / 8.0))


## The brain sends its inner state only while it is on screen.
func _watch() -> void:
	if hud != null and sim != null:
		sim.post("watch", hud.brain_open and not hud.focus)


## What the buttons and keys do.
func _command(what: String) -> void:
	if what == "key":
		marks.visible = not marks.visible
		return
	if what == "focus":
		hud.focus = not hud.focus
		hud.queue_redraw()
		_watch()
		return
	if what == "brain":
		hud.brain_open = not hud.brain_open or hud.focus
		hud.focus = false
		hud.queue_redraw()
		_watch()
		return
	if sim == null or sim.ended():
		return
	var v := sim.view()
	match what:
		"pause":
			sim.post("pause", not v["paused"])
		"step":
			sim.post("step")
		"faster", "slower":
			var i := 0
			while i < SPEEDS.size() - 1 and SPEEDS[i] < v["speed"]:
				i += 1
			sim.post("speed", SPEEDS[clampi(i + (1 if what == "faster" else -1), 0, SPEEDS.size() - 1)])
		"take":
			sim.post("take", not v["person"])
		"stop":
			sim.post("stop")


# ---------------------------------------------------------------- the start panel

func _build_panel() -> void:
	panel = PanelContainer.new()
	var style := StyleBoxFlat.new()
	style.bg_color = Hud.PANEL
	style.border_color = Hud.EDGE
	style.set_border_width_all(1)
	style.set_corner_radius_all(6)
	style.set_content_margin_all(28)
	panel.add_theme_stylebox_override("panel", style)
	var middle := CenterContainer.new()   # keeps the panel at its contents' size, in the middle
	middle.set_anchors_preset(Control.PRESET_FULL_RECT)
	middle.mouse_filter = Control.MOUSE_FILTER_IGNORE
	add_child(middle)
	middle.add_child(panel)
	var box := VBoxContainer.new()
	box.add_theme_constant_override("separation", 12)
	panel.add_child(box)
	var title := Label.new()
	title.text = "CAT  &  MOUSE"
	title.add_theme_font_size_override("font_size", 30)
	title.modulate = Hud.CAT
	box.add_child(title)
	message = Label.new()
	message.text = cfg["error"] if cfg["error"] != "" else "A cat learns to hunt. The world runs here; its brain is a q process that Start launches."
	message.modulate = Hud.BAD if cfg["error"] != "" else Hud.MUTED
	message.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	message.custom_minimum_size = Vector2(PANEL_WIDTH, 0)   # a wrapping label needs a width before it can know its height
	box.add_child(message)
	again = Button.new()
	again.text = "Watch it again  (with a timeline)"
	again.visible = false
	again.pressed.connect(_play_again)
	box.add_child(again)
	var grid := GridContainer.new()
	grid.columns = 2
	grid.add_theme_constant_override("h_separation", 18)
	grid.add_theme_constant_override("v_separation", 8)
	box.add_child(grid)
	_field(grid, "controller", "Who plays the cat")
	_field(grid, "takeover", "The brain while you have the cat")
	_field(grid, "world", "Walls")
	_field(grid, "blink", "Mouse hides: seconds in sight:hidden (empty: never)")
	_field(grid, "mice", "Mice")
	_field(grid, "evasive", "Mice run from the cat")
	_field(grid, "dogs", "Dogs, which hunt the cat and bite")
	_field(grid, "conditions", "Conditions that change (b6m3d1:100 = 6 blocks, 3 mice, 1 dog, 100 s)")
	_field(grid, "seed", "Seed (-1: a new one)")
	_field(grid, "speed", "Speed (1 = %d moves a second)" % int(cfg["tick-rate"]))
	_field(grid, "record-brain", "Keep the brain's steps, to replay them")
	_field(grid, "replay", "Play a finished run again (its folder)")
	_field(grid, "compare", "... beside this one (its folder)")
	_field(grid, "weights", "Start from weights file (empty: untrained)")
	_field(grid, "brain-flags", "Extra brain flags")
	# every brain's size, in place of the rest while it is asked for
	var sizes := GridContainer.new()
	sizes.columns = 4
	sizes.add_theme_constant_override("h_separation", 18)
	sizes.add_theme_constant_override("v_separation", 8)
	sizes.visible = false
	var more := Button.new()
	more.text = "The brain's sizes"
	more.tooltip_text = "Rows and columns of each brain. A size too small for what enters and leaves is refused."
	more.pressed.connect(func() -> void:
		sizes.visible = not sizes.visible
		grid.visible = not sizes.visible
		more.text = "The world and the game" if sizes.visible else "The brain's sizes")
	box.add_child(sizes)
	box.add_child(more)
	_field(sizes, "central-rows", "Central brain: rows (0: 5)")
	_field(sizes, "central-cols", "columns (0: as needed)")
	_field(sizes, "eye-receptors", "Eyes: directions told apart")
	_field(sizes, "eye-outputs", "ways out of each (0: 16)")
	_field(sizes, "direction-rows", "Direction brain: rows (0: 3)")
	_field(sizes, "direction-outputs", "ways out of it (0: as many as in)")
	_field(sizes, "speed-rows", "Speed brain: rows (0: 3)")
	_field(sizes, "speed-cols", "columns (0: as needed)")
	_field(sizes, "touch-rows", "Touch brain: rows (0: 3)")
	_field(sizes, "touch-cols", "columns (0: 12)")
	_field(sizes, "reward-rows", "Reward brain: rows (0: 3)")
	_field(sizes, "reward-cols", "columns: its levels (0: 5)")
	_field(sizes, "sight-rows", "Sight brains: rows (0: 3)")
	var note := Label.new()
	note.text = "0 is the brain's own default. The central brain gets a column for every way out of the eyes and of touch: 16 make it 44 wide, 48 make it 108. From about 2,000 cells it thinks on the graphics card."
	note.modulate = Hud.MUTED
	note.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	note.custom_minimum_size = Vector2(PANEL_WIDTH, 0)
	note.visible = false
	sizes.visibility_changed.connect(func() -> void: note.visible = sizes.visible)
	box.add_child(note)
	box.move_child(note, sizes.get_index())
	sizes_button = more
	var go := Button.new()
	go.text = "Start  (Enter)"
	go.add_theme_font_size_override("font_size", 20)
	go.pressed.connect(_from_panel)
	box.add_child(go)
	var keys := Label.new()
	keys.text = "K take the cat, arrow keys steer · Space pause · . one tick · + − speed · B show the brain · C follow the cat (wheel: zoom, drag: look around) · F game only · H what everything means · Esc stop"
	keys.modulate = Hud.MUTED
	keys.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	keys.custom_minimum_size = Vector2(PANEL_WIDTH, 0)
	box.add_child(keys)


func _field(grid: GridContainer, key: String, label: String) -> void:
	var l := Label.new()
	l.text = label
	grid.add_child(l)
	var c: Control
	if Settings.CHOICES.has(key):
		var o := OptionButton.new()
		for x: String in Settings.CHOICES[key]:
			o.add_item(x)
		o.select(Settings.CHOICES[key].find(cfg[key]))
		c = o
	elif typeof(cfg[key]) == TYPE_BOOL:
		var o := OptionButton.new()
		o.add_item("no")
		o.add_item("yes")
		o.select(int(cfg[key]))
		c = o
	else:
		var t := LineEdit.new()
		t.text = str(cfg[key])
		t.text_submitted.connect(func(_s: String) -> void: _from_panel())
		c = t
	c.size_flags_horizontal = Control.SIZE_EXPAND_FILL
	grid.add_child(c)
	fields[key] = c


## The run that has just ended, as a replay. The panel keeps its own settings for the next one.
func _play_again() -> void:
	var own := cfg
	if own["replay"] == "":
		cfg = own.duplicate()
		cfg["replay"] = sim.out_dir
		cfg["out-dir"] = ""
	_start()
	cfg = own


func _from_panel() -> void:
	if not panel.visible:
		return
	# the panel's fields are read as the command line would be
	var args := PackedStringArray()
	for key: String in cfg:
		if key != "error" and not fields.has(key):
			args.append_array(["--" + key, str(cfg[key])])
	for key: String in fields:
		var c: Control = fields[key]
		args.append_array(["--" + key, str((c as OptionButton).selected == 1) if typeof(cfg[key]) == TYPE_BOOL else (c as OptionButton).get_item_text((c as OptionButton).selected) if c is OptionButton else (c as LineEdit).text.strip_edges()])
	var parsed := Settings.parse(args)
	if parsed["error"] != "":
		message.text = parsed["error"]
		message.modulate = Hud.BAD
		return
	cfg = parsed
	var f := get_viewport().gui_get_focus_owner()
	if f != null:
		f.release_focus()
	_start()
