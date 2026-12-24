extends Control
## The game (viewer plan G2.7): start, stop, watch, and take the cat. Open the project and press F5, or
##   godot --path godot                                      the start panel
##   godot --path godot -- --start --speed 8                 straight into a run
##   godot --headless --path godot -- --run-for 2000         the same game as a test: exits 0 after a clean run, else 1
## All settings are in settings.gd. This script is only the shell; the running game is sim.gd, in its own thread.

const Settings := preload("res://game/settings.gd")
const Sim := preload("res://game/sim.gd")
const Hud := preload("res://game/hud.gd")

const PANEL_WIDTH := 760.0      # of the start panel's text
const SPEEDS: Array[float] = [0.1, 0.25, 0.5, 1.0, 2.0, 4.0, 8.0, 16.0, 32.0, 64.0]

var cfg := {}
var sim: Sim = null
var hud: Hud = null
var panel: PanelContainer
var fields := {}              # start panel: setting -> its control
var message: Label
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
		hud.set_anchors_preset(Control.PRESET_FULL_RECT)
		hud.command.connect(_command)
		add_child(hud)
		_build_panel()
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
	if sim != null:
		sim.join()
	get_tree().quit(code)


func _start() -> void:
	if sim != null:
		sim.join()
	held = -1
	sim = Sim.new(cfg)
	sim.start()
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
			message.text = ("The run failed: " if failed else "The run is over: ") + str(v["why"]) + ("" if failed else "\nSaved in " + str(v["outDir"]))
			message.modulate = Hud.BAD if failed else Hud.TEXT
			panel.show()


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
		KEY_F:
			_command("focus")
		KEY_ESCAPE:
			_command("stop")
		KEY_ENTER, KEY_KP_ENTER:
			if panel.visible:
				_from_panel()


## What the buttons and keys do.
func _command(what: String) -> void:
	if what == "focus":
		hud.focus = not hud.focus
		hud.queue_redraw()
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
	var grid := GridContainer.new()
	grid.columns = 2
	grid.add_theme_constant_override("h_separation", 18)
	grid.add_theme_constant_override("v_separation", 8)
	box.add_child(grid)
	_field(grid, "controller", "Who plays the cat")
	_field(grid, "takeover", "The brain while you have the cat")
	_field(grid, "seed", "Seed (-1: a new one)")
	_field(grid, "speed", "Speed (1 = %d ticks a second)" % int(cfg["tick-rate"]))
	_field(grid, "weights", "Start from weights file (empty: untrained)")
	_field(grid, "brain-flags", "Extra brain flags")
	var go := Button.new()
	go.text = "Start  (Enter)"
	go.add_theme_font_size_override("font_size", 20)
	go.pressed.connect(_from_panel)
	box.add_child(go)
	var keys := Label.new()
	keys.text = "K take the cat, arrow keys steer · Space pause · . one tick · + − speed · F game only · Esc stop"
	keys.modulate = Hud.MUTED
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
	else:
		var t := LineEdit.new()
		t.text = str(cfg[key])
		t.text_submitted.connect(func(_s: String) -> void: _from_panel())
		c = t
	c.size_flags_horizontal = Control.SIZE_EXPAND_FILL
	grid.add_child(c)
	fields[key] = c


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
		args.append_array(["--" + key, (c as OptionButton).get_item_text((c as OptionButton).selected) if c is OptionButton else (c as LineEdit).text.strip_edges()])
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
