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
const Changer := preload("res://game/changer.gd")
const Setups := preload("res://game/setups.gd")

const PANEL_WIDTH := 760.0      # of the start panel's text
const SPEEDS: Array[float] = [0.1, 0.25, 0.5, 1.0, 2.0, 4.0, 8.0, 16.0, 32.0, 64.0]

var cfg := {}
var sim: Sim = null
var second: Sim = null        # --compare: the other replay; it follows the first
var held_back := {}           # ... whose view waits here for it
var hud: Hud = null
var sizes_button: Button     # shows the brains' sizes in the start panel
var size_shown := {}         # for each brain there: the labels of its rows, columns and ways out (null: a box), and how large it becomes
var cells_shown: Label
var into := {}               # for each brain there, the box of its ways in
var into_wrong := {}         # ... and what is wrong with a number typed there that no setting can give
var panel: PanelContainer
var marks: Control             # what the marks and keys mean (H)
var fields := {}              # start panel: setting -> its control
var world_page: Control        # its two pages: what isn't on this one is on the brains'
var changer: Changer          # changes the world while a run goes on (E)
var setups: Setups            # what it remembers
var pick_setup: OptionButton
var setup_name: LineEdit
var drop_setup: Button
var message: Label
var again: Button               # after a run: watch it from the start
var headless := DisplayServer.get_name() == "headless"
var quitting := false
var held := -1
var shot_us := 0
var changing := false         # the panel for that is open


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
		changer = Changer.new()
		changer.visible = false
		changer.blocks_at_first = cfg["blocks"]
		changer.change.connect(func(what: Dictionary) -> void:
			if sim != null:
				sim.post("change", what))
		add_child(changer)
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
		_close()


## Leave the game: a run that is still going saves its files first.
func _close() -> void:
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
		changer.visible = changing and v["status"] == "running" and v["controller"] != "tape" and not hud.focus
		if changer.visible:
			changer.show_now(v["soon"])
			changer.reset_size()
			changer.position = Vector2(size.x - changer.size.x - 16, 62)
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
		KEY_E:
			_command("world")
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
	if what == "world":
		changing = not changing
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
	# two pages: the world, and the brains
	var tabs := HBoxContainer.new()
	tabs.add_theme_constant_override("separation", 8)
	box.add_child(tabs)
	box.add_child(_setups_row())
	var grid := GridContainer.new()
	world_page = grid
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
	_field(grid, "bites-to-die", "Bites the cat dies of (0: it never dies)")
	_field(grid, "conditions", "Conditions that change (b6m3d1:100 = 6 blocks, 3 mice, 1 dog, 100 s)")
	_field(grid, "seed", "Seed (-1: a new one)")
	_field(grid, "speed", "Speed (1 = %d moves a second)" % int(cfg["tick-rate"]))
	_field(grid, "record-brain", "Keep the brain's steps, to replay them")
	_field(grid, "replay", "Play a finished run again (its folder)")
	_field(grid, "compare", "... beside this one (its folder)")
	_field(grid, "weights", "Start from weights file (empty: untrained)")
	_field(grid, "brain-flags", "Extra brain flags")
	var sizes := _brains_page()
	sizes.visible = false
	box.add_child(sizes)
	var both := ButtonGroup.new()
	for page: Array in [["The world and the game", grid], ["The brains and their sizes", sizes]]:
		var tab := Button.new()
		tab.text = page[0]
		tab.toggle_mode = true
		tab.add_theme_stylebox_override("pressed", _edged(Hud.TILE, Hud.CAT))
		tab.button_group = both
		tab.button_pressed = page[1] == grid
		tab.size_flags_horizontal = Control.SIZE_EXPAND_FILL
		var body: Control = page[1]
		tab.toggled.connect(func(on: bool) -> void: body.visible = on)
		tabs.add_child(tab)
		sizes_button = tab
	var go := Button.new()
	go.text = "Start  (Enter)"
	go.add_theme_font_size_override("font_size", 20)
	go.pressed.connect(_from_panel)
	go.add_theme_stylebox_override("normal", _edged(Hud.TILE, Hud.CAT))
	go.size_flags_horizontal = Control.SIZE_EXPAND_FILL
	var bottom := HBoxContainer.new()
	bottom.add_theme_constant_override("separation", 8)
	box.add_child(bottom)
	bottom.add_child(go)
	_button(bottom, "Return this page to defaults", "Every box on the page you see goes back to the number the game comes with.", _to_defaults)
	_button(bottom, "Quit", "Close the game.", _close)
	var keys := Label.new()
	keys.text = "K take the cat, arrow keys steer · Space pause · . one tick · + − speed · B show the brain · C follow the cat (wheel: zoom, drag: look around) · F game only · H what everything means · Esc stop"
	keys.modulate = Hud.MUTED
	keys.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	keys.custom_minimum_size = Vector2(PANEL_WIDTH, 0)
	box.add_child(keys)
	if not cfg["start"]:
		var given := OS.get_cmdline_user_args()
		for key: String in setups.last:
			if not "--" + key in given:      # what the command line says goes first
				_put(key, setups.last[key])
		_sizes_changed()


## The row with the set-ups: choose one, save the boxes as they are under a name, delete one.
func _setups_row() -> Control:
	setups = Setups.new(cfg["panel-file"])
	var row := HBoxContainer.new()
	row.add_theme_constant_override("separation", 8)
	pick_setup = OptionButton.new()
	pick_setup.size_flags_horizontal = Control.SIZE_EXPAND_FILL
	pick_setup.add_theme_stylebox_override("normal", _edged(Hud.TILE, Hud.MUTED))
	pick_setup.item_selected.connect(func(i: int) -> void: _load_setup(pick_setup.get_item_metadata(i)))
	row.add_child(pick_setup)
	setup_name = LineEdit.new()
	setup_name.placeholder_text = "a name for these settings"
	setup_name.size_flags_horizontal = Control.SIZE_EXPAND_FILL
	setup_name.add_theme_stylebox_override("normal", _edged(Hud.TILE, Hud.MUTED))
	setup_name.text_submitted.connect(func(_s: String) -> void: _save_setup())
	row.add_child(setup_name)
	_button(row, "Save", "Keep both pages as they are now, under this name.", _save_setup)
	drop_setup = _button(row, "Delete", "Forget the saved set-up that is chosen.", _delete_setup)
	_list_setups("")
	return row


func _button(parent: Control, text: String, hint: String, does: Callable) -> Button:
	var b := Button.new()
	b.text = text
	b.tooltip_text = hint
	b.add_theme_stylebox_override("normal", _edged(Hud.TILE, Hud.MUTED))
	b.add_theme_stylebox_override("disabled", _edged(Hud.PANEL, Hud.FAINT))
	b.pressed.connect(does)
	parent.add_child(b)
	return b


func _list_setups(chosen: String) -> void:
	pick_setup.clear()
	pick_setup.add_item("Load a set-up …")
	pick_setup.set_item_metadata(0, "")
	pick_setup.set_item_disabled(0, true)
	for name: String in Setups.READY.keys() + setups.saved.keys():
		pick_setup.add_item(name)
		pick_setup.set_item_metadata(pick_setup.item_count - 1, name)
		if name == chosen:
			pick_setup.select(pick_setup.item_count - 1)
	if chosen == "":
		pick_setup.select(0)
	_deletable(chosen)


func _deletable(name: String) -> void:
	drop_setup.text = "Delete"
	drop_setup.disabled = not setups.saved.has(name)


func _tell(text: String, bad := false) -> void:
	message.text = text
	message.modulate = Hud.BAD if bad else Hud.MUTED


func _load_setup(name: String) -> void:
	if name == "":
		return
	var ready := Setups.READY.has(name)
	_defaults_of(false)
	if not ready:
		_defaults_of(true)
	var what: Dictionary = Setups.READY[name] if ready else setups.saved[name]
	for key: String in what:
		_put(key, what[key])
	_sizes_changed()
	setup_name.text = "" if ready else name
	_deletable(name)
	_tell("Loaded: %s%s" % [name, ". The world stays as it was." if ready else ""])


func _save_setup() -> void:
	var name := setup_name.text.strip_edges()
	if name == "" or Setups.READY.has(name):
		_tell("Type a name of your own for these settings first.", true)
		return
	var had := setups.saved.has(name)
	var wrong := setups.save_as(name, _texts())
	_list_setups(name)
	_tell(wrong if wrong != "" else ("Saved over the earlier %s." if had else "Saved as %s.") % name, wrong != "")


## Asks once more before a saved set-up is gone.
func _delete_setup() -> void:
	if drop_setup.text == "Delete":
		drop_setup.text = "Really delete?"
		return
	var name: String = pick_setup.get_selected_metadata()
	var wrong := setups.delete(name)
	setup_name.text = ""
	_list_setups("")
	_tell(wrong if wrong != "" else "Deleted: %s" % name, wrong != "")


func _to_defaults() -> void:
	_defaults_of(world_page.visible)
	_sizes_changed()
	_tell("This page is back to its defaults.")


## Put the boxes of one page back: the world's, or the brains'.
func _defaults_of(world: bool) -> void:
	for key: String in fields:
		if world_page.is_ancestor_of(fields[key]) == world:
			_put(key, "" if key in Settings.BRAIN_SIZES + ["eye-receptors", "whiskers"] else str(Settings.DEFAULTS[key]))


## What the boxes of both pages hold, but for runs to be watched again: those are for once.
func _texts() -> Dictionary:
	var out := {}
	for key: String in fields:
		if not key in ["replay", "compare"]:
			out[key] = _text_in(key)
	return out


func _text_in(key: String) -> String:
	var c: Control = fields[key]
	if c is OptionButton:
		var o := c as OptionButton
		return str(o.selected == 1) if typeof(Settings.DEFAULTS[key]) == TYPE_BOOL else o.get_item_text(o.selected)
	return (c as LineEdit).text.strip_edges()


## Set a box. A setting or a choice that no longer exists (an older file) is passed over.
func _put(key: String, text: String) -> void:
	if not fields.has(key):
		return
	var c: Control = fields[key]
	if c is LineEdit:
		(c as LineEdit).text = text
		return
	var i: int = int(text == "true") if typeof(Settings.DEFAULTS[key]) == TYPE_BOOL else Settings.CHOICES[key].find(text)
	if i >= 0:
		(c as OptionButton).select(i)


## The page with every brain's size: a row for each brain, in the order the energy goes through them. What leaves one brain enters the next, so a
## number can stand in two places: the boxes of what enters show and change the settings that it follows from (_into_typed).
func _brains_page() -> Control:
	var page := VBoxContainer.new()
	page.add_theme_constant_override("separation", 10)
	var table := GridContainer.new()
	table.columns = 6
	table.add_theme_constant_override("h_separation", 12)
	table.add_theme_constant_override("v_separation", 8)
	page.add_child(table)
	for head: String in ["", "Rows", "Columns", "Ways in", "Ways out", "Becomes"]:
		_words(table, head, Hud.MUTED, true)
	for part: Array in [
			["WHAT COMES IN", []],
			["sight", "Sight brains", "one for each eye: 6 ways in for each direction", Hud.SIGHT, "sight-rows", "sight-cols", "eye-outputs"],
			["touch", "Touch brain", "the whiskers", Hud.TOUCH, "touch-rows", "touch-cols", "touch-outputs"],
			["reward", "Reward brain", "hunger, from starving to full", Hud.REWARD, "reward-rows", "reward-cols", "reward-outputs"],
			["WHERE IT ALL MEETS", []],
			["central", "Central brain", "all of them feed it", Hud.CENTRAL, "central-rows", "central-cols", "central-outputs"],
			["WHAT GOES OUT", []],
			["direction", "Direction brain", "which way the cat goes", Hud.CENTRAL, "direction-rows", "direction-cols", "direction-outputs"],
			["speed", "Speed brain", "how fast it goes", Hud.CAT, "speed-rows", "speed-cols", "speed-outputs"]]:
		if part.size() == 2:
			_words(table, part[0], Hud.MUTED).add_theme_font_size_override("font_size", 11)
			for i in 5:
				table.add_child(Control.new())
			continue
		var named := HBoxContainer.new()
		named.add_theme_constant_override("separation", 10)
		var bar := ColorRect.new()
		bar.color = part[3]
		bar.custom_minimum_size = Vector2(4, 0)
		named.add_child(bar)
		var words := VBoxContainer.new()
		words.add_theme_constant_override("separation", -2)
		_words(words, part[1], Hud.TEXT)
		_words(words, part[2], Hud.MUTED).add_theme_font_size_override("font_size", 12)
		named.add_child(words)
		named.size_flags_horizontal = Control.SIZE_EXPAND_FILL
		table.add_child(named)
		var derived := []
		for i in 3:
			if i == 2:
				_into_box(table, part[0])
			if part[4 + i] == "":
				derived.append(_words(table, "", Hud.MUTED, true))
			else:
				_size_box(table, part[4 + i])
				derived.append(null)
		var becomes := _words(table, "", Hud.TEXT, true)
		becomes.custom_minimum_size = Vector2(150, 0)
		size_shown[part[0]] = derived + [becomes]
	var links := _words(page, "What leaves one brain enters the next, so these move together: what leaves both sight brains and the touch brain enters the central brain; what leaves the central brain enters the direction brain, apart from 8 ways or more that enter the speed brain. The whiskers and the hunger enter the speed brain too. Each way out of the reward brain enters a row of the central brain.", Hud.MUTED)
	links.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	links.custom_minimum_size = Vector2(PANEL_WIDTH, 0)
	for key: String in ["eye-receptors", "whiskers", "reward-inputs", "pace-cells"]:      # set by the boxes of what enters
		_size_box(page, key)
		fields[key].visible = false
	var more := HBoxContainer.new()
	more.add_theme_constant_override("separation", 12)
	page.add_child(more)
	_words(more, "Columns for each colour in a sight brain", Hud.TEXT)
	_size_box(more, "cone-columns")
	_field(more, "pull-baseline", "Judge each pull against an average one")
	var felt := HBoxContainer.new()
	felt.add_theme_constant_override("separation", 12)
	page.add_child(felt)
	_field(felt, "feeling", "Feels pain and pleasure, and learns what is dangerous")
	for box: Array in [["danger-rows", "Rows: danger", 3], ["turn-rows", "Rows: turning", 3], ["mood-rows", "Rows: feeling", 3], ["mood-cols", "Columns", 5]]:
		_words(felt, box[1], Hud.TEXT)
		_size_box(felt, box[0])
		(fields[box[0]] as LineEdit).placeholder_text = str(box[2])
	cells_shown = _words(page, "", Hud.MUTED)
	cells_shown.autowrap_mode = TextServer.AUTOWRAP_WORD_SMART
	cells_shown.custom_minimum_size = Vector2(PANEL_WIDTH, 0)
	_sizes_changed()
	return page


func _edged(fill: Color, edge: Color) -> StyleBoxFlat:
	var b := StyleBoxFlat.new()
	b.bg_color = fill
	b.border_color = edge
	b.set_border_width_all(1)
	b.set_corner_radius_all(3)
	b.set_content_margin_all(4)
	return b


func _words(parent: Control, text: String, col: Color, centred := false) -> Label:
	var l := Label.new()
	l.text = text
	l.add_theme_color_override("font_color", col)
	l.vertical_alignment = VERTICAL_ALIGNMENT_CENTER
	if centred:
		l.horizontal_alignment = HORIZONTAL_ALIGNMENT_CENTER
	parent.add_child(l)
	return l


## A box for one number. Empty: the brain's own, which it shows in grey.
func _size_box(parent: Control, key: String) -> void:
	var t := LineEdit.new()
	t.text = "" if cfg[key] == (0 if key in Settings.BRAIN_SIZES + Settings.FEELING_SIZES else Settings.DEFAULTS[key]) else str(cfg[key])
	t.text_changed.connect(func(_s: String) -> void: _sizes_changed())
	_as_box(parent, t)
	fields[key] = t


func _as_box(parent: Control, t: LineEdit) -> void:
	t.alignment = HORIZONTAL_ALIGNMENT_CENTER
	t.custom_minimum_size = Vector2(72, 0)
	t.add_theme_stylebox_override("normal", _edged(Hud.TILE, Hud.MUTED))
	t.text_submitted.connect(func(_s: String) -> void: _from_panel())
	parent.add_child(t)


## The box for what enters a brain.
func _into_box(parent: Control, brain: String) -> void:
	var t := LineEdit.new()
	t.text_changed.connect(func(text: String) -> void: _into_typed(brain, text.strip_edges()))
	_as_box(parent, t)
	into[brain] = t


## The setting that what enters a brain follows from.
const INTO_KEY := {"sight": "eye-receptors", "touch": "whiskers", "reward": "reward-inputs", "central": "eye-outputs", "direction": "central-outputs", "speed": "pace-cells"}


## A number typed as what enters a brain: work out the setting that gives it, or say what is wrong with it.
func _into_typed(brain: String, text: String) -> void:
	into_wrong.erase(brain)
	var all := Settings.brain_sizes(_sizes_typed())
	var n := text.to_int()
	var by := 1             # the setting is (n - less) / by + more, of which the first part is a multiple of `step`
	var less := 0
	var step := 1
	var more := 0
	match brain:
		"sight":
			by = 6
			step = 8
		"touch":
			step = 8
		"central":
			by = cfg["eyes"]
			less = all["touch"]["outs"]
			step = 8
		"direction":
			step = 8
			more = all["central"]["outs"] - all["direction"]["ins"]      # those that enter the speed brain
		"speed":
			by = 8
			less = all["touch"]["ins"] + all["reward"]["ins"]
	var x := n - less
	if text != "" and (x < by * step or x % (by * step) != 0):
		var low := maxi(1, x / (by * step)) * by * step + less      # the nearest numbers that work
		into_wrong[brain] = "in: %d or %d" % [low, low + by * step]
	else:
		(fields[INTO_KEY[brain]] as LineEdit).text = "" if text == "" else str(x / by + more)
	_sizes_changed(brain)


## The settings as the boxes have them; an empty one is the default.
func _sizes_typed() -> Dictionary:
	var c := cfg.duplicate()
	for key: String in Settings.BRAIN_SIZES + ["eye-receptors", "whiskers"]:
		if fields.has(key):
			var text: String = (fields[key] as LineEdit).text.strip_edges()
			c[key] = Settings.DEFAULTS[key] if text == "" else text.to_int()
	return c


## Work out again what the numbers in the boxes come to, and say so beside each brain. typing: the brain whose ways in are being typed.
func _sizes_changed(typing := "") -> void:
	if cells_shown == null:
		return
	var c := _sizes_typed()
	var all := Settings.brain_sizes(c)
	var cells := 0
	for name: String in size_shown:
		var b: Dictionary = all[name]
		var labels: Array = size_shown[name]
		for i in 3:
			if labels[i] != null:
				(labels[i] as Label).text = str(b[["rows", "cols", "outs"][i]])
		var t: LineEdit = into[name]
		if name != typing:
			into_wrong.erase(name)
			t.text = "" if (fields[INTO_KEY[name]] as LineEdit).text.strip_edges() == "" else str(b["ins"])
		t.placeholder_text = str(b["ins"])
		var wrong: String = into_wrong.get(name, b["wrong"])
		var becomes: Label = labels[3]
		becomes.text = wrong if wrong != "" else "%d × %d%s" % [b["rows"], b["cols"], " each" if name == "sight" and c["eyes"] == 2 else ""]
		becomes.add_theme_color_override("font_color", Hud.BAD if wrong != "" else Hud.TEXT)
		if name != "reward":
			cells += b["rows"] * b["cols"] * (c["eyes"] if name == "sight" else 1)
		if name == "sight" and fields.has("cone-columns"):
			(fields["cone-columns"] as LineEdit).placeholder_text = str(Settings.CONE_COLUMNS)
		for key: Array in [[name + "-rows", "rows"], [name + "-cols", "min_cols"], ["eye-outputs" if name == "sight" else name + "-outputs", "outs"]]:
			if fields.has(key[0]) and (fields[key[0]] as LineEdit).text.strip_edges() == "":
				(fields[key[0]] as LineEdit).placeholder_text = str(b[key[1]])
	cells_shown.text = "Leave a box empty for the number in grey. Together %s cells: they think %s." % [cells, "on the graphics card, if there is one" if cells >= Settings.CARD_FROM else "on the processor"]


func _field(grid: Container, key: String, label: String) -> void:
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
	var sized := Settings.brain_sizes(_sizes_typed())
	for name: String in size_shown:
		if into_wrong.get(name, sized[name]["wrong"]) != "":
			_tell("The %s brain can't be that size: %s" % [name, into_wrong.get(name, sized[name]["wrong"])], true)
			return
	# the panel's fields are read as the command line would be
	var args := PackedStringArray()
	for key: String in cfg:
		if key != "error" and not fields.has(key):
			args.append_array(["--" + key, str(cfg[key])])
	for key: String in fields:
		var text := _text_in(key)
		if text == "" and key in Settings.BRAIN_SIZES + ["eye-receptors", "whiskers"]:
			text = str(Settings.DEFAULTS[key])      # for a brain's size 0: the brain's own
		args.append_array(["--" + key, text])
	var parsed := Settings.parse(args)
	if parsed["error"] != "":
		_tell(parsed["error"], true)
		return
	cfg = parsed
	setups.remember(_texts())
	var f := get_viewport().gui_get_focus_owner()
	if f != null:
		f.release_focus()
	_start()
