## The panel that changes the world while a run goes on (E): mice, dogs and walls. It shows the world as it will be with the next tick, and
## every press asks the world for one change (sim.gd "change"). Nobody tells the cat; it keeps its place and all it has learned.
extends PanelContainer

signal change(what: Dictionary)

const Hud := preload("res://game/hud.gd")
const MOST := {"mice": 12, "dogs": 6, "blocks": 12}      # more blocks than this leave hardly a free place in the field
const LEAST := {"mice": 1, "dogs": 0, "blocks": 1}       # (no blocks at all is the world without walls)
const WALLS := {"none": "None", "random": "Blocks", "pillars": "Pillars", "wall": "One wall", "rooms": "Rooms"}

var blocks_at_first := 6      # how many blocks "Blocks" begins with
var c := {}                   # the conditions on show
var numbers := {}
var steps := {}               # setting -> [less, more]
var kinds := {}
var of_blocks: Array[Control] = []
var another: Button


func _init() -> void:
	var style := StyleBoxFlat.new()
	style.bg_color = Hud.PANEL
	style.border_color = Hud.CAT
	style.set_border_width_all(1)
	style.set_corner_radius_all(6)
	style.set_content_margin_all(16)
	add_theme_stylebox_override("panel", style)
	var box := VBoxContainer.new()
	box.add_theme_constant_override("separation", 10)
	add_child(box)
	_say(box, "CHANGE THE WORLD", Hud.CAT, 13)
	var table := GridContainer.new()
	table.columns = 4
	table.add_theme_constant_override("h_separation", 10)
	table.add_theme_constant_override("v_separation", 6)
	box.add_child(table)
	_counter(table, "mice", "Mice")
	_counter(table, "dogs", "Dogs")
	_say(box, "Walls", Hud.TEXT, 14)
	var row := HBoxContainer.new()
	box.add_child(row)
	for kind: String in WALLS:
		var b := _button(row, WALLS[kind], func() -> void: _walls(kind))
		b.toggle_mode = true
		kinds[kind] = b
	table = GridContainer.new()
	table.columns = 4
	table.add_theme_constant_override("h_separation", 10)
	box.add_child(table)
	_counter(table, "blocks", "Blocks")
	another = _button(box, "Put the blocks elsewhere", func() -> void: change.emit({"layout": int(c["layout"]) + 1}))
	of_blocks = [table, another]
	_say(box, "Nobody tells the cat. It stays where it is, and keeps what it has learned.\nThe change is saved with the run, and a replay shows it.", Hud.MUTED, 12)


func _say(parent: Control, text: String, col: Color, px: int) -> Label:
	var l := Label.new()
	l.text = text
	l.add_theme_color_override("font_color", col)
	l.add_theme_font_size_override("font_size", px)
	parent.add_child(l)
	return l


func _button(parent: Control, text: String, press: Callable) -> Button:
	var b := Button.new()
	b.text = text
	b.focus_mode = Control.FOCUS_NONE      # the arrow keys and space belong to the game
	b.pressed.connect(press)
	parent.add_child(b)
	return b


func _counter(parent: Control, key: String, text: String) -> void:
	_say(parent, text, Hud.TEXT, 14).custom_minimum_size = Vector2(80, 0)
	var less := _button(parent, "−", func() -> void: _by(key, -1))
	numbers[key] = _say(parent, "", Hud.TEXT, 16)
	numbers[key].custom_minimum_size = Vector2(28, 0)
	numbers[key].horizontal_alignment = HORIZONTAL_ALIGNMENT_CENTER
	var more := _button(parent, "+", func() -> void: _by(key, 1))
	for b: Button in [less, more]:
		b.custom_minimum_size = Vector2(36, 0)
	steps[key] = [less, more]


func _by(key: String, step: int) -> void:
	change.emit({key: clampi(int(c[key]) + step, LEAST[key], maxi(MOST[key], int(c[key])))})


func _walls(kind: String) -> void:
	show_now(c)      # (a button that was pressed stays down only if the world is so)
	if kind != _kind():
		change.emit({"world": kind} if kind != "random" else {"world": kind, "blocks": blocks_at_first})


func _kind() -> String:
	return "none" if c["world"] == "random" and int(c["blocks"]) == 0 else str(c["world"])


## Show these conditions: how it will be with the next tick.
func show_now(conditions: Dictionary) -> void:
	c = conditions
	if c.is_empty():
		return
	for key: String in numbers:
		(numbers[key] as Label).text = str(int(c[key]))
		(steps[key][0] as Button).disabled = int(c[key]) <= LEAST[key]
		(steps[key][1] as Button).disabled = int(c[key]) >= MOST[key]
	for kind: String in kinds:
		(kinds[kind] as Button).set_pressed_no_signal(kind == _kind())
	for x in of_blocks:
		x.visible = _kind() == "random"
