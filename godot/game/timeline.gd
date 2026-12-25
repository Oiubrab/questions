extends Control
## The timeline of a replay: the whole run in one strip, with everything there is to jump to. Click or drag to go anywhere;
## the buttons (or N and P) go to the next and the previous of a kind; the arrow keys go a second back and forth, with
## shift ten.

signal go(tick: int)

const Hud := preload("res://game/hud.gd")
const KINDS := {"caught": ["caught", Hud.GOOD], "hidden": ["mouse hidden", Hud.SIGHT], "barred": ["barred by a wall", Hud.TOUCH],
	"bitten": ["bitten", Hud.BAD], "switch": ["the world switched", Hud.TEXT], "driver": ["another driver", Hud.CAT]}
const HEIGHT := 92.0
const NUDGE_S := 1.0
const LONG_NUDGE_S := 10.0

var v := {}
var kind := ""                # the kind N and P jump to: the last one used
var rows := {}                # kind -> its box of buttons
var bar: HBoxContainer
var font: Font = ThemeDB.fallback_font


func _ready() -> void:
	bar = HBoxContainer.new()
	bar.add_theme_constant_override("separation", 22)
	add_child(bar)
	for k: String in KINDS:
		var box := HBoxContainer.new()
		for step: int in [-1, 1]:
			var b := Button.new()
			b.text = "‹" if step < 0 else "›"
			b.focus_mode = Control.FOCUS_NONE
			b.pressed.connect(func() -> void: jump(k, step))
			box.add_child(b)
			if step < 0:
				var l := Label.new()
				l.modulate = KINDS[k][1]
				box.add_child(l)
		bar.add_child(box)
		rows[k] = box


func _process(_delta: float) -> void:
	if v.is_empty() or v["replay"].is_empty():
		return
	for k: String in KINDS:
		var n: int = v["replay"]["events"].get(k, []).size()
		rows[k].visible = n > 0
		(rows[k].get_child(1) as Label).text = "%s × %d" % [KINDS[k][0], n]
		if n > 0 and kind == "":
			kind = k
	bar.position = Vector2(12, HEIGHT - bar.size.y - 4)
	queue_redraw()


## To the next event of a kind after now (step 1), or the last one before (step -1).
func jump(k: String, step: int) -> void:
	kind = k
	var at: Array = v["replay"]["events"].get(k, [])
	var now: int = v["tick"]
	if step > 0:
		for t: int in at:
			if t > now:
				go.emit(t)
				return
	else:
		for i in range(at.size() - 1, -1, -1):
			if at[i] < now:
				go.emit(at[i])
				return


func nudge(way: int, far: bool) -> void:
	go.emit(int(v["tick"]) + way * roundi((LONG_NUDGE_S if far else NUDGE_S) * v["tickRate"]))


func _track() -> Rect2:
	return Rect2(16, 26, size.x - 32, 22)


func _draw() -> void:
	draw_rect(Rect2(Vector2.ZERO, size), Hud.PANEL)
	draw_rect(Rect2(Vector2.ZERO, size), Hud.EDGE, false, 1.0)
	if v.is_empty() or v["replay"].is_empty():
		return
	var r := _track()
	var per: float = r.size.x / v["replay"]["end"]
	draw_rect(r, Hud.TILE)
	for h: Array in v["replay"]["hides"]:
		draw_rect(Rect2(r.position.x + (h[0] - 1) * per, r.position.y, maxf(1.0, (h[1] - h[0] + 1) * per), r.size.y), Color(Hud.SIGHT, 0.28))
	for k: String in KINDS:
		if k == "hidden":
			continue
		for t: int in v["replay"]["events"].get(k, []):
			var whole: bool = k in ["switch", "driver"]
			var low: bool = k == "barred"
			draw_rect(Rect2(r.position.x + (t - 1) * per, r.position.y + (r.size.y - 5 if low else 0.0), 2, r.size.y if whole else 5.0 if low else 9.0), Color(KINDS[k][1], 0.9))
	var x: float = r.position.x + (v["tick"] - 1) * per
	draw_rect(Rect2(r.position, Vector2(x - r.position.x, r.size.y)), Color(1, 1, 1, 0.07))
	draw_line(Vector2(x, r.position.y - 5), Vector2(x, r.end.y + 5), Color.WHITE, 2.0)
	draw_string(font, Vector2(16, 18), "%s of %s" % [clock(v["tick"]), clock(v["replay"]["end"])] + ("   the end" if v["replay"]["over"] else ""), HORIZONTAL_ALIGNMENT_LEFT, -1, 13, Hud.TEXT)
	draw_string(font, Vector2(0, 18), "click or drag to go anywhere   ·   ← → one second (shift: ten)   ·   P N the event before, after", HORIZONTAL_ALIGNMENT_RIGHT, size.x - 16, 12, Hud.MUTED)


## A tick as minutes and seconds of the world's time.
func clock(tick: int) -> String:
	var s: float = tick / float(v["tickRate"])
	return "%d:%04.1f" % [int(s) / 60, fmod(s, 60.0)]


func _gui_input(e: InputEvent) -> void:
	if v.is_empty() or v["replay"].is_empty():
		return
	var b := e as InputEventMouseButton
	var m := e as InputEventMouseMotion
	if (b != null and b.pressed and b.button_index == MOUSE_BUTTON_LEFT) or (m != null and m.button_mask & MOUSE_BUTTON_MASK_LEFT):
		var r := _track()
		go.emit(1 + roundi((e.position.x - r.position.x) / r.size.x * v["replay"]["end"]))
		accept_event()
