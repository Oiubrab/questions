extends Control
## The window onto the field: zoom with the wheel, drag to look around, C to follow the cat. The field wraps, so the
## window may lie across its edges: it is drawn on up to four tiles, and following the cat never jumps.

const Geo := preload("res://game/geometry.gd")
const FieldView := preload("res://game/field_view.gd")
const MAX_ZOOM := 12.0
const WHEEL := 1.15           # one notch of the wheel zooms by this much
const FOLLOW_ZOOM := 2.5      # C zooms in this far, if the whole field was in view
const CATCH_UP := 6.0         # how fast the window closes on the cat, per second (e-folds)

var v := {}
var zoom := 1.0
var follow := false
var centre := Vector2.ZERO    # the middle of the window, in the field's units
var tiles: Array[FieldView] = []
var _field := 0.0


func _init() -> void:
	clip_contents = true
	mouse_filter = Control.MOUSE_FILTER_STOP
	for i in 4:
		var t := FieldView.new()
		t.mouse_filter = Control.MOUSE_FILTER_IGNORE
		tiles.append(t)
		add_child(t)


func _process(delta: float) -> void:
	if v.is_empty():
		return
	if v["field"] != _field:
		_field = v["field"]
		centre = Vector2.ONE * _field / 2.0
	if follow:
		var cat := FieldView.gliding(v, v["cat"], v["catDelta"])
		centre += Vector2(Geo.delta(centre.x, cat.x, _field), Geo.delta(centre.y, cat.y, _field)) * (1.0 - exp(-CATCH_UP * delta))
	elif zoom == 1.0:
		centre = Vector2.ONE * _field / 2.0
	_lay_out()


## Place the tiles so that they cover the window; one that would lie outside it isn't drawn.
func _lay_out() -> void:
	centre = centre.posmod(_field)
	var side := size.x * zoom
	var corner := size / 2.0 - centre / _field * side     # where the field's own corner falls in the window
	var i := 0
	for ox: int in [0, 1]:
		for oy: int in [0, 1]:
			var at := corner + Vector2(-ox if corner.x > 0.0 else ox, -oy if corner.y > 0.0 else oy) * side
			var t := tiles[i]
			t.position = at
			t.size = Vector2(side, side)
			t.v = v
			t.visible = Rect2(at, t.size).intersects(Rect2(Vector2.ZERO, size))
			i += 1


## The place in the field under a point of the window.
func place(p: Vector2) -> Vector2:
	return (centre + (p - size / 2.0) / (size.x * zoom) * _field).posmod(_field)


func zoom_by(by: float, around: Vector2) -> void:
	var before := place(around)
	zoom = clampf(zoom * by, 1.0, MAX_ZOOM)
	if not follow and zoom > 1.0:
		var after := place(around)      # keep what is under the pointer there
		centre += Vector2(Geo.delta(after.x, before.x, _field), Geo.delta(after.y, before.y, _field))


func toggle_follow() -> void:
	follow = not follow
	zoom = maxf(zoom, FOLLOW_ZOOM) if follow else 1.0


func _gui_input(e: InputEvent) -> void:
	if _field == 0.0:
		return
	var b := e as InputEventMouseButton
	if b != null and b.pressed and b.button_index in [MOUSE_BUTTON_WHEEL_UP, MOUSE_BUTTON_WHEEL_DOWN]:
		zoom_by(WHEEL if b.button_index == MOUSE_BUTTON_WHEEL_UP else 1.0 / WHEEL, b.position)
		accept_event()
	var m := e as InputEventMouseMotion
	if m != null and m.button_mask & MOUSE_BUTTON_MASK_LEFT and zoom > 1.0:
		follow = false
		centre -= m.relative / (size.x * zoom) * _field
		accept_event()
