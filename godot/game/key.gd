extends Control
## The key (H): what every mark in the field means, and what every key does (plan G6.3).

const Hud := preload("res://game/hud.gd")

const SIZE := Vector2(980, 560)
const ROW := 32.0

## how it is drawn, its colour, what it is
const MARKS := [
	["disc", Hud.CAT, "the cat, and the way it came"],
	["disc", Hud.MOUSE, "the mouse, and the way it came"],
	["ghost", Hud.MOUSE, "a mouse the cat can't see: hidden, or behind a wall"],
	["?", Hud.SIGHT, "where the cat last saw it"],
	["wedge", Hud.SIGHT, "what the cat sees: the mouse is somewhere in this eighth"],
	["disc", Hud.DOG, "the dog, which hunts the cat; ! when it has seen it"],
	["line", Hud.TOUCH, "a whisker that feels a wall"],
	["line", Hud.BAD, "the way a wall has just barred"],
	["arrow", Hud.CENTRAL, "where the brain would go, while you have the cat"],
	["ring", Hud.GOOD, "a catch"],
	["ring", Hud.BAD, "a bite from the dog: the cat flinches, the dog rests"],
]
const KEYS := [
	["K", "take the cat, or give it back"],
	["arrows, WASD", "steer it"],
	["Space", "pause and go on"],
	[".", "one tick at a time"],
	["+  −", "faster, slower"],
	["B", "the brain beside the game"],
	["R", "its map: now, learned, changed"],
	["M", "one thought in slow motion"],
	["C", "follow the cat"],
	["wheel, drag", "zoom, look around"],
	["F", "the game only"],
	["← →  P N", "in a replay: a second, an event"],
	["H", "this key"],
	["Esc", "stop and save"],
]

var font: Font = ThemeDB.fallback_font


func _ready() -> void:
	mouse_filter = Control.MOUSE_FILTER_IGNORE
	custom_minimum_size = SIZE
	size = SIZE


func _draw() -> void:
	draw_rect(Rect2(Vector2.ZERO, size), Color(Hud.PANEL, 0.96))
	draw_rect(Rect2(Vector2.ZERO, size), Hud.MUTED, false, 1.0)
	_say("IN THE FIELD", Vector2(28, 38), Hud.CAT, 13)
	_say("KEYS", Vector2(560, 38), Hud.CAT, 13)
	for i in MARKS.size():
		var at := Vector2(50, 70 + i * ROW)
		_mark(MARKS[i][0], MARKS[i][1], at)
		_say(MARKS[i][2], at + Vector2(38, 5), Hud.TEXT, 14)
	for i in KEYS.size():
		var y := 75 + i * ROW
		_say(KEYS[i][0], Vector2(560, y), Hud.TEXT, 14)
		_say(KEYS[i][1], Vector2(690, y), Hud.MUTED, 14)


func _mark(kind: String, col: Color, at: Vector2) -> void:
	match kind:
		"disc":
			draw_line(at - Vector2(20, 0), at, Color(col, 0.4), 3.0, true)
			draw_circle(at, 7.0, col, true, -1.0, true)
		"ghost":
			draw_circle(at, 7.0, Color(col, 0.35), true, -1.0, true)
		"?":
			draw_arc(at, 10.0, 0, TAU, 24, Color(col, 0.5), 1.5, true)
			_say("?", at + Vector2(-4, 5), col, 14)
		"wedge":
			draw_colored_polygon(PackedVector2Array([at - Vector2(18, 0), at + Vector2(12, 0), at + Vector2(3, 12)]), Color(col, 0.45))
		"line":
			draw_line(at - Vector2(14, 0), at + Vector2(10, 0), col, 3.0, true)
		"arrow":
			Hud.arrow(self, at - Vector2(16, 0), at + Vector2(14, 0), col, 3.0, 12.0)
		"ring":
			draw_arc(at, 9.0, 0, TAU, 24, col, 3.0, true)


func _say(s: String, at: Vector2, col: Color, px: int) -> void:
	draw_string(font, at, s, HORIZONTAL_ALIGNMENT_LEFT, -1, px, col)
