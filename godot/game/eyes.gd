extends RefCounted
## The cat's eyes (vision plan E.2, E.3). Each has receptors all round. A receptor reports whatever is in front of it, by one
## rule for everything: the nearest surface, how much of the receptor's view it covers, and its colour. Nothing says what a
## thing is; sees() keeps it only for the screen and for scoring.
##
## A receptor has CELLS cells: a red, a green and a blue cone for things that look narrow, and the same for things that look
## wide. A cone sends 0, 1 or 2 units: how strongly the surface sends its colour back, twice that when it fills over half the view.

const Geo := preload("res://game/geometry.gd")

const CONES := 3
const CELLS := 2 * CONES
const FAR := 1e9

var receptors: int
var narrow: float             # up to this angle a thing looks narrow
var field: float
var reach: float              # how far it sees, whatever is there
## What each receptor of the eye last looked through has in front of it: an index into the surfaces given, or -1
var front := PackedInt32Array()
var _near := PackedFloat64Array()
var _cover := PackedFloat64Array()
var _wide := PackedByteArray()


func _init(n: int, narrow_deg: float, field_size: float, sight := 0.0) -> void:
	reach = sight if sight > 0.0 else FAR
	receptors = n
	narrow = deg_to_rad(narrow_deg)
	field = field_size
	front.resize(n)
	_near.resize(n)
	_cover.resize(n)
	_wide.resize(n)


## What an eye at (ex, ey) reports, in units, CELLS for each receptor in angle order. `bodies`: [x, y, radius, colour] each, seen as
## their nearest copy. `walls`: [left, top, right, bottom, colour] each, every copy that is in sight. All in the same
## coordinates as the eye. `turn`: receptors the picture is turned by.
func look(bodies: Array, walls: Array, turn := 0, ex := 0.0, ey := 0.0) -> Array[int]:
	front.fill(-1)
	_near.fill(FAR)
	var w := TAU / receptors
	for i in bodies.size():
		var b: Array = bodies[i]
		var bx: float = b[0] - ex
		var by: float = b[1] - ey
		var d := sqrt(bx * bx + by * by)
		if b[2] <= 0.0 or d - b[2] > reach:
			continue
		var half := asin(b[2] / d) if d > b[2] else PI / 2
		var mid := atan2(by, bx)
		for k in range(floori((mid - half) / w), floori((mid + half) / w) + 1):
			_offer(posmod(k, receptors), d, minf((k + 1) * w, mid + half) - maxf(k * w, mid - half), i, 2.0 * half)
	for i in walls.size():
		var r: Array = walls[i]
		var x0: float = r[0] - ex
		var y0: float = r[1] - ey
		var x1: float = r[2] - ex
		var y1: float = r[3] - ey
		var mid := atan2(y0 + y1, x0 + x1)
		var p := wrapf(atan2(y0, x0) - mid, -PI, PI)
		var q := wrapf(atan2(y0, x1) - mid, -PI, PI)
		var s := wrapf(atan2(y1, x0) - mid, -PI, PI)
		var t := wrapf(atan2(y1, x1) - mid, -PI, PI)
		var a := mid + minf(minf(p, q), minf(s, t))
		var b := mid + maxf(maxf(p, q), maxf(s, t))
		for k in range(floori(a / w), floori(b / w) + 1):
			var from := maxf(k * w, a)
			var to := minf((k + 1) * w, b)
			# how far the wall is, straight ahead through the middle of the part it covers
			var ux := cos((from + to) / 2)
			var uy := sin((from + to) / 2)
			var d := 0.0
			if absf(ux) > 1e-9:
				d = maxf(d, minf(x0 / ux, x1 / ux))
			if absf(uy) > 1e-9:
				d = maxf(d, minf(y0 / uy, y1 / uy))
			if d <= reach:
				_offer(posmod(k, receptors), d, to - from, bodies.size() + i, b - a)
	var out: Array[int] = []
	out.resize(CELLS * receptors)
	out.fill(0)
	for i in receptors:
		if front[i] < 0:
			continue
		var colour: Array = bodies[front[i]][3] if front[i] < bodies.size() else walls[front[i] - bodies.size()][4]
		var at := CELLS * ((i + turn) % receptors) + CONES * _wide[i]
		for c in CONES:
			out[at + c] = int(colour[c] * (2 if _cover[i] > w / 2 else 1) + 0.5)
	return out


func _offer(i: int, d: float, cover: float, what: int, width: float) -> void:
	if cover > 1e-6 and d < _near[i]:
		_near[i] = d
		_cover[i] = cover
		front[i] = what
		_wide[i] = int(width > narrow)
