extends RefCounted
## Walls, as in the original q world (tests: godot/tests/run_tests.gd): axis-aligned rectangles that block movement
## and, unless --see-through, sight. The field wraps, so every wall is also kept as its copies in the 8 neighbouring
## fields, and a path that crosses an edge is tested against those.
## Also the distance around the walls to a point, for the scripted planner.

const Geo := preload("res://game/geometry.gd")

const STOP_SHORT := 0.05      # a blocked move ends this far from the wall, so the next one is tested afresh
const MAX_TRIES := 10000      # to find a place clear of walls
const LAYOUT_FIELD := 100.0   # the layouts below are drawn on a field this wide, and scaled to the real one

## Each row: left, top, right, bottom. Walls are 4 units thick, so a catch (within 2 units) can't happen through one.
const LAYOUTS := {
	"none": [],
	"pillars": [[20, 20, 32, 32], [68, 20, 80, 32], [20, 68, 32, 80], [68, 68, 80, 80]],
	# one wall across the field, with doors at x 20-30 and 70-80
	"wall": [[0, 48, 20, 52], [30, 48, 70, 52], [80, 48, 100, 52]],
	# two walls each way: on a field that wraps, 4 rooms with a 12-unit door in every wall (the edge doors wrap)
	"rooms": [[23, 6, 27, 44], [23, 56, 27, 94], [73, 6, 77, 44], [73, 56, 77, 94],
		[6, 23, 44, 27], [56, 23, 94, 27], [6, 73, 44, 77], [56, 73, 94, 77]],
}

var field: float
var rects: Array[PackedFloat64Array] = []    # the walls themselves
var hit_axis := 0             # of the last hit: 0 a left or right face, 1 a top or bottom one
var _x0 := PackedFloat64Array()              # and with their 8 copies each
var _y0 := PackedFloat64Array()
var _x1 := PackedFloat64Array()
var _y1 := PackedFloat64Array()


func _init(field_size: float, walls: Array) -> void:
	field = field_size
	for r: Variant in walls:
		var p := PackedFloat64Array(r)
		rects.append(p)
		for ox: float in [-field, 0.0, field]:
			for oy: float in [-field, 0.0, field]:
				_x0.append(p[0] + ox)
				_y0.append(p[1] + oy)
				_x1.append(p[2] + ox)
				_y1.append(p[3] + oy)


static func layout(name: String, field_size: float) -> Array:
	var k := field_size / LAYOUT_FIELD
	return LAYOUTS[name].map(func(r: Array) -> Array: return r.map(func(a: float) -> float: return a * k))


## n blocks with sides from `smallest` to `largest`, anywhere in the field.
static func random_layout(rng: RandomNumberGenerator, n: int, smallest: float, largest: float, field_size: float) -> Array:
	var out := []
	for i in n:
		var w := rng.randf_range(smallest, largest)
		var h := rng.randf_range(smallest, largest)
		var x := (field_size - w) * rng.randf()
		var y := (field_size - h) * rng.randf()
		out.append([x, y, x + w, y + h])
	return out


## How far along the path from (px, py) by (dx, dy) the first wall is: 0 to below 1, or INF for a clear path.
## Sliding along a face, touching a corner and ending exactly at a wall are not hits. A body of radius `size` is stopped
## when its edge reaches the wall (at a corner a little early: there the wall is taken as that much wider each way).
func hit(px: float, py: float, dx: float, dy: float, size := 0.0) -> float:
	var first := INF
	var left := minf(px, px + dx)
	var right := maxf(px, px + dx)
	var top := minf(py, py + dy)
	var bottom := maxf(py, py + dy)
	for i in _x0.size():
		var x0 := _x0[i] - size
		var x1 := _x1[i] + size
		var y0 := _y0[i] - size
		var y1 := _y1[i] + size
		if x0 >= right or x1 <= left or y0 >= bottom or y1 <= top:
			continue
		var in_x := -INF
		var in_y := -INF
		var out := 1.0
		if dx != 0.0:
			var a := (x0 - px) / dx
			var b := (x1 - px) / dx
			in_x = minf(a, b)
			out = minf(out, maxf(a, b))
		if dy != 0.0:
			var a := (y0 - py) / dy
			var b := (y1 - py) / dy
			in_y = minf(a, b)
			out = minf(out, maxf(a, b))
		var into := maxf(0.0, maxf(in_x, in_y))
		if into < out and into < first:
			first = into
			hit_axis = 0 if in_x > in_y else 1
	return first


## The share of the move that can be made: 1 if nothing is in the way, less than 1 if a wall blocks it.
func reach(px: float, py: float, dx: float, dy: float, size := 0.0) -> float:
	var t := hit(px, py, dx, dy, size)
	return 1.0 if t >= 1.0 else maxf(0.0, t - STOP_SHORT / sqrt(dx * dx + dy * dy))


## Is there a clear line from (px, py) to the point (dx, dy) away?
func sees(px: float, py: float, dx: float, dy: float) -> bool:
	return hit(px, py, dx, dy) >= 1.0


## Which of n directions, evenly all round from the east on, have a wall closer than this.
func whiskers(px: float, py: float, length: float, n := 8) -> Array[int]:
	var out: Array[int] = []
	for d in n:
		out.append(int(hit(px, py, length * cos(d * TAU / n), length * sin(d * TAU / n)) < 1.0))
	return out


## How far (px, py) is from the nearest wall: 0 inside one, INF where there are none.
func distance(px: float, py: float) -> float:
	var nearest := INF
	for i in _x0.size():
		var x := maxf(0.0, maxf(_x0[i] - px, px - _x1[i]))
		var y := maxf(0.0, maxf(_y0[i] - py, py - _y1[i]))
		nearest = minf(nearest, sqrt(x * x + y * y))
	return nearest


func inside(px: float, py: float, margin: float) -> bool:
	for i in _x0.size():
		if px > _x0[i] - margin and px < _x1[i] + margin and py > _y0[i] - margin and py < _y1[i] + margin:
			return true
	return false


## The first place `propose` offers that is clear of the walls by this margin.
func clear_place(margin: float, propose: Callable) -> PackedFloat64Array:
	for i in MAX_TRIES:
		var p: PackedFloat64Array = propose.call()
		if not inside(p[0], p[1], margin):
			return p
	push_error("no place clear of the walls")
	return propose.call()


# ---------------------------------------------------------------- the way around the walls

var _cells := 0               # the planner's grid: cells along a side
var _free := PackedByteArray()
var _to_goal := PackedFloat64Array()
var _goal := -1


## Divide the field into cells; those whose middle is within `margin` of a wall can't be walked through.
func map_out(cell: float, margin: float) -> void:
	_cells = maxi(1, int(field / cell))
	_goal = -1
	_free.resize(_cells * _cells)
	var h := field / _cells
	for i in _cells:
		for j in _cells:
			_free[i * _cells + j] = int(not inside(h * (0.5 + i), h * (0.5 + j), margin))


func _cell(x: float, y: float) -> int:
	var h := field / _cells
	return mini(_cells - 1, int(fposmod(x, field) / h)) * _cells + mini(_cells - 1, int(fposmod(y, field) / h))


## Work out every cell's distance to (x, y) along paths around the walls, in steps to the 8 neighbours. It depends only
## on the goal's cell, so nothing is done until that changes.
func plan_to(x: float, y: float) -> void:
	var goal := _cell(x, y)
	if goal == _goal:
		return
	_goal = goal
	var n := _cells
	var h := field / n
	_to_goal.resize(n * n)
	_to_goal.fill(INF)
	_to_goal[goal] = 0.0
	# cells whose distance has improved, first come first served, until none improves
	var todo := PackedInt32Array([goal])
	var waiting := PackedByteArray()
	waiting.resize(n * n)
	var at := 0
	while at < todo.size():
		var c := todo[at]
		at += 1
		waiting[c] = 0
		var d := _to_goal[c]
		var i := c / n
		var j := c % n
		for di in range(-1, 2):
			var row := (i + di + n) % n * n
			for dj in range(-1, 2):
				var to := row + (j + dj + n) % n
				var there := d + (h * sqrt(2.0) if di != 0 and dj != 0 else h)
				if _free[to] and there < _to_goal[to] - 1e-9:
					_to_goal[to] = there
					if not waiting[to]:
						waiting[to] = 1
						todo.append(to)


func distance_to_goal(x: float, y: float) -> float:
	return _to_goal[_cell(x, y)]
