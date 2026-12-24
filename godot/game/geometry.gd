extends RefCounted
## Geometry of the wrapped field, as in q/modules/world/vision.q (tests: godot/tests/run_tests.gd).
## Coordinates are plain floats (64-bit), not Vector2 (32-bit), so both worlds do the same arithmetic.
## Directions and vision slices are in angle order: 0 E, 1 SE, 2 S, 3 SW, 4 W, 5 NW, 6 N, 7 NE (y points down).

## A move of one unit count along each direction. Diagonals are longer, as in q (moveDirCol / moveDirRow).
const DIR_X: Array[int] = [1, 1, 0, -1, -1, -1, 0, 1]
const DIR_Y: Array[int] = [0, 1, 1, 1, 0, -1, -1, -1]
const DIR_NAMES: Array[String] = ["E", "SE", "S", "SW", "W", "NW", "N", "NE"]


## The shortest way from a to b along one axis of a field that wraps.
static func delta(a: float, b: float, field: float) -> float:
	var d := b - a
	return d - field * floorf(0.5 + d / field)


static func wrap(a: float, field: float) -> float:
	return fposmod(a, field)


## Which of n equal slices the direction (dx, dy) falls in; -1 when there is no direction.
static func slice(dx: float, dy: float, n: int) -> int:
	if absf(dx) < 0.0001 and absf(dy) < 0.0001:
		return -1
	return int(floorf(fposmod(atan2(dy, dx), TAU) / (TAU / n))) % n


## The closest a path from (0, 0) to (px, py) comes to the point (mx, my).
static func path_distance(px: float, py: float, mx: float, my: float) -> float:
	var len2 := px * px + py * py
	if len2 < 1e-8:
		return sqrt(mx * mx + my * my)
	var t := clampf((mx * px + my * py) / len2, 0.0, 1.0)
	var ex := mx - t * px
	var ey := my - t * py
	return sqrt(ex * ex + ey * ey)


## Cosine of the angle between two vectors; NAN if either has no length.
static func cosine(ax: float, ay: float, bx: float, by: float) -> float:
	var la := sqrt(ax * ax + ay * ay)
	var lb := sqrt(bx * bx + by * by)
	return NAN if la == 0.0 or lb == 0.0 else (ax * bx + ay * by) / (la * lb)
