extends RefCounted
## How the mouse runs: the user's method from the first version of this project (byinheritance, KinematicBody2D.gd).
## It always runs forward along its heading, and three things shape the path, frame by frame:
##   turns    it draws a strength (left or right) and a length in frames, and eases into and out of that turn along a
##            bell curve; then it draws the next. Long turns curl right round, short ones are a twitch.
##   sway     underneath, the heading drifts slowly one way, then the other.
##   nerves   the nearer the cat, the faster it runs: nerve / distance, up to a top speed. It doesn't steer away.
## One of these per mouse; the world owns the position and moves it.
## The old code read a turn's place on its curve from a counter shared by all turns, so most turns began part-way along
## the curve, with a jerk. Here every turn starts at its beginning.

# Settings (defaults and meanings in settings.gd)
var turn: float            # radians a frame at the top of the strongest turn
var turn_frames: int
var sway: float            # radians a frame
var sway_frames: int
var nerve: float
var max_speed: float

var heading: float
var _strength := 0.0       # of the current turn: -1 hard left .. 1 hard right
var _length := 0           # of the current turn, in frames
var _at := 0.0             # how far into it
var _swayed := 0.0         # how far into the sway


func _init(cfg: Dictionary, rng: RandomNumberGenerator) -> void:
	turn = deg_to_rad(cfg["mouse-turn-deg"])
	turn_frames = cfg["mouse-turn-frames"]
	sway = deg_to_rad(cfg["mouse-sway-deg"])
	sway_frames = cfg["mouse-sway-frames"]
	nerve = cfg["mouse-nerve"]
	max_speed = cfg["mouse-max-speed"]
	born(rng)


## A new mouse faces anywhere.
func born(rng: RandomNumberGenerator) -> void:
	heading = rng.randf() * TAU
	_at = 0.0
	_length = 0


## Turn and sway for this many frames (at most one: fine world ticks are part of a frame long).
func steer(rng: RandomNumberGenerator, frames := 1.0) -> void:
	if _at >= _length:
		_strength = rng.randf_range(-1.0, 1.0)
		_length = rng.randi_range(1, turn_frames)
		_at = 0.0
	# the bell is centred on the turn, and an eighth of its length wide
	var g := (_at - _length / 2.0) / (_length / 8.0)
	heading += turn * _strength * exp(-g * g) * frames
	_at += frames
	_swayed = fmod(_swayed + frames, sway_frames)
	heading += (sway if _swayed > sway_frames / 2.0 else -sway) * frames


## Units a second, with the cat this far away.
func speed(cat_distance: float) -> float:
	return minf(max_speed, nerve / maxf(cat_distance, 1e-6))
