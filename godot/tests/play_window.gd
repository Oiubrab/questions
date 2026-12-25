extends SceneTree
## Plays the game in a real window with real key events, and saves a picture at each stage (viewer plan G2.7).
## Needs a display; about 15 s. Leave the keyboard alone while it runs: the window must keep the focus.
##   godot --path godot --script res://tests/play_window.gd -- --out-dir DIR --seed 3 --speed 8     pictures go to DIR

const Settings := preload("res://game/settings.gd")
var game: Node
var dir := ""


func _init() -> void:
	dir = Settings.parse(OS.get_cmdline_user_args())["out-dir"]
	DirAccess.make_dir_recursive_absolute(dir)
	game = load("res://game/game.tscn").instantiate()
	root.add_child(game)
	_play()


func wait(s: float) -> void:
	await create_timer(s).timeout


func key(k: Key, down: bool) -> void:
	var e := InputEventKey.new()
	e.keycode = k
	e.physical_keycode = k
	e.pressed = down
	Input.parse_input_event(e)


func tap(k: Key) -> void:
	key(k, true)
	await process_frame
	key(k, false)
	await process_frame


func shot(name: String) -> void:
	await RenderingServer.frame_post_draw
	root.get_texture().get_image().save_png(dir.path_join(name + ".png"))
	var v: Dictionary = game.sim.view() if game.sim != null else {}
	print(name, "  focus=", root.has_focus(), "  ", "" if v.is_empty() else "tick %d person %s paused %s speed %s status %s" % [v["tick"], v["person"], v["paused"], v["speed"], v["status"]])


func _play() -> void:
	await wait(1.0)
	await shot("1_panel")
	var r: Rect2 = game.panel.get_global_rect()
	var fits: bool = Rect2(Vector2.ZERO, root.get_visible_rect().size).encloses(r) and r.size.y > 200
	print("start panel ", r, "" if fits else "  FAIL: it doesn't fit the screen")
	if not fits:
		quit(1)
		return
	await tap(KEY_ENTER)
	await wait(4.0)
	await shot("2_brain")
	await tap(KEY_K)
	key(KEY_RIGHT, true)
	key(KEY_DOWN, true)
	await wait(1.0)
	await shot("3_person_southeast")
	key(KEY_RIGHT, false)
	key(KEY_DOWN, false)
	await tap(KEY_K)
	await wait(0.5)
	await tap(KEY_SPACE)
	await wait(0.3)
	await shot("4_paused")
	await tap(KEY_SPACE)
	await tap(KEY_MINUS)
	await tap(KEY_F)
	await wait(1.0)
	await shot("5_focus_slower")
	await tap(KEY_B)
	await wait(1.5)
	await shot("5b_brain_view")
	await tap(KEY_M)
	await wait(1.5)
	await shot("5c_brain_slow_motion")
	await tap(KEY_B)
	await tap(KEY_ESCAPE)
	await wait(1.5)
	await shot("6_over")
	game.again.pressed.emit()          # G5.2: the run just played, from the start, with its timeline
	await wait(1.0)
	await tap(KEY_RIGHT)
	await tap(KEY_RIGHT)
	await tap(KEY_N)
	await wait(0.5)
	await shot("6b_watched_again")
	await tap(KEY_ESCAPE)
	await wait(0.5)
	await tap(KEY_ENTER)
	await wait(3.0)
	await shot("7_again")
	root.close_requested.emit()
	game._notification(Node.NOTIFICATION_WM_CLOSE_REQUEST)
