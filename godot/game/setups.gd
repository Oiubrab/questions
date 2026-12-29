## The start panel's memory (game.gd): what was last played, and set-ups saved under a name. A small JSON file in the player's own folder
## (--panel-file). A set-up is what the panel's boxes held, as text: setting -> text; "" for a brain's size is the brain's own number.
extends RefCounted

## Set-ups that are always there. They set the brains only and leave the world as it is.
const READY := {
	"Today's brain (100 × 204)": {},
	"Today's brain without a feeling (100 × 204)": {"feeling": "off"},
	"Today's brain, but shallow (5 × 204)": {"central-rows": "5"},
	"Colours mixed, finer eyes (100 × 108)": {"eye-receptors": "48", "cone-columns": "1", "pull-baseline": "off", "feeling": "off"},
	"Small brain (5 × 44)": {"central-rows": "5", "eye-receptors": "16", "cone-columns": "1", "pull-baseline": "off", "feeling": "off"},
}

var path := ""                # "": remembers nothing after the game is closed
var last := {}
var saved := {}
var unreadable := false       # the file is there but can't be read: it is left as it is, and nothing is written


func _init(file: String) -> void:
	path = file
	if path == "" or not FileAccess.file_exists(path):
		return
	var json := JSON.new()        # (JSON.parse_string would report a bad file as an error of the game)
	var read: Variant = json.data if json.parse(FileAccess.get_file_as_string(path)) == OK else null
	if read is Dictionary and read.get("last") is Dictionary and read.get("saved") is Dictionary:
		last = read["last"]
		saved = read["saved"]
	else:
		unreadable = true


## What went wrong, or "".
func write() -> String:
	if path == "":
		return ""
	if unreadable:
		return "%s can't be read, so nothing is saved: move it away first" % ProjectSettings.globalize_path(path)
	var f := FileAccess.open(path, FileAccess.WRITE)
	if f == null:
		return "can't write %s" % ProjectSettings.globalize_path(path)
	f.store_string(JSON.stringify({"last": last, "saved": saved}, "\t"))
	return ""


func save_as(name: String, what: Dictionary) -> String:
	saved[name] = what
	return write()


func delete(name: String) -> String:
	saved.erase(name)
	return write()


func remember(what: Dictionary) -> String:
	last = what
	return write()
