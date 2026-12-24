#!/usr/bin/env bash
# Viewer plan G0.2 spike: start the stand-in q brain and the headless Godot world, run, print the timing summary.
# Run from the repo root:
#   scripts/godot/spike.sh [-p PORT] [-r TICK_RATE] [-n TICKS] [-o OUT_DIR] [-- BRAIN_FLAGS...]
# BRAIN_FLAGS go to q/programs/godot/spike_brain.q (e.g. --work-us 60000, or --work-from results/x/timing_log.csv).
set -euo pipefail

PORT=5100        # the brain's WebSocket port
RATE=20          # world ticks per second
TICKS=400        # ticks to run
OUT=results/godot_spike
while getopts "p:r:n:o:" opt; do
  case $opt in
    p) PORT=$OPTARG ;; r) RATE=$OPTARG ;; n) TICKS=$OPTARG ;; o) OUT=$OPTARG ;;
    *) echo "usage: $0 [-p PORT] [-r TICK_RATE] [-n TICKS] [-o OUT_DIR] [-- BRAIN_FLAGS...]" >&2; exit 2 ;;
  esac
done
shift $((OPTIND - 1)); [[ "${1:-}" == "--" ]] && shift
mkdir -p "$OUT"

{ echo "date: $(date -Is)"; grep -m1 "model name" /proc/cpuinfo; echo "cores: $(nproc)";
  echo "godot: $(godot --version)"; echo "load: $(cut -d' ' -f1-3 /proc/loadavg)"; } > "$OUT/machine.txt"

q q/programs/godot/spike_brain.q -p "$PORT" "$@" < /dev/null > "$OUT/brain.log" 2>&1 &
BRAIN=$!
trap 'kill $BRAIN 2>/dev/null || true' EXIT
for _ in $(seq 50); do grep -q listening "$OUT/brain.log" 2>/dev/null && break; sleep 0.1; done

godot --headless --path godot res://spike/spike.tscn -- --port "$PORT" --tick-rate "$RATE" --ticks "$TICKS" \
  --out "$(realpath "$OUT")/moves.csv" 2>&1 | grep -v "^Godot Engine" | tee "$OUT/world.log"
STATUS=${PIPESTATUS[0]}
wait $BRAIN 2>/dev/null || true
cat "$OUT/brain.log"
exit "$STATUS"
