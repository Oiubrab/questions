#!/usr/bin/env bash
# Run every q/tests/test_*.q from the repo root, several at a time; exit non-zero if any fails.
# Each file writes only to its own results/_test_* directory, so they don't disturb each other. Output is printed file
# by file, in name order. TEST_TIMEOUT_S (240) is the limit for each file: a game that fails to start would wait for ever. JOBS sets how many run at once (default: half the cores, so the live brains and worlds some of them run aren't starved).
set -u
cd "$(dirname "$0")/../.." || exit 2
JOBS=${JOBS:-$(( ($(nproc) + 1) / 2 ))}
OUT=$(mktemp -d); trap 'rm -rf "$OUT"' EXIT
export OUT
printf '%s\n' q/tests/test_*.q | xargs -P "$JOBS" -I{} bash -c \
  'n=$(basename {}); timeout "${TEST_TIMEOUT_S:-240}" q {} < /dev/null > "$OUT/$n.log" 2>&1; echo $? > "$OUT/$n.status"'
status=0
for t in q/tests/test_*.q; do
  n=$(basename "$t"); cat "$OUT/$n.log"
  if [ "$(cat "$OUT/$n.status" 2>/dev/null)" != 0 ]; then
    echo "FAILED: $t"
    status=1
  fi
done
[ $status -eq 0 ] && echo "ALL TESTS PASSED"
exit $status
