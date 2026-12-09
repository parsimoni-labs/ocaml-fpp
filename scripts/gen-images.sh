#!/bin/sh
# Writes images/T.json, the fprime-visual JSON of each topology T of the
# MirageOS examples, and images/T.png, a screenshot of it in fprime-visual.
# Run from the root of the repository, with fprime-visual, Node and
# Playwright installed:
#
#   ./scripts/gen-images.sh [TOPOLOGY ...]
#
# With no argument, it does every topology.

set -eu

MIRAGE="examples/mirage"
FILES=$(find "$MIRAGE" -name '*.fpp' | sort)
OUTDIR="images"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

mkdir -p "$OUTDIR"

if [ $# -ge 1 ]; then
  topos="$*"
else
  topos=$(grep -h '^topology ' $FILES | sed 's/topology \([^ ]*\).*/\1/')
fi

for topo in $topos; do
  echo "  $topo.json"
  dune exec -- ofpp fpv --topology "$topo" -o "$OUTDIR/$topo.json" $FILES
done

ABSDIR="$(cd "$OUTDIR" && pwd)"
FOLDER="$(basename "$ABSDIR")"

PORT=$((10000 + RANDOM % 50000))

fprime-visual --source-dir "$ABSDIR" --gui-port "$PORT" &
FPV_PID=$!

cleanup() {
  kill "$FPV_PID" 2>/dev/null || true
  wait "$FPV_PID" 2>/dev/null || true
}
trap cleanup EXIT

echo "Waiting for fprime-visual on port $PORT..."
attempts=0
while ! curl -s -o /dev/null "http://localhost:$PORT/" 2>/dev/null; do
  attempts=$((attempts + 1))
  if [ "$attempts" -ge 30 ]; then
    echo "ERROR: fprime-visual did not start after 30 seconds" >&2
    exit 1
  fi
  sleep 1
done

# fprime-visual draws nothing for a topology with no connections.
screenshot_topos=""
for topo in $topos; do
  if python3 -c "import json,sys; d=json.load(open(sys.argv[1])); sys.exit(0 if d.get('connections') else 1)" "$OUTDIR/$topo.json" 2>/dev/null; then
    screenshot_topos="$screenshot_topos $topo"
  else
    echo "  $topo: no connections, skipping screenshot"
  fi
done

echo "Taking screenshots..."
if [ -n "$screenshot_topos" ]; then
  node "$SCRIPT_DIR/screenshot-topologies.js" "$PORT" "$FOLDER" "$OUTDIR" $screenshot_topos
fi

echo "Done. Output in $OUTDIR/"
