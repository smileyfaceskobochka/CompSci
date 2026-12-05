#!/usr/bin/env bash
# Export a Logisim-evolution .circ circuit to PNG through Logisim's renderer.
#
#   ./tools/export_circ.sh input.circ output.png [scale] [printerView]
#
# scale: 2 = 200 %, printerView: true (clean print style) or false (canvas style).
# Requires logisim-evolution, a JDK and the Logisim jar.
set -euo pipefail

if [ "$#" -lt 2 ]; then
    echo "usage: $0 input.circ output.png [scale] [printerView]" >&2
    exit 2
fi

ROOT="$(cd "$(dirname "$0")" && pwd)"
JAR="${LOGISIM_JAR:-/usr/share/java/logisim-evolution/logisim-evolution.jar}"
if [ ! -f "$JAR" ]; then
    echo "Logisim jar not found: $JAR (set LOGISIM_JAR)" >&2
    exit 1
fi

BUILD="${TMPDIR:-/tmp}/opencode/circ_export"
mkdir -p "$BUILD/classes" "$BUILD/prefs" "$BUILD/prefs-system"

javac -cp "$JAR" -d "$BUILD/classes" \
    "$ROOT/circ_export/com/cburch/logisim/circuit/WireRepair.java" \
    "$ROOT/circ_export/CircExport.java"

# Load a temporary copy: Logisim creates a .autosave file next to the input,
# and we do not want that next to the user's .circ file.
INPUT="$(realpath "$1")"
OUTPUT="$(realpath -m "$2")"
cp "$INPUT" "$BUILD/input.circ"
rm -f "$BUILD/input.circ.autosave"

java -Xmx3g \
    -Djava.awt.headless=true \
    -Djava.util.prefs.userRoot="$BUILD/prefs" \
    -Djava.util.prefs.systemRoot="$BUILD/prefs-system" \
    -cp "$BUILD/classes:$JAR" \
    CircExport "$BUILD/input.circ" "$OUTPUT" "${3:-2}" "${4:-true}"

rm -f "$BUILD/input.circ.autosave"
