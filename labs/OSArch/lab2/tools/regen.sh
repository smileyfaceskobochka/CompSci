#!/usr/bin/env bash
# Перегенерировать results.typ из файла задания программной модели.
#
#   ./tools/regen.sh [файл задания]
#
# Файл задания по умолчанию берётся из стандартной папки QStandardPaths
# (на Linux это $XDG_RUNTIME_DIR/dispatcher.json, иначе /tmp/dispatcher.json).
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
lab="$(dirname "$here")"

task="${1:-${XDG_RUNTIME_DIR:-/tmp}/dispatcher.json}"

if [[ ! -f "$task" ]]; then
  echo "файл задания не найден: $task" >&2
  echo "укажите его первым аргументом" >&2
  exit 1
fi

solver="$lab/code/build/labsolver"
if [[ ! -x "$solver" ]]; then
  echo "не собран labsolver. Соберите его:" >&2
  echo "  cd $lab/code && g++ -std=c++20 -O2 labsolver.cpp -o build/labsolver \\" >&2
  echo "    -I schedulers -I 3rdparty -I build -I /usr/include/botan-3 \\" >&2
  echo "    -isystem /usr/include/qt -isystem /usr/include/qt/QtCore -fPIC" >&2
  exit 1
fi

tmp="$(mktemp)"
trap 'rm -f "$tmp"' EXIT

"$solver" "$task" "$tmp"
python3 "$here/gen_results.py" "$tmp" "$lab/results.typ"

echo
echo "готово: $lab/results.typ"
echo "сборка отчёта:"
echo "  cd $lab/../../.. && typst compile --root . labs/OSArch/lab2/report.typ"
