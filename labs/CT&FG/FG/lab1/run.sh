#!/usr/bin/env bash
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if ! command -v wine >/dev/null 2>&1; then
    echo "wine не найден. Установите wine или запустите GUI.exe на Windows." >&2
    exit 1
fi

cd "$here/Gram"

# GUI.exe — более новая сборка; Grammar.exe — тот же практикум.
if [ -f GUI.exe ]; then
    exec wine GUI.exe
else
    exec wine Grammar.exe
fi
