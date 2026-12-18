#!/usr/bin/env bash
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

if ! command -v wine >/dev/null 2>&1; then
    echo "wine не найден. Установите wine или запустите gram.exe на Windows." >&2
    exit 1
fi

cd "$here/Грамматики.2"
exec wine gram.exe
