#!/usr/bin/env bash
# Launch the original VGU Delphi simulators under Wine with the Russian
# locale so that Wine selects ANSI codepage CP1251. Without this, Wine reports
# ACP=1252 and all Cyrillic UI strings look like mojibake.
#
# Usage:
#   ./tools/run-original-wine.sh muu [args...]
#   ./tools/run-original-wine.sh mou [args...]
#   ./tools/run-original-wine.sh mpr [args...]
#   ./tools/run-original-wine.sh /path/to/program.exe [args...]
#
# Environment:
#   FOCA_WINE_LANG   preferred locale (default ru_RU.UTF-8)
#   WINEPREFIX       Wine prefix (default ~/.wine)
#   WINE             wine binary (default wine)
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"   # labs/FundOfCompArch
FOCA="$ROOT/FOCA"

usage() {
    sed -n '2,15p' "$0" | sed 's/^# \{0,1\}//'
    exit 2
}

[ "$#" -ge 1 ] || usage

case "$1" in
    muu)  exe="$FOCA/УУ/muu.exe"; shift ;;
    mou)  exe="$FOCA/ОУ/mou.exe"; shift ;;
    mpr)  exe="$FOCA/ВУ/mpr.exe"; shift ;;
    *.exe|*.EXE) exe="$1"; shift ;;
    -h|--help) usage ;;
    *) echo "unknown target: $1" >&2; usage ;;
esac

[ -f "$exe" ] || { echo "not found: $exe" >&2; exit 1; }

# Wine derives the Windows ANSI codepage from the Unix locale. The Delphi
# binaries store Cyrillic as single-byte CP1251, so the locale must be Russian;
# CP1251 Unix locales do not work (Wine falls back to ACP=1252 there).
preferred="${FOCA_WINE_LANG:-ru_RU.UTF-8}"
lang=""
if command -v locale >/dev/null 2>&1; then
    lang="$(locale -a 2>/dev/null | grep -iE '^ru_RU\.utf-?8$' | head -n 1 || true)"
fi
if [ -z "$lang" ]; then
    lang="$preferred"
    echo "warning: ru_RU.UTF-8 is not installed; Wine may keep ACP=1252" >&2
    echo "         generate it with: localedef -i ru_RU -f UTF-8 ru_RU.UTF-8" >&2
    echo "         or set FOCA_WINE_LANG to an installed Russian locale" >&2
fi

export LANG="$lang"
export LC_ALL="$lang"
export LANGUAGE="${LANGUAGE:-ru_RU:ru}"
export WINEPREFIX="${WINEPREFIX:-$HOME/.wine}"
export WINEDEBUG="${WINEDEBUG:--all}"

echo "Wine: $exe" >&2
echo "LANG=$LANG WINEPREFIX=$WINEPREFIX" >&2
exec "${WINE:-wine}" "$exe" "$@"
