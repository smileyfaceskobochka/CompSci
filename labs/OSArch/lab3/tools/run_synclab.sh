#!/usr/bin/env bash
# Run SyncLab VS12 (Wine) on an X display and solve all 7 tasks, leaving the
# window open and interactive.
#
#   ./run_synclab.sh [MISTAKES] [DISPLAY] [SEED]
#   ./run_synclab.sh --mistakes=5 --display=:1 --seed=12345
#
#   MISTAKES   number of deliberate wrong submissions, randomly spread over the
#              whole run (default 0)
#   DISPLAY    X display to use (default: $DISPLAY, else :1)
#   SEED       optional RNG seed for a reproducible mistake pattern
#
# Environment:
#   KEEP=1          reuse an already-running SyncLab instead of restarting it
#   MISTAKE_SEED=N  same as the SEED argument
#
# Requires: wine with .NET Framework 4.8 in its prefix (winetricks -q dotnet48).
set -u

HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(dirname "$HERE")"                       # lab3
EXE="$ROOT/syn_pr/SyncLab VS12.exe"
SOLVER="$HERE/solve_synclab.exe"
LOG="$HERE/solve_synclab.log"

MISTAKES=0
DISPLAY_ARG=""
SEED="${MISTAKE_SEED:-}"
numeric_count=0
for arg in "$@"; do
    case "$arg" in
        --mistakes=*) MISTAKES="${arg#*=}" ;;
        --display=*)  DISPLAY_ARG="${arg#*=}" ;;
        --seed=*)     SEED="${arg#*=}" ;;
        :*)
            if [ -z "$DISPLAY_ARG" ]; then DISPLAY_ARG="$arg"; else SEED="$arg"; fi
            ;;
        *)
            if [[ "$arg" =~ ^[0-9]+$ ]]; then
                numeric_count=$((numeric_count + 1))
                if [ "$numeric_count" -eq 1 ]; then
                    MISTAKES="$arg"
                elif [ -z "$DISPLAY_ARG" ]; then
                    DISPLAY_ARG=":$arg"
                else
                    SEED="$arg"
                fi
            else
                echo "warning: ignoring unrecognized argument '$arg'" >&2
            fi
            ;;
    esac
done
[[ "$MISTAKES" =~ ^[0-9]+$ ]] || MISTAKES=0
if [ -n "$SEED" ] && ! [[ "$SEED" =~ ^[0-9]+$ ]]; then
    echo "warning: seed '$SEED' is not numeric, using a random seed" >&2
    SEED=""
fi
export DISPLAY="${DISPLAY_ARG:-${DISPLAY:-:1}}"

# Software GL avoids the Wine/Xwayland GPU freeze.
export LIBGL_ALWAYS_SOFTWARE=1
export WINEDEBUG="${WINEDEBUG:--all}"

die() { echo "error: $*" >&2; exit 1; }

# One launcher at a time; two solvers sharing the UI race each other.
exec 9>"$HERE/.run_synclab.lock"
flock -n 9 || die "another run_synclab.sh is already running"

command -v wine >/dev/null 2>&1 || die "wine not found"
[ -f "$EXE" ]    || die "missing: $EXE"
[ -f "$SOLVER" ] || die "missing: $SOLVER"
echo "display=$DISPLAY mistakes=$MISTAKES seed=${SEED:-auto}"

# --- Hyprland helpers (best effort; works for XWayland windows) ---------------
hypr_sig=""
if command -v hyprctl >/dev/null 2>&1; then
    hypr_sig=$(basename "$(ls -d /run/user/$(id -u)/hypr/*/ 2>/dev/null | head -n1)" 2>/dev/null)
fi
hypr_addr() {
    [ -n "$hypr_sig" ] || return 0
    HYPRLAND_INSTANCE_SIGNATURE="$hypr_sig" hyprctl clients -j 2>/dev/null \
        | python3 -c "import sys,json;d=json.load(sys.stdin);print(next((c['address'] for c in d if 'synclab' in str(c.get('class','')).lower()),''))" 2>/dev/null
}
focus_synclab() {
    [ -n "$hypr_sig" ] || return 0
    # Hyprland 0.57+ with lua config uses lua dispatchers; older uses focuswindow.
    HYPRLAND_INSTANCE_SIGNATURE="$hypr_sig" hyprctl dispatch \
        'hl.dsp.focus({ window = "class:synclab vs12.exe" })' >/dev/null 2>&1
    HYPRLAND_INSTANCE_SIGNATURE="$hypr_sig" hyprctl dispatch \
        focuswindow "class:synclab vs12.exe" >/dev/null 2>&1
    return 0
}

# --- Clean up a stale solver/app (an interrupted solver can hang the UI) -----
if [ "${KEEP:-0}" != "1" ]; then
    if pgrep -f '[s]olve_synclab.exe' >/dev/null 2>&1 || pgrep -f '[S]yncLab VS12.exe' >/dev/null 2>&1; then
        echo "closing previous solver/app instance..."
        pkill -f '[s]olve_synclab.exe' 2>/dev/null
        pkill -f '[S]yncLab VS12.exe' 2>/dev/null
        sleep 2
        pkill -9 -f '[s]olve_synclab.exe' 2>/dev/null
        pkill -9 -f '[S]yncLab VS12.exe' 2>/dev/null
        wineserver -k >/dev/null 2>&1 || true
        sleep 2
    fi
fi

# --- Start a fresh normal (non-virtual-desktop) instance ---------------------
if ! pgrep -f '[S]yncLab VS12.exe' >/dev/null 2>&1; then
    ( cd "$ROOT/syn_pr" && setsid env DISPLAY="$DISPLAY" LIBGL_ALWAYS_SOFTWARE=1 WINEDEBUG="$WINEDEBUG" \
        wine "SyncLab VS12.exe" >/tmp/synclab_app.log 2>&1 </dev/null & )
    echo "starting SyncLab on $DISPLAY, waiting for its window..."
fi

# --- Wait for the window (up to ~30 s) ---------------------------------------
ready=0
for i in $(seq 1 30); do
    sleep 1
    if [ -n "$hypr_sig" ]; then
        [ -n "$(hypr_addr)" ] && { ready=1; break; }
    else
        [ "$i" -ge 12 ] && { ready=1; break; }
    fi
done
[ "$ready" = "1" ] || die "SyncLab window did not appear (see /tmp/synclab_app.log)"

# --- Solve (retry only if the app is still alive) ---------------------------
injected_so_far() {
    [ -f "$LOG" ] || { echo 0; return; }
    local n
    n=$(grep -ao 'mistakes injected: [0-9]\+' "$LOG" 2>/dev/null | tail -n1 | grep -ao '[0-9]\+$')
    echo "${n:-0}"
}
remaining=$MISTAKES
rc=1
for attempt in 1 2 3; do
    solver_args=("$LOG" "$remaining")
    [ -n "$SEED" ] && solver_args+=("$SEED")
    DISPLAY="$DISPLAY" LIBGL_ALWAYS_SOFTWARE=1 WINEDEBUG="$WINEDEBUG" \
        wine "$SOLVER" "${solver_args[@]}"
    rc=$?
    [ "$rc" = "0" ] && break
    if ! pgrep -f '[S]yncLab VS12.exe' >/dev/null 2>&1; then
        die "SyncLab exited while the solver was running (rc=$rc); see /tmp/synclab_app.log"
    fi
    if [ "$rc" = "3" ]; then die "another solver is already running"; fi
    remaining=$(( MISTAKES - $(injected_so_far) ))
    [ "$remaining" -lt 0 ] && remaining=0
    echo "solver attempt $attempt failed (rc=$rc), retrying in 5 s with $remaining mistake(s)..."
    sleep 5
done
[ "$rc" = "0" ] || die "solver failed; see $LOG"

# --- Bring the window back to the foreground --------------------------------
focus_synclab

echo "done. log: $LOG"
echo "SyncLab window is open on $DISPLAY and should be interactive."
