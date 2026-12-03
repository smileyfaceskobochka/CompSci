#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# program.sh - program the miniDiLaB-CIII FPGA with the LR-1 bitstream.
#
# The board has two jumper groups (TYPE and MODE) that select who owns the
# FT245R USB chip:
#
#   state (a) "BLASTER"  : TYPE shorted, MODE on the pair nearest the USB jack
#                          -> the on-board CPLD acts as USB-Blaster, JTAG works,
#                             the FPGA can be programmed.
#   state (b) "INTERFACE": TYPE on one pin only (open), MODE on the far pair
#                          -> the FT245R is wired to the FPGA, the USBBridge
#                             answers on the SchemKP protocol.
#
# Programming is only possible in state (a), so this script verifies that the
# JTAG chain is alive *before* touching the device, and then verifies that the
# configuration really landed.  With --probe it also tells you whether the
# board is currently in state (b) and the bridge answers.
#
# NOTE: the FPGA is configured in SRAM.  The RESET button on the board wipes
# that configuration ("сбросить текущую конфигурацию ПЛИС"), so after pressing
# RESET the bitstream must be loaded again.
#
# Usage:
#   ./scripts/program.sh            # check jumpers + program + verify
#   ./scripts/program.sh --build    # recompile first, then program
#   ./scripts/program.sh --probe    # only check the current state (no programming)
#   ./scripts/program.sh --force    # skip the jumper check
# -----------------------------------------------------------------------------
set -euo pipefail

cd "$(dirname "$0")/.."
ROOT=$(pwd)
mkdir -p "$ROOT/build"
SOF="$ROOT/fpga/output_files/lr1.sof"
DEVICE_ID="020F10DD"          # EP3C5E144C8N
CABLE="USB-Blaster"

BUILD=0
PROBE_ONLY=0
FORCE=0
for arg in "$@"; do
    case "$arg" in
        --build)  BUILD=1 ;;
        --probe)  PROBE_ONLY=1 ;;
        --force)  FORCE=1 ;;
        -h|--help) sed -n '2,28p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
        *) echo "unknown option: $arg (try --help)" >&2; exit 2 ;;
    esac
done

ok()   { printf '  [ OK ] %s\n' "$*"; }
info() { printf '  [ .. ] %s\n' "$*"; }
warn() { printf '  [WARN] %s\n' "$*"; }
fail() { printf '  [FAIL] %s\n' "$*"; }

hr() { printf '%s\n' "-------------------------------------------------------------"; }

# --- 0. toolchain ------------------------------------------------------------
hr; echo "0. Toolchain"
if [ -f "$ROOT/../.env" ]; then
    # shellcheck disable=SC1091
    source "$ROOT/../.env"
fi
if ! command -v quartus_pgm >/dev/null 2>&1; then
    fail "quartus_pgm not in PATH - source the Quartus environment first"
    echo "        source $(cd "$ROOT/.." && pwd)/.env"
    exit 1
fi
ok "quartus_pgm: $(command -v quartus_pgm)"

if [ "$PROBE_ONLY" -eq 0 ] && [ "$BUILD" -eq 1 ]; then
    hr; echo "1. Build (quartus_sh --flow compile lr1)"
    ( cd "$ROOT/fpga" && quartus_sh --flow compile lr1 > "$ROOT/build/compile.log" 2>&1 ) \
        && ok "compile finished (build/compile.log)" \
        || { fail "compile failed, see build/compile.log"; exit 1; }
fi

if [ "$PROBE_ONLY" -eq 0 ]; then
    hr; echo "2. Bitstream"
    if [ ! -f "$SOF" ]; then
        fail "missing $SOF - run: ./scripts/program.sh --build"
        exit 1
    fi
    ok "$(basename "$SOF"), $(stat -c %s "$SOF") bytes, $(stat -c %y "$SOF" | cut -d. -f1)"
fi

# --- jumper / chain diagnostics ---------------------------------------------
# Returns 0 when the USB-Blaster chain is usable (state a).
check_chain() {
    local out rc=0
    out=$(timeout 25 jtagconfig 2>&1) || rc=$?

    if grep -q "$DEVICE_ID" <<<"$out"; then
        ok "JTAG chain alive: $DEVICE_ID (EP3C5E144C8N)"
        return 0
    fi

    fail "JTAG chain is NOT available"
    if grep -qi "Insufficient port permissions" <<<"$out"; then
        echo "        the USB device is there but not accessible by this user."
        echo "        install the Altera udev rule and re-plug the cable:"
        echo "          sudo cp \$(dirname \$(command -v jtagconfig))/../bin/../linux/udev/*.rules /etc/udev/rules.d/"
        echo "        (or simply run: sudo udevadm control --reload && sudo udevadm trigger)"
    elif ! lsusb 2>/dev/null | grep -qiE '09fb:6001|0403:6001'; then
        echo "        no FT245R on the bus (09fb:6001 / 0403:6001)."
        echo "        -> check the USB cable, and that the MODE jumper is NOT on the far pair."
    else
        echo "        FT245R enumerates, but the chain does not answer."
        echo "        -> the TYPE jumper is probably open: fit it on BOTH pins."
    fi
    echo
    echo "  Jumper states of the board:"
    echo "    (a) BLASTER   : TYPE = both pins shorted,"
    echo "                    MODE = pair NEAREST the USB jack      <- needed here"
    echo "    (b) INTERFACE : TYPE = on one pin only (open),"
    echo "                    MODE = pair FARTHEST from the USB jack"
    echo "  See docs/jumpers.md for the picture."
    return 1
}

if [ "$PROBE_ONLY" -eq 0 ]; then
    hr; echo "3. Jumper / JTAG check (must be state (a))"
    if ! check_chain; then
        if [ "$FORCE" -eq 1 ]; then
            warn "--force given, trying to program anyway"
        else
            fail "refusing to program; fit the jumpers into state (a) and retry"
            exit 3
        fi
    fi

    # --- program -------------------------------------------------------------
    hr; echo "4. Programming"
    log="$ROOT/build/program.log"
    mkdir -p "$ROOT/build"
    if timeout 180 quartus_pgm -c "$CABLE" -m JTAG -o "p;$SOF" > "$log" 2>&1; then
        grep -E '209017|209007|209011' "$log" | sed 's/^Info ([0-9]*)//; s/^/        /'
        ok "configuration succeeded"
    else
        fail "quartus_pgm failed"
        tail -20 "$log" | sed 's/^/        /'
        exit 4
    fi
    cp "$log" "$ROOT/docs/program.log"
fi

# --- bridge probe ------------------------------------------------------------
hr; echo "5. USBBridge probe (only possible in state (b))"
# The host tool is a separate repository (schemkp-gui); it is not vendored
# here. Resolve it via SCHEMKP_GUI, a sibling checkout, or PATH.
resolve_gui() {
    if [ -n "${SCHEMKP_GUI:-}" ] && [ -x "$SCHEMKP_GUI" ]; then
        printf '%s\n' "$SCHEMKP_GUI"
        return 0
    fi
    local c
    for c in "$ROOT/../../../../schemkp-gui/target/release/schemkp-gui" \
             "$ROOT/../../schemkp-gui/target/release/schemkp-gui" \
             "$(command -v schemkp-gui 2>/dev/null || true)"; do
        [ -n "$c" ] && [ -x "$c" ] && { printf '%s\n' "$c"; return 0; }
    done
    return 1
}
GUI=$(resolve_gui || true)
if [ -z "$GUI" ]; then
    warn "schemkp-gui is not found, skipping the bridge probe"
    warn "build the separate schemkp-gui project and set SCHEMKP_GUI to its binary"
    exit 0
fi

# The JTAG chain is the discriminator between the two jumper states:
#   chain alive  -> the CPLD owns the FT245R -> state (a)
#   chain dead   -> the FPGA owns the FT245R -> state (b)
chain=0
chain_out=$(timeout 25 jtagconfig 2>&1) || true
grep -q "$DEVICE_ID" <<<"$chain_out" && chain=1

set +e
probe=$(timeout 30 "$GUI" --status 2>&1)
prc=$?
set -e

if [ "$prc" -eq 0 ]; then
    ok "bridge answers - state (b), interface mode is working"
    echo "$probe" | sed 's/^/        /'
    echo "        Full on-board check:  $GUI --cell-test"
    exit 0
fi

if [ "$chain" -eq 1 ]; then
    warn "board is in state (a): the JTAG chain answers, the FT245R belongs to the CPLD"
    if [ "$PROBE_ONLY" -eq 0 ]; then
        echo "        The bitstream is loaded.  Now move the jumpers to state (b):"
        echo "          * MODE -> pair farthest from the USB jack"
        echo "          * TYPE -> onto ONE pin only (do not lose it)"
        echo "        then run:  ./scripts/program.sh --probe"
        echo "        Do NOT press RESET - it erases the SRAM configuration."
        exit 0
    fi
    echo "        Move the jumpers to state (b) and run this again."
    exit 6
fi

# Chain is dead and the bridge is silent.  The FT245R is a separate USB device,
# so its presence on the bus tells the two possible causes apart.
fail "state (b) detected (no JTAG chain), but the bridge is silent"
if lsusb 2>/dev/null | grep -qiE '09fb:6001|0403:6001'; then
    echo "        The FT245R is on the USB bus: the cable and the USB port are fine."
    echo "        The FPGA does not answer on it.  In order of likelihood:"
    echo "          1) the FPGA has no valid configuration (RESET pressed or the"
    echo "             board was re-plugged) - the SRAM configuration is volatile;"
    echo "          2) the MODE jumper is still on the pair NEAREST the USB jack,"
    echo "             so the FT245R FIFO bus still belongs to the USB-Blaster CPLD."
else
    echo "        The FT245R is not on the USB bus at all: check the USB cable"
    echo "        and that the board is powered (the POWER LED must be lit)."
fi
echo "        Recovery sequence:"
echo "          1. jumpers to state (a): TYPE on both pins, MODE on the near pair;"
echo "          2. ./scripts/program.sh        (must print 'configuration succeeded');"
echo "          3. TYPE onto ONE pin, MODE to the far pair - do NOT press RESET;"
echo "          4. ./scripts/program.sh --probe"
exit 5
