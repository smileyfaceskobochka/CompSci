#!/usr/bin/env bash
# ЛР-1: сквозная симуляция (хост-протокол -> модель FT245R -> USBBridge ->
# ячейка) в ModelSim-Altera Starter, поставленном рядом с Quartus II 13.1.
# Требования: /home/$USER/altera/13.1/modelsim_ase (или путь ниже через MSI).
set -euo pipefail
cd "$(dirname "$0")/.."
ROOT="$PWD"

# --- поиск ModelSim -----------------------------------------------------------
MS=""
for c in /home/$USER/altera/13.1/modelsim_ase \
         /opt/altera/modelsim_ase \
         ~/altera/13.1/modelsim_ase; do
    [ -x "$c/bin/vsim" ] && MS="$c" && break
done
if [ -z "$MS" ]; then
    echo "error: modelsim_ase not found (~/$/altera или /opt)" >&2
    exit 1
fi
echo "ModelSim: $MS"
export LD_LIBRARY_PATH="$MS/linux_rh60:$MS/linux:${LD_LIBRARY_PATH:-}"

# --- библиотеки симуляции ------------------------------------------------------
BLD="$ROOT/build/sim"
rm -rf "$BLD"
mkdir -p "$BLD"
cp "$MS/modelsim.ini" "$BLD/modelsim.ini"
chmod +w "$BLD/modelsim.ini"
cd "$BLD"
export MODELSIM="$BLD/modelsim.ini"

"$MS/bin/vlib" work
"$MS/bin/vlib" lpm
"$MS/bin/vmap" lpm lpm

# LPM-мегафункции (счётчик состояний моста) из источников Quartus
Q11="$MS/../quartus/eda/sim_lib"
[ -f "$Q11/220model.vhd" ] || Q11="/home/$USER/altera/13.1/quartus/eda/sim_lib"
"$MS/bin/vcom" -work lpm "$Q11/220pack.vhd" "$Q11/220model.vhd" >/dev/null

# --- компиляция ----------------------------------------------------------------
"$MS/bin/vcom" -work work \
    "$ROOT/rtl/USB_RG8E.vhd" \
    "$ROOT/rtl/USB_MUX1x2.vhd" \
    "$ROOT/rtl/USB_MUX8x2.vhd" \
    "$ROOT/rtl/USB_MUX8x19.vhd" \
    "$ROOT/rtl/usb_dc3.vhd" \
    "$ROOT/rtl/USB_CT3.vhd" \
    "$ROOT/sim/USB_DC8_sim.vhd" \
    "$ROOT/rtl/USBBridge.vhd" \
    2>&1 | tee "$BLD/vcom.log" | grep -E "Error|Warning" || true
if ! grep -q "Compiling entity USBBridge" "$BLD/vcom.log"; then
    echo "error: компиляция VHDL не удалась, см. $BLD/vcom.log" >&2
    exit 1
fi

# проекта — AHDL .tdf, ModelSim не понимает; вместо него симуляционные
# VHDL-двойники (по одному файлу на src/*.sv) — ASE не смешивает языки.
"$MS/bin/vcom" -work work \
    "$ROOT/sim/pll1_sim.vhd" \
    "$ROOT/sim/oa_cell_sim.vhd" \
    "$ROOT/sim/lr1_top_sim.vhd" \
    "$ROOT/sim/tb_usb.vhd" \
    2>&1 | tee "$BLD/vcom_sim.log" | grep -E "Error|Warning" || true
if ! grep -q "Compiling entity tb_usb" "$BLD/vcom_sim.log"; then
    echo "error: компиляция тестового стенда не удалась, см. $BLD/vcom_sim.log" >&2
    exit 1
fi

# --- прогон ----------------------------------------------------------------------
"$MS/bin/vsim" -c -novopt tb_usb \
    -do "run -all; quit -f" \
    2>&1 | tee "$ROOT/build/sim_full.log"

if grep -q "SIM RESULT: PASS" "$ROOT/build/sim_full.log"; then
    echo "сквозная симуляция: OK"
else
    echo "сквозная симуляция: ОШИБКИ (см. build/sim_full.log)" >&2
    exit 1
fi
