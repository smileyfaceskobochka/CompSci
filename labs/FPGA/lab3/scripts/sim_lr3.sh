#!/usr/bin/env bash
# Lab 3 (LR-3), variant 19: simulate the processor element.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build

iverilog -g2012 -o build/tb_pe.vvp \
    src/oa_cell.sv src/oa_matrix.sv src/pe_ctrl.sv src/pe_core.sv sim/tb_pe.sv

vvp build/tb_pe.vvp | tee build/tb_pe.log

python3 scripts/wave_svg.py build/pe_trace.csv docs/waveform.svg
echo "waveform: docs/waveform.svg"
