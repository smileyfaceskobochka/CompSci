#!/usr/bin/env bash
# Lab 2 (LR-2) variant 19: exhaustive simulation of the 8x8 matrix.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build docs
iverilog -g2012 -s tb_lr2 -o build/tb_lr2.vvp \
    src/oa_cell.sv src/oa_matrix.sv sim/tb_lr2.sv
vvp build/tb_lr2.vvp | tee build/sim_lr2.log
python3 scripts/wave_svg.py build/matrix_trace.csv docs/waveform.svg
echo "waveform: docs/waveform.svg"
