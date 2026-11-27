#!/usr/bin/env bash
# Lab 1 (LR-1) variant 4: simulate the computation cell exhaustively.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build
iverilog -g2012 -o build/tb_oa.vvp src/oa_cell.sv sim/tb_oa.sv
vvp build/tb_oa.vvp | tee build/tb_oa.log
python3 scripts/wave_svg.py build/oa_trace.csv docs/waveform.svg
echo "waveform: docs/waveform.svg"
