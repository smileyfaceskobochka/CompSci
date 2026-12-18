# Lab 2 — homogeneous 8×8 matrix of logic cells (LR-2, variant 19)

Implementation of the second lab of the «Первый цикл лабораторных работ ПЛИС»
manual: an 8×8 matrix of homogeneous logic computation cells for the
miniDiLaB-CIII board (Cyclone III EP3C5E144C8N), variant 19, integrated with
the course USB bridge.

Report (Typst, Russian): [`docs/report.typ`](docs/report.typ)

Appendix Б of the report contains the full SystemVerilog listings
(`oa_cell.sv`, `oa_matrix.sv`, `lr2_top.sv`, `tb_lr2.sv`). The listings are
pulled in with Typst's `read()`, so they always match the files in `src/` and
`sim/`. Comments in the sources are in Russian.

```bash
# from the repository root
typst compile --root . labs/FPGA/lab2/docs/report.typ
```

## Task and variant

Variant 19 (Приложение Б):

```text
F(A,B,C,D) = D ∨ (¬C) ∧ (¬D) ∨ A ∨ B ∨ B ∧ D ∨ B ∧ B ∧ ¬C
```

After minimization:

```text
F = D ∨ ¬C ∨ B ∨ A
```

Mapping as in lab 1: `A → a`, `B → b`, `C → x`, `D → y`. The cell performs two
operations selected by the control inputs:

```text
operation 1:  c = x ∧ F = x ∧ (a ∨ b ∨ y)
operation 2:  d = y ∧ F = y
```

The matrix is homogeneous: cell `(i,j)` is the same `oa_cell` module and gets
`a = A[i]`, `b = B[j]`, `x = X`, `y = Y`. Results are reduced as
`out0[i] = OR_j c(i,j)` and `out1[j] = OR_i d(i,j)`.

## Project layout

| Path | Purpose |
|---|---|
| `src/oa_cell.sv` | Homogeneous computation cell (SystemVerilog) |
| `src/oa_matrix.sv` | Parametric 8×8 matrix built with `generate` loops |
| `src/lr2_top.sv` | Top level: PLL + USBBridge + matrix + LED indication |
| `rtl/` | Vendor RTL reused unchanged from lab 1: `USBBridge.vhd`, USB helper modules, `PLL1.tdf` (25 MHz → 1 MHz) |
| `sim/tb_lr2.sv` | Self-checking exhaustive testbench (16 cell vectors + 2^18 matrix vectors) |
| `scripts/sim_lr2.sh` | Simulation + timing-diagram generation |
| `scripts/wave_svg.py` | CSV → SVG timing diagram |
| `scripts/diagrams.py` | Generates `docs/fig_*.svg` (cell, matrix, structure) |
| `docs/report.typ` | Full lab report (Typst; schematics drawn internally with CeTZ) |
| `docs/waveform.svg` | Timing diagram of the matrix |
| `docs/fig_*.svg` | Legacy generated schematics (report draws them natively in Typst) |
| `docs/evidence/program.log` | `quartus_pgm` log from the flashed `lr2.sof` |
| `fpga/lr2.qpf`, `fpga/lr2.qsf` | Quartus II 13.1 project |
| `constraints/lr2_pins.qsf` | Pin assignments (same board pins as lab 1) |
| `docs/build.log` | Full Quartus compilation log |

## Quick start

Simulation and diagrams:

```bash
cd labs/FPGA/lab2
./scripts/sim_lr2.sh        # PASS: 16/16 cell vectors, 262144/262144 matrix vectors
python3 scripts/diagrams.py # docs/fig_*.svg
```

The exhaustive simulation takes about two minutes in Icarus Verilog because it
checks every one of the 2^18 `A`, `B`, `X`, `Y` combinations against a
per-cell behavioral reference.

Build in Quartus II 13.1:

```bash
source ../.env
cd fpga && quartus_sh --flow compile lr2
```

## Status

- Cell simulation: **PASS: 16/16** vectors.
- Matrix simulation: **PASS: 262144/262144** vectors (all 2^18 combinations).
- Quartus II 13.1 build: **0 errors**, 224 logic elements (4 %),
  174 combinational functions, 143 registers, 22 pins, 1 PLL;
  `fpga/output_files/lr2.sof` generated.
- Timing diagram generated from the simulation; report schematics are drawn
  internally in Typst/CeTZ (`docs/report.typ`, PDF `docs/report.pdf`, 18 pages).
- **On-board check: flashed.** `lr2.sof` was programmed on miniDiLaB-CIII via
  `USB-Blaster [3-1]`: `Configuration succeeded`, JTAG ID `0x020F10DD`,
  checksum `0x000B9786`, 0 errors (`docs/evidence/program.log`). Functional
  verification is the exhaustive simulation (16/16 cell vectors,
  262144/262144 matrix vectors); interactive SchemKP/CLI check on the stand has
  not been performed yet.

Known non-fatal warnings: `f_raw` in `oa_cell.sv` is intentionally kept for
traceability of the original formula and is not read by the minimized logic;
`led[2]` is unused; TimeQuest has no `.sdc` constraints file, so its timing
slack reports are not meaningful for this 1 MHz lab design.
