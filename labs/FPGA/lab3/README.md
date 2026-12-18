# Lab 3 — processor element on an 8×8 homogeneous cell matrix (LR-3, variant 19)

Third lab of the «Первый цикл лабораторных работ ПЛИС» manual: a processor
element (ПЭ) built from the 8×8 matrix of homogeneous logical computation
cells, with input/output registers, a finite-state control unit and the
`ZF` / `CF` flags. Target board: miniDiLaB-CIII (Cyclone III EP3C5E144C8N).

Report (Typst, Russian): [`docs/report.typ`](docs/report.typ)

Appendix Б of the report contains the full SystemVerilog listings
(`oa_cell.sv`, `oa_matrix.sv`, `pe_ctrl.sv`, `pe_core.sv`, `lr3_top.sv`,
`tb_pe.sv`). The listings are pulled in with Typst's `read()`, so they always
match the files in `src/` and `sim/`. Comments in the sources are in Russian.

```bash
# from the repository root
typst compile --root . labs/FPGA/lab3/docs/report.typ
```

## Variant 19

```text
F(A,B,C,D) = D ∨ (¬C) ∧ (¬D) ∨ A ∨ B ∨ B ∧ D ∨ B ∧ B ∧ ¬C
```

After minimization:

```text
F = A ∨ B ∨ ¬C ∨ D          (mapping A→a, B→b, C→x, D→y)
F = a ∨ b ∨ ¬x ∨ y
cell:  c = x ∧ F,   d = y ∧ F
```

Matrix 8×8: cell `(i,j)` gets `a = A[i]`, `b = B[j]`, `x = X`, `y = Y`;

```text
out0[i] = OR_j c(i,j),   out1[j] = OR_i d(i,j)
```

## Project layout

| Path | Purpose |
|---|---|
| `src/oa_cell.sv` | Homogeneous cell (variant 19) |
| `src/oa_matrix.sv` | 8×8 matrix and row/column reduction |
| `src/pe_ctrl.sv` | Control FSM (`IDLE → LOAD → CALC → DONE`, plus `WAIT`) |
| `src/pe_core.sv` | Processor element: regs, matrix, FSM, flags |
| `src/lr3_top.sv` | Top level: PLL1 + USBBridge + `pe_core` |
| `rtl/` | Vendor RTL reused unchanged: `USBBridge.vhd`, USB helpers, `PLL1.tdf` |
| `sim/tb_pe.sv` | Self-checking testbench (exhaustive `op=0`, directed `op=1..3`) |
| `scripts/sim_lr3.sh` | Icarus Verilog simulation + waveform generation |
| `scripts/wave_svg.py` | CSV → SVG timing diagram |
| `scripts/diagrams.py` | Generates `docs/fig_*.svg` |
| `docs/report.typ` | Full lab report (Typst) |
| `docs/waveform.svg` | Timing diagram |
| `docs/fig_cell.svg`, `fig_matrix.svg`, `fig_pe_structure.svg`, `fig_fsm.svg` | Figures |
| `docs/build.log` | Quartus compilation log |
| `fpga/lr3.qpf`, `fpga/lr3.qsf` | Quartus II 13.1 project |
| `constraints/lr3_pins.qsf` | Pin assignments (copied from lab 1 unchanged) |

## Control FSM

State encoding and outputs (`src/pe_ctrl.sv`):

| State | Code | Outputs |
|---|---|---|
| `IDLE` | `000` | all zero, wait for `start` |
| `LOAD` | `001` | `load_a = load_b = 1`, `busy = 1` |
| `CALC` | `010` | `load_out = 1`, `busy = 1` |
| `DONE` | `011` | `done = 1`, `busy = 1` |
| `WAIT` | `100` | all zero, wait for `start = 0` |

`done` is high for exactly one clock. `WAIT` prevents a repeated run while
`start` is held high. `ZF = (regX == 0)`, `CF = regX[7]` (sign bit; the matrix
is logical, so there is no arithmetic carry).

Operation select `op[1:0]`:

| `op` | `X` | `Y` | `regX` | `regY` |
|---|---|---|---|---|
| `00` | 1 | 0 | `A ∨ (∨B)` | `00` |
| `01` | 0 | 1 | `00` | `FF` |
| `10` | 1 | 1 | `FF` | `FF` |
| `11` | 1 | 1 | `FF` | `FF` |

## Top-level bus map

| PE signal | Bridge signal | Purpose |
|---|---|---|
| `a[7:0]` | `BusIn[7:0]` | operand A |
| `b[7:0]` | `BusIn[15:8]` | operand B |
| `op[0]`, `op[1]` | `Y[0]`, `Y[1]` | operation code |
| `start` | `Y[2]` | start (qualified by `OClk`) |
| `regX[7:0]` | `BusOut[7:0]` | result of operation 1 |
| `regY[7:0]` | `BusOut[15:8]` | result of operation 2 |
| `ZF`, `CF`, `busy`, `done` | `P[0]`..`P[3]` | flags and status |

LEDs (active-low): `led0 = regX[0]`, `led1 = regY[0]`, `led2 = ZF`,
`led3 = CF`, `led4 = busy`, `led5 = done`, `led6 = OClk`, `led7 = Mode`.

## Quick start

Simulation and diagrams:

```bash
./scripts/sim_lr3.sh        # PASS: 657335/657335 checks, docs/waveform.svg
python3 scripts/diagrams.py # docs/fig_*.svg
```

Quartus build:

```bash
source ../.env
cd fpga && quartus_sh --flow compile lr3
```

## Status

- Simulation: **PASS: 657335/657335 checks** (exhaustive 256×256 pairs for
  `op = 0`, directed sets for `op = 1, 2, 3`, flags, `done` pulse and `busy`
  timing). `docs/waveform.svg` generated.
- Figures and report: generated and compiled without errors
  (`docs/report.pdf`).
- Quartus II 13.1: **0 errors**, 30 warnings; 257 logic elements (5 %),
  173 registers, 22 pins. The design has no `lr3.sdc`, so TimeQuest reports
  the unconstrained-timing warning and `Timing requirements not met`; timing
  closure is **not** claimed in this work.
- On-board check: **PASS — programmed and tested on miniDiLaB-CIII**.
  `lr3.sof` was flashed via `USB-Blaster [3-1]`: `Configuration succeeded`,
  JTAG ID `0x020F10DD`, checksum `0x000BDF08`, 0 errors (`docs/evidence/program.log`).
  After switching jumpers to interface mode (б), the SchemKP/CLI test passed
  **544/544** checks (`docs/evidence/cli_test.log`): all four ops, all 256
  `A` values with `B=00`, all 256 `B` values with `A=00` for `op=0`, and eight
  boundary patterns; it verifies `BusOut` (`regX`/`regY`), `ZF`, and `CF`.
  `busy`/`done` timing is verified in simulation. Report:
  [`docs/report.pdf`](docs/report.pdf).
