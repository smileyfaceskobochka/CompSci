# Lab 1 — logical computation cell (LR-1, variant 4)

Implementation of the first lab of the «Первый цикл лабораторных работ ПЛИС»
manual: a logical computation cell (ОА) for the miniDiLaB-CIII board
(Cyclone III EP3C5E144C8N), variant 4, integrated with the course USB bridge
and verified through a Linux replacement of `SchemKP.exe`.

Report (Typst, Russian): [`docs/report.typ`](docs/report.typ)

Appendix Б of the report contains the full SystemVerilog listings
(`oa_cell.sv`, `lr1_top.sv`, `tb_oa.sv`). The listings are pulled in with
Typst's `read()`, so they always match the files in `src/` and `sim/`.
Comments in the sources are in Russian.

```bash
# from the repository root
typst compile --root . labs/FPGA/lab1/docs/report.typ
```

## Task

Variant 4 (Приложение Б):

```text
F(A,B,C,D) = (B) ∧ (¬D) ∧ ¬D ∨ B ∨ B ∧ ¬B ∧ B ∨ B ∨ ¬A ∧ B  =  B
```

The cell performs two operations selected by the control inputs:

```text
operation 1:  c = x ∧ F = x ∧ b
operation 2:  d = y ∧ F = y ∧ b
```

## Project layout

| Path | Purpose |
|---|---|
| `src/oa_cell.sv` | The computation cell (SystemVerilog) |
| `src/lr1_top.sv` | Top level: PLL + USBBridge + cell + LED indication |
| `rtl/` | Vendor RTL reused unchanged: `USBBridge.vhd`, USB helper modules, `PLL1.tdf` (25 MHz → 1 MHz) |
| `sim/tb_oa.sv` | Self-checking exhaustive testbench (16/16) |
| `scripts/sim_lr1.sh` | Simulation + timing-diagram generation |
| `scripts/wave_svg.py` | CSV → SVG timing diagram |
| `scripts/diagrams.py` | Generates `docs/fig_*.svg` (cell schematics, structure) |
| `scripts/program.sh` | Jumper check + programming + bridge probe |
| `docs/report.typ` | Full lab report (Typst) |
| `docs/waveform.svg` | Timing diagram of the cell |
| `docs/fig_*.svg` | Cell and structure schematics |
| `docs/jumpers.md` | TYPE/MODE jumper states |
| `fpga/lr1.qpf`, `fpga/lr1.qsf` | Quartus II 13.1 project |
| `constraints/lr1_pins.qsf` | Pin assignments (from the course stub project) |
| `tools/schemkp-gui/` | Linux replacement for SchemKP.exe (Rust + egui, no FTDI C libs) |

## Quick start

Simulation and diagrams:

```bash
./scripts/sim_lr1.sh        # PASS: 16/16 checks, docs/waveform.svg
python3 scripts/diagrams.py # docs/fig_*.svg
```

Build and program (jumpers in state а — BLASTER):

```bash
source ../.env
./scripts/program.sh --build   # compile + jumper check + program
./scripts/program.sh           # program only
```

`program.sh` refuses to program unless the JTAG chain answers, which is only
the case in jumper state а. After programming, move the jumpers to state б and
check the interface:

```bash
./scripts/program.sh --probe
tools/schemkp-gui/target/release/schemkp-gui          # GUI copy of SchemKP.exe
tools/schemkp-gui/target/release/schemkp-gui --status  # bridge status, no GUI
tools/schemkp-gui/target/release/schemkp-gui --cell-test  # exhaustive check
```

Build the GUI tool once from `tools/schemkp-gui/` (`cargo build --release`,
offline with the cached crates is fine).

## SchemKP GUI

`tools/schemkp-gui` is a Linux rewrite of the vendor's Windows utility
`SchemKP.exe` (Delphi VCL). The bridge protocol and the `DOStrobes` register
address (0x11) were recovered by disassembling the original binary and
confirmed against `rtl/USBBridge.vhd` / `USB_DC8.vhd`. The UI reproduces the
original form: «ШиВх»/«ШиВых» fields in 16сс/10cc/2сс/ПК/ОК/ДК/ПЗ, 4×16
checkbox grids of Y and P signals, «Стробы», «Флаги», «Режим», floating-point
number-format options and a status bar. USB access is pure Rust (`nusb`
behind `ftdi-nusb`), no libftdi/libusb C libraries.

```bash
cd tools/schemkp-gui
cargo build --release            # or CARGO_TARGET_DIR=... cargo build
./target/release/schemkp-gui     # opens with the board if it is on the bus
./target/release/schemkp-gui --status        # headless: dump bridge registers
./target/release/schemkp-gui --cell-test     # headless: truth table of the cell
./target/release/schemkp-gui --smoke         # self-closing check, no display
cargo test                                   # protocol/format unit tests
```

## Cell wiring

| Cell port | Source / destination |
|---|---|
| `a` | `BusIn[0]` (input data bus) |
| `b` | `BusIn[1]` |
| `x` | `Y[1]` (control bus, operation 1 select) |
| `y` | `Y[2]` (operation 2 select) |
| `c` | `BusOut[0]`, `P[0]`, LED0 |
| `d` | `BusOut[1]`, `P[1]`, LED1 |

The cell result is sampled at the 1 MHz clock while `OClk` is high and held
until the next strobe; the bridge latches `BusOut` on the falling edge of `Z`
(the manual's "запрос результата").

LED indication matches the manual's checks: `led3` = OClk, `led4` = Reset,
`led5` = Z, `led6` = X, `led7` = Mode (generator).

## Board notes

- Programming mode (а): `TYPE` shorted, `MODE` cap on the pair nearest the USB
  connector — see [`docs/jumpers.md`](docs/jumpers.md).
- Interface mode (б): `TYPE` on one pin, `MODE` on the far pair.
- **The RESET button erases the SRAM configuration.** After pressing it (or
  after a power cycle) the bitstream must be loaded again: put the jumpers back
  into state а, run `./scripts/program.sh`, then return to state б.
- **Pin fix:** `led[1]` is `PIN_60`; `PIN_50` is `usb_d[4]` of the FT245R.
- **Mixed jumper state:** with `TYPE` open but `MODE` still on the near pair the
  FT245R keeps enumerating (`09fb:6001`) while the JTAG chain is already dead —
  `program.sh --probe` reports this as "bridge is silent". Move `MODE` to the
  far pair as well.

## Status

- Cell simulated exhaustively: 16/16 PASS.
- Quartus build: 0 errors, 183 LEs (4 %), 129 registers, 22 pins.
- Board programmed successfully (`lr1.sof`, JTAG ID `0x020F10DD`).
- On-board interface check requires the jumpers in state б.
