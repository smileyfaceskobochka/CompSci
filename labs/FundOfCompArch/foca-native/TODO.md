# TODO — FOCA native

## 1. `foca-muu` — Имитатор устройства управления (first parity target)

- [x] Create Rust crate, workspace, docs.
- [x] Parse/save `.muu` (UTF-8, CRLF, 64 rows, fields D/I/A/U/CCE/C0/RLD/OE + flags).
- [x] Implement all 16 microinstructions (JZ, CJS, JMAP, CJP, PUSH, JSRP, CJV, JRP,
      RFCT, RPCT, CRTN, CJPP, LDCT, LOOP, CONT, TWB), stack depth, RA/SC, PC.
- [x] Implement condition mux (Z, F3, OVR, C4; U polarity).
- [x] UI: run/edit modes, 64-row editor, current/previous microcommand,
      before/after state, flags, stack, Y, PC, RA/SC.
- [x] File menu, open/save/save as, copy/paste/cut/clear/insert/delete.
- [x] Run/pause/step/step-without-transition/reset, speed, breakpoints.
- [x] Tests: sample `Деление-УУ.muu`, all microinstruction families (26 tests).
- [x] Match the documented screen forms: 660×500 window, toolbar, header row,
      before/after panels, stack 1..5, status bar, edit-mode table.
- [ ] Optional: pixel-perfect comparison of toolbar icons and control spacing.

## 2. `foca-mou` — Имитатор операционного устройства

- [ ] Determine exact ALU opcode tables (I8-6/I5-3/I2-0).
- [ ] Parse/save `.mou`.
- [ ] Register file R0..R15, Q, ALU, shifter, flags Z/C8/OVR/F7.
- [ ] UI parity: trace (F11), register init, run/edit modes, palette of micro-ops.
- [ ] Tests with `Деление.mou`.

## 3. `foca-mpr` — Имитатор микропрограммируемого микропроцессора

- [ ] Parse/save `.mpr` (82-bit combined microcommand, RAM/PNA/PA).
- [ ] Reuse `foca-muu` + `foca-mou` cores.
- [ ] RAM/PNA/PA tab, number-base switch, pipeline mode.
- [ ] Tests with `Деление.mpr`.

## Documentation

- [x] Extract `help.chm` pages for OUM/UU/MPR.
- [x] Write `docs/README.md`, `common.md`, `ou.md`, `uu.md`, `mpr.md`, `formats.md`.
- [x] Copy facsimile tables/figures into `docs/img/`.
- [x] Add a cross-reference to the separate 2025 Excel-lab manual (`docs/foca-2025.md`).
- [ ] Add a short cross-reference from each crate README to `docs/`.

## Cross-cutting

- [ ] Golden round-trip tests for all sample files (load → save → identical bytes).
- [ ] Screenshot/status comparison against original programs under Wine.
- [ ] Package builds for Linux/Windows/macOS (`cargo build --release`).
