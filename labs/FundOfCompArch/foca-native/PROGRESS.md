# PROGRESS — FOCA native

## 2026-12-06

### Full UI decompilation

- Extracted all 12 Delphi forms (RCDATA) from `muu.exe`, `mou.exe`, `mpr.exe`
  with REA `inspect_pe_resources` and decoded the binary DFM (`TPF0`) with a
  custom parser.
- Recovered every event handler name from the VMT/RTTI method tables:
  74 (УУ), 126 (ОУ), 86 (ВУ); every DFM event resolves to a handler.
- Parsed the Delphi field tables (`vmtFieldTable`), so decompiled code names
  components (`this->MKMemo1`) instead of raw offsets.
- Disassembled all three binaries with IDA Pro 9.3 headless and decompiled
  every handler with Hex-Rays; strings decoded from CP1251, no unresolved
  literals. Results in `docs/dfm/`.
- Wrote `docs/ui-original.md` with menu trees, toolbar, modes, dialogs,
  messages, validation and hotkeys for all three programs; updated
  `docs/visual-parity.md` with exact DFM metrics.

### UU input/execution pane parity

- Rebuilt the `foca-muu` main window around the original form geometry:
  toolbar is again the 5×3 `TSpeedButton` block (`SBOpen`/`SBCopy`/`SBPaste`/
  `SBPlay`/`SBPause`, `SBSave`/`SBCut`/`SBClear`/`SBStep`/`SBStop`,
  `SBBreakPoint`/`SpeedButton1`) to the left of the table.
- Two header rows (`HeaderControl1` groups + `HeaderControl2` fields) with the
  exact DFM widths, above a 64-row table.
- Execution mode collapses the table to the current microcommand line
  (`MKMemo1.Height = 25` in the original); input mode shows the full table and
  hides the execution pane.
- Restored the per-line comment field (`Edit1`), the three-part decoding row
  (`pHelp`), the before/after execution columns and the three-panel status bar
  (`Ввод/Выполнение микрокоманд`, `Скорость 1/2/3`).
- `.muu` comments are now a fixed 64-entry vector stored after the table and
  terminated by `0x01`, matching `sub_472664`/`sub_4726BC`/`sub_47270C`.

### OU core and UI

- Recovered the complete `mou.exe` model from `Model` (0x480E88): operand
  sources, ALU ops 0..7, shifter modes 0..7 with `SC1-0` variants, bus-Y
  timing, the `R[B]`/`Q` write-back switch, and the `C8/OVR/F7/Z` flags.
- Recovered the `.mou` trailer from `SaveAll` (0x47FB3C): comments + `0x01`,
  then 16 register value lines and 16 `Modified` bits. Native keeps
  uninitialised registers as empty lines so the file stays byte-compatible.
- Implemented `crates/mou/src/format.rs`, `sim.rs` and `ui.rs`; the sample
  `Деление.mou` now reproduces its comments (`R0=7`, `Q=6`, `R0=1`, `R8=1`,
  `R9=0xFF`).
- The UI follows the DFM: 5×3 toolbar block, two 480 px header rows, 64-row
  table (one current row in run mode), comment/`pHelp` rows and the
  «До/После» columns with 16 registers, D/Y/PQ buses and shift/flags.

## 2026-12-05

### Reverse engineering baseline

- Original binaries: PE32 Delphi GUI, file mtimes 2006-09-04, CHM copyright
  «VGU, 2006».
- Extracted Delphi DFM forms from `.rsrc` (type 10) and recovered UI labels,
  event names and control layout.
- Recovered `.muu` format from `Деление-УУ.muu`: text header, CRLF,
  rows `NN: D I A1A0 U CCE C0 RLD OE | Z F3 OVR C4`.
- Recovered UU semantics from `help.chm` (pages 615/455): 16 microinstructions
  and their stack/PC/RA-SC behaviour.

### Documentation

- Extracted and normalized the VGU methodical instructions into `docs/`:
  common terms/workflow, OUM, UU (full 16-instruction table), MPR, file
  formats, and facsimile tables/figures from `help.chm`.
- Source inventory is in `docs/README.md`.

### Current state

- Workspace with 3 Rust crates created (`muu`, `mou`, `mpr`).
- `foca-muu`: full functional parity for the UU model and file format; 28 tests green.
  UI is functional (run/edit, state, trace, breakpoints, file menu, F11).

The run view follows the original layout: 720×560 window, light Windows-like
style, `TSpeedButton` block of three rows to the left of the table, two header
rows, the current-command line, the per-line comment field, the `pHelp`
decoding row, two before/after panels with
`Шина D/Шина Y/Состояние/РСМК/РА-СЦ/^PE^ME^VE^FL`, stack 1..5 and the
three-panel status bar. The edit mode expands the table to all 64 rows and
hides the execution pane, like `MenuEnterMKClick`. `WORKFLOW.md` maps every
manual action to the native menu item. Remaining difference: native widget
rendering, not a pixel-identical Delphi clone.

Modern UX layer: undo/redo (100 snapshots), keyboard shortcuts, dirty-title,
close confirmation, toast notifications, context menu, running indicator,
resizable window and min size. See `docs/ux.md`.
- `foca-mpr` is a scaffold (UI shell only) until its turn.

### `foca-muu` implemented

- all 16 microinstructions and their stack/PC/RA-SC effects;
- condition mux with U polarity and CCE override;
- C0 hold (PC stays on the same microcommand), active-low OE on Y;
- `.muu` parse/save and round-trip of the sample microprogram;
- one-time legacy migration: rename to `_legacy.muu`, decode CP1251 for display,
  rewrite UTF-8 at the original path (never encode CP1251);
- egui UI with run/edit modes, 64-row editor, before/after state, trace (F11),
  breakpoints, speed, clipboard and file menu.

### Known unknowns

- Exact effect of `CCE`/`C0`/`RLD`/`OE` in every UU instruction; sample
  microprograms use CCE=0, C0=1, RLD=1, OE=0. Implemented as documented in
  `crates/muu/src/sim.rs`; compare with Wine runtime before claiming parity.
- `JMAP`/`CJV` need PNA/PA tables, which are absent in the standalone UU file.
  Standalone UU falls back to D; MPR will provide the real tables.
