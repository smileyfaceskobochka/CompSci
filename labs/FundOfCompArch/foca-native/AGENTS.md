# FOCA native simulators — agent notes

Cross-platform reimplementation of the VGU «Организация ЭВМ и систем» Delphi
simulators from the FOCA directory.

## Layout

```text
foca-native/
├── crates/muu/   # Имитатор устройства управления (mou.exe analogue: .muu)
├── crates/mou/   # Имитатор операционного устройства (.mou)
└── crates/mpr/   # Имитатор микропрограммируемого микропроцессора (.mpr)
```

`muu` is the first full-parity target. `mou` and `mpr` are scaffolds until
their turn; do not fake features there.

## Rules

- Rust 2024, cross-platform only: no Win32, no Wine, no shell-outs to Windows
  tools.
- UI: `eframe`/`egui` 0.38 (glow backend). File dialogs: `rfd`. Keep the app
  runnable with `cargo run -p foca-muu`.
- Toolbar icons: Google Material Design Icons (Apache-2.0), embedded from
  `crates/muu/assets/`; keep `LICENSE-material-design-icons.txt` and
  `docs/third-party.md`.
- Preserve the original text-table layout (columns, CRLF, 64 rows).
- **Never write Windows-1251.** Legacy `.muu` files are decoded (CP1251) only
  for one-time migration: the original is renamed to `<name>_legacy.muu`, a
  UTF-8 file is written at the old path, and that file is opened. Do not add an
  encoder or emit CP1251 anywhere.
- Keep `*.muu`, `*.mou`, `*.mpr` loadable by the original Delphi programs. Do
  not invent new fields or reorder columns.
- Simulation must be deterministic. Put it in `lib.rs`/`format.rs`/`sim.rs`,
  not in UI callbacks. UI only drives `step()`.
- Add tests for every format parser and each microinstruction family.
- Document observed vs inferred behaviour in `PROGRESS.md`.

## Build

```bash
cd labs/FundOfCompArch/foca-native
cargo test --workspace
cargo run -p foca-muu
```

## Reference material

- `../FOCA/УУ/help.chm` (extracted in /tmp during reverse engineering) — full
  UU description, microinstruction codes 0..15.
- `../FOCA/УУ/Деление-УУ.muu` — sample microprogram.
- `../FOCA/ВУ/Деление.mpr`, `../FOCA/ОУ/Деление.mou` — samples for later.
