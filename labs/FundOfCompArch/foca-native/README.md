# FOCA native

Cross-platform Rust reimplementation of the VGU (ВятГУ) Delphi simulators
from `../FOCA`:

| Project | Original | Format | Status |
|---|---|---|---|
| `crates/muu` | `УУ/muu.exe` | `.muu` | **full parity target — implemented** |
| `crates/mou` | `ОУ/mou.exe` | `.mou` | **implemented** |
| `crates/mpr` | `ВУ/mpr.exe` | `.mpr` | **editor implemented; 16-bit model pending** |

## Packages

Latest stable crates as of 2026-12:

- `eframe`/`egui` **0.38** (native glow backend, X11 + Wayland, Windows, macOS)
- `rfd` **0.18** (native file dialogs through XDG portal / Win32 / AppKit)
- `anyhow` **1.0**
- no Win32 API, no Wine, no shell-outs

## Build

```bash
cd labs/FundOfCompArch/foca-native
cargo test --workspace
cargo run -p foca-muu
cargo run -p foca-muu -- ../FOCA/УУ/Деление-УУ.muu
```

Release builds:

```bash
cargo build --release -p foca-muu
cargo build --release -p foca-mou
cargo build --release -p foca-mpr
```

## `foca-muu`

- loads/saves the original 64-row `.muu` text table (columns D11-0, I3-I0,
  A1A0, U, CCE, C0, RLD, OE, flags Z/F3/OVR/C4);
- implements all 16 microinstructions: JZ, CJS, JMAP, CJP, PUSH, JSRP, CJV,
  JRP, RFCT, RPCT, CRTN, CJPP, LDCT, LOOP, CONT, TWB;
- models PC (12 bit), stack (8 levels), RA/SC, Y, flag condition mux, C0 hold,
  active-low OE;
- run/edit modes, 64-row editor, before/after state, flags, stack, trace,
  breakpoints, speed, copy/paste/cut/clear/insert/delete, open/save/save-as;
- F11 opens the trace window.

Legacy `.muu` files are migrated on load: the original is renamed to
`<name>_legacy.muu`, a UTF-8 version is written at the original path, and that
version is opened. The native app **never writes Windows-1251**.

`JMAP` and `CJV` need PNA/PA tables that the standalone UU file does not carry.
In `foca-muu` they use the D field; the full MPR project will supply PNA/PA.

## Docs

- `docs/README.md` — нормализованные методические указания к трём имитаторам.
- `docs/common.md`, `docs/ou.md`, `docs/uu.md`, `docs/mpr.md`, `docs/formats.md`.
- `AGENTS.md` — project rules and reverse-engineering sources.
- `TODO.md` — remaining parity work.
- `WORKFLOW.md` — action-by-action mapping to the original/manual.
- `docs/ux.md` — shortcuts, undo/redo, toasts, dirty-state protection.
- `docs/wine-original.md` — launching the original Delphi `.exe` files with
  the correct CP1251 ANSI codepage under Wine, plus `tools/run-original-wine.sh`.
- `PROGRESS.md` — what is verified and what is still inferred.
