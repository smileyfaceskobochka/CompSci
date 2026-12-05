# foca-muu

Full-parity reimplementation of `mou.exe`? No — of `muu.exe`, the
«Имитатор устройства управления».

- Source of truth: `help.chm` pages 615/455, sample `Деление-УУ.muu`,
  extracted DFM `TFORMPERFORATOR000002`.
- Keep the `.muu` file format byte-compatible.
- All 16 microinstructions must be implemented and tested.
- UI must expose run/edit modes, a 64-row editor, state before/after, flags,
  stack, PC, RA/SC, Y, breakpoints, speed.
- Do not add MPR-specific PNA/PA to this standalone app; JMAP/CJV fall back to
  the D field and this is documented.
