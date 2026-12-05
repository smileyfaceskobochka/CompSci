# PROGRESS — foca-mpr

- 2026-12-05: scaffold only.
- 2026-12-06: format-complete editor.
  - `.mpr` sections recovered from `SaveAll` (0x47C7FC): MK table,
    ОЗУ/ПНА/ПА, comments, registers.
  - `format.rs` parses/writes all 24 command fields, RAM/PNA/PA and the
    trailer; 17-field legacy rows accepted.
  - `ui.rs` has both DFM tabs, editable tables and the 2/8/16 base switch.
  - 5 tests, round-trip of `Деление.mpr`.
  - Not done: 16-bit execution model (`Model` 0x47EB50), pipeline mode,
    run/edit modes.
