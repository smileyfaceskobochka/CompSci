# PROGRESS — foca-mou

- 2026-12-05: scaffold only; UI shell. ALU tables not yet recovered.
- 2026-12-06: full model and UI implemented.
  - `Model` (0x480E88) transcribed: source mux, ALU ops 0..7, shifter,
    `R[B]`/`Q` write-back, flags `C8/OVR/F7/Z`, bus Y.
  - `.mou` parser/saver including the comments + `0x01` block, 16 register
    values and 16 `Modified` bits (from `SaveAll` 0x47FB3C).
  - egui UI following `ou_TFORMPERFORATOR000001.dfm`; run/edit modes,
    trace (F11), breakpoints, speed, report.
  - 14 tests; `Деление.mou` reproduces `R0=7`, `Q=6`, `R0=1`, `R8=1`,
    `R9=0xFF`.
