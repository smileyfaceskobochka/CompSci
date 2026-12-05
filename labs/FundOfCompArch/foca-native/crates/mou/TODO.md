# TODO — foca-mou

- [x] Recover the ALU/source/shift encoding from `Model` (0x480E88).
- [x] Parse/save `.mou` including the register trailer.
- [x] Core: R0..R15, Q, source mux, ALU, shifter, flags.
- [x] UI parity with `mou.exe` (trace F11, register init, run/edit).
- [x] Tests with `Деление.mou`.

Open questions:

- The original `MenuResetClick` only clears the “До/После” display; the native
  reset additionally restores the initial registers and line 0. Documented in
  `docs/visual-parity.md`.
- `TForm1` trace columns are simplified to step/МК/command/R[A]/R[B]/Q/flags.
