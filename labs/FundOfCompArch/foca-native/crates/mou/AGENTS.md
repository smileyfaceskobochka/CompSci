# foca-mou

Reimplementation of `mou.exe`, the «Имитатор операционного устройства».

- Source of truth: `help.chm` page 560, sample `Деление.mou`, extracted DFM.
- `.mou` format: 64 rows, fields I8-6/I5-3/I2-0, D, A, B, C0, OE, SC1-0.
- Implement the register file R0..R15, Q, ALU (I5-3), source mux (I2-0),
  shifter (I8-6/SC), flags Z/C8/OVR/F7.
- This crate currently is a scaffold. Do not pretend parity before the ALU
  tables are recovered.
