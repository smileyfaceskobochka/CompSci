# foca-mpr

Reimplementation of `mpr.exe`, the «Имитатор микропрограммируемого
микропроцессора».

- Source of truth: `help.chm` page 690, samples `Деление.mpr`,
  extracted DFM `TFORMPERFORATOR000000`.
- `.mpr` combines the OUM and UU microcommand fields with RAM, PNA and PA.
- Reuse `foca-muu` and `foca-mou` cores rather than copying them.
- Scaffold until `muu` reaches parity; then implement RAM/PNA/PA, pipelining,
  number-base switch, and tabbed UI.
