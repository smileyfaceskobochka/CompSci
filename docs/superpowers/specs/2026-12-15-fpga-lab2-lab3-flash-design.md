# Design: flash FPGA lab2 and lab3 (rebuild, then JTAG)

Date: 2026-12-15
Size: small change / single operation. No RTL changes.

## Intent and why

Program the miniDiLaB-CIII board (Altera Cyclone III EP3C5E144C8N)
with lab2 and lab3 so both designs are verified on real hardware.
Both lab reports currently state the on-board check is pending
because no board was available when they were written.

## Goals

- Rebuild `lr2` and `lr3` from current sources in Quartus II 13.1.
- Program each freshly built `.sof` to the board over JTAG, lab2 first, then lab3.
- Capture programmer logs as evidence (device ID, checksum, 0 errors).

## Non-goals / anti-goals

- No RTL, pin-assignment, or report changes in this operation.
- No permanent configuration-flash (`.jic`/EPCS) programming.
- Anti-goal: claiming on-board success without programmer-log evidence,
  or flashing a stale `.sof` — hence the rebuild-first choice.

## Constraints (verified 2026-12-15)

- Toolchain: `labs/FPGA/.env` wrappers (`quartus_sh`, `quartus_pgm`, `jtagconfig`);
  Quartus II 13.1.0 Build 162 responds. Do not run Quartus under `sudo`;
  udev rule `51-usbblaster.rules` already grants `0666` for `09fb:6001-6003`.
- Projects: `labs/FPGA/lab2/fpga/lr2.qsf`, `labs/FPGA/lab3/fpga/lr3.qsf`,
  both `DEVICE EP3C5E144C8`, pins from `constraints/lr*_pins.qsf`.
- Precedent: lab1 programmed 2026-12-03 with
  `quartus_pgm -c USB-Blaster -m JTAG -o p;<lr1.sof>` —
  `EP3C5E144@1`, JTAG ID `0x020F10DD`, 0 errors (`lab1/build/program.log`).
- At design time the board was not yet enumerated (`lsusb` had no `09fb:*`,
  `jtagconfig` → `No JTAG hardware available`); the user is plugging it in.
  Detection must pass before any programming step runs.
- One FPGA: lab2 and lab3 cannot coexist; programming lab3 replaces lab2
  (volatile SRAM configuration, lost on power-off).

## Approaches considered

1. **Rebuild fresh, then volatile JTAG program lab2 → lab3 — chosen.**
   Proves the `.sof` files reproduce from today's sources; slower
   (two full Quartus compiles) but matches the user's pick.
2. Reuse existing `.sof` files (built 2026-12-05, newer than all sources,
   git-clean) and JTAG-program directly. Faster; rejected by user in
   favour of a fresh-build proof.
3. Permanent flash via `.jic`/EPCS. Persists across power-on; rejected:
   extra flash-device setup and risk, not the lab1 precedent, not needed
   for a stand/defence check.

## Decided parts

- Approach 1 (user pick, 2026-12-15).
- Sequence: detect (`lsusb` + `jtagconfig` expect `EP3C(10|5)` /
  ID `020F10DD`) → compile `lr2` → program `lr2.sof` → compile `lr3` →
  program `lr3.sof` → report logs/checksums. If detection fails, stop
  and troubleshoot cabling/power/jumpers instead of programming blind.
- Programming command shape follows lab1:
  `quartus_pgm -c USB-Blaster -m JTAG -o p;<absolute .sof path>`,
  run through the `.env` wrapper from each lab's `fpga/` directory.

## Left to the builder (plan)

- Exact cable name/index from live `jtagconfig` output (lab1 used
  `USB-Blaster [3-2]`; do not hardcode the index if it changed).
- Rebuild commands (`quartus_sh --flow compile lr2|lr3`), log locations,
  and pass/fail checks per step (0 errors, configuration succeeded).
- Whether to note the on-board result back into each lab README
  (documentation follow-up, only with evidence in hand).
