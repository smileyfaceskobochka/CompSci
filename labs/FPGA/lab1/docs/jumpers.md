# miniDiLaB-CIII jumpers — TYPE and MODE

## Verified jumper configuration (programming mode)

Sources: lab manuals «МДК.01.02 Проектирование цифровых устройств»
(Задание 4, Задание 7 step 8) and «Первый цикл лабораторных работ ПЛИС»
(preparatory part, step 17; photo «Расположение перемычек» state а),
cross-checked against experiments on the actual board (2026-10-24).

```text
Programming via built-in USB-Blaster (state а):

  TYPE:  cap installed — both pins shorted
  MODE:  cap installed on the pair of pins PHYSICALLY NEAREST
         the USB mini-B connector (pins 1-2, pin 1 = square pad, at the
         connector end). This is the manual's "режим BLASTER".

      [USB connector]
         |
      o-[x]        MODE cap covers pins 1-2
      1  2  3
    (BLASTER)     <- silk label on the far end

  o-o            TYPE cap on both pins (1-2 shorted)
```

With this state the bridge enumerates as `USB-Blaster` on the PC
(`lsusb`: `09fb:6001`) and `jtagconfig` can read the chain:

```text
1) USB-Blaster [3-2]
  020F10DD   EP3C(10|5)/EP4CE(10|6)
```

## State matrix (experimentally observed)

| TYPE | MODE (physical cap position) | USB enum (09fb:6001) | JTAG chain | program attempt |
|------|------------------------------|----------------------|------------|-----------------|
| short | near USB connector (pins 1-2) | present, stable | intermittently UP (`020F10DD`); breaks under/after config shift | ID read OK during pgm setup, then `Error 209015: found 0x00000000` mid-configuration; one success observed early in the session |
| short | far from USB (outer pair) | absent — bridge drops off the bus entirely | n/a | n/a |
| open | near USB connector | present, stable | CHAIN DEAD (no ID reads, stable) | failed: can't scan chain (213019) |
| open | far from USB | not tested | not tested | not tested |

Conclusions:

- **MODE selects the direction of the bridge**: near-USB position routes
  the FT245R-based bridge to JTAG duty (USB-Blaster function); far
  position is a parallel/FIFO "USB interface" mode (used by the
  SchemKP.exe testing software in the first-cycle manual) — in it the
  bridge does not enumerate as anything on this Linux system.
- **TYPE shorts the JTAG section to the FPGA**: with TYPE open the Cyclone
  III never answers on the chain (stable, reproducible). With TYPE short
  the chain is alive.
- The silk screen near TYPE was reported as `sh: dis fpga` /
  `op: ena ext`. That literal reading contradicts all experiments and the
  manuals; treat it as unverified / likely misread. The manuals and the
  experiments above are authoritative.

## Silk screen confusion note

МДК bulletin "вопросы" asks what jumper values select configuration from
the built-in USB-Blaster — the documented answer per both manuals:

1. TYPE jumper installed (both pins connected).
2. MODE jumper on the connector-adjacent pair (1-2, per МДК Table /
   "положение ближнее к разъему USB" per first-cycle manual).

## Additional board facts (from the manuals, verified against the board)

- RESET button resets the current FPGA configuration without
  disconnecting power — use it between programming attempts instead of
  replugging the USB cable.
- The USB port must supply up to 500 mA (manual requirement).
- The JTAG section is an FT245R + MAX3064 (USB-Blaster CPLD) + a
  16 Mbit configuration FLASH; JTAG can also be routed externally via the
  "JTAG IN/OUT" header, and the built-in programmer can program external
  devices.
- LEDs on board are ACTIVE-LOW (all 8). Switches: upper position =
  logic 1.

## Open issue

Even in the verified programming state, `quartus_pgm` deterministically
loses the chain during the bulk configuration shift (`expected 020F10DD,
found 00000000`, error 209015) after the initial ID read succeeds
(info 209017). USB-level stability was verified via kernel logs (no
re-enumerations during attempts). One configuration attempt completed
successfully earlier in the session (Done LED pulse, design observed
working). Suspects: marginal connection on the JTAG lines, or current
quality of the USB port; retrying after `RESET` and trying another
USB port is recommended before further attempts.
