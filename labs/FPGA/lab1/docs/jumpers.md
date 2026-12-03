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

| TYPE | MODE (physical cap position) | USB enum (09fb:6001) | JTAG chain | program / bridge |
|------|------------------------------|----------------------|------------|------------------|
| short | near USB connector (pins 1-2) | present, stable | UP (`020F10DD`) | programming succeeds (verified twice on 2026-12-03) |
| short | far from USB (outer pair) | **absent** — FT245R drops off the bus | n/a | n/a |
| open | near USB connector | present, stable | CHAIN DEAD | bridge silent: FT245R still belongs to the CPLD |
| open | far from USB | **present**, stable | CHAIN DEAD | **(b): bridge answers**; `--cell-test` PASS 16/16 after the host resets the FT245R bit mode |

Conclusions:

- **MODE selects the direction of the bridge**: near-USB position routes the
  FT245R-based bridge to JTAG duty (USB-Blaster function, state а); far
  position routes it to the FPGA (state б, SchemKP.exe testing software).
- **TYPE shorts the JTAG section to the FPGA**: with TYPE open the Cyclone III
  never answers on the chain. In state (б) the chain is dead by design.
- **TYPE short + MODE far is not a valid state**: the FT245R disappears from
  USB entirely. Use TYPE open for state (б).
- The host tool must reset the FT245R to FIFO mode on open
  (`FT_SetBitMode(0xFF, 0)`), exactly as `SchemKP.exe` does. `jtagd`/Quartus
  leave the shared chip in a non-FIFO mode; without the reset the bridge stays
  silent even though the FPGA is configured.
- The silk screen near TYPE was reported as `sh: dis fpga` /
  `op: ena ext`. That literal reading contradicts the experiments and the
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

Earlier in the session `quartus_pgm` lost the chain during the bulk
configuration shift (`expected 020F10DD, found 00000000`, error 209015) after
the initial ID read succeeded. On 2026-12-03 two programming runs in state (а)
completed with `Configuration succeeded` and JTAG ID `0x020F10DD`; the 209015
failure was not reproduced. If it reappears, first check that `TYPE` is fully
shorted and `MODE` is on the near pair, then retry and try another USB port.
A `jtagconfig` chain error with `TYPE` open is expected (JTAG disconnected),
not a fault.
