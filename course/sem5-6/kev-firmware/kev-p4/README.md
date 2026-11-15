# kev-p4 — ESP32-P4 + DSI display (800×480)

Bring-up firmware for the **Waveshare ESP32-P4-WIFI6-DEV-KIT** (ESP32-P4 + ESP32-C6)
driving a generic **800×480 Raspberry Pi-compatible MIPI-DSI panel** with
capacitive touch (GT911) over the DSI FFC.

## What it does

- Powers the MIPI-DSI PHY from LDO3 (2.5 V)
- Opens a 2-lane DSI bus at 500 Mbps/lane
- Streams DPI video: 800×480 @ ~60 Hz (30 MHz pixel clock), RGB565, 2 frame
  buffers in PSRAM
- Draws 8 color bars
- Tries to set backlight via the adapter board's I2C MCU (0x45, reg 0x96) —
  ignored if the panel has none
- Reads the GT911 touch (0x5D or 0x14 on I2C: SDA=GPIO7, SCL=GPIO8) and prints
  touch coordinates on the serial console

## Build & flash

The devcontainer uses `espressif/idf:v6.1`.

```bash
idf.py set-target esp32p4
idf.py build
idf.py -p PORT flash monitor
```

### Chip revision

ESP32-P4 v3.x silicon and engineering samples (v0.x/v1.x) need different build
configs. If flashing fails with a chip revision mismatch, rebuild with:

```bash
# v3.x silicon (most current boards, e.g. Rev1.2 = v3.1)
idf.py -D SDKCONFIG_DEFAULTS="sdkconfig.defaults;config/esp32p4_rev3_x.defaults" set-target esp32p4 build

# v0.x / v1.x engineering samples
idf.py -D SDKCONFIG_DEFAULTS="sdkconfig.defaults;config/esp32p4_rev1_3.defaults" set-target esp32p4 build
```

Check the current revision by looking at the boot log line `chip revision` or
via `esptool.py chip_id`.

## Tuning the panel

Generic 800×480 RPi panels lock to the incoming video stream and need no init
commands. The timing lives in `main/main.c` (`DISPLAY_*` macros). If the image
is shifted, cropped, or scaled oddly, adjust the porches/pulse widths from your
panel's datasheet. Resolution can also be changed there (e.g. 1024×600 panels).

Other knobs:

| Define | Default | Meaning |
| --- | --- | --- |
| `DISPLAY_DPI_CLK_MHZ` | 30 | pixel clock (~60 Hz with default porches) |
| `DISPLAY_DSI_LANE_MBPS` | 500 | must exceed pclk·bpp/lanes + overhead |
| `DISPLAY_NUM_FB` | 2 | DPI frame buffers (allocated in PSRAM) |

Touch orientation (`swap_xy`, `mirror_x`, `mirror_y`) is configured in
`touch_init()` in `main/main.c`.

## Troubleshooting

- **Screen stays black, log OK** → backlight: check the panel's backlight
  controller (the `0x45` I2C warning in the log) or its enable jumper.
- **Garbage / misaligned image** → adjust porch timing.
- **`no memory for frame buffer`** → PSRAM must be enabled (it is by default
  in `sdkconfig.defaults`; don't remove it — the DPI driver allocates its
  frame buffers from PSRAM).
- **Touch not found** → run `idf.py monitor` and check the probe results;
  some panels wire touch I2C through a different address (try 0x14/0x5D).
