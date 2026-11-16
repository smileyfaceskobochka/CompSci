/*
 * kev-p4: MIPI-DSI display bring-up for the Waveshare ESP32-P4-WIFI6-DEV-KIT
 *         with a generic 4.3" 800x480 "Raspberry Pi compatible" DSI panel
 *         (22-pin -> 15-pin DSI cable, same family as the official RPi 7" panel).
 *
 * Orchestration only - the details live in their modules:
 *   panel.c          PHY rail, I2C bus, ATtiny88 power MCU (see panel.h)
 *   display.c        DSI bus + DPI panel, two-phase create/start
 *   render.c         double-buffer flip + async PPA render loop
 *   touch.c          FT5x06/GT911 detect + polling
 *
 * Boot order (fixed by the ghost-frame analysis, see README):
 *   fill buffers -> start stream -> power panel -> backlight -> touch.
 * The panel therefore never displays a garbage frame.
 */

#include <stdio.h>

#include "esp_log.h"

#include "display_config.h"
#include "panel.h"
#include "display.h"
#include "render.h"
#include "bench.h"
#include "touch.h"

static const char *TAG = "kev-p4";

void app_main(void)
{
    ESP_LOGI(TAG, "kev-p4: %dx%d DSI panel bring-up", DISPLAY_H_RES, DISPLAY_V_RES);

    /* 1. PHY power + panel I2C. panel_power_mcu_init() cuts panel power at
     *    boot, so garbage from a previous session is gone before it can be
     *    displayed. */
    panel_phy_power_on();
    panel_power_mcu_init();

    /* 2. DSI bus + DPI panel: buffers exist, stream not running yet */
    esp_lcd_panel_handle_t panel = display_create();

    /* 3. Fill both frame buffers BEFORE the stream starts: the panel never
     *    sees a single frame of uninitialized data. The render task stays
     *    gated until render_go(). */
    render_start(panel);

    /* 4. M1 benchmarks, pass 1: idle bus (no scanout, no UI) */
    bench_run(false);

    /* 5. Start streaming valid content, then power the panel up (its MCU
     *    configures the ICN6211, which locks onto the already-running stream) */
    display_start(panel);

    /* 6. M1 benchmarks, pass 2: scanout streaming - same numbers with
     *    the 69 MB/s DSI read competing for PSRAM/DMA2D bandwidth */
    bench_run(true);

    /* 7. Release the render loop, then panel power + backlight + touch */
    render_go();

    panel_power_on();
    panel_backlight_on();

    /* 8. Touch polling (its own task) */
    touch_start();
}
