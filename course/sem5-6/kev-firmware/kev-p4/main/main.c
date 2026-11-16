/*
 * kev-p4: MIPI-DSI display bring-up for the Waveshare ESP32-P4-WIFI6-DEV-KIT
 *         with a generic 4.3" 800x480 "Raspberry Pi compatible" DSI panel
 *         (22-pin -> 15-pin DSI cable, same family as the official RPi 7" panel).
 *
 * The panel contains a Toshiba TC358762XBG DSI-DPI bridge that must be
 * initialized with DSI generic long writes BEFORE video starts - the sequence
 * below is a port of the Linux kernel driver
 * drivers/gpu/drm/panel/panel-raspberrypi-touchscreen.c.
 * Panel power/backlight is an Atmel ATTINY88 on I2C 0x45 (REG_ID 0x80,
 * REG_POWERON 0x85, REG_PWM 0x86). Touch: FocalTech FT5x06 @ 0x38
 * (GT911 kept as fallback for other panels).
 *
 * Test pattern: 8 color bars + touch coordinate readout on the serial console.
 */

#include <stdio.h>
#include <string.h>
#include <assert.h>
#include <inttypes.h>

#include "freertos/FreeRTOS.h"
#include "freertos/task.h"
#include "esp_log.h"
#include "esp_check.h"
#include "esp_ldo_regulator.h"
#include "esp_cache.h"
#include "driver/i2c_master.h"
#include "esp_lcd_panel_io.h"
#include "esp_lcd_panel_ops.h"
#include "esp_lcd_mipi_dsi.h"
#include "esp_lcd_touch.h"
#include "esp_lcd_touch_ft5x06.h"
#include "esp_lcd_touch_gt911.h"
#include "esp_idf_version.h"
#include "esp_timer.h"
#include "esp_heap_caps.h"
#include "esp_private/esp_cache_private.h"
#include "driver/ppa.h"

static const char *TAG = "kev-p4";

/* ---------------------------------------------------------------------------
 * Panel configuration - TC358762 / "Raspberry Pi touchscreen" mode
 *
 * Mode values come from the Linux kernel driver (rpi_touchscreen_modes[]),
 * which in turn come from the Raspberry Pi closed-source firmware.
 * ------------------------------------------------------------------------- */
#define DISPLAY_H_RES            800
#define DISPLAY_V_RES            480
#define DISPLAY_DPI_CLK_MHZ      27.777f /* RPi reference mode (issue #6414); requires lane byte clock >= 83.33 MHz */

#define DISPLAY_HSYNC_PW         2
#define DISPLAY_HBP              59   /* Waveshare 4.3" validated timing (kernel hfront-porch) */
#define DISPLAY_HFP              45   /* (kernel hback-porch) */

#define DISPLAY_VSYNC_PW         2
#define DISPLAY_VBP              7    /* kernel vfront-porch */
#define DISPLAY_VFP              22   /* kernel vback-porch */

#define DISPLAY_DSI_LANES        1    /* the bridge uses 1 data lane + clock */
#define DISPLAY_DSI_LANE_MBPS    700  /* >= dpi_clk * 24 bpp / lanes = 666.7; byte clk 87.5 MHz */
#define DISPLAY_NUM_FB           2    /* DPI frame buffers (in PSRAM) */

/* ---------------------------------------------------------------------------
 * Touch / backlight wiring of the ESP32-P4-WIFI6-DEV-KIT
 * (matches Waveshare's esp32_p4_platform BSP)
 * ------------------------------------------------------------------------- */
#define TOUCH_I2C_PORT           I2C_NUM_1
#define TOUCH_I2C_SDA            GPIO_NUM_7
#define TOUCH_I2C_SCL            GPIO_NUM_8
#define TOUCH_I2C_SPEED_HZ       (100 * 1000)

/* ---------------------------------------------------------------------------
 * Atmel ATTINY88 on the panel: power management + backlight PWM
 * (I2C register map from panel-raspberrypi-touchscreen.c)
 * ------------------------------------------------------------------------- */
#define ATTINY_I2C_ADDR          0x45
#define ATTINY_REG_ID            0x80
#define ATTINY_REG_PORTA         0x81 /* BIT(2)=hflip, BIT(3)=vflip */
#define ATTINY_REG_PORTB         0x82 /* BIT(0): power-on done */
#define ATTINY_REG_POWERON       0x85
#define ATTINY_REG_PWM           0x86

/* ---------------------------------------------------------------------------
 * Toshiba TC358762 DSI-DPI bridge registers (subset used at init)
 * ------------------------------------------------------------------------- */
#define TC_DSI_LANEENABLE        0x0210
#define TC_PPI_LPTXTIMECNT       0x0114
#define TC_PPI_D0S_CLRSIPOCOUNT  0x0164
#define TC_PPI_D1S_CLRSIPOCOUNT  0x0168
#define TC_PPI_D0S_ATMR          0x0144
#define TC_PPI_D1S_ATMR          0x0148
#define TC_PPI_STARTPPI          0x0104
#define TC_DSI_STARTDSI          0x0204
#define TC_SPICMR                0x0450
#define TC_LCDCTRL               0x0420
#define TC_SYSCTRL               0x0464

static esp_lcd_touch_handle_t tp_handle = NULL;
static i2c_master_dev_handle_t s_attiny = NULL;
static i2c_master_dev_handle_t s_touch_raw = NULL;

/* Local HAL context for sending raw DSI generic packets (the esp_lcd DBI
 * panel-IO only emits DCS-formatted packets, which the TC358762 does not
 * use for its register interface). */
/* ---------------------------------------------------------------------------
 * DSI PHY power: LDO3 @ 2.5 V feeds VDD_MIPI_DPHY on this board
 * ------------------------------------------------------------------------- */
static void dsi_phy_power_on(void)
{
    static esp_ldo_channel_handle_t phy_pwr = NULL;
    if (phy_pwr) {
        return; /* already acquired */
    }
    esp_ldo_channel_config_t ldo_cfg = {
        .chan_id = 3,
        .voltage_mv = 2500,
    };
    ESP_ERROR_CHECK(esp_ldo_acquire_channel(&ldo_cfg, &phy_pwr));
    ESP_LOGI(TAG, "MIPI DSI PHY powered on (LDO3, 2.5 V)");
}

/* ---------------------------------------------------------------------------
 * I2C master for touch + ATTINY88 (GPIO7=SDA, GPIO8=SCL)
 * ------------------------------------------------------------------------- */
static i2c_master_bus_handle_t i2c_bus_init(void)
{
    static i2c_master_bus_handle_t bus = NULL;
    if (bus) {
        return bus;
    }
    i2c_master_bus_config_t cfg = {
        .i2c_port = TOUCH_I2C_PORT,
        .sda_io_num = TOUCH_I2C_SDA,
        .scl_io_num = TOUCH_I2C_SCL,
        .clk_source = I2C_CLK_SRC_DEFAULT,
        .glitch_ignore_cnt = 7,
        .flags.enable_internal_pullup = true,
    };
    ESP_ERROR_CHECK(i2c_new_master_bus(&cfg, &bus));
    return bus;
}

static void attiny_write(uint8_t reg, uint8_t val)
{
    uint8_t buf[2] = { reg, val };
    ESP_ERROR_CHECK(i2c_master_transmit(s_attiny, buf, sizeof(buf), 100));
}

static uint8_t attiny_read(uint8_t reg)
{
    uint8_t val = 0;
    ESP_ERROR_CHECK(i2c_master_transmit_receive(s_attiny, &reg, 1, &val, 1, 100));
    return val;
}

static void attiny_init(void)
{
    i2c_master_bus_handle_t bus = i2c_bus_init();
    i2c_device_config_t dev_cfg = {
        .dev_addr_length = I2C_ADDR_BIT_LEN_7,
        .device_address = ATTINY_I2C_ADDR,
        .scl_speed_hz = TOUCH_I2C_SPEED_HZ,
    };
    ESP_ERROR_CHECK(i2c_master_bus_add_device(bus, &dev_cfg, &s_attiny));

    uint8_t id = attiny_read(ATTINY_REG_ID);
    if (id == 0xDE || id == 0xC3) {
        ESP_LOGI(TAG, "Panel ATTINY88 MCU found, fw rev 0x%02X", id);
    } else {
        ESP_LOGW(TAG, "ATTINY88 ID read returned 0x%02X (expected 0xDE/0xC3)", id);
    }
    /* turn off at boot so the power-on sequence below is clean */
    attiny_write(ATTINY_REG_POWERON, 0);
}

/* ---------------------------------------------------------------------------
 * ICN6211 register access over DSI generic interface (2-byte packets):
 *   write: short write 2 params [reg, val]
 *   read:  read request 2 params [reg, count] -> generic long read response
 * The bridge is an ICN6211 (see raspberrypi/linux#6414), configured by the
 * ATtiny88 at power-up; we read its programmed PLL/timing config here.
 * ------------------------------------------------------------------------- */

/* ---------------------------------------------------------------------------
 * Panel findings (diagnostics removed after investigation):
 *  - The bridge is an ICN6211, not a TC358762 (raspberrypi/linux#6414):
 *    the panel MCU configures it at power-up and the Pi overlay sends no
 *    DSI init sequence. TC-format register writes here were no-ops.
 *  - No config path from the host: I2C bus scan found only 0x18 (onboard
 *    ES8311 codec), 0x38 (FT5x06 touch) and 0x45 (ATtiny88 panel MCU);
 *    DSI generic read requests (DT 0x24) hang forever - the bridge never
 *    answers a bus turn-around, and the HAL read path has no timeout.
 *  - Known cosmetic artifact: stable, content-independent saturation
 *    split in the top rows (fb row ~96 with VBP=7, ~row 80 with VBP=71).
 *    Survives full panel power-down, animation, and matching the RPi
 *    reference timing (800/59/2/45, 480/7/2/22 @ 27.777 MHz, 700 Mbps).
 *    Comes from the ICN6211's own regenerated timing/FIFO, not our stream.
 * ------------------------------------------------------------------------- */
/* Power the panel up. The ATtiny88 firmware configures the ICN6211 bridge
 * at power-on; the host only needs to stream video in the right format. */
static void panel_power_on(void)
{
    attiny_write(ATTINY_REG_POWERON, 1);
    /* wait for nPWRDWN to go low (PORTB BIT(0)) - typically a few ms */
    for (int i = 0; i < 100; i++) {
        if (attiny_read(ATTINY_REG_PORTB) & 1) {
            break;
        }
        vTaskDelay(pdMS_TO_TICKS(1));
    }
    ESP_LOGI(TAG, "panel powered (ICN6211 configured by its MCU)");
}

static void backlight_on(void)
{
    attiny_write(ATTINY_REG_PWM, 255);   /* full brightness */
    attiny_write(ATTINY_REG_PORTA, 0x04); /* same orientation as RPi firmware */
    ESP_LOGI(TAG, "Backlight on (ATTINY88 PWM=255)");
}

/* ---------------------------------------------------------------------------
 * FocalTech FT5x06 capacitive touch (generic RPi-style panels, addr 0x38),
 * with GT911 as fallback for other panels.
 * ------------------------------------------------------------------------- */
static void touch_init(void)
{
    i2c_master_bus_handle_t bus = i2c_bus_init();

    enum { TP_NONE, TP_FT5X06, TP_GT911 } kind = TP_NONE;
    uint8_t addr = 0;
    if (i2c_master_probe(bus, 0x38, 100) == ESP_OK) {
        kind = TP_FT5X06;
        addr = 0x38;
        ESP_LOGI(TAG, "FocalTech FT5x06 touch found at 0x38");
    } else if (i2c_master_probe(bus, ESP_LCD_TOUCH_IO_I2C_GT911_ADDRESS, 100) == ESP_OK) {
        kind = TP_GT911;
        addr = ESP_LCD_TOUCH_IO_I2C_GT911_ADDRESS;      /* 0x5D */
        ESP_LOGI(TAG, "GT911 touch found at 0x5D");
    } else if (i2c_master_probe(bus, ESP_LCD_TOUCH_IO_I2C_GT911_ADDRESS_BACKUP, 100) == ESP_OK) {
        kind = TP_GT911;
        addr = ESP_LCD_TOUCH_IO_I2C_GT911_ADDRESS_BACKUP; /* 0x14 */
        ESP_LOGI(TAG, "GT911 touch found at 0x14");
    } else {
        ESP_LOGE(TAG, "No touch controller found on I2C");
        /* Diagnostic: list every device that ACKs on the bus */
        ESP_LOGI(TAG, "I2C bus scan (0x03-0x77):");
        for (uint8_t a = 0x03; a <= 0x77; a++) {
            if (i2c_master_probe(bus, a, 20) == ESP_OK) {
                ESP_LOGI(TAG, "  device at 0x%02X", a);
            }
        }
        return;
    }

    esp_lcd_panel_io_i2c_config_t io_cfg;
    if (kind == TP_FT5X06) {
        io_cfg = (esp_lcd_panel_io_i2c_config_t)ESP_LCD_TOUCH_IO_I2C_FT5x06_CONFIG();
    } else {
        io_cfg = (esp_lcd_panel_io_i2c_config_t)ESP_LCD_TOUCH_IO_I2C_GT911_CONFIG();
    }
    io_cfg.dev_addr = addr;
    io_cfg.scl_speed_hz = TOUCH_I2C_SPEED_HZ;

    esp_lcd_panel_io_handle_t tp_io = NULL;
    ESP_ERROR_CHECK(esp_lcd_new_panel_io_i2c(bus, &io_cfg, &tp_io));

    /* raw device handle for register-level diagnostics */
    if (kind == TP_FT5X06) {
        i2c_device_config_t raw_cfg = {
            .dev_addr_length = I2C_ADDR_BIT_LEN_7,
            .device_address = addr,
            .scl_speed_hz = TOUCH_I2C_SPEED_HZ,
        };
        ESP_ERROR_CHECK(i2c_master_bus_add_device(bus, &raw_cfg, &s_touch_raw));
        uint8_t mode = 0, firm = 0, ven = 0, status = 0;
        i2c_master_transmit_receive(s_touch_raw, (uint8_t[]){0x00}, 1, &mode, 1, 100);
        i2c_master_transmit_receive(s_touch_raw, (uint8_t[]){0xA6}, 1, &firm, 1, 100);
        i2c_master_transmit_receive(s_touch_raw, (uint8_t[]){0xA8}, 1, &ven, 1, 100);
        i2c_master_transmit_receive(s_touch_raw, (uint8_t[]){0x02}, 1, &status, 1, 100);
        ESP_LOGI(TAG, "FT5x06 raw: mode=0x%02X firm=0x%02X vendor=0x%02X status=0x%02X",
                 mode, firm, ven, status);
    }

    const esp_lcd_touch_config_t tp_cfg = {
        .x_max = DISPLAY_H_RES,
        .y_max = DISPLAY_V_RES,
        .rst_gpio_num = GPIO_NUM_NC,
        .int_gpio_num = GPIO_NUM_NC,
        .levels = {
            .reset = 0,
            .interrupt = 0,
        },
        .flags = {
            /* panel reports inverted axes: touching top-left gives (799,477) */
            .swap_xy = false,
            .mirror_x = true,
            .mirror_y = true,
        },
    };
    if (kind == TP_FT5X06) {
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_ft5x06(tp_io, &tp_cfg, &tp_handle));
    } else {
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_gt911(tp_io, &tp_cfg, &tp_handle));
    }
}

/* ---------------------------------------------------------------------------
 * Render loop: double-buffer flip driven by the DPI frame-complete event,
 * rendering with async PPA fills (zero CPU pixel work).
 *
 *  - The DPI engine scans fb[s_scan_fb]; at every frame boundary it restarts
 *    from the driver's cur_fb_index, so a switch requested via
 *    esp_lcd_panel_draw_bitmap() (which detects the pointer is inside the
 *    other framebuffer, flushes just the dirty rows and switches the index)
 *    takes effect atomically at the next frame - no tearing.
 *  - Content is produced by queuing PPA fill operations (NON_BLOCKING) into
 *    the back buffer; the CPU never touches pixels. Image/text rendering can
 *    use ppa_do_scale_rotate_mirror from internal-SRAM tiles the same way.
 *  - PPA writes PSRAM behind the CPU L1 cache, so after the fills complete
 *    we invalidate (M2C) the dirty rows: the write-back flush inside
 *    draw_bitmap must never push stale L1 lines over PPA data.
 * ------------------------------------------------------------------------- */
static esp_lcd_panel_handle_t s_panel;
static void *s_fbs[DISPLAY_NUM_FB];
static void *s_grad_ref;      /* pristine gradient reference, never drawn on */
static volatile int s_scan_fb;   /* fb currently displayed by the DPI engine */
static int s_draw_fb = 1;        /* fb the render task draws into */
static TaskHandle_t s_render_task;
static ppa_client_handle_t s_ppa_fill;
static ppa_client_handle_t s_ppa_srm;
static SemaphoreHandle_t s_ppa_done; /* counting semaphore: one give per fill */

#ifndef MIN
#define MIN(a, b) ((a) < (b) ? (a) : (b))
#endif
#ifndef MAX
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#endif

static bool IRAM_ATTR on_frame_buf_complete(esp_lcd_panel_handle_t panel,
                                            esp_lcd_dpi_panel_event_data_t *edata,
                                            void *user_ctx)
{
    BaseType_t hpw = pdFALSE;
    vTaskNotifyGiveFromISR(s_render_task, &hpw);
    return hpw == pdTRUE;
}

static bool IRAM_ATTR ppa_fill_done(ppa_client_handle_t client,
                                    ppa_event_data_t *event_data,
                                    void *user_data)
{
    BaseType_t hpw = pdFALSE;
    xSemaphoreGiveFromISR(s_ppa_done, &hpw);
    return hpw == pdTRUE;
}

/* queue one PPA fill into fb[fb_idx] (async; produces one s_ppa_done token) */
static void ppa_fill_rect(int fb_idx, int x0, int y0, int w, int h, const uint8_t bgr[3])
{
    ppa_fill_oper_config_t cfg = {
        .out = {
            .buffer = s_fbs[fb_idx],
            .buffer_size = (size_t)DISPLAY_H_RES * DISPLAY_V_RES * 3,
            .pic_w = DISPLAY_H_RES,
            .pic_h = DISPLAY_V_RES,
            .block_offset_x = x0,
            .block_offset_y = y0,
            .fill_cm = PPA_FILL_COLOR_MODE_RGB888,
        },
        .fill_block_w = w,
        .fill_block_h = h,
        .mode = PPA_TRANS_MODE_NON_BLOCKING,
    };
    cfg.fill_argb_color.b = bgr[0];
    cfg.fill_argb_color.g = bgr[1];
    cfg.fill_argb_color.r = bgr[2];
    cfg.fill_argb_color.a = 0;
    ESP_ERROR_CHECK(ppa_do_fill(s_ppa_fill, &cfg));
}

#define BOX_W 48
#define BOX_H 48
#define STEP_X 3
#define STEP_Y 2

static void render_task(void *arg)
{
    /* per-fb last box position: each back buffer only saw its own history */
    typedef struct { int x, y; } pos_t;
    pos_t box[DISPLAY_NUM_FB] = {{80, 240}, {80, 240}};
    int dx = STEP_X, dy = STEP_Y;
    const size_t row_bytes = (size_t)DISPLAY_H_RES * 3;
    static const uint8_t white[3] = {0xFF, 0xFF, 0xFF};

    ulTaskNotifyTake(pdTRUE, portMAX_DELAY); /* first frame complete */
    while (1) {
        int d = s_draw_fb;
        pos_t old = box[d];
        pos_t nb = {old.x + dx, old.y + dy};
        if (nb.x < 0 || nb.x + BOX_W > DISPLAY_H_RES) { dx = -dx; nb.x = old.x + dx; }
        if (nb.y < 0 || nb.y + BOX_H > DISPLAY_V_RES) { dy = -dy; nb.y = old.y + dy; }

        /* union dirty rect (old box ghost + new box) */
        int ux0 = MIN(old.x, nb.x);
        int uy0 = MIN(old.y, nb.y);
        int ux1 = MAX(old.x, nb.x) + BOX_W;
        int uy1 = MAX(old.y, nb.y) + BOX_H;

        /* restore the gradient under the union rect: one async PPA copy
         * from the pristine reference (also erases the old box ghost) */
        ppa_srm_oper_config_t srm = {
            .in = {
                .buffer = s_grad_ref,
                .pic_w = DISPLAY_H_RES,
                .pic_h = DISPLAY_V_RES,
                .block_w = ux1 - ux0,
                .block_h = uy1 - uy0,
                .block_offset_x = ux0,
                .block_offset_y = uy0,
                .srm_cm = PPA_SRM_COLOR_MODE_RGB888,
            },
            .out = {
                .buffer = s_fbs[d],
                .buffer_size = (size_t)DISPLAY_H_RES * DISPLAY_V_RES * 3,
                .pic_w = DISPLAY_H_RES,
                .pic_h = DISPLAY_V_RES,
                .block_offset_x = ux0,
                .block_offset_y = uy0,
                .srm_cm = PPA_SRM_COLOR_MODE_RGB888,
            },
            .scale_x = 1.0f,
            .scale_y = 1.0f,
            .mode = PPA_TRANS_MODE_NON_BLOCKING,
        };
        ESP_ERROR_CHECK(ppa_do_scale_rotate_mirror(s_ppa_srm, &srm));
        /* The SRM and FILL ops run on two independent PPA engines; with
         * overlapping regions they would interleave at burst level and
         * glitch the box. Restore must land before the box is drawn. */
        xSemaphoreTake(s_ppa_done, portMAX_DELAY);
        /* the moving box itself */
        ppa_fill_rect(d, nb.x, nb.y, BOX_W, BOX_H, white);
        xSemaphoreTake(s_ppa_done, portMAX_DELAY);
        int nfills = 2;

        /* wait until every fill has landed */
        for (int i = 0; i < nfills; i++) {
            xSemaphoreTake(s_ppa_done, portMAX_DELAY);
        }
        /* PPA wrote behind L1: invalidate the dirty rows so the write-back
         * flush inside draw_bitmap can never push stale lines over them.
         * M2C requires cache-line-aligned address and size. */
        size_t align = 0;
        ESP_ERROR_CHECK(esp_cache_get_alignment(MALLOC_CAP_SPIRAM, &align));
        uintptr_t inv_start = (uintptr_t)s_fbs[d] + (size_t)uy0 * row_bytes;
        uintptr_t inv_end = inv_start + (size_t)(uy1 - uy0) * row_bytes;
        inv_start &= ~(uintptr_t)(align - 1);
        inv_end = (inv_end + align - 1) & ~(uintptr_t)(align - 1);
        ESP_ERROR_CHECK(esp_cache_msync((void *)inv_start, inv_end - inv_start,
                                        ESP_CACHE_MSYNC_FLAG_DIR_M2C));
        /* flip: pointer inside fb[d] + dirty rect -> driver flushes the rect
         * and switches scanout to fb[d] at the next frame boundary */
        ESP_ERROR_CHECK(esp_lcd_panel_draw_bitmap(s_panel, ux0, uy0, ux1, uy1, s_fbs[d]));
        s_scan_fb = d;
        box[d] = nb;
        s_draw_fb = d ^ 1;

        ulTaskNotifyTake(pdTRUE, portMAX_DELAY); /* next frame complete */
    }
}

/* ---------------------------------------------------------------------------
 * Gradient: smooth RGB888 sweep over the whole screen, computed once into a
 * pristine PSRAM reference buffer, then copied into both DPI frame buffers.
 *   R = f(x), G = f(y), B = f(x+y)  -> every color from (0,0) to (800,480)
 * The render task restores dirty rects by copying from this reference with
 * an async PPA SRM op, so the reference must never be modified.
 * ------------------------------------------------------------------------- */
static void draw_gradient(esp_lcd_panel_handle_t panel)
{
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_get_frame_buffer(
        panel, DISPLAY_NUM_FB, &s_fbs[0], &s_fbs[1]));

    const size_t fb_bytes = (size_t)DISPLAY_H_RES * DISPLAY_V_RES * 3;
    if (s_grad_ref == NULL) {
        s_grad_ref = heap_caps_aligned_alloc(64, fb_bytes, MALLOC_CAP_SPIRAM);
        assert(s_grad_ref != NULL);
    }
    uint8_t *ref = (uint8_t *)s_grad_ref;

    /* LUTs keep the inner loop division-free */
    static uint8_t r_lut[DISPLAY_H_RES], b_lut_x[DISPLAY_H_RES], b_lut_y[DISPLAY_V_RES];
    for (int x = 0; x < DISPLAY_H_RES; x++) {
        r_lut[x] = (uint8_t)((uint32_t)x * 255 / (DISPLAY_H_RES - 1));
        b_lut_x[x] = r_lut[x] / 2;
    }
    for (int y = 0; y < DISPLAY_V_RES; y++) {
        b_lut_y[y] = (uint8_t)(((uint32_t)y * 255 / (DISPLAY_V_RES - 1)) / 2);
    }

    for (int y = 0; y < DISPLAY_V_RES; y++) {
        uint8_t *row = ref + (size_t)y * DISPLAY_H_RES * 3;
        uint8_t g = b_lut_y[y] * 2; /* == y*255/479 */
        uint8_t b_y = b_lut_y[y];
        for (int x = 0; x < DISPLAY_H_RES; x++) {
            /* memory byte order: B, G, R */
            row[x * 3 + 0] = b_lut_x[x] + b_y;
            row[x * 3 + 1] = g;
            row[x * 3 + 2] = r_lut[x];
        }
    }

    for (int i = 0; i < DISPLAY_NUM_FB; i++) {
        memcpy(s_fbs[i], ref, fb_bytes);
        /* CPU wrote the buffer: write it back to PSRAM so DSI DMA sees it */
        ESP_ERROR_CHECK(esp_cache_msync(s_fbs[i], fb_bytes,
                                        ESP_CACHE_MSYNC_FLAG_DIR_C2M |
                                        ESP_CACHE_MSYNC_FLAG_UNALIGNED));
    }
    ESP_LOGI(TAG, "smooth gradient drawn");
}

void app_main(void)
{
    ESP_LOGI(TAG, "kev-p4: %dx%d DSI panel bring-up", DISPLAY_H_RES, DISPLAY_V_RES);

    /* 1. PHY power + I2C. attiny_init() cuts panel power at boot, so any
     *    garbage left in the panel from a previous session is gone before
     *    it can ever be displayed. */
    dsi_phy_power_on();
    attiny_init();

    /* 2. Create the MIPI-DSI bus: 1 lane, 700 Mbps/lane, continuous clock */
    esp_lcd_dsi_bus_handle_t dsi_bus = NULL;
    const esp_lcd_dsi_bus_config_t bus_cfg = {
        .bus_id = 0,
        .num_data_lanes = DISPLAY_DSI_LANES,
        /* rev>=3 silicon: PHY PLL ref clock must be XTAL/APLL/CPLL/SPLL/MPLL.
         * MIPI_DSI_PHY_CLK_SRC_DEFAULT is a legacy macro (= PLL_F20M) that aborts here. */
        .phy_clk_src = MIPI_DSI_PHY_PLLREF_CLK_SRC_XTAL,
        .lane_bit_rate_mbps = DISPLAY_DSI_LANE_MBPS,
        .flags = {
            .clock_lane_force_hs = 1, /* continuous clock, like the RPi host */
        },
    };
    ESP_ERROR_CHECK(esp_lcd_new_dsi_bus(&bus_cfg, &dsi_bus));
    ESP_LOGI(TAG, "MIPI DSI bus initialized (%d lane @ %d Mbps/lane)",
             DISPLAY_DSI_LANES, (int)bus_cfg.lane_bit_rate_mbps);

    esp_lcd_panel_handle_t panel = NULL;
    const esp_lcd_dpi_panel_config_t dpi_cfg = {
        .virtual_channel = 0,
        .dpi_clk_src = MIPI_DSI_DPI_CLK_SRC_DEFAULT,
        .dpi_clock_freq_mhz = DISPLAY_DPI_CLK_MHZ,
#if ESP_IDF_VERSION >= ESP_IDF_VERSION_VAL(6, 0, 0)
        .in_color_format = LCD_COLOR_FMT_RGB888,
        .out_color_format = LCD_COLOR_FMT_RGB888,
#else
        .pixel_format = LCD_COLOR_PIXEL_FORMAT_RGB888,
#endif
        .num_fbs = DISPLAY_NUM_FB,
        .video_timing = {
            .h_size = DISPLAY_H_RES,
            .v_size = DISPLAY_V_RES,
            .hsync_pulse_width = DISPLAY_HSYNC_PW,
            .hsync_back_porch = DISPLAY_HBP,
            .hsync_front_porch = DISPLAY_HFP,
            .vsync_pulse_width = DISPLAY_VSYNC_PW,
            .vsync_back_porch = DISPLAY_VBP,
            .vsync_front_porch = DISPLAY_VFP,
        },
    };
    /* frame buffers exist after new_panel_dpi, but the video stream only
     * starts at panel_init() */
    ESP_ERROR_CHECK(esp_lcd_new_panel_dpi(dsi_bus, &dpi_cfg, &panel));
    s_panel = panel;

    /* 3. Fill both frame buffers BEFORE the stream starts: the panel never
     *    sees a single frame of uninitialized data */
    draw_gradient(panel);

    /* 4. Start streaming valid content, then power the panel up (its MCU
     *    configures the ICN6211, which locks onto the already-running stream) */
    ESP_ERROR_CHECK(esp_lcd_panel_init(panel));
    ESP_LOGI(TAG, "DPI panel started");

    /* 5. Render loop: async PPA fills into the back buffer, flipped on the
     *    frame-complete event. Task first (the callback needs its handle),
     *    then the DPI event registration. */
    s_ppa_done = xSemaphoreCreateCounting(16, 0);
    ppa_client_config_t ppa_cfg = {
        .oper_type = PPA_OPERATION_FILL,
        .max_pending_trans_num = 16, /* queue all fills of a frame at once */
    };
    ESP_ERROR_CHECK(ppa_register_client(&ppa_cfg, &s_ppa_fill));
    ppa_event_callbacks_t ppa_cbs = { .on_trans_done = ppa_fill_done };
    ESP_ERROR_CHECK(ppa_client_register_event_callbacks(s_ppa_fill, &ppa_cbs));
    ppa_client_config_t srm_cfg = {
        .oper_type = PPA_OPERATION_SRM,
        .max_pending_trans_num = 16,
    };
    ESP_ERROR_CHECK(ppa_register_client(&srm_cfg, &s_ppa_srm));
    ESP_ERROR_CHECK(ppa_client_register_event_callbacks(s_ppa_srm, &ppa_cbs));
    xTaskCreatePinnedToCore(render_task, "render", 4096, NULL, 5, &s_render_task, 0);
    esp_lcd_dpi_panel_event_callbacks_t dpi_cbs = {
        .on_frame_buf_complete = on_frame_buf_complete,
    };
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_register_event_callbacks(panel, &dpi_cbs, NULL));
    ESP_LOGI(TAG, "Render loop running (2 FB flip + PPA fills)");

    panel_power_on();

    /* 5. Backlight */
    backlight_on();

    /* 6. Touch readout loop */
    touch_init();
    if (tp_handle == NULL) {
        ESP_LOGW(TAG, "Touch not available - display test pattern only");
        while (1) {
            vTaskDelay(pdMS_TO_TICKS(1000));
        }
    }

    ESP_LOGI(TAG, "Touch the screen - coordinates are printed here");
    bool was_touched = false;
    while (1) {
        esp_err_t err = esp_lcd_touch_read_data(tp_handle);
        if (err != ESP_OK) {
            ESP_LOGW(TAG, "touch read failed: %s", esp_err_to_name(err));
        }

        uint8_t points = 0;
        esp_lcd_touch_point_data_t data[CONFIG_ESP_LCD_TOUCH_MAX_POINTS] = {0};
        esp_lcd_touch_get_data(tp_handle, data, &points,
                               CONFIG_ESP_LCD_TOUCH_MAX_POINTS);
        bool touched = points > 0;
        if (touched) {
            /* throttle repeat logs while a finger stays down */
            static int64_t last_log = 0;
            int64_t now = esp_timer_get_time();
            if (!was_touched || now - last_log > 500000) {
                ESP_LOGI(TAG, "Touch: %u point(s), first = (%" PRIu16 ", %" PRIu16 ")",
                         (unsigned)points, data[0].x, data[0].y);
                last_log = now;
            }
        }
        was_touched = touched;
        vTaskDelay(pdMS_TO_TICKS(50));
    }
}
