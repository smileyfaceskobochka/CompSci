/*
 * kev-p4: MIPI-DSI display bring-up for the Waveshare ESP32-P4-WIFI6-DEV-KIT
 *         with a generic 800x480 "Raspberry Pi compatible" DSI panel
 *         (video-mode DSI, no panel init commands, GT911 capacitive touch).
 *
 * Test pattern: 8 color bars + touch coordinate readout on the serial console.
 */

#include <stdio.h>
#include <string.h>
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

static const char *TAG = "kev-p4";

/* ---------------------------------------------------------------------------
 * Panel configuration
 *
 * Generic 800x480 RPi-style panels accept a standard DSI video stream and
 * lock to it (no init commands, no reset line). If the image is shifted,
 * cropped or mis-scaled, adjust the porch values to the panel datasheet.
 * ------------------------------------------------------------------------- */
#define DISPLAY_H_RES            800
#define DISPLAY_V_RES            480
#define DISPLAY_DPI_CLK_MHZ      30   /* ~60 Hz with the timing below */

#define DISPLAY_HSYNC_PW         8
#define DISPLAY_HBP              88   /* hsync back porch */
#define DISPLAY_HFP              40   /* hsync front porch */

#define DISPLAY_VSYNC_PW         8
#define DISPLAY_VBP              32   /* vsync back porch */
#define DISPLAY_VFP              13   /* vsync front porch */

#define DISPLAY_DSI_LANES        2
#define DISPLAY_DSI_LANE_MBPS    500  /* >= pclk*bpp/lanes + overhead */
#define DISPLAY_NUM_FB           2    /* DPI frame buffers (in PSRAM) */

/* ---------------------------------------------------------------------------
 * Touch / backlight wiring of the ESP32-P4-WIFI6-DEV-KIT
 * (matches Waveshare's esp32_p4_platform BSP)
 * ------------------------------------------------------------------------- */
#define TOUCH_I2C_PORT           I2C_NUM_1
#define TOUCH_I2C_SDA            GPIO_NUM_7
#define TOUCH_I2C_SCL            GPIO_NUM_8
#define TOUCH_I2C_SPEED_HZ       (100 * 1000)

/* Generic DSI adapter boards put a small MCU here that controls backlight:
 * I2C addr 0x45, register 0x96 = brightness (0..255). Not present on every
 * cheap panel - failure is not fatal (backlight is often hard-wired on). */
#define BACKLIGHT_I2C_ADDR       0x45
#define BACKLIGHT_REG_BRIGHT     0x96

static esp_lcd_touch_handle_t tp_handle = NULL;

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
 * I2C master for touch + backlight (GPIO7=SDA, GPIO8=SCL)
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

static void backlight_init(void)
{
    i2c_master_bus_handle_t bus = i2c_bus_init();
    i2c_device_config_t dev_cfg = {
        .dev_addr_length = I2C_ADDR_BIT_LEN_7,
        .device_address = BACKLIGHT_I2C_ADDR,
        .scl_speed_hz = TOUCH_I2C_SPEED_HZ,
    };
    i2c_master_dev_handle_t dev = NULL;
    if (i2c_master_bus_add_device(bus, &dev_cfg, &dev) != ESP_OK) {
        ESP_LOGW(TAG, "Failed to register backlight device");
        return;
    }
    const uint8_t buf[2] = { BACKLIGHT_REG_BRIGHT, 0xFF }; /* full brightness */
    esp_err_t err = i2c_master_transmit(dev, buf, sizeof(buf), 100);
    i2c_master_bus_rm_device(dev);

    if (err == ESP_OK) {
        ESP_LOGI(TAG, "Backlight set to 100%% (0x45 reg 0x96)");
    } else {
        ESP_LOGW(TAG, "No backlight controller at 0x45 (%s) - "
                      "panel backlight is probably hard-wired on",
                 esp_err_to_name(err));
    }
}

/* ---------------------------------------------------------------------------
 * GT911 capacitive touch (probe both standard addresses)
 * ------------------------------------------------------------------------- */
static void touch_init(void)
{
    i2c_master_bus_handle_t bus = i2c_bus_init();

    /* Generic RPi-compatible panels carry a FocalTech FT5x06 at 0x38;
     * Waveshare panels carry a GT911 at 0x5D/0x14. Probe in that order. */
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
            .swap_xy = false,
            .mirror_x = false,
            .mirror_y = false,
        },
    };
    if (kind == TP_FT5X06) {
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_ft5x06(tp_io, &tp_cfg, &tp_handle));
    } else {
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_gt911(tp_io, &tp_cfg, &tp_handle));
    }
}

/* ---------------------------------------------------------------------------
 * Fill the DPI frame buffers with color bars
 * ------------------------------------------------------------------------- */
static void draw_color_bars(esp_lcd_panel_handle_t panel)
{
    void *fbs[DISPLAY_NUM_FB] = {0};
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_get_frame_buffer(
        panel, DISPLAY_NUM_FB, &fbs[0], &fbs[1]));

    /* RGB565: red, green, blue, yellow, magenta, cyan, white, black */
    const uint16_t bars[8] = { 0xF800, 0x07E0, 0x001F, 0xFFE0,
                               0xF81F, 0x07FF, 0xFFFF, 0x0000 };
    const size_t fb_bytes = DISPLAY_H_RES * DISPLAY_V_RES * sizeof(uint16_t);
    const size_t bar_w = DISPLAY_H_RES / 8;

    for (int i = 0; i < DISPLAY_NUM_FB; i++) {
        uint16_t *fb = (uint16_t *)fbs[i];
        for (int y = 0; y < DISPLAY_V_RES; y++) {
            for (int x = 0; x < DISPLAY_H_RES; x++) {
                fb[y * DISPLAY_H_RES + x] = bars[x / bar_w];
            }
        }
        /* CPU wrote the buffer: write it back to PSRAM so DSI DMA sees it */
        ESP_ERROR_CHECK(esp_cache_msync(fb, fb_bytes,
                                        ESP_CACHE_MSYNC_FLAG_DIR_C2M |
                                        ESP_CACHE_MSYNC_FLAG_UNALIGNED));
    }
    ESP_LOGI(TAG, "Color bars drawn");
}

void app_main(void)
{
    ESP_LOGI(TAG, "kev-p4: %dx%d DSI panel bring-up", DISPLAY_H_RES, DISPLAY_V_RES);

    /* 1. Power the MIPI DSI PHY */
    dsi_phy_power_on();

    /* 2. Create the MIPI-DSI bus: 2 lanes, 500 Mbps/lane */
    esp_lcd_dsi_bus_handle_t dsi_bus = NULL;
    const esp_lcd_dsi_bus_config_t bus_cfg = {
        .bus_id = 0,
        .num_data_lanes = DISPLAY_DSI_LANES,
        /* rev>=3 silicon: PHY PLL ref clock must be XTAL/APLL/CPLL/SPLL/MPLL.
         * MIPI_DSI_PHY_CLK_SRC_DEFAULT is a legacy macro (= PLL_F20M) that aborts here. */
        .phy_clk_src = MIPI_DSI_PHY_PLLREF_CLK_SRC_XTAL,
        .lane_bit_rate_mbps = DISPLAY_DSI_LANE_MBPS,
    };
    ESP_ERROR_CHECK(esp_lcd_new_dsi_bus(&bus_cfg, &dsi_bus));
    ESP_LOGI(TAG, "MIPI DSI bus initialized (%d lanes @ %d Mbps/lane)",
             DISPLAY_DSI_LANES, DISPLAY_DSI_LANE_MBPS);

    /* 3. Generic panel: stream DPI video directly, no panel IO / init cmds */
    esp_lcd_panel_handle_t panel = NULL;
    const esp_lcd_dpi_panel_config_t dpi_cfg = {
        .dpi_clk_src = MIPI_DSI_DPI_CLK_SRC_DEFAULT,
        .dpi_clock_freq_mhz = DISPLAY_DPI_CLK_MHZ,
        .virtual_channel = 0,
#if ESP_IDF_VERSION >= ESP_IDF_VERSION_VAL(6, 0, 0)
        .in_color_format = LCD_COLOR_FMT_RGB565,
#else
        .pixel_format = LCD_COLOR_PIXEL_FORMAT_RGB565,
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
#if ESP_IDF_VERSION < ESP_IDF_VERSION_VAL(6, 0, 0)
        .flags.use_dma2d = true, /* DMA2D is always enabled in IDF 6.x */
#endif
    };
    ESP_ERROR_CHECK(esp_lcd_new_panel_dpi(dsi_bus, &dpi_cfg, &panel));
    ESP_ERROR_CHECK(esp_lcd_panel_init(panel));
    /* disp_on_off is unsupported for DPI panels; the panel runs as soon as init() streams video */
    ESP_LOGI(TAG, "DPI panel started");

    /* 4. Backlight + touch (both on the shared I2C bus) */
    backlight_init();
    touch_init();

    /* 5. Show the test pattern */
    draw_color_bars(panel);

    /* 6. Touch readout loop */
    if (tp_handle == NULL) {
        ESP_LOGW(TAG, "Touch not available - display test pattern only");
        while (1) {
            vTaskDelay(pdMS_TO_TICKS(1000));
        }
    }

    ESP_LOGI(TAG, "Touch the screen - coordinates are printed here");
    while (1) {
        esp_lcd_touch_read_data(tp_handle);

        uint16_t x[CONFIG_ESP_LCD_TOUCH_MAX_POINTS] = {0};
        uint16_t y[CONFIG_ESP_LCD_TOUCH_MAX_POINTS] = {0};
        uint8_t points = 0;
        if (esp_lcd_touch_get_coordinates(tp_handle, x, y, NULL, &points,
                                          CONFIG_ESP_LCD_TOUCH_MAX_POINTS) && points > 0) {
            ESP_LOGI(TAG, "Touch: %u point(s), first = (%" PRIu16 ", %" PRIu16 ")",
                     (unsigned)points, x[0], y[0]);
        }
        vTaskDelay(pdMS_TO_TICKS(50));
    }
}
