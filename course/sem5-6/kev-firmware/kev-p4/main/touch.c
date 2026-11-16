#include "touch.h"

#include <stdint.h>
#include <inttypes.h>

#include "freertos/FreeRTOS.h"
#include "freertos/task.h"
#include "esp_log.h"
#include "esp_timer.h"
#include "driver/i2c_master.h"
#include "esp_lcd_touch.h"
#include "esp_lcd_touch_ft5x06.h"
#include "esp_lcd_touch_gt911.h"

#include "panel.h"
#include "display_config.h"

static const char *TAG = "touch";

#define TOUCH_I2C_SPEED_HZ       (100 * 1000)

/* Backlight drag gesture: 1 px of vertical drag = 1 PWM step, so the
 * full range is a bit more than half the screen height. */
#define BACKLIGHT_DRAG_DEADZONE  10   /* px before a drag starts adjusting */

/* Vertical drag (first touch point): up = brighter, down = dimmer.
 * Touch coordinates are already mirrored to screen space (0,0 top-left). */
static void backlight_drag(int y, bool touch_begin)
{
    static int level = 255;      /* current PWM value */
    static int last_y = 0;
    static int drag_dist = 0;    /* accumulated px since touch-down */
    static bool dragging = false;
    static int64_t last_log = 0;

    if (touch_begin) {
        last_y = y;
        drag_dist = 0;
        dragging = false;
        return;
    }

    int dy = last_y - y; /* up (y decreasing) is positive */
    last_y = y;
    drag_dist += dy;

    if (!dragging) {
        if (drag_dist > BACKLIGHT_DRAG_DEADZONE || drag_dist < -BACKLIGHT_DRAG_DEADZONE) {
            dragging = true;
        } else {
            return;
        }
    }

    if (dy == 0) {
        return;
    }
    int new_level = level + dy;
    if (new_level > 255) {
        new_level = 255;
    }
    if (new_level < 0) {
        new_level = 0;
    }
    if (new_level != level) {
        level = new_level;
        panel_backlight_set((uint8_t)level);
        int64_t now = esp_timer_get_time();
        if (now - last_log > 500000) {
            ESP_LOGI(TAG, "Backlight PWM=%d", level);
            last_log = now;
        }
    }
}

static esp_lcd_touch_handle_t s_tp;

/* Polling task: read points, log (throttled) coordinates. */
static void touch_task(void *arg)
{
    ESP_LOGI(TAG, "Touch the screen - coordinates are printed here");
    bool was_touched = false;
    while (1) {
        esp_err_t err = esp_lcd_touch_read_data(s_tp);
        if (err != ESP_OK) {
            ESP_LOGW(TAG, "touch read failed: %s", esp_err_to_name(err));
        }

        uint8_t points = 0;
        esp_lcd_touch_point_data_t data[CONFIG_ESP_LCD_TOUCH_MAX_POINTS] = {0};
        esp_lcd_touch_get_data(s_tp, data, &points,
                               CONFIG_ESP_LCD_TOUCH_MAX_POINTS);
        bool touched = points > 0;
        if (touched) {
            if (!was_touched) {
                backlight_drag(data[0].y, true);
            } else {
                backlight_drag(data[0].y, false);
            }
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

void touch_start(void)
{
    i2c_master_bus_handle_t bus = panel_i2c_bus();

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
        i2c_master_dev_handle_t raw;
        i2c_device_config_t raw_cfg = {
            .dev_addr_length = I2C_ADDR_BIT_LEN_7,
            .device_address = addr,
            .scl_speed_hz = TOUCH_I2C_SPEED_HZ,
        };
        ESP_ERROR_CHECK(i2c_master_bus_add_device(bus, &raw_cfg, &raw));
        uint8_t mode = 0, firm = 0, ven = 0, status = 0;
        i2c_master_transmit_receive(raw, (uint8_t[]){0x00}, 1, &mode, 1, 100);
        i2c_master_transmit_receive(raw, (uint8_t[]){0xA6}, 1, &firm, 1, 100);
        i2c_master_transmit_receive(raw, (uint8_t[]){0xA8}, 1, &ven, 1, 100);
        i2c_master_transmit_receive(raw, (uint8_t[]){0x02}, 1, &status, 1, 100);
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
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_ft5x06(tp_io, &tp_cfg, &s_tp));
    } else {
        ESP_ERROR_CHECK(esp_lcd_touch_new_i2c_gt911(tp_io, &tp_cfg, &s_tp));
    }

    xTaskCreatePinnedToCore(touch_task, "touch", 4096, NULL, 4, NULL, 1);
}
