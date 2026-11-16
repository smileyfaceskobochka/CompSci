#include "lvgl_app.h"

#include <string.h>
#include <inttypes.h>

#include "freertos/FreeRTOS.h"
#include "freertos/task.h"
#include "freertos/semphr.h"
#include "esp_log.h"
#include "esp_timer.h"
#include "esp_cache.h"
#include "esp_attr.h"
#include "esp_lcd_panel_ops.h"
#include "esp_lcd_mipi_dsi.h"

#include "display_config.h"
#include "panel.h"
#include "touch.h"

/* LVGL itself */
#include "lvgl.h"

static const char *TAG = "lvgl";

static esp_lcd_panel_handle_t s_panel;
static lv_display_t *s_disp;
static esp_lcd_touch_handle_t s_tp;
static lv_obj_t *s_coord_label;
static lv_obj_t *s_ball;
static volatile bool s_go = false;

/* Vsync handshake with the DPI ISR. The ISR fires when a frame's DMA read
 * completes - the point where the scanout switch queued by draw_bitmap
 * commits. s_frame_cnt counts those boundaries; a queued flush waits for
 * the boundary at (or after) which its flip commits. */
static volatile uint32_t s_frame_cnt;
static volatile uint32_t s_flush_frame; /* commit target of the pending flush */
static volatile bool s_flush_pending;
static volatile uint32_t s_flush_tick;  /* TEMP: when the flip was queued */
static volatile uint32_t s_ready_tick;  /* TEMP: when the ISR consumed it */

static void touch_read_cb(lv_indev_t *indev, lv_indev_data_t *data);

/* ------------------------------------------------------------------ tick --- */
static uint32_t tick_cb(void)
{
    return (uint32_t)(esp_timer_get_time() / 1000ULL);
}

/* ----------------------------------------------------------------- flush --- */
/* px_map always points inside one of the DPI frame buffers (DIRECT mode):
 * the driver detects that, write-backs the dirty rows and switches scanout
 * at the next frame boundary. Flush is ASYNC: we only queue the flip here
 * and let the ISR signal lv_display_flush_ready at that boundary. The next
 * refr pass is gated on the boundary by flush_wait_cb, so rendering never
 * starts while the buffer it targets is still being scanned out.
 *
 * CRITICAL cache detail: LVGL's direct-mode auto-sync copies the previous
 * frame's updated areas into the render buffer BEFORE rendering, and those
 * sync areas are explicitly NOT part of the flushed area. The driver's
 * writeback therefore misses them - dirty cache lines never reach PSRAM
 * and the DSI DMA reads stale content (ghost trails) when this buffer
 * becomes the scanout. Fix: write back the WHOLE buffer here (bench:
 * 0.05 ms for 1.15 MB) so every CPU-written line is in PSRAM pre-flip. */
static void flush_cb(lv_display_t *disp, const lv_area_t *area, uint8_t *px_map)
{
    /* TEMP diagnostics: area, cadence, ball pos, wait/commit latencies */
    static uint32_t n, last_t;
    uint32_t now = (uint32_t)lv_tick_get();
    if ((n++ % 120) == 0) {
        extern lv_obj_t *dbg_ball(void);
        lv_obj_t *b = dbg_ball();
        ESP_LOGI(TAG, "flush #%u t=%ums dt=%ums area=(%d,%d)-(%d,%d) ball=(%d,%d)",
                 n, now, now - last_t,
                 area->x1, area->y1, area->x2, area->y2,
                 b ? (int)lv_obj_get_x(b) : -1, b ? (int)lv_obj_get_y(b) : -1);
        last_t = now;
    }
    s_flush_tick = now;
    esp_cache_msync(px_map, DISPLAY_FB_BYTES,
                    ESP_CACHE_MSYNC_FLAG_DIR_C2M | ESP_CACHE_MSYNC_FLAG_UNALIGNED);
    esp_lcd_panel_draw_bitmap(s_panel,
                              area->x1, area->y1, area->x2 + 1, area->y2 + 1,
                              px_map);
    /* the flip commits at the NEXT boundary; publish the target AFTER the
     * switch is queued so the ISR can never signal ready too early */
    s_flush_frame = s_frame_cnt + 1;
    s_flush_pending = true;
}

/* LVGL calls this (from wait_for_flushing) while a flush is pending: sleep
 * until the ISR has marked the frame boundary where the flip committed. */
static void flush_wait_cb(lv_display_t *disp)
{
    uint32_t t0 = (uint32_t)lv_tick_get();
    while ((int32_t)(s_frame_cnt - s_flush_frame) < 0) {
        vTaskDelay(1);
    }
    uint32_t waited = (uint32_t)lv_tick_get() - t0;
    static uint32_t w_max;
    if (waited > w_max) w_max = waited;
    static uint32_t m;
    if ((m++ % 120) == 0) {
        ESP_LOGI(TAG, "wait: this=%ums max=%ums commit_lat=%ums",
                 waited, w_max,
                 s_ready_tick ? (uint32_t)(s_ready_tick - s_flush_tick) : 0);
    }
}

/* DPI ISR: one per frame boundary. */
static bool IRAM_ATTR dpi_vsync_cb(esp_lcd_panel_handle_t panel,
                                   esp_lcd_dpi_panel_event_data_t *edata,
                                   void *user_ctx)
{
    s_frame_cnt++;
    if (s_flush_pending) {
        s_flush_pending = false;
        s_ready_tick = esp_timer_get_time() / 1000;
        lv_display_flush_ready(s_disp);
    }
    return false;
}

/* ------------------------------------------------------------------ demo --- */
static void backlight_btn_cb(lv_event_t *e)
{
    lv_obj_t *btn = lv_event_get_target(e);
    static uint8_t saved = 255;
    if (!lv_obj_has_state(btn, LV_STATE_CHECKED)) {
        saved = panel_backlight_get();
        panel_backlight_fade(20, 8);
        lv_obj_add_state(btn, LV_STATE_CHECKED);
        lv_label_set_text(lv_obj_get_child(btn, 0), "full brightness");
    } else {
        panel_backlight_fade(saved ? saved : 255, 8);
        lv_obj_remove_state(btn, LV_STATE_CHECKED);
        lv_label_set_text(lv_obj_get_child(btn, 0), "dim screen");
    }
}

static void demo_screen(void)
{
    lv_obj_t *scr = lv_screen_active();
    lv_obj_set_style_bg_color(scr, lv_color_hex(0x101418), 0);

    /* title */
    lv_obj_t *title = lv_label_create(scr);
    lv_label_set_text(title, "kev-p4  LVGL 9  800x480 RGB888");
    lv_obj_set_style_text_color(title, lv_color_hex(0xFFFFFF), 0);
    lv_obj_align(title, LV_ALIGN_TOP_MID, 0, 24);

    /* moving ball: damage-tracking showcase (small rect per frame) */
    lv_obj_t *ball = lv_obj_create(scr);
    lv_obj_set_size(ball, 60, 60);
    lv_obj_set_style_radius(ball, LV_RADIUS_CIRCLE, 0);
    lv_obj_set_style_bg_color(ball, lv_color_hex(0xE6553A), 0);
    lv_obj_set_style_border_width(ball, 0, 0);
    lv_obj_set_scrollable(ball, false);

    lv_anim_t a;
    lv_anim_init(&a);
    lv_anim_set_var(&a, ball);
    lv_anim_set_exec_cb(&a, (lv_anim_exec_xcb_t)lv_obj_set_x);
    lv_anim_set_values(&a, 20, DISPLAY_H_RES - 80);
    lv_anim_set_time(&a, 3200);
    lv_anim_set_path_cb(&a, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&a, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&a, 3200);
    lv_anim_start(&a);

    lv_anim_t b;
    lv_anim_init(&b);
    lv_anim_set_var(&b, ball);
    lv_anim_set_exec_cb(&b, (lv_anim_exec_xcb_t)lv_obj_set_y);
    lv_anim_set_values(&b, 120, DISPLAY_V_RES - 120);
    lv_anim_set_time(&b, 2300);
    lv_anim_set_path_cb(&b, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&b, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&b, 2300);
    lv_anim_start(&b);

    /* touch coordinate readout */
    s_coord_label = lv_label_create(scr);
    lv_label_set_text(s_coord_label, "touch: -");
    lv_obj_set_style_text_color(s_coord_label, lv_color_hex(0x8AC6FF), 0);
    lv_obj_align(s_coord_label, LV_ALIGN_BOTTOM_MID, 0, -60);

    /* backlight toggle button */
    lv_obj_t *btn = lv_button_create(scr);
    lv_obj_set_size(btn, 180, 64);
    lv_obj_align(btn, LV_ALIGN_BOTTOM_MID, 0, -140);
    lv_obj_add_event_cb(btn, backlight_btn_cb, LV_EVENT_CLICKED, NULL);
    lv_obj_t *lbl = lv_label_create(btn);
    lv_label_set_text(lbl, "dim screen");
    lv_obj_center(lbl);

    s_ball = ball;
}

lv_obj_t *dbg_ball(void)
{
    return s_ball;
}

/* ----------------------------------------------------------------- input --- */
/* LVGL polls this; the data comes from the touch module's polling task
 * (single I2C reader - the LVGL task never touches the chip directly). */
static void touch_read_cb(lv_indev_t *indev, lv_indev_data_t *data)
{
    int16_t x, y;
    if (touch_get_point(&x, &y)) {
        data->point.x = x;
        data->point.y = y;
        data->state = LV_INDEV_STATE_PRESSED;
        if (s_coord_label) {
            lv_label_set_text_fmt(s_coord_label, "touch: %" PRId16 ",%" PRId16, x, y);
        }
    } else {
        data->state = LV_INDEV_STATE_RELEASED;
    }
}

/* ------------------------------------------------------------------ task --- */
static void lvgl_task(void *arg)
{
    while (!s_go) {
        vTaskDelay(pdMS_TO_TICKS(2));
    }
    ESP_LOGI(TAG, "LVGL loop running");
    for (;;) {
        /* Pace lv_task_handler to just after a DPI frame boundary: the
         * previous flush commits while this task sleeps, so the refresh
         * pass never blocks on vsync (refr time = real render work) and
         * rendering never targets the buffer being scanned out. */
        uint32_t f0 = s_frame_cnt;
        while (s_frame_cnt == f0) {
            vTaskDelay(1);
        }
        vTaskDelay(1); /* settle margin past the boundary */
        lv_task_handler();
    }
}

/* ------------------------------------------------------------------ init --- */
void lvgl_start(esp_lcd_panel_handle_t panel)
{
    s_panel = panel;
    lv_init();

    lv_tick_set_cb(tick_cb);

    /* the DPI frame buffers are the LVGL buffers (DIRECT, double buffered) */
    void *fbs[DISPLAY_NUM_FB];
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_get_frame_buffer(panel, DISPLAY_NUM_FB, &fbs[0], &fbs[1]));
    s_disp = lv_display_create(DISPLAY_H_RES, DISPLAY_V_RES);
    lv_display_set_color_format(s_disp, LV_COLOR_FORMAT_RGB888);
    lv_display_set_buffers(s_disp, fbs[0], fbs[1], DISPLAY_FB_BYTES,
                           LV_DISPLAY_RENDER_MODE_DIRECT);
    lv_display_set_flush_cb(s_disp, flush_cb);
    lv_display_set_flush_wait_cb(s_disp, flush_wait_cb);

    /* frame-boundary notifications for the vsync-true flush */
    esp_lcd_dpi_panel_event_callbacks_t cbs = {
        .on_frame_buf_complete = dpi_vsync_cb,
    };
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_register_event_callbacks(panel, &cbs, NULL));

    ESP_LOGI(TAG, "display created (DIRECT, %d FBs, RGB888, vsync-true)", DISPLAY_NUM_FB);

    xTaskCreatePinnedToCore(lvgl_task, "lvgl", 8192, NULL, 4, NULL, 1);
}

void lvgl_go(void)
{
    demo_screen();
    s_go = true;
}

void lvgl_input_attach(esp_lcd_touch_handle_t tp)
{
    s_tp = tp;
    lv_indev_t *indev = lv_indev_create();
    lv_indev_set_type(indev, LV_INDEV_TYPE_POINTER);
    lv_indev_set_read_cb(indev, touch_read_cb);
}
