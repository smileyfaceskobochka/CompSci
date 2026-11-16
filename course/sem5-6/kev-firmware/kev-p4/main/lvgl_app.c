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
#include "display/lv_display_private.h" /* flushing_last: last-area-of-pass flag */

static const char *TAG = "lvgl";

static esp_lcd_panel_handle_t s_panel;
static lv_display_t *s_disp;
static lv_obj_t *s_coord_label;
static volatile bool s_go = false;

/* Vsync handshake with the DPI ISR. The ISR fires when a frame's DMA read
 * completes - the point where the scanout switch queued by draw_bitmap
 * commits. s_frame_cnt counts those boundaries; a queued flush waits for
 * the boundary at (or after) which its flip commits. */
static volatile uint32_t s_frame_cnt;
static volatile uint32_t s_flush_frame; /* commit target of the pending flush */
static volatile bool s_flush_pending;
static volatile uint32_t s_flip_in_call; /* flips (draw_bitmap commits) per handler call */

static void touch_read_cb(lv_indev_t *indev, lv_indev_data_t *data);

/* ------------------------------------------------------------------ tick --- */
static uint32_t tick_cb(void)
{
    return (uint32_t)(esp_timer_get_time() / 1000ULL);
}

/* ----------------------------------------------------------------- flush --- */
/* px_map is the base of one of the DPI frame buffers (DIRECT mode). Flush
 * is ASYNC: draw_bitmap on a frame buffer write-backs the given area's
 * full-width rows and re-targets the DPI DMA at that buffer - the switch
 * commits when the DMA ISR re-arms at the next frame boundary, where we
 * signal lv_display_flush_ready.
 *
 * COALESCING: LVGL 9 direct mode issues ONE flush_cb PER INVALIDATED
 * AREA (6-7 per pass with several animated widgets) and blocks on the
 * previous flush before rendering each new one - queueing a flip per
 * area serialized one frame per area (83-100 ms handler calls). So the
 * intermediate flushes only signal ready (nothing to wait for between
 * areas), and the LAST flush of the pass (disp->flushing_last) write-
 * backs the WHOLE buffer - covering LVGL's direct-mode auto-sync lines,
 * which are not part of any flushed area - and queues ONE flip. The
 * flip is queued only after every area is rendered, so even an
 * over-budget pass can never flip a half-rendered buffer (tearing) - it
 * just commits at the next boundary after the pass ends.
 *
 * Pass gate: the last flush does NOT signal ready; the ISR does that at
 * the commit boundary, and the next refr pass - including an extra one
 * in the same handler call - blocks on it, so a pass can never start
 * rendering into the buffer that is still being scanned out. */
static void flush_cb(lv_display_t *disp, const lv_area_t *area, uint8_t *px_map)
{
    if (!disp->flushing_last) {
        /* intermediate area of the pass: nothing to write back yet (the
         * last flush covers the whole buffer); let LVGL render on */
        lv_display_flush_ready(disp);
        return;
    }

    /* last flush of the pass: all areas rendered - write back the whole
     * buffer and queue the single flip of this frame */
    s_flip_in_call++;
    esp_cache_msync(px_map, DISPLAY_FB_BYTES,
                    ESP_CACHE_MSYNC_FLAG_DIR_C2M | ESP_CACHE_MSYNC_FLAG_UNALIGNED);
    esp_lcd_panel_draw_bitmap(s_panel,
                              area->x1, area->y1, area->x2 + 1, area->y2 + 1,
                              px_map);
    /* the flip commits at the NEXT boundary; publish the target AFTER
     * the switch is queued so the ISR can never signal ready too early */
    s_flush_frame = s_frame_cnt + 1;
    s_flush_pending = true;
    /* no ready here: the ISR readies at the commit boundary and gates
     * the next pass (see comment above) */
}

/* LVGL calls this (from wait_for_flushing) while a flush is pending: sleep
 * until the ISR has marked the frame boundary where the flip committed. */
static void flush_wait_cb(lv_display_t *disp)
{
    while ((int32_t)(s_frame_cnt - s_flush_frame) < 0) {
        vTaskDelay(1);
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

/* Heavy-widget benchmark (all per-frame updates are driven by lv_anim,
 * whose timer runs BEFORE the refr timer in each handler call - every
 * invalidation therefore coalesces into ONE refr pass per frame):
 *   - chart with 2x50 points shifting every frame (line render cost)
 *   - arc value animating every frame (ring + rounded-cap render cost)
 *   - pulsing rounded rect (per-frame opacity blend, the expensive path)
 *   - frame counter label (per-frame glyph re-render)
 *   - 3 moving balls, two with transparency (union damage + blending)   */

static void bench_chart_cb(void *var, int32_t v)
{
    lv_obj_t *chart = var;
    lv_chart_series_t *ser = lv_chart_get_series_next(chart, NULL);
    lv_chart_set_next_value(chart, ser, (int32_t)(40 + 30 * lv_trigo_sin(v * 7) / 32767));
    lv_chart_series_t *ser2 = lv_chart_get_series_next(chart, ser);
    lv_chart_set_next_value(chart, ser2, (int32_t)(40 + 30 * lv_trigo_sin(v * 11 + 1000) / 32767));
}

static void bench_pulse_cb(void *var, int32_t v)
{
    lv_obj_set_style_bg_opa(var, (lv_opa_t)v, 0);
}

static void bench_counter_cb(void *var, int32_t v)
{
    lv_label_set_text_fmt(var, "frame %05d", (int)v);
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

    /* two more movers, with transparency (heavier blend + bigger unions) */
    lv_obj_t *ball2 = lv_obj_create(scr);
    lv_obj_set_size(ball2, 40, 40);
    lv_obj_set_style_radius(ball2, LV_RADIUS_CIRCLE, 0);
    lv_obj_set_style_bg_color(ball2, lv_color_hex(0x3A7BE6), 0);
    lv_obj_set_style_bg_opa(ball2, LV_OPA_90, 0);
    lv_obj_set_style_border_width(ball2, 0, 0);
    lv_obj_set_scrollable(ball2, false);
    lv_anim_t c;
    lv_anim_init(&c);
    lv_anim_set_var(&c, ball2);
    lv_anim_set_exec_cb(&c, (lv_anim_exec_xcb_t)lv_obj_set_x);
    lv_anim_set_values(&c, 0, DISPLAY_H_RES - 45);
    lv_anim_set_time(&c, 4100);
    lv_anim_set_path_cb(&c, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&c, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&c, 4100);
    lv_anim_start(&c);
    lv_anim_t d;
    lv_anim_init(&d);
    lv_anim_set_var(&d, ball2);
    lv_anim_set_exec_cb(&d, (lv_anim_exec_xcb_t)lv_obj_set_y);
    lv_anim_set_values(&d, 210, DISPLAY_V_RES - 50);
    lv_anim_set_time(&d, 2900);
    lv_anim_set_path_cb(&d, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&d, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&d, 2900);
    lv_anim_start(&d);

    lv_obj_t *ball3 = lv_obj_create(scr);
    lv_obj_set_size(ball3, 30, 30);
    lv_obj_set_style_radius(ball3, LV_RADIUS_CIRCLE, 0);
    lv_obj_set_style_bg_color(ball3, lv_color_hex(0x3AE66B), 0);
    lv_obj_set_style_bg_opa(ball3, LV_OPA_80, 0);
    lv_obj_set_style_border_width(ball3, 0, 0);
    lv_obj_set_scrollable(ball3, false);
    lv_anim_t e;
    lv_anim_init(&e);
    lv_anim_set_var(&e, ball3);
    lv_anim_set_exec_cb(&e, (lv_anim_exec_xcb_t)lv_obj_set_x);
    lv_anim_set_values(&e, 40, DISPLAY_H_RES - 70);
    lv_anim_set_time(&e, 5300);
    lv_anim_set_path_cb(&e, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&e, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&e, 5300);
    lv_anim_start(&e);
    lv_anim_t f;
    lv_anim_init(&f);
    lv_anim_set_var(&f, ball3);
    lv_anim_set_exec_cb(&f, (lv_anim_exec_xcb_t)lv_obj_set_y);
    lv_anim_set_values(&f, 130, DISPLAY_V_RES - 90);
    lv_anim_set_time(&f, 3700);
    lv_anim_set_path_cb(&f, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&f, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&f, 3700);
    lv_anim_start(&f);

    /* chart: 2 series x 36 points, shifted every update. Sized so the
     * heaviest pass (chart + everything) renders inside the 16.6ms
     * frame budget - the full-res RGB888 chart redraw is the single
     * most expensive widget here. */
    lv_obj_t *chart = lv_chart_create(scr);
    lv_obj_set_size(chart, 240, 104);
    lv_obj_align(chart, LV_ALIGN_TOP_RIGHT, -10, 50);
    lv_chart_set_type(chart, LV_CHART_TYPE_LINE);
    lv_chart_set_point_count(chart, 36);
    lv_chart_set_range(chart, LV_CHART_AXIS_PRIMARY_Y, 0, 100);
    lv_chart_set_update_mode(chart, LV_CHART_UPDATE_MODE_SHIFT);
    lv_chart_series_t *ser = lv_chart_add_series(chart, lv_color_hex(0x8AC6FF), LV_CHART_AXIS_PRIMARY_Y);
    lv_chart_series_t *ser2 = lv_chart_add_series(chart, lv_color_hex(0xE6A53A), LV_CHART_AXIS_PRIMARY_Y);
    for (int i = 0; i < 36; i++) {
        lv_chart_set_next_value(chart, ser, lv_rand(20, 80));
        lv_chart_set_next_value(chart, ser2, lv_rand(20, 80));
    }
    lv_anim_t g;
    lv_anim_init(&g);
    lv_anim_set_var(&g, chart);
    lv_anim_set_user_data(&g, ser);
    lv_anim_set_exec_cb(&g, bench_chart_cb);
    lv_anim_set_values(&g, 0, 65535);
    lv_anim_set_time(&g, 65535);
    lv_anim_set_repeat_count(&g, LV_ANIM_REPEAT_INFINITE);
    lv_anim_start(&g);

    /* arc: value swings over its full range every second */
    lv_obj_t *arc = lv_arc_create(scr);
    lv_obj_set_size(arc, 110, 110);
    lv_obj_align(arc, LV_ALIGN_TOP_LEFT, 20, 50);
    lv_arc_set_rotation(arc, 135);
    lv_arc_set_bg_angles(arc, 0, 270);
    lv_arc_set_range(arc, 0, 100);
    lv_arc_set_value(arc, 50);
    lv_obj_remove_style(arc, NULL, LV_PART_KNOB);
    lv_obj_clear_flag(arc, LV_OBJ_FLAG_CLICKABLE);
    lv_anim_t h;
    lv_anim_init(&h);
    lv_anim_set_var(&h, arc);
    lv_anim_set_exec_cb(&h, (lv_anim_exec_xcb_t)lv_arc_set_value);
    lv_anim_set_values(&h, 0, 100);
    lv_anim_set_time(&h, 1000);
    lv_anim_set_path_cb(&h, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&h, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&h, 1000);
    lv_anim_start(&h);

    /* pulsing rounded rect: per-frame opacity blend */
    lv_obj_t *pulse = lv_obj_create(scr);
    lv_obj_set_size(pulse, 150, 80);
    lv_obj_align(pulse, LV_ALIGN_BOTTOM_LEFT, 10, -20);
    lv_obj_set_style_radius(pulse, 20, 0);
    lv_obj_set_style_bg_color(pulse, lv_color_hex(0xB03AE6), 0);
    lv_obj_set_style_border_width(pulse, 0, 0);
    lv_obj_set_scrollable(pulse, false);
    lv_anim_t i;
    lv_anim_init(&i);
    lv_anim_set_var(&i, pulse);
    lv_anim_set_exec_cb(&i, bench_pulse_cb);
    lv_anim_set_values(&i, 0, 255);
    lv_anim_set_time(&i, 700);
    lv_anim_set_path_cb(&i, lv_anim_path_ease_in_out);
    lv_anim_set_repeat_count(&i, LV_ANIM_REPEAT_INFINITE);
    lv_anim_set_playback_time(&i, 700);
    lv_anim_start(&i);

    /* per-frame counter label (glyph re-render every frame) */
    lv_obj_t *counter = lv_label_create(scr);
    lv_obj_set_style_text_color(counter, lv_color_hex(0x8AC6FF), 0);
    lv_obj_align(counter, LV_ALIGN_TOP_LEFT, 170, 55);
    lv_anim_t j;
    lv_anim_init(&j);
    lv_anim_set_var(&j, counter);
    lv_anim_set_exec_cb(&j, bench_counter_cb);
    lv_anim_set_values(&j, 0, 59999);
    lv_anim_set_time(&j, 59999);
    lv_anim_set_repeat_count(&j, LV_ANIM_REPEAT_INFINITE);
    lv_anim_start(&j);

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
}

/* ----------------------------------------------------------------- input --- */
/* LVGL polls this; the data comes from the touch module's polling task
 * (single I2C reader - the LVGL task never touches the chip directly). */
static void touch_read_cb(lv_indev_t *indev, lv_indev_data_t *data)
{
    int16_t x, y;
    bool down = touch_get_point(&x, &y);
    static bool was_down;
    static int16_t lx = -1, ly = -1;
    static uint32_t last_label;

    if (down) {
        data->point.x = x;
        data->point.y = y;
        data->state = LV_INDEV_STATE_PRESSED;
        /* The label must NOT invalidate on every read: each extra
         * invalidation after the refr timer ran in this handler call
         * costs a whole extra refr pass + a full frame of flush
         * latency (the second flip waits for the next boundary),
         * which is what visibly dropped the FPS while touching.
         * Update only on down, or while moving at most every 500 ms. */
        if (s_coord_label && (!was_down || ((x != lx || y != ly) &&
                (uint32_t)lv_tick_get() - last_label > 500))) {
            lv_label_set_text_fmt(s_coord_label, "touch: %" PRId16 ",%" PRId16, x, y);
            lx = x;
            ly = y;
            last_label = (uint32_t)lv_tick_get();
        }
    } else {
        data->state = LV_INDEV_STATE_RELEASED;
    }
    was_down = down;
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
        s_flip_in_call = 0;
        lv_task_handler();
        /* 1 flip/call is the invariant; 2 is the legit extra pass (perf
         * label once per second, button click); >2 means coalescing broke */
        if (s_flip_in_call > 2) {
            ESP_LOGW(TAG, "multi-flip call: %u flips", (unsigned)s_flip_in_call);
        }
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

void lvgl_input_attach(void)
{
    lv_indev_t *indev = lv_indev_create();
    lv_indev_set_type(indev, LV_INDEV_TYPE_POINTER);
    lv_indev_set_read_cb(indev, touch_read_cb);
}
