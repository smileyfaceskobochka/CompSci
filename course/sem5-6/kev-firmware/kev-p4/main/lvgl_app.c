#include "lvgl_app.h"

#include <string.h>
#include <inttypes.h>

#include "freertos/FreeRTOS.h"
#include "freertos/task.h"
#include "freertos/semphr.h"
#include "esp_log.h"
#include "esp_timer.h"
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
static volatile bool s_go = false;
static SemaphoreHandle_t s_vsync_sem; /* given from the DPI ISR */

static void touch_read_cb(lv_indev_t *indev, lv_indev_data_t *data);

/* ------------------------------------------------------------------ tick --- */
static uint32_t tick_cb(void)
{
    return (uint32_t)(esp_timer_get_time() / 1000ULL);
}

/* ----------------------------------------------------------------- flush --- */
/* px_map always points inside one of the DPI frame buffers (DIRECT mode):
 * the driver detects that, write-backs the dirty rows and switches scanout
 * at the next frame boundary. We then wait for that boundary to actually
 * happen (vsync-true): lv_display_flush_ready fires only after the switch
 * commits, so LVGL's buffer-sync logic never runs against a stale base. */
static void flush_cb(lv_display_t *disp, const lv_area_t *area, uint8_t *px_map)
{
    esp_lcd_panel_draw_bitmap(s_panel,
                              area->x1, area->y1, area->x2 + 1, area->y2 + 1,
                              px_map);
    xSemaphoreTake(s_vsync_sem, portMAX_DELAY);
    lv_display_flush_ready(disp);
}

/* DPI ISR: fires when the frame buffer switch has taken effect. */
static bool IRAM_ATTR dpi_vsync_cb(esp_lcd_panel_handle_t panel,
                                   esp_lcd_dpi_panel_event_data_t *edata,
                                   void *user_ctx)
{
    BaseType_t need_yield = pdFALSE;
    xSemaphoreGiveFromISR(s_vsync_sem, &need_yield);
    return need_yield == pdTRUE;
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
        uint32_t next = lv_task_handler();
        vTaskDelay(pdMS_TO_TICKS(next == 0 ? 5 : (next > 20 ? 20 : next)));
    }
}

/* ------------------------------------------------------------------ init --- */
void lvgl_start(esp_lcd_panel_handle_t panel)
{
    s_panel = panel;
    lv_init();

    lv_tick_set_cb(tick_cb);

    s_vsync_sem = xSemaphoreCreateBinary();
    configASSERT(s_vsync_sem);

    /* the DPI frame buffers are the LVGL buffers (DIRECT, double buffered) */
    void *fbs[DISPLAY_NUM_FB];
    ESP_ERROR_CHECK(esp_lcd_dpi_panel_get_frame_buffer(panel, DISPLAY_NUM_FB, &fbs[0], &fbs[1]));
    s_disp = lv_display_create(DISPLAY_H_RES, DISPLAY_V_RES);
    lv_display_set_color_format(s_disp, LV_COLOR_FORMAT_RGB888);
    lv_display_set_buffers(s_disp, fbs[0], fbs[1], DISPLAY_FB_BYTES,
                           LV_DISPLAY_RENDER_MODE_DIRECT);
    lv_display_set_flush_cb(s_disp, flush_cb);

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
