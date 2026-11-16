#include "display.h"

#include "display_config.h"
#include "esp_log.h"
#include "esp_lcd_panel_ops.h"
#include "esp_idf_version.h"

static const char *TAG = "display";

esp_lcd_panel_handle_t display_create(void)
{
    /* 1 lane, continuous clock: the same shape of stream the RPi host sends */
    esp_lcd_dsi_bus_handle_t dsi_bus = NULL;
    const esp_lcd_dsi_bus_config_t bus_cfg = {
        .bus_id = 0,
        .num_data_lanes = DISPLAY_DSI_LANES,
        /* rev>=3 silicon: PHY PLL ref clock must be XTAL/APLL/CPLL/SPLL/MPLL.
         * MIPI_DSI_PHY_CLK_SRC_DEFAULT is a legacy macro (= PLL_F20M) that
         * aborts on this chip revision. */
        .phy_clk_src = MIPI_DSI_PHY_PLLREF_CLK_SRC_XTAL,
        .lane_bit_rate_mbps = DISPLAY_DSI_LANE_MBPS,
        .flags = {
            .clock_lane_force_hs = 1, /* continuous clock, like the RPi host */
        },
    };
    ESP_ERROR_CHECK(esp_lcd_new_dsi_bus(&bus_cfg, &dsi_bus));
    ESP_LOGI(TAG, "MIPI DSI bus initialized (%d lane @ %d Mbps/lane)",
             DISPLAY_DSI_LANES, (int)bus_cfg.lane_bit_rate_mbps);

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

    esp_lcd_panel_handle_t panel = NULL;
    ESP_ERROR_CHECK(esp_lcd_new_panel_dpi(dsi_bus, &dpi_cfg, &panel));
    return panel;
}

void display_start(esp_lcd_panel_handle_t panel)
{
    /* disp_on_off is unsupported for DPI panels; the panel runs as soon as
     * init() streams video */
    ESP_ERROR_CHECK(esp_lcd_panel_init(panel));
    ESP_LOGI(TAG, "DPI panel started");
}
