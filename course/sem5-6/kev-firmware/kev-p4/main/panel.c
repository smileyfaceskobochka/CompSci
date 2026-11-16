#include "panel.h"

#include <stdint.h>

#include "freertos/FreeRTOS.h"
#include "freertos/task.h"
#include "esp_log.h"
#include "esp_ldo_regulator.h"
#include "driver/i2c_master.h"

static const char *TAG = "panel";

/* ---------------------------------------------------------------------------
 * Wiring / register map
 * ------------------------------------------------------------------------- */
#define PANEL_I2C_PORT           I2C_NUM_1
#define PANEL_I2C_SDA            GPIO_NUM_7
#define PANEL_I2C_SCL            GPIO_NUM_8
#define PANEL_I2C_SPEED_HZ       (100 * 1000)

/* Atmel ATTINY88 on the panel: power management + backlight PWM
 * (I2C register map from panel-raspberrypi-touchscreen.c) */
#define ATTINY_I2C_ADDR          0x45
#define ATTINY_REG_ID            0x80
#define ATTINY_REG_PORTA         0x81 /* BIT(2)=hflip, BIT(3)=vflip */
#define ATTINY_REG_PORTB         0x82 /* BIT(0): power-on done */
#define ATTINY_REG_POWERON       0x85
#define ATTINY_REG_PWM           0x86

static i2c_master_dev_handle_t s_attiny;

/* ---------------------------------------------------------------------------
 * I2C master for the ATtiny88 + touch (GPIO7=SDA, GPIO8=SCL)
 * ------------------------------------------------------------------------- */
i2c_master_bus_handle_t panel_i2c_bus(void)
{
    static i2c_master_bus_handle_t bus = NULL;
    if (bus) {
        return bus;
    }
    i2c_master_bus_config_t cfg = {
        .i2c_port = PANEL_I2C_PORT,
        .sda_io_num = PANEL_I2C_SDA,
        .scl_io_num = PANEL_I2C_SCL,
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

/* ---------------------------------------------------------------------------
 * DSI PHY power: LDO3 @ 2.5 V feeds VDD_MIPI_DPHY on this board
 * ------------------------------------------------------------------------- */
void panel_phy_power_on(void)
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
 * ATtiny88 power MCU
 * ------------------------------------------------------------------------- */
void panel_power_mcu_init(void)
{
    i2c_master_bus_handle_t bus = panel_i2c_bus();
    i2c_device_config_t dev_cfg = {
        .dev_addr_length = I2C_ADDR_BIT_LEN_7,
        .device_address = ATTINY_I2C_ADDR,
        .scl_speed_hz = PANEL_I2C_SPEED_HZ,
    };
    ESP_ERROR_CHECK(i2c_master_bus_add_device(bus, &dev_cfg, &s_attiny));

    uint8_t id = attiny_read(ATTINY_REG_ID);
    if (id == 0xDE || id == 0xC3) {
        ESP_LOGI(TAG, "Panel ATTINY88 MCU found, fw rev 0x%02X", id);
    } else {
        ESP_LOGW(TAG, "ATTINY88 ID read returned 0x%02X (expected 0xDE/0xC3)", id);
    }
    /* cut panel power at boot: the ICN6211 loses its config and the glass
     * drains, so garbage from a previous session can never be displayed */
    attiny_write(ATTINY_REG_POWERON, 0);
}

void panel_power_on(void)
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

void panel_backlight_on(void)
{
    panel_backlight_set(255);            /* full brightness */
    attiny_write(ATTINY_REG_PORTA, 0x04); /* same orientation as RPi firmware */
    ESP_LOGI(TAG, "Backlight on (ATTINY88 PWM=255)");
}

void panel_backlight_set(uint8_t pwm)
{
    attiny_write(ATTINY_REG_PWM, pwm);
}
