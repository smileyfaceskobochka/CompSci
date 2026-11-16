/*
 * LP-core firmware: sole owner of the panel I2C bus (GPIO7/8).
 *
 * Runs as a wait-free 10 ms loop at 40 MHz:
 *   1. execute one HP command from the mailbox (fenced, seq/ack)
 *   2. step the backlight fade toward its target
 *   3. burst-read FT5x06 regs 0x01..0x06 (gesture, count, touch1 coords)
 *      and publish screen-space coords + seq to HP
 *
 * I2C is initialized by the HP core (lp_core_i2c_master_init) BEFORE this
 * program runs; the LP core only uses the LP controller that init left
 * configured. The LP core has no competition on the bus - HP never talks
 * on it after the takeover - so no critical sections are needed.
 */

#include <stdint.h>
#include <stdbool.h>

#include "ulp_lp_core_utils.h"
#include "ulp_lp_core_i2c.h"

#include "lp_touch.h"

/* the shared mailbox - lives in LP RAM, exported to HP via ulp_touch.h */
lp_touch_shared_t touch_shared;

/* ---------------------------------------------------------------- config --- */
#define LP_I2C_PORT         LP_I2C_NUM_0
#define ATTINY_ADDR         0x45
#define ATTINY_REG_PORTA    0x81 /* BIT(2)=hflip, BIT(3)=vflip */
#define ATTINY_REG_PORTB    0x82 /* BIT(0): power-on done      */
#define ATTINY_REG_POWERON  0x85
#define ATTINY_REG_PWM      0x86

/* FT5x06: burst GESTURE_ID(0x01) .. TOUCH1_YL(0x06) in one transaction */
#define FT_REG_BASE         0x01
#define FT_BURST_LEN        6

/* I2C timeout in LP cycles (~40 MHz): 100 kHz + 6 bytes + margins */
#define I2C_TIMEOUT_CYC     100000 /* ~2.5 ms */

/* ----------------------------------------------------------------- helpers --- */
/* HPP/LP cross-domain stores are weakly ordered; the fence pins the
 * argument writes before the seq publish (HP side) and after the seq
 * read (LP side), so a command never executes with stale args. */
#define lp_fence() __asm__ volatile ("fence" ::: "memory")

static void attiny_write(uint8_t reg, uint8_t val)
{
    uint8_t buf[2] = { reg, val };
    touch_shared.attiny_ok =
        (lp_core_i2c_master_write_to_device(LP_I2C_PORT, ATTINY_ADDR,
                                            buf, sizeof(buf),
                                            I2C_TIMEOUT_CYC) == 0);
}

static uint8_t attiny_read(uint8_t reg)
{
    uint8_t val = 0;
    touch_shared.attiny_ok =
        (lp_core_i2c_master_write_read_device(LP_I2C_PORT, ATTINY_ADDR,
                                              &reg, 1, &val, 1,
                                              I2C_TIMEOUT_CYC) == 0);
    return val;
}

/* ------------------------------------------------------------- backlight --- */
/* The fade engine that used to be an HP task, now a few LP instructions
 * per tick. Single source of truth for the PWM value; set() syncs both
 * so direct writes (touch drag) never fight the fade. */
static volatile uint8_t s_pwm_cur;
static volatile uint8_t s_pwm_target;
static volatile uint8_t s_pwm_step;

/* --------------------------------------------------------------- mailbox --- */
/* Consume every pending ring entry. Result commands (RD / POWERON)
 * publish into rd_result, then ack. Fence order: entries and results
 * are written before the ack counter that publishes them. */
static void cmd_execute(void)
{
    for (;;) {
        uint32_t acked = touch_shared.cmd_acked;
        if ((uint32_t)(touch_shared.cmd_seq - acked) == 0) {
            break;
        }
        lp_touch_cmd_t *e = &touch_shared.queue[acked % LP_CMD_QUEUE_LEN];
        lp_fence(); /* slot content was published under the seq bump */

        uint32_t result = 0;
        switch (e->cmd) {
        case LP_CMD_ATTINY_WR:
            attiny_write((uint8_t)e->arg0, (uint8_t)e->arg1);
            break;

        case LP_CMD_ATTINY_RD:
            result = attiny_read((uint8_t)e->arg0);
            break;

        case LP_CMD_POWERON:
            attiny_write(ATTINY_REG_POWERON, 1);
            /* wait for nPWRDWN to go low (PORTB BIT(0)) - typically a few ms */
            for (int i = 0; i < 100; i++) {
                if (attiny_read(ATTINY_REG_PORTB) & 1) {
                    break;
                }
                ulp_lp_core_delay_us(1000);
            }
            result = attiny_read(ATTINY_REG_PORTB);
            break;

        case LP_CMD_PWM_SET:
            s_pwm_cur = s_pwm_target = (uint8_t)e->arg0;
            attiny_write(ATTINY_REG_PWM, s_pwm_cur);
            break;

        case LP_CMD_PWM_FADE:
            s_pwm_target = (uint8_t)e->arg0;
            s_pwm_step = (uint8_t)(e->arg1 ? e->arg1 : 1);
            break;

        default:
            break;
        }

        touch_shared.rd_result = result;
        lp_fence(); /* result visible before the ack publishes it */
        touch_shared.cmd_acked = acked + 1;
    }
}

static void fade_step(void)
{
    uint8_t cur = s_pwm_cur;
    uint8_t target = s_pwm_target;

    if (cur == target) {
        return;
    }
    uint8_t step = s_pwm_step ? s_pwm_step : 1;
    if (cur < target) {
        cur = (target - cur > step) ? (uint8_t)(cur + step) : target;
    } else {
        cur = (cur - target > step) ? (uint8_t)(cur - step) : target;
    }
    attiny_write(ATTINY_REG_PWM, cur);
    s_pwm_cur = cur;
    touch_shared.pwm = cur;
}

/* ----------------------------------------------------------------- touch --- */
/* Burst-read FT5x06 and publish one sample. Raw coords are axis-inverted
 * on this panel (touch top-left reports ~799/479); mirror to screen
 * space exactly like the esp_lcd_touch driver's mirror_x/mirror_y did. */
static void touch_poll(void)
{
    if (!touch_shared.touch_en) {
        return;
    }
    uint8_t reg = FT_REG_BASE;
    uint8_t d[FT_BURST_LEN];
    if (lp_core_i2c_master_write_read_device(LP_I2C_PORT,
                                             (uint16_t)touch_shared.touch_addr,
                                             &reg, 1, d, sizeof(d),
                                             I2C_TIMEOUT_CYC) != 0) {
        return; /* transient bus error: keep last state */
    }

    uint8_t points = d[1] & 0x0F;
    if (points == 0 || points > 5) {
        touch_shared.down = 0;
    } else {
        int16_t rx = (int16_t)(((d[2] & 0x0F) << 8) | d[3]);
        int16_t ry = (int16_t)(((d[4] & 0x0F) << 8) | d[5]);
        touch_shared.x = LP_TOUCH_RES_X - 1 - rx;
        touch_shared.y = LP_TOUCH_RES_Y - 1 - ry;
        touch_shared.down = 1;
    }
    touch_shared.gesture = d[0];
    touch_shared.touch_seq++; /* publish latch: fields first, seq last */
}

/* ------------------------------------------------------------------ main --- */
int main (void)
{
    touch_shared.lp_ready = 1;
    touch_shared.touch_seq = 0;

    for (;;) {
        if (touch_shared.cmd_seq != touch_shared.cmd_acked) {
            cmd_execute();
        }
        fade_step();
        touch_poll();
        ulp_lp_core_delay_us(10000); /* 10 ms cadence = controller period */
    }
}
