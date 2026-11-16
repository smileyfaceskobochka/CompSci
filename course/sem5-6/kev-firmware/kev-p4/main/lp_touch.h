/*
 * LP-core panel-bus firmware: shared state and HP<->LP command mailbox.
 *
 * After boot the LP core (40 MHz RISC-V) is the SOLE owner of the panel
 * I2C bus (GPIO7=SDA, GPIO8=SCL): FT5x06 touch polling and the ATtiny88
 * power/PWM MCU. The HP cores never issue I2C on that bus again - they
 * talk to this firmware through the mailbox below, which lives in LP RAM.
 *
 * HP accesses the shared struct through the non-cacheable alias the ULP
 * build generates (mapgen adds 0x40000000 to LP VMAs on P4), so HP reads
 * never hit the HP data cache and cannot return stale lines - no msync
 * needed on either side.
 *
 * Protocol: HP fills cmd/arg0/arg1, then bumps cmd_seq (fence) - LP
 * executes at its next 10 ms tick and acks by copying cmd_seq to
 * cmd_done_seq. Touch samples are published lock-free: fields first,
 * touch_seq++ last (an odd touch_seq means "mid-publish", readers retry).
 */
#pragma once

#include <stdint.h>

/* Panel geometry the LP firmware needs to mirror raw touch coords into
 * screen space (keep in sync with display_config.h) */
#define LP_TOUCH_RES_X  800
#define LP_TOUCH_RES_Y  480

/* HP -> LP commands (cmd field) */
#define LP_CMD_NONE        0u
#define LP_CMD_ATTINY_WR   1u  /* arg0 = reg, arg1 = val                    */
#define LP_CMD_ATTINY_RD   2u  /* arg0 = reg -> result in arg1              */
#define LP_CMD_POWERON     3u  /* POWERON=1, poll PORTB ready -> arg1=PORTB */
#define LP_CMD_PWM_SET     4u  /* arg0 = pwm (immediate)                    */
#define LP_CMD_PWM_FADE    5u  /* arg0 = target, arg1 = units per tick      */

#define LP_CMD_MAX          LP_CMD_PWM_FADE

typedef struct {
    /* --- HP -> LP command mailbox --- */
    volatile uint32_t cmd_seq;      /* HP bumps when a new cmd is posted   */
    volatile uint32_t cmd_done_seq; /* LP acks after executing             */
    volatile uint32_t cmd;
    volatile uint32_t arg0;
    volatile uint32_t arg1;

    /* --- config, written by HP after load / before run --- */
    volatile uint32_t touch_en;     /* 1 = LP polls the FT5x06             */
    volatile uint32_t touch_addr;   /* 7-bit FT5x06 I2C address            */

    /* --- LP -> HP status --- */
    volatile uint32_t lp_ready;     /* LP main loop running                */
    volatile uint32_t touch_seq;    /* bumped after every touch publish    */
    volatile int16_t  x;            /* screen coords (already mirrored)    */
    volatile int16_t  y;
    volatile uint8_t  down;
    volatile uint8_t  gesture;      /* GESTURE_ID reg 0x01, latched on rel */
    volatile uint8_t  pwm;          /* current backlight PWM value         */
    volatile uint8_t  attiny_ok;    /* last ATtiny88 transaction ACKed     */
} lp_touch_shared_t;

#ifdef IS_ULP_COCPU
/* LP-side build: the shared object is just a global in LP RAM */
extern lp_touch_shared_t touch_shared;
#else
/* HP-side build: map through the generated ULP header. The linker script
 * (ulp_touch.ld) binds ulp_touch_shared to the non-cacheable HP alias of
 * the LP RAM address, so dereferences are uncached by construction. */
#include "ulp_touch.h"

static inline volatile lp_touch_shared_t *lp_touch_shared(void)
{
    extern uint32_t ulp_touch_shared[];
    return (volatile lp_touch_shared_t *)ulp_touch_shared;
}
#endif
