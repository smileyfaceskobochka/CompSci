/*
 * Touch controller detection and polling (FT5x06 @ 0x38 on this panel,
 * GT911 kept as fallback for other RPi-style panels).
 *
 * Uses the panel I2C bus (see panel.h); coordinate logs are throttled to
 * 500 ms while a finger stays down.
 */
#pragma once

/* Probe the bus, register the touch driver and start the polling task.
 * Returns 0 if a controller was found (and logs touch coordinates). */
void touch_start(void);
