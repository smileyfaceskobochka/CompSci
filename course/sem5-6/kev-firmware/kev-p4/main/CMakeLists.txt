idf_component_register(SRCS "main.c" "panel.c" "display.c" "render.c" "lvgl_app.c" "bench.c" "touch.c"
                    INCLUDE_DIRS ".")

# LP-core firmware: sole owner of the panel I2C bus (touch + ATtiny88).
# Generates ulp_touch.h/.ld/.bin; HP sources access the shared mailbox
# through the generated header (see lp_touch.h).
ulp_embed_binary(ulp_touch "lp/lp_touch.c" "touch.c;panel.c;lp_touch.h")

# The perf monitor label refreshes every 300 ms by default; each refresh
# lands after the refr timer has already run in that handler call and
# costs a whole extra refr pass + frame (second flip waits for the next
# boundary) - visible as a periodic FPS dip. Refresh once per second.
idf_component_get_property(lvgl_lib lvgl__lvgl COMPONENT_LIB)
target_compile_definitions(${lvgl_lib} PRIVATE LV_SYSMON_REFR_PERIOD_DEF=1000)
