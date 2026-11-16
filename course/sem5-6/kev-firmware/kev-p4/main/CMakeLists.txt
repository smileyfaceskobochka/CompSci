idf_component_register(SRCS "main.c" "panel.c" "display.c" "render.c" "lvgl_app.c" "bench.c" "touch.c"
                    INCLUDE_DIRS ".")

# LP-core firmware: sole owner of the panel I2C bus (touch + ATtiny88).
# Generates ulp_touch.h/.ld/.bin; HP sources access the shared mailbox
# through the generated header (see lp_touch.h).
ulp_embed_binary(ulp_touch "lp/lp_touch.c" "touch.c;panel.c;lp_touch.h")
