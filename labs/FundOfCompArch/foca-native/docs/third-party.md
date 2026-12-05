# Third-party assets and licenses

## Google Material Design Icons

Toolbar icons in `foca-muu` are rendered from the official
[Material Design Icons](https://github.com/google/material-design-icons) font.
The font and codepoints are embedded in the binary:

- `crates/muu/assets/MaterialIcons-Regular.ttf`
- `crates/muu/assets/MaterialIcons-Regular.codepoints`
- license: Apache License 2.0,
  `crates/muu/assets/LICENSE-material-design-icons.txt`

Codepoints used:

| Action | Icon | Codepoint |
|---|---|---|
| Открыть | `folder_open` | `e2c8` |
| Сохранить | `save` | `e161` |
| Копировать | `content_copy` | `e14d` |
| Вставить | `content_paste` | `e14f` |
| Вырезать | `content_cut` | `e14e` |
| Очистить | `clear` | `e14c` |
| Выполнить | `play_arrow` | `e037` |
| Пауза | `pause` | `e034` |
| Шаг | `skip_next` | `e044` |
| Сброс | `restart_alt` | `f053` |
| Точка останова | `adjust` | `e39e` |

The icons are loaded as a separate `FontFamily::Name("material")`; text
labels continue to use the normal Cyrillic-capable font.

## Rust dependencies

- `eframe`/`egui` 0.38 — MIT OR Apache-2.0
- `rfd` 0.18 — MIT
- `anyhow` 1.0 — MIT OR Apache-2.0

See the respective crates for full license texts.
