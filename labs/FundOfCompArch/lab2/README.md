# Лабораторная работа №2 (FOCA), вариант 19

Функциональная модель комбинационного умножителя 4-разрядного двоичного числа
на 7:

```
Y = V0 ? 7·X : 0,   X = 0..15,   Y = 0..105 (7 бит)
S = y6 (старший/знаковый разряд),  Z = 1 при Y = 0
```

Задача соответствует пункту «Комбинационная схема умножения 4-разрядного
двоичного числа на семь» из таблицы 4.1 методички. В исходной схеме
`lab2.circ` и в отчёте закреплён номер варианта 19; в списке таблицы 4.1
этот пункт является 18-м содержательным пунктом — это одна и та же задача.

## Экранная форма

Лист `lab2` оформлен в стиле lab1: сверху — панель с живыми ячейками, ниже —
фрагмент реального экспорта схемы из `lab2.circ`.

- панель содержит реальные ячейки и формулы:
  `X` (C6:F6), `V0` (K6), `8X` (C10:I10), `X` (C14:I14), `7X` (C15:I15),
  заёмы `b1…b5` (D16:H16), `Y` (C20:I20), `Y(10)` (D23), `S` (G23),
  `Z` (I23), `Y(2)` (D24);
- контрольные поля `X(10)`, `V0`, `X·7`, `Проверка`, `DEC2BIN` и итоговая
  строка расположены справа от панели;
- ниже панели размещён `docs/fig_circ_sheet.png` — фрагмент экспорта
  `lab2.circ` через Logisim; он не перекрывает ячейки.

Отдельные листы:

- `Таблица_истинности` — 16 строк при `V0 = 1`;
- `Проверка_32` — 32 набора (16 значений `X` × 2 значения `V0`).

## Файлы

| Файл | Назначение |
|------|------------|
| `lab2_model.xlsx` | рабочая книга: экранная форма + таблица истинности + проверка 32 |
| `report.typ`, `report.pdf` | отчёт по шаблону `labs/style/lab-template.typ` |
| `docs/fig_circ.png` | полный экспорт `lab2.circ` из Logisim (1692×2578) |
| `docs/fig_circ_top.png` | входной/выходной блок: X, сдвигатель, splitter Y, флаги S/Z |
| `docs/fig_circ_logic_y6_y4.png` | блок логики y6…y4 |
| `docs/fig_circ_logic_y3_y2.png` | блок логики y3, y2 |
| `docs/fig_circ_logic_y1_y0.png` | блок логики y1, y0 |
| `docs/fig_circ_sheet.png` | фрагмент экспорта для листа Excel (входной/выходной блок) |
| `docs/truth_table.csv` | 16 строк таблицы истинности + поведение при `V0 = 0` |
| `docs/evidence/excel_screen.png` | общий вид экранной формы из реального `.xlsx` |
| `docs/evidence/excel_screen_zoom_input.png` | увеличенный фрагмент формы: ввод и промежуточные сигналы |
| `docs/evidence/excel_screen_zoom_output.png` | увеличенный фрагмент формы: выходы и признаки |
| `docs/evidence/lab2_model.pdf` | PDF-экспорт книги |
| `docs/evidence/verify.log` | протокол проверки |
| `scripts/build_model.py` | сборка `lab2_model.xlsx` и CSV |
| `scripts/verify_model.py` | пересчёт в LibreOffice и проверка 32 наборов + 3 примеров экранной формы |

## Пересборка

Нужны Python с `openpyxl`, LibreOffice, Logisim-evolution и ImageMagick.
В этом окружении использовался venv `/tmp/opencode/venv`.

Сначала экспорт схемы и кропы:

```bash
cd /home/lsnko/Documents/Development/CompSci
./labs/FundOfCompArch/tools/export_circ.sh \
    labs/FundOfCompArch/lab2/lab2.circ labs/FundOfCompArch/lab2/docs/fig_circ.png 2 true
magick labs/FundOfCompArch/lab2/docs/fig_circ.png -crop 1642x720+50+0 +repage \
    -bordercolor white -border 20 labs/FundOfCompArch/lab2/docs/fig_circ_top.png
magick labs/FundOfCompArch/lab2/docs/fig_circ.png -crop 720x1180+74+846 +repage \
    labs/FundOfCompArch/lab2/docs/fig_circ_logic_y6_y4.png
magick labs/FundOfCompArch/lab2/docs/fig_circ.png -crop 720x1000+954+846 +repage \
    labs/FundOfCompArch/lab2/docs/fig_circ_logic_y3_y2.png
magick labs/FundOfCompArch/lab2/docs/fig_circ.png -crop 920x552+434+2026 +repage \
    labs/FundOfCompArch/lab2/docs/fig_circ_logic_y1_y0.png
cp labs/FundOfCompArch/lab2/docs/fig_circ_top.png \
    labs/FundOfCompArch/lab2/docs/fig_circ_sheet.png
```

Затем модель и проверка:

```bash
cd /home/lsnko/Documents/Development/CompSci
/tmp/opencode/venv/bin/python3 labs/FundOfCompArch/lab2/scripts/build_model.py
/tmp/opencode/venv/bin/python3 labs/FundOfCompArch/lab2/scripts/verify_model.py
```

Отчёт:

```bash
cd /home/lsnko/Documents/Development/CompSci
typst compile --root . labs/FundOfCompArch/lab2/report.typ
```

## Проверка

`scripts/verify_model.py` пересчитывает `lab2_model.xlsx` в LibreOffice headless,
читает фактические значения формул с листа `Проверка_32` и сравнивает их с
эталоном `Y = V0 ? 7*X : 0`, `S = (Y >> 6) & 1`, `Z = (Y == 0)`. Дополнительно
пересчитываются три примера на самой экранной форме (`X=13, V0=1`;
`X=13, V0=0`; `X=0, V0=1`).

Последний результат:

```
SUMMARY: 32/32 PASS
RESULT: PASS (all 16 X values x 2 V0 values)
visible truth table (V0=1): 16/16 PASS
screen form examples: 3/3 PASS
```

## Признак S

Признак `S` сформирован так же, как в `lab2.circ`: `S = y6`, то есть это
старший (знаковый) разряд 7-разрядного результата. При `X = 0…9` результат
`7X ≤ 63`, поэтому `S = 0`; при `X = 10…15` результат `7X ≥ 70`, поэтому
`S = 1`. Например, для `X = 13`, `V0 = 1` модель даёт `Y = 91`, `S = 1`,
`Z = 0`. Если бы результат трактовался как беззнаковый и требовался `S = 0`,
можно было бы заменить формулу в `G23` на `=0`, но текущая модель сознательно
совпадает со схемой `lab2.circ`.
