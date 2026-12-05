# FOCA lab #1 — сдвигатель (вариант 14)

Логический сдвиг 8-разрядного кода вправо: `Y = X >> N`, `0 <= N <= 7`.
Старший разряд `x7` в исходном числе является знаковым, но при логическом
сдвиге не сохраняется: освободившиеся старшие разряды заполняются нулями.

## Что лежит в каталоге

| Файл | Назначение |
|---|---|
| `lab1_model.xlsx` | Рабочая функциональная модель: лист `lab1`, реальные формулы, стилизованная экранная форма и встроенная схема |
| `lab1_gates.circ` | Схема Logisim Evolution (3 NOT, 8 AND дешифратора, 36 AND матрицы, 7 OR, splitter) |
| `report.typ`, `report.pdf` | Отчёт по лабораторной работе |
| `docs/fig_circ.png` | Полный экспорт `lab1_gates.circ` из Logisim Evolution (printer view) |
| `docs/fig_circ_inputs.png` | Блок входов: разряды N, X и инверторы |
| `docs/fig_circ_dc.png` | Блок DC 3→8: дешифратор |
| `docs/fig_circ_logic_top.png` | Логика формирования выходов, часть 1 (y7…y4) |
| `docs/fig_circ_logic_mid.png` | Логика формирования выходов, часть 2 (y3, y2) |
| `docs/fig_circ_logic_bottom.png` | Логика формирования выходов, часть 3 (y1, y0 и splitter) |
| `docs/evidence/form_full.png` | Общий вид экранной формы |
| `docs/evidence/form_panel.png` | Увеличенная панель сигналов X, N, d, y |
| `docs/evidence/excel_screen.pdf` | PDF-экспорт листа `lab1` из LibreOffice |
| `docs/evidence/verify.log` | Протокол полного перебора |
| `docs/truth_table.csv` | Компактная таблица примеров |
| `docs/truth_table_full.csv` | Все 2048 проверенных наборов |

Исходная книга `../FundOfCompArch-labs.xlsx` не изменялась; рабочая копия
получена из неё.

## Как пересобрать

Из корня репозитория `CompSci`:

```bash
# 1. Экспортировать схему из Logisim (PNG, printer view, scale 3)
./labs/FundOfCompArch/tools/export_circ.sh \
    labs/FundOfCompArch/lab1/lab1_gates.circ \
    labs/FundOfCompArch/lab1/docs/fig_circ.png 3 true

# 2. Собрать lab1_model.xlsx, встроить фрагмент .circ и экспортировать форму
python3 labs/FundOfCompArch/lab1/scripts/build_model.py

# 3. Полный перебор 2048 наборов (нужен LibreOffice/UNO)
python3 labs/FundOfCompArch/lab1/scripts/verify_model.py

# 4. Собрать отчёт
typst compile --root . labs/FundOfCompArch/lab1/report.typ
```

`build_model.py` использует `soffice`, `pdftoppm` и PIL; фрагменты для отчёта
нарезаны из `docs/fig_circ.png`. `verify_model.py` использует `soffice` с
Python-модулем `uno`.

## Результат проверки

Полный перебор `N = 0..7`, `X = 0..255`:

```
N=0: 256/256   N=1: 256/256   N=2: 256/256   N=3: 256/256
N=4: 256/256   N=5: 256/256   N=6: 256/256   N=7: 256/256
RESULT: 2048/2048 PASS
```

Контрольные точки:

- `N = 5`, `X = 181`: `d5 = 1`, `Y = 5`;
- `N = 2`, `X = 165`: `Y = 41`.

Подробности — в `docs/evidence/verify.log`.
