# Лабораторная работа №2 (FOCA), вариант 19

Функциональная модель 8-разрядного арифметико-логического блока по таблице 4.2
методических указаний (вариант 19): микрооперации **24** (подсчёт
комбинаций «00» в младших четырёх разрядах кода `X`, управляющий сигнал `v0`)
и **11** (циклический сдвиг кода `Y` влево на один разряд, сигнал `v1`);
логическое условие — равенство результата нулю (`Z`).

```
LS0 (MO24): p2=~x3&~x2, p1=~x2&~x1, p0=~x1&~x0; счётчик c1c0 = p2+p1+p0;
            A = v0 ? c : 0
LS1 (MO11): B = v1 ? rotl1(Y) : 0
LS2:        W = A OR B;  Z = 1 при W = 0
```

## Файлы

| Файл | Назначение |
|---|---|
| `lab2_model.xlsx` | рабочая книга: экранная форма на листе `lab2` (входы `X`, `Y`, `v0`, `v1`; строки LS0/LS1/LS2; `Z`; десятичные индикаторы; фрагмент схемы) |
| `lab2.circ` | схема Logisim: пины `x3..x0`, `y7..y0`, `v0`, `v1`, выход `Z`; 16 И, 16 ИЛИ, 2 XOR, 5 НЕ, туннели по именам сигналов |
| `report.typ`, `report.pdf` | отчёт по шаблону `labs/style/lab-style-strab.typ`, схемы нарисованы CeTZ |
| `scripts/build_circ_v19.py` | генератор `lab2.circ` + симулятор проверки всех комбинаций |
| `scripts/build_model.py` | сборка `lab2_model.xlsx` и `docs/truth_table.csv` |
| `scripts/verify_model.py` | проверка: симуляция `.circ` (16384 комбинаций) |
| `scripts/lab2_templates.circ` | фикстура шаблонов компонентов (копия старой схемы умножителя) |
| `docs/fig_circ.png` | экспорт `lab2.circ` из Logisim (printer view) |
| `docs/fig_circ_sheet.png` | верхний фрагмент экспорта, встроен в экранную форму |
| `docs/evidence/excel_screen.png` | скриншот экранной формы из `.xlsx` |
| `docs/evidence/excel_screen_zoom_input.png` | увеличенный фрагмент: входы и LS0 |
| `docs/truth_table.csv` | примеры из таблицы результатов отчёта |

## Пересборка

```bash
# схема (нужен venv с пакетами из build-скриптов: openpyxl, pillow)
python3 labs/FundOfCompArch/lab2/scripts/build_circ_v19.py --verify

# экспорт схемы в PNG (Logisim, printer view), затем верхний фрагмент для листа
./labs/FundOfCompArch/tools/export_circ.sh \
    labs/FundOfCompArch/lab2/lab2.circ labs/FundOfCompArch/lab2/docs/fig_circ.png 2 true
python3 - <<'EOF'
from PIL import Image
im = Image.open("labs/FundOfCompArch/lab2/docs/fig_circ.png")
w, h = im.size
im.crop((0, 0, w, int(h * 0.55))).save("labs/FundOfCompArch/lab2/docs/fig_circ_sheet.png")
EOF

# модель Excel
/tmp/opencode/venv2/bin/python3 labs/FundOfCompArch/lab2/scripts/build_model.py

# скриншоты экранной формы
soffice --headless --convert-to pdf --outdir /tmp/opencode \
    labs/FundOfCompArch/lab2/lab2_model.xlsx
pdftoppm -png -r 150 -f 1 -l 1 /tmp/opencode/lab2_model.pdf /tmp/opencode/sheet1

# отчёт
typst compile --root . labs/FundOfCompArch/lab2/report.typ
```

## Проверка

- `build_circ_v19.py --verify`: парсит сгенерированный `.circ`, симулирует
  все 16384 комбинации (`x0..x3` × `y0..y7` × `v0` × `v1`) и сверяет `W`/`Z`
  с эталонной формулой — **PASS**.
- Модель Excel дополнительно пересчитывалась в LibreOffice на выборке
  входов (включая все строки таблицы результатов отчёта) — расхождений нет.
