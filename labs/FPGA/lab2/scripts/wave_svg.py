#!/usr/bin/env python3
"""Render a digital timing diagram (SVG) from build/matrix_trace.csv.

Шины A, B, out0, out1 показываются в шестнадцатеричном виде, одиночные
сигналы X и Y — обычной ступенчатой диаграммой. Стиль повторяет ЛР1.

Запуск из каталога lab2:
    python3 scripts/wave_svg.py build/matrix_trace.csv docs/waveform.svg
"""
import csv
import sys

# (ключ в CSV, подпись, тип)
SIGNALS = [
    ("A",    "A[7:0]",    "bus"),
    ("B",    "B[7:0]",    "bus"),
    ("X",    "X (упр. 1)", "bit"),
    ("Y",    "Y (упр. 2)", "bit"),
    ("out0", "out0[7:0]", "bus"),
    ("out1", "out1[7:0]", "bus"),
]

LEFT = 110
TOP = 46
PX_NS = 2.4
ROW_BIT = 34
ROW_BUS = 50
GRID_NS = 50


def _rows_height(kind: str) -> int:
    return ROW_BUS if kind == "bus" else ROW_BIT


def main(src: str, dst: str) -> None:
    with open(src, newline="") as fh:
        rows = list(csv.DictReader(fh))
    if not rows:
        raise SystemExit("empty trace")

    # Приводим время к float и сортируем на случай неупорядоченной трассы.
    for row in rows:
        row["t"] = float(row["t"])
    rows.sort(key=lambda r: r["t"])

    t_end = float(rows[-1]["t"])
    width = int(LEFT + t_end * PX_NS + 50)
    height = int(TOP + sum(_rows_height(k) for _, _, k in SIGNALS) + 52)

    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" font-family="monospace" font-size="13">',
        f'<rect width="{width}" height="{height}" fill="white"/>',
        f'<text x="{LEFT}" y="22" font-size="16" font-weight="bold">'
        "ЛР2, вариант 19: временные диаграммы матрицы 8×8</text>",
    ]

    # Сетка и подписи времени каждые 50 нс.
    t = 0.0
    while t <= t_end:
        x = LEFT + t * PX_NS
        out.append(f'<line x1="{x:.1f}" y1="{TOP}" x2="{x:.1f}" y2="{height-30}" '
                   'stroke="#eeeeee" stroke-width="1"/>')
        out.append(f'<text x="{x:.1f}" y="{height-14}" fill="#888" text-anchor="middle" '
                   f'font-size="10">{int(t)}</text>')
        t += GRID_NS

    y_cursor = TOP
    for key, label, kind in SIGNALS:
        rh = _rows_height(kind)
        y0 = y_cursor
        hi = y0 + 8
        lo = y0 + rh - 10
        mid = (hi + lo) / 2
        out.append(f'<text x="6" y="{mid + 4}" fill="#333">{label}</text>')

        if kind == "bit":
            # Ступенчатая диаграмма: начальное значение тянем от t = 0.
            pts = []
            prev = rows[0][key]
            pts.append((LEFT, hi if prev == "1" else lo))
            for row in rows[1:]:
                val = row[key]
                if val != prev:
                    x = LEFT + float(row["t"]) * PX_NS
                    pts.append((x, hi if prev == "1" else lo))
                    pts.append((x, hi if val == "1" else lo))
                    prev = val
            pts.append((LEFT + t_end * PX_NS, hi if prev == "1" else lo))
            d = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
            out.append(f'<polyline points="{d}" fill="none" stroke="#0b6" stroke-width="2"/>')
        else:
            # Шинная диаграмма: устойчивые участки на среднем уровне.
            seg_start = 0.0
            seg_val = rows[0][key]
            for row in rows[1:]:
                if row[key] != seg_val:
                    x1 = LEFT + seg_start * PX_NS
                    x2 = LEFT + float(row["t"]) * PX_NS
                    out.append(f'<line x1="{x1:.1f}" y1="{mid:.1f}" x2="{x2:.1f}" '
                               f'y2="{mid:.1f}" stroke="#0b6" stroke-width="2"/>')
                    if x2 - x1 > 30:
                        out.append(f'<text x="{(x1 + x2) / 2:.1f}" y="{mid - 5:.1f}" '
                                   f'fill="#087" text-anchor="middle" font-size="13">'
                                   f'{str(seg_val).upper()}</text>')
                    out.append(f'<line x1="{x2:.1f}" y1="{hi:.1f}" x2="{x2:.1f}" '
                               f'y2="{lo:.1f}" stroke="#0b6" stroke-width="1.4"/>')
                    seg_start = float(row["t"])
                    seg_val = row[key]
            x1 = LEFT + seg_start * PX_NS
            x2 = LEFT + t_end * PX_NS
            out.append(f'<line x1="{x1:.1f}" y1="{mid:.1f}" x2="{x2:.1f}" '
                       f'y2="{mid:.1f}" stroke="#0b6" stroke-width="2"/>')
            if x2 - x1 > 30:
                out.append(f'<text x="{(x1 + x2) / 2:.1f}" y="{mid - 5:.1f}" '
                           f'fill="#087" text-anchor="middle" font-size="13">'
                           f'{str(seg_val).upper()}</text>')

        y_cursor += rh

    # Ось времени.
    out.append(f'<line x1="{LEFT}" y1="{TOP}" x2="{LEFT}" y2="{height-30}" '
               'stroke="#999" stroke-width="1"/>')
    out.append(f'<text x="{LEFT-6}" y="{height-14}" fill="#888" font-size="10" '
               'text-anchor="end">нс</text>')
    out.append(f'<text x="{LEFT}" y="{height-2}" fill="#777" font-size="10">'
               "A, B, out0, out1 — шестнадцатеричные шины; X, Y — одиночные сигналы"
               "</text>")
    out.append("</svg>")

    with open(dst, "w") as fh:
        fh.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
