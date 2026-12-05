#!/usr/bin/env python3
"""Render a digital timing diagram (SVG) from build/pe_trace.csv.

Signals may be single-bit (step waveform) or multi-bit buses (hex labels).
Run from lab3/:  python3 scripts/wave_svg.py build/pe_trace.csv docs/waveform.svg
"""
import csv
import sys

SIGNALS = [
    ("start", "start", 1),
    ("op", "op[1:0]", 2),
    ("a", "A[7:0]", 8),
    ("b", "B[7:0]", 8),
    ("regA", "regA[7:0]", 8),
    ("regB", "regB[7:0]", 8),
    ("regX", "regX[7:0]", 8),
    ("regY", "regY[7:0]", 8),
    ("zf", "ZF", 1),
    ("cf", "CF", 1),
    ("busy", "busy", 1),
    ("done", "done", 1),
]

ROW_H = 34
BUS_H = 20
LEFT = 110
TOP = 44
PX_NS = 3.2


def value(v: str) -> int:
    return int(v, 16)


def main(src: str, dst: str) -> None:
    with open(src, newline="") as fh:
        rows = list(csv.DictReader(fh))
    if not rows:
        raise SystemExit("empty trace")

    t_end = float(rows[-1]["t"])
    width = int(LEFT + t_end * PX_NS + 50)
    height = int(TOP + ROW_H * len(SIGNALS) + 55)

    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" font-family="monospace" font-size="13">',
        f'<rect width="{width}" height="{height}" fill="white"/>',
        f'<text x="{LEFT}" y="20" font-size="15" font-weight="bold">'
        "ЛР3, вариант 19: временные диаграммы процессорного элемента</text>",
        f'<text x="{LEFT}" y="36" font-size="11" fill="#555">'
        "op=0: X=1,Y=0;  op=1: X=0,Y=1;  op=2/3: X=Y=1</text>",
    ]

    # Сетка и подписи времени.
    t = 0.0
    while t <= t_end:
        x = LEFT + t * PX_NS
        out.append(f'<line x1="{x:.1f}" y1="{TOP}" x2="{x:.1f}" y2="{height-25}" '
                   'stroke="#eeeeee" stroke-width="1"/>')
        out.append(f'<text x="{x:.1f}" y="{height-10}" fill="#888" text-anchor="middle" '
                   f'font-size="10">{int(t)}</text>')
        t += 50

    # Вертикальные линии на границах тактов (каждые 10 нс).
    t = 0.0
    while t <= t_end:
        x = LEFT + t * PX_NS
        out.append(f'<line x1="{x:.1f}" y1="{TOP}" x2="{x:.1f}" y2="{height-25}" '
                   'stroke="#f6f6f6" stroke-width="1"/>')
        t += 10

    for i, (key, label, bits) in enumerate(SIGNALS):
        y0 = TOP + i * ROW_H
        hi = y0 + 6
        lo = y0 + ROW_H - 9
        mid = (hi + lo) / 2
        out.append(f'<text x="6" y="{mid + 4:.1f}" fill="#333">{label}</text>')

        if bits == 1:
            pts = []
            prev = None
            for row in rows:
                v = value(row[key])
                if v != prev:
                    x = LEFT + float(row["t"]) * PX_NS
                    level = hi if v else lo
                    if prev is not None:
                        pts.append((x, hi if prev else lo))
                    pts.append((x, level))
                    prev = v
            x = LEFT + t_end * PX_NS
            if prev is not None:
                pts.append((x, hi if prev else lo))
            d = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
            out.append(f'<polyline points="{d}" fill="none" stroke="#0b6" stroke-width="2"/>')
        else:
            # Шинная линия: горизонтальные сегменты с подписями hex.
            start_t = 0.0
            prev = value(rows[0][key])
            segs = []
            for row in rows[1:]:
                v = value(row[key])
                if v != prev:
                    now = float(row["t"])
                    segs.append((start_t, now, prev))
                    start_t = now
                    prev = v
            segs.append((start_t, t_end, prev))
            for (t0, t1, v) in segs:
                x0 = LEFT + t0 * PX_NS
                x1 = LEFT + t1 * PX_NS
                if x1 - x0 < 1:
                    continue
                out.append(f'<line x1="{x0:.1f}" y1="{mid:.1f}" x2="{x1:.1f}" '
                           f'y2="{mid:.1f}" stroke="#0b6" stroke-width="2"/>')
                if x1 - x0 > 18:
                    out.append(f'<text x="{(x0 + x1) / 2:.1f}" y="{mid - 5:.1f}" '
                               f'fill="#087" text-anchor="middle" font-size="10">'
                               f'{v:02X}</text>')
                # Небольшой наклон на фронте изменения шины.
                out.append(f'<line x1="{x0 - 3:.1f}" y1="{mid - 5:.1f}" '
                           f'x2="{x0 + 3:.1f}" y2="{mid + 5:.1f}" '
                           'stroke="#0b6" stroke-width="2"/>')

    out.append(f'<line x1="{LEFT}" y1="{TOP}" x2="{LEFT}" y2="{height-25}" '
               'stroke="#999" stroke-width="1"/>')
    out.append(f'<text x="{LEFT-6}" y="{height-10}" fill="#888" font-size="10" '
               'text-anchor="end">ns</text>')
    out.append("</svg>")

    with open(dst, "w") as fh:
        fh.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
