#!/usr/bin/env python3
"""Render a simple digital timing diagram (SVG) from build/oa_trace.csv."""
import csv
import sys

SIGNALS = [
    ("a", "a"),
    ("b", "b"),
    ("x", "x (упр. 1)"),
    ("y", "y (упр. 2)"),
    ("c", "c"),
    ("d", "d"),
]

ROW_H = 34
LEFT = 90
TOP = 30
PX_NS = 1.25


def main(src: str, dst: str) -> None:
    with open(src, newline="") as fh:
        rows = list(csv.DictReader(fh))
    if not rows:
        raise SystemExit("empty trace")

    t_end = float(rows[-1]["t"])
    width = int(LEFT + t_end * PX_NS + 40)
    height = int(TOP + ROW_H * len(SIGNALS) + 40)

    out = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" '
        f'viewBox="0 0 {width} {height}" font-family="monospace" font-size="13">',
        f'<rect width="{width}" height="{height}" fill="white"/>',
        f'<text x="{LEFT}" y="18" font-size="15" font-weight="bold">'
        "ЛР1, вариант 4: временные диаграммы ячейки ОА</text>",
    ]

    # grid + time labels every 50 ns
    t = 0.0
    while t <= t_end:
        x = LEFT + t * PX_NS
        out.append(f'<line x1="{x:.1f}" y1="{TOP}" x2="{x:.1f}" y2="{height-25}" '
                   'stroke="#eeeeee" stroke-width="1"/>')
        out.append(f'<text x="{x:.1f}" y="{height-10}" fill="#888" text-anchor="middle" '
                   f'font-size="10">{int(t)}</text>')
        t += 50

    for i, (key, label) in enumerate(SIGNALS):
        y0 = TOP + i * ROW_H
        hi = y0 + 6
        lo = y0 + ROW_H - 10
        out.append(f'<text x="6" y="{lo}" fill="#333">{label}</text>')

        # build step-wise polyline
        pts = []
        prev = None
        for row in rows:
            val = row[key]
            if val != prev:
                x = LEFT + float(row["t"]) * PX_NS
                level = hi if val == "1" else lo
                if prev is not None:
                    pts.append((x, hi if prev == "1" else lo))
                pts.append((x, level))
                prev = val
        x = LEFT + t_end * PX_NS
        if prev is not None:
            pts.append((x, hi if prev == "1" else lo))

        d = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
        out.append(f'<polyline points="{d}" fill="none" stroke="#0b6" stroke-width="2"/>')

    # axis
    out.append(f'<line x1="{LEFT}" y1="{TOP}" x2="{LEFT}" y2="{height-25}" '
               'stroke="#999" stroke-width="1"/>')
    out.append(f'<text x="{LEFT-6}" y="{height-10}" fill="#888" font-size="10" text-anchor="end">ns</text>')
    out.append("</svg>")

    with open(dst, "w") as fh:
        fh.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
