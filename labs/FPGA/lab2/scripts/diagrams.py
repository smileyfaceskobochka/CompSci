#!/usr/bin/env python3
"""Generate the SVG figures used by docs/report.typ (lab 2, variant 19).

Four figures:
  fig_cell_raw.svg  - the variant-19 formula as a six-term AND/OR tree
  fig_cell.svg      - the minimized cell F = a | b | ~x | y, c = x&F, d = y&F
  fig_matrix.svg    - the homogeneous 8x8 matrix with row/column reduction
  fig_structure.svg - top-level structure: PC - FT245R - USBBridge - PLL - matrix

Run from lab2/:  python3 scripts/diagrams.py
"""

from __future__ import annotations

import pathlib

OUT = pathlib.Path(__file__).resolve().parent.parent / "docs"

FONT = "font-family='DejaVu Sans, sans-serif'"
MONO = "font-family='DejaVu Sans Mono, monospace'"
INK = "#111111"
WIRE = "#111111"
FAINT = "#8a8a8a"
GREEN = "#0b6"


def svg(w: int, h: int, body: str) -> str:
    return (
        f"<svg xmlns='http://www.w3.org/2000/svg' width='{w}' height='{h}' "
        f"viewBox='0 0 {w} {h}'>\n"
        f"<defs><marker id='arr' viewBox='0 0 10 10' refX='9' refY='5' "
        f"markerWidth='7' markerHeight='7' orient='auto-start-reverse'>"
        f"<path d='M0,0 L10,5 L0,10 z' fill='{WIRE}'/></marker></defs>\n"
        f"<rect width='{w}' height='{h}' fill='white'/>\n"
        f"<g stroke='{WIRE}' stroke-width='1.6' fill='none' "
        f"stroke-linecap='round' stroke-linejoin='round'>\n{body}\n</g>\n</svg>\n"
    )


def text(x, y, s, size=15, anchor="start", weight="normal", fill=INK, family=FONT):
    return (
        f"<text x='{x}' y='{y}' font-size='{size}' text-anchor='{anchor}' "
        f"font-weight='{weight}' fill='{fill}' {family}>{s}</text>"
    )


def wire(*pts, dashed=False, color=WIRE, width=1.6):
    d = " ".join(f"{x},{y}" for x, y in pts)
    dash = " stroke-dasharray='5 4'" if dashed else ""
    return (
        f"<polyline points='{d}'{dash} stroke='{color}' stroke-width='{width}'/>"
    )


def dot(x, y):
    return f"<circle cx='{x}' cy='{y}' r='3.4' fill='{WIRE}' stroke='none'/>"


def and_gate(x, y, w=44, h=42):
    """AND gate; inputs on the left edge, output at (x+w, y+h/2)."""
    r = h / 2
    return (
        f"<path d='M{x},{y} H{x + w - r} A{r},{r} 0 0 1 {x + w - r},{y + h} "
        f"H{x} Z'/>"
    )


def or_gate(x, y, w=46, h=44):
    """OR gate pointing right; output tip at (x+w, y+h/2)."""
    return (
        f"<path d='M{x},{y} C {x + 14},{y + 4} {x + 26},{y + 12} {x + w},{y + h / 2} "
        f"C {x + 26},{y + h - 12} {x + 14},{y + h - 4} {x},{y + h} "
        f"C {x + 9},{y + h * 0.72} {x + 9},{y + h * 0.28} {x},{y} Z'/>"
    )


def not_gate(x, y, size=22):
    """NOT gate pointing right; input at x, output at x+size."""
    return (
        f"<path d='M{x},{y - size / 2} L{x + size},{y} L{x},{y + size / 2} Z'/>"
        f"<circle cx='{x + size + 5}' cy='{y}' r='4.5'/>"
    )


def box(x, y, w, h, title, sub=None, dashed=False, fill="none"):
    dash = " stroke-dasharray='5 4'" if dashed else ""
    s = f"<rect x='{x}' y='{y}' width='{w}' height='{h}' rx='7' fill='{fill}'{dash}/>"
    s += text(x + w / 2, y + (h / 2 - 5 if sub else h / 2 + 6), title, 15, "middle", "bold")
    if sub:
        s += text(x + w / 2, y + h / 2 + 15, sub, 12, "middle", "normal", "#444", MONO)
    return s


def arrow(x1, y1, x2, y2, label=None, lx=None, ly=None, dashed=False):
    dash = " stroke-dasharray='5 4'" if dashed else ""
    s = f"<line x1='{x1}' y1='{y1}' x2='{x2}' y2='{y2}' marker-end='url(#arr)'{dash}/>"
    if label:
        mx = lx if lx is not None else (x1 + x2) / 2
        my = ly if ly is not None else (y1 + y2) / 2 - 6
        s += text(mx, my, label, 12, "middle", "normal", "#333")
    return s


# ---------------------------------------------------------------- raw formula
def fig_cell_raw() -> str:
    """Variant 19 as a six-term sum-of-products tree (before minimization)."""
    W, H = 1050, 590
    b = []

    # (имя, список литералов)
    terms = [
        ("t1", ["y"]),
        ("t2", ["¬x", "¬y"]),
        ("t3", ["a"]),
        ("t4", ["b"]),
        ("t5", ["b", "y"]),
        ("t6", ["b", "b", "¬x"]),
    ]
    gx = 360
    rows = [48 + i * 68 for i in range(6)]
    or_x, or_y, or_w, or_h = 520, 44, 54, 400

    for i, (name, ins) in enumerate(terms):
        y = rows[i]
        b.append(and_gate(gx, y))
        b.append(text(gx - 6, y - 8, name, 12, "end", "normal", FAINT))
        n = len(ins)
        if n == 1:
            ys = [y + 21]
        elif n == 2:
            ys = [y + 13, y + 29]
        else:
            ys = [y + 7, y + 21, y + 35]
        for label, iy in zip(ins, ys):
            b.append(wire((gx - 30, iy), (gx, iy)))
            b.append(text(gx - 36, iy + 4, label, 14, "end", "normal", "#222", MONO))
        # выход члена заводится в соответствующий вход вентиля ИЛИ
        or_in_y = or_y + (i + 0.5) * or_h / 6
        b.append(wire((gx + 44, y + 21), (462 + i * 7, y + 21),
                      (462 + i * 7, or_in_y), (or_x, or_in_y)))

    b.append(or_gate(or_x, or_y, or_w, or_h))
    f_tip_x = or_x + or_w
    f_tip_y = or_y + or_h / 2

    # Шина F и два выходных вентиля И (c = x & F, d = y & F).
    rail_x = 650
    b.append(wire((f_tip_x, f_tip_y), (rail_x, f_tip_y)))
    b.append(dot(f_tip_x + 20, f_tip_y))
    b.append(text(f_tip_x + 30, f_tip_y + 6, "F", 18, "start", "bold"))

    gx2 = 710
    for i, (sig, sel) in enumerate((("c", "x"), ("d", "y"))):
        y = 92 + i * 122
        in_f = y + 13
        in_sel = y + 29
        b.append(wire((rail_x, in_f), (gx2, in_f)))
        b.append(dot(rail_x, in_f))
        b.append(wire((gx2 - 38, in_sel), (gx2, in_sel)))
        b.append(text(gx2 - 44, in_sel + 4, sel, 14, "end", "normal", "#222", MONO))
        b.append(and_gate(gx2, y))
        b.append(wire((gx2 + 44, y + 21), (gx2 + 76, y + 21)))
        b.append(text(gx2 + 82, y + 27, sig, 18, "start", "bold"))
        b.append(text(gx2 + 104, y + 27, f"= {sel} ∧ F", 13, "start", "normal", "#333"))
    b.append(wire((rail_x, 105), (rail_x, 244)))
    b.append(dot(rail_x, 244))

    b.append(text(24, 496,
                  "Исходная формула: F = y ∨ (¬x ∧ ¬y) ∨ a ∨ b ∨ (b ∧ y) ∨ (b ∧ b ∧ ¬x)",
                  15, "start", "normal", "#333"))
    b.append(text(24, 524,
                  "После минимизации: F = y ∨ ¬x ∨ a ∨ b;   c = x ∧ F;   d = y ∧ F",
                  14, "start", "normal", "#333"))
    b.append(text(24, 552,
                  "t3, t4 — одновходовые члены (A и B); t1 = D; t2 = ¬C ∧ ¬D; "
                  "t5 = B ∧ D; t6 = B ∧ B ∧ ¬C",
                  12, "start", "normal", FAINT))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------ minimized cell
def fig_cell() -> str:
    W, H = 920, 340
    b = []

    # Входы a, b, x, y.
    for name, y in (("a", 70), ("b", 110), ("x", 205), ("y", 250)):
        b.append(text(28, y + 5, name, 17, "middle", "bold"))
        end = 232 if name == "x" else 320
        b.append(wire((44, y), (end, y)))

    # ¬x формируется вентилем НЕ и подаётся на третий вход ИЛИ.
    b.append(not_gate(232, 205))
    b.append(text(244, 190, "¬x", 12, "middle", "normal", "#333"))
    b.append(wire((263, 205), (320, 205), (320, 150), (400, 150)))

    # Входы ИЛИ: a, b, ¬x, y.
    b.append(wire((320, 70), (320, 66), (400, 66)))
    b.append(wire((320, 110), (320, 108), (400, 108)))
    b.append(wire((320, 250), (320, 192), (400, 192)))

    b.append(or_gate(400, 45, 56, 170))

    # Выход F и два вентиля И.
    b.append(wire((456, 130), (540, 130)))
    b.append(dot(480, 130))
    b.append(text(486, 124, "F = a ∨ b ∨ ¬x ∨ y", 13, "start", "bold", "#333"))
    b.append(wire((540, 71), (540, 181)))

    gx = 630
    for i, (sig, sel, y) in enumerate((("c", "x", 58), ("d", "y", 168))):
        b.append(wire((540, y + 13), (gx, y + 13)))
        b.append(dot(540, y + 13))
        b.append(wire((gx - 34, y + 29), (gx, y + 29)))
        b.append(text(gx - 40, y + 33, sel, 15, "end", "normal", "#222", MONO))
        b.append(and_gate(gx, y, 46, 44))
        b.append(wire((gx + 46, y + 22), (gx + 80, y + 22)))
        b.append(text(gx + 88, y + 28, sig, 18, "start", "bold"))
        b.append(text(gx + 110, y + 28, f"= {sel} ∧ F", 14, "start", "normal", "#333"))

    b.append(text(24, 300,
                  "После минимизации: F = a ∨ b ∨ ¬x ∨ y; выходы c = x ∧ F, d = y ∧ F. "
                  "Входы x и y на выходных вентилях — те же управляющие цепи.",
                  12, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------------- matrix
def fig_matrix() -> str:
    W, H = 1080, 730
    b = []

    x0, y0 = 185, 135
    step = 54
    side = 42
    grid_w = 7 * step + side
    grid_h = 7 * step + side

    # Подложка: линии A[i] по строкам и B[j] по столбцам.
    for i in range(8):
        cy = y0 + i * step + side / 2
        b.append(wire((x0 - 55, cy), (x0 + grid_w, cy), color="#cfcfcf", width=1.2))
        b.append(text(x0 - 62, cy + 5, f"A[{i}]", 12, "end", "normal", "#555", MONO))
    for j in range(8):
        cx = x0 + j * step + side / 2
        b.append(wire((cx, y0 - 55), (cx, y0 + grid_h), color="#cfcfcf", width=1.2))
        b.append(text(cx, y0 - 62, f"B[{j}]", 12, "middle", "normal", "#555", MONO))

    # 64 одинаковые ячейки.
    for i in range(8):
        for j in range(8):
            cx = x0 + j * step
            cy = y0 + i * step
            b.append(
                f"<rect x='{cx}' y='{cy}' width='{side}' height='{side}' rx='5' "
                f"fill='white' stroke='{WIRE}' stroke-width='1.3'/>"
            )
            b.append(text(cx + side / 2, cy + side / 2 + 4, "ОА", 11, "middle",
                          "bold", "#222"))

    # Стрелки c из строк в строковые ИЛИ и out0[i].
    for i in range(8):
        cy = y0 + i * step + side / 2
        b.append(arrow(x0 + grid_w + 4, cy, 650, cy))
        b.append(f"<rect x='650' y='{cy - 16}' width='54' height='32' rx='6' fill='white'/>")
        b.append(text(677, cy + 5, "ИЛИ", 11, "middle", "bold"))
        b.append(arrow(704, cy, 770, cy))
        b.append(text(780, cy + 5, f"out0[{i}]", 12, "start", "normal", "#222", MONO))

    # Стрелки d из столбцов в столбцовые ИЛИ и out1[j].
    for j in range(8):
        cx = x0 + j * step + side / 2
        b.append(arrow(cx, y0 + grid_h + 4, cx, 610))
        b.append(f"<rect x='{cx - 22}' y='610' width='44' height='32' rx='6' fill='white'/>")
        b.append(text(cx, 631, "ИЛИ", 10, "middle", "bold"))
        b.append(arrow(cx, 642, cx, 676))
        b.append(text(cx, 696, f"out1[{j}]", 10, "middle", "normal", "#222", MONO))

    # Пояснение к одной ячейке.
    b.append(f"<rect x='850' y='118' width='212' height='262' rx='8' "
             f"fill='#fafafa' stroke='{FAINT}' stroke-width='1.2' "
             f"stroke-dasharray='5 4'/>")
    b.append(text(956, 146, "Ячейка (i, j)", 15, "middle", "bold"))
    lines = [
        "a = A[i]",
        "b = B[j]",
        "x = X,  y = Y",
        "",
        "F = a ∨ b ∨ ¬x ∨ y",
        "c = x ∧ F",
        "d = y ∧ F",
        "",
        "c → ИЛИ по строке i",
        "d → ИЛИ по столбцу j",
    ]
    for k, line in enumerate(lines):
        b.append(text(864, 176 + k * 17, line, 11, "start", "normal", "#333", MONO))
    b.append(text(864, 350, "все 64 ячейки — один модуль", 10, "start", "normal", FAINT))
    b.append(text(864, 364, "oa_cell (однородность)", 10, "start", "normal", FAINT))

    b.append(text(24, 24,
                  "Матричная структура 8×8: A[i] — вход строки, B[j] — вход столбца; "
                  "X и Y — общие управляющие сигналы всех ячеек.",
                  13, "start", "normal", "#333"))
    b.append(text(24, 44,
                  "out0[i] = c(i,0) ∨ … ∨ c(i,7);   out1[j] = d(0,j) ∨ … ∨ d(7,j).",
                  13, "start", "normal", "#333"))
    b.append(text(24, 720,
                  "Серые линии показывают, что каждая ячейка строки i получает A[i], "
                  "а каждая ячейка столбца j — B[j].",
                  11, "start", "normal", FAINT))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------------ structure
def fig_structure() -> str:
    W, H = 1000, 370
    b = []

    b.append(box(20, 45, 160, 62, "ПК", "USB host"))
    b.append(box(220, 45, 150, 62, "FT245R", "USB 2.0"))
    b.append(box(410, 35, 200, 100, "USBBridge", "VHDL"))
    b.append(box(690, 35, 200, 100, "oa_matrix 8×8", "64 × oa_cell"))
    b.append(box(220, 215, 150, 62, "Генератор", "25 МГц"))
    b.append(box(410, 215, 200, 62, "PLL1", "делитель 25"))
    b.append(box(690, 215, 200, 62, "LED0..7", "active-low"))

    b.append(arrow(180, 76, 220, 76, "USB", 200, 68))
    b.append(arrow(370, 62, 410, 62, "D[7:0]", 390, 54))
    b.append(arrow(410, 90, 370, 90, "WR, RDn", 390, 108))
    b.append(arrow(610, 52, 690, 52, "A[7:0]", 650, 44))
    b.append(arrow(610, 74, 690, 74, "B[7:0]", 650, 88))
    b.append(arrow(610, 98, 690, 98, "X, Y", 650, 112))
    b.append(arrow(690, 124, 610, 124, "out0, out1", 650, 140))
    b.append(arrow(510, 215, 510, 135, "CLKIN 1 МГц", 510, 180))
    b.append(arrow(370, 246, 410, 246, "clk_25mhz", 390, 238))
    b.append(arrow(790, 135, 790, 215, "out0[0], out1[0], стробы", 790, 180))

    b.append(text(20, 330, "lr2_top — ПЛИС EP3C5E144C8N, Quartus II 13.1",
                  13, "start", "normal", "#333"))
    b.append(text(20, 352, "BusOut[7:0] = out0, BusOut[15:8] = out1; "
                  "P[15:0] = {out1, out0}",
                  11, "start", "normal", FAINT))
    return svg(W, H, "\n".join(b))


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for name, fn in (
        ("fig_cell_raw.svg", fig_cell_raw),
        ("fig_cell.svg", fig_cell),
        ("fig_matrix.svg", fig_matrix),
        ("fig_structure.svg", fig_structure),
    ):
        (OUT / name).write_text(fn(), encoding="utf-8")
        print("wrote", OUT / name)


if __name__ == "__main__":
    main()
