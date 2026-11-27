#!/usr/bin/env python3
"""Generate the SVG figures used by docs/report.typ.

Three figures:
  fig_cell_raw.svg    - the variant-4 formula as an AND/OR tree (as задано)
  fig_cell.svg        - the minimized cell (F = b, c = x&b, d = y&b)
  fig_structure.svg   - top-level structure of the project

Run from lab1/:  python3 scripts/diagrams.py
"""

from __future__ import annotations

import pathlib

OUT = pathlib.Path(__file__).resolve().parent.parent / "docs"

FONT = "font-family='DejaVu Sans, sans-serif'"
MONO = "font-family='DejaVu Sans Mono, monospace'"
INK = "#111111"
WIRE = "#111111"
FAINT = "#8a8a8a"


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


def wire(*pts, dashed=False):
    d = " ".join(f"{x},{y}" for x, y in pts)
    dash = " stroke-dasharray='5 4'" if dashed else ""
    return f"<polyline points='{d}'{dash}/>"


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


def box(x, y, w, h, title, sub=None, dashed=False):
    dash = " stroke-dasharray='5 4'" if dashed else ""
    s = f"<rect x='{x}' y='{y}' width='{w}' height='{h}' rx='7'{dash}/>"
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
    """The formula of the variant as a five-term AND/OR tree."""
    W, H = 780, 430
    b = []

    terms = [
        ("t1", ["b", "~y", "~y"]),
        ("t2", ["b"]),
        ("t3", ["b", "~b", "b"]),
        ("t4", ["b"]),
        ("t5", ["~a", "b"]),
    ]
    gx = 330
    rows = [45, 110, 175, 240, 305]
    or_x, or_y = 500, 55

    for i, (name, ins) in enumerate(terms):
        y = rows[i]
        b.append(and_gate(gx, y))
        b.append(text(gx - 6, y - 6, name, 12, "end", "normal", FAINT))
        n = len(ins)
        if n == 1:
            ys = [y + 21]
        elif n == 2:
            ys = [y + 13, y + 29]
        else:
            ys = [y + 7, y + 21, y + 35]
        for label, iy in zip(ins, ys):
            b.append(wire((gx - 22, iy), (gx, iy)))
            b.append(text(gx - 28, iy + 4, label, 13, "end", "normal", "#222", MONO))
        # output routed into the matching OR input
        b.append(wire((gx + 44, y + 21), (460 + i * 7, y + 21),
                      (460 + i * 7, or_y + 22 + i * 44), (or_x + 6, or_y + 22 + i * 44)))

    # F feeds both output gates
    b.append(or_gate(or_x, or_y, 46, 220))
    b.append(wire((or_x + 76, 58), (or_x + 76, or_y + 110)))
    b.append(dot(or_x + 76, 58))
    b.append(dot(or_x + 76, 138))
    b.append(wire((or_x + 46, or_y + 110), (or_x + 76, or_y + 110)))
    b.append(text(or_x + 84, or_y + 116, "F", 18, "start", "bold"))

    # output AND gates
    gx2 = or_x + 88
    for i, (sig, sel) in enumerate((("c", "x"), ("d", "y"))):
        y = 45 + i * 80
        b.append(and_gate(gx2, y, 44, 42))
        b.append(wire((gx2 - 22, y + 13), (gx2, y + 13)))
        b.append(wire((gx2 - 22, y + 29), (gx2, y + 29)))
        b.append(text(gx2 - 28, y + 17, "F", 13, "end", "normal", "#222", MONO))
        b.append(text(gx2 - 28, y + 33, sel, 13, "end", "normal", "#222", MONO))
        b.append(wire((gx2 + 44, y + 21), (gx2 + 70, y + 21)))
        b.append(text(gx2 + 76, y + 27, sig, 18, "start", "bold"))

    b.append(text(20, 400,
                  "F = (b ∧ ¬y ∧ ¬y) ∨ b ∨ (b ∧ ¬b ∧ b) ∨ b ∨ (¬a ∧ b)   →   F = b",
                  15, "start", "normal", "#333"))
    b.append(text(20, 420, "c = x ∧ F,   d = y ∧ F", 14, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------ minimized cell
def fig_cell() -> str:
    W, H = 700, 310
    b = []

    ins = [("a", 60, 300), ("b", 120, 330), ("x", 200, 360), ("y", 250, 360)]
    for name, y, end in ins:
        b.append(text(30, y + 5, name, 17, "middle", "bold"))
        b.append(wire((46, y), (end, y)))

    b.append(wire((300, 60), (360, 60), dashed=True))
    b.append(text(370, 64, "не используется: F не зависит от a", 12, "start", "normal", FAINT))

    # b rail feeds both AND gates
    b.append(dot(330, 120))
    b.append(wire((330, 104), (330, 194)))
    b.append(text(190, 108, "F = b", 13, "start", "bold"))

    gx = 420
    for i, (name, y) in enumerate((("c", 90), ("d", 180))):
        b.append(and_gate(gx, y, 46, 44))
        b.append(wire((330, y + 14), (gx, y + 14)))
        b.append(wire((gx + 46, y + 22), (gx + 84, y + 22)))
        b.append(text(gx + 92, y + 28, name, 18, "start", "bold"))
        b.append(text(gx + 108, y + 28, f"= {'x' if i == 0 else 'y'} ∧ b", 14, "start", "normal"))

    # x -> c gate, y -> d gate
    b.append(wire((360, 200), (380, 200), (380, 120), (gx, 120)))
    b.append(wire((360, 250), (400, 250), (400, 210), (gx, 210)))

    b.append(text(30, 292,
                  "после минимизации остаются одна линия от b и два вентиля И",
                  12, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------------ structure
def fig_structure() -> str:
    W, H = 900, 330
    b = []

    b.append(box(20, 30, 170, 62, "ПК", "schemkp.py"))
    b.append(box(230, 30, 150, 62, "FT245R", "USB 2.0"))
    b.append(box(430, 20, 200, 92, "USBBridge", "VHDL"))
    b.append(box(700, 20, 180, 92, "oa_cell", "SystemVerilog"))
    b.append(box(430, 190, 200, 62, "PLL1", "делитель 25"))
    b.append(box(700, 190, 180, 62, "LED0..7", "active-low"))

    b.append(arrow(190, 61, 230, 61, "USB", 210, 53))
    b.append(arrow(380, 48, 430, 48, "D[7:0]", 405, 40))
    b.append(arrow(430, 76, 380, 76, "WR, RDn, D", 405, 94))
    b.append(arrow(630, 40, 700, 40, "BusIn[1:0]", 665, 32))
    b.append(arrow(630, 62, 700, 62, "Y[1:2]", 665, 56))
    b.append(arrow(700, 84, 630, 84, "c, d", 665, 100))
    b.append(arrow(530, 190, 530, 112, "CLKIN 1 МГц", 530, 155))
    b.append(arrow(380, 221, 430, 221, "clk_25mhz", 405, 213))
    b.append(arrow(790, 112, 790, 190, "c, d, стробы", 790, 155))

    b.append(text(20, 300, "lr1_top — ПЛИС EP3C5E144C8N, Quartus II 13.1",
                  13, "start", "normal", "#333"))
    b.append(text(20, 320, "стрелки показывают направление передачи данных",
                  11, "start", "normal", FAINT))
    return svg(W, H, "\n".join(b))


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for name, fn in (
        ("fig_cell_raw.svg", fig_cell_raw),
        ("fig_cell.svg", fig_cell),
        ("fig_structure.svg", fig_structure),
    ):
        (OUT / name).write_text(fn(), encoding="utf-8")
        print("wrote", OUT / name)


if __name__ == "__main__":
    main()
