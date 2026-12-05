#!/usr/bin/env python3
"""Generate the SVG figures used by lab3/docs/report.typ.

Figures:
  fig_cell.svg          - the variant-19 cell after minimization
  fig_matrix.svg        - the 8x8 homogeneous matrix
  fig_pe_structure.svg  - processor element: registers + matrix + FSM + flags
  fig_fsm.svg           - state graph of the control unit

Run from lab3/:  python3 scripts/diagrams.py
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
    return f"<polyline points='{d}' fill='none' stroke='{color}' stroke-width='{width}'{dash}/>"


def dot(x, y, color=WIRE):
    return f"<circle cx='{x}' cy='{y}' r='3.4' fill='{color}' stroke='none'/>"


def and_gate(x, y, w=44, h=42):
    r = h / 2
    return (
        f"<path d='M{x},{y} H{x + w - r} A{r},{r} 0 0 1 {x + w - r},{y + h} "
        f"H{x} Z'/>"
    )


def or_gate(x, y, w=46, h=44):
    return (
        f"<path d='M{x},{y} C {x + 14},{y + 4} {x + 26},{y + 12} {x + w},{y + h / 2} "
        f"C {x + 26},{y + h - 12} {x + 14},{y + h - 4} {x},{y + h} "
        f"C {x + 9},{y + h * 0.72} {x + 9},{y + h * 0.28} {x},{y} Z'/>"
    )


def not_gate(x, y, s=34):
    return f"<path d='M{x},{y} L{x},{y + s} L{x + s},{y + s / 2} Z'/>" + \
           f"<circle cx='{x + s + 5}' cy='{y + s / 2}' r='5'/>"


def box(x, y, w, h, title, sub=None, dashed=False, fill="white", size=15):
    dash = " stroke-dasharray='6 5'" if dashed else ""
    s = f"<rect x='{x}' y='{y}' width='{w}' height='{h}' rx='7' " \
        f"fill='{fill}'{dash}/>"
    if sub:
        s += text(x + w / 2, y + h / 2 - 6, title, size, "middle", "bold")
        s += text(x + w / 2, y + h / 2 + 15, sub, 12, "middle", "normal", "#444", MONO)
    else:
        s += text(x + w / 2, y + h / 2 + 5, title, size, "middle", "bold")
    return s


def arrow(x1, y1, x2, y2, label=None, lx=None, ly=None, dashed=False,
          color=WIRE):
    dash = " stroke-dasharray='5 4'" if dashed else ""
    s = (f"<line x1='{x1}' y1='{y1}' x2='{x2}' y2='{y2}' stroke='{color}' "
         f"marker-end='url(#arr)'{dash}/>")
    if label:
        mx = lx if lx is not None else (x1 + x2) / 2
        my = ly if ly is not None else (y1 + y2) / 2 - 6
        s += text(mx, my, label, 12, "middle", "normal", "#333")
    return s


# ------------------------------------------------------------------- cell
def fig_cell() -> str:
    W, H = 780, 380
    b = []

    # Входные клеммы.
    for name, y in (("a", 70), ("b", 105), ("x", 260), ("y", 320)):
        b.append(text(28, y + 5, name, 17, "middle", "bold"))
        b.append(wire((44, y), (180, y)))
        b.append(dot(180, y))

    # Инвертор x.
    b.append(wire((180, 260), (230, 260)))
    b.append(not_gate(230, 243))
    b.append(wire((269, 260), (300, 260), (300, 140), (330, 140)))
    b.append(text(244, 232, "¬x", 12, "middle", "normal", "#444"))

    # Четырёхвходовый ИЛИ: a, b, ¬x, y.
    b.append(or_gate(330, 40, 58, 160))
    b.append(wire((180, 65), (330, 65)))
    b.append(wire((180, 100), (330, 100)))
    b.append(wire((180, 320), (280, 320), (280, 175), (330, 175)))
    b.append(text(300, 83, "a", 12, "end", "normal", "#555", MONO))
    b.append(text(300, 118, "b", 12, "end", "normal", "#555", MONO))
    b.append(text(300, 158, "¬x", 12, "end", "normal", "#555", MONO))
    b.append(text(300, 193, "y", 12, "end", "normal", "#555", MONO))
    b.append(text(340, 32, "F = a ∨ b ∨ ¬x ∨ y", 13, "start", "bold"))

    # Выход F и его разветвление.
    b.append(wire((388, 120), (440, 120)))
    b.append(dot(440, 120))
    b.append(wire((440, 60), (440, 280)))
    b.append(text(450, 116, "F", 17, "start", "bold"))

    # Вентили операций.
    b.append(and_gate(560, 45))
    b.append(and_gate(560, 255))
    b.append(wire((440, 59), (560, 59)))
    b.append(wire((440, 269), (560, 269)))
    b.append(text(498, 53, "F", 12, "middle", "normal", "#555", MONO))
    b.append(text(498, 263, "F", 12, "middle", "normal", "#555", MONO))

    # x -> c, y -> d.
    b.append(wire((180, 260), (200, 260), (200, 75), (560, 75)))
    b.append(wire((180, 320), (210, 320), (210, 285), (560, 285)))
    b.append(text(535, 69, "x", 12, "end", "normal", "#555", MONO))
    b.append(text(535, 279, "y", 12, "end", "normal", "#555", MONO))

    b.append(wire((604, 66), (650, 66)))
    b.append(wire((604, 276), (650, 276)))
    b.append(text(662, 72, "c = x ∧ F", 17, "start", "bold"))
    b.append(text(662, 282, "d = y ∧ F", 17, "start", "bold"))

    b.append(text(28, 362,
                  "После минимизации: F = a ∨ b ∨ ¬x ∨ y;  c = x ∧ F,  d = y ∧ F",
                  13, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# ------------------------------------------------------------------ matrix
def fig_matrix() -> str:
    W, H = 960, 800
    b = []
    gx, gy = 150, 120
    cw, ch = 66, 58
    n = 8
    gw, gh = n * cw, n * ch

    b.append(text(30, 34, "Матричная структура 8×8 (вариант 19)", 18, "start", "bold"))
    b.append(text(30, 58, "в каждой ячейке: a = A[i], b = B[j], x = X, y = Y",
                  13, "start", "normal", "#444"))
    b.append(text(30, 78, "out0[i] = ∨ⱼ c(i,j),   out1[j] = ∨ᵢ d(i,j)",
                  13, "start", "normal", "#444"))

    # Шины A и B.
    b.append(text(60, gy + 4, "A[0..7]", 13, "middle", "bold"))
    b.append(wire((80, gy + ch / 2), (80, gy + gh - ch / 2)))
    b.append(text(gx + gw / 2, gy - 18, "B[7:0]", 13, "middle", "bold"))
    b.append(wire((gx + cw / 2, gy - 8), (gx + gw - cw / 2, gy - 8)))
    for i in range(n):
        y = gy + i * ch + ch / 2
        b.append(wire((80, y), (gx, y)))
        b.append(text(68, y + 4, str(i), 11, "middle", "normal", FAINT, MONO))
    for j in range(n):
        x = gx + j * cw + cw / 2
        b.append(wire((x, gy - 8), (x, gy)))
        b.append(text(x, gy - 13, str(j), 11, "middle", "normal", FAINT, MONO))

    # Сетка ячеек.
    for i in range(n):
        for j in range(n):
            x = gx + j * cw
            y = gy + i * ch
            b.append(f"<rect x='{x + 5}' y='{y + 5}' width='{cw - 10}' "
                     f"height='{ch - 10}' rx='5' fill='white'/>")
            b.append(text(x + cw / 2, y + ch / 2 - 1, "ОА", 12, "middle", "bold"))
            b.append(text(x + cw / 2, y + ch / 2 + 11, f"{i}{j}", 9, "middle",
                          "normal", FAINT, MONO))

    # Выходы строк: c(i,0..7) -> out0[i].
    for i in range(n):
        y = gy + i * ch + ch / 2
        b.append(wire((gx + gw, y), (745, y)))
        b.append(or_gate(745, y - 18, 38, 36))
        b.append(wire((783, y), (815, y)))
        b.append(text(824, y + 5, f"out0[{i}]", 11, "start", "normal", "#333", MONO))

    # Выходы столбцов: d(0..7,j) -> out1[j].
    for j in range(n):
        x = gx + j * cw + cw / 2
        ybot = gy + gh
        b.append(wire((x, ybot), (x, 708), (x - 19, 708)))
        b.append(or_gate(x - 19, 690, 38, 36))
        b.append(wire((x + 19, 708), (x + 19, 735)))
        b.append(text(x + 19, 755, f"out1[{j}]", 10, "middle", "normal", "#333", MONO))

    b.append(text(30, 780,
                  "глобальные управляющие сигналы X и Y подаются на входы x, y всех 64 ячеек",
                  12, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# -------------------------------------------------------------- PE structure
def fig_pe_structure() -> str:
    W, H = 1120, 640
    b = []

    # Внешняя рамка ПЭ.
    b.append(box(150, 40, 900, 520, "", dashed=True))
    b.append(text(165, 66, "pe_core — процессорный элемент", 15, "start", "bold", "#555"))

    # Входные регистры.
    b.append(box(180, 110, 150, 70, "regA", "8 бит"))
    b.append(box(180, 230, 150, 70, "regB", "8 бит"))

    # Матрица.
    b.append(box(400, 110, 240, 190, "oa_matrix", "8×8 ОА", size=17))
    b.append(text(520, 280, "комбинационная", 11, "middle", "normal", "#555"))
    b.append(text(520, 294, "логическая матрица", 11, "middle", "normal", "#555"))

    # Выходные регистры.
    b.append(box(710, 110, 140, 70, "regX", "8 бит"))
    b.append(box(710, 230, 140, 70, "regY", "8 бит"))

    # Признаки.
    b.append("<rect x='890' y='110' width='130' height='100' rx='7' fill='white'/>")
    b.append(text(955, 136, "признаки", 14, "middle", "bold"))
    b.append(text(955, 162, "ZF = (regX = 0)", 11, "middle", "normal", "#444", MONO))
    b.append(text(955, 184, "CF = regX[7]", 11, "middle", "normal", "#444", MONO))

    # Управляющий автомат.
    b.append(box(400, 390, 240, 130, "pe_ctrl", "автомат Мура"))

    # Внешние входы.
    b.append(text(25, 140, "A[7:0]", 14, "start", "bold", family=MONO))
    b.append(arrow(90, 146, 180, 146))
    b.append(text(25, 260, "B[7:0]", 14, "start", "bold", family=MONO))
    b.append(arrow(90, 266, 180, 266))
    b.append(text(25, 424, "op[1:0]", 14, "start", "bold", family=MONO))
    b.append(arrow(95, 430, 400, 430))
    b.append(text(25, 464, "start", 14, "start", "bold", family=MONO))
    b.append(arrow(95, 470, 400, 470))

    # Данные.
    b.append(arrow(330, 146, 400, 146, "A"))
    b.append(arrow(330, 266, 400, 266, "B"))
    b.append(arrow(640, 150, 710, 150, "out0"))
    b.append(arrow(640, 260, 710, 260, "out1"))

    # Управляющие сигналы автомата.
    b.append(arrow(430, 390, 255, 180, "load_a", 330, 270, dashed=True, color=GREEN))
    b.append(arrow(450, 390, 255, 300, "load_b", 335, 350, dashed=True, color=GREEN))
    b.append(arrow(610, 390, 760, 300, "load_out", 700, 360, dashed=True, color=GREEN))

    # Флаги и выходы.
    b.append(arrow(850, 146, 890, 146))
    b.append(arrow(1020, 160, 1070, 160))
    b.append(text(1076, 164, "P[0:1]", 12, "start", "normal", "#333", MONO))
    b.append(text(650, 430, "busy → P[2]", 11, "start", "normal", "#333", MONO))
    b.append(text(650, 448, "done → P[3]", 11, "start", "normal", "#333", MONO))

    # Тактирование и сброс.
    b.append(text(25, 540, "clk, reset", 13, "start", "bold", family=MONO))
    b.append(arrow(115, 545, 400, 545))
    b.append(text(250, 536, "тактирование регистров и автомата", 11, "middle",
                  "normal", "#555"))

    b.append(text(30, 610,
                  "Поток данных: A, B → regA, regB → матрица → regX, regY → BusOut;  "
                  "автомат управляет разрешениями записи",
                  12, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


# --------------------------------------------------------------------- FSM
def fig_fsm() -> str:
    W, H = 1000, 600
    b = []

    def state(x, y, name, sub):
        s = f"<rect x='{x}' y='{y}' width='150' height='76' rx='12' fill='white'/>"
        s += text(x + 75, y + 31, name, 17, "middle", "bold")
        s += text(x + 75, y + 53, sub, 10, "middle", "normal", "#555", MONO)
        return s

    b.append(state(60, 220, "IDLE", "busy=0 done=0"))
    b.append(state(290, 220, "LOAD", "load_a=load_b=1"))
    b.append(state(520, 220, "CALC", "load_out=1 busy=1"))
    b.append(state(750, 220, "DONE", "done=1 busy=1"))
    b.append(state(520, 410, "WAIT", "busy=0 done=0"))

    # IDLE -> LOAD.
    b.append(arrow(210, 258, 290, 258, "start=1", 250, 248))
    # IDLE self-loop (start=0).
    b.append(wire((95, 220), (95, 170), (175, 170), (175, 220)))
    b.append(f"<line x1='175' y1='220' x2='172' y2='214' stroke='{WIRE}'/>")
    b.append(text(135, 160, "start=0", 12, "middle", "normal", "#333"))
    # LOAD -> CALC.
    b.append(arrow(440, 258, 520, 258, "", 480, 248))
    # CALC -> DONE.
    b.append(arrow(670, 258, 750, 258, "", 710, 248))
    # DONE -> WAIT.
    b.append(arrow(825, 296, 625, 410, "start=1", 760, 360))
    # DONE -> IDLE (start=0), длинный обход сверху.
    b.append(wire((825, 220), (825, 100), (135, 100), (135, 220)))
    b.append(f"<line x1='135' y1='220' x2='132' y2='214' stroke='{WIRE}'/>")
    b.append(text(480, 92, "start=0 (результат принят)", 12, "middle", "normal", "#333"))
    # WAIT -> IDLE (!start), обход снизу.
    b.append(wire((520, 448), (135, 448), (135, 296)))
    b.append(f"<line x1='135' y1='296' x2='132' y2='302' stroke='{WIRE}'/>")
    b.append(text(325, 440, "!start", 12, "middle", "normal", "#333"))
    # WAIT self-loop (start=1).
    b.append(wire((595, 486), (595, 540), (670, 540), (670, 486)))
    b.append(f"<line x1='670' y1='486' x2='667' y2='492' stroke='{WIRE}'/>")
    b.append(text(632, 532, "start=1", 12, "middle", "normal", "#333"))

    b.append(text(60, 575,
                  "Выходы состояний: LOAD — load_a=load_b=1; CALC — load_out=1; "
                  "DONE — done=1; busy=1 в LOAD, CALC и DONE",
                  12, "start", "normal", "#333"))
    return svg(W, H, "\n".join(b))


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for name, fn in (
        ("fig_cell.svg", fig_cell),
        ("fig_matrix.svg", fig_matrix),
        ("fig_pe_structure.svg", fig_pe_structure),
        ("fig_fsm.svg", fig_fsm),
    ):
        (OUT / name).write_text(fn(), encoding="utf-8")
        print("wrote", OUT / name)


if __name__ == "__main__":
    main()
