#!/usr/bin/env python3
"""Build the Excel functional model for FOCA lab 2, variant 19 (MU Table 4.2).

Microoperations: MO24 (count overlapping "00" pairs in low four bits of X,
gated by v0) and MO11 (cyclic shift left of Y, gated by v1); LS2 ORs the
results into W; condition Z = (W == 0).

Sheet `lab2` is a visual screen form: live input cells on top, LS0/LS1/LS2
rows with real formulas, Z and decimal indicators, then an embedded fragment
of the Logisim export (`docs/fig_circ_sheet.png`) below the panel.

Usage:
    /tmp/opencode/venv2/bin/python3 scripts/build_model.py
"""

from __future__ import annotations

import csv
from pathlib import Path

from openpyxl import Workbook
from openpyxl.drawing.image import Image as XLImage
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter

HERE = Path(__file__).resolve().parent
LAB = HERE.parent
OUT_XLSX = LAB / "lab2_model.xlsx"
OUT_CSV = LAB / "docs" / "truth_table.csv"
CIRC_SHEET = LAB / "docs" / "fig_circ_sheet.png"

C_INK = "1F3864"
C_BLUE = "2F5597"
C_LIGHT = "F7F9FC"
C_INPUT = "FFF2CC"
C_INPUT_B = "BF9000"
C_MID = "DDEBF7"
C_OUT = "C6E0B4"
C_OUT_B = "548235"
C_GREY = "F2F2F2"
C_GREY_B = "808080"
FONT = "Liberation Sans"


def fill(color):
    return PatternFill("solid", fgColor=color)


def border(color="8EA9DB", style="thin"):
    s = Side(style=style, color=color)
    return Border(left=s, right=s, top=s, bottom=s)


def font(size=10, bold=False, color="000000"):
    return Font(name=FONT, size=size, bold=bold, color=color)


def centre(wrap=False):
    return Alignment(horizontal="center", vertical="center", wrap_text=wrap)


def put(ws, ref, value, size=9, bold=True, color=C_INK, fill_color=None,
        align="center", border_obj=None):
    c = ws[ref]
    c.value = value
    c.font = font(size, bold, color)
    c.alignment = Alignment(horizontal=align, vertical="center")
    if fill_color is not None:
        c.fill = fill(fill_color)
    if border_obj is not None:
        c.border = border_obj
    return c


def section(ws, ref, text):
    ws.merge_cells(ref)
    start = ref.split(":")[0]
    ws[start] = text
    for row in ws[ref]:
        for c in row:
            c.fill = fill(C_BLUE)
            c.font = font(9, True, "FFFFFF")
            c.alignment = centre()


def bits_row(ws, row, col0, values, fill_color, border_color, size=12):
    for j, v in enumerate(values):
        ref = f"{get_column_letter(col0 + j)}{row}"
        c = ws[ref]
        c.value = v
        c.font = font(size, True, C_INK)
        c.fill = fill(fill_color)
        c.border = border(border_color, "medium")
        c.alignment = centre()


def formula_row(ws, row, col0, formulas, fill_color=C_MID, size=11):
    for j, f in enumerate(formulas):
        ref = f"{get_column_letter(col0 + j)}{row}"
        c = ws[ref]
        c.value = f
        c.font = font(size, True, C_INK)
        c.fill = fill(fill_color)
        c.border = border("8EA9DB")
        c.alignment = centre()


# X bits: C6..J6 (x7..x0); Y bits: L7..S7 (y7..y0); v0=U6, v1=U7
F_P = ["=IF(AND(NOT(G6),NOT(H6)),1,0)",   # H10 p2 = ~x3 & ~x2
       "=IF(AND(NOT(H6),NOT(I6)),1,0)",   # I10 p1 = ~x2 & ~x1
       "=IF(AND(NOT(I6),NOT(J6)),1,0)"]   # J10 p0 = ~x1 & ~x0
F_M = ["=IF(AND(H10,I10),1,0)",           # H12 m21
       "=IF(AND(H10,J10),1,0)",           # I12 m20
       "=IF(AND(I10,J10),1,0)"]           # J12 m10
F_C1 = "=IF(OR(H12,I12,J12),1,0)"         # I14
F_C0 = "=IF(OR(AND(H10,NOT(I10),NOT(J10)),AND(NOT(H10),I10,NOT(J10)),AND(NOT(H10),NOT(I10),J10),AND(H10,I10,J10)),1,0)"  # J14 parity of p2,p1,p0
F_A1 = "=IF(AND($U$6,I14),1,0)"          # I16
F_A0 = "=IF(AND($U$6,J14),1,0)"          # J16
F_B = ["=IF(AND($U$7,M7),1,0)", "=IF(AND($U$7,N7),1,0)", "=IF(AND($U$7,O7),1,0)",
       "=IF(AND($U$7,P7),1,0)", "=IF(AND($U$7,Q7),1,0)", "=IF(AND($U$7,R7),1,0)",
       "=IF(AND($U$7,S7),1,0)", "=IF(AND($U$7,L7),1,0)"]
F_W = [f"=IF(OR({a}16,{b}19),1,0)" for a, b in zip("CDEFGHIJ", "LMNOPQRS")]
F_Z = "=IF(SUM(L22:S22)=0,1,0)"


def build():
    wb = Workbook()
    ws = wb.active
    ws.title = "lab2"
    ws.sheet_view.showGridLines = False
    ws.sheet_view.zoomScale = 85
    ws.column_dimensions["A"].width = 3
    ws.column_dimensions["B"].width = 15
    for col in "CDEFGHIJ":
        ws.column_dimensions[col].width = 7.5
    ws.column_dimensions["K"].width = 3
    for col in "LMNOPQRS":
        ws.column_dimensions[col].width = 7.5
    ws.column_dimensions["T"].width = 8
    ws.column_dimensions["U"].width = 9
    for r in range(1, 60):
        ws.row_dimensions[r].height = 19
    ws.row_dimensions[1].height = 28
    ws.row_dimensions[2].height = 20

    for row in ws["A1:U59"]:
        for c in row:
            c.fill = fill(C_LIGHT)

    ws.merge_cells("A1:U1")
    ws["A1"] = "ЭКРАННАЯ ФОРМА ФУНКЦИОНАЛЬНОЙ МОДЕЛИ"
    ws["A1"].font = font(16, True, "FFFFFF")
    ws["A1"].fill = fill(C_INK)
    ws["A1"].alignment = centre()
    ws.merge_cells("A2:U2")
    ws["A2"] = "АЛУ · вариант 19 (табл. 4.2) · LS0: подсчёт «00» (MO24) · LS1: циклический сдвиг влево (MO11) · условие Z"
    ws["A2"].font = font(10, True, "FFFFFF")
    ws["A2"].fill = fill(C_BLUE)
    ws["A2"].alignment = centre()

    # ---------- inputs ----------
    section(ws, "A4:U4", "ВХОДЫ И УПРАВЛЕНИЕ")
    for j, col in enumerate("CDEFGHIJ"):
        put(ws, f"{col}5", f"x{7-j}", 9)
    for j, col in enumerate("LMNOPQRS"):
        put(ws, f"{col}5", f"y{7-j}", 9)
    put(ws, "B6", "X =", 10)
    bits_row(ws, 6, 3, [1, 1, 1, 1, 0, 0, 0, 0], C_INPUT, C_INPUT_B, 13)
    put(ws, "B7", "Y =", 10)
    bits_row(ws, 7, 12, [1, 0, 0, 0, 0, 0, 0, 0], C_INPUT, C_INPUT_B, 13)
    put(ws, "T6", "v0 =", 10)
    put(ws, "T7", "v1 =", 10)
    for ref in ("U6", "U7"):
        c = ws[ref]
        c.value = 1
        c.font = font(13, True, C_INK)
        c.fill = fill(C_INPUT)
        c.border = border(C_INPUT_B, "medium")
        c.alignment = centre()

    # ---------- LS0 ----------
    section(ws, "A8:U8", "LS0: ПОДСЧЁТ КОМБИНАЦИЙ «00» В МЛАДШИХ ЧЕТЫРЁХ РАЗРЯДАХ X (MO24, v0)")
    put(ws, "B9", "пары p2 p1 p0:", 9)
    for col, name in zip("HIJ", ("p2", "p1", "p0")):
        put(ws, f"{col}9", name, 9)
    put(ws, "B10", "p =", 10)
    formula_row(ws, 10, 8, F_P)
    put(ws, "B11", "m21 m20 m10:", 9)
    for col, name in zip("HIJ", ("m21", "m20", "m10")):
        put(ws, f"{col}11", name, 9)
    put(ws, "B12", "m =", 10)
    formula_row(ws, 12, 8, F_M)
    put(ws, "B13", "счётчик c1 c0:", 9)
    put(ws, "I13", "c1", 9); put(ws, "J13", "c0", 9)
    formula_row(ws, 14, 9, [F_C1, F_C0])
    put(ws, "B14", "c =", 10)
    for j, col in enumerate("CDEFGHIJ"):
        put(ws, f"{col}15", f"a{7-j}", 8)
    put(ws, "B16", "A =", 10)
    formula_row(ws, 16, 3, [0, 0, 0, 0, 0, 0, F_A1, F_A0], fill_color=C_OUT)
    for col in "CDEFGH":
        ws[f"{col}16"].border = border(C_OUT_B)

    # ---------- LS1 ----------
    section(ws, "A17:U17", "LS1: ЦИКЛИЧЕСКИЙ СДВИГ Y ВЛЕВО НА ОДИН РАЗРЯД (MO11, v1)")
    for j, col in enumerate("LMNOPQRS"):
        put(ws, f"{col}18", f"b{7-j}", 8)
    put(ws, "B19", "B =", 10)
    formula_row(ws, 19, 12, F_B, fill_color=C_OUT)

    # ---------- LS2 + Z ----------
    section(ws, "A20:U20", "LS2: РЕЗУЛЬТАТ W = A ИЛИ B И ПРИЗНАК РАВЕНСТВА НУЛЮ Z")
    for j, col in enumerate("LMNOPQRS"):
        put(ws, f"{col}21", f"w{7-j}", 8)
    put(ws, "B22", "W =", 10)
    formula_row(ws, 22, 12, F_W, fill_color=C_OUT)
    put(ws, "B23", "Z =", 11)
    c = ws["C23"]; c.value = F_Z
    c.font = font(13, True, C_INK); c.fill = fill(C_OUT)
    c.border = border(C_OUT_B, "medium"); c.alignment = centre()
    put(ws, "B24", "X (10) =", 9)
    put(ws, "C24", "=BIN2DEC(C6&D6&E6&F6&G6&H6&I6&J6)", 10, fill_color=C_GREY, border_obj=border(C_GREY_B))
    put(ws, "D24", "Y (10) =", 9)
    put(ws, "E24", "=BIN2DEC(L7&M7&N7&O7&P7&Q7&R7&S7)", 10, fill_color=C_GREY, border_obj=border(C_GREY_B))
    put(ws, "F24", "W (10) =", 9)
    put(ws, "G24", "=BIN2DEC(L22&M22&N22&O22&P22&Q22&R22&S22)", 10, fill_color=C_GREY, border_obj=border(C_GREY_B))
    put(ws, "H24", "счётчик 00 =", 9)
    put(ws, "I24", "=BIN2DEC(I14&J14)", 10, fill_color=C_GREY, border_obj=border(C_GREY_B))
    ws.merge_cells("B25:S25")
    ws["B25"] = '="W = "&G24&" ("&DEC2BIN(G24,8)&")    Z = "&C23'
    ws["B25"].font = font(11, True, C_INK)
    ws["B25"].alignment = centre()

    if CIRC_SHEET.exists():
        img = XLImage(str(CIRC_SHEET))
        img.width = 1080
        img.height = int(1080 * img.height / img.width)
        ws.add_image(img, "B27")

    ws.freeze_panes = "C6"
    ws.page_setup.orientation = "landscape"
    ws.page_setup.paperSize = ws.PAPERSIZE_A4
    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 0
    ws.sheet_properties.pageSetUpPr.fitToPage = True
    ws.print_area = "A1:U60"
    wb.save(OUT_XLSX)
    print(f"wrote {OUT_XLSX}")

    # truth-table examples for the report (same rows as report, Table 4)
    def spec(xbits, yv, v0, v1):
        x3, x2, x1, x0 = xbits
        cnt = sum(1 for a, b in ((x3, x2), (x2, x1), (x1, x0)) if a == 0 and b == 0)
        A = cnt if v0 else 0
        B = (((yv << 1) & 0xFF) | (yv >> 7)) if v1 else 0
        W = A | B
        return cnt, W, 1 if W == 0 else 0

    rows = [
        (1, 0, 0b11110001, 0), (1, 0, 0b11110000, 0), (1, 0, 0b11110101, 0),
        (0, 1, 0, 0b10000000), (0, 1, 0, 0b01000001), (0, 1, 0, 0),
        (1, 1, 0b11110000, 0b10000000), (0, 0, 0b11110000, 0b10000000),
    ]
    with OUT_CSV.open("w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["v0", "v1", "X", "Y", "count00", "W", "Z"])
        for v0, v1, xv, yv in rows:
            xbits = tuple((xv >> (3 - i)) & 1 for i in range(4))
            cnt, W, Z = spec(xbits, yv, v0, v1)
            w.writerow([v0, v1, f"{xv:08b}", f"{yv:08b}", cnt, f"{W:08b}", Z])
    print(f"wrote {OUT_CSV}")


if __name__ == "__main__":
    build()
