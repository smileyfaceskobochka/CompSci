#!/usr/bin/env python3
"""Build the Excel functional model for FOCA lab 2 (variant 19).

The `lab2` sheet is a visual screen form: a live-cell panel is placed at the
top, and a fragment of the real Logisim export `fig_circ_sheet.png` is placed
below it (without overlapping the cells).

Usage:
    /tmp/opencode/venv/bin/python3 scripts/build_model.py
"""

from __future__ import annotations

import csv
from pathlib import Path

from openpyxl import Workbook
from openpyxl.drawing.image import Image as XLImage
from openpyxl.drawing.spreadsheet_drawing import AnchorMarker, TwoCellAnchor
from openpyxl.formatting.rule import FormulaRule
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter
from openpyxl.worksheet.datavalidation import DataValidation
from openpyxl.worksheet.properties import PageSetupProperties

HERE = Path(__file__).resolve().parent
LAB = HERE.parent
OUT_XLSX = LAB / "lab2_model.xlsx"
OUT_CSV = LAB / "docs" / "truth_table.csv"
CIRC_SHEET = LAB / "docs" / "fig_circ_sheet.png"

# --- palette ----------------------------------------------------------------
C_INK = "1F3864"
C_BLUE = "2F5597"
C_LIGHT = "F7F9FC"
C_INPUT = "FFF2CC"
C_INPUT_B = "BF9000"
C_MID = "DDEBF7"
C_MID_B = "2F5597"
C_OUT = "C6E0B4"
C_OUT_B = "548235"
C_OUT_L = "E2EFDA"
C_BORROW = "FCE4D6"
C_BORROW_B = "C55A11"
C_GREY = "F2F2F2"
C_GREY_B = "808080"
C_OK = "C6EFCE"
C_FAIL = "FFC7CE"

FONT = "Liberation Sans"
MONO = "Liberation Mono"


def fill(color: str) -> PatternFill:
    return PatternFill("solid", fgColor=color)


def border(color: str = "8EA9DB", style: str = "thin") -> Border:
    s = Side(style=style, color=color)
    return Border(left=s, right=s, top=s, bottom=s)


def style_range(ws, ref, *, fill_color=None, border_obj=None, font=None,
                align=None):
    for row in ws[ref]:
        for cell in row:
            if fill_color is not None:
                cell.fill = fill(fill_color)
            if border_obj is not None:
                cell.border = border_obj
            if font is not None:
                cell.font = font
            if align is not None:
                cell.alignment = align


def merge(ws, ref, value=None, **kw):
    ws.merge_cells(ref)
    style_range(ws, ref, **kw)
    if value is not None:
        ws[ref.split(":")[0]] = value


def center(size=10, bold=False, color="000000", name=FONT):
    return Font(name=name, size=size, bold=bold, color=color)


def centre_align(wrap=False):
    return Alignment(horizontal="center", vertical="center", wrap_text=wrap)


# --- formulas ---------------------------------------------------------------
# Inputs: C6=x3 D6=x2 E6=x1 F6=x0, K6=V0
# 8X:     C10..I10
# X:      C14..I14 (zero-extended)
# 7X:     C15..I15 (ungated)
# borrow: D16..H16
# Y:      C20..I20 (gated by V0)
# output: D23=Y(10), G23=S, I23=Z, D24=Y(2)
V0 = "$K$6"

F_8X = ["=C6", "=D6", "=E6", "=F6", "=0", "=0", "=0"]
F_X = ["=0", "=0", "=0", "=C6", "=D6", "=E6", "=F6"]
F_7X = [
    "=IF(AND(C6,OR(D6,E6)),1,0)",
    "=IF(OR(AND(D6,E6),AND(C6,NOT(D6),NOT(E6)),AND(NOT(C6),D6,F6)),1,0)",
    "=IF(OR(AND(C6,NOT(E6)),AND(NOT(C6),E6,F6),AND(D6,NOT(E6),NOT(F6))),1,0)",
    "=IF(OR(AND(C6,F6),AND(C6,NOT(D6),NOT(E6)),AND(NOT(C6),NOT(F6),E6),AND(NOT(C6),NOT(F6),D6)),1,0)",
    "=IF(OR(AND(NOT(D6),E6),AND(NOT(D6),F6),AND(D6,NOT(E6),NOT(F6))),1,0)",
    "=IF(OR(AND(E6,NOT(F6)),AND(NOT(E6),F6)),1,0)",
    "=F6",
]
F_Y = [
    '=IF($K$6=0,0,C15)',
    '=IF($K$6=0,0,D15)',
    '=IF($K$6=0,0,E15)',
    '=IF($K$6=0,0,F15)',
    '=IF($K$6=0,0,G15)',
    '=IF($K$6=0,0,H15)',
    '=IF($K$6=0,0,I15)',
]
F_BORROW = [
    "=IF(OR(E6,F6),1,0)",
    "=IF(OR(D6,D16),1,0)",
    "=IF(OR(C6,AND(NOT(F6),OR(D6,E6))),1,0)",
    "=IF(AND(F16,NOT(E6)),1,0)",
    "=IF(AND(G16,NOT(D6)),1,0)",
]
F_XDEC = "=BIN2DEC(C6&D6&E6&F6)"
F_YDEC = "=BIN2DEC(C20&D20&E20&F20&G20&H20&I20)"
F_S = "=C20"  # S = y6: the senior (sign) bit of the 7-bit result
F_Z = "=IF(SUM(C20:I20)=0,1,0)"
F_YBIN = "=DEC2BIN(D23,7)"
F_X7 = "=IF($K$6=0,0,G6*7)"
F_CHECK = '=IF(AND(D23=L10,G23=C20,I23=IF(D23=0,1,0)),"OK","FAIL")'
F_DEC2BIN = "=DEC2BIN(L10,7)"
F_RESULT = '="Y = "&D23&"  ("&DEC2BIN(D23,7)&")     S = "&G23&"     Z = "&I23'


def put(ws, ref, value, size=8, bold=True, color=C_INK, fill_color=None,
        align="center", wrap=False):
    c = ws[ref]
    c.value = value
    c.font = center(size, bold, color)
    c.alignment = Alignment(horizontal=align, vertical="center", wrap_text=wrap)
    if fill_color is not None:
        c.fill = fill(fill_color)


def section(ws, ref, text):
    merge(ws, ref, text, fill_color=C_BLUE,
          font=center(9, True, "FFFFFF"), align=centre_align())


def build_lab2(ws):
    ws.sheet_view.showGridLines = False
    ws.sheet_view.zoomScale = 80
    for c in range(1, 19):
        ws.column_dimensions[get_column_letter(c)].width = 8
    for r in range(1, 60):
        ws.row_dimensions[r].height = 20
    for r, h in {1: 30, 2: 20, 3: 8, 4: 20, 5: 16, 8: 20,
                 12: 20, 18: 20, 22: 20, 26: 22}.items():
        ws.row_dimensions[r].height = h

    style_range(ws, "A1:R59", fill_color=C_LIGHT)
    merge(ws, "A1:R1", "ЭКРАННАЯ ФОРМА ФУНКЦИОНАЛЬНОЙ МОДЕЛИ",
          fill_color=C_INK, font=center(16, True, "FFFFFF"), align=centre_align())
    merge(ws, "A2:R2", "Умножитель 4-разрядного числа на 7 · вариант 19 · Y = V0 · 7 · X · признаки S, Z",
          fill_color=C_BLUE, font=center(10, True, "FFFFFF"), align=centre_align())

    # ------------------------------------------------------------- inputs
    section(ws, "A4:J4", "ВХОДЫ И УПРАВЛЕНИЕ")
    for col, name in zip("CDEF", ("x3", "x2", "x1", "x0")):
        put(ws, f"{col}5", name, 9, True, C_INK)
    merge(ws, "G5:I5", "X (10)", fill_color=C_LIGHT,
          font=center(8, True, C_INK), align=centre_align())
    merge(ws, "J5:K5", "V0", fill_color=C_LIGHT,
          font=center(8, True, C_INK), align=centre_align())
    put(ws, "B6", "X =", 9, True, C_INK, fill_color=C_LIGHT)
    for col, val in zip("CDEF", [1, 1, 0, 1]):  # X = 1101 = 13
        c = ws[f"{col}6"]
        c.value = val
        c.font = center(14, True, C_INK)
        c.fill = fill(C_INPUT)
        c.border = border(C_INPUT_B, "medium")
        c.alignment = centre_align()
    merge(ws, "G6:I6", F_XDEC, fill_color=C_GREY, border_obj=border(C_GREY_B),
          font=center(12, True, C_INK), align=centre_align())
    put(ws, "J6", "V0 =", 9, True, C_INK, C_LIGHT)
    ws["K6"] = 1
    ws["K6"].font = center(14, True, C_INK)
    ws["K6"].fill = fill(C_INPUT)
    ws["K6"].border = border(C_INPUT_B, "medium")
    ws["K6"].alignment = centre_align()

    # ------------------------------------------------- intermediate 8X/X/7X
    section(ws, "A8:J8", "ПРОМЕЖУТОЧНЫЕ СИГНАЛЫ: 8X, X, 7X, ЗАЁМЫ")
    put(ws, "B9", "8X =", 9, True, C_INK)
    for i, col in enumerate("CDEFGHI"):
        put(ws, f"{col}9", str(6 - i), 7, False, C_GREY_B)
    for col, f in zip("CDEFGHI", F_8X):
        c = ws[f"{col}10"]
        c.value = f
        c.font = center(9, True, C_BLUE)
        c.fill = fill(C_MID)
        c.border = border(C_MID_B)
        c.alignment = centre_align()
    merge(ws, "B11:I11", "↓  8X", fill_color=C_LIGHT,
          font=center(8, False, C_BLUE), align=centre_align())

    section(ws, "A12:J12", "LS1 — ВЫЧИТАТЕЛЬ 8X − X")
    put(ws, "B13", "X", 9, True, C_INK)
    for i, col in enumerate("CDEFGHI"):
        put(ws, f"{col}13", str(6 - i), 7, False, C_GREY_B)
    put(ws, "B14", "− X =", 9, True, C_INK)
    for col, f in zip("CDEFGHI", F_X):
        c = ws[f"{col}14"]
        c.value = f
        c.font = center(9, True, C_BLUE)
        c.fill = fill(C_MID)
        c.border = border(C_MID_B)
        c.alignment = centre_align()
    put(ws, "B15", "7X =", 9, True, C_INK)
    for col, f in zip("CDEFGHI", F_7X):
        c = ws[f"{col}15"]
        c.value = f
        c.font = center(9, True, C_BLUE)
        c.fill = fill(C_OUT_L)
        c.border = border(C_OUT_B)
        c.alignment = centre_align()
    put(ws, "B16", "b1…b5", 7, True, C_BORROW_B)
    for col, f in zip("DEFGH", F_BORROW):
        c = ws[f"{col}16"]
        c.value = f
        c.font = center(8, True, C_BORROW_B)
        c.fill = fill(C_BORROW)
        c.border = border(C_BORROW_B)
        c.alignment = centre_align()

    # ------------------------------------------------------------- LS2 / Y
    section(ws, "A18:J18", "LS2 — СТРОБ V0 (AND)")
    put(ws, "B19", "Y", 9, True, C_INK)
    for i, col in enumerate("CDEFGHI"):
        put(ws, f"{col}19", str(6 - i), 7, False, C_GREY_B)
    put(ws, "B20", "Y =", 9, True, C_INK)
    for col, f in zip("CDEFGHI", F_Y):
        c = ws[f"{col}20"]
        c.value = f
        c.font = center(14, True, C_OUT_B)
        c.fill = fill(C_OUT)
        c.border = border(C_OUT_B, "medium")
        c.alignment = centre_align()

    # ------------------------------------------------------------ outputs
    section(ws, "C22:I22", "ВЫХОДЫ И ПРИЗНАКИ")
    put(ws, "C23", "Y (10)", 8, True, C_GREY_B)
    merge(ws, "D23:E23", F_YDEC, fill_color=C_OUT, border_obj=border(C_OUT_B, "medium"),
          font=center(14, True, C_OUT_B), align=centre_align())
    put(ws, "F23", "S", 9, True, C_OUT_B)
    ws["G23"] = F_S
    put(ws, "H23", "Z", 9, True, C_OUT_B)
    ws["I23"] = F_Z
    for ref in ("G23", "I23"):
        c = ws[ref]
        c.font = center(14, True, C_OUT_B)
        c.fill = fill(C_OUT)
        c.border = border(C_OUT_B, "medium")
        c.alignment = centre_align()
    put(ws, "C24", "Y (2)", 8, True, C_GREY_B)
    merge(ws, "D24:I24", F_YBIN, fill_color=C_OUT_L, border_obj=border(C_OUT_B),
          font=center(10, True, C_OUT_B), align=centre_align())
    merge(ws, "C25:I25", "S = y6;   Z = ¬(y6 ∨ … ∨ y0)",
          fill_color=C_INPUT, font=center(7, False, C_INK), align=centre_align())

    # ---------------------------------------------------------- right panel
    section(ws, "K8:R8", "КОНТРОЛЬ")
    put(ws, "K9", "X (10)", 8, True, C_GREY_B)
    merge(ws, "L9:M9", "=G6", fill_color=C_GREY, border_obj=border(C_GREY_B),
          font=center(10, True, C_INK), align=centre_align())
    put(ws, "N9", "V0", 8, True, C_GREY_B)
    merge(ws, "O9:P9", "=$K$6", fill_color=C_GREY, border_obj=border(C_GREY_B),
          font=center(10, True, C_INK), align=centre_align())
    put(ws, "K10", "X·7", 8, True, C_GREY_B)
    merge(ws, "L10:M10", F_X7, fill_color=C_GREY, border_obj=border(C_GREY_B),
          font=center(10, True, C_INK), align=centre_align())
    put(ws, "N10", "Пров.", 8, True, C_GREY_B)
    merge(ws, "O10:R10", F_CHECK, fill_color=C_OUT_L, border_obj=border(C_OUT_B),
          font=center(10, True, C_OK), align=centre_align())
    put(ws, "K11", "DEC2BIN", 7, True, C_GREY_B)
    merge(ws, "L11:R11", F_DEC2BIN, fill_color=C_GREY, border_obj=border(C_GREY_B),
          font=center(9, True, C_INK, MONO), align=centre_align())
    merge(ws, "K12:R12", "Y = V0 · 7X;   V0 — строб выдачи",
          fill_color=C_LIGHT, font=center(8, False, C_GREY), align=centre_align())
    merge(ws, "K13:R13", "S = y6;   Z = ¬(y6 ∨ … ∨ y0)",
          fill_color=C_LIGHT, font=center(8, False, C_GREY), align=centre_align())
    merge(ws, "K15:R15", "РЕЗУЛЬТАТ", fill_color=C_LIGHT,
          font=center(9, True, C_OUT_B), align=centre_align())
    merge(ws, "K16:R18", F_RESULT, fill_color=C_OUT_L, border_obj=border(C_OUT_B, "medium"),
          font=center(11, True, C_INK), align=centre_align())

    # conditional colouring of the check cell
    ws.conditional_formatting.add(
        "O10", FormulaRule(formula=['$O$10="OK"'], fill=fill(C_OK), stopIfTrue=False))
    ws.conditional_formatting.add(
        "O10", FormulaRule(formula=['$O$10="FAIL"'], fill=fill(C_FAIL), stopIfTrue=False))

    # data validation
    dv = DataValidation(type="list", formula1='"0,1"', allow_blank=False,
                        showErrorMessage=True, errorTitle="Двоичный вход",
                        error="Введите 0 или 1")
    ws.add_data_validation(dv)
    for ref in ("C6", "D6", "E6", "F6", "K6"):
        dv.add(ws[ref])

    # --------------------------------------------------------- circuit image
    section(ws, "A26:R26", "СХЕМА lab2.circ — ЭКСПОРТ LOGISIM (ФРАГМЕНТ)")
    img = XLImage(str(CIRC_SHEET))
    img.anchor = TwoCellAnchor(
        _from=AnchorMarker(col=0, row=26),
        to=AnchorMarker(col=18, row=59),
    )
    ws.add_image(img)

    # print setup
    ws.print_area = "A1:R59"
    ws.page_setup.orientation = "portrait"
    ws.page_setup.paperSize = ws.PAPERSIZE_A4
    ws.sheet_properties.pageSetUpPr = PageSetupProperties(fitToPage=True)
    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 1
    ws.print_options.horizontalCentered = True
    ws.page_margins.left = 0.2
    ws.page_margins.right = 0.2
    ws.page_margins.top = 0.2
    ws.page_margins.bottom = 0.2

def build_truth(ws):
    ws.sheet_view.showGridLines = False
    ws.title = "Таблица_истинности"
    headers = ["№", "X", "x3", "x2", "x1", "x0", "V0",
               "y6", "y5", "y4", "y3", "y2", "y1", "y0",
               "Y", "7·X", "S", "Z", "Проверка"]
    widths = [4, 5, 4, 4, 4, 4, 5, 4, 4, 4, 4, 4, 4, 4, 6, 6, 4, 4, 9]
    for i, w in enumerate(widths, start=1):
        ws.column_dimensions[get_column_letter(i)].width = w

    merge(ws, "A1:S1", "ТАБЛИЦА ИСТИННОСТИ  (V0 = 1; все 16 наборов X)",
          fill_color=C_INK, font=center(12, True, "FFFFFF"), align=centre_align())
    ws.row_dimensions[1].height = 24
    for j, h in enumerate(headers, start=1):
        c = ws.cell(2, j, h)
        c.font = center(9, True, "FFFFFF")
        c.fill = fill(C_BLUE)
        c.alignment = centre_align()
        c.border = border()

    r = 3
    for k in range(16):
        ws.cell(r, 1, k + 1)
        ws.cell(r, 2, k)
        ws.cell(r, 3, f"=INT(B{r}/8)")
        ws.cell(r, 4, f"=INT(MOD(B{r},8)/4)")
        ws.cell(r, 5, f"=INT(MOD(B{r},4)/2)")
        ws.cell(r, 6, f"=MOD(B{r},2)")
        ws.cell(r, 7, 1)
        formulas = [
            f'=IF($G{r}=0,0,IF(AND(C{r},OR(D{r},E{r})),1,0))',
            (f'=IF($G{r}=0,0,IF(OR(AND(D{r},E{r}),AND(C{r},NOT(D{r}),NOT(E{r})),'
             f'AND(NOT(C{r}),D{r},F{r})),1,0))'),
            (f'=IF($G{r}=0,0,IF(OR(AND(C{r},NOT(E{r})),AND(NOT(C{r}),E{r},F{r}),'
             f'AND(D{r},NOT(E{r}),NOT(F{r}))),1,0))'),
            (f'=IF($G{r}=0,0,IF(OR(AND(C{r},F{r}),AND(C{r},NOT(D{r}),NOT(E{r})),'
             f'AND(NOT(C{r}),NOT(F{r}),E{r}),AND(NOT(C{r}),NOT(F{r}),D{r})),1,0))'),
            (f'=IF($G{r}=0,0,IF(OR(AND(NOT(D{r}),E{r}),AND(NOT(D{r}),F{r}),'
             f'AND(D{r},NOT(E{r}),NOT(F{r}))),1,0))'),
            f'=IF($G{r}=0,0,IF(OR(AND(E{r},NOT(F{r})),AND(NOT(E{r}),F{r})),1,0))',
            f'=IF($G{r}=0,0,F{r})',
        ]
        for col, f in zip(range(8, 15), formulas):
            ws.cell(r, col, f)
        ws.cell(r, 15, f'=BIN2DEC(H{r}&I{r}&J{r}&K{r}&L{r}&M{r}&N{r})')
        ws.cell(r, 16, f'=IF(G{r}=0,0,7*B{r})')
        ws.cell(r, 17, f"=H{r}")
        ws.cell(r, 18, f'=IF(SUM(H{r}:N{r})=0,1,0)')
        ws.cell(r, 19, f'=IF(AND(O{r}=P{r},Q{r}=H{r},R{r}=IF(O{r}=0,1,0)),"OK","FAIL")')
        for col in range(1, 20):
            c = ws.cell(r, col)
            c.font = center(8)
            c.alignment = centre_align()
            c.border = border()
        r += 1
    ws.conditional_formatting.add(
        "S3:S18", FormulaRule(formula=['$S3="OK"'], fill=fill(C_OK)))
    ws.conditional_formatting.add(
        "S3:S18", FormulaRule(formula=['$S3="FAIL"'], fill=fill(C_FAIL)))
    merge(ws, "A20:S20",
          "При V0 = 0 формулы выходов дают y6…y0 = 0, поэтому Y = 0, S = 0, Z = 1.",
          fill_color=C_INPUT, font=center(9, False, C_INK), align=centre_align())
    ws.print_area = "A1:S20"
    ws.page_setup.orientation = "landscape"
    ws.page_setup.paperSize = ws.PAPERSIZE_A4
    ws.sheet_properties.pageSetUpPr = PageSetupProperties(fitToPage=True)
    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 1


def build_verify(ws):
    ws.sheet_view.showGridLines = False
    ws.title = "Проверка_32"
    headers = ["№", "X", "x3", "x2", "x1", "x0", "V0",
               "y6", "y5", "y4", "y3", "y2", "y1", "y0",
               "Y", "7·X", "S", "Z", "Проверка"]
    widths = [4, 5, 4, 4, 4, 4, 5, 4, 4, 4, 4, 4, 4, 4, 6, 6, 4, 4, 9]
    for i, w in enumerate(widths, start=1):
        ws.column_dimensions[get_column_letter(i)].width = w
    merge(ws, "A1:S1", "ИСЧЕРПЫВАЮЩАЯ ПРОВЕРКА: 16 значений X × 2 значения V0 = 32 набора",
          fill_color=C_INK, font=center(12, True, "FFFFFF"), align=centre_align())
    ws.row_dimensions[1].height = 24
    for j, h in enumerate(headers, start=1):
        c = ws.cell(2, j, h)
        c.font = center(9, True, "FFFFFF")
        c.fill = fill(C_BLUE)
        c.alignment = centre_align()
        c.border = border()

    r = 3
    n = 1
    for x in range(16):
        for v in (0, 1):
            ws.cell(r, 1, n)
            ws.cell(r, 2, x)
            ws.cell(r, 3, f"=INT(B{r}/8)")
            ws.cell(r, 4, f"=INT(MOD(B{r},8)/4)")
            ws.cell(r, 5, f"=INT(MOD(B{r},4)/2)")
            ws.cell(r, 6, f"=MOD(B{r},2)")
            ws.cell(r, 7, v)
            formulas = [
                f'=IF($G{r}=0,0,IF(AND(C{r},OR(D{r},E{r})),1,0))',
                (f'=IF($G{r}=0,0,IF(OR(AND(D{r},E{r}),AND(C{r},NOT(D{r}),NOT(E{r})),'
                 f'AND(NOT(C{r}),D{r},F{r})),1,0))'),
                (f'=IF($G{r}=0,0,IF(OR(AND(C{r},NOT(E{r})),AND(NOT(C{r}),E{r},F{r}),'
                 f'AND(D{r},NOT(E{r}),NOT(F{r}))),1,0))'),
                (f'=IF($G{r}=0,0,IF(OR(AND(C{r},F{r}),AND(C{r},NOT(D{r}),NOT(E{r})),'
                 f'AND(NOT(C{r}),NOT(F{r}),E{r}),AND(NOT(C{r}),NOT(F{r}),D{r})),1,0))'),
                (f'=IF($G{r}=0,0,IF(OR(AND(NOT(D{r}),E{r}),AND(NOT(D{r}),F{r}),'
                 f'AND(D{r},NOT(E{r}),NOT(F{r}))),1,0))'),
                f'=IF($G{r}=0,0,IF(OR(AND(E{r},NOT(F{r})),AND(NOT(E{r}),F{r})),1,0))',
                f'=IF($G{r}=0,0,F{r})',
            ]
            for col, f in zip(range(8, 15), formulas):
                ws.cell(r, col, f)
            ws.cell(r, 15, f'=BIN2DEC(H{r}&I{r}&J{r}&K{r}&L{r}&M{r}&N{r})')
            ws.cell(r, 16, f'=IF(G{r}=0,0,7*B{r})')
            ws.cell(r, 17, f"=H{r}")
            ws.cell(r, 18, f'=IF(SUM(H{r}:N{r})=0,1,0)')
            ws.cell(r, 19, f'=IF(AND(O{r}=P{r},Q{r}=H{r},R{r}=IF(O{r}=0,1,0)),"OK","FAIL")')
            for col in range(1, 20):
                c = ws.cell(r, col)
                c.font = center(8)
                c.alignment = centre_align()
                c.border = border()
            r += 1
            n += 1
    last = r - 1
    ws.conditional_formatting.add(
        f"S3:S{last}", FormulaRule(formula=['$S3="OK"'], fill=fill(C_OK)))
    ws.conditional_formatting.add(
        f"S3:S{last}", FormulaRule(formula=['$S3="FAIL"'], fill=fill(C_FAIL)))
    ws.cell(last + 2, 1, "Итого:")
    ws.cell(last + 2, 1).font = center(10, True)
    merge(ws, f"B{last + 2}:D{last + 2}", None)
    ws[f"B{last + 2}"] = f'=COUNTIF(S3:S{last},"OK")&" / "&COUNTA(S3:S{last})'
    ws[f"B{last + 2}"].font = center(10, True)
    ws[f"B{last + 2}"].alignment = Alignment(horizontal="left", vertical="center")
    ws[f"B{last + 2}"].fill = fill(C_OK)
    ws[f"B{last + 2}"].border = border()
    ws.print_area = f"A1:S{last + 2}"
    ws.page_setup.orientation = "landscape"
    ws.page_setup.paperSize = ws.PAPERSIZE_A4
    ws.sheet_properties.pageSetUpPr = PageSetupProperties(fitToPage=True)
    ws.page_setup.fitToWidth = 1
    ws.page_setup.fitToHeight = 0


def reference_y(x: int, v0: int) -> int:
    return 7 * x if v0 else 0


def write_truth_csv():
    OUT_CSV.parent.mkdir(parents=True, exist_ok=True)
    with OUT_CSV.open("w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["X_dec", "X_bin", "V0", "Y_dec", "Y_bin", "S", "Z"])
        for x in range(16):
            y = reference_y(x, 1)
            w.writerow([x, format(x, "04b"), 1, y, format(y, "07b"), (y >> 6) & 1, 1 if y == 0 else 0])
        w.writerow([])
        w.writerow(["# Поведение при V0=0 (выход стробируется в ноль)"])
        for x in (0, 13):
            y = reference_y(x, 0)
            w.writerow([x, format(x, "04b"), 0, y, format(y, "07b"), (y >> 6) & 1, 1])


def main():
    wb = Workbook()
    ws = wb.active
    ws.title = "lab2"
    build_lab2(ws)
    build_truth(wb.create_sheet("Таблица_истинности"))
    build_verify(wb.create_sheet("Проверка_32"))
    wb.calculation.calcMode = "auto"
    wb.calculation.fullCalcOnLoad = True
    wb.calculation.calcOnSave = True
    wb.save(OUT_XLSX)
    write_truth_csv()
    print(f"written {OUT_XLSX}")
    print(f"written {OUT_CSV}")


if __name__ == "__main__":
    main()
