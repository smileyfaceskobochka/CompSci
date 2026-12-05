#!/usr/bin/env python3
"""Build the visual Excel screen form for FOCA lab #1 (variant 14).

The script takes a copy of the source sheet ``lab1`` (formulas preserved),
repairs F13/I11, styles the signal panel, embeds a fragment of the real
Logisim export ``docs/fig_circ.png``, saves ``lab1_model.xlsx`` and exports the
real screen form to PDF/PNG.

Prerequisite (from the repository root):

    ./labs/FundOfCompArch/tools/export_circ.sh \
        labs/FundOfCompArch/lab1/lab1_gates.circ \
        labs/FundOfCompArch/lab1/docs/fig_circ.png 3 true

Then run:

    python3 labs/FundOfCompArch/lab1/scripts/build_model.py

The original FundOfCompArch-labs.xlsx is never modified.
"""

from __future__ import annotations

import pathlib
import re
import subprocess
import sys
import time
import zipfile

LAB = pathlib.Path(__file__).resolve().parent.parent
SOURCE = LAB.parent / "FundOfCompArch-labs.xlsx"
BASE = pathlib.Path("/tmp/opencode/foca_lab1_base.xlsx")
TARGET = LAB / "lab1_model.xlsx"
CIRC_PNG = LAB / "docs" / "fig_circ.png"
SCHEME_PNG = LAB / "docs" / "evidence" / "fig_form.png"
EVIDENCE = LAB / "docs" / "evidence"
PDF = EVIDENCE / "excel_screen.pdf"
FULL_PNG = EVIDENCE / "form_full.png"
PANEL_PNG = EVIDENCE / "form_panel.png"
SCHEME_CROP = EVIDENCE / "form_scheme.png"

N_VALUE = 5
X_VALUE = 0b10110101  # 181
Y_VALUE = X_VALUE >> N_VALUE  # 5


def bits(value: int, width: int) -> list[int]:
    return [(value >> i) & 1 for i in range(width)]


def patch_cell(xml: str, ref: str, formula: str | None = None, value: int | None = None) -> str:
    pattern = re.compile(r'(<c r="' + re.escape(ref) + r'"(?:\s[^>]*)?>)(.*?)(</c>)', re.S)
    match = pattern.search(xml)
    if match is None:
        raise RuntimeError(f"cell {ref} not found")
    inner = match.group(2)
    if formula is not None:
        inner = re.sub(
            r"<f[^>]*>.*?</f>",
            '<f aca="false">' + formula.replace("&", "&amp;") + "</f>",
            inner,
            count=1,
            flags=re.S,
        )
    if value is not None:
        if "<v>" in inner:
            inner = re.sub(r"<v>.*?</v>", f"<v>{value}</v>", inner, count=1, flags=re.S)
        else:
            inner = f"<v>{value}</v>" + inner
    return xml[: match.start()] + match.group(1) + inner + match.group(3) + xml[match.end() :]


def build_base() -> None:
    """Patch formulas/inputs in a copy; keep the original xlsx untouched."""
    with zipfile.ZipFile(SOURCE) as zin:
        entries = {name: zin.read(name) for name in zin.namelist()}

    sheet = entries["xl/worksheets/sheet1.xml"].decode("utf-8")
    sheet = patch_cell(sheet, "F13", formula="IF(AND(C5,F4,C3),1,0)")
    sheet = patch_cell(
        sheet,
        "I11",
        formula="IF(OR(AND(F8,C11),AND(F9,C12),AND(F10,C13),"
        "AND(F11,C14),AND(F12,C15)),1,0)",
    )
    for i, bit in enumerate(bits(N_VALUE, 3)):
        sheet = patch_cell(sheet, "C%d" % (3 + i), value=bit)
    for i, bit in enumerate(bits(X_VALUE, 8)):
        sheet = patch_cell(sheet, "C%d" % (8 + i), value=bit)
    entries["xl/worksheets/sheet1.xml"] = sheet.encode("utf-8")

    wb = entries["xl/workbook.xml"].decode("utf-8")
    wb = re.sub(r'<sheet name="lab2"[^>]*/>', "", wb)
    entries["xl/workbook.xml"] = wb.encode("utf-8")
    rels = entries["xl/_rels/workbook.xml.rels"].decode("utf-8")
    rels = re.sub(r'<Relationship Id="rId4"[^>]*/>', "", rels)
    entries["xl/_rels/workbook.xml.rels"] = rels.encode("utf-8")
    ct = entries["[Content_Types].xml"].decode("utf-8")
    ct = ct.replace(
        '<Override PartName="/xl/worksheets/sheet2.xml" '
        'ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>',
        "",
    )
    entries["[Content_Types].xml"] = ct.encode("utf-8")
    entries.pop("xl/worksheets/sheet2.xml", None)

    with zipfile.ZipFile(BASE, "w", zipfile.ZIP_DEFLATED) as zout:
        for name, data in entries.items():
            zout.writestr(name, data)


def make_scheme_png() -> None:
    """Crop the real Logisim export to the aspect of the form image area."""
    if not CIRC_PNG.exists():
        raise SystemExit(
            "missing " + str(CIRC_PNG) + "\nrun: ./labs/FundOfCompArch/tools/"
            "export_circ.sh labs/FundOfCompArch/lab1/lab1_gates.circ "
            "labs/FundOfCompArch/lab1/docs/fig_circ.png 3 true"
        )
    from PIL import Image

    SCHEME_PNG.parent.mkdir(parents=True, exist_ok=True)
    src = Image.open(CIRC_PNG).convert("RGBA")
    bg = Image.new("RGBA", src.size, (255, 255, 255, 255))
    im = Image.alpha_composite(bg, src).convert("RGB")
    # upper-left fragment: inputs N/X and decoder; aspect matches the form area
    im.crop((0, 0, 2700, 1830)).save(SCHEME_PNG)


# --------------------------------------------------------------------- UNO
def connect(port=2013):
    import uno

    profile = "file:///tmp/opencode/foca_lab1_form_profile"
    proc = subprocess.Popen(
        [
            "soffice", "--headless", f"-env:UserInstallation={profile}",
            f"--accept=socket,host=127.0.0.1,port={port};urp;StarOffice.ComponentContext",
            "--norestore", "--nologo",
        ],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    local = uno.getComponentContext()
    resolver = local.ServiceManager.createInstanceWithContext(
        "com.sun.star.bridge.UnoUrlResolver", local
    )
    ctx = None
    for _ in range(120):
        try:
            ctx = resolver.resolve(
                "uno:socket,host=127.0.0.1,port=%d;urp;StarOffice.ComponentContext" % port
            )
            break
        except Exception:
            time.sleep(0.5)
    if ctx is None:
        proc.terminate()
        raise RuntimeError("could not connect to LibreOffice")
    return proc, ctx


def style_workbook() -> None:
    import uno
    from com.sun.star.beans import PropertyValue

    def prop(name, value):
        item = PropertyValue()
        item.Name = name
        item.Value = value
        return item

    def border(cell, color=0x7F7F7F, width=20):
        line = uno.createUnoStruct("com.sun.star.table.BorderLine2")
        line.Color = color
        line.InnerLineWidth = 0
        line.OuterLineWidth = width
        line.LineDistance = 0
        line.LineStyle = 0  # com.sun.star.table.BorderLineStyle.SOLID
        cell.TopBorder = line
        cell.BottomBorder = line
        cell.LeftBorder = line
        cell.RightBorder = line

    def paint(addr, back=None, color=None, size=None, bold=False,
              align="center", border_color=None, border_width=20,
              wrap=False, italic=False, font="Liberation Sans"):
        rng = sh.getCellRangeByName(addr)
        if back is not None:
            rng.CellBackColor = back
        if color is not None:
            rng.CharColor = color
        if size is not None:
            rng.CharHeight = float(size)
        if bold:
            rng.CharWeight = 150.0
        if italic:
            rng.CharPosture = uno.Enum("com.sun.star.awt.FontSlant", "ITALIC")
        rng.CharFontName = font
        hj = uno.Enum("com.sun.star.table.CellHoriJustify",
                      "CENTER" if align == "center" else ("LEFT" if align == "left" else "RIGHT"))
        rng.HoriJustify = hj
        rng.VertJustify = uno.Enum("com.sun.star.table.CellVertJustify", "CENTER")
        rng.IsTextWrapped = wrap
        if border_color is not None:
            ra = rng.getRangeAddress()
            for r in range(ra.StartRow, ra.EndRow + 1):
                for c in range(ra.StartColumn, ra.EndColumn + 1):
                    border(sh.getCellByPosition(c, r), border_color, border_width)

    def label(addr, text):
        sh.getCellRangeByName(addr).setString(text)

    proc, ctx = connect()
    try:
        desktop = ctx.ServiceManager.createInstanceWithContext(
            "com.sun.star.frame.Desktop", ctx
        )
        doc = desktop.loadComponentFromURL(
            uno.systemPathToFileUrl(str(BASE)), "_blank", 0, (prop("Hidden", True),)
        )
        sheets = doc.getSheets()
        if sheets.hasByName("lab2"):
            sheets.removeByName("lab2")
        sh = sheets.getByName("lab1")
        doc.calculateAll()

        # ---- geometry -----------------------------------------------------
        widths = {0: 400, 1: 2200, 2: 1100, 3: 400, 4: 2200, 5: 1100,
                  6: 400, 7: 2200, 8: 1100, 9: 400}
        for i in range(10, 18):
            widths[i] = 1900
        widths[18] = 720
        for i, w in widths.items():
            sh.getColumns().getByIndex(i).Width = w
        for r in range(0, 22):
            sh.getRows().getByIndex(r).Height = 600
        sh.getRows().getByIndex(0).Height = 900
        sh.getRows().getByIndex(1).Height = 650
        sh.getRows().getByIndex(15).Height = 700

        # ---- title and headers -------------------------------------------
        sh.getCellRangeByName("A1:J1").merge(True)
        label("A1", "ЭКРАННАЯ ФОРМА СДВИГАТЕЛЯ  Y = X >> N")
        paint("A1:J1", back=0x1F4E79, color=0xFFFFFF, size=14, bold=True, border_color=0x1F4E79)

        label("B2", "ВХОД N")
        label("E2", "ИНВЕРСИИ")
        sh.getCellRangeByName("H2:I2").merge(True)
        label("H2", "ВЫХОД Y")
        for a in ("B2:C2", "E2:F2", "H2:I2"):
            paint(a, back=0xDDEBF7, color=0x1F4E79, size=12, bold=True, border_color=0x1F4E79)

        label("B7", "ВХОД X  (данные)")
        label("E7", "DC 3→8  /  d")
        label("H7", "ВЫХОД Y")
        for a in ("B7:C7", "E7:F7", "H7:I7"):
            paint(a, back=0xDDEBF7, color=0x1F4E79, size=11, bold=True, border_color=0x1F4E79)

        # ---- N and NOT panel ---------------------------------------------
        for a in ("B3:B5", "B8:B15"):
            paint(a, back=0xF2F2F2, color=0x000000, size=11, bold=True, border_color=0x9E9E9E)
        for a in ("C3:C5", "C8:C15"):
            paint(a, back=0xFFF2CC, color=0x000000, size=13, bold=True, border_color=0xBF9000)
        for a in ("E3:E5", "E8:E15"):
            paint(a, back=0xF2F2F2, color=0x000000, size=11, bold=True, border_color=0x9E9E9E)
        for a in ("F3:F5", "F8:F15"):
            paint(a, back=0xDDEBF7, color=0x000000, size=13, bold=True, border_color=0x2E75B6)
        for a in ("H8:H15",):
            paint(a, back=0xF2F2F2, color=0x000000, size=11, bold=True, border_color=0x9E9E9E)
        for a in ("I8:I15",):
            paint(a, back=0xE2EFDA, color=0x000000, size=13, bold=True, border_color=0x548235)

        for a in ("D3:D5", "D8:D15", "G8:G15"):
            paint(a, color=0x7F7F7F, size=15, bold=True)
            for r in range(sh.getCellRangeByName(a).getRangeAddress().StartRow,
                           sh.getCellRangeByName(a).getRangeAddress().EndRow + 1):
                sh.getCellByPosition(sh.getCellRangeByName(a).getRangeAddress().StartColumn, r).setString("→")

        # ---- decimal indicators (K2, L2, M2 as in the report) ------------
        for col, text, formula in (
            ("K", "N", "=BIN2DEC(CONCAT(C5,C4,C3))"),
            ("L", "X", "=BIN2DEC(CONCAT(C15,C14,C13,C12,C11,C10,C9,C8))"),
            ("M", "Y", "=BIN2DEC(CONCAT(I15,I14,I13,I12,I11,I10,I9,I8))"),
        ):
            label(f"{col}1", text)
            paint(f"{col}1", back=0x1F4E79, color=0xFFFFFF, size=11, bold=True, border_color=0x1F4E79)
            if sh.getCellRangeByName(f"{col}2").getFormula() == "":
                sh.getCellRangeByName(f"{col}2").setFormula(formula.replace(",", ";"))
            paint(f"{col}2", back=0xFFFFFF, color=0x1F4E79, size=16, bold=True, border_color=0x1F4E79)

        # ---- notes -------------------------------------------------------
        sh.getCellRangeByName("A16:J16").merge(True)
        label("A16", "Жёлтые — ввод; голубые — формулы; зелёные — выходы.")
        paint("A16:J16", color=0x595959, size=9, italic=True, align="left", border_color=0xD9D9D9)

        # ---- schematic header and image ---------------------------------
        sh.getCellRangeByName("K3:S3").merge(True)
        label("K3", "ФУНКЦИОНАЛЬНАЯ СХЕМА:  DC 3→8  +  матрица И–ИЛИ  +  splitter")
        paint("K3:S3", back=0x1F4E79, color=0xFFFFFF, size=12, bold=True, border_color=0x1F4E79)

        sh.getCellRangeByName("K21:S21").merge(True)
        label("K21", "44 AND = 8 + 36;  7 OR;  3 NOT;  1 splitter.  Схема соответствует формулам F8:F15 и I8:I15.")
        paint("K21:S21", color=0x595959, size=9, italic=True, align="left", border_color=0xD9D9D9)

        # clear any old drawing objects and insert the new schematic
        dp = sh.DrawPage
        while dp.getCount():
            dp.remove(dp.getByIndex(0))
        shape = doc.createInstance("com.sun.star.drawing.GraphicObjectShape")
        shape.GraphicURL = uno.systemPathToFileUrl(str(SCHEME_PNG))
        pos = sh.getCellByPosition(10, 3).Position  # K4
        shape.Position = pos
        size = uno.createUnoStruct("com.sun.star.awt.Size")
        size.Width = sum(widths[c] for c in range(10, 18))
        size.Height = sum(sh.getRows().getByIndex(r).Height for r in range(3, 20))  # rows 4..20
        shape.Size = size
        dp.add(shape)

        # ---- page setup --------------------------------------------------
        style = doc.getStyleFamilies().getByName("PageStyles").getByName(sh.PageStyle)
        style.IsLandscape = True
        style.Width = 29700
        style.Height = 21000
        style.LeftMargin = 700
        style.RightMargin = 700
        style.TopMargin = 700
        style.BottomMargin = 700
        style.ScaleToPagesX = 1
        style.ScaleToPagesY = 1
        style.CenterHorizontally = True
        style.CenterVertically = True

        rng = uno.createUnoStruct("com.sun.star.table.CellRangeAddress")
        rng.Sheet = 0
        rng.StartColumn = 0
        rng.StartRow = 0
        rng.EndColumn = 18
        rng.EndRow = 21
        sh.setPrintAreas((rng,))

        doc.calculateAll()
        doc.storeAsURL(
            uno.systemPathToFileUrl(str(TARGET)),
            (prop("FilterName", "Calc MS Excel 2007 XML"), prop("Overwrite", True)),
        )
        doc.storeToURL(
            uno.systemPathToFileUrl(str(PDF)),
            (prop("FilterName", "calc_pdf_Export"), prop("Overwrite", True)),
        )
        doc.close(True)
        desktop.terminate()
    finally:
        try:
            proc.wait(timeout=15)
        except subprocess.TimeoutExpired:
            proc.terminate()


def export_pngs() -> None:
    subprocess.run(
        ["pdftoppm", "-r", "240", "-png", "-singlefile", str(PDF), str(FULL_PNG.with_suffix(""))],
        check=True,
    )
    from PIL import Image, ImageChops

    im = Image.open(FULL_PNG).convert("RGB")
    diff = ImageChops.difference(im, Image.new("RGB", im.size, (255, 255, 255)))
    bbox = diff.getbbox()
    if bbox:
        pad = 20
        box = (max(0, bbox[0] - pad), max(0, bbox[1] - pad),
               min(im.width, bbox[2] + pad), min(im.height, bbox[3] + pad))
        im = im.crop(box)
        im.save(FULL_PNG)
    w, h = im.size
    # left signal panel and right schematic with a small overlap
    im.crop((0, 0, int(w * 0.46), h)).save(PANEL_PNG)
    im.crop((int(w * 0.42), 0, w, h)).save(SCHEME_CROP)


def main() -> int:
    if not SOURCE.exists():
        print("source workbook not found:", SOURCE, file=sys.stderr)
        return 1
    EVIDENCE.mkdir(parents=True, exist_ok=True)
    make_scheme_png()
    build_base()
    style_workbook()
    export_pngs()
    print("wrote", TARGET)
    for p in (PDF, FULL_PNG, PANEL_PNG, SCHEME_CROP):
        print("wrote", p)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
