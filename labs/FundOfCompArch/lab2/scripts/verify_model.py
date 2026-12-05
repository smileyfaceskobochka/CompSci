#!/usr/bin/env python3
"""Verify the FOCA lab 2 Excel model against the reference function.

Reference (variant 19):
    Y = V0 ? 7*X : 0,  X = 0..15,  Y is 7-bit
    S = y6 = (Y >> 6) & 1 (senior/sign bit of the 7-bit result)
    Z = 1 if Y == 0 else 0

The workbook is recalculated by LibreOffice headless first, so the values read
below are the actual values produced by the Excel formulas, not stale cache.
The 32-row `Проверка_32` sheet is the exhaustive check; additionally, the
visible screen form `lab2` is recalculated for three examples.

Usage:
    /tmp/opencode/venv/bin/python3 scripts/verify_model.py
"""

from __future__ import annotations

import datetime as dt
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

from openpyxl import load_workbook

LAB = Path(__file__).resolve().parent.parent
XLSX = LAB / "lab2_model.xlsx"
LOG = LAB / "docs" / "evidence" / "verify.log"


def soffice() -> str:
    exe = shutil.which("soffice") or shutil.which("libreoffice")
    if not exe:
        raise RuntimeError("LibreOffice (soffice) not found")
    return exe


def recalc_copy(modify=None) -> Path:
    """Copy the workbook, optionally modify inputs, recalculate with LO."""
    tmpdir = Path(tempfile.mkdtemp(prefix="foca_lab2_", dir="/tmp/opencode"))
    src = XLSX
    if modify is not None:
        wb = load_workbook(XLSX)
        modify(wb["lab2"])
        src = tmpdir / "modified.xlsx"
        wb.calculation.fullCalcOnLoad = True
        wb.save(src)
    outdir = tmpdir / "out"
    outdir.mkdir()
    subprocess.run(
        [soffice(), "--headless", "--convert-to", "xlsx", "--outdir", str(outdir), str(src)],
        check=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=180,
    )
    converted = outdir / src.name
    if not converted.exists():
        raise RuntimeError("LibreOffice did not produce a converted workbook")
    return converted


def expected_y(x: int, v0: int) -> int:
    return 7 * x if v0 else 0


def screen_example(wb, x: int, v0: int):
    """Read the visible screen form outputs for the current inputs."""
    ws = wb["lab2"]
    bits = [int(ws[f"{c}6"].value) for c in "CDEF"]
    got_x = 8 * bits[0] + 4 * bits[1] + 2 * bits[2] + bits[3]
    y_bits = [int(ws[f"{c}20"].value) for c in "CDEFGHI"]
    y = 0
    for b in y_bits:
        y = (y << 1) | b
    return {
        "x": got_x,
        "v0": int(ws["K6"].value),
        "y": y,
        "ydec": int(ws["D23"].value),
        "s": int(ws["G23"].value),
        "z": int(ws["I23"].value),
        "check": ws["O10"].value,
        "result": ws["K16"].value,
    }


def main() -> int:
    lines: list[str] = []
    passed = total = 0
    failures: list[str] = []

    # ---------------------------------------------------------------- 32 cases
    wb = load_workbook(recalc_copy(), data_only=True)
    ws = wb["Проверка_32"]
    lines.append("FOCA lab 2 — functional model verification")
    lines.append(f"date: {dt.datetime.now().isoformat(timespec='seconds')}")
    lines.append(f"model: {XLSX.relative_to(LAB.parent.parent.parent)}")
    lines.append("reference: Y = V0 ? 7*X : 0; S = (Y >> 6) & 1; Z = (Y == 0)")
    lines.append("=" * 92)
    lines.append(f"{'#':>3} {'X':>3} {'V0':>3} | {'Yref':>5} {'Yact':>5} | "
                 f"{'Sref':>4} {'Sact':>4} | {'Zref':>4} {'Zact':>4} | result")
    lines.append("-" * 92)
    for r in range(3, 35):
        x = int(ws.cell(r, 2).value)
        v0 = int(ws.cell(r, 7).value)
        y = int(ws.cell(r, 15).value)
        s = int(ws.cell(r, 17).value)
        z = int(ws.cell(r, 18).value)
        y_ref = expected_y(x, v0)
        s_ref = (y_ref >> 6) & 1
        z_ref = 1 if y_ref == 0 else 0
        ok = (y, s, z) == (y_ref, s_ref, z_ref)
        passed += int(ok)
        total += 1
        if not ok:
            failures.append(f"case {total}: X={x}, V0={v0}")
        lines.append(
            f"{total:>3} {x:>3} {v0:>3} | {y_ref:>5} {y:>5} | "
            f"{s_ref:>4} {s:>4} | {z_ref:>4} {z:>4} | {'PASS' if ok else 'FAIL'}"
        )
    lines.append("-" * 92)
    lines.append(f"SUMMARY: {passed}/{total} PASS")
    lines.append("RESULT: " + ("PASS (all 16 X values x 2 V0 values)" if passed == total else "FAIL"))

    # ------------------------------------------------- visible truth table 16/16
    ws2 = wb["Таблица_истинности"]
    tt_ok = 0
    for r in range(3, 19):
        x = int(ws2.cell(r, 2).value)
        y = int(ws2.cell(r, 15).value)
        s = int(ws2.cell(r, 17).value)
        z = int(ws2.cell(r, 18).value)
        if (y, s, z) == (7 * x, (7 * x >> 6) & 1, 1 if y == 0 else 0):
            tt_ok += 1
    lines.append(f"visible truth table (V0=1): {tt_ok}/16 PASS")

    # ------------------------------------------------------ screen form examples
    lines.append("-" * 92)
    lines.append("visible screen form `lab2` (real cells, recalculated):")
    examples = [
        ("X=1, V0=1", None),
        ("X=1, V0=0", lambda ws: ws.__setitem__("K6", 0)),
        ("X=0, V0=1", lambda ws: ([ws.__setitem__(f"{c}6", 0) for c in "CDEF"],
                                   ws.__setitem__("K6", 1))),
    ]
    screen_ok = 0
    for label, mod in examples:
        wb_ex = load_workbook(recalc_copy(mod), data_only=True)
        ex = screen_example(wb_ex, 0, 0)
        x_ref = 0 if label.startswith("X=0") else 1
        v0_ref = 0 if label.endswith("V0=0") else 1
        y_ref = expected_y(x_ref, v0_ref)
        s_ref = (y_ref >> 6) & 1
        z_ref = 1 if y_ref == 0 else 0
        ok = (ex["x"], ex["v0"], ex["y"], ex["s"], ex["z"], ex["ydec"]) == (
            x_ref, v0_ref, y_ref, s_ref, z_ref, y_ref)
        screen_ok += int(ok)
        lines.append(
            f"  {label}: X={ex['x']} V0={ex['v0']} Y={ex['y']} S={ex['s']} Z={ex['z']} "
            f"check={ex['check']} | {'PASS' if ok else 'FAIL'}"
        )
    lines.append(f"screen form examples: {screen_ok}/{len(examples)} PASS")
    lines.append("=" * 92)

    text = "\n".join(lines) + "\n"
    LOG.parent.mkdir(parents=True, exist_ok=True)
    LOG.write_text(text, encoding="utf-8")
    print(text, end="")
    return 0 if passed == total and tt_ok == 16 and screen_ok == len(examples) else 1


if __name__ == "__main__":
    sys.exit(main())
