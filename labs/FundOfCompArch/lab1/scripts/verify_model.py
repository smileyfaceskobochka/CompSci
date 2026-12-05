#!/usr/bin/env python3
"""Exhaustively verify the corrected FOCA lab #1 Excel model.

The script opens ``lab1_model.xlsx`` in headless LibreOffice, sets every
combination N = 0..7, X = 0..255 on the screen form, forces recalculation and
compares the eight output cells I8:I15 with the reference

    Y = (X >> N) & 0xFF          (logical right shift)

It writes:
  docs/evidence/verify.log        full log and summary
  docs/truth_table.csv            compact table for the report
  docs/truth_table_full.csv       all 2048 checked combinations

Run from the repository root:

    python3 labs/FundOfCompArch/lab1/scripts/verify_model.py
"""

from __future__ import annotations

import csv
import datetime as dt
import pathlib
import subprocess
import sys
import time

LAB = pathlib.Path(__file__).resolve().parent.parent
MODEL = LAB / "lab1_model.xlsx"
EVIDENCE = LAB / "docs" / "evidence"
LOG = EVIDENCE / "verify.log"
TABLE = LAB / "docs" / "truth_table.csv"
TABLE_FULL = LAB / "docs" / "truth_table_full.csv"

REPRESENTATIVE_X = [0x00, 0x01, 0x0F, 0x2A, 0x55, 0x80, 0xA5, 0xB5, 0xFF]
PASS_STR = "PASS"
FAIL_STR = "FAIL"


def reference_y(x: int, n: int) -> int:
    return (x >> n) & 0xFF


def bits(value: int, width: int) -> list[int]:
    return [(value >> i) & 1 for i in range(width)]


def connect(port: int, profile: str):
    import uno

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


def main() -> int:
    if not MODEL.exists():
        print("model not found:", MODEL, file=sys.stderr)
        return 1
    EVIDENCE.mkdir(parents=True, exist_ok=True)

    import uno
    from com.sun.star.beans import PropertyValue

    def prop(name, value):
        item = PropertyValue()
        item.Name = name
        item.Value = value
        return item

    proc, ctx = connect(2006, "file:///tmp/opencode/foca_lab1_verify_profile")
    rows = []
    per_n = {n: [0, 0] for n in range(8)}
    try:
        desktop = ctx.ServiceManager.createInstanceWithContext(
            "com.sun.star.frame.Desktop", ctx
        )
        doc = desktop.loadComponentFromURL(
            uno.systemPathToFileUrl(str(MODEL)), "_blank", 0, (prop("Hidden", True),)
        )
        sh = doc.getSheets().getByName("lab1")

        f13 = sh.getCellRangeByName("F13").getFormula().replace(";", ",")
        i11 = sh.getCellRangeByName("I11").getFormula().replace(";", ",")

        for n in range(8):
            nb = bits(n, 3)
            for i, bit in enumerate(nb):
                sh.getCellRangeByName("C%d" % (3 + i)).setValue(bit)
            for x in range(256):
                xb = bits(x, 8)
                for i, bit in enumerate(xb):
                    sh.getCellRangeByName("C%d" % (8 + i)).setValue(bit)
                doc.calculateAll()
                actual_bits = [int(round(sh.getCellRangeByName("I%d" % (8 + i)).getValue()))
                               for i in range(8)]
                actual = sum(b << i for i, b in enumerate(actual_bits))
                expected = reference_y(x, n)
                ok = actual == expected
                per_n[n][0 if ok else 1] += 1
                rows.append((n, x, expected, actual, actual_bits, ok))

        # ---- regression cases for the two repaired formulas --------------
        def set_case(n: int, x: int) -> int:
            for i, bit in enumerate(bits(n, 3)):
                sh.getCellRangeByName("C%d" % (3 + i)).setValue(bit)
            for i, bit in enumerate(bits(x, 8)):
                sh.getCellRangeByName("C%d" % (8 + i)).setValue(bit)
            doc.calculateAll()
            return sum(
                int(round(sh.getCellRangeByName("I%d" % (8 + i)).getValue())) << i
                for i in range(8)
            )

        regression = [
            ("F13 / d5: N=5, X=181", 5, 181, set_case(5, 181),
             int(round(sh.getCellRangeByName("F13").getValue()))),
            ("I11 / y3: N=2, X=165", 2, 165, set_case(2, 165), None),
        ]

        doc.close(True)
        desktop.terminate()
    finally:
        try:
            proc.wait(timeout=15)
        except subprocess.TimeoutExpired:
            proc.terminate()

    total = len(rows)
    passed = sum(1 for r in rows if r[5])
    failed = total - passed
    failures = [r for r in rows if not r[5]]
    now = dt.datetime.now().strftime("%Y-%m-%d %H:%M:%S")

    # ---- log -------------------------------------------------------------
    lines = []
    lines.append("FOCA lab #1 — exhaustive verification of lab1_model.xlsx")
    lines.append("date: " + now)
    lines.append("model: " + str(MODEL))
    lines.append("reference: Y = (X >> N) & 0xFF (logical right shift, 8 bits)")
    lines.append("inputs: N=0..7 (C5,C4,C3), X=0..255 (C15..C8)")
    lines.append("outputs: y0..y7 = I8..I15")
    lines.append("")
    lines.append("repaired formulas read back from the workbook (semicolons shown as commas):")
    lines.append("  F13 = " + f13)
    lines.append("  I11 = " + i11)
    lines.append("")
    lines.append("per-N results:")
    for n in range(8):
        ok, bad = per_n[n]
        lines.append(f"  N={n}: {ok}/256 pass" + ("" if bad == 0 else f", {bad} fail"))
    lines.append("")
    lines.append("regression cases for the repaired cells:")
    for name, n, x, actual, d5 in regression:
        exp = reference_y(x, n)
        state = PASS_STR if actual == exp else FAIL_STR
        extra = "" if d5 is None else f", d5={d5}"
        lines.append(f"  {name}: Y={actual} (expected {exp}) {state}{extra}")
    lines.append("")
    if failures:
        lines.append(f"FAILURES ({failed}), first 20:")
        for n, x, exp, act, b, _ in failures[:20]:
            lines.append(
                "  N=%d X=%d (0x%02X): expected %d, actual %d, bits=%s"
                % (n, x, x, exp, act, "".join(str(v) for v in reversed(b)))
            )
    else:
        lines.append("FAILURES: 0")
    lines.append("")
    lines.append(f"RESULT: {passed}/{total} PASS" if failed == 0 else
                 f"RESULT: {passed}/{total} PASS, {failed} FAIL")
    LOG.write_text("\n".join(lines) + "\n", encoding="utf-8")

    # ---- compact table for the report -----------------------------------
    with TABLE.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["N", "X_dec", "X_bin", "Y_expected", "Y_actual", "Y_bin",
                    "y7", "y6", "y5", "y4", "y3", "y2", "y1", "y0", "result"])
        for n in range(8):
            for x in REPRESENTATIVE_X:
                actual = int(rows[n * 256 + x][3])
                bits_actual = rows[n * 256 + x][4]
                w.writerow([n, x, f"{x:08b}", reference_y(x, n), actual,
                            f"{actual:08b}", *reversed(bits_actual),
                            PASS_STR if actual == reference_y(x, n) else FAIL_STR])
        w.writerow([])
        w.writerow(["summary", f"{passed}/{total}", PASS_STR if failed == 0 else FAIL_STR])

    # ---- full table ------------------------------------------------------
    with TABLE_FULL.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["N", "X_dec", "X_bin", "Y_expected", "Y_actual", "Y_bin", "result"])
        for n, x, expected, actual, _bits, ok in rows:
            w.writerow([n, x, f"{x:08b}", expected, actual, f"{actual:08b}",
                        PASS_STR if ok else FAIL_STR])

    print(LOG.read_text(encoding="utf-8"))
    return 0 if failed == 0 else 2


if __name__ == "__main__":
    raise SystemExit(main())
