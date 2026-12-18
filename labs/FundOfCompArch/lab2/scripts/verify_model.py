#!/usr/bin/env python3
"""Verify lab2 (variant 19): simulate lab2.circ against the specification.

Delegates to the simulator in build_circ_v19 (all 16384 combinations of
x0..x3, y0..y7, v0, v1). The Excel model is checked separately by
recalculation in LibreOffice (see README).

Usage:
    /tmp/opencode/venv2/bin/python3 scripts/verify_model.py
"""

from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_circ_v19 import simulate, LAB  # noqa: E402

if __name__ == "__main__":
    simulate(LAB / "lab2.circ")
    print("RESULT: PASS")
