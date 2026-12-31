"""Re-read MEPC.1/Circ.896 Appendix 2 Table 1 and compare it with the package CSV (#7994).

The comparison is independent of the parse that produced the CSV: it reads the
layout text of the circular (``pdftotext -layout``) block by block and compares
every printed string with the CSV cell. It writes a record that names the PDF
and the CSV by SHA-256.

Run, with a copy of the circular downloaded from the IMO site:

    python scripts/wind_propulsion/reread_circ896_matrix.py --pdf <MEPC.1-Circ.896.pdf>

Requires ``pdftotext`` (poppler) on the path. Values only are stored.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import re
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "src/digitalmodel/wind_propulsion/data"
CSV = DATA / "imo_circ896_global_wind_matrix.csv"
RECORD = DATA / "circ896_matrix_reread.json"
SOURCE_URL = ("https://wwwcdn.imo.org/localresources/en/OurWork/Environment/Documents/"
              "Air%20pollution/MEPC.1-Circ.896.pdf")

_ANGLES = re.compile(r"^\s+\d+(?:\s+\d+)+\s*$")
_ROW = re.compile(r"^\s+(<\d+|>=25)\s+(\d\.\d{4}(?:\s+\d\.\d{4})*)\s*$")


def parse_table1(text: str) -> dict[tuple[str, int], str]:
    """Cells of Table 1 keyed by (speed bin label, angle deg), values as printed."""
    start = text.find("GLOBAL WIND PROBABILITY MATRIX Wk")
    if start < 0:
        raise ValueError("Appendix 2 heading not found")
    cells: dict[tuple[str, int], str] = {}
    angles: list[int] | None = None
    for line in text[start:].splitlines():
        if _ANGLES.match(line):
            angles = [int(a) for a in line.split()]
            continue
        m = _ROW.match(line)
        if m and angles is not None:
            values = m.group(2).split()
            if len(values) != len(angles):
                raise ValueError(f"row {m.group(1)}: {len(values)} values for {len(angles)} angles")
            for angle, value in zip(angles, values):
                key = (m.group(1), angle)
                if key in cells:
                    raise ValueError(f"cell {key} printed twice")
                cells[key] = value
    return cells


def read_csv_cells(path: Path = CSV) -> dict[tuple[str, int], str]:
    """Cells of the package CSV keyed like :func:`parse_table1`."""
    cells: dict[tuple[str, int], str] = {}
    # The loader uses lower_mps for the speed, independently of the printed label.
    expected = {f"<{hi}": (hi - 1, hi) for hi in range(1, 26)}
    expected[">=25"] = (25, None)
    with path.open(encoding="utf-8", newline="") as fh:
        reader = csv.DictReader(fh)
        if not {"speed_bin", "lower_mps", "upper_mps"}.issubset(reader.fieldnames or []):
            raise ValueError("missing speed bin columns")
        for row in reader:
            label = row["speed_bin"]
            if label not in expected:
                raise ValueError(f"duplicate or unknown speed bin {label!r}")
            lo, hi = expected.pop(label)
            upper = row["upper_mps"]
            if float(row["lower_mps"]) != lo or (None if upper == "" else float(upper)) != hi:
                raise ValueError(f"incorrect bounds for speed bin {label}")
            for key, value in row.items():
                if key.startswith("a"):
                    cells[(label, int(key[1:]))] = value
    if expected:
        raise ValueError(f"missing speed bins: {sorted(expected)}")
    return cells


def compare(csv_cells: dict, pdf_cells: dict) -> list[dict]:
    """Cells whose value differs, or that one side lacks."""
    out = []
    for key in sorted(set(csv_cells) | set(pdf_cells), key=lambda k: (str(k[0]), k[1])):
        a, b = csv_cells.get(key), pdf_cells.get(key)
        if a is None or b is None or float(a) != float(b):
            out.append({"speed_bin": key[0], "angle_deg": key[1], "csv": a, "pdf": b})
    return out


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--pdf", required=True, type=Path)
    ap.add_argument("--record", type=Path, default=RECORD)
    args = ap.parse_args()
    text = subprocess.run(["pdftotext", "-layout", str(args.pdf), "-"], check=True,
                          capture_output=True, text=True).stdout
    pdf_cells = parse_table1(text)
    csv_cells = read_csv_cells()
    record = {
        "document": "IMO MEPC.1/Circ.896 (14 Dec 2021), Annex, Appendix 2, Table 1",
        "locator": "Appendix 2, Table 1, Annex page 23 (72 angles in three blocks of 24)",
        "source_url": SOURCE_URL,
        "pdf_sha256": hashlib.sha256(args.pdf.read_bytes()).hexdigest(),
        "csv": CSV.relative_to(ROOT).as_posix(),
        "csv_sha256": hashlib.sha256(CSV.read_bytes()).hexdigest(),
        "method": "pdftotext -layout, block-wise parse of the printed strings; "
                  "independent of the parse that wrote the CSV",
        "cells_compared": len(pdf_cells),
        "differences": compare(csv_cells, pdf_cells),
        "printed_sum": f"{sum(float(v) for v in pdf_cells.values()):.4f}",
        "open_top_bin_all_zero": all(float(v) == 0.0 for (b, _), v in pdf_cells.items() if b == ">=25"),
    }
    args.record.write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    print(f"{record['cells_compared']} cells, {len(record['differences'])} differences -> {args.record}")


if __name__ == "__main__":
    main()
