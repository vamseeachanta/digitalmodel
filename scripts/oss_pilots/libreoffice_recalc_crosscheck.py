#!/usr/bin/env python3
"""LibreOffice pilot: a second formula engine for the fender check workbook.

Optional open-source pilot for the reports scout
(``docs/oss-landscape/units-reports-export.md``). The fender workbook tests
recompute every live formula with one engine, the ``formulas`` package
(EUPL-1.1+). This script recomputes the same workbooks with LibreOffice Calc
(MPL-2.0), run as an external program (``soffice --headless``), and compares
both engines with each other and with the Python module.

LibreOffice is never imported and never vendored. It is found on ``PATH``
and run in a throwaway user profile. The profile sets
``OOXMLRecalcMode = 0`` (always recalculate on load). Without it, a headless
conversion keeps the cached value stored in the file: on a workbook whose
``=2+3`` cell held a stale cache of 99, the default profile returned 99 and
the forced profile 5. A workbook written by openpyxl holds no cached values,
so the default would be harmless there. The setting matters for workbooks
that Excel has saved.

Cases (all from ``examples/hydrodynamics/fender_design``):

* ``generic``: the generic case as built.
* ``changed``: every method input moved across its thresholds
  (``CHANGED`` in ``tests/hydrodynamics/fender_design/test_workbook.py``).
* ``ufc_hand``: the UFC 4-152-01 Eq. 5-2 hand case, 823.7 kNm on the UFC row.
* ``refused``: a negative displacement, which the module refuses; ``#N/A``
  must reach every design energy.

Usage::

    PYTHONPATH=src python scripts/oss_pilots/libreoffice_recalc_crosscheck.py [--json out.json]
"""

from __future__ import annotations

import argparse
import json
import math
import shutil
import subprocess
import sys
import tempfile
import time
import warnings
from dataclasses import asdict, dataclass, field
from pathlib import Path

from digitalmodel.common.validate import non_negative

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples" / "hydrodynamics" / "fender_design"

RECALC_PROFILE = """<?xml version="1.0" encoding="UTF-8"?>
<oor:items xmlns:oor="http://openoffice.org/2001/registry"
 xmlns:xs="http://www.w3.org/2001/XMLSchema"
 xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance">
<item oor:path="/org.openoffice.Office.Calc/Formula/Load"><prop oor:name="OOXMLRecalcMode" oor:op="fuse"><value>0</value></prop></item>
<item oor:path="/org.openoffice.Office.Calc/Formula/Load"><prop oor:name="ODFRecalcMode" oor:op="fuse"><value>0</value></prop></item>
</oor:items>
"""

# Same input moves as test_workbook.CHANGED.
CHANGED = dict(M=90_000.0, DWT=70_000.0, LBP=230.0, BEAM=36.0, DEPTH=13.5, X=90.0, ALPHA=3.0,
               STRUCT="closed", DEFL=0.12, NCALLS=400.0, CONT=1, TUGS=1)
UFC_HAND = dict(M=0.40 * 1.025 * 180 * 32 * 12, X=90.0, ALPHA=0.0, VOVR=0.10)
# A displacement the module refuses: #N/A must reach every energy and check.
REFUSED = dict(M=-1.0)


def find_soffice() -> str | None:
    """The LibreOffice executable on PATH, or None."""
    return shutil.which("soffice") or shutil.which("libreoffice")


def recalculate(path: Path, out_dir: Path, *, force: bool = True, soffice: str | None = None) -> Path:
    """Load ``path`` in headless LibreOffice and save it as xlsx in ``out_dir``.

    ``force`` writes a throwaway profile that recalculates every formula on
    load; ``force=False`` uses an empty profile with LibreOffice's default.
    """
    exe = soffice or find_soffice()
    if exe is None:
        raise FileNotFoundError("LibreOffice (soffice) is not on PATH")
    path = Path(path)
    if not path.is_file():
        raise FileNotFoundError(path)
    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="lo-profile-") as profile:
        if force:
            (Path(profile) / "user").mkdir()
            (Path(profile) / "user" / "registrymodifications.xcu").write_text(RECALC_PROFILE)
        cmd = [exe, f"-env:UserInstallation={Path(profile).as_uri()}", "--headless", "--norestore",
               "--convert-to", "xlsx", "--outdir", str(out_dir), str(path)]
        subprocess.run(cmd, check=True, capture_output=True, timeout=300)
    out = out_dir / (path.stem + ".xlsx")
    if not out.is_file():
        raise RuntimeError(f"LibreOffice wrote no output for {path}")
    return out


def _key(sheet: str, ref: str) -> str:
    return f"{sheet.upper()}!{ref.upper()}"


def cached_values(path: Path) -> dict[str, object]:
    """Every cell that holds a formula in ``path``, read as its cached value."""
    import openpyxl

    book_f = openpyxl.load_workbook(path, data_only=False)
    book_v = openpyxl.load_workbook(path, data_only=True)
    try:
        out = {}
        for ws in book_f:
            vs = book_v[ws.title]
            for row in ws.iter_rows():
                for c in row:
                    if isinstance(c.value, str) and c.value.startswith("="):
                        out[_key(ws.title, c.coordinate)] = vs[c.coordinate].value
        return out
    finally:
        book_f.close()
        book_v.close()


def formulas_values(path: Path) -> dict[str, object]:
    """Every cell evaluated by the ``formulas`` package (errors as text)."""
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        import formulas
        sol = formulas.ExcelModel().loads(str(path)).finish().calculate()
    out = {}
    for k, v in sol.items():
        key = str(k).upper().replace("'", "").split("]")[-1]
        if ":" in key:
            continue
        try:
            x = v.value[0][0]
        except (TypeError, IndexError, AttributeError):
            continue
        out[key] = x
    return out


def _number(x):
    if isinstance(x, bool):
        return float(x)
    if isinstance(x, (int, float)):
        return float(x)
    try:  # numpy scalars
        return float(x.item())
    except (AttributeError, TypeError, ValueError):
        return None


def _is_error(x) -> bool:
    return (isinstance(x, str) and x.startswith("#")) or type(x).__name__ == "XlError"


def _text(x) -> str:
    # openpyxl reads a cached empty string as None
    return "" if x is None else str(x)


@dataclass
class Agreement:
    cells: int = 0
    numeric_equal: int = 0          # |a - b| <= rel * max(|a|, |b|, 1e-300)
    max_rel_diff: float = 0.0
    both_error: int = 0
    text_equal: int = 0
    disagree: list[tuple[str, str, str]] = field(default_factory=list)
    missing: list[str] = field(default_factory=list)  # formula cells the reference did not evaluate
    coverage: str = "complete"                        # "not established" when any cell is missing


def compare(lo: dict[str, object], ref: dict[str, object], *, rel: float = 1e-9) -> Agreement:
    """Agreement of LibreOffice values with a reference engine, over the formula cells of ``lo``.

    ``rel`` is a finite, non-negative relative tolerance. Two errors agree only
    when their codes match (``#N/A`` against ``#DIV/0!`` is a disagreement).
    A cell of ``lo`` that ``ref`` did not evaluate is listed in ``missing``
    and makes ``coverage`` "not established".
    """
    rel = non_negative("rel", rel)
    a = Agreement()
    for key, x in sorted(lo.items()):
        if key not in ref:
            a.missing.append(key)
            continue
        y = ref[key]
        a.cells += 1
        nx, ny = _number(x), _number(y)
        if _is_error(x) or _is_error(y):
            if _is_error(x) and _is_error(y) and str(x).upper() == str(y).upper():
                a.both_error += 1
            else:
                a.disagree.append((key, repr(x), repr(y)))
        elif nx is not None and ny is not None and not (math.isnan(nx) or math.isnan(ny)):
            d = abs(nx - ny) / max(abs(nx), abs(ny), 1e-300)
            a.max_rel_diff = max(a.max_rel_diff, d if nx != ny else 0.0)
            if d <= rel or nx == ny:
                a.numeric_equal += 1
            else:
                a.disagree.append((key, repr(x), repr(y)))
        elif _text(x) == _text(y):
            a.text_equal += 1
        else:
            a.disagree.append((key, repr(x), repr(y)))
    if a.missing:
        a.coverage = "not established"
    return a


def _set_inputs(src: Path, out: Path, values: dict) -> Path:
    import openpyxl

    wb = openpyxl.load_workbook(src)
    for name, value in values.items():
        sheet, ref = list(wb.defined_names[name].destinations)[0]
        wb[sheet][ref.replace("$", "")].value = value
    wb.save(out)
    wb.close()
    return out


def build_cases(work: Path) -> dict[str, tuple[Path, list, bool]]:
    """The three workbooks, the Python module's methods, and whether the
    workbook's inputs match those methods (False for the UFC hand case)."""
    sys.path.insert(0, str(EXAMPLE))
    from build_fender_workbook import build_workbook
    from fender_case import compute, load_case

    base_case = load_case(EXAMPLE / "generic_case.yaml")
    res = compute(base_case, citations="record")
    generic = build_workbook(res, work / "generic.xlsx")
    changed = _set_inputs(Path(generic), work / "changed.xlsx", CHANGED)
    ufc = _set_inputs(Path(generic), work / "ufc_hand.xlsx", UFC_HAND)
    refused = _set_inputs(Path(generic), work / "refused.xlsx", REFUSED)

    case = load_case(EXAMPLE / "generic_case.yaml")
    case["ship"].update(displacement_t=CHANGED["M"], dwt_t=CHANGED["DWT"], lbp_m=CHANGED["LBP"],
                        beam_m=CHANGED["BEAM"])
    case["berth"].update(water_depth_m=CHANGED["DEPTH"], contact_x_from_bow_m=CHANGED["X"],
                         berthing_angle_deg=CHANGED["ALPHA"], structure="closed",
                         fender_deflection_m=0.12)
    case["conditions"].update(berthings_per_year=400, continuous_berth=True, tugs=True)
    changed_methods = compute(case, citations="record").methods
    return {"generic": (Path(generic), list(res.methods), True),
            "changed": (changed, list(changed_methods), True),
            "ufc_hand": (ufc, list(res.methods), False),
            "refused": (refused, list(res.methods), False)}


def run(work: Path) -> dict:
    """Recalculate every case with both engines and compare."""
    import openpyxl  # noqa: F401  (fail early when the example cannot be built)

    report = {"soffice": find_soffice(), "cases": {}}
    ver = subprocess.run([report["soffice"], "--version"], capture_output=True, text=True, timeout=60)
    report["libreoffice_version"] = ver.stdout.strip()
    for name, (book, methods, matched) in build_cases(work).items():
        t0 = time.perf_counter()
        lo_book = recalculate(book, work / "lo")
        t_lo = time.perf_counter() - t0
        lo = cached_values(lo_book)
        t0 = time.perf_counter()
        fx = formulas_values(book)
        t_fx = time.perf_counter() - t0
        agree = compare(lo, fx)
        row = {"formula_cells": len(lo), "seconds_libreoffice": round(t_lo, 2),
               "seconds_formulas": round(t_fx, 2), "vs_formulas": asdict(agree)}
        row["vs_formulas"]["disagree"] = agree.disagree[:20]
        row["vs_formulas"]["missing"] = agree.missing[:20]
        if matched:
            worst = 0.0
            for i, m in enumerate(methods, start=2):
                got = _number(lo.get(f"METHODS!J{i}"))
                worst = max(worst, abs(got - m.design_energy_knm) / abs(m.design_energy_knm))
            row["methods_rows"] = len(methods)
            row["max_rel_diff_design_energy_vs_python"] = worst
        else:
            energies = [lo.get(f"METHODS!J{i}") for i in range(2, len(methods) + 2)]
            row["design_energy_errors"] = sum(_is_error(x) for x in energies)
            if name == "ufc_hand":
                ufc_row = 2 + [r.method for r in methods].index("ufc")
                row["ufc_cm"] = _number(lo.get(f"METHODS!C{ufc_row}"))
                row["ufc_design_energy_knm"] = _number(lo.get(f"METHODS!J{ufc_row}"))
        report["cases"][name] = row
    return report


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--json", type=Path, help="write the report here")
    args = ap.parse_args(argv)
    if find_soffice() is None:
        print("LibreOffice (soffice) is not on PATH", file=sys.stderr)
        return 2
    with tempfile.TemporaryDirectory(prefix="lo-pilot-") as tmp:
        report = run(Path(tmp))
    text = json.dumps(report, indent=2, default=str)
    if args.json:
        args.json.write_text(text + "\n")
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
