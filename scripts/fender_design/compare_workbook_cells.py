#!/usr/bin/env python3
"""Compare the evaluated cells of two fender design workbooks.

Both workbooks are recalculated with one engine: the ``formulas`` package
(default) or, with ``--engine libreoffice``, headless LibreOffice run as an
external program found on ``PATH`` with the forced-recalculation profile of
``scripts/oss_pilots/libreoffice_recalc_crosscheck.py`` (never the cached
values stored in the file). Every cell of the first (``before``) is compared
with the same cell of the second (``after``). Numbers must agree to ``--rel`` (default exact), text and errors
exactly. Sheets named with ``--skip-sheet`` (default README) are left out.
Cells only in ``after`` are counted as added. Exit status 1 when a cell of
``before`` changed or disappeared.

Usage::

    python compare_workbook_cells.py before.xlsx after.xlsx [--skip-sheet README] [--rel 0]
        [--engine formulas|libreoffice]
"""

from __future__ import annotations

import argparse
import importlib.util
import math
import sys
import tempfile
import warnings
from collections import Counter
from pathlib import Path

from digitalmodel.common.validate import non_negative

ENGINES = ("formulas", "libreoffice")
_PILOT = Path(__file__).resolve().parents[1] / "oss_pilots" / "libreoffice_recalc_crosscheck.py"


def _libreoffice(path: Path) -> dict[str, object]:
    """Every cell after a forced LibreOffice recalculation (formula cells always kept)."""
    import openpyxl

    pilot = sys.modules.get("libreoffice_recalc_crosscheck")
    if pilot is None:
        spec = importlib.util.spec_from_file_location("libreoffice_recalc_crosscheck", _PILOT)
        pilot = importlib.util.module_from_spec(spec)
        sys.modules[spec.name] = pilot      # its dataclass looks itself up here
        spec.loader.exec_module(pilot)
    with tempfile.TemporaryDirectory(prefix="lo-cells-") as tmp:
        book = pilot.recalculate(Path(path), Path(tmp))
        formula = openpyxl.load_workbook(book, data_only=False)
        value = openpyxl.load_workbook(book, data_only=True)
        try:
            out = {}
            for ws in formula:
                vs = value[ws.title]
                for row in ws.iter_rows():
                    for c in row:
                        x = vs[c.coordinate].value
                        if isinstance(c.value, str) and c.value.startswith("="):
                            out[f"{ws.title.upper()}!{c.coordinate}"] = blank(x)
                        elif x is not None:
                            out[f"{ws.title.upper()}!{c.coordinate}"] = x
            return out
        finally:
            formula.close()
            value.close()


def blank(x):
    """openpyxl reads a cached empty text result as None; count it as ``""``."""
    return "" if x is None else x


def evaluate(path: Path, engine: str = "formulas") -> dict[str, object]:
    """Every evaluated cell (``SHEET!A1`` -> value; errors as their text).

    ``engine`` is ``"formulas"`` or ``"libreoffice"``; anything else is refused.
    """
    if not isinstance(engine, str) or engine not in ENGINES:
        raise ValueError(f"engine must be one of {ENGINES}, got {engine!r}")
    if engine == "libreoffice":
        return _libreoffice(path)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        import formulas
        sol = formulas.ExcelModel().loads(str(path)).finish().calculate()
    out = {}
    for k, v in sol.items():
        key = str(k).upper().replace("'", "").split("]")[-1]
        if ":" in key:          # ranges duplicate their cells
            continue
        try:
            x = v.value[0][0]
        except (TypeError, IndexError, AttributeError):
            continue
        if hasattr(x, "item"):
            x = x.item()
        out[key] = x if isinstance(x, (int, float, str, bool)) or x is None else str(x)
    return out


def same(a, b, rel: float) -> bool:
    if isinstance(a, bool) or isinstance(b, bool):
        return a == b
    if isinstance(a, (int, float)) and isinstance(b, (int, float)):
        if math.isnan(a) or math.isnan(b):
            return math.isnan(a) and math.isnan(b)
        return a == b if rel == 0 else math.isclose(a, b, rel_tol=rel, abs_tol=0.0)
    return a == b


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("before", type=Path)
    ap.add_argument("after", type=Path)
    ap.add_argument("--skip-sheet", action="append", default=None)
    ap.add_argument("--rel", type=float, default=0.0)
    ap.add_argument("--engine", choices=ENGINES, default="formulas")
    a = ap.parse_args(argv)
    try:
        a.rel = non_negative("--rel", a.rel)
    except ValueError as exc:
        ap.error(str(exc))
    skip = {s.upper() for s in (a.skip_sheet or ["README"])}
    before, after = evaluate(a.before, a.engine), evaluate(a.after, a.engine)
    keep = lambda k: k.split("!")[0] not in skip  # noqa: E731
    changed = [k for k in sorted(before) if keep(k) and k in after and not same(before[k], after[k], a.rel)]
    missing = [k for k in sorted(before) if keep(k) and k not in after]
    added = [k for k in sorted(after) if keep(k) and k not in before]
    n = sum(1 for k in before if keep(k))
    numbers = sum(1 for k in before if keep(k) and isinstance(before[k], (int, float))
                  and not isinstance(before[k], bool))
    print(f"compared {n} evaluated cells of {a.before.name} ({numbers} numbers), skipping {sorted(skip)}")
    print(f"unchanged {n - len(changed) - len(missing)}; changed {len(changed)}; missing {len(missing)}; "
          f"added {len(added)}")
    if added:
        by = Counter(k.split("!")[0] or "(defined names)" for k in added)
        print("added by sheet: " + ", ".join(f"{s} {c}" for s, c in sorted(by.items())))
    kinds = Counter("text" if isinstance(before[k], str) else "number" for k in changed)
    if changed:
        print("changed by kind: " + ", ".join(f"{k} {c}" for k, c in sorted(kinds.items())))
    for k in changed[:50]:
        print(f"CHANGED {k}: {before[k]!r} -> {after[k]!r}")
    for k in missing[:50]:
        print(f"MISSING {k}: {before[k]!r}")
    return 1 if changed or missing else 0


if __name__ == "__main__":
    sys.exit(main())
