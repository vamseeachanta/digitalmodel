"""CSV lookup of corrosion allowance: zone x service x design life -> allowance and basis.

One row per code basis that applies to the (zone, service) pair. No coating
credit. Columns:

* ``coating``            thin / thick for the NORSOK M-001 splash rule;
* ``rate_mm_per_yr``     wall-loss rate for a rate rule, blank otherwise;
* ``allowance_mm``       rate x life, the code minimum or value, or blank
                         when the code prescribes none (operator-specified)
                         or the value is not held;
* ``governs``            rate / code minimum / code value / not prescribed / not held;
* ``above_norsok_max``   pipeline and riser rows: allowance above the NORSOK
                         M-001 10 mm submarine-pipeline maximum;
* ``register_key``, ``clause_status`` the register entry behind the row
                         (document, edition and clause in
                         ``data/corrosion_basis_register.yml``);
* ``basis``              short note on the rule's conditions.

Regenerate with ``python -m digitalmodel.corrosion_allowance.lookup <out.csv>``.
"""

from __future__ import annotations

import csv
import sys
from tempfile import NamedTemporaryFile
from pathlib import Path

from digitalmodel.corrosion_allowance.allowance import SERVICES, ZONES, allowance_table

DESIGN_LIVES = (10.0, 15.0, 20.0, 25.0, 30.0, 40.0, 50.0)

COLUMNS = (
    "zone",
    "service",
    "design_life_yr",
    "code",
    "coating",
    "rate_mm_per_yr",
    "allowance_mm",
    "governs",
    "above_norsok_max",
    "register_key",
    "clause_status",
    "basis",
)


def build_rows() -> list[dict[str, str]]:
    rows = []
    for zone in ZONES:
        for service in SERVICES:
            for life in DESIGN_LIVES:
                for r in allowance_table(zone, service, life):
                    rows.append({
                        "zone": zone,
                        "service": service,
                        "design_life_yr": f"{life:g}",
                        "code": r.basis.code,
                        "coating": r.basis.coating,
                        "rate_mm_per_yr": "" if r.rate_mm_per_yr is None else f"{r.rate_mm_per_yr:.3f}",
                        "allowance_mm": "" if r.allowance_mm is None else f"{r.allowance_mm:.3f}",
                        "governs": r.governs,
                        "above_norsok_max": "" if r.above_norsok_max is None else str(r.above_norsok_max).lower(),
                        "register_key": r.basis.key,
                        "clause_status": r.clause_status,
                        "basis": r.basis.note,
                    })
    return rows


def write_csv(path: str | Path) -> Path:
    path = Path(path)
    rows = build_rows()
    fh = NamedTemporaryFile("w", dir=path.parent, newline="", encoding="utf-8", delete=False)
    temp = Path(fh.name)
    try:
        with fh:
            w = csv.DictWriter(fh, fieldnames=COLUMNS, lineterminator="\n")
            w.writeheader()
            w.writerows(rows)
        temp.replace(path)
    finally:
        temp.unlink(missing_ok=True)
    return path


if __name__ == "__main__":  # pragma: no cover
    write_csv(sys.argv[1] if len(sys.argv) > 1 else "corrosion-allowance-lookup.csv")
