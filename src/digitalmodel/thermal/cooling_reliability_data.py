"""Cooling-plant failure data with table locators, for ``cooling_redundancy_screen``.

Source: US Army TM 5-698-5, *Survey of Reliability and Availability
Information for Power Distribution, Power Generation, and Heating, Ventilating
and Air Conditioning (HVAC) Components for Commercial, Industrial, and Utility
Installations*, 22 July 2006, approved for public release; appendix B, PREP
database version 4.2. Table 5-1 (page 5-1) defines inherent availability
``Ai = MTBF / (MTBF + MTTR)`` and failures per year ``8760 / MTBF``.

The rows hold the printed MTBF [h], MTTR [h], inherent availability, failures
per year, unit years and failures. They are category and class averages over
the surveyed commercial, industrial and utility sites. They are not data-center
plant figures, and the issue's IEEE 493 tables are still not held. MTTR here is
repair downtime without logistics delay (Table 5-1, Rdt / Tf), so the
availability from these rows is inherent, not operational.

Use: ``row = tm5_698_5_unit("H10-200")`` and pass ``row["mtbf_h"]`` and
``row["mttr_h"]`` to a ``cooling_redundancy_screen`` subsystem.
"""

from __future__ import annotations

from typing import Any

__all__ = ["TM_5_698_5", "tm5_698_5_unit"]

_SOURCE = "US Army TM 5-698-5 (22 July 2006), appendix B, PREP database version 4.2"


def _row(item: str, name: str, page: str, mtbf: float, mttr: float, ai: float,
         per_year: float, unit_years: float, failures: int) -> dict[str, Any]:
    return {
        "item": item,
        "name": name,
        "mtbf_h": mtbf,
        "mttr_h": mttr,
        "inherent_availability": ai,
        "failures_per_year": per_year,
        "unit_years": unit_years,
        "failures": failures,
        "source": _SOURCE,
        "locator": f"appendix B, page {page}, Item {item}",
    }


TM_5_698_5: dict[str, dict[str, Any]] = {
    r["item"]: r
    for r in (
        _row("H10-000", "chiller, all types", "B-4", 74109.90, 12.62, 0.999829779, 0.11820, 2021.9, 239),
        _row("H10-200", "chiller, centrifugal", "B-4", 190872.1, 14.52, 0.999923928, 0.04589, 544.7, 25),
        _row("H14-000", "cooling tower, all types", "B-5", 272229.7, 80.89, 0.999702865, 0.03218, 839.1, 27),
        _row("H26-000", "pump, all types", "B-9", 1387387.0, 7.09, 0.999994889, 0.00631, 1742.2, 11),
        _row("H26-100", "pump, centrifugal", "B-9", 1507638.0, 6.75, 0.999995523, 0.00581, 1376.8, 8),
    )
}


def tm5_698_5_unit(item: str) -> dict[str, Any]:
    """Return a copy of one TM 5-698-5 row by its item number (for example ``"H10-200"``)."""
    try:
        return dict(TM_5_698_5[item])
    except KeyError:
        raise KeyError(f"{item!r} is not held; held items: {', '.join(sorted(TM_5_698_5))}") from None
