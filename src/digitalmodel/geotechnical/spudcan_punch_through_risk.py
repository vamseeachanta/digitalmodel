# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Fs/Rp punch-through risk zone of a spudcan in strong-over-weak soil (#7713).

Hossain, Menzies, Bhardwaj and Wong (2025), "Factor of safety for assessing
punch-through failure during installation and preloading of spudcan
foundations", Jack-up conference 2025, Paper 13 (public archive; locator in
``data/spudcan_clay_crust/sources.yml``). The paper modifies the McClelland
Engineers (1983) and Senner (1993) charts:

    Fs = Qmax / VLo   (peak capacity of the strong layer / maximum preload)
    Rp = Qmin / VLo   (minimum capacity of the weak layer / maximum preload)

Table 1 zones:

    1 High              Fs <= 1.00        and Rp <= 1.0
    2 Moderate to High  1.00 < Fs <= 1.35 and Rp <= 1.0
    3 Low to Moderate   1.35 < Fs <= 1.50 and Rp <= 1.0
    4 Low               Fs > 1.50 and/or Rp > 1.0

Status: proposed for ISO 19905-4 by the IOGP/ISO jack-up panel task group; the
paper states it has not been accepted by the full committee. Qmax and Qmin come
from a load-penetration curve the user supplies (for example the stiff-over-soft
screen in ``spudcan_clay_crust``); this function does not compute them.

Qmin > Qmax is not strong over weak; the paper excludes that point (Fig. 5h),
so the zone is reported as not established. Education only, not site advice.
"""

from __future__ import annotations

import json
import math
from decimal import Decimal
from pathlib import Path
from typing import Any

TOOL_NAME = "spudcan_punch_through_risk_zone"
SOURCES_PATH = (Path(__file__).resolve().parents[3] / "data" / "spudcan_clay_crust"
                / "sources.yml")
SOURCE = ("Hossain, Menzies, Bhardwaj and Wong (2025), Jack-up conference 2025, "
          "Paper 13, Table 1 (zones) and Table 2 (29 case histories)")
STATUS = ("proposed for ISO 19905-4; not accepted by the full ISO committee "
          "(paper, abstract note)")
#: (zone, risk, upper Fs bound inclusive) for Rp <= 1.0; zone 4 is the rest.
ZONES = ((1, "High", 1.00), (2, "Moderate to High", 1.35), (3, "Low to Moderate", 1.50))
LIMITS = (
    "Qmax and Qmin are inputs; their accuracy governs the zone (paper, Cautions).",
    "Geohazards, footprints, boulders, consolidation during a preload halt and "
    "dynamic loads are not considered (paper, Cautions).",
    "A High zone is not the sole basis to reject a jack-up (paper, Cautions).",
)


def _number(name: str, value: Any, *, positive: bool) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    value = float(value)
    if not math.isfinite(value) or (value <= 0.0 if positive else value < 0.0):
        raise ValueError(f"{name} must be finite and {'> 0' if positive else '>= 0'}")
    return value


def punch_through_risk_zone(*, q_max_kn: float, q_min_kn: float,
                            preload_kn: float) -> dict[str, Any]:
    """MCP-ready Fs, Rp and Table 1 zone over plain JSON numbers (kN)."""
    q_max = _number("q_max_kn", q_max_kn, positive=True)
    q_min = _number("q_min_kn", q_min_kn, positive=False)
    v_lo = _number("preload_kn", preload_kn, positive=True)
    # Compare decimal load ratios before rounding them for JSON.
    preload = Decimal(str(v_lo))
    fs = Decimal(str(q_max)) / preload
    rp = Decimal(str(q_min)) / preload
    strong_over_weak = q_min <= q_max
    zone: int | None = None
    risk = "not established"
    if strong_over_weak:
        zone, risk = 4, "Low"
        if rp <= 1:
            for number, label, fs_upper in ZONES:
                if fs <= Decimal(str(fs_upper)):
                    zone, risk = number, label
                    break
    notes = []
    if not strong_over_weak:
        notes.append("Qmin > Qmax: not strong over weak; outside the chart (Fig. 5h).")
    if fs < Decimal("0.4"):
        notes.append("Fs below 0.4 is about where the stillwater load falls for most "
                     "rigs; hull buoyancy then limits punch-through damage (paper).")
    if rp < Decimal("0.2"):
        notes.append("Rp below 0.2 represents soil conditions the paper calls unlikely.")
    result = {
        "tool": TOOL_NAME, "fs": float(fs), "rp": float(rp), "zone": zone, "risk": risk,
        "strong_over_weak": strong_over_weak, "notes": notes, "source": SOURCE,
        "status": STATUS, "limits": list(LIMITS),
        "inputs": {"q_max_kn": q_max, "q_min_kn": q_min, "preload_kn": v_lo},
    }
    json.dumps(result, allow_nan=False)
    return result


_TABLE_2_KEYS = ("diameter_m", "q_max_mn", "q_min_mn", "preload_mn", "fs_published",
                 "rp_published")
#: Table 2 of the paper: D (m), Qmax, Qmin, VLo (MN), published Fs, Rp. Whether
#: punch-through occurred is shown only by Figure 7 markers, so it is not transcribed.
HOSSAIN_2025_TABLE_2: dict[str, dict[str, Any]] = {
    f"case_history_{i}": {"citation_id": "hossain-2025-punch-through-fs-rp",
                          "locator": f"Table 2, case history {i}",
                          **dict(zip(_TABLE_2_KEYS, row))}
    for i, row in enumerate((
        (12.1, 27, 21, 35.5, 0.76, 0.59),
        (12.1, 30.5, 25.5, 35.6, 0.86, 0.72),
        (13.5, 60, 48, 56, 1.07, 0.86),
        (12.1, 29, 22, 35.6, 0.81, 0.62),
        (11.9, 34, 18, 30.5, 1.11, 0.59),
        (11.9, 120, 72, 72.8, 1.65, 0.99),
        (11.9, 72, 72, 70.6, 1.02, 1.02),
        (11.9, 88.96, 80.07, 70.6, 1.26, 1.13),
        (11.9, 152, 140, 105, 1.45, 1.33),
        (11.9, 125, 110, 113, 1.11, 0.97),
        (11.9, 145.3, 138, 62, 2.34, 2.23),
        (11.9, 77.6, 63.3, 89.7, 0.87, 0.71),
        (11.9, 99.79, 76.72, 66.19, 1.51, 1.16),
        (11.9, 66.72, 43.6, 70.28, 0.95, 0.62),
        (11.9, 66.72, 40, 76, 0.88, 0.53),
        (11.9, 66.72, 43, 76, 0.88, 0.57),
        (15.69, 65.7, 58.84, 73.97, 0.89, 0.80),
        (12.65, 47.56, 44.13, 42.03, 1.13, 1.05),
        (12.65, 33.34, 29.42, 42.03, 0.79, 0.70),
        (17.17, 105.9, 92.18, 86.73, 1.22, 1.06),
        (17.17, 84.34, 65.7, 86.73, 0.97, 0.76),
        (17.98, 58.84, 53, 81.4, 0.72, 0.65),
        (13.82, 52.3, 36.28, 77.47, 0.68, 0.47),
        (13.82, 39.22, 23.53, 77.47, 0.51, 0.30),
        (15.14, 61.4, 44.13, 68.65, 0.89, 0.64),
        (15.14, 57.66, 40.2, 68.65, 0.84, 0.59),
        (15.14, 60.9, 44.13, 68.65, 0.89, 0.64),
        (17.17, 60.8, 56.88, 80.4, 0.76, 0.71),
        (17.17, 41.19, 18.63, 77.47, 0.53, 0.24),
    ), start=1)
}
