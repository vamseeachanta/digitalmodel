# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Published stiff-over-soft clay tests against the Zheng et al. (2016) fit (#7713).

Except for the five E2 thickness ratios below, normalised values come from
the Lee et al. (2022) accepted manuscript,
Table 3 (centrifuge tests of Hossain and Randolph 2010a, generic spudcan) and
Table 2 (this study's centrifuge tests, generic spudcan A). Sources and
locators: ``data/spudcan_clay_crust/sources.yml``.

For the five E2 tests with D = 3 m, Lee Table 3 repeats the t/D of
the 6 m tests. Use Zheng (2016) Table 1 geometry instead, consistent
with the crust thicknesses reported by Safinus (2016, PDF p. 189).

The Hossain and Randolph tests are part of the data the fit was calibrated on,
so their ratios are in-sample. Lee et al.'s T1-T6 tests were reported in 2022,
after the fit, and are out-of-sample for it; Lee et al. used them to calibrate
their own skirted-spudcan extension. Ratios are reported, not forced: this is a
comparison of an empirical fit with tests, not a validation.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from digitalmodel.geotechnical.spudcan_zheng_2016 import zheng_2016_normalised

SOURCES_PATH = (Path(__file__).resolve().parents[3] / "data" / "spudcan_clay_crust"
                / "sources.yml")
COMPARISON_CLASS = "empirical fit vs centrifuge test (not a validation)"
_KEYS = ("diameter_m", "thickness_ratio", "strength_ratio", "gradient_ratio",
         "d_peak_over_d", "q_peak_over_su_soft")


def _rows(citation: str, locator: str, sample: str,
          rows: dict[str, tuple[float, ...]]) -> dict[str, dict[str, Any]]:
    return {name: {"citation_id": citation, "locator": locator, "sample": sample,
                   **dict(zip(_KEYS, values))} for name, values in rows.items()}


#: D (m), t/D, s_ub/s_ut, kD/s_ub, d_peak/D, q_peak/s_ub.
HOSSAIN_RANDOLPH_2010A = _rows(
    "lee-2022-mitigation-stiff-over-soft", "Table 3, Hossain & Randolph (2010a) rows. "
    "For E2 tests with D = 3 m, t/D from Zheng (2016) Table 1.",
    "in Zheng et al. (2016) calibration data", {
        "E2UU-I-T2": (6, 0.25, 0.527, 0, 0.05, 9.36),
        "E2UU-I-T3": (3, 0.5, 0.749, 0, 0.23, 10.09),
        "E2UU-II-T5": (6, 0.75, 0.287, 0, 0.07, 16.23),
        "E2UU-II-T6": (3, 1.5, 0.512, 0, 0.52, 14.74),
        "E1UU-II-T5": (6, 0.75, 0.64, 0, 0.37, 10.77),
        "E2UNU-II-T6": (3, 1.5, 0.278, 0.616, 0.61, 30.48),
        "E2UNU-II-T5": (6, 0.75, 0.28, 0.642, 0.06, 20.12),
        "E1UNU-II-T5": (6, 0.75, 0.405, 1.88, 0.63, 19.89),
        "E2UU-III-T8": (6, 1.0, 0.316, 0, 0.14, 18.85),
        "E2UU-III-T9": (3, 2.0, 0.515, 0, 0.81, 18.36),
        "E2UU-IV-T11": (6, 1.25, 0.311, 0, 0.24, 21.72),
        "E2UU-IV-T12": (3, 2.5, 0.618, 0, 1.4, 16.02),
        "E1UU-IV-T11": (6, 1.25, 0.68, 0, 0.99, 12.92),
        "E1UU-II-T6": (3, 1.5, 0.753, 0, 1.26, 12.09),
        "E1UNU-II-T6": (3, 1.5, 0.597, 0.75, 1.45, 18.48),
        "E1UU-IV-T12": (3, 2.5, 0.726, 0, 2.37, 15.13),
    })

LEE_2022_TABLE_2 = _rows(
    "lee-2022-mitigation-stiff-over-soft", "Table 2, spudcan A (generic) rows",
    "not in Zheng et al. (2016) calibration data (tests reported 2022)", {
        "T1": (12, 1.0, 0.39, 0, 0.67, 14.44),
        "T2": (12, 1.0, 0.47, 0.4, 0.91, 16.16),
        "T3": (12, 1.0, 0.71, 0.46, 1.17, 12.71),
        "T4": (12, 0.75, 0.48, 0.45, 0.98, 12.48),
        "T5": (12, 0.75, 0.53, 0.22, 0.67, 14.28),
        "T6": (12, 1.5, 0.26, 0, 0.47, 25.38),
    })


def compare_cases() -> list[dict[str, Any]]:
    """Fit against every transcribed test: predicted, measured and their ratio."""
    out = []
    for name, case in {**HOSSAIN_RANDOLPH_2010A, **LEE_2022_TABLE_2}.items():
        q, d = zheng_2016_normalised(strength_ratio=case["strength_ratio"],
                                     thickness_ratio=case["thickness_ratio"],
                                     gradient_ratio=case["gradient_ratio"])
        out.append({"case": name, **case, "comparison_class": COMPARISON_CLASS,
                    "predicted_q_peak_over_su_soft": q, "predicted_d_peak_over_d": d,
                    "q_ratio_predicted_to_measured": q / case["q_peak_over_su_soft"],
                    "d_ratio_predicted_to_measured": d / case["d_peak_over_d"]})
    return out
