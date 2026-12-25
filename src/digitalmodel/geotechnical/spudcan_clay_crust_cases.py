# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Published stiff-over-soft clay cases for the clay-crust spudcan screen (#7713).

Lee et al. (2015), Table 2, gives LDFE peak bearing capacities at punch-through
for a conventional 20 m spudcan (spudcan A) in two stiff-over-soft clay
profiles. ``compare_published_case`` runs ``clay_crust_screen`` on the case
inputs and reports the ratio of the screen's governing peak to the published
LDFE peak. This is a comparison against a different method, not a validation:
the LDFE model carries strain-rate enhancement (mu = 0.1), strain softening
(delta_rem = 0.33, xi_95 = 15) and the spudcan shape, which the static screen
does not. Sources and locators: ``data/spudcan_clay_crust/sources.yml``.

Group II has a soft-clay strength gradient (su_b = 25 + 2(z - t) kPa). The
screen holds constant strength in each layer, so that comparison is reported
as not established.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from digitalmodel.geotechnical.spudcan_clay_crust import StiffOverSoftClay, clay_crust_screen

SOURCES_PATH = (Path(__file__).resolve().parents[3] / "data" / "spudcan_clay_crust"
                / "sources.yml")
CITATION = "lee-2015-novel-spudcan-table-2"
COMPARISON_CLASS = "screen vs published LDFE (not a validation)"
DIFFERENCES = (
    "LDFE strength is raised by strain rate (mu = 0.1, reference rate 1.5 %/h); the screen uses intact su.",
    "LDFE includes strain softening (delta_rem = 0.33, xi_95 = 15); the screen does not.",
    "LDFE models the conventional spudcan A shape; the screen uses a flat circular base.",
    "LDFE penetrates continuously with large deformation and trapped crust; the screen is a static closed form.",
)

#: Table 2 values, spudcan A (conventional). Peak loads in MN.
PUBLISHED_CASES: dict[str, dict[str, Any]] = {
    "lee_2015_group_i_spudcan_a": {
        "citation_id": CITATION, "locator": "Table 2, Group I, spudcan A",
        "diameter_m": 20.0, "crust_thickness_m": 7.0, "su_crust_kpa": 50.0,
        "su_soft_kpa": 10.0, "soft_strength_gradient_kpa_m": 0.0,
        "unit_weight_kn_m3": 5.88, "published_peak_mn": 67.46,
    },
    "lee_2015_group_ii_spudcan_a": {
        "citation_id": CITATION, "locator": "Table 2, Group II, spudcan A",
        "diameter_m": 20.0, "crust_thickness_m": 10.0, "su_crust_kpa": 100.0,
        "su_soft_kpa": 25.0, "soft_strength_gradient_kpa_m": 2.0,
        "unit_weight_kn_m3": 5.88, "published_peak_mn": 173.52,
    },
}


def compare_published_case(name: str) -> dict[str, Any]:
    """Screen peak against the published LDFE peak for one Table 2 case."""
    case = PUBLISHED_CASES[name]
    base = {"case": name, "citation_id": case["citation_id"], "locator": case["locator"],
            "published_peak_mn": case["published_peak_mn"],
            "comparison_class": COMPARISON_CLASS}
    if case["soft_strength_gradient_kpa_m"] != 0.0:
        return {**base, "status": "not established",
                "reason": "the screen has no soft-clay strength gradient; "
                          f"the case has {case['soft_strength_gradient_kpa_m']} kPa/m"}
    profile = StiffOverSoftClay(
        crust_thickness_m=case["crust_thickness_m"], su_crust_kpa=case["su_crust_kpa"],
        su_soft_kpa=case["su_soft_kpa"], soft_bottom_m=7.0 * case["diameter_m"],
        crust_weight_kn_m3=case["unit_weight_kn_m3"],
        soft_weight_kn_m3=case["unit_weight_kn_m3"])
    # Preload is not part of the comparison; the published peak is passed only
    # so the screen's margin fields are defined.
    screen = clay_crust_screen(profile, case["diameter_m"],
                               preload_kn=case["published_peak_mn"] * 1000.0)
    executed = {k: v for k, v in screen["methods"].items() if v["status"] == "executed"}
    peaks = {k: v["peak_load_kn"] / 1000.0 for k, v in executed.items()}
    governing = screen["governing_method"]
    return {**base, "status": "compared", "screen_peak_mn": peaks,
            "governing_method": governing,
            "screen_peak_tip_depth_m": executed[governing]["peak_tip_depth_m"],
            "screen_to_published_ratio": peaks[governing] / case["published_peak_mn"],
            "differences": list(DIFFERENCES)}
