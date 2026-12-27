"""Pile axial tension (pullout) capacity in the case generator (#7316)."""
import math
from pathlib import Path

import pytest

from digitalmodel.geotechnical.pile_axial_cases import (
    TENSION_SOURCE,
    evaluate_case,
    expand_cases,
)

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pile_axial_capacity"

SAND = {"name": "uniform-dense-sand", "status": "synthetic",
        "basis": "generic example, not a site", "submerged_unit_weight_kn_m3": 10.0,
        "type": "sand", "relative_density": "dense", "soil": "sand"}
CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example, not a site",
        "submerged_unit_weight_kn_m3": 6.0, "type": "clay",
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}


def _case(profile, direction, **kwargs):
    kwargs.setdefault("tip_condition", "plugged")
    return expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[profile], slice_m=1.0, load_direction=direction,
                        **kwargs)[0]


def test_tension_case_spec_names_the_load_direction():
    case = _case(SAND, "tension")
    assert case["load_case"]["type"] == "static_axial_tension"
    assert case["case_id"].endswith("-tension")
    assert _case(SAND, "compression")["load_case"]["type"] == "static_axial_compression"


def test_tension_capacity_is_shaft_friction_without_end_bearing():
    # API RP 2A-WSD 21st ed., pullout clause (locator assumed, #7427 after-merge
    # read): the pullout capacity should not exceed Qf, the total skin friction. Dense sand, Table 1: f = min(0.46 * 10 z, 96) kPa.
    result = evaluate_case(_case(SAND, "tension"), catalogue_directory=DIRECTORY)
    depths = [i + 0.5 for i in range(20)]  # mid-depth on every slice (#7332 read)
    shaft = math.fsum(min(0.46 * 10.0 * z, 96.0) * math.pi * 1.0 for z in depths)
    assert result["end_bearing_kn"] == 0.0
    assert result["skin_friction_kn"] == pytest.approx(shaft, rel=1e-12)
    assert result["total_capacity_kn"] == pytest.approx(shaft, rel=1e-12)
    assert result["load_direction"] == "tension"
    assert TENSION_SOURCE in result["sources"]


def test_tension_source_marks_unread_locators_as_assumed():
    # #7427 after-merge read: "Sec. 6.4.1" is the compression clause (Eq. 6.4.1-1,
    # Qd = Qf + Qp), not the pullout limit; no licensed copy was read, so the
    # pullout locator and the edition of the K = 0.8 wording are marked assumed.
    assert "6.4.1" not in TENSION_SOURCE
    assert "pullout clause (locator assumed" in TENSION_SOURCE
    assert "K = 0.8" in TENSION_SOURCE and "December 2000" in TENSION_SOURCE
    assert "Supplement 3" in TENSION_SOURCE and "assumed" in TENSION_SOURCE.split("K = 0.8")[1]
    result = evaluate_case(_case(SAND, "tension"), catalogue_directory=DIRECTORY)
    assert not any("6.4.1" in source for source in result["sources"])
    assert any("pullout clause locator" in gap and "assumed" in gap
               for gap in result["not_established"])


@pytest.mark.parametrize("profile", [SAND, CLAY])
def test_tension_equals_compression_shaft_and_is_lower(profile):
    compression = evaluate_case(_case(profile, "compression"), catalogue_directory=DIRECTORY)
    tension = evaluate_case(_case(profile, "tension"), catalogue_directory=DIRECTORY)
    assert tension["total_capacity_kn"] == compression["skin_friction_kn"]
    assert tension["total_capacity_kn"] < compression["total_capacity_kn"]


def test_tension_result_states_its_gaps():
    result = evaluate_case(_case(CLAY, "tension"), catalogue_directory=DIRECTORY)
    gaps = " ".join(result["not_established"])
    assert "pile weight" in gaps and "API RP 2GEO" in gaps


def test_tension_needs_no_tip_basis_but_rejects_unknown_direction():
    case = expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                        soil_profiles=[SAND], load_direction="tension")[0]
    assert evaluate_case(case, catalogue_directory=DIRECTORY)["end_bearing_kn"] == 0.0
    with pytest.raises(ValueError, match="load_direction"):
        _case(SAND, "lateral")
    with pytest.raises(ValueError, match="exactly one"):
        expand_cases(water_depths_m=[100.0], diameters_m=[1.0], penetrations_m=[20.0],
                     soil_profiles=[SAND], load_direction="compression")
