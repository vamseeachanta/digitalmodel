"""Independent arithmetic for the five-member synthetic TM survey (#2202)."""
from copy import deepcopy
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.hull_wastage_screen.screen import assess
from digitalmodel.hull_wastage_screen.tm_csv import read_elements_csv

EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/hull-wastage-screen"


@pytest.fixture
def survey():
    data = yaml.safe_load((EXAMPLE / "input.yml").read_text())["hull_wastage_screen"]
    data["elements"] = read_elements_csv(EXAMPLE / data.pop("elements_csv"), "csr")["elements"]
    return data


def test_synthetic_survey_golden(survey):
    """Two 1 m plates, two .2 m webs at ±.9 m and a central .6 m web.

    Symmetry gives both extreme fibre distances = 1 m. Sum rectangle inertias
    and A*d² using gross 12 mm and reduced plate/web thicknesses 11/10 mm.
    The deck loses 1.9 mm as gauged, or 2 mm allowing for uncertainty.
    """
    before = deepcopy(survey)
    result = assess(survey)
    assert survey == before
    assert result["verdict"] == "SUBSTANTIAL CORROSION MONITOR"
    assert result["decision"] == {"verdict": "MONITOR", "action": "SUBSTANTIAL CORROSION"}
    assert result["governing"] == ["element:deck", "grid:deck"]
    deck = result["elements"][0]
    assert deck["diminution_mm"] == pytest.approx(1.9)
    assert deck["allowable_margin_mm"] == pytest.approx(2.4)
    assert deck["renewal_mm"] == pytest.approx(10.6)
    assert deck["monitor_boundary_mm"] == pytest.approx(11.1)
    assert deck["lower_bound_mm"] == pytest.approx(11)
    section = result["checks"]["global"]
    for name, t, w in (("gross", .012, .012), ("measured", .011, .010)):
        inertia = 2*(t + t**3/12) + 2*w*(.2**3/12 + .2*.9**2) + w*.6**3/12
        assert section[name]["neutral_axis_m"] == pytest.approx(1)
        for key in ("inertia_m4", "sm_deck_m3", "sm_keel_m3"):
            assert section[name][key] == pytest.approx(inertia, rel=1e-12)
    for ratio in section["modulus_ratios"].values():
        assert ratio == pytest.approx(.9044557142, abs=1e-10)
    assert section["na_area_m2"] == pytest.approx(.006)
    assert section["na_required_m2"] == pytest.approx(.006)
    assert section["status"] == "ACCEPT"
    panel = result["checks"]["buckling"]
    # The column mode is the DNV-RP-C201 (2010) Sec. 7.7.1 stiffener check
    # with the Sec. 7.3 effective width (#5173); it governs at 0.127
    # after the #5722 kappa correction (was 0.129).
    assert panel["governing_mode"] == "column"
    assert panel["remaining_thickness_mm"] == pytest.approx(11)
    assert panel["web_thickness_mm"] == pytest.approx(10)
    assert panel["section_area_mm2"] == pytest.approx(1000*11 + 200*10)
    elastic = 4 * math.pi**2 * 200000 / (12 * (1 - .3**2)) * (.011)**2
    assert panel["plate_utilization"] == pytest.approx(10 / elastic)
    assert panel["utilization"] == pytest.approx(0.127083, rel=1e-5)
    assert panel["capacity_retained_fraction"] == pytest.approx(0.712126, rel=1e-5)
    pits = result["checks"]["pitting"]["fields"]["bottom"]
    assert pits["pit_count"] == pits["pitted_cells"] == 1
    assert pits["intensity_percent"] == pytest.approx(10.)
    assert pits["intensity_class"] == "SCATTERED"
    assert pits["minimum_mm"] == pytest.approx(9.5)


def test_defaults_are_opt_in_and_visible(survey):
    del survey["limits"]["reserve_mm"]
    del survey["global"]["modulus_fraction"], survey["global"]["na_corrosion_fraction"]
    del survey["pitting"]["pit_threshold_fraction"], survey["pitting"]["scattered_limit_fraction"]
    result = assess(survey)
    assert result["limits"]["reserve_mm"] == .5
    assert result["checks"]["global"]["modulus_fraction"] == .9
    assert result["checks"]["global"]["na_corrosion_fraction"] == .5
    assert result["checks"]["pitting"]["pit_threshold_fraction"] == .9
    assert result["checks"]["pitting"]["scattered_limit_fraction"] == .2
    assert result["status"] == "MONITOR"


@pytest.mark.parametrize("reading,expected", [(9., "ACCEPT"), (8.99, "MONITOR"), (7.99, "RENEW")])
def test_percentage_default_separate_from_reserve(reading, expected):
    item = dict(id="p", as_built_mm=12, measured_mm=reading, renewal_mm=8, uncertainty_mm=0)
    result = assess({"rule_family": "percentage", "elements": [item],
                     "limits": {"use_defaults": True, "source": "Synthetic percentage basis"}})
    assert result["elements"][0]["monitor_boundary_mm"] == 9
    assert result["elements"][0]["status"] == expected
    assert result["checks"]["global"]["status"] == "NOT_EVALUATED"


def test_accept_and_asymmetric_section_renewal(survey):
    survey["elements"][0]["corrosion_mm"] = 2
    assert assess(survey)["verdict"] == "ACCEPT"
    # A thinner bottom shifts the neutral axis up, penalising the keel only.
    survey["elements"][1]["measured_mm"] = 10.6
    result = assess(survey)
    assert all(row["status"] == "ACCEPT" for row in result["elements"])
    section = result["checks"]["global"]
    assert section["measured"]["neutral_axis_m"] == pytest.approx(.032/.0316)
    assert section["modulus_ratios"]["sm_keel_m3"] < .9 < section["modulus_ratios"]["sm_deck_m3"]
    assert section["failed_checks"] == ["bottom_modulus"]
    assert result["verdict"] == "RENEW"


def test_measured_web_can_govern_and_override_missing_pitting(survey):
    # Very slender flat bar trips, even though the plate itself passes.
    survey["elements"][2].update(measured_mm=2., corrosion_mm=11.)
    survey["buckling"]["sigma_x_mpa"] = 60
    del survey["pitting"]
    result = assess(survey)
    check = result["checks"]["buckling"]
    # Sec. 7.7.1: the stiffener-side strength fr = fT (lambda_T > 0.6)
    # carries the tripping into the governing column mode.
    assert check["governing_mode"] == "column"
    assert check["torsional_utilization"] > 1
    assert check["utilization"] > 1
    assert check["plate_utilization"] < 1
    assert check["status"] == result["verdict"] == "RENEW"
    assert result["checks"]["pitting"]["status"] == "NOT_EVALUATED"


def test_tee_flange_uses_its_own_measurement(survey):
    web = survey["buckling"]["stiffener"]
    web.update(section_type="tee", flange_element_id="flange", flange_width_mm=100)
    survey["elements"].append(dict(survey["elements"][1], id="flange"))
    check = assess(survey)["checks"]["buckling"]
    assert check["flange_thickness_mm"] == 11
    assert check["section_area_mm2"] == pytest.approx(14100)
    web["flange_element_id"] = web["web_element_id"]
    with pytest.raises(ValueError, match="distinct"):
        assess(survey)


def test_pitting_boundaries_and_coverage(survey):
    pits = survey["pitting"]
    grids = pits["grids_mm"]
    grids["bottom"] = [[11, 11, 9.9, 11, 11]]  # threshold equality is background
    assert assess(survey)["checks"]["pitting"]["fields"]["bottom"]["intensity_class"] == "NONE"
    grids["bottom"][0][2] = 9.5
    result = assess(survey)
    field = result["checks"]["pitting"]["fields"]["bottom"]
    assert field["intensity_percent"] == 20
    assert field["intensity_class"] == "AT_OR_ABOVE_LIMIT"
    assert result["status"] == "NOT_EVALUATED"
    pits["scattered_limit_fraction"] = .21
    assert assess(survey)["status"] == "MONITOR"
    del grids["middle"]
    assert assess(survey)["status"] == "NOT_EVALUATED"
    grids["bottom"][0][2] = 0
    assert assess(survey)["verdict"] == "RENEW"


def test_grid_minimum_cannot_be_masked_by_pit_detector(survey):
    survey["pitting"]["pit_threshold_fraction"] = .5
    survey["pitting"]["grids_mm"]["deck"] = [[11, 10.65]]
    result = assess(survey)
    assert result["verdict"] == "RENEW"  # 10.65 - .1 < 10.6
    assert result["governing"] == ["grid:deck"]


@pytest.mark.parametrize("grid", [[], [[]], [[2], [1, 2]], [[None]], [[True]], [[-1]], [[math.nan]]])
def test_bad_grid_never_produces_a_verdict(survey, grid):
    survey["pitting"]["grids_mm"]["bottom"] = grid
    with pytest.raises(ValueError):
        assess(survey)


@pytest.mark.parametrize("key", ["scattered_limit_fraction", "pit_threshold_fraction"])
@pytest.mark.parametrize("bad", [0, 1.01, True, math.inf])
def test_invalid_limits(survey, key, bad):
    survey["pitting"][key] = bad
    with pytest.raises(ValueError, match=key):
        assess(survey)


def test_pit_threshold_equality_survives_unit_conversion(survey):
    # 8.1/25.4 is a float step below .9*(9/25.4), but this cell is at the threshold.
    survey["elements"][1]["measured_mm"] = 9
    survey["pitting"]["grids_mm"]["bottom"] = [[9, 8.1, 8.0999, 9]]
    field = assess(survey)["checks"]["pitting"]["fields"]["bottom"]
    assert field["pitted_cells"] == 1


def test_multiple_plate_and_panel_cases(survey):
    panel = survey["buckling"]
    plate = dict(panel, element_id="bottom", sigma_x_mpa=100)
    del plate["stiffener"]
    survey["buckling"] = [panel, plate]
    result = assess(survey)
    cases = result["checks"]["buckling"]["cases"]
    assert [(c["element_id"], c["status"]) for c in cases] == [
        ("deck", "ACCEPT"), ("bottom", "RENEW")]
    assert result["verdict"] == "RENEW"
    plate["tau_mpa"] = 1
    assert assess(survey)["verdict"] == "NOT_EVALUATED"


@pytest.mark.parametrize("field,value", [("age_years", 10), ("special_survey", False)])
def test_survey_applicability_blocks_clearance(survey, field, value):
    survey["elements"][0]["corrosion_mm"] = 2
    survey["global"][field] = value
    result = assess(survey)
    assert result["verdict"] == "NOT_EVALUATED"
    assert result["decision"]["verdict"] == "ESCALATE"
    assert "survey" in result["governing"]
    survey["elements"][1]["measured_mm"] = 4
    assert assess(survey)["verdict"] == "RENEW"


def test_explicit_basis_still_required(survey):
    survey["limits"]["use_defaults"] = "false"
    with pytest.raises(ValueError, match="use_defaults"):
        assess(survey)
    del survey["limits"]["use_defaults"], survey["pitting"]["source"]
    with pytest.raises(ValueError, match="source"):
        assess(survey)


@pytest.mark.parametrize("reading,status", [(10.7, "MONITOR"), (11.2, "ACCEPT")])
def test_decimal_renewal_and_reserve_ties(survey, reading, status):
    # 12 - 1.2 - 0.1 = 10.7 exactly in the TM report's decimal units.
    survey["elements"][0].update(as_built_mm=12, corrosion_mm=1.2, voluntary_mm=.1,
                                 measured_mm=reading, uncertainty_mm=0)
    survey["global"]["members"][0]["gross_offered_mm"] = 11.9
    survey["pitting"]["grids_mm"]["deck"] = [[reading]]
    result = assess(survey)
    assert result["elements"][0]["status"] == status
    assert result["checks"]["pitting"]["fields"]["deck"]["status"] == status
