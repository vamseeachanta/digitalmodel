"""Independent checks for the assumed local Hu screens of Hossain (2019) Site 1."""

import json
import math
from copy import deepcopy
from pathlib import Path

import pytest

from digitalmodel.geotechnical.spudcan_cases import (
    evaluate_case,
    expand_cases,
    load_spudcan_cases,
)


@pytest.fixture(scope="module")
def site1():
    catalogue = Path(__file__).resolve().parents[2] / "data/spudcan_penetration"
    return next(row for row in load_spudcan_cases(catalogue)
                if row["id"] == "hossain-2019-site-1")


@pytest.fixture
def spec(site1):
    case, = expand_cases([site1], water_depths_m=[60], preload_factors=[1])
    return case


def test_site1_reactions_and_field_discrepancy(spec):
    # Hossain et al. (2019) Tables 1-2, §4.1(a). Hu (2015) Eqs 4-12
    # solved separately in IR (0.15259809005 and 0.09441919915).
    # Eqs 13-14 by hand: A[(10.5+11H/D)su + 0.9H gamma'c] with
    # su = 10.30, 10.30-0.23*3.4, 14.49 and 14.49+1.19*16.4 kPa.
    result = evaluate_case(spec)
    json.dumps(result, allow_nan=False)
    points = result["curve"]
    assert [p["depth_m"] for p in points] == pytest.approx(
        [0, 0.324, 2.7, 6.1, 6.652, 10.7, 27.1])
    assert [p["load_kn"] for p in points] == pytest.approx(
        [0, 15753.146441, 16614.618245, 15452.655109, 28481.084309,
         27392.831264, 60257.863973], rel=3e-8)
    upper, lower = result["events"]
    assert upper["peak_depth_m"] == 2.7
    assert upper["drop_kn"] == pytest.approx(1161.963136)
    assert lower["peak_depth_m"] == pytest.approx(6.652)
    assert lower["drop_kn"] == pytest.approx(1088.253045, abs=0.001)
    assert lower["peak_recovery_depth_m"] == pytest.approx(11.24304982)
    assert result["punch_through_flag"] is True
    assert "assumed" in result["method"]
    assert "review" in result["status"]
    # z = 10.7 + (35500 - 27392.831264)/(114.7*(10.5+11*4.6/12.1)*1.19)
    assert result["preload_equilibrium_depth_m"] == pytest.approx(14.74556321)
    comparison = result["published_comparison"]
    assert comparison["observed_final_penetration_m"] == [15, 21]
    assert comparison["difference_from_range_m"] == pytest.approx(-0.25443679)
    assert comparison["observed_punch_through"] is None
    assert "agreement" not in comparison


def test_preload_sweep_and_no_extrapolation(site1):
    cases = expand_cases([site1], water_depths_m=[30, 120],
                         preload_factors=[0.4, 0.6, 1, 2])
    for index, case in enumerate(cases):
        result = evaluate_case(case)
        reached = [event["preload_reaches_peak"] for event in result["events"]]
        assert reached == [[False, False], [True, False], [True, True], [True, True]][index % 4]
        assert ("published_comparison" in result) == (index % 4 == 2)
        assert "review" in result["status"]
        if index % 4 == 0:
            assert result["punch_through_flag"] is None
            assert result["preload_equilibrium_depth_m"] == pytest.approx(14200 * 0.324 / 15753.146441)
        if index % 4 == 3:
            assert result["preload_equilibrium_depth_m"] is None
            assert "not established" in result["status"]


def test_equality_at_loss_is_not_static_support(spec):
    peak = evaluate_case(spec)["events"][0]["peak_load_kn"]
    for load, reaches in [(peak, True), (math.nextafter(peak, 0), False)]:
        spec["load_case"].update(preload_kn=load, preload_factor=load / 35500)
        result = evaluate_case(spec)
        assert result["events"][0]["preload_reaches_peak"] is reaches
        assert (result["preload_equilibrium_depth_m"] > 6.1) is reaches


def test_published_site3_peak_and_earlier_barrier(spec):
    # Synthetic stack. Replace the upper pair with Site 3 (Tables 1-2)
    # to check the same local solve against §4.1(c), p. 16, 46.6 MN.
    sand, clay = spec["soil"]["layers"][:2]
    sand.update(bottom_m=4.9, relative_density=0.637, submerged_weight_kn_m3=9.4)
    clay.update(top_m=4.9, su_top_kpa=22.13, su_gradient_kpa_m=0.93,
                submerged_weight_kn_m3=7.3)
    spec["load_case"].update(preload_kn=35600, preload_factor=35600 / 35500)
    result = evaluate_case(spec)
    assert result["curve"][1]["load_kn"] == pytest.approx(46600, rel=0.01)
    # A synthetic weakening upper clay separates the two local maxima.
    # Although 35.6 MN exceeds 28.48 MN, it cannot get past the first peak.
    clay["su_gradient_kpa_m"] = -12
    upper, lower = evaluate_case(spec)["events"]
    assert upper["peak_load_kn"] > 35600 > lower["peak_load_kn"]
    assert lower["preload_reaches_peak"] is False


def test_missing_recovery_and_corrupt_field_record(spec):
    spec["soil"]["layers"][-1]["bottom_m"] = 11
    result = evaluate_case(spec)
    assert result["events"][-1]["peak_recovery_depth_m"] is None
    assert result["published_comparison"]["difference_from_range_m"] is None
    assert "not established" in result["status"]
    published = spec["sources"]["published"]
    for key, bad in [("observed_final_penetration_m", [21, 15]),
                     ("observed_punch_through", "false"), ("preload_kn", True)]:
        spec["sources"]["published"] = {**published, key: bad}
        with pytest.raises(ValueError):
            evaluate_case(spec)


def test_preload_overflow_is_refused_at_generation(site1):
    with pytest.raises(ValueError, match="preload_kn"):
        expand_cases([site1], water_depths_m=[60], preload_factors=[1e308])


@pytest.mark.parametrize("bad", [None, True, "1", math.nan, math.inf, 10**400])
def test_numeric_inputs_are_checked_after_deserialisation(spec, bad):
    for section in [*spec["soil"]["layers"], spec["geometry"], spec["load_case"],
                    spec["environment"], spec["method"]["assumptions"]]:
        for key, value in list(section.items()):
            if isinstance(value, (int, float)):
                section[key] = bad
                with pytest.raises(ValueError):
                    evaluate_case(spec)
                section[key] = value


@pytest.mark.parametrize("index,changes", [
    (0, {"top_m": 1e-12}), (1, {"top_m": 2.8}), (2, {"bottom_m": 6.1}),
    (1, {"su_gradient_kpa_m": -4}), (3, {"su_top_kpa": 0}),
    (0, {"relative_density": 1.1}), (2, {"friction_angle_deg": 90}),
    (2, {"dilation_angle_deg": -1}), (1, {"submerged_weight_kn_m3": 0}),
    (2, {"type": "clay"}), (3, {"su_gradient_kpa_m": 1e308}),
])
def test_invalid_layer(spec, index, changes):
    spec["soil"]["layers"][index].update(changes)
    with pytest.raises(ValueError):
        evaluate_case(spec)


def test_no_partial_screen_of_an_unsupported_profile(spec):
    for change in [
        lambda s: s["soil"]["layers"].pop(),
        lambda s: s["soil"].update(su_datum="interface"),
        lambda s: s["geometry"].update(diameter_m=20, area_m2=math.pi * 100),
        lambda s: s["geometry"].update(area_m2=10),
        lambda s: s["load_case"].update(preload_kn=-1),
        lambda s: s["load_case"].update(preload_factor=0),
    ]:
        case = deepcopy(spec)
        change(case)
        with pytest.raises(ValueError):
            evaluate_case(case)
