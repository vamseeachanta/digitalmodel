"""Stiff-over-soft spudcan screen against a published LDFE case (#7713).

The published case is Lee et al. (2015), Table 2, Group I, conventional
spudcan A: D = 20 m, t = 7 m, su_t = 50 kPa, su_b = 10 kPa (uniform),
effective unit weight 5.88 kN/m3, LDFE peak Qvp = 67.46 MN. Expected screen
values are hand arithmetic from the weak-layer punching form used by the
module (q_net = N su_b + 3 su_t (t - z) / D), written here independently.
"""

import math

import pytest

from digitalmodel.geotechnical.spudcan_clay_crust_cases import (
    PUBLISHED_CASES,
    SOURCES_PATH,
    compare_published_case,
)

AREA = math.pi / 4 * 20.0 * 20.0


def test_group_i_case_is_transcribed_from_table_2():
    case = PUBLISHED_CASES["lee_2015_group_i_spudcan_a"]
    assert case["diameter_m"] == 20.0
    assert case["crust_thickness_m"] == 7.0
    assert case["su_crust_kpa"] == 50.0
    assert case["su_soft_kpa"] == 10.0
    assert case["unit_weight_kn_m3"] == 5.88
    assert case["published_peak_mn"] == 67.46
    assert case["citation_id"] in SOURCES_PATH.read_text(encoding="utf-8")


def test_screen_peak_against_published_ldfe_peak():
    result = compare_published_case("lee_2015_group_i_spudcan_a")
    # Peak at mudline: the 3*50/20 = 7.5 kPa/m punching loss exceeds the
    # 5.88 kPa/m overburden gain, so q is largest at z = 0.
    expected_634 = (6.34 * 10 + 3 * 50 * 7 / 20) * AREA / 1000.0  # 36.41 MN
    expected_605 = (6.05 * 10 + 3 * 50 * 7 / 20) * AREA / 1000.0  # 35.50 MN
    assert result["screen_peak_mn"]["punching_6.34"] == pytest.approx(expected_634, rel=1e-9)
    assert result["screen_peak_mn"]["punching_6.05"] == pytest.approx(expected_605, rel=1e-9)
    assert result["governing_method"] == "punching_6.05"
    assert result["published_peak_mn"] == 67.46
    assert result["screen_to_published_ratio"] == pytest.approx(expected_605 / 67.46, rel=1e-9)
    assert result["comparison_class"] == "screen vs published LDFE (not a validation)"
    assert result["differences"]  # rate effect, softening, spudcan shape are named


def test_gradient_case_is_reported_not_established():
    result = compare_published_case("lee_2015_group_ii_spudcan_a")
    assert result["status"] == "not established"
    assert "strength gradient" in result["reason"]
    assert result["published_peak_mn"] == 173.52


def test_unknown_case_is_rejected():
    with pytest.raises(KeyError):
        compare_published_case("no_such_case")
