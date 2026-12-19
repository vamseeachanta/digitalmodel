# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Towline class factors against the published rule text (issue #5121).

Expected values are worked by hand from the cited clauses, not from the module.
"""

import math

import pytest

from digitalmodel.tug.towline import TOWLINE_RULES, towline_load


# DNV Rules for Classification of Ships, January 2010, Pt.5 Ch.7 Sec.2 D104,
# Table D1 (rules.dnv.com/docs/pdf/dnvpm/rulesship/2010-01/ts507.pdf):
# 3.0 BP below 40 t; (3.64 - 0.8 BP/50) BP from 40 to 90 t; 2.2 BP above 90 t.
@pytest.mark.parametrize(
    "bollard_pull_t, factor, required_mbl_t",
    [
        (30.0, 3.0, 90.0),
        (40.0, 3.0, 120.0),  # 3.64 - 0.64
        (60.0, 2.68, 160.8),  # 3.64 - 0.96
        (90.0, 2.2, 198.0),  # 3.64 - 1.44
        (120.0, 2.2, 264.0),
    ],
)
def test_dnv_2010_table_d1(bollard_pull_t, factor, required_mbl_t):
    result = towline_load(bollard_pull_t, "DNV-2010")
    assert result.safety_factor == pytest.approx(factor)
    assert result.required_mbl_t == pytest.approx(required_mbl_t)


# DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3], July 2020, amended October 2020:
# K = 2.5 for Tb <= 200 kN; 2.625 - Tb/1600 to 1000 kN; 2.0 from 1000 kN.
# Tb = BP * 9.80665: 30 t is 294.1995 kN, 40 t is 392.266 kN, 60 t is
# 588.399 kN, 90 t is 882.5985 kN. 15 t (147.1 kN) and 120 t (1176.8 kN) lie
# outside the sloping part.
@pytest.mark.parametrize(
    "bollard_pull_t, factor, required_mbl_t",
    [
        (15.0, 2.5, 37.5),
        (30.0, 2.441125, 73.2338),
        (40.0, 2.379834, 95.1934),
        (60.0, 2.257251, 135.4350),
        (90.0, 2.073376, 186.6038),
        (120.0, 2.0, 240.0),
    ],
)
def test_dnv_2020_utility_factor(bollard_pull_t, factor, required_mbl_t):
    result = towline_load(bollard_pull_t, "DNV")
    assert result.safety_factor == pytest.approx(factor, abs=1e-6)
    assert result.required_mbl_t == pytest.approx(required_mbl_t, abs=1e-3)


@pytest.mark.parametrize("society", ["DNV", "DNV-2010"])
def test_issue_example_is_no_longer_adequate(society):
    """30 t pull with a 60 t line passed under the flat factor of 2.0."""
    assert towline_load(30.0, society, selected_mbl_t=60.0).adequate is False


# ABS Rules for Steel Vessels Under 90 m, 2014, 5-11-1/9.3: RL = 2BP. The
# reduction above 51 tf is subject to ABS consideration, so it is not taken.
@pytest.mark.parametrize("bollard_pull_t", [30.0, 51.0, 153.0])
def test_abs_reference_load_without_reduction(bollard_pull_t):
    assert towline_load(bollard_pull_t, "ABS").required_mbl_t == 2 * bollard_pull_t


def test_factor_is_read_at_bollard_pull_not_amplified_load():
    """30 t at a dynamic factor of 4 keeps K(30 t), not the lower K(120 t)."""
    result = towline_load(30.0, "DNV", dynamic_factor=4.0)
    assert result.required_mbl_t == pytest.approx(4 * 73.2338, abs=4e-3)


def test_lloyds_register_is_refused_without_a_clause():
    with pytest.raises(ValueError, match="no cited towline rule"):
        towline_load(60.0, "LR")


def test_every_rule_names_edition_and_clause():
    for key, (_, rule) in TOWLINE_RULES.items():
        assert towline_load(60.0, key).rule == rule
        assert any(year in rule for year in ("2010", "2014", "2020"))
        assert any(mark in rule for mark in ("[3.6.3]", "D104", "5-11-1/9.3"))


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0])
def test_invalid_inputs_raise(bad):
    with pytest.raises(ValueError, match="bollard_pull_t"):
        towline_load(bad)
    with pytest.raises(ValueError, match="dynamic_factor"):
        towline_load(60.0, dynamic_factor=bad)
    with pytest.raises(ValueError, match="selected_mbl_t"):
        towline_load(60.0, selected_mbl_t=bad)
