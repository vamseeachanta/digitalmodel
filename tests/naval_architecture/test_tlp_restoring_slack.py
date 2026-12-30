# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""TLP offset restoring force and tendon slack screen (#1748).

All lengths, offsets and tensions are synthetic; hand arithmetic is beside
each assertion. The 3-4-5 triangle gives exact tendon direction cosines.
"""

import math

import pytest

from digitalmodel.naval_architecture.platforms.tlp import (
    tendon_slack_check,
    tlp_offset_restoring,
    tlp_setdown,
)


def test_three_four_five_components():
    """L = 5 m, x = 3 m, T = 10 N: sin = 0.6, cos = 0.8; Fh = -6 N, Fv = 8 N."""
    result = tlp_offset_restoring(5.0, 3.0, 10.0)
    assert result.vertical_span_m == pytest.approx(4.0)
    assert result.setdown_m == pytest.approx(1.0)
    assert result.horizontal_restoring_force_N == pytest.approx(-6.0)
    assert result.vertical_tendon_force_N == pytest.approx(8.0)
    # asin(0.6) = 36.8699 deg
    assert result.tendon_angle_deg == pytest.approx(36.86989765)


def test_full_scale_values():
    """L = 1000 m, x = 60 m, T = 40 MN.

    Fh = -40e6 x 60 / 1000 = -2.4 MN.
    h = sqrt(1000^2 - 60^2) = sqrt(996400) = 998.198377 m; Fv = 39.927935 MN.
    Fh^2 + Fv^2 = T^2 because the components resolve one tension.
    """
    result = tlp_offset_restoring(1000.0, 60.0, 40.0e6)
    assert result.horizontal_restoring_force_N == pytest.approx(-2.4e6)
    assert result.vertical_span_m == pytest.approx(998.198377, rel=1e-9)
    assert result.vertical_tendon_force_N == pytest.approx(39.927935e6, rel=1e-7)
    assert math.hypot(
        result.horizontal_restoring_force_N, result.vertical_tendon_force_N
    ) == pytest.approx(40.0e6)


def test_restoring_opposes_offset_and_zero_at_origin():
    assert tlp_offset_restoring(5.0, -3.0, 10.0).horizontal_restoring_force_N == pytest.approx(6.0)
    at_rest = tlp_offset_restoring(5.0, 0.0, 10.0)
    assert at_rest.horizontal_restoring_force_N == 0.0
    assert at_rest.vertical_tendon_force_N == 10.0
    assert at_rest.tendon_angle_deg == 0.0


def test_geometry_matches_setdown():
    restoring = tlp_offset_restoring(13.0, 5.0, 1.0)
    setdown = tlp_setdown(13.0, 5.0)
    assert restoring.vertical_span_m == setdown.vertical_span_m
    assert restoring.setdown_m == setdown.setdown_m


@pytest.mark.parametrize("tension", [0.0, -1.0])
def test_nonpositive_tension_refused(tension):
    with pytest.raises(ValueError, match="positive"):
        tlp_offset_restoring(5.0, 3.0, tension)


@pytest.mark.parametrize("args, error", [
    ((5.0, 5.0, 10.0), ValueError),
    ((5.0, 3.0, float("nan")), ValueError),
    ((5.0, 3.0, True), TypeError),
    ((5.0, "3", 10.0), TypeError),
])
def test_invalid_inputs(args, error):
    with pytest.raises(error):
        tlp_offset_restoring(*args)


def test_taut_record():
    result = tendon_slack_check([12.0e6, 8.5e6, 3.25e6, 9.0e6])
    assert result.status == "TAUT"
    assert result.minimum_tension_N == 3.25e6
    assert result.minimum_index == 2
    assert result.slack_sample_count == 0
    assert result.sample_count == 4
    assert result.criterion == "minimum tension > 0 N"


def test_slack_record_counts_zero_and_negative():
    """Three of five samples are at or below 0 N; the first minimum is reported."""
    result = tendon_slack_check(iter([5.0, 0.0, -2.0, 4.0, -2.0]))
    assert result.status == "SLACK"
    assert result.minimum_tension_N == -2.0
    assert result.minimum_index == 2
    assert result.slack_sample_count == 3
    assert result.sample_count == 5


@pytest.mark.parametrize("samples, error", [
    ([], ValueError),
    ([1.0, float("inf")], ValueError),
    ([1.0, None], TypeError),
    ([False], TypeError),
])
def test_invalid_records(samples, error):
    with pytest.raises(error):
        tendon_slack_check(samples)


def test_tendon_mapping_keys_are_not_samples():
    record = {1: 1000000, 2: 0, 3: -20000}
    with pytest.raises(TypeError):
        tendon_slack_check(record)
    assert tendon_slack_check(record.values()).slack_sample_count == 2
