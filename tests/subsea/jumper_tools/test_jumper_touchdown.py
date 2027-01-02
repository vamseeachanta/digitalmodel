"""Synthetic jumper checks against a recalculated spreadsheet in SI units."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.subsea.jumper_tools import (
    SectionInputs,
    calculate_catenary_config,
    calculate_section_properties,
    mesh_catenary,
)


@pytest.mark.parametrize(
    "diameter,a,rise,length,area,angle,mid_z,span",
    [
        (
            2,
            3,
            2,
            4,
            2.35619449019235,
            0.927295218001612,
            0.605551275463989,
            3.29583686600433,
        ),
        (
            3,
            5,
            8,
            12,
            3.92699081698724,
            1.17600520709514,
            2.81024967590665,
            8.0471895621705,
        ),
        (
            4,
            1.5,
            0.2,
            0.8,
            5.49778714378214,
            0.489957326253728,
            0.0524174696260025,
            0.766238435648986,
        ),
    ],
    ids=["four", "twelve", "decimal"],
)
def test_touchdown_spreadsheet(diameter, a, rise, length, area, angle, mid_z, span):
    """LibreOffice Calc results, with A:D = diameter, H/w, rise and length.

    Copy these formulas down from row 1. Wall thickness is 0.5 m.
    E = PI()*(A1^2-(A1-1)^2)/4
    F = SQRT((B1+C1)^2-B1^2)
    G = D1-F1
    H = ACOS(B1/(B1+C1))
    I = SQRT(B1^2+(F1/2)^2)-B1
    J = B1*ACOSH(1+C1/B1)

    The bore is D-1. The right triangles (3,4,5), (5,12,13) and
    (1.5,0.8,1.7) give equal lengths in columns F and D, so G is zero.
    """
    section = calculate_section_properties(
        SectionInputs(diameter, 0.5, 0, 8, 0, 4, 3, 100, 10)
    )
    config = calculate_catenary_config(a, 1, rise, length)
    assert config.grounded_length_m == 0
    assert config.suspended_length_m == length
    assert section.pipe_area_m2 == pytest.approx(area, rel=1e-12)
    assert config.hangoff_angle_from_horizontal_rad == pytest.approx(angle, rel=1e-12)
    start, middle, end = mesh_catenary(config, 2).nodes_m
    assert start == (0, 0, 0)
    assert middle[2] == pytest.approx(mid_z, rel=1e-12)
    assert end == pytest.approx((span, 0, rise), rel=1e-12)


def test_length_tolerance_keeps_real_shortfalls_and_slack():
    """A 4 m arc spans the available length to relative tolerance 1e-9."""
    for delta in (-4e-9, -3e-9, 3e-9, 4e-9):
        assert calculate_catenary_config(3, 1, 2, 4 + delta).grounded_length_m == 0
    with pytest.raises(ValueError, match="shorter"):
        calculate_catenary_config(3, 1, 2, 4 - 5e-9)
    assert calculate_catenary_config(
        3, 1, 2, 4 + 5e-9
    ).grounded_length_m == pytest.approx(5e-9)


def test_integer_forces_do_not_overflow():
    """H + w*h = 3 billion N exceeds int32, though the inputs fit."""
    config = calculate_catenary_config(*map(np.int32, [10**9, 10**9, 2, 4]))
    assert config.top_tension_n == 3 * 10**9


@pytest.mark.parametrize("index", range(4))
def test_catenary_rejects_nonreal_or_missing_inputs(index):
    for value in (
        np.bool_(True),
        True,
        np.ma.masked,
        np.nan,
        np.inf,
        None,
        "bad",
        "1",
        1j,
        datetime(2020, 1, 1),
        timedelta(days=1),
        np.timedelta64(1, "D"),
        np.datetime64("2020-01-01"),
    ):
        args = [1, 1, 0, 5]
        args[index] = value
        with pytest.raises(ValueError):
            calculate_catenary_config(*args)
