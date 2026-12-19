# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks for the peak opening load screen."""

import math

import pytest

from digitalmodel.structural.parachute import deployment_checks as checks


def test_member_extreme_fibre_includes_both_bending_and_shear_components():
    # Compression and opposite bending signs must not cancel.
    result = checks.tube_end(
        (-20, 3, -4, -12, -6, 8), {"A": 2, "I": 1, "OD": 2}, 100, 25
    )
    # |N|/A + M/S = 10 + 10.  2V/A + |T|r/J = 5 + 6.
    vm = math.sqrt(20**2 + 3 * 11**2)
    intensity = math.sqrt(20**2 + 4 * 11**2)
    assert result["von_mises_yield"]["demand_psi"] == pytest.approx(vm)
    assert result["von_mises_yield"]["unity"] == pytest.approx(vm / 100)
    assert result["von_mises_asd"]["unity"] == pytest.approx(vm / 60)
    assert result["asme_intensity"]["unity"] == pytest.approx(intensity / 25)
    assert result["von_mises_yield"]["passes"]
    assert not result["asme_intensity"]["passes"]


def test_six_bolt_mount_includes_torsion_overturning_and_plate_bearing():
    # Bolts at x = -1,0,1 and y = +/-1. Sxx = 4, Syy = 6, J = 10.
    spec = checks.Hardware(bolt_pitch_in=1, bolt_row_spacing_in=2)
    result = checks.bolt_group((60, 0, 120, -30, -40, 100), spec)
    # Corner (+1,-1) has the largest combined demand.
    normal = 20 + 5 + 10
    shear = math.hypot(10 + 10, 10)
    expected = math.sqrt(normal**2 + 3 * shear**2) / spec.bolt_area_in2
    assert result["bolt_combined"]["demand_psi"] == pytest.approx(expected)
    assert result["bolt_combined"]["unity"] == pytest.approx(
        expected / spec.bolt_allowable_psi
    )
    bearing = shear / (spec.bolt_diameter_in * spec.plate_thickness_in)
    assert result["plate_bearing"]["demand_psi"] == pytest.approx(bearing)


def test_pin_load_compared_with_shear_bending_and_bearing_limits():
    spec = checks.Hardware(pin_diameter_in=0.5, pin_span_in=1)
    result = checks.clevis(1000, spec)
    assert result["pin_shear"]["demand_psi"] == pytest.approx(500 / (math.pi * 0.25**2))
    assert result["pin_bending"]["demand_psi"] == pytest.approx(
        250 * 32 / (math.pi * 0.5**3)
    )
    assert result["pin_bearing"]["demand_psi"] == pytest.approx(1000 / (0.5 * 0.25))


def test_ring_weld_resists_bending_and_torsion_even_without_direct_load():
    spec = checks.Hardware(weld_throat_in=0.1)
    # Unit radius, throat area 0.2 pi, I = 0.1 pi, J = 0.2 pi.
    stress = checks.ring_weld((0, 0, 0, -20, 6, -8), 2, spec)
    assert stress["demand_psi"] == pytest.approx(math.sqrt(2) * 100 / math.pi)


@pytest.mark.parametrize(
    "invalid",
    [
        {"bolt_pitch_in": 0},
        {"bolt_area_in2": 1},
        {"weld_throat_in": math.nan},
        {"pin_shear_allowable_psi": math.inf},
        {"pin_span_in": -1},
    ],
)
def test_reject_invalid_hardware(invalid):
    with pytest.raises(ValueError):
        checks.Hardware(**invalid)
