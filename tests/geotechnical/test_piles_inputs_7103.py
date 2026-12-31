"""Sand and mixed-profile pile capacity: hand values and refused tip inputs (#7103).

Synthetic inputs. Sand parameters from API RP 2GEO (2011) Sec. 8.1.4, Table 1,
as ``piles.SAND_TABLE_1`` states: medium dense sand beta 0.37, f_lim 81 kPa;
dense sand beta 0.46, f_lim 96 kPa, Nq 40, q_lim 10,000 kPa.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.piles import axial_capacity, tip_resistance

MIXED = [
    {"type": "clay", "thickness_m": 10.0, "su_kpa": 30.0, "sigma_v_kpa": 40.0},
    {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 120.0, "relative_density": "medium dense"},
    {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 280.0, "relative_density": "dense"},
]


def test_mixed_profile_hand_value():
    """Clay psi 0.75: alpha 0.5 x 0.75^-0.5 = 0.577350, f 17.321 kPa, shaft 544.140 kN.

    Medium dense sand: f = 0.37 x 120 = 44.4 kPa, shaft 1,394.867 kN.
    Dense sand: 0.46 x 280 = 128.8 > 96, f = 96 kPa, shaft 3,015.929 kN.
    Tip: 40 x 280 = 11,200 > 10,000, q = 10,000 kPa, plugged 7,853.982 kN.
    Wall 0.025 m, r = 0.95: unplugged 7,853.982 x 0.0975 + 4,954.936 x 0.95
    = 5,472.952 kN < plugged, so Q = 4,954.936 + 5,472.952 = 10,427.888 kN.
    """
    clay = math.pi * 10.0 * 0.5 * 0.75 ** -0.5 * 30.0
    shaft = clay + math.pi * 10.0 * 44.4 + math.pi * 10.0 * 96.0
    plugged = 10000.0 * math.pi / 4.0
    unplugged = plugged * (1.0 - 0.95**2) + shaft * 0.95
    r = axial_capacity(1.0, 30.0, MIXED, wall_thickness_m=0.025)
    assert r.skin_friction_kn == pytest.approx(shaft, rel=1e-12)
    assert r.end_bearing_kn == pytest.approx(unplugged, rel=1e-12)
    assert r.tip_condition == "unplugged"
    assert round(r.total_capacity_kn, 3) == 10427.888


@pytest.mark.parametrize("diameter", [-1.0, 0.0, math.nan, math.inf])
@pytest.mark.parametrize("tip", [{"tip_condition": "closed"}, {"wall_thickness_m": 0.02}])
def test_tip_resistance_refuses_unusable_diameter(diameter, tip):
    """D = -1 m gave +78.540 kN (the square hides the sign); NaN gave NaN.

    With a wall, D = -1 m was refused only by the half-diameter wall check,
    which did not name the diameter; NaN returned NaN as "plugged".
    """
    with pytest.raises(ValueError, match="pile_diameter_m"):
        tip_resistance(100.0, diameter, 50.0, **tip)


@pytest.mark.parametrize("bearing", [-100.0, math.nan, math.inf])
def test_tip_resistance_refuses_unusable_bearing(bearing):
    """q = -100 kPa gave a tip of -78.540 kN on a 1 m pile."""
    with pytest.raises(ValueError, match="unit_bearing_kpa"):
        tip_resistance(bearing, 1.0, 50.0, wall_thickness_m=0.02)


@pytest.mark.parametrize("shaft", [-50.0, math.nan, math.inf])
def test_tip_resistance_refuses_unusable_shaft_friction(shaft):
    """A NaN shaft made the unplugged check false and silently took plugged."""
    with pytest.raises(ValueError, match="shaft_friction_kn"):
        tip_resistance(100.0, 1.0, shaft, tip_condition="open_lower_bound")


def test_tip_resistance_zero_bearing_and_shaft_allowed():
    assert tip_resistance(0.0, 1.0, 0.0, tip_condition="closed") == (0.0, "closed (stated by the caller)")
