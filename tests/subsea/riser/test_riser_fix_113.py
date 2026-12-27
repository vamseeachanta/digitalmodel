"""Synthetic geometry, reaction and Archimedes checks in SI."""
import math

import numpy as np
import pytest

from digitalmodel.subsea.riser import tlp, ttr_cases
from digitalmodel.subsea.riser.buoyancy_supported_riser import AttachmentLoad, tether_reaction
from digitalmodel.subsea.riser.ttr_keel import screen_ttr_keel_guide


def test_positive_downward():
    assert tlp.riser_tensioner_stroke(1000, -2, 60) == pytest.approx(math.hypot(1002, 60) - 1000)


def test_integer_damping():
    # Critical damping 2 sqrt(K M) = 200000 N s/m.
    assert tlp.critical_damping_ratio(10000, np.int32(100000), np.int32(100000)) == .05


def test_slack_reaction():
    r = tether_reaction(100000, [AttachmentLoad("SCR", 30000, -120000)])
    assert r.slack and (r.tether_fx_n, r.tether_fz_n) == (0, 0)
    assert r.closure_residual == pytest.approx(math.hypot(30, 20) / 250)


@pytest.mark.parametrize("x,z", [(0, False), (np.bool_(True), 0)])
def test_boolean_attachment(x, z):
    with pytest.raises((ValueError, TypeError)):
        tether_reaction(100000, [AttachmentLoad("SCR", x, z)])


RISER = dict(outer_diameter_m=.27305, wall_thickness_m=.020244, inner_strings=[],
             steel_density_kg_m3=7850, youngs_modulus_pa=207e9, contents_density_kg_m3=800)
COMMON = dict(seawater_density_kg_m3=1025, top_offset_m=0, current_load_n_per_m=0)


def test_zero_base():
    with pytest.raises(ValueError, match="base"):
        screen_ttr_keel_guide(length_m=1020, keel_elevation_m=865, tension_factor=1,
                              minimum_tension_factor=1, stroke_capacity_m=7.5, **COMMON, **RISER)


def test_overlapping_strings():
    riser = dict(RISER, inner_strings=[(.2, .015), (.19, .01)])
    with pytest.raises(ValueError, match="bore"):
        screen_ttr_keel_guide(length_m=1020, keel_elevation_m=800, tension_factor=1.5,
                              minimum_tension_factor=1.3, stroke_capacity_m=7.5, **COMMON, **riser)


def test_dry_top():
    case = ttr_cases.ttr_case(
        host_type="spar", water_depth_m=500, top_elevation_m=20, tension_factor=1.3,
        riser=RISER, criteria=dict(minimum_tension_factor=1.3, stroke_capacity_m=7.5),
        basis="synthetic", **COMMON)
    out = ttr_cases.run_ttr_case(case)
    # Buoyancy on only 500 m of 520 m.
    weight = 982.382335 * 520 + 1025 * 9.80665 * math.pi / 4 * .27305**2 * 20
    assert out["top_tension_n"] == pytest.approx(1.3 * weight, abs=.01)
    assert out["base_tension_n"] == pytest.approx(.3 * weight, abs=.01)
