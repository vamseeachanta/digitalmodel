"""#8177: the tapered stress-joint screen refuses non-real and non-finite inputs.

A NaN top offset or current load used to give NaN moments and NaN peaks
reported at z = 0.0 m. Each scalar input is now checked with
:mod:`digitalmodel.common.validate`. Synthetic screening values (assumed), SI.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

CASE = dict(
    length_m=1500.0, outer_diameter_m=0.27305, wall_thickness_m=0.020244, inner_strings=(),
    steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=15.0, stress_joint_base_wall_thickness_m=0.050,
)
SCALARS = [k for k, v in CASE.items() if isinstance(v, float)]
BAD = [math.nan, math.inf, -math.inf, None, True, np.bool_(False), 1 + 0j, "45.0",
       datetime.timedelta(seconds=1), np.ma.masked]


@pytest.mark.parametrize("name", ["top_offset_m", "current_load_n_per_m"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_offset_and_current_are_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("name", SCALARS)
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_scalar_input_refuses_non_real_values(name, bad):
    with pytest.raises((TypeError, ValueError), match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("name, bad", [
    ("outer_diameter_m", 0.0), ("wall_thickness_m", -0.02), ("steel_density_kg_m3", 0.0),
    ("contents_density_kg_m3", -1.0), ("seawater_density_kg_m3", 0.0),
    ("minimum_tension_factor", 0.0), ("tension_factor", -1.4),
])
def test_out_of_domain_values_are_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("bad", [math.nan, True, 2.5, "61"])
def test_bad_joint_point_count_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="n_joint_points"):
        screen_ttr_tapered_stress_joint(**CASE, n_joint_points=bad)


def test_numpy_scalars_and_edge_values_are_accepted():
    ref = screen_ttr_tapered_stress_joint(**CASE)
    case = dict(CASE, top_offset_m=np.int32(45), current_load_n_per_m=np.float32(40.0))
    r = screen_ttr_tapered_stress_joint(**case, n_joint_points=np.int64(61))
    assert r.peak_joint_von_mises_stress_pa == ref.peak_joint_von_mises_stress_pa
    assert r.peak_joint_bending_stress_pa == pytest.approx(ref.peak_joint_bending_stress_pa, rel=1e-12)
    # Zero offset, zero current and empty contents are on the edge of the domain.
    still = screen_ttr_tapered_stress_joint(**dict(CASE, top_offset_m=0.0, current_load_n_per_m=0.0,
                                                   contents_density_kg_m3=0.0), n_joint_points=2)
    assert still.peak_joint_bending_stress_pa == pytest.approx(0.0, abs=1e-6)
    assert np.isfinite(still.joint_bending_stress_pa).all() and len(still.joint_z_m) == 2
    neg = screen_ttr_tapered_stress_joint(**dict(CASE, top_offset_m=-45.0, current_load_n_per_m=-40.0))
    np.testing.assert_allclose(neg.joint_bending_moment_nm, -ref.joint_bending_moment_nm, rtol=1e-9)
    assert neg.peak_joint_bending_stress_pa == pytest.approx(ref.peak_joint_bending_stress_pa, rel=1e-9)
