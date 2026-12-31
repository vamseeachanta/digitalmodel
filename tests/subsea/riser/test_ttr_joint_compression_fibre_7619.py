"""Follow-up to #7619: both extreme fibres of the tapered TTR stress joint.

At an extreme fibre the axial-plus-bending stress is ``s_a + |s_b|`` on the
tension side and ``s_a - |s_b|`` on the compression side. When the true wall
tension is negative the compression side is larger in magnitude, by
``2 min(|s_a|, |s_b|)`` (``2 |s_a|`` here, where ``|s_b| >= |s_a|``), so the peak is taken by magnitude over both fibres and reported
with its sign.

Hand check, tension factor 1.05 with zero top pressure, at the joint top
(z = 15 m): the cut free body gives ``T_tw = T_top - rho_s g A_s (L - L_j)``
= -276,337 N, so ``s_a`` = -276,337 / 0.0160781 = -17.187 MPa; the bending
stress there is 294.183 MPa, so the compression fibre is
-17.187 - 294.183 = -311.371 MPa and the tension fibre
294.183 - 17.187 = 276.996 MPa.

All inputs are synthetic screening values (assumed), SI units; single casing.
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY as G
from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

OD, WT = 0.27305, 0.020244
BORE = OD - 2.0 * WT
L, LJ, TJ = 1500.0, 15.0, 0.050
RHO_S = 7850.0
CASE = dict(
    length_m=L, outer_diameter_m=OD, wall_thickness_m=WT, inner_strings=(),
    steel_density_kg_m3=RHO_S, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
    stress_joint_length_m=LJ, stress_joint_base_wall_thickness_m=TJ,
    top_internal_pressure_pa=5.0e6,
)
A_S = math.pi / 4.0 * (OD**2 - BORE**2)


def test_tf105_zero_pressure_peak_is_the_compression_fibre_at_joint_top():
    r = screen_ttr_tapered_stress_joint(**dict(CASE, tension_factor=1.05, top_internal_pressure_pa=0.0))
    assert r.peak_joint_combined_axial_stress_pa == pytest.approx(311.371e6, abs=1e3)
    assert r.peak_joint_combined_axial_stress_signed_pa == pytest.approx(-311.371e6, abs=1e3)
    assert r.peak_joint_combined_axial_stress_location_m == pytest.approx(15.0)
    # comparator without the Sparks relation: the cut free body above the joint
    s_a = (r.top_tension_n - RHO_S * G * A_S * (L - LJ)) / A_S
    s_b = abs(r.joint_bending_stress_pa[-1])
    assert r.joint_compression_side_axial_stress_pa[-1] == pytest.approx(s_a - s_b, rel=1e-9)
    assert r.joint_combined_axial_stress_pa[-1] == pytest.approx(s_a + s_b, rel=1e-9)


@pytest.mark.parametrize("kw, peak, z", [
    (dict(), -226.214e6, 0.0),  # PR case
    (dict(top_internal_pressure_pa=0.0), -230.999e6, 0.0),
    (dict(contents_density_kg_m3=0.0), -229.407e6, 0.0),  # empty bore
])
def test_peak_is_largest_magnitude_over_both_fibres(kw, peak, z):
    r = screen_ttr_tapered_stress_joint(**dict(CASE, **kw))
    np.testing.assert_allclose(
        r.joint_compression_side_axial_stress_pa,
        r.joint_axial_stress_pa - np.abs(r.joint_bending_stress_pa), rtol=1e-12)
    assert r.peak_joint_combined_axial_stress_signed_pa == pytest.approx(peak, abs=1e3)
    assert r.peak_joint_combined_axial_stress_pa == pytest.approx(abs(peak), abs=1e3)
    assert r.peak_joint_combined_axial_stress_location_m == pytest.approx(z)
    assert not r.joint_compression_side_axial_stress_pa.flags.writeable


def test_tension_peak_kept_when_wall_is_in_tension():
    # no offset or current: zero bending, so both fibres carry s_a; high pressure keeps T_tw > 0
    r = screen_ttr_tapered_stress_joint(**dict(CASE, top_offset_m=0.0, current_load_n_per_m=0.0,
                                               top_internal_pressure_pa=50.0e6))
    assert np.all(r.joint_axial_stress_pa > 0)
    k = int(np.argmax(r.joint_axial_stress_pa))
    assert r.peak_joint_combined_axial_stress_signed_pa == pytest.approx(r.joint_axial_stress_pa[k], abs=1.0)
    assert r.peak_joint_combined_axial_stress_signed_pa > 0


def test_numpy_scalar_inputs_match_python_floats():
    base = screen_ttr_tapered_stress_joint(**CASE)
    for kw in (dict(top_internal_pressure_pa=np.int64(5_000_000)),
               dict(top_internal_pressure_pa=np.float32(5.0e6)),
               dict(length_m=np.int64(1500), n_joint_points=np.int64(61)),
               dict(tension_factor=np.float64(1.4), inner_strings=np.empty((0, 2)))):
        r = screen_ttr_tapered_stress_joint(**dict(CASE, **kw))
        np.testing.assert_allclose(r.joint_true_wall_tension_n, base.joint_true_wall_tension_n, rtol=1e-12)
        assert r.peak_joint_combined_axial_stress_signed_pa == pytest.approx(
            base.peak_joint_combined_axial_stress_signed_pa, rel=1e-12)


WRONG_TYPE = [True, np.bool_(True), np.timedelta64(5), np.datetime64("2026-01-01"), 1 + 0j, "5e6",
              np.ma.masked]
NOT_FINITE = [math.nan, np.float64(math.nan), math.inf]
BAD_SCALARS = WRONG_TYPE + NOT_FINITE
REQUIRED = ["length_m", "outer_diameter_m", "wall_thickness_m", "steel_density_kg_m3",
            "youngs_modulus_pa", "contents_density_kg_m3", "seawater_density_kg_m3",
            "top_offset_m", "current_load_n_per_m", "minimum_tension_factor",
            "stroke_capacity_m", "stress_joint_length_m", "stress_joint_base_wall_thickness_m"]
OPTIONAL = ["tension_factor", "top_internal_pressure_pa", "allowable_stress_pa"]


@pytest.mark.parametrize("name", REQUIRED + OPTIONAL)
@pytest.mark.parametrize("bad", WRONG_TYPE, ids=repr)
def test_every_scalar_input_refuses_wrong_type_with_type_error(name, bad):
    with pytest.raises(TypeError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("name", REQUIRED + OPTIONAL)
@pytest.mark.parametrize("bad", NOT_FINITE, ids=repr)
def test_every_scalar_input_refuses_nan_and_infinity_with_value_error(name, bad):
    with pytest.raises(ValueError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("name", REQUIRED)
def test_required_scalar_input_refuses_none(name):
    with pytest.raises(TypeError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: None}))


def test_top_tension_refuses_non_real_values():
    case = {k: v for k, v in CASE.items() if k != "tension_factor"}
    for bad in WRONG_TYPE:
        with pytest.raises(TypeError, match="top_tension_n"):
            screen_ttr_tapered_stress_joint(**case, top_tension_n=bad)
    for bad in NOT_FINITE + [-1.0, 0.0]:
        with pytest.raises(ValueError, match="top_tension_n"):
            screen_ttr_tapered_stress_joint(**case, top_tension_n=bad)


@pytest.mark.parametrize("name, bad", [
    ("contents_density_kg_m3", -1.0), ("seawater_density_kg_m3", 0.0), ("steel_density_kg_m3", 0.0),
    ("length_m", -1.0), ("minimum_tension_factor", 0.0), ("tension_factor", 0.0),
    ("allowable_stress_pa", -1.0), ("top_internal_pressure_pa", -1.0),
])
def test_scalar_domain_bounds(name, bad):
    with pytest.raises(ValueError, match=name):
        screen_ttr_tapered_stress_joint(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("bad, exc", [
    (True, TypeError), (np.bool_(True), TypeError), (np.timedelta64(61), TypeError), ("61", TypeError),
    (None, TypeError), (2.5, ValueError), (61.0, ValueError), (1, ValueError), (np.int32(1), ValueError),
    (math.nan, ValueError),
])
def test_n_joint_points_must_be_a_whole_number_of_at_least_two(bad, exc):
    with pytest.raises(exc, match="n_joint_points"):
        screen_ttr_tapered_stress_joint(**dict(CASE, n_joint_points=bad))


def test_n_joint_points_accepts_numpy_int32():
    r = screen_ttr_tapered_stress_joint(**dict(CASE, n_joint_points=np.int32(31)))
    assert r.joint_compression_side_axial_stress_pa.shape == (31,)


@pytest.mark.parametrize("bad", [
    [(math.nan, 0.00688)], [(0.1143, True)], [(0.1143, None)], [(0.1143, np.timedelta64(1))],
    [(0.1143, -0.00688)], np.ma.masked_array([[0.1143, 0.00688]], mask=[[0, 1]]),
    [(0.1143 + 0j, 0.00688)], [0.1143], None, "x",
])
def test_inner_strings_refuse_bad_pairs_with_value_error(bad):
    case = {k: v for k, v in CASE.items() if k != "top_internal_pressure_pa"}
    with pytest.raises(ValueError, match="inner_strings"):
        screen_ttr_tapered_stress_joint(**dict(case, inner_strings=bad))


@pytest.mark.parametrize("bad, exc", [
    ((True, 1.2), TypeError), ((None, 1.2), TypeError), ((np.timedelta64(1), 1.2), TypeError),
    ((1.2 + 0j, 1.2), TypeError), (np.ma.masked_array([1.2, 1.2], mask=[0, 1]), TypeError),
    ("12", TypeError), ((math.nan, 1.2), ValueError), ((1.0, math.inf), ValueError),
    ((1.2,), ValueError), ((), ValueError), ((0.9, 1.2), ValueError), ((1.0, 1.0 - 1e-12), ValueError),
])
def test_stress_concentration_factors_refuse_bad_values(bad, exc):
    with pytest.raises(exc, match="stress_concentration_factors|stress concentration"):
        screen_ttr_tapered_stress_joint(**dict(CASE, allowable_stress_pa=300.0e6,
                                               joint_end_stress_concentration_factors=bad))


def test_stress_concentration_factors_accept_numpy_scalars():
    r = screen_ttr_tapered_stress_joint(**dict(CASE, allowable_stress_pa=300.0e6,
                                               joint_end_stress_concentration_factors=(np.int32(1),
                                                                                       np.float32(1.5))))
    assert r.joint_end_stress_concentration_factors == (1.0, 1.5)
