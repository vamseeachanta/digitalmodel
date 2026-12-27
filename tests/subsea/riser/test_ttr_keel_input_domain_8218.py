"""#8218: the keel-guide screen and ``screen_ttr`` refuse non-real and non-finite inputs.

A NaN top offset or current load used to give a NaN keel angle and contact
force while the tension-factor verdict still read True; ``keel_elevation_m=True``
read as 1 m and the text ``"1350"`` as 1350 m. Synthetic screening values
(assumed), SI units.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_keel import screen_ttr_keel_guide
from digitalmodel.subsea.riser.ttr_screening import screen_ttr

CASE = dict(
    length_m=1500.0, keel_elevation_m=1350.0, outer_diameter_m=0.27305,
    wall_thickness_m=0.020244, inner_strings=((0.1143, 0.00688),),
    steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
    contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0,
    top_offset_m=45.0, current_load_n_per_m=40.0, minimum_tension_factor=1.3,
    stroke_capacity_m=7.5, tension_factor=1.4,
)
SPAN = {k: v for k, v in CASE.items() if k != "keel_elevation_m"}
SCALARS = [k for k, v in CASE.items() if isinstance(v, float)]
BAD = [math.nan, math.inf, -math.inf, None, True, np.bool_(False), 1 + 0j, "1350",
       datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("fn, case", [(screen_ttr_keel_guide, CASE), (screen_ttr, SPAN)],
                         ids=["keel", "screen_ttr"])
@pytest.mark.parametrize("name", ["top_offset_m", "current_load_n_per_m"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_offset_and_current_are_refused(fn, case, name, bad):
    with pytest.raises(ValueError, match=name):
        fn(**dict(case, **{name: bad}))


@pytest.mark.parametrize("name", SCALARS)
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_keel_scalar_refuses_non_real_values(name, bad):
    with pytest.raises((TypeError, ValueError), match=name):
        screen_ttr_keel_guide(**dict(CASE, **{name: bad}))


@pytest.mark.parametrize("name", [k for k in SCALARS if k != "keel_elevation_m"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_screen_ttr_scalar_refuses_non_real_values(name, bad):
    with pytest.raises((TypeError, ValueError), match=name):
        screen_ttr(**dict(SPAN, **{name: bad}))


@pytest.mark.parametrize("fn, case", [(screen_ttr_keel_guide, CASE), (screen_ttr, SPAN)],
                         ids=["keel", "screen_ttr"])
@pytest.mark.parametrize("bad", [math.nan, -1.0, True, "2e7", 1 + 0j])
def test_bad_base_stiffness_is_refused(fn, case, bad):
    with pytest.raises((TypeError, ValueError), match="base_rotational_stiffness"):
        fn(**case, base_rotational_stiffness_nm_per_rad=bad)


@pytest.mark.parametrize("fn, case", [(screen_ttr_keel_guide, CASE), (screen_ttr, SPAN)],
                         ids=["keel", "screen_ttr"])
@pytest.mark.parametrize("bad", [True, 2.5, math.nan, "201"])
def test_bad_node_count_is_refused(fn, case, bad):
    with pytest.raises((TypeError, ValueError), match="n_nodes"):
        fn(**case, n_nodes=bad)


@pytest.mark.parametrize("bad", [[(0.1143,)], [(0.1143, math.nan)], [(0.1143, -0.007)]])
def test_bad_inner_strings_are_refused(bad):
    with pytest.raises((TypeError, ValueError), match="inner_strings"):
        screen_ttr_keel_guide(**dict(CASE, inner_strings=bad))


@pytest.mark.parametrize("fn, case", [(screen_ttr_keel_guide, CASE), (screen_ttr, SPAN)])
def test_missing_dimensions_cannot_turn_a_tension_failure_into_a_pass(fn, case):
    args = dict(case, tension_factor=None, top_tension_n=2_100_000)
    # Top tension / (submerged weight per metre x 1500 m), with and without tubing.
    assert fn(**args).tension_factor == pytest.approx(1.224950)
    for rows in ([], np.empty((0, 2))):
        assert fn(**dict(args, inner_strings=rows)).tension_factor == pytest.approx(1.425107)
    for rows in ([[]], [()], np.empty((1, 0))):
        with pytest.raises(ValueError, match="inner_strings"):
            fn(**dict(args, inner_strings=rows))


def test_numpy_scalars_give_the_float_result():
    ref = screen_ttr_keel_guide(**CASE)
    r = screen_ttr_keel_guide(**dict(
        CASE, length_m=np.int32(1500), keel_elevation_m=np.int32(1350),
        top_offset_m=np.float32(45.0), current_load_n_per_m=np.int64(40),
        inner_strings=np.array([[0.1143, 0.00688]])), n_nodes=np.int32(201))
    assert r.keel_contact_force_n == pytest.approx(ref.keel_contact_force_n, rel=1e-12)
    assert r.keel_angle_rad == pytest.approx(ref.keel_angle_rad, rel=1e-12)


def test_keel_on_the_top_edge_built_from_decimal_steps_counts_as_on_it():
    """A keel elevation summed from 0.1 m steps lands a rounding step above L."""
    L = 0.3
    zk = 0.1 + 0.1 + 0.1  # 0.30000000000000004 > 0.3
    assert zk > L
    case = dict(CASE, length_m=L, keel_elevation_m=zk, tension_factor=50.0, top_offset_m=0.01,
                current_load_n_per_m=0.0)
    r = screen_ttr_keel_guide(**case)
    assert r.keel_elevation_m == L
    assert r.keel_tension_n == pytest.approx(r.top_tension_n, rel=1e-12)


@pytest.mark.parametrize("zk", [1500.0 * (1 + 1e-6), 0.0, -1e-9])
def test_keel_beyond_the_edges_is_refused(zk):
    with pytest.raises(ValueError, match="keel_elevation_m"):
        screen_ttr_keel_guide(**dict(CASE, keel_elevation_m=zk))


def test_clamped_wellhead_infinite_stiffness_is_accepted():
    r = screen_ttr_keel_guide(**CASE, base_rotational_stiffness_nm_per_rad=math.inf)
    assert math.isfinite(r.keel_contact_force_n)


def test_slack_keel_tension_is_named():
    with pytest.raises(ValueError, match="keel effective tension"):
        screen_ttr_keel_guide(**dict({k: v for k, v in CASE.items() if k != "tension_factor"},
                                     top_tension_n=1.0))
