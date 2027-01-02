"""Grid search, lookup, force balance and input checks for static S-lay (#9813).

Adds to tests/installation/test_static_slay_9813.py, which covers the module's
closed-form, equilibrium-closure and convergence comparators.
"""

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.installation.pipelay import static_slay as slay
from digitalmodel.installation.pipelay.ils.beam import StaticBeam
from digitalmodel.installation.pipelay.ils.model import SlayModel
from digitalmodel.installation.pipelay.static_slay import (
    _case,
    _case_keys,
    _peak_strain,
    first_passing_tension,
    static_slay,
    strain_lookup,
)

# 12.75 in x 0.625 in pipe as in test_static_slay_9813.py, with a 60 deg stinger.
PIPE = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159, smys_pa=450e6,
            stinger_radius_m=150.0, submerged_weight_n_per_m=1000.0,
            stinger_exit_angle_deg=60.0)
SEARCH = dict(**PIPE, water_depth_m=100.0, lower_n=150e3, upper_n=300e3, step_n=25e3)


def test_first_passing_tension_counts_every_station():
    # Sagbend governs below about 240 kN; the overbend (about 0.109 %) above it.
    result = first_passing_tension(**SEARCH, strain_limit=0.0015)
    assert result.top_tension_n == 200e3
    assert _peak_strain(result) <= 0.0015
    below = static_slay(**PIPE, water_depth_m=100.0, tension_n=175e3)
    assert _peak_strain(below) > 0.0015
    # The overbend is set by the stinger radius, so a limit below it never passes.
    assert first_passing_tension(**SEARCH, strain_limit=0.00105) is None


def test_first_passing_tension_bisects_only_with_a_tolerance():
    result = first_passing_tension(**SEARCH, strain_limit=0.0015, tolerance_n=100)
    assert 175e3 < result.top_tension_n < 200e3
    assert _peak_strain(result) <= 0.0015
    worse = static_slay(**PIPE, water_depth_m=100.0, tension_n=result.top_tension_n - 100)
    assert _peak_strain(worse) > 0.0015


def _stand_in(monkeypatch):
    """Peak strain 1/T: passes from T = 1/limit upward."""
    def fake(*, tension_n, **_):
        return SimpleNamespace(overbend_strain=1 / tension_n, tip_strain=None,
                               sagbend_strain=0.0, top_tension_n=tension_n)
    monkeypatch.setattr(slay, "static_slay", fake)


@pytest.mark.parametrize("lower, step, k", [
    (600000.1, 10000.1, 3),  # grid 620000.3 -> 630000.4 differs from step by 9.3e-11 N
    (444800.0, 5 * 9.81 * 1000, 11),  # 5 tf = 49050.00000000001 N; interval 11 rounds wide
])
def test_no_tolerance_returns_a_grid_point(monkeypatch, lower, step, k):
    _stand_in(monkeypatch)
    passing = lower + k * step
    # Limit equal to the peak at the middle of the fail/pass interval.
    middle = lower + (k - 0.5) * step
    result = first_passing_tension(strain_limit=1 / middle, lower_n=lower,
                                   upper_n=lower + 30 * step, step_n=step)
    assert result.top_tension_n == passing


def test_search_includes_partial_last_step_and_refuses_bad_input(monkeypatch):
    _stand_in(monkeypatch)
    result = first_passing_tension(strain_limit=1 / 650e3, lower_n=600e3, upper_n=650e3,
                                   step_n=30e3)
    assert result.top_tension_n == 650e3
    good = dict(strain_limit=0.001, lower_n=1e3, upper_n=2e3, step_n=100.0)
    for name in good:
        for bad in (math.nan, None, True, np.bool_(True), 0, -1.0, 1 + 0j, "1",
                    np.timedelta64(1, "D"), np.datetime64("2026-01-01")):
            with pytest.raises((TypeError, ValueError), match=name):
                first_passing_tension(**{**good, name: bad})
    with pytest.raises(ValueError, match="tolerance_n"):
        first_passing_tension(**good, tolerance_n=math.nan)
    with pytest.raises(ValueError, match="lower_n"):
        first_passing_tension(**{**good, "lower_n": 3e3})
    with pytest.raises(ValueError, match="grid points"):
        first_passing_tension(**{**good, "step_n": 0.01})
    with pytest.raises(TypeError, match="tension_n"):
        first_passing_tension(**good, tension_n=1e3)
    assert first_passing_tension(**{**good, "upper_n": 1e3, "strain_limit": 1e-4},
                                 tolerance_n=np.int32(5)) is None


def test_lookup_includes_the_users_point():
    grid = strain_lookup(**PIPE, water_depth_m=100.0, tension_n=300e3,
                         depths_m=[80.0], tensions_n=np.array([200e3, 250e3]))
    assert sorted(grid.rows) == [(d, t) for d in (80.0, 100.0)
                                 for t in (200e3, 250e3, 300e3)]
    assert grid.rows[100.0, 300e3] == static_slay(**PIPE, water_depth_m=100.0,
                                                  tension_n=300e3)
    peaks = [_peak_strain(r) for r in grid.rows.values()]
    assert (grid.minimum_peak_strain, grid.maximum_peak_strain) == (min(peaks), max(peaks))
    assert grid.rows[100.0, 200e3].sagbend_strain > grid.rows[100.0, 300e3].sagbend_strain


def test_lookup_empty_axes_and_numpy_integers():
    grid = strain_lookup(**PIPE, water_depth_m=np.int32(100), tension_n=np.int32(300000),
                         depths_m=np.array([], dtype=np.int32), tensions_n=iter(()))
    assert list(grid.rows) == [(100.0, 300e3)]
    assert grid.minimum_peak_strain == grid.maximum_peak_strain


def test_lookup_refuses_malformed_or_missing_axes():
    args = dict(**PIPE, water_depth_m=100.0, tension_n=300e3, depths_m=[], tensions_n=[])
    for name in ("depths_m", "tensions_n"):
        for bad in (b"x", "", 5.0, [None], np.ma.masked_all(2), [math.nan], [True],
                    [np.bool_(True)], [np.timedelta64(1, "D")],
                    [np.datetime64("2026-01-01")], [1 + 0j], ["bad"], [[1.0, 2.0]], [-1.0]):
            with pytest.raises((TypeError, ValueError), match=name):
                strain_lookup(**{**args, name: bad})
    for name in ("water_depth_m", "tension_n"):
        for bad in (math.nan, None, True, np.timedelta64(1, "D")):
            with pytest.raises((TypeError, ValueError), match=name):
                strain_lookup(**{**args, name: bad})


def test_tip_exactly_on_the_seabed_is_refused():
    # R (1 - cos 60 deg) = 200 x 0.5 = 100 m, computed as 99.99999999999997.
    case = dict(outer_diameter_m=0.4064, wall_thickness_m=0.0254, smys_pa=450e6,
                stinger_radius_m=200.0, stinger_exit_angle_deg=60.0,
                firing_line_height_m=0.0, submerged_weight_n_per_m=108 * 9.81,
                youngs_modulus_pa=210e9, hardening_exponent=None, tension_n=600e3)
    for depth in (100.0, 50.0):
        with pytest.raises(ValueError, match="clear the seabed"):
            static_slay(**case, water_depth_m=depth)
    # 1 m of firing-line height puts the tip 1 m above the bed.
    assert static_slay(**{**case, "firing_line_height_m": 1.0},
                       water_depth_m=100.0).touchdown_distance_m > 0


def test_static_slay_refuses_bad_scalars():
    base = dict(**PIPE, water_depth_m=100.0, tension_n=300e3)
    fields = ("outer_diameter_m", "wall_thickness_m", "smys_pa", "water_depth_m",
              "stinger_radius_m", "tension_n", "submerged_weight_n_per_m",
              "coating_thickness_m", "coating_density_kg_m3", "stinger_exit_angle_deg",
              "firing_line_height_m", "youngs_modulus_pa", "hardening_exponent",
              "seabed_stiffness_n_per_m2")
    for name in fields:
        for bad in (math.nan, math.inf, True, np.bool_(False), -1.0, 1 + 0j, "1",
                    np.timedelta64(1, "D"), np.datetime64("2026-01-01")):
            with pytest.raises((TypeError, ValueError), match=name):
                static_slay(**{**base, name: bad})
    for name in ("stinger_exit_angle_deg",):
        for bad in (0.0, 90.0):
            with pytest.raises(ValueError, match=name):
                static_slay(**{**base, name: bad})
    # NumPy integer inputs are accepted.
    assert static_slay(**{**base, "water_depth_m": np.int32(100)}) == static_slay(**base)


def _balance(model):
    """External forces and moment about node 0, including the fixed-DOF reactions.

    The first node carries a vertical reaction and a couple, the seabed anchor a
    horizontal reaction; both come from the adjacent element end forces.
    """
    mesh, state = model.solve(None)
    beam = StaticBeam(model.case.section, mesh, model.supports, model.case.tension_n)
    if state.residual > 1e-8:
        state = beam.solve(state.x, state.y, state.theta, tolerance=1e-8)
    x, y = state.x, state.y
    _, nx, ny, _ = beam._gap(x, y)
    fx = state.stinger_contact * nx
    fy = state.contact - state.stinger_contact + state.stinger_contact * ny - beam.load
    if beam.mesh.emerged_weight:
        wet = beam.supports.water_depth_m - 0.5  # same ramp as StaticBeam
        fy -= beam.mesh.emerged_weight * beam.trib * np.clip(y - wet, 0, 1)
    ends = [0, -1]
    dx, dy = np.diff(x)[ends], np.diff(y)[ends]
    length = np.hypot(dx, dy)
    shear = (state.moment_end[ends] - state.moment_start[ends]) / length
    fy[0] = -(state.axial[0] * dy[0] - shear[0] * dx[0]) / length[0]
    fx[0] -= beam.tension
    fx[-1] = (state.axial[-1] * dx[-1] + shear[-1] * dy[-1]) / length[-1]
    torque = (x - x[0]) @ fy - (y - y[0]) @ fx - state.moment_start[0]
    return float(fx.sum()), float(fy.sum()), float(torque)


def test_vertical_and_moment_balance_close():
    # main's equilibrium_residual_n closes the horizontal forces; this adds
    # vertical force and moment about the first node.
    args = dict(**PIPE, water_depth_m=100.0, tension_n=300e3)
    case = _case(**{**_case_keys({k: v for k, v in args.items() if k != "tension_n"}),
                    "tension_n": 300e3})
    fx, fy, moment = _balance(SlayModel(case))
    # Column weight w (d + h) = 1000 x 110 = 110 kN for scale; the sums are
    # about 0.004 N and 0.7 N m.
    assert abs(fx) < 1.0
    assert abs(fy) < 1.0
    assert abs(moment) < 100.0


def test_stinger_reaction_excludes_loaded_deck_and_seabed():
    # First review, point 1: stinger_contact holds the stinger reactions only.
    case = _case(**{**_case_keys(dict(PIPE, water_depth_m=100.0)), "tension_n": 300e3})
    _, state = SlayModel(case).solve(None)
    deck, bed = state.x <= 0, state.y <= 0
    assert np.any(state.contact[deck] > 0)
    assert np.any(state.contact[bed] > 0)
    assert np.any(state.stinger_contact > 0)
    np.testing.assert_array_equal(state.stinger_contact,
                                  np.where(deck | bed, 0, state.contact))
