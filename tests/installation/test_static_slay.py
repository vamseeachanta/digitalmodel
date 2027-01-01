"""Static S-lay checks. Input provenance and method in docs/domains/pipelay/static-slay.md."""

import math

import numpy as np
import pytest

from digitalmodel.installation.pipelay.ils.model import SlayCase, SlayModel
from digitalmodel.installation.pipelay.static_slay import (
    Coating,
    PipeSection,
    minimum_lay_tension,
    static_slay,
    strain_lookup,
)
from scripts.reusable.build_static_slay import convergence, deep_check

# Karabaić et al. §4.4 and Tables 9–10 on the test_parts.py circular arc.
SECTION = PipeSection(0.4064, 0.0254, 450e6, 210e9, None)
PIPE = dict(
    section=SECTION,
    submerged_weight_n_per_m=108 * 9.81,
    firing_line_height_m=0,
    stinger_radius_m=200,
    stinger_exit_angle_deg=60,
)
CASE = dict(**PIPE, water_depth_m=400)


def test_stinger_reaction_excludes_loaded_deck_and_seabed():
    _, state = SlayModel(SlayCase(**CASE, tension_n=600e3)).solve()
    deck, bed = state.x <= 0, state.y <= 0
    # In this case the three supports are disjoint and all carry load.
    assert np.any(state.contact[deck] > 0)
    assert np.any(state.contact[bed] > 0)
    assert np.any(state.stinger_contact > 0)
    np.testing.assert_array_equal(
        state.stinger_contact, np.where(deck | bed, 0, state.contact)
    )


def test_contact_geometry_and_balance():
    r = static_slay(**CASE, tension_n=600e3)
    assert abs(r.imbalance_x_n) < 1
    assert abs(r.imbalance_y_n) < 1
    assert abs(r.imbalance_moment_nm) < 100
    assert r.bottom_tension_n == pytest.approx(600e3 - 108 * 9.81 * 400, rel=0.001)
    # Graded-mesh regression, build_static_slay.py. A loaded nose turns past the arc.
    assert r.touchdown_distance_m == pytest.approx(476.28, abs=0.1)
    assert r.suspended_length_m == pytest.approx(454.71, abs=0.1)
    assert r.departure_angle_deg == pytest.approx(60.86, abs=0.1)
    assert any("tip" in warning for warning in r.warnings)
    assert r.overbend_moment_nm < r.tip_moment_nm < 0 < r.sagbend_moment_nm
    factor = SECTION.outer_diameter_m / (2 * SECTION.bending_stiffness_nm2)
    assert r.overbend_strain == pytest.approx(-r.overbend_moment_nm * factor)
    assert r.tip_strain == pytest.approx(r.tip_moment_nm * factor)
    assert r.sagbend_strain == pytest.approx(r.sagbend_moment_nm * factor)


def test_deep_stiffened_catenary():
    result, lam, a, samples = deep_check()
    assert lam / a < 0.02  # small parameter, test_jlay_stiffened_catenary_check.py
    horizontal = 2624.9e3 - 1500 * 84.366 * 9.81
    assert result.bottom_tension_n == pytest.approx(horizontal, rel=0.001)
    assert result.overbend_strain == pytest.approx(0.508 / (2 * 200), rel=0.02)
    assert len(samples) == 3
    for n, computed, reference in samples:
        assert reference == pytest.approx(
            0.254 * 84.366 * 9.81 / horizontal * (1 - math.exp(-n))
        )
        assert computed == pytest.approx(reference, rel=0.03)


def test_mesh_and_contact_sensitivity():
    rows = list(convergence())
    assert len(rows) == 9
    reference = rows[-1][2]
    for field in ("overbend_strain", "tip_strain", "sagbend_strain"):
        for _, _, result in rows:
            assert getattr(result, field) == pytest.approx(
                getattr(reference, field), rel=0.02
            )


def test_coated_pipe_and_arc_length():
    # Open pipe and coating from examples/workflows/jlay-pipelay/input.yml.
    pipe = PipeSection(0.3238, 0.0206, 448e6, 207e9, None)
    coating = Coating(0.06, 2400, 7850, 1025, 9.81)
    d, inner, outer = 0.3238, 0.3238 - 2 * 0.0206, 0.3238 + 2 * 0.06
    dry = math.pi * 9.81 / 4 * (7850 * (d**2 - inner**2) + 2400 * (outer**2 - d**2))
    wet = dry - math.pi * 9.81 / 4 * 1025 * outer**2
    assert coating.weights(pipe) == pytest.approx((dry, wet))
    args = dict(
        section=pipe,
        water_depth_m=150,
        firing_line_height_m=5,
        stinger_radius_m=200,
        tension_n=700e3,
    )
    by_length = static_slay(
        **args, coating=coating, stinger_length_m=200 * math.radians(60)
    )
    by_angle = static_slay(
        **args,
        submerged_weight_n_per_m=wet,
        weight_in_air_n_per_m=dry,
        stinger_exit_angle_deg=60,
    )
    assert by_length.tip_moment_nm == pytest.approx(by_angle.tip_moment_nm, rel=1e-4)
    assert by_length.bottom_tension_n == pytest.approx(
        700e3 - 150 * wet - 5 * dry, rel=0.001
    )
    assert abs(by_length.imbalance_y_n) < 1


def test_nonlinear_section_and_elastic_warning():
    # The base ILS section law supplies the hardening exponent.
    steel = PipeSection(0.4064, 0.0254, 450e6, 210e9)
    nonlinear = static_slay(**{**CASE, "section": steel}, tension_n=600e3)
    curvature = -nonlinear.overbend_strain * 2 / steel.outer_diameter_m
    assert nonlinear.overbend_moment_nm == pytest.approx(steel.moment(curvature)[0])
    assert (
        nonlinear.overbend_strain > static_slay(**CASE, tension_n=600e3).overbend_strain
    )
    assert any("SMYS" in w for w in static_slay(**CASE, tension_n=444800).warnings)


def test_first_passing_tension():
    search = dict(
        **CASE, lower_n=444800, upper_n=882900, step_n=49050, strain_limit=0.002
    )
    result = minimum_lay_tension(**search, tolerance_n=100)
    assert result.peak_strain <= 0.002
    assert static_slay(**CASE, tension_n=result.top_tension_n - 100).peak_strain > 0.002
    assert minimum_lay_tension(**{**search, "upper_n": 542900}) is None
    # Include a final partial step, and accept equality at the lower bound.
    partial = {**search, "upper_n": 600000, "step_n": 700000 - 444800}
    assert minimum_lay_tension(**partial).top_tension_n == 600000
    assert (
        minimum_lay_tension(
            **{
                **search,
                "lower_n": result.top_tension_n,
                "strain_limit": result.peak_strain,
            }
        )
        == result
    )


def test_lookup_includes_user_and_spread():
    grid = strain_lookup(
        **PIPE,
        water_depth_m=150,
        tension_n=700e3,
        depths_m=[120, 237],
        tensions_n=[600e3, 882900],
    )
    assert len(grid.rows) == 9
    assert grid.rows[150, 700e3] == static_slay(
        **PIPE, water_depth_m=150, tension_n=700e3
    )
    assert grid.minimum_strain == min(r.peak_strain for r in grid.rows.values())
    assert grid.maximum_strain == max(r.peak_strain for r in grid.rows.values())
    assert grid.rows[150, 600e3].sagbend_strain > grid.rows[150, 882900].sagbend_strain


def test_lookup_empty_axes_keep_the_requested_point():
    grid = strain_lookup(
        **PIPE,
        water_depth_m=np.int32(400),
        tension_n=np.int32(600000),
        depths_m=np.array([], dtype=np.int32),
        tensions_n=iter(()),
    )
    assert list(grid.rows) == [(400, 600e3)]
    assert (
        grid.minimum_strain == grid.maximum_strain == grid.rows[400, 600e3].peak_strain
    )


def test_lookup_rejects_malformed_or_missing_axes():
    args = dict(**CASE, tension_n=600e3, depths_m=[], tensions_n=[])
    for name in ("depths_m", "tensions_n"):
        for bad in (
            b"x",
            "",
            [None, None],
            np.ma.masked_all(2),
            [math.nan],
            [True],
            [np.bool_(True)],
            [np.timedelta64(1, "D")],
            [np.datetime64("2026-01-01")],
            [1 + 0j],
            ["bad"],
        ):
            with pytest.raises((TypeError, ValueError), match=name):
                strain_lookup(**{**args, name: bad})


def test_coating_weights_require_a_pipe_section():
    coating = Coating(0.06, 2400, 7850, 1025, 9.81)
    with pytest.raises(TypeError, match="section"):
        coating.weights(None)


def test_missing_conflicting_and_invalid_inputs():
    args = dict(**CASE, tension_n=600e3)
    with pytest.raises(ValueError, match="weight_in_air"):
        static_slay(**{**args, "firing_line_height_m": 5})
    with pytest.raises(ValueError, match="submerged_weight"):
        static_slay(**{**args, "submerged_weight_n_per_m": None})
    with pytest.raises(ValueError, match="coating"):
        static_slay(**args, coating=Coating(0.06, 2400, 7850, 1025, 9.81))
    with pytest.raises(ValueError, match="exactly one"):
        static_slay(**args, stinger_length_m=200 * math.radians(60))
    with pytest.raises(ValueError, match="seabed"):
        static_slay(**{**args, "water_depth_m": 50})
    with pytest.raises(ValueError, match="lay tension"):
        static_slay(**{**args, "tension_n": 108 * 9.81 * 400})
    with pytest.raises(TypeError, match="water_depth_m"):
        static_slay(**{**args, "water_depth_m": True})
    with pytest.raises(ValueError, match="tension_n"):
        static_slay(**{**args, "tension_n": math.nan})
    with pytest.raises(ValueError, match="step_n"):
        minimum_lay_tension(
            **CASE, lower_n=444800, upper_n=882900, step_n=0, strain_limit=0.002
        )
