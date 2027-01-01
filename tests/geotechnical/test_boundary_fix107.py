"""Synthetic pipe, spring and anchor boundary cases."""
import numpy as np
import pytest

from digitalmodel.geotechnical import (
    pipe_embedment as pipe,
    pipeline_scour,
    pisa_py,
    plate_anchor_cyclic as anchor,
)


@pytest.mark.parametrize("method", [pipe.touchdown_lay_factor, pipe.touchdown_embedment])
def test_lay_tension_strict_limit(method):
    # Groundhog penetration form. 225^3 = 9 EI W^2.
    options = (dict(secant_stiffness_kpa=100) if method is pipe.touchdown_lay_factor else
               dict(diameter_m=1, drainage="undrained", gamma_submerged_kn_per_m3=6,
                    su_mudline_kpa=20, su_gradient_kpa_per_m=1))
    with pytest.raises(pipe.PipeEmbedmentError, match="minimum"):
        method(bending_stiffness_knm2=40000, submerged_weight_kn_per_m=5.625,
               lay_tension_kn=225, **options)


def test_secant_stiffness_can_increase():
    stiffness = [pipe.undrained_penetration_resistance_kn_per_m(.5, z, .2 + 5*z, 6) / z
                 for z in (.1, .2)]
    assert stiffness == pytest.approx([16.5596, 17.6153], abs=.0001)
    assert "residual" in pipe.touchdown_embedment.__doc__


@pytest.mark.parametrize("n,k,expected", [(.75, 1.5, .3125 / .5), (.9, 4.5, .575 / .8)])
def test_conic_positive_b(n, k, expected):
    # At c = 0 the physical root is -b/a.
    assert pisa_py.pisa_conic(.5, x_u=1, n=n, k=k, y_u=1) == pytest.approx(expected)


@pytest.mark.parametrize("current,wave,period,m,depth,checked", [
    (.28, .42, 10, .4, .100837, True), (.56, .24, 5, .7, .183847, False)])
def test_scour_branch_at_boundary(current, wave, period, m, depth, checked):
    # Larsen et al. (2016), Eqs. 14-16.
    result = pipeline_scour.pipeline_equilibrium_scour(
        pipe_diameter_m=.3, current_velocity_ms=current, wave_velocity_ms=wave,
        wave_period_s=period)
    assert result.scour_depth_m == pytest.approx(depth, abs=1e-6)
    assert result.current_ratio == m
    assert result.in_checked_range is checked


def test_cowden_small_displacement():
    curve = pisa_py.pisa_cowden_clay_py(depth_m=0, su_kpa=50, g0_kpa=50000, diameter_m=6)
    # Initial stiffness at the origin is k G0 (Byrne et al. 2020, Table 4).
    assert curve.resistance_at(1e-9) / 1e-9 == pytest.approx(10.6 * 50000, rel=.003)
    # Cowden conic at normalised displacement .1 gives r=.1052901.
    assert curve.resistance_at(.0006) == pytest.approx(300 * 3.599 * .1052901, rel=.003)


@pytest.mark.parametrize("cycles", [7000, 10000])
def test_no_extrapolation_to_cyclic_pole(cycles):
    with pytest.raises(ValueError, match="neqv"):
        anchor.cyclic_loading_factor(cycles, .5, ucy0=.7)


def test_boolean_consequence_class():
    with pytest.raises(ValueError, match="consequence"):
        anchor.partial_factors("ULS", np.bool_(True))


def test_default_dunkirk_grid_keeps_the_four_component_model_knots():
    curve = pisa_py.pisa_dunkirk_sand_py(
        depth_m=4, sigma_v_kpa=40, relative_density=.75,
        g0_kpa=60000, diameter_m=8, embedded_length_m=32)
    ultimate = (146.1 - 92.11 * .75) * 40 * 8 / 60000
    assert curve.displacements_m == pytest.approx(
        [0.0, *(ultimate * f for f in pisa_py.DEFAULT_NORMALIZED_DISPLACEMENTS)])


def test_cowden_accepts_numpy_integer_dimensions():
    curve = pisa_py.pisa_cowden_clay_py(
        depth_m=np.int32(0), su_kpa=np.int32(50), g0_kpa=np.int32(50000), diameter_m=np.int32(6))
    assert curve.resistance_at(1e-9) / 1e-9 == pytest.approx(10.6 * 50000, rel=.003)


@pytest.mark.parametrize("spring,ultimate", [
    (pisa_py.pisa_cowden_clay_py, 241.4),
    (pisa_py.pisa_bothkennar_clay_py, 173.8),
])
def test_explicit_clay_grid_retains_every_requested_knot(spring, ultimate):
    # Same fractions as the original case grid. The caller fixes the
    # sampling even when the implicit grid would refine those intervals.
    fractions = list(pisa_py.DEFAULT_NORMALIZED_DISPLACEMENTS)
    args = dict(depth_m=0, su_kpa=50, g0_kpa=50000, diameter_m=np.int32(6))
    fixed = spring(**args, normalized_displacements=fractions)
    assert fixed.displacements_m == pytest.approx(
        [0.0, *(ultimate * 50 * 6 / 50000 * f for f in fractions)])
    assert spring(**args).displacements_m[1] < fixed.displacements_m[1]


def test_neqv_screening_limit_attribution_is_assumed():
    # Second reader round 3, point 3: 25 is kept as a screening limit, and its
    # link to DNV-RP-E302 Figure 3-4 is marked assumed (figure not verified).
    assert anchor.drammen_coefficients(25)
    with pytest.raises(ValueError, match="neqv"):
        anchor.drammen_coefficients(26)
    assert "assumed" in anchor.NEQV_LIMIT_SOURCE
    assert "assumed" in anchor.characteristic_cyclic_loading_factor.__doc__
