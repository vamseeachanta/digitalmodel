"""
Tests for global_buckling.residual_curvature (issue #5841).

Expected values are worked by hand in the comments; none is read from the
module.  Sign convention of the module: effective axial force tension positive.

Hand section (defaults): D = 0.3239 m, t = 0.0143 m, d = 0.2953 m
    A_s = pi/4 (0.3239^2 - 0.2953^2) = pi/4 (0.104911 - 0.087202)
        = pi/4 * 0.017709 = 0.013908 m^2
    EA  = 207e9 * 0.013908 = 2.8790e9 N
"""
import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling.residual_curvature import (
    DnvDisplacementControlled,
    OperatingLoads,
    RCLayout,
    RCPipe,
    Seabed,
    SolverSettings,
    StrainLimit,
    _Model,
    crossover_length,
    location_switch_length,
    rc_length_table,
    screening_criterion,
    solve_rc_buckling,
    straight_pipe_axial_force,
    table_markdown,
)

EA_HAND = 2.8790e9


def test_section_area_hand_value():
    assert RCPipe().area_m2 == pytest.approx(0.013908, rel=2e-4)
    assert RCPipe().ea_N == pytest.approx(EA_HAND, rel=2e-4)


class TestStraightPipeClosedForm:
    """Straight pipe, free ends, Coulomb axial friction: classical profile.

    dT = 5 K, dp = 0, H = 20 kN, mu_a = 0.5, W = 800 N/m:
        E A alpha dT = 2.8790e9 * 1.17e-5 * 5 = 168,422 N
        S_fr = 20,000 - 168,422 = -148,422 N
        f_a  = 0.5 * 800 = 400 N/m
        anchor length = (H - S_fr) / f_a = 168,422 / 400 = 421.1 m
        S(100 m) = 20,000 - 400 * 100 = -20,000 N
        S(300 m) = 20,000 - 400 * 300 = -100,000 N
        S(1000 m) = S_fr = -148,422 N   (route 2000 m, fully restrained)
    """

    @pytest.fixture(scope="class")
    def result(self):
        return solve_rc_buckling(
            seabed=Seabed(axial_friction=0.5, axial_mobilisation_m=1e-6),
            layout=RCLayout(route_length_m=2000.0, rc_length_m=0.0,
                            rc_spacing_m=2000.0, end_condition="free"),
            loads=OperatingLoads(temperature_rise_K=5.0, internal_pressure_pa=0.0,
                                 lay_tension_N=20e3),
            settings=SolverSettings(element_length_m=2.0, temperature_steps=10,
                                    material="elastic"),
        )

    def test_converged_and_straight(self, result):
        assert result.converged
        assert np.max(np.abs(result.lateral_m)) < 1e-9

    @pytest.mark.parametrize("x, expected", [(100.0, -20_000.0),
                                              (300.0, -100_000.0),
                                              (1000.0, -148_422.0),
                                              (1700.0, -100_000.0)])
    def test_hand_points(self, result, x, expected):
        s = np.interp(x, result.x_m, result.effective_force_N)
        # 1.5 kN = friction over ~4 m: the 2 m mesh, plus the partly mobilised
        # zone at the anchor, sqrt(2 EA delta / f_a) = sqrt(2*2.879e9*1e-6/400) = 3.8 m.
        assert s == pytest.approx(expected, abs=1.5e3)

    def test_matches_profile_function(self, result):
        pipe = RCPipe()
        loads = OperatingLoads(temperature_rise_K=5.0, internal_pressure_pa=0.0,
                               lay_tension_N=20e3)
        ref = straight_pipe_axial_force(result.x_m, pipe, Seabed(axial_friction=0.5),
                                        loads, 2000.0)
        inner = slice(5, -5)
        assert np.max(np.abs(result.effective_force_N[inner] - ref[inner])) < 1.5e3


def test_fixed_ends_fully_restrained_force():
    # dT = 20 K, dp = 10 MPa, H = 50 kN, nu = 0.3:
    #   A_i = pi/4 * 0.2953^2 = 0.068487 m^2
    #   pressure term 10e6 * 0.068487 * 0.4 = 273,948 N
    #   thermal term 2.8790e9 * 1.17e-5 * 20 = 673,686 N
    #   S_fr = 50,000 - 273,948 - 673,686 = -897,634 N
    res = solve_rc_buckling(
        layout=RCLayout(route_length_m=200.0, rc_length_m=0.0, rc_spacing_m=200.0),
        loads=OperatingLoads(temperature_rise_K=20.0, internal_pressure_pa=10e6,
                             lay_tension_N=50e3),
        settings=SolverSettings(element_length_m=2.0, temperature_steps=5,
                                material="elastic"),
    )
    assert res.converged
    assert np.allclose(res.effective_force_N, -897_634.0, rtol=5e-4)


def test_dnv_allowable_hand_value():
    # t/D = 0.0143 / 0.3239 = 0.044149 ; 0.78 (0.044149 - 0.01) = 0.026636
    # sigma_h = (15 - 1) MPa * (0.3239 - 0.0143) / (2 * 0.0143) = 151.55 MPa
    # sigma_h / f_y = 151.55 / 450 = 0.33678 -> 1 + 5 * 0.33678 = 2.6839
    # alpha_h^-1.5 = 0.92^-1.5 = 1.13324
    # eps_c = 0.026636 * 2.6839 * 1.13324 = 0.081013 ; / 2.5 = 0.032405
    allow = DnvDisplacementControlled().allowable_strain(RCPipe(), OperatingLoads())
    assert allow == pytest.approx(0.032405, rel=1e-3)


def test_dnv_hoop_ratio_capped():
    # 30 MPa net: sigma_h / f_y > 0.4, so the factor is 1 + 5 * 0.4 = 3
    # eps_c / gamma = 0.026636 * 3 * 1.13324 / 2.5 = 0.036222
    loads = OperatingLoads(internal_pressure_pa=31e6, external_pressure_pa=1e6)
    allow = DnvDisplacementControlled().allowable_strain(RCPipe(), loads)
    assert allow == pytest.approx(0.036222, rel=1e-3)


def test_strain_limit_default_is_yield_strain():
    # 450e6 / 207e9 = 0.0021739
    assert StrainLimit().allowable_strain(RCPipe(), OperatingLoads()) == pytest.approx(
        0.0021739, rel=1e-4)


def test_c107_is_a_placeholder():
    with pytest.raises(NotImplementedError, match="assumed placeholder"):
        screening_criterion("c107")
    assert screening_criterion("dnv_st_f101_dcc").name == "dnv_st_f101_dcc"


@pytest.mark.parametrize("material", ["elastic", "ramberg_osgood"])
def test_tangent_matches_finite_difference(material):
    m = _Model(RCPipe(), Seabed(),
               RCLayout(route_length_m=20.0, rc_length_m=6.0, rc_spacing_m=10.0),
               OperatingLoads(), SolverSettings(element_length_m=2.0, material=material))
    rng = np.random.default_rng(0)
    d = rng.normal(size=m.ndof) * np.tile([1e-3, 0.3, 0.05], m.nn)
    _, k, *_ = m.assemble(d, 1e-4, m.k0_full)
    k = k.toarray()
    kn = np.zeros_like(k)
    h = 1e-7
    for j in range(m.ndof):
        dp, dm = d.copy(), d.copy()
        dp[j] += h
        dm[j] -= h
        kn[:, j] = (m.assemble(dp, 1e-4, m.k0_full)[0]
                    - m.assemble(dm, 1e-4, m.k0_full)[0]) / (2 * h)
    assert np.max(np.abs(k - kn)) / np.max(np.abs(k)) < 1e-4


def test_crossover_helpers_hand_values():
    # Between (25, 1.066) and (30, 0.882): 25 + 5 * 0.066 / 0.184 = 26.79 m
    assert crossover_length([20, 25, 30, 40], [1.218, 1.066, 0.882, 0.742]) == \
        pytest.approx(26.79, abs=0.01)
    assert crossover_length([20, 40], [0.9, 0.8]) is None
    assert location_switch_length([30, 40, 50], ["crown", "side_lobe", "side_lobe"]) == 35.0


def test_table_smoke_short_route():
    rows = rc_length_table(
        rc_lengths_m=(10.0, 40.0),
        cases=(("hot", 1.0, 0.6, 120.0),),
        layout=RCLayout(route_length_m=300.0, rc_spacing_m=300.0),
        criterion=StrainLimit(),
        settings=SolverSettings(element_length_m=2.0, temperature_steps=30),
    )
    assert [r["rc_length_m"] for r in rows] == [10.0, 40.0]
    for r in rows:
        assert r["converged"]
        assert r["peak_location"] in ("crown", "side_lobe")
        assert math.isfinite(r["peak_index"]) and r["peak_index"] > 0.0
        assert r["max_lateral_m"] > 0.1  # the line buckled
    md = table_markdown(rows)
    assert "| 10 |" in md and "| 40 |" in md


def test_benchmark_trend_crown_to_side_lobe():
    """Issue #5841 measure: index above 1 at 20 m, below 1 at 40 m, and the
    governing location moves from crown to side lobe (1 km route, benchmark
    case: mu_l 1.0, mu_a 0.6, dT 120 K, first-yield strain index)."""
    common = dict(seabed=Seabed(lateral_friction=1.0, axial_friction=0.6),
                  criterion=StrainLimit())
    r20 = solve_rc_buckling(layout=RCLayout(rc_length_m=20.0), **common)
    r40 = solve_rc_buckling(layout=RCLayout(rc_length_m=40.0), **common)
    assert r20.converged and r40.converged
    assert r20.peak_index > 1.0 > r40.peak_index
    assert r20.peak_location == "crown"
    assert r40.peak_location == "side_lobe"
