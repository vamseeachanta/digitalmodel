"""
Review round tests for global_buckling.residual_curvature (PR #5844).

Each test reproduces one review point.  Expected values are worked by hand
in the comments; none is read from the module.
"""
import importlib.util
import math
from pathlib import Path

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
    location_switch_bracket,
    location_switch_length,
    solve_rc_buckling,
    table_markdown,
)

STUDY = Path(__file__).parents[3] / "scripts/studies/lateral_buckling_rc_table.py"


# --- 1. DNV-ST-F101 strain resistance: published case --------------------


class TestDnvPublishedCase:
    """DNV Sesam OS-F101 user manual, Fig. 5 (DNV-ST-F101 2017 basis):
    D = 600 mm, t = 28 mm, f_y = 384 MPa, alpha_h = 0.93, alpha_gw = 0.87,
    p_min - p_e = (219.7 - 100.6) bar = 11.91 MPa; DNV reports 4.186 %.

    t/D - 0.01 = 0.0466667 - 0.01 = 0.0366667
    (0.85 / 0.93)^1.5 = 0.913978^1.5 = 0.873784 ; x 0.87 = 0.760192
    eps_tilde = 0.0366667 * 0.760192 = 0.0278737
    p_b = 2/sqrt(3) * 2 * 28 / (600 - 28) * 384 = 1.154701 * 0.0979021 * 384
        = 43.4104 MPa
    alpha_p = 1 + 20/3 * (11.91 / 43.4104)^2 = 1 + 6.66667 * 0.0752764 = 1.501843
    eps_c = 0.0278737 * 1.501843 = 0.0418620   (> 0.025, so alpha_mat = 1)
    At design strain 4.55 % and gamma_eps 2.5: 2.5 * 0.0455 / 0.041862 = 2.7173
    """

    pipe = RCPipe(od_m=0.6, wt_m=0.028, smys_pa=384e6)

    @property
    def crit(self):
        return DnvDisplacementControlled(
            gamma_eps=2.5, gamma_F=1.0, gamma_c=1.0, alpha_h=0.93, alpha_gw=0.87,
            p_min_pa=21.97e6, p_e_pa=10.06e6)

    def test_strain_resistance(self):
        assert self.crit.strain_resistance(self.pipe) == pytest.approx(0.041862, rel=1e-4)

    def test_index_at_published_design_strain(self):
        idx = self.crit.index(np.array([0.0455]), self.pipe, OperatingLoads())
        assert idx[0] == pytest.approx(2.7173, rel=1e-4)

    def test_two_percent_factored_strain_fails(self):
        # 2.5 * 0.02 / 0.041862 = 1.1944 > 1 (the old linear form gave 0.697)
        idx = self.crit.index(np.array([0.02]), self.pipe, OperatingLoads())
        assert idx[0] == pytest.approx(1.1944, rel=1e-3)


def test_dnv_default_pipe_hand_value():
    # t/D - 0.01 = 0.0441494 - 0.01 = 0.0341494 ; (0.85/0.92)^1.5 = 0.888068
    # eps_tilde = 0.0303267
    # p_b = 1.154701 * 2 * 0.0143 / 0.3096 * 450 MPa = 48.0013 MPa
    #   (f_cb = min(450, 535 / 1.15 = 465.2) = 450 MPa)
    # alpha_p = 1 + 20/3 * (14 / 48.0013)^2 = 1 + 6.66667 * 0.0850644 = 1.567096
    # eps_c = 0.0303267 * 1.567096 = 0.0475249
    # allowable = eps_c / (gamma_eps gamma_F gamma_c) = 0.0475249 / (2.5 * 1.1 * 1.0)
    #           = 0.0172818
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6, fu_pa=535e6)
    assert crit.strain_resistance(RCPipe()) == pytest.approx(0.0475249, rel=1e-4)
    assert crit.allowable_strain(RCPipe(), OperatingLoads()) == pytest.approx(0.0172818, rel=1e-4)


# --- 2. Pressure inputs and guards ---------------------------------------


def test_dnv_uses_minimum_pressure_not_pressure_change():
    # 5 -> 15 MPa and 0 -> 10 MPa with 1 MPa external: net 14 and 9 MPa.
    pipe = RCPipe()
    a14 = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6).strain_resistance(pipe)
    a9 = DnvDisplacementControlled(p_min_pa=10e6, p_e_pa=1e6).strain_resistance(pipe)
    assert a14 > a9
    # Same net pressure, same resistance.
    assert DnvDisplacementControlled(p_min_pa=11e6, p_e_pa=2e6).strain_resistance(pipe) \
        == pytest.approx(DnvDisplacementControlled(p_min_pa=10e6, p_e_pa=1e6)
                         .strain_resistance(pipe), rel=1e-12)


@pytest.mark.parametrize("p_e", [1e6, 30e6])
def test_dnv_rejects_external_overpressure(p_e):
    crit = DnvDisplacementControlled(p_min_pa=0.0, p_e_pa=p_e)
    with pytest.raises(NotImplementedError, match="external overpressure"):
        crit.allowable_strain(RCPipe(), OperatingLoads())


def test_dnv_requires_pressures():
    with pytest.raises(ValueError, match="p_min_pa"):
        DnvDisplacementControlled().allowable_strain(RCPipe(), OperatingLoads())


def test_dnv_rejects_thin_wall_nonpositive_resistance():
    # t/D = 0.003 / 0.3239 = 0.00926 < 0.01: eps_tilde < 0
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6)
    with pytest.raises(ValueError, match="positive"):
        crit.allowable_strain(RCPipe(wt_m=0.003), OperatingLoads())


@pytest.mark.parametrize("kw", [dict(gamma_eps=0.0), dict(gamma_F=-1.0),
                                dict(gamma_c=float("nan")), dict(alpha_h=0.0),
                                dict(alpha_gw=float("inf")), dict(alpha_epsc=0.0),
                                dict(alpha_mat=1.5)])
def test_dnv_rejects_bad_factors(kw):
    with pytest.raises(ValueError):
        DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6, **kw)


@pytest.mark.parametrize("allow", [0.0, -0.002, float("nan"), float("inf")])
def test_strain_limit_rejects_bad_allowable(allow):
    with pytest.raises(ValueError):
        StrainLimit(allowable=allow)


def test_operating_loads_has_no_unused_external_pressure():
    with pytest.raises(TypeError):
        OperatingLoads(external_pressure_pa=1e6)


# --- 3. RC length applied equals the requested length --------------------


@pytest.mark.parametrize("length", [22.5, 25.0, 27.5, 32.5, 35.0, 37.5, 20.0, 40.0])
def test_rc_length_applied_matches_request(length):
    m = _Model(RCPipe(), Seabed(), RCLayout(rc_length_m=length), OperatingLoads(),
               SolverSettings(material="elastic"))
    le = np.diff(m.x0)
    assert le[m.k0_full != 0.0].sum() == pytest.approx(length, abs=1e-9)
    assert np.max(le) <= 1.0 + 1e-12
    # The RC ends are nodes: 500 -/+ L/2
    for end in (500.0 - 0.5 * length, 500.0 + 0.5 * length):
        assert np.min(np.abs(m.x0 - end)) < 1e-9


def test_integer_rc_ends_keep_the_uniform_mesh():
    # 20 m and 40 m (table lengths) end on whole metres: mesh unchanged.
    m = _Model(RCPipe(), Seabed(), RCLayout(rc_length_m=40.0), OperatingLoads(),
               SolverSettings(material="elastic"))
    assert np.array_equal(m.x0, np.linspace(0.0, 1000.0, 1001))


# --- 4. Intermediate states use their own loads --------------------------


def test_first_lay_step_of_straight_fixed_pipe_has_no_compression():
    # Fixed straight pipe: zero displacement; first of 5 lay steps carries
    # H / 5 = 10 kN tension, so compressive strain and index are zero.
    res = solve_rc_buckling(layout=RCLayout(rc_length_m=0.0), criterion=StrainLimit(),
                            settings=SolverSettings(material="elastic"))
    assert res.converged
    assert res.state_peak_index[0] == pytest.approx(0.0, abs=1e-12)
    # Final state: S_fr = 50 kN - 15e6*0.068488*0.4 - 2.87910e9*1.17e-5*120
    #   = 50,000 - 410,930 - 4,042,260 = -4,403,190 N; wall force adds
    #   p A_i = 1,027,325 N -> -3,375,865 N ; strain 3,375,865 / 2.87910e9
    #   = 0.00117254 ; / 0.00217391 = 0.53937
    assert res.state_peak_index[-1] == pytest.approx(0.53937, rel=1e-4)
    assert res.state_peak_index[0] < res.state_peak_index[-1]


# --- 5. Hold converges in static equilibrium -----------------------------


def test_hold_static_axial_residual_within_tolerance():
    loads = OperatingLoads(temperature_rise_K=120.0, internal_pressure_pa=0.0,
                           lay_tension_N=0.0)
    seabed = Seabed()
    pipe = RCPipe()
    res = solve_rc_buckling(
        pipe=pipe, seabed=seabed, loads=loads, criterion=StrainLimit(),
        layout=RCLayout(route_length_m=2000.0, rc_length_m=0.0,
                        rc_spacing_m=2000.0, end_condition="free"),
        settings=SolverSettings(material="elastic", stabilisation=1.0))
    assert res.converged
    u = res.axial_m
    ea_l = pipe.ea_N / 1.0
    # Interior node i: EA/l0 (2u_i - u_{i-1} - u_{i+1}) + friction
    #   friction mu_a W l0 = 0.4 * 800 * 1 = 320 N at a slipping node.
    r = ea_l * (2 * u[1:-1] - u[:-2] - u[2:])
    slip = np.abs(u[1:-1]) > 10 * seabed.axial_mobilisation_m
    r = r[slip] + 320.0 * np.sign(u[1:-1][slip])
    # tolerance: tol 1e-3 x nodal lateral friction 0.6 * 800 * 1 = 0.48 N
    assert np.max(np.abs(r)) < 0.48


# --- 6. Failed solves do not set thresholds ------------------------------


def test_thresholds_skip_unconverged_brackets():
    assert crossover_length([20, 40], [1.2, 0.7], converged=[True, False]) is None
    assert crossover_length([20, 30, 40], [1.2, 1.1, 0.7],
                            converged=[True, True, True]) == pytest.approx(32.5)
    assert location_switch_length([30, 40], ["crown", "side_lobe"],
                                  converged=[False, True]) is None
    assert location_switch_bracket([30, 35, 40], ["crown", "crown", "side_lobe"]) == (35, 40)


def test_markdown_suppresses_thresholds_of_failed_rows():
    rows = [dict(case="c", lateral_friction=1.0, axial_friction=0.6,
                 temperature_rise_K=120.0, rc_length_m=l, rc_length_applied_m=l,
                 peak_index=i, peak_location=loc, converged=False)
            for l, i, loc in ((20.0, 1.2, "crown"), (40.0, 0.7, "side_lobe"))]
    md = table_markdown(rows)
    line = [s for s in md.splitlines() if s.startswith("| c |")][0]
    assert line.count("none") == 2


def test_study_reports_the_route_it_ran(tmp_path):
    spec = importlib.util.spec_from_file_location("rc_study", STUDY)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    mod.main(["--out", str(tmp_path), "--route", "300", "--lengths", "10,40",
              "--workers", "1", "--element", "2"])
    text = (tmp_path / "rc_length_table.md").read_text()
    assert "300 m straight route" in text
    assert "1 km" not in text
