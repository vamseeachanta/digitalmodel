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
        = 43.41028 MPa
    alpha_p = 1 + 20/3 * (11.91 / 43.41028)^2 = 1 + 6.66667 * 0.0752728
            = 1.501819
    eps_c = 0.0278737 * 1.501819 = 0.04186125   (> 0.025, so alpha_mat = 1)
    At design strain 4.55 % and gamma_eps 2.5: 2.5 * 0.0455 / 0.04186125 = 2.71731
    """

    pipe = RCPipe(od_m=0.6, wt_m=0.028, smys_pa=384e6)

    @property
    def crit(self):
        return DnvDisplacementControlled(
            gamma_eps=2.5, gamma_F=1.0, gamma_c=1.0, alpha_h=0.93, alpha_gw=0.87,
            p_min_pa=21.97e6, p_e_pa=10.06e6)

    # Local pressure taken as sustained: 21.97 MPa inside, 10.06 MPa outside.
    loads = OperatingLoads(internal_pressure_pa=0.0,
                           as_laid_internal_pressure_pa=21.97e6,
                           external_pressure_pa=10.06e6)

    def test_strain_resistance(self):
        assert self.crit.strain_resistance(self.pipe) == pytest.approx(0.04186125, rel=1e-6)

    def test_index_at_published_design_strain(self):
        idx = self.crit.index(np.array([0.0455]), self.pipe, self.loads)
        assert idx[0] == pytest.approx(2.71731, rel=1e-5)

    def test_two_percent_factored_strain_fails(self):
        # 2.5 * 0.02 / 0.04186125 = 1.19442 > 1 (the old linear form gave 0.697)
        idx = self.crit.index(np.array([0.02]), self.pipe, self.loads)
        assert idx[0] == pytest.approx(1.19442, rel=1e-5)


def test_dnv_default_pipe_hand_value():
    # t/D - 0.01 = 0.0441494 - 0.01 = 0.0341494 ; (0.85/0.92)^1.5 = 0.888069
    # eps_tilde = 0.0341494 * 0.888069 = 0.0303270
    # p_b = 1.154701 * 2 * 0.0143 / 0.3096 * 450 MPa = 48.00063 MPa
    #   (f_cb = min(450, 535 / 1.15 = 465.2) = 450 MPa)
    # alpha_p = 1 + 20/3 * (14 / 48.00063)^2 = 1 + 6.66667 * 0.0850672 = 1.567115
    # eps_c = 0.0303270 * 1.567115 = 0.04752596
    # allowable = eps_c / (gamma_eps gamma_F gamma_c) = 0.04752596 / (2.5 * 1.1 * 1.0)
    #           = 0.01728217
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6, fu_pa=535e6)
    assert crit.strain_resistance(RCPipe()) == pytest.approx(0.04752596, rel=1e-6)
    assert crit.allowable_strain(RCPipe(), OperatingLoads(external_pressure_pa=1e6)) == pytest.approx(0.01728217, rel=1e-6)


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
        crit.allowable_strain(RCPipe(), OperatingLoads(external_pressure_pa=p_e))


def test_dnv_requires_pressures():
    with pytest.raises(ValueError, match="p_min_pa"):
        DnvDisplacementControlled().allowable_strain(RCPipe(), OperatingLoads())


# --- r3.1 D/t range of the displacement-controlled check (15 to 45) ------

OD = 0.3239


@pytest.mark.parametrize("wt", [0.003, 0.006, 0.025, OD / 45.1, OD / 14.9])
def test_dnv_rejects_d_over_t_outside_15_45(wt):
    # 0.3239/0.003 = 107.97, /0.006 = 53.98, /0.025 = 12.956; 45.1 and 14.9
    # sit just outside the bounds.  The r3 code gave indices 0.42244 (6 mm)
    # and 0.04510 (25 mm) for 0.1 % strain.
    crit = DnvDisplacementControlled(p_min_pa=5e6, p_e_pa=0.0)
    loads = OperatingLoads(internal_pressure_pa=5e6)
    pipe = RCPipe(wt_m=wt)
    with pytest.raises(ValueError, match="D/t"):
        crit.strain_resistance(pipe)
    with pytest.raises(ValueError, match="D/t"):
        crit.index([0.001], pipe, loads)


def test_dnv_accepts_d_over_t_boundaries():
    # D/t = 45: t/D - 0.01 = 0.0222222 - 0.01 = 0.0122222
    #   eps_tilde = 0.0122222 * 0.888069 = 0.01085418
    #   p_b = 1.154701 * 2/44 * 450 MPa = 23.61887 MPa
    #   alpha_p = 1 + 20/3 * (14/23.61887)^2 = 1 + 6.66667 * 0.351348 = 3.342320
    #   eps_c = 0.01085418 * 3.342320 = 0.03627813 (> 0.025: alpha_mat = 1)
    # D/t = 15: t/D - 0.01 = 0.0566667 ; eps_tilde = 0.05032391
    #   p_b = 1.154701 * 2/14 * 450 MPa = 74.23075 MPa
    #   alpha_p = 1 + 6.66667 * (14/74.23075)^2 = 1 + 6.66667 * 0.0355704 = 1.237136
    #   eps_c = 0.05032390 * 1.237136 = 0.06225750
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6)
    assert crit.strain_resistance(RCPipe(wt_m=OD / 45)) == pytest.approx(0.03627813, rel=1e-6)
    assert crit.strain_resistance(RCPipe(wt_m=OD / 15)) == pytest.approx(0.06225750, rel=1e-6)


# --- r3.2 public DNV scoring checks the loads ----------------------------


def test_dnv_index_rejects_external_pressure_not_in_loads():
    # r3 gave allowable 0.00839658 and index 0.17183 with p_e_pa = 0 while the
    # loads carry 15 MPa outside; both public paths must now raise.
    pipe = RCPipe(wt_m=0.0072)
    loads = OperatingLoads(internal_pressure_pa=0.0, as_laid_internal_pressure_pa=15e6,
                           external_pressure_pa=15e6)
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=0.0, alpha_gw=0.6)
    with pytest.raises(ValueError, match="external_pressure_pa"):
        crit.allowable_strain(pipe, loads)
    with pytest.raises(ValueError, match="external_pressure_pa"):
        crit.index([0.0014427449], pipe, loads)


def test_dnv_index_rejects_p_min_above_operating_pressure():
    loads = OperatingLoads(internal_pressure_pa=5e6, external_pressure_pa=1e6)
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6)
    with pytest.raises(ValueError, match="p_min_pa"):
        crit.allowable_strain(RCPipe(), loads)
    with pytest.raises(ValueError, match="p_min_pa"):
        crit.index([0.001], RCPipe(), loads)


def test_dnv_index_takes_external_pressure_from_loads():
    # Equal 15 MPa pressures, t 7.2 mm, alpha_gw 0.6: alpha_p = 1,
    # eps_tilde = (0.0072/0.3239 - 0.01) 0.888069 0.6 = 0.00651617,
    # alpha_mat 0.6: eps_c = 0.00390970 ; allowable = /2.75 = 0.00142171
    # index at 0.0014427449 = 1.01480
    pipe = RCPipe(wt_m=0.0072)
    loads = OperatingLoads(internal_pressure_pa=0.0, as_laid_internal_pressure_pa=15e6,
                           external_pressure_pa=15e6)
    for pe in (None, 15e6):
        crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=pe, alpha_gw=0.6)
        assert crit.allowable_strain(pipe, loads) == pytest.approx(0.00142171, rel=1e-5)
        assert crit.index([0.0014427449], pipe, loads)[0] == pytest.approx(1.01480, rel=1e-5)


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
    # The straight state balances the loads but is laterally unstable at full load.
    assert res.static_residual_N < res.tol_force_N
    assert not res.converged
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
                 temperature_rise_K=120.0, rc_length_m=ln, rc_length_applied_m=ln,
                 peak_index=i, peak_location=loc, converged=False)
            for ln, i, loc in ((20.0, 1.2, "crown"), (40.0, 0.7, "side_lobe"))]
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


# --- Round 3, point 1: the wall strain carries p_i A_i - p_e A_o ----------


def test_equal_internal_and_external_pressure_act_on_the_wall():
    # Fixed straight line, 15 MPa inside and outside throughout (dp_i = 0),
    # dT 120 K, H 50 kN, t = 7.2 mm.
    # A_s = pi/4 (0.3239^2 - 0.3095^2) = 0.00716358 m^2 ; EA = 1.482862e9 N
    # effective-force strain: 1.17e-5 * 120 - 50,000 / 1.482862e9
    #   = 0.001404 - 0.0000337189 = 0.0013702811 (compression)
    # wall: p A_i - p A_o = -p A_s -> + 15e6 / 207e9 = 0.0000724638
    # strain = 0.0014427449
    # eps_tilde = (0.0072/0.3239 - 0.01)(0.85/0.92)^1.5 0.6 = 0.00651617;
    # alpha_p = 1 (net 0); alpha_mat 0.6 -> eps_c = 0.00390970 ;
    # allowable = 0.00390970 / 2.75 = 0.00142171 ; index = 1.01480
    # (without the wall term: 0.0013702811 / 0.00142171 = 0.96383)
    p = RCPipe(wt_m=0.0072)
    res = solve_rc_buckling(
        pipe=p, layout=RCLayout(rc_length_m=0.0),
        loads=OperatingLoads(internal_pressure_pa=0.0,
                             as_laid_internal_pressure_pa=15e6,
                             external_pressure_pa=15e6),
        criterion=DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=15e6, alpha_gw=0.6))
    # The wall quantities below describe the unstable straight equilibrium.
    assert res.static_residual_N < res.tol_force_N
    assert not res.converged
    assert res.allowable_strain == pytest.approx(0.00142171, rel=1e-5)
    assert float(res.strain.max()) == pytest.approx(0.0014427449, rel=1e-6)
    assert res.peak_index == pytest.approx(1.01480, rel=1e-5)


def test_external_pressure_reduces_wall_tension():
    # Default pipe, fixed straight, dp_i 15 MPa from zero as laid, p_e 1 MPa:
    # p_e A_o = 1e6 * pi/4 * 0.3239^2 = 82,397 N -> 82,397 / 2.879103e9
    #   = 0.000028619 more compression than with p_e = 0.
    kw = dict(layout=RCLayout(rc_length_m=0.0), criterion=StrainLimit(),
              settings=SolverSettings(material="elastic"))
    a = solve_rc_buckling(loads=OperatingLoads(), **kw)
    b = solve_rc_buckling(loads=OperatingLoads(external_pressure_pa=1e6), **kw)
    assert float(b.strain.max() - a.strain.max()) == pytest.approx(0.000028619, rel=1e-4)


def test_criterion_external_pressure_must_match_loads():
    with pytest.raises(ValueError, match="external"):
        solve_rc_buckling(
            layout=RCLayout(rc_length_m=0.0),
            loads=OperatingLoads(external_pressure_pa=0.0),
            criterion=DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6))


def test_minimum_pressure_above_operating_pressure_rejected():
    # p_min 15 MPa but the line operates at 0 + 10 MPa.
    with pytest.raises(ValueError, match="p_min_pa"):
        solve_rc_buckling(
            layout=RCLayout(rc_length_m=0.0),
            loads=OperatingLoads(internal_pressure_pa=10e6),
            criterion=DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=0.0))


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -1.0])
@pytest.mark.parametrize("name", ["as_laid_internal_pressure_pa", "external_pressure_pa"])
def test_operating_loads_rejects_bad_pressures(name, bad):
    with pytest.raises(ValueError):
        OperatingLoads(**{name: bad})


# --- Round 3, point 2: each state uses the pressure it can sustain --------


def _lay_history(pmin):
    return solve_rc_buckling(
        pipe=RCPipe(wt_m=0.0081), layout=RCLayout(rc_radius_m=80.0),
        settings=SolverSettings(material="elastic"),
        criterion=DnvDisplacementControlled(p_min_pa=pmin, p_e_pa=0.0, alpha_gw=0.6),
    ).state_peak_index


def test_lay_state_does_not_borrow_operating_pressure():
    # Zero as-laid and external pressure, 0 -> 15 MPa ramp.  At lay the
    # sustained pressure is 0: eps_tilde = (0.0081/0.3239 - 0.01) 0.888069 0.6
    # = 0.00799676 ; alpha_mat 0.6 -> eps_c 0.00479805 ; allowable
    # 0.00174475.  Lay strain ~ 0.00197305 -> index ~ 1.13085 (0.21915 with
    # the 15 MPa allowable 0.00900322).
    h15, h0 = _lay_history(15e6), _lay_history(0.0)
    assert h15[4] == pytest.approx(h0[4], rel=1e-12)
    assert h15[4] == pytest.approx(1.13085, rel=2e-3)
    # First pressure step (1.5 MPa): p_b = 1.154701 * 2 * 0.0081 / 0.3158 * 450
    # = 26.6553 MPa ; alpha_p = 1 + 20/3 (1.5/26.6553)^2 = 1.021111 ;
    # eps_c = 0.6 * 1.021111 * 0.00799676 = 0.00489934 ; allowable 0.00178158;
    # the reviewer's 1.0562 (0.2090 with the 15 MPa allowable).
    assert h15[5] == pytest.approx(1.0562, rel=2e-3)
    assert h15[5] < h0[5]


def test_external_overpressure_states_are_unavailable():
    # p_e 1 MPa, as-laid 0:
    # lay states (p_i 0 < p_e) are external overpressure: NaN.
    # Pressure step 1 has p_i = 1.5 MPa >= p_e: scored.
    res = solve_rc_buckling(
        layout=RCLayout(rc_length_m=0.0),
        loads=OperatingLoads(external_pressure_pa=1e6),
        settings=SolverSettings(material="elastic"),
        criterion=DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=1e6))
    lay = SolverSettings().lay_steps
    assert all(math.isnan(v) for v in res.state_peak_index[:lay])
    assert all(math.isfinite(v) for v in res.state_peak_index[lay:])
    assert math.isfinite(res.peak_index)


# --- r3 note: the Newton step limiter must pick rotations ----------------


@pytest.mark.parametrize("end", ["fixed", "free"])
def test_step_limiter_selects_rotation_dofs(end):
    # DOF order per node is (u, v, theta).  Fixed ends remove DOFs 0 and 1,
    # so the free vector starts 2, 3, 4 and dd[2::3] (the r3 code) took the
    # lateral DOFs 4, 7, ...; free ends remove DOF 1 and dd[2::3] took the
    # axial DOFs 3, 6, ....  Every node's rotation stays free.
    m = _Model(RCPipe(), Seabed(), RCLayout(rc_length_m=40.0, end_condition=end),
               OperatingLoads(), SolverSettings())
    np.testing.assert_array_equal(m.free[m.free_rot], np.arange(2, m.ndof, 3))
    assert not np.array_equal(m.free[2::3], np.arange(2, m.ndof, 3))


# --- r4 finding 1: at_state must check the stored external pressure ------


def test_at_state_rejects_stale_external_pressure():
    # p_e_pa = 0 against an actual 15 MPa state used to give net 15 MPa,
    # alpha_p 3.687 and eps_c 0.02309059 (index 0.17183 at the r2.1 strain).
    pipe = RCPipe(wt_m=0.0072)
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=0.0, alpha_gw=0.6)
    with pytest.raises(ValueError, match="p_e_pa"):
        crit.at_state(15e6, 15e6)
    with pytest.raises(ValueError, match="p_e_pa"):
        crit.at_state(0.0, 1e6)


@pytest.mark.parametrize("p_e", [None, 15e6])
def test_at_state_omitted_or_matching_external_pressure(p_e):
    # D/t = 0.3239 / 0.0072 = 44.9861; net p 0 gives alpha_p 1;
    # eps_tilde = (1/44.9861 - 0.01)(0.85/0.92)^1.5 x 0.6 = 0.0065162,
    # below 1.5 %, so alpha_mat 0.6 and eps_c = 0.0039097.
    # Index at the r2.1 strain 0.0014427449: 2.75 x it / eps_c = 1.01480.
    pipe = RCPipe(wt_m=0.0072)
    crit = DnvDisplacementControlled(p_min_pa=15e6, p_e_pa=p_e, alpha_gw=0.6)
    s = crit.at_state(15e6, 15e6)
    assert s.p_e_pa == 15e6 and s.p_min_pa == 15e6
    cap = s.strain_resistance(pipe)
    assert cap == pytest.approx(0.00390970, rel=1e-5)
    assert 2.75 * 0.0014427449 / cap == pytest.approx(1.01480, rel=1e-5)


def test_at_state_lay_external_overpressure_unavailable_when_p_e_omitted():
    # p_i 0 < p_e 1 MPa: external overpressure, no index.
    crit = DnvDisplacementControlled(p_min_pa=15e6, alpha_gw=0.6)
    assert crit.at_state(0.0, 1e6) is None
    # The operating-minimum cap stays separate: p_min is capped at p_i.
    assert crit.at_state(5e6, 1e6).p_min_pa == 5e6


# --- r5 finding 1: an unknown state pressure must not earn a pass ---------


@pytest.mark.parametrize("p_i, p_e", [
    (float("nan"), 0.0), (0.0, float("nan")), (float("inf"), 0.0),
    (-1.0, 0.0), (0.0, -1.0)])
def test_at_state_rejects_nonfinite_or_negative_pressure(p_i, p_e):
    # min(15e6, nan) keeps 15e6: before the fix a NaN internal pressure
    # credited the full 15 MPa (capacity 0.02475886, index 0.21915).
    crit = DnvDisplacementControlled(p_min_pa=15e6, alpha_gw=0.6)
    with pytest.raises(ValueError, match="p_(in|ex)ternal_pa"):
        crit.at_state(p_i, p_e)


def test_at_state_known_lay_pressure_scores_without_benefit():
    # 8.1 mm, p_i = p_e = 0: D/t = 0.3239/0.0081 = 39.98765 ;
    # eps_tilde = (0.0081/0.3239 - 0.01) 0.888069 0.6 = 0.00799676 ;
    # alpha_mat 0.6 -> eps_c 0.00479805 ; index 2.75 x 0.001973049 /
    # 0.00479805 = 1.13086.
    pipe = RCPipe(wt_m=0.0081)
    s = DnvDisplacementControlled(p_min_pa=15e6, alpha_gw=0.6).at_state(0.0, 0.0)
    assert s.p_min_pa == 0.0
    assert s.strain_resistance(pipe) == pytest.approx(0.00479805, rel=1e-5)
    idx = s.index([0.001973049], pipe, OperatingLoads())[0]
    assert idx == pytest.approx(1.130855, rel=1e-5)
