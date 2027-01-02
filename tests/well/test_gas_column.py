"""Golden cases for the real-gas static column and shut-in WHP (#7827).

Synthetic inputs from the issue. Pseudo-criticals, gas gravity and Z are pinned
at the issue's 1e-6 relative tolerance. The largest relative errors against
the rounded density and gradient are 3.0296e-05 and 3.3734e-05 respectively.
The stepwise wellhead pressure is pinned at 2e-5 relative: the workbook stops
each step at 0.1 psi, the engine converges it (#9731; see the module docstring).
"""
from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.well.tubulars.casing_design import DEFAULT_GAS_GRADIENT_PSI_FT
from digitalmodel.well.gas_column import (
    gas_density,
    gas_gradient_psi_ft,
    pressure_profile,
    pseudo_criticals,
    shut_in_wellhead_pressure,
    shut_in_wellhead_pressure_ode,
    z_factor,
)

ORDER = ("N2", "C1", "CO2", "C2", "H2S", "C3", "iC4", "nC4", "iC5", "nC5", "C6")

CASES = [
    # composition mol %, p_bh, TVD, T_bh, T_s, (Tpc', Ppc', gamma, Z, rho, G, WHP)
    ((1, 90, 2, 4, 0, 2, 0.5, 0.5, 0, 0, 0), 10000.0, 15000.0, 250.0, 60.0,
     (362.241406, 672.159491, 0.630662, 1.387722, 17.279975, 0.12, 8049.4289)),
    ((0.5, 80, 5, 6, 5, 2, 0.5, 0.5, 0.25, 0.25, 0), 15000.0, 20000.0, 300.0, 70.0,
     (379.815701, 693.133007, 0.708076, 1.721627, 21.913585, 0.152178, 11754.0172)),
    ((1, 75, 0, 10, 0, 6, 2, 3, 1, 1, 1), 6000.0, 10000.0, 200.0, 50.0,
     (418.6924, 659.007, 0.800233, 1.071875, 18.323199, 0.127244, 4610.7495)),
]


def _comp(values):
    return dict(zip(ORDER, values))


@pytest.mark.parametrize("comp,p_bh,tvd,t_bh,t_s,exp", CASES)
def test_golden_cases(comp, p_bh, tvd, t_bh, t_s, exp):
    tpc, ppc, gamma, z_exp, rho_exp, g_exp, whp_exp = exp
    pc = pseudo_criticals(_comp(comp))
    assert pc.tpc_r == pytest.approx(tpc, rel=1e-6)
    assert pc.ppc_psia == pytest.approx(ppc, rel=1e-6)
    assert pc.gamma_g == pytest.approx(gamma, rel=1e-6)
    z = z_factor(p_bh, t_bh, pc)
    assert z == pytest.approx(z_exp, rel=1e-6)
    rho = gas_density(p_bh, t_bh, z, pc.mw)
    assert rho == pytest.approx(rho_exp, rel=5e-5)
    assert gas_gradient_psi_ft(p_bh, t_bh, pc) == pytest.approx(g_exp, rel=5e-5)
    whp = shut_in_wellhead_pressure(p_bh, t_bh, t_s, tvd, _comp(comp))
    assert whp == pytest.approx(whp_exp, rel=2e-5)


def test_zero_depth_returns_bottom_hole_pressure():
    comp = _comp(CASES[0][0])
    assert shut_in_wellhead_pressure(10000.0, 250.0, 60.0, 0.0, comp) == 10000.0


def test_c7_plus_is_refused():
    comp = _comp(CASES[0][0]) | {"C7+": 1.0}
    with pytest.raises(ValueError, match="C7"):
        pseudo_criticals(comp)


def test_profile_runs_bottom_up_and_ends_at_whp():
    comp, p_bh, tvd, t_bh, t_s, _ = CASES[0]
    prof = pressure_profile(p_bh, t_bh, t_s, tvd, _comp(comp))
    assert prof[0].depth_ft == tvd and prof[0].pressure_psia == p_bh
    assert prof[-1].depth_ft == pytest.approx(0.0, abs=1e-9)
    assert prof[-1].pressure_psia == shut_in_wellhead_pressure(
        p_bh, t_bh, t_s, tvd, _comp(comp))
    assert all(a.pressure_psia > b.pressure_psia for a, b in zip(prof, prof[1:]))


def test_bottom_gradient_against_constant_used_by_casing_design():
    """Records the difference; no assertion on its size."""
    for comp, p_bh, _tvd, t_bh, _ts, _ in CASES:
        g = gas_gradient_psi_ft(p_bh, t_bh, pseudo_criticals(_comp(comp)))
        diff = g - DEFAULT_GAS_GRADIENT_PSI_FT
        assert diff == pytest.approx(g - 0.1)


def test_invalid_inputs():
    comp = _comp(CASES[0][0])
    with pytest.raises(ValueError):
        shut_in_wellhead_pressure(-1.0, 250.0, 60.0, 1000.0, comp)
    with pytest.raises(ValueError):
        shut_in_wellhead_pressure(1000.0, 250.0, 60.0, -10.0, comp)
    with pytest.raises(ValueError):
        pseudo_criticals({"C1": 0.0})
    with pytest.raises(ValueError):
        pseudo_criticals({"Ar": 1.0, "C1": 99.0})


@pytest.mark.parametrize("comp,p_bh,tvd,t_bh,t_s,exp", CASES)
def test_ode_variant_within_issue_tolerance_of_golden_whp(comp, p_bh, tvd, t_bh, t_s, exp):
    """Issue #7827: an ODE-integrated dp/dz = rho/144 may differ by up to 0.05 %."""
    whp_exp = exp[-1]
    whp = shut_in_wellhead_pressure_ode(p_bh, t_bh, t_s, tvd, _comp(comp))
    assert whp == pytest.approx(whp_exp, rel=5e-4)
    step = shut_in_wellhead_pressure(p_bh, t_bh, t_s, tvd, _comp(comp))
    assert whp == pytest.approx(step, rel=5e-4)


def test_ode_variant_zero_depth_and_invalid_inputs():
    comp = _comp(CASES[0][0])
    assert shut_in_wellhead_pressure_ode(10000.0, 250.0, 60.0, 0.0, comp) == 10000.0
    with pytest.raises(ValueError):
        shut_in_wellhead_pressure_ode(10000.0, 250.0, 60.0, -1.0, comp)
    with pytest.raises(ValueError):
        shut_in_wellhead_pressure_ode(10000.0, 250.0, 60.0, 1000.0, comp, rtol=0.0)


@pytest.mark.parametrize("comp, p_bh, tvd, t_bh, t_s, exp", CASES)
def test_z_factor_uses_the_shared_gas_pvt_hall_yarborough(comp, p_bh, tvd, t_bh, t_s, exp):
    import digitalmodel.well.gas_column as gas_column
    from digitalmodel.production_engineering.gas_pvt import z_hall_yarborough

    assert not hasattr(gas_column, "_z_hall_yarborough")
    pc = pseudo_criticals(_comp(comp))
    shared, _ = z_hall_yarborough(t_bh + 459.67, p_bh, pc.tpc_r, pc.ppc_psia)
    assert z_factor(p_bh, t_bh, pc) == shared


def test_short_steps_correct_the_initial_z_estimate():
    # Case 1, 1500 steps with the exponential iterated to 1e-10 psi per step.
    comp, p_bh, tvd, t_bh, t_s, _ = CASES[0]
    whp = shut_in_wellhead_pressure(p_bh, t_bh, t_s, tvd, _comp(comp), step_ft=10)
    assert whp == pytest.approx(8049.4861, abs=0.01)


def test_low_pressure_cannot_accept_the_seed():
    # Same converged exponential, ten isothermal 100 ft steps.
    whp = shut_in_wellhead_pressure(0.5, 60, 60, 1000, {"C1": 1})
    assert whp == pytest.approx(0.4901053, abs=1e-7)


@pytest.mark.parametrize("temperature", [float, np.uint8, np.uint16])
def test_rk4_case_one_scalar_conversions(temperature):
    # Independent midpoint extrapolation for #7827 case 1, psia.
    p = np.array(10000.0) if temperature is float else 10000.0
    result = shut_in_wellhead_pressure_ode(
        p, temperature(250), temperature(60), 15000, _comp(CASES[0][0]))
    assert p == 10000.0
    assert result == pytest.approx(8050.548555, abs=1e-5)


@pytest.mark.parametrize("composition", [{"C1": 99, "C7+": 1}, {}, {"C1": -1}])
def test_rk4_validates_composition_at_zero_depth(composition):
    with pytest.raises(ValueError):
        shut_in_wellhead_pressure_ode(10000, 250, 60, 0, composition)


@pytest.mark.parametrize("depth, step", [(50, 100), (1000, 2000)])
def test_positive_half_step_reaches_surface(depth, step):
    args = (515, 75, 70, depth, {"C1": 1})
    profile = pressure_profile(*args, step_ft=step)
    assert [p.depth_ft for p in profile] == [depth, 0]
    assert profile[-1].pressure_psia == pytest.approx(
        shut_in_wellhead_pressure_ode(*args), rel=5e-4)


@pytest.mark.parametrize("bad", [0, -999, float("nan"), float("inf")])
def test_density_requires_positive_absolute_pressure(bad):
    with pytest.raises(ValueError, match="p_psia"):
        gas_density(bad, 60, 1, 16.042)


@pytest.mark.parametrize("bad", [-459.67, -999, float("nan"), float("inf")])
def test_density_requires_positive_absolute_temperature(bad):
    with pytest.raises(ValueError, match="t_f"):
        gas_density(1000, bad, 1, 16.042)


def test_published_maximum_relative_errors():
    from digitalmodel.well import gas_column

    errors = []
    for comp, p, _, t, _, expected in CASES:
        pc = pseudo_criticals(_comp(comp))
        rho = gas_density(p, t, z_factor(p, t, pc), pc.mw)
        errors.append((abs(rho / expected[4] - 1),
                       abs(gas_gradient_psi_ft(p, t, pc) / expected[5] - 1)))
    for name, values in zip(("density", "gradient"), zip(*errors)):
        assert f"{name} {max(values):.4e}" in gas_column.__doc__


def _step_residuals(profile, tvd, t_bh, t_s, pc):
    """Relative residual of each step's fixed point p2 = p1 exp(...)."""
    import math

    n = len(profile) - 1
    dz = tvd / n
    out = []
    for a, b in zip(profile, profile[1:]):
        t_avg = 0.5 * (a.temperature_f + b.temperature_f) + 459.67
        z2 = z_factor(b.pressure_psia, b.temperature_f, pc)
        p_fix = a.pressure_psia * math.exp(
            -0.01875 * pc.gamma_g * dz / (t_avg * 0.5 * (a.z + z2)))
        out.append(abs(p_fix - b.pressure_psia) / b.pressure_psia)
    return out


@pytest.mark.parametrize("case", CASES)
def test_each_step_is_converged_not_stopped_at_0p1_psi(case):
    # Issue #9731: every step must satisfy its own exponential to 1e-12
    # relative (checked here at 1e-10), with Z taken at the returned pressure.
    comp, p_bh, tvd, t_bh, t_s, _ = case
    prof = pressure_profile(p_bh, t_bh, t_s, tvd, _comp(comp))
    assert max(_step_residuals(prof, tvd, t_bh, t_s, pseudo_criticals(_comp(comp)))) < 1e-10
    for point in prof:
        assert point.z == z_factor(point.pressure_psia, point.temperature_f,
                                   pseudo_criticals(_comp(comp)))


def test_short_column_one_converged_step_issue_9731():
    # Issue #9731 example: one step gives 957.3858 psia (RK4: 957.3836).
    prof = pressure_profile(1000, 90, 70, 2000, {"C1": 1}, step_ft=5000)
    assert [p.depth_ft for p in prof] == [2000, 0]
    assert prof[-1].pressure_psia == pytest.approx(957.3858, abs=1e-4)


def test_ten_foot_steps_match_rk4_issue_9731():
    # Issue #9731: RK4 of the same ODE, 2,000 steps, gives 8049.486133 psia.
    comp, p_bh, tvd, t_bh, t_s, _ = CASES[0]
    whp = shut_in_wellhead_pressure(p_bh, t_bh, t_s, tvd, _comp(comp), step_ft=10)
    assert whp == pytest.approx(8049.486133, abs=1e-4)


def test_step_that_does_not_converge_is_refused(monkeypatch):
    from digitalmodel.well import gas_column

    calls = iter(range(10 ** 6))
    # Z alternates between two values, so the update never settles.
    monkeypatch.setattr(gas_column, "z_factor",
                        lambda p, t, pc: 0.9 if next(calls) % 2 else 1.1)
    with pytest.raises(ValueError, match="did not converge"):
        gas_column.pressure_profile(1000, 90, 70, 2000, {"C1": 1})


def _legacy_0p1_psi_whp(p_bh, t_bh, t_s, tvd, composition, step_ft):
    """The removed stopping rule: from pass 3, an update under 0.1 psi keeps p2."""
    import math

    pc = pseudo_criticals(composition)
    z1 = z_factor(p_bh, t_bh, pc)
    p1, t1 = p_bh, t_bh
    n = max(1, round(tvd / step_ft))
    dz = tvd / n
    for i in range(1, n + 1):
        t2 = t_bh + (t_s - t_bh) * i / n
        t_avg = 0.5 * (t1 + t2) + 459.67
        p2 = 0.8 * p1
        for iteration in range(10):
            z2 = z_factor(p2, t2, pc)
            p_new = p1 * math.exp(-0.01875 * pc.gamma_g * dz / (t_avg * 0.5 * (z1 + z2)))
            if iteration >= 2 and abs(p_new - p2) < 0.1:
                break
            p2 = p_new
        else:
            z2 = z_factor(p2, t2, pc)
        p1, t1, z1 = p2, t2, z2
    return p1


@pytest.mark.parametrize("args,old,new", [
    # #9731 example: the legacy stop ends low.
    ((1000, 90, 70, 2000, {"C1": 1}, 5000), 957.384646, 957.385753),
    # Golden case 3 gas, one 10,000 ft step: the legacy stop ends high.
    ((3500, 160, 60, 10000, _comp(CASES[2][0]), 10000), 2410.969403, 2410.864808),
])
def test_legacy_stop_error_has_either_sign(args, old, new):
    from digitalmodel.well import gas_column

    assert _legacy_0p1_psi_whp(*args) == pytest.approx(old, abs=1e-6)
    assert shut_in_wellhead_pressure(*args[:5], step_ft=args[5]) == pytest.approx(new, abs=1e-6)
    doc = " ".join(gas_column.__doc__.split())
    assert "either sign" in doc
    direction = "low" if old < new else "high"
    assert f"{abs(old - new):.6f} psi {direction} ({old:.6f} against {new:.6f} psia)" in doc
    assert "loses pressure step by step" not in doc
