"""Independent validation of steady-state single-phase pipeline flow functions.

Each reference below is computed inside this file from a published equation,
not from the implementation under test. Cases, sources, tolerances and the
disagreements found are tabulated in
docs/domains/process-piping/steady-flow-validation.md.

Scope: steady, fully developed, single-phase flow. Nothing here addresses
transient flow, surge, multiphase flow or leak detection.
"""

import math

import pytest

from digitalmodel.common.hydraulics import (
    swamee_jain_friction_factor as sj_common,
)
from digitalmodel.field_development.onshore_layout import (
    darcy_weisbach_pressure_drop,
)
from digitalmodel.infrastructure.utils.pipe_friction import (
    swamee_jain_friction_factor as sj_shared,
)
from digitalmodel.process_piping.line_sizing import Flow, evaluate_line
from digitalmodel.subsea.pipeline.pressure_loss import Pressureloss
from digitalmodel.subsea.umbilicals.chemical_flow import (
    friction_factor as umbilical_friction_factor,
)

G0 = 9.80665  # standard gravity, m/s2 (3rd CGPM 1901; BIPM SI Brochure)


# --- independent references --------------------------------------------------


def colebrook(reynolds: float, relative_roughness: float) -> float:
    """Darcy f from Colebrook (1939), solved by fixed-point iteration.

    1/sqrt(f) = -2 log10(eps/(3.7 D) + 2.51/(Re sqrt(f))).
    Colebrook, C.F. (1939) J. Inst. Civil Eng. 11(4), 133-156.
    """
    x = 1 / math.sqrt(0.02)
    for _ in range(200):
        x_new = -2 * math.log10(relative_roughness / 3.7 + 2.51 * x / reynolds)
        if abs(x_new - x) < 1e-14:
            break
        x = x_new
    return 1 / x_new**2


def fully_rough(relative_roughness: float) -> float:
    """Re -> infinity limit of Colebrook: 1/sqrt(f) = -2 log10(eps/(3.7 D))."""
    return 1 / (-2 * math.log10(relative_roughness / 3.7)) ** 2


def hagen_poiseuille_pa(mu: float, length: float, q: float, d: float) -> float:
    """Exact laminar dp = 128 mu L Q / (pi D^4) for a circular tube."""
    return 128 * mu * length * q / (math.pi * d**4)


def isothermal_outlet_rk4(
    p1: float, mass_flux: float, rt: float, f: float, length: float, d: float,
    steps: int = 20_000,
) -> float:
    """Integrate dp/dx for isothermal ideal-gas flow with constant f (RK4).

    Steady 1-D momentum dp + rho v dv + f rho v^2/(2D) dx = 0 with rho = p/RT
    and G = rho v constant gives
    dp/dx = -(f G^2 RT / (2 D p)) / (1 - G^2 RT / p^2).
    Shapiro (1953), isothermal flow with friction in a constant-area duct.
    Integrated numerically, so it does not reuse the closed form under test.
    """
    b = mass_flux**2 * rt

    def slope(p):
        return -(f * b / (2 * d * p)) / (1 - b / p**2)

    h = length / steps
    p = p1
    for _ in range(steps):
        k1 = slope(p)
        k2 = slope(p + h * k1 / 2)
        k3 = slope(p + h * k2 / 2)
        k4 = slope(p + h * k3)
        p += h * (k1 + 2 * k2 + 2 * k3 + k4) / 6
    return p


# --- V1: friction factor against Colebrook over the Swamee-Jain range ---------

REYNOLDS = (5e3, 1e4, 1e5, 1e6, 1e7, 1e8)
ROUGHNESS = (1e-6, 1e-5, 1e-4, 1e-3, 1e-2)


@pytest.mark.parametrize("helper", [sj_common, sj_shared])
@pytest.mark.parametrize("reynolds", REYNOLDS)
@pytest.mark.parametrize("rr", ROUGHNESS)
def test_swamee_jain_within_3_percent_of_colebrook(helper, reynolds, rr):
    # Criterion: |f_SJ/f_CB - 1| <= 3.0 %. Measured envelope on this grid is
    # 2.83 % at Re=5e3, eps/D=1e-2; it falls below 1.3 % for Re >= 1e5.
    assert helper(reynolds, rr) == pytest.approx(colebrook(reynolds, rr), rel=0.03)


def test_swamee_jain_worst_case_on_grid_is_recorded():
    worst = max(
        abs(sj_shared(re, rr) / colebrook(re, rr) - 1)
        for re in REYNOLDS
        for rr in ROUGHNESS
    )
    assert worst == pytest.approx(0.0283, abs=5e-4)


def test_both_swamee_jain_copies_agree():
    for re in (2300.0, 5e3, 1e5, 1e8):
        for rr in (0.0, 1e-4, 1e-2):
            assert sj_common(re, rr) == sj_shared(re, rr)


# --- V2: limiting cases ------------------------------------------------------


@pytest.mark.parametrize("rr", [1e-3, 5e-3, 1e-2])
def test_fully_rough_limit(rr):
    # Re=1e8: viscous term 5.74/Re^0.9 is negligible against eps/3.7D.
    assert sj_shared(1e8, rr) == pytest.approx(fully_rough(rr), rel=1e-3)


@pytest.mark.parametrize("reynolds", [5e3, 1e4, 5e4, 1e5])
def test_umbilical_blasius_against_colebrook_smooth(reynolds):
    # Blasius (1913) f=0.3164 Re^-0.25, smooth pipe, Re <= 1e5.
    assert umbilical_friction_factor(reynolds) == pytest.approx(
        0.3164 * reynolds**-0.25, rel=1e-12
    )
    # Criterion 3 %; measured maximum 2.45 % at Re=1e4.
    assert umbilical_friction_factor(reynolds) == pytest.approx(
        colebrook(reynolds, 0.0), rel=0.03
    )


def test_laminar_onshore_is_hagen_poiseuille():
    mu, rho, d, length, q = 0.5, 900.0, 0.1, 1000.0, 1e-3
    result = darcy_weisbach_pressure_drop(q, length, d, 0.0, rho, mu)
    assert result["reynolds"] == pytest.approx(rho * 4 * q / (math.pi * d * mu))
    assert result["dp_friction_kpa"] * 1e3 == pytest.approx(
        hagen_poiseuille_pa(mu, length, q, d), rel=1e-12
    )


def test_laminar_line_sizing_with_elevation():
    # V3: elevation case. Laminar oil, 50 m uphill, NPS 4 Sch 40.
    flow = Flow("liquid", 0.002, 900.0, 0.5, 1000.0, 0.0, elevation_change_m=50.0)
    result = evaluate_line(flow, nps=4, schedule="40", velocity_limit_m_s=10)
    d = result.inner_diameter_m
    expected = hagen_poiseuille_pa(0.5, 1000.0, 0.002, d) + 900.0 * G0 * 50.0
    assert result.regime == "laminar"
    assert result.pressure_drop_pa == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("dz", [-120.0, 0.0, 35.0])
def test_onshore_elevation_sign_and_magnitude(dz):
    # Positive dz is uphill and adds rho g dz; downhill recovers head.
    rho = 850.0
    result = darcy_weisbach_pressure_drop(0.02, 5000.0, 0.1524, 4.5e-5, rho, 0.005, dz)
    assert result["dp_elevation_kpa"] * 1e3 == pytest.approx(rho * G0 * dz, abs=1e-9)
    assert result["dp_total_kpa"] == pytest.approx(
        result["dp_friction_kpa"] + result["dp_elevation_kpa"]
    )


def test_turbulent_onshore_against_colebrook_darcy_weisbach():
    # Turbulent liquid: dp with Colebrook f in Darcy-Weisbach, 3 % criterion.
    q, length, d, eps, rho, mu = 0.02, 5000.0, 0.1524, 4.5e-5, 850.0, 0.005
    v = 4 * q / (math.pi * d**2)
    re = rho * v * d / mu
    expected = colebrook(re, eps / d) * length / d * rho * v**2 / 2
    result = darcy_weisbach_pressure_drop(q, length, d, eps, rho, mu)
    assert result["dp_friction_kpa"] * 1e3 == pytest.approx(expected, rel=0.03)


# --- V4: isothermal gas ------------------------------------------------------

P1 = 5.0e6  # Pa abs
RHO1 = 40.0  # kg/m3 at inlet; RT = P1/RHO1 under constant T and Z


def _gas(q, length):
    return Flow("gas", q, RHO1, 1.1e-5, length, 4.6e-5, inlet_pressure_pa_abs=P1)


@pytest.mark.parametrize("q, length", [(0.1, 20_000.0), (0.2, 5_000.0)])
def test_isothermal_gas_against_integrated_momentum(q, length):
    result = evaluate_line(_gas(q, length), nps=6, schedule="40", velocity_limit_m_s=200)
    assert result.method == "isothermal"
    d = result.inner_diameter_m
    mass_flux = RHO1 * 4 * q / (math.pi * d**2)
    p2 = isothermal_outlet_rk4(P1, mass_flux, P1 / RHO1, result.friction_factor, length, d)
    # Criterion 1e-6 relative on outlet pressure; agreement is about 1e-14.
    assert result.outlet_pressure_pa_abs == pytest.approx(p2, rel=1e-6)


def test_gas_small_drop_limit_is_incompressible_darcy_weisbach():
    result = evaluate_line(_gas(0.01, 1000.0), nps=6, schedule="40", velocity_limit_m_s=200)
    d = result.inner_diameter_m
    v = 4 * 0.01 / (math.pi * d**2)
    assert result.method == "inlet_density"
    assert result.pressure_drop_pa / P1 < 1e-3
    assert result.pressure_drop_pa == pytest.approx(
        result.friction_factor * 1000.0 / d * RHO1 * v**2 / 2, rel=1e-12
    )


def test_gas_inlet_density_branch_underpredicts_drop_below_switch():
    """Recorded disagreement D1: inlet-density branch below dp/p1 = 0.10.

    At q=0.065 m3/s, 20 km, the branch gives dp/p1 = 0.097 and under-predicts
    the integrated isothermal drop by 5.1 %. The 10 % switch is the project's
    stated policy (line_sizing docstring), so this is reported, not changed.
    """
    q, length = 0.065, 20_000.0
    result = evaluate_line(_gas(q, length), nps=6, schedule="40", velocity_limit_m_s=200)
    assert result.method == "inlet_density"
    d = result.inner_diameter_m
    mass_flux = RHO1 * 4 * q / (math.pi * d**2)
    p2 = isothermal_outlet_rk4(P1, mass_flux, P1 / RHO1, result.friction_factor, length, d, 4000)
    deviation = result.pressure_drop_pa / (P1 - p2) - 1
    assert -0.06 < deviation < -0.04


# --- V5: subsea Pressureloss (Haaland) --------------------------------


def test_subsea_pressureloss_against_unrounded_colebrook():
    """Compare full-precision Haaland and Colebrook friction heads.

    6 in bore, 1000 ft vertical, 10 bbl/min, 10 ppg, 20 cP, eps 0.045 mm.
    Colebrook gives 6.283 m and Haaland gives 6.244 m (−0.6 %).
    """
    cfg = {"pipe_data": {
        "water_depth": 1000, "acceleration": 9.81, "Nominal_Id": 6,
        "roughness": 0.045, "mud_weight": 10, "viscosity": 20, "flow_rate": 10,
    }}
    out = Pressureloss().run(cfg)["pressure_loss"]["flow_parameters"]
    d = 6 * 0.0254
    q = 10 * 42 * 3.785411784e-3 / 60  # bbl/min -> m3/s, 1 bbl = 42 US gal
    rho = 10 * 0.45359237 / 3.785411784e-3  # ppg -> kg/m3
    mu = 20e-3
    v = q / (math.pi * d**2 / 4)
    re = rho * v * d / mu
    head = colebrook(re, 0.045e-3 / d) * (1000 * 0.3048) / d * v**2 / 2 / 9.81
    assert out["reynolds_number"] == pytest.approx(re, rel=0.01)
    assert out["friction_loss"] == pytest.approx(head, rel=0.02)
    # Independent Haaland calculation with the engineering conversion factors.
    speed = (10 * 0.1589873 / 60) / (math.pi * d**2 / 4)
    reynolds = 10 * 119.8264 * speed * d / mu
    factor = (-1.8 * math.log10((0.045e-3 / (3.7 * d))**1.11 + 6.9 / reynolds))**-2
    assert out["friction_loss"] == pytest.approx(factor * 304.8 / d * speed**2 / 19.62, abs=1e-9)
    assert head == pytest.approx(6.283, abs=1e-3)


# --- units -------------------------------------------------------------------


def test_unit_conversion_constants_match_exact_definitions():
    # Exact definitions: ft 0.3048 m, in 0.0254 m, lb 0.45359237 kg,
    # US gal 3.785411784 L, bbl 42 US gal (NIST SP 811 Appendix B).
    gal = 3.785411784e-3
    assert 0.1589873 == pytest.approx(42 * gal, rel=1e-6)  # Pressureloss bbl
    assert 119.8264 == pytest.approx(0.45359237 / gal, rel=1e-6)  # Pressureloss ppg
    # line_sizing two-phase lb/ft3 -> kg/m3 factor
    assert 16.01846337396 == pytest.approx(0.45359237 / 0.3048**3, rel=1e-12)


def test_roughness_in_millimetres_is_rejected():
    # eps=0.045 entered as metres on a 0.1524 m bore is eps/D=0.30.
    with pytest.raises(ValueError, match="relative roughness"):
        darcy_weisbach_pressure_drop(0.02, 1000.0, 0.1524, 0.045, 850.0, 0.005)
    flow = Flow("liquid", 0.01, 998.2, 1e-3, 100.0, 0.045)
    with pytest.raises(ValueError, match="relative roughness"):
        evaluate_line(flow, nps=6, schedule="40", velocity_limit_m_s=10)


def test_viscosity_in_centipoise_changes_regime():
    # mu=5 (cP entered as Pa s) gives Re 1000x lower; the result is laminar
    # and the drop is not the turbulent one. No guard can catch this; the
    # function reports the regime so the caller can see the mismatch.
    ok = darcy_weisbach_pressure_drop(0.02, 1000.0, 0.1524, 4.5e-5, 850.0, 0.005)
    wrong = darcy_weisbach_pressure_drop(0.02, 1000.0, 0.1524, 4.5e-5, 850.0, 5.0)
    assert ok["flow_regime"] == "turbulent"
    assert wrong["flow_regime"] == "laminar"
    assert wrong["reynolds"] == pytest.approx(ok["reynolds"] / 1000)


# --- boundaries --------------------------------------------------------------


@pytest.mark.parametrize("helper", [sj_common, sj_shared])
def test_laminar_switch_at_2300(helper):
    assert helper(2299.999, 1e-4) == pytest.approx(64 / 2299.999)
    assert helper(2300.0, 1e-4) == pytest.approx(
        0.25 / math.log10(1e-4 / 3.7 + 5.74 / 2300.0**0.9) ** 2
    )


@pytest.mark.parametrize("helper", [sj_common, sj_shared])
@pytest.mark.parametrize(
    "re, rr",
    [(float("nan"), 1e-4), (float("inf"), 1e-4), (0.0, 1e-4), (-1.0, 1e-4),
     (1e5, float("nan")), (1e5, -1e-4), (1e5, 1.0)],
)
def test_friction_helpers_reject_invalid(helper, re, rr):
    with pytest.raises(ValueError):
        helper(re, rr)


BASE = dict(
    rate_m3_per_s=0.02, length_m=1000.0, inner_diameter_m=0.1524,
    roughness_m=4.5e-5, density_kg_per_m3=850.0, viscosity_pa_s=0.005,
    elevation_change_m=0.0,
)


@pytest.mark.parametrize(
    "name, value",
    [("inner_diameter_m", float("nan")), ("viscosity_pa_s", float("nan")),
     ("elevation_change_m", float("nan")), ("length_m", float("inf")),
     ("density_kg_per_m3", 0.0), ("viscosity_pa_s", -1e-3),
     ("roughness_m", -1e-5), ("inner_diameter_m", 0.0), ("length_m", -1.0)],
)
def test_onshore_rejects_invalid(name, value):
    with pytest.raises(ValueError):
        darcy_weisbach_pressure_drop(**{**BASE, name: value})


def test_onshore_zero_length_has_no_friction():
    result = darcy_weisbach_pressure_drop(**{**BASE, "length_m": 0.0})
    assert result["dp_friction_kpa"] == 0.0


def test_line_sizing_relative_roughness_boundary():
    d = evaluate_line(
        Flow("liquid", 0.01, 998.2, 1e-3, 100.0, 0.0), nps=4, schedule="40",
        velocity_limit_m_s=10,
    ).inner_diameter_m
    at_limit = Flow("liquid", 0.01, 998.2, 1e-3, 100.0, 1e-2 * d)
    assert evaluate_line(at_limit, nps=4, schedule="40", velocity_limit_m_s=10)
    above = Flow("liquid", 0.01, 998.2, 1e-3, 100.0, 1.01e-2 * d)
    with pytest.raises(ValueError, match="relative roughness"):
        evaluate_line(above, nps=4, schedule="40", velocity_limit_m_s=10)


def test_line_sizing_gas_rejects_elevation_and_choking():
    elevated = Flow("gas", 0.05, RHO1, 1.1e-5, 1000.0, 4.6e-5,
                    elevation_change_m=10.0, inlet_pressure_pa_abs=P1)
    with pytest.raises(ValueError, match="horizontal"):
        evaluate_line(elevated, nps=6, schedule="40", velocity_limit_m_s=200)
    with pytest.raises(ValueError, match="chok"):
        evaluate_line(_gas(1.0, 50_000.0), nps=6, schedule="40", velocity_limit_m_s=1e3)


def test_line_sizing_rejects_reynolds_above_fit_range():
    flow = Flow("liquid", 5.0, 1000.0, 1e-6, 100.0, 0.0)
    with pytest.raises(ValueError, match="3e8"):
        evaluate_line(flow, nps=2, schedule="40", velocity_limit_m_s=1e4)
