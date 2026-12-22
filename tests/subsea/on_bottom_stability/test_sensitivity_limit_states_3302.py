"""On-bottom stability: hand-calculated chain, sensitivity, limit states (#3302).

Comparator class: ``closed-form``. Every expected value below is arithmetic
written out in this file from the equations the module states it implements
(clauses 1.5 and 2.3 for submerged weight, clause 3.6.4 Eqs. (3.40)-(3.41)
for peak loads, clause 3.6.2 Eqs. (3.38)-(3.39) for acceptance). No value is
taken from module output, and no value is a DNV-RP-F109 table entry.

Synthetic inputs, not qualified design data:

* ``C_H = 1.5`` and ``C_Z = 0.9`` are explicit peak-coefficient inputs chosen
  for arithmetic. They are not Table 3-9 or Table 3-10 values.
* ``gamma_SC = 1.0`` is unfactored; the factor of 1.5 used in one test is a
  synthetic multiplier, not a clause 3.6.3 Table 3-5 to 3-8 selection.
* ``mu = 0.6`` is a synthetic friction coefficient.

What this file does not establish: coefficient selection, the generalised
and dynamic methods (clause 3.5), or agreement with an external published
worked example. Those remain open on the issue.
"""

from __future__ import annotations

import math
from dataclasses import replace

import pytest

from digitalmodel.subsea.on_bottom_stability import e305_simplified as e305
from digitalmodel.subsea.on_bottom_stability import simplified
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    absolute_peak_loads,
    absolute_stability_check,
    absolute_stability_margin,
    submerged_weight_per_meter,
)

G = 9.81  # clause 1.5, as used by the module

# Hand case: 12.75 in steel line pipe (0.3239 m OD, 0.0159 m wall), 50 mm
# concrete weight coat, empty (installation phase), seawater 1025 kg/m3.
PIPE = {
    "D_outer_m": 0.3239,
    "t_wall_m": 0.0159,
    "rho_steel_kg_m3": 7850.0,
    "rho_coat_kg_m3": 3040.0,
    "t_coat_m": 0.050,
    "rho_contents_kg_m3": 0.0,
    "rho_w_kg_m3": 1025.0,
}
WAVE = {"U_extreme_m_s": 1.2, "T_extreme_s": 10.0, "V_extreme_m_s": 0.3}
C_H, C_Z, MU, GAMMA = 1.5, 0.9, 0.6, 1.0

# --- Hand arithmetic (independent of the module) -------------------------
# Bore         Di = 0.3239 - 2(0.0159)          = 0.2921 m
# Coated OD    Dc = 0.3239 + 2(0.050)           = 0.4239 m
# Steel area   pi/4 (0.3239^2 - 0.2921^2)       = 0.015385 m2
# Coat area    pi/4 (0.4239^2 - 0.3239^2)       = 0.058732 m2
# Bore area    pi/4 (0.2921^2)                  = 0.067012 m2
# Displaced    pi/4 (0.4239^2)                  = 0.141129 m2
# Mass/m       steel 0.015385 x 7850            = 120.772 kg/m
#              coat  0.058732 x 3040            = 178.546 kg/m
#              buoyancy 0.141129 x 1025         = 144.657 kg/m
# Ws (empty)   (120.772 + 178.546 - 144.657) g  = 1517.22 N/m
# Ws (flooded) + 0.067012 x 1025 x g            = 2191.04 N/m
# q            0.5 x 1025 x 0.4239 x (1.2+0.3)^2 = 488.810 N/m
# F_H          1.5 q                            = 733.215 N/m
# F_Z          0.9 q                            = 439.929 N/m
# KC           1.2 x 10 / 0.4239                = 28.3086;  M = 0.3/1.2 = 0.25
# eta_h        (733.215 + 0.6 x 439.929)/(0.6 x 1517.22) = 1.09539 (fails)
# eta_z        439.929 / 1517.22                = 0.28996
# W_required   (733.215 + 0.6 x 439.929)/0.6    = 1661.95 N/m
# eta_h flooded  (same demand)/(0.6 x 2191.04)  = 0.75852 (passes)
HAND = {
    "W_empty": 1517.22,
    "W_flooded": 2191.04,
    "q": 488.810,
    "F_H": 733.215,
    "F_Z": 439.929,
    "KC": 28.3086,
    "M": 0.25,
    "eta_h": 1.09539,
    "eta_z": 0.28996,
    "W_required": 1661.95,
    "eta_h_flooded": 0.75852,
}
REL = 1e-5  # hand values are rounded to six significant figures


def _coated_od(pipe: dict) -> float:
    return pipe["D_outer_m"] + 2.0 * pipe["t_coat_m"]


def _chain(pipe: dict | None = None, wave: dict | None = None, *, c_h: float = C_H,
           c_z: float = C_Z, mu: float = MU, gamma: float = GAMMA,
           reduction: float = 1.0):
    """Weight -> peak loads -> acceptance through the public functions only."""
    pipe = PIPE if pipe is None else pipe
    wave = WAVE if wave is None else wave
    weight = submerged_weight_per_meter(**pipe)
    loads = absolute_peak_loads(
        pipe["rho_w_kg_m3"], _coated_od(pipe), wave["U_extreme_m_s"],
        wave["T_extreme_s"], wave["V_extreme_m_s"], c_h, c_z, reduction, reduction,
    )
    check = absolute_stability_check(weight, loads.horizontal_N_m, loads.lift_N_m, mu, gamma)
    return weight, loads, check


# --- 1. Independent worked example ---------------------------------------

def test_hand_worked_example_reproduces_every_intermediate():
    weight, loads, check = _chain()
    d = check.details
    assert weight == pytest.approx(HAND["W_empty"], rel=REL)
    assert loads.dynamic_pressure_N_m == pytest.approx(HAND["q"], rel=REL)
    assert loads.horizontal_N_m == pytest.approx(HAND["F_H"], rel=REL)
    assert loads.lift_N_m == pytest.approx(HAND["F_Z"], rel=REL)
    assert loads.KC_extreme == pytest.approx(HAND["KC"], rel=REL)
    assert loads.current_ratio == pytest.approx(HAND["M"], rel=REL)
    assert d["lateral_utilisation"] == pytest.approx(HAND["eta_h"], rel=REL)
    assert d["vertical_utilisation"] == pytest.approx(HAND["eta_z"], rel=REL)
    assert d["required_lateral_weight_N_m"] == pytest.approx(HAND["W_required"], rel=REL)
    assert check.is_stable is False
    assert d["governing_check"] == "absolute_lateral"


def test_flooded_phase_passes_where_empty_phase_fails():
    """Negative control: the phase choice alone flips the verdict."""
    flooded = dict(PIPE, rho_contents_kg_m3=PIPE["rho_w_kg_m3"])
    weight, _, check = _chain(flooded)
    assert weight == pytest.approx(HAND["W_flooded"], rel=REL)
    assert check.details["lateral_utilisation"] == pytest.approx(
        HAND["eta_h_flooded"], rel=REL)
    assert check.is_stable is True
    assert _chain()[2].is_stable is False


# --- Same pipe, independent checks of the two simplified interfaces ------

# Synthetic Morison inputs Cd = 1.5, Cl = 0.9 and Cm = 0 isolate drag and lift.
# |0.3 + 1.2 cos(theta)| <= 1.5, with equality at theta = 0, so the simultaneous
# maximum is known without sampling. At that phase the forces equal HAND above.
# Exact demand = 0.5 * 1025 * 0.4239 * 1.5^2 * (1.5/0.6 + 0.9) N/m.
PEAK_WEIGHT = 1661.9529375
REGULAR_WAVE = e305.Case(
    role="extreme_wave", wave_velocity_m_s=1.2, current_m_s=0.3, period_s=10.0,
    R=1.0, Fw=1.0, cd=1.5, cm=0.0, cl=0.9, mu=0.6,
    target_safety_factor=1.0, gamma_st=1.0, reduction_application="wave_velocity",
)


@pytest.mark.parametrize("contents,weight,eta,passes", [
    (0.0, HAND["W_empty"], HAND["eta_h"], False),
    (1025.0, HAND["W_flooded"], HAND["eta_h_flooded"], True),
])
def test_simplified_peak_and_e305_phase_search_by_hand(contents, weight, eta, passes):
    simple = simplified.submerged_weight(
        0.3239, 0.0159, 0.050, 7850.0, 3040.0, contents, 1025.0,
    )
    assert simple.ws_n_per_m == pytest.approx(weight, rel=REL)
    loads = simplified.hydrodynamic_loads(0.4239, 1.5, 0.0, 1025.0, 1.5, 0.0, 0.9)
    assert loads.total_horizontal_n_per_m == pytest.approx(HAND["F_H"], rel=REL)
    assert loads.lift_n_per_m == pytest.approx(HAND["F_Z"], rel=REL)
    peak = simplified.check_lateral_stability(
        simple.ws_n_per_m / 1000, loads.total_horizontal_n_per_m / 1000,
        loads.lift_n_per_m / 1000, MU, GAMMA,
    )
    assert peak.required_weight_n_per_m == pytest.approx(PEAK_WEIGHT, abs=1e-9)
    assert peak.utilization == pytest.approx(eta, rel=REL)
    assert peak.is_stable is passes

    pipe = e305.Pipe(
        steel_od_m=0.3239, wall_m=0.0159, steel_density_kg_m3=7850.0,
        concrete_m=0.050, concrete_density_kg_m3=3040.0,
        water_density_kg_m3=1025.0, contents_density_kg_m3=contents,
        corrosion_allowance_m=0.0, corrosion_coating_m=0.0, corrosion_coating_density_kg_m3=0.0,
        absorption_mass_fraction=0.0, marine_growth_m=0.0, marine_growth_density_kg_m3=0.0,
        field_joint_fraction=0.0, field_joint_m=0.0, field_joint_density_kg_m3=0.0,
        added_mass_kg_m=0.0,
    )
    build = e305.weight_build_up(pipe, g=G)
    assert build.submerged_weight_n_m == pytest.approx(weight, rel=REL)
    result = e305.evaluate_case(
        REGULAR_WAVE, diameter_m=build.hydrodynamic_diameter_m,
        rho_water_kg_m3=pipe.water_density_kg_m3, available_weight_n_m=build.submerged_weight_n_m,
    )
    assert result.required_weight_n_m == pytest.approx(PEAK_WEIGHT, abs=1e-9)
    assert result.utilization == pytest.approx(eta, rel=REL)
    assert result.demand_pass is passes
    assert result.qualified is False


@pytest.mark.parametrize("factor,passes", [(1.0, True), (1.00004, False)])
def test_simplified_and_e305_at_required_weight(factor, passes):
    # At the unfactored limit, multiplying demand by k gives utilisation k.
    peak = simplified.lateral_stability_check(
        PEAK_WEIGHT, 733.21453125, 439.92871875, MU, factor,
    )
    wave = e305.evaluate_case(
        replace(REGULAR_WAVE, target_safety_factor=factor),
        diameter_m=0.4239, rho_water_kg_m3=1025.0, available_weight_n_m=PEAK_WEIGHT,
    )
    assert peak.utilization == pytest.approx(factor, abs=1e-12)
    assert wave.utilization == pytest.approx(factor, abs=1e-12)
    assert peak.is_stable is passes
    assert wave.demand_pass is passes


# --- 2. Limit state: the inverse lands exactly on utilisation 1 ----------

def test_required_weight_is_the_limit_state():
    weight, loads, _ = _chain()
    margin = absolute_stability_margin(weight, loads.horizontal_N_m, loads.lift_N_m, MU, GAMMA)
    assert margin.required_weight_N_m == pytest.approx(HAND["W_required"], rel=REL)
    assert margin.weight_margin_N_m == pytest.approx(
        HAND["W_empty"] - HAND["W_required"], rel=1e-4)
    at_limit = absolute_stability_check(
        margin.required_weight_N_m, loads.horizontal_N_m, loads.lift_N_m, MU, GAMMA)
    assert at_limit.utilisation == pytest.approx(1.0, abs=1e-12)
    assert at_limit.is_stable is True
    below = absolute_stability_check(
        margin.required_weight_N_m * (1 - 1e-6), loads.horizontal_N_m, loads.lift_N_m, MU, GAMMA)
    assert below.is_stable is False


def test_coating_thickness_found_by_bisection_meets_the_limit_state():
    """Size the concrete coat so the chain sits on eta = 1; verify both ways.

    Thickening a 3040 kg/m3 coat adds weight faster than it adds load (see
    the critical-density test), so utilisation falls monotonically and the
    root is unique on [0.050, 0.150] m.
    """
    def eta(tc: float) -> float:
        return _chain(dict(PIPE, t_coat_m=tc))[2].utilisation

    lo, hi = 0.050, 0.150
    assert eta(lo) > 1.0 > eta(hi)
    for _ in range(80):
        mid = 0.5 * (lo + hi)
        lo, hi = (mid, hi) if eta(mid) > 1.0 else (lo, mid)
    tc = hi
    weight, loads, check = _chain(dict(PIPE, t_coat_m=tc))
    assert check.utilisation == pytest.approx(1.0, abs=1e-9)
    assert check.is_stable is True
    # Hand closure at the root: mu Ws = F_H + mu F_Z.
    assert MU * weight == pytest.approx(loads.horizontal_N_m + MU * loads.lift_N_m, rel=1e-9)


# --- 3. Sensitivity: closed-form exponents and signs ---------------------

@pytest.mark.parametrize("k", [0.5, 1.5, 2.0])
def test_utilisation_scales_with_square_of_velocity_sum(k):
    """q is proportional to (U + V)^2 with KC-independent coefficients held."""
    base = _chain()[2].utilisation
    scaled = dict(WAVE, U_extreme_m_s=k * WAVE["U_extreme_m_s"],
                  V_extreme_m_s=k * WAVE["V_extreme_m_s"])
    assert _chain(wave=scaled)[2].utilisation == pytest.approx(k**2 * base, rel=1e-12)


def test_utilisation_is_linear_in_factor_and_reduction():
    base = _chain()[2].utilisation
    assert _chain(gamma=1.5)[2].utilisation == pytest.approx(1.5 * base, rel=1e-12)
    assert _chain(reduction=0.7)[2].utilisation == pytest.approx(0.7 * base, rel=1e-12)


def test_friction_sensitivity_matches_closed_form():
    """eta_h = gamma (C_H / mu + C_Z) q / Ws: falls with mu, never below eta_z."""
    q, w = HAND["q"], HAND["W_empty"]
    for mu in (0.2, 0.4, 0.6, 0.8, 1.0):
        expected = GAMMA * (C_H / mu + C_Z) * q / w
        assert _chain(mu=mu)[2].details["lateral_utilisation"] == pytest.approx(
            expected, rel=REL)
    etas = [_chain(mu=mu)[2].utilisation for mu in (0.2, 0.4, 0.6, 0.8, 1.0)]
    assert etas == sorted(etas, reverse=True)


@pytest.mark.parametrize("mu", [0.1, 0.6, 2.0])
@pytest.mark.parametrize("c_h,c_z", [(0.0, 0.9), (1.5, 0.9), (1.5, 3.0)])
def test_lateral_never_below_uplift_without_passive_resistance(mu, c_h, c_z):
    """Invariant: with p = 0, eta_h - eta_z = gamma F_H / (mu Ws) >= 0."""
    _, loads, check = _chain(c_h=c_h, c_z=c_z, mu=mu)
    d = check.details
    gap = GAMMA * loads.horizontal_N_m / (mu * d["W_s_N_m"])
    assert d["lateral_utilisation"] - d["vertical_utilisation"] == pytest.approx(
        gap, rel=1e-9, abs=1e-12)
    assert d["lateral_utilisation"] >= d["vertical_utilisation"]


def _critical_coat_density(pipe: dict) -> float:
    """Coat density at which d(eta)/d(t_coat) = 0 (derived here).

    eta is proportional to Dc / Ws. d ln Dc / dt = 2 / Dc; the coat adds
    pi Dc (rho_c - rho_w) g per metre of thickness to Ws. Setting the two
    logarithmic derivatives equal gives rho_c* = rho_w + Ws / (2 g A_c),
    with A_c = pi Dc^2 / 4 the displaced area.
    """
    dc = _coated_od(pipe)
    area = math.pi / 4.0 * dc**2
    return pipe["rho_w_kg_m3"] + submerged_weight_per_meter(**pipe) / (2.0 * G * area)


def test_critical_coat_density_hand_value():
    # Ws / (2 g A_c) = 1517.22 / (2 x 9.81 x 0.141129) = 547.94 kg/m3
    assert _critical_coat_density(PIPE) == pytest.approx(1572.94, rel=REL)


@pytest.mark.parametrize("rho_coat,direction", [(1300.0, +1), (3040.0, -1)])
def test_extra_coating_helps_only_above_critical_density(rho_coat, direction):
    """Negative control: a light coat (below rho_c*) makes stability worse.

    The base 50 mm coat keeps the 3040 kg/m3 ballast; one more millimetre is
    added with the trial density by superposing a thin outer layer, so the
    derivative is evaluated at the base geometry.
    """
    base_pipe = dict(PIPE)
    rho_star = _critical_coat_density(base_pipe)
    assert (rho_coat > rho_star) == (direction < 0)

    dt = 1e-6
    w0, loads0, c0 = _chain(base_pipe)
    dc0 = _coated_od(base_pipe)
    # Thin outer layer of the trial density: area pi Dc dt, net (rho - rho_w) g.
    w1 = w0 + math.pi * dc0 * dt * (rho_coat - base_pipe["rho_w_kg_m3"]) * G
    loads1 = absolute_peak_loads(
        base_pipe["rho_w_kg_m3"], dc0 + 2 * dt, WAVE["U_extreme_m_s"],
        WAVE["T_extreme_s"], WAVE["V_extreme_m_s"], C_H, C_Z, 1.0, 1.0)
    c1 = absolute_stability_check(w1, loads1.horizontal_N_m, loads1.lift_N_m, MU, GAMMA)
    slope = (c1.utilisation - c0.utilisation) / dt
    # Closed-form slope: eta (2 / Dc - pi Dc (rho - rho_w) g / Ws).
    expected = c0.utilisation * (
        2.0 / dc0 - math.pi * dc0 * (rho_coat - base_pipe["rho_w_kg_m3"]) * G / w0)
    assert math.copysign(1, slope) == direction
    assert slope == pytest.approx(expected, rel=1e-4)


def test_full_chain_coat_slope_matches_closed_form_at_base_density():
    """Same derivative through submerged_weight_per_meter's own geometry."""
    dt = 1e-6
    lo = _chain(dict(PIPE, t_coat_m=PIPE["t_coat_m"] - dt))
    hi = _chain(dict(PIPE, t_coat_m=PIPE["t_coat_m"] + dt))
    slope = (hi[2].utilisation - lo[2].utilisation) / (2 * dt)
    w0, _, c0 = _chain()
    dc0 = _coated_od(PIPE)
    expected = c0.utilisation * (
        2.0 / dc0 - math.pi * dc0 * (PIPE["rho_coat_kg_m3"] - PIPE["rho_w_kg_m3"]) * G / w0)
    assert slope == pytest.approx(expected, rel=1e-4)
    assert slope < 0


def test_wall_and_contents_raise_weight_and_lower_utilisation():
    """Steel wall and contents add weight inside a fixed coated OD."""
    base_w, _, base = _chain()
    thick_w, _, thick = _chain(dict(PIPE, t_wall_m=0.0206))
    # Extra steel: pi/4 (0.2921^2 - 0.2827^2) (7850 - 0) g. The bore area
    # it replaces is empty, so contents contribute nothing to subtract.
    extra = math.pi / 4.0 * (0.2921**2 - 0.2827**2) * 7850.0 * G
    assert thick_w - base_w == pytest.approx(extra, rel=1e-9)
    assert thick.utilisation < base.utilisation
    assert thick.utilisation == pytest.approx(base.utilisation * base_w / thick_w,
                                              rel=1e-12)
