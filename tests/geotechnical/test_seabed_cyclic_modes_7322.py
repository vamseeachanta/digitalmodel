"""Uplift, suction decay, repenetration and extra buoyancy of the seabed model (#7322).

Randolph and Quiggin (2009), OMAE2009-79259, Eqs (2) and (5) to (15), pp. 4-5
(public copy at www.orcina.com/wp-content/uploads/OMAE2009-79259.pdf). The
parameter set is the paper's Table 1 (p. 6). Expected values are worked by hand
from the equations below; the start-of-mode stiffnesses are the paper's own
statements (p. 4): K_max Pu(z0)/D at the start of uplift and, through Eq (12),
K_max Pu*/D at the start of repenetration.
"""

import math

import pytest

from digitalmodel.geotechnical.seabed_nonlinear_soil import (
    SeabedSoilModelError,
    initial_penetration_resistance_kn_per_m,
    repenetration_resistance_kn_per_m,
    soil_extra_buoyancy_kn_per_m,
    ultimate_penetration_resistance_kn_per_m,
    ultimate_suction_resistance_kn_per_m,
    uplift_resistance_kn_per_m,
)

# Table 1, p. 6: D 0.35 m, su0 5 kPa, rho 1.5 kPa/m, a 6, b 0.25, Kmax 200,
# fsuc 0.6, lambda_suc 0.4, lambda_rep 0.2.
SOIL = dict(contact_diameter_m=0.35, su_mudline_kpa=5.0, su_gradient_kpa_per_m=1.5,
            a=6.0, b=0.25)
K_MAX = 200.0
F_SUC = 0.6
L_SUC = 0.4
L_REP = 0.2
D = 0.35


def _pu(z):
    # Eq (1) by hand: Nc = 6 (z/D)^0.25 for z/D >= 0.1; su = 5 + 1.5 z.
    return 6.0 * (z / D) ** 0.25 * (5.0 + 1.5 * z) * D


def _uplift(z, **kw):
    args = dict(penetration_m=z, start_penetration_m=0.35, start_resistance_kn_per_m=10.0,
                max_penetration_m=0.35, suction_start_penetration_m=None,
                k_max=K_MAX, f_suc=F_SUC, lambda_suc=L_SUC, **SOIL)
    args.update(kw)
    return uplift_resistance_kn_per_m(**args)


def _repen(z, **kw):
    args = dict(penetration_m=z, start_penetration_m=0.30, start_resistance_kn_per_m=-2.0,
                uplift_start_penetration_m=0.35, max_penetration_m=0.35,
                suction_start_penetration_m=0.32, k_max=K_MAX, lambda_suc=L_SUC,
                lambda_rep=L_REP, **SOIL)
    args.update(kw)
    return repenetration_resistance_kn_per_m(**args)


def test_ultimate_suction_is_minus_fsuc_times_pu():
    # Eq (2): Pu-suc(z) = -fsuc Pu(z); at z = D, Pu = 6 * 1 * 5.525 * 0.35 = 11.6025 kN/m.
    assert _pu(0.35) == pytest.approx(11.6025, rel=1e-12)
    assert ultimate_suction_resistance_kn_per_m(
        penetration_m=0.35, f_suc=F_SUC, **SOIL) == pytest.approx(-0.6 * 11.6025, rel=1e-12)


def test_uplift_starts_at_p0_with_stiffness_kmax_pu_z0_over_d():
    assert _uplift(0.35)["resistance_kn_per_m"] == pytest.approx(10.0, rel=1e-15)
    dz = 1e-7
    slope = (10.0 - _uplift(0.35 - dz)["resistance_kn_per_m"]) / dz
    # p. 4: initial stiffness at the start of uplift is Kmax Pu(z0)/D = 200 * 11.6025 / 0.35.
    assert slope == pytest.approx(K_MAX * _pu(0.35) / D, rel=1e-4)


def test_uplift_hand_value_eqs_5_to_7():
    z = 0.349
    zeta0, zeta = 0.35 * K_MAX / D, z * K_MAX / D          # 200, 199.4286
    pusuc = -F_SUC * _pu(z)
    aul = (10.0 - pusuc) / _pu(0.35)                       # Eq (7)
    h = (zeta0 - zeta) / (aul + (zeta0 - zeta))            # Eq (6)
    expected = 10.0 - h * (10.0 - pusuc)                   # Eq (5)
    out = _uplift(z)
    assert out["resistance_kn_per_m"] == pytest.approx(expected, rel=1e-12)
    assert out["resistance_kn_per_m"] > 0.0 and out["suction_limited"] is False


def test_suction_is_bounded_by_pmin_below_the_suction_start_depth():
    # z = 0.20 m, zP=0 = 0.33 m, zmax = 0.35 m: Eq (9) E = exp((0.20 - 0.33)/(0.4 * 0.35)).
    e_ul = math.exp((0.20 - 0.33) / (L_SUC * 0.35))
    p_min = e_ul * (-F_SUC * _pu(0.20))                    # Eq (8)
    out = _uplift(0.20, suction_start_penetration_m=0.33)
    assert out["lower_bound_kn_per_m"] == pytest.approx(p_min, rel=1e-12)
    assert out["unbounded_kn_per_m"] < p_min
    assert out["resistance_kn_per_m"] == pytest.approx(p_min, rel=1e-12)
    assert out["suction_limited"] is True


def test_above_the_suction_start_depth_the_bound_is_the_ultimate_suction():
    # Eq (9): E = 1 for z >= zP=0, so Pmin = Pu-suc(z).
    out = _uplift(0.34, suction_start_penetration_m=0.30)
    assert out["lower_bound_kn_per_m"] == pytest.approx(-F_SUC * _pu(0.34), rel=1e-12)


def test_negative_uplift_resistance_needs_the_suction_start_depth():
    with pytest.raises(SeabedSoilModelError, match="suction_start_penetration_m"):
        _uplift(0.20)


def test_repenetration_from_suction_uses_pu_of_z():
    # P0 = -2 <= 0, so Pu* = Pu(z) (p. 4) and the start stiffness is Kmax Pu(z0)/D.
    assert _repen(0.30)["resistance_kn_per_m"] == pytest.approx(-2.0, rel=1e-15)
    dz = 1e-7
    slope = (_repen(0.30 + dz)["unbounded_kn_per_m"] + 2.0) / dz
    assert slope == pytest.approx(K_MAX * _pu(0.30) / D, rel=1e-4)


def test_repenetration_from_positive_resistance_uses_pu_at_the_uplift_start():
    # P0 = 3 > 0, so Pu* = Pu(z*) with z* = 0.35 m; start stiffness Kmax Pu(z*)/D.
    dz = 1e-7
    slope = (_repen(0.30 + dz, start_resistance_kn_per_m=3.0)["unbounded_kn_per_m"] - 3.0) / dz
    assert slope == pytest.approx(K_MAX * _pu(0.35) / D, rel=1e-4)


def test_repenetration_hand_value_eqs_10_to_14():
    z = 0.31
    zeta0, zeta = 0.30 * K_MAX / D, z * K_MAX / D
    a_rp = (_pu(z) + 2.0) / _pu(z)                         # Eq (12), Pu* = Pu(z)
    h = (zeta - zeta0) / (a_rp + (zeta - zeta0))           # Eq (11)
    unbounded = -2.0 + h * (_pu(z) + 2.0)                  # Eq (10)
    e_rp = math.exp(min(0.0, (z - 0.32) / (L_SUC * 0.35) - L_REP))   # Eq (14)
    p_ip = initial_penetration_resistance_kn_per_m(penetration_m=z, k_max=K_MAX, **SOIL)
    out = _repen(z)
    assert out["unbounded_kn_per_m"] == pytest.approx(unbounded, rel=1e-12)
    assert out["upper_bound_kn_per_m"] == pytest.approx(e_rp * p_ip, rel=1e-12)  # Eq (13)
    assert out["resistance_kn_per_m"] == pytest.approx(min(unbounded, e_rp * p_ip), rel=1e-12)


def test_repenetration_bound_rejoins_initial_penetration_past_the_delay():
    # Eq (14) exponent >= 0 once z >= zP=0 + lambda_rep lambda_suc zmax = 0.32 + 0.028 m.
    z = 0.36
    p_ip = initial_penetration_resistance_kn_per_m(penetration_m=z, k_max=K_MAX, **SOIL)
    out = _repen(z, max_penetration_m=0.36)
    assert out["upper_bound_kn_per_m"] == pytest.approx(p_ip, rel=1e-12)
    assert out["resistance_kn_per_m"] <= ultimate_penetration_resistance_kn_per_m(
        penetration_m=z, **SOIL)


def test_extra_buoyancy_eq_15_half_and_fully_buried():
    # z = D/2: Adisp = pi D^2 / 8; z >= D: pi D^2 / 4.
    kw = dict(contact_diameter_m=0.35, soil_saturated_density_kg_m3=1600.0,
              seawater_density_kg_m3=1025.0, f_b=1.5)
    g = 9.80665
    half = 1.5 * math.pi * 0.35**2 / 8.0 * 575.0 * g / 1000.0
    full = 1.5 * math.pi * 0.35**2 / 4.0 * 575.0 * g / 1000.0
    assert soil_extra_buoyancy_kn_per_m(penetration_m=0.175, **kw) == pytest.approx(half, rel=1e-12)
    assert soil_extra_buoyancy_kn_per_m(penetration_m=0.35, **kw) == pytest.approx(full, rel=1e-12)
    assert soil_extra_buoyancy_kn_per_m(penetration_m=0.70, **kw) == pytest.approx(full, rel=1e-12)
    assert soil_extra_buoyancy_kn_per_m(penetration_m=0.0, **kw) == 0.0


@pytest.mark.parametrize("bad", [
    dict(penetration_m=0.36),                    # uplift above its start
    dict(start_penetration_m=0.0, penetration_m=0.0),
    dict(max_penetration_m=0.30),                # z0 deeper than zmax
    dict(f_suc=1.2),
    dict(f_suc=True),
    dict(lambda_suc=0.0),
    dict(start_resistance_kn_per_m=float("nan")),
    dict(suction_start_penetration_m=0.40),      # above zmax
])
def test_bad_uplift_inputs_refused(bad):
    kw = dict(bad)
    z = kw.pop("penetration_m", 0.34)
    with pytest.raises(SeabedSoilModelError):
        _uplift(z, **kw)


@pytest.mark.parametrize("bad", [
    dict(penetration_m=0.29),                    # below its start
    dict(start_resistance_kn_per_m=20.0),        # P0 above Pu(z)
    dict(lambda_rep=-0.1),
    dict(suction_start_penetration_m=None),
    dict(max_penetration_m=0.0),
])
def test_bad_repenetration_inputs_refused(bad):
    kw = dict(bad)
    z = kw.pop("penetration_m", 0.31)
    with pytest.raises(SeabedSoilModelError):
        _repen(z, **kw)


@pytest.mark.parametrize("bad", [dict(f_b=0.9), dict(seawater_density_kg_m3=1700.0)])
def test_bad_buoyancy_inputs_refused(bad):
    kw = dict(contact_diameter_m=0.35, soil_saturated_density_kg_m3=1600.0,
              seawater_density_kg_m3=1025.0, f_b=1.5)
    kw.update(bad)
    with pytest.raises(SeabedSoilModelError):
        soil_extra_buoyancy_kn_per_m(penetration_m=0.1, **kw)


def test_direct_uplift_has_zero_reaction_at_lift_off():
    # Randolph and Quiggin (2009), Figure 1, loss of contact.
    out = _uplift(0.0, start_penetration_m=0.035, max_penetration_m=0.035,
                  start_resistance_kn_per_m=5.682459091, suction_start_penetration_m=0.030495372)
    assert out["resistance_kn_per_m"] == 0.0


def test_uplift_refuses_zero_denominator():
    # At the start, zero suction and zero P0 give A_UL + delta_zeta = 0.
    with pytest.raises(SeabedSoilModelError, match="denominator"):
        _uplift(0.35, start_resistance_kn_per_m=0.0, f_suc=0.0)


@pytest.mark.parametrize("z, reason", [(0.000104, "denominator"), (0.0001043471, "not established")])
def test_shallow_uplift_refuses_both_sides_of_eq6_pole(z, reason):
    # Table 1, Eq (1) shallow branch: Pu(0.0005) = 0.705839 kN/m.
    # Eqs (5)-(7) give denominators -0.000219004 and +0.000038887.
    # The latter gives +927.277 kN/m with H_UL > 1, above the decay bound.
    assert ultimate_penetration_resistance_kn_per_m(
        penetration_m=0.0005, **SOIL) == pytest.approx(0.705839, abs=5e-7)
    with pytest.raises(SeabedSoilModelError, match=reason):
        _uplift(z, start_penetration_m=0.0005, start_resistance_kn_per_m=-0.353,
                max_penetration_m=0.035, suction_start_penetration_m=0.002)


def test_uplift_start_cannot_exceed_ultimate():
    assert _uplift(0.35, start_resistance_kn_per_m=11.6025)["resistance_kn_per_m"] == 11.6025
    with pytest.raises(SeabedSoilModelError, match="start_resistance"):
        _uplift(0.35, start_resistance_kn_per_m=20)


@pytest.mark.parametrize("start", [0.29, 1.5])
def test_positive_repenetration_requires_possible_uplift_history(start):
    args = dict(start_resistance_kn_per_m=3, suction_start_penetration_m=0.28)
    # Eqs. 10-12 with Pu* = 11.6025 kN/m, delta zeta = 0.0005 * 200 / 0.35.
    assert _repen(0.3005, **args)["resistance_kn_per_m"] == pytest.approx(5.345371)
    with pytest.raises(SeabedSoilModelError, match="uplift_start"):
        _repen(0.3005, uplift_start_penetration_m=start, **args)
