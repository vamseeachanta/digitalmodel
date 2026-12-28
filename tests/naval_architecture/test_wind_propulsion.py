"""Wind-assisted propulsion (#5012): hand calculations written out per test."""

from __future__ import annotations

import csv
import math
from importlib import resources

import numpy as np
import pytest

from digitalmodel.wind_propulsion import (
    REFERENCES,
    AngleCoefficients,
    ForceCell,
    HullResistance,
    Rig,
    RotorCoefficients,
    Source,
    WindBin,
    apparent_wind,
    available_effective_power,
    force_from_coefficient,
    force_matrix,
    heel_angle_deg,
    load_circ896_wind_matrix,
    route_saving,
    sail_forces,
    sail_forces_true_wind,
    speed_estimate,
    thrust_per_m2_table,
    unit_coefficient_table,
    wind_at_height,
)

TEST_SRC = Source("hand-calculation test polar", "this test file", "confirmed")


def flat_wing(cl: float = 1.0, cd: float = 0.1, **kw) -> Rig:
    coeffs = AngleCoefficients((0.0, 180.0), (cl, cl), (cd, cd), TEST_SRC)
    args = dict(rig_type="wing_sail", area_m2=100.0, coefficients=coeffs, z_ref_m=10.0, heel_lever_m=20.0)
    args.update(kw)
    return Rig(**args)


def linear_resistance(k: float = 2.0) -> HullResistance:
    """R = k V^2 sampled at integer speeds (exact at the grid points)."""
    v = tuple(float(i) for i in range(1, 11))
    return HullResistance(v, tuple(k * x * x for x in v), TEST_SRC)


# --- apparent wind and height -------------------------------------------


def test_apparent_wind_beam_true_wind():
    # u = 5 + 10 cos 90 = 5, v = 10 sin 90 = 10 -> AWS = sqrt(125), AWA = atan(10/5)
    aw = apparent_wind(5.0, 10.0, 90.0)
    assert aw.speed_mps == pytest.approx(11.180340, rel=1e-6)
    assert aw.angle_deg == pytest.approx(63.434949, rel=1e-6)


@pytest.mark.parametrize("twa, aws, awa", [(0.0, 15.0, 0.0), (180.0, 5.0, 180.0), (270.0, math.sqrt(125.0), 63.434949)])
def test_apparent_wind_head_following_and_port(twa, aws, awa):
    aw = apparent_wind(5.0, 10.0, twa)
    assert aw.speed_mps == pytest.approx(aws, rel=1e-6)
    assert aw.angle_deg == pytest.approx(awa, rel=1e-6)


def test_wind_height_power_law_circ896():
    # 10 * (40/10)^(1/9) ; above 300 m held at 300 m
    assert wind_at_height(10.0, 40.0) == pytest.approx(10.0 * 4.0 ** (1 / 9), rel=1e-12)
    assert wind_at_height(10.0, 40.0) == pytest.approx(11.6652, abs=1e-4)
    assert wind_at_height(10.0, 400.0) == pytest.approx(wind_at_height(10.0, 300.0))
    assert wind_at_height(10.0, 10.0) == pytest.approx(10.0)


# --- forces --------------------------------------------------------------


def test_wing_forces_beam_apparent_wind():
    # q = 0.5*1.225*10^2 = 61.25 Pa; L = 61.25*100*1.0 = 6125 N; D = 612.5 N
    # AWA 90: X = L = 6125 N; Y = D = 612.5 N; M = 612.5*20 = 12250 N m
    f = sail_forces(flat_wing(), 10.0, 90.0)
    assert f.lift_n == pytest.approx(6125.0)
    assert f.drag_n == pytest.approx(612.5)
    assert f.thrust_n == pytest.approx(6125.0)
    assert f.side_force_n == pytest.approx(612.5)
    assert f.heel_moment_nm == pytest.approx(12250.0)
    assert f.thrust_per_m2 == pytest.approx(61.25)


def test_wing_forces_60deg():
    # X = 6125*0.866025 - 612.5*0.5 = 5304.41 - 306.25 = 4998.16 N
    # Y = 6125 cos60 + 612.5 sin60 = 3062.50 + 530.44 = 3592.94 N
    f = sail_forces(flat_wing(), 10.0, 60.0)
    assert f.thrust_n == pytest.approx(4998.16, abs=0.01)
    assert f.side_force_n == pytest.approx(3592.94, abs=0.01)
    assert f.cfx == pytest.approx(f.thrust_n / (61.25 * 100.0))


def test_head_wind_gives_negative_thrust_and_symmetry():
    rig = flat_wing()
    assert sail_forces(rig, 10.0, 0.0).thrust_n == pytest.approx(-612.5)
    assert sail_forces(rig, 10.0, 300.0).thrust_n == pytest.approx(sail_forces(rig, 10.0, 60.0).thrust_n)


def test_square_rig_polar_interpolation_and_units():
    # CL linear 0.4 -> 1.2 from 30 to 90 deg: at 60 deg CL = 0.8; CD 0.3 -> 0.9: CD = 0.6
    poly = AngleCoefficients((30.0, 90.0), (0.4, 1.2), (0.3, 0.9), TEST_SRC)
    rig = Rig("square_rig", 200.0, poly, z_ref_m=15.0, heel_lever_m=12.0, count=2)
    f = sail_forces(rig, 8.0, 60.0)
    q_a = 0.5 * 1.225 * 64.0 * 400.0
    assert f.cl == pytest.approx(0.8) and f.cd == pytest.approx(0.6)
    assert f.thrust_n == pytest.approx(q_a * (0.8 * math.sin(math.pi / 3) - 0.6 * 0.5))
    with pytest.raises(ValueError, match="outside the polar"):
        sail_forces(rig, 8.0, 20.0)


def test_rotor_sail_spin_ratio_polar():
    # A = 30 m x 5 m = 150 m2; SR 2 -> CL 5, CD 0.6, CP 0.1; AWS 10, AWA 90
    # L = 61.25*150*5 = 45937.5 N ; X = L ; P = 0.1*61.25*10*150 = 9187.5 W
    rotor = RotorCoefficients((0.0, 4.0), (0.0, 10.0), (0.5, 0.7), TEST_SRC, cp=(0.0, 0.2))
    rig = Rig("rotor_sail", 30.0 * 5.0, rotor, z_ref_m=20.0, heel_lever_m=15.0, spin_ratio=2.0)
    f = sail_forces(rig, 10.0, 90.0)
    assert f.thrust_n == pytest.approx(45937.5)
    assert f.side_force_n == pytest.approx(61.25 * 150 * 0.6)
    assert f.drive_power_w == pytest.approx(9187.5)


def test_operational_limit_zero_force():
    f = sail_forces(flat_wing(max_aws_mps=15.0), 20.0, 90.0)
    assert not f.operating and f.thrust_n == 0.0 and f.side_force_n == 0.0


def test_coefficients_require_source_and_rig_type_match():
    with pytest.raises(TypeError):
        AngleCoefficients((0.0, 180.0), (1.0, 1.0), (0.1, 0.1), source="memory")  # type: ignore[arg-type]
    rotor = RotorCoefficients((0.0, 4.0), (0.0, 10.0), (0.5, 0.7), TEST_SRC)
    with pytest.raises(ValueError):
        Rig("wing_sail", 10.0, rotor, 10.0, 5.0)
    with pytest.raises(ValueError, match="spin_ratio"):
        Rig("rotor_sail", 10.0, rotor, 10.0, 5.0)


def test_heel_angle_small_angle_righting_moment():
    # sin(phi) = 1e6 / (1000 t * 1000 * 9.80665 * 1 m) = 0.101972 -> 5.853 deg
    assert heel_angle_deg(1.0e6, 1000.0, 1.0) == pytest.approx(5.853, abs=1e-3)


def test_true_wind_route_applies_height_then_triangle():
    rig = flat_wing(z_ref_m=40.0)
    f = sail_forces_true_wind(rig, 5.0, 10.0, 90.0)
    tws = 10.0 * 4.0 ** (1 / 9)
    assert f.aws_mps == pytest.approx(math.hypot(5.0, tws))


# --- speed and route ------------------------------------------------------


def test_speed_with_propeller_only_matches_kv2():
    # Zero-coefficient rig: T_prop = k V^2 -> V = sqrt(50/2) = 5 m/s
    est = speed_estimate(flat_wing(cl=0.0, cd=0.0), linear_resistance(), 10.0, 90.0, propeller_thrust_kn=50.0)
    assert est.speed_mps == pytest.approx(5.0, abs=1e-5)
    assert est.converged


def test_sail_only_speed_balances_resistance_and_grows_with_wind():
    rig = flat_wing(area_m2=2000.0)
    res = linear_resistance(k=4.0)
    slow = speed_estimate(rig, res, 8.0, 100.0)
    fast = speed_estimate(rig, res, 12.0, 100.0)
    assert slow.converged and fast.converged
    assert slow.sail_thrust_kn == pytest.approx(slow.resistance_kn, abs=1e-3)
    assert 0.0 < slow.speed_mps < fast.speed_mps


def test_route_saving_single_bin_hand_calc():
    # V = 5 m/s, TWS 10 (z_ref 10 m so no height change), TWA 90
    # AWS^2 = 125, q = 76.5625 Pa, L = 7656.25 N, D = 765.625 N, AWA = 63.4349 deg
    # X = 7656.25*0.894427 - 765.625*0.447214 = 6847.96 - 342.40 = 6505.56 N
    # R(5) = 2*25 = 50 kN; saving = 6.50556*5/0.7 = 46.468 kW; p = 0.5 -> 23.234 kW
    # P_req = 50*5/0.7 = 357.143 kW; fuel = 23.234*100 h*180 g/kWh = 0.4182 t
    out = route_saving(flat_wing(), [WindBin(10.0, 90.0, 0.5)], 5.0, linear_resistance(), 0.7,
                       hours=100.0, sfoc_g_per_kwh=180.0)
    assert out.bins[0].thrust_kn == pytest.approx(6.50556, abs=1e-5)
    assert out.expected_power_saving_kw == pytest.approx(23.234, abs=1e-3)
    assert out.required_shaft_power_kw == pytest.approx(357.143, abs=1e-3)
    assert out.fuel_saved_t == pytest.approx(0.4182, abs=1e-4)
    assert out.max_heel_moment_knm == pytest.approx(out.bins[0].side_force_kn * 20.0)


def test_route_saving_caps_at_resistance_and_head_wind_penalty():
    big = flat_wing(area_m2=1.0e5)
    out = route_saving(big, [WindBin(10.0, 90.0, 0.5), WindBin(10.0, 0.0, 0.5)], 5.0, linear_resistance(), 0.7)
    assert out.bins[0].power_saving_kw == pytest.approx(50.0 * 5.0 / 0.7)  # T limited to R
    assert out.bins[1].thrust_kn < 0.0 and out.bins[1].power_saving_kw == 0.0
    assert out.drag_penalty_kw > 0.0
    counted = route_saving(big, [WindBin(10.0, 0.0, 1.0)], 5.0, linear_resistance(), 0.7,
                           count_drag_penalty=True, switch_off_when_negative=False)
    assert counted.expected_power_saving_kw == pytest.approx(counted.bins[0].thrust_kn * 5.0 / 0.7)


def test_rotor_idle_when_drive_power_exceeds_gain():
    rotor = RotorCoefficients((0.0, 4.0), (0.0, 10.0), (0.5, 0.7), TEST_SRC, cp=(0.0, 0.2))
    rig = Rig("rotor_sail", 150.0, rotor, 10.0, 15.0, spin_ratio=2.0)
    out = route_saving(rig, [WindBin(10.0, 0.0, 1.0)], 5.0, linear_resistance(), 0.7)
    assert out.bins[0].power_saving_kw == 0.0 and out.bins[0].drive_power_kw == 0.0


# --- MEPC.1/Circ.896 ------------------------------------------------------


def test_circ896_matrix_shape_and_sum():
    cells = load_circ896_wind_matrix()
    assert len(cells) == 26 * 72
    assert sorted({c.twa_deg for c in cells}) == [float(a) for a in range(0, 360, 5)]
    assert min(c.tws10_mps for c in cells) == 0.5  # bin centre of 0-1 m/s (para 2.4.3.1.2)
    assert sum(c.probability for c in cells) == pytest.approx(1.0, abs=0.005)  # printed sum 0.996


def test_circ896_available_effective_power_hand_calc():
    # F sorted [10, 8, 6, 4] kN, W [0.3, 0.3, 0.2, 0.2] -> q = 2 (0.3 < 0.5, 0.6 >= 0.5)
    # fore = 0.5144*10/0.7 * (10*0.3 + 8*0.3) = 39.6823 ; P = 1 kW each -> aft = 0.6
    # feff*Peff = (39.6823 - 0.6)/0.6 = 65.137 kW
    cells = [ForceCell(5.0, a, w, f, 1.0) for a, w, f in [(0, 0.2, 4.0), (30, 0.3, 10.0), (60, 0.2, 6.0), (90, 0.3, 8.0)]]
    r = available_effective_power(cells, v_ref_kn=10.0)
    assert r.q == 2
    assert r.probability_used == pytest.approx(0.6)
    assert r.feff_peff_kw == pytest.approx((0.5144 * 10 / 0.7 * 5.4 - 0.6) / 0.6, rel=1e-12)
    assert r.feff_peff_kw == pytest.approx(65.137, abs=1e-3)


def test_circ896_force_matrix_from_rig_and_resistance_limit():
    cells = load_circ896_wind_matrix()
    fm = force_matrix(flat_wing(area_m2=500.0), 12.0, cells, resistance_kn=20.0)
    assert max(c.force_kn for c in fm) <= 20.0
    beam = next(c for c in fm if c.twa_deg == 90.0 and c.tws10_mps == 10.5)
    direct = sail_forces_true_wind(flat_wing(area_m2=500.0), 12.0 * 0.5144, 10.5, 90.0)
    assert beam.force_kn == pytest.approx(min(direct.thrust_n / 1000.0, 20.0))
    r = available_effective_power(fm, 12.0)
    assert r.feff_peff_kw > 0.0 and r.probability_used >= 0.5


def test_references_mark_status():
    assert REFERENCES["available_effective_power"].status == "confirmed"
    assert REFERENCES["ittc_wind_assisted_power_prediction"].status == "to verify"


# --- lookup table -----------------------------------------------------------


def test_thrust_per_m2_table_rows():
    rows = thrust_per_m2_table(flat_wing(), [10.0], [90.0, 60.0])
    assert rows[0]["thrust_n_per_m2"] == pytest.approx(61.25)
    assert rows[1]["thrust_n_per_m2"] == pytest.approx(49.9816, abs=1e-4)


def test_shipped_lookup_csv_matches_unit_coefficient_table():
    text = resources.files("digitalmodel.wind_propulsion").joinpath(
        "data/thrust_per_m2_lookup.csv").read_text(encoding="utf-8")
    rows = list(csv.DictReader(line for line in text.splitlines() if not line.startswith("#")))
    assert len(rows) == 15 * 19  # AWS 2..30 m/s step 2 x AWA 0..180 deg step 10
    expected = unit_coefficient_table([float(r["aws_mps"]) for r in rows[::19]], [float(a) for a in range(0, 190, 10)])
    for got, want in zip(rows, expected):
        for key, value in want.items():
            assert float(got[key]) == pytest.approx(value, abs=6e-5)
    # Hand check, AWS 10 m/s, AWA 60 deg: q = 61.25 Pa; per CL q sin60 = 53.0441; per CD -q cos60 = -30.625
    row = next(r for r in rows if r["aws_mps"] == "10.0" and r["awa_deg"] == "60.0")
    assert float(row["thrust_per_cl_n_m2"]) == pytest.approx(53.0441, abs=1e-4)
    assert float(row["thrust_per_cd_n_m2"]) == pytest.approx(-30.625, abs=1e-4)
    # Table and force model agree: CL 1, CD 0.1 -> 53.0441 - 3.0625 = 49.9816 N/m2 (test_wing_forces_60deg)
    assert float(row["thrust_per_cl_n_m2"]) + 0.1 * float(row["thrust_per_cd_n_m2"]) == pytest.approx(49.9816, abs=1e-4)


# --- published case ------------------------------------------------------------


def test_published_rotor_case_li_2021():
    """Li, Zhang, Li, Zhang, Guo (2021), "Study of a new type of Flettner rotor in
    merchant ships", Polish Maritime Research 28(1):28-41, doi:10.2478/pomr-2021-0003.

    p.31: rotor D = 40 m, H = 12.5 m; ship speed 5 m/s; wind perpendicular to the
    ship; level-5 wind 10 m/s (abstract and p.34). p.36: max CT = 8.63 (level 5,
    SR 2.5); p.37: max thrust power at level 5 = 1,649,351 W at SR 2.5.
    Published thrust = 1,649,351 / 5 = 329,870 N (thrust power = F_T V_ship).
    Assumed, to verify: rho = 1.225 kg/m3 (not stated) and A = D H = 500 m2
    (nomenclature: "cross-sectional area of cylinder").
    Hand: Va = sqrt(10^2 + 5^2) = 11.180 m/s, theta = 63.43 deg;
    F = 8.63 * 0.5 * 1.225 * 125 * 500 = 330,367 N, 0.15 % above the paper
    (CT is printed to 2 decimals).
    """
    aw = apparent_wind(5.0, 10.0, 90.0)
    assert aw.speed_mps == pytest.approx(11.180, abs=1e-3)
    assert aw.angle_deg == pytest.approx(63.43, abs=1e-2)
    thrust = force_from_coefficient(8.63, aw.speed_mps, 40.0 * 12.5)
    assert thrust == pytest.approx(330_367.2, abs=0.1)
    assert thrust == pytest.approx(1_649_351.0 / 5.0, rel=0.005)


def test_speed_discontinuous_stowage():
    wing = flat_wing(2, 0.2, area_m2=200, max_aws_mps=10)
    hull = HullResistance((0, 12), (0, 12), TEST_SRC)
    # At 6 m/s, AWS = 10, thrust = 18.13 kN. Just above, thrust = 0.
    result = speed_estimate(wing, hull, 8, 90)
    assert result.speed_mps == pytest.approx(6)
    assert not result.converged


def test_idle_rotor_polar():
    rotor = RotorCoefficients((0, 2), (0, 3), (1.2, 0.5), TEST_SRC, cp=(0, 0.2))
    rig = Rig("rotor_sail", 100, rotor, 10, 10, spin_ratio=2)
    out = route_saving(rig, [WindBin(10, 0, 1)], 5, linear_resistance(), 0.7, count_drag_penalty=True)
    # 0.5 * 1.225 * 15² * 100 * 1.2 = 16,537.5 N when stopped.
    assert out.drag_penalty_kw == pytest.approx(118.125)
    assert out.max_heel_moment_knm == 0


def test_implicit_calm_drag():
    hull = HullResistance((0, 12), (0, 12), TEST_SRC)
    out = route_saving(flat_wing(0, 1), [WindBin(15, 180, 0.5)], 5, hull, 0.7, count_drag_penalty=True)
    assert out.expected_power_saving_kw == pytest.approx(0.5 * (5 - 1.53125) * 5 / 0.7)


@pytest.mark.parametrize("kwargs", [{"tol_mps": 0}, {"tol_mps": -1}, {"tol_mps": math.nan}, {"propeller_thrust_kn": math.nan}])
def test_speed_input_domain(kwargs):
    hull = HullResistance((0, 12), (0, 12), TEST_SRC)
    with pytest.raises(ValueError):
        speed_estimate(flat_wing(0, 1), hull, 15, 180, **kwargs)


def test_polar_domain():
    with pytest.raises(ValueError, match="cl"):
        flat_wing(math.nan, 0.2)
    with pytest.raises(ValueError, match="cd"):
        flat_wing(0, -0.1)
    with pytest.raises(ValueError, match="cp"):
        RotorCoefficients((0, 2), (0, 3), (1.2, 0.5), TEST_SRC, cp=(0, math.inf))


def test_speed_numpy_integers():
    # With no sail force, R = 2 V² = 50 kN at the 5 m/s knot.
    result = speed_estimate(flat_wing(0, 0), linear_resistance(), np.int32(10),
                            np.int32(90), propeller_thrust_kn=np.int32(50))
    assert result.converged and result.speed_mps == pytest.approx(5)


def test_speed_tolerance_below_float_resolution():
    hull = HullResistance((0, 12), (0, 12), TEST_SRC)
    # Drag balance 0.06125 (15 - v)² = v.
    result = speed_estimate(flat_wing(0, 1), hull, 15, 180, tol_mps=1e-20)
    assert result.converged
    assert result.speed_mps == pytest.approx(5.512859)
