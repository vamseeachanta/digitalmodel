"""ABS Steel Vessel Rules 2014, 5C-1-3/5.7: motions and vertical acceleration at a point.

Worked case: a generic 320 m tanker at full load. These are public-domain style
particulars, not a real ship.
L = 320 m, B = 58 m, C_b = 0.82, d_f = d_i = 21 m, V_d = 15.5 kn, GM(full) = 0.12 B.
Point: x = 272 m forward of AP (x/L = 0.85), 9 m above the waterline, 20 m to starboard.

Hand calculation (5C-1-3/5.7.1, metric):
  V      = max(0.75 x 15.5, 10)                     = 11.625 kn
  phi    = 1030 (11.625/0.82)^0.25 / 320            = 6.2457 deg   (< 10 deg cap)
  T_p    = 3.5 sqrt(0.82 x 21)                      = 14.524 s
  GM     = 0.12 x 58                                = 6.96 m
  T_r    = 2 (0.35 x 58) / sqrt(6.96)               = 15.389 s     (12.5 <= T_r <= 20)
  C_R    = 1.3 - 0.025 x 11.625                     = 1.009375
  C_di   = 1.06 x 21/21 - 0.06                      = 1.0
  Delta  = 10.05 x 320 x 58 x 21 x 0.82             = 3 212 012 kN
  theta  = 1.009375 (35 - 0.005 x 3212.012)(1.5375 - 0.027 x 15.389) = 21.450 deg
  k_0    = 1.3 - 0.47 x 0.82                        = 0.9146
  a_0    = 0.9146 (2.4/sqrt(320) + 34/320 - 600/320^2) = 0.21452
  k_v    = sqrt(1 + 0.65 (5.3 - 45/320)^2 (0.85 - 0.45)^2) = 1.9412
LC1 (head sea, w_v = 0.75, C_phi = -0.35, C_theta = 0):
  a_v    = 1.0 x 1.9412 x 0.21452 x 9.8            = 4.0811 m/s2
  phi_e  = 0.71 x -0.35 x 6.2457                    = -1.5521 deg
  gravity = 9.8 cos(-1.5521 deg)                    = 9.7964 m/s2
  dynamic = 0.71 x 0.75 x 4.0811                    = 2.1732 m/s2
  total  = 11.9696 m/s2
LC7 (mu = 60 deg, w_v = 0.4, C_phi = -0.3, C_theta = 0.3):
  C_v    = cos 60 + (1 + 2.4 x 20/58) sin 60 / 1.9412 = 1.31532
  a_v    = 1.31532 x 1.9412 x 0.21452 x 9.8         = 5.3680 m/s2
  phi_e  = -1.3303 deg, theta_e = 0.71 x 0.3 x 21.450 = 4.5688 deg
  gravity = 9.8 cos(1.3303) cos(4.5688)             = 9.7662 m/s2
  dynamic = 0.71 x 0.4 x 5.3680                     = 1.5245 m/s2
  total  = 11.2907 m/s2
"""

from math import cos, radians, sin

import numpy as np
import pytest

from digitalmodel.naval_architecture.abs_tank_accelerations import (
    G_M_S2,
    TABLE_1A,
    LoadCase,
    ShipParticulars,
    effective_angles,
    gravity_components,
    motions,
    point_accelerations,
    vertical_acceleration,
    vertical_acceleration_cases,
)

TANKER = ShipParticulars(
    length_m=320.0,
    beam_m=58.0,
    block_coefficient=0.82,
    scantling_draft_m=21.0,
    draft_m=21.0,
    design_speed_kn=15.5,
)
POINT = dict(x_m=272.0, height_above_waterline_m=9.0, offset_starboard_m=20.0)


def test_motions_hand_check():
    m = motions(TANKER)
    assert TANKER.speed_kn == 11.625
    assert TANKER.gm == pytest.approx(6.96)
    assert m.pitch_deg == pytest.approx(6.2457, abs=5e-4)
    assert m.pitch_period_s == pytest.approx(14.524, abs=5e-4)
    assert m.roll_period_s == pytest.approx(15.389, abs=5e-4)
    assert m.roll_deg == pytest.approx(21.450, abs=5e-4)


def test_point_accelerations_hand_check():
    acc = point_accelerations(TANKER, heading_deg=0.0, **POINT)
    assert acc.a0 == pytest.approx(0.21452, abs=5e-6)
    assert acc.k_v == pytest.approx(1.9412, abs=5e-5)
    assert acc.c_v == pytest.approx(1.0)
    assert acc.vertical == pytest.approx(4.0811, abs=5e-5)
    oblique = point_accelerations(TANKER, heading_deg=60.0, **POINT)
    assert oblique.c_v == pytest.approx(1.31532, abs=5e-6)
    assert oblique.vertical == pytest.approx(5.3680, abs=5e-5)


def test_amidships_head_sea_is_a0_g():
    """At x = 0.45 L, k_v = 1; in head seas C_v = 1, so a_v = a_0 g exactly."""
    acc = point_accelerations(TANKER, 0.45 * 320.0, 0.0, 0.0, 0.0)
    assert acc.k_v == 1.0
    assert acc.vertical == pytest.approx(acc.a0 * 9.8, rel=1e-12)


@pytest.mark.parametrize(
    ("case", "phi_e", "theta_e", "gravity", "dynamic", "total"),
    [
        ("LC1", -1.5521, 0.0, 9.7964, 2.1732, 11.9696),
        ("LC5", 0.0, 15.2292, 9.4559, 0.6820, 10.1378),
        ("LC7", -1.3303, 4.5688, 9.7662, 1.5245, 11.2907),
        ("LC8", 1.3303, -4.5688, 9.7662, -1.5245, 8.2417),
    ],
)
def test_vertical_acceleration_worked_case(case, phi_e, theta_e, gravity, dynamic, total):
    r = vertical_acceleration(TANKER, case=case, **POINT)
    assert r.phi_e_deg == pytest.approx(phi_e, abs=5e-5)
    assert r.theta_e_deg == pytest.approx(theta_e, abs=5e-5)
    assert r.gravity == pytest.approx(gravity, abs=5e-5)
    assert r.dynamic == pytest.approx(dynamic, abs=5e-5)
    assert r.total == pytest.approx(total, abs=1e-4)
    assert r.total_g == pytest.approx(total / 9.8, abs=1e-5)


def test_pitch_term_is_not_multiplied_by_cos_roll():
    """5C-1-3/5.7.1(c) and 5.7.2(a) put no roll factor on a_v.

    LC7 has both pitch and roll. Changing only the roll amplitude, through GM,
    leaves the dynamic (pitch and heave) term unchanged. Only the gravity
    component moves, and it moves by cos(theta_e).
    """
    stiff = ShipParticulars(**{**TANKER.__dict__, "gm_m": 3.0})
    base = vertical_acceleration(TANKER, case="LC7", **POINT)
    other = vertical_acceleration(stiff, case="LC7", **POINT)
    assert motions(stiff).roll_deg != pytest.approx(motions(TANKER).roll_deg)
    assert other.dynamic == base.dynamic
    assert other.a_v == base.a_v
    ratio = cos(radians(other.theta_e_deg)) / cos(radians(base.theta_e_deg))
    assert other.gravity == pytest.approx(base.gravity * ratio, rel=1e-12)


def test_gravity_components_follow_delta_h():
    """Longitudinal g sin(-phi_e) has no cos(theta_e). The vector has magnitude g."""
    fwd, stbd, down = gravity_components(-5.0, 20.0)
    assert fwd == pytest.approx(G_M_S2 * sin(radians(5.0)), rel=1e-12)
    assert stbd == pytest.approx(G_M_S2 * sin(radians(20.0)) * cos(radians(5.0)), rel=1e-12)
    assert down == pytest.approx(G_M_S2 * cos(radians(20.0)) * cos(radians(5.0)), rel=1e-12)
    assert (fwd**2 + stbd**2 + down**2) ** 0.5 == pytest.approx(G_M_S2, rel=1e-12)


def test_table_1a_values():
    """5C-1-3/Table 1A (2014, p. 39), internal tank pressure rows."""
    assert TABLE_1A["LC3"] == LoadCase("LC3", 0.0, 0.75, -0.7, 0.0)
    assert TABLE_1A["LC6"] == LoadCase("LC6", 90.0, -0.25, 0.0, -1.0)
    assert len(vertical_acceleration_cases(TANKER, **POINT)) == 8
    phi_e, theta_e = effective_angles(motions(TANKER), TABLE_1A["LC3"])
    assert phi_e == pytest.approx(0.71 * -0.7 * 6.2457, abs=5e-4)
    assert theta_e == 0.0


def test_rule_caps_and_branches():
    slow_small = ShipParticulars(150.0, 20.0, 0.5, 8.0, 8.0, 8.0)
    assert slow_small.speed_kn == 10.0  # V not less than 10 kn
    assert motions(slow_small).pitch_deg == 10.0  # 1030 (10/0.5)^0.25/150 = 14.5, capped
    tender = ShipParticulars(**{**TANKER.__dict__, "gm_m": 1.0})
    m = motions(tender)
    assert m.roll_period_s > 20.0
    assert m.roll_deg == pytest.approx(19.1175, abs=5e-4)  # C_R (35 - ...), no period factor
    stiff = ShipParticulars(**{**TANKER.__dict__, "gm_m": 20.0})
    m = motions(stiff)
    assert m.roll_period_s < 12.5
    assert m.roll_deg == pytest.approx(19.11750 * (0.8625 + 0.027 * m.roll_period_s), rel=1e-6)


def test_gm_table_and_inputs():
    ballast = ShipParticulars(**{**TANKER.__dict__, "draft_m": 10.5, "condition": "ballast"})
    assert ballast.gm == pytest.approx(2.0 * 6.96)
    assert motions(ballast).roll_period_s == pytest.approx(2 * 0.45 * 58 / (13.92**0.5))
    with pytest.raises(ValueError, match="supply gm_m"):
        ShipParticulars(**{**TANKER.__dict__, "draft_m": 15.0}).gm
    with pytest.raises(ValueError):
        ShipParticulars(**{**TANKER.__dict__, "block_coefficient": 1.2})
    with pytest.raises(ValueError):
        ShipParticulars(**{**TANKER.__dict__, "length_m": float("nan")})
    with pytest.raises(ValueError):
        vertical_acceleration(TANKER, case="LC1", c_dp=0.0, **POINT)
    with pytest.raises(ValueError):
        point_accelerations(TANKER, float("inf"), 0.0, 0.0, 0.0)


def test_long_ship_integer_square():
    import numpy as np

    ship = ShipParticulars(np.int16(260), 46, .8, 16, 16, 15)
    acc = point_accelerations(ship, 117, 0, 0, 0)
    assert acc.vertical == pytest.approx(9.8 * .924 * (2.4 / 260**.5 + 34 / 260 - 600 / 67600))


def test_bow_up_gravity_sign_in_public_vector():
    from digitalmodel.naval_architecture import abs_tank_accelerations

    assert gravity_components(5, 0)[0] == pytest.approx(-.85413, abs=1e-5)
    assert "(-sin phi_e," in abs_tank_accelerations.__doc__


def test_bow_up_head_is_measured_from_the_forward_boundary():
    """5C-1-3/5.7.2(a): bow up uses (l - xi) sin(phi_e); bow down xi sin(-phi_e).

    l = 10 m, xi = 2 m: (10 - 2) sin 5 deg = 0.697246 m and 2 sin 5 deg = 0.174311 m.
    """
    import numpy as np

    from digitalmodel.naval_architecture import abs_tank_accelerations as mod

    assert mod.longitudinal_head_m(10, 2, 5) == pytest.approx(0.697246, abs=1e-6)
    assert mod.longitudinal_head_m(10, 2, -5) == pytest.approx(0.174311, abs=1e-6)
    assert mod.longitudinal_head_m(np.int32(10), np.int32(2), np.int32(0)) == 0.0
    assert gravity_components(5, 0)[0] < 0  # the signed vector is unchanged
    assert "xi sin(-phi_e) for bow-up" not in mod.__doc__
    assert "(l - xi) sin(phi_e)" in mod.__doc__


@pytest.mark.parametrize(
    "phi, theta, longitudinal, roll, expected_m",
    [
        (-5, 10, "xi sin(-phi_e)", "sin(theta_e)", 0.283916),
        (5, -10, "(l - xi) sin(phi_e)", "sin(-theta_e)", 0.806850),
    ],
)
def test_documented_tank_shape_factor_scales_the_full_correction(
    phi, theta, longitudinal, roll, expected_m
):
    """ABS Marine Vessel Rules, January 2024, 5C-1-3/5.7.2(a),(d), pp. 35-37."""
    from digitalmodel.naval_architecture import abs_tank_accelerations as mod

    # U-shaped tank with zeta_e = 2 m, eta_e = eta = 10 m and no adjustments.
    _, transverse, down = gravity_components(phi, theta)
    correction = (2 * abs(transverse) + 10 * down) / G_M_S2 - 10
    head = mod.longitudinal_head_m(10, 2, phi) + 0.7 * correction
    assert head == pytest.approx(expected_m, abs=1e-6)

    equation = (
        f"{longitudinal} + C_ru (zeta_e {roll} cos(phi_e) "
        "+ eta_e cos(theta_e) cos(phi_e) - eta)"
    )
    assert equation in " ".join(mod.__doc__.split())


@pytest.mark.parametrize("args", [
    (True, 2, 5), (10, np.bool_(False), 5), (10, 2, float("nan")), (None, 2, 5),
    (10, 2, np.timedelta64(5, "s")), (10, 2, 1 + 0j), (10, 2, "5"), (10, 11, 5),
    (10, -1, 5), (0, 0, 5), (10, 2, 91), (10, 2, np.ma.masked),
])
def test_longitudinal_head_refuses_inputs_outside_its_domain(args):
    from digitalmodel.naval_architecture.abs_tank_accelerations import longitudinal_head_m

    with pytest.raises((TypeError, ValueError)):
        longitudinal_head_m(*args)
