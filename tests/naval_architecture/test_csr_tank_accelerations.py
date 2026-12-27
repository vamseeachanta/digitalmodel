"""IACS CSR Pt 1 Ch 4 Sec 3 (ABS MVR July 2024 Part 5A reprint): motions and vertical acceleration at a point.

Worked case: the generic 320 m tanker of test_abs_tank_accelerations.py, full load.
These are public-domain style particulars, not a real ship.
L = 320 m, B = 58 m, C_B = 0.82, T_SC = T_LC = 21 m, bilge keels, extreme sea (f_ps = 1).
Point: x = 272 m forward of the aft end of L, 20 m to starboard, so y = -20 m (y positive to port).

Hand calculation (g = 9.81 m/s2, 5A-1-4 p. 37):
  f_T    = 21/21                                        = 1.0       (5A-4-3 symbols, p. 205)
  k_r    = 0.35 x 58 = 20.3 m; GM = 0.12 x 58 = 6.96 m   (Table 1, full load, p. 207)
  T_th   = 2.3 pi 20.3 / sqrt(9.81 x 6.96)              = 17.7515 s (2.1.1, p. 206)
  theta  = 9000 (1.25 - 0.025 x 17.7515) x 1.0 / ((58 + 75) pi) = 17.3656 deg
  lambda = 0.6 (1 + 1.0) 320                            = 384 m     (2.1.2, p. 208)
  T_ph   = sqrt(2 pi 384 / 9.81)                        = 15.6827 s
  sqrt(gL) = 56.0286; 320^-0.94 = 0.0044173; (2.57/56.0286)^1.2 = 0.024764
  phi    = 1350 x 0.0044173 x 1.024764                  = 6.1111 deg
  a_0    = (1.58 - 0.47 x 0.82)(2.4/sqrt(320) + 34/320 - 600/320^2) = 0.280199 (p. 205)
  a_heave = 1.0 x 0.280199 x 9.81                       = 2.74875 m/s2   (2.2.3, p. 208)
  a_roll  = 1.0 x 17.3656 (pi/180)(2 pi/17.7515)^2      = 0.037972 rad/s2 (2.2.4, p. 209)
  a_pitch = 1.0 (3.1/56.0286 + 1) 6.1111 (pi/180)(2 pi/15.6827)^2 = 0.018068 rad/s2 (2.2.5)
  x - 0.45 L = 272 - 144 = 128 m
a_Z = C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L) (3.2.4, p. 210), f_T = 1:
  HSA-1 (0.3, 0, -0.8), Table 4 p. 195:  0.82463 + 0 + 1.85012        = 2.67474; g + a_Z = 12.48474
  HSM-1 (0.35, 0, -0.7):                 0.96206 + 0 + 1.61885        = 2.58092; g + a_Z = 12.39092
  OSA-2P (0.2, -0.1, -1.0), Table 6 p. 198: 0.54975 + 0.07594 + 2.31265 = 2.93834; g + a_Z = 12.74834
  OSA-2S (0.2, 0.1, -1.0):               0.54975 - 0.07594 + 2.31265 = 2.78646; g + a_Z = 12.59646
  BSR-1S (0.3, -1, 0), Table 5 p. 196:   0.82463 + 0.75943 + 0        = 1.58406; g + a_Z = 11.39406
"""

from math import pi

import pytest

from digitalmodel.naval_architecture.csr_tank_accelerations import (
    G_M_S2,
    HEAD_SEA,
    OBLIQUE_SEA,
    STRENGTH_VERTICAL_LCF,
    CsrShip,
    motions,
    oil_tanker_kr_gm,
    vertical_acceleration,
    vertical_acceleration_cases,
    vertical_factors,
)

TANKER = CsrShip(
    length_m=320.0,
    beam_m=58.0,
    block_coefficient=0.82,
    scantling_draft_m=21.0,
    draft_m=21.0,
    roll_radius_m=0.35 * 58.0,
    gm_m=0.12 * 58.0,
)
X, Y = 272.0, -20.0


def test_motions_hand_check():
    m = motions(TANKER)
    assert TANKER.f_t == 1.0
    assert m.roll_period_s == pytest.approx(17.7515, abs=5e-5)
    assert m.roll_deg == pytest.approx(17.3656, abs=5e-5)
    assert m.pitch_period_s == pytest.approx(15.6827, abs=5e-5)
    assert m.pitch_deg == pytest.approx(6.1111, abs=5e-5)
    assert m.a0 == pytest.approx(0.280199, abs=5e-7)
    assert m.heave == pytest.approx(2.74875, abs=5e-6)
    assert m.roll_acc == pytest.approx(0.037972, abs=5e-7)
    assert m.pitch_acc == pytest.approx(0.018068, abs=5e-7)


@pytest.mark.parametrize(
    "case,parts,total",
    [
        ("HSA-1", (0.82463, 0.0, 1.85012), 12.48474),
        ("HSM-1", (0.96206, 0.0, 1.61885), 12.39092),
        ("OSA-2P", (0.54975, 0.07594, 2.31265), 12.74834),
        ("OSA-2S", (0.54975, -0.07594, 2.31265), 12.59646),
        ("BSR-1S", (0.82463, 0.75943, 0.0), 11.39406),
    ],
)
def test_vertical_acceleration_hand_check(case, parts, total):
    r = vertical_acceleration(TANKER, X, Y, case)
    assert (r.heave_part, r.roll_part, r.pitch_part) == pytest.approx(parts, abs=5e-5)
    assert r.gravity == G_M_S2 == 9.81
    assert r.total == pytest.approx(total, abs=5e-5)


def test_load_combination_factors_at_full_and_half_draft():
    # Table 4 p. 195, Table 5 p. 196, Table 6 pp. 197-198, read at f_T = 1 and f_T = 0.5.
    at_one = {"HSM-1": (0.35, 0, -0.7), "HSA-2": (-0.3, 0, 0.8), "FSM-1": (0, 0, 0.15),
              "BSR-2P": (-0.3, -1, 0), "BSP-1S": (1, -0.3, -0.2), "OST-1P": (0.15, 0.15, 0.4),
              "OST-2S": (-0.15, 0.15, -0.4), "OSA-1S": (-0.2, -0.1, 1.0)}
    for case, expected in at_one.items():
        f = vertical_factors(case, 1.0)
        assert (f.c_zh, f.c_zr, f.c_zp) == pytest.approx(expected), case
    f = vertical_factors("HSA-1", 0.5)
    assert (f.c_zh, f.c_zr, f.c_zp) == pytest.approx((0.1, 0.0, -0.6))
    f = vertical_factors("OST-1P", 0.5)
    assert (f.c_zh, f.c_zr, f.c_zp) == pytest.approx((0.05, -0.05, 0.55))
    assert len(STRENGTH_VERTICAL_LCF) == 22
    # Each "1" case is the negative of its "2" case (same weather side).
    for name in STRENGTH_VERTICAL_LCF:
        if "-1" in name:
            one, two = vertical_factors(name, 0.8), vertical_factors(name.replace("-1", "-2"), 0.8)
            assert (one.c_zh, one.c_zr, one.c_zp) == pytest.approx((-two.c_zh, -two.c_zr, -two.c_zp)), name


def test_f_t_floor_and_table_1():
    light = CsrShip(320.0, 58.0, 0.82, 21.0, 8.0, 0.45 * 58, 0.33 * 58)
    assert light.f_t == 0.5  # 8/21 = 0.381, not less than 0.5
    assert oil_tanker_kr_gm(58.0, 21.0, 21.0) == pytest.approx((20.3, 6.96))
    assert oil_tanker_kr_gm(58.0, 0.9 * 21.0, 21.0) == pytest.approx((20.3, 6.96))
    assert oil_tanker_kr_gm(58.0, 0.6 * 21.0, 21.0) == pytest.approx((0.40 * 58, 0.24 * 58))
    # Note 1: linear between 0.6 and 0.9 T_SC; at 0.75 T_SC, half way.
    assert oil_tanker_kr_gm(58.0, 0.75 * 21.0, 21.0) == pytest.approx((0.375 * 58, 0.18 * 58))
    assert oil_tanker_kr_gm(58.0, 8.0, 21.0, ballast=True) == pytest.approx((0.45 * 58, 0.33 * 58))


def test_no_bilge_keel_raises_roll_by_1_2_and_fatigue_f_p():
    plain = CsrShip(320.0, 58.0, 0.82, 21.0, 21.0, 20.3, 6.96, bilge_keel=False)
    assert motions(plain).roll_deg == pytest.approx(1.2 * motions(TANKER).roll_deg)
    fat = motions(TANKER, "fatigue")
    # f_fa = 0.9; heave f_p = 0.9 [(0.27 + 0.02) - 17 x 320 x 1e-5] = 0.21204 (2.2.3, p. 209).
    assert fat.f_p_heave == pytest.approx(0.21204)
    assert fat.heave == pytest.approx(0.21204 * 2.74875, abs=5e-6)
    harbour = CsrShip(320.0, 58.0, 0.82, 21.0, 21.0, 20.3, 6.96, design_load_scenario="harbour")
    assert motions(harbour).heave == pytest.approx(0.4 * 2.74875, abs=5e-6)


def test_a_z_has_no_angle_factor_and_no_gravity_term():
    # 3.2.4: the roll angle enters only through a_roll; raising GM changes a_roll and theta,
    # but a head-sea case (C_ZR = 0) does not change.
    stiff = CsrShip(320.0, 58.0, 0.82, 21.0, 21.0, 20.3, 12.0)
    assert vertical_acceleration(stiff, X, Y, "HSA-1").a_z == vertical_acceleration(TANKER, X, Y, "HSA-1").a_z
    # At x = 0.45 L on the centreline only heave remains.
    r = vertical_acceleration(TANKER, 144.0, 0.0, "OSA-1P")
    assert r.a_z == pytest.approx(-0.2 * 2.74875, abs=5e-6)


def test_case_groups_and_validation():
    cases = vertical_acceleration_cases(TANKER, X, Y)
    assert set(HEAD_SEA) | set(OBLIQUE_SEA) <= set(cases)
    assert max(cases, key=lambda c: cases[c].total) == "BSP-1S"
    assert max(HEAD_SEA, key=lambda c: cases[c].total) == "HSA-1"
    assert max(OBLIQUE_SEA, key=lambda c: cases[c].total) == "OSA-2P"
    with pytest.raises(ValueError, match="unknown load case"):
        vertical_acceleration(TANKER, X, Y, "LC1")
    with pytest.raises(ValueError):
        CsrShip(320.0, 58.0, 0.82, 21.0, 21.0, 20.3, -1.0)
    with pytest.raises(ValueError):
        CsrShip(320.0, 58.0, 0.82, 21.0, 21.0, 20.3, 6.96, design_load_scenario="storm")
    with pytest.raises(ValueError):
        motions(TANKER, "ultimate")
    assert 2.3 * pi / 9.81**0.5 == pytest.approx(2.30698, abs=5e-6)


@pytest.mark.parametrize("length", [True, "240"])
def test_ship_requires_numeric_length(length):
    with pytest.raises(ValueError):
        CsrShip(length, 40, .8, 15, 15, 14, 4.8)


def test_flags_require_boolean():
    ship = CsrShip(240, 40, .8, 15, 15, 14, 4.8, bilge_keel=False)
    assert vertical_acceleration(ship, 108, 18, "BSR-1P").total == pytest.approx(12.32779)
    assert oil_tanker_kr_gm(40, 15, 15, False) == pytest.approx((14, 4.8))
    with pytest.raises(ValueError):
        CsrShip(240, 40, .8, 15, 15, 14, 4.8, bilge_keel="false")
    with pytest.raises(ValueError):
        oil_tanker_kr_gm(40, 15, 15, "false")


def test_vertical_factor_draft_floor():
    assert vertical_factors("HSM-1", .3).c_zh == pytest.approx(.1)
    with pytest.raises(ValueError):
        vertical_factors("FSM-1", float("nan"))
