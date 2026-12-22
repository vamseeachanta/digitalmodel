"""Berth line stiffness, berth surge/sway/yaw stiffness and natural periods, checked by hand arithmetic.

Units: m, kN, kN/m, tonne (1 t = 1 kN s^2/m), s. Axes as in ``berth_pretension``: x along the berth,
y toward the berth, z up. Rope rows come from ``aqwa/rope.csv``; the values quoted in the comments are
that file's EA (kN), which is modulus x area.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.mooring_analysis.berth_stiffness import (
    Fender,
    ShipMass,
    StiffLine,
    berth_stiffness,
    line_stiffness,
    load_rope,
    natural_periods,
    nearest_rope_by_mbl,
    smallest_rope_with_mbl,
)

KN_PER_TONNE = 9.80665

# ---------------------------------------------------------------- one rope type, EA / L


def test_catalogue_row_is_read():
    # nuflex 68 mm: modulus 1.349633917 GPa x area 2109.09091 mm2 = 2846.50062 kN; MBL 900.24588 kN.
    rope = load_rope("nuflex", 68)
    assert rope.material == "pp_pet"
    assert rope.ea_kn == pytest.approx(2846.50062, rel=1e-8)
    assert rope.mbl_kn == pytest.approx(900.24588, rel=1e-8)
    # Survitec gives Nuflex stretch at 25 % MBL only, so the EA at 10 % MBL is not established and is flagged.
    assert rope.ea_is_estimate is True
    assert "not established" in rope.ea_note


def test_one_line_pp_pet_and_hmpe_at_60_m():
    # EA is one secant value per rope in the catalogue, so 7 % pretension sets only the tension.
    # PP/PET 68 mm: k = 2846.50062 / 60 = 47.441677 kN/m, pretension 0.07 x 900.24588 = 63.0172 kN.
    # HMPE 34 mm:  EA = 0.10 x 822.920999 x 1.11043 / 0.0046 = 19865.1340 kN (AmSteel-Blue stretch at 10 % of
    #              average break, average/minimum 1.11043), k = 19865.1340 / 60 = 331.085567 kN/m,
    #              pretension 0.07 x 822.920999 = 57.6045 kN.
    pp = line_stiffness(load_rope("nuflex", 68), 60.0)
    hm = line_stiffness(load_rope("hyper_xii", 34), 60.0)
    assert pp.k_kn_per_m == pytest.approx(47.441677, abs=1e-5)
    assert hm.k_kn_per_m == pytest.approx(331.085567, abs=1e-5)
    assert hm.k_kn_per_m / pp.k_kn_per_m == pytest.approx(6.97879, abs=1e-4)
    assert pp.pretension_kn(7.0) == pytest.approx(63.0172, abs=1e-4)
    assert hm.pretension_kn(7.0) == pytest.approx(57.6045, abs=1e-4)
    assert pp.total_length_m == 60.0


def test_hyper_xii_ea_is_flagged_as_an_estimate():
    # The Hyper XII sheet gives no stretch; the catalogue carries a fibre-based estimate from the AmSteel-Blue
    # HMPE elongation, 0.46 % at 10 % of average break: modulus 19865.1340 kN / 686.844897 mm2 = 28.922300 GPa.
    rope = load_rope("hyper_xii", 34)
    assert rope.ea_is_estimate is True
    assert "no stretch" in rope.ea_note
    assert rope.modulus_gpa == pytest.approx(28.922300, rel=1e-7)
    assert line_stiffness(rope, 60.0).ea_is_estimate is True
    # A series with its own maker stretch at a size the maker page lists is not flagged: AmSteel-Blue 24 mm.
    # The same series at 48 mm is flagged: the page's minimum differs from the catalogue MBL, so the average
    # break strength is the MBL scaled by the page's average/minimum ratio.
    assert load_rope("amsteel_blue", 48).ea_is_estimate is True
    assert "scaled" in load_rope("amsteel_blue", 48).ea_note
    assert load_rope("amsteel_blue", 24).ea_is_estimate is False
    assert line_stiffness(load_rope("amsteel_blue", 24), 60.0).ea_is_estimate is False


def test_modulus_assumption_replaces_catalogue_ea_and_is_flagged():
    # Area 686.844897 mm2 x 40 GPa = 27473.7959 kN.
    rope = load_rope("hyper_xii", 34, modulus_gpa=40.0)
    assert rope.ea_kn == pytest.approx(27473.7959, rel=1e-7)
    assert rope.ea_is_estimate is True
    # An override on a row with stretch data is also an assumption: 2109.09091 x 1.0 = 2109.09091 kN.
    other = load_rope("nuflex", 68, modulus_gpa=1.0)
    assert other.ea_kn == pytest.approx(2109.09091, rel=1e-7)
    assert other.ea_is_estimate is True


def test_line_with_tail_is_two_springs_in_series():
    # HMPE 34 mm, 60 m, plus a 11 m tail of PP/PET megaflex 72 mm (EA 3160.9847 kN).
    # 60 / 19865.1340 = 3.020367e-3 m/kN; 11 / 3160.9847 = 3.479928e-3 m/kN; sum 6.500296e-3.
    # k = 1 / 6.500296e-3 = 153.83916 kN/m. A tail alone would give 3160.9847 / 11 = 287.36 kN/m.
    main = load_rope("hyper_xii", 34)
    tail = load_rope("megaflex", 72)
    got = line_stiffness(main, 60.0, tail, 11.0)
    assert got.k_kn_per_m == pytest.approx(153.83916, abs=1e-4)
    assert got.total_length_m == 71.0
    assert got.k_kn_per_m < 3160.9847 / 11.0
    assert got.ea_is_estimate is True  # the main line EA is an estimate
    # Equivalent EA over the whole length is k x 71 = 10922.58 kN.
    assert got.equivalent_ea_kn == pytest.approx(153.83916 * 71.0, rel=1e-6)
    # The tail costs about half the stiffness: the 71 m line is 2.15x softer than 60 m of HMPE (331.085567).
    assert 331.085567 / got.k_kn_per_m == pytest.approx(2.15215, abs=1e-4)


def test_line_with_tail_needs_both_a_rope_and_a_length():
    main = load_rope("hyper_xii", 34)
    with pytest.raises(ValueError, match="tail"):
        line_stiffness(main, 60.0, load_rope("megaflex", 72), 0.0)
    with pytest.raises(ValueError, match="tail"):
        line_stiffness(main, 60.0, None, 11.0)


@pytest.mark.parametrize("length", [0.0, -3.0, math.nan, math.inf, True])
def test_bad_length_is_refused(length):
    with pytest.raises(ValueError, match="length"):
        line_stiffness(load_rope("nuflex", 68), length)


def test_unknown_rope_is_refused():
    with pytest.raises(ValueError, match="not in the catalogue"):
        load_rope("nuflex", 65)


def test_nearest_rope_by_breaking_load():
    # 65 t = 637.43 kN. Within PP/PET, nuflex 56 mm (619.78 kN) is 17.7 kN away, megaflex 56 mm (712.94) is 75.5 kN away.
    assert nearest_rope_by_mbl(65 * KN_PER_TONNE, material="pp_pet").label == "nuflex 56 mm"
    # 80 t = 784.53 kN: megaflex 60 mm (795.32 kN) is 10.8 kN away.
    assert nearest_rope_by_mbl(80 * KN_PER_TONNE, material="pp_pet").label == "megaflex 60 mm"
    # Hyper XII 32 mm (738.40 kN) is 46.1 kN away, 34 mm (822.92 kN) is 38.4 kN away.
    assert (
        nearest_rope_by_mbl(80 * KN_PER_TONNE, material="hmpe", series="hyper_xii").label
        == "hyper_xii 34 mm"
    )


def test_smallest_rope_with_enough_strength():
    # Tail for HMPE 34 mm (822.920999 kN) at 1.25 x = 1028.65 kN. PP/PET: megaflex 68 mm is 1019.89 kN (short),
    # megaflex 72 mm is 1108.15 kN, and nothing between them is stronger than 1028.65 and weaker than 1108.15.
    assert smallest_rope_with_mbl(1.25 * 822.920999, material="pp_pet").label == "megaflex 72 mm"
    with pytest.raises(ValueError, match="reaches"):
        smallest_rope_with_mbl(1e9, material="pp_pet")


# ---------------------------------------------------------------- berth stiffness


def four_lines(k=100.0, tension=0.0, elevation=0.0):
    """Two lines forward and two aft, mirrored. 3-4-5 in plan: 30 m along x, 40 m toward the berth.

    Forward lines start at x = +20 and lead forward, aft lines at x = -20 and lead aft. Each plan length is 50 m.
    A pair share both ends (count 2).
    """
    return [
        StiffLine("fwd", (20, 0, 0), (50, 40, elevation), k, tension, count=2),
        StiffLine("aft", (-20, 0, 0), (-50, 40, elevation), k, tension, count=2),
    ]


def test_symmetric_four_lines_sway_is_sum_of_k_cos_squared():
    # Plan angle from the sway axis: cos = 0.8, sin = 0.6. No pretension, flat lines.
    # Sway: 4 x 100 x 0.8^2 = 256. Surge: 4 x 100 x 0.6^2 = 144.
    got = berth_stiffness(four_lines())
    assert got.sway == pytest.approx(256.0)
    assert got.surge == pytest.approx(144.0)
    # Sway-surge: forward lines +0.48, aft lines -0.48, so they cancel.
    assert got.matrix[0, 1] == pytest.approx(0.0, abs=1e-9)
    # Sway-yaw cancels the same way (arms +20 and -20, equal sway stiffness).
    assert got.matrix[1, 2] == pytest.approx(0.0, abs=1e-9)
    # Yaw: arm^2 x sway stiffness = 400 x 256 = 102400 kNm/rad.
    assert got.yaw == pytest.approx(102400.0)
    # Surge-yaw: each line gives k x ux x uy x arm = 100 x (+-0.6)(0.8)(+-20) = 960, four lines 3840.
    assert got.matrix[0, 2] == pytest.approx(3840.0)


def test_pretension_adds_transverse_stiffness_and_a_yaw_term():
    # T = 50 kN per line, L = 50 m, T / L = 1 kN/m.
    # Sway: 4 x [100 x 0.64 + 1 x (1 - 0.64)] = 4 x 64.36 = 257.44.
    # Surge: 4 x [100 x 0.36 + 1 x (1 - 0.36)] = 4 x 36.64 = 146.56.
    # Yaw: 400 x 257.44 = 102976, plus the pretension term sum of r.F0 = 4 x (20 x 30) = 2400.
    got = berth_stiffness(four_lines(tension=50.0))
    assert got.sway == pytest.approx(257.44)
    assert got.surge == pytest.approx(146.56)
    assert got.yaw == pytest.approx(105376.0)


def test_elevation_cuts_the_horizontal_stiffness():
    # One line from (0,0,0) to (0,30,40): L = 50, u = (0, 0.6, 0.8). Sway: k x 0.36 = 36 with no pretension.
    # With T = 100 kN: add (T / L) x (1 - 0.36) = 2 x 0.64 = 1.28 sway, and surge (T/L) x 1 = 2.
    flat = berth_stiffness([StiffLine("l", (0, 0, 0), (0, 30, 40), 100.0, 0.0)])
    assert flat.sway == pytest.approx(36.0)
    assert flat.surge == pytest.approx(0.0, abs=1e-12)
    loaded = berth_stiffness([StiffLine("l", (0, 0, 0), (0, 30, 40), 100.0, 100.0)])
    assert loaded.sway == pytest.approx(37.28)
    assert loaded.surge == pytest.approx(2.0)


def test_fender_is_a_one_sided_spring():
    # A fender of 500 kN/m at x = 10 adds 500 to sway, 5000 to sway-yaw and 50000 to yaw, only while in contact
    # (ship side at the reference y, so the preload adds nothing to yaw; see the preload test below).
    base = berth_stiffness(four_lines())
    on = berth_stiffness(four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.05)], ship_side_y_m=0.0)
    off = berth_stiffness(four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.0)])
    assert on.sway - base.sway == pytest.approx(500.0)
    assert on.matrix[1, 2] - base.matrix[1, 2] == pytest.approx(5000.0)
    assert on.yaw - base.yaw == pytest.approx(50000.0)
    assert on.surge == pytest.approx(base.surge)
    assert on.matrix[0, 2] - base.matrix[0, 2] == pytest.approx(-25.0)  # preload 500 x 0.05
    assert on.fenders_engaged == (True,)
    assert off.sway == pytest.approx(base.sway)
    assert off.fenders_engaged == (False,)


def test_reference_point_moves_the_arms():
    # Yaw about x = 20 instead of 0: forward arm 0, aft arm -40. Yaw = 2 x 100 x 0.64 x 40^2 = 204800.
    got = berth_stiffness(four_lines(), reference=(20.0, 0.0))
    assert got.yaw == pytest.approx(204800.0)


def test_matches_a_numerical_derivative_of_the_nonlinear_line_forces():
    # Independent check: move the ship by small x, y and yaw steps, recompute each line's tension from its new
    # length (T = T0 + k dL) and its direction, and difference the forces. Lines differ in elevation, angle and count.
    lines = [
        StiffLine("a", (60, -20, 12), (95, 14, 4), 80.0, 40.0, count=2),
        StiffLine("b", (-55, -8, 9), (-20, 3, 3), 120.0, 65.0),
        StiffLine("c", (-70, -12, 10), (-95, 14, 5), 60.0, 30.0, count=3),
    ]
    ref = (4.0, 1.0)

    def forces(q):
        dx, dy, psi = q
        c, s = math.cos(psi), math.sin(psi)
        out = np.zeros(3)
        for ln in lines:
            r = np.array([ln.fairlead[0] - ref[0], ln.fairlead[1] - ref[1]])
            rot = np.array([c * r[0] - s * r[1], s * r[0] + c * r[1]])
            p = np.array([ref[0] + dx + rot[0], ref[1] + dy + rot[1], ln.fairlead[2]])
            v = np.array(ln.bitt) - p
            length = np.linalg.norm(v)
            tension = ln.pretension_kn + ln.stiffness_kn_per_m * (length - ln.length_m)
            f = ln.count * tension * v / length
            out += [f[0], f[1], rot[0] * f[1] - rot[1] * f[0]]
        return out

    h = 1e-5
    numeric = np.zeros((3, 3))
    for j in range(3):
        step = np.zeros(3)
        step[j] = h
        numeric[:, j] = -(forces(step) - forces(-step)) / (2 * h)
    got = berth_stiffness(lines, reference=ref)
    np.testing.assert_allclose(got.matrix, numeric, rtol=1e-6, atol=1e-5)
    np.testing.assert_allclose(got.matrix, got.matrix.T, atol=1e-12)


def test_line_set_is_checked():
    with pytest.raises(ValueError, match="at least one"):
        berth_stiffness([])
    with pytest.raises(ValueError, match="unique"):
        berth_stiffness([StiffLine("a", (0, 0, 0), (0, 9, 0), 1.0, 0.0)] * 2)
    with pytest.raises(ValueError, match="same point"):
        StiffLine("a", (0, 0, 0), (0, 0, 0), 1.0, 0.0)
    with pytest.raises(ValueError, match="stiffness"):
        StiffLine("a", (0, 0, 0), (0, 9, 0), 0.0, 0.0)
    with pytest.raises(ValueError, match="pretension"):
        StiffLine("a", (0, 0, 0), (0, 9, 0), 1.0, -1.0)


# ---------------------------------------------------------------- natural periods


def test_periods_by_hand():
    # Surge: M = 36 t, K = 144 kN/m, T = 2 pi sqrt(36/144) = pi = 3.141593 s.
    # Sway: M = 36 + 64 = 100 t, K = 256 kN/m, T = 2 pi x 0.625 = 3.926991 s.
    # Yaw: I = 40960 t m2, K = 102400 kNm/rad, T = 2 pi sqrt(0.4) = 3.973835 s.
    stiff = berth_stiffness(four_lines())
    mass = ShipMass(
        mass_t=36.0,
        added_mass_surge_t=0.0,
        added_mass_sway_t=64.0,
        yaw_inertia_tm2=40960.0,
        added_yaw_inertia_tm2=0.0,
    )
    got = natural_periods(stiff, mass)
    assert got.surge_s == pytest.approx(math.pi, abs=1e-5)
    assert got.sway_s == pytest.approx(3.926991, abs=1e-5)
    assert got.yaw_s == pytest.approx(3.973835, abs=1e-5)


def test_coupled_periods_equal_uncoupled_when_stiffness_is_diagonal():
    # Two straight breast lines at x = +-20, k = 100: sway 200, yaw 2 x 400 x 100 = 80000, no surge spring.
    lines = [
        StiffLine("f", (20, 0, 0), (20, 40, 0), 100.0, 0.0),
        StiffLine("a", (-20, 0, 0), (-20, 40, 0), 100.0, 0.0),
    ]
    mass = ShipMass(50.0, 5.0, 150.0, 20000.0, 0.0)
    got = natural_periods(berth_stiffness(lines), mass)
    # Sway: M = 200 t, T = 2 pi sqrt(200/200) = 6.283185 s. Yaw: T = 2 pi sqrt(20000/80000) = pi.
    assert got.sway_s == pytest.approx(2 * math.pi, abs=1e-6)
    assert got.yaw_s == pytest.approx(math.pi, abs=1e-6)
    assert math.isinf(got.surge_s)
    assert sorted(got.coupled_s)[:2] == pytest.approx([math.pi, 2 * math.pi], abs=1e-6)
    assert math.isinf(got.coupled_s[-1])


def test_coupled_periods_by_hand():
    # Sway is uncoupled here. The surge-yaw block has K = [[144, 3840], [3840, 102400]], M = diag(36, 40960).
    # det(K - w2 M) = a w2^2 + b w2 + c with a = 36 x 40960 = 1474560, b = -(36 x 102400 + 40960 x 144) = -9584640
    # and c = 144 x 102400 - 3840^2 = 0: the flat lines are all rank one, so one surge-yaw mode has no spring
    # (the ship can slide along the lines' common direction) and its period is infinite.
    # The other root is w2 = 9584640 / 1474560 = 6.5, so T = 2 pi / sqrt(6.5) = 2.464468 s.
    stiff = berth_stiffness(four_lines())
    got = natural_periods(stiff, ShipMass(36.0, 0.0, 64.0, 40960.0, 0.0))
    assert got.coupled_s[0] == pytest.approx(2.464468, abs=1e-5)
    assert got.coupled_s[1] == pytest.approx(3.926991, abs=1e-5)  # sway, uncoupled
    assert math.isinf(got.coupled_s[2])


def test_coupled_periods_are_finite_with_pretension():
    # Pretension adds transverse stiffness, so every mode has a spring.
    got = natural_periods(berth_stiffness(four_lines(tension=50.0)), ShipMass(36.0, 0.0, 64.0, 40960.0, 0.0))
    assert all(math.isfinite(t) for t in got.coupled_s)


def test_mass_is_checked():
    stiff = berth_stiffness(four_lines())
    with pytest.raises(ValueError, match="mass"):
        natural_periods(stiff, ShipMass(0.0, 0.0, 0.0, 1.0, 0.0))
    with pytest.raises(ValueError, match="added"):
        natural_periods(stiff, ShipMass(1.0, -1.0, 0.0, 1.0, 0.0))


# ---------------------------------------------------------------- tangent stiffness at the pretension, fender preload


def test_line_measured_at_its_pretension_has_tangent_stiffness_ea_over_unstretched_length():
    # The catalogue EA is tension over strain on the unstretched length: T = EA (L - L0) / L0, so dT/dL = EA / L0.
    # A 60 m fairlead-to-bitt line at 7 % MBL: T0 = 0.07 x 900.24588 = 63.017212 kN, strain 63.017212 / 2846.50062
    # = 0.0221385, L0 = 60 / 1.0221385 = 58.700461 m, k = 2846.50062 / 58.700461 = (2846.50062 + 63.017212) / 60
    # = 48.491964 kN/m, 2.2 % above EA / L = 47.441677.
    rope = load_rope("nuflex", 68)
    got = line_stiffness(rope, 60.0, pretension_kn=0.07 * rope.mbl_kn)
    assert got.k_kn_per_m == pytest.approx(48.491964, abs=1e-5)
    assert got.unstretched_length_m == pytest.approx(58.700461, abs=1e-5)
    assert got.equivalent_ea_kn == pytest.approx(2846.50062, rel=1e-8)  # one rope: the rope's own EA
    assert got.at_pretension_kn == pytest.approx(63.017212, abs=1e-6)
    # Without a pretension the lengths are unstretched lengths and k = EA / L as before.
    assert line_stiffness(rope, 60.0).unstretched_length_m == 60.0


def test_line_with_tail_at_its_pretension():
    # HMPE 34 mm 60 m + megaflex 72 mm 11 m at T0 = 57.6045 kN:
    # 1/k = 60 / (19865.1340 + 57.6045) + 11 / (3160.9847 + 57.6045), k = 155.53840 kN/m (153.83916 at T0 = 0).
    # L0 = 60 / (1 + 57.6045 / 19865.1340) + 11 / (1 + 57.6045 / 3160.9847) = 70.629645 m, so EA_eq = k L0 = 10985.622.
    got = line_stiffness(load_rope("hyper_xii", 34), 60.0, load_rope("megaflex", 72), 11.0, pretension_kn=57.6045)
    assert got.k_kn_per_m == pytest.approx(155.53840, abs=1e-4)
    assert got.unstretched_length_m == pytest.approx(70.629645, abs=1e-5)
    assert got.equivalent_ea_kn == pytest.approx(10985.622, abs=1e-2)
    # A single linear law of EA_eq on L0 has the same tension at the design length: EA_eq (71 - L0) / L0 = T0.
    assert got.equivalent_ea_kn * (71.0 - got.unstretched_length_m) / got.unstretched_length_m == pytest.approx(
        57.6045, rel=1e-9
    )


@pytest.mark.parametrize("pretension", [-1.0, math.nan, math.inf])
def test_bad_pretension_is_refused(pretension):
    with pytest.raises(ValueError, match="pretension"):
        line_stiffness(load_rope("nuflex", 68), 60.0, pretension_kn=pretension)


def test_fender_preload_couples_surge_and_yaw_and_stiffens_yaw():
    # Frictionless fender: its reaction R0 = 500 x 0.05 = 25 kN is normal to the ship's side. At x = 10, side at
    # y = 16 from the reference: surge-yaw -R0 = -25 (both ways), yaw + k x^2 + R0 y_side = 50000 + 400 = 50400.
    base = berth_stiffness(four_lines())
    on = berth_stiffness(four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.05)], ship_side_y_m=16.0)
    d = on.matrix - base.matrix
    assert d[0, 2] == pytest.approx(-25.0) and d[2, 0] == pytest.approx(-25.0)
    assert d[2, 2] == pytest.approx(50400.0)
    assert d[1, 1] == pytest.approx(500.0) and d[1, 2] == pytest.approx(5000.0)
    assert d[0, 0] == pytest.approx(0.0) and d[0, 1] == pytest.approx(0.0)
    # A reaction given by the caller (non-linear fender: tangent 500 kN/m, reaction 40 kN) replaces k x compression.
    given = berth_stiffness(
        four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.05, reaction_kn=40.0)], ship_side_y_m=16.0
    )
    assert (given.matrix - base.matrix)[2, 0] == pytest.approx(-40.0)
    assert (given.matrix - base.matrix)[2, 2] == pytest.approx(50000.0 + 40.0 * 16.0)


def test_preloaded_fender_needs_the_ship_side():
    with pytest.raises(ValueError, match="ship_side_y_m"):
        berth_stiffness(four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.05)])
    # An open fender carries no preload, so the side is not needed.
    berth_stiffness(four_lines(), fenders=[Fender(10.0, 500.0, compression_m=0.0)])
    with pytest.raises(ValueError, match="reaction"):
        Fender(10.0, 500.0, compression_m=0.05, reaction_kn=-1.0)
