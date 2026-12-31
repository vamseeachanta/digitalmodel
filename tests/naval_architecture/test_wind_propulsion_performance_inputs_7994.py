"""Wind propulsion performance inputs (F5) and matrix ordering (F6), #7994.

On the reviewed revision the sign checks of ``performance`` let NaN through:
``WindBin`` held a NaN wind speed or angle, ``HullResistance`` a NaN speed or
resistance, ``available_effective_power`` returned a NaN value for a NaN
reference speed or eta_D (and a ZeroDivisionError for eta_D = 0), and
``route_saving`` returned a NaN fuel mass for NaN hours or SFOC.
"""
import math
from fractions import Fraction
from functools import reduce
from operator import add as add_
from dataclasses import replace
from itertools import accumulate, permutations
from random import Random

import numpy as np
import pytest

from digitalmodel.wind_propulsion.aero import AngleCoefficients, Rig
from digitalmodel.wind_propulsion.performance import (
    ForceCell, HullResistance, WindBin, WindMatrixCell, available_effective_power,
    force_matrix, load_circ896_wind_matrix, route_saving,
)
from digitalmodel.wind_propulsion.sources import Source

NAN, INF = math.nan, math.inf
SRC = Source("synthetic curve", "test table", "to verify")
POLAR = AngleCoefficients((0.0, 180.0), (1.5, 1.5), (0.3, 0.3), SRC)
RIG = Rig("wing_sail", 500.0, POLAR, 30.0, 25.0, count=2)
HULL = HullResistance((2.0, 4.0, 6.0, 8.0), (40.0, 160.0, 360.0, 640.0), SRC)
CELLS = [ForceCell(10.5, 90.0, 0.6, 10.0, 0.0)]


@pytest.mark.parametrize("tws, twa, p", [(NAN, 90.0, 0.5), (INF, 90.0, 0.5), (10.0, NAN, 0.5),
                                         (10.0, INF, 0.5), (10.0, 90.0, NAN)])
def test_wind_bin_refuses_non_finite(tws, twa, p):
    with pytest.raises(ValueError):
        WindBin(tws, twa, p)


@pytest.mark.parametrize("speeds, res", [((2.0, NAN), (1.0, 2.0)), ((2.0, INF), (1.0, 2.0)),
                                         ((2.0, 4.0), (NAN, 2.0)), ((2.0, 4.0), (1.0, INF)),
                                         ((-1.0, 4.0), (1.0, 2.0)), ((2.0, 4.0), (-1.0, 2.0))])
def test_hull_resistance_refuses_non_finite_or_negative(speeds, res):
    with pytest.raises(ValueError):
        HullResistance(speeds, res, SRC)


@pytest.mark.parametrize("v_ref, eta", [(NAN, 0.7), (INF, 0.7), (0.0, 0.7), (12.0, NAN),
                                        (12.0, 0.0), (12.0, 1.5)])
def test_available_effective_power_refuses_bad_reference(v_ref, eta):
    with pytest.raises(ValueError):
        available_effective_power(CELLS, v_ref, eta)


@pytest.mark.parametrize("hours, sfoc", [(NAN, 180.0), (INF, 180.0), (-1.0, 180.0),
                                         (100.0, NAN), (100.0, -1.0)])
def test_route_saving_refuses_bad_hours_or_sfoc(hours, sfoc):
    with pytest.raises(ValueError):
        route_saving(RIG, [WindBin(10.0, 90.0, 0.5)], 6.0, HULL, 0.7, hours=hours,
                     sfoc_g_per_kwh=sfoc)


def test_valid_inputs_still_accepted():
    assert WindBin(0.0, 0.0, 0.0).probability == 0.0
    assert HULL.at(6.0) == 360.0
    out = available_effective_power(CELLS, 12.0, 0.7)
    assert out.feff_peff_kw == pytest.approx(0.5144 * 12.0 / 0.7 * 10.0, rel=1e-12)


@pytest.mark.parametrize("scalar", [np.int32, np.int64, np.uint32, np.float32])
def test_numpy_wind_inputs(scalar):
    assert WindBin(scalar(10), scalar(90), 0.5) == WindBin(10, 90, 0.5)
    cell = ForceCell(scalar(10), scalar(90), np.float32(0.5), scalar(10), scalar(2))
    calm = ForceCell(0, 0, 0.5, scalar(0), 0)
    out = available_effective_power([calm, cell], scalar(10), 0.8)
    # MEPC.1/Circ.896 para 2.3.1, top cell only: 0.5144 * 10 / 0.8 * 10 - 2 kW.
    assert (out.q, out.probability_used) == (1, 0.5)
    assert out.feff_peff_kw == pytest.approx(62.3, rel=1e-12)


@pytest.mark.parametrize("bad", [
    np.bool_(True), np.timedelta64(1, "s"), np.complex64(1), np.ma.masked,
    np.float32(NAN), np.float32(INF),
])
def test_wind_bin_refuses_invalid_numpy_scalars(bad):
    with pytest.raises(ValueError, match="tws10_mps"):
        WindBin(bad, 90, 0.5)


def test_equal_force_at_half_weight_in_every_order():
    # H11, MEPC.1/Circ.896 (14 Dec 2021) para 2.3.1, synthetic weights.
    # The assumed angle order selects 135 degrees. Sum FW = 8, sum PW = 1.
    cells = [ForceCell(8, 90, 0.3, 20, 0), ForceCell(5.5, 135, 0.2, 10, 5),
             ForceCell(5.5, 225, 0.5, 10, 0)]
    for order in permutations(cells):
        out = available_effective_power(order, 10, 0.8)
        assert (out.q, out.probability_used) == (2, 0.5)
        assert out.feff_peff_kw == pytest.approx((6.43 * 8 - 1) / 0.5, rel=1e-12)


def test_appendix_2_weights_and_reversed_matrix():
    # MEPC.1/Circ.896 (14 Dec 2021), Appendix 2 Table 1, 5 to 6 m/s.
    matrix = load_circ896_wind_matrix()
    row = {c.twa_deg: c.probability for c in matrix if c.tws10_mps == 5.5}
    assert (row[135], row[225]) == (0.0017, 0.0015)
    cells = force_matrix(replace(RIG, max_aws_mps=25), 12, matrix, resistance_kn=384.192)
    out = available_effective_power(cells, 12)
    assert available_effective_power(cells[::-1], 12) == out
    assert (out.q, out.probability_used) == (1049, 0.5014)
    # H10 independent closed-form sum from the report test, synthetic wing.
    assert out.feff_peff_kw == pytest.approx(0.5144 * 12 / 0.7 * 31.53048874491 / 0.5014, rel=1e-12)


@pytest.mark.parametrize("other", [
    ForceCell(11, 0, 0.4, 10, 0),       # speed takes precedence over angle
    ForceCell(10, 90, 0.5, 10, 0),     # same coordinates, lower W first
    ForceCell(10, 90, 0.4, 10, 3),     # same W, lower drive power first
])
def test_remaining_tie_keys(other):
    cells = [other, ForceCell(10, 90, 0.4, 10, 2), ForceCell(12, 0, 0.1, 20, 0)]
    out = available_effective_power(cells, 10, 0.8)
    assert out == available_effective_power(cells[::-1], 10, 0.8)
    assert (out.q, out.probability_used) == (2, 0.5)
    assert out.feff_peff_kw == pytest.approx((6.43 * 6 - 0.8) / 0.5)


def test_distinct_forces_are_never_rounded_to_a_tie():
    cells = [ForceCell(5, 0, 0.5, 10, 0),
             ForceCell(5, 90, 0.5, math.nextafter(10, 11), 2)]
    assert available_effective_power(cells, 10, 0.8).feff_peff_kw == pytest.approx(64.3 - 2)


def test_half_weight_reached_exactly_and_negative_power_preserved():
    cells = [ForceCell(5, a, 0.05, -1, 0) for a in range(10)]
    out = available_effective_power(cells + [ForceCell(5, 20, 0.5, -2, 0)], 10, 0.8)
    assert (out.q, out.probability_used) == (10, 0.5)
    assert out.feff_peff_kw == pytest.approx(-6.43)


@pytest.mark.parametrize("n", [11, 13, 22, 98])
def test_normalised_equal_weights(n):
    cells = [ForceCell(5, angle, 1 / n, 10, 0) for angle in range(n)]
    out = available_effective_power(cells, 12)
    assert out.q == (n + 1) // 2
    assert out.probability_used == pytest.approx(out.q / n, rel=0, abs=math.ulp(out.q / n))
    assert out.feff_peff_kw == pytest.approx(0.5144 * 12 / 0.7 * 10, rel=1e-12)


def test_three_sixths_reach_half_weight():
    # MEPC.1/Circ.896 (14 Dec 2021) para 2.3.1, synthetic forces.
    # The top three cells have mean force (300 + 200 + 100) / 3 = 200 kN.
    forces = [300, 200, 100, 10, 5, 0]
    cells = [ForceCell(5, angle, 1 / 6, f, 0) for angle, f in enumerate(forces)]
    out = available_effective_power(cells, 12)
    assert (out.q, out.probability_used) == (3, 0.5)
    assert out.feff_peff_kw == pytest.approx(0.5144 * 12 / 0.7 * 200, rel=1e-12)
    assert available_effective_power(cells[:3], 12) == out


def test_count_weights_match_integer_cutoff():
    # Compare count/total weights with the exact integer half-count test.
    rng = Random(7994)
    for _ in range(20):
        counts = [rng.randint(1, 1000) for _ in range(50)]
        total = sum(counts)
        cells = [ForceCell(5, i, count / total, 50 - i, 0) for i, count in enumerate(counts)]
        expected_q = next(i for i, n in enumerate(accumulate(counts), 1) if 2 * n >= total)
        assert available_effective_power(cells, 12).q == expected_q


def test_normalised_decimal_weights():
    # MEPC.1/Circ.896 para 2.3.1. The first two cells carry 4/7 of the
    # probability and have mean force 15 kN, giving 6.43 * 15 = 96.45 kW.
    weights = [0.2, 0.2, 0.3]
    total = sum(weights)
    cells = [ForceCell(5, i, w / total, f, 0) for i, (w, f) in enumerate(zip(weights, [20, 10, 0]))]
    out = available_effective_power(cells, 10, 0.8)
    assert out.q == 2
    assert out.probability_used == pytest.approx(4 / 7, rel=1e-15)
    assert out.feff_peff_kw == pytest.approx(96.45, rel=1e-12)


@pytest.mark.parametrize("size", [20, 100, 300])
def test_normalised_numpy_weights_match_raw_cutoff(size):
    rng = np.random.default_rng(7994)
    for _ in range(10):
        weights = rng.random(size)
        probabilities = weights / weights.sum()
        cells = [ForceCell(5, i, p, size - i, 0) for i, p in enumerate(probabilities)]
        expected_q = np.searchsorted(weights.cumsum(), weights.sum() / 2) + 1
        assert available_effective_power(cells, 12).q == expected_q


def test_half_weight_gap_is_preserved():
    cells = [ForceCell(5, 0, 0.25, 20, 0), ForceCell(5, 90, 0.25 - 1e-14, 10, 0)]
    with pytest.raises(ValueError, match="below"):
        available_effective_power(cells, 12)
    assert available_effective_power(cells + [ForceCell(5, 180, 0.5, 0, 0)], 12).q == 3


def test_total_roundoff_does_not_change_selected_cells():
    # Two cells: the allowance at 1 is 2 * 2**-53 * sum, about 2.2e-16.
    cells = [ForceCell(5, 0, 0.5, 20, 0)]
    expected = available_effective_power(cells, 12)
    over = math.nextafter(0.5, 1)  # total 1 + 1.1e-16
    assert available_effective_power(cells + [ForceCell(5, 90, over, 0, 0)], 12) == expected
    for excess in (1e-14, 1.1e-9):
        with pytest.raises(ValueError, match="above"):
            available_effective_power(cells + [ForceCell(5, 90, 0.5 + excess, 0, 0)], 12)


def _ranked(weights, forces):
    # Distinct forces in descending order; 72 angles per wind speed.
    return [ForceCell(0.5 + i // 72, 5 * (i % 72), float(w), f, 0)
            for i, (w, f) in enumerate(zip(weights, forces))]


def test_remainder_to_half_selects_its_own_cell():
    # Review round 3, case A. The four weights sum exactly to 1/2 - 5.55e-17.
    # Hand: 6.43 * (40*0.1 + 30*0.2 + 20*0.15 + 10*0.05) / 0.5
    #     = 6.43 * 13.5 / 0.5 = 173.610 kW (the 5 kN cell is not used).
    ws = [0.1, 0.2, 0.15, 0.5 - (0.1 + 0.2 + 0.15), 0.5]
    out = available_effective_power(_ranked(ws, [40, 30, 20, 10, 5]), 10, 0.8)
    assert (out.q, out.probability_used) == (4, 0.5)
    assert out.feff_peff_kw == pytest.approx(173.610, rel=1e-12)


def test_remainder_to_one_is_accepted():
    # Review round 3, case B. Cumulative W 0.05, 0.17, 0.32, 0.62, so q = 4.
    # Hand: 6.43 * (2.5 + 5.88 + 7.2 + 14.1) / 0.62 = 6.43 * 29.68 / 0.62
    #     = 307.8103 kW.
    ws = [0.05, 0.12, 0.15, 0.3, 1 - (0.05 + 0.12 + 0.15 + 0.3)]
    out = available_effective_power(_ranked(ws, [50, 49, 48, 47, 46]), 10, 0.8)
    assert out.q == 4
    assert out.probability_used == pytest.approx(0.62, rel=1e-15)
    assert out.feff_peff_kw == pytest.approx(307.8103, rel=1e-6)


def test_hours_normalised_by_numpy_total():
    # Review round 3, case C. Hours total 594.5 h; the first 8 hold 362.2 h
    # (>= 297.25), the first 7 hold 270.7 h, so q = 8. Sum F*h over the first
    # 8 = 16897.7 kN h. Hand: 6.43 * 16897.7 / 362.2 = 299.9785 kW.
    h = np.array([66.8, 38.9, 80.8, 21.5, 9.7, 50.0, 3.0, 91.5, 85.6, 40.0, 44.4, 62.3])
    out = available_effective_power(_ranked(h / h.sum(), range(50, 38, -1)), 10, 0.8)
    assert out.q == 8
    assert out.feff_peff_kw == pytest.approx(299.9785, rel=1e-6)


@pytest.mark.parametrize("mode", ["loop", "numpy"])
def test_seeded_remainders_match_exact_cutoff(mode):
    # Weights k random values then 0.5 - sum and 0.5, or then 1 - sum.
    # The intended q is k + 1 in both cases. "loop" is a plain left-to-right
    # sum, as Python 3.11's sum(); Python 3.12's sum() is compensated.
    rng = Random(f"7994-{mode}")
    add = (lambda xs: reduce(add_, xs)) if mode == "loop" else (lambda xs: float(np.sum(xs)))
    for _ in range(200):
        k = rng.randint(2, 60)
        ws = [round(rng.uniform(0.001, 0.5 / k), 3) for _ in range(k)]
        half = ws + [0.5 - add(ws), 0.5]
        assert available_effective_power(_ranked(half, range(k + 2, 0, -1)), 10, 0.8).q == k + 1
        whole = ws + [1 - add(ws)]
        assert available_effective_power(_ranked(whole, range(k + 1, 0, -1)), 10, 0.8).q == k + 1


@pytest.mark.parametrize("size", [12, 144, 1872])
def test_normalised_matrices_are_never_refused(size):
    # x / x.sum() (NumPy) and x / (left-to-right sum) give the q of the raw
    # values x, found with exact rational sums (allowance n * u * sum).
    rng = np.random.default_rng(size)
    for _ in range(20):
        x = rng.random(size) * 100
        exact = list(accumulate(Fraction(v) for v in x.tolist()))
        expected_q = next(i for i, c in enumerate(exact, 1) if 2 * c >= exact[-1])
        for total in (x.sum(), reduce(add_, x.tolist())):
            cells = _ranked(x / total, range(size, 0, -1))
            assert available_effective_power(cells, 10, 0.8).q == expected_q


def test_normalised_exact_tie_at_half_keeps_raw_cutoff():
    # Review round 3: 18.9174 + 29.9942 == 48.9116 exactly as floats, so the
    # raw x tie at half the total and q = 1. x.sum() = 97.82320000000001, so
    # p[0] = 1/2 - 2**-54; a q * u allowance missed it by 2**-107 (q = 2,
    # 17.497 kW). Hand: 0.5144 * 10 / 0.8 = 6.43 kW/kN, 6.43 * 3 = 19.290 kW.
    x = np.array([48.9116, 18.9174, 29.9942])
    assert Fraction(18.9174) + Fraction(29.9942) == Fraction(48.9116)
    for total in (x.sum(), reduce(add_, x.tolist())):
        p = x / total
        out = available_effective_power(
            [ForceCell(0.5, 5 * i, float(w), 3 - i, 0) for i, w in enumerate(p)], 10, 0.8)
        assert (out.q, out.probability_used) == (1, 0.5)
        assert out.feff_peff_kw == pytest.approx(19.290, rel=1e-12)


def _split_exactly(rng, a, places):
    # Two decimals b, a - b whose floats sum exactly to the float a, or None.
    for _ in range(64):
        b = round(rng.uniform(0, a), places)
        c = round(a - b, places)
        if b > 0 and c > 0 and Fraction(b) + Fraction(c) == Fraction(a):
            return [b, c]
    return None


@pytest.mark.parametrize("size", [3, 12, 144, 1872])
def test_normalised_exact_ties_keep_raw_cutoff(size):
    # Raw decimals whose k leading floats sum exactly to the rest (the same
    # values, size - 2k of them split in two exact parts) keep the raw q = k
    # after x / x.sum() or x / (left-to-right sum).
    rng = Random(size)
    cases = 0
    while cases < 40:
        places = rng.choice((1, 2, 4))
        k = rng.randint(-(-size // 3), size // 2)
        head = [round(rng.uniform(1, 100), places) for _ in range(k)]
        tail, splits = [], size - 2 * k
        for a in rng.sample(head, k):
            parts = _split_exactly(rng, a, places) if splits else None
            splits -= parts is not None
            tail += parts or [a]
        if splits:
            continue
        cases += 1
        x = np.array(head + tail)
        assert len(x) == size and sum(map(Fraction, head)) == sum(map(Fraction, tail))
        for total in (x.sum(), reduce(add_, x.tolist())):
            assert available_effective_power(_ranked(x / total, range(size, 0, -1)), 10, 0.8).q == k


@pytest.mark.parametrize("w, expected_kw", [(0.28, 36.708), (0.29, 36.794)])
def test_complementary_computed_weights_stop_at_half(w, expected_kw):
    # Review round 2: w and 0.5 - w sum to exactly 1/2 as floats, so q = 2.
    # Hand: 0.5144 * 10 / 0.8 = 6.43 kW/kN.
    # w = 0.28: (6.43 * (20*0.28 + 10*0.22) - (90*0.28 + 30*0.22)) / 0.5
    #         = (6.43 * 7.8 - 31.8) / 0.5 = 36.708 kW.
    # w = 0.29: (6.43 * 7.9 - 32.4) / 0.5 = 36.794 kW.
    cells = [ForceCell(5.5, 90, w, 20, 90), ForceCell(5.5, 135, 0.5 - w, 10, 30),
             ForceCell(5.5, 180, 0.5, 9, 0)]
    out = available_effective_power(cells, 10, 0.8)
    assert (out.q, out.probability_used) == (2, 0.5)
    assert out.feff_peff_kw == pytest.approx(expected_kw, rel=1e-12)


@pytest.mark.parametrize("w", [0.28, 0.29])
def test_complementary_weights_through_force_matrix(w):
    matrix = [WindMatrixCell(5.5, 90, w), WindMatrixCell(5.5, 135, 0.5 - w),
              WindMatrixCell(5.5, 180, 0.5)]
    cells = force_matrix(RIG, 10, matrix)
    out = available_effective_power(cells, 10, 0.8)
    assert (out.q, out.probability_used) == (2, 0.5)
    hand = 6.43 * (cells[0].force_kn * w + cells[1].force_kn * (0.5 - w)) / 0.5
    assert out.feff_peff_kw == pytest.approx(hand, rel=1e-12)
    if w == 0.28:  # forces 38.430603 and 17.380852 kN give 187.554820 kW
        assert out.feff_peff_kw == pytest.approx(187.554820, rel=1e-8)


@pytest.mark.parametrize("bad", [NAN, INF, -INF, None, True, False, "0.5"])
@pytest.mark.parametrize("field", ["tws10_mps", "twa_deg", "probability", "force_kn", "power_kw"])
def test_force_cell_refuses_invalid_numbers(field, bad):
    with pytest.raises(ValueError, match=field):
        replace(CELLS[0], **{field: bad})


@pytest.mark.parametrize("field, bad", [
    ("tws10_mps", -1), ("twa_deg", -1), ("twa_deg", 360),
    ("probability", -0.1), ("probability", 1.1), ("power_kw", -1),
])
def test_force_cell_limits(field, bad):
    with pytest.raises(ValueError, match=field):
        replace(CELLS[0], **{field: bad})


@pytest.mark.parametrize("bad", [NAN, INF, None, True, False, "0.7", -1, 0])
def test_matrix_reference_inputs(bad):
    with pytest.raises(ValueError, match="v_ref_kn"):
        available_effective_power(CELLS, bad)
    with pytest.raises(ValueError, match="eta_d"):
        available_effective_power(CELLS, 12, bad)
    wind = [WindMatrixCell(5, 90, 0.6)]
    with pytest.raises(ValueError, match="v_ref_kn"):
        force_matrix(RIG, bad, wind)
    with pytest.raises(ValueError, match="rho"):
        force_matrix(RIG, 12, wind, rho=bad)


@pytest.mark.parametrize("bad", [NAN, INF, True, False, "10", -1])
def test_invalid_resistance_cap(bad):
    with pytest.raises(ValueError, match="resistance_kn"):
        force_matrix(RIG, 12, [WindMatrixCell(5, 90, 0.6)], resistance_kn=bad)


@pytest.mark.parametrize("cells", [None, True, "cells", [], CELLS + [None], CELLS * 2,
                                   [replace(CELLS[0], probability=math.nextafter(0.5, 0))]])
def test_refuse_invalid_matrix_even_after_cutoff(cells):
    with pytest.raises(ValueError, match="cells|probabilities"):
        available_effective_power(cells, 12)


def test_refuse_power_overflow():
    with pytest.raises(ValueError, match="feff_peff_kw"):
        available_effective_power(CELLS, 1e308)
