"""CPT normalisation, module report revision F (#7103): normalise_cpt by hand.

R09 eqs. 2 and 5-7 (as the module docstring cites): Qtn = (qn / pa) (pa / s'v)^n;
Fr = 100 fs / qn; Ic = sqrt((3.47 - log Qtn)^2 + (log Fr + 1.22)^2);
n = 0.381 Ic + 0.05 s'v / pa - 0.15 <= 1. The 1990 method fixes n = 1.
Synthetic inputs (the revision E sounding); the 2009 fixed point is found here
by bisection, independently of the module's iteration.
"""

import math

import pytest

from digitalmodel.geotechnical.cpt import (
    CPTData, EVALUATED, NOT_EVALUATED, correct_cpt, normalise_cpt)

PA = 1.0e5


def _rows():
    data = CPTData([5.0, 10.0, 15.0], [1000.0, 2000.0, 3000.0], [20.0, 30.0, 40.0],
                   area_ratio=0.8, pressure_unit="kPa", u2=[200.0, 300.0, None])
    return correct_cpt(data, total_stress_pa=[90e3, 180e3, 270e3],
                       equilibrium_pore_pressure_pa=[50e3, 100e3, 150e3])


def _ic(qn, fs, sv, n):
    q = (qn / PA) * (PA / sv) ** n
    fr = 100.0 * fs / qn
    return q, fr, math.hypot(3.47 - math.log10(q), math.log10(fr) + 1.22)


def _fixed_point(qn, fs, sv):
    """Bisection on g(n) = min(1, 0.381 Ic(n) + 0.05 s'v / pa - 0.15) - n."""
    def g(n):
        return min(1.0, 0.381 * _ic(qn, fs, sv, n)[2] + 0.05 * sv / PA - 0.15) - n
    lo, hi = 0.0, 1.0
    assert g(lo) > 0 > g(hi)
    for _ in range(200):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if g(mid) > 0 else (lo, mid)
    return (lo + hi) / 2


@pytest.mark.parametrize("index, qn, fs, sv", [(0, 950e3, 20e3, 40e3), (1, 1880e3, 30e3, 80e3)])
def test_1990_fixed_exponent_by_hand(index, qn, fs, sv):
    r = normalise_cpt(_rows(), method="1990")[index]
    q, fr, ic = _ic(qn, fs, sv, 1.0)
    # Row 1: Q = 950 / 40 = 23.75; Fr = 2000 / 950 = 2.105 %; Ic = 2.602.
    assert r.qtn == pytest.approx(q, rel=1e-12)
    assert r.fr_percent == pytest.approx(fr, rel=1e-12)
    assert r.ic == pytest.approx(ic, rel=1e-12)
    assert r.stress_exponent == 1.0 and r.status == EVALUATED


def test_1990_row_one_sits_just_above_the_2_60_boundary():
    r = normalise_cpt(_rows(), method="1990")[0]
    assert round(r.qtn, 3) == 23.750 and round(r.ic, 3) == 2.602
    assert r.zone.startswith("4:")


@pytest.mark.parametrize("index, qn, fs, sv", [(0, 950e3, 20e3, 40e3), (1, 1880e3, 30e3, 80e3)])
def test_2009_iterated_exponent_matches_bisection(index, qn, fs, sv):
    r = normalise_cpt(_rows(), method="2009")[index]
    n = _fixed_point(qn, fs, sv)
    q, fr, ic = _ic(qn, fs, sv, n)
    assert r.stress_exponent == pytest.approx(n, abs=1e-9)
    assert r.qtn == pytest.approx(q, rel=1e-9)
    assert r.ic == pytest.approx(ic, rel=1e-9)
    assert r.fr_percent == pytest.approx(fr, rel=1e-12)
    assert r.status == EVALUATED and r.iterations > 1


def test_row_without_u2_and_iteration_budget_stay_unavailable():
    rows = _rows()
    third = normalise_cpt(rows)[2]
    assert third.status == NOT_EVALUATED and third.qtn is None and third.ic is None
    one = normalise_cpt(rows[:1], max_iterations=1)[0]
    assert one.status == NOT_EVALUATED and "did not converge" in one.reason
