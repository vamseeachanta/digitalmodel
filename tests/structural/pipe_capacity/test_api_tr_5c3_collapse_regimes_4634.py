"""API TR 5C3 collapse selects the regime by D/t (#4634).

Comparators, neither produced by the code under test:
- Tables 5 to 8 of ISO/TR 10400:2007 (identical to API TR 5C3, 1st ed. 2008),
  clause 8.4: printed factors Ac, Bc, Cc, Fc, Gc and D/t limits per grade.
- Hand values computed from Equations (35) to (41) with the unrounded
  Annex E polynomials (E.21) to (E.23) and (E.26), per the review hand-check
  pack on #4634, recomputed independently before implementation.
Pressures are pinned at rel 1e-6 with the regime label (desk ruling).
"""

import pytest

from digitalmodel.asset_integrity.custom.PipeCapacity import API_TR_5C3 as AssetAPI
from digitalmodel.structural.pipe_capacity.api_tr_5c3 import (
    collapse_factors,
    collapse_pressure,
)
from digitalmodel.structural.pipe_capacity.common.PipeCapacity import API_TR_5C3 as CommonAPI
from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import API_TR_5C3 as CustomAPI

COPIES = {"asset_integrity": AssetAPI, "common": CommonAPI, "custom": CustomAPI}

# (D/t, regime, collapse psi) at 80 ksi.
CASES_80KSI = [
    ("C1", 10.0, "yield", 14400.0),
    ("C2", 18.0, "plastic", 6354.906014),
    ("C3", 26.0, "transition", 2674.126743),
    ("C4", 40.0, "elastic", 771.6962525),
    ("C5", 30.9, "transition", 1699.476840),
    ("C6", 31.1, "elastic", 1666.257880),
    ("riser", 21.0 / 0.875, "transition", 3186.315213),
]

# Grade: (fymn psi, Ac, Bc, Cc, Fc, Gc, (D/t)yp, (D/t)pt, (D/t)te), Tables 5 to 8.
TABLES_5_TO_8 = {
    "H40": (40e3, 2.950, 0.0465, 754, 2.063, 0.0325, 16.40, 27.01, 42.64),
    "J55": (55e3, 2.991, 0.0541, 1206, 1.989, 0.0360, 14.81, 25.01, 37.21),
    "L-N-80": (80e3, 3.071, 0.0667, 1955, 1.998, 0.0434, 13.38, 22.47, 31.02),
    "P110": (110e3, 3.181, 0.0819, 2852, 2.066, 0.0532, 12.44, 20.41, 26.22),
}


@pytest.mark.parametrize("name,d_over_t,regime,expected", CASES_80KSI,
                         ids=[c[0] for c in CASES_80KSI])
def test_hand_check_cases(name, d_over_t, regime, expected):
    result = collapse_pressure(d_over_t, 80e3)
    assert result.regime == regime
    assert result.pressure == pytest.approx(expected, rel=1e-6, abs=0)


@pytest.mark.parametrize("grade", sorted(TABLES_5_TO_8))
def test_factors_match_printed_tables(grade):
    fymn, a, b, c, f, g, xyp, xpt, xte = TABLES_5_TO_8[grade]
    factors = collapse_factors(fymn)
    # Printed precision: three decimals for Ac and Fc, four for Bc and Gc,
    # whole psi for Cc and two decimals for the D/t limits.
    assert factors.A == pytest.approx(a, abs=0.0005)
    assert factors.B == pytest.approx(b, abs=0.00005)
    assert factors.C == pytest.approx(c, abs=0.5)
    assert factors.F == pytest.approx(f, abs=0.0005)
    assert factors.G == pytest.approx(g, abs=0.00005)
    assert factors.d_over_t_yp == pytest.approx(xyp, abs=0.005)
    assert factors.d_over_t_pt == pytest.approx(xpt, abs=0.005)
    assert factors.d_over_t_te == pytest.approx(xte, abs=0.005)


@pytest.mark.parametrize("fymn", [40e3, 55e3, 80e3, 110e3])
def test_regimes_meet_at_each_boundary(fymn):
    factors = collapse_factors(fymn)
    for boundary in (factors.d_over_t_yp, factors.d_over_t_pt, factors.d_over_t_te):
        below = collapse_pressure(boundary * (1 - 1e-12), fymn).pressure
        above = collapse_pressure(boundary * (1 + 1e-12), fymn).pressure
        assert below == pytest.approx(above, rel=1e-9)


def test_elastic_formula_alone_overstates_the_riser_case():
    elastic_only = 46.95e6 / (24.0 * 23.0 ** 2)
    assert elastic_only == pytest.approx(3698.015123, rel=1e-6)
    assert collapse_pressure(24.0, 80e3).pressure < 0.87 * elastic_only


@pytest.mark.parametrize("d_over_t,fymn", [
    (1.0, 80e3), (0.5, 80e3), (float("nan"), 80e3), (24.0, 0.0), (24.0, -80e3),
    (24.0, float("inf")), (24.0, True),
])
def test_invalid_inputs_are_refused(d_over_t, fymn):
    with pytest.raises(ValueError):
        collapse_pressure(d_over_t, fymn)


@pytest.mark.parametrize("fymn", [39_999.0, 180_001.0, 552.0])
def test_yield_strength_outside_the_tabulated_grades_is_refused(fymn):
    # 552 is an 80 ksi grade entered in MPa by mistake.
    with pytest.raises(ValueError, match=r"40,000 to 180,000 psi"):
        collapse_pressure(24.0, fymn)


@pytest.mark.parametrize("fymn", [40_000.0, 180_000.0])
def test_yield_strength_range_ends_are_accepted(fymn):
    assert collapse_pressure(24.0, fymn).pressure > 0


def _cfg(od, wt, smys=80e3):
    flag = "Outer_Pipe"
    material = {} if smys is None else {"Material": {"SMYS": smys}}
    return {
        flag: {"Geometry": {"Nominal_OD": od, "Nominal_ID": od - 2 * wt, "Design_WT": wt},
               **material},
        "Design": [{"ExternalPressure": {flag: 1000.0}, "InternalPressure": {flag: 0.0}}],
    }


@pytest.mark.parametrize("copy", sorted(COPIES))
@pytest.mark.parametrize("name,d_over_t,regime,expected", CASES_80KSI,
                         ids=[c[0] for c in CASES_80KSI])
def test_all_three_copies_agree(copy, name, d_over_t, regime, expected):
    od = 21.0
    api = COPIES[copy](_cfg(od, 0.875), "Outer_Pipe", 0)
    assert api.get_collapse_pressure(t=od / d_over_t) == pytest.approx(expected, rel=1e-6, abs=0)
    assert api.collapse_regime == regime


@pytest.mark.parametrize("copy", sorted(COPIES))
def test_copies_refuse_a_yield_strength_in_mpa(copy):
    api = COPIES[copy](_cfg(21.0, 0.875, smys=552.0), "Outer_Pipe", 0)
    with pytest.raises(ValueError, match="psi"):
        api.get_collapse_pressure()


@pytest.mark.parametrize("copy", sorted(COPIES))
def test_copies_need_the_yield_strength(copy):
    api = COPIES[copy](_cfg(21.0, 0.875, smys=None), "Outer_Pipe", 0)
    with pytest.raises(ValueError, match="SMYS"):
        api.get_collapse_pressure()
