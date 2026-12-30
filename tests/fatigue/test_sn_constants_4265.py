"""S-N constants corrected or withdrawn under #4265 (comment of 19 Dec 2026).

Sources: llm-wiki PR #1066, "Fatigue S-N Curves and Code-to-Code Variation",
which reads BS 7608:2014 (16.3.4, Tables 18 and 20) and API RP 2A-WSD, 21st
edition with Supplements 1 to 3 (5.5.1, Table 5.5.1-1). Every expected value
below is worked by hand in the docstring from N = 10**log_a / S**m.
"""

import math
import re

import pytest

from digitalmodel.fatigue.sn_library import (
    SOURCE_LOCATOR_NOT_RECORDED,
    UnconfirmedSNCurveError,
    get_catalog,
    get_library_curve,
)
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

#: The seven ASME VIII-2 rows, withdrawn under #5621.
ASME_CLASSES = [
    "Ferritic-110", "Ferritic-130", "Austenitic-110", "Austenitic-160",
    "Welded-63", "Welded-40", "Bolting-110",
]


# ---------------------------------------------------------------------------
# BS 7608 free corrosion: factor of 3 on life (was 2)
# ---------------------------------------------------------------------------

def test_bs7608_class_d_free_corrosion_worked_case():
    """BS 7608:2014 16.3.4 / Table 20, class D, 50 MPa:
    log a = 12.18 - log10(3) = 11.70288; N = 10**11.70288 / 50**3
    = 5.04520e11 / 1.25e5 = 4.03616e6 cycles.
    Table 20 gives 5.07e11 (from C2 = 1.52e12): 4.056e6, within 0.5 %.
    Before #4265 the library gave 10**11.88 / 1.25e5 = 6.0656e6 (1.50 times)."""
    curve = get_library_curve("BS7608:D:free_corrosion")
    assert curve.m1 == 3.0
    assert curve.log_a1 == pytest.approx(11.70288, abs=1e-5)
    assert curve.cycles(50.0) == pytest.approx(4_036_163, rel=1e-6)
    assert curve.cycles(50.0) == pytest.approx(5.07e11 / 50.0**3, rel=0.005)


@pytest.mark.parametrize("cls", ["B", "C", "D", "E", "F", "F2", "G", "G2", "W1"])
def test_bs7608_free_corrosion_is_one_third_of_air_first_segment(cls):
    # Class B (plain steel) is first downgraded to class C (16.3.4, #5230).
    air = get_library_curve(f"BS7608:{'C' if cls == 'B' else cls}:air")
    fc = get_library_curve(f"BS7608:{cls}:free_corrosion")
    s = 150.0  # above every class's knee, so air uses its first segment
    assert fc.cycles(s) == pytest.approx(air.cycles(s) / 3.0, rel=2e-4)
    assert fc.m2 is None and fc.endurance_limit is None


def test_bs7608_s1_free_corrosion_refuses():
    with pytest.raises(UnconfirmedSNCurveError, match="Table 20.*S1"):
        get_library_curve("BS7608:S1:free_corrosion")
    rec = next(c for c in get_catalog().curves if c.curve_id == "BS7608:S1:free_corrosion")
    with pytest.raises(UnconfirmedSNCurveError):
        rec.cycles(50.0)


# ---------------------------------------------------------------------------
# API RP 2A-WSD: WJ added; 2014-labelled curves (incl. ET) refuse
# ---------------------------------------------------------------------------

@pytest.mark.parametrize(
    "stress,expected",
    [
        # m = 3 segment: 10**12.48 / 100**3 = 3.019952e12 / 1e6 = 3.019952e6
        (100.0, 3_019_952),
        # m = 5 segment: 10**16.13 / 50**5 = 1.348963e16 / 3.125e8 = 4.316681e7
        (50.0, 43_166_806),
    ],
)
def test_api_wj_worked_case(stress, expected):
    rec = get_library_curve("API-RP-2A:WJ:air")
    assert rec.cycles(stress) == pytest.approx(expected, rel=1e-6)
    assert calculate_endurance(get_curve("API-RP-2A:WJ:air"), stress) == pytest.approx(
        expected, rel=1e-6
    )


def test_api_wj_constants_and_knee():
    """Table 5.5.1-1: 12.48, m = 3 to 1e7; 16.13, m = 5. Knee at
    (10**12.48 / 1e7)**(1/3) = 10**1.826667 = 67.09 MPa; the stated 16.13
    meets it within 0.004 in log10 N (16.13 - 5 * 1.826667 = 6.99667). Reference thickness 16 mm, exponent 0.25 (5.5.2)."""
    rec = get_library_curve("API-RP-2A:WJ:air")
    assert (rec.m1, rec.log_a1, rec.m2, rec.log_a2) == (3.0, 12.48, 5.0, 16.13)
    assert rec.n_transition == 1e7
    assert rec.switch_stress == pytest.approx(67.0914, abs=1e-4)
    log_n_second = rec.log_a2 - rec.m2 * math.log10(rec.switch_stress)
    assert log_n_second == pytest.approx(6.99667, abs=1e-5)
    assert rec.endurance_limit is None
    assert (rec.thickness_ref, rec.thickness_exponent) == (16.0, 0.25)


@pytest.mark.parametrize("cls", ["X", "X'", "E", "ET", "K", "K2"])
def test_api_2014_labelled_curves_refuse(cls):
    curve_id = f"API-RP-2A:{cls}:air"
    with pytest.raises(UnconfirmedSNCurveError, match="2014.*API-RP-2A:WJ:air"):
        get_library_curve(curve_id)
    with pytest.raises(UnconfirmedSNCurveError):
        get_curve(curve_id)
    rec = next(c for c in get_catalog().curves if c.curve_id == curve_id)
    with pytest.raises(UnconfirmedSNCurveError):
        rec.cycles(50.0)


# ---------------------------------------------------------------------------
# Guard: every curve carries a source reference
# ---------------------------------------------------------------------------

_LOCATOR = re.compile(
    r"\b(Tables?|[Cc]lause|Section|Annex|Appendix|Figures?)\s+[A-Z0-9]"
)


def test_every_curve_carries_a_source_reference():
    missing = [c.curve_id for c in get_catalog().curves if len(c.source.strip()) < 10]
    assert missing == []


def test_every_curve_source_names_a_table_or_clause():
    missing = [
        c.curve_id
        for c in get_catalog().curves
        if c.standard not in SOURCE_LOCATOR_NOT_RECORDED and not _LOCATOR.search(c.source)
    ]
    assert missing == []


def test_standards_without_a_locator_are_pinned():
    # Only shrink this set, by recording the table locator in the source.
    assert SOURCE_LOCATOR_NOT_RECORDED == {"HSE OTH 92 390"}
    for c in get_catalog().curves:
        if c.standard in SOURCE_LOCATOR_NOT_RECORDED:
            assert "locator not recorded" in c.source


def test_unconfirmed_curves_are_exactly_the_withdrawn_sets():
    unconfirmed = sorted(c.curve_id for c in get_catalog().curves if c.unconfirmed)
    assert unconfirmed == sorted(
        [f"API-RP-2A:{cls}:air" for cls in ["X", "X'", "E", "ET", "K", "K2"]]
        + ["BS7608:S1:free_corrosion"]
        + [f"ISO19902:T{i}:seawater_cp" for i in range(1, 9)]
        + [f"ABS:{cls}:{env}" for cls in "ACDG" for env in ("air", "seawater_cp")]
        + [f"ASME-VIII:{cls}:air" for cls in ASME_CLASSES]
    )


# ---------------------------------------------------------------------------
# ASME VIII-2 rows: unchecked against Annex 3-F, refuse to run (#5621)
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("cls", ASME_CLASSES)
def test_asme_viii_library_curves_refuse(cls):
    curve_id = f"ASME-VIII:{cls}:air"
    with pytest.raises(UnconfirmedSNCurveError, match="5621"):
        get_library_curve(curve_id)
    rec = next(c for c in get_catalog().curves if c.curve_id == curve_id)
    with pytest.raises(UnconfirmedSNCurveError, match="amplitude"):
        rec.cycles(100.0)


def test_asme_viii_rows_disagree_with_their_own_knee():
    # Ferritic-110 by hand: log a = 13.60, m = 3.5, stated fatigue limit
    # 82.7 MPa, stated knee 1e6 cycles.
    #   S(1e6) = 10**((13.60 - 6) / 3.5) = 10**2.1714 = 148.4 MPa, not 82.7.
    #   N(82.7) = 10**(13.60 - 3.5 * log10(82.7)) = 10**6.889 = 7.74e6.
    # Bolting-110: N(48.3) = 10**(17.90 - 5 * 1.683947) = 10**9.480264
    #   = 3,021,790,463 cycles (the largest).
    # Austenitic-110: N(93.1) = 10**(13.50 - 3.5 * 1.968950) = 10**6.608676
    #   = 4,061,403 cycles (the smallest).
    # Every row reaches its fatigue limit between about 4.06 million and
    # 3.02 billion cycles, so the constants are not the curves they are
    # labelled as (#5886 review: the bound was misstated as 3e9).
    hand = {
        "Ferritic-110": 7.74e6, "Austenitic-110": 4.061403e6,
        "Bolting-110": 3.021790e9,
    }
    n_at_limits = []
    for c in get_catalog().curves:
        if not c.curve_id.startswith("ASME-VIII:"):
            continue
        assert c.n_transition == 1e6
        n_at_limit = 10 ** (c.log_a1 - c.m1 * math.log10(c.endurance_limit))
        n_at_limits.append(n_at_limit)
        if c.curve_class in hand:
            assert n_at_limit == pytest.approx(hand[c.curve_class], rel=1e-2)
    assert min(n_at_limits) == pytest.approx(4.061403e6, rel=1e-6)
    assert max(n_at_limits) == pytest.approx(3.021790e9, rel=1e-6)


def test_asme_refusal_states_the_bounds_it_tests():
    # The refusal text must state the range the test above computes
    # (#5886 review: it said "between 4e6 and 3e9", which excludes
    # Bolting-110 at 3.02e9).
    rec = next(c for c in get_catalog().curves if c.curve_id == "ASME-VIII:Bolting-110:air")
    assert "3e9" not in rec.unconfirmed
    assert "4.06 million" in rec.unconfirmed
    assert "3.02 billion" in rec.unconfirmed
