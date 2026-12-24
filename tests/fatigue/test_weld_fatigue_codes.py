"""Weld fatigue by EN 1993-1-9 and AWS D1.1 beside the DNV-RP-C203 engine."""

import math

import numpy as np
import pytest

from digitalmodel.fatigue import weld_code_data as data
from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.weld_fatigue_codes import (
    AwsShearCurve,
    aws_endurance,
    detail_categories,
    en1993_endurance,
    weld_fatigue_comparison,
)
from digitalmodel.fatigue.weld_fatigue_quickcheck import (
    StressBin,
    weld_fatigue_quickcheck,
)


def test_en_direct_stress_points_of_clause_7_1():
    """Category 80: 80 MPa at 2e6, 0.737 x 80 = 58.94 at 5e6 and
    0.549 x 58.94 = 32.37 at 1e8 cycles."""
    assert en1993_endurance(80.0, 80) == pytest.approx(2e6)
    assert en1993_endurance(58.95, 80) == pytest.approx(5e6, rel=1e-3)
    assert en1993_endurance(58.9, 80) == math.inf
    assert en1993_endurance(32.38, 80, variable_amplitude=True) == pytest.approx(1e8, rel=2e-3)
    assert en1993_endurance(32.3, 80, variable_amplitude=True) == math.inf
    # 160 MPa: 2e6 / 2**3
    assert en1993_endurance(160.0, 80) == pytest.approx(2.5e5)


def test_en_shear_points_of_clause_7_1():
    """Category 80 in shear: m = 5, cut-off 0.457 x 80 = 36.58 MPa at 1e8."""
    assert en1993_endurance(160.0, 80, stress_kind="shear") == pytest.approx(2e6 / 32)
    assert en1993_endurance(36.59, 80, stress_kind="shear") == pytest.approx(1e8, rel=2e-3)
    assert en1993_endurance(36.5, 80, stress_kind="shear") == math.inf


@pytest.mark.parametrize("cat", data.EN_DIRECT_CATEGORIES)
def test_en_matches_the_sn_library(cat):
    """One engine: same curve as the library within its 3-decimal rounding."""
    rec = get_library_curve(f"EC3:Cat{cat}:air")
    for ratio in (2.0, 1.0, 0.6):
        s = ratio * cat
        assert en1993_endurance(s, cat, variable_amplitude=True) == pytest.approx(
            rec.cycles(s), rel=3e-3
        )


def test_aws_category_e_public_example():
    """C. C. Fu, University of Maryland, 'Fatigue Design for Steel Bridges':
    Category E, N = 372.3e6 cycles, (11.0e8/3.723e8)**(1/3) = 1.43 ksi,
    threshold 4.5 ksi."""
    s = (11.0e8 / 3.723e8) ** (1 / 3)
    assert s == pytest.approx(1.43, abs=0.01)
    n = aws_endurance(s * data.KSI_TO_MPA, "E", apply_threshold=False)
    assert n == pytest.approx(3.723e8)
    assert aws_endurance(4.4 * data.KSI_TO_MPA, "E") == math.inf


@pytest.mark.parametrize("cat, cf", [("B", 120.0), ("C", 44.0), ("C'", 44.0)])
def test_aws_constants_second_public_source(cat, cf):
    """Caltrans Bridge Design Practice 6.1 (Oct 2022) Table 6.1.8-2 lists A and
    the resistance at N = 438 000: B 30.15 ksi, C and C' 21.58 ksi."""
    expected = {"B": 30.15, "C": 21.58, "C'": 21.58}[cat]
    assert data.AWS_CATEGORIES[cat].cf_1e8_ksi3 == cf
    n = aws_endurance(expected * data.KSI_TO_MPA, cat, apply_threshold=False)
    assert n == pytest.approx(438_000, rel=2e-3)


@pytest.mark.parametrize("cat", [c for c in data.AWS_CATEGORIES if c != "C'"])
def test_library_aws_curves_use_the_same_data(cat):
    rec = get_library_curve(f"AWS-D1.1:{cat}:air")
    s = 2.0 * data.AWS_CATEGORIES[cat].threshold_mpa
    assert rec.cycles(s) == pytest.approx(aws_endurance(s, cat), rel=2e-3)
    # Stored to 0.1 MPa, rounded down: never above ksi x 6.894757.
    exact = data.AWS_CATEGORIES[cat].threshold_ksi * 6.894757
    assert 0.0 <= exact - rec.endurance_limit < 0.1


#: StandardSNCurves class name of each library category.
_SN_CURVES_CLASS = {"A": "A", "B": "B", "B'": "B1", "C": "C", "D": "D", "E": "E", "E'": "E1"}


@pytest.mark.parametrize("cat", list(_SN_CURVES_CLASS))
def test_standard_curve_is_finite_just_above_the_exact_threshold(cat):
    """A range above the threshold in ksi has a finite life in every engine.

    A: 24 ksi = 165.4742 MPa. Stored as 165.5 it made 165.487 MPa infinite in
    StandardSNCurves, while aws_endurance gave 1.806e6 cycles."""
    from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves

    s = data.AWS_CATEGORIES[cat].threshold_ksi * 6.894757 * (1 + 1e-4)
    curve = StandardSNCurves.get_curve("AWS", _SN_CURVES_CLASS[cat])
    n = float(np.asarray(curve.get_allowable_cycles(s)).ravel()[0])
    assert math.isfinite(n)
    assert n == pytest.approx(aws_endurance(s, cat), rel=2e-3)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -10.0])
@pytest.mark.parametrize(
    "helper",
    [
        data.en_longitudinal_attachment,
        data.en_transverse_attachment,
        data.aws_longitudinal_attachment,
        data.en_butt_size_effect,
        lambda x: data.en_cruciform_toe(x, 30.0),
        lambda x: data.en_cruciform_toe(150.0, x),
    ],
    ids=["en_long", "en_trans", "aws_long", "en_butt", "cruciform_l", "cruciform_t"],
)
def test_table_helpers_refuse_non_finite_or_non_positive(helper, bad):
    with pytest.raises(ValueError):
        helper(bad)


def test_table_helpers_accept_numpy_integers():
    assert data.en_longitudinal_attachment(np.int32(150)) == 56
    assert data.aws_longitudinal_attachment(np.int32(75)) == "D"
    assert data.en_butt_size_effect(np.int32(50)) == pytest.approx(0.5**0.2)


@pytest.mark.parametrize("bad", [True, np.True_, np.array(80.0)])
def test_supplied_en_category_refuses_booleans_and_arrays(bad):
    with pytest.raises(TypeError):
        weld_fatigue_comparison(
            [StressBin(58.0, 2e6)], "transverse_attachment", attachment_length_mm=20,
            en_gamma_mf=1.1, en_category=bad,
        )


@pytest.mark.parametrize("cat", [c for c in data.AWS_CATEGORIES if c != "C'"])
def test_aws_records_are_marked_assumed_not_checked(cat):
    """No AWS D1.1 edition was read for the fatigue constants (review round 2)."""
    rec = get_library_curve(f"AWS-D1.1:{cat}:air")
    assert "assumed" in rec.note and "AASHTO" in rec.note
    assert "checked against" not in rec.note.replace("not checked against", "")
    assert data.AWS_VALUE_STATUS.startswith("assumed")


def test_steelconstruction_info_bridge_example():
    """steelconstruction.info 'Worked example of fatigue assessment for a 3-span
    bridge': 58 MPa damage-equivalent range at 2e6 cycles, strength factor 1.1.
    Stiffener, category 80: 80/1.1 = 73 MPa, adequate. Welded bearing plate,
    category 40: 40/1.1 = 36 MPa, not adequate."""
    def run(category):
        return weld_fatigue_comparison(
            [StressBin(58.0, 2e6)], "transverse_attachment", attachment_length_mm=20,
            en_gamma_mf=1.1, en_category=category, design_life_years=1.0,
        )["en1993_1_9"]

    # One constant range: 58 exceeds 0.737 x 80/1.1 = 53.6 MPa.
    assert run(80).damage_design_life == pytest.approx((58 / (80 / 1.1)) ** 3)
    assert run(80).status == "PASS"
    assert run(40).damage_design_life == pytest.approx((58 / (40 / 1.1)) ** 3)
    assert run(40).status == "FAIL"


def test_side_by_side_two_bin_hand_calculation():
    """Longitudinal gusset, L = 150 mm: EN 56, AWS E, DNV F1. One year holds
    1e5 cycles at 60 MPa and 1e6 at 30 MPa; gamma_Mf = 1.15; 10-year life."""
    bins = [StressBin(60.0, 1e5), StressBin(30.0, 1e6)]
    out = weld_fatigue_comparison(
        bins, "longitudinal_attachment", attachment_length_mm=150,
        en_gamma_mf=1.15, design_life_years=10.0,
    )
    en, aws, dnv = out["en1993_1_9"], out["aws_d11"], out["dnv_rp_c203"]
    assert (en.category, aws.category, dnv.category) == ("56", "E", "F1")

    c = 56 / 1.15  # 48.70 MPa; CAFL 35.88 MPa; cut-off 19.71 MPa
    d = c * 0.4 ** (1 / 3)
    hand_en = 10 * (1e5 / (2e6 * (c / 60) ** 3) + 1e6 / (5e6 * (d / 30) ** 5))
    assert en.damage_design_life == pytest.approx(hand_en)

    a = 11.0e8 * 6.894757**3  # 60 MPa is above 31.0 MPa, so both bins count
    hand_aws = 10 * (1e5 * 60**3 + 1e6 * 30**3) / a
    assert aws.damage_design_life == pytest.approx(hand_aws)
    assert aws.life_years == pytest.approx(10 / hand_aws)

    ref = weld_fatigue_quickcheck(bins, "F1", design_life_years=10.0)
    assert dnv.damage_design_life == pytest.approx(ref.total_damage)


def test_all_ranges_below_the_limits_give_infinite_life():
    out = weld_fatigue_comparison(
        [StressBin(20.0, 1e8), StressBin(10.0, 1e8)], "longitudinal_attachment",
        attachment_length_mm=150, en_gamma_mf=1.0,
    )
    for code in ("en1993_1_9", "aws_d11"):
        assert out[code].infinite_life and out[code].life_years is None
        assert out[code].damage_design_life == 0


@pytest.mark.parametrize(
    "length, en, aws, dnv",
    [(40, "80", "C", "E"), (60, "71", "D", "F"), (90, "63", "D", "F"),
     (100, "63", "E", "F"), (150, "56", "E", "F1"), (400, "56", "E", "G")],
)
def test_longitudinal_attachment_categories(length, en, aws, dnv):
    c = detail_categories("longitudinal_attachment", attachment_length_mm=length)
    assert (c.en1993_1_9.category, c.aws_d11.category, c.dnv_rp_c203.category) == (
        en, aws, dnv
    )


@pytest.mark.parametrize(
    "length, t, cat",
    [(40, 60, 80), (80, 60, 71), (100, 60, 63), (120, 60, 56), (150, 20, 56),
     (150, 60, 50), (250, 25, 50), (250, 60, 45), (400, 30, 50), (400, 50, 45),
     (400, 60, 40)],
)
def test_en_cruciform_toe_rows_of_table_8_5(length, t, cat):
    assert data.en_cruciform_toe(length, t) == cat


def test_butt_weld_size_effect():
    """Table 8.3: k_s = (25/50)**0.2 = 0.8706 at 50 mm, 1 up to 25 mm."""
    assert detail_categories("butt_as_welded", thickness_mm=50).en_size_effect == (
        pytest.approx(0.8706, abs=1e-4)
    )
    assert detail_categories("butt_as_welded", thickness_mm=25).en_size_effect == 1.0


def test_unestablished_values_are_not_guessed():
    out = weld_fatigue_comparison(
        [StressBin(90.0, 1e5)], "throat_longitudinal_shear", en_gamma_mf=1.15
    )
    assert out["en1993_1_9"].category == "80"
    for code in ("aws_d11", "dnv_rp_c203"):
        assert out[code].status == "NOT_EVALUATED"
        assert out[code].damage_design_life is None
        assert "to verify" in out[code].notes[0]


def test_aws_category_f_from_supplied_curve():
    """Synthetic curve (not code values): N = (1000/100)**5 = 1e5 cycles."""
    curve = AwsShearCurve(1000.0, 5.0, 50.0, "synthetic test curve")
    out = weld_fatigue_comparison(
        [StressBin(100.0, 2.5e4)], "throat_longitudinal_shear", en_gamma_mf=1.15,
        design_life_years=1.0, aws_shear_curve=curve,
    )["aws_d11"]
    assert out.damage_design_life == pytest.approx(0.25)
    assert "synthetic" in out.notes[1]


def test_dnv_design_fatigue_factor_sets_allowable_damage():
    out = weld_fatigue_comparison(
        [StressBin(90.0, 1e4)], "butt_as_welded", thickness_mm=20, en_gamma_mf=1.15,
        dnv_design_fatigue_factor=3.0,
    )["dnv_rp_c203"]
    assert out.allowable_damage == pytest.approx(1 / 3)


@pytest.mark.parametrize("factor", [0.5, 0.999, float("nan")])
def test_dnv_design_fatigue_factor_below_one_rejected(factor):
    """As fatigue.design_fatigue_factor: 0.5 would let damage up to 2 pass."""
    with pytest.raises(ValueError, match="dnv_design_fatigue_factor"):
        weld_fatigue_comparison(
            [StressBin(90.0, 1e4)], "butt_as_welded", thickness_mm=20,
            en_gamma_mf=1.15, dnv_design_fatigue_factor=factor,
        )


def test_dnv_design_fatigue_factor_numpy_integer_accepted():
    np = pytest.importorskip("numpy")
    out = weld_fatigue_comparison(
        [StressBin(90.0, 1e4)], "butt_as_welded", thickness_mm=20,
        en_gamma_mf=1.15, dnv_design_fatigue_factor=np.int32(1),
    )["dnv_rp_c203"]
    assert out.allowable_damage == pytest.approx(1.0)


@pytest.mark.parametrize(
    "kwargs, match",
    [({"en_gamma_mf": 0.0}, "en_gamma_mf"),
     ({"en_gamma_mf": 1.0, "aws_category": "Z"}, "AWS category")],
)
def test_invalid_inputs(kwargs, match):
    with pytest.raises(ValueError, match=match):
        weld_fatigue_comparison(
            [StressBin(50.0, 1e5)], "longitudinal_attachment",
            attachment_length_mm=50, **kwargs,
        )


def test_missing_dimension_is_requested():
    with pytest.raises(ValueError, match="attachment_length_mm"):
        detail_categories("longitudinal_attachment")
