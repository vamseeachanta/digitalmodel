"""F2/F3 goldens from the F1 validation record and Decimal re-evaluation; #1148.

The approved fallback retains the fixed-end axial base equations and leaves
the unverified OPB brace equation unchanged. These are factor-wiring tests,
not validation of a complete general-fixity or OPB brace model.
"""

import math

import numpy as np
import pytest

from digitalmodel.fatigue import scf_library as scf


def test_f2_formula_and_independent_decimal_golden():
    # Independent 50-digit Decimal evaluation: 0.8649930157714557586676...
    expected = 1 - (1.43 * 0.5 - 0.97 * 0.5**2 - 0.03) * 12**0.04 * math.exp(
        -0.71 * 12**-1.38 * 5**2.5
    )
    actual = scf.short_chord_factor_f2(0.5, 12, 5)
    assert actual == pytest.approx(expected, rel=1e-12)
    assert actual == pytest.approx(0.8649930157714558, rel=1e-12)
    assert actual == pytest.approx(0.865, abs=0.0005)


def test_f3_formula_and_independent_decimal_golden():
    # Independent 50-digit Decimal evaluation: 0.9111116947671575262172...
    expected = 1 - 0.55 * 0.5**1.8 * 12**0.16 * math.exp(
        -0.49 * 12**-0.89 * 5**1.8
    )
    actual = scf.short_chord_factor_f3(0.5, 12, 5)
    assert actual == pytest.approx(expected, rel=1e-12)
    assert actual == pytest.approx(0.9111116947671575, rel=1e-12)
    assert actual == pytest.approx(0.911, abs=0.0005)


@pytest.mark.parametrize("factor_name", ["short_chord_factor_f2", "short_chord_factor_f3"])
@pytest.mark.parametrize("alpha", [12.0, 20.0])
def test_long_chord_factors_are_exactly_one(factor_name, alpha):
    assert getattr(scf, factor_name)(0.5, 12, alpha) == 1.0


@pytest.mark.parametrize("factor_name", ["short_chord_factor_f2", "short_chord_factor_f3"])
def test_short_chord_boundary_still_uses_formula(factor_name):
    assert getattr(scf, factor_name)(0.5, 12, 11.999) < 1.0


@pytest.mark.parametrize("factor_name", [
    "short_chord_factor_f1", "short_chord_factor_f2", "short_chord_factor_f3",
])
def test_factors_are_public_exports(factor_name):
    import digitalmodel.fatigue as fatigue

    assert getattr(fatigue, factor_name) is getattr(scf, factor_name)
    assert factor_name in fatigue.__all__


@pytest.mark.parametrize("dimensions, expected", [
    ((1000, 50, 500, 25, 90), (4.178, 4.062)),
    ((1000, 50, 500, 25, 45), (2.400, 2.413)),
    ((1000, 50, 300, 15, 90), (2.221, 3.334)),
    ((1000, 50, 800, 40, 90), (5.370, 3.839)),
    ((1200, 50, 600, 25, 90), (4.755, 4.423)),
])
def test_fixed_axial_default_preserves_five_f1_goldens(dimensions, expected):
    D, T, d, t, theta = dimensions
    geom = scf.TubularJointGeometry(D=D, T=T, d=d, t=t, theta=theta)
    default = scf.efthymiou_ty_axial(geom)
    fixed = scf.efthymiou_ty_axial(geom, chord_ends="fixed")
    assert default == fixed
    assert (fixed.scf_chord, fixed.scf_brace) == expected
    assert fixed.governing == max(expected)
    assert "fixed chord ends" in fixed.method


def test_pinned_axial_applies_f2_to_both_saddles():
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25, theta=90)
    result = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
    # Decimal-derived saddle values: 5.36925547839777 / 4.99530514105770.
    assert result.scf_chord == 5.369
    assert result.scf_brace == 4.995
    assert result.governing == 5.369
    assert "pinned chord ends" in result.method
    assert "F2" in result.method
    assert "approximation" in result.method


@pytest.mark.parametrize("length", [7200, 12000])
def test_pinned_long_chord_recovers_fixed_base_values(length):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25, L=length)
    fixed = scf.efthymiou_ty_axial(geom)
    pinned = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
    assert pinned.scf_chord == fixed.scf_chord
    assert pinned.scf_brace == fixed.scf_brace


def test_pinned_crowns_retain_fixed_end_base_forms():
    geom = scf.TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=30)
    result = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
    chord_crown = 10**0.2 * 0.5 * (2.65 + 5 * (0.5 - 0.65)**2)
    chord_crown += 0.5 * 0.5 * (0.25 * 5 - 3) * math.sin(math.radians(30))
    brace_crown = 3 + 10**1.2 * (0.12 * math.exp(-2) + 0.011 * 0.25 - 0.045)
    brace_crown += 0.5 * 0.5 * (0.1 * 5 - 1.2)
    assert result.scf_chord == round(chord_crown, 3)
    assert result.scf_brace == round(brace_crown, 3)


def test_oblique_pinned_result_discloses_missing_upper_bound():
    geom = scf.TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
    result = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
    # Table 2 records this fallback value, not a verified general-fixity SCF.
    assert result.scf_brace == 2.530
    assert "upper bound not established" in result.method
    assert "upper bound not established" not in scf.efthymiou_ty_axial(geom).method


@pytest.mark.parametrize("chord_ends", ["free", "FIXED", "", None])
def test_axial_rejects_unknown_fixity(chord_ends):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25)
    with pytest.raises(ValueError, match="chord_ends"):
        scf.efthymiou_ty_axial(geom, chord_ends=chord_ends)


@pytest.mark.parametrize("length, expected", [(0, 4.288), (7200, 4.706), (12000, 4.706)])
def test_opb_chord_golden_and_long_chord_recovery(length, expected):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25, L=length)
    # Eqn 10: 12*0.5*0.5*(1.7-1.05*0.5**3) = 4.70625.
    # At alpha=5: 4.70625*F3 = 4.28791941349793510776 (Decimal).
    result = scf.efthymiou_ty_opb(geom)
    assert result.scf_chord == expected
    assert "Table B-1" in result.method


def test_opb_oblique_angle_is_corrected_once():
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25, theta=45)
    expected = 4.287919413497935 * math.sin(math.radians(45))**1.6
    assert scf.efthymiou_ty_opb(geom).scf_chord == round(expected, 3)


def test_ipb_is_independent_of_chord_length():
    short = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25, L=2500)
    long = short.model_copy(update={"L": 7200})
    assert scf.efthymiou_ty_ipb(short) == scf.efthymiou_ty_ipb(long)


# General chord-end fixity, DNV-RP-C203 (October 2011) App. B Table B-1,
# Eqns 5, 6a, 3 and 7a with C1 = 2(C-0.5), C2 = C/2, C3 = C/5 (#4068).
# Goldens: independent 30-digit mpmath evaluation of the printed equations.
@pytest.mark.parametrize("fixity, chord, brace", [
    (0.5, 2.695, 2.530),  # 2.69537975723 / max(2.52983188629, 2.41277298911)
    (0.7, 2.617, 2.530),  # 2.61681018863 / 2.52983188629
    (1.0, 2.499, 2.538),  # 2.49895583572 / brace crown 2.53777298911
])
def test_general_fixity_oblique_goldens(fixity, chord, brace):
    geom = scf.TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
    result = scf.efthymiou_ty_axial(geom, chord_ends="general", fixity=fixity)
    assert (result.scf_chord, result.scf_brace) == (chord, brace)
    assert f"C={fixity:g}" in result.method
    assert "Eqns 5, 6a, 3, 7a" in result.method


def test_general_fixity_half_equals_pinned():
    for theta in (30, 45, 60, 90):
        for length in (0, 3000, 7200):
            geom = scf.TubularJointGeometry(
                D=1200, T=50, d=600, t=25, theta=theta, L=length)
            pinned = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
            general = scf.efthymiou_ty_axial(
                geom, chord_ends="general", fixity=0.5)
            assert (general.scf_chord, general.scf_brace) == (
                pinned.scf_chord, pinned.scf_brace)


def test_pinned_is_not_an_upper_bound_when_brace_crown_governs():
    geom = scf.TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
    pinned = scf.efthymiou_ty_axial(geom, chord_ends="pinned")
    fixed_c = scf.efthymiou_ty_axial(geom, chord_ends="general", fixity=1.0)
    assert fixed_c.scf_brace > pinned.scf_brace


@pytest.mark.parametrize("fixity", [None, 0.49, 1.01, float("nan"), True])
def test_general_fixity_requires_c_in_range(fixity):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25)
    with pytest.raises(ValueError, match="fixity"):
        scf.efthymiou_ty_axial(geom, chord_ends="general", fixity=fixity)


@pytest.mark.parametrize("chord_ends", ["fixed", "pinned"])
def test_fixity_refused_outside_general(chord_ends):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25)
    with pytest.raises(ValueError, match="fixity"):
        scf.efthymiou_ty_axial(geom, chord_ends=chord_ends, fixity=0.7)


# OPB brace saddle, DNV-RP-C203 (October 2011) App. B Table B-1 Eqn 11 (#4068):
# tau^-0.54 gamma^-0.05 (0.99 - 0.47 beta + 0.08 beta^4) x Eqn 10 (with F3).
# Goldens: independent 40-digit mpmath evaluation. Hand check at alpha = 12:
# 4.70625 x 2^0.54 x 12^-0.05 x 0.76 = 4.70625 x 0.975912 = 4.593.
@pytest.mark.parametrize("dims, length, brace", [
    ((1200, 50, 600, 25), 0, 4.185),     # 4.18463267970
    ((1200, 50, 600, 25), 7200, 4.593),  # 4.59288658431, F3 = 1
    ((1000, 50, 800, 40), 0, 4.017),     # 4.01745897990, brace < chord
])
def test_opb_brace_saddle_independent_golden(dims, length, brace):
    D, T, d, t = dims
    geom = scf.TubularJointGeometry(D=D, T=T, d=d, t=t, L=length)
    assert scf.efthymiou_ty_opb(geom).scf_brace == brace


@pytest.mark.parametrize("update", [
    {"t": float("nan")}, {"L": float("nan")}, {"theta": float("inf")},
    {"D": 0.0}, {"L": -1.0}, {"d": True}, {"d": 1500.0}, {"theta": 10.0},
])
def test_opb_refuses_inputs_outside_its_validity(update):
    base = dict(D=1000, T=50, d=500, t=25)
    geom = scf.TubularJointGeometry(**{**base, **update})
    with pytest.raises(ValueError):
        scf.efthymiou_ty_opb(geom)


_FACTORS = ["short_chord_factor_f1", "short_chord_factor_f2",
            "short_chord_factor_f3"]


@pytest.mark.parametrize("factor_name", _FACTORS)
@pytest.mark.parametrize("args", [
    (float("nan"), 12, 5), (0.5, float("nan"), 5), (0.5, 12, float("nan")),
    (None, 12, 5), (0.5, None, 5), (True, 12, 5), (0.5, 12, np.True_),
    ("0.5", 12, 5), (0.5, 0.0, 5), (0.5, 12, -1.0), (1.2, 12, 5),
])
def test_factors_refuse_unusual_inputs(factor_name, args):
    with pytest.raises(ValueError):
        getattr(scf, factor_name)(*args)


@pytest.mark.parametrize("factor_name", _FACTORS)
def test_factors_accept_numpy_scalars(factor_name):
    factor = getattr(scf, factor_name)
    assert factor(np.float64(0.5), np.int64(12), np.float32(5)) == factor(
        0.5, 12, 5.0)


@pytest.mark.parametrize("fixity", [
    "0.7", np.True_, [0.7],
    # np.timedelta64 subclasses np.signedinteger, so numbers.Real let it in
    # as C = 1 (#7206 after-merge follow-up).
    np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 0.7 + 0j,
    np.ma.masked, np.array(True),
])
def test_general_fixity_refuses_non_numbers(fixity):
    geom = scf.TubularJointGeometry(D=1200, T=50, d=600, t=25)
    with pytest.raises(ValueError, match="fixity"):
        scf.efthymiou_ty_axial(geom, chord_ends="general", fixity=fixity)


def test_general_fixity_accepts_numpy_scalar():
    geom = scf.TubularJointGeometry(D=1000, T=50, d=500, t=25, theta=45)
    plain = scf.efthymiou_ty_axial(geom, chord_ends="general", fixity=0.7)
    numpy_c = scf.efthymiou_ty_axial(
        geom, chord_ends="general", fixity=np.float64(0.7))
    assert numpy_c == plain
