"""Case-file CSF key: ``geometry.concrete_stiffness_factor`` in evaluate_case (#7298).

DNV-RP-F105 (February 2006) Sec. 6.7.2: with concrete stiffening the natural
frequency takes sqrt(1 + CSF). With zero sag and zero effective axial force
the frequency ratio to the steel-only case is therefore exactly sqrt(1 + CSF).
"""
import copy
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    concrete_stiffness_for_case,
    evaluate_case,
    expand_cases,
)

# Generic, assumed caller inputs (as in test_free_span_concrete_stiffness_7298).
OD, WT, FCN_PA = 0.3239, 0.0159, 45e6
FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}


def _case():
    return expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT, "coatings": [FBE, CWC]}],
                        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.3])[0]


def test_case_csf_key_scales_frequency_by_sqrt_one_plus_csf():
    base = _case()
    csf = concrete_stiffness_for_case(base, layer="concrete", concrete_strength_pa=FCN_PA,
                                      corrosion_coating="asphalt")["csf"]
    stiff = copy.deepcopy(base)
    stiff["geometry"]["concrete_stiffness_factor"] = csf
    r0, r1 = evaluate_case(base), evaluate_case(stiff)
    assert csf == pytest.approx(0.297602, abs=1e-6)
    assert r1["fn_CF_hz"] / r0["fn_CF_hz"] == pytest.approx(math.sqrt(1 + csf), rel=1e-12)
    assert r1["fn_IL_hz"] / r0["fn_IL_hz"] == pytest.approx(math.sqrt(1 + csf), rel=1e-12)
    assert r1["concrete_stiffness_factor"] == csf
    assert r0["concrete_stiffness_factor"] == 0.0
    # Stiffer span: the allowable length does not fall.
    assert r1["allowable_span_m"] >= r0["allowable_span_m"]


def test_gap_text_follows_the_key():
    base = _case()
    stiff = copy.deepcopy(base)
    stiff["geometry"]["concrete_stiffness_factor"] = 0.3
    gaps0 = " ".join(evaluate_case(base)["gaps"])
    gaps1 = " ".join(evaluate_case(stiff)["gaps"])
    assert "bending stiffness is the steel pipe's" in gaps0
    assert "bending stiffness is the steel pipe's" not in gaps1
    assert "field-joint bending stress" in gaps1 and "Sec. 6.2.5" in gaps1
    assert "Sec. 6.2.5 assumed" in gaps1


def test_absent_key_and_zero_key_agree():
    base = _case()
    zero = copy.deepcopy(base)
    zero["geometry"]["concrete_stiffness_factor"] = 0.0
    assert evaluate_case(zero)["fn_CF_hz"] == evaluate_case(base)["fn_CF_hz"]


@pytest.mark.parametrize("bad", [-0.1, math.nan, math.inf, True, "0.3"])
def test_bad_case_csf_is_refused(bad):
    case = _case()
    case["geometry"]["concrete_stiffness_factor"] = bad
    with pytest.raises(ValueError, match="concrete_stiffness_factor"):
        evaluate_case(case)


@pytest.mark.parametrize("omit", [True, False])
def test_bare_case_cannot_take_stiffness_credit(omit):
    case = expand_cases(pipes=[{"name": "bare", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[26], gaps_m=[0.5], current_velocities_ms=[0.3])[0]
    if omit:
        case["geometry"].pop("coatings", None)
    assert evaluate_case(case)["allowable_span_m"] == pytest.approx(24.397, abs=0.001)
    case["geometry"]["concrete_stiffness_factor"] = 0.297601531111096
    with pytest.raises(ValueError, match="coatings"):
        evaluate_case(case)
