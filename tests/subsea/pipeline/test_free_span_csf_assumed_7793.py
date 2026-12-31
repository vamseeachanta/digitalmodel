"""Follow-up to #7793: unverified F105 (2006) clause claims are marked assumed.

Also checks the input domain of the CSF functions (digitalmodel.common.validate).
"""
import datetime
import math
import re
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import concrete_stiffening as cs
from digitalmodel.subsea.pipeline.free_span.concrete_stiffening import (
    KC_BY_CORROSION_COATING,
    concrete_stiffness_factor,
    concrete_young_modulus_pa,
)
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    concrete_stiffness_for_case,
    expand_cases,
)

# The second reader's reproduction inputs (generic caller inputs).
KW = dict(steel_od_m=0.3239, steel_wt_m=0.0159, steel_e_modulus_pa=207e9,
          concrete_inner_diameter_m=0.3249, concrete_thickness_m=0.05,
          concrete_strength_pa=45e6, corrosion_coating="asphalt",
          pipe_joint_length_m=12.2, field_joint_length_m=0.7)
CLAUSE = re.compile(r"Sec\. 6\.2\.\d")


def _clause_texts(result):
    texts = list(result["notes"]) + list(result["references"]) + list(result["warnings"])
    texts += [v["source"] for v in KC_BY_CORROSION_COATING.values()]
    return [t for t in texts if CLAUSE.search(t)]


def test_every_returned_clause_claim_is_marked_assumed():
    for kw in (KW, dict(KW, pipe_joint_length_m=None, field_joint_length_m=None),
               dict(KW, concrete_thickness_m=0.16, pipe_joint_length_m=12.0,
                    field_joint_length_m=1.2)):
        texts = _clause_texts(concrete_stiffness_factor(**kw))
        assert texts
        for text in texts:
            assert "assumed" in text, text


def test_every_docstring_line_with_a_clause_is_marked_assumed():
    docs = [cs.__doc__, concrete_young_modulus_pa.__doc__,
            concrete_stiffness_factor.__doc__, concrete_stiffness_for_case.__doc__]
    for doc in docs:
        for para in doc.split("\n\n"):
            if CLAUSE.search(para):
                assert "assumed" in para, para


def test_reproduction_numbers_unchanged():
    # EI_steel: pi/64 (0.3239^4 - 0.2921^4) 207e9 = 37 864 772.218 N m2.
    r = concrete_stiffness_factor(**KW)
    assert r["ei_steel_nm2"] == pytest.approx(37_864_772.218, rel=1e-9)
    assert r["ei_concrete_nm2"] == pytest.approx(32_991_113.743, rel=1e-9)
    assert r["csf"] == pytest.approx(0.2976015311, rel=1e-9)
    assert r["within_validity"] is True


NOT_REAL = [True, np.bool_(True), None, "45e6", "", 1 + 0j,
            np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
            datetime.date(2026, 1, 1), np.ma.masked]
NOT_POSITIVE = [math.nan, math.inf, -math.inf, 0.0, -1.0, np.float64("nan"),
                np.ma.masked_invalid([np.nan]).filled(np.nan)[0]]
NUMERIC = ["steel_od_m", "steel_wt_m", "steel_e_modulus_pa",
           "concrete_inner_diameter_m", "concrete_thickness_m",
           "concrete_strength_pa", "pipe_joint_length_m", "field_joint_length_m"]


@pytest.mark.parametrize("key", NUMERIC)
@pytest.mark.parametrize("bad", NOT_REAL)
def test_non_real_inputs_refused(key, bad):
    if bad is None and key.endswith("joint_length_m"):
        pytest.skip("None is the documented 'not checked' value of a joint length")
    with pytest.raises(TypeError):
        concrete_stiffness_factor(**dict(KW, **{key: bad}))


@pytest.mark.parametrize("key", NUMERIC)
@pytest.mark.parametrize("bad", NOT_POSITIVE)
def test_non_finite_or_non_positive_inputs_refused(key, bad):
    with pytest.raises(ValueError):
        concrete_stiffness_factor(**dict(KW, **{key: bad}))


@pytest.mark.parametrize("bad", NOT_REAL)
def test_modulus_refuses_non_real(bad):
    with pytest.raises(TypeError):
        concrete_young_modulus_pa(bad)


@pytest.mark.parametrize("bad", [None, 1, b"asphalt", " asphalt", "Asphalt", "fbe"])
def test_coating_text_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        concrete_stiffness_factor(**dict(KW, corrosion_coating=bad))


def test_numpy_integer_and_exact_types_accepted():
    # 45 N/mm2 as np.int64 Pa: E = 10000 * 45^0.3 = 31 330.242337 N/mm2.
    assert concrete_young_modulus_pa(np.int64(45_000_000)) == pytest.approx(31_330.242337e6, rel=1e-10)
    assert concrete_young_modulus_pa(Fraction(45_000_000)) == pytest.approx(31_330.242337e6, rel=1e-10)
    r = concrete_stiffness_factor(**dict(KW, pipe_joint_length_m=np.int32(13),
                                         field_joint_length_m=np.float32(0.75)))
    assert r["within_validity"] is True
    assert r["csf"] == pytest.approx(0.2976015311, rel=1e-9)


def _case(coatings):
    return expand_cases(pipes=[{"name": "p1", "od_m": 0.3239, "wt_m": 0.0159,
                                "coatings": coatings}],
                        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.3])[0]


FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}


@pytest.mark.parametrize("bad", [True, np.bool_(True), None, "0.0005",
                                 np.timedelta64(1, "s"), 1j])
def test_case_helper_refuses_non_real_inner_layer(bad):
    # expand_cases validates coatings, so the inner layer is broken afterwards.
    case = _case([FBE, CWC])
    case["geometry"]["coatings"][0]["thickness_m"] = bad
    with pytest.raises(TypeError, match="thickness_m"):
        concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=45e6,
                                    corrosion_coating="asphalt")


@pytest.mark.parametrize("bad", [math.nan, -0.0005, 0.0, math.inf])
def test_case_helper_refuses_bad_inner_layer_value(bad):
    case = _case([FBE, CWC])
    case["geometry"]["coatings"][0]["thickness_m"] = bad
    with pytest.raises(ValueError, match="thickness_m"):
        concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=45e6,
                                    corrosion_coating="asphalt")


@pytest.mark.parametrize("bad", [None, "", "  ", 3, True])
def test_case_helper_refuses_bad_layer_name(bad):
    with pytest.raises(ValueError, match="layer"):
        concrete_stiffness_for_case(_case([FBE, CWC]), layer=bad,
                                    concrete_strength_pa=45e6, corrosion_coating="asphalt")


def test_case_helper_null_coatings_has_no_layer():
    case = _case([FBE, CWC])
    case["geometry"]["coatings"] = None
    with pytest.raises(ValueError, match="no coating layer"):
        concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=45e6,
                                    corrosion_coating="asphalt")


def test_case_helper_numpy_inner_layer_accepted():
    # Inner diameter 0.3239 + 2 * 0.0005 = 0.3249 m, CSF as in the reproduction.
    case = _case([FBE, CWC])
    case["geometry"]["coatings"][0]["thickness_m"] = np.float32(0.0005)
    r = concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=np.int64(45_000_000),
                                    corrosion_coating="asphalt")
    assert r["concrete_inner_diameter_m"] == pytest.approx(0.3249, rel=1e-7)
