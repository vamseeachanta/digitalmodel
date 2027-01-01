"""Issue #8204: the drained shape factor sq is Vesic's form, not Brinch Hansen's.

sq = 1 + (B'/L') tan(phi') is listed as Vesic's (1973) form by Lyamin et al.
(2007), Table 1, and Qureshi et al. (2026), Eq. 22. Both list Brinch Hansen's
(1970) own form as 1 + (B'/L') sin(phi') (Qureshi et al., Eq. 36).
sgamma = 1 - 0.4 B'/L' is listed by Lyamin et al., Table 1, for both Brinch
Hansen (1970) and Vesic (1973). The module keeps the tan form
and states the source of each factor in the ``_shape_factors`` docstring.
The result label (``STANDARD``) is code, so the mudmat atlas is rebuilt; its
grid values do not change.
"""

from __future__ import annotations

import datetime
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.geotechnical import mudmat
from digitalmodel.geotechnical.mudmat import _shape_factors, mudmat_bearing_capacity


def _drained(width, length, phi, moment=0.0):
    return mudmat_bearing_capacity(
        width_b_m=width,
        length_l_m=length,
        embedment_depth_m=1.0,
        condition="drained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=1000.0,
        friction_angle_deg=phi,
        moment_knm=moment,
    )


def test_sq_is_attributed_to_vesic_not_brinch_hansen():
    doc = " ".join((_shape_factors.__doc__ or "").split())
    assert "sq = 1 + (B'/L') tan(phi): Vesic's (1973) form" in doc
    assert "Brinch Hansen (1970) gives sq = 1 + (B'/L') sin(phi)" in doc
    assert "this module does not use that form" in doc
    module_doc = " ".join(mudmat.__doc__.split())
    assert "not Brinch Hansen's own set" not in module_doc


def test_sgamma_is_credited_to_both_authors_and_no_de_beer_row():
    # Lyamin et al. (2007), Table 1 (manuscript p.27) lists sgamma = 1 - 0.4 B/L
    # for Brinch Hansen (1970) and Vesic (1973) alike, and has no De Beer row.
    shared = "given by both Brinch Hansen (1970) and Vesic (1973)"
    for doc in (mudmat.__doc__, _shape_factors.__doc__, mudmat.__doc__.split("STANDARD")[0]):
        assert "De Beer" not in " ".join((doc or "").split())
    assert shared in " ".join(mudmat.__doc__.split())
    assert shared in " ".join(_shape_factors.__doc__.split())


def test_sq_hand_value_phi_32_b_over_l_two_thirds():
    # tan 32 deg = 0.624869; sq = 1 + (2/3)(0.624869) = 1.416579.
    # Brinch Hansen's sin form would give 1 + (2/3)(0.529919) = 1.353279.
    sq = _drained(2.0, 3.0, 32.0).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)
    assert not math.isclose(sq, 1.353279, rel_tol=1e-3)


def test_sq_on_edges():
    # Square base, phi' = 45 deg: sq = 1 + tan 45 = 2 exactly (edge B'/L' = 1).
    assert math.isclose(_drained(2.0, 2.0, 45.0).shape_factors["sq"], 2.0, rel_tol=1e-9)
    # B built as 15 * 0.1 the way callers build it, L = B: still the square edge.
    width = 15 * 0.1
    assert math.isclose(
        _drained(width, 1.5, 45.0).shape_factors["sq"], 2.0, rel_tol=1e-9
    )
    # Eccentricity makes B' = 3 - 2 x 0.5 = 2 < L = 3; ratio uses B'/L'.
    sq = _drained(3.0, 3.0, 32.0, moment=500.0).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)


def test_sq_numpy_int32_friction_angle():
    sq = _drained(2.0, 3.0, np.int32(32)).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)


def _undrained(width, length):
    return mudmat_bearing_capacity(
        width_b_m=width,
        length_l_m=length,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=100.0,
        undrained_shear_strength_kpa=10.0,
    )


@pytest.mark.parametrize("result", [
    pytest.param(lambda: _drained(2.0, 3.0, 32.0), id="drained"),
    pytest.param(lambda: _drained(2.0, 3.0, np.int32(32)), id="drained-int32"),
    pytest.param(lambda: _undrained(2.0, 2.0), id="undrained"),
])
def test_result_standard_credits_vesic_for_drained_sq_only(result):
    # Issue #8204 item 4: the label credits only the drained sq to Vesic
    # (1973). sgamma = 1 - 0.4 B'/L' is given by both Brinch Hansen (1970) and
    # Vesic (1973) (Lyamin et al. 2007, Table 1), so it carries no separate
    # credit. The label is the same for every condition: it describes the
    # module's whole factor set.
    label = "DNV-RP-C212 / Brinch Hansen (1970); drained sq: Vesic (1973)"
    assert result().standard == label
    assert mudmat.STANDARD == label


_NUMERIC = (
    "width_b_m", "length_l_m", "embedment_depth_m", "submerged_unit_weight_kn_m3",
    "vertical_load_kn", "moment_knm", "friction_angle_deg", "effective_cohesion_kpa",
    "interface_friction_angle_deg", "horizontal_load_kn", "moment_other_axis_knm",
)
_NOT_REAL = [
    True, np.True_, np.False_, float("nan"), float("inf"), np.float32("nan"),
    np.ma.masked, np.ma.array(2.0, mask=True), np.timedelta64(2, "s"),
    np.timedelta64(2), np.datetime64("2026-01-01"), datetime.timedelta(seconds=2),
    datetime.datetime(2026, 1, 1), 2 + 0j, np.complex128(2), "2", "2.0 m",
]


def _drained_kwargs():
    return dict(
        width_b_m=2.0, length_l_m=3.0, embedment_depth_m=1.0, condition="drained",
        submerged_unit_weight_kn_m3=8.0, vertical_load_kn=1000.0,
        friction_angle_deg=32.0,
    )


@pytest.mark.parametrize("bad", _NOT_REAL, ids=lambda b: f"{type(b).__name__}:{b!r}")
@pytest.mark.parametrize("name", _NUMERIC)
def test_every_numeric_input_refuses_values_that_are_not_finite_reals(name, bad):
    # The PR touches mudmat_bearing_capacity, so its whole input domain is
    # checked with digitalmodel.common.validate. np.bool_ used to pass:
    # friction_angle_deg=np.True_ gave q_ult 4.478 kPa, as if phi = 1 deg.
    kwargs = _drained_kwargs()
    kwargs[name] = bad
    with pytest.raises(ValueError):
        mudmat_bearing_capacity(**kwargs)


@pytest.mark.parametrize("name", [
    "width_b_m", "length_l_m", "embedment_depth_m", "submerged_unit_weight_kn_m3",
    "vertical_load_kn", "moment_knm", "effective_cohesion_kpa",
    "horizontal_load_kn", "moment_other_axis_knm",
])
def test_required_numeric_input_refuses_none(name):
    kwargs = _drained_kwargs()
    kwargs[name] = None
    with pytest.raises(ValueError):
        mudmat_bearing_capacity(**kwargs)


@pytest.mark.parametrize("condition", [None, 1, b"drained", "", "drainedx"])
def test_condition_must_be_known_text(condition):
    kwargs = _drained_kwargs()
    kwargs["condition"] = condition
    with pytest.raises(ValueError):
        mudmat_bearing_capacity(**kwargs)


@pytest.mark.parametrize("value", [
    np.int32(2), np.int64(2), np.float32(2.0), Decimal("2"), Fraction(2), 2,
])
def test_numpy_and_exact_reals_give_the_float_result(value):
    # B = 2 m given as int32, Decimal or Fraction gives the same q_ult as 2.0;
    # Decimal used to fail in the eccentricity arithmetic (Decimal - float).
    expected = mudmat_bearing_capacity(**_drained_kwargs()).q_ult_kpa
    for name in ("width_b_m",):
        kwargs = _drained_kwargs()
        kwargs[name] = value
        assert mudmat_bearing_capacity(**kwargs).q_ult_kpa == pytest.approx(
            expected, rel=1e-12)
    kwargs = _drained_kwargs()
    kwargs["moment_knm"] = value * 50
    assert mudmat_bearing_capacity(**kwargs).q_ult_kpa > 0.0


@pytest.mark.parametrize("bad", [np.True_, np.timedelta64(2), np.ma.masked, None, "2"])
def test_bearing_capacity_factors_refuses_values_that_are_not_finite_reals(bad):
    with pytest.raises(ValueError):
        mudmat.bearing_capacity_factors(bad)


def test_benchmark_shape_factor_credit_survives_yaml_parsing():
    # Second reader round 3 note: an unquoted " #6300" started a YAML comment
    # and dropped the whole shape-factor credit from the parsed ref.
    from pathlib import Path

    import yaml

    path = Path(__file__).resolve().parents[2] / "benchmarks/geotechnical/cases.yaml"
    refs = [case["source"]["ref"] for case in yaml.safe_load(path.read_text())["cases"]
            if isinstance(case, dict) and "depth factors dq" in str(case.get("source", {}).get("ref", ""))]
    assert refs
    for ref in refs:
        assert "#6300" in ref and "Vesic (1973)" in ref and ref.endswith("#8204)")
