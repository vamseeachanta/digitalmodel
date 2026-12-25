"""Undrained mudmat capacity with su increasing linearly with depth (#7319).

Reference values were computed with groundhog 0.15.0
(``groundhog.shallowfoundations.capacity.verticalcapacity_undrained_api``,
skirted foundation, no base or ground inclination). That is a second
implementation of the same API RP 2GEO form, not an independent validation;
the API RP 2GEO and ISO 19901-4 clause locators are not established.
"""

import pytest

from digitalmodel.geotechnical.mudmat_linear_su import (
    undrained_capacity_linear_su,
)

BASE = dict(effective_width_m=4.0, effective_length_m=8.0, su_base_kpa=2.0,
            su_gradient_kpa_per_m=1.5, su_above_base_kpa=1.5, base_depth_m=0.5)


def test_intermediate_roughness_with_horizontal_load_matches_groundhog():
    r = undrained_capacity_linear_su(**BASE, horizontal_load_kn=10.0)
    assert r["F"] == pytest.approx(1.3651122248620482, rel=1e-12)
    assert r["s_c"] == pytest.approx(-0.011696868563845657, rel=1e-12)
    assert r["d_c"] == pytest.approx(0.0178864939198465, rel=1e-12)
    assert r["i_c"] == pytest.approx(0.04072067322815409, rel=1e-12)
    assert r["K_c"] == pytest.approx(0.9654689521278467, rel=1e-12)
    assert r["q_u_kpa"] == pytest.approx(15.525727468053317, rel=1e-12)
    assert r["vertical_capacity_kn"] == pytest.approx(496.82327897770614, rel=1e-12)


def test_rough_base_matches_groundhog():
    r = undrained_capacity_linear_su(**BASE, roughness=1.0)
    assert r["F"] == pytest.approx(1.431508851786028, rel=1e-12)
    assert r["vertical_capacity_kn"] == pytest.approx(541.9543285666782, rel=1e-12)


def test_near_constant_strength_tends_to_constant_su_form():
    # kB'/su0 -> 0: F tends to 1.0068 (curve-fit value, not exactly 1) and
    # s_c to 0.18 B'/L'; the constant-su form gives 1091.736 kN for this base.
    r = undrained_capacity_linear_su(
        effective_width_m=6.0, effective_length_m=6.0, su_base_kpa=5.0,
        su_gradient_kpa_per_m=0.0001, su_above_base_kpa=4.0, roughness=0.0)
    assert r["vertical_capacity_kn"] == pytest.approx(1097.633699484238, rel=1e-12)
    assert r["vertical_capacity_kn"] == pytest.approx(1091.736, rel=0.01)


@pytest.mark.parametrize("override, match", [
    (dict(su_gradient_kpa_per_m=6.0), "not established"),      # kB'/su0 = 12 > 10
    (dict(horizontal_load_kn=100.0), "slid"),                  # H > A' su0 = 64 kN
    (dict(su_above_base_kpa=None), "su_above_base_kpa"),
    (dict(effective_width_m=9.0), "B' <= L'"),
    (dict(roughness=1.5), "roughness"),
    (dict(su_base_kpa=float("nan")), "su_base_kpa"),
    (dict(su_gradient_kpa_per_m=0.0), "su_gradient_kpa_per_m"),
    (dict(base_depth_m=True), "base_depth_m"),
])
def test_invalid_or_out_of_range_inputs_are_refused(override, match):
    with pytest.raises(ValueError, match=match):
        undrained_capacity_linear_su(**{**BASE, **override})
