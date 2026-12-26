"""Two-way load eccentricity on a rectangular mudmat (#7319).

Meyerhof (1953) effective area, also the basis of DNV-RP-C212. DNV
Classification Note 30.4 (1992) 4.4.1.2-4.4.1.3, p.28: B' = B - 2e,
A' = B'L, with the effective area centred on the load centre, which gives
B' = B - 2 e_B and L' = L - 2 e_L for two-way eccentricity, with e = M / V
on each plan axis and A' = B' L'.
"""
import pytest

from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

BASE = {"embedment_depth_m": 0.3, "condition": "undrained",
        "submerged_unit_weight_kn_m3": 6.0, "undrained_shear_strength_kpa": 20.0,
        "vertical_load_kn": 1000.0}


def test_both_dimensions_reduce():
    # e_B = 400/1000 = 0.4 m, so B' = 4 - 0.8 = 3.2 m; e_L = 600/1000 = 0.6 m,
    # so L' = 6 - 1.2 = 4.8 m; A' = 15.36 m2.
    result = mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_knm=400.0,
                                     moment_other_axis_knm=600.0, **BASE)
    assert result.effective_width_m == pytest.approx(3.2)
    assert result.effective_length_m == pytest.approx(4.8)
    assert result.effective_area_m2 == pytest.approx(15.36)
    assert len([n for n in result.notes if "eccentricity" in n]) == 2


def test_two_way_equals_reduced_base_without_moment():
    two_way = mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_knm=400.0,
                                      moment_other_axis_knm=600.0, horizontal_load_kn=50.0,
                                      **BASE)
    reduced = mudmat_bearing_capacity(width_b_m=3.2, length_l_m=4.8,
                                      horizontal_load_kn=50.0, **BASE)
    assert two_way.vertical_capacity_kn == pytest.approx(reduced.vertical_capacity_kn)
    assert two_way.sliding_capacity_kn == pytest.approx(reduced.sliding_capacity_kn)


def test_axis_l_puts_the_other_moment_on_b():
    result = mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_knm=600.0,
                                     eccentricity_axis="L", moment_other_axis_knm=400.0, **BASE)
    assert (result.effective_width_m, result.effective_length_m) == pytest.approx((3.2, 4.8))


def test_default_is_unchanged_one_way():
    one_way = mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_knm=400.0, **BASE)
    explicit = mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_knm=400.0,
                                       moment_other_axis_knm=0.0, **BASE)
    assert one_way == explicit
    assert one_way.effective_length_m == 6.0


def test_second_eccentricity_outside_the_base_overturns():
    with pytest.raises(ValueError, match="overturns"):
        mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_other_axis_knm=3000.0,
                                **BASE)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True])
def test_non_finite_second_moment_is_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        mudmat_bearing_capacity(width_b_m=4.0, length_l_m=6.0, moment_other_axis_knm=bad, **BASE)


def test_cn304_source_locator_names_clause_4_4_1():
    """CN 30.4 (1992) Sec. 4.2 is "Soil shear strength" (contents, PDF p.3);
    the effective area is in 4.4.1.2-4.4.1.3 on p.28. The module docstring is
    public text, so its locator must name the right clause."""
    doc = __doc__
    assert "4.4.1.2-4.4.1.3, p.28" in doc
    assert "Sec. 4.2" not in doc
