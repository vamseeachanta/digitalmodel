"""Plate anchor cyclic loading factor and design resistance, DNV-RP-E302 (December 2002) (#7320).

The equation readings, material factors and figure comparisons are assumptions
pending direct verification. Hand values check the arithmetic of those assumptions.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.plate_anchor_cyclic import (
    PARTIAL_FACTORS,
    characteristic_cyclic_loading_factor,
    cyclic_loading_factor_roots,
    cyclic_loading_factor,
    design_line_tension,
    drammen_coefficients,
    minimum_plate_depth,
    ocr_adjustment_factor,
    ocr_from_strength_ratio,
    partial_factors,
    plate_anchor_design_check,
    ucy_drammen,
)


def test_drammen_coefficients_at_one_cycle_are_the_eq_3_13_intercepts():
    assert drammen_coefficients(1.0) == pytest.approx((1.2415, 1.0588, 0.3426, -1.6048), abs=1e-12)


def test_drammen_coefficients_at_ten_cycles():
    # ln 10 = 2.302585: a0 = 1.2415 - 0.1401 ln 10 = 0.918908; a1 = 1.287907;
    # a2 = 0.3426 - 0.5795 ln 10 = -0.991748; a3 = 0.6170 ln 10 - 1.6048 = -0.184105.
    assert drammen_coefficients(10.0) == pytest.approx(
        (0.918908, 1.287907, -0.991748, -0.184105), abs=1e-6)


def test_ucy_drammen_at_assumed_cycle_counts():
    # Neqv = 3: 1.088 at tau_a/su = 0 and a peak of about 1.49 near 0.55.
    assert ucy_drammen(3.0, 0.0) == pytest.approx(1.087584, abs=1e-6)
    assert ucy_drammen(3.0, 0.55) == pytest.approx(1.486875, abs=1e-6)
    # Neqv = 25: about 0.79 at tau_a/su = 0; every curve ends near 1.0 at tau_a/su = 1.
    assert ucy_drammen(25.0, 0.0) == pytest.approx(0.790535, abs=1e-6)
    for neqv in (3.0, 6.0, 10.0, 25.0):
        assert ucy_drammen(neqv, 1.0) == pytest.approx(1.0, abs=0.08)


def test_ocr_adjustment_factor_at_assumed_coefficients():
    # OCR = 40: 0.625, 0.709, 0.775, 0.851, 0.945 for tau_a/su = 0, 0.3, 0.5, 0.7, 0.9.
    expected = {0.0: 0.625410, 0.3: 0.709043, 0.5: 0.774666, 0.7: 0.851492, 0.9: 0.944605}
    for ratio, value in expected.items():
        assert ocr_adjustment_factor(40.0, ratio) == pytest.approx(value, abs=1e-6)
    assert ocr_adjustment_factor(1.0, 0.5) == 1.0


def test_ocr_from_strength_ratio_eq_3_15():
    # (su,D)OCR / (su,D)OCR=1 = 2 with m = 0.82: OCR = 2 ** (1 / 0.82) = 2.328680.
    assert ocr_from_strength_ratio(20.0, 10.0) == pytest.approx(2.328680, abs=1e-6)


def test_cyclic_loading_factor_eq_3_19():
    # Neqv = 10, tau_a/su = 0.3, Ucy0 = 1.2, OCR = 1: Ucy,Drammen = 1.211052,
    # Ucy = 1.211052 * (1.2 / 0.918908 * 0.7 + 0.3) = 1.470373.
    assert cyclic_loading_factor(10.0, 0.3, ucy0=1.2) == pytest.approx(1.470373, abs=1e-6)
    # Ucy0 equal to the Drammen value is a pure normalisation: Ucy = Ucy,Drammen.
    assert cyclic_loading_factor(3.0, 0.55, ucy0=1.087584418) == pytest.approx(1.486875, abs=1e-6)


def test_characteristic_ucy_iterates_eq_3_18_to_a_fixed_point():
    # Td,mean / Td = 1100 / 1850, Neqv = 10, Ucy0 = Ucy0,Drammen, OCR = 1.
    result = characteristic_cyclic_loading_factor(
        design_mean_tension_kn=1100.0, design_tension_kn=1850.0, neqv=10.0,
        ucy0=0.9189078284715342)
    assert result.ucy == pytest.approx(1.252084, abs=1e-6)
    assert result.tau_ratio == pytest.approx(1100.0 / 1850.0 * result.ucy, abs=1e-12)
    assert result.kocr == 1.0
    assert "Sec. 3.2.5.3" in result.locator


def test_characteristic_ucy_with_ocr_correction():
    # OCR = 4 and Ucy0 = 1.1: Ucy = 1.244638 at tau_a/su = 0.740055, KOCR = 0.943980.
    result = characteristic_cyclic_loading_factor(
        design_mean_tension_kn=1100.0, design_tension_kn=1850.0, neqv=10.0, ucy0=1.1, ocr=4.0)
    assert result.ucy == pytest.approx(1.244638, abs=1e-6)
    assert result.kocr == pytest.approx(0.943980, abs=1e-6)


def test_partial_factors_are_table_3_1():
    assert PARTIAL_FACTORS[("ULS", 1)] == (1.10, 1.50, 1.40)
    assert PARTIAL_FACTORS[("ULS", 2)] == (1.40, 2.10, 1.40)
    assert PARTIAL_FACTORS[("ALS", 1)] == (1.00, 1.10, 1.00)
    assert PARTIAL_FACTORS[("ALS", 2)] == (1.00, 1.25, 1.30)


def test_design_line_tension_eq_2_2():
    # ULS, CC1: Td = 1000 * 1.10 + 500 * 1.50 = 1850 kN; Td,mean = 1100 kN.
    tension = design_line_tension(
        mean_tension_kn=1000.0, dynamic_tension_kn=500.0, limit_state="ULS", consequence_class=1)
    assert tension.design_tension_kn == pytest.approx(1850.0, abs=1e-9)
    assert tension.design_mean_tension_kn == pytest.approx(1100.0, abs=1e-9)
    assert tension.gamma_m == 1.40


def test_design_check_eq_3_20_and_3_21():
    # Rs = 2000 kN, Ucy = 1.25, gamma_m = 1.40: Rd = 1785.714 kN against Td = 1850 kN: fails.
    check = plate_anchor_design_check(
        static_resistance_kn=2000.0, ucy=1.25, gamma_m=1.40, design_tension_kn=1850.0)
    assert check.design_resistance_kn == pytest.approx(1785.714286, abs=1e-6)
    assert check.margin_kn == pytest.approx(-64.285714, abs=1e-6)
    assert check.utilisation == pytest.approx(1.036, abs=1e-9)
    assert check.passes is False
    assert plate_anchor_design_check(
        static_resistance_kn=2100.0, ucy=1.25, gamma_m=1.40, design_tension_kn=1850.0).passes


def test_minimum_plate_depth_eq_3_24():
    # Td = 1850 kN, gamma_m = 1.4, Nc = 12, sc = 1.1, eta = 0.75, A = 10 m2, Ucy = 1.25,
    # su,0 = 2 kPa, k1 = 1.5 kPa/m: z >= (1850 * 1.4 / 123.75 - 2) / 1.5 = 12.619529 m.
    depth = minimum_plate_depth(
        design_tension_kn=1850.0, gamma_m=1.4, bearing_capacity_factor=12.0, shape_factor=1.1,
        eta=0.75, plate_area_m2=10.0, ucy=1.25, su_seabed_kpa=2.0, su_gradient_kpa_per_m=1.5)
    assert depth == pytest.approx(12.619529, abs=1e-6)


@pytest.mark.parametrize("bad", [
    dict(neqv=0.5, tau_ratio=0.3), dict(neqv=10.0, tau_ratio=-0.1),
    dict(neqv=10.0, tau_ratio=1.1), dict(neqv=math.nan, tau_ratio=0.3),
    dict(neqv=True, tau_ratio=0.3),
])
def test_ucy_domain_is_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        cyclic_loading_factor(bad["neqv"], bad["tau_ratio"], ucy0=1.0)


def test_ocr_below_one_and_unknown_limit_state_are_refused():
    with pytest.raises(ValueError):
        ocr_adjustment_factor(0.9, 0.5)
    with pytest.raises(ValueError):
        design_line_tension(mean_tension_kn=1.0, dynamic_tension_kn=1.0,
                            limit_state="SLS", consequence_class=1)
    with pytest.raises(ValueError):
        design_line_tension(mean_tension_kn=1.0, dynamic_tension_kn=1.0,
                            limit_state="ULS", consequence_class=3)


def test_mean_tension_above_design_tension_is_refused():
    with pytest.raises(ValueError):
        characteristic_cyclic_loading_factor(
            design_mean_tension_kn=2000.0, design_tension_kn=1850.0, neqv=10.0, ucy0=1.0)


def test_mean_dominated_case_is_solved_when_a_trial_overshoots():
    # Td,mean / Td = 0.7, Neqv = 3, Ucy0 = Ucy0,Drammen: the second fixed-point trial
    # reaches tau_a / su,D = 1.0103, but x = 0.7 Ucy(x) has a root at 0.879651, Ucy 1.256644.
    result = characteristic_cyclic_loading_factor(
        design_mean_tension_kn=700.0, design_tension_kn=1000.0, neqv=3.0, ucy0=1.087584418)
    assert result.tau_ratio == pytest.approx(0.879651, abs=1e-6)
    assert result.ucy == pytest.approx(1.256644, abs=1e-6)
    assert cyclic_loading_factor(3.0, result.tau_ratio, ucy0=1.087584418) == pytest.approx(
        result.tau_ratio / 0.7, abs=1e-9)
    assert result.solver.startswith("bisection")


def test_no_root_in_range_is_refused():
    # Endpoint signs alone cannot exclude interior roots. Check the full interval.
    assert cyclic_loading_factor_roots(
        design_mean_tension_kn=1000, design_tension_kn=1000, neqv=1, ucy0=2) == []
    with pytest.raises(ValueError, match="not established"):
        characteristic_cyclic_loading_factor(
            design_mean_tension_kn=1000.0, design_tension_kn=1000.0, neqv=1.0, ucy0=2.0)


def test_g_negative_at_both_ends_is_not_called_rootless():
    # Synthetic case at the screening limit. Substituting 25 cycles in
    # Eqs. (3.11)-(3.19) gives roots near 0.100371 and 0.560937.
    # Equal signs at 0 and 1 alone cannot establish that no root exists.
    ratio = 1100.0 / 1115.0
    inputs = dict(neqv=25.0, ucy0=0.05, ocr=10.0)

    def g(x):
        return x - ratio * cyclic_loading_factor(tau_ratio=x, **inputs)

    assert g(0.0) == pytest.approx(-0.033670, abs=1e-6)
    assert g(0.4) == pytest.approx(0.016998, abs=1e-6)
    assert g(1.0) == pytest.approx(-0.014290, abs=1e-6)
    with pytest.raises(ValueError, match="more than one") as caught:
        characteristic_cyclic_loading_factor(
            design_mean_tension_kn=1100.0, design_tension_kn=1115.0, **inputs)
    assert "not established" in str(caught.value)


def test_three_roots_are_refused_not_resolved_to_the_passing_one():
    # Follow-up on aceengineer-website#660 (#7320, 30 Dec 2026): Td,mean 1,100 kN, Td 1,250 kN,
    # Neqv 5, Ucy0 0.07, OCR 29. x = 0.88 Ucy(x) has three roots in [0, 1]; for Rs 2,000 kN
    # and gamma_m 1.40 they give Rd 207.776, 678.798 and 1,455.710 kN, of which only the
    # highest passes Rd - Td >= 0. A converged fixed point must not hide the other two.
    ratio = 1100.0 / 1250.0
    roots = cyclic_loading_factor_roots(
        design_mean_tension_kn=1100.0, design_tension_kn=1250.0, neqv=5.0, ucy0=0.07, ocr=29.0)
    assert roots == pytest.approx([0.127990, 0.418140, 0.896717], abs=1e-6)
    rd = [2000.0 * (x / ratio) / 1.40 for x in roots]
    assert rd == pytest.approx([207.776, 678.798, 1455.710], abs=1e-3)
    with pytest.raises(ValueError, match="more than one") as caught:
        characteristic_cyclic_loading_factor(
            design_mean_tension_kn=1100.0, design_tension_kn=1250.0, neqv=5.0, ucy0=0.07,
            ocr=29.0)
    assert "not established" in str(caught.value)


def test_two_close_crossings_missed_by_a_uniform_grid_are_found():
    # At Ucy0 = 0.092775534 the first two crossings lie inside (0.267, 0.268); a uniform
    # grid of 1,000 steps misses both. The check must still see three roots and refuse.
    kwargs = dict(design_mean_tension_kn=1100.0, design_tension_kn=1250.0, neqv=5.0, ocr=29.0)
    roots = cyclic_loading_factor_roots(ucy0=0.092775534, **kwargs)
    assert len(roots) == 3
    assert 0.267 < roots[0] < roots[1] < 0.268
    with pytest.raises(ValueError, match="more than one"):
        characteristic_cyclic_loading_factor(ucy0=0.092775534, **kwargs)


def test_single_root_is_accepted_after_the_uniqueness_check():
    # At Ucy0 = 0.092775554 the close pair has gone: the single root is near 0.900421714.
    kwargs = dict(design_mean_tension_kn=1100.0, design_tension_kn=1250.0, neqv=5.0, ocr=29.0)
    assert cyclic_loading_factor_roots(ucy0=0.092775554, **kwargs) == pytest.approx(
        [0.900421714], abs=1e-8)
    result = characteristic_cyclic_loading_factor(ucy0=0.092775554, **kwargs)
    assert result.tau_ratio == pytest.approx(0.900421714, abs=1e-8)
    assert "unique" in result.uniqueness


def test_partial_factors_require_an_integer_class_and_named_state():
    assert partial_factors("ULS", np.int32(1)) == PARTIAL_FACTORS["ULS", 1]
    for invalid in (1.0, np.float64(2), np.timedelta64(1, "s"), np.datetime64("NaT"),
                    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True),
                    math.nan, None, 1 + 0j, "1", []):
        with pytest.raises(ValueError, match="consequence"):
            partial_factors("ULS", invalid)
        with pytest.raises(ValueError, match="limit state"):
            partial_factors(invalid, 1)


@pytest.mark.parametrize("invalid", [np.bool_(True), np.timedelta64(1, "h")])
def test_class_cannot_be_boolean_or_time(invalid):
    kwargs = dict(mean_tension_kn=1000, dynamic_tension_kn=500, limit_state="ULS")
    assert design_line_tension(**kwargs, consequence_class=np.int64(2)).design_tension_kn == 2450
    with pytest.raises(ValueError, match="consequence"):
        design_line_tension(**kwargs, consequence_class=invalid)


def test_depth_bound_is_conditional_on_the_bearing_factor():
    from digitalmodel.geotechnical.plate_anchors import plate_anchor_bearing_factor

    def bound(z):
        return minimum_plate_depth(
            design_tension_kn=1000, gamma_m=1.4, bearing_capacity_factor=plate_anchor_bearing_factor(z, 2),
            shape_factor=1.1, eta=0.75, plate_area_m2=8, ucy=1.25,
            su_seabed_kpa=15, su_gradient_kpa_per_m=1.5)

    assert bound(10) == pytest.approx(-0.572391, abs=1e-6)
    assert bound(1e-9) > 0
    assert bound(2.151784) == pytest.approx(2.151784, abs=2e-6)
    assert "does not establish seabed capacity" in minimum_plate_depth.__doc__


def test_cyclic_readings_are_explicit_assumptions():
    from digitalmodel.geotechnical import plate_anchor_cyclic as cyclic

    assert "pending direct verification" in cyclic.__doc__
    assert "m = 0.82 is assumed" in cyclic.ocr_from_strength_ratio.__doc__
    assert "Ucy = 1.0" in cyclic.__doc__ and "safety is not established" in cyclic.__doc__
