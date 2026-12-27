"""Three-phase bolted fault current at a transformer secondary bus (#8056).

Comparator: the worked example of James Phillips, "Short-circuit calculations using
transformer and source impedance", IAEI Magazine, July/August 2018 (free,
https://iaeimagazine.org/magazine/topics/short-circuit-calculations), and the closed
forms themselves. The article's 1500 kVA, 480Y/277 V, 5.75 % transformer on a 13.2 kV
primary with 6740 A of utility short-circuit current gives FLA 1804 A, kVA_sc
154,097 kVA, %Z_source 0.97 %, 26,845 A with the source and 31,374 A with an infinite
bus. Its published currents are computed from those rounded intermediates, so they are
asserted to 0.1 %; the unrounded closed form is asserted exactly.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.power.protection import fault_current
from digitalmodel.power.protection.fault_current import (
    ROOT_THREE,
    fault_current_point_to_point,
    full_load_current,
    source_percent_impedance,
)

# IAEI July/August 2018 worked example.
EXAMPLE = dict(
    transformer_kva=1500.0,
    transformer_percent_z=5.75,
    secondary_volts_ll=480.0,
    primary_volts_ll=13200.0,
    primary_short_circuit_a=6740.0,
)
EXACT = {"rel": 1e-12, "abs": 0}


def test_full_load_current_matches_the_published_1804_a():
    fla = full_load_current(1500.0, 480.0)
    assert fla == pytest.approx(1500e3 / (ROOT_THREE * 480.0), **EXACT)
    assert fla == pytest.approx(1804.0, abs=0.5)


def test_source_impedance_matches_the_published_154097_kva_and_0_97_percent():
    percent, kva = source_percent_impedance(1500.0, 13200.0, 6740.0)
    assert kva == pytest.approx(ROOT_THREE * 13200.0 * 6740.0 / 1000.0, **EXACT)
    assert kva == pytest.approx(154097.0, abs=1.0)
    assert percent == pytest.approx(100.0 * 1500.0 / kva, **EXACT)
    assert percent == pytest.approx(0.97, abs=0.005)


def test_published_fault_currents_with_and_without_the_source():
    r = fault_current_point_to_point(**EXAMPLE)
    fla = 1500e3 / (ROOT_THREE * 480.0)
    kva_sc = ROOT_THREE * 13200.0 * 6740.0 / 1000.0
    percent_source = 100.0 * 1500.0 / kva_sc
    assert r.source_percent_impedance == pytest.approx(percent_source, **EXACT)
    assert r.total_percent_impedance == pytest.approx(5.75 + percent_source, **EXACT)
    assert r.fault_current_a == pytest.approx(100.0 * fla / (5.75 + percent_source), **EXACT)
    assert r.fault_current_infinite_source_a == pytest.approx(100.0 * fla / 5.75, **EXACT)
    # The published 26,845 A and 31,374 A come from the article's rounded intermediates.
    assert r.fault_current_a == pytest.approx(26845.0, rel=1e-3)
    assert r.fault_current_infinite_source_a == pytest.approx(31374.0, rel=1e-3)
    # Including the source lowers the fault current.
    assert r.fault_current_a < r.fault_current_infinite_source_a


def test_without_the_utility_current_the_result_is_the_infinite_bus_value():
    r = fault_current_point_to_point(
        transformer_kva=1500.0, transformer_percent_z=5.75, secondary_volts_ll=480.0
    )
    assert r.source_percent_impedance is None
    assert r.short_circuit_kva is None
    assert r.fault_current_a == r.fault_current_infinite_source_a
    assert any("source impedance not established" in w for w in r.warnings)


def test_x_over_r_is_not_established_without_the_r_and_x_split():
    r = fault_current_point_to_point(**EXAMPLE)
    assert r.x_over_r is None
    assert any("X/R not established" in w for w in r.warnings)
    with_split = fault_current_point_to_point(
        **EXAMPLE, transformer_percent_r=1.0, transformer_percent_x=5.66
    )
    assert with_split.x_over_r == pytest.approx(5.66, **EXACT)
    # The split is consistent with 5.75 %, so no warning about it, and no value changes.
    assert not any("more than 5 %" in w for w in with_split.warnings)
    assert with_split.fault_current_a == pytest.approx(r.fault_current_a, **EXACT)


def test_an_inconsistent_r_and_x_split_is_reported_without_changing_the_current():
    r = fault_current_point_to_point(
        **EXAMPLE, transformer_percent_r=1.0, transformer_percent_x=9.0
    )
    assert r.x_over_r == pytest.approx(9.0, **EXACT)
    assert any("more than 5 %" in w for w in r.warnings)
    assert r.fault_current_a == pytest.approx(
        fault_current_point_to_point(**EXAMPLE).fault_current_a, **EXACT
    )


@pytest.mark.parametrize(
    ("rating", "margin", "satisfied"),
    [(65000.0, 65000.0 - 26834.879763133437, True), (22000.0, 22000.0 - 26834.879763133437, False)],
)
def test_the_rating_check_reports_the_margin(rating, margin, satisfied):
    r = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=rating)
    assert r.rating_margin_a == pytest.approx(margin, rel=1e-9)
    assert r.rating_satisfied is satisfied


def test_a_rating_equal_to_the_fault_current_within_rounding_is_satisfied():
    # F14 (#7106): the check is judged through common.limits.within_limit, so a rating
    # one floating-point step below a bound (equal to 1e-9 relative) counts as equal,
    # while a rating 1e-6 relative below it does not. The margin is reported unchanged.
    # FIX 028: with a source, equality with the estimate is unresolved (the utility
    # angle is unknown); equality with the infinite-bus bound passes.
    r0 = fault_current_point_to_point(**EXAMPLE)
    fault, infinite = r0.fault_current_a, r0.fault_current_infinite_source_a
    at_rounding = math.nextafter(fault, 0.0)
    r = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=at_rounding)
    assert r.rating_margin_a == at_rounding - fault < 0.0
    assert r.rating_satisfied is None
    below = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=fault * (1.0 - 1e-6))
    assert below.rating_satisfied is False
    exact = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=fault)
    assert exact.rating_margin_a == 0.0 and exact.rating_satisfied is None
    bound = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=math.nextafter(infinite, 0.0))
    assert bound.rating_satisfied is True
    short = fault_current_point_to_point(**EXAMPLE, equipment_rating_a=infinite * (1.0 - 1e-6))
    assert short.rating_satisfied is None


def test_without_a_rating_the_check_is_not_made():
    r = fault_current_point_to_point(**EXAMPLE)
    assert r.rating_margin_a is None and r.rating_satisfied is None
    assert any("interrupting-rating check is not made" in w for w in r.warnings)


def test_every_result_carries_the_screening_notice_and_its_sources():
    r = fault_current_point_to_point(**EXAMPLE)
    assert any("not a short-circuit study" in w for w in r.warnings)
    assert any("IAEI Magazine" in s for s in r.references)
    assert any("caller supplied" in s for s in r.references)


@pytest.mark.parametrize("key", sorted(EXAMPLE))
def test_a_boolean_an_integer_too_large_for_a_float_and_zero_are_refused(key):
    for bad in (True, 10**400, 0, -1.0, float("nan")):
        with pytest.raises(ValueError, match=key):
            fault_current_point_to_point(**{**EXAMPLE, key: bad})


def test_an_impedance_above_100_percent_is_refused():
    with pytest.raises(ValueError, match="at most 100"):
        fault_current_point_to_point(**{**EXAMPLE, "transformer_percent_z": 101.0})


@pytest.mark.parametrize("key", ["primary_volts_ll", "primary_short_circuit_a"])
def test_half_a_source_pair_is_refused(key):
    with pytest.raises(ValueError, match="or neither"):
        fault_current_point_to_point(**{k: v for k, v in EXAMPLE.items() if k != key})


def test_half_an_r_and_x_pair_is_refused():
    with pytest.raises(ValueError, match="or neither"):
        fault_current_point_to_point(**EXAMPLE, transformer_percent_r=1.0)


def test_an_overflowing_full_load_current_is_refused():
    # 1e308 kVA over a subnormal voltage overflows the division.
    with pytest.raises(ValueError, match="overflows a float"):
        full_load_current(1e308, 5e-324)


def test_the_fault_current_scales_with_the_transformer_rating():
    one = fault_current_point_to_point(**EXAMPLE)
    two = fault_current_point_to_point(**{**EXAMPLE, "transformer_kva": 3000.0})
    # Twice the rating doubles the full-load current, and the source impedance on the
    # larger base also doubles, so the bus fault current rises by less than two: the same
    # utility supplies a stiffer transformer.
    assert two.full_load_current_a == pytest.approx(2.0 * one.full_load_current_a, **EXACT)
    assert two.source_percent_impedance == pytest.approx(
        2.0 * one.source_percent_impedance, **EXACT
    )
    ratio = two.fault_current_a / one.fault_current_a
    assert 1.0 < ratio < 2.0
    assert ratio == pytest.approx(
        2.0 * (5.75 + one.source_percent_impedance) / (5.75 + two.source_percent_impedance), **EXACT
    )
    # The infinite-bus value, which has no source term, does double.
    assert two.fault_current_infinite_source_a == pytest.approx(
        2.0 * one.fault_current_infinite_source_a, **EXACT
    )
    assert math.isfinite(two.fault_current_a)


def test_unknown_utility_angle_can_reverse_a_scalar_rating_pass():
    case = dict(EXAMPLE, primary_short_circuit_a=4400,
                transformer_percent_r=1, transformer_percent_x=5.662376)
    r = fault_current_point_to_point(**case, equipment_rating_a=25000)
    # A utility X/R of 1 gives equal real and imaginary components.
    component = 100 * 1500e3 / (math.sqrt(6) * 13200 * 4400)
    z = math.hypot(1 + component, 5.662376 + component)
    actual = 100 * 1500e3 / (math.sqrt(3) * 480 * z)
    assert actual == pytest.approx(25686.92, abs=0.01)
    assert r.fault_current_a == pytest.approx(24916.41, abs=0.01)
    assert r.fault_current_a < 25000 < actual
    assert r.rating_satisfied is None
    assert any("equal impedance angles" in w for w in r.warnings)
    for rating, expected in [(r.fault_current_a, None), (r.fault_current_infinite_source_a, True)]:
        assert fault_current_point_to_point(**case, equipment_rating_a=rating).rating_satisfied is expected


def test_published_formulas_convert_volts_and_kva():
    assert full_load_current(1500, 480) == pytest.approx(1804.220, abs=0.001)
    assert source_percent_impedance(1500, 13200, 6740)[1] == pytest.approx(154097.096, abs=0.001)
    for doc in (fault_current.__doc__, full_load_current.__doc__):
        assert "1000 kVA / (sqrt(3) V_LL)" in doc
    for doc in (fault_current.__doc__, source_percent_impedance.__doc__):
        assert "V_LL,primary I_SC,primary / 1000" in doc


def test_references_exclude_unverified_method_and_tolerance_claims():
    r = fault_current_point_to_point(**EXAMPLE)
    for doc in (fault_current.__doc__, *r.references):
        assert "IEEE 141" not in doc and "IEEE 551" not in doc
        assert "C57.12.00" not in doc
    assert any("tolerance" in w for w in r.warnings)
