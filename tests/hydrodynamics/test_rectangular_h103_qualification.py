"""Independent arithmetic and conservative status tests; no solver is imported.

All dimensions and flow inputs below are synthetic arithmetic examples, not
measured data or published material properties. Approximate comparisons use
pytest's default floating-point roundoff allowance, not engineering acceptance.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.rectangular_h103_qualification import (
    FiniteLookupDomain,
    SuppliedFlowRange,
    beyond_table_sensitivity,
    flow_numbers,
    qualify_rectangular_h103,
)


def test_axis_dimensions_independent_hand_calculation():
    """For L=8, W=2, H=1 m, projected areas are 2, 8, 16 m².

    Sort each face: (a,b,c) = (1,2,8), (1,8,2), (2,8,1).
    Thus b/a = 2,8,4; c/sqrt(ab) = 8/sqrt(2),2/sqrt(8),1/4.
    Branch convention: existing rectangular calculator get_translational_cd;
    a ratio below unity selects plate, otherwise prism. This tests arithmetic
    consistency with that convention, not H103 physical validity.
    """
    result = qualify_rectangular_h103(length_m=8, width_m=2, height_m=1)
    for axis, area, ratio, slenderness, branch in (
        ("x", 2, 2, 8 / math.sqrt(2), "prism"),
        ("y", 8, 8, 2 / math.sqrt(8), "plate"),
        ("z", 16, 4, 0.25, "plate"),
    ):
        row = result["axes"][axis]
        assert row["projected_area_m2"] == pytest.approx(area)
        assert row["projected_aspect_ratio"] == pytest.approx(ratio)
        assert row["streamwise_aspect_ratio"] == pytest.approx(slenderness)
        assert row["drag_branch"] == branch
    assert result["axes"]["x"]["drag_geometry"] == "NON_SQUARE_ROD_APPROXIMATION"


def test_cube_does_not_establish_physical_qualification():
    """A synthetic unit cube has unity aspect ratios on every axis.

    Equality selects prism per get_translational_cd; square geometry alone
    supplies neither Reynolds applicability nor a horizontal added-mass basis.
    """
    result = qualify_rectangular_h103(length_m=1, width_m=1, height_m=1)
    assert result["status"] == "NOT_EVALUATED"
    for row in result["axes"].values():
        assert row["drag_branch"] == "prism"
        assert row["drag_geometry"] == "SQUARE_ROD_GEOMETRY_ONLY"
        assert row["drag_lookup_status"] == "NOT_EVALUATED"
        assert row["added_mass_lookup_status"] == "NOT_EVALUATED"
        assert row["added_mass_applicability"] == "NOT_EVALUATED"


def test_scale_and_axis_permutation_invariants():
    """Scaling all lengths by 2 gives 4 times area and unchanged ratios.

    Exchanging L and W exchanges x and y, with z unchanged. These follow
    directly from rectangular projection products, independent of any table.
    """
    base = qualify_rectangular_h103(length_m=8, width_m=2, height_m=1)["axes"]
    scaled = qualify_rectangular_h103(length_m=16, width_m=4, height_m=2)["axes"]
    swapped = qualify_rectangular_h103(length_m=2, width_m=8, height_m=1)["axes"]
    for axis in base:
        assert scaled[axis]["projected_area_m2"] == 4 * base[axis]["projected_area_m2"]
        assert (
            scaled[axis]["projected_aspect_ratio"]
            == base[axis]["projected_aspect_ratio"]
        )
        assert (
            scaled[axis]["streamwise_aspect_ratio"]
            == base[axis]["streamwise_aspect_ratio"]
        )
    assert swapped["x"] == base["y"]
    assert swapped["y"] == base["x"]
    assert swapped["z"] == base["z"]


def test_dimensionless_flow_independent_hand_calculation():
    """Synthetic U=2 m/s, D=0.5 m, nu=0.000002 m²/s, T=3 s.

    NASA Glenn, 'Reynolds Number', Re=UD/nu: 2*0.5/0.000002=500000.
    'Forces on Cylinders and Plates in an Oscillating Fluid' (1958), p.423,
    period parameter UT/D: 2*3/0.5=12. Neither value is an acceptance limit.
    """
    result = flow_numbers(
        speed_m_s=2,
        characteristic_length_m=0.5,
        kinematic_viscosity_m2_s=0.000002,
        period_s=3,
    )
    assert result["reynolds_number"] == pytest.approx(500000)
    assert result["keulegan_carpenter_number"] == pytest.approx(12)
    assert result["status"] == "NOT_EVALUATED"
    assert result["sources"]


def test_missing_flow_evidence_is_explicit():
    """No viscosity or period means no Re or KC, even at known velocity."""
    result = flow_numbers(speed_m_s=2, characteristic_length_m=0.5)
    assert result["reynolds_number"] is None
    assert result["keulegan_carpenter_number"] is None
    assert "kinematic_viscosity_m2_s" in result["missing_inputs"]
    assert "period_s" in result["missing_inputs"]


def test_partial_flow_evidence_is_not_inferred():
    """For synthetic U=D=T=1, KC=1; viscosity and hence Re remain unknown."""
    result = flow_numbers(speed_m_s=1, characteristic_length_m=1, period_s=1)
    assert result["keulegan_carpenter_number"] == 1
    assert result["reynolds_number"] is None
    assert result["missing_inputs"] == ["kinematic_viscosity_m2_s"]


@pytest.mark.parametrize("size", [1e-200, 1e200])
def test_unrepresentable_projection_is_rejected(size):
    """Synthetic extreme scales underflow/overflow area in float arithmetic.

    The diagnostic shall reject the projection instead of returning a true
    zero, infinite ratio, or an incidental division-by-zero error.
    """
    with pytest.raises(ValueError, match="derived geometry"):
        qualify_rectangular_h103(length_m=size, width_m=size, height_m=size)


def test_lookup_lower_bound_and_missing_selected_domain():
    """A synthetic cube ratio=1 is below supplied prism domain [2,3].

    A supplied plate domain cannot cover the selected prism branch. These
    endpoints are synthetic test policy, not values from a licensed table.
    """
    domain = FiniteLookupDomain(2, 3, "Synthetic arithmetic domain, this test")
    outside = qualify_rectangular_h103(
        length_m=1,
        width_m=1,
        height_m=1,
        prism_drag_domain=domain,
    )
    missing = qualify_rectangular_h103(
        length_m=1,
        width_m=1,
        height_m=1,
        plate_drag_domain=domain,
    )
    assert outside["axes"]["z"]["drag_lookup_status"] == "OUTSIDE_SUPPLIED_DOMAIN"
    assert missing["axes"]["z"]["drag_lookup_status"] == "NOT_EVALUATED"


def test_zero_speed_is_a_true_zero():
    """UD/nu and UT/D are both zero when U=0 and other inputs are known."""
    result = flow_numbers(
        speed_m_s=0, characteristic_length_m=1, kinematic_viscosity_m2_s=1, period_s=1
    )
    assert result["reynolds_number"] == 0
    assert result["keulegan_carpenter_number"] == 0


def test_finite_lookup_coverage_is_not_acceptance():
    """Synthetic domains [1,4] for plate, [1,2] for prism; not H103 values.

    For the 8x2x1 box, x prism ratio=8/sqrt(2)>2; y plate ratio=8>4;
    z plate ratio=4 is exactly the upper endpoint. Added-mass b/a ratios
    are 2,8,4. No extrapolation or infinity-sentinel interpolation is allowed.
    """
    plate = FiniteLookupDomain(1, 4, "Synthetic arithmetic domain, this test")
    prism = FiniteLookupDomain(1, 2, "Synthetic arithmetic domain, this test")
    result = qualify_rectangular_h103(
        length_m=8,
        width_m=2,
        height_m=1,
        plate_drag_domain=plate,
        prism_drag_domain=prism,
        added_mass_domain=plate,
    )
    axes = result["axes"]
    assert axes["x"]["drag_lookup_status"] == "OUTSIDE_SUPPLIED_DOMAIN"
    assert axes["y"]["drag_lookup_status"] == "OUTSIDE_SUPPLIED_DOMAIN"
    assert axes["z"]["drag_lookup_status"] == "WITHIN_SUPPLIED_DOMAIN"
    assert axes["x"]["added_mass_lookup_status"] == "WITHIN_SUPPLIED_DOMAIN"
    assert axes["y"]["added_mass_lookup_status"] == "OUTSIDE_SUPPLIED_DOMAIN"
    assert result["status"] == "NOT_EVALUATED"
    assert result["lookup_sources"]["plate_drag"] == plate.source


@pytest.mark.parametrize(
    "lower,upper,source",
    [
        (0, 2, "test"),
        (2, 1, "test"),
        (1, math.inf, "test"),
        (math.nan, 2, "test"),
        (1, 2, " "),
    ],
)
def test_invalid_or_unsourced_domain_is_rejected(lower, upper, source):
    """Finite bounds and a source are required; no numerical acceptance policy."""
    with pytest.raises(ValueError):
        FiniteLookupDomain(lower, upper, source)


@pytest.mark.parametrize("field", ["length_m", "width_m", "height_m"])
@pytest.mark.parametrize("invalid", [0, -1, math.inf, math.nan])
def test_invalid_geometry_is_rejected(field, invalid):
    """Lengths must be finite and positive for projection ratios to exist."""
    inputs = dict(length_m=1, width_m=1, height_m=1)
    inputs[field] = invalid
    with pytest.raises(ValueError, match=field):
        qualify_rectangular_h103(**inputs)


@pytest.mark.parametrize(
    "field,invalid",
    [
        ("speed_m_s", -1),
        ("speed_m_s", math.inf),
        ("speed_m_s", math.nan),
        ("characteristic_length_m", 0),
        ("characteristic_length_m", math.nan),
        ("kinematic_viscosity_m2_s", 0),
        ("kinematic_viscosity_m2_s", math.inf),
        ("period_s", 0),
        ("period_s", math.nan),
    ],
)
def test_invalid_flow_is_rejected(field, invalid):
    """Signed velocity is not a speed magnitude; divisors must be positive."""
    inputs = dict(
        speed_m_s=1, characteristic_length_m=1, kinematic_viscosity_m2_s=1, period_s=1
    )
    inputs[field] = invalid
    with pytest.raises(ValueError, match=field):
        flow_numbers(**inputs)


# --- Lookups above the last finite table node (issue 2136) -------------------
# All ratios and coefficients below are synthetic arithmetic inputs, not
# values from DNV-RP-H103 or any other licensed table.

SYNTHETIC = "Synthetic arithmetic table, this test"


def _beyond(**overrides):
    inputs = dict(
        ratio=109,
        last_ratio=10,
        last_value=1.0,
        limit_value=2.0,
        sentinel_ratio=1000,
        source=SYNTHETIC,
    )
    inputs.update(overrides)
    return beyond_table_sensitivity(**inputs)


def test_beyond_table_hand_calculation():
    """Legacy linear interpolation from node (10, 1.0) to sentinel (1000, 2.0).

    At r=109: 1.0 + (2.0-1.0)*(109-10)/(1000-10) = 1.0 + 99/990 = 1.1.
    The infinite-ratio value is 2.0, so the legacy value is 0.9 below it.
    Under an assumed monotone approach the coefficient lies in [1.0, 2.0].
    """
    result = _beyond()
    assert result["legacy_linear_value"] == pytest.approx(1.1)
    assert result["legacy_linear_value"] == pytest.approx(
        float(np.interp(109, [10, 1000], [1.0, 2.0]))
    )
    assert result["legacy_deviation_from_limit"] == pytest.approx(0.9)
    assert result["monotone_bounds"] == (1.0, 2.0)
    assert result["bound_width"] == pytest.approx(1.0)
    assert result["bound_basis"] == "ASSUMED_MONOTONE"
    assert result["status"] == "NOT_EVALUATED"
    assert result["source"] == SYNTHETIC


def test_beyond_table_sentinel_choice_moves_legacy_value():
    """Sentinel 100 instead of 1000: at r=55, 1.0 + 45/90 = 1.5.

    The same ratio 55 with sentinel 1000 gives 1.0 + 45/990, about 1.04545.
    The legacy value depends on the sentinel; the bounds do not.
    """
    near = _beyond(ratio=55, sentinel_ratio=100)
    far = _beyond(ratio=55, sentinel_ratio=1000)
    assert near["legacy_linear_value"] == pytest.approx(1.5)
    assert far["legacy_linear_value"] == pytest.approx(1.0 + 45 / 990)
    assert near["monotone_bounds"] == far["monotone_bounds"]


def test_beyond_table_decreasing_limit_and_above_sentinel():
    """Limit below the last node: bounds sort to (0.5, 1.0).

    Above the sentinel the legacy interp1d call raises, so no legacy value.
    """
    result = _beyond(limit_value=0.5, ratio=2000)
    assert result["monotone_bounds"] == (0.5, 1.0)
    assert result["legacy_linear_value"] is None
    assert result["legacy_deviation_from_limit"] is None
    assert result["sentinel_coverage"] == "ABOVE_SENTINEL"
    assert _beyond()["sentinel_coverage"] == "WITHIN_SENTINEL"


@pytest.mark.parametrize(
    "last_value, limit_value",
    [(0.6, 1.99), (0.7, 2.9), (2.9, 0.3), (1e17, 1.0)],
)
def test_beyond_table_on_sentinel_returns_the_node_value(last_value, limit_value):
    """At r = sentinel the fraction (1e5-10)/(1e5-10) is exactly 1.0.

    interp1d returns the node value limit_value there. The difference form
    gives 0.6 + (1.99 - 0.6) * 1.0 = 1.9900000000000002 (an ulp above both
    nodes) and, with sentinel 1000, 1e17 + (1 - 1e17) * 1.0 = 0.0, because
    1 - 1e17 rounds to -1e17.
    """
    for sentinel in (1e5, 1e3):
        result = _beyond(ratio=sentinel, sentinel_ratio=sentinel,
                         last_value=last_value, limit_value=limit_value)
        low, high = result["monotone_bounds"]
        assert result["legacy_linear_value"] == limit_value
        assert result["legacy_deviation_from_limit"] == 0.0
        assert low <= result["legacy_linear_value"] <= high


def test_beyond_table_accepts_numpy_integers():
    result = _beyond(ratio=np.int32(109), last_ratio=np.int64(10))
    assert result["legacy_linear_value"] == pytest.approx(1.1)


@pytest.mark.parametrize(
    "field",
    ["ratio", "last_ratio", "last_value", "limit_value", "sentinel_ratio"],
)
@pytest.mark.parametrize(
    "invalid,error",
    [
        (math.nan, ValueError),
        (math.inf, ValueError),
        (0, ValueError),
        (-1, ValueError),
        (True, TypeError),
        (np.bool_(True), TypeError),
        (None, TypeError),
        (1j, TypeError),
        ("2", TypeError),
        (np.ma.masked, TypeError),
        (datetime.timedelta(seconds=1), TypeError),
        (datetime.datetime(2026, 1, 1), TypeError),
        (datetime.date(2026, 1, 1), TypeError),
        (datetime.time(1, 0), TypeError),
        (np.timedelta64(1, "s"), TypeError),
        (np.datetime64("2026-01-01"), TypeError),
        (np.complex128(1), TypeError),
        (np.array(np.nan), ValueError),
        (np.float64(np.nan), ValueError),
        (np.ma.masked_array([1.0], mask=[True])[0], TypeError),
        (" 2 ", TypeError),
        ("1e5x", TypeError),
    ],
)
def test_beyond_table_refuses_invalid_scalars(field, invalid, error):
    with pytest.raises(error, match=field):
        _beyond(**{field: invalid})


@pytest.mark.parametrize(
    "overrides,match",
    [
        (dict(ratio=10), "ratio must exceed last_ratio"),
        (dict(ratio=5), "ratio must exceed last_ratio"),
        (dict(sentinel_ratio=10), "sentinel_ratio must exceed last_ratio"),
        (dict(source=" "), "source"),
        (dict(source=None), "source"),
    ],
)
def test_beyond_table_refuses_inconsistent_inputs(overrides, match):
    with pytest.raises(ValueError, match=match):
        _beyond(**overrides)


@pytest.mark.parametrize("invalid", [True, np.bool_(True), None, "1", 1j])
def test_existing_diagnostics_refuse_non_real_scalars(invalid):
    """The shared validator refuses booleans and non-real values everywhere."""
    with pytest.raises(TypeError, match="length_m"):
        qualify_rectangular_h103(length_m=invalid, width_m=1, height_m=1)
    with pytest.raises(TypeError, match="speed_m_s"):
        flow_numbers(speed_m_s=invalid, characteristic_length_m=1)
    with pytest.raises(TypeError, match="lower"):
        FiniteLookupDomain(invalid, 2, SYNTHETIC)


def test_streamwise_ratio_bounds_hand_calculation():
    """For L=8, W=2, H=1 m the sorted faces are (a,b,c) = (1,2,8), (1,8,2), (2,8,1).

    Since a <= sqrt(ab) <= b, c/b <= c/sqrt(ab) <= c/a. Bounds by hand:
    x: 8/2=4 to 8/1=8; y: 2/8=0.25 to 2/1=2; z: 1/8=0.125 to 1/2=0.5.
    Only y straddles the legacy plate/prism boundary of unity.
    """
    axes = qualify_rectangular_h103(length_m=8, width_m=2, height_m=1)["axes"]
    for axis, low, high, sensitivity in (
        ("x", 4, 8, "BRANCH_STABLE"),
        ("y", 0.25, 2, "BRANCH_SENSITIVE"),
        ("z", 0.125, 0.5, "BRANCH_STABLE"),
    ):
        row = axes[axis]
        assert row["streamwise_ratio_bounds"] == pytest.approx((low, high))
        bound_low, bound_high = row["streamwise_ratio_bounds"]
        assert bound_low <= row["streamwise_aspect_ratio"] <= bound_high
        assert row["drag_branch_sensitivity"] == sensitivity


def test_square_face_bounds_collapse_to_the_legacy_ratio():
    """A square face has a = b = sqrt(ab), so both bounds equal c/a."""
    axes = qualify_rectangular_h103(length_m=3, width_m=1, height_m=1)["axes"]
    assert axes["x"]["streamwise_ratio_bounds"] == (3.0, 3.0)
    assert axes["x"]["drag_branch_sensitivity"] == "BRANCH_STABLE"


@pytest.mark.parametrize(
    "length, width, height",
    [
        # y face (a,b,c) = (0.1, 0.3, 0.3): c/b = 0.3/0.3 exactly unity.
        (0.3, 0.3, 0.1),
        # y face (a,b,c) = (0.3, 0.1 * 3, 0.1 + 0.2): decimal-built b and c.
        (0.1 * 3, 0.1 + 0.2, 0.3),
        # y face (a,b,c) = (0.2, 0.8, 0.7 + 0.1): c/b just below unity.
        (0.8, 0.7 + 0.1, 0.2),
    ],
)
def test_lower_bound_on_unity_counts_as_prism(length, width, height):
    """c/b on unity (within rel_tol=1e-9) is the legacy prism side, so stable."""
    row = qualify_rectangular_h103(length_m=length, width_m=width, height_m=height)[
        "axes"
    ]["y"]
    assert math.isclose(row["streamwise_ratio_bounds"][0], 1, rel_tol=1e-9)
    assert row["drag_branch_sensitivity"] == "BRANCH_STABLE"


def test_upper_bound_on_unity_is_prism_side():
    """z face (a,b,c) = (1,4,1): bounds 0.25 to 1; c/a on unity is prism side.

    The legacy ratio 1/sqrt(4) = 0.5 selects plate, but the shortest-side
    reference c/a = 1 selects prism, so the branch depends on the reference.
    """
    row = qualify_rectangular_h103(length_m=4, width_m=1, height_m=1)["axes"]["z"]
    assert row["streamwise_ratio_bounds"] == (0.25, 1.0)
    assert row["drag_branch_sensitivity"] == "BRANCH_SENSITIVE"


def test_ratio_bounds_accept_numpy_integers():
    """np.int32 and np.int64 dimensions give the same bounds as Python ints."""
    plain = qualify_rectangular_h103(length_m=8, width_m=2, height_m=1)["axes"]
    numpy_axes = qualify_rectangular_h103(
        length_m=np.int32(8), width_m=np.int64(2), height_m=np.int32(1)
    )["axes"]
    for axis in plain:
        assert (
            numpy_axes[axis]["streamwise_ratio_bounds"]
            == plain[axis]["streamwise_ratio_bounds"]
        )


@pytest.mark.parametrize("field", ["length_m", "width_m", "height_m"])
@pytest.mark.parametrize(
    "invalid",
    [
        True,
        np.bool_(False),
        None,
        "2",
        2j,
        np.ma.masked,
        datetime.timedelta(seconds=1),
        datetime.datetime(2026, 1, 1),
    ],
)
def test_every_dimension_refuses_non_real_scalars(field, invalid):
    """Every dimension, not only length, is refused before any ratio is formed."""
    inputs = dict(length_m=1, width_m=1, height_m=1)
    inputs[field] = invalid
    with pytest.raises((TypeError, ValueError), match=field):
        qualify_rectangular_h103(**inputs)


def test_supplied_flow_ranges_hand_calculation():
    """Synthetic U=2, D=0.5, nu=0.000002, T=3 gives Re=500000, KC=12.

    Re range [100000, 400000] excludes 500000; KC range [10, 20] holds 12.
    Both ranges are synthetic arithmetic limits, not published thresholds.
    """
    result = flow_numbers(
        speed_m_s=2,
        characteristic_length_m=0.5,
        kinematic_viscosity_m2_s=0.000002,
        period_s=3,
        reynolds_range=SuppliedFlowRange(100000, 400000, SYNTHETIC),
        kc_range=SuppliedFlowRange(10, 20, SYNTHETIC),
    )
    assert result["reynolds_range_status"] == "OUTSIDE_SUPPLIED_RANGE"
    assert result["kc_range_status"] == "WITHIN_SUPPLIED_RANGE"
    assert result["range_sources"] == {"reynolds": SYNTHETIC, "kc": SYNTHETIC}
    assert result["status"] == "NOT_EVALUATED"
    assert "unverified" in result["limitation"]


def test_flow_ranges_absent_or_number_missing_stay_not_evaluated():
    """No range, or a range without the number it bounds, is not evaluated."""
    plain = flow_numbers(speed_m_s=1, characteristic_length_m=1)
    assert plain["reynolds_range_status"] == "NOT_EVALUATED"
    assert plain["kc_range_status"] == "NOT_EVALUATED"
    assert plain["range_sources"] == {"reynolds": None, "kc": None}
    assert plain["limitation"] == (
        "No geometry-specific Reynolds or oscillatory-flow limits supplied"
    )
    ranged = flow_numbers(
        speed_m_s=1,
        characteristic_length_m=1,
        reynolds_range=SuppliedFlowRange(0, 1, SYNTHETIC),
        kc_range=SuppliedFlowRange(0, 1, SYNTHETIC),
    )
    assert ranged["reynolds_range_status"] == "NOT_EVALUATED"
    assert ranged["kc_range_status"] == "NOT_EVALUATED"


def test_flow_range_edges_built_from_decimal_inputs_count_as_inside():
    """KC = 0.1*3/0.1 is 2.9999999999999996 in floats; on edge 3 it is inside.

    The lower edge 0 admits KC=0 at zero speed; just past an edge is outside.
    """
    kc = flow_numbers(speed_m_s=0.1, characteristic_length_m=0.1, period_s=3)
    assert kc["keulegan_carpenter_number"] != 3
    for edges in ((3, 5), (1, 3)):
        r = flow_numbers(
            speed_m_s=0.1,
            characteristic_length_m=0.1,
            period_s=3,
            kc_range=SuppliedFlowRange(*edges, SYNTHETIC),
        )
        assert r["kc_range_status"] == "WITHIN_SUPPLIED_RANGE"
    still = flow_numbers(
        speed_m_s=0,
        characteristic_length_m=1,
        period_s=1,
        kc_range=SuppliedFlowRange(0, 1, SYNTHETIC),
    )
    assert still["kc_range_status"] == "WITHIN_SUPPLIED_RANGE"
    rng = SuppliedFlowRange(np.int32(1), np.int32(3), SYNTHETIC)
    assert rng.coverage(3.000001) == "OUTSIDE_SUPPLIED_RANGE"
    assert rng.coverage(0.999999) == "OUTSIDE_SUPPLIED_RANGE"


@pytest.mark.parametrize(
    "lower,upper,source,error",
    [
        (-1, 2, SYNTHETIC, ValueError),
        (0, 0, SYNTHETIC, ValueError),
        (3, 2, SYNTHETIC, ValueError),
        (math.nan, 2, SYNTHETIC, ValueError),
        (0, math.inf, SYNTHETIC, ValueError),
        (True, 2, SYNTHETIC, TypeError),
        (np.bool_(False), 2, SYNTHETIC, TypeError),
        (None, 2, SYNTHETIC, TypeError),
        (1j, 2, SYNTHETIC, TypeError),
        ("1", 2, SYNTHETIC, TypeError),
        (datetime.timedelta(1), 2, SYNTHETIC, TypeError),
        (np.ma.masked, 2, SYNTHETIC, TypeError),
        (0, 2, " ", ValueError),
        (0, 2, None, ValueError),
    ],
)
def test_supplied_flow_range_refuses_invalid_bounds(lower, upper, source, error):
    with pytest.raises(error):
        SuppliedFlowRange(lower, upper, source)


@pytest.mark.parametrize("invalid", [-1, math.nan, True, None, "1", 1j])
def test_supplied_flow_range_coverage_refuses_invalid_values(invalid):
    with pytest.raises((TypeError, ValueError), match="value"):
        SuppliedFlowRange(0, 1, SYNTHETIC).coverage(invalid)


@pytest.mark.parametrize("bad", [(0, 1), FiniteLookupDomain(1, 2, "x"), "range"])
def test_flow_numbers_refuses_non_range_limits(bad):
    with pytest.raises(TypeError, match="kc_range"):
        flow_numbers(speed_m_s=1, characteristic_length_m=1, kc_range=bad)


def _heave_factor(a, b, c):
    """Independent restatement: lambda = sqrt(ab)/(c + sqrt(ab))."""
    lam = math.sqrt(a * b) / (c + math.sqrt(a * b))
    return lam, 1 + math.sqrt((1 - lam**2) / (2 * (1 + lam**2)))


def test_heave_correction_hand_calculation_and_axis_roles():
    """For L=8, W=2, H=1 m the sorted faces are (1,2,8), (1,8,2), (2,8,1).

    z: lambda = 4/5 = 0.8, factor = 1 + sqrt(0.36/3.28) = 1.331295...
    y: lambda = sqrt(8)/(2+sqrt(8)) = 0.585786..., factor = 1.4945...
    x: lambda = sqrt(2)/(8+sqrt(2)) = 0.150221..., factor = 1.6913...
    Only z is the heave axis the correction was written for; x and y are
    the legacy permutation, reported as unqualified.
    """
    axes = qualify_rectangular_h103(length_m=8, width_m=2, height_m=1)["axes"]
    assert axes["z"]["heave_lambda"] == pytest.approx(0.8)
    assert axes["z"]["heave_correction_factor"] == pytest.approx(
        1 + math.sqrt(0.36 / 3.28)
    )
    for axis, face in (("x", (1, 2, 8)), ("y", (1, 8, 2)), ("z", (2, 8, 1))):
        lam, factor = _heave_factor(*face)
        row = axes[axis]
        assert row["heave_lambda"] == pytest.approx(lam)
        assert row["heave_correction_factor"] == pytest.approx(factor)
        assert row["heave_correction_increase"] == pytest.approx(factor - 1)
    assert axes["z"]["heave_correction_axis_role"] == "HEAVE_SOURCE_AXIS"
    assert axes["z"]["heave_correction_applicability"] == "NOT_EVALUATED"
    for axis in "xy":
        assert axes[axis]["heave_correction_axis_role"] == "HORIZONTAL_PERMUTATION"
        assert axes[axis]["heave_correction_applicability"] == "UNQUALIFIED"


def test_heave_correction_cube_and_limits():
    """Cube: lambda = 1/2 exactly, factor = 1 + sqrt(0.3) on every axis.

    lambda lies in (0, 1), so the factor lies in (1, 1 + sqrt(1/2)): a thin
    face (c -> 0) tends to 1, slowly (as sqrt(c)), a slender body (c -> inf) to 1.7071...
    """
    for row in qualify_rectangular_h103(length_m=1, width_m=1, height_m=1)[
        "axes"
    ].values():
        assert row["heave_lambda"] == 0.5
        assert row["heave_correction_factor"] == pytest.approx(1 + math.sqrt(0.3))
        assert row["heave_correction_bounds"] == (1.0, 1 + math.sqrt(0.5))
    thin = qualify_rectangular_h103(length_m=1, width_m=1, height_m=1e-9)["axes"]
    slender = qualify_rectangular_h103(length_m=1, width_m=1, height_m=1e9)["axes"]
    # c = 1e-9: 1 - lambda^2 ~ 2e-9 and 1 + lambda^2 ~ 2, so factor ~ 1 + sqrt(5e-10).
    assert thin["z"]["heave_correction_factor"] == pytest.approx(
        1 + math.sqrt(5e-10), rel=1e-9
    )
    assert slender["z"]["heave_correction_factor"] == pytest.approx(
        1 + math.sqrt(0.5), abs=1e-6
    )
    for row in (*thin.values(), *slender.values()):
        low, high = row["heave_correction_bounds"]
        assert low <= row["heave_correction_factor"] <= high


def test_heave_correction_numpy_integer_dimensions():
    """int32 millimetres converted to metres give the Python-float factor."""
    typed = qualify_rectangular_h103(
        length_m=np.int32(8000) / np.int32(1000),
        width_m=np.int32(2),
        height_m=np.int64(1),
    )["axes"]
    plain = qualify_rectangular_h103(length_m=8.0, width_m=2.0, height_m=1.0)["axes"]
    for axis in "xyz":
        assert typed[axis]["heave_correction_factor"] == pytest.approx(
            plain[axis]["heave_correction_factor"], rel=1e-12
        )


@pytest.mark.parametrize(
    "inputs,exact",
    [
        # 1 + 999 * (2e305 - 1) / (3e305 - 1) = 667 - 333 / (3e305 - 1),
        # which is 667 to within 1.1e-303.
        (dict(ratio=2e305, last_ratio=1, last_value=1, limit_value=1e3,
              sentinel_ratio=3e305), 667.0),
        # 1 + (1e308 - 1) * (1e308 - 1) / (1.5e308 - 1) = 1e308 / 1.5 = 6.667e307.
        (dict(ratio=1e308, last_ratio=1, last_value=1, limit_value=1e308,
              sentinel_ratio=1.5e308), 1e308 / 1.5),
        # 1e-300 + 1e-300 * (1e-300 / 2e-300) = 1.5e-300.
        (dict(ratio=2e-300, last_ratio=1e-300, last_value=1e-300,
              limit_value=2e-300, sentinel_ratio=3e-300), 1.5e-300),
    ],
)
def test_beyond_table_extreme_magnitudes_stay_finite_and_exact(inputs, exact):
    """Finite inputs in the stated domain give a finite, correct legacy value.

    Multiplying the two differences before dividing overflowed to inf in the
    first two cases and underflowed to 0 in the third (legacy 1e-300).
    """
    result = _beyond(**inputs)
    legacy = result["legacy_linear_value"]
    assert math.isfinite(legacy)
    assert legacy == pytest.approx(exact, rel=1e-12, abs=0)
    limit = inputs["limit_value"]
    assert result["legacy_deviation_from_limit"] == pytest.approx(
        abs(limit - exact), rel=1e-12, abs=0
    )
    low, high = result["monotone_bounds"]
    assert low <= legacy <= high


def test_beyond_table_ratio_on_sentinel_is_within_and_equals_limit():
    """At r = sentinel = 1000 interp1d returns the sentinel node value 2.0."""
    result = _beyond(ratio=1000)
    assert result["sentinel_coverage"] == "WITHIN_SENTINEL"
    assert result["legacy_linear_value"] == 2.0
    assert result["legacy_deviation_from_limit"] == 0.0


@pytest.mark.parametrize(
    "field",
    ["ratio", "last_ratio", "last_value", "limit_value", "sentinel_ratio"],
)
@pytest.mark.parametrize(
    "invalid",
    [
        np.timedelta64(5, "s"),
        np.datetime64("2026-01-01"),
        datetime.date(2026, 1, 1),
        np.complex128(1 + 0j),
        np.float64("nan"),
        np.array([2.0]),
        np.ma.masked_array(2.0, mask=True),
    ],
)
def test_beyond_table_refuses_numpy_non_reals(field, invalid):
    with pytest.raises((TypeError, ValueError), match=field):
        _beyond(**{field: invalid})


@pytest.mark.parametrize("source", ["", "\t\n", b"S", 1, np.str_(" ")])
def test_beyond_table_refuses_malformed_source(source):
    with pytest.raises(ValueError, match="source"):
        _beyond(source=source)


def test_beyond_table_accepts_numpy_integer_types_everywhere():
    """np.uint8/int16 coefficients and ratios give the hand value 1.1."""
    result = _beyond(
        ratio=np.uint16(109), last_ratio=np.int8(10), last_value=np.uint8(1),
        limit_value=np.int16(2), sentinel_ratio=np.int64(1000),
    )
    assert result["legacy_linear_value"] == pytest.approx(1.1)


def test_unsigned_plate_area_and_lookup():
    domain = FiniteLookupDomain(1, 2, "synthetic")
    z = qualify_rectangular_h103(
        length_m=np.uint8(30), width_m=np.uint8(10), height_m=np.uint8(8),
        plate_drag_domain=domain, prism_drag_domain=domain,
    )["axes"]["z"]
    assert z["projected_area_m2"] == 300
    assert z["streamwise_aspect_ratio"] == pytest.approx(8 / math.sqrt(300))
    assert z["drag_branch"] == "plate"
    assert z["drag_lookup_status"] == "OUTSIDE_SUPPLIED_DOMAIN"


@pytest.mark.parametrize("length,key,expected", [(100, "reynolds", 3e8), (5, "kc", 60)])
def test_unsigned_flow_products(length, key, expected):
    # UD/nu and UT/D, respectively.
    result = flow_numbers(
        speed_m_s=np.uint8(3), characteristic_length_m=np.uint8(length),
        kinematic_viscosity_m2_s=1e-6, period_s=np.uint8(100),
        reynolds_range=SuppliedFlowRange(1e6, 1e8, "synthetic"),
        kc_range=SuppliedFlowRange(0, 10, "synthetic"),
    )
    number = "reynolds_number" if key == "reynolds" else "keulegan_carpenter_number"
    assert result[number] == expected
    assert result[key + "_range_status"] == "OUTSIDE_SUPPLIED_RANGE"


@pytest.mark.parametrize("domain", [False, SuppliedFlowRange(0, 5, "synthetic")])
def test_drag_domain_requires_lookup(domain):
    with pytest.raises(TypeError, match="plate_drag_domain"):
        qualify_rectangular_h103(length_m=8, width_m=2, height_m=1, plate_drag_domain=domain)


def _on_prism_side(ratio):
    """Independent restatement of the documented tolerant bound rule."""
    return ratio >= 1 or math.isclose(ratio, 1, rel_tol=1e-9)


@pytest.mark.parametrize(
    "length, width, height, axes_hit, low, high",
    [
        # x face (a,b,c) = (0.3, 0.1*3, 0.3), 0.1*3 = 0.30000000000000004:
        # c/b = 0.9999999999999998, c/a = 1.0; z face is the same triple.
        (0.3, 0.1 * 3, 0.3, ("x", "z"), 0.9999999999999998, 1.0),
        # x face (0.3, 0.3, 0.30000000000000004) sorts to a=0.3, b=0.3...04,
        # c=0.3; the y face is the same triple.
        (0.3, 0.3, 0.30000000000000004, ("x", "y"), 0.9999999999999998, 1.0),
        # Non-decimal: a=1, b=1+1e-10, c=1. c/b = 1/(1+1e-10) = 0.9999999999,
        # c/sqrt(ab) = 0.99999999995 < 1 (plate), c/a = 1 (prism).
        (1, 1 + 1e-10, 1, ("x", "z"), 0.9999999999, 1.0),
    ],
)
def test_legacy_plate_with_bound_on_unity_is_sensitive(
    length, width, height, axes_hit, low, high
):
    """Legacy ratio just under 1 takes plate; c/a = 1 is prism, so the branch
    changes across the bounds and the record must not say BRANCH_STABLE."""
    axes = qualify_rectangular_h103(length_m=length, width_m=width, height_m=height)[
        "axes"
    ]
    for axis in axes_hit:
        row = axes[axis]
        assert row["streamwise_aspect_ratio"] < 1
        assert row["drag_branch"] == "plate"
        assert row["streamwise_ratio_bounds"] == pytest.approx((low, high), abs=1e-15)
        assert row["streamwise_ratio_bounds"][1] == 1.0
        assert row["drag_branch_sensitivity"] == "BRANCH_SENSITIVE"


def test_square_face_ratio_just_under_unity_is_sensitive():
    """a = b = 1, c = 1 - 5e-10: all three ratios are 1 - 5e-10. The solver
    takes plate (strict < 1) while the bound rule calls it prism (within
    rel_tol=1e-9), so the record is sensitive. c = 1 - 2e-9 is outside the
    tolerance: plate on every reference, stable."""
    near = qualify_rectangular_h103(length_m=1 - 5e-10, width_m=1, height_m=1)
    row = near["axes"]["x"]
    assert row["drag_branch"] == "plate"
    assert row["drag_branch_sensitivity"] == "BRANCH_SENSITIVE"
    far = qualify_rectangular_h103(length_m=1 - 2e-9, width_m=1, height_m=1)
    row = far["axes"]["x"]
    assert row["drag_branch"] == "plate"
    assert row["drag_branch_sensitivity"] == "BRANCH_STABLE"


def test_numpy_integer_dimensions_report_the_legacy_side():
    """(4, 1, 1) as np.int64/np.int32/np.uint8: z face (1, 4, 1), bounds
    (0.25, 1.0), legacy 1/sqrt(4) = 0.5 plate, so sensitive; x face (1, 1, 4)
    gives 4 on every reference, prism, stable."""
    axes = qualify_rectangular_h103(
        length_m=np.int64(4), width_m=np.int32(1), height_m=np.uint8(1)
    )["axes"]
    assert axes["z"]["streamwise_aspect_ratio"] == 0.5
    assert axes["z"]["drag_branch"] == "plate"
    assert axes["z"]["drag_branch_sensitivity"] == "BRANCH_SENSITIVE"
    assert axes["x"]["streamwise_ratio_bounds"] == (4.0, 4.0)
    assert axes["x"]["drag_branch_sensitivity"] == "BRANCH_STABLE"


def test_decimal_grid_stable_flag_implies_bounds_on_reported_branch():
    """Property over literal k/10 and decimal-built 0.1*k sizes, k=1..10.

    The union has 13 distinct floats (0.1*3, 0.1*6 and 0.1*7 differ from
    0.3, 0.6 and 0.7 by one ulp), so near-unity ratios occur. The legacy ratio
    lies within the bounds, and BRANCH_STABLE holds exactly when both bounds
    sit on the reported branch's side (21 records broke this before the fix).
    """
    sizes = sorted({k / 10 for k in range(1, 11)} | {0.1 * k for k in range(1, 11)})
    assert len(sizes) == 13
    for length in sizes:
        for width in sizes:
            for height in sizes:
                axes = qualify_rectangular_h103(
                    length_m=length, width_m=width, height_m=height
                )["axes"]
                for row in axes.values():
                    low, high = row["streamwise_ratio_bounds"]
                    assert low <= row["streamwise_aspect_ratio"] <= high
                    on_branch = row["drag_branch"] == "prism"
                    stable = _on_prism_side(low) == _on_prism_side(high) == on_branch
                    assert row["drag_branch_sensitivity"] == (
                        "BRANCH_STABLE" if stable else "BRANCH_SENSITIVE"
                    )


@pytest.mark.parametrize("field", ["length_m", "width_m", "height_m"])
@pytest.mark.parametrize(
    "invalid",
    [
        float("nan"),
        np.float64("nan"),
        np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"),
        np.ma.array(1.0, mask=True),
        np.complex128(1),
        datetime.date(2026, 1, 1),
        "1e",
        np.array([1.0]),
    ],
)
def test_every_dimension_refuses_numpy_and_nan_inputs(field, invalid):
    """validate.positive refuses these before any branch or bound is formed."""
    inputs = dict(length_m=1, width_m=1, height_m=1)
    inputs[field] = invalid
    with pytest.raises((TypeError, ValueError), match=field):
        qualify_rectangular_h103(**inputs)


def test_uint8_dimensions_preserve_projected_area_and_heave():
    result = qualify_rectangular_h103(length_m=np.uint8(20), width_m=np.uint8(15), height_m=np.uint8(3))
    # Legacy heave expression with lambda = sqrt(300) / (3 + sqrt(300)).
    assert result["axes"]["z"]["projected_area_m2"] == 300
    assert result["axes"]["z"]["heave_correction_factor"] == pytest.approx(1.281420008)
    assert result == qualify_rectangular_h103(length_m=20.0, width_m=15.0, height_m=3.0)
