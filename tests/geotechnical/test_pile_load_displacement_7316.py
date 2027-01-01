"""Pile axial load-displacement by integrating t-z and Q-z springs (#7316, slice 3).

Comparators:
- Linear springs: the compressible-pile equation EA w'' = k p w has the closed-form
  head stiffness P/w = EA lam (Omega + tanh(lam L)) / (1 + Omega tanh(lam L)),
  lam = sqrt(k p / EA), Omega = K_b / (EA lam). The solver must reproduce it.
- Rigid pile at large displacement: the head load equals the static capacity of
  pile_axial_cases.evaluate_case (shaft plus tip), with no clay softening.
- Equilibrium: head load = shaft friction mobilised + tip resistance.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases
from digitalmodel.geotechnical.pile_load_displacement import (
    case_load_displacement,
    head_displacement_at_load,
    load_displacement_curve,
)

SAND = {"name": "dense-sand", "status": "synthetic", "basis": "generic example",
        "type": "sand", "submerged_unit_weight_kn_m3": 10.0, "relative_density": "dense"}
CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example",
        "type": "clay", "submerged_unit_weight_kn_m3": 7.0,
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}


def _linear_pile(k_kpa_per_m, length, perimeter, kb_kn_per_m, n=200):
    """Linear t-z (t = k z) and Q-z (Q = Kb z), far beyond the range used."""
    h = length / n
    z_far = 10.0
    segments = [{"thickness_m": h, "perimeter_m": perimeter,
                 "tz_kpa": [(0.0, 0.0), (z_far, k_kpa_per_m * z_far)]} for _ in range(n)]
    tip = [(0.0, 0.0), (z_far, kb_kn_per_m * z_far)]
    return segments, tip


def _closed_form_head_stiffness(ea, k, perimeter, length, kb):
    lam = math.sqrt(k * perimeter / ea)
    omega = kb / (ea * lam)
    t = math.tanh(lam * length)
    return ea * lam * (omega + t) / (1.0 + omega * t)


@pytest.mark.parametrize("kb", [0.0, 2.0e5, 5.0e6])
def test_linear_springs_match_the_closed_form(kb):
    # EA = 2.0e7 kN, k = 2.0e4 kPa/m, p = 3.0 m, L = 30 m: lam L = 1.643, a compressible pile.
    ea, k, p, length = 2.0e7, 2.0e4, 3.0, 30.0
    segments, tip = _linear_pile(k, length, p, kb)
    curve = load_displacement_curve(segments, tip, axial_stiffness_kn=ea,
                                     tip_displacements_m=[0.001, 0.002])
    expected = _closed_form_head_stiffness(ea, k, p, length, kb)
    for point in curve["points"]:
        assert point["head_load_kn"] / point["head_displacement_m"] == pytest.approx(
            expected, rel=2e-4)


def test_points_are_in_equilibrium():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    result = case_load_displacement(case, axial_stiffness_kn=1.0e7)
    for point in result["points"]:
        assert point["head_load_kn"] == pytest.approx(
            point["shaft_kn"] + point["tip_kn"], rel=1e-12)
        assert point["head_displacement_m"] > point["tip_displacement_m"]


@pytest.mark.parametrize("profile,residual", [(SAND, None), (CLAY, 0.9)])
def test_stiff_pile_reaches_the_static_capacity(profile, residual):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[profile], tip_condition="plugged")
    static = evaluate_case(case)
    # Tip displacement 0.10 D mobilises Qp; a near-rigid pile mobilises every slice.
    result = case_load_displacement(case, axial_stiffness_kn=1.0e12, residual_ratio=residual,
                                    tip_displacements_m=[0.15])
    (point,) = result["points"]
    shaft_peak = static["skin_friction_kn"] * (residual if profile is CLAY else 1.0)
    assert point["tip_kn"] == pytest.approx(static["end_bearing_kn"], rel=1e-9)
    assert point["shaft_kn"] == pytest.approx(shaft_peak, rel=1e-6)


def test_head_displacement_at_a_working_load():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    static = evaluate_case(case)
    result = case_load_displacement(case, axial_stiffness_kn=1.0e7)
    working = 0.5 * static["total_capacity_kn"]
    answer = head_displacement_at_load(result, working)
    assert answer["status"] == "established"
    assert answer["head_load_kn"] == pytest.approx(working, rel=1e-9)
    # Worked example (pinned): D 1.5 m, L 20 m, dense sand, EA 1.0e7 kN, load 9236.3 kN.
    # Shaft 0.46 x 10 x pi x 1.5 x 20^2 / 2 = 4335.4 kN (mid-depth slices, #7332 read),
    # fully mobilised beyond 2.54 mm, so the tip takes 9236.3 - 4335.4 = 4900.9 kN
    # = 0.3467 of 14137 kN: Q/Qp = 0.25 + 0.25 (z/D - 0.002) / 0.011 gives
    # z = 0.006253 D = 0.00938 m. Shortening (184725.6 - pi 1.5 x 4.6 x 1335.0) / 1e7
    # = 0.01558 m, so the head settles 0.02496 m.
    assert answer["tip_kn"] == pytest.approx(4900.88, rel=1e-5)
    assert answer["shaft_kn"] == pytest.approx(static["skin_friction_kn"], rel=1e-9)
    assert answer["head_displacement_m"] == pytest.approx(0.024959, rel=1e-4)
    over = head_displacement_at_load(result, 2.0 * static["total_capacity_kn"])
    assert over["status"] == "not established"
    assert over["head_displacement_m"] is None
    assert "peak" in over["reason"]


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, "1e7"])
def test_invalid_stiffness_is_refused(bad):
    segments, tip = _linear_pile(1.0e4, 10.0, 3.0, 0.0, n=5)
    with pytest.raises((TypeError, ValueError), match="axial_stiffness_kn"):
        load_displacement_curve(segments, tip, axial_stiffness_kn=bad)


def test_tip_displacements_must_be_positive_and_increasing():
    segments, tip = _linear_pile(1.0e4, 10.0, 3.0, 0.0, n=5)
    with pytest.raises(ValueError, match="increasing"):
        load_displacement_curve(segments, tip, axial_stiffness_kn=1e7,
                                tip_displacements_m=[0.01, 0.005])


# Free length above the mudline (slice 4). Comparator: the unsupported length
# L_f is a bar in series with the embedded pile, so the head flexibility is
# 1 / K_mudline + L_f / EA (elementary axial bar; no soil on L_f).
@pytest.mark.parametrize("free_length", [0.0, 15.0, 120.0])
def test_free_length_adds_series_bar_flexibility(free_length):
    ea, k, p, length, kb = 2.0e7, 2.0e4, 3.0, 30.0, 2.0e5
    segments, tip = _linear_pile(k, length, p, kb)
    curve = load_displacement_curve(segments, tip, axial_stiffness_kn=ea,
                                     tip_displacements_m=[0.001, 0.002],
                                     free_length_m=free_length)
    k_mudline = _closed_form_head_stiffness(ea, k, p, length, kb)
    expected = 1.0 / (1.0 / k_mudline + free_length / ea)
    for point in curve["points"]:
        assert point["head_load_kn"] / point["head_displacement_m"] == pytest.approx(
            expected, rel=2e-4)
        assert point["head_displacement_m"] - point["mudline_displacement_m"] == pytest.approx(
            point["head_load_kn"] * free_length / ea, rel=1e-12)
    assert curve["model"]["free_length_m"] == free_length


def test_free_length_is_carried_into_the_head_displacement_at_load():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    ea = 1.0e7
    embedded = case_load_displacement(case, axial_stiffness_kn=ea)
    raised = case_load_displacement(case, axial_stiffness_kn=ea, free_length_m=50.0)
    load = 0.5 * embedded["peak_head_load_kn"]
    a = head_displacement_at_load(embedded, load)
    b = head_displacement_at_load(raised, load)
    assert b["mudline_displacement_m"] == pytest.approx(a["head_displacement_m"], rel=1e-9)
    assert b["head_displacement_m"] - a["head_displacement_m"] == pytest.approx(
        load * 50.0 / ea, rel=1e-6)


@pytest.mark.parametrize("bad", [-1.0, float("nan"), float("inf"), True, "10"])
def test_free_length_must_be_finite_and_not_negative(bad):
    segments, tip = _linear_pile(2.0e4, 30.0, 3.0, 0.0, n=10)
    with pytest.raises((TypeError, ValueError), match="free_length_m"):
        load_displacement_curve(segments, tip, axial_stiffness_kn=2.0e7,
                                tip_displacements_m=[0.001], free_length_m=bad)


def _compressible_sand_pile(h):
    # Issue #8158: sand, L 40 m, tmax 100 kPa, D 1 m, EA 1e5 kN, q 5000 kPa on pi/4 m^2.
    # t-z slope k = 100 / 0.00254 = 39370 kPa/m, lam = sqrt(k pi D / EA) = 1.11 /m, lam L = 44.
    from digitalmodel.geotechnical.pile_load_transfer import qz_curve, tz_curve
    n = round(40.0 / h)
    segments = [{"thickness_m": h, "perimeter_m": math.pi, "tz_kpa": tz_curve("sand", 1.0, 100.0)}
                for _ in range(n)]
    return load_displacement_curve(segments, qz_curve(1.0, 5000.0 * math.pi / 4.0), 1.0e5)


def _closed_form_plastic_top_head_displacement(load_kn):
    # Issue #8324 case: a plastic upper shaft (t = tmax) over an elastic lower shaft with the
    # tip at rest. Elastic part: N_y = EA lam u_y with u_y = 0.00254 m (sand t-z peak); the
    # plastic zone of length Lp carries tmax p Lp, so P = N_y + tmax p Lp and
    # w = u_y + (N_y Lp + 1/2 tmax p Lp^2) / EA.
    ea, tmax, p, u_y = 1.0e5, 100.0, math.pi, 0.00254
    lam = math.sqrt(tmax / u_y * p / ea)
    n_y = ea * lam * u_y
    plastic = (load_kn - n_y) / (tmax * p)
    return u_y + (n_y * plastic + 0.5 * tmax * p * plastic ** 2) / ea


@pytest.mark.parametrize("h", [0.5, 0.1 / 1.11214, 0.02])
def test_a_small_load_with_the_tip_almost_at_rest_is_established(h):
    # At 3769.9 kN the tip moves about 1e-17 m. The bisection stop is relative only, so the
    # tip displacement is resolved and the head load matches the target to 1e-9 (#8324).
    result = _compressible_sand_pile(h)
    answer = head_displacement_at_load(result, 3769.9)
    assert answer["status"] == "established"
    assert math.isclose(answer["head_load_kn"], 3769.9, rel_tol=1e-9)
    assert answer["tip_displacement_m"] < 1e-15
    expected = _closed_form_plastic_top_head_displacement(3769.9)
    assert expected == pytest.approx(0.227463, abs=1e-6)
    assert answer["head_displacement_m"] == pytest.approx(expected, rel=2e-4)


def test_a_load_the_march_cannot_reach_is_not_established():
    # lam = 2 /m over 150 m: the tip would need about 1e-125 m, beyond 200 halvings of the
    # bracket, so the reached head load misses the target and the 1e-9 guard refuses it.
    from digitalmodel.geotechnical.pile_load_transfer import qz_curve, tz_curve
    ea = 100.0 / 0.00254 * math.pi / 4.0
    segments = [{"thickness_m": 0.05, "perimeter_m": math.pi, "tz_kpa": tz_curve("sand", 1.0, 100.0)}
                for _ in range(3000)]
    result = load_displacement_curve(segments, qz_curve(1.0, 5000.0 * math.pi / 4.0), ea)
    answer = head_displacement_at_load(result, 3000.0)
    assert answer["status"] == "not established"
    assert answer["head_displacement_m"] is None
    assert answer["head_load_kn"] == 3000.0
    assert not math.isclose(answer["reached_head_load_kn"], 3000.0, rel_tol=1e-9)
    assert "element" in answer["reason"]


def test_a_load_on_a_traced_point_or_the_peak_is_established():
    result = _compressible_sand_pile(0.5)
    for load in (result["points"][0]["head_load_kn"], result["points"][-1]["head_load_kn"],
                 result["peak_head_load_kn"]):
        answer = head_displacement_at_load(result, load)
        assert answer["status"] == "established"
        assert math.isclose(answer["head_load_kn"], load, rel_tol=1e-9)


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), None, "1000", 1 + 2j,
                                 0.0, -1.0, float("inf"), datetime.timedelta(1),
                                 datetime.datetime(2026, 1, 1)])
def test_head_load_must_be_a_finite_positive_real(bad):
    result = _compressible_sand_pile(0.5)
    with pytest.raises((TypeError, ValueError)):
        head_displacement_at_load(result, bad)


def test_head_load_accepts_numpy_integers():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    result = case_load_displacement(case, axial_stiffness_kn=1.0e7)
    answer = head_displacement_at_load(result, np.int32(9000))
    assert answer["status"] == "established"
    assert math.isclose(answer["head_load_kn"], 9000.0, rel_tol=1e-9)


def test_yield_inside_the_first_element_matches_the_plastic_top_solution():
    # At 360 kN the yielded length is 0.246745 m, less than one 0.5 m element.
    answer = head_displacement_at_load(_compressible_sand_pile(0.5), 360.0)
    assert answer["status"] == "established"
    expected = _closed_form_plastic_top_head_displacement(360.0)
    assert answer["head_displacement_m"] == pytest.approx(expected, rel=2e-4)


def _closed_form_elastic_plastic_head(ea, k, t_max, perimeter, length, tip_z, tip_kn):
    # Linear t = k z up to the yield displacement u_y = t_max / k, then t = t_max.
    # Elastic zone from the tip: w = w0 cosh(lam x) + b sinh(lam x), b = Q / (EA lam); it
    # yields at x_y where w = u_y with N_y = EA lam sqrt(u_y^2 - w0^2 + b^2). The plastic zone
    # of length Lp = L - x_y adds t_max p Lp of load and (N_y Lp + t_max p Lp^2 / 2) / EA.
    lam = math.sqrt(k * perimeter / ea)
    u_y, b = t_max / k, tip_kn / (ea * lam)
    root = math.sqrt(u_y ** 2 - tip_z ** 2 + b ** 2)
    x_y = math.log((u_y + root) / (tip_z + b)) / lam
    n_y = ea * lam * root
    plastic = length - x_y
    return x_y, n_y + t_max * perimeter * plastic, \
        u_y + (n_y * plastic + 0.5 * t_max * perimeter * plastic ** 2) / ea


@pytest.mark.parametrize("h", [10.0, 0.02])
def test_yield_far_above_a_long_tip_element_is_placed_by_the_exact_solution(h):
    # Second-reader case: D 0.3 m, four 10 m sand elements, EA 950000 kN. A midpoint estimate
    # put yield 9.909 m above the tip (3312.904 kN, 62.561 mm); it is 23.037 m above it.
    from digitalmodel.geotechnical.pile_load_transfer import mobilised, qz_curve, tz_curve
    d, ea = 0.3, 950000.0
    curve = tz_curve("sand", d, 100.0)
    tip = qz_curve(d, 5000.0 * math.pi * d ** 2 / 4.0)
    n = round(40.0 / h)
    segments = [{"thickness_m": h, "perimeter_m": math.pi * d, "tz_kpa": curve}] * n
    point = load_displacement_curve(segments, tip, ea)["points"][0]
    tip_z = point["tip_displacement_m"]
    x_y, load, head = _closed_form_elastic_plastic_head(
        ea, 100.0 / curve[-1][0], 100.0, math.pi * d, 40.0, tip_z, mobilised(tip, tip_z))
    assert x_y == pytest.approx(23.037, abs=5e-4)
    assert load == pytest.approx(2075.619, abs=5e-4)
    assert head == pytest.approx(0.025329, abs=5e-7)
    assert point["head_load_kn"] == pytest.approx(load, rel=1e-9)
    assert point["head_displacement_m"] == pytest.approx(head, rel=1e-9)


_REFUSED = [True, np.bool_(True), None, "1.0", 1 + 2j, math.nan, np.timedelta64(1, "s"),
            datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("field", ["axial_stiffness_kn", "thickness_m", "perimeter_m",
                                   "tip_displacements_m", "tz_kpa", "tip_qz_kn"])
@pytest.mark.parametrize("bad", _REFUSED)
def test_every_input_refuses_non_real_values(field, bad):
    segments, tip = _linear_pile(2.0e4, 30.0, 3.0, 0.0, n=3)
    kwargs = {"axial_stiffness_kn": 2.0e7, "tip_displacements_m": [0.001]}
    if field == "axial_stiffness_kn":
        kwargs[field] = bad
    elif field == "tip_displacements_m":
        kwargs[field] = [bad]
    elif field == "tz_kpa":
        segments[1] = {**segments[1], "tz_kpa": [(0.0, 0.0), (10.0, bad)]}
    elif field == "tip_qz_kn":
        tip = [(0.0, 0.0), (bad, 1.0)]
    else:
        segments[1] = {**segments[1], field: bad}
    with pytest.raises((TypeError, ValueError)):
        load_displacement_curve(segments, tip, **kwargs)


def test_an_empty_or_one_column_spring_is_refused():
    segments, _ = _linear_pile(2.0e4, 30.0, 3.0, 0.0, n=3)
    for tip in ([], [(0.0,), (1.0,)]):
        with pytest.raises(ValueError, match="tip_qz_kn"):
            load_displacement_curve(segments, tip, 2.0e7, [0.001])


def test_numpy_integer_inputs_match_float_inputs():
    from digitalmodel.geotechnical.pile_load_transfer import qz_curve, tz_curve
    curve = tz_curve("sand", 1.0, 100.0)
    tip = qz_curve(1.0, 5000.0 * math.pi / 4.0)
    as_float = load_displacement_curve(
        [{"thickness_m": 10.0, "perimeter_m": 3.0, "tz_kpa": curve}] * 4, tip, 1.0e6, [0.001])
    as_int = load_displacement_curve(
        [{"thickness_m": np.int32(10), "perimeter_m": np.int64(3), "tz_kpa": curve}] * 4, tip,
        np.int32(1000000), [0.001], free_length_m=np.int32(0))
    assert as_int["points"] == as_float["points"]


def test_coarse_elements_cross_all_rising_spring_branches():
    from digitalmodel.geotechnical.pile_load_transfer import qz_curve

    # Synthetic 40 m pile, six-point spring with peak at 0.01 D.
    spring = [(0, 0), (0.00048, 30), (0.00093, 50), (0.00171, 75),
              (0.0024, 90), (0.003, 100)]
    segments = [{"thickness_m": 5, "perimeter_m": math.pi * 0.3, "tz_kpa": spring}] * 8
    tip = qz_curve(0.3, 5000 * math.pi * 0.3**2 / 4)
    trace = load_displacement_curve(segments, tip, 950000)
    answer = head_displacement_at_load(trace, 875)
    # First integral of EA u'' = p t(u). The area to peak is 0.187875 kPa m,
    # and the toe terms contribute less than 1e-9 m to the head displacement.
    expected = 0.003 + (875**2 / (2 * 950000 * math.pi * 0.3) - 0.187875) / 100
    assert answer["head_displacement_m"] == pytest.approx(expected, abs=1e-9)


def test_softening_branch_inside_a_coarse_element_keeps_the_first_crossing():
    # Second reader's round 3 case: clay spring with peak at 0.01 D and 0.7
    # residual. Exact march over every branch and an independent ODE
    # integration (scipy solve_ivp, rtol 1e-12) both give 67.987597 mm.
    # The midpoint step over the softening branch gave 78.753866 mm.
    from digitalmodel.geotechnical.pile_load_transfer import qz_curve, tz_curve

    spring = tz_curve("clay", 0.3, 100, 0.7)
    segments = [{"thickness_m": 5, "perimeter_m": math.pi * 0.3, "tz_kpa": spring}] * 8
    tip = qz_curve(0.3, 5000 * math.pi * 0.3**2 / 4)
    answer = head_displacement_at_load(load_displacement_curve(segments, tip, 950000), 2900)
    assert answer["status"] == "established"
    assert answer["head_displacement_m"] == pytest.approx(0.067987597, abs=1e-9)
    fine = [{**segments[0], "thickness_m": 0.5}] * 80
    answer_fine = head_displacement_at_load(load_displacement_curve(fine, tip, 950000), 2900)
    assert answer_fine["head_displacement_m"] == pytest.approx(
        answer["head_displacement_m"], abs=1e-9)


@pytest.mark.parametrize("ratio", [0.7, 0.9])
def test_flat_and_softening_branches_match_their_closed_form(ratio):
    # One 5 m element on a spring that is already past its peak at the tip,
    # short enough that the top stays below the 0.006 m knot:
    # t = 100 - (100 - 100 ratio) (z - 0.003) / 0.003 on 0.003 <= z < 0.006.
    # With w = z + a / k the solution is w = R cos(m x - phi), m = sqrt(-k p / EA).
    spring = [(0.0, 0.0), (0.003, 100.0), (0.006, 100.0 * ratio)]
    ea, p, z0, h = 1.0e6, 1.0, 0.0035, 5.0
    tip = [(0.0, 0.0), (1.0, 0.0)]
    point = load_displacement_curve([{"thickness_m": h, "perimeter_m": p, "tz_kpa": spring}],
                                    tip, ea, [z0])["points"][0]
    k = -(100.0 - 100.0 * ratio) / 0.003
    a = 100.0 - k * 0.003
    m = math.sqrt(-k * p / ea)
    w0 = z0 + a / k
    assert point["head_load_kn"] == pytest.approx(-ea * m * w0 * math.sin(m * h), rel=1e-12)
    assert point["mudline_displacement_m"] == pytest.approx(
        w0 * math.cos(m * h) - a / k, rel=1e-12)
    # Beyond the last knot the residual stays constant: z = z0 + t p x^2 / (2 EA).
    assert point["mudline_displacement_m"] < 0.006
    h = 10.0
    flat = load_displacement_curve([{"thickness_m": h, "perimeter_m": p, "tz_kpa": spring}],
                                   tip, ea, [0.01])["points"][0]
    assert flat["head_load_kn"] == pytest.approx(100.0 * ratio * p * h, rel=1e-12)
    assert flat["mudline_displacement_m"] == pytest.approx(
        0.01 + 100.0 * ratio * p * h * h / (2 * ea), rel=1e-12)


@pytest.mark.parametrize("subdivisions", [4, 8, 16])
def test_clay_working_load_before_displacement_reversal(subdivisions):
    case, = expand_cases(water_depths_m=[100], diameters_m=[1], penetrations_m=[60],
                         soil_profiles=[CLAY], tip_condition="plugged")
    trace = case_load_displacement(case, 5e6, .7, subdivisions=subdivisions)
    assert trace["points"][0]["head_load_kn"] > 1000
    answer = head_displacement_at_load(trace, np.int32(1000))
    # Independent DOP853 solution of EA z'' = pi t(z) through the soil
    # slices at 1000 kN. Subdivision of a uniform slice leaves it unchanged.
    head_mm, tip_kn = 4.680028049, 5.491024865
    assert answer["status"] == "established"
    assert answer["head_displacement_m"] * 1000 == pytest.approx(head_mm, abs=1e-7)
    assert answer["tip_kn"] == pytest.approx(tip_kn, abs=1e-7)
    assert answer["shaft_kn"] == pytest.approx(1000 - tip_kn, abs=1e-6)


# --- #7350 after-merge read (fix-forward) ---------------------------------------
UNPLUGGED = dict(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                 soil_profiles=[SAND], wall_thickness_ratio=0.02)


def test_unplugged_pile_inner_friction_on_the_shaft_springs():
    # Point 1. Near-rigid pile, z = 2.54 mm: outer + inner shaft fully mobilised,
    # 4335.398 * (1 + 0.96) = 8497.380 kN; tip on the annulus 1108.354 kN at
    # Q/Qp = 0.25 * (0.00254 / 1.5) / 0.002 = 0.211667: 234.602 kN; head 8731.981 kN.
    # Main put 0.211667 * 5270.336 = 1115.56 kN on the tip and 4335.398 kN on the shaft.
    (case,) = expand_cases(**UNPLUGGED)
    static = evaluate_case(case)
    result = case_load_displacement(case, axial_stiffness_kn=1.0e12,
                                    tip_displacements_m=[0.00254, 0.15])
    first, last = result["points"]
    assert first["shaft_kn"] == pytest.approx(8497.380, abs=1e-3)
    assert first["tip_kn"] == pytest.approx(234.602, abs=1e-3)
    assert first["head_load_kn"] == pytest.approx(8731.981, abs=1e-3)
    assert last["head_load_kn"] == pytest.approx(static["total_capacity_kn"], rel=1e-9)
    assert last["tip_kn"] == pytest.approx(1108.354, abs=1e-3)


def test_unplugged_working_load_head_displacement():
    # Regression pin (solver checked against the closed form above): EA 1.0e7 kN,
    # load 0.5 * 9605.734 = 4802.867 kN. Main gave 8.565 mm (tip 790.45 kN); with the
    # inner friction on t-z springs the head settles 6.111 mm and the tip carries
    # 65.34 kN, Q/Qp = 65.34 / 1108.354 = 0.0589, z = 0.0589 / 0.25 * 0.002 * 1.5 = 0.71 mm.
    (case,) = expand_cases(**UNPLUGGED)
    static = evaluate_case(case)
    result = case_load_displacement(case, axial_stiffness_kn=1.0e7)
    answer = head_displacement_at_load(result, 0.5 * static["total_capacity_kn"])
    assert answer["status"] == "established"
    # Independent check (combined geotechnical PR): DOP853 (rtol 1e-12) of z' = F/EA,
    # F' = p t(z) up every slice from the tip, root-solved for the head load, gives
    # tip z 0.70757 mm, tip 65.353063 kN, head 6.111331 mm. The 65.3371 kN of #8577
    # came from the midpoint march that main's #9493 replaced with exact branches.
    assert answer["head_displacement_m"] == pytest.approx(0.006111331, rel=1e-6)
    assert answer["tip_kn"] == pytest.approx(65.353063, rel=1e-6)
    assert answer["tip_displacement_m"] == pytest.approx(0.00070757, rel=1e-4)
    assert answer["head_load_kn"] == pytest.approx(answer["shaft_kn"] + answer["tip_kn"],
                                                   rel=1e-12)


def test_zero_su_layer_case_load_displacement_runs():
    # Point 2: a 2 m Su = 0 clay layer over dense sand.
    profile = {"name": "lay", "status": "s", "basis": "g", "type": "layered", "layers": [
        {"type": "clay", "thickness_m": 2, "submerged_unit_weight_kn_m3": 6,
         "su_top_kpa": 0, "su_gradient_kpa_per_m": 0},
        {"type": "sand", "thickness_m": 30, "submerged_unit_weight_kn_m3": 10,
         "relative_density": "dense"}]}
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           soil_profiles=[profile], tip_condition="plugged")
    result = case_load_displacement(case, axial_stiffness_kn=1.0e12, residual_ratio=0.8,
                                    tip_displacements_m=[0.15])
    assert result["points"][0]["head_load_kn"] == pytest.approx(
        evaluate_case(case)["total_capacity_kn"], rel=1e-9)


@pytest.mark.parametrize("kwargs,message", [
    (dict(soil_profiles=[{"name": "cpt", "status": "s", "basis": "g", "type": "cpt",
                          "depth_m": [0, 10, 25], "qc_kpa": [5000, 15000, 20000],
                          "submerged_unit_weight_kn_m3": 10}], tip_condition="closed"), "CPT"),
    (dict(soil_profiles=[SAND], load_direction="tension"), "tension"),
    (dict(soil_profiles=[SAND], tip_condition="open_lower_bound"), "lower bound"),
])
def test_case_types_without_springs_are_refused(kwargs, message):
    (case,) = expand_cases(water_depths_m=[100], diameters_m=[1.5], penetrations_m=[20],
                           **kwargs)
    with pytest.raises(ValueError, match=message):
        case_load_displacement(case, axial_stiffness_kn=1.0e7)


BAD = [True, np.bool_(True), math.nan, None, "4", 4 + 0j, np.timedelta64(4),
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), math.inf, -1.0]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("name", ["axial_stiffness_kn", "free_length_m", "subdivisions"])
def test_case_load_displacement_refuses_unusual_scalars(name, bad):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    kwargs = {"axial_stiffness_kn": 1.0e7, name: bad}
    with pytest.raises((TypeError, ValueError)):
        case_load_displacement(case, **kwargs)


@pytest.mark.parametrize("bad", [0, 0.0, 2.5])
def test_subdivisions_must_be_a_positive_integer(bad):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    with pytest.raises(ValueError, match="subdivisions"):
        case_load_displacement(case, axial_stiffness_kn=1.0e7, subdivisions=bad)


def test_case_load_displacement_accepts_numpy_integers():
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[SAND], tip_condition="plugged")
    a = case_load_displacement(case, axial_stiffness_kn=np.int64(10_000_000),
                               subdivisions=np.int32(4), free_length_m=np.int64(0))
    b = case_load_displacement(case, axial_stiffness_kn=1.0e7)
    assert a["points"] == b["points"]
